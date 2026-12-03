"""Which old LSMW files the CCBJI upload programs read as they are.

    python3 -I tools/ccej/report_lsmw_files.py

Replays the heading logic (see audit_lsmw_headings.py) per LSMW object and
writes docs/ccej/CCBJI_LSMW_File_Compatibility.xlsx: one row per object with
its verdict, and one row per column that is not read with the reason.
"""
import collections, os
import openpyxl
from openpyxl.styles import Font, PatternFill, Alignment

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
src = open(os.path.join(HERE, 'audit_lsmw_headings.py'), encoding='utf-8').read().split('stat = collections.Counter()')[0]
ns = {'__file__': os.path.join(HERE, 'audit_lsmw_headings.py')}
exec(compile(src, 'audit_lsmw_headings.py', 'exec'), ns)
REC, L = ns['REC'], ns['L']

WHY = {'LEO': 'ORTEC LEO field - LEO is not in use; remove the column',
       'ISJP': 'IS-JP invoice summary data - not in the business partner interface; this file cannot be uploaded here',
       'TEXT': 'Long text - name the column TEXT-<table>-<text ID>',
       'MULTI': 'Several entries in one row - one row per entry with ACTION',
       'TWO': 'Two meanings in the LSMW objects - name the column TABLE-FIELD',
       'OPEN': 'No SAP field known for it (no recording) - remove the column or name it TABLE-FIELD',
       '(field': 'Field is not maintained by this program (not in the API or not in its address fields) - remove the column'}
out_obj, out_col = [], []
for side, sname in (('C', 'Customer'), ('V', 'Vendor')):
    P, A = ns['catalogue'](side), ns['own_alias'](side)
    objs = collections.OrderedDict()
    for r in REC:
        if r['Side'] == sname:
            objs.setdefault((r['LSMW project'], r['Subproject'], r['LSMW object']), []).append(r)
    for (proj, sub, obj), rs in objs.items():
        leo = all((r['How resolved'] or '').startswith('Dropped') for r in rs)
        first = {(r['LSMW field'] or '').strip(): ns['resolve']((r['LSMW field'] or '').strip(), P, A, side) for r in rs}
        have = {g for g, _ in first.values() if g}
        n_read = n_skip = 0
        bad = []
        for r in rs:
            n = (r['LSMW field'] or '').strip()
            got, how = first[n]
            if not got and how.startswith('ambiguous'):
                got, how = ns['resolve'](n, P, A, side, have)
            if leo and not got:
                how = 'reason LEO'
            if got:
                n_read += 1
            elif how == 'skip':
                n_skip += 1
            elif how.startswith('ambiguous'):
                bad.append((n, r['Label'], 'Name the column', 'Two parts of the record fit this file: ' + how[10:]))
            else:
                code = how.split(' ')[1].split(':')[0] if ' ' in how else how
                bad.append((n, r['Label'], {'MULTI': 'Reshape', 'TEXT': 'Rename', 'TWO': 'Rename'}.get(code, 'Remove'),
                            WHY.get(code, how)))
        kinds = {b[2] for b in bad}
        if leo:
            verdict = 'Not supported - ORTEC LEO object (not in use)'
        elif n_read == 0:
            verdict = 'Not supported - no SAP field known for its column(s)'
        elif any('IS-JP' in b[3] for b in bad):
            verdict = 'Not supported - IS-JP invoice summary data'
        elif not bad:
            verdict = 'Runs as it is'
        elif kinds <= {'Remove'}:
            verdict = f'Runs after removing {len(bad)} column(s)'
        else:
            verdict = f'Needs changes to {len(bad)} column(s)'
        out_obj.append((sname, proj, sub, obj, len(rs), n_read, n_skip, len(bad), verdict))
        for b in bad:
            out_col.append((sname, obj, sub) + b)

wb = openpyxl.Workbook()
ws = wb.active
ws.title = 'LSMW objects'
head = ['Side', 'LSMW project', 'Subproject', 'LSMW object', 'Columns', 'Read', 'Ignored (screen control)', 'Not read', 'Verdict']
ws.append(head)
for r in out_obj:
    ws.append(list(r))
ws2 = wb.create_sheet('Columns not read')
ws2.append(['Side', 'LSMW object', 'Subproject', 'Column in the LSMW file', 'Label', 'What to do', 'Why'])
for r in out_col:
    ws2.append(list(r))
ws3 = wb.create_sheet('Read me')
for line in (
    'Old LSMW files in the CCBJI customer / supplier upload programs',
    '',
    'Basis: the column names of the 65 LSMW objects (CCEJ_Dynamic_Upload_Field_Catalogue.xlsx), replayed through the heading logic of the programs.',
    'A file is in LSMW layout when row 1 holds the LSMW source field names (KUNNR, NAME1, ZTERM ...) and the data starts in row 2.',
    '"Runs as it is": every heading is read as the field the LSMW posted it to. The upload then checks and posts as for any file.',
    'Still to do by the user for any old file: save .xls as .xlsx or as tab-separated text; put # in cells that must stay unchanged (an empty cell clears the field in a change).',
    'The verdict is about the headings. Offline replay only - not run in SAP. Test each layout once with "Test run".',
):
    ws3.append([line])
for w in (ws, ws2):
    for c in w[1]:
        c.font = Font(bold=True, color='FFFFFF')
        c.fill = PatternFill('solid', fgColor='1F4E79')
        c.alignment = Alignment(wrap_text=True, vertical='top')
    w.freeze_panes = 'A2'
for col, wd in zip('ABCDEFGHI', (10, 20, 16, 24, 9, 7, 12, 9, 52)):
    ws.column_dimensions[col].width = wd
for col, wd in zip('ABCDEFG', (10, 24, 16, 26, 34, 16, 90)):
    ws2.column_dimensions[col].width = wd
ws3.column_dimensions['A'].width = 150
wb.save(os.path.join(ROOT, 'docs', 'ccej', 'CCBJI_LSMW_File_Compatibility.xlsx'))
c = collections.Counter((o[0], o[8].split(' - ')[0].split(' after')[0].split(' to ')[0]) for o in out_obj)
for k, v in sorted(c.items()):
    print(v, k)
