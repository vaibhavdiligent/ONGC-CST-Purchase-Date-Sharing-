"""Which old LSMW files the CCBJI upload programs read as they are.

    python3 -I tools/ccej/report_lsmw_files.py

Replays the heading logic (see audit_lsmw_headings.py) per LSMW object and
writes docs/ccej/CCBJI_LSMW_File_Compatibility.xlsx: one row per object with
its verdict, and one row per column that is not read with the reason.
"""
import collections, json, os
import openpyxl
from openpyxl.styles import Font, PatternFill, Alignment

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
src = open(os.path.join(HERE, 'audit_lsmw_headings.py'), encoding='utf-8').read().split('stat = collections.Counter()')[0]
ns = {'__file__': os.path.join(HERE, 'audit_lsmw_headings.py')}
exec(compile(src, 'audit_lsmw_headings.py', 'exec'), ns)
REC, L = ns['REC'], ns['L']
# LSMW objects the field catalogue does not have, from the field mapping the customer sent
REC = REC + json.load(open(os.path.join(HERE, 'lsmw_extra_objects.json'), encoding='utf-8'))['records']

WHY = {'LEO': 'ORTEC LEO field - LEO is decommissioned with the conversion (out of scope)',
       'ISJP': 'IS-JP invoice summary data - not in the business partner interface; this file cannot be uploaded here',
       'TEXT': 'Long text whose text ID the recording does not show - name the column TEXT-<table>-<text ID>',
       'MULTI': 'Several entries in one row - one row per entry',
       'TWO': 'Two meanings in the LSMW objects - name the column TABLE-FIELD',
       'OPEN': 'No SAP field known for it (no recording) - name it TABLE-FIELD',
       'CONT': 'Contact person without its number (KNVK-PARNR) - the row does not say which contact person',
       '(field': 'Field is not maintained by this program (not in the API or not in its address fields)'}
OPTKEY, GRPT, KEYS = ns['OPTKEY'], ns['GRPT'], ns['KEYS']
REPS = {'TAXI', 'PART', 'UNLD', 'BANK', 'CONT', 'DUNN', 'WTAX'}
PARENT = {'PART': {'C': 'SALE', 'V': 'PURC'}, 'DUNN': {'C': 'COMP', 'V': 'COMP'}, 'WTAX': {'C': 'COMP', 'V': 'COMP'}}
TABOF = {'C': {'CENT': 'KNA1', 'COMP': 'KNB1', 'SALE': 'KNVV', 'TAXI': 'KNVI', 'PART': 'KNVP', 'UNLD': 'KNVA',
               'BANK': 'KNBK', 'CONT': 'KNVK', 'DUNN': 'KNB5', 'WTAX': 'KNBW'},
         'V': {'CENT': 'LFA1', 'COMP': 'LFB1', 'PURC': 'LFM1', 'PART': 'WYT3', 'BANK': 'LFBK', 'CONT': 'KNVK',
               'DUNN': 'LFB5', 'WTAX': 'LFBW'}}


def grp_of(name, side):
    t = name.split('-')[0]
    if t == 'ADRC':
        return 'ADDR'
    if t in ('ADR2', 'ADR3', 'ADR6'):
        return 'COMM'
    return {v: k for k, v in TABOF[side].items()}.get(t)


def keynames(g, side):
    """LCL_CAT=>KEY_NAMES: the parent's keys, then the part's own."""
    out = []
    p = PARENT.get(g, {}).get(side)
    if p:
        out += keynames(p, side)
    t = TABOF[side].get(g)
    if t and g != 'CENT':
        out += [f'{t}-{k}' for k in KEYS[side][t].split()]
    return out


out_obj, out_col = [], []
for side, sname in (('C', 'Customer'), ('V', 'Vendor')):
    P, A = ns['catalogue'](side), ns['own_alias'](side)
    num = 'KNA1-KUNNR' if side == 'C' else 'LFA1-LIFNR'
    allkeys = {k for g in TABOF[side] for k in keynames(g, side)}
    objs = collections.OrderedDict()
    for r in REC:
        if r['Side'] == sname:
            objs.setdefault((r['LSMW project'], r['Subproject'], r['LSMW object']), []).append(r)
    for (proj, sub, obj), rs in objs.items():
        leo = all((r['How resolved'] or '').startswith('Dropped') for r in rs)
        first = {(r['LSMW field'] or '').strip(): ns['resolve']((r['LSMW field'] or '').strip(), P, A, side) for r in rs}
        have = {g for g, _ in first.values() if g}
        n_read = n_skip = 0
        bad, got = [], {}
        pfix = set()
        for r in rs:
            n = (r['LSMW field'] or '').strip()
            g, how = first[n]
            if not g and how.startswith('ambiguous'):
                g, how = ns['resolve'](n, P, A, side, have)
            if leo and not g:
                how = 'reason LEO'
            if g:
                n_read += 1
                got[n] = g
            elif how == 'skip':
                n_skip += 1
            elif how.startswith('ambiguous'):
                bad.append((n, r['Label'], 'Name the column', 'Two parts of the record fit this file: ' + how[10:]))
            elif side == 'V' and n.startswith('GPARN_') and 'MULTI' in how:
                # several partners in one row: SPLIT_PARTNERS reads each as an entry of its own, with
                # the function from PARVW_nn - a column of the file or a fixed value
                n_read += 1
                pfix.add(f'PARVW_{n[-2:]} (partner function - unless the column is filled)')
            else:
                code = how.split(' ')[1].split(':')[0] if ' ' in how else how
                if any(x.split('-', 1)[1] == n for x in ns['RETIRED']):
                    bad.append((n, r['Label'], 'Leave empty',
                                'Taken out of the programs on 16.12.2026 (CCBJI): the "data line" fields of the old '
                                'address screen are discontinued in S/4HANA'))
                    continue
                bad.append((n, r['Label'], {'MULTI': 'Reshape', 'TEXT': 'Rename', 'TWO': 'Rename', 'OPEN': 'Rename'}
                            .get(code, 'Leave empty'), WHY.get(code, how)))
        # ---- the structure, as CHECK_COLS sees a file in LSMW layout: every part the file has data for
        # needs its key columns - from the file, or as fixed values of the selection screen. A key that
        # may be blank needs none. Any combination of parts is taken.
        # new contact persons (LCL_UL=>TAKE_CONTACTS): a file with a last name column and no contact
        # number - name, department and function are taken out of the file and each row's person is
        # created as a business partner, linked as contact person
        cont = {}
        if 'KNVK-PARNR' not in got.values() and ({'NAME1_01', 'KNVK-NAME1'} & set(got)):
            cont = {n: g for n, g in got.items()
                    if n in ('NAME1_01', 'KNVK-NAME1', 'NAMEV_01', 'KNVK-NAMEV', 'NAMEV')
                    or g in ('KNVK-ABTNR', 'KNVK-PAFKT')}
            got = {n: g for n, g in got.items() if n not in cont}
        names = set(got.values())
        data = {n for n in names if n != num and n not in allkeys}
        # a contact person without its number cannot be addressed
        if 'KNVK-PARNR' not in names:
            for n, g in got.items():
                if g.startswith('KNVK-'):
                    bad.append((n, next(r['Label'] for r in rs if (r['LSMW field'] or '').strip() == n),
                                'Leave empty', WHY['CONT']))
            data = {n for n in data if not n.startswith('KNVK-')}
        grps = {grp_of(n, side) for n in data} - {None}
        need = [k for g in sorted(grps) for k in keynames(g, side)]
        fixed = sorted({k for k in need if k not in names and k not in OPTKEY}) + sorted(pfix)
        # ---- a creation: what CHECK_COLS wants of a new record (LCL_DL=>COMPLETE) - name, search term,
        # country, language; the reconciliation account with company code data, the currency with
        # sales / purchasing data. An LSMW recording held these as constants; here they are fixed
        # values. An object without name and address columns extends an existing record (Change).
        create = (obj.startswith('CRT_') or 'XK01' in obj or 'XD01' in obj) \
            and any(n.startswith('ADRC-') for n in names)
        if create and not leo:
            b, sa = ('KNB1', 'KNVV') if side == 'C' else ('LFB1', 'LFM1')
            cneed = ['ADRC-NAME1', 'ADRC-SORT1', 'ADRC-COUNTRY', 'ADRC-LANGU']
            if grps & {'COMP', 'DUNN', 'WTAX'}:
                cneed.append(f'{b}-AKONT')
            if grps & {'SALE', 'PURC', 'PART'}:
                cneed.append(f'{sa}-WAERS')
            fixed += [n for n in cneed if n not in names and n not in fixed]
        nonum = num not in names
        isjp = any('IS-JP' in b[3] for b in bad)
        if leo:
            verdict = 'Out of scope - ORTEC LEO is decommissioned'
        elif isjp:
            verdict = 'Not supported - IS-JP invoice summary data'
        elif not data and cont:
            verdict = 'Runs as it is'
        elif not data:
            verdict = ('Not supported - contact persons without their number' if any(b[3] == WHY['CONT'] for b in bad)
                       else 'Needs changes - no column is read as a field' if bad
                       else 'Needs changes - key columns only: the LSMW recording itself made the change '
                            '(deleted a text, replaced a bank) - add the column of the field to change')
        else:
            parts = []
            if fixed:
                parts.append(f'needs {len(fixed)} fixed value(s)')
            if bad:
                parts.append(f'{len(bad)} column(s) are taken only when empty')
            if nonum:
                parts.append('creation only (no number column)')
            verdict = 'Runs as it is' if not parts else 'Runs - ' + '; '.join(parts)
        out_obj.append((sname, proj, sub, obj, len(rs), n_read, n_skip, len(bad), verdict, ', '.join(fixed)))
        for b in bad:
            out_col.append((sname, obj, sub) + b)

wb = openpyxl.Workbook()
ws = wb.active
ws.title = 'LSMW objects'
head = ['Side', 'LSMW project', 'Subproject', 'LSMW object', 'Columns', 'Read', 'Ignored (screen control)', 'Not read',
        'Verdict', 'Fixed values to give (FIELD=VALUE)']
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
    'Basis: the column names of the 65 LSMW objects (CCEJ_Dynamic_Upload_Field_Catalogue.xlsx), replayed through the heading logic AND the key-column rules of the programs.',
    'A file is in LSMW layout when row 1 holds the LSMW source field names (KUNNR, NAME1, ZTERM ...) and the data starts in row 2. It is uploaded like any other file - no switch (since 08.12.2026):',
    '  - an empty cell leaves the field as it is (as the LSMW did; #CLEAR empties a field); a column with no value in any row is ignored;',
    '  - fields of several parts may stand in one row (bank details next to company code data).',
    '"Fixed values": key columns the LSMW recording held as constants (distribution channel, division, company code ...). Give them on the selection screen, one FIELD=VALUE per line.',
    'A creation (new customer / supplier) also needs name, search term, country and language, the reconciliation account with company code data and the currency with sales / purchasing data - listed as fixed values where the file has no column for them. The account group of a new record is chosen on the selection screen. Whatever else the LSMW recording typed as a constant (payment terms, payment methods ...) is not in the field list: give it as a fixed value as well.',
    '"Taken only when empty": a column this program cannot post (see sheet 2). Empty in every row it is ignored; with a value the file is refused with the reason.',
    'Still to do for any old file: save .xls as .xlsx or as tab-separated text.',
    'Offline replay only - not run in SAP. Test each layout once with "Test run", with a real file.',
):
    ws3.append([line])
for w in (ws, ws2):
    for c in w[1]:
        c.font = Font(bold=True, color='FFFFFF')
        c.fill = PatternFill('solid', fgColor='1F4E79')
        c.alignment = Alignment(wrap_text=True, vertical='top')
    w.freeze_panes = 'A2'
for col, wd in zip('ABCDEFGHIJ', (10, 20, 16, 24, 9, 7, 12, 9, 60, 60)):
    ws.column_dimensions[col].width = wd
for col, wd in zip('ABCDEFG', (10, 24, 16, 26, 34, 16, 90)):
    ws2.column_dimensions[col].width = wd
ws3.column_dimensions['A'].width = 150
wb.save(os.path.join(ROOT, 'docs', 'ccej', 'CCBJI_LSMW_File_Compatibility.xlsx'))
c = collections.Counter((o[0], o[8].split(' - ')[0]) for o in out_obj)
for k, v in sorted(c.items()):
    print(v, k)
