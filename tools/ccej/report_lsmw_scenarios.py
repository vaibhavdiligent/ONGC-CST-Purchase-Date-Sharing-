"""The LSMW scenarios of the last two years against the CCBJI customer / supplier programs.

    python3 -I tools/ccej/report_lsmw_scenarios.py

Reads tools/ccej/lsmw_scenarios_mdm.json - the 86 "SAP MDM" rows of
LSMW_Scenarios_Consolidated_Last2Years_v1.2.xlsx (project, subproject,
object, recording, transaction, impacted or not, runs, last use) - and the
verdicts of docs/ccej/CCBJI_LSMW_File_Compatibility.xlsx (written by
report_lsmw_files.py from the programs' own logic), and writes
docs/ccej/CCBJI_LSMW_Scenario_Coverage.xlsx: one row per scenario.
"""
import collections, json, os
import openpyxl
from openpyxl.styles import Font, PatternFill, Alignment

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
SC = json.load(open(os.path.join(ROOT, 'tools', 'ccej', 'lsmw_scenarios_mdm.json'), encoding='utf-8'))
wb = openpyxl.load_workbook(os.path.join(ROOT, 'docs', 'ccej', 'CCBJI_LSMW_File_Compatibility.xlsx'),
                            read_only=True, data_only=True)
comp, cols = {}, collections.defaultdict(list)
for r in list(wb['LSMW objects'].iter_rows(values_only=True))[1:]:
    if r[0]:
        comp[(r[1], r[2], r[3])] = r
for r in list(wb['Columns not read'].iter_rows(values_only=True))[1:]:
    if r[0]:
        cols[(r[1], r[2])].append(r)

# scenarios the LSMW field list (65 objects) does not have
OWN = {'UPD_RSK_CLS': ('Customer', 'Covered - file needs changes',
                       'Credit management (UKM_BP, risk class): field UKMBP_CMS-RISK_CLASS of the customer program '
                       'since 14.12.2026 - written after the save through the credit management classes, for a '
                       'partner that has credit data (role UKM000). To be tested in the system before use',
                       'The file names the business partner (column BP): name the customer in a column KUNNR '
                       'instead; column RISK_CLASS is read as it is')}
# said in addition to what the replay finds
ALSO = {'XD02_LFB1A': 'Replayed from the field mapping sent on 08.12.2026 (structure XK02_LFB1A)',
        'CRT_VEND': 'Supplier half (structure XK01_WD) replayed from the field mapping sent on 08.12.2026. The customer '
                    'half (XD01_WD) is a file of its own for the customer program - its field mapping was not sent',
        'BIG_XK01_VENGEN': 'The contact person of a row (NAME1_01, NAMEV_01, ABTNR_01, PAFKT_01) is created as a business '
                           'partner of its own (person, internal number) and linked by the relationship "has contact '
                           'person", after the supplier is saved - built 09.12.2026 on the settings confirmed that day, '
                           'to be tested in the system before use',
        'XD02_CRT_VISIT': 'Each row creates a contact person of the customer: NAME1_01 as its last name, NAMEV_01 as its '
                          'first name - a business partner of its own (person, internal number), linked by the '
                          'relationship "has contact person". A row needs NAME1_01. Built 09.12.2026, to be tested in '
                          'the system before use'}
PROG = {'Customer': '/CCBJI/RUSDMDR_CUST_BP_MAINT', 'Vendor': '/CCBJI/RUMMMDR_VEND_BP_MAINT', 'Both': 'both programs'}
ORDER = ['Covered - runs as it is', 'Covered - with fixed values / empty columns', 'Covered - file needs changes',
         'Not covered', 'Out of scope (LEO decommissioned)', 'Not impacted (stays LSMW)']
rows = []
for d in SC:
    k = (d['Project'], d['Subproject'], d['Object (Scenario)'])
    runs = int(d['No. of Executions'] or 0)
    side = prog = fixed = ''
    if d['T/F'] == 'True':
        cat, verdict = ORDER[5], 'Not impacted'
        why, todo, prog = f"Transaction stays in S/4HANA ({d['Transaction(s)']}) - the LSMW object continues", 'None', '-'
    elif k in comp:
        c = comp[k]
        side, verdict, fixed = c[0], c[8], c[9] or ''
        why = '; '.join(f'{x[3]} ({x[4]}): {x[6]}' for x in cols[(k[2], k[1])]) or 'Every column is read as the LSMW posted it'
        if k[2] in ALSO:
            why += '. ' + ALSO[k[2]]
        if verdict.startswith('Out of scope'):
            cat = ORDER[4]
            todo = ('None - the scenario list itself marks LEO as decommissioned (SAP WM row). The object ran until '
                    f"{d['Last Used']}: confirm with the business that it ends with ECC")
        elif verdict.startswith('Not supported'):
            cat, todo = ORDER[3], 'Decision needed - see detail'
        elif verdict == 'Runs as it is':
            cat, todo = ORDER[0], 'None - upload the file as it is'
        elif verdict.startswith('Runs'):
            cat = ORDER[1]
            todo = 'Upload the file' + (f' with the fixed values {fixed}' if fixed else '') + \
                   ('; the columns in the detail must be empty, or be changed as said' if cols[(k[2], k[1])] else '')
        else:
            cat, todo = ORDER[2], 'Change the file as the detail says'
        prog = PROG[side]
    else:
        side, verdict, why, todo = OWN[k[2]]
        cat = ORDER[3] if verdict == 'Not covered' else ORDER[2]
        prog = PROG[side]
    rows.append([d['Project'], d['Subproject'], d['Object (Scenario)'], d['Recording(s)'], d['Transaction(s)'],
                 runs, d['Last Used'], prog, cat, verdict, why, todo])
rows.sort(key=lambda r: (ORDER.index(r[8]), -r[5]))

out = openpyxl.Workbook()
ws = out.active
ws.title = 'Scenario coverage'
ws.append(['LSMW project', 'Subproject', 'LSMW object', 'Recording', 'ECC transaction', 'Runs (2 yrs)', 'Last used',
           'CCBJI program', 'Coverage', 'Verdict', 'Detail', 'What to do'])
FILL = dict(zip(ORDER, ('C6EFCE', 'E2EFDA', 'FFEB9C', 'FFC7CE', 'D9D9D9', 'EDEDED')))
for r in rows:
    ws.append(r)
    ws.cell(ws.max_row, 9).fill = PatternFill('solid', fgColor=FILL[r[8]])
for c in ws[1]:
    c.font = Font(bold=True, color='FFFFFF')
    c.fill = PatternFill('solid', fgColor='1F4E78')
for col, w in zip('ABCDEFGHIJKL', (18, 14, 18, 18, 14, 10, 11, 30, 34, 44, 70, 70)):
    ws.column_dimensions[col].width = w
for row in ws.iter_rows(min_row=2):
    for c in row:
        c.alignment = Alignment(wrap_text=True, vertical='top')
ws.freeze_panes = 'A2'
ws.auto_filter.ref = ws.dimensions
s2 = out.create_sheet('Summary')
cnt, run = collections.Counter(r[8] for r in rows), collections.Counter()
for r in rows:
    run[r[8]] += r[5]
for line in (['Source', 'LSMW_Scenarios_Consolidated_Last2Years_v1.2.xlsx - sheet "LSMW Scenarios", SAP Module = SAP MDM (86 scenarios)'],
             ['Basis', 'Column names of each LSMW object replayed through the heading logic and the key-column rules of the two '
                       'programs. Offline replay - not run in SAP; test each layout once with a real file and "Test run".'],
             [], ['Coverage', 'Scenarios', 'Runs in 2 years']):
    s2.append(line)
for k in ORDER:
    s2.append([k, cnt[k], run[k]])
s2.column_dimensions['A'].width = 44
s2.column_dimensions['B'].width = 110
out.save(os.path.join(ROOT, 'docs', 'ccej', 'CCBJI_LSMW_Scenario_Coverage.xlsx'))
for k in ORDER:
    print(str(cnt[k]).rjust(3), str(run[k]).rjust(6), k)
