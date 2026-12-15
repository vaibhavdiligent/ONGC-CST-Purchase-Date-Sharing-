"""The texts of the list in English and Japanese, for review by CCBJI.

    python3 tools/ccej/report_texts_ja.py

Writes docs/ccej/CCBJI_List_Texts_EN_JA.xlsx from tools/ccej/texts_ja.json:
one row per text, in the order the programs have them. A text is a part of
a message as the program puts it together ({1} {2}: the values it inserts).
A correction goes into texts_ja.json (column "Japanese"), then
gen_bp_maint.py.
"""
import importlib.util, json, os, sys
import openpyxl
from openpyxl.styles import Alignment, Font, PatternFill

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)
import abap_texts                                                               # noqa: E402

spec = importlib.util.spec_from_file_location('gen', os.path.join(HERE, 'gen_bp_maint.py'))
gen = importlib.util.module_from_spec(spec)
spec.loader.exec_module(gen)
JA = json.load(open(os.path.join(HERE, 'texts_ja.json'), encoding='utf-8'))['ja']

rows, seen = [], set()
for side, who in (('C', 'Customer'), ('V', 'Supplier')):
    for kind, text in abap_texts.units(gen.source_en(side)):
        if text in JA and text not in seen:
            seen.add(text)
            rows.append((len(rows) + 1, text, JA[text]))

wb = openpyxl.Workbook()
ws = wb.active
ws.title = 'List texts EN-JA'
ws.append(['No.', 'English (in the program)', 'Japanese (logon language JA)', 'Correction by CCBJI'])
for c in ws[1]:
    c.font = Font(bold=True, color='FFFFFF')
    c.fill = PatternFill('solid', fgColor='1F4E78')
for r in rows:
    ws.append(list(r) + [''])
for row in ws.iter_rows(min_row=2):
    for c in row:
        c.alignment = Alignment(wrap_text=True, vertical='top')
for col, w in zip('ABCD', (6, 70, 70, 50)):
    ws.column_dimensions[col].width = w
ws.freeze_panes = 'A2'
n = wb.create_sheet('Read me')
for line in (
    'Texts of the result list of /CCBJI/RUSDMDR_CUST_BP_MAINT and /CCBJI/RUMMMDR_VEND_BP_MAINT: part names, row labels and messages.',
    'A user logged on in Japanese sees column C, every other logon language column B.',
    'A text is a part of a message as the program joins it; {1} {2} are the values it inserts (a number, a field name, a value of the file).',
    'A long message is made of several rows in sequence - read them together.',
    'The texts of SAP itself (lines starting "SAP:") come from SAP in the logon language and are not in this list.',
    'The Japanese texts were written by the development team, not by a native speaker: please review column C and write corrections in column D.',
):
    n.append([line])
n.column_dimensions['A'].width = 150
out = os.path.join(ROOT, 'docs', 'ccej', 'CCBJI_List_Texts_EN_JA.xlsx')
wb.save(out)
print(f'{len(rows)} texts written to {out}')
