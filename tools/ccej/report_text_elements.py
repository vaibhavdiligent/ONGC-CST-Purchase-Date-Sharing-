"""The text elements of the two CCBJI programs, English and Japanese, as a sheet.

    python3 -I tools/ccej/report_text_elements.py

Writes docs/ccej/CCBJI_Text_Elements_EN_JA.xlsx from the texts in
gen_bp_maint.py - for maintaining them by hand where the programs are copied
into SE38 as source text (SE38 > Goto > Text elements for the English texts,
Goto > Translation or SE63 for the Japanese ones).
"""
import importlib.util, os
import openpyxl
from openpyxl.styles import Font, PatternFill, Alignment

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
spec = importlib.util.spec_from_file_location('gen', os.path.join(HERE, 'gen_bp_maint.py'))
gen = importlib.util.module_from_spec(spec)
spec.loader.exec_module(gen)

KIND = {'R': 'Title', 'I': 'Text symbol', 'S': 'Selection text'}
wb = openpyxl.Workbook()
first = True
for side in ('V', 'C'):
    v = gen.SIDES[side]
    ws = wb.active if first else wb.create_sheet()
    first = False
    ws.title = 'Supplier program' if side == 'V' else 'Customer program'
    ws.append([f"Program {v['PROGU']}   -   transaction {v['TCODE']}"])
    ws.append(['Kind', 'Key', 'English (original language)', 'Japanese (translation)', 'Length to reserve'])
    for typ, k, e, t in gen.texts(side):
        ws.append([KIND[typ], k, e, t, max(len(e), len(t))])
    ws.append(['Transaction text', v['TCODE'], v['TTEXT'], gen.JA_SIDE[side]['TTEXT'], 36])
    ws['A1'].font = Font(bold=True, size=12)
    for c in ws[2]:
        c.font = Font(bold=True, color='FFFFFF')
        c.fill = PatternFill('solid', fgColor='1F4E78')
    for col, w in zip('ABCDE', (16, 10, 78, 70, 16)):
        ws.column_dimensions[col].width = w
    for row in ws.iter_rows(min_row=3):
        for c in row:
            c.alignment = Alignment(vertical='top', wrap_text=True)
    ws.freeze_panes = 'A3'
ws = wb.create_sheet('Read me')
for line in (
    'Text elements of the CCBJI customer / supplier master programs, English and Japanese',
    '',
    'Where the programs are imported with abapGit the Japanese texts come with them (the .prog.xml files carry them).',
    'Where the source is copied into SE38 by hand, the text elements have to be maintained by hand:',
    '  1. Logon in English: SE38 > program > Goto > Text elements. Enter the title, the text symbols (tab "Text symbols")',
    '     and the selection texts (tab "Selection texts") from column C. Reserve the length of column E for a text symbol.',
    '     Activate.',
    '  2. Translation: in the text element editor Goto > Translation, target language JA - or transaction SE63 >',
    '     Short texts > ABAP texts (program texts) for the program. Enter column D. Save.',
    '  3. Transaction text: SE93 > transaction > Goto > Translation, or SE63.',
    '',
    'A text symbol that is not maintained does no harm: the program shows the English text it has in its source.',
    'The frame titles of the selection screen (text symbols 001 to 007) and the selection texts have no such fallback -',
    'without them the screen shows empty frames and the technical names (P_CRT, S_NUM ...).',
    '',
    'Not translated: the messages of the log (one per row of the file) and the names of the parts of a master record',
    '(General data, Bank details ...). They are English text in the program source.',
):
    ws.append([line])
ws.column_dimensions['A'].width = 130
out = os.path.join(ROOT, 'docs', 'ccej', 'CCBJI_Text_Elements_EN_JA.xlsx')
wb.save(out)
print('wrote', out)
