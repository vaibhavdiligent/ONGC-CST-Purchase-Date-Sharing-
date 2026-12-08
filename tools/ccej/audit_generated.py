"""The two CCEJ programs are generated - they must be exactly what the
generator makes from tools/ccej/bp_maint/*.abap.

A change made straight in src/#ccbji#rusdmdr_cust_bp_maint.prog.abap or
src/#ccbji#rummmdr_vend_bp_maint.prog.abap would be lost at the next generation, and a
change made only to the parts would never reach SAP.
"""
import importlib.util, os, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
spec = importlib.util.spec_from_file_location('gen', os.path.join(ROOT, 'tools', 'ccej', 'gen_bp_maint.py'))
gen = importlib.util.module_from_spec(spec)
spec.loader.exec_module(gen)

bad = []
for side, v in gen.SIDES.items():
    base = os.path.join(ROOT, 'src', v['FILE'])
    if open(base + '.prog.abap', encoding='utf-8').read() != gen.source(side):
        bad.append(f"{v['PROGU']}.prog.abap differs from the generator's output - edit the parts "
                   f"in tools/ccej/bp_maint and run tools/ccej/gen_bp_maint.py")
    if open(base + '.prog.xml', encoding='utf-8').read() != gen.xml(side):
        bad.append(f"{v['PROGU']}.prog.xml differs from the generator's output")
    tran = os.path.join(ROOT, 'src', gen.tran_file(side))
    if not os.path.exists(tran) or open(tran, encoding='utf-8').read() != gen.tran_xml(side):
        bad.append(f"{v['TCODE']}: {gen.tran_file(side)} differs from the generator's output")
# ---- the text elements (CCBJI, 09.12.2026: "logged in JA - translations are not maintained")
# Every text symbol the source uses - TEXT-nnn or 'literal'(nnn) - is in the text pool, with the
# literal's own text as the English text and with a Japanese translation; every selection-screen
# parameter has its selection text in both languages.
import re
for side, v in gen.SIDES.items():
    src = gen.source(side)
    code = '\n'.join(l for l in src.split('\n') if not l.lstrip().startswith(('*', '"')))
    pool = {k: (e, t) for typ, k, e, t in gen.texts(side) if typ == 'I'}
    sels = {k: (e, t) for typ, k, e, t in gen.texts(side) if typ == 'S'}
    for lit, k in re.findall(r"'((?:[^'\n]|'')*)'\((\d{3})\)", code):
        if k not in pool:
            bad.append(f"{v['PROGU']}: text symbol {k} ('{lit}') is used but not in the text pool - it cannot be translated")
        elif pool[k][0] != lit.replace("''", "'"):
            bad.append(f"{v['PROGU']}: text symbol {k} is '{pool[k][0]}' in the text pool but '{lit}' in the source")
    for k in set(re.findall(r"\bTEXT-(\d{3})\b", code, re.I)):
        if k not in pool:
            bad.append(f"{v['PROGU']}: TEXT-{k} is used but not in the text pool")
    for k, (e, t) in list(pool.items()) + list(sels.items()):
        if not t.strip() or t == e and not e.isascii():
            bad.append(f"{v['PROGU']}: text element {k} has no Japanese translation")
        if not re.search(r'[\u3040-\u30ff\u4e00-\u9fff]', t):
            bad.append(f"{v['PROGU']}: the Japanese text of {k} ('{t}') has no Japanese character")
    names = set(re.findall(r"^\s*(?:PARAMETERS:?|SELECT-OPTIONS:?)\s+(\w+)", code, re.M | re.I))
    names |= set(re.findall(r"^\s+(p_\w+|s_\w+)\s+(?:TYPE|FOR|RADIOBUTTON|AS CHECKBOX)", code, re.M | re.I))
    for n in sorted(names):
        if n.upper() not in sels:
            bad.append(f"{v['PROGU']}: selection-screen field {n.upper()} has no selection text")
if bad:
    print('\n'.join(bad))
    sys.exit(1)
print('clean - both CCEJ programs are exactly what the generator makes, and every text element of the '
      'screen has its English and its Japanese text')
