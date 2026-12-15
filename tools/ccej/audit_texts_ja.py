"""The Japanese texts of the CCBJI programs are complete and arrive in the programs.

CCBJI, M4R, 15.12.2026: logged on in Japanese, the headings of the list were
Japanese and everything in it English - part names, "new (row 2)", every
message. The texts are in tools/ccej/texts_ja.json by their English text;
gen_bp_maint.py puts them beside the English (abap_texts.apply). This audit
holds that

  - every text of the programs a user reads has a Japanese text, or is named
    under "ignore" (a file extension, a sheet name the reader looks for);
  - a Japanese text has the placeholders of its English text, no more, no
    less, and no entry of the table is left without a text in the programs;
  - the generated programs are plain ASCII (they are copied by hand as well),
    no line is longer than ABAP takes, LCL_T is read before its first use,
    and what cannot be decoded switches the list to English.

    python3 tools/ccej/audit_texts_ja.py
"""
import importlib.util, json, os, re, sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)
import abap_texts                                                               # noqa: E402

spec = importlib.util.spec_from_file_location('gen', os.path.join(HERE, 'gen_bp_maint.py'))
gen = importlib.util.module_from_spec(spec)
spec.loader.exec_module(gen)
T = json.load(open(os.path.join(HERE, 'texts_ja.json'), encoding='utf-8'))
JA, IGNORE = T['ja'], set(T.get('ignore', ()))
fail = []

used = set()
for side in ('C', 'V'):
    name = gen.SIDES[side]['PROGU']
    en = gen.source_en(side)
    for kind, text in abap_texts.units(en):
        if text in IGNORE:
            continue
        if text not in JA:
            fail.append(f'{name}: no Japanese text for "{text}" - add it to tools/ccej/texts_ja.json '
                        '(or to "ignore" if no user reads it)')
        else:
            used.add(text)
    out = gen.source(side)
    bad = [c for c in out if ord(c) > 127]
    if bad:
        fail.append(f'{name}: the generated program is not plain ASCII ({len(bad)} characters, first "{bad[0]}")')
    long = [n + 1 for n, l in enumerate(out.split('\n')) if len(l) > abap_texts.MAXLINE]
    if long:
        fail.append(f'{name}: line {long[0]} is longer than {abap_texts.MAXLINE} characters')
    d = out.find('CLASS lcl_t DEFINITION')
    mu = re.search(r'^(?!\*)[^"\n]*lcl_t=>', out, re.M)
    u = mu.start() if mu else -1
    if d < 0 or u < 0 or d > u:
        fail.append(f'{name}: LCL_T is not defined before its first use')
    n_ja = len(re.findall(r'lcl_t=>ja = abap_true', out))
    n_txt = sum(1 for nd in abap_texts.walk(abap_texts.parse(en))
                if abap_texts.is_text(nd) and abap_texts.canon(nd) in JA)
    if n_ja < n_txt:
        fail.append(f'{name}: {n_txt} texts have a Japanese text, {n_ja} carry it in the program')
    pieces = re.findall(r'^\s+a\( `', out, re.M)
    m = re.search(r'IF lines\( mt \) <> (\d+)\.\s*ja = abap_false\.', out)
    if not m or int(m.group(1)) != len(pieces):
        fail.append(f'{name}: a Japanese text that cannot be decoded does not switch the list to English '
                    f'(the count of texts is not checked against the {len(pieces)} loaded)')
    if "ja = xsdbool( sy-langu = 'J' )." not in out:
        fail.append(f'{name}: the Japanese texts are not tied to the logon language')

for text, ja in JA.items():
    if sorted(re.findall(r'\{(\d+)\}', text)) != sorted(re.findall(r'\{(\d+)\}', ja)):
        fail.append(f'the Japanese text of "{text}" does not have the same placeholders')
    if not ja.strip():
        fail.append(f'the Japanese text of "{text}" is empty')
    if text not in used:
        fail.append(f'"{text}" is in texts_ja.json but no longer a text of the programs - remove it')

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail[:40]:
        print('  -', f)
    sys.exit(1)
print(f'clean - {len(used)} texts of the CCBJI programs have their Japanese text, the placeholders agree, '
      'the generated programs are plain ASCII with no line too long, and LCL_T falls back to English as a whole')
