"""How ZSD_MMS_SUCC_FACT_UPLD splits the lines of a SuccessFactors file - replayed.

    python3 -I tools/cipla/sim_mms_split.py <report_IPROMO file> [...]

The rule of FORM CONVERT_AL11_WA: a line is split at commas, "..." keeping
the commas of a value together; at '|' only when the line has no quotes
and more '|' than commas. Every data line must give the employee code in
column 1 and at least 42 columns. Exit code 1 if a line does not.
"""
import sys


def split(line):
    if '"' not in line and line.count('|') > line.count(','):
        return line.split('|')
    out, cell, quote = [], '', False
    for ch in line:
        if ch == '"':
            quote = not quote
        elif ch == ',' and not quote:
            out.append(cell)
            cell = ''
        else:
            cell += ch
    out.append(cell)
    return out


bad = 0
for path in sys.argv[1:]:
    lines = open(path, encoding='utf-8-sig', newline='').read().replace('\r\n', '\n').split('\n')
    rows = [l for l in lines[1:] if l.replace(',', '').replace('|', '').replace('"', '').strip()]
    for l in rows:
        v = [x.strip() for x in split(l)]
        prob = []
        if len(v) < 42:
            prob.append(f'{len(v)} columns')
        if not v[0] or ',' in v[0] or len(v[0]) > 20:
            prob.append('column 1 is not an employee code')
        if len(v) >= 26 and not v[25]:
            prob.append('no present postal code (data)')
        if prob:
            bad += any(not p.endswith('(data)') for p in prob)
            print(f'  {v[0][:20]:22} {"; ".join(prob)}')
    print(f'{path.split("/")[-1]}: {len(rows)} employee row(s) split')
sys.exit(1 if bad else 0)
