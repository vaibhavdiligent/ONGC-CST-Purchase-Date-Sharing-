"""A table filled for one record must be emptied before the next record.

The error this guards against (Cipla, ZFI_CIMMRA_VENDOR_CREATE, 07.12.2026,
file CIM_VEND_CRTQA1243_1228 with two vendors): inside the loop over the
records of a file a table is filled with APPEND and handed to the posting
call - and never emptied in that loop. The first record posts; the second
goes to SAP with the first record's lines and its own (there: the same
withholding tax type twice), and is refused. One record per file never shows
it. The same in ZFI_CIMMRA_EMPVEND_UPD (fax numbers).

Checked in every source under src/: for each outermost LOOP / DO / WHILE of
a routine, every table that is

  - filled in the loop (APPEND ... TO t, INSERT ... INTO TABLE t), and
  - handed to a call in the loop (CALL FUNCTION, method call, PERFORM),

must also be emptied or newly assigned in that loop (CLEAR, REFRESH, FREE,
t = ..., SPLIT ... INTO TABLE t, SELECT ... INTO TABLE t). A table that is
meant to collect over all records (a log, the result list) is named in KEEP
with the reason.

    python3 tools/audit_row_refresh.py
"""
import glob, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

# (source, table): why it may collect over the records of the loop.
KEEP = {
}


def strip(text):
    """Comment lines and end-of-line comments out; literals blanked."""
    out = []
    for line in text.split('\n'):
        if line.lstrip().startswith('*'):
            out.append('')
            continue
        res, i, n = [], 0, len(line)
        while i < n:
            c = line[i]
            if c in "'`|":
                j = line.find(c, i + 1)
                while c == "'" and j != -1 and j + 1 < n and line[j + 1] == "'":
                    j = line.find(c, j + 2)
                if j == -1:
                    j = n - 1
                res.append(c + ' ' * (j - i - 1) + c)
                i = j + 1
                continue
            if c == '"':
                break
            res.append(c)
            i += 1
        out.append(''.join(res))
    return '\n'.join(out).lower()


OPEN = re.compile(r'^(loop\b|do\b|while\b)')
CLOSE = re.compile(r'^(endloop|enddo|endwhile)\b')
NAME = r'[a-z_][a-z0-9_]*'


def loops(code):
    """Statements of each outermost loop: [(first line, [statement, ...])]."""
    found, depth, cur, start = [], 0, None, 0
    line = 1
    for raw in code.split('.'):
        st = ' '.join(raw.split())
        here = line + raw[:len(raw) - len(raw.lstrip())].count('\n')
        line += raw.count('\n')
        if not st:
            continue
        if OPEN.match(st):
            if depth == 0:
                cur, start = [], here
            depth += 1
        elif CLOSE.match(st):
            depth -= 1
            if depth == 0 and cur is not None:
                found.append((start, cur))
                cur = None
            continue
        if depth > 0 and cur is not None:
            cur.append(st)
    return found


def check(path):
    code = strip(open(path, encoding='utf-8', errors='replace').read())
    name = os.path.basename(path)
    bad = []
    for start, sts in loops(code):
        filled, handed, emptied = set(), set(), set()
        for st in sts:
            m = re.match(rf'append\b.*\bto ({NAME})$', st)
            if m:
                filled.add(m.group(1))
            m = re.match(rf'insert\b.*\binto table ({NAME})$', st)
            if m:
                filled.add(m.group(1))
            if re.match(r'(clear|refresh|free)\b', st):
                emptied |= set(re.findall(NAME, st))
            m = re.match(rf'({NAME})(\[\])? = ', st)
            if m:
                emptied.add(m.group(1))
            for m in re.finditer(rf'\binto table (?:@?)({NAME})', st):
                if not st.startswith('insert'):
                    emptied.add(m.group(1))
            is_call = (st.startswith('call function') or st.startswith('call method')
                       or st.startswith('perform') or re.search(r'[=-]>\s*[a-z_0-9]+\(', st))
            if is_call:
                if st.startswith('perform'):
                    handed |= set(re.findall(NAME, st.split(' ', 2)[2] if st.count(' ') > 1 else ''))
                else:
                    handed |= set(re.findall(rf'= ({NAME})\b(?![-(\[])', st))
        for t in sorted(filled & handed - emptied):
            if (name, t) not in KEEP:
                bad.append(f'{name} line {start}: table {t.upper()} is filled in this loop and handed to a call, '
                           f'but never emptied in it - the next record gets the lines of the one before')
    return bad


def main():
    files = sorted(glob.glob(os.path.join(ROOT, 'src', '*.abap')))
    fail = []
    for f in files:
        fail += check(f)
    if fail:
        print(f'{len(fail)} problem(s):')
        for f in fail:
            print('  -', f)
        sys.exit(1)
    print(f'clean - in {len(files)} sources every table filled per record and handed to a call '
          f'is emptied in its loop ({len(KEEP)} collecting tables named)')


if __name__ == '__main__':
    main()
