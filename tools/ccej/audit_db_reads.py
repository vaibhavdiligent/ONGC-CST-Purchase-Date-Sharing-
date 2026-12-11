"""A table that cannot be read must never look like a record that does not exist.

CCBJI, 09.12.2026: customer 0M41000460 was in KNA1 and the upload said
"0M41000460 does not exist - choose Create to create it". LCL_DB=>LOAD_TAB
handed the numbers of the file to the database as a table of STRING in
FOR ALL ENTRIES, inside a dynamic WHERE condition. FOR ALL ENTRIES compares
only with a component that is compatible with the column; a STRING is not
compatible with a CHAR 10 number. Written statically the syntax check refuses
that; in a dynamic condition it is an exception at run time - and the
exception was caught without a word. Nothing was loaded, for any record, and
the next step took every record for a new one. A download left every cell of
the general, company code and sales data empty for the same reason.

The syntax check and abaplint see none of this: the condition is a string.
So the rules are checked here, on the source both programs are generated
from:

  1. no FOR ALL ENTRIES together with a dynamic WHERE condition;
  2. a table named in a dynamic condition (@LT_...) is a RANGE of a typed
     field in the method that builds the condition - never a table of
     STRING - and the statement is skipped while that table is empty (an
     empty selection table selects everything);
  3. no table used after FOR ALL ENTRIES IN is a table of STRING;
  4. in LCL_DB every CATCH puts its reason into MT_ERR - no read fails in
     silence;
  5. whoever creates an LCL_DB asks it for its errors before using it;
  6. in the whole program no CATCH passes without a word: its handler puts
     the reason where the user sees it (LCL_NOTE, MT_ERR, the log, an error
     of the record or of the value) - or it is one of the few named below,
     each with the reason why nothing is lost there. The same failing read
     had been repaired where it was reported; five more handlers that said
     nothing were still in the program (bp_ext, ind_map, the check-table
     read, the three buffer resets) - 09.12.2026.

    python3 tools/ccej/audit_db_reads.py
"""
import glob, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
fail = []


def code(text):
    """The source without comment lines and without end-of-line comments."""
    out = []
    for l in text.split('\n'):
        if l.lstrip().startswith('*') or l.lstrip().startswith('"'):
            out.append('')
            continue
        out.append(re.sub(r'(?<![`|\'])\s"\s.*$', '', l))
    return '\n'.join(out)


def methods(text):
    for m in re.finditer(r'\n  METHOD ([\w~]+)\.\n(.*?)\n  ENDMETHOD\.', text, re.S):
        yield m.group(1), m.group(2)


for path in sorted(glob.glob(os.path.join(ROOT, 'tools/ccej/bp_maint/*.abap'))):
    name = os.path.basename(path)
    src = code(open(path, encoding='utf-8').read())
    for meth, body in methods(src):
        stmts = [s.strip() for s in re.split(r'\.\s*\n', body)]
        # the variables that hold a dynamic condition
        dyn = set(re.findall(r'WHERE \((\w+)\)', body))
        for st in stmts:
            if not re.match(r'SELECT\b', st):
                continue
            fae = re.search(r'FOR ALL ENTRIES IN @?(\w+)', st)
            cond = re.search(r'WHERE \((\w+)\)', st)
            # 1
            if fae and cond:
                fail.append(f'{name}, {meth.upper()}: FOR ALL ENTRIES with the dynamic condition ({cond.group(1)}) - '
                            f'a component that does not fit the column is only found at run time; use a typed '
                            f'selection table and IN')
            # 3
            if fae:
                t = fae.group(1)
                d = re.search(rf'DATA\(?\s*{t}\)?\s+(?:TYPE|=)[^.]*', body)
                if d and re.search(r'\bstring(_table)?\b', d.group(0), re.I):
                    fail.append(f'{name}, {meth.upper()}: FOR ALL ENTRIES IN {t.upper()}, a table of STRING - '
                                f'not compatible with a table column')
        # 2
        for v in dyn:
            m = re.search(rf'{v}\)?\s*=\s*([^.\n]*(?:\n[^.\n]*)*?)\.\s*\n', body)
            text_ = m.group(1) if m else ''
            for t in re.findall(r'@(LT_\w+)', text_, re.I):
                d = re.search(rf'DATA {t}\s+TYPE\s+([^.]*)\.', body, re.I)
                if not d:
                    fail.append(f'{name}, {meth.upper()}: the dynamic condition names {t.upper()}, which is not '
                                f'declared in the method - its type cannot be checked')
                    continue
                if not re.match(r'RANGE OF\s+\S+', d.group(1), re.I) or re.search(r'RANGE OF\s+string', d.group(1), re.I):
                    fail.append(f'{name}, {meth.upper()}: {t.upper()} of the dynamic condition is '
                                f'"{d.group(1).strip()}" - it must be a RANGE OF the typed field')
                if not re.search(rf'IF {t} IS INITIAL\.\s*\n\s*CONTINUE\.', body, re.I) \
                   and not re.search(rf'IF {t} IS INITIAL\.\s*\n\s*RETURN\.', body, re.I):
                    fail.append(f'{name}, {meth.upper()}: the read with {t.upper()} is not skipped while it is '
                                f'empty - an empty selection table selects every record of the table')

# 4 - LCL_DB
DATA = code(open(os.path.join(ROOT, 'tools/ccej/bp_maint/40_data.abap'), encoding='utf-8').read())
m = re.search(r'CLASS lcl_db IMPLEMENTATION\.(.*?)\nENDCLASS\.', DATA, re.S)
if not m:
    fail.append('40_data.abap has no LCL_DB any more - update this audit')
else:
    for meth, body in methods(m.group(1)):
        for c in re.finditer(r'\n\s*CATCH ([^.]*)\.(.*?)(?=\n\s*(?:CATCH|ENDTRY)\b)', body, re.S):
            if 'TO mt_err' not in c.group(2):
                fail.append(f'LCL_DB=>{meth.upper()}: CATCH {c.group(1).strip()} does not put the reason into '
                            f'MT_ERR - a read that fails looks like a record that does not exist')
    if not re.search(r'METHOD errors\.\s*\n\s*rt = mt_err\.', m.group(1)):
        fail.append('LCL_DB=>ERRORS does not hand back MT_ERR')

# 5 - every LCL_DB is asked for its errors
for path in sorted(glob.glob(os.path.join(ROOT, 'tools/ccej/bp_maint/*.abap'))):
    name = os.path.basename(path)
    lines = code(open(path, encoding='utf-8').read()).split('\n')
    for i, l in enumerate(lines):
        mm = re.search(r'(\w+) = NEW lcl_db\(|DATA\((\w+)\) = NEW lcl_db\(', l)
        if not mm:
            continue
        var = mm.group(1) or mm.group(2)
        nxt = '\n'.join(lines[i + 1:i + 8])
        if f'{var}->errors( )' not in nxt:
            fail.append(f'{name} line {i + 1}: {var.upper()} is used without asking {var.upper()}->ERRORS( ) first')

# 6 - no handler anywhere says nothing
LOUD = re.compile(r'lcl_note=>add\(|lv_why\s*=|TO mt_err|mv_note\s*=|ev_err\s*=|cv_err\s*=|lv_err\s*=|mo_log->add\(|TO mt_skip|'
                  r'TO et_unknown|\bskip\(|\bMESSAGE\b|\bRAISE\b|log->add\(|\badd\( EXPORTING|\brv\s*=\s*\||ev_\w+\s*=\s*\|', re.I)
# method, exception -> why nothing is lost there
QUIET_OK = {
    ('to_dec', 'cx_sy_conversion_error'): 'hands back 0; the caller has checked the text is a number',
    ('to_time', 'cx_sy_conversion_error'): 'hands back no time; the caller refuses the value ("is not a time")',
    ('new_data', 'cx_sy_create_data_error'): 'the value is kept as text instead',
    ('to_int', 'cx_sy_dyn_call_illegal_func'): 'a field without a conversion exit: the value is taken as it is',
    ('to_ext', 'cx_sy_dyn_call_error'): 'the stored value is written unconverted, not left out',
    ('show', 'cx_salv_not_found'): 'a column heading of the result list only',
    ('add_contacts', 'cx_uuid_error'): 'the empty GUID is an error of that contact in the next statement',
}
n_catch = 0
for path in sorted(glob.glob(os.path.join(ROOT, 'tools/ccej/bp_maint/*.abap'))):
    name = os.path.basename(path)
    lines = code(open(path, encoding='utf-8').read()).split('\n')
    meth = ''
    for i, l in enumerate(lines):
        t = l.strip()
        mm = re.match(r'METHOD ([\w~]+)\.', t)
        if mm:
            meth = mm.group(1)
        if not re.match(r'CATCH\b', t):
            continue
        n_catch += 1
        head = t
        j = i
        while not head.rstrip().endswith('.') and j + 1 < len(lines):
            j += 1
            head += ' ' + lines[j].strip()
        body, depth, j = [], 0, j + 1
        while j < len(lines):
            u = lines[j].strip()
            if re.match(r'TRY\.', u):
                depth += 1
            if depth == 0 and re.match(r'(CATCH\b|ENDTRY\.|CLEANUP\b)', u):
                break
            if re.match(r'ENDTRY\.', u):
                depth -= 1
            body.append(u)
            j += 1
        if LOUD.search(head + ' ' + ' '.join(body)):
            continue
        exc = re.sub(r'\s*##\w+', '', re.sub(r'\s+INTO\s+.*$', '', head[5:].rstrip('.'))).strip().lower()
        if not all((meth.lower(), e) in QUIET_OK for e in exc.split()):
            fail.append(f'{name} line {i + 1}, {meth.upper()}: CATCH {exc} passes without a word - put the reason '
                        f'into LCL_NOTE, the log or the record\'s error, so a failure is never taken for "nothing there"')

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print(f'clean - no FOR ALL ENTRIES in a dynamic condition, every table of a dynamic condition is a typed '
      f'selection table and never empty, no read of LCL_DB fails in silence, every LCL_DB is asked for its errors, '
      f'and none of the {n_catch} CATCH handlers of the program passes without a word')
