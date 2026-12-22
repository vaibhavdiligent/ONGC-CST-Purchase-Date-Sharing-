"""Nothing of one record survives into the next (CCBJI customer / supplier programs).

In ABAP a variable declared with DATA inside a loop is created once, not once
per pass: what one row wrote is still there on the next. That is how a
withholding tax type of one vendor reached the next at Cipla (CIMMRA
extension, work area not cleared between vendors), and why buffers of SAP's
own APIs have to be emptied between records. This audit checks, in
tools/ccej/bp_maint/*.abap:

  1. every DATA / FIELD-SYMBOLS declared inside a LOOP / WHILE / DO is, on
     every pass, cleared or filled before it can be read: a CLEAR / UNASSIGN
     at the level of the declaration, an unconditional assignment there, or
     it is filled by a call that always fills it;
  2. BUILD starts by clearing everything it keeps per record;
  3. every way out of POST empties SAP's buffers (DISCARD or RESET_BP);
  4. RUN clears the per-record result of the check after the save.

    python3 tools/ccej/audit_refresh.py
"""
import glob, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
fail = []

OPEN = re.compile(r'^(IF|CASE|DO|WHILE|TRY|LOOP|SELECT(?![^.]*\bINTO\s+(CORRESPONDING FIELDS OF\s+)?TABLE\b)(?!\s+SINGLE))\b', re.I)
SHUT = re.compile(r'^(ENDIF|ENDCASE|ENDDO|ENDWHILE|ENDTRY|ENDLOOP|ENDSELECT)\b', re.I)
LOOPS = ('LOOP', 'WHILE', 'DO')

# Declared in a loop and deliberately not reset there - each with its reason.
ALLOW = {
    # filled by LCL_VAL=>TO_INT on every pass: ER_VAL and EV_ERR are set first thing in the method
    ('row_key', 'lr_v'), ('row_key', 'lv_e'), ('gather', 'lr_n'), ('gather', 'lv_e'),
    ('compare', 'lr_new'), ('compare', 'lv_err'),
    # filled by LCL_CAT=>RESOLVE / LCL_SEL=>COMPLETE, whose EXPORTING parameters are cleared by the callee
    ('map_cols', 'ls_f'), ('map_cols', 'lv_err'),
    # TAXNUM_OF clears both before it reads
    ('build', 'lv_told'), ('build', 'lv_toldxl'),
}


def statements(text):
    """(line, statement) with comments removed and statements joined."""
    out, buf, start = [], '', 0
    for n, l in enumerate(text.split('\n'), 1):
        if l.lstrip().startswith('*'):
            continue
        l = re.sub(r'(?<![`|\'])\s"\s.*$', '', l)
        l = re.sub(r'^\s*".*$', '', l)
        if not l.strip():
            continue
        if not buf:
            start = n
        buf += ' ' + l.strip()
        # a statement ends with a period outside literals (good enough here: end of line)
        if buf.rstrip().endswith('.'):
            out.append((start, buf.strip()))
            buf = ''
    return out


def declared(stmt):
    names = []
    if re.match(r'(DATA|FIELD-SYMBOLS)\b', stmt, re.I) and not re.match(r'DATA\(', stmt, re.I):
        body = re.sub(r'^(DATA|FIELD-SYMBOLS):?\s*', '', stmt, flags=re.I)
        for part in body.rstrip('.').split(','):
            m = re.match(r'\s*(<?\w+>?)\s+(TYPE|LIKE)\b', part, re.I)
            if m:
                names.append(m.group(1).lower())
    return names


def resets(stmt, name):
    n = re.escape(name)
    if re.match(rf'(CLEAR|REFRESH|FREE|UNASSIGN):?\s[^.]*(?<![\w<-]){n}(?![\w>-])', stmt, re.I):
        return True
    if re.match(rf'{n}\s*=[^=]', stmt, re.I):                       # name = ...
        return True
    if re.match(rf'(ASSIGN\b.*\bTO\s+{n}\s*\.|GET REFERENCE OF .* INTO {n}\s*\.|CREATE DATA {n}\b)', stmt, re.I):
        # ASSIGN leaves the old assignment on failure only for the dynamic forms; with CASTING / component
        # the callers here test SY-SUBRC straight after
        return True
    if re.match(rf'SPLIT\b.*\bINTO\b.*(?<![\w<-]){n}(?![\w>-])', stmt, re.I):
        return True
    return False


for path in sorted(glob.glob(os.path.join(ROOT, 'tools/ccej/bp_maint/*.abap'))):
    text = open(path, encoding='utf-8').read()
    st = statements(text)
    method, stack = None, []          # stack of (keyword, index)
    for i, (ln, s) in enumerate(st):
        m = re.match(r'METHOD\s+([\w~]+)', s, re.I)
        if m:
            method, stack = m.group(1).lower(), []
            continue
        if re.match(r'ENDMETHOD', s, re.I):
            method = None
            continue
        if method is None:
            continue
        if SHUT.match(s):
            if stack:
                stack.pop()
            continue
        names = declared(s)
        if names and any(k in LOOPS for k, _ in stack):
            depth = len(stack)
            # the rest of the block the declaration stands in
            block, d = [], depth
            for j in range(i + 1, len(st)):
                t = st[j][1]
                if SHUT.match(t):
                    d -= 1
                    if d < depth:
                        break
                    continue
                if d == depth:
                    block.append(t)
                if OPEN.match(t):
                    d += 1
            for name in names:
                if (method, name) in ALLOW:
                    continue
                if not any(resets(t, name) for t in block):
                    fail.append(f'{os.path.basename(path)} line {ln}, method {method.upper()}: {name.upper()} is declared '
                                f'inside a loop and neither cleared nor filled on every pass - the value of the '
                                f'record before is still in it')
        if OPEN.match(s):
            stack.append((re.match(r'\w+', s).group(0).upper(), i))

SRC = '\n'.join(open(f, encoding='utf-8').read()
                for f in sorted(glob.glob(os.path.join(ROOT, 'tools/ccej/bp_maint/*.abap'))))


UL = re.search(r'CLASS lcl_ul IMPLEMENTATION\..*?\nENDCLASS\.', SRC, re.S).group(0)


def body(name):
    m = re.search(rf'\n  METHOD {name}\.\n(.*?)\n  ENDMETHOD\.', UL, re.S)
    return m.group(1) if m else ''


# 2. BUILD starts clean
b = body('build')
m = re.match(r'\s*CLEAR:\s*([^.]*)\.', b)
kept = {'es_ext', 'ev_guid', 'mt_line', 'mt_bk', 'mv_bknext', 'mt_bkused', 'mt_skip'}
if not m or not kept <= {x.strip().lower() for x in m.group(1).split(',')}:
    fail.append('BUILD does not start by clearing ES_EXT, EV_GUID, MT_LINE, MT_BK, MV_BKNEXT, MT_BKUSED and MT_SKIP - '
                'the lines and bank details IDs of the record before would be used again')
# what MAP_COLS keeps of a file is emptied when the next file's headings are read
if not re.match(r'\s*rv = abap_true\.\s*\n\s*CLEAR: mt_col, mv_act, mv_old, mt_empty\.', body('map_cols')):
    fail.append('MAP_COLS does not start by clearing MT_COL, MV_ACT, MV_OLD and MT_EMPTY - the columns of the file before stay')
# the COPY_FROM column of one file is not the next file's (22.12.2026)
if not re.search(r'\n\s*CLEAR mv_copy\.\s*\n', body('map_cols').split('LOOP AT it_head')[0]):
    fail.append('MAP_COLS does not clear MV_COPY before the headings are read - the COPY_FROM column of the file before '
                'would be read in a file that has none')
# the contact persons of a file are emptied when the next file is read
if not re.match(r'\s*rv = abap_true\.\s*\n\s*CLEAR: mt_cp, mv_cpgrp\.', body('take_contacts')):
    fail.append('TAKE_CONTACTS does not start by clearing MT_CP and MV_CPGRP - the contact persons of the file before stay')
if 'take_contacts( CHANGING ct_head = lt_head ct_rows = lt_rows )' not in body('run'):
    fail.append('RUN does not call TAKE_CONTACTS - MT_CP is never emptied and the contact columns are never read')
# LV_NB exists only in the branch of a real run: asked after it, a test run
# or a record with an exception reads the count of the record before
tail_ = body('run').split('" ---- the record\'s new contact persons, now that it is saved')
if len(tail_) != 2:
    fail.append('RUN: the step "the record\'s new contact persons" is not found - update this audit')
elif re.search(r'\blv_nb\b', tail_[1]):
    fail.append('RUN reads LV_NB after the branch that sets it - it holds the count of the record before '
                'in a test run; ask LT_BAD, which is cleared for every record')
# per contact person nothing of the one before
ac = body('add_contacts')
for stmt, why in (('CLEAR: lv_last, lv_first, lv_have, lv_n.', 'the name and the number found'),
                  ('CLEAR: lv_orgbp, lv_orggd.', "the record's partner"),
                  ('CLEAR ls_po.', 'the object the messages are logged with'),
                  ('CLEAR: ls_p, lv_pg.', 'the person and its GUID'),
                  ('CLEAR ls_x.', 'the relationship'),
                  ('CLEAR lr_rel.', 'the line of the relationship'),
                  ('CLEAR lt_attr.', 'department and function'),
                  ('CLEAR lt_seen.', 'the persons of the record before')):
    if stmt not in ac:
        fail.append(f'ADD_CONTACTS does not clear {why} for every contact person ({stmt})')
if not re.search(r'CLEAR lv_have\.\s*\n\s*SELECT SINGLE parnr FROM knvk', ac):
    fail.append('ADD_CONTACTS reads the contact number after the save without clearing it - a miss shows the number found before')
# class data of LCL_UL that BUILD or the row loop must reset
for cd in re.findall(r'CLASS-DATA\s+(\w+)\s+TYPE', re.search(r'CLASS lcl_ul DEFINITION.*?ENDCLASS\.', SRC, re.S).group(0)):
    cd = cd.lower()
    if cd in ('mo_log', 'mo_db', 'mt_col', 'mv_act', 'mv_old', 'mv_copy', 'mv_rep', 'mt_grp', 'mt_empty', 'mt_cp',
              'mv_cpgrp', 'mt_zero', 'mt_zsame'):
        continue                      # one per run: set in RUN / MAP_COLS / CHECK_COLS / TAKE_CONTACTS before the row loop
    if cd not in kept:
        fail.append(f'LCL_UL class data {cd.upper()} is neither per run nor cleared at the start of BUILD')
for per_run, where in (('mo_log', 'run'), ('mo_db', 'run'), ('mt_grp', 'run'), ('mt_col', 'map_cols'),
                       ('mv_act', 'map_cols'), ('mv_old', 'map_cols'), ('mv_rep', 'check_cols'),
                       ('mt_zero', 'map_cols'), ('mt_zsame', 'map_cols')):
    if not re.search(rf'(CLEAR:?[^.]*\b{per_run}\b|\b{per_run}\s*=)', body(where)):
        fail.append(f'{per_run.upper()} is not set afresh in {where.upper()} - a second upload would start with the first one\'s')

# 3. every way out of POST empties the buffers
p = body('post')
p = '\n'.join(re.sub(r'(?<![`|\'])\s"\s.*$', '', l) for l in p.split('\n') if not l.lstrip().startswith('"'))
API = re.compile(r"cl_md_bp_maintain=>\w+\(|CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'")
calls = [m.start() for m in API.finditer(p)]
if len(calls) < 3:
    fail.append('POST no longer validates, maintains and commits - update this audit')
last_return = 0
for m in re.finditer(r'\bRETURN\.', p):
    before = [c for c in calls if c < m.start()]
    # a reset before an earlier way out belongs to that way out
    since = max(before[-1] if before else 0, last_return)
    last_return = m.end()
    if not before:
        continue                                  # nothing was handed to SAP yet
    if not re.search(r'(discard\( \)\.|reset_bp\( \)\.)', p[since:m.start()]):
        line = p[:m.start()].count('\n') + 1
        fail.append(f'POST leaves at its line {line} without DISCARD / RESET_BP since the last call of the API - '
                    f'the next record would meet this one\'s leftovers in SAP\'s buffers')
# and the way out at the end: after the commit the buffers are reset
if not re.search(r"CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'[^.]*\.\s*\n\s*reset_bp\( \)\.", p):
    fail.append('POST does not reset SAP\'s buffers straight after the commit')
rb = body('reset_bp')
for fm in ("'BUP_MEMORY_CENTRAL_INIT'", "('CMD_EI_API')=>('INITIALIZE')", "('VMD_EI_API')=>('INITIALIZE')"):
    if fm not in rb:
        fail.append(f'RESET_BP does not call {fm} - SAP keeps that buffer from one record to the next')
if "CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'." not in body('discard') or 'reset_bp( ).' not in body('discard'):
    fail.append('DISCARD does not roll back through BAPI_TRANSACTION_ROLLBACK and reset the buffers')

# 4. RUN: the result of the check after the save is per record
if not re.search(r'DATA lt_bad TYPE tt_bad\.\s*\n\s*CLEAR lt_bad\.', body('run')):
    fail.append('RUN does not clear LT_BAD for every record - one record\'s "not taken over" would show on the next')

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print('clean - every variable declared in a loop is cleared or filled on every pass, BUILD starts clean, '
      'POST never leaves SAP\'s buffers filled, and the check after the save is per record')
