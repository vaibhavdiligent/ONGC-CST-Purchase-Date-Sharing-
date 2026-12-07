"""What one record fills must be empty before the next record.

The error this guards against (Cipla, ZFI_CIMMRA_VENDOR_CREATE, 07.12.2026,
file CIM_VEND_CRTQA1243_1228 with two vendors): inside the loop over the
records of a file a table is filled with APPEND and handed to the posting
call - and never emptied in that loop. The first record posts; the second
goes to SAP with the first record's lines and its own (there: the same
withholding tax type twice), and is refused. One record per file never shows
it. The same in ZFI_CIMMRA_EMPVEND_UPD (fax numbers, purchasing data).

Two checks, on every outermost LOOP / DO / WHILE of a routine:

1. Tables - in every source under src/. A table that is filled in the loop
   (APPEND ... TO t, INSERT ... INTO TABLE t) and handed to a call in the
   loop (CALL FUNCTION, method call, PERFORM) must be emptied or newly
   assigned in that loop.

2. Work areas and variables - in the master data programs (MASTER below).
   A work area or variable that is handed on in the loop (to a call, to a
   table with APPEND / INSERT, to the database with MODIFY / INSERT /
   UPDATE ... FROM) and is filled in the loop only under a condition -

     - a component or the whole of it assigned inside an IF / CASE branch
       the hand-over is not part of, or
     - read with READ TABLE ... INTO / SELECT SINGLE ... INTO without the
       hand-over standing under "IF sy-subrc = 0" (or the miss leaving the
       record with CONTINUE / RETURN / EXIT)

   must be cleared in the loop or assigned as a whole on the way to every
   hand-over. Otherwise a record for which the condition does not hold
   keeps the value of the record before.

A table or variable that is meant to live over the records of the loop is
named in KEEP with the reason.

    python3 tools/audit_row_refresh.py            # the audit
    python3 tools/audit_row_refresh.py --all      # check 2 on every source (to look, not to pass)
"""
import glob, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

# Sources check 2 runs on: the programs that create or change master data
# record by record.
MASTER = ('zfi_cimmra_', 'zfi_emp_upld', 'zfi_vend_honc', 'zmms_bp_', 'zsd_mms_', 'zsd_doc_shp_to_create',
          'zsds_cust_tmpl_download', '#ccbji#')

# (source, name): why it may keep its value over the records of the loop.
KEEP = {
    ('zmms_bp_mass_upload.prog.abap', 'lv_bp'):
        'the loop runs over the tax number columns of one row; the partner is looked up once for that row',
    ('zsds_cust_tmpl_download.prog.abap', 'lv_tnth'):
        'counts the tax category columns of one row; the loop runs over the columns, not over records',
    ('#ccbji#rummmdr_vend_bp_maint.prog.abap', 'ls_f'):
        'every name in LT_NAMES was taken from LT_ALL just above - the read cannot miss',
    ('#ccbji#rusdmdr_cust_bp_maint.prog.abap', 'ls_f'):
        'every name in LT_NAMES was taken from LT_ALL just above - the read cannot miss',
}


def strip(text):
    """Comments out, literals blanked, lower case; line numbers kept.

    A string template may run over several lines inside an embedded
    expression ( |{ COND string( WHEN a THEN 'x'
                                  ELSE 'y' ) }| ), and that expression may
    hold literals and templates of its own - read as a stack of states.
    """
    out, stack, i, n = [], ['code'], 0, len(text)
    bol = True                      # at the beginning of a line
    while i < n:
        c = text[i]
        st = stack[-1]
        if c == '\n':
            out.append(c)
            bol = True
            i += 1
            continue
        if st in ('code', 'expr'):
            if bol and c == '*' and st == 'code':
                j = text.find('\n', i)
                i = n if j == -1 else j
                continue
            if c == '"':
                j = text.find('\n', i)
                i = n if j == -1 else j
                continue
            if c == "'" or c == '`':
                j = i + 1
                while j < n and text[j] != '\n':
                    if text[j] == c:
                        if j + 1 < n and text[j + 1] == c:
                            j += 2
                            continue
                        break
                    j += 1
                closed = j < n and text[j] == c
                out.append(c + ' ' * (j - i - 1) + (c if closed else ''))
                i = j + 1 if closed else j
                bol = False
                continue
            if c == '|':
                stack.append('tmpl')
                out.append(c)
            elif c == '}' and st == 'expr':
                stack.pop()
                out.append(' ')
            else:
                out.append(c)
        else:                       # inside a string template
            if c == '\\' and i + 1 < n:
                out.append('  ')
                i += 2
                bol = False
                continue
            if c == '|':
                stack.pop()
                out.append(c)
            elif c == '{':
                stack.append('expr')
                out.append(' ')
            else:
                out.append(' ')
        if c not in ' \t':
            bol = False
        i += 1
    return ''.join(out).lower()


NAME = r'[a-z_][a-z0-9_]*'
REF = NAME + r'(?:-[a-z0-9_]+)*(?:\[\])?'
OPENERS = {'if': 'endif', 'case': 'endcase', 'try': 'endtry', 'loop': 'endloop', 'do': 'enddo',
           'while': 'endwhile'}
CLOSERS = set(OPENERS.values())
BRANCH = {'elseif', 'else', 'when', 'catch', 'cleanup'}
ROUTINE = {'form', 'endform', 'method', 'endmethod', 'function', 'endfunction', 'module', 'endmodule',
           'start-of-selection', 'end-of-selection', 'initialization', 'class', 'endclass',
           'at selection-screen', 'top-of-page'}
LEAVES = re.compile(r'^(continue|return|exit|leave\b.*|raise\b.*|stop|reject)$')
NOVAR = set('''abap_true abap_false space sy me if then else when is not initial and or exporting importing
 tables changing receiving exceptions using others table of with key into from where to in data value conv cond
 switch new ref cast exact corresponding lines strlen condense to_upper to_lower xsdbool boolc alpha out width
 align right left pad date user time raw'''.split())


def statements(code):
    """[(line, statement)] - a statement ends at its full stop."""
    out, line = [], 1
    for raw in code.split('.'):
        lead = raw[:len(raw) - len(raw.lstrip())].count('\n')
        st = ' '.join(raw.split())
        if st:
            out.append((line + lead, st))
        line += raw.count('\n')
    return out


def root(ref):
    return re.match(NAME, ref).group(0)


def isvar(n):
    return n not in NOVAR and not re.match(r'(co|c|gc|lc|lco)_', n)


def call_actuals(st):
    """Variables a call takes in, and those it gives back."""
    ins, outs = set(), set()
    if st.startswith('perform '):
        sec = 'using'
        for tok in st.split()[2:]:
            if tok in ('using', 'changing', 'tables'):
                sec = tok
            elif re.fullmatch(REF, tok) and tok not in ('in', 'program', 'if', 'found'):
                ins.add(root(tok))
                if sec != 'using':
                    outs.add(root(tok))
        return ins, outs
    if not (st.startswith('call function') or st.startswith('call method') or re.search(r'[a-z0-9_>]\( ', st)):
        return ins, outs
    sec = 'exporting'
    toks = st.replace('(', ' ( ').replace(')', ' ) ').split()
    for i, tok in enumerate(toks):
        if tok in ('exporting', 'importing', 'tables', 'changing', 'receiving', 'exceptions'):
            sec = tok
        elif tok == '(':
            sec = 'exporting'
        elif tok == '=' and 0 < i < len(toks) - 1:
            ref = toks[i + 1]
            nxt = toks[i + 2] if i + 2 < len(toks) else ''
            if not re.fullmatch(REF, ref) or nxt in ('(', '#') or not isvar(root(ref)):
                continue
            if sec in ('exporting', 'tables', 'changing'):
                ins.add(root(ref))
            if sec in ('importing', 'receiving', 'changing', 'tables'):
                outs.add(root(ref))
    return ins, outs


def loops(code):
    """Each outermost loop of a routine with what happens to its variables.

    Events: (kind, name, path, line, guard) - path is the chain of blocks the
    statement stands in, guard the block a read is checked by.
    """
    sts = statements(code)
    found, stack, group, bid, cur = [], [], [], 0, None
    for idx, (ln, st) in enumerate(sts):
        w = st.split(' ', 1)[0]
        if w in ROUTINE or st.startswith('at selection-screen'):
            stack, group, cur = [], [], None
        if w in OPENERS:
            bid += 1
            if w in ('loop', 'do', 'while') and not any(k in ('loop', 'do', 'while') for k, _ in stack):
                cur = {'line': ln, 'ev': [], 'base': len(stack), 'groups': {}}
                found.append(cur)
            if cur is not None:
                # the branches of an IF / CASE: assigned in each of them is assigned
                cur['groups'][bid] = {'parent': tuple(b for _, b in stack), 'kind': w,
                                      'branches': [bid] if w == 'if' else [], 'else': False}
            group.append(bid)
            stack.append((w, bid))
            if cur is not None and w == 'loop':
                m = re.search(rf'\binto (?:data\()?({NAME})\)?', st)
                if m:
                    cur['ev'].append(('whole', m.group(1), tuple(b for _, b in stack), ln, None))
            continue
        if w in BRANCH:
            if stack:
                bid += 1
                stack[-1] = (stack[-1][0], bid)
                if cur is not None and group[-1] in cur['groups']:
                    g = cur['groups'][group[-1]]
                    g['branches'].append(bid)
                    g['else'] = g['else'] or w == 'else' or st.startswith('when others')
            continue
        if w in CLOSERS:
            if stack:
                stack.pop()
                group.pop()
            if cur is not None and len(stack) <= cur['base']:
                cur = None
            continue
        if cur is None:
            continue
        path = tuple(b for _, b in stack)
        ev = cur['ev']

        def add(kind, name, guard=None):
            if isvar(name):
                ev.append((kind, name, path, ln, guard))

        if re.match(r'(clear|refresh|free)\b', st):
            for ref in re.findall(REF, re.sub(r'^(clear|refresh|free)\b', '', st)):
                add('part' if '-' in ref else 'clear', root(ref))
            continue
        ins, outs = call_actuals(st)
        for n in ins:
            add('hand', n)
        for n in outs:
            add('out', n)
        m = re.match(rf'append (?!lines of|initial line)({REF}) to ({NAME})', st)
        if m:
            add('hand', root(m.group(1)))
            add('fill', m.group(2))
        m = re.match(rf'append .* to ({NAME})$', st)
        if m:
            add('fill', m.group(1))
        m = re.match(rf'(?:modify|insert|update) {NAME} from (?!table\b)({NAME})', st)
        if m:
            add('hand', m.group(1))
        m = re.match(rf'insert ({NAME}) into table ({NAME})', st)
        if m:
            add('hand', m.group(1))
        m = re.match(rf'insert .* into table ({NAME})$', st)
        if m:
            add('fill', m.group(1))
        m = re.match(rf'(?:data\()?({NAME})\)?(?:\[\])? = ', st)
        if m:
            add('whole', m.group(1))
        m = re.match(rf'({NAME})-[a-z0-9_\-]+ [+\-*/&]?&?= ', st)
        if m:
            add('part', m.group(1))
        if w in ('read', 'select', 'move-corresponding'):
            names = [root(r) for r in re.findall(
                rf'\b(?:into|to) (?:corresponding fields of )?(?:table )?@?(?:data\()?({REF})', st)]
            m2 = re.search(r'into \(([^)]*)\)', st)
            if m2:
                names += re.findall(NAME, m2.group(1))
            if w == 'select' and ' single ' not in f' {st} ' and 'into table' in st:
                for n in names:
                    add('whole', n)
            elif w == 'move-corresponding':
                for n in names:
                    add('part', n)
            else:
                # the read is good where the next statement checks it
                guard = None
                nxt = sts[idx + 1][1] if idx + 1 < len(sts) else ''
                if re.match(r'check sy-subrc (=|eq) 0', nxt):
                    guard = 'all'
                elif nxt.startswith('if sy-subrc'):
                    hit = bool(re.match(r'if sy-subrc (=|eq) 0|if sy-subrc is initial', nxt))
                    # does the branch of the miss leave the record?
                    depth, miss, leaves = 0, not hit, False
                    for _, s2 in sts[idx + 2:]:
                        w2 = s2.split(' ', 1)[0]
                        if w2 in OPENERS:
                            depth += 1
                        elif w2 in CLOSERS:
                            if depth == 0:
                                break
                            depth -= 1
                        elif depth == 0 and w2 in ('else', 'elseif'):
                            miss = hit and w2 == 'else'
                        elif miss and LEAVES.match(s2):
                            leaves = True
                    guard = 'all' if leaves else (bid + 1 if hit else None)
                for n in names:
                    add('read', n, guard)
        elif w in ('split', 'concatenate', 'move', 'write', 'unpack', 'pack'):
            tail = st.split(' into ', 1)[1] if ' into ' in st else (st.split(' to ', 1)[1] if ' to ' in st else '')
            for ref in re.findall(REF, re.sub(r'\b(table|separated by .*|in character mode|respecting blanks)\b', '', tail)):
                add('part' if '-' in ref else 'whole', root(ref))
    return found


def tables(name, found):
    bad = []
    for lp in found:
        ev = lp['ev']
        filled = {e[1] for e in ev if e[0] == 'fill'}
        handed = {e[1] for e in ev if e[0] == 'hand'}
        emptied = {e[1] for e in ev if e[0] in ('clear', 'whole')}
        for t in sorted(filled & handed - emptied):
            if (name, t) not in KEEP:
                bad.append(f'{name} line {lp["line"]}: table {t.upper()} is filled in this loop and handed to a call, '
                           f'but never emptied in it - the next record gets the lines of the one before')
    return bad


def workareas(name, found):
    bad = []
    for lp in found:
        ev = lp['ev']
        for n in sorted({e[1] for e in ev if e[0] == 'hand'}):
            if (name, n) in KEEP or any(e[0] == 'clear' and e[1] == n for e in ev):
                continue
            if re.match(r'(cs|ct|cv|es|et|ev|rs|rt|rv)_', n):
                continue                          # what the routine gives back: built over the loop
            mine = [e for e in ev if e[1] == n]
            wholes = {e[2] for e in mine if e[0] == 'whole'}
            for gid in sorted(lp['groups'], reverse=True):      # inner blocks first
                g = lp['groups'][gid]
                if g['kind'] in ('if', 'case') and g['else'] and g['branches'] \
                        and all(g['parent'] + (b,) in wholes for b in g['branches']):
                    wholes.add(g['parent'])
            for kind, _, hpath, hline, _ in [e for e in mine if e[0] == 'hand']:
                if any(hpath[:len(p)] == p for p in wholes):
                    continue                      # assigned as a whole on the way here
                why = None
                for wk, _, wpath, wline, guard in mine:
                    if wk in ('part', 'whole') and hpath[:len(wpath)] != wpath:
                        why = f'filled under a condition in line {wline}'
                    elif wk == 'read' and guard != 'all' and guard not in hpath:
                        why = f'read in line {wline}, and handed on whether the read found something or not'
                    if why:
                        break
                if why:
                    bad.append(f'{name} line {lp["line"]}: {n.upper()} is handed on in line {hline} but {why}, '
                               f'and not cleared in the loop - a record keeps the value of the one before')
                    break
    return bad


def check(path, wide=None):
    name = os.path.basename(path)
    found = loops(strip(open(path, encoding='utf-8', errors='replace').read()))
    bad = tables(name, found)
    if wide if wide is not None else name.startswith(MASTER):
        bad += workareas(name, found)
    return bad


def main():
    files = sorted(glob.glob(os.path.join(ROOT, 'src', '*.abap')))
    fail = []
    for f in files:
        fail += check(f, True if '--all' in sys.argv else None)
    if fail:
        print(f'{len(fail)} problem(s):')
        for f in fail:
            print('  -', f)
        sys.exit(1)
    n = sum(1 for f in files if os.path.basename(f).startswith(MASTER))
    print(f'clean - in {len(files)} sources every table filled per record and handed to a call is emptied in '
          f'its loop; in the {n} master data programs no work area or variable is handed on with the value '
          f'of the record before ({len(KEEP)} named as kept on purpose)')


if __name__ == '__main__':
    main()
