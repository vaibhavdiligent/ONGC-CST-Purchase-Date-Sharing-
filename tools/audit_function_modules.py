"""Every function module a program calls exists, and is called with its own parameter names.

CCBJI, 09.12.2026: short dump CALL_FUNCTION_NOT_FOUND - "Function module
DDIF_FK_GET not found" - at the first value with a check table, in the test
run of a supplier creation. The function module does not exist; it had been
written from memory.

Activating a program does not find this. The syntax check knows classes, their
methods and parameters, tables and types - a program that names one that does
not exist is not activated. A function module is different: CALL FUNCTION
'NAME' is checked for neither the name nor the parameter names, and both are
a short dump at run time (CALL_FUNCTION_NOT_FOUND, CALL_FUNCTION_PARM_UNKNOWN).

So function modules are looked up before they are used, and the result is
kept in tools/sap_function_modules.json with the page it was read on. This
audit holds the master data programs to that list:

  1. every CALL FUNCTION 'NAME' names a registered function module;
  2. every parameter and every exception of the call is one the function
     module has (EXPORTING of the call = IMPORTING of the module);
  3. a function module called by a name built at run time is called inside
     TRY ... CATCH, so a name that does not exist is a message, not a dump;
  4. a name known not to exist is not used.

    python3 tools/audit_function_modules.py
"""
import glob, json, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
REG = json.load(open(os.path.join(ROOT, 'tools/sap_function_modules.json'), encoding='utf-8'))
FM, GONE = REG['function_modules'], REG['_not_existing']
MASTER = ('zfi_cimmra_', 'zfi_emp_upld', 'zfi_vend_honc', 'zmms_bp_', 'zsd_mms_', 'zsd_doc_shp_to_create',
          'zsds_cust_tmpl_download', '#ccbji#')
ALWAYS = {'OTHERS', 'ERROR_MESSAGE', 'SYSTEM_FAILURE', 'COMMUNICATION_FAILURE', 'RESOURCE_FAILURE'}

files = [p for p in sorted(glob.glob(os.path.join(ROOT, 'src/*.abap')))
         if os.path.basename(p).startswith(MASTER)]
files += sorted(glob.glob(os.path.join(ROOT, 'tools/ccej/bp_maint/*.abap')))
files += [os.path.join(ROOT, 'tools/cipla/download_skeleton.abap')]


def code(text):
    out = []
    for l in text.split('\n'):
        if l.startswith('*') or l.lstrip().startswith('"'):
            out.append('')
            continue
        out.append(re.sub(r'(?<![`|\'])\s"\s.*$', '', l))
    return '\n'.join(out)


def flat(stmt):
    """The statement without literals, templates and what stands in brackets."""
    s = re.sub(r"'(?:[^']|'')*'", "''", stmt)
    s = re.sub(r'`[^`]*`', '``', s)
    s = re.sub(r'\|[^|]*\|', '||', s)
    prev = None
    while prev != s:
        prev = s
        s = re.sub(r'\([^()]*\)', '', s)
    return s


fail, seen = [], set()
for path in files:
    name = os.path.basename(path)
    src = code(open(path, encoding='utf-8', errors='replace').read())
    for m in re.finditer(r"\bCALL\s+FUNCTION\s+('([^']*)'|[\w<>\-~]+)(.*?)\.\s*(?=\n|$)", src, re.S | re.I):
        line = src[:m.start()].count('\n') + 1
        fname = (m.group(2) or '').upper()
        rest = flat(m.group(3))
        if not m.group(2):
            # 3. a name built at run time
            before = src[max(0, m.start() - 1500):m.start()]
            after = src[m.end():m.end() + 1500]
            opened = before.upper().rfind('TRY.') > before.upper().rfind('ENDTRY.')
            if not opened or not re.search(r'CATCH\s+(cx_sy_dyn_call\w*|cx_root)', after, re.I):
                fail.append(f'{name}:{line}: CALL FUNCTION {m.group(1)} - a name built at run time outside '
                            f'TRY ... CATCH cx_sy_dyn_call_error: one that does not exist is a short dump')
            continue
        seen.add(fname)
        if fname in GONE:
            fail.append(f'{name}:{line}: {fname} does not exist - {GONE[fname]}')
            continue
        if fname.startswith(('Z', 'Y')):
            continue                                   # the customer's own
        if fname not in FM:
            fail.append(f'{name}:{line}: {fname} is not in tools/sap_function_modules.json - look it up '
                        f'(existence and parameter names) and register it with the page read')
            continue
        d = FM[fname]
        parts = re.split(r'\b(EXPORTING|IMPORTING|CHANGING|TABLES|EXCEPTIONS|DESTINATION|STARTING NEW TASK|'
                         r'IN UPDATE TASK|IN BACKGROUND TASK)\b', rest, flags=re.I)
        for kw, body in zip(parts[1::2], parts[2::2]):
            kw = kw.upper()
            have = {'EXPORTING': d['importing'], 'IMPORTING': d['exporting'], 'CHANGING': d['changing'],
                    'TABLES': d['tables'], 'EXCEPTIONS': d['exceptions']}.get(kw)
            if have is None:
                continue
            for p in re.findall(r'([\w/]+)\s*=', body):
                p = p.upper()
                if kw == 'EXCEPTIONS' and p in ALWAYS:
                    continue
                if kw == 'EXPORTING' and p in d.get('by_release', []):
                    # a parameter only some releases have: only under TRY ... CATCH
                    before = src[max(0, m.start() - 600):m.start()]
                    after = src[m.end():m.end() + 400]
                    opened = before.upper().rfind('TRY.') > before.upper().rfind('ENDTRY.')
                    if not opened or not re.search(r'CATCH\s+(cx_sy_dyn_call_param_not_found|cx_sy_dyn_call_error|cx_root)',
                                                   after, re.I):
                        fail.append(f'{name}:{line}: {fname} is given {p}, a parameter not every release has, outside '
                                    f'TRY ... CATCH cx_sy_dyn_call_param_not_found - a short dump where it is missing')
                    continue
                if p not in have:
                    fail.append(f'{name}:{line}: {fname} has no {kw.lower()} parameter {p} '
                                f'(it has: {", ".join(have) or "none"}) - a short dump at run time')

if fail:
    print(f'{len(fail)} problem(s):')
    for f in fail:
        print('  -', f)
    sys.exit(1)
print(f'clean - {len(seen)} function modules called by {len(files)} sources: every one is registered with the '
      f'page it was looked up on, every parameter and exception of every call is one the function module has, '
      f'and every name built at run time is called under TRY ... CATCH')
