"""No CATCH names an exception class together with one of its superclasses.

    CATCH cx_sy_file_access_error cx_sy_file_authority INTO ...

is a syntax error: "The exception class CX_SY_FILE_AUTHORITY cannot be used
in the CATCH clause, since a CATCH clause of this TRY block and this clause
uses the superclass CX_SY_FILE_ACCESS_ERROR" (ZSD_MMS_RESIGNED_CUST_UPD,
CRQ, 07.12.2026). abaplint does not report it - the system classes are not
in its dependencies - so the hierarchy of the classes these programs catch
is kept here. The same holds for two CATCH clauses of one TRY, the
subclass after its superclass.

    python3 -I tools/audit_catch_hierarchy.py
"""
import glob, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# class -> superclass (standard SAP hierarchy, as far as these programs use it)
SUP = {
    'CX_SY_FILE_AUTHORITY': 'CX_SY_FILE_ACCESS_ERROR', 'CX_SY_FILE_OPEN': 'CX_SY_FILE_ACCESS_ERROR',
    'CX_SY_FILE_OPEN_MODE': 'CX_SY_FILE_ACCESS_ERROR', 'CX_SY_FILE_IO': 'CX_SY_FILE_ACCESS_ERROR',
    'CX_SY_FILE_POSITION': 'CX_SY_FILE_ACCESS_ERROR', 'CX_SY_FILE_CLOSE': 'CX_SY_FILE_ACCESS_ERROR',
    'CX_SY_TOO_MANY_FILES': 'CX_SY_FILE_ACCESS_ERROR',
    'CX_SY_FILE_ACCESS_ERROR': 'CX_DYNAMIC_CHECK',
    'CX_SY_CONVERSION_NO_NUMBER': 'CX_SY_CONVERSION_ERROR', 'CX_SY_CONVERSION_OVERFLOW': 'CX_SY_CONVERSION_ERROR',
    'CX_SY_CONVERSION_CODEPAGE': 'CX_SY_CONVERSION_ERROR', 'CX_SY_CONVERSION_NO_DATE': 'CX_SY_CONVERSION_ERROR',
    'CX_SY_CONVERSION_NO_TIME': 'CX_SY_CONVERSION_ERROR', 'CX_SY_CONVERSION_ROUNDING': 'CX_SY_CONVERSION_ERROR',
    'CX_SY_CONVERSION_ERROR': 'CX_SY_DATA_ACCESS_ERROR', 'CX_SY_DATA_ACCESS_ERROR': 'CX_DYNAMIC_CHECK',
    'CX_SY_ZERODIVIDE': 'CX_SY_ARITHMETIC_ERROR', 'CX_SY_ARITHMETIC_OVERFLOW': 'CX_SY_ARITHMETIC_ERROR',
    'CX_SY_ARITHMETIC_ERROR': 'CX_DYNAMIC_CHECK',
    'CX_SY_DYN_CALL_ILLEGAL_CLASS': 'CX_SY_DYN_CALL_ERROR', 'CX_SY_DYN_CALL_ILLEGAL_METHOD': 'CX_SY_DYN_CALL_ERROR',
    'CX_SY_DYN_CALL_ILLEGAL_FUNC': 'CX_SY_DYN_CALL_ERROR', 'CX_SY_DYN_CALL_ILLEGAL_TYPE': 'CX_SY_DYN_CALL_ERROR',
    'CX_SY_DYN_CALL_PARAM_MISSING': 'CX_SY_DYN_CALL_ERROR', 'CX_SY_DYN_CALL_PARAM_NOT_FOUND': 'CX_SY_DYN_CALL_ERROR',
    'CX_SY_DYN_CALL_ERROR': 'CX_DYNAMIC_CHECK',
    'CX_SY_ITAB_LINE_NOT_FOUND': 'CX_SY_ITAB_ERROR', 'CX_SY_ITAB_ERROR': 'CX_DYNAMIC_CHECK',
    'CX_SY_DYNAMIC_OSQL_SEMANTICS': 'CX_SY_DYNAMIC_OSQL_ERROR', 'CX_SY_DYNAMIC_OSQL_SYNTAX': 'CX_SY_DYNAMIC_OSQL_ERROR',
    'CX_SY_DYNAMIC_OSQL_ERROR': 'CX_SY_OPEN_SQL_ERROR', 'CX_SY_OPEN_SQL_DB': 'CX_SY_OPEN_SQL_ERROR',
    'CX_SY_OPEN_SQL_ERROR': 'CX_STATIC_CHECK',
    'CX_DYNAMIC_CHECK': 'CX_ROOT', 'CX_STATIC_CHECK': 'CX_ROOT', 'CX_NO_CHECK': 'CX_ROOT',
}


def supers(c):
    out = []
    while c in SUP:
        c = SUP[c]
        out.append(c)
    return out


fail = []
files = sorted(glob.glob(os.path.join(ROOT, 'src', '*.abap')) +
               glob.glob(os.path.join(ROOT, 'tools', 'ccej', 'bp_maint', '*.abap')))
for f in files:
    lines = open(f, encoding='utf-8', errors='replace').read().split('\n')
    stack = []                       # one list of caught classes per open TRY
    for n, l in enumerate(lines, 1):
        code = re.sub(r'".*$', '', l).strip()
        if not code or code.startswith('*'):
            continue
        u = code.upper()
        if re.match(r'TRY\.', u):
            stack.append([])
        elif re.match(r'ENDTRY\.', u):
            if stack:
                stack.pop()
        elif re.match(r'CATCH\b', u) and stack:
            m = re.match(r'CATCH\s+(?:BEFORE\s+UNWIND\s+)?(.*?)(?:\s+INTO\b.*)?\.?$', u)
            names = re.findall(r'\b(CX_\w+|ZCX_\w+|LCX_\w+)\b', m.group(1) if m else '')
            for c in names:
                for s in supers(c):
                    if s in names or s in stack[-1]:
                        fail.append(f'{os.path.relpath(f, ROOT)}:{n}: {c} is caught although its superclass {s} '
                                    f'is caught in the same TRY - syntax error')
            stack[-1].extend(names)

if fail:
    print(f'{len(fail)} problem(s):')
    for x in fail:
        print('  -', x)
    sys.exit(1)
print(f'clean - no CATCH in {len(files)} sources names an exception class next to one of its superclasses')
