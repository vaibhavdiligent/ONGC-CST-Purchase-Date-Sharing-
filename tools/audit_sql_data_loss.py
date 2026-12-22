"""No value of a file may reach the database longer than the field it is compared with.

Short dump of 22.12.2026, ZSDS_CUST_TMPL_DOWNLOAD (CRS, credit limit template,
customer 147357): SAPSQL_DATA_LOSS / CX_SY_OPEN_SQL_DATA_ERROR "Data was lost
while copying a value". The cell of the interest indicator held "ADD"; the
check against its check table compared three characters with T056-VZSKZ, two
long. ABAP SQL does not answer such a comparison with "not found" - it stops
the program. Activation does not see it: the value comes at run time.

Two ways a value of a file gets there:
  1. a condition written at run time ( WHERE (cond) ) with the value in it;
  2. a host variable of type STRING in a WHERE condition.

What this holds, for the Cipla programs and the CCBJI parts:
  - a SELECT with a condition written at run time stands in a TRY that catches
    CX_SY_OPEN_SQL_ERROR (or CX_ROOT);
  - no host variable that is a string of the method is compared with a column:
    it goes through a field of the column's type, after its length is checked;
  - VALUE_OK and PAD of the customer program answer a value longer than its
    field without asking the database.

    python3 tools/audit_sql_data_loss.py
"""
import glob, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
FILES = sorted(glob.glob(os.path.join(ROOT, 'src/z*.prog.abap'))) + \
        sorted(glob.glob(os.path.join(ROOT, 'tools/ccej/bp_maint/*.abap')))
bad = []

STR_DECL = re.compile(r'\b(\w+)\s+TYPE\s+string\b', re.I)
STR_INLINE = re.compile(r'DATA\((\w+)\)\s*=\s*(?:to_upper\(|to_lower\(|condense\(|\||`|CONV string\(|'
                        r'lcl_util=>cell\(|val\(|comp\()', re.I)


def strip(src):
    out = []
    for line in src.split('\n'):
        if line.lstrip().startswith('*'):
            out.append('')
            continue
        # a comment at the end of a line, outside a literal
        m = re.search(r'(?<![`|\'])\s"\s.*$', line)
        out.append(line[:m.start()] if m else ('' if line.lstrip().startswith('"') else line))
    return '\n'.join(out)


def units(src):
    """(name, first line, text) of every METHOD / FORM."""
    for m in re.finditer(r'(?im)^[ \t]*(METHOD|FORM)[ \t]+([\w~]+)[^\n]*\n(.*?)^[ \t]*END(?:METHOD|FORM)\.', src, re.S):
        yield m.group(2), src.count('\n', 0, m.start()) + 1, m.group(3)


for path in FILES:
    name = os.path.relpath(path, ROOT)
    src = strip(open(path, encoding='utf-8', errors='replace').read())
    for unit, line0, body in units(src):
        strings = {m.group(1).lower() for m in STR_DECL.finditer(body)}
        strings |= {m.group(1).lower() for m in STR_INLINE.finditer(body)}
        for m in re.finditer(r'(?is)\bSELECT\b[^.]*?\bWHERE\b([^.]*)\.', body):
            where = m.group(1)
            at = line0 + body.count('\n', 0, m.start()) + 1
            # 1. a condition written at run time
            if re.search(r'^\s*\(\s*\w+\s*\)', where):
                before = body[:m.start()]
                opened = before.rfind('TRY.')
                closed = before.rfind('ENDTRY.')
                rest = body[m.end():]
                end = rest.find('ENDTRY.')
                block = rest[:end] if end >= 0 else ''
                if opened < 0 or closed > opened or not re.search(r'CATCH[^.]*\b(cx_sy_open_sql_error|cx_root)\b', block, re.I):
                    bad.append(f'{name} line {at} ({unit}): a condition written at run time is not under '
                               f'CATCH cx_sy_open_sql_error - a value longer than its field stops the program '
                               f'(SAPSQL_DATA_LOSS)')
                continue
            # 2. a string of the method as host variable
            # A constant holds what the programmer wrote, not what a file brought; a LIKE pattern
            # is not held to the column's length.
            for var in re.findall(r'(?:=|<>|<|>)\s*@(\w+)', where):
                if var.lower().startswith(('co_', 'gc_', 'lc_', 'c_')):
                    continue
                if var.lower() in strings:
                    bad.append(f'{name} line {at} ({unit}): @{var} is a string compared with a column - compare '
                               f'through a field of the column\'s type, after its length is checked '
                               f'(SAPSQL_DATA_LOSS)')

Z = strip(open(os.path.join(ROOT, 'src/zsds_cust_tmpl_download.prog.abap'), encoding='utf-8').read())


def meth(n):
    m = re.search(r'METHOD %s\.(.*?)\n  ENDMETHOD\.' % n, Z, re.S)
    return m.group(1) if m else ''


if not re.search(r"IF strlen\( iv_val \) > CONV i\( ls_dfies-leng \)\.\s*\n\s*rv = abap_false\.\s*\n\s*RETURN\.", meth('value_ok')):
    bad.append('ZSDS_CUST_TMPL_DOWNLOAD VALUE_OK: a value longer than its field is handed to the database - short '
               'dump SAPSQL_DATA_LOSS (interest indicator "ADD", CRS, 22.12.2026)')
if not re.search(r"strlen\( iv_val \) <= CONV i\( ls_dfies-leng \) AND strlen\( lv_pad \) <= CONV i\( ls_dfies-leng \)", Z):
    bad.append('ZSDS_CUST_TMPL_DOWNLOAD PAD: a key longer than its field is handed to the database')
if not re.search(r"IF to_upper\( lv_ind \) = 'ADD'\.\s*\n\s*lv_ind = 'Z1'\.", Z):
    bad.append('ZSDS_CUST_TMPL_DOWNLOAD credit template: ADD in the column "Z1 Interest Indicator & Interest '
               'cycle" is taken for an interest indicator named ADD')
if not re.search(r"lo_account->set_bp_cms_sgm\( is_bp_cms_sgm\s+= ls_sgm\s*\n\s*i_is_authorized = abap_true \)\.",
                 re.search(r'CLASS lcl_credit_view IMPLEMENTATION\.(.*?)\nENDCLASS\.', Z, re.S).group(1)):
    bad.append('ZSDS_CUST_TMPL_DOWNLOAD credit view: the limit of 1 is not written as an authorised change - SAP '
               'keeps it as a request and the segment shows 0 (CRS, 22.12.2026)')

if bad:
    print(f'{len(bad)} problem(s):')
    for b in bad:
        print('  -', b)
    sys.exit(1)
print('clean - no value of a file reaches the database longer than its field: conditions written at run time are '
      'caught, no string is compared with a column, and a value longer than its field is answered without a read')
