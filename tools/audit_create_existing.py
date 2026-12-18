"""Tab "Vendor creation for All CC" of ZMMS_BP_MASS_UPLOAD: a row whose vendor exists.

A number in column 2 that is a vendor makes the row a change (15.12.2026).
Until 18.12.2026 FILL_PARTNER did not know that: it sent the partner's
category and grouping, every role of the account group, and the row's
address with its telephone numbers and e-mail addresses as NEW (task I, the
first number flagged as the standard one) - a second address for a partner
that has one. Found when every Cipla program was read for the AM 605 fault
(default number on an address with numbers), not from a failed upload.

    python3 tools/audit_create_existing.py
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SRC = open(os.path.join(ROOT, 'src/zmms_bp_mass_upload.prog.abap'), encoding='utf-8').read()
m = re.search(r'CLASS lcl_h_create IMPLEMENTATION\.(.*?)\nENDCLASS\.', SRC, re.S)
bad = []
if not m:
    print('LCL_H_CREATE not found - this check reads nothing')
    sys.exit(1)
fp = re.search(r'METHOD fill_partner\.(.*?)\n  ENDMETHOD\.', m.group(1), re.S)
if not fp:
    print('LCL_H_CREATE=>FILL_PARTNER not found - this check reads nothing')
    sys.exit(1)
F = fp.group(1)


def need(what, pat):
    if not re.search(pat, F, re.S):
        bad.append(what)


need('FILL_PARTNER does not know whether the vendor of the row exists',
     r"DATA\(lv_exists\) = xsdbool\( iv_lifnr IS NOT INITIAL AND mo_cfg->vend_exists\( iv_lifnr \) = abap_true \)\.")
need('category, grouping and name of the partner are sent for a vendor that exists',
     r"IF lv_exists = abap_false\.\s*\n(?:(?!\n    ENDIF\.).)*bp_control-category = '2'\.(?:(?!\n    ENDIF\.).)*"
     r"bp_control-grouping = mo_cfg->bp_group\( iv_ktokk \)\.(?:(?!\n    ENDIF\.).)*bp_organization")
need('a role the partner has is sent again as new',
     r"IF lv_exists = abap_true AND lv_bp IS NOT INITIAL\.\s*\n\s*SELECT SINGLE @abap_true FROM but100\s*\n"
     r"\s*WHERE partner = @lv_bp AND rltyp = @lv_role INTO @lv_has\.\s*\n\s*IF sy-subrc = 0 AND lv_has = abap_true\.\s*\n"
     r"\s*CONTINUE\.")
at_ret = re.search(r"IF lv_exists = abap_true\.(?:(?!\n    ENDIF\.).)*\n      RETURN\.\s*\n    ENDIF\.", F, re.S)
at_adr = F.find('ls_adr-task = gc_i.')
if not at_ret or at_adr < 0 or at_ret.end() > at_adr:
    bad.append('the address of the row, with its telephone numbers and e-mail addresses, is sent as new (task I) '
               'for a vendor that exists - a second address for the partner')
need('a row for a vendor that exists does not say that its name and address cells are not used',
     r"IF lv_fill = abap_true\.\s*\n\s*mo_log->add\((?:(?!\)\.).)*are left as they are")
need('the role flag of one role is carried over to the next (not cleared in the loop)',
     r"LOOP AT mo_cfg->bp_roles\( iv_ktokk \) INTO DATA\(lv_role\)\.\s*\n\s*CLEAR: ls_role, lv_has\.")

if bad:
    print(f'{len(bad)} problem(s):')
    for b in bad:
        print('  -', b)
    sys.exit(1)
print('clean - a row of the creation tab whose vendor exists sends neither category, name, address nor numbers '
      'as new, and only the roles the partner lacks')
