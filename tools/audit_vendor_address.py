"""The "Address update" option of ZMMS_BP_MASS_UPLOAD (ZBP_CREATE_SUPP).

Cipla, 16.12.2026: name, address, language and industry key of EXISTING
vendors, with the MDM team's template "Template for Missing address_contact
details" (12 columns). Business partners lost their address at go-live while
the vendor (LFA1) kept its own; this option is how they get it back.

What this audit holds the class LCL_H_ADR to - the rules of the customers'
"General data change" (tools/audit_general_data.py):

  - an empty cell changes nothing, and nothing is emptied (#BLANK# refused);
  - only a cell that differs from what the PARTNER holds is sent;
  - the download shows the partner's value, and the vendor's own only where
    the partner has none - and says so;
  - a partner without address gets one, completed out of the vendor's own;
  - a vendor without business partner is not posted, and told why;
  - a row with a fault is not posted; a productive post is read again;
  - everything through CL_MD_BP_MAINTAIN, no statement that writes a table.
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
P = 'src/zmms_bp_mass_upload.prog.abap'
RAW = open(os.path.join(ROOT, P), encoding='utf-8').read()
XML = open(os.path.join(ROOT, 'src/zmms_bp_mass_upload.prog.xml'), encoding='utf-8').read()
SRC = '\n'.join('' if l.startswith('*') else re.sub(r'(?<![`|\'\w])"[^\n]*', '', l) for l in RAW.split('\n'))

HEAD = ['LIFNR', 'NAME1', 'NAME2', 'STR_SUPPL1', 'STR_SUPPL2', 'STREET', 'POST_CODE1', 'CITY1', 'COUNTRY', 'REGION',
        'LANGU', 'IND_SECTOR']
bad = []
m = re.search(r'CLASS lcl_h_adr IMPLEMENTATION\.(.*?)\nENDCLASS\.', SRC, re.S)
if not m:
    print('LCL_H_ADR not found in ' + P + ' - the address update is not in the program')
    sys.exit(1)
G = m.group(1)


def meth(name):
    x = re.search(r'\n\s*METHOD %s\.(.*?)\n\s*ENDMETHOD\.' % re.escape(name), G, re.S)
    return x.group(1) if x else ''


def need(what, pat, text=None, flags=re.S):
    if not re.search(pat, G if text is None else text, flags):
        bad.append(what)


# ---- the template: the column map of scenario RA
cols = re.findall(r"\( scen = 'RA' col = (\d+)\s+hdr = '([^']*)' node = '(.)' fld = '([^']*)'", SRC)
if [c[1] for c in sorted(cols, key=lambda c: int(c[0]))] != HEAD or [int(c[0]) for c in cols] != list(range(1, 13)):
    bad.append('the column map of the address update (scenario RA) is not the 12 columns of the MDM team\'s '
               'template, in its order - a file of theirs is not read')
need('an address column of the template goes to another address field than its heading says',
     r"WHEN 4\s+THEN `STR_SUPPL1`\s+WHEN 5\s+THEN `STR_SUPPL2`\s+WHEN 6\s+THEN `STREET`\s+WHEN 7\s+THEN `POSTL_COD1`\s+"
     r"WHEN 8\s+THEN `CITY`\s+WHEN 9\s+THEN `COUNTRY`\s+WHEN 10 THEN `REGION`\s+WHEN 11 THEN `LANGU`", meth('adr_field'))

ONE, NOW, DL, IND = meth('one'), meth('now'), meth('download'), meth('industry')
# ---- an empty cell changes nothing; nothing is emptied; only what differs from the partner is sent
need('an empty cell is sent - it would empty the field', r"IF lv_new IS INITIAL\.\s*\n\s*CONTINUE\.", ONE)
need('#BLANK# empties a field - this option does not empty fields',
     r"IF lv_new = gc_clear\.\s*\n\s*mo_log->add\([^.]*iv_ty = 'E'", ONE)
need('a cell that is what the partner holds already is sent again', r"IF lv_new = lv_old\.\s*\n\s*CONTINUE\.", ONE)
need('the comparison is made with the vendor\'s own address, not with the partner - an unchanged file would write '
     'nothing to the partner',
     r"DATA\(lv_old\) = VALUE string\( ls_now-cells\[ lv_c \] OPTIONAL \)\.", ONE)
if re.search(r'\bgc_d\b', G):
    bad.append('LCL_H_ADR deletes something (task D) - the option adds and changes')

# ---- the vendor and its partner
need('a vendor that does not exist is posted',
     r"IF mo_cfg->vend_exists\( lv_lifnr \) = abap_false\.\s*\n\s*mo_log->add\([^.]*iv_ty = 'E'(?:(?!ENDIF).)*RETURN\.", ONE)
need('a vendor without business partner is posted - SAP answers "Business partner GUID is blank"',
     r"DATA\(lv_bp\) = mo_cfg->vend_bp\( lv_lifnr \)\.\s*\n\s*IF lv_bp IS INITIAL\.\s*\n\s*mo_log->add\([^.]*iv_ty = 'E'"
     r"(?:(?!ENDIF).)*RETURN\.", ONE)
need('the change is sent with the vendor as well - only the partner changes, the vendor follows it',
     r"header\( EXPORTING iv_lifnr = lv_lifnr iv_task = gc_u CHANGING cs_data = ls_data \)\.\s*\n\s*CLEAR ls_data-vendor\.", ONE)

# ---- the address
need('the address change is not sent to the standard address of the partner by its GUID',
     r"ls_adr-task\s*=\s*gc_u\.\s*\n\s*ls_adr-data_key-operation\s*=\s*gc_stdadr\.\s*\n\s*ls_adr-data_key-guid\s*=\s*ls_now-aguid\.", ONE)
need('a postal code or a region is sent without its country',
     r"IF \( ls_adr-data-postal-datax-postl_cod1 = abap_true OR ls_adr-data-postal-datax-region = abap_true \)\s*\n"
     r"\s*AND ls_adr-data-postal-datax-country = abap_false AND ls_now-land IS NOT INITIAL\.\s*\n"
     r"\s*ls_adr-data-postal-data-country\s*=\s*ls_now-land\.", ONE)
need('the standard address is not read as of today (BUT021_FS, XXDEFAULT)',
     r"FROM but021_fs\s*\n\s*WHERE partner = @iv_partner AND adr_kind = @gc_adkind\s*\n\s*AND valid_from <= @lv_ts AND valid_to >= @lv_ts", NOW)
need('a language that is no language key is sent',
     r"DATA\(lv_spras\) = lcl_util=>lang\( lv_new \)\.\s*\n\s*IF lv_spras IS INITIAL\.\s*\n\s*mo_log->add\([^.]*iv_ty = 'E'", ONE)

# ---- a partner that lost its address at go-live, while the vendor (LFA1) kept its own
need('a partner without address is refused, or gets one without its country',
     r"IF lv_newadr = abap_true\.\s*\n\s*IF ls_adr-data-postal-datax-country = abap_false OR ls_adr-data-postal-data-country IS INITIAL\.\s*\n"
     r"\s*mo_log->add\([^.]*iv_ty = 'E'(?:(?!ENDIF).)*ELSE\.\s*\n\s*ls_adr-task = gc_i\.\s*\n"
     r"\s*APPEND ls_adr TO ls_data-partner-central_data-address-addresses\.", ONE)
need('a new address of the partner is made of the row\'s cells alone - SAP makes the vendor\'s address like it and '
     'what the row leaves empty is gone',
     r"IF lv_newadr = abap_true\.(?:(?!ENDMETHOD).)*?DATA\(lv_kval\) = VALUE string\( ls_now-kcells\[ lv_rc \] OPTIONAL \)\."
     r"(?:(?!ENDMETHOD).)*?IF sy-subrc <> 0 OR <lv_kx> = abap_true\.\s*\n\s*CONTINUE\.(?:(?!ENDMETHOD).)*?<lv_kd> = lv_kval\.", ONE)
need('a row that changes a name or the industry key alone creates an address',
     r"DATA\(lv_newadr\) = xsdbool\( ls_now-aguid IS INITIAL AND lv_rowadr = abap_true \)\.", ONE)
need('the download does not show what the vendor\'s own address has and the partner lacks',
     r"IF ls_now-partner IS NOT INITIAL AND ls_now-kadr IS NOT INITIAL\.(?:(?!ENDMETHOD).)*?"
     r"IF lv_kv IS NOT INITIAL AND VALUE string\( ls_row-cells\[ lv_c \] OPTIONAL \) IS INITIAL\.\s*\n"
     r"\s*ls_row-cells\[ lv_c \] = lv_kv\.", DL)
need('a row that shows the vendor\'s own values does not say so',
     r"WHEN lv_from > 0\s*\n\s*THEN \|\{ lv_from \} cell\(s\) show what the vendor's own address", DL)
need('the vendor\'s own address is read although it is the partner\'s',
     r"IF lv_kadr IS NOT INITIAL AND lv_kadr <> rs-adrnr\.", NOW)
need('a download for a vendor without business partner does not say so',
     r"WHEN ls_now-partner IS INITIAL\s*\n\s*THEN `The vendor has no business partner", DL)
need('the download does not stop at "Rows at most"', r"IF lines\( et_row \) >= p_max\.", DL)

# ---- the industry key
need('an industry sector no industry system holds is sent',
     r"IF lt_sys IS INITIAL\.\s*\n\s*mo_log->add\([^.]*iv_ty = 'E'(?:(?!ENDIF).)*rv = abap_false\.", IND)
need('the industry of the row does not become the partner\'s standard industry (LFA1-BRSCH follows the standard one)',
     r"ls_is-data-ind_default\s*=\s*abap_true\.\s*\n\s*ls_is-datax-ind_default\s*=\s*abap_true\.\s*\n"
     r"\s*APPEND ls_is TO cs_data-partner-central_data-industry-industries\.", IND)
need('two industries of the partner are left standard - the one before is not taken back',
     r"LOOP AT is_now-ind INTO DATA\(ls_old\) WHERE isdef = abap_true\.(?:(?!ENDLOOP).)*ls_is-data-ind_default\s*=\s*abap_false\.", IND)
need('an industry that is the standard one already is sent again',
     r"IF lv_has = abap_true AND ls_have-isdef = abap_true\.\s*\n\s*RETURN\.", IND)

# ---- posting
need('a row with a fault is posted in part',
     r"IF mo_log->has_error\( lv_row \) = abap_true OR lv_ok_in = abap_false\.\s*\n"
     r"\s*mo_log->add\([^.]*'Row not posted[^.]*\.\s*\n\s*RETURN\.(?:(?!ENDMETHOD).)*mo_cvis->post\(", ONE)
need('a row that changes nothing is sent to SAP',
     r"IF lv_any = abap_false\.\s*\n\s*mo_log->add\([^.]*\.\s*\n\s*RETURN\.(?:(?!ENDMETHOD).)*mo_cvis->post\(", ONE)
need('what a productive run posted is not read again',
     r"IF lv_ok = abap_true AND p_test = abap_false\.\s*\n\s*verify\(", ONE)
need('what the row fills is not cleared for the next row',
     r"CLEAR: ls_data, ls_adr, lt_chg, lv_c, lv_any\.", ONE)
if re.search(r"^\s*(INSERT|UPDATE|MODIFY|DELETE)\s+(FROM\s+)?(adrc|but000|but020|but021_fs|but0is|lfa1)\b", G, re.I | re.M):
    bad.append('LCL_H_ADR writes a table itself - master data goes through CL_MD_BP_MAINTAIN only')
if re.search(r"CALL FUNCTION", G):
    bad.append('LCL_H_ADR calls a function module - posting is LCL_CVIS=>POST; a new function module needs its '
               'entry in tools/sap_function_modules.json and a check here')

# ---- the option on the screen and in the program's flow
for what, pat in (
    ('the option is not on the selection screen', r"p_r10 RADIOBUTTON GROUP g1\."),
    ('the option has no handler (LCL_FACTORY)', r"WHEN p_r10\. ro = NEW lcl_h_adr\( io_log \)\."),
    ('the download does not know the option (LCL_DL=>SCENARIO)', r"WHEN p_r10 = abap_true THEN 'RA'\s*\n\s*ELSE\s+'R9' \)\.\s*\n\s*ENDMETHOD\."),
    ('the upload reads the file with the headings of another option (START-OF-SELECTION)',
     r"DATA\(gv_scen\) = COND char2\((?:(?!\)\.).)*WHEN p_r10 = abap_true THEN 'RA'\s*\n\s*ELSE\s+'R9' \)\."),
    ('the download of the option is the vendor extract, not what the partner holds',
     r"IF lv_scen = 'RA'\.\s*\n\s*lcl_h_adr=>download\( IMPORTING et_row = lt_row et_msg = lt_amsg \)\."),
    ('the option has no tab name', r"WHEN 'RA' THEN gc_sh_adr"),
):
    if not re.search(pat, SRC, re.S):
        bad.append(what)
if '<KEY>P_R10</KEY>' not in XML:
    bad.append('P_R10 has no selection text - the screen shows the parameter name')

print('\n'.join(['%d problem(s):' % len(bad)] + ['  - ' + b for b in bad]) if bad else
      'clean - the address update sends only what differs from the partner, shows and keeps the vendor\'s own '
      'address where the partner has none, posts no row with a fault and reads again what it posted')
sys.exit(1 if bad else 0)
