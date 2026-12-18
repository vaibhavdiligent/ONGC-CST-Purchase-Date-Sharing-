"""The "General data change" option of ZSDS_CUST_TMPL_DOWNLOAD (request 1103).

Cipla, 16.12.2026: mass change of the general data of existing customers -
name, standard address, telephone / mobile / e-mail, GSTIN, PAN, VAT
registration number - with the MDM team's own 28-column template. The rules
the MDM team confirmed on 08.12. and 11.12.2026 are what this audit holds
the class LCL_GEN to:

  - an empty cell changes nothing, and nothing is emptied (#BLANK# refused);
  - only a cell that differs from what SAP holds is sent;
  - telephone, mobile and e-mail are added, never replaced or deleted;
    number 1 of each kind is the standard one;
  - the standard address of the business partner only, named by its GUID;
  - a GSTIN is checked before it is sent: 15 characters, the PAN inside it,
    the GST state code of the region in front;
  - a row with a fault is not posted, in part or at all;
  - what a productive run posted is read again.

And the standing constraints: everything through CL_MD_BP_MAINTAIN (the
program's LCL_CVIS=>POST), no statement that writes a table.
"""
import os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
P = 'src/zsds_cust_tmpl_download.prog.abap'
RAW = open(os.path.join(ROOT, P), encoding='utf-8').read()
XML = open(os.path.join(ROOT, 'src/zsds_cust_tmpl_download.prog.xml'), encoding='utf-8').read()
# comments out: a line that starts with * and what follows " outside a literal
SRC = '\n'.join('' if l.startswith('*') else re.sub(r'(?<![`|\'\w])"[^\n]*', '', l) for l in RAW.split('\n'))

HEAD = ['Customer', 'Business Partner', 'Name', 'Name 2', 'Name 3', 'Name 4', 'Street', 'Street 2', 'Street 3',
        'Street 4', 'Street 5', 'District', 'Postal Code', 'City', 'Country / Region', 'Region', 'Telephone No 1',
        'Telephone No 2', 'Telephone No 3', 'Mobile no 1', 'Mobile no 2', 'Mobile no 3', 'emailid 1', 'emailid 2',
        'emailid 3', 'Tax Number 3', 'Permanent account number', 'VAT Registration No.']
bad = []
m = re.search(r'CLASS lcl_gen IMPLEMENTATION\.(.*?)\nENDCLASS\.', SRC, re.S)
if not m:
    print('LCL_GEN not found in ' + P + ' - the general data change is not in the program')
    sys.exit(1)
G = m.group(1)


def meth(name):
    x = re.search(r'\n\s*METHOD %s\.(.*?)\n\s*ENDMETHOD\.' % re.escape(name), G, re.S)
    return x.group(1) if x else ''


def need(what, pat, text=None, flags=re.S):
    if not re.search(pat, G if text is None else text, flags):
        bad.append(what)


# ---- the template
h = re.findall(r'`([^`]*)`', meth('head'))
if h != HEAD:
    bad.append('HEAD is not the 28 headings of the MDM team\'s template, in its order - a file of theirs is not '
               'read, and a downloaded file is not theirs')
need('an address column of the template goes to another address field than BP shows it under',
     r"WHEN 7\s+THEN `STREET`\s+WHEN 8\s+THEN `STR_SUPPL1`\s+WHEN 9\s+THEN `STR_SUPPL2`\s+WHEN 10 THEN `STR_SUPPL3`\s+"
     r"WHEN 11 THEN `LOCATION`\s+WHEN 12 THEN `DISTRICT`\s+WHEN 13 THEN `POSTL_COD1`\s+WHEN 14 THEN `CITY`\s+"
     r"WHEN 15 THEN `COUNTRY`\s+WHEN 16 THEN `REGION`", meth('adr_field'))

ONE = meth('one')
# ---- an empty cell changes nothing; nothing is emptied; only what differs is sent
need('an empty cell is sent - it would empty the field (name / address)',
     r"IF lv_new IS INITIAL\.\s*\n\s*CONTINUE\.", ONE)
need('#BLANK# empties a name or address field - this option does not empty fields',
     r"IF lv_new = gc_clear\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'", ONE)
need('a cell that is what SAP holds already is sent again (name / address)',
     r"IF lv_new = lv_old\.\s*\n\s*CONTINUE\.", ONE)
need('an empty or unchanged tax number is sent',
     r"IF lv_tnew IS INITIAL OR lv_tnew = lv_tolds\.\s*\n\s*CONTINUE\.", ONE)
need('#BLANK# removes a tax number', r"IF lv_tnew = gc_clear\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'", ONE)
need('#BLANK# empties the PAN', r"IF lv_pan_new = gc_clear\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'", ONE)
if re.search(r'\bgc_d\b', G):
    bad.append('LCL_GEN deletes something (task D) - telephone, mobile, e-mail and tax numbers are added or '
               'changed, never removed')

# ---- the customer and its partner
need('a customer without business partner is posted - SAP answers "Business partner GUID is blank"',
     r"DATA\(lv_bp\) = mo_cfg->cust_bp\( lv_kunnr \)\.\s*\n\s*IF lv_bp IS INITIAL\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'"
     r"(?:(?!ENDIF).)*RETURN\.", ONE)
need('customer and business partner of a row are not held against each other',
     r"IF lv_kunnr IS NOT INITIAL AND lv_k2 <> lv_kunnr\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'(?:(?!ENDIF).)*RETURN\.", ONE)
need('the partner of the change is not named by its GUID',
     r"ls_bp-header-object_task\s*=\s*gc_u\.\s*\n\s*ls_bp-header-object_instance-bpartnerguid\s*=\s*ls_now-guid\.", ONE)

# ---- the address: the standard address, by its GUID
need('the address change is not sent to the standard address of the partner by its GUID',
     r"ls_adr-task\s*=\s*gc_u\.\s*\n\s*ls_adr-data_key-operation\s*=\s*gc_stdadr\.\s*\n\s*ls_adr-data_key-guid\s*=\s*ls_now-aguid\.", ONE)
# ---- a partner that lost its address at go-live, while the customer (KNA1) kept its own
need('a partner without address is refused, or gets one without its country',
     r"IF lv_newadr = abap_true\.\s*\n\s*IF ls_adr-data-postal-datax-country = abap_false OR ls_adr-data-postal-data-country IS INITIAL\.\s*\n"
     r"\s*mo_log->add\([^.]*iv_type = 'E'(?:(?!ENDIF).)*ELSE\.\s*\n\s*ls_adr-task = gc_i\.\s*\n"
     r"\s*APPEND ls_adr TO ls_bp-central_data-address-addresses\.", ONE)
need('a new address of the partner is made of the row\'s cells alone - SAP makes the customer\'s address like it and '
     'what the row leaves empty is gone',
     r"IF lv_newadr = abap_true\.(?:(?!ENDMETHOD).)*?DATA\(lv_kval\) = VALUE string\( ls_now-kcells\[ lv_kc \] OPTIONAL \)\."
     r"(?:(?!ENDMETHOD).)*?IF sy-subrc <> 0 OR <lv_kx> = abap_true\.\s*\n\s*CONTINUE\.(?:(?!ENDMETHOD).)*?<lv_kd> = lv_kval\.", ONE)
need('a row that changes a name or a tax number alone creates an address',
     r"DATA\(lv_newadr\) = xsdbool\( ls_now-aguid IS INITIAL AND lv_rowadr = abap_true \)\.", ONE)
need('the numbers of the customer\'s own address are lost when the partner gets its address',
     r"phones\( EXPORTING is_row = is_row is_now = ls_now iv_kunnr = lv_kunnr iv_keep = lv_newadr(?:(?!ENDMETHOD).)*?"
     r"mails\( EXPORTING is_row = is_row is_now = ls_now iv_kunnr = lv_kunnr iv_keep = lv_newadr", ONE)
need('PHONES does not carry the customer\'s own numbers over', r"IF iv_keep = abap_true\.\s*\n\s*LOOP AT is_now-ktel INTO", meth('phones'))
need('MAILS does not carry the customer\'s own e-mail addresses over', r"IF iv_keep = abap_true\.\s*\n\s*LOOP AT is_now-kmail INTO", meth('mails'))
DL = meth('download')
need('the download does not show what the customer\'s own address has and the partner lacks',
     r"IF ls_now-partner IS NOT INITIAL AND ls_now-kadr IS NOT INITIAL\.(?:(?!ENDMETHOD).)*?"
     r"IF lv_kv IS NOT INITIAL AND VALUE string\( ls_row-cells\[ lv_c \] OPTIONAL \) IS INITIAL\.\s*\n"
     r"\s*ls_row-cells\[ lv_c \] = lv_kv\.", DL)
need('the download mixes the numbers of the customer\'s own address into those of the partner',
     r"IF lv_c >= gc_c_tel1 AND lv_c < gc_c_mob1 AND ls_now-tel IS NOT INITIAL\.\s*\n\s*CONTINUE\.", DL)
need('a row that shows the customer\'s own values does not say so',
     r"WHEN lv_from > 0\s*\n\s*THEN \|\{ lv_from \} cell\(s\) show what the customer's own address", DL)
need('the comparison is made with the customer\'s own address, not with the partner - an unchanged file would '
     'write nothing to the partner',
     r"DATA\(lv_old\) = VALUE string\( ls_now-cells\[ lv_c \] OPTIONAL \)\.", ONE)
need('the customer\'s own address is read although it is the partner\'s',
     r"IF lv_kadr IS NOT INITIAL AND lv_kadr <> rs-adrnr\.", meth('now'))
need('a postal code or a region is sent without its country',
     r"IF \( ls_adr-data-postal-datax-postl_cod1 = abap_true OR ls_adr-data-postal-datax-region = abap_true \)\s*\n"
     r"\s*AND ls_adr-data-postal-datax-country = abap_false AND ls_now-land IS NOT INITIAL\.\s*\n"
     r"\s*ls_adr-data-postal-data-country\s*=\s*ls_now-land\.", ONE)
need('the standard address is not read as of today (BUT021_FS, XXDEFAULT)',
     r"FROM but021_fs\s*\n\s*WHERE partner = @iv_partner AND adr_kind = @gc_adkind\s*\n\s*AND valid_from <= @lv_ts AND valid_to >= @lv_ts",
     meth('now'))

# ---- the name, by the partner's category
need('the name of a person is written to the organisation fields',
     r"WHEN gc_person\.(?:(?!WHEN gc_group).)*bp_person-lastname\s*=\s*lv_new\.(?:(?!WHEN gc_group).)*bp_person-firstname\s*=\s*space\.", ONE)

# ---- telephone, mobile, e-mail
PH, ML = meth('phones'), meth('mails')
need('a number the address has already is added a second time',
     r"IF norm\( ls_p-val \) = lv_nn\.\s*\n\s*lv_hit = sy-tabix\.", PH)
need('a new number is not added (task I)',
     r"IF ls_p-new = abap_true\.\s*\n\s*ls_ph-contact-task\s*=\s*gc_i\.\s*\n\s*ls_ph-contact-data-telephone\s*=\s*ls_p-val\.", PH)
# Cipla, 17.12.2026 (BP 1000669723): "Assignment of usage AD_DEFAULT / AD_MBDEFAU to communication type TEL not
# unique" (AM 605) - the row took the default from the entry that had it and gave it to a new one. This system keeps
# a default as a period (ADRU), and SAP refuses that. No default is moved: number 1 is written INTO the default entry.
need('"Telephone No 1" / "Mobile no 1" is not written into the entry that is the default of its kind',
     r"lv_old\s*= <ls_s>-val\.\s*\n\s*<ls_s>-was\s*= lv_old\.\s*\n\s*<ls_s>-val\s*= ls_w-val\.\s*\n\s*<ls_s>-xval = abap_true\.", PH)
need('the number that stood in the default entry is lost when number 1 takes its place',
     r"<ls_s>-xval = abap_true\.\s*\n\s*APPEND VALUE #\( val = lv_old mob = ls_w-mob new = abap_true kept = abap_true", PH)
need('a number 1 that is on the address in another entry is added again instead of changing places',
     r"<ls_s>-val\s*= <ls_h>-val\.\s*\n\s*<ls_s>-xval\s*= abap_true\.(?:(?!ENDLOOP).)*<ls_h>-val\s*= lv_old\.\s*\n\s*<ls_h>-xval\s*= abap_true\.", PH)
need('the number the download shows first is written again by an unchanged file',
     r"IF lv_hit = lv_slot OR lv_slot = 0\.\s*\n\s*CONTINUE\.", PH)
need('an existing entry is changed in more than its number - its flags and default period are SAP\'s',
     r"ls_ph-contact-task\s*= gc_u\.\s*\n\s*ls_ph-contact-data-consnumber = ls_p-cons\.\s*\n"
     r"\s*ls_ph-contact-data-telephone\s*= ls_p-val\.\s*\n\s*ls_ph-contact-datax-telephone = abap_true\.\s*\n\s*ENDIF\.", PH)
need('an existing e-mail entry is changed in more than its address',
     r"ls_sm-contact-task\s*= gc_u\.\s*\n\s*ls_sm-contact-data-consnumber = ls_p-cons\.\s*\n"
     r"\s*ls_sm-contact-data-e_mail\s*= ls_p-val\.\s*\n\s*ls_sm-contact-datax-e_mail\s*= abap_true\.\s*\n\s*ENDIF\.", ML)
need('"emailid 1" is not written into the standard entry',
     r"<ls_s>-was\s*= lv_old\.\s*\n\s*<ls_s>-val\s*= ls_w-val\.\s*\n\s*<ls_s>-xval = abap_true\.\s*\n"
     r"\s*APPEND VALUE #\( val = lv_old new = abap_true kept = abap_true \) TO lt_plan\.", ML)
for body, what in ((PH, 'PHONES'), (ML, 'MAILS')):
    # a default flag is set for the first numbers of an address that has none, and nowhere else
    at = body.find('IF lv_empty = abap_true.\n      LOOP AT lt_plan ASSIGNING')
    if at < 0:
        bad.append(f'{what}: the first numbers of an address that has none do not get their default flags')
    for m_ in re.finditer(r"-std\s*=\s*abap_true\.|-r3\s*=\s*gc_mobile\.", body):
        if at < 0 or m_.start() < at:
            bad.append(f'{what}: a default flag is set on an address that has numbers - SAP refuses a second default '
                       f'(AM 605, BP 1000669723)')
            break
    if re.search(r"(std_no|-std|-r3|r_3_user)\s*=\s*(abap_false|space|gc_mob)\.", body) and \
       re.search(r"x(std|r3)\s*=\s*abap_true", body):
        bad.append(f'{what}: the default is taken from the entry that has it (AM 605, BP 1000669723)')
FK = meth('first_of_kind')
need('a first number of its kind that SAP did not make the default is left so, without a word',
     r"first_of_kind\( is_row = is_row iv_kunnr = lv_kunnr iv_bp = lv_bp \)\.\s*\n\s*verify\(", ONE)
need('the default of a first number is asked for although the address has a default of that kind',
     r"IF lv_found = abap_false OR lv_hasdf = abap_true OR ls_mine-cons IS INITIAL\.\s*\n\s*CONTINUE\.", FK)
need('a refusal of the default of a first number fails the row that was saved',
     r"DATA\(lo_own\)\s*= NEW lcl_log\( \)\.\s*\n\s*DATA\(lo_cvis\) = NEW lcl_cvis\( lo_own \)\.", FK)
need('"made the default" is written without reading the entry again',
     r"SELECT SINGLE r3_user FROM adr2\s*\n\s*WHERE addrnumber = @ls_now-adrnr AND consnumber = @ls_mine-cons"
     r"(?:(?!ENDMETHOD).)*IF lv_done = abap_true AND \( \( lv_mob = abap_true AND lv_r3now = gc_mobile \)", FK)
need('number 1 that is on the address but not the first of its kind is not reported',
     r"ELSEIF lv_k = 1 OR lv_k = 4 OR lv_k = 7\.(?:(?!ENDMETHOD).)*BP shows", meth('verify'))
need('R_3_USER is not written as the code SAP reads (2 a mobile, 3 the standard mobile)',
     r"IF ls_p-r3 = gc_mobile\.\s*\n\s*ls_ph-contact-data-r_3_user = gc_mobile\.\s*\n\s*ELSE\.\s*\n\s*ls_ph-contact-data-r_3_user = '2'\.", PH)
need('a new e-mail address is not added (task I)',
     r"IF ls_p-new = abap_true\.\s*\n\s*ls_sm-contact-task\s*=\s*gc_i\.\s*\n\s*ls_sm-contact-data-e_mail\s*=\s*ls_p-val\.", ML)
for body, what in ((PH, 'PHONES'), (ML, 'MAILS')):
    if not re.search(r"DATA lt_plan TYPE tt_plan\.\s*\n\s*CLEAR lt_plan\.", body):
        bad.append(f'{what}: the plan of one row is not emptied for the next - the numbers of one customer go to another')

# ---- GSTIN
GS = meth('gstin_ok')
need('a GSTIN is sent without being checked', r"IF lv_t = 1 AND lv_land = 'IN'\s*\n\s*AND gstin_ok\((?:(?!\)\s*=).)*\) = abap_false\.\s*\n\s*CONTINUE\.", ONE)
need('a GSTIN of another length than 15 passes', r"IF strlen\( lv_g \) <> 15\.", GS)
need('a GSTIN with another PAN inside than the customer\'s passes',
     r"ELSEIF lv_g\+2\(10\) <> lv_p\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'(?:(?!ENDIF).)*rv = abap_false\.", GS)
need('a GSTIN with another state code than the region\'s passes',
     r"IF lv_g\(2\) <> lv_sc\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'(?:(?!ENDIF).)*rv = abap_false\.", GS)
need('the GST state codes are read by a name SAP does not check, with no net - or the failure is not said',
     r"TRY\.\s*\n\s*SELECT SINGLE \('LEGAL_STATE_CODE'\) FROM \('J_1ISTATECDM'\)(?:(?!ENDTRY).)*"
     r"CATCH cx_sy_dynamic_osql_error INTO DATA\(lx_sc\)\.\s*\n\s*mo_log->add\(", GS)
need('a region without GST state code lets the GSTIN pass unchecked',
     r"IF sy-subrc <> 0 OR lv_sc IS INITIAL\.\s*\n\s*mo_log->add\([^.]*iv_type = 'E'(?:(?!ENDIF).)*RETURN\.", GS)

# ---- posting
need('a row with a fault is posted in part',
     r"IF mo_log->has_error\( lv_row \) = abap_true OR lv_ok_ph = abap_false OR lv_ok_ml = abap_false\.\s*\n"
     r"\s*mo_log->add\([^.]*'Row not posted[^.]*\.\s*\n\s*RETURN\.(?:(?!ENDMETHOD).)*mo_cvis->post\(", ONE)
need('a row that changes nothing is sent to SAP',
     r"IF lv_any = abap_false\.\s*\n\s*mo_log->add\([^.]*\.\s*\n\s*RETURN\.(?:(?!ENDMETHOD).)*mo_cvis->post\(", ONE)
need('the customer is sent although only the partner changes (or the PAN is sent without the customer)',
     r"IF lv_pcust = abap_true\.\s*\n\s*ls_cust-header-object_instance-kunnr = lv_kunnr\.\s*\n"
     r"\s*ls_cust-header-object_task\s*=\s*gc_u\.\s*\n\s*ls_cvis-customer = ls_cust\.", ONE)
need('what a productive run posted is not read again',
     r"IF lv_ok = abap_true AND p_test = abap_false\.\s*\n(?:\s*first_of_kind\([^\n]*\n)?\s*verify\(", ONE)
need('what the row fills is not cleared for the next row',
     r"CLEAR: ls_bp, ls_cust, ls_adr, lt_chg, lt_head, lv_c, lv_any, lv_pcust\.", ONE)
if re.search(r"^\s*(INSERT|UPDATE|MODIFY|DELETE)\s+(FROM\s+)?(adrc|adr2|adr6|but000|but020|but021_fs|kna1|dfkkbptaxnum)\b",
             G, re.I | re.M):
    bad.append('LCL_GEN writes a table itself - master data goes through CL_MD_BP_MAINTAIN only')
if re.search(r"CALL FUNCTION", G):
    bad.append('LCL_GEN calls a function module - posting is LCL_CVIS=>POST; a new function module needs its '
               'entry in tools/sap_function_modules.json and a check here')

# ---- the option on the screen and in the program's flow
for what, pat in (
    ('the option is not on the selection screen', r"p_gen RADIOBUTTON GROUP g1\."),
    ('the option does not choose its template', r"WHEN p_gen\. rv = gc_tmpl_gen\."),
    ('the option has no file name of its own', r"WHEN p_gen\. rv = 'GENERAL_DATA'\."),
    ('an upload of the option goes to the customer creation engine',
     r"IF lv_tmpl = gc_tmpl_gen\.(?:(?!ENDMETHOD).)*NEW lcl_gen\( lo_log \)(?:(?!ENDMETHOD).)*RETURN\.\s*\n\s*ENDIF\.\s*\n\s*DATA\(lo_eng\) = NEW lcl_engine\("),
    ('a download of the option goes to the customer creation engine',
     r"IF lv_tmpl = gc_tmpl_gen\.(?:(?!ENDMETHOD).)*lcl_gen=>download\((?:(?!ENDMETHOD).)*RETURN\.\s*\n\s*ENDIF\.\s*\n\s*DATA\(lo_eng\) = NEW lcl_eng\("),
    ('a file of another template is not told from this one (FIT / OTHER_FIT)',
     r"ELSEIF iv_tmpl = gc_tmpl_gen\.\s*\n\s*lt_want = lcl_gen=>want\( \)\."),
    ('a general data file uploaded under another option is not named',
     r"\( tmpl = gc_tmpl_gen\s+name = `General data change` \)"),
):
    if not re.search(pat, SRC, re.S):
        bad.append(what)
if '<KEY>P_GEN</KEY>' not in XML:
    bad.append('P_GEN has no selection text - the screen shows the parameter name')

print('\n'.join(['%d problem(s):' % len(bad)] + ['  - ' + b for b in bad]) if bad else
      'clean - the general data change sends only what differs, adds numbers and never removes, checks a GSTIN '
      'before it is sent, posts no row with a fault and reads again what it posted')
sys.exit(1 if bad else 0)
