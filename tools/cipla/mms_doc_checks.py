# Checks shared by both MMS uploads - run by audit_mms_doc.py with SRC and PROG set.
if re.search(r'cmd_ei_api=>maintain_bapi', SRC, re.I):
    fail.append(f'{PROG}: CMD_EI_API=>MAINTAIN_BAPI is called - it does not create a customer in S/4HANA')
if re.search(r'cmd_ei_api=>get_number', SRC, re.I):
    fail.append(f'{PROG}: a customer number is drawn with CMD_EI_API=>GET_NUMBER whether a customer is created or not')
need('doctors are not created through the business partner API', r'cl_md_bp_maintain=>maintain\(')
need('the doctor is not created with its partner (create calls POST with IV_CREATE = X)',
     r'METHOD create\..*?post\( EXPORTING is_doc = ls_doc iv_create = abap_true')
if PROG == 'ZSD_MMS_DOC_UPLD':
    need('a comma-separated file is split at "|" only - every value lands in the first column',
         r"IF lv_data NS '\"' AND lv_npipe > lv_ncomma\.\s*\n\s*SPLIT lv_data AT '\|' INTO TABLE lt_val\.\s*\n\s*ELSE\.")
else:
    need('a quoted line is split at "|" - a value with a "|" moves every later column',
         r"IF NOT \( lv_data NS '\"' AND lv_npipe > lv_ncomma \)\.\s*\n.*?ELSE\.\s*\n\s*SPLIT lv_data AT '\|' INTO TABLE lt_val\.")
    need('more columns than the program knows (Gender, 43) run into the last value',
         r"LOOP AT lt_val INTO DATA\(lv_v\) TO 42\.")
    need('the central texts (profit centre, cost centre, position, BHQ) are not sent',
         r"APPEND ls_ctx TO ls_data-customer-central_data-text-texts\.")
    need('an existing text is inserted again instead of changed', r"tdobject = 'KNA1' AND tdname = @lv_tdname")
    need('the central texts go with text IDs that do not exist (Z002-Z005; QA 03.12.2026: 12-15)',
         r"\( id = text_id\( '12' \) val = .*?profit_centre.*?\( id = text_id\( '13' \) val = .*?cost_centre.*?"
         r"\( id = text_id\( '14' \) val = .*?position_id.*?\( id = text_id\( '15' \) val = .*?bhq")
    need('an existing employee is looked for on the address search term only - created in S/4HANA he is not '
         'found and created again at every upload (QA, 06.12.2026)',
         r"FROM but000 AS b\s*\n\s*INNER JOIN cvi_cust_link AS l ON l~partner_guid = b~partner_guid\s*\n\s*"
         r"INNER JOIN kna1 AS k ON k~kunnr = l~customer.*?WHERE b~bu_sort1 = @lta_code-code\s*\n\s*AND k~ktokd = @co_ktokd")
    need('the customers of the previous file stay in TA_KNA1 when this file finds no address',
         r"FORM customer_chek \..*?REFRESH : ta_adrc, ta_kna1\.")
    need('a new employee named twice in one file is created twice',
         r"READ TABLE ta_xd01 TRANSPORTING NO FIELDS WITH KEY search_term1 = wa_file-search_term1\.\s*\n\s*"
         r"IF sy-subrc = 0\.\s*\n\s*MODIFY ta_xd01 FROM wa_xd01 INDEX sy-tabix\.")
    need('the employee code is compared in another case than SAP keeps search terms',
         r"READ TABLE ta_kna1 INTO wa_kna1 WITH KEY sort1 = lv_code ktokd = co_ktokd BINARY SEARCH\.")
    if re.search(r"id = 'Z00[2-5]'", SRC):
        fail.append(f'{PROG}: a central text goes with text ID Z002-Z005 - "Text ID Z005 is not valid for object KNA1"')
    if re.search(r'central_data-central-data-werks', SRC, re.I):
        fail.append(f'{PROG}: the licence plant is written into KNA1-WERKS, the customer\'s own plant')
    need('the appointment date goes into ZSD_LICENSE_CHK as DD.MM.YYYY instead of a date',
         r"ls_lic-appoint_dt = \|\{ wa_xd01-appoint_date\+6\(4\) \}\{ wa_xd01-appoint_date\+3\(2\) \}\{ wa_xd01-appoint_date\(2\) \}\|\.")
need('the CR of a Windows line end stays in the last column',
     r"FORM convert_al11_wa.*?REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf\(1\) IN lv_data")
need('an empty line becomes a customer without a name', r"IF lv_blank CO ',\|\"?'\.\s*\n\s*CONTINUE\.")
need('the tax classifications go without country and category (one line, overwritten six times)',
     r'ls_ti-data_key-aland = co_country\.\s*\n\s*ls_ti-data_key-tatyp = lv_tatyp\.')
need('the title text goes into the title key', r'DATA\(lv_title\) = title_key\( is_doc-title \)\.')
need('a new customer has no reconciliation account', r'ls_cc-data-akont\s+= recon\( \)\.')
need('validation leftovers are not discarded before posting',
     r'validate_single\(.*?ENDTRY\.\s*\n\s*discard\( \)\.')
need('SAP\'s customer / supplier buffers are not emptied after a doctor',
     r"CALL METHOD \('CMD_EI_API'\)=>\('INITIALIZE'\)\.")
need('the commit\'s RETURN is not read', r"BAPI_TRANSACTION_COMMIT'\s*\n\s*EXPORTING wait\s+= abap_true\s*\n\s*IMPORTING return = ls_cret\.")
need('a creation is not checked: a partner without its customer (MDS_PPO2) is reported as created',
     r'SELECT SINGLE customer FROM cvi_cust_link WHERE partner_guid = @lv_guid INTO @lv_kunnr\.\s*\n\s*IF lv_kunnr IS INITIAL\.')
need('a new doctor\'s mobile and e-mail are not on the partner\'s address',
     r'APPEND ls_bph TO ls_adr-data-communication-phone-phone\..*?APPEND ls_bpm TO ls_adr-data-communication-smtp-smtp\.')
need('an existing doctor\'s mobile is added again instead of changed by its number',
     r'IF NOT line_exists\( lt_mob\[ tel_number = is_doc-mbl \] \)\.')
need('SAP messages could start the credit update: only F2 170 may be a success message',
     r"DATA\(lv_ty\) = COND bdc_mart\( WHEN is_ret-type CA 'EAX' THEN 'E' ELSE 'W' \)\.")


# ---- CRQ 07.12.2026, ZSD_MMS_SUCC_FACT_UPLD: "Account" instead of "Customer" in the log, employees
# without a log line, file never archived (and deleted all the same)
if PROG == 'ZSD_MMS_SUCC_FACT_UPLD':
    need('the creation is logged in S/4HANA\'s words ("Account ... has been created") - Cipla reads "Customer <number>"',
         r"IF lwa_mess-msgid = 'F2' AND lwa_mess-msgnr = '170' AND lwa_mess-msgtyp = lc_s\.\s*\n\s*"
         r"lv_str = \|Customer \{ condense\( CONV string\( lwa_mess-msgv1 \) \) \} has been created")
    need('an employee SAP gave no success and no error message for has no line in the log',
         r"IF lv_logged = abap_false\.\s*\n\s*CLEAR wa_msg\.\s*\n\s*wa_msg-old_emp\s+= u_wa_xd01-search_term1\..*?"
         r"Customer not created - SAP returned neither")
    need('an existing employee SAP gave no message for has no line in the log',
         r"IF lv_logged = abap_false\.\s*\n\s*CLEAR wa_msg\.\s*\n\s*wa_msg-old_emp\s+= u_wa_xd02-search_term1\.")
    need('the text of the message before is logged again (LV_STR not cleared in the loop)',
         r"CONTINUE\.\s*\n\s*ENDIF\.\s*\n\s*CLEAR lv_str\.\s*\n\s*CALL FUNCTION 'FORMAT_MESSAGE'")
    if len(re.findall(r"SELECT MAX\( cr_time \) FROM zsd_mms_suc_fact WHERE cr_date = @sy-datum INTO @lv_last\.\s*\n\s*"
                      r"IF lv_last > lv_time\.\s*\n\s*lv_time = lv_last\.", SRC)) < 2:
        fail.append(f'{PROG}: log lines of a second file or run in the same seconds take the place of the lines before')
    need('the job log does not say how many employees were read, are created and are changed',
         r"employee row\(s\) read, \{ lines\( ta_xd01 \) \} to create")
    need('the licence rows of the file before are written again with the next', r"REFRESH ta_license\.\s*\n\s*CLEAR wa_xd02\.")
    if re.search(r"'ARCHIVFILE_SERVER_TO_SERVER'", SRC):
        fail.append(f'{PROG}: archived with ARCHIVFILE_SERVER_TO_SERVER - paths are cut at 70 characters')
    if re.search(r"Archieve", SRC):
        fail.append(f'{PROG}: the archive folder is looked for as "Archieve", one level up - it does not exist')
    need('the file is not archived to <inbound folder>/Archive/',
         r"CONSTANTS lc_archive_folder TYPE string VALUE `Archive/`\.\s*\n\s*c_arcpath = \|\{ c_arcpath \}\{ lc_archive_folder \}\|\.")
    need('the file is deleted although it did not reach the archive',
         r"FORM archive_file.*?TRANSFER lv_data TO u_arcpath\..*?IF lv_step IS INITIAL\.\s*\n\s*DELETE DATASET u_file\.\s*\n\s*ELSE\.")
    if re.search(r"'EPS_GET_DIRECTORY_LISTING'", SRC):
        fail.append(f'{PROG}: the folder is listed with EPS_GET_DIRECTORY_LISTING - file names are cut at 40 characters')
    need('the extension is taken after the first dot - report_IPROMO_071226161401.csv.csv is passed over in silence',
         r"substring_after\( val = lwa_files-name sub = '\.' occ = -1 \)")
    need('a path without its closing separator puts the file name onto the folder name',
         r"CONCATENATE lv_path '/' INTO lv_path\.")
    for what, pat in (('a missing AL11 path', r"No AL11 path in ZPARAM_TABLE"), ('an unreadable folder', r"could not be read \(EPS2_GET"),
                      ('no matching file', r"No file named \{ co_file \} in"), ('a file that is no .csv', r"skipped - not a \.csv file"),
                      ('a file that cannot be opened', r"could not be opened: \{ lv_omsg \}")):
        need(f'{what} ends the job without a word in the job log', pat)
    if re.search(r"OPEN DATASET (?![^.]*\bMESSAGE\b)[^.]*\.", SRC):
        fail.append(f'{PROG}: an OPEN DATASET has no MESSAGE addition')

# ---- CRQ 07.12.2026: 6 of 22 employees not created - a line without any quoted value was split at '|'
need('a line without quotes is split at | instead of at the comma - the whole line becomes the first column',
     r"DATA\(lv_npipe\)\s+= count\( val = lv_data sub = `\|` \)\.\s*\n\s*DATA\(lv_ncomma\) = count\( val = lv_data sub = `,` \)\.\s*\n\s*"
     r"IF (?:NOT \( )?lv_data NS '\"' AND lv_npipe > lv_ncomma")
if re.search(r"IF lv_data CS '\"'\.|IF lv_data CA '\|'\.", SRC):
    fail.append(f'{PROG}: the separator is chosen by whether the line has a quote or a | - not by what separates its columns')

if PROG == 'ZSD_MMS_SUCC_FACT_UPLD':
    need('a new customer is reported as created without its company code and sales area being read again',
         r"SELECT SINGLE @abap_true FROM knb1 WHERE kunnr = @lv_kunnr AND bukrs = @co_bukrs INTO @lv_cc_ok\..*?"
         r"FROM knvv\s*\n\s*WHERE kunnr = @lv_kunnr AND vkorg = @co_vkorg AND vtweg = @co_vtweg AND spart = @co_spart\s*\n\s*"
         r"INTO @lv_sa_ok\.\s*\n\s*IF lv_cc_ok = abap_false OR lv_sa_ok = abap_false\.\s*\n\s*err\(")
    need('the creation line does not name the whole sales area', r"sales area \{ co_vkorg \}/\{ co_vtweg \}/\{ co_spart \}\|\.")
    need('the sales area is not sent with its three keys',
         r"ls_sa-data_key-vkorg = co_vkorg\.\s*\n\s*ls_sa-data_key-vtweg = co_vtweg\.\s*\n\s*ls_sa-data_key-spart = co_spart\.")

# ---- 11.12.2026: "changes of address, phone number, e-mail of an existing employee are not updated in BP"
need('a change sends address, mobile and e-mail with the customer only - SAP takes a customer\'s address from its '
     'business partner and drops them; BP never shows the change',
     r"ls_pad-task\s*= c_upd\.\s*\n\s*ls_pad-data_key-operation = 'XXDFLT'\.\s*\n\s*ls_pad-data_key-guid\s*= lv_aguid\..*?"
     r"APPEND ls_pph TO ls_pad-data-communication-phone-phone\..*?APPEND ls_psm TO ls_pad-data-communication-smtp-smtp\..*?"
     r"APPEND ls_pad TO ls_data-partner-central_data-address-addresses\.")
if re.search(r"customer-central_data-address-communication", SRC):
    fail.append(f'{PROG}: mobile / e-mail are sent with the customer - ignored by SAP on a change, and beside the '
                f'partner\'s they could be added twice')
need('the partner\'s address is not named by its GUID (BUT020), or its standard address is read without its period',
     r"SELECT SINGLE address_guid FROM but020\s*\n\s*WHERE partner = @lv_bp AND addrnumber = @lv_adrn INTO @lv_aguid\..*?"
     r"FROM but021_fs\s*\n\s*WHERE partner = @lv_bp AND adr_kind = 'XXDEFAULT'\s*\n\s*AND valid_from <= @lv_now AND valid_to >= @lv_now")
need('the partner\'s numbers are read under "no person" only',
     r"FROM adr2\s*\n\s*WHERE addrnumber = @lv_padr AND \( r3_user = '2' OR r3_user = '3' \)\s*\n\s*ORDER BY")
need('"Changes have been made" is logged without reading the mobile, the e-mail and the address again',
     r"msgnr = '056' msgspra = sy-langu \) TO et_mess\..*?FROM adr2\s*\n\s*WHERE addrnumber = @lv_padr AND tel_number = @is_doc-mbl.*?"
     r"FROM adr6\s*\n\s*WHERE addrnumber = @lv_padr AND smtp_addr = @is_doc-email.*?FROM adrc.*?err\( EXPORTING iv_text = \|NOT taken over by SAP")
# ---- 11.12.2026 (2): "Address is not properly updated" - a short new address above streets 2-5 of the old one
need('on a change the five lines of the address are sent only where filled - a shorter address leaves streets 2-5 '
     'of the address before (CRQ, partner 1040052984)',
     r"lv_lines = xsdbool\( is_doc-street IS NOT INITIAL AND is_doc-street <> co_na \)\.\s*\n\s*IF lv_lines = abap_true\.\s*\n"
     r"\s*ls_pad-data-postal-data-street\s*= is_doc-street\.\s*\n\s*ls_pad-data-postal-datax-street\s*= abap_true\.\s*\n"
     r"\s*ls_pad-data-postal-data-str_suppl1\s*= is_doc-street1\.\s*\n\s*ls_pad-data-postal-datax-str_suppl1\s*= abap_true\.\s*\n"
     r"\s*ls_pad-data-postal-data-str_suppl2\s*= is_doc-street2\.\s*\n\s*ls_pad-data-postal-datax-str_suppl2\s*= abap_true\.\s*\n"
     r"\s*ls_pad-data-postal-data-str_suppl3\s*= is_doc-street3\.\s*\n\s*ls_pad-data-postal-datax-str_suppl3\s*= abap_true\.\s*\n"
     r"\s*ls_pad-data-postal-data-location\s*= is_doc-street4\.\s*\n\s*ls_pad-data-postal-datax-location\s*= abap_true\.")
need('the flag for "the file has an address" is not cleared before it is set (carried over from the record before)',
     r"DATA lv_lines TYPE abap_bool\.\s*\n\s*CLEAR lv_lines\.")
need('a file without an address (street "NA") empties streets 2-5',
     r"ELSE\.\s*\n\s*mc_pad street     is_doc-street\.\s*\n\s*mc_pad str_suppl1 is_doc-street1\.")
need('the read after a change does not check streets 2-5 - a line of the old address still there is not reported',
     r"SELECT street, str_suppl1, str_suppl2, str_suppl3, location, city1, post_code1 FROM adrc.*?"
     r"OR \( lv_lines_chk = abap_true\s*\n\s*AND \(\s*to_upper\( ls_adrc_now-str_suppl1 \) <> to_upper\( is_doc-street1 \)\s*\n"
     r"\s*OR to_upper\( ls_adrc_now-str_suppl2 \) <> to_upper\( is_doc-street2 \)\s*\n"
     r"\s*OR to_upper\( ls_adrc_now-str_suppl3 \) <> to_upper\( is_doc-street3 \)\s*\n"
     r"\s*OR to_upper\( ls_adrc_now-location \)\s*<> to_upper\( lv_line5 \)")
# Syntax error at activation, 11.12.2026: "IS_DOC-STREET4 must be a character-like data object". STREET4
# is typed with the dictionary type LOCATION, which abaplint does not know - in the system it is no
# character field, and a string function does not take it. No component of that type goes into one.
_loc = set(re.findall(r'^\s*(\w+)\s+TYPE location\s*,', SRC, re.M | re.I))
for _c in sorted(_loc):
    for _m in re.finditer(r'\b(to_upper|to_lower|condense|strlen|substring\w*|replace|shift_left|shift_right|to_mixed)\(\s*'
                          r'(?:val\s*=\s*)?\w+-' + _c + r'\b', SRC, re.I):
        fail.append(f'{PROG}: {_m.group(0)} ...) - {_c.upper()} has the dictionary type LOCATION, which is not '
                    f'character-like: the program does not activate. Move it to a field of type ADRC-LOCATION first')
    if re.search(r'\|[^|\n]*\{\s*\w+-' + _c + r'\b', SRC, re.I):
        fail.append(f'{PROG}: {_c.upper()} (dictionary type LOCATION) stands in a string template - not character-like')
need('the fifth address line is compared without a character field of its own (STREET4 is not character-like)',
     r"DATA lv_line5 TYPE adrc-location\.\s*\n\s*CLEAR lv_line5\.\s*\n\s*lv_line5 = is_doc-street4\.")
need('a partner without a standard address is reported as changed',
     r"IF lv_aguid IS INITIAL\.\s*\n\s*lv_note = \|Business partner.*?IF lv_note IS NOT INITIAL\.\s*\n\s*err\(")
need('a new mobile number SAP refuses (AM 605) costs the whole change',
     r"IF NOT \( ls_m5-msgid = 'AM' AND ls_m5-msgnr = '605' \)\.\s*\n\s*lv_only_tel = abap_false\..*?"
     r"DELETE ls_ad5-data-communication-phone-phone WHERE contact-task = c_ins\..*?lv_saved = save\( EXPORTING is_data = ls_notel")
need('a new mobile number SAP refuses as the default one (AM 605) is given up without being sent as a mobile '
     'number without the default flag (ZFI_VEND_HONC defect 764; BP 1000669723, 17.12.2026)',
     r"IF <ls_ph6>-contact-data-r_3_user = c_mobile\.\s*\n\s*<ls_ph6>-contact-data-r_3_user = '2'\.\s*\n\s*lv_plain = abap_true\..*?"
     r"lv_saved = save\( EXPORTING is_data = ls_plain CHANGING ct_mess = et_mess \)\.")
need('the change is posted without the number although SAP took it without the default flag',
     r"et_mess = lt_mess1\.\s*\n\s*ENDIF\.\s*\n\s*ENDIF\.\s*\n(?:\s*\n)*\s*IF lv_saved = abap_false\.\s*\n\s*DATA ls_notel TYPE cvis_ei_extern\.")
need('a mobile number that is on the partner but not as its default one is not reported',
     r"WHERE addrnumber = @lv_padr AND r3_user = '3' INTO @DATA\(lv_dfmob\)\.\s*\n\s*IF sy-subrc <> 0\.\s*\n\s*lv_note = \|Mobile")
need('SAP\'s address memory is not emptied with the partner\'s buffers',
     r"METHOD discard\.(?:(?!ENDMETHOD).)*CALL FUNCTION 'ADDR_MEMORY_CLEAR'\s*\n\s*EXPORTING\s+force\s*= abap_true")

# ---- 23.12.2026 (CRQ, ZSD_MMS_DOC_LOG): every second new doctor refused with "Parameter IV_X_SAVE is ' ' for FM
# BUPA_CREATE_FROM_DATA. It should be 'A'". The credit limit update of the customer just created (CL_UKM_FACADE)
# ended in a bare COMMIT WORK and left the partner's memory for the next customer; its errors were swallowed.
if 'cl_ukm_facade=>create' in SRC:
    if re.search(r"save_all\([^.]*\)\.\s*\n\s*COMMIT WORK", SRC):
        fail.append(f'{PROG}: the credit data of a new customer are committed with a bare COMMIT WORK - the business '
                    'partner keeps its memory and the next customer is refused ("Parameter IV_X_SAVE")')
    need('after the credit data of a new customer the next record does not get a clean start (BAPI_TRANSACTION_COMMIT '
         'with WAIT, then LCL_DOC_BP=>FRESH_START)',
         r"save_all\([^.]*\)\..*?CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'\s*\n\s*EXPORTING wait\s*= abap_true\s*\n\s*"
         r"IMPORTING return = ls_ukm_ret\.\s*\n\s*lcl_doc_bp=>fresh_start\( \)\.")
    need('a failed credit update of a new customer is swallowed, or leaves its attempt for the next customer',
         r"CATCH cx_root INTO DATA\(lx_ukm\)\.\s*\n\s*lcl_doc_bp=>fresh_start\( iv_undo = abap_true \)\..*?"
         r"MESSAGE lv_ukm_err TYPE 'S'\.")
    need('a commit of the credit data that did not go through is not said',
         r"IF ls_ukm_ret-type CA 'EAX'\.\s*\n.*?MESSAGE lv_ukm_txt TYPE 'S'\.")
    need('FRESH_START does not roll back before it resets, or does not reset',
         r"METHOD fresh_start\.\s*\n\s*IF iv_undo = abap_true\.\s*\n\s*discard\( \)\.\s*\n\s*ELSE\.\s*\n\s*"
         r"reset_bp\( \)\.")
    if re.search(r"CATCH cx_root\.\s*\n\s*ENDTRY\.", SRC):
        fail.append(f'{PROG}: an exception is caught and nothing is said (CATCH cx_root. ENDTRY.)')

# ---- 23.12.2026 (2): the same message must not depend on finding every step that leaves the partner's memory.
# Every record starts with that memory emptied, and no unit of work between two records is closed with a bare
# COMMIT WORK (ZSD_MMS_SUCC_FACT_UPLD: the licence row of a new employee).
need('a record does not start with the business partner\'s memory emptied - what a step before it left refuses it '
     '("Parameter IV_X_SAVE is \' \' for FM BUPA_CREATE_FROM_DATA")',
     r"METHOD post\.\s*\n\s*CLEAR: et_mess, mv_addr_kept\.\s*\n\s*reset_bp\( \)\.")
need('FRESH_START is not there, does not roll back before it resets, or does not reset',
     r"METHOD fresh_start\.\s*\n\s*IF iv_undo = abap_true\.\s*\n\s*discard\( \)\.\s*\n\s*ELSE\.\s*\n\s*"
     r"reset_bp\( \)\.")
if re.search(r"^\s*COMMIT WORK\b", SRC, re.M):
    fail.append(f'{PROG}: a unit of work is closed with a bare COMMIT WORK - the next record does not get a clean '
                'start (BAPI_TRANSACTION_COMMIT with WAIT, then LCL_DOC_BP=>FRESH_START)')
if PROG == 'ZSD_MMS_SUCC_FACT_UPLD':
    need('after the licence row of a new employee the next record does not get a clean start',
         r"MODIFY zsd_license_chk FROM ls_lic\..*?CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'\s*\n\s*EXPORTING wait\s*= "
         r"abap_true\s*\n\s*IMPORTING return = ls_lic_ret\.\s*\n\s*lcl_doc_bp=>fresh_start\( \)\.")
    need('a licence row that was not written, or a commit of it that did not go through, is not said',
         r"MODIFY zsd_license_chk FROM ls_lic\.\s*\n\s*IF sy-subrc <> 0\.\s*\n\s*lcl_doc_bp=>fresh_start\( iv_undo = "
         r"abap_true \)\.\s*\n\s*MESSAGE .*?IF ls_lic_ret-type CA 'EAX'\.\s*\n\s*MESSAGE ")
    need('the licence row of the employee before stays in the work area for the next one',
         r"ENDIF\.\s*\n\s*ENDIF\.\s*\n\s*CLEAR: ls_lic, lv_lic_kunnr\.\s*\n\s*ENDIF\.")

# ---- 24.12.2026: "credit limit should be zero, credit segment to be blank", "Z04 should be there as per image"
# (BP 1040000386, role UKM000). The doctor upload wrote limit 10000 into the segment of the credit control area and
# risk class 006 for every new doctor, over the credit data the business wants: check rule Z04 "No Check", limit
# ZERO in the main credit segment 0000, no other segment from this program.
if PROG == 'ZSD_MMS_DOC_UPLD':
    need('a new doctor does not get check rule Z04 "No Check"',
         r"lc_rule TYPE ukm_check_rule\s+VALUE 'Z04',.*?ls_cms-check_rule = lc_rule\.")
    if re.search(r"VALUE '10000'|ls_sgm-credit_limit = lc_klimk", SRC):
        fail.append(f'{PROG}: a new doctor gets credit limit 10000 - the business wants zero')
    need('the credit limit of a new doctor is not zero as a DEFINED limit (amount empty and X_LIMIT_ZERO), or is '
         'kept by SAP as a request (not authorised)',
         r"CLEAR ls_sgm-credit_limit\.\s*\n\s*ls_sgm-x_limit_zero\s+= abap_true\.\s*\n\s*ls_sgm-limit_chg_date = sy-datum\.\s*\n\s*"
         r"lo_account->set_bp_cms_sgm\( is_bp_cms_sgm\s+= ls_sgm\s*\n\s*i_is_authorized = abap_true \)\.")
    need('the limit of a new doctor goes to another credit segment than the main one (0000)',
         r"lc_main TYPE ukm_credit_sgmnt VALUE '0000',.*?lv_segment = lc_main\.")
    if re.search(r"FROM ukm_kkber2sgm", SRC):
        fail.append(f'{PROG}: the credit segment of a new doctor is taken from the credit control area - a segment '
                    'the business does not want is created ("credit segment to be blank")')
    if re.search(r"ls_cms-risk_class = lc_ctlpc|VALUE '006'", SRC):
        fail.append(f'{PROG}: risk class 006 is written over the risk class of the credit profile')
    need('a risk class the credit profile has is written over',
         r"IF ls_cms-risk_class IS INITIAL\.\s*\n\s*ls_cms-risk_class = lc_risk\.")
    need('the credit data of the doctor before reach the next one (LS_CMS / LS_SGM not cleared)',
         r"DATA ls_cms TYPE ukm_s_bp_cms\.\s*\n\s*CLEAR ls_cms\..*?DATA ls_sgm TYPE ukm_s_bp_cms_sgm\.\s*\n\s*CLEAR ls_sgm\.")
    need('what was saved to SAP Credit Management is not read again, or a difference is not said',
         r"FROM ukmbp_cms WHERE partner = @lv_partner INTO @lv_rule_now\.\s*\n\s*IF sy-subrc <> 0 OR lv_rule_now <> lc_rule\."
         r".*?MESSAGE lv_ukm_r TYPE 'S'\..*?FROM ukmbp_cms_sgm\s*\n\s*WHERE partner = @lv_partner AND credit_sgmnt = @lc_main"
         r".*?IF sy-subrc <> 0 OR lv_lim_now <> 0 OR lv_zero_now = abap_false\..*?MESSAGE lv_ukm_l TYPE 'S'\.")

