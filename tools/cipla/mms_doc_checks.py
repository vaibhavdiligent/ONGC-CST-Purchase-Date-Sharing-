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
         r"IF lv_data CA '\|'\.\s*\n\s*SPLIT lv_data AT '\|' INTO TABLE lt_val\.\s*\n\s*ELSE\.")
else:
    need('a quoted line is split at "|" - a value with a "|" moves every later column',
         r"IF lv_data CS '\"'\.\s*\n.*?ELSE\.\s*\n\s*SPLIT lv_data AT '\|' INTO TABLE lt_val\.")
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

