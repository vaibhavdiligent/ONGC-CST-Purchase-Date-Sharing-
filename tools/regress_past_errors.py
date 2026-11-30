"""Every error these programs have shown in the system, put back and caught.

Each case below is an error that reached the ABAP editor, a short dump or a
wrong result during testing. It re-creates that error in the current source
of both programs - the original faulty statement, or its exact twin where
the program never had that statement - runs the audit that guards against
it, and requires the audit to FAIL. The sources are restored after every
case, whatever happens.

A case that passes here means: if that mistake is made again, in either
program, the audits say so before the code reaches SAP.

    python3 tools/regress_past_errors.py
"""
import os, shutil, subprocess, sys, tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
V = 'src/zmms_bp_mass_upload.prog.abap'
VX = 'src/zmms_bp_mass_upload.prog.xml'
C = 'src/zsds_cust_tmpl_download.prog.abap'
K = 'src/#ccbji#rusdmdr_cust_bp_maint.prog.abap'

# (seen as, program, audit, [(file, old, new), ...])
CASES = [
    # ---- syntax errors on activation ---------------------------------
    ('Names may consist only of A-Z, _, 0-9 - METHODS lif_h~key_col (screenshot 6)', V,
     'audit_declarations.py',
     [(V, '    INTERFACES lif_h ABSTRACT METHODS sheet run.\n',
          '    INTERFACES lif_h ABSTRACT METHODS sheet run.\n    METHODS lif_h~key_col.\n')]),
    ('C(255) of P_FILE is not compatible with STRING of IV_FILE (screenshot 7)', V,
     'audit_param_types.py',
     [(V, 'EXPORTING iv_file    = CONV string( p_file )', 'EXPORTING iv_file    = p_file')]),
    ('C(255) of P_FILE is not compatible with STRING of IV_FILE (screenshot 7)', C,
     'audit_param_types.py',
     [(C, '\n          EXPORTING iv_file    = CONV string( p_file )', '\n          EXPORTING iv_file    = p_file')]),
    ('A SECTION specification cannot be used more than once (screenshot 11)', C,
     'audit_nesting.py',
     [(C, 'CLASS lcl_util DEFINITION FINAL.\n  PUBLIC SECTION.\n',
          'CLASS lcl_util DEFINITION FINAL.\n  PUBLIC SECTION.\n  PUBLIC SECTION.\n')]),
    ('A SECTION specification cannot be used more than once (screenshot 11)', V,
     'audit_nesting.py',
     [(V, 'CLASS lcl_util DEFINITION FINAL.\n  PUBLIC SECTION.\n',
          'CLASS lcl_util DEFINITION FINAL.\n  PUBLIC SECTION.\n  PUBLIC SECTION.\n')]),
    ('"ENDCLASS" does not have an open control structure (screenshot 11)', C,
     'audit_nesting.py',
     [(C, 'CLASS lcl_util DEFINITION FINAL.', 'ENDCLASS.\nCLASS lcl_util DEFINITION FINAL.')]),
    ('"ENDCLASS" does not have an open control structure (screenshot 11)', V,
     'audit_nesting.py',
     [(V, 'CLASS lcl_util DEFINITION FINAL.', 'ENDCLASS.\nCLASS lcl_util DEFINITION FINAL.')]),
    ('Field "GO_LOG" is unknown (screenshot 12)', V,
     'audit_event_scope.py',
     [(V, 'START-OF-SELECTION.\n', 'DATA gv_lost TYPE i.\n\nSTART-OF-SELECTION.\n  gv_lost = 1.\n')]),
    ('Field "GO_LOG" is unknown (screenshot 12)', C,
     'audit_event_scope.py',
     [(C, 'START-OF-SELECTION.\n', 'DATA gv_lost TYPE i.\n\nSTART-OF-SELECTION.\n  gv_lost = 1.\n')]),
    ('A class used before its definition has been read', V,
     'audit_class_order.py',
     [(V, "    LOOP AT lcl_map=>for( iv_scen ) INTO DATA(ls_m).",
          "    DATA(lv_early) = lcl_dl=>scenario( ).\n    LOOP AT lcl_map=>for( iv_scen ) INTO DATA(ls_m).")]),
    ('A name declared twice in one method', C,
     'audit_nesting.py',
     [(C, "    DATA(lv_regn) = screen_regn( ).\n", "    DATA(lv_regn) = screen_regn( ).\n    DATA(lv_regn) = screen_regn( ).\n")]),
    ('MESSAGE / READ TABLE given an expression instead of a data object', V,
     'audit_operand_positions.py',
     [(V, "    gt_kh = lcl_hdr=>for( gv_scen ).\n    READ TABLE gt_kh INTO",
          "    READ TABLE lcl_hdr=>for( gv_scen ) INTO")]),
    # ---- short dumps --------------------------------------------------
    ('CALL_FUNCTION_CONFLICT_GEN_TYP - a STRING to WINDOW_TITLE of F4IF_INT_TABLE_VALUE_REQUEST (screenshots 8, 9)', C,
     'audit_fm_string.py',
     [(C, '                 window_title = lv_title\n',
          '                 window_title = |Account groups|\n')]),
    ('MESSAGE_TYPE_X - Internal error, value range of ADTEL-R3_USER (screenshot 10)', V,
     'audit_mobile_flag.py',
     [(V, "CONSTANTS gc_mobile TYPE c LENGTH 1 VALUE '3'.", "CONSTANTS gc_mobile TYPE c LENGTH 1 VALUE 'X'.")]),
    ('MESSAGE_TYPE_X - Internal error, value range of ADTEL-R3_USER (screenshot 10)', C,
     'audit_mobile_flag.py',
     [(C, "CONSTANTS gc_mobile TYPE c LENGTH 1 VALUE '3'.", "CONSTANTS gc_mobile TYPE c LENGTH 1 VALUE 'X'.")]),
    ('ITAB_DUPLICATE_KEY - SELECT from T052 into a unique table', V,
     'audit_unique_keys.py',
     [(V, 'SELECT DISTINCT ekorg FROM t024e', 'SELECT ekorg FROM t024e')]),
    ('ITAB_DUPLICATE_KEY - SELECT from T052 into a unique table', C,
     'audit_unique_keys.py',
     [(C, 'SELECT DISTINCT kvgr3 FROM tvv3', 'SELECT kvgr3 FROM tvv3')]),
    ('CX_SY_REPLACE_INFINITE_LOOP - a blank quoted literal as REPLACE pattern', V,
     'audit_literals.py',
     [(V, "REPLACE ALL OCCURRENCES OF ` ` IN rv WITH `_`.", "REPLACE ALL OCCURRENCES OF ' ' IN rv WITH '_'.")]),
    # ---- wrong behaviour ----------------------------------------------
    ('".xlsx is not supported" for an .xlsx - the path cut at 128 characters', V,
     'audit_file_path.py',
     [(V, 'PARAMETERS: p_file  TYPE ty_path LOWER CASE,', 'PARAMETERS: p_file  TYPE rlgrap-filename LOWER CASE,')]),
    ('".xlsx is not supported" for an .xlsx - the path cut at 128 characters', C,
     'audit_file_path.py',
     [(C, 'PARAMETERS: p_file  TYPE ty_path LOWER CASE,', 'PARAMETERS: p_file  TYPE rlgrap-filename LOWER CASE,')]),
    ('"No data rows were found to process" - the real reason overwritten', V,
     'audit_fatal_message.py',
     [(V, "    go_log->add( iv_row = 0 iv_ty = 'E' iv_txt = 'No scenario selected.' ).\n",
          "    MESSAGE 'No scenario selected.' TYPE 'E'.\n")]),
    ('Spanish address filed under English - language cut to one letter', V,
     'audit_language_key.py',
     [(V, "CALL FUNCTION 'CONVERSION_EXIT_ISOLA_INPUT'", "CALL FUNCTION 'CONVERSION_EXIT_ISOLX_INPUT'")]),
    ('Spanish address filed under English - language cut to one letter', C,
     'audit_language_key.py',
     [(C, "( tmpl = '06551ad0' col = 34  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )",
          "( tmpl = '06551ad0' col = 34  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = '' )")]),
    ('Account group F4 using the region before the screen was read (screenshots 2-4)', C,
     'audit_screen_and_texts.py',
     [(C, "    DATA(lv_regn) = screen_regn( ).\n", "    DATA(lv_regn) = p_regn.\n")]),
    ('Red and green on one row - a green light for a line that is not an outcome', V,
     'audit_status_icons.py',
     [(V, "                        WHEN iv_ty = 'S'    THEN icon_green_light\n                        ELSE                     icon_information )",
          "                        ELSE                     icon_green_light )")]),
    ('TAN rows "sent" with no word on whether they were saved', V,
     'audit_commit_verdict.py',
     [(V, "      EXPORTING wait   = abap_true\n      IMPORTING return = ls_ret.\n    rv = xsdbool( ls_ret-type NA 'EAX' ).",
          "      EXPORTING wait   = abap_true.\n    rv = abap_true.")]),
    # ---- Incident 542, go-live tests of November 2026 -----------------
    ('AU supplier: Tax No 3 in LFA1 (SE16N) but not in BP - written into the supplier only', V,
     'audit_incident542.py',
     [(V, "      ( |J_1KFTBUS;38;| )\n", "      ( |STCD3;35;| ) ( |J_1KFTBUS;38;| )\n")]),
    ('AU supplier: Tax No 3 not in BP - FILL_TAX no longer called', V,
     'audit_incident542.py',
     [(V, "      fill_tax( EXPORTING is_row = ls_row iv_lifnr = lv_lifnr\n",
          "      lcl_util=>noop( EXPORTING is_row = ls_row iv_lifnr = lv_lifnr\n")]),
    ('"Posted, but the new vendor number could not be read back from CVI_VEND_LINK" as a warning', V,
     'audit_incident542.py',
     [(V, "          IF lv_bp IS INITIAL.\n            mo_log->add( iv_row = ls_row-row iv_ty = 'E'\n",
          "          mo_log->add( iv_row = ls_row-row iv_ty = 'W'\n"
          "                       iv_txt = 'Posted, but the new vendor number could not be read back from CVI_VEND_LINK' ).\n"
          "          IF lv_bp IS INITIAL.\n            mo_log->add( iv_row = ls_row-row iv_ty = 'E'\n")]),
    ('ZSHP / YSHP / ZREM / ZNOT: "Reconciliation acct is not filled" - bare company code sent', C,
     'audit_incident542.py',
     [(C, "      ELSEIF ls_comp-datax IS NOT INITIAL.\n        APPEND ls_comp TO ls_cust-company_data-company.\n",
          "      ELSEIF lv_bukrs IS NOT INITIAL.\n        APPEND ls_comp TO ls_cust-company_data-company.\n")]),
    ('US ZDOM: "Customer posted" under four red tax lines - faulty row posted', C,
     'audit_incident542.py',
     [(C, "    IF mo_log->has_error( is_row-row ) = abap_true.\n      mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'\n                   iv_text = 'Row not posted",
          "    IF abap_false = abap_true.\n      mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'\n                   iv_text = 'Row not posted")]),
    ('Unblocking posted and changed nothing', C,
     'audit_incident542.py',
     [(C, "        lv_cell = gc_clear.\n      ELSEIF lv_unblk = abap_true AND lv_cell <> gc_clear\n",
          "        CLEAR lv_cell.\n      ELSEIF lv_unblk = abap_true AND lv_cell <> gc_clear\n")]),
    ('US ZDOM: "Tax category JOCG is not configured for country US"', C,
     'audit_incident542.py',
     [(C, "              lv_tatyp = lo_cfg->tax_cat_nth( iv_aland = lv_aland iv_nth = lv_tnth ).\n",
          "              CLEAR lv_tatyp.\n")]),
    ('Customer extension: AKONT, ZUAWA, XZVER, INCO1, KURST required - reference columns ignored', C,
     'audit_incident542.py',
     [(C, "        ref_fill( EXPORTING is_ref  = ls_rknb1\n", "        lcl_util=>noop( EXPORTING is_ref  = ls_rknb1\n"),
      (C, "        ref_fill( EXPORTING is_ref  = ls_rknvv\n", "        lcl_util=>noop( EXPORTING is_ref  = ls_rknvv\n")]),
    ('Customer: GSTIN / Tax No 3 in KNA1 (SE16N) but not in BP - written into the customer only', C,
     'audit_incident542.py',
     [(C, "            APPEND VALUE #( fld = ls_m-fld val = lv_cell col = ls_m-col ) TO lt_txn.\n            CONTINUE.\n",
          "")]),
    ('ZREM / ZNOT: reference customer without company code 1000 stops the row', C,
     'audit_incident542.py',
     [(C, "      IF ls_rknb1 IS INITIAL.\n        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_bukrs = lv_bukrs iv_type = 'I'\n",
          "      IF ls_rknb1 IS INITIAL.\n        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_bukrs = lv_bukrs iv_type = 'E'\n")]),
    ('ZSHP: shipping conditions 1 (Excel) for 01 - code not padded', C,
     'audit_incident542.py',
     [(C, "                lv_pv = lcl_cfg=>get( )->code_padded( iv_tab = iv_struc iv_fld = iv_fld\n",
          "                lv_pv = lcl_util=>noop( iv_tab = iv_struc iv_fld = iv_fld\n")]),
    # ---- credit limit template, faults of the retired R5 credit tab ------
    ('Credit: customer number taken for the business partner number', C,
     'audit_credit_upload.py',
     [(C, "        DATA(lo_facade)  = cl_ukm_facade=>create(",
          "        DATA(lv_wrong) = CONV bu_partner( iv_kunnr ).\n        DATA(lo_facade)  = cl_ukm_facade=>create(")]),
    ('Credit: KLIMG "X" read as an amount - main segment limit set to 0', C,
     'audit_credit_upload.py',
     [(C, "    IF lv_okt = abap_true.\n      post_credit(", "    IF lv_klimg IS NOT INITIAL.\n      post_credit(")]),
    ('Credit: NO CHANGE sent to SAP as payment terms', C,
     'audit_credit_upload.py',
     [(C, "    IF no_change( lv_zterm ) = abap_true.\n      CLEAR lv_zterm.\n    ENDIF.\n", "")]),
    # ---- /CCBJI/RUSDMDR_CUST_BP_MAINT, first activation in Q4R ----------
    ('Unknown column name "CHECKTABLE" - SELECT on DD05S', K,
     'audit_release_syntax.py',
     [(K, "    CALL FUNCTION 'DDIF_FK_GET'\n",
          "    SELECT checktable, checkfield, fortable, forkey FROM dd05s\n"
          "      WHERE tabname = @iv_tab AND fieldname = @iv_fld INTO TABLE @rt.\n"
          "    CALL FUNCTION 'DDIF_FK_GET'\n")]),
    ('"LV_CUST" cannot be converted to a character-like value - one column into @DATA( )', K,
     'audit_release_syntax.py',
     [(K, "      DATA lt_c TYPE STANDARD TABLE OF kunnr WITH EMPTY KEY.\n"
          "      SELECT customer FROM cvi_cust_link\n"
          "        FOR ALL ENTRIES IN @lt_g WHERE partner_guid = @lt_g-partner_guid\n"
          "        INTO TABLE @lt_c.\n",
          "      SELECT customer FROM cvi_cust_link\n"
          "        FOR ALL ENTRIES IN @lt_g WHERE partner_guid = @lt_g-partner_guid\n"
          "        INTO TABLE @DATA(lt_c).\n")]),
    ('Unexpected operator "IS" - condense( ) IS INITIAL', K,
     'audit_release_syntax.py',
     [(K, "      DATA(lv_trim) = condense( lv_line ).\n      IF lv_trim IS INITIAL.\n",
          "      IF condense( lv_line ) IS INITIAL.\n")]),
    # ---- Cipla INC, November 2026 ----------------------------------------
    ('Cipla INC: the YSHP file loaded with YVSP selected - cells in wrong fields', C,
     'cipla/audit_cipla_inc.py',
     [(C, "      IF lv_rtmpl <> mv_tmpl.\n", "      IF lv_rtmpl = mv_tmpl AND lv_rtmpl <> mv_tmpl.\n")]),
    ('Cipla INC: YVMI Lockbox column mapped by its heading no more', C,
     'cipla/audit_cipla_inc.py',
     [(C, "tmpl = '8e77bb9c' col = 50  hdr = 'Lockbox'", "tmpl = '8e77bb9c' col = 50  hdr = 'Lockbox number'")]),
    ('Cipla vendor: column 40 IND_SECTOR written into LFA1-BRSCH instead of BP industry', V,
     'audit_incident542.py',
     [(V, "      ( |STENR;39;| )\n", "      ( |STENR;39;| ) ( |BRSCH;40;| )\n")]),
    ('Block file uploaded as "Customer extension": "Account group X does not exist"', C,
     'cipla/audit_tab_choice.py',
     [(C, "    DATA(lv_fit) = other_fit( it_head = lt_head iv_tmpl = lv_tmpl ).\n    IF lv_fit IS NOT INITIAL.\n",
          "    DATA(lv_fit) = other_fit( it_head = lt_head iv_tmpl = lv_tmpl ).\n    IF lv_fit IS NOT INITIAL AND 1 = 0.\n")]),
    ('CIMMRA: GSTIN written into LFA1 instead of the partner\'s tax numbers', 'src/zfi_cimmra_bp.prog.abap',
     'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_bp.prog.abap', "                                           THEN `STCD3,STCD5,KTOKK`\n                                           ELSE `STCD3,STCD5` )",
       "                                           THEN `KTOKK`\n                                           ELSE `` )")]),
    ('CIMMRA: R_3_USER passed through unchecked - MESSAGE_TYPE_X on a bad code', 'src/zfi_cimmra_bp.prog.abap',
     'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_bp.prog.abap', "        IF lv_r3 CA '123'.\n", "        IF lv_r3 IS NOT INITIAL.\n")]),
    ('CIMMRA extension copies the reference company code\'s blocks and deletion flag', 'src/zfi_cimmra_bp.prog.abap',
     'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_bp.prog.abap', "`MANDT,LIFNR,BUKRS,ERDAT,ERNAM,LOEVM,SPERR,NODEL,ZAHLS,`", "`MANDT,LIFNR,BUKRS,ERDAT,ERNAM,`")]),
    ('Unblock: downloaded blocks left in the cells kept, nothing in the log', C,
     'audit_incident542.py',
     [(C, "      ELSEIF lv_unblk = abap_true AND lv_cell <> gc_clear\n", "      ELSEIF lv_unblk = abap_true AND lv_cell = gc_clear\n")]),
    ('Unblock: row without a sales area, sales area blocks silently stay', C,
     'audit_incident542.py',
     [(C, "    IF lv_state = abap_true AND lv_vkorg IS INITIAL.\n", "    IF lv_state = abap_true AND lv_vkorg IS NOT INITIAL AND 1 = 0.\n")]),
    ('Unblock: Cipla XD05 file without the label column never unblocks (CRS, Nov 2026)', C,
     'audit_incident542.py',
     [(C, "                              OR ( mv_tmpl = gc_tmpl_blk AND lv_blklbl = abap_false ) ).\n",
          "                              OR ( mv_tmpl = gc_tmpl_blk AND lv_blklbl = abap_true ) ).\n")]),
    ('Unblock: division 00 read as 0 - customer not in that sales area', C,
     'audit_incident542.py',
     [(C, "        WHEN 'SPART'. lv_spart = key_padded( iv_fld = 'SPART' iv_val = lv_v iv_len = 2 iv_row = is_row-row ).\n",
          "        WHEN 'SPART'. lv_spart = lv_v.\n")]),
    ('Invagen YVSP upload reads the Exelan tab - first of two equal tabs wins', C,
     'cipla/audit_tab_choice.py',
     [(C, "      DELETE lt_tsc WHERE sc < lv_best OR sc = 0.\n", "")]),
    ('Morocco ZDOM upload of the master workbook reads the Australia tab', C,
     'cipla/audit_tab_choice.py',
     [(C, "                    it_hint    = lcl_tmpl=>region_hints( p_regn )\n", "")]),
    ('A tie nothing resolves is guessed instead of stopping the upload', C,
     'cipla/audit_tab_choice.py',
     [(C, "          IF lines( lt_hinted ) <> 1.\n", "          IF lines( lt_hinted ) < 0.\n")]),
    ('A selection text SAP cuts short - "Vendor / BP creation - all com"', VX,
     'audit_screen_and_texts.py',
     [(VX, '.Vendor / BP creation - all CC<', '.Vendor / BP creation - all company codes<')]),
    ('HONC: rejected new vendor found by BINARY SEARCH on unsorted TA_DATA1 - created anyway',
     'src/zfi_vend_honc_fd.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc_fd.prog.abap', "      READ TABLE ta_data1 INTO wa_data1 WITH KEY pan = wa_data-pan.\n",
       "      READ TABLE ta_data1 INTO wa_data1 WITH KEY pan = wa_data-pan BINARY SEARCH.\n")]),
    ('HONC: FK01 batch input left in - the transaction is gone in S/4HANA',
     'src/zfi_vend_honc_fd.prog.abap', 'audit_s4_ready.py',
     [('src/zfi_vend_honc_fd.prog.abap', "    lcl_honc_bp=>create(\n",
       "    CALL TRANSACTION 'FK01' USING bdcdata MODE 'N'.\n    lcl_honc_bp=>create(\n")]),
    ('HONC change adds a second bank account instead of replacing the first, as FK02 did',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "          ls_bk-data_key = lt_bk_old[ 1 ]-bkvid.\n",
       "          ls_bk-data_key = '9999'.\n")]),
    ('Bank details sent on the supplier, which CVI ignores in S/4HANA (CVI_EI004)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap',
       "          APPEND ls_bk TO ls_data-partner-central_data-bankdetail-bankdetails.\n",
       "          APPEND ls_bk TO ls_data-vendor-central_data-bankdetail-bankdetails.\n")]),
    ('HONC change adds the new mobile / e-mail beside the old standard one',
     'src/zfi_vend_honc_fd.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc_fd.prog.abap', "                  iv_comm_replace = abap_true",
       "                  iv_comm_replace = abap_false")]),
    ('Employee vendor created as an organisation instead of a person', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "-bp_control-category = '1'.", "-bp_control-category = '2'.")]),
    ('Employee upload: only the first file\'s header recognised', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "        lv_header_skip = '0'.          \" S/4HANA conversion: every file has its header\n", "")]),
    ('Employee upload: 50-column file taken for the HRMS layout - no vendor created (CRQ, 23.11.2026)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "  IF gs_col-emp IS INITIAL\n     OR lines( lt_col ) >= 40\n     OR ( gs_col-name IS INITIAL AND gs_col-lname IS INITIAL ).\n",
       "  IF gs_col-emp IS INITIAL.\n")]),
    ('Employee upload: employee code with leading zeros never matched', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "READ TABLE ta_create INTO wa_create WITH KEY lifnr = lv_key BINARY SEARCH.",
       "READ TABLE ta_create INTO wa_create WITH KEY lifnr = wa_file-lifnr BINARY SEARCH.")]),
    ('Employee upload: XK01 batch input left in', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "        PERFORM f_bp_create.\n", "        CALL TRANSACTION 'XK01' USING ta_bdcdata MODE 'N'.\n")]),
    ('Employee upload: bank details sent on the supplier', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "      APPEND ls_bk TO ls_data-partner-central_data-bankdetail-bankdetails.\n    ENDIF.\n\n    ENDIF.                           \" lv_complete",
       "      APPEND ls_bk TO ls_data-vendor-central_data-bankdetail-bankdetails.\n    ENDIF.\n\n    ENDIF.                           \" lv_complete")]),
    ('HONC change: address sent without its GUID - R11 130 "An address with GUID ... does not exist" (CRS, 19.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "      ls_adr-data_key-guid = lv_aguid.\n", "")]),
    ('HONC change: unchanged BRSCH sent - CVI_MAPPING 002 "Industry 92 ... could not be assigned" (CRS, 19.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "          CLEAR: <lv_brv>, <lv_brx>.\n", "")]),
    ('HONC: CVI cannot map the industry key (CVI_MAPPING 002, "Industry 92") - whole record lost (CRS, 19.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "      CLEAR ls_data-vendor-central_data-central.\n", "")]),
    ('HONC: request saved again after a failed save - bank details written twice (CRS, 20.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap',
       "    DATA(lv_saved) = save( EXPORTING is_data  = ls_data\n                           CHANGING  ct_error = et_error ).\n",
       "    DATA(lv_saved) = save( EXPORTING is_data  = ls_data\n                           CHANGING  ct_error = et_error ).\n"
       "    IF lv_saved = abap_false.\n      lv_saved = save( EXPORTING is_data  = ls_data\n"
       "                       CHANGING  ct_error = et_error ).\n    ENDIF.\n")]),
    ('HONC: file without usable rows - only "Mail Successfully Sent", nothing logged (CRS, 19.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "        IF ta_data_tmp IS INITIAL.\n", "        IF ta_data_tmp IS INITIAL AND 1 = 2.\n")]),
    ('HONC: row with a flag other than A / U skipped silently', 'src/zfi_vend_honc_fd.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc_fd.prog.abap', "    IF wa_data-flag <> 'A' AND wa_data-flag <> 'U'.\n", "    IF 1 = 2.\n")]),
    ('HONC change: industry sent although the BP has it - CVI maps 0009 to 92, "Industry 92 ... could not be assigned" (CRS, BP 100092735, 20.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "      IF lv_bp_has_ind = abap_true.\n        CLEAR lv_ind.\n", "      IF lv_bp_has_ind = abap_true.\n")]),
    ('HONC change: unchanged supplier fields sent - CVI re-derives industry 92 (CRS, BP 100096289, 20.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "            IF <lv_vx> = abap_true AND <lv_vd> = <lv_vo>.\n              CLEAR: <lv_vd>, <lv_vx>.\n",
       "            IF <lv_vx> = abap_true AND <lv_vd> = <lv_vo>.\n")]),
    ('HONC change posted without the supplier header - partner error found at COMMIT WORK, short dump CX_FSBP_PARTNER_INCONSISTENT (CRS, 20.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "      CLEAR ls_data-vendor-central_data-central.\n    ENDIF.\n",
       "      CLEAR ls_data-vendor-central_data-central.\n      CLEAR ls_data-vendor.\n    ENDIF.\n")]),
    ('HONC: what the validation left in the buffers not discarded before posting', 'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "    ENDTRY.\n    \" Whatever the validation left in the partner's buffers goes before the\n    \" real posting, so that a new bank account or number does not meet itself.\n    discard( ).\n",
       "    ENDTRY.\n")]),
    ('HONC: ZFI_HONC_VEND entry lost to the next vendor\'s rollback', 'src/zfi_vend_honc_fd.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc_fd.prog.abap', "    MODIFY zfi_honc_vend FROM TABLE ta_honc.\n    \" S/4HANA conversion: the log entry is committed with its vendor - the\n    \" posting of the next vendor may roll back what is still open.\n    COMMIT WORK.\n",
       "    MODIFY zfi_honc_vend FROM TABLE ta_honc.\n")]),
    ('HONC change: a person partner\'s numbers not seen (person number) - mobile inserted again, AM 605',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "      SELECT addrnumber, consnumber, tel_number, flgdefault, r3_user FROM adr2\n        WHERE addrnumber = @lv_bpadr\n",
       "      SELECT addrnumber, consnumber, tel_number, flgdefault, r3_user FROM adr2\n        WHERE addrnumber = @lv_bpadr AND persnumber = @space\n")]),
    ('HONC change: bank account the partner already has sent again', 'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "          OR to_upper( lv_koinh_in ) = to_upper( condense( CONV string( ls_bk_same-koinh ) ) ).\n            CONTINUE.\n",
       "          OR to_upper( lv_koinh_in ) = to_upper( condense( CONV string( ls_bk_same-koinh ) ) ).\n")]),
    ('HONC change refused for good: partner\'s standard industry 92 has no vendor industry key, vendor has 0009 (CRS, BP 100113814, 20.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "          IF save( EXPORTING is_data  = ls_alt\n", "          IF save( EXPORTING is_data  = ls_data2\n")]),
    ('HONC change: industry in several industry systems - silently not set on a partner without one (CRS, 20.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "      ELSEIF lines( lt_istype ) > 1.\n        DATA(lv_stdsys) = std_system( ).\n",
       "      ELSEIF lines( lt_istype ) > 99.\n        DATA(lv_stdsys) = std_system( ).\n")]),
    # ---- CIMMRA, QA 28.11.2026
    ('CIMMRA create: "Enter a valid date interval in line EXEMPT" - placeholder exemption 1900 sent (file CIM_VEND_CRT06112026QA1199)', 'src/zfi_cimmra_vendor_create.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_vendor_create.prog.abap', "      IF lv_exrt > 0.\n        ls_with_holding_tax-wt_exnr", "      IF lv_exrt >= 0.\n        ls_with_holding_tax-wt_exnr")]),
    ('CIMMRA TO_DATE: 20112026 read as year 2011', 'src/zfi_cimmra_bp.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_bp.prog.abap', "      lv = COND #( WHEN plausible( lv_from_dmy ) = abap_true THEN lv_from_dmy ELSE lv ).\n",
       "      lv = COND #( WHEN lv(4) < '1900' THEN lv_from_dmy ELSE lv ).\n")]),
    ('CIMMRA: bank details sent on the supplier - vendor created without its account (CVI_EI 004)', 'src/zfi_cimmra_bp.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_bp.prog.abap', "        APPEND ls_bk TO ls_data-partner-central_data-bankdetail-bankdetails.\n",
       "        APPEND ls_bk TO ls_data-vendor-central_data-bankdetail-bankdetails.\n")]),
    ('CIMMRA: "created" said for a vendor whose bank account did not arrive', 'src/zfi_cimmra_bp.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_bp.prog.abap', "    LOOP AT lt_bk_new INTO DATA(ls_bk_chk).\n", "    LOOP AT lt_bk_new INTO DATA(ls_bk_chk) WHERE bankn = space.\n")]),
    ('CIMMRA: bare ROLLBACK WORK after a failed vendor (CX_FSBP_PARTNER_INCONSISTENT, HONC)', 'src/zfi_cimmra_bp.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_bp.prog.abap', "    IF lv_bad = abap_true.\n      discard( ).\n      RETURN.\n", "    IF lv_bad = abap_true.\n      ROLLBACK WORK.\n      RETURN.\n")]),
    ('CIMMRA: validation leftovers not discarded before posting', 'src/zfi_cimmra_bp.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_bp.prog.abap', "    \" CX_FSBP_PARTNER_INCONSISTENT (HONC, CRS 20.11.2026).\n    discard( ).\n", "    \" CX_FSBP_PARTNER_INCONSISTENT (HONC, CRS 20.11.2026).\n")]),
    ('CIMMRA: supplier API buffer kept - WY 111 / CVI_API 007 on every vendor after the first', 'src/zfi_cimmra_bp.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_bp.prog.abap', "        CALL METHOD ('VMD_EI_API')=>('INITIALIZE').\n", "")]),
    ('CIMMRA create: incoming file deleted though not read - "No Records Found" (QA, 30.11.2026)', 'src/zfi_cimmra_vendor_create.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_vendor_create.prog.abap', "      IF lv_in_rc = 0 AND lv_ar_rc = 0.\n", "      IF lv_ar_rc = 0.\n")]),
    ('CIMMRA create: "No Records Found" without a reason (QA, 30.11.2026)', 'src/zfi_cimmra_vendor_create.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_vendor_create.prog.abap', "      MESSAGE lv_why1 TYPE 'I'.\n", "      MESSAGE 'No Records Found ' TYPE 'I'.\n")]),
    ('CIMMRA create: exemption reason ZE on every vendor - SAP asks for exemption dates and certificate (QA, 30.11.2026)', 'src/zfi_cimmra_vendor_create.prog.abap', 'cipla/audit_cimmra.py',
     [('src/zfi_cimmra_vendor_create.prog.abap', "        ls_with_holding_tax-wt_subjct = 'X'.\n", "        ls_with_holding_tax-wt_subjct = 'X'.\n        ls_with_holding_tax-wt_wtexrs = 'ZE'.\n")]),
    # ---- ZMMS_BP_INDUSTRY_UPD (new, 27.11.2026) - the same lessons kept
    ('Industry update: validation leftovers not discarded before posting', 'src/zmms_bp_industry_upd.prog.abap', 'cipla/audit_industry_upd.py',
     [('src/zmms_bp_industry_upd.prog.abap', "    \" (Cipla, HONC 20.11.2026 and ZMMS_BP_MASS_UPLOAD 27.11.2026).\n    discard( ).\n",
       "    \" (Cipla, HONC 20.11.2026 and ZMMS_BP_MASS_UPLOAD 27.11.2026).\n")]),
    ('Industry update: commit not waited for / RETURN not read', 'src/zmms_bp_industry_upd.prog.abap', 'cipla/audit_industry_upd.py',
     [('src/zmms_bp_industry_upd.prog.abap', "      EXPORTING wait   = abap_true\n      IMPORTING return = ls_cret.\n", "      EXPORTING wait   = abap_true.\n")]),
    ('Industry update: partner sent without the supplier header (CX_FSBP_PARTNER_INCONSISTENT, HONC)', 'src/zmms_bp_industry_upd.prog.abap', 'cipla/audit_industry_upd.py',
     [('src/zmms_bp_industry_upd.prog.abap', "      ls_data-vendor-header-object_task           = gc_upd.\n", "")]),
    ('Industry update: TB038A rows without an industry system counted (CRS, BP 100154602)', 'src/zmms_bp_industry_upd.prog.abap', 'cipla/audit_industry_upd.py',
     [('src/zmms_bp_industry_upd.prog.abap', "      SELECT ind_sector FROM tb038a WHERE istype <> @space INTO TABLE @lt_sec.\n",
       "      SELECT ind_sector FROM tb038a INTO TABLE @lt_sec.\n")]),
    ('Industry update: new industry not made standard - supplier keeps 92', 'src/zmms_bp_industry_upd.prog.abap', 'cipla/audit_industry_upd.py',
     [('src/zmms_bp_industry_upd.prog.abap', "    ls_new-data-ind_default    = lv_make_std.\n", "    ls_new-data-ind_default    = abap_false.\n")]),
    ('Industry update: "0008" given as 8 by Excel not found', 'src/zmms_bp_industry_upd.prog.abap', 'cipla/audit_industry_upd.py',
     [('src/zmms_bp_industry_upd.prog.abap', "CONV i( lv_s ) = CONV i( iv_in )", "lv_s = iv_in")]),
    ('HONC change: 0009 also filed under a blank industry system (TB038A) - industry not set, BP 100154602 (CRS, 20.11.2026)',
     'src/zfi_vend_honc.prog.abap', 'cipla/audit_honc.py',
     [('src/zfi_vend_honc.prog.abap', "      DELETE lt_istype WHERE istype IS INITIAL.\n", "")]),
    ('Employee upload: new bank account added and the old one deleted - both stay on the partner', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "      ls_bk-task     = c_update.\n      ls_bk-data_key = lv_bkvid.\n",
       "      ls_bk-task     = c_insert.\n      ls_bk-data_key = '0002'.\n")]),
    ('Employee upload: bank change applied as of today - second bank details ID on BP 60451 (CRQ, 23.11.2026)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "      ls_data-partner-central_data-bankdetail-time_dependent = abap_true.\n", "")]),
    ('Employee upload: an ended bank line taken as line 1', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "    DELETE lt_old WHERE ( bk_valid_from IS NOT INITIAL AND bk_valid_from > lv_now )\n                     OR ( bk_valid_to   IS NOT INITIAL AND bk_valid_to   < lv_now ).\n", "")]),
    ('Employee upload: log only by mail - SOST 826, nobody saw the result (CRQ, 23.11.2026)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "    PERFORM f_write_log.                        \" S/4HANA conversion: log in the spool\n", "")]),
    ('Employee upload: vendor already created - "Business partner 123518 already exists" instead of a bank update (CRQ, 23.11.2026)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "    IF ls_is_vendor-lifnr IS NOT INITIAL.\n      ev_existed = abap_true.\n", "    IF ls_is_vendor-lifnr IS INITIAL.\n      ev_existed = abap_false.\n")]),
    ('Employee upload: BP saved without supplier in production - nothing in the log says why (BP 141883)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "        gv_cvi_checked = abap_true.\n        cvi_check( EXPORTING iv_bp    = lv_bp\n", "        gv_cvi_checked = abap_true.\n        who_is( lv_bp ).\n        DATA(lv_x) = VALUE bapiret2_t( ( LINES OF et_error ) ). \" ( EXPORTING iv_bp = lv_bp\n")]),
    ('Employee upload: partner saved without supplier is never completed (production, 13 partners)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "      IF ls_taken-type = '1' AND lv_tk_cust IS INITIAL AND lv_tk_vend IS INITIAL.\n        lv_complete = abap_true.\n", "      IF ls_taken-type = '1' AND lv_tk_cust IS INITIAL AND lv_tk_vend IS INITIAL.\n        lv_complete = abap_false.\n")]),
    ('Employee upload: HRMS mobile number sent as telephone - partner saved, supplier parked: MOB_NUMBER is a required entry field (production, 13 partners)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "gs_col-mob   CHANGING cwa_file-mob_number.", "gs_col-mob   CHANGING cwa_file-tel_number.")]),
    ('Employee upload: employee without mobile number - partner saved without supplier', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "    IF is_file-mob_number IS INITIAL.\n      add( EXPORTING iv_text = |Not created: the employee has no mobile number", "    IF is_file-mob_number = '?'.\n      add( EXPORTING iv_text = |Not created: the employee has no mobile number")]),
    ('Employee upload: bank change reported as updated, supplier (LFBK) not checked (production, 24.11.2026)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "    IF lv_new_on_vendor IS INITIAL.\n", "    IF lv_new_on_vendor = '?'.\n")]),
    ('Employee upload: bank already matching - no log line, customer saw "not updated" without reason (24.11.2026)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "            APPEND VALUE ty_msg( emp_no   = lv_key status = `No change` emp_name = wa_file-name1\n", "            DATA(ls_nolog) = VALUE ty_msg( emp_no   = lv_key status = `No change` emp_name = wa_file-name1\n")]),
    ('Supplier upload: bank details sent on the supplier - new suppliers without bank (ZBP_CREATE_SUPP, production, 26.11.2026)', V, 'audit_incident542.py',
     [(V, "                 TO ls_data-partner-central_data-bankdetail-bankdetails.\n", "                 TO ls_data-vendor-central_data-bankdetail-bankdetails.\n")]),
    ('Supplier upload: industry sector 0010 refused as in industry systems "0001, " - blank TB038A system counted (production, 26.11.2026)', V, 'audit_incident542.py',
     [(V, "WHERE ind_sector = @iv_sector AND istype <> @space", "WHERE ind_sector = @iv_sector")]),
    ('Supplier upload: GSTIN in column 55 cut to VEN_CLASS 2 (SEZ) without a word (production, 26.11.2026)', V, 'audit_incident542.py',
     [(V, "is not a GST vendor classification (column 55, VEN_CLASS)", "is not a GST vendor class (col 55)")]),
    ('Customer upload: e-mail, mobile and telephone of a new customer dropped - sent on the customer only (ZBP_CREATE_CUST, production, 26.11.2026)', C, 'audit_incident542.py',
     [(C, "        APPEND ls_bpm TO ls_adr-data-communication-smtp-smtp.\n", "")]),
    ('CCBJI: bank details sent on the customer / supplier - ignored by CVI (learnt at Cipla, 26.11.2026)', 'tools/ccej/bp_maint/60_ul.abap', 'ccej/audit_bp_lessons.py',
     [('tools/ccej/bp_maint/60_ul.abap', "`PARTNER-CENTRAL_DATA-BANKDETAIL-BANKDETAILS`", "`CUSTOMER-CENTRAL_DATA-BANKDETAIL-BANKDETAILS`")]),
    ('CCBJI: e-mail of a new record dropped - not on the partner address (learnt at Cipla, 26.11.2026)', 'tools/ccej/bp_maint/60_ul.abap', 'ccej/audit_bp_lessons.py',
     [('tools/ccej/bp_maint/60_ul.abap', "            APPEND ls_nsm TO ls_adr-data-communication-smtp-smtp.\n", "")]),
    ('CCBJI: validation leftovers not discarded - CX_FSBP_PARTNER_INCONSISTENT at a later commit (learnt at Cipla, 20.11.2026)', 'tools/ccej/bp_maint/60_ul.abap', 'ccej/audit_bp_lessons.py',
     [('tools/ccej/bp_maint/60_ul.abap', "    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.\n    reset_bp( ).\n", "    ROLLBACK WORK.\n    reset_bp( ).\n")]),
    ('CCBJI: partner saved without its customer / supplier reported as created (learnt at Cipla, 23.11.2026)', 'tools/ccej/bp_maint/60_ul.abap', 'ccej/audit_bp_lessons.py',
     [('tools/ccej/bp_maint/60_ul.abap', "IF lv_ng IS NOT INITIAL AND lcl_cfg=>num_by_guid( lv_ng ) IS INITIAL.", "IF lv_ng IS INITIAL.")]),
    ('CCBJI: new mobile made standard next to a landline - two standard numbers (review, 27.11.2026)', 'tools/ccej/bp_maint/60_ul.abap', 'ccej/audit_bp_lessons.py',
     [('tools/ccej/bp_maint/60_ul.abap', "        IF ls_cm-kind = `MOB`.\n          IF line_exists( lt_com[ kind = `TEL` del = abap_false ] ).", "        IF ls_cm-kind = `XXX`.\n          IF line_exists( lt_com[ kind = `TEL` del = abap_false ] ).")]),
    ('CCBJI: BP name not changed with the customer name (review, 27.11.2026)', 'tools/ccej/bp_maint/60_ul.abap', 'ccej/audit_bp_lessons.py',
     [('tools/ccej/bp_maint/60_ul.abap', "    LOOP AT is_obj-chg INTO DATA(ls_nb) WHERE grp = 'ADDR'.", "    LOOP AT is_obj-chg INTO DATA(ls_nb) WHERE grp = 'NONE'.")]),
    ('CCBJI: field outside the API structure (review, 27.11.2026)', 'tools/ccej/bp_maint/30_cat.abap', 'ccej/audit_field_paths.py',
     [('tools/ccej/bp_maint/30_cat.abap', "           WHEN 'COMP' THEN |{ lv_root }-COMPANY_DATA-COMPANY-DATA|", "           WHEN 'COMP' THEN |{ lv_root }-COMPANY_DATA-COMPANYX-DATA|")]),
    ('CCBJI: custom field without change flag offered - value silently ignored (review, 27.11.2026)', 'tools/ccej/bp_maint/30_cat.abap', 'ccej/audit_bp_lessons.py',
     [('tools/ccej/bp_maint/30_cat.abap', "      IF lt_apix IS NOT INITIAL AND NOT line_exists( lt_apix[ table_line = CONV string( ls_d-fieldname ) ] ).", "      IF lt_apix IS INITIAL AND NOT line_exists( lt_apix[ table_line = CONV string( ls_d-fieldname ) ] ).")]),
    ('Supplier upload: second new supplier warned "Supplier ##1 does not match interval of number range" - validation left in the buffers (Cipla, 27.11.2026)', V, 'audit_incident542.py',
     [(V, "    \" supplier API's own buffer is emptied in RESET_BP, after every row.\n    discard( ).\n", "    \" supplier API's own buffer is emptied in RESET_BP, after every row.\n")]),
    ('ZMMS: WY 111 "Supplier ##1 does not match interval" / CVI_API 007 on every row after the first - supplier API buffer kept (productive run, 27.11.2026)', V, 'audit_incident542.py',
     [(V, "        CALL METHOD ('VMD_EI_API')=>('INITIALIZE').\n", "")]),
    ('Employee upload: CONVT_NO_NUMBER in the mail - serial number C(1) (CRQ, 23.11.2026)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "         lv_srno                TYPE i,", "         lv_srno                TYPE c VALUE 0,")]),
    ('Employee upload: payment method C instead of CNT (CRQ, 23.11.2026)', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "  cwa_file-zwels      = co_hrms_zwels.\n  cwa_file-zahls      = lv_val38 .\n", "  cwa_file-zwels      = lv_val37.\n  cwa_file-zahls      = lv_val38 .\n")]),
    ('Employee upload: validation leftovers / failed employee not discarded from the partner buffers', 'src/zfi_emp_upld.prog.abap', 'cipla/audit_emp_upld.py',
     [('src/zfi_emp_upld.prog.abap', "    \" WORK and ended the job in a short dump (CRS, 20.11.2026).\n    discard( ).\n",
       "    \" WORK and ended the job in a short dump (CRS, 20.11.2026).\n")]),
]


def run(audit):
    return subprocess.run([sys.executable, os.path.join('tools', audit)], cwd=ROOT,
                          capture_output=True, text=True)


def main():
    files = {f for c in CASES for f, *_ in c[3]}
    backup = tempfile.mkdtemp()
    for f in files:
        shutil.copy(os.path.join(ROOT, f), os.path.join(backup, os.path.basename(f)))
    bad = []
    try:
        # the clean source has to pass every audit first, or a failure below
        # proves nothing
        for audit in sorted({c[2] for c in CASES}):
            r = run(audit)
            if r.returncode != 0:
                bad.append(f'{audit} fails on the clean source - fix that first:\n{r.stdout[-400:]}')
        if bad:
            raise SystemExit
        for seen, prog, audit, edits in CASES:
            try:
                for f, old, new in edits:
                    path = os.path.join(ROOT, f)
                    s = open(path, encoding='utf-8').read()
                    if s.count(old) != 1:
                        bad.append(f'{os.path.basename(prog)} | {seen}: the statement to put back '
                                   f'is not in the source any more ({s.count(old)} matches) - '
                                   f'update this case')
                        raise KeyError
                    open(path, 'w', encoding='utf-8').write(s.replace(old, new))
                r = run(audit)
                caught = r.returncode != 0
                print(f'  {"caught " if caught else "MISSED "} {os.path.basename(prog):38} {seen}')
                if not caught:
                    bad.append(f'{audit} did not catch: {seen} in {prog}')
            except KeyError:
                pass
            finally:
                for f in files:
                    shutil.copy(os.path.join(backup, os.path.basename(f)), os.path.join(ROOT, f))
    except SystemExit:
        pass
    finally:
        for f in files:
            shutil.copy(os.path.join(backup, os.path.basename(f)), os.path.join(ROOT, f))
        shutil.rmtree(backup)
    print()
    if bad:
        print('\n'.join(bad))
        sys.exit(1)
    print(f'clean - all {len(CASES)} past errors, put back into the current source, are '
          f'caught by an audit')


if __name__ == '__main__':
    main()
