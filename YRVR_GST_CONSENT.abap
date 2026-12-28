*&---------------------------------------------------------------------*
*& Report  YRVR_GST_CONSENT
*&---------------------------------------------------------------------*
*& GST credit note (Phase 1A) - customer consent / DMS screen.
*&
*& The zonal office (ZO) user uploads the customer's consent PDF:
*&   - the PDF is stored in DMS (document type QAI, storage Y_SD,
*&     authorization group = zone, object link to the customer KNA1);
*&   - the DMS document number is the consent reference;
*&   - the customer flag KNA1-KATR10 is set to 'X' (Opted for GST credit
*&     note) through the Business Partner (CL_MD_BP_MAINTAIN);
*&   - every action is logged in table YRVA_GST_CONSENT.
*& Actions: Upload, Replace PDF, Withdraw, Delete, Display PDF, History.
*& One customer at a time. Users: YRVA_ZO_EMAIL purpose 'PG' of the zone.
*&
*& Prerequisites (see GAIL_GST_CN_PHASE1_TECHNICAL_DESIGN.md):
*&   - table YRVA_GST_CONSENT and its data elements (SE11);
*&   - GUI status 'STANDARD' with UPLD REPL WDRW DELE DISP HIST REFR (SE41);
*&   - TVK0 value 'X' for KATR10 ("Opted for GST credit note");
*&   - T-code YRV_GSTCONS.
*& Old DMS documents are never deleted by this program (audit trail).
*&---------------------------------------------------------------------*
REPORT yrvr_gst_consent.

TYPE-POOLS: slis, icon, abap.

TABLES: knvv.

CONSTANTS:
  gc_vkorg   TYPE vkorg   VALUE '5000',
  gc_spart   TYPE spart   VALUE '20',
  gc_purpose TYPE yrva_zo_email-yy_purpose VALUE 'PG',
  gc_dokar   TYPE dokar   VALUE 'QAI',
  gc_dokvr   TYPE dokvr   VALUE '00',
  gc_doktl   TYPE doktl_d VALUE '000',
* GAIL 28.12.2026: Y_GAIL for testing (as in YRVR098); design value Y_SD
  gc_storage TYPE bapi_doc_files2-storagecategory VALUE 'Y_GAIL',
  gc_maxsize TYPE i       VALUE 153600,          " QAI file size limit
  gc_opted   TYPE c LENGTH 1 VALUE 'X',
  gc_update  TYPE c LENGTH 1 VALUE 'U',
  gc_pdfhead TYPE x LENGTH 4 VALUE '25504446'.   " '%PDF'

* Actions written to YRVA_GST_CONSENT-ACTION
CONSTANTS:
  gc_act_upload   TYPE c LENGTH 1 VALUE 'U',
  gc_act_replace  TYPE c LENGTH 1 VALUE 'R',
  gc_act_withdraw TYPE c LENGTH 1 VALUE 'W',
  gc_act_delete   TYPE c LENGTH 1 VALUE 'D'.

TYPES: BEGIN OF ty_zone,
         vkbur TYPE vkbur,
         bezei TYPE tvkbt-bezei,
       END OF ty_zone.

TYPES: BEGIN OF ty_out,
         sel      TYPE flag,
         icon     TYPE icon_d,
         kunnr    TYPE kunnr,
         name1    TYPE kna1-name1,
         ort01    TYPE kna1-ort01,
         regio    TYPE kna1-regio,
         stcd3    TYPE kna1-stcd3,
         ktokd    TYPE kna1-ktokd,
         aufsd    TYPE kna1-aufsd,
         katr10   TYPE kna1-katr10,
         status   TYPE c LENGTH 40,
         doknr    TYPE doknr,
         dokar    TYPE dokar,
         dokvr    TYPE dokvr,
         doktl    TYPE doktl_d,
         act_txt  TYPE c LENGTH 20,
         act_date TYPE erdat,
         act_user TYPE ernam,
         remarks  TYPE yrva_gst_consent-remarks,
       END OF ty_out.

TYPES: BEGIN OF ty_hist,
         lognr    TYPE yrva_gst_consent-lognr,
         act_txt  TYPE c LENGTH 20,
         status   TYPE c LENGTH 40,
         doknr    TYPE doknr,
         dokvr    TYPE dokvr,
         filename TYPE yrva_gst_consent-filename,
         filesize TYPE i,
         remarks  TYPE yrva_gst_consent-remarks,
         ernam    TYPE ernam,
         erdat    TYPE erdat,
         erzet    TYPE erzet,
       END OF ty_hist.

DATA: gt_zone TYPE STANDARD TABLE OF ty_zone,
      gt_out  TYPE STANDARD TABLE OF ty_out,
      gs_out  TYPE ty_out,
      gt_fcat TYPE slis_t_fieldcat_alv,
      gs_layo TYPE slis_layout_alv,
      gt_log  TYPE STANDARD TABLE OF yrva_gst_consent.

*----------------------------------------------------------------------*
* Selection screen
*----------------------------------------------------------------------*
SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE TEXT-b01.
PARAMETERS     p_vkbur TYPE vkbur OBLIGATORY.
SELECT-OPTIONS s_kunnr FOR knvv-kunnr.
SELECTION-SCREEN END OF BLOCK b1.

SELECTION-SCREEN BEGIN OF BLOCK b2 WITH FRAME TITLE TEXT-b02.
PARAMETERS: p_all RADIOBUTTON GROUP st DEFAULT 'X',
            p_opt RADIOBUTTON GROUP st,
            p_not RADIOBUTTON GROUP st.
SELECTION-SCREEN END OF BLOCK b2.

*----------------------------------------------------------------------*
INITIALIZATION.
  PERFORM load_user_zones.
  IF lines( gt_zone ) = 1.
    READ TABLE gt_zone INTO DATA(ls_zone1) INDEX 1.
    p_vkbur = ls_zone1-vkbur.
  ENDIF.

AT SELECTION-SCREEN ON VALUE-REQUEST FOR p_vkbur.
  PERFORM f4_zone.

AT SELECTION-SCREEN ON p_vkbur.
  PERFORM check_zone.

START-OF-SELECTION.
  PERFORM select_data.
  IF gt_out IS INITIAL.
    MESSAGE 'No customers found for the selection' TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.
  PERFORM build_fcat.
  PERFORM display_alv.

*&---------------------------------------------------------------------*
*&      Form  load_user_zones
*&---------------------------------------------------------------------*
*  Zones (sales offices) of the logged-on user from YRVA_ZO_EMAIL,
*  purpose PG. The user ID is compared without leading zeros, because
*  some rows hold the number without them (e.g. '18996').
*----------------------------------------------------------------------*
FORM load_user_zones.
  DATA: lv_me   TYPE string,
        lv_user TYPE string,
        ls_zone TYPE ty_zone.

  CLEAR gt_zone.
  lv_me = sy-uname.
  SHIFT lv_me LEFT DELETING LEADING '0'.

  SELECT yy_vkbur, yy_usnam FROM yrva_zo_email
    WHERE yy_purpose = @gc_purpose
    INTO TABLE @DATA(lt_rows).

  LOOP AT lt_rows INTO DATA(ls_row).
    lv_user = ls_row-yy_usnam.
    CONDENSE lv_user.
    SHIFT lv_user LEFT DELETING LEADING '0'.
    IF lv_user IS INITIAL OR lv_user <> lv_me.
      CONTINUE.
    ENDIF.
    ls_zone-vkbur = ls_row-yy_vkbur.
    COLLECT ls_zone INTO gt_zone.
  ENDLOOP.

  LOOP AT gt_zone INTO ls_zone.
    SELECT SINGLE bezei FROM tvkbt
      WHERE spras = 'E' AND vkbur = @ls_zone-vkbur
      INTO @ls_zone-bezei.
    MODIFY gt_zone FROM ls_zone.
  ENDLOOP.
  SORT gt_zone BY vkbur.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  f4_zone
*&---------------------------------------------------------------------*
FORM f4_zone.
  IF gt_zone IS INITIAL.
    MESSAGE 'You are not maintained in YRVA_ZO_EMAIL (purpose PG)' TYPE 'S'
      DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.
  CALL FUNCTION 'F4IF_INT_TABLE_VALUE_REQUEST'
    EXPORTING
      retfield        = 'VKBUR'
      dynpprog        = sy-repid
      dynpnr          = sy-dynnr
      dynprofield     = 'P_VKBUR'
      window_title    = 'Zone (Sales Office)'
      value_org       = 'S'
    TABLES
      value_tab       = gt_zone
    EXCEPTIONS
      parameter_error = 1
      no_values_found = 2
      OTHERS          = 3.
  IF sy-subrc <> 0.
    MESSAGE 'No zone available' TYPE 'S' DISPLAY LIKE 'E'.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  check_zone
*&---------------------------------------------------------------------*
FORM check_zone.
  READ TABLE gt_zone TRANSPORTING NO FIELDS WITH KEY vkbur = p_vkbur.
  IF sy-subrc <> 0.
    MESSAGE |You are not authorised for zone { p_vkbur } | &&
            |(YRVA_ZO_EMAIL, purpose PG)| TYPE 'E'.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  select_data
*&---------------------------------------------------------------------*
*  Customers of the zone: KNVV 5000 / (10,20) or (20,20) / zone,
*  account group Z002 Z007, not flagged for deletion.
*  GAIL UAT 28.12.2026: only active customers and no CS -
*   - account group Z003 (CS / C&F agents) is left out;
*   - customers with an order block (central KNA1-AUFSD, or on every
*     sales area of the zone KNVV-AUFSD) are left out, unless they have
*     already opted - those stay so the consent can still be displayed
*     or withdrawn.
*----------------------------------------------------------------------*
FORM select_data.
  DATA: lt_kunnr TYPE STANDARD TABLE OF kunnr,
        ls_log   TYPE yrva_gst_consent.

  CLEAR: gt_out, gt_log.

  SELECT DISTINCT v~kunnr FROM knvv AS v
    INNER JOIN kna1 AS k ON k~kunnr = v~kunnr
    WHERE v~vkorg = @gc_vkorg
      AND v~vkbur = @p_vkbur
      AND v~spart = @gc_spart
      AND v~vtweg IN ( '10', '20' )
      AND v~loevm = @space
      AND v~aufsd = @space
      AND v~kunnr IN @s_kunnr
      AND k~ktokd IN ( 'Z002', 'Z007' )
      AND k~loevm = @space
      AND k~aufsd = @space
    INTO TABLE @lt_kunnr.
* blocked customers who have already opted stay on the list
  SELECT DISTINCT v~kunnr FROM knvv AS v
    INNER JOIN kna1 AS k ON k~kunnr = v~kunnr
    WHERE v~vkorg = @gc_vkorg
      AND v~vkbur = @p_vkbur
      AND v~spart = @gc_spart
      AND v~vtweg IN ( '10', '20' )
      AND v~loevm = @space
      AND v~kunnr IN @s_kunnr
      AND k~ktokd IN ( 'Z002', 'Z007' )
      AND k~loevm = @space
      AND k~katr10 = @gc_opted
    APPENDING TABLE @lt_kunnr.
  SORT lt_kunnr.
  DELETE ADJACENT DUPLICATES FROM lt_kunnr.
  IF lt_kunnr IS INITIAL.
    RETURN.
  ENDIF.

  SELECT kunnr, name1, ort01, regio, stcd3, ktokd, aufsd, katr10
    FROM kna1
    FOR ALL ENTRIES IN @lt_kunnr
    WHERE kunnr = @lt_kunnr-table_line
    INTO TABLE @DATA(lt_kna1).

  SELECT * FROM yrva_gst_consent
    FOR ALL ENTRIES IN @lt_kunnr
    WHERE kunnr = @lt_kunnr-table_line
    INTO TABLE @gt_log.
  SORT gt_log BY kunnr ASCENDING lognr DESCENDING.

  LOOP AT lt_kna1 INTO DATA(ls_kna1).
    IF p_opt = 'X' AND ls_kna1-katr10 <> gc_opted.
      CONTINUE.
    ENDIF.
    IF p_not = 'X' AND ls_kna1-katr10 = gc_opted.
      CONTINUE.
    ENDIF.
    CLEAR gs_out.
    MOVE-CORRESPONDING ls_kna1 TO gs_out.
    READ TABLE gt_log INTO ls_log WITH KEY kunnr = ls_kna1-kunnr.
    IF sy-subrc = 0.
      PERFORM fill_log_fields USING ls_log CHANGING gs_out.
    ENDIF.
    PERFORM fill_status CHANGING gs_out.
    APPEND gs_out TO gt_out.
  ENDLOOP.
  SORT gt_out BY kunnr.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  fill_log_fields   (latest log row -> output row)
*&---------------------------------------------------------------------*
FORM fill_log_fields USING    is_log TYPE yrva_gst_consent
                     CHANGING cs_out TYPE ty_out.
  cs_out-dokar    = is_log-dokar.
  cs_out-doknr    = is_log-doknr.
  cs_out-dokvr    = is_log-dokvr.
  cs_out-doktl    = is_log-doktl.
  cs_out-act_date = is_log-erdat.
  cs_out-act_user = is_log-ernam.
  cs_out-remarks  = is_log-remarks.
  PERFORM action_text USING is_log-action CHANGING cs_out-act_txt.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  fill_status
*&---------------------------------------------------------------------*
FORM fill_status CHANGING cs_out TYPE ty_out.
  IF cs_out-katr10 = gc_opted.
    cs_out-status = 'Opted for GST credit note'.
    cs_out-icon   = icon_green_light.
  ELSE.
    cs_out-status = 'Not Opted for GST credit note'.
    cs_out-icon   = icon_red_light.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  action_text
*&---------------------------------------------------------------------*
FORM action_text USING iv_action TYPE c CHANGING cv_text TYPE c.
  CASE iv_action.
    WHEN gc_act_upload.   cv_text = 'Uploaded'.
    WHEN gc_act_replace.  cv_text = 'PDF replaced'.
    WHEN gc_act_withdraw. cv_text = 'Withdrawn'.
    WHEN gc_act_delete.   cv_text = 'Deleted'.
    WHEN OTHERS.          CLEAR cv_text.
  ENDCASE.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  build_fcat
*&---------------------------------------------------------------------*
FORM build_fcat.
  CLEAR gt_fcat.
  PERFORM add_fcat USING 'SEL'      'Select'                 6  'X'.
  PERFORM add_fcat USING 'ICON'     'St.'                    4  ' '.
  PERFORM add_fcat USING 'KUNNR'    'Customer'               10 ' '.
  PERFORM add_fcat USING 'NAME1'    'Name'                   30 ' '.
  PERFORM add_fcat USING 'ORT01'    'City'                   20 ' '.
  PERFORM add_fcat USING 'REGIO'    'Region'                 6  ' '.
  PERFORM add_fcat USING 'STCD3'    'GSTIN'                  16 ' '.
  PERFORM add_fcat USING 'KTOKD'    'Acc. Group'             6  ' '.
  PERFORM add_fcat USING 'AUFSD'    'Order Block'            5  ' '.
  PERFORM add_fcat USING 'STATUS'   'Consent Status'         30 ' '.
  PERFORM add_fcat USING 'DOKNR'    'Consent Doc. No. (DMS)' 15 ' '.
  PERFORM add_fcat USING 'DOKVR'    'Ver.'                   4  ' '.
  PERFORM add_fcat USING 'ACT_TXT'  'Last Action'            14 ' '.
  PERFORM add_fcat USING 'ACT_DATE' 'Action Date'            10 ' '.
  PERFORM add_fcat USING 'ACT_USER' 'Action By'              12 ' '.
  PERFORM add_fcat USING 'REMARKS'  'Remarks'                40 ' '.
ENDFORM.

FORM add_fcat USING iv_field TYPE c iv_text TYPE c
                    iv_len   TYPE i iv_edit TYPE c.
  DATA ls_fc TYPE slis_fieldcat_alv.
  ls_fc-fieldname = iv_field.
  ls_fc-seltext_l = iv_text.
  ls_fc-seltext_m = iv_text.
  ls_fc-seltext_s = iv_text.
  ls_fc-reptext_ddic = iv_text.
  ls_fc-outputlen = iv_len.
  IF iv_field = 'SEL'.
    ls_fc-checkbox = 'X'.
    ls_fc-edit     = iv_edit.
  ENDIF.
  IF iv_field = 'ICON'.
    ls_fc-icon = 'X'.
  ENDIF.
  IF iv_field = 'KUNNR' OR iv_field = 'DOKNR'.
    ls_fc-no_zero = 'X'.
  ENDIF.
  APPEND ls_fc TO gt_fcat.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  display_alv
*&---------------------------------------------------------------------*
FORM display_alv.
  gs_layo-zebra             = 'X'.
  gs_layo-colwidth_optimize = 'X'.
  CALL FUNCTION 'REUSE_ALV_GRID_DISPLAY'
    EXPORTING
      i_callback_program       = sy-repid
      i_callback_pf_status_set = 'SET_STATUS'
      i_callback_user_command  = 'USER_COMMAND'
      i_grid_title             = 'GST Credit Note - Customer Consent'
      is_layout                = gs_layo
      it_fieldcat              = gt_fcat
    TABLES
      t_outtab                 = gt_out
    EXCEPTIONS
      program_error            = 1
      OTHERS                   = 2.
  IF sy-subrc <> 0.
    MESSAGE 'ALV could not be displayed' TYPE 'S' DISPLAY LIKE 'E'.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  SET_STATUS  (ALV GUI status callback)
*&---------------------------------------------------------------------*
FORM set_status USING rt_extab TYPE slis_t_extab.            "#EC CALLED
  SET PF-STATUS 'STANDARD' EXCLUDING rt_extab.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  USER_COMMAND
*&---------------------------------------------------------------------*
FORM user_command USING r_ucomm     LIKE sy-ucomm            "#EC CALLED
                        rs_selfield TYPE slis_selfield.
  DATA: lr_grid TYPE REF TO cl_gui_alv_grid,
        lv_idx  TYPE sy-tabix.

  CALL FUNCTION 'GET_GLOBALS_FROM_SLVC_FULLSCR'
    IMPORTING
      e_grid = lr_grid.
  IF lr_grid IS NOT INITIAL.
    CALL METHOD lr_grid->check_changed_data.
  ENDIF.

  CASE r_ucomm.
    WHEN 'UPLD' OR 'REPL' OR 'WDRW' OR 'DELE' OR 'DISP' OR 'HIST'.
      PERFORM get_selected CHANGING lv_idx.
      IF lv_idx = 0.
        RETURN.
      ENDIF.
      READ TABLE gt_out INTO gs_out INDEX lv_idx.
      CASE r_ucomm.
        WHEN 'UPLD'. PERFORM do_upload  USING gc_act_upload.
        WHEN 'REPL'. PERFORM do_upload  USING gc_act_replace.
        WHEN 'WDRW'. PERFORM do_opt_out USING gc_act_withdraw.
        WHEN 'DELE'. PERFORM do_opt_out USING gc_act_delete.
        WHEN 'DISP'. PERFORM do_display.
        WHEN 'HIST'. PERFORM do_history.
      ENDCASE.
      IF r_ucomm <> 'DISP' AND r_ucomm <> 'HIST'.
        PERFORM refresh_row USING lv_idx.
        rs_selfield-refresh = 'X'.
      ENDIF.
    WHEN 'REFR'.
      PERFORM select_data.
      rs_selfield-refresh = 'X'.
  ENDCASE.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  get_selected   (exactly one ticked row)
*&---------------------------------------------------------------------*
FORM get_selected CHANGING cv_idx TYPE sy-tabix.
  DATA lv_cnt TYPE i.
  CLEAR cv_idx.
  LOOP AT gt_out INTO gs_out WHERE sel = 'X'.
    lv_cnt = lv_cnt + 1.
    cv_idx = sy-tabix.
  ENDLOOP.
  IF lv_cnt = 0.
    MESSAGE 'Select one customer' TYPE 'S' DISPLAY LIKE 'E'.
    CLEAR cv_idx.
  ELSEIF lv_cnt > 1.
    MESSAGE 'Select only one customer at a time' TYPE 'S' DISPLAY LIKE 'E'.
    CLEAR cv_idx.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  refresh_row   (re-read KNA1 and the log for one customer)
*&---------------------------------------------------------------------*
FORM refresh_row USING iv_idx TYPE sy-tabix.
  DATA: ls_out TYPE ty_out,
        ls_log TYPE yrva_gst_consent.

  READ TABLE gt_out INTO ls_out INDEX iv_idx.
  IF sy-subrc <> 0.
    RETURN.
  ENDIF.
  SELECT SINGLE katr10 FROM kna1 WHERE kunnr = @ls_out-kunnr
    INTO @ls_out-katr10.
  CLEAR: ls_out-dokar, ls_out-doknr, ls_out-dokvr, ls_out-doktl,
         ls_out-act_txt, ls_out-act_date, ls_out-act_user, ls_out-remarks.
  SELECT * FROM yrva_gst_consent
    WHERE kunnr = @ls_out-kunnr
    ORDER BY lognr DESCENDING
    INTO @ls_log UP TO 1 ROWS.
  ENDSELECT.
  IF sy-subrc = 0.
    PERFORM fill_log_fields USING ls_log CHANGING ls_out.
  ENDIF.
  PERFORM fill_status CHANGING ls_out.
  CLEAR ls_out-sel.
  MODIFY gt_out FROM ls_out INDEX iv_idx.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  current_flag   (KATR10 as it is in the database now)
*&---------------------------------------------------------------------*
FORM current_flag USING iv_kunnr TYPE kunnr CHANGING cv_flag TYPE kna1-katr10.
  CLEAR cv_flag.
  SELECT SINGLE katr10 FROM kna1 WHERE kunnr = @iv_kunnr INTO @cv_flag.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  do_upload   (U = upload / opt in, R = replace PDF)
*&---------------------------------------------------------------------*
FORM do_upload USING iv_action TYPE c.
  DATA: lv_flag  TYPE kna1-katr10,
        lv_file  TYPE string,
        lv_name  TYPE string,
        lv_size  TYPE i,
        lv_ok    TYPE abap_bool,
        lv_ans   TYPE c,
        lv_msg   TYPE string,
        lv_quest TYPE string,
        ls_doc   TYPE yrva_gst_consent,
        ls_bp    TYPE cvis_ei_extern.

  PERFORM current_flag USING gs_out-kunnr CHANGING lv_flag.
  IF iv_action = gc_act_upload AND lv_flag = gc_opted.
    MESSAGE 'Customer has already opted - use Replace PDF' TYPE 'S'
      DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.
  IF iv_action = gc_act_replace AND lv_flag <> gc_opted.
    MESSAGE 'Customer has not opted - use Upload consent' TYPE 'S'
      DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

  PERFORM pick_pdf CHANGING lv_file lv_name lv_size lv_ok.
  IF lv_ok = abap_false.
    RETURN.
  ENDIF.

  IF iv_action = gc_act_upload.
    lv_quest = |Upload { lv_name } and mark customer | &&
               |{ gs_out-kunnr ALPHA = OUT } as "Opted for GST credit note"?|.
  ELSE.
    lv_quest = |Replace the consent PDF of customer | &&
               |{ gs_out-kunnr ALPHA = OUT } with { lv_name }?|.
  ENDIF.
  PERFORM confirm USING lv_quest CHANGING lv_ans.
  IF lv_ans <> '1'.
    RETURN.
  ENDIF.

  PERFORM lock USING gs_out-kunnr CHANGING lv_msg.
  IF lv_msg IS NOT INITIAL.
    MESSAGE lv_msg TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

* 0. Customer attribute 10 must have the value X (table TVK0), else the
*    business partner cannot be updated (GAIL UAT 28.12.2026)
  IF iv_action = gc_act_upload.
    SELECT SINGLE katr10 FROM tvk0
      WHERE katr10 = @gc_opted
      INTO @DATA(lv_tvk0).
    IF sy-subrc <> 0.
      lv_msg = |Customer attribute 10: value { gc_opted } is not set up | &&
               |(table TVK0) - please inform BIS-SD|.
    ENDIF.
  ENDIF.
* 1. Business partner data (built first: no DMS document without a BP)
  IF iv_action = gc_act_upload AND lv_msg IS INITIAL.
    PERFORM bp_build USING gs_out-kunnr gc_opted CHANGING ls_bp lv_msg.
  ENDIF.
* 2. DMS document with the PDF, linked to the customer
  IF lv_msg IS INITIAL.
    PERFORM dms_create USING gs_out-kunnr lv_file CHANGING ls_doc lv_msg.
  ENDIF.
* 3. KATR10 = 'X' (upload only - a replace keeps the flag)
  IF lv_msg IS INITIAL AND iv_action = gc_act_upload.
    PERFORM bp_maintain USING ls_bp CHANGING lv_msg.
  ENDIF.
* 4. Log row
  IF lv_msg IS INITIAL.
    ls_doc-action   = iv_action.
    ls_doc-consent  = gc_opted.
    ls_doc-filename = lv_name.
    ls_doc-filesize = lv_size.
    PERFORM log_insert USING gs_out-kunnr CHANGING ls_doc lv_msg.
  ENDIF.
* 5. One commit for everything, or nothing
  IF lv_msg IS INITIAL.
    PERFORM commit CHANGING lv_msg.
  ELSE.
    PERFORM discard.
  ENDIF.
  PERFORM unlock USING gs_out-kunnr.

  IF lv_msg IS INITIAL.
    MESSAGE |Consent saved - DMS document { ls_doc-doknr ALPHA = OUT }| TYPE 'S'.
  ELSE.
    MESSAGE lv_msg TYPE 'S' DISPLAY LIKE 'E'.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  do_opt_out   (W = withdraw, D = delete uploaded in error)
*&---------------------------------------------------------------------*
FORM do_opt_out USING iv_action TYPE c.
  DATA: lv_flag   TYPE kna1-katr10,
        lv_remark TYPE yrva_gst_consent-remarks,
        lv_ans    TYPE c,
        lv_msg    TYPE string,
        lv_quest  TYPE string,
        lv_title  TYPE string,
        ls_doc    TYPE yrva_gst_consent,
        ls_last   TYPE yrva_gst_consent,
        ls_bp     TYPE cvis_ei_extern.

  PERFORM current_flag USING gs_out-kunnr CHANGING lv_flag.
  IF lv_flag <> gc_opted.
    MESSAGE 'Customer has not opted for GST credit note' TYPE 'S'
      DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

  IF iv_action = gc_act_withdraw.
    lv_title = 'Withdraw consent - reason'.
    lv_quest = |Withdraw the consent of customer { gs_out-kunnr ALPHA = OUT }? | &&
               |The customer becomes "Not Opted for GST credit note".|.
  ELSE.
    lv_title = 'Delete consent - reason'.
    lv_quest = |Delete the consent of customer { gs_out-kunnr ALPHA = OUT } | &&
               |(uploaded in error)? The DMS document is kept for audit.|.
  ENDIF.
  PERFORM get_remark USING lv_title CHANGING lv_remark.
  IF lv_remark IS INITIAL.
    MESSAGE 'A reason is required' TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.
  PERFORM confirm USING lv_quest CHANGING lv_ans.
  IF lv_ans <> '1'.
    RETURN.
  ENDIF.

  PERFORM lock USING gs_out-kunnr CHANGING lv_msg.
  IF lv_msg IS NOT INITIAL.
    MESSAGE lv_msg TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

* The log row keeps the document it refers to
  SELECT * FROM yrva_gst_consent
    WHERE kunnr = @gs_out-kunnr
    ORDER BY lognr DESCENDING
    INTO @ls_last UP TO 1 ROWS.
  ENDSELECT.
  ls_doc-dokar = ls_last-dokar.
  ls_doc-doknr = ls_last-doknr.
  ls_doc-dokvr = ls_last-dokvr.
  ls_doc-doktl = ls_last-doktl.

  PERFORM bp_build USING gs_out-kunnr space CHANGING ls_bp lv_msg.
  IF lv_msg IS INITIAL.
    PERFORM bp_maintain USING ls_bp CHANGING lv_msg.
  ENDIF.
  IF lv_msg IS INITIAL.
    ls_doc-action  = iv_action.
    ls_doc-consent = space.
    ls_doc-remarks = lv_remark.
    PERFORM log_insert USING gs_out-kunnr CHANGING ls_doc lv_msg.
  ENDIF.
  IF lv_msg IS INITIAL.
    PERFORM commit CHANGING lv_msg.
  ELSE.
    PERFORM discard.
  ENDIF.
  PERFORM unlock USING gs_out-kunnr.

  IF lv_msg IS INITIAL.
    MESSAGE |Customer { gs_out-kunnr ALPHA = OUT } is now | &&
            |"Not Opted for GST credit note"| TYPE 'S'.
  ELSE.
    MESSAGE lv_msg TYPE 'S' DISPLAY LIKE 'E'.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  pick_pdf   (file dialog + checks: .pdf, %PDF, <= 150 KB)
*&---------------------------------------------------------------------*
FORM pick_pdf CHANGING cv_file TYPE string
                       cv_name TYPE string
                       cv_size TYPE i
                       cv_ok   TYPE abap_bool.
  DATA: lt_files TYPE filetable,
        ls_fname TYPE file_table,
        lv_rc    TYPE i,
        lv_act   TYPE i,
        lt_bin   TYPE solix_tab,
        ls_bin   TYPE solix,
        lv_head  TYPE x LENGTH 4,
        lv_kb    TYPE i.

  cv_ok = abap_false.
  CLEAR: cv_file, cv_name, cv_size.

  cl_gui_frontend_services=>file_open_dialog(
    EXPORTING
      window_title            = 'Select the consent PDF (max. 150 KB)'
      file_filter             = 'PDF files (*.pdf)|*.pdf'
      multiselection          = abap_false
    CHANGING
      file_table              = lt_files
      rc                      = lv_rc
      user_action             = lv_act
    EXCEPTIONS
      file_open_dialog_failed = 1
      cntl_error              = 2
      error_no_gui            = 3
      not_supported_by_gui    = 4
      OTHERS                  = 5 ).
  IF sy-subrc <> 0 OR lv_act <> cl_gui_frontend_services=>action_ok.
    RETURN.
  ENDIF.
  READ TABLE lt_files INTO ls_fname INDEX 1.
  IF sy-subrc <> 0.
    RETURN.
  ENDIF.
  cv_file = ls_fname-filename.

  IF to_upper( cv_file ) NP '*.PDF'.
    MESSAGE 'Only PDF files are allowed' TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

  cl_gui_frontend_services=>gui_upload(
    EXPORTING
      filename                = cv_file
      filetype                = 'BIN'
    IMPORTING
      filelength              = cv_size
    CHANGING
      data_tab                = lt_bin
    EXCEPTIONS
      file_open_error         = 1
      file_read_error         = 2
      OTHERS                  = 3 ).
  IF sy-subrc <> 0.
    MESSAGE 'The file could not be read' TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

  IF cv_size <= 0.
    MESSAGE 'The file is empty' TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.
  IF cv_size > gc_maxsize.
    lv_kb = cv_size / 1024.
    MESSAGE |File is { lv_kb } KB - maximum 150 KB allowed| TYPE 'S'
      DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

  READ TABLE lt_bin INTO ls_bin INDEX 1.
  lv_head = ls_bin-line.
  IF lv_head <> gc_pdfhead.
    MESSAGE 'The file is not a valid PDF' TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

* File name without the folder (for the log)
  cv_name = substring_after( val = cv_file sub = '\' occ = -1 ).
  IF cv_name IS INITIAL.
    cv_name = cv_file.
  ENDIF.
  cv_ok = abap_true.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  dms_create   (BAPI_DOCUMENT_CREATE2, no commit here)
*&---------------------------------------------------------------------*
*  Same call as GAIL program YRVR098_BG_DMS_UPLOAD, with document type
*  QAI, storage Y_SD, authorization group = zone and a link to KNA1.
*----------------------------------------------------------------------*
FORM dms_create USING    iv_kunnr TYPE kunnr
                         iv_file  TYPE string
                CHANGING cs_doc   TYPE yrva_gst_consent
                         cv_msg   TYPE string.
  DATA: ls_head  TYPE bapi_doc_draw2,
        lt_files TYPE STANDARD TABLE OF bapi_doc_files2,
        ls_file  TYPE bapi_doc_files2,
        lt_links TYPE STANDARD TABLE OF bapi_doc_drad,
        ls_link  TYPE bapi_doc_drad,
        ls_ret   TYPE bapiret2,
        lv_type  TYPE bapi_doc_aux-doctype,
        lv_numb  TYPE bapi_doc_aux-docnumber,
        lv_part  TYPE bapi_doc_aux-docpart,
        lv_vers  TYPE bapi_doc_aux-docversion,
        lv_dappl TYPE tdwp-dappl.

* Workstation application for PDF, read as in YRVR098 (TDWP)
  SELECT dappl FROM tdwp
    WHERE dateifrmt LIKE '%pdf%'
    ORDER BY PRIMARY KEY
    INTO @lv_dappl UP TO 1 ROWS.
  ENDSELECT.
  IF lv_dappl IS INITIAL.
    lv_dappl = 'PDF'.
  ENDIF.

  ls_head-documenttype    = gc_dokar.
  ls_head-documentversion = gc_dokvr.
  ls_head-documentpart    = gc_doktl.
  ls_head-authoritygroup  = p_vkbur.
  ls_head-description     = |GST CN consent { iv_kunnr ALPHA = OUT }|.

  ls_file-storagecategory = gc_storage.
  ls_file-docfile         = iv_file.
  ls_file-wsapplication   = lv_dappl.
  ls_file-originaltype    = '1'.
  APPEND ls_file TO lt_files.

  ls_link-objecttype = 'KNA1'.
  ls_link-objectkey  = iv_kunnr.            " internal format, with zeros
  APPEND ls_link TO lt_links.

  CALL FUNCTION 'BAPI_DOCUMENT_CREATE2'                "#EC CI_USAGE_OK[2438131]
    EXPORTING
      documentdata    = ls_head
      defaultclass    = 'X'
    IMPORTING
      documenttype    = lv_type
      documentnumber  = lv_numb
      documentpart    = lv_part
      documentversion = lv_vers
      return          = ls_ret
    TABLES
      objectlinks     = lt_links
      documentfiles   = lt_files.

  IF ls_ret-type CA 'EAX' OR lv_numb IS INITIAL.
    cv_msg = |DMS document not created: { ls_ret-message }|.
    RETURN.
  ENDIF.
  cs_doc-dokar = lv_type.
  cs_doc-doknr = lv_numb.
  cs_doc-doktl = lv_part.
  cs_doc-dokvr = lv_vers.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  bp_build   (CVIS_EI_EXTERN with KATR10 + its X flag)
*&---------------------------------------------------------------------*
*  Same pattern as the vendor change programs (ZFI_CIMMRA_BP): partner
*  by its GUID (CVI_CUST_LINK), customer by its number, task 'U'.
*  KATR10 is set with ASSIGN COMPONENT so the program activates even
*  if the field were missing in the API structure.
*----------------------------------------------------------------------*
FORM bp_build USING    iv_kunnr TYPE kunnr
                       iv_value TYPE c
              CHANGING cs_data  TYPE cvis_ei_extern
                       cv_msg   TYPE string.
  DATA lv_guid TYPE bu_partner_guid.
  FIELD-SYMBOLS: <lv_val> TYPE any,
                 <lv_x>   TYPE any.

  CLEAR cs_data.
  SELECT SINGLE partner_guid FROM cvi_cust_link
    WHERE customer = @iv_kunnr INTO @lv_guid.
  IF lv_guid IS INITIAL.
    cv_msg = |Customer { iv_kunnr ALPHA = OUT } has no business partner | &&
             |(CVI_CUST_LINK)|.
    RETURN.
  ENDIF.

  cs_data-partner-header-object_task                  = gc_update.
  cs_data-partner-header-object_instance-bpartnerguid = lv_guid.
  cs_data-customer-header-object_task                 = gc_update.
  cs_data-customer-header-object_instance-kunnr       = iv_kunnr.

  ASSIGN COMPONENT 'KATR10'
    OF STRUCTURE cs_data-customer-central_data-central-data TO <lv_val>.
  IF sy-subrc = 0.
    ASSIGN COMPONENT 'KATR10'
      OF STRUCTURE cs_data-customer-central_data-central-datax TO <lv_x>.
  ENDIF.
  IF sy-subrc <> 0.
    cv_msg = 'Field KATR10 is not in the customer API (CVIS_EI_EXTERN)'.
    RETURN.
  ENDIF.
  <lv_val> = iv_value.
  <lv_x>   = abap_true.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  bp_maintain   (CL_MD_BP_MAINTAIN=>MAINTAIN, no commit)
*&---------------------------------------------------------------------*
FORM bp_maintain USING    is_data TYPE cvis_ei_extern
                 CHANGING cv_msg  TYPE string.
  DATA: lt_in  TYPE cvis_ei_extern_t,
        lt_ret TYPE bapiretm,
        ls_r2  TYPE bapiret2,
        lx_err TYPE REF TO cx_root.
  FIELD-SYMBOLS: <ls_ret> TYPE any,
                 <lt_sub> TYPE ANY TABLE,
                 <ls_sub> TYPE any.

  APPEND is_data TO lt_in.
  TRY.
      cl_md_bp_maintain=>maintain(
        EXPORTING i_data   = lt_in
        IMPORTING e_return = lt_ret ).
    CATCH cx_root INTO lx_err.
      cv_msg = |Business partner not updated: { lx_err->get_text( ) }|.
      RETURN.
  ENDTRY.

* BAPIRETM lines carry a nested message table (OBJECT_MSG)
  LOOP AT lt_ret ASSIGNING <ls_ret>.
    ASSIGN COMPONENT 'OBJECT_MSG' OF STRUCTURE <ls_ret> TO <lt_sub>.
    IF sy-subrc <> 0.
      CONTINUE.
    ENDIF.
    LOOP AT <lt_sub> ASSIGNING <ls_sub>.
      CLEAR ls_r2.
      MOVE-CORRESPONDING <ls_sub> TO ls_r2.
      IF ls_r2-type CA 'EAX'.
        cv_msg = |Business partner not updated: { ls_r2-message }|.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDLOOP.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  log_insert   (next LOGNR of the customer; customer locked)
*&---------------------------------------------------------------------*
FORM log_insert USING    iv_kunnr TYPE kunnr
                CHANGING cs_log   TYPE yrva_gst_consent
                         cv_msg   TYPE string.
  DATA lv_max TYPE yrva_gst_consent-lognr.

  SELECT MAX( lognr ) FROM yrva_gst_consent
    WHERE kunnr = @iv_kunnr INTO @lv_max.
  cs_log-mandt = sy-mandt.
  cs_log-kunnr = iv_kunnr.
  cs_log-lognr = lv_max + 1.
  cs_log-vkbur = p_vkbur.
  cs_log-ernam = sy-uname.
  cs_log-erdat = sy-datum.
  cs_log-erzet = sy-uzeit.
  INSERT yrva_gst_consent FROM cs_log.
  IF sy-subrc <> 0.
    cv_msg = 'Log table YRVA_GST_CONSENT could not be updated'.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  commit   (BAPI_TRANSACTION_COMMIT WAIT, as in ZFI_CIMMRA_BP)
*&---------------------------------------------------------------------*
FORM commit CHANGING cv_msg TYPE string.
  DATA ls_ret TYPE bapiret2.
  CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
    EXPORTING
      wait   = abap_true
    IMPORTING
      return = ls_ret.
  PERFORM bp_reset.
  IF ls_ret-type CA 'EAX'.
    cv_msg = |Update failed, nothing saved: { ls_ret-message } (SM13)|.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  discard   (rollback + reset of the BP buffers)
*&---------------------------------------------------------------------*
FORM discard.
  CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
  PERFORM bp_reset.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  bp_reset
*&---------------------------------------------------------------------*
*  The BP and the customer API keep buffers that COMMIT / ROLLBACK do
*  not empty; without a reset the next customer of the same session can
*  be checked against the previous one. Called by name: skipped where
*  the function / method does not exist.
*----------------------------------------------------------------------*
FORM bp_reset.
  TRY.
      CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
    CATCH cx_sy_dyn_call_illegal_func ##NO_HANDLER.
  ENDTRY.
  TRY.
      CALL METHOD ('CMD_EI_API')=>('INITIALIZE').
    CATCH cx_sy_dyn_call_error ##NO_HANDLER.
  ENDTRY.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  lock / unlock   (customer master lock object EXKNA1)
*&---------------------------------------------------------------------*
FORM lock USING iv_kunnr TYPE kunnr CHANGING cv_msg TYPE string.
  CLEAR cv_msg.
  CALL FUNCTION 'ENQUEUE_EXKNA1'
    EXPORTING
      kunnr          = iv_kunnr
    EXCEPTIONS
      foreign_lock   = 1
      system_failure = 2
      OTHERS         = 3.
  IF sy-subrc = 1.
    cv_msg = |Customer { iv_kunnr ALPHA = OUT } is being processed by | &&
             |user { sy-msgv1 } - try again later|.
  ELSEIF sy-subrc <> 0.
    cv_msg = |Customer { iv_kunnr ALPHA = OUT } could not be locked|.
  ENDIF.
ENDFORM.

FORM unlock USING iv_kunnr TYPE kunnr.
  CALL FUNCTION 'DEQUEUE_EXKNA1'
    EXPORTING
      kunnr = iv_kunnr.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  confirm
*&---------------------------------------------------------------------*
FORM confirm USING iv_text TYPE string CHANGING cv_ans TYPE c.
  DATA lv_text TYPE c LENGTH 400.
  CLEAR cv_ans.
  lv_text = iv_text.
  CALL FUNCTION 'POPUP_TO_CONFIRM'
    EXPORTING
      titlebar              = 'GST Credit Note - Customer Consent'
      text_question         = lv_text
      text_button_1         = 'Yes'
      icon_button_1         = 'ICON_OKAY'
      text_button_2         = 'No'
      icon_button_2         = 'ICON_CANCEL'
      default_button        = '2'
      display_cancel_button = ' '
    IMPORTING
      answer                = cv_ans
    EXCEPTIONS
      text_not_found        = 1
      OTHERS                = 2.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  get_remark   (mandatory reason, as in YCIS_APPROVE)
*&---------------------------------------------------------------------*
FORM get_remark USING iv_title TYPE string CHANGING cv_remark TYPE yrva_gst_consent-remarks.
  DATA: lt_fields TYPE STANDARD TABLE OF sval,
        ls_field  TYPE sval,
        lv_ret    TYPE c,
        lv_title  TYPE c LENGTH 60.

  CLEAR cv_remark.
  lv_title = iv_title.
  ls_field-tabname   = 'YRVA_GST_CONSENT'.
  ls_field-fieldname = 'REMARKS'.
  ls_field-fieldtext = 'Reason'.
  ls_field-field_obl = 'X'.
  APPEND ls_field TO lt_fields.
  CALL FUNCTION 'POPUP_GET_VALUES'
    EXPORTING
      popup_title     = lv_title
    IMPORTING
      returncode      = lv_ret
    TABLES
      fields          = lt_fields
    EXCEPTIONS
      error_in_fields = 1
      OTHERS          = 2.
  IF sy-subrc = 0 AND lv_ret <> 'A'.
    READ TABLE lt_fields INTO ls_field INDEX 1.
    cv_remark = ls_field-value.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  do_display   (latest consent PDF in CV03N)
*&---------------------------------------------------------------------*
FORM do_display.
  DATA ls_log TYPE yrva_gst_consent.

  SELECT * FROM yrva_gst_consent
    WHERE kunnr = @gs_out-kunnr
      AND doknr <> @space
    ORDER BY lognr DESCENDING
    INTO @ls_log UP TO 1 ROWS.
  ENDSELECT.
  IF sy-subrc <> 0.
    MESSAGE 'No consent document for this customer' TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.

  AUTHORITY-CHECK OBJECT 'S_TCODE' ID 'TCD' FIELD 'CV03N'.
  IF sy-subrc <> 0.
    MESSAGE 'No authorization for transaction CV03N' TYPE 'S' DISPLAY LIKE 'E'.
    RETURN.
  ENDIF.
  SET PARAMETER ID 'CV1' FIELD ls_log-doknr.
  SET PARAMETER ID 'CV2' FIELD ls_log-dokar.
  SET PARAMETER ID 'CV3' FIELD ls_log-dokvr.
  SET PARAMETER ID 'CV4' FIELD ls_log-doktl.
  CALL TRANSACTION 'CV03N' AND SKIP FIRST SCREEN.         "#EC CI_CALLTA
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  do_history   (all log rows of the customer, pop-up ALV)
*&---------------------------------------------------------------------*
FORM do_history.
  DATA: lt_hist TYPE STANDARD TABLE OF ty_hist,
        ls_hist TYPE ty_hist,
        lt_fc   TYPE slis_t_fieldcat_alv,
        ls_fc   TYPE slis_fieldcat_alv,
        ls_lay  TYPE slis_layout_alv.

  SELECT * FROM yrva_gst_consent
    WHERE kunnr = @gs_out-kunnr
    ORDER BY lognr DESCENDING
    INTO TABLE @DATA(lt_log).
  IF lt_log IS INITIAL.
    MESSAGE 'No consent history for this customer' TYPE 'S'.
    RETURN.
  ENDIF.

  LOOP AT lt_log INTO DATA(ls_log).
    CLEAR ls_hist.
    MOVE-CORRESPONDING ls_log TO ls_hist.
    PERFORM action_text USING ls_log-action CHANGING ls_hist-act_txt.
    IF ls_log-consent = gc_opted.
      ls_hist-status = 'Opted for GST credit note'.
    ELSE.
      ls_hist-status = 'Not Opted for GST credit note'.
    ENDIF.
    APPEND ls_hist TO lt_hist.
  ENDLOOP.

  DEFINE add_h.
    CLEAR ls_fc.
    ls_fc-fieldname = &1.
    ls_fc-seltext_l = &2.
    ls_fc-seltext_m = &2.
    ls_fc-seltext_s = &2.
    ls_fc-reptext_ddic = &2.
    APPEND ls_fc TO lt_fc.
  END-OF-DEFINITION.
  add_h 'LOGNR'    'No.'.
  add_h 'ACT_TXT'  'Action'.
  add_h 'STATUS'   'Status after action'.
  add_h 'DOKNR'    'DMS Doc. No.'.
  add_h 'DOKVR'    'Ver.'.
  add_h 'FILENAME' 'File'.
  add_h 'FILESIZE' 'Bytes'.
  add_h 'REMARKS'  'Reason'.
  add_h 'ERNAM'    'User'.
  add_h 'ERDAT'    'Date'.
  add_h 'ERZET'    'Time'.

  ls_lay-zebra             = 'X'.
  ls_lay-colwidth_optimize = 'X'.
  CALL FUNCTION 'REUSE_ALV_GRID_DISPLAY'
    EXPORTING
      i_callback_program    = sy-repid
      i_grid_title          = 'Consent history'
      is_layout             = ls_lay
      it_fieldcat           = lt_fc
      i_screen_start_column = 5
      i_screen_start_line   = 3
      i_screen_end_column   = 150
      i_screen_end_line     = 18
    TABLES
      t_outtab              = lt_hist
    EXCEPTIONS
      program_error         = 1
      OTHERS                = 2.
  IF sy-subrc <> 0.
    MESSAGE 'History could not be displayed' TYPE 'S' DISPLAY LIKE 'E'.
  ENDIF.
ENDFORM.
