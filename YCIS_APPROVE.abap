*&---------------------------------------------------------------------*
*& Report  YCIS_APPROVE
*&---------------------------------------------------------------------*
*& CIS 2026-27 - 3-level approval workflow : LEVEL 2 (PC MKTG-HOD).
*&
*&   L1 (PC MKTG)      : runs YRVG004_QAIS_EXECUTE_N1, reviews the discount
*&                       ALV and CONFIRMs -> rows saved to YCIS_APPRVL with
*&                       WF_STATUS '20' (Pending L2); L2 users are e-mailed.
*&   L2 (PC MKTG-HOD)  : THIS program. Lists the Pending-L2 rows for the
*&                       user's sales office(s), select (checkbox / Select
*&                       All) and:
*&                         APPROVE -> WF_STATUS '30' (Pending L3), e-mail L3.
*&                         REJECT  -> WF_STATUS '10' (back to L1), e-mail L1.
*&   L3 (CPC)          : YCIS_EXECUTE - executes and creates the rebate order.
*&
*& Approval hierarchy & e-mail recipients are read from table YCIS_WF_APPR
*& (Sales Office / Department / Level / Sequence / User / E-mail), SM30.
*&
*& GUI status 'STANDARD' (with function codes APPR, REJ, SELALL, DESEL and
*& BACK/EXIT) must exist in this program - create it in SE41 (see doc).
*&---------------------------------------------------------------------*
REPORT  ycis_approve.

TYPE-POOLS: slis.

TABLES: ycis_apprvl, ycis_wf_appr.

CONSTANTS: gc_level TYPE ycis_wlevel VALUE '2'.   " this program = Level 2
* Strategic Monthly Discount (May/June'26): switched OFF for the PDR
* go-live (GAIL 17.11.2026), ACTIVATED again on GAIL request 30.11.2026 -
* the option is shown on T-codes YRVG004 / YRVG004_A / _E / _V / _F / _P.
* To switch it off again set the value to ' '.
CONSTANTS  gc_smd_active TYPE c VALUE 'X'.
* GAIL 02.12.2026: Additional CIS Linked Discount (scheme 'N', condition
* PE09 - slab rate on % of MCQ, maintained in VK11). ' ' = option hidden.
CONSTANTS  gc_cisl_active TYPE c VALUE 'X'.

TYPES: BEGIN OF ty_out,
         sel         TYPE flag,
         qais_no     TYPE ycis_apprvl-qais_no,
         scheme_type TYPE ycis_apprvl-scheme_type,
         stype_txt   TYPE char20,
         kunnr       TYPE ycis_apprvl-kunnr,
         cust_name   TYPE ycis_apprvl-cust_name,
         kvgr2       TYPE ycis_apprvl-kvgr2,
         sales_off   TYPE ycis_apprvl-sales_off,
*        CIS UAT 14.10.2026 pt.1/2: seasonal indicator + monthly waivers
*        (customer master YRVA_QAIS_DATA) shown at every level
         seas_ind    TYPE yrva_qais_data-p_r_indicator,
         sc_ind      TYPE yrva_qais_data-p_sc_indicator,
         waiver_1    TYPE yrva_qais_data-waiver_1,
         waiver_2    TYPE yrva_qais_data-waiver_2,
         wv_stat     TYPE ycis_apprvl-wv_stat,     " Shortfall/Customer Waiver status
         mcq_qty     TYPE p LENGTH 13 DECIMALS 3,
         lft_qty     TYPE p LENGTH 13 DECIMALS 3,       " group lifted qty
         ind_lft_qty TYPE p LENGTH 13 DECIMALS 3,   " individual lifted qty
         mcq_perc    TYPE p LENGTH 7 DECIMALS 2,
         elig_qty    TYPE p LENGTH 13 DECIMALS 3,
         rebate_val  TYPE p LENGTH 15 DECIMALS 2,
*        Strategic Monthly Discount (scheme T) - GAIL QAR 13.11.2026
         cis_date    TYPE d,                          " CIS entry date
         raf_qty     TYPE p LENGTH 13 DECIMALS 3,     " Raffia grades qty
         raf_rate    TYPE p LENGTH 9 DECIMALS 2,      " Raffia rate (Rs./MT)
         oth_qty     TYPE p LENGTH 13 DECIMALS 3,     " other grades qty
         oth_rate    TYPE p LENGTH 9 DECIMALS 2,      " other rate (Rs./MT)
*        Additional CIS Linked Discount (scheme N): slab rate = value / qty
         cl_rate     TYPE p LENGTH 9 DECIMALS 2,      " slab rate (Rs./MT)
         purch_no    TYPE ycis_apprvl-purch_no,
         wf_status   TYPE ycis_apprvl-wf_status,
         l1_user     TYPE ycis_apprvl-l1_user,
         l1_date     TYPE ycis_apprvl-l1_date,
         l1_time     TYPE ycis_apprvl-l1_time,
         remarks     TYPE ycis_apprvl-remarks,
*        CIS UAT 14.10.2026 pt.3: 'Executed' view - processing details
         wf_txt      TYPE char40,
         l2_user     TYPE ycis_apprvl-l2_user,
         l2_date     TYPE ycis_apprvl-l2_date,
         rem_l2      TYPE ycis_apprvl-rem_l2,
         rej_by      TYPE ycis_apprvl-rej_by,
         rej_date    TYPE ycis_apprvl-rej_date,
         rej_remarks TYPE ycis_apprvl-rej_remarks,
       END OF ty_out.

DATA: gt_appr  TYPE STANDARD TABLE OF ycis_apprvl,
      gs_appr  TYPE ycis_apprvl,
      gt_out   TYPE STANDARD TABLE OF ty_out,
      gs_out   TYPE ty_out,
      gt_fcat  TYPE slis_t_fieldcat_alv,
      gs_fcat  TYPE slis_fieldcat_alv,
      gs_layout TYPE slis_layout_alv,
      gr_office TYPE RANGE OF vkbur,
      gs_office LIKE LINE OF gr_office,
      gr_stype  TYPE RANGE OF ycis_apprvl-scheme_type,
      gs_stype  LIKE LINE OF gr_stype.

*--------------------------------------------------------------------*
DATA: gt_qais TYPE STANDARD TABLE OF yrva_qais_data.   " seasonal ind. / waivers

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE t_b1.
SELECT-OPTIONS: s_sptag FOR ycis_apprvl-period_from,
                s_vkbur FOR ycis_apprvl-sales_off,
                s_kunnr FOR ycis_apprvl-kunnr,
                s_kvgr2 FOR ycis_apprvl-kvgr2.
*   Scheme selection - same Monthly / Yearly choice as the L1 program
*   (YRVG004_QAIS_EXECUTE_N1). Monthly -> 'M', Yearly -> Annual 'A' +
*   Annual Consistency 'C'. GAIL 30.07.2026.
SELECTION-SCREEN BEGIN OF LINE.
PARAMETERS p_mon  RADIOBUTTON GROUP g1 DEFAULT 'X'.
SELECTION-SCREEN COMMENT 3(25) c_mon.
SELECTION-SCREEN END OF LINE.
SELECTION-SCREEN BEGIN OF LINE.
PARAMETERS p_year RADIOBUTTON GROUP g1.
SELECTION-SCREEN COMMENT 3(25) c_year.
SELECTION-SCREEN END OF LINE.
*   GAIL QAR 10.11.2026: separate selection for the Strategic Monthly
*   Discount (scheme type 'T') - no longer mixed with the monthly CIS
SELECTION-SCREEN BEGIN OF LINE.
PARAMETERS p_smd  RADIOBUTTON GROUP g1.
SELECTION-SCREEN COMMENT 3(45) c_smd.
SELECTION-SCREEN END OF LINE.
*   GAIL 02.12.2026: Additional CIS Linked Discount (scheme type 'N')
SELECTION-SCREEN BEGIN OF LINE.
PARAMETERS p_cisl RADIOBUTTON GROUP g1.
SELECTION-SCREEN COMMENT 3(45) c_cisl.
SELECTION-SCREEN END OF LINE.
SELECTION-SCREEN END OF BLOCK b1.
*   CIS UAT 14.10.2026 pt.3: Unexecuted = pending at this level (action
*   possible); Executed = already processed at this level (display only).
SELECTION-SCREEN BEGIN OF BLOCK b2 WITH FRAME TITLE t_b2.
SELECTION-SCREEN BEGIN OF LINE.
PARAMETERS p_unex RADIOBUTTON GROUP g2 DEFAULT 'X'.
SELECTION-SCREEN COMMENT 3(45) c_unex.
SELECTION-SCREEN END OF LINE.
SELECTION-SCREEN BEGIN OF LINE.
PARAMETERS p_exec RADIOBUTTON GROUP g2.
SELECTION-SCREEN COMMENT 3(45) c_exec.
SELECTION-SCREEN END OF LINE.
SELECTION-SCREEN END OF BLOCK b2.

INITIALIZATION.
  c_mon  = 'Monthly'.
  c_year = 'Yearly (Annual)'.
  c_smd  = 'Strategic Monthly Discount (May/June''26)'.
  c_cisl = 'Additional CIS Linked Discount for Nov''26'.   " GAIL 03.12.2026
  c_unex = 'Unexecuted (pending at L2)'.
  c_exec = 'Executed (already processed at L2)'.
  t_b1   = 'Selection Criteria'.
  t_b2   = 'Display'.
* CIS UAT (L4 obs.3): field names on the selection screen without
* depending on maintained selection texts
  %_s_sptag_%_app_%-text = 'Period From'.
  %_s_vkbur_%_app_%-text = 'Sales Office'.
  %_s_kunnr_%_app_%-text = 'Customer'.
  %_s_kvgr2_%_app_%-text = 'Customer Group'.

*--------------------------------------------------------------------*
* Strategic Monthly Discount option inactive (see GC_SMD_ACTIVE)
AT SELECTION-SCREEN OUTPUT.
  IF gc_cisl_active IS INITIAL.
    LOOP AT SCREEN.
      IF screen-name = 'P_CISL' OR screen-name = 'C_CISL'.
        screen-active    = '0'.
        screen-invisible = '1'.
        MODIFY SCREEN.
      ENDIF.
    ENDLOOP.
  ENDIF.
  IF gc_smd_active IS INITIAL.
    LOOP AT SCREEN.
      IF screen-name = 'P_SMD' OR screen-name = 'C_SMD'.   " button + its text
        screen-active    = '0'.
        screen-invisible = '1'.
        MODIFY SCREEN.
      ENDIF.
    ENDLOOP.
  ENDIF.

AT SELECTION-SCREEN.
  IF p_smd = 'X' AND gc_smd_active IS INITIAL.
    MESSAGE 'Strategic Monthly Discount (May''26 / June''26) is not active' TYPE 'E'.
  ENDIF.
  IF p_cisl = 'X' AND gc_cisl_active IS INITIAL.
    MESSAGE 'Additional CIS Linked Discount is not active' TYPE 'E'.
  ENDIF.

*--------------------------------------------------------------------*
START-OF-SELECTION.
  PERFORM build_stype_range.
  PERFORM get_auth_offices.
  IF gr_office IS INITIAL.
    MESSAGE 'You are not maintained as a Level-2 approver (YCIS_WF_APPR)' TYPE 'I'.
    RETURN.
  ENDIF.
  PERFORM get_pending.
  IF gt_appr IS INITIAL.
    IF p_exec = 'X'.
      MESSAGE 'No records already processed at L2 for the selection' TYPE 'I'.
    ELSE.
      MESSAGE 'No records pending your (L2) approval' TYPE 'I'.
    ENDIF.
    RETURN.
  ENDIF.
  PERFORM build_out.
  PERFORM build_fieldcat.
  PERFORM display_alv.

*&---------------------------------------------------------------------*
*&      Form  get_auth_offices   (sales offices this user handles at L2)
*&---------------------------------------------------------------------*
FORM get_auth_offices.
  DATA: lt_wf TYPE STANDARD TABLE OF ycis_wf_appr,
        ls_wf TYPE ycis_wf_appr.
  REFRESH gr_office.
  SELECT * FROM ycis_wf_appr INTO TABLE lt_wf
    WHERE wf_level  = gc_level
      AND userid = sy-uname.
  LOOP AT lt_wf INTO ls_wf.
    gs_office-sign = 'I'. gs_office-option = 'EQ'.
    gs_office-low  = ls_wf-sales_office.
    APPEND gs_office TO gr_office.
  ENDLOOP.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  get_pending   (rows pending L2 for this user's offices)
*&---------------------------------------------------------------------*
FORM get_pending.
  IF p_exec = 'X'.
    SELECT * FROM ycis_apprvl INTO TABLE gt_appr
      WHERE ( l2_user <> space OR rej_level = gc_level )   " processed at L2
        AND scheme_type IN gr_stype               " Monthly / Yearly (excl. rebate 'U')
        AND sales_off   IN gr_office
        AND sales_off   IN s_vkbur
        AND period_from IN s_sptag
        AND kunnr       IN s_kunnr
        AND kvgr2       IN s_kvgr2.
  ELSE.
    SELECT * FROM ycis_apprvl INTO TABLE gt_appr
      WHERE wf_status    = '20'
        AND scheme_type IN gr_stype               " Monthly / Yearly (excl. rebate 'U')
        AND sales_off   IN gr_office
        AND sales_off   IN s_vkbur
        AND period_from IN s_sptag
        AND kunnr       IN s_kunnr
        AND kvgr2       IN s_kvgr2.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  build_stype_range   (Monthly / Yearly scheme selection)
*&---------------------------------------------------------------------*
*   Monthly -> 'M'; Yearly -> Annual 'A' + Annual Consistency 'C'. Mirrors
*   the L1 program's Monthly / Annual choice and keeps the rebate queue
*   ('U') out. GAIL 30.07.2026.
*&---------------------------------------------------------------------*
FORM build_stype_range.
  REFRESH gr_stype.
  gs_stype-sign = 'I'. gs_stype-option = 'EQ'.
  IF p_year = 'X'.
    gs_stype-low = 'A'. APPEND gs_stype TO gr_stype.
    gs_stype-low = 'C'. APPEND gs_stype TO gr_stype.
  ELSEIF p_smd = 'X'.
    gs_stype-low = 'T'. APPEND gs_stype TO gr_stype.   " Strategic Monthly Discount
  ELSEIF p_cisl = 'X'.
    gs_stype-low = 'N'. APPEND gs_stype TO gr_stype.   " Additional CIS Linked Discount
  ELSE.
    gs_stype-low = 'M'. APPEND gs_stype TO gr_stype.   " monthly CIS only
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  build_out
*&---------------------------------------------------------------------*
FORM build_out.
  REFRESH gt_out.
  PERFORM read_qais_master.
  LOOP AT gt_appr INTO gs_appr.
    CLEAR gs_out.
    MOVE-CORRESPONDING gs_appr TO gs_out.
    PERFORM scheme_text USING gs_appr-scheme_type CHANGING gs_out-stype_txt.
    PERFORM fill_extra USING gs_appr CHANGING gs_out.
    APPEND gs_out TO gt_out.
  ENDLOOP.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  scheme_text   (readable CIS scheme type - GAIL 17.07.2026)
*&---------------------------------------------------------------------*
FORM scheme_text USING p_code TYPE any CHANGING p_txt TYPE char20.
  CASE p_code.
    WHEN 'M'. p_txt = 'Monthly'.
    WHEN 'Q'. p_txt = 'Quarterly'.
    WHEN 'A'. p_txt = 'Annual'.
    WHEN 'C'. p_txt = 'Annual Consistency'.
    WHEN 'T'. p_txt = 'Strategic Monthly'.
    WHEN 'N'. p_txt = 'CIS Linked (Addl.)'.
    WHEN OTHERS. p_txt = p_code.
  ENDCASE.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  build_fieldcat
*&---------------------------------------------------------------------*
FORM build_fieldcat.
  DATA: lv_pos TYPE i.
  DEFINE add_fc.
    CLEAR gs_fcat.
    ADD 1 TO lv_pos.
    gs_fcat-col_pos   = lv_pos.
    gs_fcat-fieldname = &1.
    gs_fcat-seltext_l = &2.
    gs_fcat-seltext_m = &2.
    gs_fcat-seltext_s = &2.
    gs_fcat-checkbox  = &3.
    gs_fcat-edit      = &3.
    APPEND gs_fcat TO gt_fcat.
  END-OF-DEFINITION.

  add_fc 'SEL'         'Select'        'X'.
  add_fc 'QAIS_NO'     'CIS No.'       ''.
  add_fc 'STYPE_TXT'   'Scheme Type'   ''.
  add_fc 'KUNNR'       'Customer'      ''.
  add_fc 'CUST_NAME'   'Customer Name' ''.
  add_fc 'KVGR2'       'Cust Group'    ''.
  add_fc 'SALES_OFF'   'Sales Office'  ''.
*  P/R/S Indicator column removed (GAIL UAT 29.10.2026)
* GAIL QAR 13.11.2026: Seasonal / Waiver columns not for the Strategic
* Monthly Discount; it shows the CIS entry date instead (as L1)
  IF p_smd IS INITIAL.
*   GAIL 03.12.2026: not for the Additional CIS Linked Discount
    IF p_cisl IS INITIAL.
      add_fc 'SC_IND'      'Seasonal Indicator' ''.
      add_fc 'WAIVER_1'    'Waiver Month 1'     ''.
      add_fc 'WAIVER_2'    'Waiver Month 2'     ''.
    ENDIF.
    add_fc 'WV_STAT'     'Waiver Status'   ''.
  ELSE.
    add_fc 'CIS_DATE'    'CIS Entry Date'  ''.
  ENDIF.
  IF p_cisl = 'X'.                      " GAIL 03.12.2026: only 'MCQ'
    add_fc 'MCQ_QTY'     'MCQ'           ''.
  ELSE.
    add_fc 'MCQ_QTY'     'MCQ Qty'       ''.
  ENDIF.
  add_fc 'LFT_QTY'     'Group Lifted Qty'      ''.
  add_fc 'IND_LFT_QTY' 'Individual Lifted Qty' ''.
  add_fc 'MCQ_PERC'    'MCQ %'         ''.
  IF p_cisl = 'X'.
    add_fc 'ELIG_QTY'    'A/B/OG Qty (Discount)' ''.
  ELSE.
    add_fc 'ELIG_QTY'    'Eligible Qty'  ''.
  ENDIF.
  IF p_smd = 'X'.
*   Strategic Monthly Discount - Raffia / Other bifurcation (as L1)
    add_fc 'RAF_QTY'     'Raffia Grades Qty'     ''.
    add_fc 'RAF_RATE'    'Raffia Rate (Rs./MT)'  ''.
    add_fc 'OTH_QTY'     'Other Grades Qty'      ''.
    add_fc 'OTH_RATE'    'Other Rate (Rs./MT)'   ''.
    add_fc 'REBATE_VAL'  'Total Amount (Rs.)'    ''.
  ELSEIF p_cisl = 'X'.
*   Additional CIS Linked Discount: slab rate (PE09) and total
    add_fc 'CL_RATE'     'Slab Rate (Rs./MT)'    ''.
    add_fc 'REBATE_VAL'  'Total Amount (Rs.)'    ''.
  ELSE.
    add_fc 'REBATE_VAL'  'Rebate Value'    ''.
  ENDIF.
  add_fc 'PURCH_NO'    'Reference No'  ''.
  add_fc 'L1_USER'     'L1 Approved By' ''.
  add_fc 'L1_DATE'     'L1 Approved On' ''.
  add_fc 'L1_TIME'     'L1 Approved At' ''.
  add_fc 'REMARKS'     'Remarks'       ''.
  IF p_exec = 'X'.
*   display only: no selection column, processing details instead
    DELETE gt_fcat WHERE fieldname = 'SEL'.
    add_fc 'WF_TXT'      'Workflow Status'  ''.
    add_fc 'L2_USER'     'L2 Approved By'  ''.
    add_fc 'L2_DATE'     'L2 Approved On'  ''.
    add_fc 'REM_L2'      'L2 Remark'     ''.
    add_fc 'REJ_BY'      'Rejected By'      ''.
    add_fc 'REJ_DATE'    'Rejected On'      ''.
    add_fc 'REJ_REMARKS' 'Reject Remark'    ''.
  ENDIF.
  PERFORM num_format.
ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  num_format   (quantity / % / amount columns)
*&---------------------------------------------------------------------*
*   GAIL UAT 12.11.2026: MCQ Qty, Group / Individual Lifted Qty, MCQ % and
*   Rebate Value were shown in a wrong number format. In YCIS_APPRVL these
*   are quantity / amount fields that need a unit / currency field, which
*   the list does not carry, so the grid formatted them wrongly. The list
*   now holds them as plain numbers and the format is fixed here:
*   quantities in MT with 3 decimals, MCQ % and Rebate Value (Rs.) with 2
*   decimals, right-aligned; Rebate Value is totalled.
*&---------------------------------------------------------------------*
FORM num_format.
  DATA ls_fc TYPE slis_fieldcat_alv.
  LOOP AT gt_fcat INTO ls_fc.
    CASE ls_fc-fieldname.
      WHEN 'MCQ_QTY' OR 'LFT_QTY' OR 'IND_LFT_QTY' OR 'ELIG_QTY'
        OR 'RAF_QTY' OR 'OTH_QTY'.
        ls_fc-inttype      = 'P'.
        ls_fc-datatype     = 'DEC'.
        ls_fc-decimals_out = '3'.
        ls_fc-outputlen    = 15.
        ls_fc-just         = 'R'.
      WHEN 'MCQ_PERC' OR 'RAF_RATE' OR 'OTH_RATE' OR 'CL_RATE'.
        ls_fc-inttype      = 'P'.
        ls_fc-datatype     = 'DEC'.
        ls_fc-decimals_out = '2'.
        ls_fc-outputlen    = 9.
        ls_fc-just         = 'R'.
      WHEN 'REBATE_VAL'.
        ls_fc-inttype      = 'P'.
        ls_fc-datatype     = 'DEC'.
        ls_fc-decimals_out = '2'.
        ls_fc-outputlen    = 18.
        ls_fc-just         = 'R'.
        ls_fc-do_sum       = 'X'.
      WHEN OTHERS.
        CONTINUE.
    ENDCASE.
    MODIFY gt_fcat FROM ls_fc.
  ENDLOOP.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  display_alv
*&---------------------------------------------------------------------*
FORM display_alv.
  gs_layout-zebra          = 'X'.
* GAIL UAT 04.11.2026: only the 'Select' tick-box column is used - the extra
* ALV row-selection box (box_fieldname) showed a second selection box.
  CALL FUNCTION 'REUSE_ALV_GRID_DISPLAY'
    EXPORTING
      i_callback_program       = sy-repid
      i_callback_pf_status_set = 'SET_STATUS'
      i_callback_user_command  = 'USER_COMMAND'
      i_callback_top_of_page   = 'TOP_OF_PAGE'
      is_layout                = gs_layout
      it_fieldcat              = gt_fcat
    TABLES
      t_outtab                 = gt_out
    EXCEPTIONS
      program_error            = 1
      OTHERS                   = 2.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  show_stmt_popup   (confirmation statement pop-up after approve)
*&---------------------------------------------------------------------*
FORM show_stmt_popup CHANGING p_ans TYPE c.
  CLEAR p_ans.
  CALL FUNCTION 'POPUP_TO_CONFIRM'
    EXPORTING
      titlebar              = 'CIS 2026-27 - Verification & Confirmation'
      text_question         =
        'Customer-wise, grade-wise sales quantities, along with eligible PSD ' &&
        'rates and amounts, have been verified and confirmed after considering ' &&
        'customer waivers, shortfall waivers, sales return quantities, and ' &&
        'Group/MLE details.' &&
        ' Approve the selected record(s) and forward to L3?'
      text_button_1         = 'Yes'
      icon_button_1         = 'ICON_OKAY'
      text_button_2         = 'No'
      icon_button_2         = 'ICON_CANCEL'
      default_button        = '2'
      display_cancel_button = ' '
    IMPORTING
      answer                = p_ans           " '1' = Yes, '2' = No
    EXCEPTIONS
      text_not_found        = 1
      OTHERS                = 2.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  top_of_page   (confirmation statement header - L2)
*&---------------------------------------------------------------------*
FORM top_of_page.                                           "#EC CALLED
  DATA: lt_hdr TYPE slis_t_listheader,
        ls_hdr TYPE slis_listheader.
  CLEAR ls_hdr. ls_hdr-typ = 'H'.
  ls_hdr-info = 'CIS 2026-27 - Level-2 Approval. On approval you confirm:'.
  APPEND ls_hdr TO lt_hdr.
  CLEAR ls_hdr. ls_hdr-typ = 'S'.
  ls_hdr-info = 'Customer-wise, grade-wise sales quantities, along with'.
  APPEND ls_hdr TO lt_hdr.
  CLEAR ls_hdr. ls_hdr-typ = 'S'.
  ls_hdr-info = 'eligible PSD rates and amounts, have been verified and'.
  APPEND ls_hdr TO lt_hdr.
  CLEAR ls_hdr. ls_hdr-typ = 'S'.
  ls_hdr-info = 'confirmed after considering customer waivers, shortfall'.
  APPEND ls_hdr TO lt_hdr.
  CLEAR ls_hdr. ls_hdr-typ = 'S'.
  ls_hdr-info = 'waivers, sales return quantities, and Group/MLE details.'.
  APPEND ls_hdr TO lt_hdr.
  IF p_exec = 'X'.
    CLEAR ls_hdr. ls_hdr-typ = 'S'.
    ls_hdr-info = 'Display: records already processed at L2 (display only).'.
    APPEND ls_hdr TO lt_hdr.
  ENDIF.
  CALL FUNCTION 'REUSE_ALV_COMMENTARY_WRITE'
    EXPORTING
      it_list_commentary = lt_hdr.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  SET_STATUS  (ALV GUI status callback)
*&---------------------------------------------------------------------*
FORM set_status USING rt_extab TYPE slis_t_extab.            "#EC CALLED
  DATA: lt_ex TYPE slis_t_extab,
        ls_ex TYPE slis_extab.
  lt_ex = rt_extab.
  IF p_exec = 'X'.                     " display only - no actions
    ls_ex-fcode = 'APPR'. APPEND ls_ex TO lt_ex.
    ls_ex-fcode = 'REJ'. APPEND ls_ex TO lt_ex.
    ls_ex-fcode = 'SELALL'. APPEND ls_ex TO lt_ex.
    ls_ex-fcode = 'DESEL'. APPEND ls_ex TO lt_ex.
  ENDIF.
  SET PF-STATUS 'STANDARD' EXCLUDING lt_ex.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  USER_COMMAND
*&---------------------------------------------------------------------*
FORM user_command USING r_ucomm     LIKE sy-ucomm            "#EC CALLED
                        rs_selfield TYPE slis_selfield.
  DATA: lr_grid TYPE REF TO cl_gui_alv_grid.
*   sync the edited checkbox values back into gt_out
  CALL FUNCTION 'GET_GLOBALS_FROM_SLVC_FULLSCR'
    IMPORTING
      e_grid = lr_grid.
  IF lr_grid IS NOT INITIAL.
    CALL METHOD lr_grid->check_changed_data.
  ENDIF.

  IF p_exec = 'X' AND ( r_ucomm = 'APPR' OR r_ucomm = 'REJ' ).
    MESSAGE 'Display only - already processed records' TYPE 'S'.
    RETURN.
  ENDIF.
  CASE r_ucomm.
    WHEN 'APPR'.
      PERFORM process_selected USING 'A'.
      rs_selfield-refresh = 'X'.
    WHEN 'REJ'.
      PERFORM process_selected USING 'R'.
      rs_selfield-refresh = 'X'.
    WHEN 'SELALL'.
      LOOP AT gt_out INTO gs_out.
        gs_out-sel = 'X'. MODIFY gt_out FROM gs_out.
      ENDLOOP.
      rs_selfield-refresh = 'X'.
    WHEN 'DESEL'.
      LOOP AT gt_out INTO gs_out.
        CLEAR gs_out-sel. MODIFY gt_out FROM gs_out.
      ENDLOOP.
      rs_selfield-refresh = 'X'.
  ENDCASE.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  process_selected   (A = approve, R = reject)
*&---------------------------------------------------------------------*
FORM process_selected USING p_action TYPE char1.
  DATA: lv_cnt    TYPE i,
        lv_remark TYPE ycis_apprvl-rej_remarks,
        lt_office TYPE STANDARD TABLE OF vkbur,
        lv_ans    TYPE c,
        lv_off    TYPE vkbur.

  READ TABLE gt_out INTO gs_out WITH KEY sel = 'X'.
  IF sy-subrc <> 0.
    MESSAGE 'Please select at least one line' TYPE 'I'.
    RETURN.
  ENDIF.

* CIS 2026-27: a remark is MANDATORY at every level for BOTH approve and reject
  IF p_action = 'A'.
    PERFORM get_remark USING 'Approval remark (mandatory)' CHANGING lv_remark.
  ELSE.
    PERFORM get_remark USING 'Reject remark (mandatory)'   CHANGING lv_remark.
  ENDIF.
  IF lv_remark IS INITIAL.
    MESSAGE 'Remark is mandatory' TYPE 'I'.
    RETURN.
  ENDIF.

*   Verification & Confirmation must GATE the approval - ask before any DB
*   change. Yes forwards to L3; No cancels and nothing is approved. (GAIL
*   31.07.2026 - earlier the pop-up ran after COMMIT, so No still approved.)
  IF p_action = 'A'.
    PERFORM show_stmt_popup CHANGING lv_ans.
    IF lv_ans <> '1'.
      MESSAGE 'Approval cancelled - nothing sent to L3' TYPE 'S'.
      RETURN.
    ENDIF.
  ENDIF.

  LOOP AT gt_out INTO gs_out WHERE sel = 'X'.
    READ TABLE gt_appr INTO gs_appr
         WITH KEY qais_no     = gs_out-qais_no
                  scheme_type = gs_out-scheme_type
                  kunnr       = gs_out-kunnr
                  kvgr2       = gs_out-kvgr2.
    CHECK sy-subrc = 0.
    IF p_action = 'A'.
      gs_appr-wf_status = '30'.        " pending L3
      gs_appr-l2_user   = sy-uname.
      gs_appr-l2_date   = sy-datum.
      gs_appr-l2_time   = sy-uzeit.
      gs_appr-rem_l2    = lv_remark.        " L2 approval remark (prints on note)
      gs_appr-remarks   = 'L2 approved'.
    ELSE.
      gs_appr-wf_status   = '10'.      " back to L1
      gs_appr-rej_level   = gc_level.
      gs_appr-rej_by      = sy-uname.
      gs_appr-rej_date    = sy-datum.
      gs_appr-rej_time    = sy-uzeit.
      gs_appr-rej_remarks = lv_remark.
      gs_appr-rem_l2      = lv_remark.
      gs_appr-remarks     = 'Rejected by L2'.
    ENDIF.
    MODIFY ycis_apprvl FROM gs_appr.
    COLLECT gs_appr-sales_off INTO lt_office.
    lv_cnt = lv_cnt + 1.
  ENDLOOP.

  IF lv_cnt > 0.
    COMMIT WORK.
    LOOP AT lt_office INTO lv_off.
      IF p_action = 'A'.
        PERFORM send_mail USING '3' '0001' lv_off 'CIS rebates pending execution (L3/CPC)'.
      ELSE.
        PERFORM send_mail USING '1' lv_off lv_off 'CIS rebates rejected by L2 - please review (L1)'.
      ENDIF.
    ENDLOOP.
    MESSAGE |{ lv_cnt } line(s) processed| TYPE 'S'.
*   drop the processed lines from the current list (L2 no longer sees them)
    DELETE gt_out WHERE sel = 'X'.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  get_remark
*&---------------------------------------------------------------------*
FORM get_remark USING p_title TYPE clike
                CHANGING p_remark TYPE ycis_apprvl-rej_remarks.
  DATA: lt_fields TYPE STANDARD TABLE OF sval,
        ls_field  TYPE sval,
        lv_ret    TYPE char1.
  ls_field-tabname   = 'YCIS_APPRVL'.
  ls_field-fieldname = 'REM_L2'.               " 100-char remark field
  ls_field-fieldtext = 'Remark'.
  ls_field-field_obl = 'X'.
  APPEND ls_field TO lt_fields.
  CALL FUNCTION 'POPUP_GET_VALUES'
    EXPORTING
      popup_title     = p_title
    IMPORTING
      returncode      = lv_ret
    TABLES
      fields          = lt_fields
    EXCEPTIONS
      error_in_fields = 1
      OTHERS          = 2.
  IF sy-subrc = 0 AND lv_ret <> 'A'.
    READ TABLE lt_fields INTO ls_field INDEX 1.
    p_remark = ls_field-value.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  send_mail   (notify next/previous level from YCIS_WF_APPR)
*&      p_level  = target level (1/2/3)
*&      p_office = sales office to read recipients for ('0001' for CPC/L3)
*&      p_ctxoff = the office the rebate belongs to (for the mail text)
*&---------------------------------------------------------------------*
FORM send_mail USING p_level  TYPE ycis_wlevel
                     p_office  TYPE vkbur
                     p_ctxoff  TYPE vkbur
                     p_subject TYPE string.
  DATA: lt_wf   TYPE STANDARD TABLE OF ycis_wf_appr,
        ls_wf   TYPE ycis_wf_appr,
        lo_send TYPE REF TO cl_bcs,
        lo_doc  TYPE REF TO cl_document_bcs,
        lo_rec  TYPE REF TO if_recipient_bcs,
        lt_text TYPE bcsy_text,
        ls_text TYPE soli,
        lv_addr TYPE ad_smtpadr,
        lt_addr TYPE STANDARD TABLE OF ad_smtpadr,
        lv_sub  TYPE so_obj_des.

  SELECT * FROM ycis_wf_appr INTO TABLE lt_wf
    WHERE wf_level = p_level AND sales_office = p_office.
* GAIL 23.11.2026 (CPC: no mail to L6 on L5 approval): a central level
* (sales office '0001') is found under whatever sales office its approvers
* are maintained; a blank e-mail ID is taken from the user master (SU01).
  IF p_office = '0001'.
    SELECT * FROM ycis_wf_appr INTO TABLE lt_wf
      WHERE wf_level = p_level.
  ENDIF.
  CHECK lt_wf IS NOT INITIAL.

  TRY.
      lo_send = cl_bcs=>create_persistent( ).
      CLEAR lt_text.
      IF p_level = '3'.
*       L2 -> L3 (CPC) : exact wording requested by GAIL (17.07.2026)
        ls_text-line = |Dear Sir/Madam,|.                           APPEND ls_text TO lt_text.
        ls_text-line = ||.                                           APPEND ls_text TO lt_text.
        ls_text-line = |The rebates under the CIS 2026-27 Scheme have been successfully verified|.
        APPEND ls_text TO lt_text.
        ls_text-line = |and approved by L2.|.                        APPEND ls_text TO lt_text.
        ls_text-line = ||.                                           APPEND ls_text TO lt_text.
        ls_text-line = |Please log in to T-Code YRVG004_E and generate the rebate orders.|.
        APPEND ls_text TO lt_text.
        ls_text-line = ||.                                           APPEND ls_text TO lt_text.
        ls_text-line = |With warm regards,|.                         APPEND ls_text TO lt_text.
        ls_text-line = |GAIL (INDIA) LTD.|.                          APPEND ls_text TO lt_text.
        ls_text-line = ||.                                           APPEND ls_text TO lt_text.
        ls_text-line = |This is a system generated mail. Please do not reply.|.
        APPEND ls_text TO lt_text.
        lv_sub = 'CIS Scheme - Rebates reviewed & submitted by L2'.
      ELSE.
*       L2 reject -> back to L1
        ls_text-line = |Dear Sir/Madam,|.                           APPEND ls_text TO lt_text.
        ls_text-line = ||.                                           APPEND ls_text TO lt_text.
        ls_text-line = |The CIS 2026-27 rebates for Sales Office { p_ctxoff } have been returned by L2|.
        APPEND ls_text TO lt_text.
        ls_text-line = |for your review. Please log in to T-Code YRVG004 (Run CIS Scheme) and re-submit.|.
        APPEND ls_text TO lt_text.
        ls_text-line = ||.                                           APPEND ls_text TO lt_text.
        ls_text-line = |With warm regards,|.                         APPEND ls_text TO lt_text.
        ls_text-line = |GAIL (INDIA) LTD.|.                          APPEND ls_text TO lt_text.
        ls_text-line = ||.                                           APPEND ls_text TO lt_text.
        ls_text-line = |This is a system generated mail. Please do not reply.|.
        APPEND ls_text TO lt_text.
        lv_sub = 'CIS Scheme - Rebates returned by L2 for review'.
      ENDIF.
      lo_doc = cl_document_bcs=>create_document(
                 i_type    = 'RAW'
                 i_text    = lt_text
                 i_subject = lv_sub ).
      lo_send->set_document( lo_doc ).
      PERFORM set_mail_sender USING lo_send.
      LOOP AT lt_wf INTO ls_wf.
        lv_addr = ls_wf-email.
        IF lv_addr IS INITIAL.
          PERFORM user_email USING ls_wf-userid CHANGING lv_addr.
        ENDIF.
        CHECK lv_addr IS NOT INITIAL.
        TRANSLATE lv_addr TO LOWER CASE.
        READ TABLE lt_addr TRANSPORTING NO FIELDS WITH KEY table_line = lv_addr.
        CHECK sy-subrc <> 0.               " each address once
        APPEND lv_addr TO lt_addr.
        lo_rec  = cl_cam_address_bcs=>create_internet_address( lv_addr ).
        lo_send->add_recipient( i_recipient = lo_rec ).
      ENDLOOP.
*     force immediate delivery (do not leave the mail waiting in the
*     SAPconnect / SOST queue) - GAIL 17.07.2026 "mail not going".
      lo_send->set_send_immediately( 'X' ).
      lo_send->send( i_with_error_screen = 'X' ).
      COMMIT WORK.
    CATCH cx_bcs.
*     mail failure must not block the approval; log silently
  ENDTRY.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  read_qais_master
*&---------------------------------------------------------------------*
*   CIS UAT 14.10.2026 pt.1/2: seasonal indicator (P_R_INDICATOR /
*   P_SC_INDICATOR) and monthly waivers (WAIVER_1 / WAIVER_2) of the listed
*   customers, read once from the CIS customer master YRVA_QAIS_DATA.
*&---------------------------------------------------------------------*
FORM read_qais_master.
  REFRESH gt_qais.
  CHECK gt_appr IS NOT INITIAL.
  SELECT * FROM yrva_qais_data INTO TABLE gt_qais
    FOR ALL ENTRIES IN gt_appr
    WHERE kunnr           = gt_appr-kunnr
      AND module_identity = space.
  SORT gt_qais BY kunnr mou_begda DESCENDING.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  fill_extra   (master data + workflow status of one row)
*&---------------------------------------------------------------------*
FORM fill_extra USING    ps_appr TYPE ycis_apprvl
                CHANGING ps_out  TYPE ty_out.
  DATA: ls_qais  TYPE yrva_qais_data,
        ls_first TYPE yrva_qais_data,
        lv_to    TYPE d.
  lv_to = ps_appr-period_to.
  IF lv_to IS INITIAL.
    lv_to = ps_appr-period_from.
  ENDIF.
* scheme record valid for the CIS period - same customer group preferred
  LOOP AT gt_qais INTO ls_qais WHERE kunnr     = ps_appr-kunnr
                                 AND mou_begda LE lv_to
                                 AND mou_endda GE ps_appr-period_from.
    IF ls_first IS INITIAL.
      ls_first = ls_qais.
    ENDIF.
    IF ls_qais-kvgr2 = ps_appr-kvgr2.
      ls_first = ls_qais.
      EXIT.
    ENDIF.
  ENDLOOP.
* not for the Strategic / Additional May-June discount (GAIL 26.10.2026)
  IF ps_appr-scheme_type <> 'T'.
    ps_out-seas_ind = ls_first-p_r_indicator.
    ps_out-sc_ind   = ls_first-p_sc_indicator.
    ps_out-waiver_1 = ls_first-waiver_1.
    ps_out-waiver_2 = ls_first-waiver_2.
  ENDIF.
* GAIL QAR 13.11.2026: Strategic Monthly Discount - same columns as L1:
* CIS entry date (first CIS 2026-27 entry of the customer) and Raffia /
* Other grades qty and rate (Rs. 4000 / 3000 per MT); the total amount is
* the rebate value. The split follows exactly from the stored eligible qty
* and value: value = 4000 x raffia + 3000 x other, qty = raffia + other.
  IF ps_appr-scheme_type = 'T'.
    LOOP AT gt_qais INTO ls_qais WHERE kunnr     = ps_appr-kunnr
                                   AND mou_endda GE '20260601'.
      IF ps_out-cis_date IS INITIAL OR ls_qais-mou_begda < ps_out-cis_date.
        ps_out-cis_date = ls_qais-mou_begda.
      ENDIF.
    ENDLOOP.
    ps_out-raf_rate = 4000.
    ps_out-oth_rate = 3000.
    ps_out-raf_qty  = ( ps_appr-rebate_val - 3000 * ps_appr-elig_qty ) / 1000.
    IF ps_out-raf_qty < 0.
      ps_out-raf_qty = 0.
    ELSEIF ps_out-raf_qty > ps_appr-elig_qty.
      ps_out-raf_qty = ps_appr-elig_qty.
    ENDIF.
    ps_out-oth_qty  = ps_appr-elig_qty - ps_out-raf_qty.
  ENDIF.
* GAIL 02.12.2026: Additional CIS Linked Discount - slab rate (PE09)
  IF ps_appr-scheme_type = 'N' AND ps_appr-elig_qty > 0.
    ps_out-cl_rate = ps_appr-rebate_val / ps_appr-elig_qty.
  ENDIF.
  PERFORM wf_text USING ps_appr CHANGING ps_out-wf_txt.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  wf_text   (current workflow status as text)
*&---------------------------------------------------------------------*
FORM wf_text USING    ps_appr TYPE ycis_apprvl
             CHANGING p_txt   TYPE char40.
  DATA lv_lvl TYPE c LENGTH 1.
  lv_lvl = ps_appr-wf_status(1).
  CASE ps_appr-wf_status.
    WHEN '10'.
      IF ps_appr-status = 'R'.
        p_txt = |Returned to L1 (rejected at L{ ps_appr-rej_level })|.
      ELSE.
        p_txt = 'Pending L1'.
      ENDIF.
    WHEN '20' OR '30' OR '40' OR '50' OR '60'.
      p_txt = |Pending L{ lv_lvl }|.
    WHEN '70'.
      p_txt = 'Completed (Credit Note posted)'.
    WHEN OTHERS.
      p_txt = ps_appr-wf_status.
  ENDCASE.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  user_email   (e-mail ID of a SAP user from SU01)
*&---------------------------------------------------------------------*
*   GAIL 23.11.2026 (CPC: no mail to L6 on L5 approval): used when the
*   e-mail ID of an approver is blank in YCIS_WF_APPR.
*&---------------------------------------------------------------------*
FORM user_email USING    p_user TYPE any
                CHANGING p_addr TYPE ad_smtpadr.
  DATA: lv_adrn TYPE usr21-addrnumber,
        lv_pers TYPE usr21-persnumber.
  CLEAR p_addr.
  CHECK p_user IS NOT INITIAL.
  SELECT SINGLE addrnumber persnumber FROM usr21 INTO (lv_adrn, lv_pers)
    WHERE bname = p_user.
  CHECK sy-subrc = 0.
  SELECT smtp_addr FROM adr6 INTO p_addr UP TO 1 ROWS
    WHERE addrnumber = lv_adrn
      AND persnumber = lv_pers
    ORDER BY flgdefault DESCENDING.
  ENDSELECT.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  set_mail_sender
*&---------------------------------------------------------------------*
*   A user without an e-mail ID in SU01 cannot be the sender of an
*   internet mail (it stops in SOST). Such a user's e-mail ID from
*   YCIS_WF_APPR is used as sender instead.
*&---------------------------------------------------------------------*
FORM set_mail_sender USING po_send TYPE REF TO cl_bcs.
  DATA: lv_addr   TYPE ad_smtpadr,
        lo_sender TYPE REF TO if_sender_bcs.
  PERFORM user_email USING sy-uname CHANGING lv_addr.
  CHECK lv_addr IS INITIAL.            " SU01 e-mail ID exists - default sender
  SELECT email FROM ycis_wf_appr INTO lv_addr UP TO 1 ROWS
    WHERE userid = sy-uname
      AND email <> space.
  ENDSELECT.
  CHECK lv_addr IS NOT INITIAL.
  TRY.
      lo_sender = cl_cam_address_bcs=>create_internet_address( lv_addr ).
      po_send->set_sender( lo_sender ).
    CATCH cx_bcs.
  ENDTRY.
ENDFORM.
