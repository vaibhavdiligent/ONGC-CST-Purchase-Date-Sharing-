*&---------------------------------------------------------------------*
*& Report  YCIS_VET
*&---------------------------------------------------------------------*
*& CIS 2026-27 - 6-level approval workflow : LEVEL 4 (CPC F&A - Financial
*& Vetting).
*&
*&   L3 (CPC Mktg) executes and creates the rebate order -> WF_STATUS '40'
*&   (Pending L4). THIS program lists those Pending-L4 rows for CPC Finance:
*&     VET (Approve) -> WF_STATUS '50' (Pending L5 - CPC Head), e-mail L5.
*&     REJECT        -> WF_STATUS '10' (back to L1 for reinitiation), mail L1.
*&
*&   L4 is central (maintained in YCIS_WF_APPR under sales office '0001',
*&   level 4) and sees the Pending-L4 rows of ALL sales offices.
*&
*& GUI status 'STANDARD' (function codes APPR, REJ, SELALL, DESEL, BACK,
*& EXIT) must exist in this program - create it in SE41 (copy from the L2
*& program YCIS_APPROVE).
*&---------------------------------------------------------------------*
REPORT  ycis_vet.

TYPE-POOLS: slis.

TABLES: ycis_apprvl, ycis_wf_appr.

CONSTANTS: gc_level TYPE ycis_wlevel VALUE '4'.   " this program = Level 4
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
         order_no    TYPE ycis_apprvl-order_no,
         purch_no    TYPE ycis_apprvl-purch_no,
         l1_user     TYPE ycis_apprvl-l1_user,
         l2_user     TYPE ycis_apprvl-l2_user,
         l3_user     TYPE ycis_apprvl-l3_user,
         l3_date     TYPE ycis_apprvl-l3_date,
         remarks     TYPE ycis_apprvl-remarks,
*        CIS UAT 14.10.2026 pt.3: 'Executed' view - processing details
         wf_txt      TYPE char40,
         l4_user     TYPE ycis_apprvl-l4_user,
         l4_date     TYPE ycis_apprvl-l4_date,
         rem_l4      TYPE ycis_apprvl-rem_l4,
         rej_by      TYPE ycis_apprvl-rej_by,
         rej_date    TYPE ycis_apprvl-rej_date,
         rej_remarks TYPE ycis_apprvl-rej_remarks,
       END OF ty_out.
TYPES: ty_r_kunnr TYPE RANGE OF kunnr.

DATA: gt_appr   TYPE STANDARD TABLE OF ycis_apprvl,
      gs_appr   TYPE ycis_apprvl,
      gt_out    TYPE STANDARD TABLE OF ty_out,
      gs_out    TYPE ty_out,
      gt_fcat   TYPE slis_t_fieldcat_alv,
      gs_fcat   TYPE slis_fieldcat_alv,
      gs_layout TYPE slis_layout_alv,
      gv_auth   TYPE flag,
      gr_stype  TYPE RANGE OF ycis_apprvl-scheme_type,
      gs_stype  LIKE LINE OF gr_stype.

*--------------------------------------------------------------------*
DATA: gt_qais TYPE STANDARD TABLE OF yrva_qais_data.   " seasonal ind. / waivers

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE t_b1.
SELECT-OPTIONS: s_sptag FOR ycis_apprvl-period_from,
                s_vkbur FOR ycis_apprvl-sales_off,
                s_kunnr FOR ycis_apprvl-kunnr,
                s_kvgr2 FOR ycis_apprvl-kvgr2.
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
  c_unex = 'Unexecuted (pending at L4)'.
  c_exec = 'Executed (already processed at L4)'.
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
  PERFORM check_auth.
  IF gv_auth IS INITIAL.
    MESSAGE 'You are not maintained as a Level-4 (CPC Finance) approver (YCIS_WF_APPR)' TYPE 'I'.
    RETURN.
  ENDIF.
  PERFORM get_pending.
  IF gt_appr IS INITIAL.
    IF p_exec = 'X'.
      MESSAGE 'No records already processed at L4 for the selection' TYPE 'I'.
    ELSE.
      MESSAGE 'No records pending your (L4) financial vetting' TYPE 'I'.
    ENDIF.
    RETURN.
  ENDIF.
  PERFORM build_out.
  PERFORM build_fieldcat.
  PERFORM display_alv.

*&---------------------------------------------------------------------*
FORM check_auth.
  DATA lv_cnt TYPE i.
  SELECT COUNT(*) INTO lv_cnt FROM ycis_wf_appr
    WHERE wf_level = gc_level AND userid = sy-uname.
  IF lv_cnt > 0.
    gv_auth = 'X'.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
FORM get_pending.
* CIS UAT 23.10.2026: zero-value 'GROUP OK' lines (no rebate order) are not
* vetted / approved / posted any more - lines forwarded before this change
* are closed here (L3 now closes them itself and does not forward them).
  IF p_exec IS INITIAL.
    UPDATE ycis_apprvl SET wf_status = '70'
                           status    = 'A'
                           remarks   = 'Group OK - no rebate order, closed'
      WHERE wf_status = '40'
        AND order_no  = 'GROUP OK'.
    IF sy-dbcnt > 0.
      COMMIT WORK.
    ENDIF.
  ENDIF.
  IF p_exec = 'X'.
    SELECT * FROM ycis_apprvl INTO TABLE gt_appr
      WHERE ( l4_user <> space OR rej_level = gc_level )   " processed at L4
        AND scheme_type IN gr_stype
        AND sales_off   IN s_vkbur
        AND period_from IN s_sptag
        AND kunnr       IN s_kunnr
        AND kvgr2       IN s_kvgr2.
  ELSE.
    SELECT * FROM ycis_apprvl INTO TABLE gt_appr
      WHERE wf_status    = '40'                       " Pending L4
        AND scheme_type IN gr_stype
        AND sales_off   IN s_vkbur
        AND period_from IN s_sptag
        AND kunnr       IN s_kunnr
        AND kvgr2       IN s_kvgr2.
  ENDIF.
ENDFORM.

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

  add_fc 'SEL'         'Select'          'X'.
  add_fc 'QAIS_NO'     'CIS No.'         ''.
  add_fc 'STYPE_TXT'   'Scheme Type'     ''.
  add_fc 'KUNNR'       'Customer'        ''.
  add_fc 'CUST_NAME'   'Customer Name'   ''.
  add_fc 'KVGR2'       'Cust Group'      ''.
  add_fc 'SALES_OFF'   'Sales Office'    ''.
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
    add_fc 'MCQ_QTY'     'Committed Qty'   ''.
  ENDIF.
  add_fc 'LFT_QTY'     'Group Lifted Qty'      ''.
  add_fc 'IND_LFT_QTY' 'Individual Lifted Qty' ''.
  add_fc 'MCQ_PERC'    'MCQ %'           ''.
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
  add_fc 'ORDER_NO'    'Rebate Order'    ''.
  add_fc 'PURCH_NO'    'Reference No'    ''.
  add_fc 'L1_USER'     'L1 Verified By'  ''.
  add_fc 'L2_USER'     'L2 Verified By'  ''.
  add_fc 'L3_USER'     'L3 Executed By'  ''.
  add_fc 'L3_DATE'     'L3 Executed On'  ''.
  add_fc 'REMARKS'     'Remarks'         ''.
* CIS UAT (L4 obs.2): click a lifted qty to see the sales lines behind it
  LOOP AT gt_fcat INTO gs_fcat WHERE fieldname = 'LFT_QTY' OR fieldname = 'IND_LFT_QTY'.
    gs_fcat-hotspot = 'X'.
    MODIFY gt_fcat FROM gs_fcat.
  ENDLOOP.
  IF p_exec = 'X'.
*   display only: no selection column, processing details instead
    DELETE gt_fcat WHERE fieldname = 'SEL'.
    add_fc 'WF_TXT'      'Workflow Status'  ''.
    add_fc 'L4_USER'     'L4 Vetted By'  ''.
    add_fc 'L4_DATE'     'L4 Vetted On'  ''.
    add_fc 'REM_L4'      'L4 Remark'     ''.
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
FORM display_alv.
  gs_layout-zebra         = 'X'.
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
FORM show_stmt_popup CHANGING p_ans TYPE c.
  CLEAR p_ans.
  CALL FUNCTION 'POPUP_TO_CONFIRM'
    EXPORTING
      titlebar              = 'CIS 2026-27 - L4 Financial Vetting'
      text_question         =
        'The rebate orders and eligible PSD amounts have been financially ' &&
        'vetted. Forward the selected record(s) to L5 (CPC Head) for final ' &&
        'approval?'
      text_button_1         = 'Yes'
      icon_button_1         = 'ICON_OKAY'
      text_button_2         = 'No'
      icon_button_2         = 'ICON_CANCEL'
      default_button        = '2'
      display_cancel_button = ' '
    IMPORTING
      answer                = p_ans
    EXCEPTIONS
      text_not_found        = 1
      OTHERS                = 2.
ENDFORM.

*&---------------------------------------------------------------------*
FORM top_of_page.                                           "#EC CALLED
  DATA: lt_hdr TYPE slis_t_listheader,
        ls_hdr TYPE slis_listheader.
  CLEAR ls_hdr. ls_hdr-typ = 'H'.
  ls_hdr-info = 'CIS 2026-27 L-4 Financial Vetting (CPC Finance)'.
  APPEND ls_hdr TO lt_hdr.
  CLEAR ls_hdr. ls_hdr-typ = 'S'.
  ls_hdr-info = 'Rebate orders generated by L3 are presented for financial vetting.'.
  APPEND ls_hdr TO lt_hdr.
  CLEAR ls_hdr. ls_hdr-typ = 'S'.
  ls_hdr-info = 'On vetting, the request is forwarded to L5 (CPC Head) for final approval.'.
  APPEND ls_hdr TO lt_hdr.
  IF p_exec = 'X'.
    CLEAR ls_hdr. ls_hdr-typ = 'S'.
    ls_hdr-info = 'Display: records already processed at L4 (display only).'.
    APPEND ls_hdr TO lt_hdr.
  ENDIF.
  CALL FUNCTION 'REUSE_ALV_COMMENTARY_WRITE'
    EXPORTING
      it_list_commentary = lt_hdr.
ENDFORM.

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
FORM user_command USING r_ucomm     LIKE sy-ucomm            "#EC CALLED
                        rs_selfield TYPE slis_selfield.
  DATA: lr_grid TYPE REF TO cl_gui_alv_grid.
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
    WHEN '&IC1'.                     " hotspot / double-click
      IF rs_selfield-fieldname = 'LFT_QTY' OR rs_selfield-fieldname = 'IND_LFT_QTY'.
        PERFORM show_lift_breakup USING rs_selfield-tabindex rs_selfield-fieldname.
      ENDIF.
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
*&      Form  process_selected   (A = vet/approve, R = reject)
*&---------------------------------------------------------------------*
FORM process_selected USING p_action TYPE char1.
  DATA: lv_appr   TYPE i,
        lv_rej    TYPE i,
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

  IF p_action = 'A'.
    PERFORM show_stmt_popup CHANGING lv_ans.
    IF lv_ans <> '1'.
      MESSAGE 'Vetting cancelled - nothing sent to L5' TYPE 'S'.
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
      gs_appr-wf_status = '50'.            " Pending L5 (CPC Head - Final Approval)
      gs_appr-status    = 'P'.
      gs_appr-l4_user   = sy-uname.
      gs_appr-l4_date   = sy-datum.
      gs_appr-l4_time   = sy-uzeit.
      gs_appr-rem_l4    = lv_remark.                 " L4 approval remark (prints on note)
      gs_appr-remarks   = 'L4 financially vetted'.
      lv_appr = lv_appr + 1.
    ELSE.
      gs_appr-wf_status   = '10'.          " back to L1 (reinitiation)
      gs_appr-status      = 'R'.
      gs_appr-rej_level   = gc_level.
      gs_appr-rej_by      = sy-uname.
      gs_appr-rej_date    = sy-datum.
      gs_appr-rej_time    = sy-uzeit.
      gs_appr-rej_remarks = lv_remark.
      gs_appr-rem_l4      = lv_remark.
      gs_appr-remarks     = 'Returned by L4'.
      COLLECT gs_appr-sales_off INTO lt_office.
      lv_rej = lv_rej + 1.
    ENDIF.
    MODIFY ycis_apprvl FROM gs_appr.
  ENDLOOP.

  IF lv_appr > 0 OR lv_rej > 0.
    COMMIT WORK.
  ENDIF.
*   forwarded to L5 (CPC Head) - central (office '0001', level 5): one mail
  IF lv_appr > 0.
    PERFORM send_mail USING '5' '0001' '0001'.
  ENDIF.
*   rejected -> back to L1 for reinitiation: notify each affected office
  IF lv_rej > 0.
    LOOP AT lt_office INTO lv_off.
      PERFORM send_mail USING '1' lv_off lv_off.
    ENDLOOP.
  ENDIF.
  DELETE gt_out WHERE sel = 'X'.
  MESSAGE |{ lv_appr } vetted & forwarded to L5, { lv_rej } returned to L1| TYPE 'S'.
ENDFORM.

*&---------------------------------------------------------------------*
FORM get_remark USING p_title TYPE clike
                CHANGING p_remark TYPE ycis_apprvl-rej_remarks.
  DATA: lt_fields TYPE STANDARD TABLE OF sval,
        ls_field  TYPE sval,
        lv_ret    TYPE char1.
  ls_field-tabname   = 'YCIS_APPRVL'.
  ls_field-fieldname = 'REM_L4'.               " 100-char remark field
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
*&      Form  send_mail   (p_level = target level; '5' forward, '1' reject)
*&---------------------------------------------------------------------*
FORM send_mail USING p_level  TYPE ycis_wlevel
                     p_office  TYPE vkbur
                     p_ctxoff  TYPE vkbur.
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
      ls_text-line = |Dear Sir/Madam,|.                            APPEND ls_text TO lt_text.
      ls_text-line = ||.                                            APPEND ls_text TO lt_text.
      IF p_level = '5'.
        ls_text-line = |Financial vetting of the CIS 2026-27 rebate orders has been completed by L4 (CPC Finance).|.
        APPEND ls_text TO lt_text.
        ls_text-line = |Please log in and Review & Approve (Final Approval - L5).|.
        APPEND ls_text TO lt_text.
        lv_sub = 'CIS Discount Financially Vetted - Action Required at L5'.
      ELSE.
        ls_text-line = |The CIS 2026-27 rebates for Sales Office { p_ctxoff } have been returned by L4 (CPC Finance).|.
        APPEND ls_text TO lt_text.
        ls_text-line = |Please log in to T-Code YRVG004 (Run CIS Scheme) and reinitiate the process.|.
        APPEND ls_text TO lt_text.
        lv_sub = 'CIS Discount Request Returned by L4 - Reinitiation Required at L1'.
      ENDIF.
      ls_text-line = ||.                                            APPEND ls_text TO lt_text.
      ls_text-line = |With warm regards,|.                          APPEND ls_text TO lt_text.
      ls_text-line = |GAIL (INDIA) LTD.|.                           APPEND ls_text TO lt_text.
      ls_text-line = ||.                                            APPEND ls_text TO lt_text.
      ls_text-line = |This is a system generated mail. Please do not reply.|.
      APPEND ls_text TO lt_text.
      lo_doc = cl_document_bcs=>create_document(
                 i_type = 'RAW' i_text = lt_text i_subject = lv_sub ).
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
      lo_send->set_send_immediately( 'X' ).
      lo_send->send( i_with_error_screen = 'X' ).
      COMMIT WORK.
    CATCH cx_bcs.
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
*&      Form  show_lift_breakup   (CIS UAT 14.10.2026 - L4 obs.2)
*&---------------------------------------------------------------------*
*   Sales breakup behind the lifted quantity of one row, from the sales
*   statistics S922 that L1 (YRVG004_QAIS_EXECUTE_N1) sums:
*     IND_LFT_QTY -> the customer's own sales (same customer group KVGR2)
*     LFT_QTY     -> sales of every customer of the BP Group / MLE (BUT050
*                    relationships ZGP*) that is in the CIS master.
*   Shown in a popup with totals; channel 60 / non-discount grades are part
*   of the lifted qty but deducted from the eligible qty at L1.
*&---------------------------------------------------------------------*
FORM show_lift_breakup USING p_index TYPE i
                             p_field TYPE c.
  TYPES: BEGIN OF ty_brk,
           pkunag  TYPE s922-pkunag,
           name1   TYPE kna1-name1,
           sptag   TYPE s922-sptag,
           kondm   TYPE s922-kondm,
           vtweg   TYPE s922-vtweg,
           kvgr2   TYPE s922-kvgr2,
           ummenge TYPE s922-ummenge,
*          GAIL UAT 12.11.2026: displayed qty as a plain number (MT, 3 dec.)
*          - S922-UMMENGE needs its unit field, which the popup does not show
           qty     TYPE p LENGTH 13 DECIMALS 3,
         END OF ty_brk.
  DATA: lt_brk   TYPE STANDARD TABLE OF ty_brk,
        ls_brk   TYPE ty_brk,
        lt_kna1  TYPE STANDARD TABLE OF kna1,
        ls_kna1  TYPE kna1,
        lr_kunnr TYPE ty_r_kunnr,
        ls_kunnr LIKE LINE OF lr_kunnr,
        lv_from  TYPE d,
        lv_to    TYPE d,
        lv_title TYPE lvc_title,
        lt_fc    TYPE slis_t_fieldcat_alv,
        ls_fc    TYPE slis_fieldcat_alv,
        lt_sort  TYPE slis_t_sortinfo_alv,
        ls_sort  TYPE slis_sortinfo_alv,
        ls_lay   TYPE slis_layout_alv.

  READ TABLE gt_out INTO gs_out INDEX p_index.
  CHECK sy-subrc = 0.
  READ TABLE gt_appr INTO gs_appr
       WITH KEY qais_no     = gs_out-qais_no
                scheme_type = gs_out-scheme_type
                kunnr       = gs_out-kunnr
                kvgr2       = gs_out-kvgr2.
  CHECK sy-subrc = 0.
  lv_from = gs_appr-period_from.
  lv_to   = gs_appr-period_to.
  IF lv_to IS INITIAL.
    lv_to = lv_from.
  ENDIF.

  IF p_field = 'LFT_QTY'.
    PERFORM get_group_members USING gs_appr-kunnr lv_from lv_to
                              CHANGING lr_kunnr.
    SELECT pkunag sptag kondm vtweg kvgr2 ummenge FROM s922
      INTO CORRESPONDING FIELDS OF TABLE lt_brk
      WHERE pkunag IN lr_kunnr
        AND sptag  BETWEEN lv_from AND lv_to.
    lv_title = |Group lifted qty - sales breakup { gs_appr-kunnr ALPHA = OUT } { lv_from DATE = USER } - { lv_to DATE = USER }|.
  ELSE.
    ls_kunnr-sign = 'I'. ls_kunnr-option = 'EQ'. ls_kunnr-low = gs_appr-kunnr.
    APPEND ls_kunnr TO lr_kunnr.
    SELECT pkunag sptag kondm vtweg kvgr2 ummenge FROM s922
      INTO CORRESPONDING FIELDS OF TABLE lt_brk
      WHERE pkunag = gs_appr-kunnr
        AND sptag  BETWEEN lv_from AND lv_to.
*   L1 counts the customer's sales of its own customer group only
    IF gs_appr-kvgr2 IS NOT INITIAL.
      DELETE lt_brk WHERE kvgr2 <> gs_appr-kvgr2.
    ENDIF.
    lv_title = |Individual lifted qty - sales breakup { gs_appr-kunnr ALPHA = OUT } { lv_from DATE = USER } - { lv_to DATE = USER }|.
  ENDIF.

  IF lt_brk IS INITIAL.
    MESSAGE 'No sales found in S922 for this customer and period' TYPE 'I'.
    RETURN.
  ENDIF.

  SELECT kunnr name1 FROM kna1 INTO CORRESPONDING FIELDS OF TABLE lt_kna1
    WHERE kunnr IN lr_kunnr.
  LOOP AT lt_brk INTO ls_brk.
    READ TABLE lt_kna1 INTO ls_kna1 WITH KEY kunnr = ls_brk-pkunag.
    IF sy-subrc = 0.
      ls_brk-name1 = ls_kna1-name1.
    ENDIF.
    ls_brk-qty = ls_brk-ummenge.
    MODIFY lt_brk FROM ls_brk.
  ENDLOOP.

  DEFINE brk_fc.
    CLEAR ls_fc.
    ls_fc-fieldname = &1.
    ls_fc-seltext_l = &2.
    ls_fc-seltext_m = &2.
    ls_fc-seltext_s = &2.
    ls_fc-do_sum    = &3.
    APPEND ls_fc TO lt_fc.
  END-OF-DEFINITION.
  brk_fc 'PKUNAG'  'Customer'          ''.
  brk_fc 'NAME1'   'Customer Name'     ''.
  brk_fc 'SPTAG'   'Sales Date'        ''.
  brk_fc 'KONDM'   'Grade (Mat. Grp)'  ''.
  brk_fc 'VTWEG'   'Dist. Channel'     ''.
  brk_fc 'KVGR2'   'Customer Group'    ''.
  brk_fc 'QTY'     'Sales Qty (MT)'    'X'.
  ls_fc-inttype      = 'P'.
  ls_fc-datatype     = 'DEC'.
  ls_fc-decimals_out = '3'.
  ls_fc-outputlen    = 15.
  ls_fc-just         = 'R'.
  MODIFY lt_fc FROM ls_fc INDEX lines( lt_fc ).

  ls_sort-fieldname = 'PKUNAG'. ls_sort-up = 'X'. ls_sort-subtot = 'X'.
  APPEND ls_sort TO lt_sort.
  CLEAR ls_sort.
  ls_sort-fieldname = 'SPTAG'.  ls_sort-up = 'X'.
  APPEND ls_sort TO lt_sort.
  ls_lay-zebra             = 'X'.
  ls_lay-colwidth_optimize = 'X'.
  ls_lay-window_titlebar   = lv_title.

  CALL FUNCTION 'REUSE_ALV_GRID_DISPLAY'
    EXPORTING
      i_callback_program    = sy-repid
      is_layout             = ls_lay
      it_fieldcat           = lt_fc
      it_sort               = lt_sort
      i_screen_start_column = 5
      i_screen_start_line   = 3
      i_screen_end_column   = 120
      i_screen_end_line     = 25
    TABLES
      t_outtab              = lt_brk
    EXCEPTIONS
      program_error         = 1
      OTHERS                = 2.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  get_group_members
*&---------------------------------------------------------------------*
*   Customers of the BP Group / MLE of p_kunnr - same rule as L1: BPs
*   linked through BUT050 relationships whose type contains 'ZGP' (both
*   directions, transitive), mapped back to customers (CVI_CUST_LINK /
*   BUT000) and limited to customers in the CIS master (YRVA_QAIS_DATA,
*   customer group filled) valid in the period. A customer without such a
*   relationship is its own group.
*&---------------------------------------------------------------------*
FORM get_group_members USING    p_kunnr TYPE kunnr
                                p_from  TYPE d
                                p_to    TYPE d
                       CHANGING pr_kunnr TYPE ty_r_kunnr.
  TYPES: BEGIN OF ty_bp,
           partner TYPE bu_partner,
         END OF ty_bp.
  DATA: lt_bp     TYPE STANDARD TABLE OF ty_bp,
        lt_new    TYPE STANDARD TABLE OF ty_bp,
        ls_bp     TYPE ty_bp,
        lt_rel    TYPE STANDARD TABLE OF but050,
        lt_rel2   TYPE STANDARD TABLE OF but050,
        ls_rel    TYPE but050,
        lt_link   TYPE STANDARD TABLE OF cvi_cust_link,
        ls_link   TYPE cvi_cust_link,
        lt_but00  TYPE STANDARD TABLE OF but000,
        ls_but00  TYPE but000,
        lt_qais   TYPE STANDARD TABLE OF yrva_qais_data,
        ls_qais   TYPE yrva_qais_data,
        lr_cust   TYPE ty_r_kunnr,
        ls_cust   LIKE LINE OF lr_cust,
        lv_pass   TYPE i.

  REFRESH pr_kunnr.
  ls_cust-sign = 'I'. ls_cust-option = 'EQ'. ls_cust-low = p_kunnr.
  APPEND ls_cust TO lr_cust.

* customer -> BP
  SELECT SINGLE * FROM cvi_cust_link INTO ls_link WHERE customer = p_kunnr.
  IF sy-subrc = 0.
    SELECT SINGLE * FROM but000 INTO ls_but00
      WHERE partner_guid = ls_link-partner_guid.
    IF sy-subrc = 0.
      ls_bp-partner = ls_but00-partner.
      APPEND ls_bp TO lt_bp.
      lt_new = lt_bp.
    ENDIF.
  ENDIF.

* transitive closure over ZGP* relationships (star: flagship <-> members)
  WHILE lt_new IS NOT INITIAL AND lv_pass < 5.
    lv_pass = lv_pass + 1.
    REFRESH: lt_rel, lt_rel2.
    SELECT * FROM but050 INTO TABLE lt_rel
      FOR ALL ENTRIES IN lt_new WHERE partner1 = lt_new-partner.
    SELECT * FROM but050 INTO TABLE lt_rel2
      FOR ALL ENTRIES IN lt_new WHERE partner2 = lt_new-partner.
    APPEND LINES OF lt_rel2 TO lt_rel.
    REFRESH lt_new.
    LOOP AT lt_rel INTO ls_rel WHERE reltyp CS 'ZGP'.
      READ TABLE lt_bp WITH KEY partner = ls_rel-partner1 TRANSPORTING NO FIELDS.
      IF sy-subrc <> 0.
        ls_bp-partner = ls_rel-partner1.
        APPEND ls_bp TO lt_bp. APPEND ls_bp TO lt_new.
      ENDIF.
      READ TABLE lt_bp WITH KEY partner = ls_rel-partner2 TRANSPORTING NO FIELDS.
      IF sy-subrc <> 0.
        ls_bp-partner = ls_rel-partner2.
        APPEND ls_bp TO lt_bp. APPEND ls_bp TO lt_new.
      ENDIF.
    ENDLOOP.
  ENDWHILE.

* BP -> customer
  IF lines( lt_bp ) > 1.
    SELECT * FROM but000 INTO TABLE lt_but00
      FOR ALL ENTRIES IN lt_bp WHERE partner = lt_bp-partner.
    IF lt_but00 IS NOT INITIAL.
      SELECT * FROM cvi_cust_link INTO TABLE lt_link
        FOR ALL ENTRIES IN lt_but00 WHERE partner_guid = lt_but00-partner_guid.
    ENDIF.
    LOOP AT lt_link INTO ls_link.
      ls_cust-low = ls_link-customer.
      COLLECT ls_cust INTO lr_cust.
    ENDLOOP.
  ENDIF.

* only customers in the CIS master for the period (as clubbed at L1)
  SELECT * FROM yrva_qais_data INTO TABLE lt_qais
    WHERE kunnr           IN lr_cust
      AND kvgr2           <> space
      AND mou_begda       LE p_to
      AND mou_endda       GE p_from
      AND module_identity = space.
  LOOP AT lt_qais INTO ls_qais.
    ls_cust-low = ls_qais-kunnr.
    COLLECT ls_cust INTO pr_kunnr.
  ENDLOOP.
* the selected customer itself is always part of its group
  ls_cust-low = p_kunnr.
  COLLECT ls_cust INTO pr_kunnr.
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
