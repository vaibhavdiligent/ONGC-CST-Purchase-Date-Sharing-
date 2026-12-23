*----------------------------------------------------------------------*
* Program Name     : /CCBJI/RUFIGLR_SUPPFEE_REP                     *
* Program Title    : Accounts PL support fee calculation - reports     *
* Program Type     : Executable program                                *
* Description      : Support fee calculation on the universal journal  *
*                    (ACDOCA) in S/4HANA. Replaces BW program          *
*                    ZBW_RUFIGLR_REPORTING_SUPP (reporting part).       *
*                    Modes: Summary, Detail, Monthly, JC audit.        *
*                    Calculation runs in HANA (/CCBJI/CL_SUPFEE_DATA). *
* Run Frequency    : Month end activity                                *
* Transaction      : /CCBJI/SUPPFEE_REP                              *
* RICEF ID         : GAP-1000002273                                    *
* Design           : TSD_CCBJI_SupportFee_S4HANA.md v1.6               *
*----------------------------------------------------------------------*
*         =========== MODIFICATION LOG ===========                     *
*----------------------------------------------------------------------*
* Date       Author                 Description                        *
* 2026-12-21 Diligent Consulting    Initial version (Lift: reporting)  *
* 2026-12-21 Diligent Consulting    Single program, no includes        *
* 2026-12-23 Diligent Consulting    Memory: shared texts (STRING) in   *
*                                   the result list; columns up to 100 *
* 2026-12-23 Diligent Consulting    Maximum records removed: Detail    *
*                                   always shows all rows              *
* 2026-12-22 Diligent Consulting    Q4R test: message for empty run    *
*                                   log, headings of hidden columns,   *
*                                   Japanese texts, channel texts in   *
*                                   logon language                     *
*----------------------------------------------------------------------*
REPORT /ccbji/rufiglr_suppfee_rep MESSAGE-ID /ccbji/mc_supfee.

*----------------------------------------------------------------------*
* Types, global data and constants                                     *
*----------------------------------------------------------------------*
* Reference fields for the select-options
DATA: gv_blart   TYPE blart,
      gv_racct   TYPE racct,
      gv_kostl   TYPE kostl,
      gv_channel TYPE /ccej/mdm_rppchnl,
      gv_rppcat  TYPE /ccej/mdm_rppcat,
      gv_bac     TYPE /ccej/mdm_botacct.

CONSTANTS:
  " TVARVC: document types in scope (selection option)
  gc_tv_doc_type TYPE rvari_vnam VALUE '/CCBJI/RTR_DOC_TYPE',
  " TVARVC: document types with profit center = cost center (BW record types 4-9)
  gc_tv_cc_blart TYPE rvari_vnam VALUE '/CCBJI/RTR_CC_BLART',
  gc_tv_select   TYPE rsscr_kind VALUE 'S',
  " Fallback when /CCBJI/RTR_CC_BLART is not maintained (TSD 8)
  gc_cc_blart_default TYPE string VALUE 'GA GB GC GD GP GR GS GH',
  gc_source_copa TYPE c LENGTH 10 VALUE 'COPA',
  gc_auth_object TYPE xuobject VALUE 'F_BKPF_BUK',
  gc_actvt_disp  TYPE activ_auth VALUE '03',
  gc_period_max  TYPE poper VALUE '012',
  gc_channel_dom TYPE domname VALUE '/CCEJ/MDM_RPPCHNL',
  gc_ktopl_def   TYPE ktopl VALUE 'JP00',
  gc_kokrs_def   TYPE kokrs VALUE 'JP00',
  gc_curr_jpy    TYPE waers VALUE 'JPY',
  gc_row_num     TYPE c LENGTH 6 VALUE '1',
  gc_tcode_fb03  TYPE sytcode VALUE 'FB03'.

*----------------------------------------------------------------------*
* Selection screen                                                     *
*----------------------------------------------------------------------*
SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME.
PARAMETERS: p_ryear TYPE gjahr OBLIGATORY DEFAULT sy-datlo+0(4), " Fiscal year
            p_poper TYPE poper OBLIGATORY DEFAULT sy-datlo+4(2), " Period
            p_bukrs TYPE bukrs OBLIGATORY.                       " Company code
SELECT-OPTIONS: s_blart  FOR gv_blart NO INTERVALS,   " Document type
                s_racct  FOR gv_racct,                " G/L account
                s_kostl  FOR gv_kostl,                " Cost center
                s_channl FOR gv_channel,              " RPP channel
                s_rppcat FOR gv_rppcat,               " RPP category
                s_bac    FOR gv_bac.                  " Bottler account
SELECTION-SCREEN END OF BLOCK b1.

SELECTION-SCREEN BEGIN OF BLOCK b2 WITH FRAME TITLE TEXT-001.
PARAMETERS: rb_summ RADIOBUTTON GROUP sel DEFAULT 'X', " Summary
            rb_det  RADIOBUTTON GROUP sel,             " Detail
            rb_mon  RADIOBUTTON GROUP sel,             " Monthly report
            rb_aud  RADIOBUTTON GROUP sel.             " JC audit report
SELECTION-SCREEN END OF BLOCK b2.

SELECTION-SCREEN BEGIN OF BLOCK b3 WITH FRAME TITLE TEXT-t01.
PARAMETERS: p_log AS CHECKBOX DEFAULT 'X'.             " Show run log
SELECTION-SCREEN END OF BLOCK b3.

*----------------------------------------------------------------------*
* Local application class                                              *
*----------------------------------------------------------------------*
CLASS lcl_app DEFINITION FINAL.
  PUBLIC SECTION.
    "! Checks of the selection screen (AT SELECTION-SCREEN)
    CLASS-METHODS validate.
    "! Value help for the document type: document types of TVARVC /CCBJI/RTR_DOC_TYPE
    CLASS-METHODS f4_blart.
    "! Read, calculate and display (START-OF-SELECTION)
    METHODS run.

  PRIVATE SECTION.
    TYPES:
      tt_result TYPE STANDARD TABLE OF /ccbji/s_supfee_result WITH EMPTY KEY,
      " COLLECT needs the standard key (all character-like fields), as in BW
      tt_month  TYPE STANDARD TABLE OF /ccbji/s_supfee_month WITH DEFAULT KEY,
      tt_audit  TYPE STANDARD TABLE OF /ccbji/s_supfee_audit WITH DEFAULT KEY,
      " Texts as STRING: a text is stored once and shared by every list row
      " that shows it (ABAP string sharing) - a large Detail list repeats the
      " same few hundred names in about 900,000 rows
      BEGIN OF ty_text,
        id   TYPE c LENGTH 10,
        text TYPE string,
      END OF ty_text,
      tt_text TYPE HASHED TABLE OF ty_text WITH UNIQUE KEY id,
      BEGIN OF ty_jc,
        hkont       TYPE c LENGTH 10,
        acc_code    TYPE c LENGTH 4,
        acccode_txt TYPE string,
        ccjcacc     TYPE c LENGTH 10,
        ccjcacc_txt TYPE string,
      END OF ty_jc,
      tt_jc TYPE HASHED TABLE OF ty_jc WITH UNIQUE KEY hkont,
      BEGIN OF ty_logline,
        kind     TYPE c LENGTH 5,
        kind_txt TYPE c LENGTH 70,
        key1     TYPE c LENGTH 20,
        key2     TYPE c LENGTH 20,
        cnt      TYPE i,
      END OF ty_logline,
      tt_logline TYPE STANDARD TABLE OF ty_logline WITH EMPTY KEY,
      tt_saknr   TYPE SORTED TABLE OF saknr WITH UNIQUE KEY table_line,
      tt_prctr   TYPE SORTED TABLE OF prctr WITH UNIQUE KEY table_line,
      tt_bac     TYPE SORTED TABLE OF /ccej/mdm_botacct WITH UNIQUE KEY table_line.

    DATA:
      mv_level  TYPE c LENGTH 1,
      mt_row    TYPE /ccbji/cl_supfee_data=>tt_row,
      mt_log    TYPE /ccbji/cl_supfee_data=>tt_log,
      mt_result TYPE tt_result,
      mt_month  TYPE tt_month,
      mt_audit  TYPE tt_audit,
      mt_logout TYPE tt_logline,
      mv_waers  TYPE waers,
      mv_ktopl  TYPE ktopl,
      mv_kokrs  TYPE kokrs,
      mt_gltxt  TYPE tt_text,
      mt_pctxt  TYPE tt_text,
      mt_rpptxt TYPE tt_text,
      mt_bactxt TYPE tt_text,
      mt_chntxt TYPE tt_text,
      mt_jc     TYPE tt_jc.

    METHODS read_company.
    CLASS-METHODS read_doc_types
      IMPORTING iv_name         TYPE rvari_vnam
      RETURNING VALUE(rt_blart) TYPE /ccbji/cl_supfee_data=>tt_blart.
    METHODS currency_factor
      RETURNING VALUE(rv_factor) TYPE /ccbji/cl_supfee_data=>ty_factor.
    METHODS read_texts.
    METHODS build_result.
    METHODS build_month.
    METHODS build_audit.
    METHODS show_log.
    METHODS display_result.
    METHODS display_month.
    METHODS display_audit.
    METHODS prepare_salv
      IMPORTING io_salv   TYPE REF TO cl_salv_table
                iv_handle TYPE slis_handl.
    METHODS set_column
      IMPORTING io_columns TYPE REF TO cl_salv_columns_table
                iv_name    TYPE lvc_fname
                iv_text    TYPE csequence
                iv_amount  TYPE abap_bool DEFAULT abap_false
                iv_hotspot TYPE abap_bool DEFAULT abap_false
      CHANGING  cv_pos     TYPE i
      RAISING   cx_salv_not_found.
    METHODS fit_columns
      IMPORTING io_columns TYPE REF TO cl_salv_columns_table
                it_data    TYPE ANY TABLE.
    METHODS hide_all
      IMPORTING io_columns TYPE REF TO cl_salv_columns_table
                iv_struct  TYPE ddobjname.
    METHODS on_link_click FOR EVENT link_click OF cl_salv_events_table
      IMPORTING row column.
    CLASS-METHODS rule_text
      IMPORTING iv_rule        TYPE csequence
      RETURNING VALUE(rv_text) TYPE string.
    CLASS-METHODS text_of
      IMPORTING it_text        TYPE tt_text
                iv_id          TYPE csequence
      RETURNING VALUE(rv_text) TYPE string.
ENDCLASS.


CLASS lcl_app IMPLEMENTATION.

  METHOD validate.
    " Period (BW: TEXT-E01)
    IF p_poper IS INITIAL OR p_poper > gc_period_max.
      MESSAGE e001.
    ENDIF.

    " Company code
    SELECT SINGLE @abap_true FROM t001 WHERE bukrs = @p_bukrs INTO @DATA(lv_exists).
    IF sy-subrc <> 0.
      MESSAGE e002 WITH p_bukrs.
    ENDIF.

    " Authorization: display for the company code (FS v1.4 section 3.1)
    AUTHORITY-CHECK OBJECT gc_auth_object
      ID 'BUKRS' FIELD p_bukrs
      ID 'ACTVT' FIELD gc_actvt_disp.
    IF sy-subrc <> 0.
      MESSAGE e003 WITH p_bukrs.
    ENDIF.

    " Single values entered: G/L account must be in the mapping table (error);
    " channel, bottler account and RPP category are checked against master
    " data, which is incomplete, so an unknown value is only a notice
    LOOP AT s_racct ASSIGNING FIELD-SYMBOL(<ls_racct>) WHERE sign = 'I' AND option = 'EQ'.
      SELECT SINGLE @abap_true FROM /ccbji/t_map_gl
        WHERE ref_gl_account = @<ls_racct>-low
        INTO @lv_exists.
      IF sy-subrc <> 0.
        MESSAGE e005 WITH <ls_racct>-low.
      ENDIF.
    ENDLOOP.

    LOOP AT s_channl ASSIGNING FIELD-SYMBOL(<ls_channl>) WHERE sign = 'I' AND option = 'EQ'.
      SELECT SINGLE @abap_true FROM dd07l
        WHERE domname    = @gc_channel_dom
          AND as4local   = 'A'
          AND domvalue_l = @<ls_channl>-low
        INTO @lv_exists.
      IF sy-subrc <> 0.
        " Master data is not complete (e.g. channel 999 is posted but not a
        " domain value): notice only, the filter is still applied
        MESSAGE s017 WITH <ls_channl>-low DISPLAY LIKE 'W'.
      ENDIF.
    ENDLOOP.

    LOOP AT s_bac ASSIGNING FIELD-SYMBOL(<ls_bac>) WHERE sign = 'I' AND option = 'EQ'.
      SELECT SINGLE @abap_true FROM /ccej/tzktsd0023
        WHERE zkzbotacct = @<ls_bac>-low
        INTO @lv_exists.
      IF sy-subrc <> 0.
        MESSAGE s019 WITH <ls_bac>-low DISPLAY LIKE 'W'.
      ENDIF.
    ENDLOOP.

    LOOP AT s_rppcat ASSIGNING FIELD-SYMBOL(<ls_rppcat>) WHERE sign = 'I' AND option = 'EQ'.
      SELECT SINGLE @abap_true FROM /ccej/trppcate
        WHERE /ccej/rppcat = @<ls_rppcat>-low
        INTO @lv_exists.
      IF sy-subrc <> 0.
        MESSAGE s018 WITH <ls_rppcat>-low DISPLAY LIKE 'W'.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.


  METHOD f4_blart.
    TYPES: BEGIN OF ty_f4,
             blart TYPE blart,
             ltext TYPE t003t-ltext,
           END OF ty_f4.
    DATA: lt_f4    TYPE STANDARD TABLE OF ty_f4 WITH EMPTY KEY,
          lr_blart TYPE RANGE OF blart.

    DATA(lt_blart) = read_doc_types( gc_tv_doc_type ).
    IF lt_blart IS INITIAL.
      RETURN.
    ENDIF.
    lr_blart = VALUE #( FOR ls_blart IN lt_blart ( sign = 'I' option = 'EQ' low = ls_blart-blart ) ).

    SELECT a~blart, t~ltext
      FROM t003 AS a
      LEFT OUTER JOIN t003t AS t
        ON  t~blart = a~blart
        AND t~spras = @sy-langu
      WHERE a~blart IN @lr_blart
      ORDER BY a~blart
      INTO TABLE @lt_f4.

    CALL FUNCTION 'F4IF_INT_TABLE_VALUE_REQUEST'
      EXPORTING
        retfield        = 'BLART'
        dynpprog        = sy-repid
        dynpnr          = sy-dynnr
        dynprofield     = 'S_BLART-LOW'
        value_org       = 'S'
      TABLES
        value_tab       = lt_f4
      EXCEPTIONS
        parameter_error = 1
        no_values_found = 2
        OTHERS          = 3.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
  ENDMETHOD.


  METHOD run.
    mv_level = COND #( WHEN rb_det = abap_true THEN /ccbji/cl_supfee_data=>gc_level-detail
                       WHEN rb_mon = abap_true THEN /ccbji/cl_supfee_data=>gc_level-monthly
                       WHEN rb_aud = abap_true THEN /ccbji/cl_supfee_data=>gc_level-audit
                       ELSE /ccbji/cl_supfee_data=>gc_level-summary ).

    read_company( ).

    " Document types read (TVARVC) and reported (within S_BLART)
    DATA(lt_blart) = read_doc_types( gc_tv_doc_type ).
    IF lt_blart IS INITIAL.
      MESSAGE s004 WITH gc_tv_doc_type DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    DATA(lt_sel_blart) = VALUE /ccbji/cl_supfee_data=>tt_blart(
                           FOR ls_blart IN lt_blart WHERE ( blart IN s_blart ) ( ls_blart ) ).
    IF lt_sel_blart IS INITIAL.
      MESSAGE s006 DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    " Document types with profit center = cost center (COPA flow)
    DATA(lt_cc_blart) = read_doc_types( gc_tv_cc_blart ).
    IF lt_cc_blart IS INITIAL.
      SPLIT gc_cc_blart_default AT space INTO TABLE DATA(lt_default).
      lt_cc_blart = VALUE #( FOR lv_default IN lt_default ( blart = lv_default ) ).
      MESSAGE s014 WITH gc_tv_cc_blart.
    ENDIF.

    " Select-options as filter strings for the database procedure
    DATA: lv_line_filter TYPE string,
          lv_row_filter  TYPE string.
    TRY.
        lv_line_filter = cl_shdb_seltab=>combine_seltabs(
          it_named_seltabs = VALUE #( ( name = 'EXPENSE_GL' dref = REF #( s_racct[] ) )
                                      ( name = 'KOSTL'      dref = REF #( s_kostl[] ) ) ) ).
        lv_row_filter = cl_shdb_seltab=>combine_seltabs(
          it_named_seltabs = VALUE #( ( name = 'CHANNEL' dref = REF #( s_channl[] ) )
                                      ( name = 'RPPCAT'  dref = REF #( s_rppcat[] ) )
                                      ( name = 'BAC'     dref = REF #( s_bac[] ) ) ) ).
      CATCH cx_shdb_exception INTO DATA(lx_seltab).
        MESSAGE lx_seltab TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.

    DATA(lv_factor) = currency_factor( ).

    TRY.
        /ccbji/cl_supfee_data=>get_data(
          EXPORTING
            iv_mandt        = sy-mandt
            iv_bukrs        = p_bukrs
            iv_ryear        = p_ryear
            iv_poper        = p_poper
            iv_factor       = lv_factor
            iv_level        = mv_level
            it_blart        = lt_blart
            it_sel_blart    = lt_sel_blart
            it_cc_blart     = lt_cc_blart
            iv_line_filter  = lv_line_filter
            iv_row_filter   = lv_row_filter
          IMPORTING
            et_row          = mt_row
            et_log          = mt_log ).
      CATCH cx_amdp_error INTO DATA(lx_amdp).
        MESSAGE lx_amdp TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.

    IF mt_log IS NOT INITIAL.
      IF p_log = abap_true.
        show_log( ).
      ELSE.
        DATA(lv_log_lines) = lines( mt_log ).
        MESSAGE s013 WITH lv_log_lines.
      ENDIF.
    ELSEIF p_log = abap_true.
      " The run log is shown only when it has entries
      MESSAGE s016.
    ENDIF.

    IF mt_row IS INITIAL.
      MESSAGE s006 DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    read_texts( ).

    CASE mv_level.
      WHEN /ccbji/cl_supfee_data=>gc_level-monthly.
        build_month( ).
        display_month( ).
      WHEN /ccbji/cl_supfee_data=>gc_level-audit.
        build_audit( ).
        display_audit( ).
      WHEN OTHERS.
        build_result( ).
        " Summary / Detail show all rows (Detail of a large month: about 900,000).
        " The raw result is not needed any more: free it to halve the memory
        FREE mt_row.
        display_result( ).
    ENDCASE.
  ENDMETHOD.


  METHOD read_company.
    SELECT SINGLE waers, ktopl FROM t001
      WHERE bukrs = @p_bukrs
      INTO (@mv_waers, @mv_ktopl).
    IF mv_ktopl IS INITIAL.
      mv_ktopl = gc_ktopl_def.
    ENDIF.
    IF mv_waers IS INITIAL.
      mv_waers = gc_curr_jpy.
    ENDIF.

    SELECT kokrs FROM tka02
      WHERE bukrs = @p_bukrs
      ORDER BY gsber
      INTO @mv_kokrs
      UP TO 1 ROWS.
    ENDSELECT.
    IF sy-subrc <> 0 OR mv_kokrs IS INITIAL.
      mv_kokrs = gc_kokrs_def.
    ENDIF.
  ENDMETHOD.


  METHOD read_doc_types.
    DATA lr_blart TYPE RANGE OF blart.

    SELECT sign, opti, low, high FROM tvarvc
      WHERE name = @iv_name
        AND type = @gc_tv_select
      INTO TABLE @DATA(lt_tvarvc).

    lr_blart = VALUE #( FOR ls_tv IN lt_tvarvc
                        WHERE ( low IS NOT INITIAL OR high IS NOT INITIAL )
                        ( sign   = ls_tv-sign
                          option = ls_tv-opti
                          low    = ls_tv-low
                          high   = ls_tv-high ) ).
    IF lr_blart IS INITIAL.
      RETURN.
    ENDIF.

    SELECT blart FROM t003
      WHERE blart IN @lr_blart
      INTO TABLE @rt_blart.
  ENDMETHOD.


  METHOD currency_factor.
    " ACDOCA keeps amounts in SAP internal format (2 decimals); whole units = amount x 10^(2 - decimals)
    SELECT SINGLE currdec FROM tcurx
      WHERE currkey = @mv_waers
      INTO @DATA(lv_currdec).
    IF sy-subrc <> 0.
      lv_currdec = 2.
    ENDIF.
    rv_factor = SWITCH #( lv_currdec WHEN 0 THEN 100
                                     WHEN 1 THEN 10
                                     WHEN 2 THEN 1
                                     ELSE '0.1' ).
  ENDMETHOD.


  METHOD read_texts.
    DATA: lt_acc   TYPE tt_saknr,
          lt_exp   TYPE tt_saknr,
          lt_pc    TYPE tt_prctr,
          lt_bac   TYPE tt_bac,
          lv_saknr TYPE saknr,
          lv_prctr TYPE prctr,
          lv_bac   TYPE /ccej/mdm_botacct.

    " Distinct keys of the result (duplicates are rejected by the unique sorted key)
    LOOP AT mt_row ASSIGNING FIELD-SYMBOL(<ls_row>).
      lv_saknr = <ls_row>-expense_gl.
      INSERT lv_saknr INTO TABLE lt_acc.
      INSERT lv_saknr INTO TABLE lt_exp.
      IF <ls_row>-credit_gl IS NOT INITIAL.
        lv_saknr = <ls_row>-credit_gl.
        INSERT lv_saknr INTO TABLE lt_acc.
      ENDIF.
      IF <ls_row>-debit_gl IS NOT INITIAL.
        lv_saknr = <ls_row>-debit_gl.
        INSERT lv_saknr INTO TABLE lt_acc.
      ENDIF.
      IF <ls_row>-prctr IS NOT INITIAL.
        lv_prctr = <ls_row>-prctr.
        INSERT lv_prctr INTO TABLE lt_pc.
      ENDIF.
      IF <ls_row>-bac IS NOT INITIAL.
        lv_bac = <ls_row>-bac.
        INSERT lv_bac INTO TABLE lt_bac.
      ENDIF.
    ENDLOOP.

    " G/L account texts (BW: GL text, chart of accounts JP00, logon language)
    IF lt_acc IS NOT INITIAL.
      SELECT saknr, txt50 FROM skat
        FOR ALL ENTRIES IN @lt_acc
        WHERE spras = @sy-langu
          AND ktopl = @mv_ktopl
          AND saknr = @lt_acc-table_line
        INTO TABLE @DATA(lt_skat).
      LOOP AT lt_skat ASSIGNING FIELD-SYMBOL(<ls_skat>).
        INSERT VALUE #( id = <ls_skat>-saknr text = <ls_skat>-txt50 ) INTO TABLE mt_gltxt.
      ENDLOOP.
    ENDIF.

    " Profit center texts (BW: valid to 31.12.9999, logon language)
    IF lt_pc IS NOT INITIAL.
      SELECT prctr, datbi, ktext, ltext FROM cepct
        FOR ALL ENTRIES IN @lt_pc
        WHERE spras = @sy-langu
          AND kokrs = @mv_kokrs
          AND prctr = @lt_pc-table_line
        INTO TABLE @DATA(lt_cepct).
      SORT lt_cepct BY prctr ASCENDING datbi DESCENDING.
      LOOP AT lt_cepct ASSIGNING FIELD-SYMBOL(<ls_cepct>).
        INSERT VALUE #( id   = <ls_cepct>-prctr
                        text = COND #( WHEN <ls_cepct>-ltext IS NOT INITIAL THEN <ls_cepct>-ltext
                                       ELSE <ls_cepct>-ktext ) ) INTO TABLE mt_pctxt.
      ENDLOOP.
    ENDIF.

    " RPP category texts
    SELECT /ccej/rppcat, /ccej/rppcat_des FROM /ccej/trppcate
      INTO TABLE @DATA(lt_rpp).
    LOOP AT lt_rpp ASSIGNING FIELD-SYMBOL(<ls_rpp>).
      INSERT VALUE #( id = <ls_rpp>-/ccej/rppcat text = <ls_rpp>-/ccej/rppcat_des ) INTO TABLE mt_rpptxt.
    ENDLOOP.

    " Bottler account names
    IF lt_bac IS NOT INITIAL.
      SELECT zkzbotacct, zkzbotatxt FROM /ccej/tzktsd0023
        FOR ALL ENTRIES IN @lt_bac
        WHERE zkzbotacct = @lt_bac-table_line
        INTO TABLE @DATA(lt_bactxt).
      LOOP AT lt_bactxt ASSIGNING FIELD-SYMBOL(<ls_bactxt>).
        INSERT VALUE #( id = <ls_bactxt>-zkzbotacct text = <ls_bactxt>-zkzbotatxt ) INTO TABLE mt_bactxt.
      ENDLOOP.
    ENDIF.

    " RPP channel texts: fixed values of the domain, logon language, else English
    SELECT ddlanguage, domvalue_l, ddtext FROM dd07t
      WHERE domname    = @gc_channel_dom
        AND ddlanguage IN ( @sy-langu, 'E' )
        AND as4local   = 'A'
      INTO TABLE @DATA(lt_dd07t).
    LOOP AT lt_dd07t ASSIGNING FIELD-SYMBOL(<ls_dd07t>) WHERE ddlanguage = sy-langu.
      INSERT VALUE #( id = <ls_dd07t>-domvalue_l text = <ls_dd07t>-ddtext ) INTO TABLE mt_chntxt.
    ENDLOOP.
    LOOP AT lt_dd07t ASSIGNING <ls_dd07t> WHERE ddlanguage <> sy-langu.
      " English text only for values without a text in the logon language
      INSERT VALUE #( id = <ls_dd07t>-domvalue_l text = <ls_dd07t>-ddtext ) INTO TABLE mt_chntxt.
    ENDLOOP.

    " CCJC account and account group per expense account
    IF lt_exp IS NOT INITIAL.
      SELECT hkont, acc_grp_code, acc_grp_code_desc, ccjc_acc, ccjcacc_desc FROM /ccbji/t_ccjcacc
        FOR ALL ENTRIES IN @lt_exp
        WHERE hkont = @lt_exp-table_line
        INTO TABLE @DATA(lt_ccjc).
      LOOP AT lt_ccjc ASSIGNING FIELD-SYMBOL(<ls_ccjc>).
        INSERT VALUE #( hkont       = <ls_ccjc>-hkont
                        acc_code    = <ls_ccjc>-acc_grp_code
                        acccode_txt = <ls_ccjc>-acc_grp_code_desc
                        ccjcacc     = <ls_ccjc>-ccjc_acc
                        ccjcacc_txt = <ls_ccjc>-ccjcacc_desc ) INTO TABLE mt_jc.
      ENDLOOP.
    ENDIF.
  ENDMETHOD.


  METHOD build_result.
    " Summary / Detail; sign handling as BW F_PROCESS_DATA
    LOOP AT mt_row ASSIGNING FIELD-SYMBOL(<ls_row>).
      DATA(ls_jc) = VALUE ty_jc( ).
      READ TABLE mt_jc INTO ls_jc WITH TABLE KEY hkont = <ls_row>-expense_gl.

      DATA(ls_res) = VALUE /ccbji/s_supfee_result(
        blart        = <ls_row>-blart
        source       = <ls_row>-source
        expense_gl   = <ls_row>-expense_gl
        expgl_txt    = text_of( it_text = mt_gltxt  iv_id = <ls_row>-expense_gl )
        rppcat       = <ls_row>-rppcat
        rppcat_desc  = text_of( it_text = mt_rpptxt iv_id = <ls_row>-rppcat )
        channel      = <ls_row>-channel
        channel_desc = text_of( it_text = mt_chntxt iv_id = <ls_row>-channel )
        cal_rules    = rule_text( <ls_row>-cal_rule )
        incident_per = <ls_row>-incident_per
        credit_gl    = <ls_row>-credit_gl
        creditgl_txt = text_of( it_text = mt_gltxt  iv_id = <ls_row>-credit_gl )
        debit_gl     = <ls_row>-debit_gl
        debit_gl_txt = text_of( it_text = mt_gltxt  iv_id = <ls_row>-debit_gl )
        fi_docnr     = <ls_row>-fi_docnr
        prctr        = <ls_row>-prctr
        prctr_txt    = text_of( it_text = mt_pctxt  iv_id = <ls_row>-prctr )
        bac          = <ls_row>-bac
        bac_desc     = text_of( it_text = mt_bactxt iv_id = <ls_row>-bac )
        acc_code     = ls_jc-acc_code
        acccode_txt  = ls_jc-acccode_txt
        ccjcacc      = ls_jc-ccjcacc
        ccjcacc_txt  = ls_jc-ccjcacc_txt
        ryear        = <ls_row>-gjahr
        kostl        = <ls_row>-kostl
        rbeln        = <ls_row>-rbeln
        vkorg        = <ls_row>-vkorg
        vtweg        = <ls_row>-vtweg
        spart        = <ls_row>-spart
        dealer       = <ls_row>-dealer
        werks        = <ls_row>-werks
        sku          = <ls_row>-sku
        value_field  = <ls_row>-value_field
        customer     = <ls_row>-customer
        tax_code     = <ls_row>-tax_code
        postxt       = <ls_row>-postxt
        period       = p_poper
        bukrs        = p_bukrs
        row_num      = gc_row_num
        ww233        = <ls_row>-ww233
        ww237        = <ls_row>-ww237 ).

      IF mv_level = /ccbji/cl_supfee_data=>gc_level-summary.
        " BW summary: cost = FI cost or COPA cost, fee x -1, rows with cost 0 dropped
        ls_res-cost        = <ls_row>-cost + <ls_row>-copa_cost.
        ls_res-support_fee = <ls_row>-support_fee * -1.
        IF ls_res-cost = 0.
          CONTINUE.
        ENDIF.
      ELSE.
        ls_res-cost      = <ls_row>-cost.
        ls_res-copa_cost = <ls_row>-copa_cost.
        IF <ls_row>-source = gc_source_copa.
          ls_res-copa_suppfee    = <ls_row>-support_fee.
          ls_res-support_fee     = <ls_row>-support_fee.
          ls_res-copasuppfee_alv = <ls_row>-support_fee * -1.
        ELSE.
          ls_res-support_fee   = <ls_row>-support_fee.
          ls_res-fisuppfee_alv = <ls_row>-support_fee * -1.
        ENDIF.
      ENDIF.
      APPEND ls_res TO mt_result.
    ENDLOOP.

    IF mv_level = /ccbji/cl_supfee_data=>gc_level-summary.
      SORT mt_result BY blart source expense_gl rppcat channel cal_rules incident_per credit_gl.
    ELSE.
      SORT mt_result BY blart source expense_gl fi_docnr ryear rbeln prctr kostl rppcat bac
                        channel dealer customer sku postxt credit_gl.
    ENDIF.
  ENDMETHOD.


  METHOD build_month.
    " BW F_MONREP: cost = FI cost or COPA cost, fee x -1, COLLECT
    LOOP AT mt_row ASSIGNING FIELD-SYMBOL(<ls_row>).
      DATA(ls_jc) = VALUE ty_jc( ).
      READ TABLE mt_jc INTO ls_jc WITH TABLE KEY hkont = <ls_row>-expense_gl.

      DATA(ls_month) = VALUE /ccbji/s_supfee_month(
        expense_gl   = <ls_row>-expense_gl
        expgl_txt    = text_of( it_text = mt_gltxt  iv_id = <ls_row>-expense_gl )
        rppcat       = <ls_row>-rppcat
        rppcat_desc  = text_of( it_text = mt_rpptxt iv_id = <ls_row>-rppcat )
        bac          = <ls_row>-bac
        bac_desc     = text_of( it_text = mt_bactxt iv_id = <ls_row>-bac )
        channel      = <ls_row>-channel
        channel_desc = text_of( it_text = mt_chntxt iv_id = <ls_row>-channel )
        cal_rules    = rule_text( <ls_row>-cal_rule )
        incident_per = |{ <ls_row>-incident_per NUMBER = USER }|  " user decimal format, as Summary
        credit_gl    = <ls_row>-credit_gl
        creditgl_txt = text_of( it_text = mt_gltxt  iv_id = <ls_row>-credit_gl )
        acc_code     = ls_jc-acc_code
        acccode_txt  = ls_jc-acccode_txt
        ccjcacc      = ls_jc-ccjcacc
        ccjcacc_txt  = ls_jc-ccjcacc_txt
        cost         = <ls_row>-cost + <ls_row>-copa_cost
        support_fee  = <ls_row>-support_fee * -1 ).
      COLLECT ls_month INTO mt_month.
    ENDLOOP.
    SORT mt_month BY expense_gl rppcat bac channel incident_per credit_gl acc_code ccjcacc.
  ENDMETHOD.


  METHOD build_audit.
    " BW F_JCREP: cost = FI cost or COPA cost, fee x -1, COLLECT
    LOOP AT mt_row ASSIGNING FIELD-SYMBOL(<ls_row>).
      DATA(ls_jc) = VALUE ty_jc( ).
      READ TABLE mt_jc INTO ls_jc WITH TABLE KEY hkont = <ls_row>-expense_gl.

      DATA(ls_audit) = VALUE /ccbji/s_supfee_audit(
        blart        = <ls_row>-blart
        fi_docnr     = <ls_row>-fi_docnr
        postxt       = <ls_row>-postxt
        expense_gl   = <ls_row>-expense_gl
        expgl_txt    = text_of( it_text = mt_gltxt  iv_id = <ls_row>-expense_gl )
        rppcat       = <ls_row>-rppcat
        rppcat_desc  = text_of( it_text = mt_rpptxt iv_id = <ls_row>-rppcat )
        channel      = <ls_row>-channel
        channel_desc = text_of( it_text = mt_chntxt iv_id = <ls_row>-channel )
        cal_rules    = rule_text( <ls_row>-cal_rule )
        incident_per = |{ <ls_row>-incident_per NUMBER = USER }|  " user decimal format, as Summary
        credit_gl    = <ls_row>-credit_gl
        creditgl_txt = text_of( it_text = mt_gltxt  iv_id = <ls_row>-credit_gl )
        acc_code     = ls_jc-acc_code
        acccode_txt  = ls_jc-acccode_txt
        ccjcacc      = ls_jc-ccjcacc
        ccjcacc_txt  = ls_jc-ccjcacc_txt
        cost         = <ls_row>-cost + <ls_row>-copa_cost
        support_fee  = <ls_row>-support_fee * -1 ).
      COLLECT ls_audit INTO mt_audit.
    ENDLOOP.
    SORT mt_audit BY blart fi_docnr postxt expense_gl rppcat channel incident_per credit_gl acc_code ccjcacc.
  ENDMETHOD.


  METHOD show_log.
    LOOP AT mt_log ASSIGNING FIELD-SYMBOL(<ls_log>).
      APPEND VALUE #( kind     = <ls_log>-kind
                      kind_txt = SWITCH #( <ls_log>-kind
                                   WHEN 'GH'    THEN TEXT-l01
                                   WHEN 'SEG'   THEN TEXT-l02
                                   WHEN 'MAP'   THEN TEXT-l03
                                   WHEN 'NOMAP' THEN TEXT-l04
                                   WHEN 'NOSRC' THEN TEXT-l05 )
                      key1     = <ls_log>-key1
                      key2     = <ls_log>-key2
                      cnt      = <ls_log>-cnt ) TO mt_logout.
    ENDLOOP.
    SORT mt_logout BY kind key1 key2.

    TRY.
        cl_salv_table=>factory( IMPORTING r_salv_table = DATA(lo_salv)
                                CHANGING  t_table      = mt_logout ).
        lo_salv->set_screen_popup( start_column = 5
                                   end_column   = 140
                                   start_line   = 3
                                   end_line     = 20 ).
        DATA(lo_columns) = lo_salv->get_columns( ).
        lo_columns->set_optimize( abap_true ).
        DATA(lv_pos) = 0.
        set_column( EXPORTING io_columns = lo_columns iv_name = 'KIND'     iv_text = TEXT-l10 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'KIND_TXT' iv_text = TEXT-l11 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'KEY1'     iv_text = TEXT-l12 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'KEY2'     iv_text = TEXT-l13 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CNT'      iv_text = TEXT-l14 CHANGING cv_pos = lv_pos ).
        lo_salv->get_display_settings( )->set_list_header( CONV #( TEXT-l00 ) ).
        lo_salv->display( ).
      CATCH cx_salv_msg cx_salv_not_found.
        MESSAGE s008 DISPLAY LIKE 'E'.
    ENDTRY.
  ENDMETHOD.


  METHOD display_result.
    TRY.
        cl_salv_table=>factory( IMPORTING r_salv_table = DATA(lo_salv)
                                CHANGING  t_table      = mt_result ).
        prepare_salv( io_salv = lo_salv iv_handle = CONV #( mv_level ) ).
        DATA(lo_columns) = lo_salv->get_columns( ).
        hide_all( io_columns = lo_columns iv_struct = '/CCBJI/S_SUPFEE_RESULT' ).
        DATA(lv_detail) = xsdbool( mv_level = /ccbji/cl_supfee_data=>gc_level-detail ).
        DATA(lv_pos) = 0.

        " Column order and headings as BW F_ALV_DISPLAY
        set_column( EXPORTING io_columns = lo_columns iv_name = 'BLART'  iv_text = TEXT-002 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'SOURCE' iv_text = TEXT-003 CHANGING cv_pos = lv_pos ).
        IF lv_detail = abap_true.
          set_column( EXPORTING io_columns = lo_columns iv_name = 'FI_DOCNR' iv_text = TEXT-004 iv_hotspot = abap_true
                      CHANGING cv_pos = lv_pos ).
          set_column( EXPORTING io_columns = lo_columns iv_name = 'COST'      iv_text = TEXT-006 iv_amount = abap_true
                      CHANGING cv_pos = lv_pos ).
          set_column( EXPORTING io_columns = lo_columns iv_name = 'COPA_COST' iv_text = TEXT-036 iv_amount = abap_true
                      CHANGING cv_pos = lv_pos ).
        ELSE.
          set_column( EXPORTING io_columns = lo_columns iv_name = 'COST' iv_text = TEXT-006 iv_amount = abap_true
                      CHANGING cv_pos = lv_pos ).
        ENDIF.
        set_column( EXPORTING io_columns = lo_columns iv_name = 'EXPENSE_GL' iv_text = TEXT-007 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'EXPGL_TXT'  iv_text = TEXT-008 CHANGING cv_pos = lv_pos ).
        IF lv_detail = abap_true.
          set_column( EXPORTING io_columns = lo_columns iv_name = 'PRCTR'     iv_text = TEXT-009 CHANGING cv_pos = lv_pos ).
          set_column( EXPORTING io_columns = lo_columns iv_name = 'PRCTR_TXT' iv_text = TEXT-010 CHANGING cv_pos = lv_pos ).
        ENDIF.
        set_column( EXPORTING io_columns = lo_columns iv_name = 'RPPCAT'      iv_text = TEXT-011 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'RPPCAT_DESC' iv_text = TEXT-012 CHANGING cv_pos = lv_pos ).
        IF lv_detail = abap_true.
          set_column( EXPORTING io_columns = lo_columns iv_name = 'BAC'      iv_text = TEXT-013 CHANGING cv_pos = lv_pos ).
          set_column( EXPORTING io_columns = lo_columns iv_name = 'BAC_DESC' iv_text = TEXT-014 CHANGING cv_pos = lv_pos ).
        ENDIF.
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CHANNEL'      iv_text = TEXT-015 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CHANNEL_DESC' iv_text = TEXT-016 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CAL_RULES'    iv_text = TEXT-017 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'INCIDENT_PER' iv_text = TEXT-018 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CREDIT_GL'    iv_text = TEXT-019 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CREDITGL_TXT' iv_text = TEXT-020 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'ACC_CODE'     iv_text = TEXT-021 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'ACCCODE_TXT'  iv_text = TEXT-022 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CCJCACC'      iv_text = TEXT-023 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CCJCACC_TXT'  iv_text = TEXT-024 CHANGING cv_pos = lv_pos ).
        IF lv_detail = abap_true.
          set_column( EXPORTING io_columns = lo_columns iv_name = 'FISUPPFEE_ALV'   iv_text = TEXT-025 iv_amount = abap_true
                      CHANGING cv_pos = lv_pos ).
          set_column( EXPORTING io_columns = lo_columns iv_name = 'COPASUPPFEE_ALV' iv_text = TEXT-037 iv_amount = abap_true
                      CHANGING cv_pos = lv_pos ).
        ELSE.
          set_column( EXPORTING io_columns = lo_columns iv_name = 'SUPPORT_FEE' iv_text = TEXT-025 iv_amount = abap_true
                      CHANGING cv_pos = lv_pos ).
        ENDIF.

        fit_columns( io_columns = lo_salv->get_columns( ) it_data = mt_result ).
        lo_salv->display( ).
      CATCH cx_salv_msg cx_salv_not_found.
        MESSAGE s008 DISPLAY LIKE 'E'.
    ENDTRY.
  ENDMETHOD.


  METHOD display_month.
    TRY.
        cl_salv_table=>factory( IMPORTING r_salv_table = DATA(lo_salv)
                                CHANGING  t_table      = mt_month ).
        prepare_salv( io_salv = lo_salv iv_handle = CONV #( mv_level ) ).
        DATA(lo_columns) = lo_salv->get_columns( ).
        hide_all( io_columns = lo_columns iv_struct = '/CCBJI/S_SUPFEE_MONTH' ).
        DATA(lv_pos) = 0.

        " Column order and headings as BW F_ALV_MONTHLY
        set_column( EXPORTING io_columns = lo_columns iv_name = 'EXPENSE_GL'   iv_text = TEXT-007 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'EXPGL_TXT'    iv_text = TEXT-008 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'COST'         iv_text = TEXT-043 iv_amount = abap_true
                    CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'RPPCAT'       iv_text = TEXT-011 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'RPPCAT_DESC'  iv_text = TEXT-012 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'BAC'          iv_text = TEXT-013 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'BAC_DESC'     iv_text = TEXT-014 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CHANNEL'      iv_text = TEXT-015 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CHANNEL_DESC' iv_text = TEXT-016 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CAL_RULES'    iv_text = TEXT-017 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'INCIDENT_PER' iv_text = TEXT-018 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CREDIT_GL'    iv_text = TEXT-019 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CREDITGL_TXT' iv_text = TEXT-020 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'ACC_CODE'     iv_text = TEXT-021 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'ACCCODE_TXT'  iv_text = TEXT-022 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CCJCACC'      iv_text = TEXT-023 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CCJCACC_TXT'  iv_text = TEXT-024 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'SUPPORT_FEE'  iv_text = TEXT-025 iv_amount = abap_true
                    CHANGING cv_pos = lv_pos ).

        fit_columns( io_columns = lo_salv->get_columns( ) it_data = mt_month ).
        lo_salv->display( ).
      CATCH cx_salv_msg cx_salv_not_found.
        MESSAGE s008 DISPLAY LIKE 'E'.
    ENDTRY.
  ENDMETHOD.


  METHOD display_audit.
    TRY.
        cl_salv_table=>factory( IMPORTING r_salv_table = DATA(lo_salv)
                                CHANGING  t_table      = mt_audit ).
        prepare_salv( io_salv = lo_salv iv_handle = CONV #( mv_level ) ).
        DATA(lo_columns) = lo_salv->get_columns( ).
        hide_all( io_columns = lo_columns iv_struct = '/CCBJI/S_SUPFEE_AUDIT' ).
        DATA(lv_pos) = 0.

        " Column order and headings as BW F_ALV_AUDIT
        set_column( EXPORTING io_columns = lo_columns iv_name = 'BLART'        iv_text = TEXT-002 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'FI_DOCNR'     iv_text = TEXT-004 iv_hotspot = abap_true
                    CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'COST'         iv_text = TEXT-043 iv_amount = abap_true
                    CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'POSTXT'       iv_text = TEXT-045 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'EXPENSE_GL'   iv_text = TEXT-007 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'EXPGL_TXT'    iv_text = TEXT-008 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'RPPCAT'       iv_text = TEXT-011 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'RPPCAT_DESC'  iv_text = TEXT-012 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CHANNEL'      iv_text = TEXT-015 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CHANNEL_DESC' iv_text = TEXT-016 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CAL_RULES'    iv_text = TEXT-017 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'INCIDENT_PER' iv_text = TEXT-018 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CREDIT_GL'    iv_text = TEXT-019 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CREDITGL_TXT' iv_text = TEXT-020 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'ACC_CODE'     iv_text = TEXT-021 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'ACCCODE_TXT'  iv_text = TEXT-022 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CCJCACC'      iv_text = TEXT-023 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'CCJCACC_TXT'  iv_text = TEXT-024 CHANGING cv_pos = lv_pos ).
        set_column( EXPORTING io_columns = lo_columns iv_name = 'SUPPORT_FEE'  iv_text = TEXT-025 iv_amount = abap_true
                    CHANGING cv_pos = lv_pos ).

        fit_columns( io_columns = lo_salv->get_columns( ) it_data = mt_audit ).
        lo_salv->display( ).
      CATCH cx_salv_msg cx_salv_not_found.
        MESSAGE s008 DISPLAY LIKE 'E'.
    ENDTRY.
  ENDMETHOD.


  METHOD prepare_salv.
    io_salv->get_functions( )->set_all( abap_true ).
    io_salv->get_display_settings( )->set_striped_pattern( abap_true ).
    io_salv->get_display_settings( )->set_list_header( CONV #( sy-title ) ).

    DATA(lo_layout) = io_salv->get_layout( ).
    lo_layout->set_key( VALUE #( report = sy-repid handle = iv_handle ) ).
    lo_layout->set_save_restriction( if_salv_c_layout=>restrict_none ).
    lo_layout->set_default( abap_true ).

    " Column widths: fit_columns (headings are never cut); no optimisation,
    " which sized columns by their data and cut the headings

    DATA(lo_events) = io_salv->get_event( ).
    SET HANDLER on_link_click FOR lo_events.
  ENDMETHOD.


  METHOD fit_columns.
    " Width of each shown column: the widest of its heading and its values
    " (Japanese characters count double), at most 100 - so the item text (up
    " to 50 characters, 100 columns in Japanese) always fits; amounts 18.
    " Empty text columns stay as narrow as their heading
    CONSTANTS lc_max TYPE i VALUE 100.
    DATA lv_width TYPE i.
    FIELD-SYMBOLS: <ls_row>   TYPE any,
                   <lv_value> TYPE any.

    DATA(lt_columns) = io_columns->get( ).
    LOOP AT lt_columns ASSIGNING FIELD-SYMBOL(<ls_column>).
      DATA(lo_column) = <ls_column>-r_column.
      IF lo_column->is_visible( ) = abap_false.
        CONTINUE.
      ENDIF.
      lv_width = cl_abap_list_utilities=>dynamic_output_length( lo_column->get_long_text( ) ).
      DATA(lv_inttype) = lo_column->get_ddic_inttype( ).
      IF lv_inttype = 'P'.
        lv_width = nmax( val1 = lv_width val2 = 18 ).   " room for the totals row
      ELSEIF lv_inttype = 'g' OR CONV i( lo_column->get_output_length( ) ) > lv_width.
        " Text (STRING) or field wider than its heading: measure the values.
        " A value can be at most twice its length wide, so most values are
        " skipped with a quick length test
        LOOP AT it_data ASSIGNING <ls_row>.
          ASSIGN COMPONENT <ls_column>-columnname OF STRUCTURE <ls_row> TO <lv_value>.
          IF sy-subrc <> 0 OR <lv_value> IS INITIAL.
            CONTINUE.
          ENDIF.
          IF 2 * strlen( <lv_value> ) <= lv_width.
            CONTINUE.
          ENDIF.
          lv_width = nmax( val1 = lv_width
                           val2 = cl_abap_list_utilities=>dynamic_output_length( <lv_value> ) ).
          IF lv_width >= lc_max.
            EXIT.
          ENDIF.
        ENDLOOP.
        lv_width = nmin( val1 = lv_width val2 = lc_max ).
      ENDIF.
      lo_column->set_output_length( CONV #( lv_width ) ).
    ENDLOOP.
  ENDMETHOD.


  METHOD hide_all.
    " Columns not shown by BW stay available in the layout settings.
    " Columns without a data element get the field description of the
    " structure as heading (logon language, else English), so they have
    " a name when a user shows them.
    DATA: lt_dfies   TYPE STANDARD TABLE OF dfies WITH EMPTY KEY,
          lt_dfies_e TYPE STANDARD TABLE OF dfies WITH EMPTY KEY,
          lv_text    TYPE dfies-fieldtext.

    CALL FUNCTION 'DDIF_FIELDINFO_GET'
      EXPORTING
        tabname   = iv_struct
        langu     = sy-langu
      TABLES
        dfies_tab = lt_dfies
      EXCEPTIONS
        OTHERS    = 1.
    IF sy-subrc <> 0.
      CLEAR lt_dfies.
    ENDIF.

    IF sy-langu <> 'E'.
      CALL FUNCTION 'DDIF_FIELDINFO_GET'
        EXPORTING
          tabname   = iv_struct
          langu     = 'E'
        TABLES
          dfies_tab = lt_dfies_e
        EXCEPTIONS
          OTHERS    = 1.
      IF sy-subrc <> 0.
        CLEAR lt_dfies_e.
      ENDIF.
    ENDIF.

    DATA(lt_columns) = io_columns->get( ).
    LOOP AT lt_columns ASSIGNING FIELD-SYMBOL(<ls_column>).
      <ls_column>-r_column->set_visible( abap_false ).
      IF <ls_column>-r_column->get_long_text( ) IS NOT INITIAL.
        CONTINUE.
      ENDIF.
      CLEAR lv_text.
      READ TABLE lt_dfies ASSIGNING FIELD-SYMBOL(<ls_dfies>)
           WITH KEY fieldname = <ls_column>-columnname.
      IF sy-subrc = 0.
        lv_text = <ls_dfies>-fieldtext.
      ENDIF.
      IF lv_text IS INITIAL.
        READ TABLE lt_dfies_e ASSIGNING <ls_dfies>
             WITH KEY fieldname = <ls_column>-columnname.
        IF sy-subrc = 0.
          lv_text = <ls_dfies>-fieldtext.
        ENDIF.
      ENDIF.
      IF lv_text IS NOT INITIAL.
        <ls_column>-r_column->set_long_text( CONV #( lv_text ) ).
        <ls_column>-r_column->set_medium_text( CONV #( lv_text ) ).
        <ls_column>-r_column->set_short_text( CONV #( lv_text ) ).
      ENDIF.
    ENDLOOP.

    " Columns with the same heading (amount fields of one data element) get the
    " column name added, so they can be told apart; shown columns get their own
    " heading afterwards in set_column
    DATA lt_heads TYPE SORTED TABLE OF scrtext_l WITH NON-UNIQUE DEFAULT KEY.
    LOOP AT lt_columns ASSIGNING <ls_column>.
      INSERT <ls_column>-r_column->get_long_text( ) INTO TABLE lt_heads.
    ENDLOOP.
    LOOP AT lt_columns ASSIGNING <ls_column>.
      DATA(lv_head) = <ls_column>-r_column->get_long_text( ).
      IF lv_head IS INITIAL OR lines( FILTER #( lt_heads WHERE table_line = lv_head ) ) < 2.
        CONTINUE.
      ENDIF.
      <ls_column>-r_column->set_long_text( CONV #( |{ <ls_column>-columnname }: { lv_head }| ) ).
      <ls_column>-r_column->set_medium_text( CONV #( <ls_column>-columnname ) ).
      <ls_column>-r_column->set_short_text( CONV #( <ls_column>-columnname ) ).
    ENDLOOP.
  ENDMETHOD.


  METHOD set_column.
    DATA(lo_column) = CAST cl_salv_column_table( io_columns->get_column( iv_name ) ).
    lo_column->set_visible( abap_true ).
    lo_column->set_long_text( CONV #( iv_text ) ).
    lo_column->set_medium_text( CONV #( iv_text ) ).
    lo_column->set_short_text( CONV #( iv_text ) ).
    IF iv_amount = abap_true.
      lo_column->set_currency( mv_waers ).
    ENDIF.
    IF iv_hotspot = abap_true.
      lo_column->set_cell_type( if_salv_c_cell_type=>hotspot ).
    ENDIF.
    cv_pos = cv_pos + 1.
    io_columns->set_column_position( columnname = iv_name position = cv_pos ).
  ENDMETHOD.


  METHOD on_link_click.
    " Display the FI document (FB03)
    DATA: lv_belnr TYPE belnr_d,
          lv_gjahr TYPE gjahr.

    IF column <> 'FI_DOCNR'.
      RETURN.
    ENDIF.

    lv_gjahr = p_ryear.
    CASE mv_level.
      WHEN /ccbji/cl_supfee_data=>gc_level-audit.
        READ TABLE mt_audit ASSIGNING FIELD-SYMBOL(<ls_audit>) INDEX row.
        IF sy-subrc <> 0.
          RETURN.
        ENDIF.
        lv_belnr = <ls_audit>-fi_docnr.
        " Fiscal year of the document (GH originals can be in another year)
        READ TABLE mt_row ASSIGNING FIELD-SYMBOL(<ls_row>)
          WITH KEY blart = <ls_audit>-blart fi_docnr = <ls_audit>-fi_docnr.
        IF sy-subrc = 0 AND <ls_row>-gjahr IS NOT INITIAL.
          lv_gjahr = <ls_row>-gjahr.
        ENDIF.
      WHEN OTHERS.
        READ TABLE mt_result ASSIGNING FIELD-SYMBOL(<ls_res>) INDEX row.
        IF sy-subrc <> 0.
          RETURN.
        ENDIF.
        lv_belnr = <ls_res>-fi_docnr.
        IF <ls_res>-ryear IS NOT INITIAL.
          lv_gjahr = <ls_res>-ryear.
        ENDIF.
    ENDCASE.

    IF lv_belnr IS INITIAL.
      RETURN.
    ENDIF.

    SET PARAMETER ID 'BLN' FIELD lv_belnr.
    SET PARAMETER ID 'BUK' FIELD p_bukrs.
    SET PARAMETER ID 'GJR' FIELD lv_gjahr.
    CALL TRANSACTION gc_tcode_fb03 WITH AUTHORITY-CHECK AND SKIP FIRST SCREEN.
  ENDMETHOD.


  METHOD rule_text.
    " Calculation rule texts = BW text symbols. Kept in a table of strings,
    " so all list rows share the same seven texts
    STATICS st_rule TYPE tt_text.
    IF iv_rule IS INITIAL.
      RETURN.
    ENDIF.
    READ TABLE st_rule ASSIGNING FIELD-SYMBOL(<ls_rule>) WITH TABLE KEY id = iv_rule.
    IF sy-subrc <> 0.
      INSERT VALUE #( id   = iv_rule
                      text = SWITCH string( iv_rule
                               WHEN '026' THEN TEXT-026     " FI-GL
                               WHEN '027' THEN TEXT-027     " RPP Category-GL
                               WHEN '028' THEN TEXT-028     " BAC & Channel
                               WHEN '029' THEN TEXT-029     " Channel
                               WHEN '030' THEN TEXT-030     " COPA-GL
                               WHEN '048' THEN TEXT-048     " FI-GL-CC
                               WHEN '049' THEN TEXT-049 ) ) " COPA-GL-CC
             INTO TABLE st_rule ASSIGNING <ls_rule>.
    ENDIF.
    rv_text = <ls_rule>-text.
  ENDMETHOD.


  METHOD text_of.
    IF iv_id IS INITIAL.
      RETURN.
    ENDIF.
    READ TABLE it_text ASSIGNING FIELD-SYMBOL(<ls_text>) WITH TABLE KEY id = iv_id.
    IF sy-subrc = 0.
      rv_text = <ls_text>-text.
    ENDIF.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
AT SELECTION-SCREEN.
*----------------------------------------------------------------------*
  lcl_app=>validate( ).

*----------------------------------------------------------------------*
AT SELECTION-SCREEN ON VALUE-REQUEST FOR s_blart-low.
*----------------------------------------------------------------------*
  lcl_app=>f4_blart( ).

*----------------------------------------------------------------------*
START-OF-SELECTION.
*----------------------------------------------------------------------*
  NEW lcl_app( )->run( ).
