*&---------------------------------------------------------------------*
*& Class  ZCL_OVL_MIX_UTIL            Package ZOVL_MIX
*&---------------------------------------------------------------------*
*& Shared helper for the 4 code-based OData V2 services used by CPI for
*& the OVL <-> M1xchange (TReDS) integration:
*&   ZOVL_MIX_VENDET_SRV   Vendor Details Pull
*&   ZOVL_MIX_VENONB_SRV   Vendor Onboarding / Bank Mapping
*&   ZOVL_MIX_INVINI_SRV   Invoice Initiation (Factoring Unit creation)
*&   ZOVL_MIX_INVSTAT_SRV  Invoice Status Query
*&
*& - MPC helpers : add_prop / add_set (no SEGW, model built in code)
*& - DPC helpers : $filter -> ranges, $top/$skip, error raise, log,
*&                 vendor master read (LFA1/ADR6/ADR2/KNVK/LFBK),
*&                 net due date, DD-MM-YYYY formatting.
*&---------------------------------------------------------------------*
CLASS zcl_ovl_mix_util DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    "--- Settings (adjust here only) -----------------------------------
    CONSTANTS gc_bukrs          TYPE bukrs VALUE 'OVL'.               " OVL company code
    CONSTANTS gc_bank_country   TYPE banks VALUE 'IN'.
    CONSTANTS gc_currency       TYPE waers VALUE 'INR'.               " TReDS = INR only
    CONSTANTS gc_product_type   TYPE string VALUE 'Reverse Factoring'.
    CONSTANTS gc_payment_method TYPE string VALUE 'Discounting'.      " or 'Direct Payment'

    "--- Interface ids written to ZOVL_MIX_LOG ------------------------
    CONSTANTS: BEGIN OF gc_if,
                 vendet  TYPE c LENGTH 10 VALUE 'VENDET',
                 venonb  TYPE c LENGTH 10 VALUE 'VENONB',
                 invini  TYPE c LENGTH 10 VALUE 'INVINI',
                 invstat TYPE c LENGTH 10 VALUE 'INVSTAT',
               END OF gc_if.

    "--- Vendor master snapshot used by Onboarding + Invoice Initiation
    TYPES: BEGIN OF ty_vendor,
             lifnr        TYPE lifnr,
             name1        TYPE c LENGTH 35,
             pan          TYPE c LENGTH 10,
             gstn         TYPE c LENGTH 18,
             contact_name TYPE c LENGTH 80,
             designation  TYPE c LENGTH 40,
             email        TYPE c LENGTH 241,
             phone        TYPE c LENGTH 30,
             bank_account TYPE c LENGTH 40,
             ifsc         TYPE c LENGTH 15,
           END OF ty_vendor.
    TYPES ty_t_vendor TYPE SORTED TABLE OF ty_vendor WITH UNIQUE KEY lifnr.
    TYPES ty_t_lifnr  TYPE SORTED TABLE OF lifnr WITH UNIQUE KEY table_line.
    TYPES ty_r_lifnr  TYPE RANGE OF lifnr.

    "=== MPC helpers ===================================================
    CLASS-METHODS add_prop
      IMPORTING io_et   TYPE REF TO /iwbep/if_mgw_odata_entity_typ
                iv_name TYPE csequence            " OData property name (as in PDF JSON)
                iv_abap TYPE csequence            " ABAP field name in TS_ structure
                iv_len  TYPE i
                iv_key  TYPE abap_bool DEFAULT abap_false
                iv_null TYPE abap_bool DEFAULT abap_true.

    CLASS-METHODS add_set
      IMPORTING io_et        TYPE REF TO /iwbep/if_mgw_odata_entity_typ
                iv_name      TYPE csequence
                iv_creatable TYPE abap_bool.

    "=== DPC helpers ===================================================
    CLASS-METHODS sel
      IMPORTING io_req        TYPE REF TO /iwbep/if_mgw_req_entityset
                iv_property   TYPE csequence      " ABAP field name, upper case
      RETURNING VALUE(rt_sel) TYPE /iwbep/t_cod_select_options.

    CLASS-METHODS lifnr_range
      IMPORTING io_req          TYPE REF TO /iwbep/if_mgw_req_entityset
                iv_property     TYPE csequence
      RETURNING VALUE(rt_range) TYPE ty_r_lifnr.

    CLASS-METHODS apply_paging
      IMPORTING is_paging TYPE /iwbep/s_mgw_paging
      CHANGING  ct_data   TYPE STANDARD TABLE.

    CLASS-METHODS raise_error
      IMPORTING iv_text TYPE csequence
      RAISING   /iwbep/cx_mgw_busi_exception.

    CLASS-METHODS log
      IMPORTING iv_interface  TYPE csequence
                iv_entity_set TYPE csequence
                iv_obj_key    TYPE csequence
                iv_status     TYPE csequence OPTIONAL
                iv_err_code   TYPE csequence OPTIONAL
                iv_message    TYPE csequence OPTIONAL
                is_data       TYPE any.

    CLASS-METHODS get_vendors
      IMPORTING it_lifnr          TYPE ty_t_lifnr
      RETURNING VALUE(rt_vendors) TYPE ty_t_vendor.

    CLASS-METHODS missing_fields      " onboarding mandatory check
      IMPORTING is_vendor         TYPE ty_vendor
      RETURNING VALUE(rv_missing) TYPE string.

    CLASS-METHODS net_due_date
      IMPORTING iv_zfbdt      TYPE dzfbdt
                iv_zbd1t      TYPE dzbd1t
                iv_zbd2t      TYPE dzbd2t
                iv_zbd3t      TYPE dzbd3t
      RETURNING VALUE(rv_due) TYPE d.

    CLASS-METHODS date_out            " YYYYMMDD -> DD-MM-YYYY
      IMPORTING iv_date        TYPE d
                iv_sep         TYPE c DEFAULT '-'
      RETURNING VALUE(rv_date) TYPE string.

    CLASS-METHODS is_final_status     " FU lifecycle finished -> stop polling
      IMPORTING iv_status       TYPE csequence
                iv_code         TYPE csequence
      RETURNING VALUE(rv_final) TYPE abap_bool.
ENDCLASS.



CLASS zcl_ovl_mix_util IMPLEMENTATION.

  METHOD add_prop.
    DATA(lo_prop) = io_et->create_property( iv_property_name  = CONV #( iv_name )
                                            iv_abap_fieldname = CONV #( iv_abap ) ).
    IF iv_key = abap_true.
      lo_prop->set_is_key( ).
    ENDIF.
    lo_prop->set_type_edm_string( ).
    lo_prop->set_maxlength( iv_max_length = iv_len ).
    lo_prop->set_nullable( COND #( WHEN iv_key = abap_true THEN abap_false ELSE iv_null ) ).
    lo_prop->set_creatable( abap_true ).
    lo_prop->set_updatable( abap_true ).
    lo_prop->set_filterable( abap_true ).
  ENDMETHOD.


  METHOD add_set.
    DATA(lo_set) = io_et->create_entity_set( CONV #( iv_name ) ).
    lo_set->set_creatable( iv_creatable ).
    lo_set->set_updatable( abap_false ).
    lo_set->set_deletable( abap_false ).
    lo_set->set_pageable( abap_true ).
    lo_set->set_addressable( abap_true ).
  ENDMETHOD.


  METHOD sel.
    CHECK io_req IS BOUND.
    DATA(lt_filter) = io_req->get_filter( )->get_filter_select_options( ).
    READ TABLE lt_filter INTO DATA(ls_filter) WITH KEY property = iv_property.
    IF sy-subrc = 0.
      rt_sel = ls_filter-select_options.
    ENDIF.
  ENDMETHOD.


  METHOD lifnr_range.
    rt_range = CORRESPONDING #( sel( io_req = io_req iv_property = iv_property ) ).
    LOOP AT rt_range ASSIGNING FIELD-SYMBOL(<ls_r>).
      <ls_r>-low = |{ <ls_r>-low ALPHA = IN }|.
      IF <ls_r>-high IS NOT INITIAL.
        <ls_r>-high = |{ <ls_r>-high ALPHA = IN }|.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.


  METHOD apply_paging.
    DATA lv_from TYPE i.
    IF is_paging-skip > 0.
      IF is_paging-skip >= lines( ct_data ).
        CLEAR ct_data.
      ELSE.
        DELETE ct_data FROM 1 TO is_paging-skip.
      ENDIF.
    ENDIF.
    IF is_paging-top > 0 AND lines( ct_data ) > is_paging-top.
      lv_from = is_paging-top + 1.
      DELETE ct_data FROM lv_from.
    ENDIF.
  ENDMETHOD.


  METHOD raise_error.
    DATA lv_msg TYPE bapi_msg.
    lv_msg = iv_text.
    RAISE EXCEPTION TYPE /iwbep/cx_mgw_busi_exception
      EXPORTING
        textid  = /iwbep/cx_mgw_busi_exception=>business_error
        message = lv_msg.
  ENDMETHOD.


  METHOD log.
    DATA ls_log TYPE zovl_mix_log.
    TRY.
        ls_log-log_id = cl_system_uuid=>create_uuid_c32_static( ).
      CATCH cx_uuid_error.
        RETURN.
    ENDTRY.
    ls_log-interface  = iv_interface.
    ls_log-entity_set = iv_entity_set.
    ls_log-obj_key    = iv_obj_key.
    ls_log-status     = iv_status.
    ls_log-err_code   = iv_err_code.
    ls_log-message    = iv_message.
    ls_log-payload    = /ui2/cl_json=>serialize( data = is_data ).
    ls_log-ernam      = sy-uname.
    ls_log-erdat      = sy-datum.
    ls_log-erzet      = sy-uzeit.
    INSERT zovl_mix_log FROM @ls_log.
  ENDMETHOD.


  METHOD get_vendors.
    CHECK it_lifnr IS NOT INITIAL.

    "--- General data: PAN (J_1IPANNO) / GSTIN (STCD3) / address no.
    SELECT lifnr, name1, j_1ipanno, stcd3, adrnr, telf1
      FROM lfa1
      FOR ALL ENTRIES IN @it_lifnr
      WHERE lifnr = @it_lifnr-table_line
      INTO TABLE @DATA(lt_lfa1).
    CHECK lt_lfa1 IS NOT INITIAL.

    "--- Default e-mail / phone of the vendor address
    SELECT addrnumber, smtp_addr
      FROM adr6
      FOR ALL ENTRIES IN @lt_lfa1
      WHERE addrnumber = @lt_lfa1-adrnr
        AND flgdefault = @abap_true
      INTO TABLE @DATA(lt_adr6).
    SORT lt_adr6 BY addrnumber.

    SELECT addrnumber, tel_number
      FROM adr2
      FOR ALL ENTRIES IN @lt_lfa1
      WHERE addrnumber = @lt_lfa1-adrnr
        AND flgdefault = @abap_true
      INTO TABLE @DATA(lt_adr2).
    SORT lt_adr2 BY addrnumber.

    "--- Contact person + designation text (KNVK / TPFKT)
    SELECT k~lifnr, k~parnr, k~namev, k~name1, t~vtext
      FROM knvk AS k
      LEFT OUTER JOIN tpfkt AS t
        ON  t~pafkt = k~pafkt
        AND t~spras = @sy-langu
      FOR ALL ENTRIES IN @lt_lfa1
      WHERE k~lifnr = @lt_lfa1-lifnr
      INTO TABLE @DATA(lt_knvk).
    SORT lt_knvk BY lifnr parnr.

    "--- Bank: Indian bank key (BANKL) holds the IFSC.
    "    Accounts longer than 18 digits continue in BKREF.
    SELECT lifnr, banks, bankl, bankn, bkref
      FROM lfbk
      FOR ALL ENTRIES IN @lt_lfa1
      WHERE lifnr = @lt_lfa1-lifnr
      INTO TABLE @DATA(lt_lfbk).
    SORT lt_lfbk BY lifnr banks bankl bankn.

    LOOP AT lt_lfa1 INTO DATA(ls_lfa1).
      DATA(ls_v) = VALUE ty_vendor( lifnr = ls_lfa1-lifnr
                                    name1 = ls_lfa1-name1
                                    pan   = ls_lfa1-j_1ipanno
                                    gstn  = ls_lfa1-stcd3 ).

      READ TABLE lt_adr6 INTO DATA(ls_adr6) WITH KEY addrnumber = ls_lfa1-adrnr BINARY SEARCH.
      IF sy-subrc = 0.
        ls_v-email = ls_adr6-smtp_addr.
      ENDIF.

      READ TABLE lt_adr2 INTO DATA(ls_adr2) WITH KEY addrnumber = ls_lfa1-adrnr BINARY SEARCH.
      ls_v-phone = COND #( WHEN sy-subrc = 0 THEN ls_adr2-tel_number ELSE ls_lfa1-telf1 ).
      CONDENSE ls_v-phone NO-GAPS.

      READ TABLE lt_knvk INTO DATA(ls_knvk) WITH KEY lifnr = ls_lfa1-lifnr BINARY SEARCH.
      IF sy-subrc = 0.
        ls_v-contact_name = condense( |{ ls_knvk-namev } { ls_knvk-name1 }| ).
        ls_v-designation  = ls_knvk-vtext.
      ELSE.
        ls_v-contact_name = ls_lfa1-name1.
      ENDIF.

      READ TABLE lt_lfbk INTO DATA(ls_lfbk) WITH KEY lifnr = ls_lfa1-lifnr
                                                     banks = gc_bank_country BINARY SEARCH.
      IF sy-subrc <> 0.
        READ TABLE lt_lfbk INTO ls_lfbk WITH KEY lifnr = ls_lfa1-lifnr BINARY SEARCH.
      ENDIF.
      IF sy-subrc = 0.
        ls_v-bank_account = condense( |{ ls_lfbk-bankn }{ ls_lfbk-bkref }| ).
        ls_v-ifsc         = ls_lfbk-bankl.
      ENDIF.

      INSERT ls_v INTO TABLE rt_vendors.
      CLEAR: ls_adr6, ls_adr2, ls_knvk, ls_lfbk.
    ENDLOOP.
  ENDMETHOD.


  METHOD missing_fields.
    " Mandatory per M1xchange PDF section 4.2
    DATA lt_miss TYPE string_table.
    IF is_vendor-pan          IS INITIAL. APPEND `PAN`          TO lt_miss. ENDIF.
    IF is_vendor-gstn         IS INITIAL. APPEND `GSTN`         TO lt_miss. ENDIF.
    IF is_vendor-contact_name IS INITIAL. APPEND `Contact_Name` TO lt_miss. ENDIF.
    IF is_vendor-email        IS INITIAL. APPEND `Email`        TO lt_miss. ENDIF.
    IF is_vendor-phone        IS INITIAL. APPEND `Phone`        TO lt_miss. ENDIF.
    IF is_vendor-bank_account IS INITIAL. APPEND `Bank_Account` TO lt_miss. ENDIF.
    IF is_vendor-ifsc         IS INITIAL. APPEND `IFSC`         TO lt_miss. ENDIF.
    rv_missing = concat_lines_of( table = lt_miss sep = `,` ).
  ENDMETHOD.


  METHOD net_due_date.
    rv_due = iv_zfbdt.
    IF iv_zbd3t > 0.
      rv_due = iv_zfbdt + iv_zbd3t.
    ELSEIF iv_zbd2t > 0.
      rv_due = iv_zfbdt + iv_zbd2t.
    ELSEIF iv_zbd1t > 0.
      rv_due = iv_zfbdt + iv_zbd1t.
    ENDIF.
  ENDMETHOD.


  METHOD date_out.
    IF iv_date IS INITIAL OR iv_date = '00000000'.
      RETURN.
    ENDIF.
    rv_date = |{ iv_date+6(2) }{ iv_sep }{ iv_date+4(2) }{ iv_sep }{ iv_date(4) }|.
  ENDMETHOD.


  METHOD is_final_status.
    " PDF section 8 - statuses after which the FU no longer changes
    DATA(lv_s) = to_upper( condense( iv_status ) ).
    DATA(lv_c) = to_upper( condense( iv_code ) ).
    DATA(lt_final) = VALUE string_table(
      ( `SETTLED` ) ( `CLOSED_BID` ) ( `SETTLED OUTSIDE TREDS` ) ( `DEFAULT` )
      ( `FUNDED` ) ( `DIRECT_PAYMENT_SETTLED` ) ( `UNFINANCED_SETTLED` )
      ( `EXPIRED` ) ( `BID_EXPIRED` ) ( `DISCARD` ) ).
    rv_final = xsdbool( line_exists( lt_final[ table_line = lv_s ] )
                     OR line_exists( lt_final[ table_line = lv_c ] ) ).
  ENDMETHOD.

ENDCLASS.
