*&---------------------------------------------------------------------*
*& Class  ZCL_OVL_MIX_INVSTAT_MPC     Package ZOVL_MIX
*&---------------------------------------------------------------------*
*& Model Provider - code based (no SEGW)       Service ZOVL_MIX_INVSTAT_SRV
*& M1xchange API : Invoice Status Query (getTransactionDetails, PDF sec.6)
*&
*& Entity sets
*&   InvStatusQuerySet   GET   Factoring Units still open -> CPI builds
*&                             {"Flag_Search":"FU","Factoring_Units":[...],
*&                              "Invoice_Numbers":[],"Internal_Reference_Numbers":[]}
*&                             (Vendor_Id, Last_Status = SAP-only info)
*&   InvStatusResultSet  POST  CPI writes back one row per
*&                             Factoring_Units[].Invoices[] (FU fields repeated)
*&---------------------------------------------------------------------*
CLASS zcl_ovl_mix_invstat_mpc DEFINITION
  PUBLIC
  INHERITING FROM /iwbep/cl_mgw_push_abs_model
  CREATE PUBLIC.

  PUBLIC SECTION.
    TYPES: BEGIN OF ts_status_query,
             factor_name TYPE c LENGTH 30,
             flag_search TYPE c LENGTH 3,
             vendor_id   TYPE c LENGTH 10,
             last_status TYPE c LENGTH 60,
           END OF ts_status_query,
           tt_status_query TYPE STANDARD TABLE OF ts_status_query WITH DEFAULT KEY.

    TYPES: BEGIN OF ts_status_result,
             factor_name       TYPE c LENGTH 30,
             invoice_number    TYPE c LENGTH 30,
             vendor_id         TYPE c LENGTH 20,
             status            TYPE c LENGTH 60,
             statuscode        TYPE c LENGTH 40,
             due_date          TYPE c LENGTH 10,
             approvedamt       TYPE c LENGTH 20,
             invoice_amount    TYPE c LENGTH 20,
             invoice_date      TYPE c LENGTH 10,
             approved_amount   TYPE c LENGTH 20,
             grn_date          TYPE c LENGTH 10,
             m1x_timestamp     TYPE c LENGTH 30,
             error_code        TYPE c LENGTH 20,
             error_description TYPE c LENGTH 255,
           END OF ts_status_result.

    METHODS define            REDEFINITION.
    METHODS get_last_modified REDEFINITION.
ENDCLASS.



CLASS zcl_ovl_mix_invstat_mpc IMPLEMENTATION.

  METHOD define.
    DATA lo_et TYPE REF TO /iwbep/if_mgw_odata_entity_typ.

    "=== InvStatusQuery (read = request to M1xchange) =================
    lo_et = model->create_entity_type( iv_entity_type_name = 'InvStatusQuery' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Factor_Name' iv_abap = 'FACTOR_NAME' iv_len = 30 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Flag_Search' iv_abap = 'FLAG_SEARCH' iv_len = 3  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Id'   iv_abap = 'VENDOR_ID'   iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Last_Status' iv_abap = 'LAST_STATUS' iv_len = 60 ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_INVSTAT_MPC=>TS_STATUS_QUERY' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'InvStatusQuerySet' iv_creatable = abap_false ).

    "=== InvStatusResult (write-back = response from M1xchange) =======
    lo_et = model->create_entity_type( iv_entity_type_name = 'InvStatusResult' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Factor_Name'       iv_abap = 'FACTOR_NAME'       iv_len = 30 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Invoice_Number'    iv_abap = 'INVOICE_NUMBER'    iv_len = 30 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_ID'         iv_abap = 'VENDOR_ID'         iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Status'            iv_abap = 'STATUS'            iv_len = 60 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'StatusCode'        iv_abap = 'STATUSCODE'        iv_len = 40 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Due_Date'          iv_abap = 'DUE_DATE'          iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'ApprovedAmt'       iv_abap = 'APPROVEDAMT'       iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Invoice_Amount'    iv_abap = 'INVOICE_AMOUNT'    iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Invoice_Date'      iv_abap = 'INVOICE_DATE'      iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Approved_Amount'   iv_abap = 'APPROVED_AMOUNT'   iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'GRN_Date'          iv_abap = 'GRN_DATE'          iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Timestamp'         iv_abap = 'M1X_TIMESTAMP'     iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Error_Code'        iv_abap = 'ERROR_CODE'        iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Error_Description' iv_abap = 'ERROR_DESCRIPTION' iv_len = 255 ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_INVSTAT_MPC=>TS_STATUS_RESULT' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'InvStatusResultSet' iv_creatable = abap_true ).
  ENDMETHOD.


  METHOD get_last_modified.
    CONSTANTS lc_changed TYPE timestamp VALUE '20261130120000'.
    rv_last_modified = super->get_last_modified( ).
    IF rv_last_modified < lc_changed.
      rv_last_modified = lc_changed.
    ENDIF.
  ENDMETHOD.

ENDCLASS.
