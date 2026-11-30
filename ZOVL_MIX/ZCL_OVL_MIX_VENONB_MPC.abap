*&---------------------------------------------------------------------*
*& Class  ZCL_OVL_MIX_VENONB_MPC      Package ZOVL_MIX
*&---------------------------------------------------------------------*
*& Model Provider - code based (no SEGW)       Service ZOVL_MIX_VENONB_SRV
*& M1xchange API : Vendor Onboarding / Bank Mapping (onboardVendor, PDF sec.4)
*&
*& Entity sets
*&   VendorOnboardSet      GET   CPI reads the request array (13 PDF fields
*&                               + Data_Check, which is SAP-only - do not send)
*&   VendorOnboardStatSet  POST  CPI writes back the response array (10 fields)
*& Property names = JSON names in the PDF.
*&---------------------------------------------------------------------*
CLASS zcl_ovl_mix_venonb_mpc DEFINITION
  PUBLIC
  INHERITING FROM /iwbep/cl_mgw_push_abs_model
  CREATE PUBLIC.

  PUBLIC SECTION.
    TYPES: BEGIN OF ts_onboard,
             vendor_id                  TYPE c LENGTH 10,
             vendor_pan                 TYPE c LENGTH 10,
             vendor_gstn                TYPE c LENGTH 18,
             vendor_contact_name        TYPE c LENGTH 80,
             vendor_contact_email       TYPE c LENGTH 241,
             vendor_contact_phone       TYPE c LENGTH 30,
             vendor_contact_designation TYPE c LENGTH 40,
             vendor_bank_account_no     TYPE c LENGTH 40,
             vendor_ifsc                TYPE c LENGTH 15,
             data_mismatch_consent      TYPE c LENGTH 10,
             buyer_pan                  TYPE c LENGTH 10,
             buyer_gstn                 TYPE c LENGTH 18,
             payment_method             TYPE c LENGTH 30,
             data_check                 TYPE c LENGTH 255,
           END OF ts_onboard,
           tt_onboard TYPE STANDARD TABLE OF ts_onboard WITH DEFAULT KEY.

    TYPES: BEGIN OF ts_onboard_stat,
             vendor_id              TYPE c LENGTH 10,
             seller_id              TYPE c LENGTH 20,
             vendor_pan             TYPE c LENGTH 10,
             vendor_gstn            TYPE c LENGTH 18,
             vendor_contact_name    TYPE c LENGTH 80,
             vendor_bank_account_no TYPE c LENGTH 40,
             vendor_ifsc            TYPE c LENGTH 15,
             status                 TYPE c LENGTH 10,
             message                TYPE c LENGTH 255,
             error_code             TYPE c LENGTH 20,
           END OF ts_onboard_stat.

    METHODS define            REDEFINITION.
    METHODS get_last_modified REDEFINITION.
ENDCLASS.



CLASS zcl_ovl_mix_venonb_mpc IMPLEMENTATION.

  METHOD define.
    DATA lo_et TYPE REF TO /iwbep/if_mgw_odata_entity_typ.

    "=== VendorOnboard (read = request to M1xchange) ==================
    lo_et = model->create_entity_type( iv_entity_type_name = 'VendorOnboard' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Id'                  iv_abap = 'VENDOR_ID'                  iv_len = 10 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_PAN'                 iv_abap = 'VENDOR_PAN'                 iv_len = 10  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_GSTN'                iv_abap = 'VENDOR_GSTN'                iv_len = 18  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Contact_Name'        iv_abap = 'VENDOR_CONTACT_NAME'        iv_len = 80  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Contact_Email'       iv_abap = 'VENDOR_CONTACT_EMAIL'       iv_len = 241 iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Contact_Phone'       iv_abap = 'VENDOR_CONTACT_PHONE'       iv_len = 30  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Contact_Designation' iv_abap = 'VENDOR_CONTACT_DESIGNATION' iv_len = 40 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Bank_Account_No'     iv_abap = 'VENDOR_BANK_ACCOUNT_NO'     iv_len = 40  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_IFSC'                iv_abap = 'VENDOR_IFSC'                iv_len = 15  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Data_Mismatch_Consent'      iv_abap = 'DATA_MISMATCH_CONSENT'      iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Buyer_PAN'                  iv_abap = 'BUYER_PAN'                  iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Buyer_GSTN'                 iv_abap = 'BUYER_GSTN'                 iv_len = 18 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Payment_Method'             iv_abap = 'PAYMENT_METHOD'             iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Data_Check'                 iv_abap = 'DATA_CHECK'                 iv_len = 255 ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_VENONB_MPC=>TS_ONBOARD' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'VendorOnboardSet' iv_creatable = abap_false ).

    "=== VendorOnboardStat (write-back = response from M1xchange) =====
    lo_et = model->create_entity_type( iv_entity_type_name = 'VendorOnboardStat' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Id'              iv_abap = 'VENDOR_ID'              iv_len = 10 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Seller_Id'              iv_abap = 'SELLER_ID'              iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_PAN'             iv_abap = 'VENDOR_PAN'             iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_GSTN'            iv_abap = 'VENDOR_GSTN'            iv_len = 18 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Contact_Name'    iv_abap = 'VENDOR_CONTACT_NAME'    iv_len = 80 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Bank_Account_No' iv_abap = 'VENDOR_BANK_ACCOUNT_NO' iv_len = 40 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_IFSC'            iv_abap = 'VENDOR_IFSC'            iv_len = 15 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Status'                 iv_abap = 'STATUS'                 iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Message'                iv_abap = 'MESSAGE'                iv_len = 255 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Error_Code'             iv_abap = 'ERROR_CODE'             iv_len = 20 ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_VENONB_MPC=>TS_ONBOARD_STAT' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'VendorOnboardStatSet' iv_creatable = abap_true ).
  ENDMETHOD.


  METHOD get_last_modified.
    CONSTANTS lc_changed TYPE timestamp VALUE '20261130120000'.
    rv_last_modified = super->get_last_modified( ).
    IF rv_last_modified < lc_changed.
      rv_last_modified = lc_changed.
    ENDIF.
  ENDMETHOD.

ENDCLASS.
