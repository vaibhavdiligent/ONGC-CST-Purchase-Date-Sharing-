*&---------------------------------------------------------------------*
*& Class  ZCL_OVL_MIX_INVINI_MPC      Package ZOVL_MIX
*&---------------------------------------------------------------------*
*& Model Provider - code based (no SEGW)       Service ZOVL_MIX_INVINI_SRV
*& M1xchange API : Invoice Initiation (createAndAuthorizeFactor, PDF sec.5)
*&
*& Entity sets
*&   InvoiceInitSet        GET   one row per invoice. CPI groups rows by
*&                               FU_Group -> one Factoring Unit JSON:
*&                               header fields once + "Invoices":[...]
*&                               (FU_Group, Company_Code = SAP-only, do not send;
*&                                PO_PI_Number / GRN_SRN_* -> "PO/PI_Number",
*&                                "GRN/SRN_Number", "GRN/SRN_Date" in JSON)
*&   FactoringUnitStatSet  POST  CPI writes back the FU result once per
*&                               invoice of that FU (adds Company_Code +
*&                               Internal_Reference_Number from the request)
*&---------------------------------------------------------------------*
CLASS zcl_ovl_mix_invini_mpc DEFINITION
  PUBLIC
  INHERITING FROM /iwbep/cl_mgw_push_abs_model
  CREATE PUBLIC.

  PUBLIC SECTION.
    TYPES: BEGIN OF ts_inv_init,
             company_code               TYPE c LENGTH 4,
             internal_reference_number  TYPE c LENGTH 14,
             fu_group                   TYPE c LENGTH 40,
             vendor_id                  TYPE c LENGTH 10,
             seller_id                  TYPE c LENGTH 20,
             product_type               TYPE c LENGTH 40,
             due_date                   TYPE c LENGTH 10,
             commodity_type             TYPE c LENGTH 10,
             commodity                  TYPE c LENGTH 60,
             delivery_unit              TYPE c LENGTH 40,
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
             invoice_number             TYPE c LENGTH 30,
             invoice_amount             TYPE c LENGTH 20,
             invoice_date               TYPE c LENGTH 10,
             approved_amount            TYPE c LENGTH 20,
             po_pi_number               TYPE c LENGTH 20,
             grn_srn_number             TYPE c LENGTH 20,
             grn_srn_date               TYPE c LENGTH 10,
           END OF ts_inv_init,
           tt_inv_init TYPE STANDARD TABLE OF ts_inv_init WITH DEFAULT KEY.

    TYPES: BEGIN OF ts_fu_stat,
             company_code              TYPE c LENGTH 4,
             internal_reference_number TYPE c LENGTH 14,
             invoice_number            TYPE c LENGTH 30,
             vendor_id                 TYPE c LENGTH 10,
             factor_name               TYPE c LENGTH 30,
             unique_reference_id       TYPE c LENGTH 30,
             success                   TYPE c LENGTH 5,
             error_code                TYPE c LENGTH 20,
             error_description         TYPE c LENGTH 255,
             factor_id                 TYPE c LENGTH 30,
           END OF ts_fu_stat.

    METHODS define            REDEFINITION.
    METHODS get_last_modified REDEFINITION.
ENDCLASS.



CLASS zcl_ovl_mix_invini_mpc IMPLEMENTATION.

  METHOD define.
    DATA lo_et TYPE REF TO /iwbep/if_mgw_odata_entity_typ.

    "=== InvoiceInit (read = request to M1xchange) ====================
    lo_et = model->create_entity_type( iv_entity_type_name = 'InvoiceInit' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Company_Code'               iv_abap = 'COMPANY_CODE'               iv_len = 4  iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Internal_Reference_Number'  iv_abap = 'INTERNAL_REFERENCE_NUMBER'  iv_len = 14 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'FU_Group'                   iv_abap = 'FU_GROUP'                   iv_len = 40 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Id'                  iv_abap = 'VENDOR_ID'                  iv_len = 10  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Seller_Id'                  iv_abap = 'SELLER_ID'                  iv_len = 20  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Product_Type'               iv_abap = 'PRODUCT_TYPE'               iv_len = 40  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Due_Date'                   iv_abap = 'DUE_DATE'                   iv_len = 10  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Commodity_Type'             iv_abap = 'COMMODITY_TYPE'             iv_len = 10  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Commodity'                  iv_abap = 'COMMODITY'                  iv_len = 60  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Delivery_Unit'              iv_abap = 'DELIVERY_UNIT'              iv_len = 40 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_PAN'                 iv_abap = 'VENDOR_PAN'                 iv_len = 10  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_GSTN'                iv_abap = 'VENDOR_GSTN'                iv_len = 18 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Contact_Name'        iv_abap = 'VENDOR_CONTACT_NAME'        iv_len = 80  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Contact_Email'       iv_abap = 'VENDOR_CONTACT_EMAIL'       iv_len = 241 iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Contact_Phone'       iv_abap = 'VENDOR_CONTACT_PHONE'       iv_len = 30  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Contact_Designation' iv_abap = 'VENDOR_CONTACT_DESIGNATION' iv_len = 40 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Bank_Account_No'     iv_abap = 'VENDOR_BANK_ACCOUNT_NO'     iv_len = 40 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_IFSC'                iv_abap = 'VENDOR_IFSC'                iv_len = 15 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Data_Mismatch_Consent'      iv_abap = 'DATA_MISMATCH_CONSENT'      iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Buyer_PAN'                  iv_abap = 'BUYER_PAN'                  iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Buyer_GSTN'                 iv_abap = 'BUYER_GSTN'                 iv_len = 18 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Payment_Method'             iv_abap = 'PAYMENT_METHOD'             iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Invoice_Number'             iv_abap = 'INVOICE_NUMBER'             iv_len = 30  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Invoice_Amount'             iv_abap = 'INVOICE_AMOUNT'             iv_len = 20  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Invoice_Date'               iv_abap = 'INVOICE_DATE'               iv_len = 10  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Approved_Amount'            iv_abap = 'APPROVED_AMOUNT'            iv_len = 20  iv_null = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'PO_PI_Number'               iv_abap = 'PO_PI_NUMBER'               iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'GRN_SRN_Number'             iv_abap = 'GRN_SRN_NUMBER'             iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'GRN_SRN_Date'               iv_abap = 'GRN_SRN_DATE'               iv_len = 10 ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_INVINI_MPC=>TS_INV_INIT' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'InvoiceInitSet' iv_creatable = abap_false ).

    "=== FactoringUnitStat (write-back = response from M1xchange) =====
    lo_et = model->create_entity_type( iv_entity_type_name = 'FactoringUnitStat' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Company_Code'              iv_abap = 'COMPANY_CODE'              iv_len = 4  iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Internal_Reference_Number' iv_abap = 'INTERNAL_REFERENCE_NUMBER' iv_len = 14 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Invoice_Number'            iv_abap = 'INVOICE_NUMBER'            iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Vendor_Id'                 iv_abap = 'VENDOR_ID'                 iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Factor_Name'               iv_abap = 'FACTOR_NAME'               iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Unique_Reference_Id'       iv_abap = 'UNIQUE_REFERENCE_ID'       iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'success'                   iv_abap = 'SUCCESS'                   iv_len = 5 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Error_Code'                iv_abap = 'ERROR_CODE'                iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'Error_Description'         iv_abap = 'ERROR_DESCRIPTION'         iv_len = 255 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'FactorId'                  iv_abap = 'FACTOR_ID'                 iv_len = 30 ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_INVINI_MPC=>TS_FU_STAT' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'FactoringUnitStatSet' iv_creatable = abap_true ).
  ENDMETHOD.


  METHOD get_last_modified.
    CONSTANTS lc_changed TYPE timestamp VALUE '20261130120000'.
    rv_last_modified = super->get_last_modified( ).
    IF rv_last_modified < lc_changed.
      rv_last_modified = lc_changed.
    ENDIF.
  ENDMETHOD.

ENDCLASS.
