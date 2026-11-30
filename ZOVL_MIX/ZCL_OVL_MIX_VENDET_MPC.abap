*&---------------------------------------------------------------------*
*& Class  ZCL_OVL_MIX_VENDET_MPC      Package ZOVL_MIX
*&---------------------------------------------------------------------*
*& Model Provider - code based (no SEGW)       Service ZOVL_MIX_VENDET_SRV
*& M1xchange API : Vendor Details Pull  (getVendorDetailsByPan, PDF sec.3)
*&
*& Entity sets
*&   VendorPanSet     GET   CPI reads the PANs to send in PAN_LIST[]
*&   VendorDetailSet  POST  CPI writes back PAN_DATA_LIST[] (NIC flattened)
*&   VendorClassSet   POST  CPI writes back PAN_DATA_LIST[].CLASSIFICATION_DETAILS[]
*&   VendorBankSet    POST  CPI writes back PAN_DATA_LIST[].BANK_DETAILS[]
*& Property names = JSON names in the PDF.
*&---------------------------------------------------------------------*
CLASS zcl_ovl_mix_vendet_mpc DEFINITION
  PUBLIC
  INHERITING FROM /iwbep/cl_mgw_push_abs_model
  CREATE PUBLIC.

  PUBLIC SECTION.
    TYPES: BEGIN OF ts_vendor_pan,
             pan       TYPE c LENGTH 10,
             vendor_id TYPE c LENGTH 10,
           END OF ts_vendor_pan,
           tt_vendor_pan TYPE STANDARD TABLE OF ts_vendor_pan WITH DEFAULT KEY.

    TYPES: BEGIN OF ts_vendor_detail,
             pan                     TYPE c LENGTH 10,
             seller_name             TYPE c LENGTH 132,
             is_linked               TYPE c LENGTH 5,
             seller_id               TYPE c LENGTH 20,
             udhyam_reg_no           TYPE c LENGTH 30,
             udhyam_reg_date         TYPE c LENGTH 25,
             org_type                TYPE c LENGTH 60,
             type_of_data            TYPE c LENGTH 10,
             incorporation_date      TYPE c LENGTH 25,
             date_of_commencement    TYPE c LENGTH 25,
             dt_chg_enterprise_type  TYPE c LENGTH 25,
             nic_2_digit             TYPE c LENGTH 2,
             nic_4_digit             TYPE c LENGTH 4,
             nic_5_digit             TYPE c LENGTH 5,
             nic_description         TYPE c LENGTH 255,
             major_activity          TYPE c LENGTH 40,
             dic                     TYPE c LENGTH 60,
             msme_dfo                TYPE c LENGTH 60,
             official_address        TYPE c LENGTH 255,
             unit_plant_address      TYPE c LENGTH 255,
             social_category         TYPE c LENGTH 30,
             gender                  TYPE c LENGTH 20,
             contact_number          TYPE c LENGTH 30,
             email_id                TYPE c LENGTH 241,
             gst_registration_number TYPE c LENGTH 15,
             reg_agency              TYPE c LENGTH 20,
             dereg_date              TYPE c LENGTH 25,
             error_code              TYPE c LENGTH 20,
             error_description       TYPE c LENGTH 255,
           END OF ts_vendor_detail.

    TYPES: BEGIN OF ts_vendor_class,
             pan                 TYPE c LENGTH 10,
             classification_year TYPE c LENGTH 7,
             enterprise_type     TYPE c LENGTH 30,
             classification_date TYPE c LENGTH 25,
           END OF ts_vendor_class.

    TYPES: BEGIN OF ts_vendor_bank,
             pan            TYPE c LENGTH 10,
             ifsc_code      TYPE c LENGTH 11,
             account_number TYPE c LENGTH 35,
           END OF ts_vendor_bank.

    METHODS define            REDEFINITION.
    METHODS get_last_modified REDEFINITION.
ENDCLASS.



CLASS zcl_ovl_mix_vendet_mpc IMPLEMENTATION.

  METHOD define.
    DATA lo_et TYPE REF TO /iwbep/if_mgw_odata_entity_typ.

    "=== VendorPan (read) =============================================
    lo_et = model->create_entity_type( iv_entity_type_name = 'VendorPan' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'PAN'       iv_abap = 'PAN'       iv_len = 10 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'VENDOR_ID' iv_abap = 'VENDOR_ID' iv_len = 10 ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_VENDET_MPC=>TS_VENDOR_PAN' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'VendorPanSet' iv_creatable = abap_false ).

    "=== VendorDetail (write-back, PAN_DATA_LIST[]) ===================
    lo_et = model->create_entity_type( iv_entity_type_name = 'VendorDetail' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'PAN'                  iv_abap = 'PAN'                  iv_len = 10 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'SELLER_NAME'          iv_abap = 'SELLER_NAME'          iv_len = 132 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'IS_LINKED'            iv_abap = 'IS_LINKED'            iv_len = 5 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'SELLER_ID'            iv_abap = 'SELLER_ID'            iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'UDHYAM_REG_NO'        iv_abap = 'UDHYAM_REG_NO'        iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'UDHYAM_REG_DATE'      iv_abap = 'UDHYAM_REG_DATE'      iv_len = 25 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'ORG_TYPE'             iv_abap = 'ORG_TYPE'             iv_len = 60 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'TYPE_OF_DATA'         iv_abap = 'TYPE_OF_DATA'         iv_len = 10 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'INCORPORATION_DATE'   iv_abap = 'INCORPORATION_DATE'   iv_len = 25 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'DATE_OF_COMMENCEMENT' iv_abap = 'DATE_OF_COMMENCEMENT' iv_len = 25 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'DATE_OF_CHANGE_OF_ENTERPRISE_TYPE'
                                              iv_abap = 'DT_CHG_ENTERPRISE_TYPE' iv_len = 25 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'NIC_2_DIGIT'          iv_abap = 'NIC_2_DIGIT'          iv_len = 2 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'NIC_4_DIGIT'          iv_abap = 'NIC_4_DIGIT'          iv_len = 4 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'NIC_5_DIGIT'          iv_abap = 'NIC_5_DIGIT'          iv_len = 5 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'NIC_DESCRIPTION'      iv_abap = 'NIC_DESCRIPTION'      iv_len = 255 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'MAJOR_ACTIVITY'       iv_abap = 'MAJOR_ACTIVITY'       iv_len = 40 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'DIC'                  iv_abap = 'DIC'                  iv_len = 60 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'MSME_DFO'             iv_abap = 'MSME_DFO'             iv_len = 60 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'OFFICIAL_ADDRESS'     iv_abap = 'OFFICIAL_ADDRESS'     iv_len = 255 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'UNIT_PLANT_ADDRESS'   iv_abap = 'UNIT_PLANT_ADDRESS'   iv_len = 255 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'SOCIAL_CATEGORY'      iv_abap = 'SOCIAL_CATEGORY'      iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'GENDER'               iv_abap = 'GENDER'               iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'CONTACT_NUMBER'       iv_abap = 'CONTACT_NUMBER'       iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'EMAIL_ID'             iv_abap = 'EMAIL_ID'             iv_len = 241 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'GST_REGISTRATION_NUMBER'
                                              iv_abap = 'GST_REGISTRATION_NUMBER' iv_len = 15 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'REG_AGENCY'           iv_abap = 'REG_AGENCY'           iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'DEREG_DATE'           iv_abap = 'DEREG_DATE'           iv_len = 25 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'ERROR_CODE'           iv_abap = 'ERROR_CODE'           iv_len = 20 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'ERROR_DESCRIPTION'    iv_abap = 'ERROR_DESCRIPTION'    iv_len = 255 ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_VENDET_MPC=>TS_VENDOR_DETAIL' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'VendorDetailSet' iv_creatable = abap_true ).

    "=== VendorClass (write-back, CLASSIFICATION_DETAILS[]) ===========
    lo_et = model->create_entity_type( iv_entity_type_name = 'VendorClass' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'PAN'                 iv_abap = 'PAN'                 iv_len = 10 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'CLASSIFICATION_YEAR' iv_abap = 'CLASSIFICATION_YEAR' iv_len = 7  iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'ENTERPRISE_TYPE'     iv_abap = 'ENTERPRISE_TYPE'     iv_len = 30 ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'CLASSIFICATION_DATE' iv_abap = 'CLASSIFICATION_DATE' iv_len = 25 ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_VENDET_MPC=>TS_VENDOR_CLASS' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'VendorClassSet' iv_creatable = abap_true ).

    "=== VendorBank (write-back, BANK_DETAILS[]) ======================
    lo_et = model->create_entity_type( iv_entity_type_name = 'VendorBank' iv_def_entity_set = abap_false ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'PAN'            iv_abap = 'PAN'            iv_len = 10 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'IFSC_CODE'      iv_abap = 'IFSC_CODE'      iv_len = 11 iv_key = abap_true ).
    zcl_ovl_mix_util=>add_prop( io_et = lo_et iv_name = 'ACCOUNT_NUMBER' iv_abap = 'ACCOUNT_NUMBER' iv_len = 35 iv_key = abap_true ).
    lo_et->bind_structure( iv_structure_name = 'ZCL_OVL_MIX_VENDET_MPC=>TS_VENDOR_BANK' ).
    zcl_ovl_mix_util=>add_set( io_et = lo_et iv_name = 'VendorBankSet' iv_creatable = abap_true ).
  ENDMETHOD.


  METHOD get_last_modified.
    " Bump this whenever DEFINE changes -> forces metadata cache refresh
    CONSTANTS lc_changed TYPE timestamp VALUE '20261130120000'.
    rv_last_modified = super->get_last_modified( ).
    IF rv_last_modified < lc_changed.
      rv_last_modified = lc_changed.
    ENDIF.
  ENDMETHOD.

ENDCLASS.
