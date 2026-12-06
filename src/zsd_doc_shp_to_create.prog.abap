*&---------------------------------------------------------------------*
*& Report  zsd_doc_shp_to_create
*&
*&---------------------------------------------------------------------*
* title             : zsd_doc_shp_to_create
* author            : prashant shetty
* program type      : executable
* creation date     : 08.01.2020
* transaction       : zsd_mms_shp_crt
* functional design : amit dabholkar
* technical design  : prashant shetty
* change request    : 8000005658
* transport request : crdk966852
* description       : ship to party creation for doctor process
*&---------------------------------------------------------------------*
REPORT zsd_doc_shp_to_create.

TABLES : adrc,t005u,t005t,knvv,t151t.

TYPES : BEGIN OF gty_fields,
          name1      TYPE adrc-name1,
          street     TYPE adrc-street,
          str_suppl1 TYPE adrc-str_suppl1,
          str_suppl2 TYPE adrc-str_suppl2,
          location   TYPE adrc-location,
          post_code1 TYPE adrc-post_code1,
          city1      TYPE adrc-city1,
          region     TYPE adrc-region,
          country    TYPE adrc-country,
          tel_number TYPE adrc-tel_number,
          smtp_addr  TYPE adr6-smtp_addr,
          kdgrp      TYPE knvv-kdgrp,
          werks      TYPE kna1-werks,
          sort1      TYPE addr1_data-sort1,
        END OF gty_fields.

DATA : gwa_field  TYPE gty_fields,
       gta_knvv   TYPE TABLE OF knvv,
       gwa_knvv   TYPE knvv,
       gv_kdgrp   TYPE knvv-kdgrp,
       gv_ktokd   TYPE kna1-ktokd,
       gv_region  TYPE adrc-region,
       gv_country TYPE adrc-country,
       gv_bezei   TYPE t005u-bezei,
       gv_landx   TYPE t005t-landx,
       gv_ktext   TYPE t151t-ktext.

CONSTANTS : lc_s TYPE flag VALUE 'S',
            lc_e TYPE flag VALUE 'E',
            lc_i TYPE flag VALUE 'I'.

*&---------------------------------------------------------------------*
*&  Selection screen declaration
*&---------------------------------------------------------------------*
SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE TEXT-t01.
  PARAMETERS : p_agrp TYPE rf02d-ktokd OBLIGATORY DEFAULT 'ZSHM',
               p_comp TYPE rf02d-bukrs OBLIGATORY,
               p_sorg TYPE rf02d-vkorg OBLIGATORY,
               p_dchl TYPE rf02d-vtweg OBLIGATORY,
               p_div  TYPE rf02d-spart OBLIGATORY.
SELECTION-SCREEN END OF BLOCK b1.

SELECTION-SCREEN BEGIN OF BLOCK b2 WITH FRAME TITLE TEXT-t02.
  PARAMETERS : p_rcust TYPE kna1-kunnr OBLIGATORY.
SELECTION-SCREEN END OF BLOCK b2.


*&---------------------------------------------------------------------*
*&  At selection screen output
*&---------------------------------------------------------------------*
AT SELECTION-SCREEN OUTPUT.

  LOOP AT SCREEN.
    IF screen-name = 'P_AGRP'.
      screen-input = '0'.
      MODIFY SCREEN.
    ENDIF.
  ENDLOOP.

*&---------------------------------------------------------------------*
*&  Start of selection
*&---------------------------------------------------------------------*
START-OF-SELECTION.

  "Reference customer should be of account grp zshm
  CLEAR : gv_ktokd.
  SELECT SINGLE ktokd
                FROM kna1
                INTO gv_ktokd
                WHERE kunnr = p_rcust
                  AND ktokd = 'ZSHM'.
  IF sy-subrc <> 0.
    IF sy-batch IS INITIAL.
      MESSAGE TEXT-e02 TYPE lc_s DISPLAY LIKE lc_e.
      LEAVE LIST-PROCESSING.
    ELSE.
      MESSAGE TEXT-e02 TYPE lc_s DISPLAY LIKE lc_i.
      LEAVE LIST-PROCESSING.
    ENDIF.
  ENDIF.

  "Reference customer must belong to md or mf customer grp
  SELECT SINGLE kdgrp
                FROM knvv
                INTO gv_kdgrp
                WHERE kunnr = p_rcust
                  AND vkorg = p_sorg
                  AND vtweg = p_dchl
                  AND spart = p_div
                  AND kdgrp IN ('MD','MF').

  IF sy-subrc <> 0.
    IF sy-batch IS INITIAL.
      MESSAGE TEXT-e01 TYPE lc_s DISPLAY LIKE lc_e.
      LEAVE LIST-PROCESSING.
    ELSE.
      MESSAGE TEXT-e01 TYPE lc_s DISPLAY LIKE lc_i.
      LEAVE LIST-PROCESSING.
    ENDIF.
  ENDIF.

  "Call screen to update detials
  CALL SCREEN 0110.

*&---------------------------------------------------------------------*
*&      Module  status_0110  output
*&---------------------------------------------------------------------*
*       status
*----------------------------------------------------------------------*
MODULE status_0110 OUTPUT.

  SET PF-STATUS 'ZSD_DOC_STATUS'.
  SET TITLEBAR 'ZSD_DOC_TITLE'.

  PERFORM get_screen_field_details.

  IF gv_region IS NOT INITIAL.
    t005u-bezei = gv_bezei.
  ENDIF.

  IF gv_country IS NOT INITIAL.
    t005t-landx = gv_landx.
  ENDIF.

  IF gv_kdgrp IS NOT INITIAL.
    t151t-ktext = gv_ktext.
  ENDIF.

ENDMODULE.

*&---------------------------------------------------------------------*
*&      Module  user_command_0110  input
*&---------------------------------------------------------------------*
*       user command
*----------------------------------------------------------------------*
MODULE user_command_0110 INPUT.

  CONSTANTS : lc_f03   TYPE string VALUE '&F03',
              lc_f12   TYPE string VALUE '&F12',
              lc_f15   TYPE string VALUE '&F15',
              lc_save  TYPE string VALUE '&SAV',
              lc_dynnr TYPE sy-dynnr VALUE '0110'.

  "----------------------------------------------------
  CASE sy-ucomm.

    WHEN lc_f03 OR lc_f15 OR lc_f12.
      LEAVE TO SCREEN 0.

    WHEN lc_save.
      PERFORM save_customer.

    WHEN OTHERS.

      CALL SCREEN 0110.

  ENDCASE.

ENDMODULE.

*&---------------------------------------------------------------------*
*&      Form  save_customer
*&---------------------------------------------------------------------*
*       customer create
*----------------------------------------------------------------------*
FORM save_customer .

  DATA : lwa_copyref   TYPE bapikna102,
         lwa_address   TYPE bapikna101,
         lv_customer   TYPE bapikna103-customer,
         lv_pe_cust    TYPE bapikna103-customer,
         lta_return    TYPE TABLE OF bapireturn,
         lwa_return    TYPE bapireturn,
         lta_dynfld    TYPE STANDARD TABLE OF dynpread,
         lwa_dynfld    TYPE dynpread,
         lwa_fields    TYPE gty_fields,
         lv_msg        TYPE string,
         lv_adrnr      TYPE kna1-adrnr,
         lwa_addr      TYPE addr1_data,
         lwa_addr_data TYPE addr1_data,
         lwa_ret       TYPE szad_field-returncode,
         lwa_adrc      TYPE adrc,
         lv_c          TYPE c,
         lt_err        TYPE TABLE OF addr_error,
         lv_title      TYPE adrc-title.

  CONSTANTS : lc_dynnr TYPE sy-dynnr VALUE '0110',
              lc_s     TYPE flag     VALUE 'S',
              lc_e     TYPE flag     VALUE 'E',
              lc_i     TYPE flag     VALUE 'I'.

  CLEAR : lta_dynfld[],lwa_dynfld.

  "Read screen values
  lwa_dynfld-fieldname = 'ADRC-NAME1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADDR1_DATA-STREET'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-STR_SUPPL1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-STR_SUPPL2'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-LOCATION'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-POST_CODE1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADDR1_DATA-CITY1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-REGION'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-COUNTRY'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-TEL_NUMBER'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADR6-SMTP_ADDR'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'KNVV-KDGRP'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'KNA1-WERKS'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADDR1_DATA-SORT1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  "Fm to read screen values
  CALL FUNCTION 'DYNP_VALUES_READ'
    EXPORTING
      dyname               = sy-repid
      dynumb               = lc_dynnr
    TABLES
      dynpfields           = lta_dynfld
    EXCEPTIONS
      invalid_abapworkarea = 1
      invalid_dynprofield  = 2
      invalid_dynproname   = 3
      invalid_dynpronummer = 4
      invalid_request      = 5
      no_fielddescription  = 6
      invalid_parameter    = 7
      undefind_error       = 8
      double_conversion    = 9
      stepl_not_found      = 10
      OTHERS               = 11.
  IF sy-subrc <> 0.
* Implement suitable error handling here
  ENDIF.

  LOOP AT lta_dynfld INTO lwa_dynfld.

    CASE lwa_dynfld-fieldname.

      WHEN 'ADRC-NAME1'.
        gwa_field-name1 = lwa_dynfld-fieldvalue.

      WHEN 'ADDR1_DATA-STREET'.
        gwa_field-street = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-STR_SUPPL1'.
        gwa_field-str_suppl1 = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-STR_SUPPL2'.
        gwa_field-str_suppl2 = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-LOCATION'.
        gwa_field-location = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-POST_CODE1'.
        gwa_field-post_code1 = lwa_dynfld-fieldvalue.

      WHEN 'ADDR1_DATA-CITY1'.
        gwa_field-city1 = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-REGION'.
        gwa_field-region = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-COUNTRY'.
        gwa_field-country = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-TEL_NUMBER'.
        gwa_field-tel_number = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-SMTP_ADDR'.
        gwa_field-smtp_addr = lwa_dynfld-fieldvalue.

      WHEN 'KNVV-KDGRP'.
        gwa_field-kdgrp = lwa_dynfld-fieldvalue.

      WHEN 'KNA1-WERKS'.
        gwa_field-werks = lwa_dynfld-fieldvalue.

      WHEN 'ADDR1_DATA-SORT1'.
        gwa_field-sort1 = lwa_dynfld-fieldvalue.

      WHEN OTHERS.
        "Do nothing
    ENDCASE.

    CLEAR : lwa_dynfld.
  ENDLOOP.

  CLEAR : lwa_copyref,lwa_address.

  "Reference data
  lwa_copyref-salesorg   = p_sorg.
  lwa_copyref-distr_chan = p_dchl.
  lwa_copyref-division   = p_div.
  lwa_copyref-ref_custmr = p_rcust.

  "Address details
  lwa_address-name       = gwa_field-name1.
  lwa_address-street     = gwa_field-street.
  lwa_address-city       = gwa_field-city1.
  lwa_address-postl_code = gwa_field-post_code1.
  lwa_address-telephone  = gwa_field-tel_number.
  lwa_address-region     = gwa_field-region.
  lwa_address-country    = gwa_field-country.
  lwa_address-langu      = sy-langu.

  CLEAR : lv_msg,lv_customer,lv_pe_cust,lwa_return.

  CALL FUNCTION 'BAPI_CUSTOMER_CREATEFROMDATA'
    EXPORTING
      pi_address       = lwa_address
      pi_copyreference = lwa_copyref
    IMPORTING
      customerno       = lv_customer
      pe_customer      = lv_pe_cust
      return           = lwa_return.

  IF lv_customer IS NOT INITIAL .
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING
        wait = abap_true.

    "---------------------------------------------------------------
    CLEAR : lv_adrnr,lwa_addr,lwa_ret,lv_title.

    SELECT SINGLE adrnr
                  FROM kna1
                  INTO lv_adrnr
                  WHERE kunnr = lv_customer.
    IF sy-subrc = 0.

      " Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 26.06.2026  FOR ATC
*      SELECT SINGLE * FROM adrc INTO lwa_adrc WHERE addrnumber = lv_adrnr.
      SELECT * FROM adrc   UP TO 1 ROWS INTO lwa_adrc WHERE addrnumber =
     lv_adrnr  ORDER BY  addrnumber date_from nation .   ENDSELECT.
      " Code Remediation changes S4 2025_A Conversion * *END OF CHANGE BY ABAP7 26.06.2026 FOR ATC
      IF sy-subrc = 0.
        lwa_addr-title      = lv_title.
        lwa_addr-date_from  = lwa_adrc-date_from.
        lwa_addr-date_to    = lwa_adrc-date_to.
        lwa_addr-name1      = lwa_adrc-name1.
        lwa_addr-city1      = lwa_adrc-city1.
        lwa_addr-post_code1 = lwa_adrc-post_code1.
        lwa_addr-street     = lwa_adrc-street.
        lwa_addr-country    = lwa_adrc-country.
        lwa_addr-langu      = lwa_adrc-langu.
        lwa_addr-region     = lwa_adrc-region.
        lwa_addr-str_suppl1 = gwa_field-str_suppl1.
        lwa_addr-str_suppl2 = gwa_field-str_suppl2.
        lwa_addr-location   = gwa_field-location.
        lwa_addr-sort1      = gwa_field-sort1.
      ENDIF.

    ENDIF.

    CLEAR : lt_err[],lv_msg.
    "Fm to update relevant data
    CALL FUNCTION 'ADDR_UPDATE'
      EXPORTING
        address_data      = lwa_addr
        address_handle    = ''
        address_number    = lv_adrnr
        language          = sy-langu
        check_address     = ''
      IMPORTING
        address_data      = lwa_addr_data
        returncode        = lwa_ret
        data_has_changed  = lv_c
      TABLES
        error_table       = lt_err
      EXCEPTIONS
        address_not_exist = 1
        parameter_error   = 2
        version_not_exist = 3
        internal_error    = 4
        address_blocked   = 5
        OTHERS            = 6.
    IF sy-subrc <> 0.
* Implement suitable error handling here
    ELSE.

      CALL FUNCTION 'ADDR_MEMORY_SAVE'
        EXCEPTIONS
          address_number_missing = 1
          person_number_missing  = 2
          internal_error         = 3
          database_error         = 4
          reference_missing      = 5
          OTHERS                 = 6.
      IF sy-subrc <> 0.
        "* Message id sy-msgid type sy-msgty number sy-msgno
        "*         with sy-msgv1 sy-msgv2 sy-msgv3 sy-msgv4.
      ENDIF.

      CALL FUNCTION 'ADDR_MEMORY_CLEAR'
        EXCEPTIONS
          unsaved_data_exist = 1
          internal_error     = 2
          OTHERS             = 3.
      IF sy-subrc <> 0.
        "* Message id sy-msgid type sy-msgty number sy-msgno
        "*         with sy-msgv1 sy-msgv2 sy-msgv3 sy-msgv4.
      ENDIF.

    ENDIF.


    "update customer group as per inputted on selection screen
    IF lv_customer IS NOT INITIAL.
      CLEAR : gwa_knvv.
      " Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 26.06.2026  FOR ATC
*      SELECT SINGLE * FROM knvv
*                      INTO gwa_knvv
*                      WHERE kunnr = lv_customer.
      SELECT * FROM knvv   UP TO 1 ROWS INTO gwa_knvv WHERE kunnr =
     lv_customer  ORDER BY  kunnr vkorg vtweg spart .   ENDSELECT.
      " Code Remediation changes S4 2025_A Conversion * *END OF CHANGE BY ABAP7 26.06.2026 FOR ATC
      IF sy-subrc = 0.
        CLEAR : gwa_knvv-kdgrp.
        gwa_knvv-kdgrp = gwa_field-kdgrp.
        gwa_knvv-vwerk = gwa_field-werks.
        APPEND gwa_knvv TO gta_knvv.
        CLEAR : gwa_knvv.

        CALL FUNCTION 'CUSTOMER_UPDATE_SALES_AREA'
          TABLES
            t_xknvv = gta_knvv.

        IF sy-subrc = 0.
          COMMIT WORK AND WAIT.
        ENDIF.

      ENDIF.

    ENDIF.

    "---------------------------------------------------------------
    CONCATENATE TEXT-t04
                lv_customer
                TEXT-t05
                p_comp
                TEXT-t06
                p_sorg
                p_dchl
                p_div
                INTO lv_msg
                SEPARATED BY ''.

    MESSAGE lv_msg TYPE lc_s.

  ELSE.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.

    lv_msg = lwa_return-message.

    IF sy-batch IS INITIAL.
      MESSAGE lv_msg TYPE lc_i DISPLAY LIKE lc_e.
      CALL SCREEN 0110.
    ELSE.
      MESSAGE lv_msg TYPE lc_s DISPLAY LIKE lc_i.
    ENDIF.

  ENDIF.


ENDFORM.

*&---------------------------------------------------------------------*
*&      Module  user_exit  input
*&---------------------------------------------------------------------*
*       user exit
*----------------------------------------------------------------------*
MODULE user_exit INPUT.

  CASE sy-ucomm.

    WHEN lc_f03 OR lc_f15 OR lc_f12.
      LEAVE TO SCREEN 0.

    WHEN lc_save.
      PERFORM save_customer.

    WHEN OTHERS.
      CALL SCREEN 0110.

  ENDCASE.

ENDMODULE.

*&---------------------------------------------------------------------*
*&      FORM  GET_SCREEN_FIELD_DETAILS
*&---------------------------------------------------------------------*
*       screen fields details
*----------------------------------------------------------------------*
FORM get_screen_field_details.

  DATA : lv_bezei   TYPE t005u-bezei,
         lta_dynfld TYPE STANDARD TABLE OF dynpread,
         lwa_dynfld TYPE dynpread.

  CLEAR : gv_region,gv_country,gv_kdgrp.
  gv_region  = adrc-region.
  gv_country = adrc-country.
  gv_kdgrp   = knvv-kdgrp.

  CLEAR : gv_bezei,gv_landx,gv_ktext.

  IF gv_region IS NOT INITIAL AND gv_country IS NOT INITIAL.
    SELECT SINGLE bezei
                  FROM t005u
                  INTO gv_bezei
                  WHERE spras = sy-langu
                    AND land1 = gv_country
                    AND bland = gv_region.
    IF sy-subrc = 0.
      "do Nothing
    ENDIF.
  ENDIF.

  IF gv_country IS NOT INITIAL.
    SELECT SINGLE landx
                  FROM t005t
                  INTO gv_landx
                  WHERE spras = sy-langu
                    AND land1 = gv_country.
    IF sy-subrc = 0.
      "do Nothing
    ENDIF.
  ENDIF.

  IF gv_kdgrp IS NOT INITIAL.
    SELECT SINGLE ktext
                  FROM t151t
                  INTO gv_ktext
                  WHERE spras = sy-langu
                    AND kdgrp = gv_kdgrp.
    IF sy-subrc = 0.
      "do Nothing
    ENDIF.
  ENDIF.


ENDFORM.