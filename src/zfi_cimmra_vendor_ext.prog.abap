*&---------------------------------------------------------------------*
*& Report  ZFI_CIMMRA_VENDOR_EXT
*&
*&---------------------------------------------------------------------*
*&
*&
*&---------------------------------------------------------------------*
*----------------------------------------------------------------------*
* Modification Information
* Date             : 17.11.2026
* Author           :
* Change request   :
* Transport number :
* Description      : S/4HANA - the vendor is extended through the business partner.
*                    The VMD_EI_API call (in place of XK01 with reference) is
*                    replaced by LCL_CIMMRA_BP=>EXTEND (include ZFI_CIMMRA_BP):
*                    company code and purchasing organisation copied from the
*                    reference ones without their blocks and deletion flags,
*                    withholding tax types copied, the file's reconciliation
*                    account, terms, payment methods, currency and telephone
*                    on top, missing supplier roles added, posted through
*                    CL_MD_BP_MAINTAIN. VMD_EI_API had sent the existing vendor
*                    as a new one with every LFA1 field, and its result never
*                    reached the response file (the loop read the old batch
*                    input messages) - it now does.
*----------------------------------------------------------------------*
* Modification Information
* Date             : 11.12.2026
* Author           :
* Change request   :
* Transport number :
* Description      : PAN and SSI status are read from LFA1 into LT_LFA1_CIN; the
*                    table and work area no longer carry the name of the
*                    India vendor table of ECC, and the commented batch
*                    input lines that named it are removed. An extension
*                    brings no new PAN or bank account, so there is no
*                    duplicate check here.
*----------------------------------------------------------------------*
REPORT zfi_cimmra_vendor_ext.

TYPES: BEGIN OF ty_data,
         id                           TYPE lfa1-emnfr,
         lifnr                        TYPE lfa1-lifnr,
         taxno                        TYPE string,
         sr_company_code              TYPE bukrs,
         sr_purchase_org              TYPE ekorg,
         company_code                 TYPE bukrs,
         payment_term_code            TYPE lfb1-zterm,
         purchasing_organization_code TYPE ekorg,
         reco_account_code            TYPE string,
         industry_key                 TYPE string,
         currency_code                TYPE lfm1-waers,
         email                        TYPE adr6-smtp_addr,
         contact_number               TYPE string,
         payment_mode                 TYPE string,
         gr_based_iv                  TYPE string,
         bank_country                 TYPE banks,
         account_number               TYPE char30,
         ifsc                         TYPE char30,
         account_holder_name          TYPE char120,
         bank_name                    TYPE lfbk-ebpp_accname,
         branch_address               TYPE string,
         bic                          TYPE swift,
         micr                         TYPE string,
         swift                        TYPE string,
         iban                         TYPE string,

       END OF ty_data.

TYPES : BEGIN OF ty_tab,
          rec(2000),
        END OF ty_tab.

TYPES : BEGIN OF ty_sft,
          id         TYPE lfa1-emnfr,
          vendor     TYPE lfa1-lifnr,
          vendortype TYPE string,
          message    TYPE string,
          date       TYPE char10,
          adrc       TYPE string,
          msg        TYPE string,
        END OF ty_sft.

TYPES: BEGIN OF ty_al11_data,
         id         TYPE lfa1-emnfr,
         vendor     TYPE lfa1-lifnr,
         vendortype TYPE string,
         date       TYPE char10,
         plant      TYPE char5,
         part_func  TYPE string,
         part_count TYPE string,
         ref        TYPE string,
         message    TYPE string,
       END OF ty_al11_data.

DATA : gv_inc       TYPE zparam_table-param_name,
       gv_arc       TYPE zparam_table-param_name,
       gv_dir_name  TYPE eps2filnam,
       ta_file      TYPE TABLE OF eps2fili,
       wa_file      TYPE eps2fili,
       gv_inc_file  TYPE localfile,
       gv_arc_file  TYPE localfile,
       wa_tab       TYPE ty_tab,
       gv_string    TYPE string,
       ta_al11      TYPE TABLE OF ty_data,
       wa_al11      TYPE ty_data,
       ta_sft       TYPE TABLE OF ty_sft,
       wa_sft       TYPE ty_sft,
       lr_sys       TYPE sy-datum,
       lr_dat       TYPE char10,
       ta_sftp1     TYPE TABLE OF ty_al11_data,
       wa_sftp1     TYPE ty_al11_data,
       htab(1)      TYPE c,
       gv_al11_path TYPE string,
       lv_date      TYPE sy-datum,
       lv_ddmmyyyy  TYPE char10,
       lv_string    TYPE string.



DATA : lt_error   TYPE TABLE OF bapiret2,
       lt_success TYPE TABLE OF bapiret2.


CONSTANTS : co_inc_file     TYPE zparam_table-id_name VALUE 'CIM_VNCRT',
            co_arc_file     TYPE zparam_table-id_name VALUE 'ZFICIM_ARC',
            co_pattern(20)  VALUE 'CIM_VEND_EXT*',
            co_filename(20) VALUE 'CIM_VEND_EXT_RESP',
            co_comma(1)     VALUE ','.


INCLUDE zfi_cimmra_bp.

START-OF-SELECTION.
PERFORM get_file.
PERFORM fetchdata_al11.
PERFORM calling_bdc.
PERFORM send_data.


*&---------------------------------------------------------------------*
*&      Form  GET_FILE
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM get_file .

  CLEAR : gv_inc, gv_arc.

  "To get the AL11 file path.
*  SELECT SINGLE param_name FROM zparam_table INTO gv_inc
*    WHERE id_name = co_inc_file.

 SELECT  param_name FROM zparam_table INTO gv_inc UP TO 1 ROWS
    WHERE id_name = co_inc_file ORDER BY PRIMARY KEY. ENDSELECT.

  "to get the AL11 archive path.
*  SELECT SINGLE param_name FROM zparam_table INTO gv_arc
*    WHERE id_name = co_arc_file.

 SELECT  param_name FROM zparam_table INTO gv_arc UP TO 1 ROWS
    WHERE id_name = co_arc_file ORDER BY PRIMARY KEY. ENDSELECT.

  IF sy-subrc = 0 AND gv_inc IS NOT INITIAL AND gv_arc IS NOT INITIAL.

    CLEAR : gv_dir_name.
    gv_dir_name = gv_inc.

    CALL FUNCTION 'EPS2_GET_DIRECTORY_LISTING'
      EXPORTING
        iv_dir_name            = gv_dir_name
*       FILE_MASK              = ' '
*         IMPORTING
*       DIR_NAME               =
*       FILE_COUNTER           =
*       ERROR_COUNTER          =
      TABLES
        dir_list               = ta_file
      EXCEPTIONS
        invalid_eps_subdir     = 1
        sapgparam_failed       = 2
        build_directory_failed = 3
        no_authorization       = 4
        read_directory_failed  = 5
        too_many_read_errors   = 6
        empty_directory_list   = 7
        OTHERS                 = 8.
    IF sy-subrc <> 0.
* Implement suitable error handling here
    ENDIF.

  ELSE.
    MESSAGE TEXT-001 TYPE 'E'.
    LEAVE LIST-PROCESSING.
  ENDIF.


ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  FETCHDATA_AL11
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM fetchdata_al11 .

  IF ta_file IS NOT INITIAL.

    DELETE ta_file WHERE name NP co_pattern.

    CLEAR : wa_file.

    LOOP AT ta_file INTO wa_file.

      CLEAR : gv_inc_file, gv_arc_file.

      " Code Remediation S4 AL11 file path change **BEGIN OF CHANGE BY ABAP7 25.10.2026
*     CONCATENATE gv_inc wa_file-name INTO gv_inc_file SEPARATED BY '\'.
*     CONCATENATE gv_arc wa_file-name INTO gv_arc_file SEPARATED BY '\'.
      CONCATENATE gv_inc wa_file-name INTO gv_inc_file SEPARATED BY '/'.
      CONCATENATE gv_arc wa_file-name INTO gv_arc_file SEPARATED BY '/'.
      " Code Remediation S4 AL11 file path change **END OF CHANGE BY ABAP7 25.10.2026

      OPEN DATASET gv_inc_file FOR INPUT IN TEXT MODE ENCODING DEFAULT.

      OPEN DATASET gv_arc_file FOR OUTPUT IN TEXT MODE ENCODING DEFAULT.
      IF sy-subrc = 0.
        DO.
          READ DATASET gv_inc_file INTO wa_tab.
          IF sy-subrc <> 0.
            EXIT.
          ENDIF.

          gv_string = wa_tab.
          WHILE gv_string <> space.
            IF wa_tab+0(3) CA 'id'.
              CLEAR : gv_string.
              TRANSFER wa_tab TO gv_arc_file.
            ELSE.
              SPLIT wa_tab AT '|' INTO wa_al11-id
                                       wa_al11-lifnr
                                       wa_al11-taxno
                                       wa_al11-sr_company_code
                                       wa_al11-sr_purchase_org
                                       wa_al11-company_code
                                       wa_al11-payment_term_code
                                       wa_al11-purchasing_organization_code
                                       wa_al11-reco_account_code
                                       wa_al11-industry_key
                                       wa_al11-currency_code
                                       wa_al11-email
                                       wa_al11-contact_number
                                       wa_al11-payment_mode
                                       wa_al11-gr_based_iv
                                       wa_al11-bank_country
                                       wa_al11-account_number
                                       wa_al11-ifsc
                                       wa_al11-account_holder_name
                                       wa_al11-bank_name
                                       wa_al11-branch_address
                                       wa_al11-bic
                                       wa_al11-micr
                                       wa_al11-swift
                                       wa_al11-iban.
              APPEND wa_al11 TO ta_al11.
              CLEAR : wa_al11, gv_string.
            ENDIF.
          ENDWHILE.
          CLEAR : wa_tab.
        ENDDO.
      ELSE.
        MESSAGE TEXT-003 TYPE 'E'.
      ENDIF.

      DELETE DATASET gv_inc_file.
      CLOSE DATASET gv_inc_file.
      CLOSE DATASET gv_arc_file.
      CLEAR : wa_file.
    ENDLOOP.
    CLEAR : gv_inc_file, gv_arc_file, gv_string.
  ELSE.
    MESSAGE TEXT-002 TYPE 'E'.
    LEAVE LIST-PROCESSING.
  ENDIF.
  CLEAR wa_al11.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  CALLING_BDC
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM calling_bdc .

  IF ta_al11 IS NOT INITIAL.
    LOOP AT ta_al11 ASSIGNING FIELD-SYMBOL(<fs>).
      <fs>-lifnr = |{ <fs>-lifnr ALPHA = IN }|.
    ENDLOOP.
  ENDIF.
*--------------------------------------------------------------------*
* FETCH EXISTING COMPANY CODE
*--------------------------------------------------------------------*
  SELECT lifnr,
         bukrs,
         qland
    FROM lfb1
    INTO TABLE @DATA(lt_lfb1)
    FOR ALL ENTRIES IN @ta_al11
    WHERE lifnr = @ta_al11-lifnr
      AND bukrs = @ta_al11-company_code.

*--------------------------------------------------------------------*
* FETCH EXISTING PURCHASE ORG
*--------------------------------------------------------------------*
  SELECT lifnr,
         ekorg,
         kzaut
    FROM lfm1
    INTO TABLE @DATA(lt_lfm1)
    FOR ALL ENTRIES IN @ta_al11
    WHERE lifnr = @ta_al11-lifnr
      AND ekorg = @ta_al11-purchasing_organization_code.

*--------------------------------------------------------------------*
* FETCH ACCOUNT GROUP + SSI TYPE
*--------------------------------------------------------------------*
  SELECT lifnr,
         ktokk
    FROM lfa1
    INTO TABLE @DATA(lt_lfa1)
    FOR ALL ENTRIES IN @ta_al11
    WHERE lifnr = @ta_al11-lifnr.

*--------------------------------------------------------------------*
* FETCH PAN
*--------------------------------------------------------------------*
  SELECT lifnr,
         j_1ipanno,
         j_1issist
"Soc atc correction abap7-22.09.2026
    FROM lfa1
"Eoc atc correction abap7-22.09.2026
    INTO TABLE @DATA(lt_lfa1_cin)
    FOR ALL ENTRIES IN @ta_al11
    WHERE lifnr = @ta_al11-lifnr.

*--------------------------------------------------------------------*
* FETCH WHT DETAILS
*--------------------------------------------------------------------*
  SELECT lifnr,
         bukrs,
         witht,
         wt_withcd,
         wt_subjct,
         qsrec,
         wt_exnr,
         wt_exrt,
         wt_wtexrs,
         wt_exdf,
         wt_exdt
    FROM lfbw
    INTO TABLE @DATA(lt_lfbw)
    FOR ALL ENTRIES IN @ta_al11
    WHERE lifnr = @ta_al11-lifnr
      AND bukrs = @ta_al11-sr_company_code.

  SELECT *
    FROM zfi_tax_tab
    INTO TABLE @DATA(lt_zfi_tax_tab)
    FOR ALL ENTRIES IN @ta_al11
    WHERE lifnr = @ta_al11-lifnr.

*--------------------------------------------------------------------*
* SORT
*--------------------------------------------------------------------*
  SORT lt_lfb1 BY lifnr bukrs.
  SORT lt_lfm1 BY lifnr ekorg.
  SORT lt_lfa1 BY lifnr.
  SORT lt_lfa1_cin  BY lifnr.
  SORT lt_lfbw BY lifnr bukrs witht.
  SORT lt_zfi_tax_tab BY lifnr.

*--------------------------------------------------------------------*
* LOOP INPUT FILE
*--------------------------------------------------------------------*
  LOOP AT ta_al11 INTO wa_al11.

*--------------------------------------------------------------------*
* CHECK COMPANY CODE
*--------------------------------------------------------------------*
    READ TABLE lt_lfb1 INTO DATA(wa_lfb1) WITH KEY lifnr = wa_al11-lifnr
                                                   bukrs = wa_al11-company_code BINARY SEARCH.
    DATA(lv_lfb1) = sy-subrc.

*--------------------------------------------------------------------*
* CHECK PURCHASE ORG
*--------------------------------------------------------------------*
    READ TABLE lt_lfm1 INTO DATA(wa_lfm1) WITH KEY lifnr = wa_al11-lifnr
                                                   ekorg = wa_al11-purchasing_organization_code BINARY SEARCH.
    DATA(lv_lfm1) = sy-subrc.

*--------------------------------------------------------------------*
* ALREADY EXTENDED
*--------------------------------------------------------------------*
    IF lv_lfb1 = 0 AND lv_lfm1 = 0.

      wa_sft-id         = wa_al11-id.
      wa_sft-vendor     = wa_al11-lifnr.
      wa_sft-vendortype = 'VEND_EXT'.
      wa_sft-date       = sy-datum.
      wa_sft-msg        = 'INFO'.
      wa_sft-message    = 'Vendor already extended'.

      APPEND wa_sft TO ta_sft.
      CLEAR wa_sft.

      CONTINUE.

    ENDIF.

*--------------------------------------------------------------------*
* FETCH ACCOUNT GROUP + SSI
*--------------------------------------------------------------------*
    READ TABLE lt_lfa1 INTO DATA(wa_lfa1) WITH KEY lifnr = wa_al11-lifnr BINARY SEARCH.
*--------------------------------------------------------------------*
* FETCH PAN
*--------------------------------------------------------------------*
    READ TABLE lt_lfa1_cin INTO DATA(wa_lfa1_cin) WITH KEY lifnr = wa_al11-lifnr BINARY SEARCH.
*--------------------------------------------------------------------*
* FETCH WHT
*--------------------------------------------------------------------*
    READ TABLE lt_lfbw INTO DATA(wa_lfbw) WITH KEY lifnr = wa_al11-lifnr
                                                   bukrs = wa_al11-sr_company_code BINARY SEARCH.

    READ TABLE lt_zfi_tax_tab INTO DATA(wa_zfi_tax_tab) WITH KEY lifnr = wa_al11-lifnr BINARY SEARCH.

*--------------------------------------------------------------------*
* SCREEN 0100
*--------------------------------------------------------------------*
    " Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 09.09.2026 FOR ATC
*    PERFORM bdc_dynpro USING 'SAPMF02K' '0100'.
*
*    PERFORM bdc_field USING 'BDC_CURSOR'
*                            'USE_ZAV'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '/00'.
*
*    PERFORM bdc_field USING 'RF02K-LIFNR'
*                            wa_al11-lifnr.
*
*    PERFORM bdc_field USING 'RF02K-BUKRS'
*                            wa_al11-company_code.
*
*    PERFORM bdc_field USING 'RF02K-EKORG'
*                            wa_al11-purchasing_organization_code.
*
*    PERFORM bdc_field USING 'RF02K-KTOKK'
*                            wa_lfa1-ktokk.
*
*    PERFORM bdc_field USING 'RF02K-REF_LIFNR'
*                            wa_al11-lifnr.
*
*    PERFORM bdc_field USING 'RF02K-REF_BUKRS'
*                            wa_al11-sr_company_code.
*
*    PERFORM bdc_field USING 'RF02K-REF_EKORG'
*                            wa_al11-sr_purchase_org.
*
*    PERFORM bdc_field USING 'USE_ZAV'
*                            'X'.
*
**--------------------------------------------------------------------*
** SCREEN 0210
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPMF02K' '0210'.
*
*    PERFORM bdc_field USING 'BDC_CURSOR'
*                            'LFB1-ALTKN'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=VW'.
*
*    PERFORM bdc_field USING 'LFB1-AKONT'
*                            wa_al11-reco_account_code.
*
*    PERFORM bdc_field USING 'LFB1-ALTKN'
*                            wa_al11-lifnr.
*
**--------------------------------------------------------------------*
** SCREEN 0215
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPMF02K' '0215'.
*
*    PERFORM bdc_field USING 'BDC_CURSOR'
*                            'LFB1-ZTERM'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=VW'.
*
*    PERFORM bdc_field USING 'LFB1-ZTERM'
*                            wa_al11-payment_term_code.
*
*    PERFORM bdc_field USING 'LFB1-REPRF'
*                            'X'.
*
*    PERFORM bdc_field USING 'LFB1-ZWELS'
*                            wa_al11-payment_mode.
*
**--------------------------------------------------------------------*
** SCREEN 0220
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPMF02K' '0220'.
*
*    PERFORM bdc_field USING 'BDC_CURSOR'
*                            'LFB5-MAHNA'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=VW'.
*
**--------------------------------------------------------------------*
** SCREEN 0610 - WHT
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPMF02K' '0610'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=VW'.
*
*    PERFORM bdc_field USING 'BDC_SUBSCR'
*                            'SAPMFWTV                                0610WT_WITS'.
*
*    PERFORM bdc_field USING 'BDC_CURSOR'
*                            'LFBW-WITHT(02)'.
*
*    PERFORM bdc_field USING 'LFB1-QLAND'
*                            wa_lfb1-qland.
*
**    PERFORM bdc_field USING 'LFBW-WITHT(01)'
**                            wa_lfbw-witht.
**
**    PERFORM bdc_field USING 'LFBW-WT_WITHCD(01)'
**                            wa_lfbw-wt_withcd.
**
**    PERFORM bdc_field USING 'LFBW-WT_SUBJCT(01)'
**                            wa_lfbw-wt_subjct.
**
**    PERFORM bdc_field USING 'LFBW-QSREC(01)'
**                            wa_lfbw-qsrec.
**
**    PERFORM bdc_field USING 'LFBW-WT_EXNR(01)'
**                            wa_lfbw-wt_exnr.
**
***    PERFORM bdc_field USING 'LFBW-WT_EXRT(01)'
***                            wa_lfbw-wt_exrt.
**
**    PERFORM bdc_field USING 'LFBW-WT_WTEXRS(01)'
**                            wa_lfbw-wt_wtexrs.
**
**    PERFORM bdc_field USING 'LFBW-WT_EXDF(01)'
**                            wa_lfbw-wt_exdf.
**
**    PERFORM bdc_field USING 'LFBW-WT_EXDT(01)'
**                            wa_lfbw-wt_exdt.
*
**--------------------------------------------------------------------*
** SCREEN 0310
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPMF02K' '0310'.
*
*    PERFORM bdc_field USING 'BDC_CURSOR'
*                            'LFM1-TELF1'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=AO03'.
*
*    PERFORM bdc_field USING 'LFM1-WAERS'
*                            wa_al11-currency_code.
*
**    PERFORM bdc_field USING 'LFM1-KALSK'
**                            wa_al11-industry_key.
*
*    PERFORM bdc_field USING 'LFM1-TELF1'
*                            wa_al11-contact_number.
*
**    PERFORM bdc_field USING 'LFM1-WEBRE'
**                            'X'.
**
**    PERFORM bdc_field USING 'LFM1-KZAUT'
**                            'X'.
*
**--------------------------------------------------------------------*
** SCREEN 4000
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPMF02K' '4000'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=OPFI'.
*
*    PERFORM bdc_field USING 'BDC_SUBSCR'
*                            'SAPMF02K                                7001SUBSCREEN_HEADER'.
*
*    PERFORM bdc_field USING 'BDC_SUBSCR'
*                            'SAPLZFI_TAB_TAX                         9999SUBSCREEN_BODY'.
*
*    PERFORM bdc_field USING 'BDC_CURSOR'
*                            'ZFI_TAX_TAB-URGYN'.
*
*    PERFORM bdc_field USING 'ZFI_TAX_TAB-TXRYN'
*                            wa_zfi_tax_tab-txryn.
*
*    PERFORM bdc_field USING 'ZFI_TAX_TAB-ADPNYN'
*                            wa_zfi_tax_tab-adpnyn.
*
*    PERFORM bdc_field USING 'ZFI_TAX_TAB-URGYN'
*                            wa_zfi_tax_tab-urgyn.
*
**--------------------------------------------------------------------*
** CIN SCREEN
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPLJ1I_MASTER' '0100'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=CIN_VENDOR_FC3'.
*
*    PERFORM bdc_field USING 'BDC_SUBSCR'
*                            'SAPLJ1I_MASTER                          0101CIN_VENDOR_SCA'.
*
*    PERFORM bdc_field USING 'BDC_CURSOR'
*                            'GS_LFA1-J_1ISSIST'.
*
*    PERFORM bdc_field USING 'GS_LFA1-J_1ISSIST'
*
**--------------------------------------------------------------------*
** PAN SCREEN
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPLJ1I_MASTER' '0100'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=CIN_VENDOR_FC4'.
*
*    PERFORM bdc_field USING 'BDC_SUBSCR'
*                            'SAPLJ1I_MASTER                          0103CIN_VENDOR_SCA'.
*
*    PERFORM bdc_field USING 'BDC_CURSOR'
*
*
**--------------------------------------------------------------------*
** BACK
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPLJ1I_MASTER' '0100'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=BACK'.
*
**--------------------------------------------------------------------*
** SAVE
**--------------------------------------------------------------------*
*    PERFORM bdc_dynpro USING 'SAPMF02K' '4000'.
*
*    PERFORM bdc_field USING 'BDC_OKCODE'
*                            '=UPDA'.
*
**--------------------------------------------------------------------*
** CALL TRANSACTION
**--------------------------------------------------------------------*
*    wa_opt-dismode = 'N'.
*    wa_opt-updmode = 'S'.
*
*    CALL TRANSACTION 'XK01' USING lt_bdcdata "#EC CI_USAGE_OK[2226131]
*          OPTIONS FROM wa_opt MESSAGES INTO lt_msg. "#EC CI_USAGE_OK[2265093]
*--------------------------------------------------------------------*
* S/4HANA: EXTEND THE VENDOR THROUGH THE BUSINESS PARTNER
* (include ZFI_CIMMRA_BP - was VMD_EI_API, before that XK01 by batch input)
*--------------------------------------------------------------------*
    lcl_cimmra_bp=>extend(
      EXPORTING iv_lifnr     = wa_al11-lifnr
                iv_bukrs     = wa_al11-company_code
                iv_ekorg     = wa_al11-purchasing_organization_code
                iv_ref_bukrs = wa_al11-sr_company_code
                iv_ref_ekorg = wa_al11-sr_purchase_org
                iv_akont     = wa_al11-reco_account_code
                iv_zterm     = wa_al11-payment_term_code
                iv_zwels     = wa_al11-payment_mode
                iv_waers     = wa_al11-currency_code
                iv_telf1     = wa_al11-contact_number
      IMPORTING et_error     = lt_error
                et_success   = lt_success ).

    " ZFI_TAX_TAB is kept per vendor, not per company code: the XK01 screen
    " showed the vendor's own row again, and extending changes nothing in it.
    " (The VMD_EI_API version wrote it back from a work area that was not
    " cleared between vendors.)

*--------------------------------------------------------------------*
* PROCESS MESSAGES
*--------------------------------------------------------------------*
    LOOP AT lt_error INTO DATA(ls_error).
      wa_sft-id         = wa_al11-id.
      wa_sft-vendor     = wa_al11-lifnr.
      wa_sft-vendortype = 'VEND_EXT'.
      wa_sft-date       = sy-datum.
      wa_sft-msg        = 'ERROR'.
      wa_sft-message    = ls_error-message.
      APPEND wa_sft TO ta_sft.
      CLEAR wa_sft.
    ENDLOOP.
    LOOP AT lt_success INTO DATA(ls_success).
      wa_sft-id         = wa_al11-id.
      wa_sft-vendor     = wa_al11-lifnr.
      wa_sft-vendortype = 'VEND_EXT'.
      wa_sft-date       = sy-datum.
      wa_sft-msg        = COND #( WHEN ls_success-type = 'I' THEN 'INFO' ELSE 'SUCCESS' ).
      wa_sft-message    = ls_success-message.
      APPEND wa_sft TO ta_sft.
      CLEAR wa_sft.
    ENDLOOP.

    CLEAR : wa_al11, wa_sft, wa_lfb1, wa_lfm1, wa_lfa1, wa_lfa1_cin, wa_lfbw, wa_zfi_tax_tab.
    REFRESH : lt_error, lt_success.

  ENDLOOP.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  SEND_DATA
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM send_data .

*  SELECT SINGLE *
*    FROM zparam_table
*    INTO @DATA(wa_zparam)
*    WHERE id_name = 'CIM_VNRSP'
*    AND param_name NE ''.

 SELECT  *
    FROM zparam_table
    INTO @DATA(wa_zparam) UP TO 1 ROWS
    WHERE id_name = 'CIM_VNRSP'
    AND param_name NE '' ORDER BY PRIMARY KEY. ENDSELECT.

  IF sy-subrc IS NOT INITIAL.
    MESSAGE 'Path for AL11 not maintained' TYPE 'I'.
  ENDIF.

  IF ta_sft IS NOT INITIAL.

    SELECT lifnr,ekorg,werks,parvw,parza,lifn2 FROM wyt3
      INTO TABLE @DATA(ta_partner)
      FOR ALL ENTRIES IN @ta_sft
      WHERE lifnr = @ta_sft-vendor.

    wa_sftp1-id     = 'Id' .
    wa_sftp1-vendor  = 'SAPVendorNo'.
    wa_sftp1-vendortype = 'VendorType'.
    wa_sftp1-date   = 'CreatedOnDate'.
    wa_sftp1-plant  = 'Plant'.
    wa_sftp1-part_func = 'PartnerFunction'.
    wa_sftp1-part_count = 'PartnerCounter'.
    wa_sftp1-ref = 'ReftoOthervVendor'.
    wa_sftp1-message = 'Message'.
    APPEND wa_sftp1 TO ta_sftp1.
    CLEAR wa_sftp1.

    "Soc atc correction abap7-22.09.2026
    SORT : ta_partner BY lifnr ekorg parvw parza.
    "Eoc atc correction abap7-22.09.2026
    LOOP AT ta_sft INTO wa_sft.
      wa_sftp1-id    =  wa_sft-id.
      wa_sftp1-vendor = wa_sft-vendor.
      wa_sftp1-vendortype = wa_sft-vendortype.
      wa_sftp1-date   = wa_sft-date.
      READ TABLE ta_partner INTO DATA(wa_partner) WITH KEY lifnr = wa_sft-vendor.
      IF sy-subrc = 0.
        DATA(lv_index) = sy-tabix.
        LOOP AT ta_partner INTO DATA(wa_partner2) FROM lv_index.
          IF wa_partner-lifnr <> wa_partner2-lifn2.
            EXIT.
          ELSE.
            wa_sftp1-part_func = |{  wa_sftp1-part_func }-{ wa_partner-parvw }|.
          ENDIF.
        ENDLOOP.
        CLEAR : lv_index,wa_partner2.

        wa_sftp1-plant = wa_partner-werks.
        wa_sftp1-part_count = wa_partner-parza.
        wa_sftp1-ref = wa_partner-lifn2.
      ENDIF.

      wa_sftp1-message = wa_sft-message.
      APPEND wa_sftp1 TO ta_sftp1.
      CLEAR: wa_sftp1,wa_sft.
    ENDLOOP.
  ENDIF.

  htab = cl_abap_char_utilities=>horizontal_tab.
  DATA(lv_count) = lines( ta_sftp1 ).
  IF ta_sftp1[] IS NOT INITIAL AND lv_count > 1.

    DATA(lv_variant) = syst-slset.

    CLEAR : gv_al11_path.

    lv_date = sy-datlo.

    CONCATENATE lv_date+6(2) lv_date+4(2) lv_date+0(4) INTO lv_ddmmyyyy.

    " Code Remediation S4 AL11 file path change **BEGIN OF CHANGE BY ABAP7 25.10.2026
*   IF lv_variant IS INITIAL.
*     gv_al11_path = |{ wa_zparam-param_name }{ '\' }{ co_filename }{ lv_ddmmyyyy }{ sy-uzeit }{ '.csv' }|.
*   ELSE.
*     gv_al11_path = |{ wa_zparam-param_name }{ '\' }{ co_filename }{ lv_ddmmyyyy }{ sy-uzeit }{ '.csv' }|.
*   ENDIF.
    IF lv_variant IS INITIAL.
      gv_al11_path = |{ wa_zparam-param_name }{ '/' }{ co_filename }{ lv_ddmmyyyy }{ sy-uzeit }{ '.csv' }|.
    ELSE.
      gv_al11_path = |{ wa_zparam-param_name }{ '/' }{ co_filename }{ lv_ddmmyyyy }{ sy-uzeit }{ '.csv' }|.
    ENDIF.
    " Code Remediation S4 AL11 file path change **END OF CHANGE BY ABAP7 25.10.2026

    OPEN DATASET gv_al11_path IN TEXT MODE FOR OUTPUT ENCODING UTF-8.

    IF sy-subrc = 0.
      LOOP AT ta_sftp1 INTO wa_sftp1.

        CONCATENATE
          wa_sftp1-id
          wa_sftp1-vendor
          wa_sftp1-vendortype
          wa_sftp1-date
          wa_sftp1-plant
          wa_sftp1-part_func
          wa_sftp1-part_count
          wa_sftp1-ref
          wa_sftp1-message
         INTO lv_string SEPARATED BY co_comma.

        TRANSFER lv_string TO gv_al11_path.
        CLEAR: lv_string, wa_sftp1.
      ENDLOOP.
    ENDIF.
    CLOSE DATASET gv_al11_path.
    MESSAGE TEXT-004 TYPE 'S'.

  ELSE.
    MESSAGE TEXT-005 TYPE 'I'.
  ENDIF.


ENDFORM.
