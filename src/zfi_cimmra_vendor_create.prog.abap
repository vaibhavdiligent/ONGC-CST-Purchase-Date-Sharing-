*&---------------------------------------------------------------------*
*& Report  ZMM_VENDOR_CREATE
*&---------------------------------------------------------------------*
* Program
* Title           : Cimmra vendor creation
* Author          : SAKET RANJAN
* Program Type    : <Report>
* Creation Date   : 17-11-2025
* Transaction     :
* Functional design: Arijit podder
* Technical design:  Pravin Khade
* Change request : 8000004648
* Transport request: CRDK998396
* Description     : Vendor creation using RFC ZMM_RFC_VENDOR_CREATE.
*&---------------------------------------------------------------------*
* Modification Information
* Date             : 27.01.2026
* Author           : Uday Reddy
* Functional       : Arijit Podder
* Change request   : 8000004648
* Transport number : CRDK999516
* Description      : Added logic for Vendor change using ZMM_RFC_VENDOR_CHANGE.
*----------------------------------------------------------------------*

*----------------------------------------------------------------------*
* Modification Information
* Date             : 17.11.2026
* Author           :
* Change request   :
* Transport number :
* Description      : S/4HANA - the vendor is created / changed as a business
*                    partner. The calls to RFC ZMM_RFC_VENDOR_CREATE and
*                    ZMM_RFC_VENDOR_CHANGE are replaced by
*                    LCL_CIMMRA_BP=>CREATE / =>CHANGE (include ZFI_CIMMRA_BP),
*                    which post through CL_MD_BP_MAINTAIN: BP grouping and
*                    supplier roles from the account group, GSTIN as the
*                    partner's tax number. Same parameters, same LT_ERROR /
*                    LT_SUCCESS - the response file is unchanged.
*----------------------------------------------------------------------*
* Modification Information
* Date             : 07.12.2026
* Author           :
* Change request   :
* Transport number :
* Description      : A file with two vendors created the first only (file
*                    CIM_VEND_CRTQA1243_1228). LT_WITH_HOLDING_TAX was never
*                    emptied: the second vendor went to SAP with the first
*                    vendor's withholding tax line and its own. Every row
*                    now starts and ends with its tables and work areas
*                    empty.
*----------------------------------------------------------------------*
* Modification Information
* Date             : 08.12.2026
* Author           :
* Change request   :
* Transport number :
* Description      : CIMMRA QA: (1) the leading "B" CIMMRA writes in front of
*                    every bank account number is taken off; (2) the industry
*                    key is set as the business partner's industry (include
*                    ZFI_CIMMRA_BP), from which S/4HANA derives the supplier's
*                    industry key; (3) SSI status 0 ("No") is left blank in
*                    SAP, any other value is taken.
*----------------------------------------------------------------------*
* Modification Information
* Date             : 11.12.2026
* Author           :
* Change request   :
* Transport number :
* Description      : Duplicate vendor check on PAN and bank account. A vendor
*                    whose PAN or bank account another vendor already has is
*                    not created or changed; the response file says "Vendor
*                    <no.> already exists with PAN number ..." or "... with
*                    bank account number ..." (LCL_CIMMRA_BP=>DUPLICATE,
*                    include ZFI_CIMMRA_BP). The PAN is LFA1-J_1IPANNO; the
*                    commented references to the India vendor table of ECC
*                    are removed.
*----------------------------------------------------------------------*
REPORT zfi_cimmra_vendor_create.

TYPES: BEGIN OF ty_data,
         id                           TYPE lfa1-emnfr,
         lifnr                        TYPE lfa1-lifnr,
         telf1                        TYPE char30, " lfa1-telf1,
         land1                        TYPE lfa1-land1,
         landx                        TYPE t005t-landx,
         i_have_gst                   TYPE string,
         isgstverify                  TYPE string,
" Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 29.06.2026 FOR ATC
         gststatus                    TYPE lfa1-j_1issist,
" Code Remediation changes S4 2025_A Conversion **END OF CHANGE BY ABAP7 29.06.2026 FOR ATC
         gstverifydate                TYPE string,
         classification               TYPE string,  "GSTVendorClassification
         gstnumber                    TYPE lfa1-stcd3,
" Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 29.06.2026 FOR ATC
         pan                          TYPE  lfa1-j_1ipanno,
" Code Remediation changes S4 2025_A Conversion **END OF CHANGE BY ABAP7 29.06.2026 FOR ATC
         pan_status                   TYPE string,
         pan_name                     TYPE string, "PanHolderName
         panaadhar                    TYPE string,  "panlinkaadhar
         panstatus                    TYPE string,
         panverify                    TYPE string,  "PanVerifyDate
         ispan                        TYPE string,  "IsPanIndividual
         ispanverify                  TYPE string,  "IsPanVerify
         title                        TYPE sza1_d0100-title_medi,
         typeofholder                 TYPE string,
         e_invoice_applicable         TYPE string,
         annualaggregateturnover      TYPE string,
         code                         TYPE string,
         name                         TYPE lfa1-name1,
         legalname                    TYPE addr1_data-name1,
         tradename                    TYPE string,
         taxcode                      TYPE string,
         taxno                        TYPE string,
         taxpayertype                 TYPE string,
" Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 29.06.2026 FOR ATC
         unregisteredgstvendor        TYPE lfa1-ven_class,
" Code Remediation changes S4 2025_A Conversion **END OF CHANGE BY ABAP7 29.06.2026 FOR ATC
         organizationtype             TYPE string,
         organizationtypecode         TYPE string,
         locationtype                 TYPE string,
         state                        TYPE t005u-bland,     "t005u-bezei,
         city                         TYPE lfa1-ort01,
         pincode                      TYPE lfa1-pstlz,
         address1                     TYPE lfa1-stras,
         address2                     TYPE char50,
         address3                     TYPE  t005u-bezei,
         islowertds                   TYPE string,
         ismsme                       TYPE string,
         msmenumber                   TYPE string,
         msmeenterprisetype           TYPE string,
         tan                          TYPE string,
         tanstatus                    TYPE string,
         cin                          TYPE string,
         cinstatus                    TYPE string,
         w8_w9                        TYPE string,
         companyregistration          TYPE string,
         yearfounded                  TYPE string,
         companywebsite               TYPE string,
         phone                        TYPE string,
         is_header_address            TYPE string,
         entity_category_code         TYPE string,
         entity_category              TYPE string,
         registrationnumber           TYPE string,
         defaultcurrency              TYPE string,
         status                       TYPE string,
         supplierintroduceremail      TYPE adr6-smtp_addr,
         supplierintroducerid         TYPE string,
         supplierintroducername       TYPE string,
         supplierinvitationid         TYPE string,
         isupdatebysupplier           TYPE string,
         createdsource                TYPE string,
         country                      TYPE string,
         location_type                TYPE string,
         sez_type                     TYPE string,
         address_line1                TYPE string,
         address_line2                TYPE string,
         address_line3                TYPE string,
         state2                       TYPE string,
         city2                        TYPE string,
         pin_code                     TYPE string,
         location_email               TYPE string,
         location_phone               TYPE string,
         company_code                 TYPE bukrs,
         company                      TYPE t001-butxt,
         payment_term_code            TYPE lfb1-zterm,
         payment_term                 TYPE string,
         purchasing_organization_code TYPE ekorg,
         purchasing_organization      TYPE ekotx,
         gst_classification_code      TYPE string,
         gst_classification           TYPE string,
         account_group_code           TYPE lfa1-ktokk,
         account_group                TYPE lfb1-akont,
         reco_account_code            TYPE string,
         reco_account                 TYPE string,
         industry_key_code            TYPE char4, "string,
         industry_key                 TYPE string,
         schema_code                  TYPE string,
         schema                       TYPE string,
         currency_code                TYPE lfm1-waers,
         currency                     TYPE string,
         gr_based_iv                  TYPE string,
         email                        TYPE adr6-smtp_addr,
         contact_number               TYPE string,
         contact_purpose              TYPE string,
         location_id                  TYPE string,
         country2                     TYPE string,
         account_number               TYPE char30, "lfbk-bankn,
         ifsc                         TYPE char30, "lfbk-bankl,
         account_holder_name          TYPE char120, "lfbk-koinh,
         bank_name                    TYPE lfbk-ebpp_accname,
         branch_address               TYPE string,
         bic                          TYPE swift,
         micr                         TYPE string,
         swift                        TYPE string,
         iban                         TYPE string,
         is_agree                     TYPE string,
         payment_mode                 TYPE string,
         location_id2                 TYPE string,
         msme                         TYPE zfi_vend_msme-msme,
         valid_to                     TYPE char10,  "zfi_vend_msme-datbi,
         valid_from                   TYPE char10, "zfi_vend_msme-datab,
         vendorturnover               TYPE zfi_vend_msme-v_turn,
         vendoruan                    TYPE zfi_vend_msme-uan,
         "SOA new field - Debasmita
         whttaxtype                   TYPE witht,
         whttaxcode                   TYPE wt_withcd,
         liable                       TYPE char1,
         recipienttype                TYPE wt_qsrec,
         exemptionnumber              TYPE wt_exnr,
         exemptionrate                TYPE string, "wt_exrt,
         exemption_reason             TYPE char2,
         exemptionfrom                TYPE string, "wt_exdf,
         exemptionto                  TYPE string, "wt_exdt,
         "EOA new fields - Debasmita
***SOC by Uday Reddy CR#8000004648 on 27.01.2026.
         exemptionnumber1             TYPE wt_exnr,
         exemptionrate1               TYPE string,
         exemptionfrom1               TYPE string,
         exemptionto1                 TYPE string,
         exemwhttaxtype               TYPE witht,
         exemwhttaxcode               TYPE wt_withcd,
         exemthreshold                TYPE string,
         tax_return_file              TYPE ztxryn,
         aadhar_pan_linking           TYPE zadpnyn,
         urgency_tag                  TYPE zurgyn,
***EOC by Uday Reddy CR#8000004648 on 27.01.2026.
       END OF ty_data.

TYPES: BEGIN OF ty_aldata,
         id         TYPE lfa1-emnfr,
         vendor     TYPE lfa1-lifnr,
         vendortype TYPE string,
         date       TYPE char10,
         plant      TYPE char5,
         part_func  TYPE string,
         part_count TYPE string,
         ref        TYPE string,
         message    TYPE string,
       END OF ty_aldata.

TYPES : BEGIN OF ty_tab,
          rec(2000),
        END OF ty_tab,

        BEGIN OF ty_files,
          name(200) TYPE c,
          size(8)   TYPE c,
          mtim(30)  TYPE c,
          owner(8)  TYPE c,
          rc(4)     TYPE c,
          date      TYPE sy-datlo,
          time(10)  TYPE c,
        END OF ty_files,

        BEGIN OF ty_sft,
          id         TYPE lfa1-emnfr,
          vendor     TYPE lfa1-lifnr,
          vendortype TYPE string,
          message    TYPE string,
          date       TYPE char10,
          adrc       TYPE string,
          msg        TYPE string,
        END OF ty_sft,

        BEGIN OF ty_temp,
          lifnr TYPE lfa1-lifnr,
          ktokk TYPE ktokk,
        END OF ty_temp,

        BEGIN OF ty_param,
          id_name    TYPE zparam_table-id_name,
          id_number  TYPE zparam_table-id_number,
          param_name TYPE zparam_table-param_name,
        END OF ty_param.

DATA : ls_central         TYPE vmds_ei_vmd_central,
       ls_cin             TYPE zkrp_cin_det_s,
       ls_postal_addr     TYPE cvis_ei_1vl,
       ls_purchasing_data TYPE zkrp_vmds_ei_purchasing,
       ls_company_data    TYPE zkrp_vmds_ei_company,
       gv_inc             TYPE zparam_table-param_name,
       gv_arch            TYPE zparam_table-param_name,
       ta_files           TYPE TABLE OF eps2fili,
       wa_files           TYPE eps2fili,
       ta_files1          TYPE TABLE OF ty_files,
       wa_files1          TYPE ty_files,
       ta_dataal11        TYPE TABLE OF ty_data,
       wa_al11            TYPE ty_data,
       ta_tab             TYPE TABLE OF ty_tab,
       wa_tab             TYPE ty_tab,
       gv_file_inc        TYPE localfile,
       gv_dir_inc         TYPE  eps2filnam,
       gv_file_arch       TYPE localfile,
       gv_dir_arch        TYPE  eps2filnam,
       gv_string          TYPE string,
       gv_pos             TYPE i,
       gv_dmbtr(15),
       gv_zdmbtr_tcs(15),
       gv_zdmbtr_itm(15),
       gv_inv_dt(10),
       gv_value           TYPE dd01v-datatype,
       gv_buzei(3),"       TYPE c,
       gv_srno            TYPE i,
       gv_line_itm        TYPE i,
       gv_curr_itm        TYPE i,
       lv_string          TYPE string,
       htab(1)            TYPE c,
       gv_num             TYPE i.

DATA: lt_phone_addr          TYPE TABLE OF zkrp_phone_addr,
      lt_mobile_addr         TYPE TABLE OF zkrp_mobile_s, "zkrp_mobile_addr,
      ls_mobile_addr         TYPE zkrp_mobile_s,   "zkrp_mobile_addr,
      lt_fax_addr            TYPE TABLE OF zkrp_fax_addr,
      lt_smtp_addr           TYPE TABLE OF zkrp_smtp_s,  "zkrp_smtp_addr,
      ls_smtp_addr           TYPE zkrp_smtp_s,
      lt_ttx_addr            TYPE TABLE OF zkrp_ttx_addr,
      lt_tlx_addr            TYPE TABLE OF zkrp_tlx_addr,
      lt_x400_addr           TYPE TABLE OF zkrp_x400_addr,
      lt_vat                 TYPE TABLE OF zkrp_vat_reg,
      lt_rml_addr            TYPE TABLE OF zkrp_rml_addr,
      lt_rfc_addr            TYPE TABLE OF zkrp_rfc_addr,
      lt_prt_addr            TYPE TABLE OF zkrp_prt_addr,
      lt_ssf_addr            TYPE TABLE OF zkrp_ssf_addr,
      lt_uri_addr            TYPE TABLE OF zkrp_uri_addr,
      lt_pager_addr          TYPE TABLE OF zkrp_pag_addr,
      lt_version_addr        TYPE TABLE OF zkrp_version_addr,
      lt_central_tax         TYPE TABLE OF zkrp_vmds_ei_tax,
      lt_bank                TYPE TABLE OF zkrp_ven_bank, "CVIS_EI_BANKDETAIL_KEY, "cvis_ei_bankdetail_t,  "      TYPE TABLE OF zkrp_bank_det,
      ls_bank                TYPE zkrp_ven_bank, "CVIS_EI_BANKDETAIL_KEY,  "cvis_ei_bankdetail_t,  "      TYPE TABLE OF zkrp_bank_det,
*      lt_cin_tan_exem        TYPE TABLE OF zkrp_tan_exem,
      lt_cin_tan_exem        TYPE zkrp_tan_exem,
      ls_cin_tan_exem        TYPE zkrp_tan_exem_str,
      lt_contact             TYPE TABLE OF zkrp_contact,
      lt_postal_contact_add1 TYPE TABLE OF zkrp_postal_add1,
      lt_phone_contact_add1  TYPE TABLE OF zkrp_phone_contact,
      lt_mobile_contact_add1 TYPE TABLE OF zkrp_mobile_contact,
      lt_fax_contact_add1    TYPE TABLE OF zkrp_fax_contact,
      lt_smtp_contact_add1   TYPE TABLE OF zkrp_smtp_contact,
      lt_ttx_contact_add1    TYPE TABLE OF zkrp_ttx_contact,
      lt_tlx_contact_add1    TYPE TABLE OF zkrp_tlx_contact,
      lt_rml_contact_add1    TYPE TABLE OF zkrp_rml_contact,
      lt_postal_contact_add2 TYPE TABLE OF zkrp_postal_add2,
      lt_phone_contact_add2  TYPE TABLE OF zkrp_phone_contact2,
      lt_mobile_contact_add2 TYPE TABLE OF zkrp_mobile_contact2,
      lt_fax_contact_add2    TYPE TABLE OF zkrp_fax_contact2,
      lt_smtp_contact_add2   TYPE TABLE OF zkrp_smtp_contact2,
      lt_ttx_contact_add2    TYPE TABLE OF zkrp_ttx_contact2,
      lt_tlx_contact_add2    TYPE TABLE OF zkrp_tlx_contact2,
      lt_rml_contact_add2    TYPE TABLE OF zkrp_rml_contact2,
      lt_postal_contact_add3 TYPE TABLE OF zkrp_postal_add3,
      lt_phone_contact_add3  TYPE TABLE OF zkrp_phone_contact3,
      lt_mobile_contact_add3 TYPE TABLE OF zkrp_mobile_contact3,
      lt_fax_contact_add3    TYPE TABLE OF zkrp_fax_contact3,
      lt_smtp_contact_add3   TYPE TABLE OF zkrp_smtp_contact3,
      lt_ttx_contact_add3    TYPE TABLE OF zkrp_ttx_contact3,
      lt_tlx_contact_add3    TYPE TABLE OF zkrp_tlx_contact3,
      lt_rml_contact_add3    TYPE TABLE OF zkrp_rml_contact3,
      lt_comp_dunning        TYPE TABLE OF zkrp_company_dunning,
      lt_with_holding_tax    TYPE zkrp_with_hold_tt,
      ls_with_holding_tax    TYPE zkrp_with_hold_s,
      lt_company_text        TYPE TABLE OF zkrp_company_text,
      lt_comp_text_lines     TYPE TABLE OF zkrp_company_text_lines,
      lt_partner_func        TYPE TABLE OF zkrp_partner_fun1,
      lt_purch_text          TYPE TABLE OF zkrp_purchasing_text,
      lt_purch_text_lines    TYPE TABLE OF zkrp_purchasing_text_lines,

      lt_tan_exem            TYPE TABLE OF fiwtin_tan_exem,
      lt_error               TYPE TABLE OF bapiret2,
      lt_success             TYPE TABLE OF bapiret2,
      lt_lfa1                TYPE TABLE OF lfa1,
      lt_adrc                TYPE TABLE OF adrc,
      lt_adr6                TYPE TABLE OF   adr6,
      lt_adr2                TYPE TABLE OF  adr2,
      lt_adr3                TYPE TABLE OF  adr3,
      lt_lfat                TYPE TABLE OF  lfat,

      lt_lfas                TYPE TABLE OF  lfas,
      lt_lfbk                TYPE TABLE OF  lfbk,
      lt_knvk                TYPE TABLE OF  knvk,
      lt_adrp                TYPE TABLE OF  adrp,
      lt_adcp                TYPE TABLE OF  adcp,
      lt_lfb1                TYPE TABLE OF  lfb1,
      lt_lfza                TYPE TABLE OF  lfza,
      lt_lfb5                TYPE TABLE OF  lfb5,
      lt_lfbw                TYPE TABLE OF  lfbw,
      lt_lfm1                TYPE TABLE OF  lfbw,
      lt_wyt3                TYPE TABLE OF  wyt3,
      lt_adr5                TYPE TABLE OF  adr5,
      lt_adr7                TYPE TABLE OF  adr7,
      lt_adr8                TYPE TABLE OF  adr8,
      lt_adr9                TYPE TABLE OF  adr9,
      lt_adr10               TYPE TABLE OF  adr10,
      lt_adr11               TYPE TABLE OF  adr11,
      lt_adr12               TYPE TABLE OF  adr12,
      lt_adr13               TYPE TABLE OF  adr13,
" Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 29.06.2026 FOR ATC
      lt_cin2                TYPE TABLE OF  lfa1,
" Code Remediation changes S4 2025_A Conversion **END OF CHANGE BY ABAP7 29.06.2026 FOR ATC
      lt_adr4                TYPE TABLE OF  adr4
*        lt_tan_exem    LIKE  lt_tan_exem
      .

DATA: ta_sftp      TYPE TABLE OF ty_data,
      wa_sftp      TYPE ty_data,
      ta_sftp2     TYPE TABLE OF ty_aldata,
      wa_sftp2     TYPE ty_aldata,
      wa_zparam    TYPE zparam_table,
      gv_al11_path TYPE string,
      ta_sft       TYPE TABLE OF ty_sft,
      wa_sft       TYPE ty_sft,
      lta_title    TYPE STANDARD TABLE OF tsad3t,
      wa_title     TYPE tsad3t,
      lv_lifnr     TYPE lfa1-lifnr,
      prev_lifnr   TYPE lfa1-lifnr,
      lta_temp     TYPE TABLE OF ty_temp,
      wa_temp      TYPE ty_temp.
DATA: ta_set   TYPE  TABLE OF setleaf,
      wa_set   TYPE setleaf,
      ta_vbund TYPE  TABLE OF setleaf,
      wa_vbund TYPE setleaf,
      ta_t005u TYPE TABLE OF t005u,
      wa_t005u TYPE t005u.
DATA: lv_date        TYPE sy-datum,
      lv_ddmmyyyy    TYPE char10,
      lr_sys         TYPE sy-datum,
      lr_dat         TYPE char10,
      lv_output_date TYPE sy-datum,
      lv_from_date   TYPE sy-datum.

DATA: lr_setnam TYPE RANGE OF setleaf-setname.
" Why nothing was processed - shown with "No Records Found" (QA, 30.11.2026:
" the message came with the file in AL11 and said nothing more).
DATA gt_why TYPE string_table.
*      lr_vbund TYPE RANGE OF setleaf-setname.


CONSTANTS :  co_zmm_inc       TYPE zparam_table-id_name VALUE 'CIM_VNCRT',
             co_zmm_arc       TYPE zparam_table-id_name VALUE 'ZFICIM_ARC',
             co_pipeline(1)   VALUE '|',
             co_comma(1)      VALUE ',',
             co_e(1)          VALUE 'E',
             co_s(1)          VALUE 'S',
             co_filename(20)  VALUE 'CIM_VEND_CRT_RESP',
             co_dom(20)       VALUE 'DOM_VENDORS',
             co_imp(20)       VALUE 'IMPORT_VENDORS',
             co_imp_mrp(20)   VALUE 'IMPORT_MRP_VENDORS',
             co_dom_price(25) VALUE 'DOMESTIC_PRICING_VENDORS',
             co_sez(20)       VALUE 'SEZ_VENDORS',
             co_vbund(20)     VALUE 'ZFI_TRD_PARTNER',
             co_pattern(20)   VALUE 'CIM_VEND_CRT*'.

INCLUDE zfi_cimmra_bp.

START-OF-SELECTION.
PERFORM get_file.
PERFORM fetch_data_al11.
PERFORM call_rfc_vendor.
PERFORM send_data_al11.


*&---------------------------------------------------------------------*
*&      Form  ARCHIVE_FILE
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
FORM archive_file .

  TRANSFER wa_tab TO gv_file_arch.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  GET_FILE
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
FORM get_file .
  CLEAR :gv_arch, gv_inc.
" Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 26.06.2026  FOR ATC
*  SELECT SINGLE " "Get AL11 directory of incoming
*   param_name
*   FROM zparam_table
*   INTO gv_arch
*   WHERE id_name = co_zmm_arc.
 SELECT PARAM_NAME FROM ZPARAM_TABLE   UP TO 1 ROWS INTO GV_ARCH WHERE
ID_NAME = CO_ZMM_ARC  ORDER BY  ID_NAME ID_NUMBER .   ENDSELECT.
" Code Remediation changes S4 2025_A Conversion * *END OF CHANGE BY ABAP7 26.06.2026 FOR ATC
*    AND   id_number = co_id_inc."'002'.

  "Get AL11 directory of incoming
" Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 26.06.2026  FOR ATC
*  SELECT SINGLE
*      param_name
*      FROM zparam_table
*      INTO gv_inc
*      WHERE id_name = co_zmm_inc.
 SELECT PARAM_NAME FROM ZPARAM_TABLE   UP TO 1 ROWS INTO GV_INC WHERE
ID_NAME = CO_ZMM_INC  ORDER BY  ID_NAME ID_NUMBER .   ENDSELECT.
" Code Remediation changes S4 2025_A Conversion * *END OF CHANGE BY ABAP7 26.06.2026 FOR ATC
*      AND   id_number = co_id_arch."'001'.

  IF sy-subrc = 0 AND gv_inc IS NOT INITIAL AND gv_arch IS NOT INITIAL.

    CLEAR gv_dir_inc.
    gv_dir_inc = gv_inc.

    "Get Al11 directory files
    CALL FUNCTION 'EPS2_GET_DIRECTORY_LISTING'
      EXPORTING
        iv_dir_name            = gv_dir_inc
      TABLES
        dir_list               = ta_files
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
      APPEND |Directory { gv_dir_inc } could not be read (EPS2_GET_DIRECTORY_LISTING | &&
             |return code { sy-subrc }: 4 = no authorisation, 7 = directory empty)| TO gt_why.
    ENDIF.
  ELSE.
    MESSAGE text-001 TYPE co_s DISPLAY LIKE co_e.
    LEAVE LIST-PROCESSING.
  ENDIF.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  FETCH_DATA_AL11
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
FORM fetch_data_al11 .
  IF  NOT ta_files IS INITIAL.

    DATA(lv_all_files) = lines( ta_files ).
    DELETE ta_files WHERE name NP co_pattern.
    IF ta_files IS INITIAL.
      APPEND |No file named { co_pattern } in { gv_inc } | &&
             |({ lv_all_files } other file(s) there). The program deletes a file once | &&
             |it has read it - put the file there again to re-run it| TO gt_why.
    ENDIF.

    CLEAR: wa_files1, wa_files.

    CLEAR : gv_srno.
    LOOP AT ta_files INTO wa_files.

      CLEAR : gv_file_inc, gv_file_arch.
      " Code Remediation S4 AL11 file path change **BEGIN OF CHANGE BY ABAP7 25.10.2026
*     CONCATENATE gv_inc wa_files-name INTO gv_file_inc SEPARATED BY '\'.
*     CONCATENATE gv_arch wa_files-name INTO gv_file_arch SEPARATED BY '\'.
      CONCATENATE gv_inc wa_files-name INTO gv_file_inc SEPARATED BY '/'.
      CONCATENATE gv_arch wa_files-name INTO gv_file_arch SEPARATED BY '/'.
      " Code Remediation S4 AL11 file path change **END OF CHANGE BY ABAP7 25.10.2026

      OPEN DATASET gv_file_inc FOR INPUT IN TEXT MODE ENCODING DEFAULT. "opening incoming file
      DATA(lv_in_rc) = sy-subrc.
      OPEN DATASET gv_file_arch FOR OUTPUT IN TEXT MODE ENCODING DEFAULT. "opening archving file
      DATA(lv_ar_rc) = sy-subrc.
      " S/4HANA 30.11.2026: the incoming file was deleted whenever it had been
      " listed - also when it could not be opened, or the archive could not
      " be written - and nothing was read: "No Records Found", file gone.
      " Now it is read, archived and deleted only when both files open; else
      " it stays where it is and the reason is shown.
      IF lv_in_rc = 0 AND lv_ar_rc = 0.
        DATA(lv_rows_before) = lines( ta_dataal11 ).
        DO.
          READ DATASET gv_file_inc INTO wa_tab.
          IF sy-subrc <> 0.
            EXIT.
          ENDIF.
          " CIMMRA's file has Windows line ends (CR LF); on the Linux
          " application server the CR stayed in the last column.
          REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf(1) IN wa_tab-rec WITH ``.
          " Every line to the archive - before, only the heading line was.
          PERFORM archive_file.

          gv_string = wa_tab.
          WHILE gv_string <> space.
            IF wa_tab+0(3) CA 'id'. "ignore header line
              CLEAR : gv_string.
            ELSE.
              SPLIT wa_tab AT '|' INTO wa_al11-id
                                       wa_al11-lifnr
                                       wa_al11-telf1
                                       wa_al11-land1
                                       wa_al11-landx
*                                       wa_al11-ven_class
                                       wa_al11-i_have_gst
                                       wa_al11-isgstverify
                                       wa_al11-gststatus
                                       wa_al11-gstverifydate
                                       wa_al11-classification
                                       wa_al11-gstnumber
                                       wa_al11-pan
                                       wa_al11-pan_status
                                       wa_al11-pan_name
                                       wa_al11-panaadhar
                                       wa_al11-panstatus
                                       wa_al11-panverify
                                       wa_al11-ispan
                                       wa_al11-ispanverify
                                       wa_al11-title
                                       wa_al11-typeofholder
                                       wa_al11-e_invoice_applicable
                                       wa_al11-annualaggregateturnover
                                       wa_al11-code
                                       wa_al11-name
                                       wa_al11-legalname
                                       wa_al11-tradename
                                       wa_al11-taxcode
                                       wa_al11-taxno
                                       wa_al11-taxpayertype
                                       wa_al11-unregisteredgstvendor
                                       wa_al11-organizationtype
                                       wa_al11-organizationtypecode
                                       wa_al11-locationtype
                                       wa_al11-state
                                       wa_al11-city
                                       wa_al11-pincode
                                       wa_al11-address1
                                       wa_al11-address2
                                       wa_al11-address3
                                       wa_al11-islowertds
                                       wa_al11-ismsme
                                       wa_al11-msmenumber
                                       wa_al11-msmeenterprisetype
                                       wa_al11-tan
                                       wa_al11-tanstatus
                                       wa_al11-cin
                                       wa_al11-cinstatus
                                       wa_al11-w8_w9
                                       wa_al11-companyregistration
                                       wa_al11-yearfounded
                                       wa_al11-companywebsite
                                       wa_al11-phone
                                       wa_al11-is_header_address
                                       wa_al11-entity_category_code
                                       wa_al11-entity_category
                                       wa_al11-registrationnumber
                                       wa_al11-defaultcurrency
                                       wa_al11-status
                                       wa_al11-supplierintroduceremail
                                       wa_al11-supplierintroducerid
                                       wa_al11-supplierintroducername
                                       wa_al11-supplierinvitationid
                                       wa_al11-isupdatebysupplier
                                       wa_al11-createdsource
                                       wa_al11-country
*                                       wa_al11-i_have_gst
                                       wa_al11-location_type
                                       wa_al11-sez_type
                                       wa_al11-address_line1
                                       wa_al11-address_line2
                                       wa_al11-address_line3
                                       wa_al11-state2
                                       wa_al11-city2
                                       wa_al11-pin_code
                                       wa_al11-location_email
                                       wa_al11-location_phone
                                       wa_al11-company_code
                                       wa_al11-company
                                       wa_al11-payment_term_code
                                       wa_al11-payment_term
                                       wa_al11-purchasing_organization_code
                                       wa_al11-purchasing_organization
                                       wa_al11-gst_classification_code
                                       wa_al11-gst_classification
                                       wa_al11-account_group_code
                                       wa_al11-account_group
                                       wa_al11-reco_account_code
                                       wa_al11-reco_account
                                       wa_al11-industry_key_code
                                       wa_al11-industry_key
                                       wa_al11-schema_code
                                       wa_al11-schema
                                       wa_al11-currency_code
                                       wa_al11-currency
                                       wa_al11-gr_based_iv
                                       wa_al11-email
                                       wa_al11-contact_number
                                       wa_al11-contact_purpose
                                       wa_al11-location_id
                                       wa_al11-country2
                                       wa_al11-account_number
                                       wa_al11-ifsc
                                       wa_al11-account_holder_name
                                       wa_al11-bank_name
                                       wa_al11-branch_address
                                       wa_al11-bic
                                       wa_al11-micr
                                       wa_al11-swift
                                       wa_al11-iban
                                       wa_al11-is_agree
                                       wa_al11-payment_mode
                                       wa_al11-location_id2
                                       wa_al11-msme
                                       wa_al11-valid_to
                                       wa_al11-valid_from
                                       wa_al11-vendorturnover
                                       wa_al11-vendoruan
                                       wa_al11-whttaxtype
                                       wa_al11-whttaxcode
                                       wa_al11-recipienttype
                                       wa_al11-exemptionnumber
                                       wa_al11-exemptionrate
                                       wa_al11-exemptionfrom
                                       wa_al11-exemptionto
***SOC by Uday Reddy CR#8000004648 on 28.01.2026.
                                       wa_al11-exemptionnumber1
                                       wa_al11-exemptionrate1
                                       wa_al11-exemptionfrom1
                                       wa_al11-exemptionto1
                                       wa_al11-exemwhttaxtype
                                       wa_al11-exemwhttaxcode
                                       wa_al11-exemthreshold
                                       wa_al11-tax_return_file
                                       wa_al11-aadhar_pan_linking
                                       wa_al11-urgency_tag.
***EOC by Uday Reddy CR#8000004648 on 28.01.2026.
              APPEND wa_al11 TO ta_dataal11.
              CLEAR: wa_al11,gv_string.
            ENDIF.
          ENDWHILE.
          CLEAR: wa_tab.
        ENDDO.
        CLOSE DATASET gv_file_inc. "closing incoming file
        CLOSE DATASET gv_file_arch.""closing archiving file
        DELETE DATASET gv_file_inc. "deleting incoming file after moving file to archive folder
        IF lines( ta_dataal11 ) = lv_rows_before.
          APPEND |File { wa_files-name } was read but has no data line - | &&
                 |line 1 is the heading, the vendors start in line 2| TO gt_why.
        ENDIF.
      ELSE.
        CLOSE DATASET gv_file_inc.
        CLOSE DATASET gv_file_arch.
        IF lv_in_rc <> 0.
          APPEND |File { gv_file_inc } could not be opened for reading - check the | &&
                 |file's permissions at operating system level (AL11)| TO gt_why.
        ENDIF.
        IF lv_ar_rc <> 0.
          APPEND |The archive file { gv_file_arch } could not be written - check | &&
                 |ZPARAM_TABLE { co_zmm_arc }: the directory must exist on the application | &&
                 |server and be writable. The incoming file was left in place| TO gt_why.
        ENDIF.
        MESSAGE text-003 TYPE co_s DISPLAY LIKE co_e.
      ENDIF.
      CLEAR : wa_files.
    ENDLOOP.
    CLEAR: gv_file_inc,gv_string,gv_file_arch.
  ELSE.

    MESSAGE text-002 TYPE co_s DISPLAY LIKE co_e.
    LEAVE LIST-PROCESSING.
  ENDIF.
  CLEAR wa_al11.
ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  CALL_RFC_VENDOR
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
FORM call_rfc_vendor .
  " Nothing read: FOR ALL ENTRIES with an empty table would read every
  " supplier (LFA1) and every state for nothing.
  IF ta_dataal11 IS INITIAL.
    RETURN.
  ENDIF.

  DATA(lt_string_rows) = VALUE string_table( ). " Internal table of type standard table
  DATA(lt_string_rows1) = VALUE string_table( ). " Internal table of type standard table
  DATA(lt_string_rows2) = VALUE string_table( ). " Internal table of type standard table
  "get title address key
  SELECT * FROM tsad3t INTO TABLE lta_title.
***SOC by Uday Reddy CR#8000004648 on 29.01.2026.
*  SELECT bukrs,waers FROM t001 INTO TABLE @DATA(ta_t001)
*    FOR ALL ENTRIES IN @ta_dataal11
*    WHERE bukrs = @ta_dataal11-purchasing_organization_code.

  SELECT land1, waers FROM t500w INTO TABLE @DATA(ta_t500w)
    FOR ALL ENTRIES IN @ta_dataal11
    WHERE land1 = @ta_dataal11-land1.
***EOC by Uday Reddy CR#8000004648 on 29.01.2026.

  SELECT lifnr,sortl,erdat,ktokk FROM lfa1 INTO TABLE @DATA(ta_lfa1)
     FOR ALL ENTRIES IN @ta_dataal11
     WHERE ktokk = @ta_dataal11-account_group_code.
  "EMNFR
  SELECT lifnr,erdat,ktokk,emnfr FROM lfa1 INTO TABLE @DATA(lta_lfa1)
    FOR ALL ENTRIES IN @ta_dataal11
    WHERE emnfr = @ta_dataal11-id.

  SELECT * FROM zfi_ven_grp INTO TABLE @DATA(lta_ven_grp)
    FOR ALL ENTRIES IN @ta_dataal11
 WHERE ven_group = @ta_dataal11-account_group_code.

  "schema grp vendor (kalsk)
  REFRESH: lr_setnam.
  APPEND VALUE #( sign = 'I' option = 'EQ' low = 'DOM_VENDORS' ) TO lr_setnam.
  APPEND VALUE #( sign = 'I' option = 'EQ' low = 'IMPORT_VENDORS' ) TO lr_setnam.
  APPEND VALUE #( sign = 'I' option = 'EQ' low = 'IMPORT_MRP_VENDORS' ) TO lr_setnam.
  APPEND VALUE #( sign = 'I' option = 'EQ' low = 'DOMESTIC_PRICING_VENDORS' ) TO lr_setnam.
  APPEND VALUE #( sign = 'I' option = 'EQ' low = 'SEZ_VENDORS' ) TO lr_setnam.

  SELECT * FROM setleaf INTO TABLE ta_set
   WHERE setname IN lr_setnam.

  "vbund
  SELECT * FROM setleaf INTO TABLE ta_vbund WHERE setname = co_vbund.

  SELECT * FROM t005u INTO TABLE ta_t005u
    FOR ALL ENTRIES IN ta_dataal11
    WHERE spras = 'EN'
    AND land1 = ta_dataal11-land1
    AND bland = ta_dataal11-state.

  IF ta_lfa1 IS NOT INITIAL.
    SORT ta_lfa1 BY erdat DESCENDING lifnr DESCENDING .  "lifnr
  ENDIF.

***SOC by Uday Reddy CR#8000004921 on 13.03.2026.
  SELECT * FROM setleaf INTO TABLE @DATA(ta_setleaf)
    WHERE setname = 'CIMM_VEN'.
***EOC by Uday Reddy CR#8000004921 on 13.03.2026.

  LOOP AT ta_dataal11 INTO wa_al11.

    " Every row starts empty (07.12.2026, file CIM_VEND_CRTQA1243_1228 with
    " two vendors: the second was not created). LT_WITH_HOLDING_TAX was never
    " emptied - the second vendor went to SAP with the first vendor's
    " withholding tax line and its own, the same tax type twice. Emptied
    " here and at the end of the row, with everything else a row fills.
    CLEAR: lt_success, lt_error, lv_lifnr, prev_lifnr,
           ls_central, ls_postal_addr, ls_company_data, ls_cin, ls_purchasing_data,
           ls_mobile_addr, lt_mobile_addr, ls_smtp_addr, lt_smtp_addr, ls_bank, lt_bank,
           ls_with_holding_tax, lt_with_holding_tax, ls_cin_tan_exem, lt_cin_tan_exem,
           wa_sft, wa_temp, wa_set, wa_vbund, wa_title, wa_t005u.

    IF wa_al11-lifnr IS INITIAL.
*SOC by Uday Reddy CR#8000004921 on 16.03.2026.
      READ TABLE ta_setleaf INTO DATA(wa_setleaf) WITH KEY valfrom = wa_al11-account_group_code.
      IF sy-subrc = 0.
*EOC by Uday Reddy CR#8000004921 on 16.03.2026.
        READ TABLE lta_lfa1 INTO DATA(lwa_lfa1) WITH KEY emnfr = wa_al11-id
                                                         ktokk = wa_setleaf-valfrom.    "Added by Uday Reddy CR#8000004921 on 16.03.2026.
        IF sy-subrc = 0.
          wa_sft-id = wa_al11-id.
          wa_sft-vendortype = 'VEND'.
          CONCATENATE 'Id '  wa_al11-id  ' is duplicate' INTO wa_sft-message.
*      wa_sft-message = 'Id'.
*      wa_sft-date = sy-datum.
          APPEND wa_sft TO ta_sft.
          CLEAR wa_sft.
          CONTINUE. "Added by Gajanan - 05.03.2026
        ENDIF."Added by Gajanan - 05.03.2026
      ENDIF.            "Added by Uday Reddy CR#8000004921 on 13.03.2026.
    ENDIF."Added by Gajanan - 05.03.2026
*    ELSE. "Commented by Gajanan - 05.03.2026

    "Central Vendor Data
*      IF wa_al11-id IS NOT INITIAL.
*        ls_central-data-emnfr  = wa_al11-id.
*      ELSE.
*
*        READ TABLE ta_lfa1 INTO DATA(wa_lfa) INDEX 1.
*        IF sy-subrc = 0.
*          DATA(prev_lifnr) = wa_lfa-lifnr.
*          DATA(lv_lifnr) = wa_lfa-lifnr + 1.
*          ls_central-data-emnfr = lv_lifnr.
*        ENDIF.
*      ENDIF.
    ls_central-data-emnfr  = wa_al11-id.
    SHIFT wa_al11-industry_key_code RIGHT DELETING TRAILING space.
    OVERLAY wa_al11-industry_key_code WITH '0000'.
    ls_central-data-brsch  = wa_al11-industry_key_code.
*    ls_central-data-KONZS  = wa_al11- "No Mapping
***SOC by Uday Reddy CR#8000004921 on 14.04.2026.
    ls_central-data-konzs = wa_al11-account_group.
***EOC by Uday Reddy CR#8000004921 on 14.04.2026.
    ls_central-data-ktokk  = wa_al11-account_group_code.
    ls_central-data-stcd3 = wa_al11-gstnumber.
    ls_central-data-stcd5 = wa_al11-taxno.
    ls_central-data-taxbs = '0'.

    READ TABLE ta_vbund INTO wa_vbund WITH KEY valfrom = wa_al11-account_group_code.
    IF sy-subrc = 0.
      ls_central-data-vbund = wa_al11-company_code."only for Z006
    ELSE.
      ls_central-data-vbund = ''.
    ENDIF.

    "Address Data
    READ TABLE lta_title INTO wa_title WITH KEY title_medi = wa_al11-title langu = 'E'.
    IF sy-subrc = 0.
      ls_postal_addr-data-title = wa_title-title.
    ENDIF.
*    ls_postal_addr-data-title = '0002'.  "wa_al11-title.
***SOC by Uday Reddy CR#8000004648 on 27.01.2026.
*      ls_postal_addr-data-name = wa_al11-name.
    ls_postal_addr-data-name = wa_al11-tradename.
***EOC by Uday Reddy CR#8000004648 on 27.01.2026.
    ls_postal_addr-data-city = wa_al11-city.
*    ls_postal_addr-data-district = wa_al11- "No Mapping
    ls_postal_addr-data-postl_cod1 = wa_al11-pincode.
***SOC by Uday Reddy CR#8000004648 on 12.02.2026.
*      ls_postal_addr-data-street = wa_al11-address1.
*      ls_postal_addr-data-str_suppl1 = wa_al11-address1.
    ls_postal_addr-data-street = wa_al11-address2.
    ls_postal_addr-data-str_suppl1 = wa_al11-address1.
***SOC by Uday Reddy CR#8000004648 on 12.02.2026.
*    s_postal_addr-data-str_suppl2 = wa_al11-."No Mapping
    ls_postal_addr-data-country  = wa_al11-land1.
    ls_postal_addr-data-langu  = 'EN'.
***SOC by Uday Reddy CR#8000004648 on 12.02.2026.
    IF wa_al11-state CO ' 0123456789' AND wa_al11-land1 <> 'IN'.
      "Pad with leading zeros to match length of field
      wa_al11-state = |{ wa_al11-state ALPHA = IN }|.
      ls_postal_addr-data-region = wa_al11-state.
***SOC by Uday Reddy CR#8000004921 on 27.04.2026.
*    ENDIF.
***EOC by Uday Reddy CR#8000004648 on 12.02.2026.
*    ls_postal_addr-data-region = wa_al11-state.  "state
    ELSEIF wa_al11-land1 = 'IN' and wa_al11-state co ' 0123456789'.
      wa_al11-state = |{ wa_al11-state WIDTH = 2 ALIGN = RIGHT PAD = '0' }|.
      ls_postal_addr-data-region = wa_al11-state.
    ELSE.
      ls_postal_addr-data-region = wa_al11-state.
    ENDIF.
***EOC by Uday Reddy CR#8000004921 on 27.04.2026.
    ls_postal_addr-data-sort1 = wa_al11-name.

    "Company Code Data
    ls_company_data-data_key-bukrs = wa_al11-company_code.
    ls_company_data-data-akont =  wa_al11-reco_account_code.
    ls_company_data-data-zinrt =  '00'.
    ls_company_data-data-reprf =  'X'.

*      READ TABLE ta_lfa1 INTO DATA(wa_lfa1) INDEX 1.
*      IF sy-subrc = 0.
*        DATA(pre_lifnr) = wa_lfa1-lifnr.
*        ls_company_data-data-altkn = pre_lifnr.     "No Mapping
*      ENDIF.
    SHIFT wa_al11-payment_term_code RIGHT DELETING TRAILING space.
    OVERLAY wa_al11-payment_term_code WITH '0000'.
    ls_company_data-data-zterm = wa_al11-payment_term_code.   " 'CNT'. "No Mapping
    ls_company_data-data-zwels = wa_al11-payment_mode.

    "CIN Data
*      IF wa_al11-id IS NOT INITIAL.
*        ls_cin-lifnr = wa_al11-id.
*      ELSE.
*        ls_cin-lifnr = lv_lifnr.   "wa_al11-lifnr. "No Mapping
*      ENDIF.
    READ TABLE lta_ven_grp INTO DATA(wa_ven_grp) WITH KEY ven_group = wa_al11-account_group_code.
    IF sy-subrc = 0.
      IF wa_ven_grp-ven_type = 'X'.
        READ TABLE ta_lfa1 INTO DATA(wa_lfa1) WITH KEY ktokk = wa_al11-account_group_code.
        IF sy-subrc = 0.
          SORT lta_temp BY lifnr DESCENDING.
          READ TABLE lta_temp INTO wa_temp WITH KEY ktokk = wa_al11-account_group_code.
          IF sy-subrc = 0.
            prev_lifnr = wa_temp-lifnr.
            lv_lifnr = wa_temp-lifnr + 1.
            CALL FUNCTION 'CONVERSION_EXIT_ALPHA_INPUT'
              EXPORTING
                input  = lv_lifnr
              IMPORTING
                output = lv_lifnr.

            ls_company_data-data-altkn = prev_lifnr.
            ls_cin-lifnr = lv_lifnr.

          ELSE.
            prev_lifnr = wa_lfa1-lifnr.
            lv_lifnr = wa_lfa1-lifnr + 1.

            CALL FUNCTION 'CONVERSION_EXIT_ALPHA_INPUT'
              EXPORTING
                input  = lv_lifnr
              IMPORTING
                output = lv_lifnr.

            ls_company_data-data-altkn = prev_lifnr.  "wa_lfa1-lifnr.
            ls_cin-lifnr = lv_lifnr.
          ENDIF.
        ENDIF.

*        ls_company_data-data-altkn = pre_lifnr.     "No Mapping
*        ls_cin-lifnr = wa_al11-id.
      ENDIF.
    ELSE.
      MESSAGE 'Vendor group not maintained in table ZFI_VEN_GRP' TYPE 'I'.
    ENDIF.


    ls_cin-j_1ipanno = wa_al11-pan.
***SOC by Uday Reddy CR#8000004921 on 13.03.2026.
*    ls_cin-j_1issist = wa_al11-gststatus.
    " CIMMRA QA, 08.12.2026: SSI status "No" comes as 0 from CIMMRA and has
    " to be blank in SAP; any other value is taken as it is.
    ls_cin-j_1issist = wa_al11-msme.
    IF condense( CONV string( wa_al11-msme ) ) = '0'.
      CLEAR ls_cin-j_1issist.
    ENDIF.
***EOC by Uday Reddy CR#8000004921 on 13.03.2026.
***SOC by Uday Reddy CR#8000004921 on 13.04.2026.
*    ls_cin-ven_class = wa_al11-i_have_gst.
***SOC by Uday Reddy CR#8000004921 on 24.04.2026.
*    ls_cin-ven_class = wa_al11-classification.
    ls_cin-ven_class = wa_al11-gst_classification_code.
***EOC by Uday Reddy CR#8000004921 on 24.04.2026.
***EOC by Uday Reddy CR#8000004921 on 13.04.2026.

    "Purchasing Data
    ls_purchasing_data-data_key-ekorg = wa_al11-purchasing_organization_code.
***SOC by Uday Reddy CR#8000004648 on 29.01.2026.
*      READ TABLE ta_t001 INTO DATA(wa_t001) WITH KEY bukrs = wa_al11-purchasing_organization_code.
*      IF sy-subrc = 0.
*        ls_purchasing_data-data-waers = wa_t001-waers.
*      ENDIF.
    READ TABLE ta_t500w INTO DATA(wa_t500w) WITH KEY land1 = wa_al11-land1.
    IF sy-subrc = 0.
      ls_purchasing_data-data-waers = wa_t500w-waers.
***SOC by Uday Reddy CR#8000004921 on 22.04.2026.
    ELSE.
      ls_purchasing_data-data-waers = wa_al11-currency_code.
    ENDIF.
***EOC by Uday Reddy CR#8000004921 on 22.04.2026.
***EOC by Uday Reddy CR#8000004648 on 29.01.2026.
*    ls_purchasing_data-data-waers = 'INR'. "No Mapping
    ls_purchasing_data-data-webre = 'X'. "No Mapping
    READ TABLE ta_set INTO wa_set WITH KEY valfrom = wa_al11-account_group_code.
    IF sy-subrc = 0.
      IF wa_set-setname = co_dom.
        ls_purchasing_data-data-kalsk = '01'.
      ELSEIF wa_set-setname = co_imp.
        ls_purchasing_data-data-kalsk = '02'.
      ELSEIF wa_set-setname = co_imp_mrp.
        ls_purchasing_data-data-kalsk = '03'.
      ELSEIF wa_set-setname = co_dom_price.
        ls_purchasing_data-data-kalsk = '04'.
      ELSEIF wa_set-setname =  co_sez.
        ls_purchasing_data-data-kalsk = '05'.
      ENDIF.
    ELSE.
      ls_purchasing_data-data-kalsk = ''.  "incase no account grp maintained
    ENDIF.
*      ls_purchasing_data-data-kalsk = '01'. "No Mapping
    ls_purchasing_data-data-kzaut = 'X'. "No Mapping

    CLEAR lt_string_rows.
    SPLIT wa_al11-telf1 AT ';' INTO TABLE lt_string_rows.
    READ TABLE lt_string_rows INTO DATA(lwa_telf1) INDEX 1.
*      ls_purchasing_data-data-telf1 = lwa_telf1. " No mapping commented by Vema for Cr8000004648 on 27.02.2026.

    "Mobile Address
    "Need all below mapping fields
    DATA(lv_cons) = 001.
    LOOP AT lt_string_rows ASSIGNING FIELD-SYMBOL(<fs_rows>).
      CLEAR:ls_mobile_addr.
      ls_mobile_addr-country = wa_al11-land1.
      ls_mobile_addr-telephone = <fs_rows> .  " '9030222233'.
      ls_mobile_addr-caller_no = <fs_rows> .  " '9030222233'.
      ls_mobile_addr-r_3_user = '2'.   "for mobile it is 2 or for landline it is 1.
      ls_mobile_addr-consnumber = lv_cons .      " this is a sequence number field
      lv_cons = lv_cons + 001.
      APPEND ls_mobile_addr TO lt_mobile_addr.
    ENDLOOP.

    CLEAR lt_string_rows.
***SOC by Uday Reddy CR#8000004648 on 12.02.2026.
*      SPLIT wa_al11-supplierintroduceremail AT ';' INTO TABLE lt_string_rows.
    SPLIT wa_al11-email AT ';' INTO TABLE lt_string_rows.
***EOC by Uday Reddy CR#8000004648 on 02.02.2026.
    "SMTP Address
    DATA(lv_consnum) = 001.
    LOOP AT lt_string_rows ASSIGNING FIELD-SYMBOL(<fs_string_rows>).
      CLEAR: ls_smtp_addr.
      gv_num = lv_consnum.
      ls_smtp_addr-e_mail = <fs_string_rows>.   "'Gajanan.patil5@cipla.com'. "Need Mapping
      ls_smtp_addr-consnumber = lv_consnum."'001'.    "Need Mapping  this is a sequence number field
      lv_consnum = lv_consnum + 001.
      APPEND ls_smtp_addr TO lt_smtp_addr.
    ENDLOOP.

    CLEAR lt_string_rows.
    SPLIT wa_al11-account_number AT ';' INTO TABLE lt_string_rows.
    SPLIT wa_al11-account_holder_name AT ';' INTO TABLE lt_string_rows1.
***SOC by Uday Reddy CR#8000004648 on 02.02.2026.
*      SPLIT wa_al11-ifsc AT ';' INTO TABLE lt_string_rows2.

    IF wa_al11-account_group_code = 'Z002'.
      SPLIT wa_al11-swift AT ';' INTO TABLE lt_string_rows2.
    ELSE.
      SPLIT wa_al11-ifsc AT ';' INTO TABLE lt_string_rows2.
    ENDIF.
***EOC by Uday Reddy CR#8000004648 on 02.02.2026.

    LOOP AT lt_string_rows ASSIGNING FIELD-SYMBOL(<fs_string>).
      CLEAR: ls_bank.
      ls_bank-banks = wa_al11-land1.
      READ TABLE lt_string_rows2 INTO DATA(lwa_string2) INDEX sy-tabix.
      IF sy-subrc EQ 0.
        ls_bank-bankl = lwa_string2.
      ENDIF.

      READ TABLE lt_string_rows1 INTO DATA(lwa_string22) INDEX sy-tabix.
      IF sy-subrc EQ 0.
        ls_bank-koinh = lwa_string22.  "wa_al11-name.
      ENDIF.
      " CIMMRA QA, 08.12.2026: "a B is put in front of the bank account - it
      " should not come". CIMMRA's file has every account number with a
      " leading "B" (B50200116238163), and it went to SAP as it stood. One
      " leading "B" is taken off; the rest is the account number.
      DATA(lv_acct) = condense( CONV string( <fs_string> ) ).
      IF strlen( lv_acct ) > 1 AND lv_acct(1) = 'B'.
        lv_acct = lv_acct+1.
      ENDIF.
      ls_bank-bankn = lv_acct.   "wa_al11-bankn.
      APPEND ls_bank TO lt_bank.
    ENDLOOP.

    IF wa_al11-whttaxtype IS NOT INITIAL.
      ls_with_holding_tax-witht = wa_al11-whttaxtype.

      IF wa_al11-whttaxcode IS NOT INITIAL.
        ls_with_holding_tax-wt_withcd = wa_al11-whttaxcode.
      ENDIF.

      IF wa_al11-whttaxcode IS NOT INITIAL AND wa_al11-whttaxtype IS NOT INITIAL.
        ls_with_holding_tax-wt_subjct = 'X'.
        " The exemption reason ZE went on every vendor with a tax code: with
        " a reason SAP takes the line for an exemption and wants its validity
        " period and certificate - which the BP screen, filled by hand with
        " type and code only, never asked for (QA, 30.11.2026). It goes with
        " an exemption only, below.
      ENDIF.

      ls_with_holding_tax-qsrec = wa_al11-recipienttype.
      " Exemption number, rate and period go to the supplier whenever the file
      " gives them - as BP shows them when typed by hand (QA, BP 100170902,
      " 02.12.2026: 1111111111, 11.11.1900 to 12.11.1900 accepted in BP).
      " The "Enter a valid date interval in line EXEMPT" of 28.11.2026 was not
      " the 1900 dates: the file has Windows line ends, the CR stayed in the
      " last column (ExemptionTo), the date could not be read and the period
      " went to SAP with a start and no end. FETCH_DATA_AL11 removes the CR
      " since 30.11.2026, and a period whose dates cannot be read is refused
      " in ZFI_CIMMRA_BP with the values named.
      DATA lv_exrt TYPE wt_exrt.
      CLEAR lv_exrt.
      TRY.
          lv_exrt = condense( wa_al11-exemptionrate ).
        CATCH cx_sy_conversion_error.
          CLEAR lv_exrt.
      ENDTRY.
      ls_with_holding_tax-wt_exnr = condense( CONV string( wa_al11-exemptionnumber ) ).
      ls_with_holding_tax-wt_exrt = lv_exrt.
      " S/4HANA conversion 17.11.2026: the offsets took the month from +2(2),
      " which in DD.MM.YYYY is ".0" - read the date whatever its separator.
      IF wa_al11-exemptionfrom IS NOT INITIAL.
        ls_with_holding_tax-wt_exdf = lcl_cimmra_bp=>to_date( wa_al11-exemptionfrom ).
      ENDIF.
      IF wa_al11-exemptionto IS NOT INITIAL.
        ls_with_holding_tax-wt_exdt = lcl_cimmra_bp=>to_date( wa_al11-exemptionto ).
      ENDIF.
      " The reason ZE only with an exemption rate: with a reason SAP takes the
      " line for an exemption that needs its certificate - the BP screen,
      " filled by hand, leaves the reason empty (QA, 30.11.2026).
      IF lv_exrt > 0.
        ls_with_holding_tax-wt_wtexrs = 'ZE'.
      ENDIF.

      APPEND ls_with_holding_tax TO lt_with_holding_tax .
      CLEAR ls_with_holding_tax.
    ENDIF.

***SOC by Uday Reddy CR#8000004648 on 27.01.2026.

    IF wa_al11-lifnr IS NOT INITIAL.

      DATA : lv_amt TYPE p LENGTH 15 DECIMALS 2.
      CLEAR : ls_cin_tan_exem.
      CLEAR : lv_lifnr, lv_amt.
      lv_lifnr = |{ wa_al11-lifnr ALPHA = IN }|.

      lv_amt = wa_al11-exemthreshold.

      CLEAR : ls_cin_tan_exem, lt_cin_tan_exem.
      ls_cin_tan_exem-seccode = wa_al11-company_code.
      ls_cin_tan_exem-wt_exnr = wa_al11-exemptionnumber1.
      ls_cin_tan_exem-wt_exrt = wa_al11-exemptionrate1.
      " S/4HANA conversion 17.11.2026: text from the file into a date field.
      ls_cin_tan_exem-wt_exdf = lcl_cimmra_bp=>to_date( wa_al11-exemptionfrom1 ).
      ls_cin_tan_exem-wt_exdt = lcl_cimmra_bp=>to_date( wa_al11-exemptionto1 ).
      ls_cin_tan_exem-witht = wa_al11-exemwhttaxtype.
      ls_cin_tan_exem-wt_withcd = wa_al11-exemwhttaxcode.
      ls_cin_tan_exem-fiwtin_exem_thr = lv_amt.
      ls_cin_tan_exem-waers = ls_purchasing_data-data-waers.
      APPEND ls_cin_tan_exem TO lt_cin_tan_exem.

      " S/4HANA: the vendor is posted as a business partner - include ZFI_CIMMRA_BP.
      " (was CALL FUNCTION 'ZMM_RFC_VENDOR_CHANGE')
      lcl_cimmra_bp=>change(
        EXPORTING iv_lifnr   = lv_lifnr
                  is_central = ls_central
                  is_postal  = ls_postal_addr
                  is_company = ls_company_data
                  is_cin     = ls_cin
                  is_purch   = ls_purchasing_data
                  it_mobile  = lt_mobile_addr
                  it_smtp    = lt_smtp_addr
                  it_bank    = lt_bank
                  it_wtax    = lt_with_holding_tax
                  it_tan     = lt_cin_tan_exem
        IMPORTING et_error   = lt_error
                  et_success = lt_success ).
    ELSE.
***EOC by Uday Reddy CR#8000004648 on 27.01.2026.


      " S/4HANA: the vendor is posted as a business partner - include ZFI_CIMMRA_BP.
      " (was CALL FUNCTION 'ZMM_RFC_VENDOR_CREATE')
      lcl_cimmra_bp=>create(
        EXPORTING iv_lifnr   = lv_lifnr
                  is_central = ls_central
                  is_postal  = ls_postal_addr
                  is_company = ls_company_data
                  is_cin     = ls_cin
                  is_purch   = ls_purchasing_data
                  it_mobile  = lt_mobile_addr
                  it_smtp    = lt_smtp_addr
                  it_bank    = lt_bank
                  it_wtax    = lt_with_holding_tax
        IMPORTING et_error   = lt_error
                  et_success = lt_success ).

    ENDIF. "Added by Uday Reddy CR#8000004648 on 27.01.2026.

    IF lt_success IS NOT INITIAL.
      READ TABLE lt_success INTO DATA(wa_success) INDEX 1.
      IF sy-subrc = 0.
        SPLIT wa_success-message AT ';' INTO wa_sft-vendor wa_sft-msg.
        SPLIT wa_sft-msg AT ' ' INTO wa_sft-adrc wa_sft-message.
        lr_sys = sy-datum.
        CONCATENATE lr_sys+6(2) '.' lr_sys+4(2) '.' lr_sys+0(4) INTO lr_dat.

        wa_sft-date = lr_dat.
        wa_sft-id = wa_al11-id.
        wa_sft-vendortype = 'VEND'.
        APPEND wa_sft TO ta_sft.
      ENDIF.
      wa_temp-lifnr = wa_sft-vendor.
      wa_temp-ktokk = wa_al11-account_group_code.
      APPEND wa_temp TO lta_temp.

      "update MSME table ZFI_VEND_MSME
      DATA: wa_dbtable TYPE zfi_vend_msme. " Replace zmy_dbtable with your actual table name
      wa_dbtable-lifnr = wa_sft-vendor.
      wa_dbtable-msme = wa_al11-msme.

      CALL FUNCTION 'CONVERT_DATE_TO_INTERNAL'
        EXPORTING
          date_external            = wa_al11-valid_to
        IMPORTING
          date_internal            = lv_output_date
        EXCEPTIONS
          date_external_is_invalid = 1
          OTHERS                   = 2.

      wa_dbtable-datbi = lv_output_date.
      "from date
      CALL FUNCTION 'CONVERT_DATE_TO_INTERNAL'
        EXPORTING
          date_external            = wa_al11-valid_from
        IMPORTING
          date_internal            = lv_from_date
        EXCEPTIONS
          date_external_is_invalid = 1
          OTHERS                   = 2.

      wa_dbtable-datab = lv_from_date.
      wa_dbtable-v_turn = wa_al11-vendorturnover.
      wa_dbtable-uan =  wa_al11-vendoruan.
      wa_dbtable-user_n = sy-uname.
      wa_dbtable-date_n = sy-datum.
      wa_dbtable-time_n = sy-uzeit.
      wa_dbtable-pan_no = wa_al11-pan.
      wa_dbtable-vend_no = wa_al11-name.
      READ TABLE ta_t005u INTO wa_t005u WITH KEY land1 = wa_al11-land1 bland = wa_al11-state.
      IF sy-subrc = 0.
        wa_dbtable-state = wa_t005u-bezei.
      ENDIF.
*        wa_dbtable-state = wa_al11-state.
      wa_dbtable-district = wa_al11-city.
      wa_dbtable-pin_code = wa_al11-pincode.
      wa_dbtable-email_id = wa_al11-supplierintroduceremail.
*    wa_dbtable-MSME_ADDR

      MODIFY zfi_vend_msme FROM wa_dbtable.

***SOC by Uday Reddy CR#8000004648 on 30.01.2026.
      DATA: wa_zfi_tax_tab TYPE zfi_tax_tab.
      wa_zfi_tax_tab-lifnr = wa_sft-vendor.
      wa_zfi_tax_tab-txryn = wa_al11-tax_return_file.
      wa_zfi_tax_tab-adpnyn = wa_al11-aadhar_pan_linking.
      wa_zfi_tax_tab-urgyn = wa_al11-urgency_tag.
      MODIFY zfi_tax_tab FROM wa_zfi_tax_tab.
      CLEAR : wa_zfi_tax_tab.
***EOC by Uday Reddy CR#8000004648 on 30.01.2026.
      CLEAR: wa_sft,wa_success,wa_temp,wa_dbtable,lv_output_date,lv_from_date,wa_t005u.

*      wa_sftp2-message = wa_success-message.
    ENDIF.
    """"""""""""" if required error message to show in al11 file then uncomment""""""""""""""""""""""""""
***SOC by Uday Reddy CR#8000004648 on 12.02.2026.
    IF lt_error IS NOT INITIAL.
      READ TABLE lt_error INTO DATA(wa_error) INDEX 1.
      IF sy-subrc = 0.
        wa_sft-id = wa_al11-id.
        wa_sft-vendortype = 'VEND'.
        wa_sft-date = sy-datum.
        wa_sft-message = wa_error-message.
        APPEND wa_sft TO ta_sft.
      ENDIF.

      CLEAR: wa_sft,wa_error.
*      MESSAGE wa_error-message TYPE 'E'.
    ENDIF.
***EOC by Uday Reddy CR#8000004648 on 12.02.2026.
*  ENDIF.
    CLEAR: wa_al11, lt_success,lt_error,lv_lifnr,prev_lifnr,wa_lfa1,wa_set.
    CLEAR: ls_central,ls_postal_addr,ls_company_data,ls_cin,ls_purchasing_data,lt_mobile_addr,lt_smtp_addr,lt_bank.
    " 07.12.2026: the withholding tax table stayed filled for the next row.
    CLEAR: ls_with_holding_tax, lt_with_holding_tax, ls_cin_tan_exem, lt_cin_tan_exem.
*    ENDIF.
  ENDLOOP.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  SEND_DATA_AL11
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM send_data_al11 .

" Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 26.06.2026  FOR ATC
*  SELECT SINGLE * FROM zparam_table INTO wa_zparam
*     WHERE id_name = 'CIM_VNRSP' AND param_name NE ''.  "need to ask functional
 SELECT * FROM ZPARAM_TABLE   UP TO 1 ROWS INTO WA_ZPARAM WHERE ID_NAME
= 'CIM_VNRSP' AND PARAM_NAME NE ''  ORDER BY  ID_NAME ID_NUMBER .
ENDSELECT.
" Code Remediation changes S4 2025_A Conversion * *END OF CHANGE BY ABAP7 26.06.2026 FOR ATC

  IF sy-subrc IS NOT INITIAL.
    MESSAGE 'Path for AL11 not maintained' TYPE 'I'.
  ENDIF.
  IF ta_sft IS NOT INITIAL.

    SELECT lifnr,ekorg,werks,parvw,parza,lifn2 FROM wyt3
      INTO TABLE @DATA(ta_partner)
      FOR ALL ENTRIES IN @ta_sft
      WHERE lifnr = @ta_sft-vendor.

    PERFORM fill_header.

    LOOP AT ta_sft INTO wa_sft.
      wa_sftp2-id    =  wa_sft-id.
      wa_sftp2-vendor = wa_sft-vendor.
      wa_sftp2-vendortype = wa_sft-vendortype.
      wa_sftp2-date   = wa_sft-date.
      READ TABLE ta_partner INTO DATA(wa_partner) WITH KEY lifnr = wa_sft-vendor.
      IF sy-subrc = 0.
        "S.O.A by Vema Cr8000004648 on 27.02.2026.
        DATA(lv_index) = sy-tabix.
" Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 26.06.2026  FOR ATC
        LOOP AT ta_partner INTO DATA(wa_partner2) FROM lv_index. "#EC CI_NOORDER
" Code Remediation changes S4 2025_A Conversion * *END OF CHANGE BY ABAP7 26.06.2026  FOR ATC
          IF wa_partner-lifnr <> wa_partner2-lifn2.
            EXIT.
          ELSE.
            CONCATENATE wa_sftp2-part_func wa_partner2-parvw INTO  wa_sftp2-part_func SEPARATED BY '-'.
          ENDIF.
        ENDLOOP.
        CLEAR : lv_index,wa_partner2.
        "E.O.A by Vema Cr8000004648 on 27.02.2026.
        wa_sftp2-plant = wa_partner-werks.
*        wa_sftp2-part_func = wa_partner-parvw.
        wa_sftp2-part_count = wa_partner-parza.
        wa_sftp2-ref = wa_partner-lifn2.
      ENDIF.

      wa_sftp2-message = wa_sft-message.
      APPEND wa_sftp2 TO ta_sftp2.
      CLEAR: wa_sftp2,wa_sft.
    ENDLOOP.
  ENDIF.
*  PERFORM fill_header.


  htab = cl_abap_char_utilities=>horizontal_tab.
  DATA(lv_count) = lines( ta_sftp2 ).
  IF ta_sftp2[] IS NOT INITIAL AND lv_count > 1.

    DATA(lv_variant) = syst-slset.

    CLEAR : gv_al11_path.
*    wa_zparam-param_name = 'D:\Cimmra\OUTGOING'.

*    DATA: lv_date     TYPE sy-datum,
*          lv_ddmmyyyy TYPE char10.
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
      LOOP AT ta_sftp2 INTO wa_sftp2.

        CONCATENATE
          wa_sftp2-id
          wa_sftp2-vendor
          wa_sftp2-vendortype
          wa_sftp2-date
          wa_sftp2-plant
          wa_sftp2-part_func
          wa_sftp2-part_count
          wa_sftp2-ref
          wa_sftp2-message
         INTO lv_string SEPARATED BY co_comma.   "co_pipeline.

        TRANSFER lv_string TO gv_al11_path.
        CLEAR: lv_string, wa_sftp2.
      ENDLOOP.
    ENDIF.
    CLOSE DATASET gv_al11_path.
    MESSAGE 'Data Sent Successfully' TYPE 'S'.

  ELSE.
    " Say why - in a background job each reason goes to the job log.
    IF gt_why IS INITIAL.
      MESSAGE: 'No Records Found '  TYPE 'I'.
    ELSE.
      LOOP AT gt_why INTO DATA(lv_why).
        MESSAGE lv_why TYPE 'S'.
      ENDLOOP.
      DATA(lv_why1) = |No Records Found - { gt_why[ 1 ] }|.
      MESSAGE lv_why1 TYPE 'I'.
    ENDIF.
  ENDIF.
ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  FILL_HEADER
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
FORM fill_header .
  wa_sftp2-id     = 'Id' .  "EMNFR
  wa_sftp2-vendor  = 'SAPVendorNo'.
  wa_sftp2-vendortype = 'VendorType'.
  wa_sftp2-date   = 'CreatedOnDate'.
  wa_sftp2-plant  = 'Plant'.
  wa_sftp2-part_func = 'PartnerFunction'.
  wa_sftp2-part_count = 'PartnerCounter'.
  wa_sftp2-ref = 'ReftoOthervVendor'.
  wa_sftp2-message = 'Message'.
  APPEND wa_sftp2 TO ta_sftp2.
  CLEAR wa_sftp2.
ENDFORM.