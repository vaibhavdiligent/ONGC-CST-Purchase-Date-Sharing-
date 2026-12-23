*&---------------------------------------------------------------------*
*& Report  ZSD_MMS_SUCC_FACT_UPLD
*&
*&---------------------------------------------------------------------*
* Title             : ZSD_MMS_SUCC_FACT_UPLD
* Author            : Prashant Shetty
* Program Type      : Executable
* Creation Date     : 23.10.2019
* Transaction       : ZSD_MMS_SF_UPLD
* Functional design : Amit Dabholkar
* Technical design  : Prashant Shetty
* Change request    : 8000005658
* Transport request : CRDK965045
* Description       : Success Factor Master Upload from AL11 for MMS Project
*                     Enhancement : Definition Name : CUSTOMER_ADD_DATA
*                     Method      : CHECK_ALL_DATA
*                     Method      : SAVE_DATA
*&---------------------------------------------------------------------*
*----------------------------------------------------------------------*
* Modification Information
* Date            : 27.10.2020
* Author          : Prashant S
* Functional      : Sandeep More
* Change request  : 8000006749
* Transport number: CRDK974132
* Description     : Add new tax condition logic
*----------------------------------------------------------------------*
*----------------------------------------------------------------------*
* Modification Information
* Date            : 02.11.2020
* Author          : Prashant S
* Functional      : Sandeep More
* Change request  : 8000006749
* Transport number: CRDK974310
* Description     : Multiple Al11 Files read
*----------------------------------------------------------------------*
* Modification Information
* Date            : 28.06.2024
* Author          : Gauri Tandel
* Functional      : Sai Sampath
* Change request  : 8000003597
* Transport number: CRDK991549
* Description     : added validation for KNA1-KTOKD
*----------------------------------------------------------------------*
* Modification Information
* Date            : 07.12.2026
* Description     : CRQ test of 07.12.2026
*   - 6 of the 22 employees of report_IPROMO_07260111.csv were not
*     created: a line without any quoted value was split at '|' instead
*     of at the comma, so the whole line was taken as the employee code.
*   - The log said "Account 1040052962 has been created ..." (S/4HANA's
*     text of message F2 170): it reads "Customer <number> has been
*     created for company code 1000 sales area 1000/10/11" again. A new
*     customer's company code and sales area are read again after the
*     save; one that is missing is said in the log.
*   - Every employee of the file has a line in the log: one SAP gave
*     neither a success nor an error message for had none. The job log
*     says how many rows were read, are created and are changed.
*   - Log lines of a second file or run in the same seconds no longer
*     take the place of the lines before them.
*   - The file was never archived and was deleted all the same: the
*     archive folder was looked for one level up as "Archieve", and
*     ARCHIVFILE_SERVER_TO_SERVER cuts paths at 70 characters. It is
*     copied to <inbound folder>/Archive/ (as ZSD_MMS_RESIGNED_CUST_UPD
*     does) and deleted only when the copy is written.
*   - File names: listed with EPS2_GET_DIRECTORY_LISTING (names over 40
*     characters were cut), extension read after the last dot (a name
*     like report_IPROMO_071226161401.csv.csv was passed over in
*     silence), path closed with "/", every reason for not reading a file
*     said in the job log.
*   - Licence rows of the file before are not written again with the next.
*----------------------------------------------------------------------*
* Modification Information
* Date            : 06.12.2026
* Description     : QA - "duplicate employee records, one per change in
*                   the input file". An employee was looked for by the
*                   search term of the customer's address (ADRC-SORT1)
*                   only. In S/4HANA the code is the business partner's
*                   search term (BUT000-BU_SORT1) - the partner's address
*                   interface has no search term - so an employee created
*                   in S/4HANA was not found and created again at every
*                   upload. CUSTOMER_CHEK now asks both; an employee named
*                   twice in one file is created once; duplicates of
*                   earlier runs are named in the log.
*----------------------------------------------------------------------*
* Modification Information
* Date            : 11.12.2026
* Description     : "Changes of an existing record (address, phone
*                   number, e-mail) are not updated in BP."
*   - On a change the address, the mobile number and the e-mail address
*     were sent with the customer only. In S/4HANA SAP takes a customer's
*     address from its business partner and ignores what comes with the
*     customer, so BP never showed the change - while the log said
*     "Changes have been made". They are now sent to the partner's
*     standard address, named by its GUID (BUT020), as ZFI_VEND_HONC does.
*   - After a change the mobile, the e-mail and the address are read
*     again; what SAP did not take is said in the log.
*   - A new mobile number SAP refuses (AM 605) no longer costs the change:
*     the rest is saved and the log names the number.
*   - SAP's address memory is emptied with the partner's buffers.
*----------------------------------------------------------------------*
* Date            : 18.12.2026
* Description     : A new mobile number SAP refuses as the DEFAULT mobile
*                   (AM 605 - the system keeps a default as a period, and
*                   refuses a flagged number on an address that has
*                   numbers; ZFI_VEND_HONC defect 764, customer general
*                   data BP 1000669723) is sent again as a mobile number
*                   without the flag before the change is posted without
*                   it. The log says when the number is on the partner
*                   but not as its default mobile number.
*----------------------------------------------------------------------*
* Date            : 11.12.2026 (2)
* Description     : "Address is not properly updated" - CRQ, partner
*                   1040052984: a short new address stood in the street
*                   line, above streets 2-5 of the address before.
*   - The address of the file is one text cut into five lines of 40
*     (street, street 2, 3, 4, 5). On a change the five lines are now
*     sent together, the empty ones too, so a shorter address empties the
*     lines it no longer fills - as XD02 did in ECC. A file without an
*     address (street "NA") leaves the other lines as they are.
*   - The read after the change checks all five lines. The fifth line
*     (STREET4, dictionary type LOCATION) is compared through a field of
*     type ADRC-LOCATION: TO_UPPER did not take it - syntax error "must
*     be a character-like data object" at activation, corrected the same
*     day.
*----------------------------------------------------------------------*
* Date            : 23.12.2026
* Description     : ZSD_MMS_DOC_UPLD, CRQ: every second new doctor was
*                   refused with "Parameter IV_X_SAVE is ' ' for FM
*                   BUPA_CREATE_FROM_DATA. It should be 'A'" - a step
*                   between two records had left the business partner's
*                   memory of its unit of work. This program has no credit
*                   step, but the same two places are closed here:
*   - every employee starts with the partner's memory emptied, whatever
*     the step before left;
*   - the licence row of a new employee (ZSD_LICENSE_CHK) is committed
*     with BAPI_TRANSACTION_COMMIT (WAIT) and followed by a clean start;
*     a row or a commit that did not go through is said in the job log.
*----------------------------------------------------------------------*
REPORT zsd_mms_succ_fact_upld.

*----------------------------------------------------------------------*
*  T Y P E S                                                           *
*----------------------------------------------------------------------*
TYPES : BEGIN OF ty_msg,
          old_emp   TYPE ad_sort1,
          cust_name TYPE string,
          message   TYPE string,
        END OF ty_msg,

        BEGIN OF ty_file,
          title          TYPE ad_titletx,
          name1          TYPE kna1-name1,
          name2          TYPE kna1-name2,
          name3          TYPE kna1-name3,
          name4          TYPE kna1-name4,
          search_term1   TYPE ad_sort1ul,
          search_term2   TYPE ad_sort1ul,
          street         TYPE ad_street,
          street1        TYPE ad_strspp2,
          street2        TYPE ad_strspp3,
          street3        TYPE ad_strspp3,
          street4        TYPE location,
          post_code      TYPE ad_pstcd1,
          city           TYPE ad_city1,
          country        TYPE land1,
          region         TYPE regio,
          mbl            TYPE ad_mbnmbr1,
          email          TYPE ad_smtpadr,
          attribute1     TYPE kna1-katr1,
          corporate_grp  TYPE kna1-konzs,
          recon_acc      TYPE knb1-akont,
          sort_key       TYPE knb1-zuawa,
          cust_grp       TYPE knvv-kdgrp,
          currency       TYPE knvv-waers,
          cust_pric_proc TYPE knvv-kalks,
          cust_stats_grp TYPE knvv-versg,
          shp_cond       TYPE knvv-vsbed,
          dvl_plant      TYPE knvv-vwerk,
          act_plant      TYPE kna1-werks,
          max_part_dlv   TYPE knvv-antlf,
          acc_assmt_grp  TYPE knvv-ktgrd,
          taxkd01        TYPE knvi-taxkd,
          taxkd02        TYPE knvi-taxkd,
          taxkd03        TYPE knvi-taxkd,
          taxkd04        TYPE knvi-taxkd,
          taxkd05        TYPE knvi-taxkd,
          taxkd06        TYPE knvi-taxkd,
          cust_grp5      TYPE knvv-kvgr5,
          appoint_date   TYPE char10,
          profit_centre  TYPE ltext,
          cost_centre    TYPE ltext,
          position_id    TYPE ltext,
          bhq            TYPE ltext,
        END OF ty_file,

        BEGIN OF ty_file2,
          kunnr          TYPE kna1-kunnr,
          title          TYPE ad_titletx,
          name1          TYPE kna1-name1,
          name2          TYPE kna1-name2,
          name3          TYPE kna1-name3,
          name4          TYPE kna1-name4,
          search_term1   TYPE ad_sort1ul,
          search_term2   TYPE ad_sort1ul,
          street         TYPE ad_street,
          street1        TYPE ad_strspp2,
          street2        TYPE ad_strspp3,
          street3        TYPE ad_strspp3,
          street4        TYPE location,
          post_code      TYPE ad_pstcd1,
          city           TYPE ad_city1,
          country        TYPE land1,
          region         TYPE regio,
          mbl            TYPE ad_mbnmbr1,
          email          TYPE ad_smtpadr,
          attribute1     TYPE kna1-katr1,
          corporate_grp  TYPE kna1-konzs,
          recon_acc      TYPE knb1-akont,
          sort_key       TYPE knb1-zuawa,
          cust_grp       TYPE knvv-kdgrp,
          currency       TYPE knvv-waers,
          cust_pric_proc TYPE knvv-kalks,
          cust_stats_grp TYPE knvv-versg,
          shp_cond       TYPE knvv-vsbed,
          dvl_plant      TYPE knvv-vwerk,
          act_plant      TYPE kna1-werks,
          max_part_dlv   TYPE knvv-antlf,
          acc_assmt_grp  TYPE knvv-ktgrd,
          taxkd01        TYPE knvi-taxkd,
          taxkd02        TYPE knvi-taxkd,
          taxkd03        TYPE knvi-taxkd,
          taxkd04        TYPE knvi-taxkd,
          taxkd05        TYPE knvi-taxkd,
          taxkd06        TYPE knvi-taxkd,
          cust_grp5      TYPE knvv-kvgr5,
          appoint_date   TYPE char10,
          profit_centre  TYPE ltext,
          cost_centre    TYPE ltext,
          position_id    TYPE ltext,
          bhq            TYPE ltext,
        END OF ty_file2,

        BEGIN OF ty_adrc,
          addrnumber TYPE adrc-addrnumber,
          sort1      TYPE adrc-sort1,
        END OF ty_adrc,

        BEGIN OF ty_kna1,
          kunnr TYPE kna1-kunnr,
          adrnr TYPE kna1-adrnr,
          ktokd TYPE kna1-ktokd, "added by Gauri Tandel - 8000003597 - 27.06.2024
          sort1 TYPE adrc-sort1,
        END OF ty_kna1,

        BEGIN OF ty_reg,
          regio_cd TYPE zsd_mms_region-regio_cd,
          state    TYPE zsd_mms_region-state,
        END OF ty_reg,

        BEGIN OF ty_tvk1,
          spras TYPE tvk1t-spras,
          katr1 TYPE tvk1t-katr1,
          vtext TYPE tvk1t-vtext,
        END OF ty_tvk1,

        BEGIN OF ty_mini_reg,
          mini_regio TYPE zsd_mms_mini_reg-mini_regio,
          werks      TYPE zsd_mms_mini_reg-werks,
          act_plant  TYPE zsd_mms_mini_reg-act_plant,
        END OF ty_mini_reg,

        BEGIN OF ty_hdquat,
          hdq_code TYPE zsd_mms_loc_code-hdq_code,
          hdq_name TYPE zsd_mms_loc_code-hdq_name,
        END OF ty_hdquat,

        BEGIN OF ty_license,
          kunnr  TYPE kunnr,
          werks  TYPE werks_d,
          apt_dt TYPE zappoint_dt,
        END OF ty_license.


*----------------------------------------------------------------------*
*  D A T A                                                             *
*----------------------------------------------------------------------*
DATA : ta_msg      TYPE TABLE OF ty_msg,
       wa_msg      TYPE ty_msg,
       ta_file     TYPE TABLE OF ty_file,
       wa_file     TYPE ty_file,
       ta_xd01     TYPE TABLE OF ty_file,
       wa_xd01     TYPE ty_file,
       ta_xd02     TYPE TABLE OF ty_file2,
       wa_xd02     TYPE ty_file2,
       ta_reg      TYPE TABLE OF ty_reg,
       wa_reg      TYPE ty_reg,
       ta_tvk1     TYPE TABLE OF ty_tvk1,
       wa_tvk1     TYPE ty_tvk1,
       ta_kna1     TYPE TABLE OF ty_kna1,
       wa_kna1     TYPE ty_kna1,
       ta_mini_reg TYPE TABLE OF ty_mini_reg,
       wa_mini_reg TYPE ty_mini_reg,
       ta_hdquat   TYPE TABLE OF ty_hdquat,
       wa_hdquat   TYPE ty_hdquat,
       ta_adrc     TYPE TABLE OF ty_adrc,
       wa_adrc     TYPE ty_adrc,
       ta_lic_chk  TYPE TABLE OF zsd_license_chk,
       wa_lic_chk  TYPE zsd_license_chk,
       ta_license  TYPE TABLE OF ty_license,
       wa_license  TYPE ty_license.

DATA : ta_suc_fact TYPE TABLE OF zsd_mms_suc_fact,
       wa_suc_fact TYPE zsd_mms_suc_fact.

DATA : ta_bdcdata LIKE bdcdata OCCURS 0 WITH HEADER LINE,
       ta_mess    LIKE bdcmsgcoll OCCURS 0 WITH HEADER LINE,
       wa_ctu     TYPE ctu_params.

*----------------------------------------------------------------------*
*  CONSTANTS                                                           *
*----------------------------------------------------------------------*
CONSTANTS :co_pfile      TYPE char10     VALUE 'P_FILE',
           co_msgtyp     TYPE char1      VALUE 'S',
           co_id_path    TYPE char20     VALUE 'ZMMS_SFEMP', "Success Factor Employee
           co_file       TYPE char40     VALUE 'report_IPROMO*',
           co_id_num1    TYPE numc3      VALUE '001',
           co_bukrs      TYPE bukrs      VALUE '1000',
           co_vkorg      TYPE vkorg      VALUE '1000',
           co_vtweg      TYPE vtweg      VALUE '10',
           co_spart      TYPE spart      VALUE '11',
           co_ktokd      TYPE ktokd      VALUE 'ZDOF',
           co_x          TYPE c          VALUE 'X',
           co_country    TYPE char2      VALUE 'IN',
           co_na         TYPE char2      VALUE 'NA',
           co_recon      TYPE knb1-akont VALUE '2270001',
           co_sort       TYPE knb1-zuawa VALUE '000',
           co_custgrp    TYPE knvv-kdgrp VALUE 'MF',
           co_curr       TYPE knvv-waers VALUE 'INR',
           co_custpric   TYPE knvv-kalks VALUE 'A',
           co_custstats  TYPE knvv-versg VALUE '1',
           co_shpcon     TYPE knvv-vsbed VALUE '01',
*           co_dlvplnt    TYPE knvv-vwerk VALUE '1116',
           co_maxpartdlv TYPE antlf VALUE '9',
           co_accasgn    TYPE knvv-ktgrd VALUE '01',
           co_tax1       TYPE knvi-taxkd VALUE '1',
           co_tax2       TYPE knvi-taxkd VALUE '1',
           co_tax3       TYPE knvi-taxkd VALUE '1',
           co_tax4       TYPE knvi-taxkd VALUE '1',
           co_tax5       TYPE knvi-taxkd VALUE '1',
           co_tax6       TYPE knvi-taxkd VALUE '0',
           co_paymt      TYPE knvv-zterm VALUE '0001',
           co_lang       TYPE char2      VALUE 'EN',
           co_40         TYPE i  VALUE '30',
           co_update     TYPE char1 VALUE 'S',
           co_display    TYPE char1 VALUE 'N'.

*----------------------------------------------------------------------*
*  S E L E C T - O P T I O N S  &  P A R A M E T E R S                 *
*----------------------------------------------------------------------*
PARAMETERS: p_file TYPE rlgrap-filename DEFAULT TEXT-003. "OBLIGATORY.


*----------------------------------------------------------------------*
*  INITIALIZATION                                                      *
*----------------------------------------------------------------------*
INITIALIZATION.

  wa_ctu-updmode = co_update.
  wa_ctu-dismode = co_display.
  wa_ctu-defsize = abap_true.

  REFRESH : ta_msg,ta_file,ta_reg,ta_mini_reg,ta_tvk1,ta_xd01,ta_xd02,
            ta_kna1,ta_adrc,ta_hdquat,ta_bdcdata,ta_mess,ta_lic_chk.

*----------------------------------------------------------------------*
*  SELECTION-SCREEN OUTPUT                                             *
*----------------------------------------------------------------------*
AT SELECTION-SCREEN OUTPUT.
  LOOP AT SCREEN.
    IF screen-name = co_pfile.
      screen-input = 0.
      screen-output = 1.
      MODIFY SCREEN.
    ENDIF.
  ENDLOOP.

*----------------------------------------------------------------------*
* LCL_DOC_BP - the employee as a business partner with the customer role
*
* S/4HANA conversion, 02.12.2026 - "BP / customer not getting created"
* (QA, report_IPROMO_20261202). In ECC this report created the field staff
* from SuccessFactors with XD01 / XD02 by batch input.
* The remediation of 30.06.2026 replaced the batch input with
* CMD_EI_API=>MAINTAIN_BAPI, which in S/4HANA does not create a customer:
* a customer is the customer role of a business partner, and only the
* business partner API (CL_MD_BP_MAINTAIN) creates both. The same is done
* here for every employee, with the values the batch input typed:
*   - business partner: organisation, BP grouping and roles of account
*     group ZDOF (CVI customising), name 1-4, search terms, title, the
*     address with mobile number and e-mail;
*   - customer: account group ZDOF, attribute 1 (from the field / non-
*     field text), group key (manager), the central texts profit centre,
*     cost centre, position ID and BHQ (text IDs 12-15, lines 2-5 of the XD01
*     text screen), company code 1000 (sort key 000, payment history), sales
*     area 1000/10/11 (customer group MF, INR, pricing procedure A,
*     statistics group 1, order combination, shipping condition 01,
*     delivering plant of the mini region, account assignment group 01,
*     customer group 5 from the file) and the tax classifications of India
*     in the order the XD01 screen listed them: 1, 0, 1, 1, 1, 1.
*   The appointment date and the plant go to ZSD_LICENSE_CHK, as the XD01
*   screen 4000 (BAdI CUSTOMER_ADD_DATA) did - see RUN_BDC_XD01.
* The remediation also sent no task for a new customer, the title text into
* the title key, all six tax classifications into ONE line without country
* and category, an empty e-mail line without task, the licence plant into
* KNA1-WERKS (the customer's own plant), texts and mobile numbers of every
* employee before to the next one (LT_TEXT / LT_PHONE never cleared), the
* licence date as DD.MM.YYYY into a date field, and committed no change.
*
* What other uploads taught (Cipla, 11.2026): validation leftovers and a
* failed record are discarded with BAPI_TRANSACTION_ROLLBACK, the partner,
* customer and supplier buffers are emptied after every record, the
* commit's RETURN is read, and a creation is checked afterwards - with
* postprocessing active SAP saves the partner and parks the customer error
* in MDS_PPO2.
*
* Messages go back in the batch input's format (BDCMSGCOLL), so the log
* table ZSD_MMS_DOC_LOG and the credit limit update in MESSAGE_LOG work as
* before: a new customer reports F2 170 with the customer number.
*----------------------------------------------------------------------*
CLASS lcl_doc_bp DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS create
      IMPORTING is_doc  TYPE ty_file
      EXPORTING et_mess TYPE tab_bdcmsgcoll.
    CLASS-METHODS change
      IMPORTING is_doc  TYPE ty_file2
      EXPORTING et_mess TYPE tab_bdcmsgcoll.
    "! A clean start for the next record after something outside this class
    "! has closed a unit of work - the licence row of a new employee (form
    "! RUN_BDC_XD01). IV_UNDO: what is not committed is rolled back first.
    "! A partner memory left behind refuses the next customer with
    "! "Parameter IV_X_SAVE is ' ' for FM BUPA_CREATE_FROM_DATA"
    "! (ZSD_MMS_DOC_UPLD, CRQ 23.12.2026).
    CLASS-METHODS fresh_start
      IMPORTING iv_undo TYPE abap_bool DEFAULT abap_false.
  PRIVATE SECTION.
    CONSTANTS: c_ins    TYPE c LENGTH 1 VALUE 'I',
               c_upd    TYPE c LENGTH 1 VALUE 'U',
               c_org    TYPE bu_type    VALUE '2',
               " A mobile number is a telephone entry with R_3_USER 3.
               c_mobile TYPE c LENGTH 1 VALUE '3',
               " The language of the central texts (the remediation's 'EN',
               " cut to one character, was E as well).
               c_tlang  TYPE spras      VALUE 'E'.
    TYPES tt_role TYPE STANDARD TABLE OF bu_role WITH EMPTY KEY.

    CLASS-METHODS post
      IMPORTING is_doc    TYPE ty_file2
                iv_create TYPE abap_bool
      EXPORTING et_mess   TYPE tab_bdcmsgcoll.
    CLASS-METHODS save
      IMPORTING is_data   TYPE cvis_ei_extern
      CHANGING  ct_mess   TYPE tab_bdcmsgcoll
      RETURNING VALUE(rv) TYPE abap_bool.
    CLASS-METHODS discard.
    CLASS-METHODS reset_bp.
    "! A text as message 00 001 (&1&2&3&4), which FORMAT_MESSAGE turns back
    "! into the text for the log table.
    CLASS-METHODS err
      IMPORTING iv_text TYPE clike
      CHANGING  ct_mess TYPE tab_bdcmsgcoll.
    CLASS-METHODS ret
      IMPORTING is_ret  TYPE bapiret2
      CHANGING  ct_mess TYPE tab_bdcmsgcoll.
    "! The title key for the file's title text ("DR." -> its key in TSAD3T).
    CLASS-METHODS title_key
      IMPORTING iv_text   TYPE clike
      RETURNING VALUE(rv) TYPE ad_title.
    "! A text ID of the customer's central texts as the system has it (TTXID,
    "! object KNA1): '12' as it is, or filled up with zeros ('0012').
    CLASS-METHODS text_id
      IMPORTING iv_id     TYPE clike
      RETURNING VALUE(rv) TYPE tdid.
    "! The tax categories of India in the order XD01 listed them (TSTL).
    CLASS-METHODS tax_types
      RETURNING VALUE(rt) TYPE string_table.
    "! The reconciliation account new employees get: the one most of them
    "! have in the company code, else the program's own constant.
    CLASS-METHODS recon
      RETURNING VALUE(rv) TYPE akont.
    "! Set when SAP's address memory could not be emptied (ADDR_MEMORY_CLEAR);
    "! said with the telephone refusal it may explain.
    CLASS-DATA mv_addr_kept TYPE abap_bool.
    CLASS-DATA: mt_tax  TYPE string_table,
                mv_taxr TYPE abap_bool,
                mv_akon TYPE akont.
ENDCLASS.


CLASS lcl_doc_bp IMPLEMENTATION.

  METHOD create.
    DATA ls_doc TYPE ty_file2.
    MOVE-CORRESPONDING is_doc TO ls_doc.
    CLEAR ls_doc-kunnr.
    post( EXPORTING is_doc = ls_doc iv_create = abap_true IMPORTING et_mess = et_mess ).
  ENDMETHOD.

  METHOD change.
    post( EXPORTING is_doc = is_doc iv_create = abap_false IMPORTING et_mess = et_mess ).
  ENDMETHOD.

  METHOD err.
    DATA lv_t TYPE c LENGTH 200.
    lv_t = iv_text.
    APPEND VALUE bdcmsgcoll( msgtyp = 'E' msgid = '00' msgnr = '001' msgspra = sy-langu
                             msgv1 = lv_t(50) msgv2 = lv_t+50(50)
                             msgv3 = lv_t+100(50) msgv4 = lv_t+150(50) ) TO ct_mess.
  ENDMETHOD.

  METHOD ret.
    " SAP's messages as they come, but never as S: a success message with a
    " first variable starts the credit limit update in MESSAGE_LOG.
    DATA(lv_ty) = COND bdc_mart( WHEN is_ret-type CA 'EAX' THEN 'E' ELSE 'W' ).
    IF is_ret-id IS NOT INITIAL.
      APPEND VALUE bdcmsgcoll( msgtyp = lv_ty msgid = is_ret-id msgnr = is_ret-number msgspra = sy-langu
                               msgv1 = is_ret-message_v1 msgv2 = is_ret-message_v2
                               msgv3 = is_ret-message_v3 msgv4 = is_ret-message_v4 ) TO ct_mess.
    ELSE.
      err( EXPORTING iv_text = is_ret-message CHANGING ct_mess = ct_mess ).
      ct_mess[ lines( ct_mess ) ]-msgtyp = lv_ty.
    ENDIF.
  ENDMETHOD.

  METHOD title_key.
    CLEAR rv.
    DATA(lv_in) = to_upper( condense( CONV string( iv_text ) ) ).
    IF lv_in IS INITIAL.
      RETURN.
    ENDIF.
    IF lv_in CO '0123456789'.
      rv = |{ lv_in ALPHA = IN WIDTH = 4 }|.
      RETURN.
    ENDIF.
    DATA(lv_bare) = lv_in.
    REPLACE ALL OCCURRENCES OF `.` IN lv_bare WITH ``.
    SELECT title, title_medi FROM tsad3t WHERE langu = @sy-langu INTO TABLE @DATA(lt_t).
    LOOP AT lt_t INTO DATA(ls_t).
      DATA(lv_tm) = to_upper( condense( CONV string( ls_t-title_medi ) ) ).
      DATA(lv_tb) = lv_tm.
      REPLACE ALL OCCURRENCES OF `.` IN lv_tb WITH ``.
      IF lv_tm = lv_in OR lv_tb = lv_bare.
        rv = ls_t-title.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD text_id.
    DATA(lv_as) = CONV tdid( iv_id ).
    DATA(lv_nn) = CONV tdid( |{ condense( CONV string( iv_id ) ) WIDTH = 4 ALIGN = RIGHT PAD = '0' }| ).
    SELECT SINGLE tdid FROM ttxid
      WHERE tdobject = 'KNA1' AND ( tdid = @lv_as OR tdid = @lv_nn )
      INTO @rv.
    IF rv IS INITIAL.
      " Not in the system: sent as it is, and SAP's message names it.
      rv = lv_as.
    ENDIF.
  ENDMETHOD.

  METHOD tax_types.
    IF mv_taxr = abap_false.
      TYPES: BEGIN OF lty_tstl,
               tatyp TYPE tatyp,
               lfdnr TYPE lfdnr,
             END OF lty_tstl.
      DATA lt_tstl TYPE STANDARD TABLE OF lty_tstl WITH EMPTY KEY.
      SELECT tatyp, lfdnr FROM tstl WHERE talnd = @co_country
        ORDER BY lfdnr, tatyp INTO CORRESPONDING FIELDS OF TABLE @lt_tstl.
      LOOP AT lt_tstl INTO DATA(ls_tstl).
        APPEND CONV string( ls_tstl-tatyp ) TO mt_tax.
      ENDLOOP.
      mv_taxr = abap_true.
    ENDIF.
    rt = mt_tax.
  ENDMETHOD.

  METHOD recon.
    IF mv_akon IS INITIAL.
      TYPES: BEGIN OF lty_ak,
               akont TYPE akont,
               cnt   TYPE i,
             END OF lty_ak.
      DATA lt_ak TYPE STANDARD TABLE OF lty_ak WITH EMPTY KEY.
      SELECT b~akont, COUNT( * ) AS cnt
        FROM knb1 AS b INNER JOIN kna1 AS a ON a~kunnr = b~kunnr
        WHERE a~ktokd = @co_ktokd AND b~bukrs = @co_bukrs AND b~akont <> @space
        GROUP BY b~akont
        INTO CORRESPONDING FIELDS OF TABLE @lt_ak.
      SORT lt_ak BY cnt DESCENDING.
      mv_akon = COND #( WHEN lt_ak IS NOT INITIAL THEN lt_ak[ 1 ]-akont
                        ELSE |{ co_recon ALPHA = IN WIDTH = 10 }| ).
    ENDIF.
    rv = mv_akon.
  ENDMETHOD.

  METHOD post.
    CLEAR: et_mess, mv_addr_kept.
    " Every record starts with the partner's memory emptied, whatever the
    " step before it left there (ZSD_MMS_DOC_UPLD, CRQ 23.12.2026).
    reset_bp( ).
    DATA: ls_data TYPE cvis_ei_extern,
          lv_guid TYPE bu_partner_guid,
          lv_bp   TYPE bu_partner,
          lv_adrn TYPE ad_addrnum.
    DATA(lv_task) = COND char1( WHEN iv_create = abap_true THEN c_ins ELSE c_upd ).

    " ---- the partner behind the customer --------------------------------
    IF iv_create = abap_true.
      TRY.
          lv_guid = cl_system_uuid=>if_system_uuid_static~create_uuid_x16( ).
        CATCH cx_uuid_error.
          err( EXPORTING iv_text = 'No GUID could be generated for the new business partner'
               CHANGING  ct_mess = et_mess ).
          RETURN.
      ENDTRY.
    ELSE.
      SELECT SINGLE partner_guid FROM cvi_cust_link WHERE customer = @is_doc-kunnr INTO @lv_guid.
      IF lv_guid IS INITIAL.
        err( EXPORTING iv_text = |Customer { is_doc-kunnr ALPHA = OUT } has no business partner (CVI_CUST_LINK)|
             CHANGING  ct_mess = et_mess ).
        RETURN.
      ENDIF.
      SELECT SINGLE partner FROM but000 WHERE partner_guid = @lv_guid INTO @lv_bp.
      SELECT SINGLE adrnr FROM kna1 WHERE kunnr = @is_doc-kunnr INTO @lv_adrn.
    ENDIF.
    ls_data-partner-header-object_task                  = lv_task.
    ls_data-partner-header-object_instance-bpartnerguid = lv_guid.
    ls_data-customer-header-object_task                 = lv_task.
    IF iv_create = abap_false.
      ls_data-customer-header-object_instance-kunnr = is_doc-kunnr.
    ENDIF.

    " ---- customer: general data -----------------------------------------
    " Only what has a value is sent: an empty value would clear the field.
    IF iv_create = abap_true.
      ls_data-customer-central_data-central-data-ktokd  = co_ktokd.
      ls_data-customer-central_data-central-datax-ktokd = abap_true.
    ENDIF.
    IF is_doc-attribute1 IS NOT INITIAL.
      ls_data-customer-central_data-central-data-katr1  = is_doc-attribute1.
      ls_data-customer-central_data-central-datax-katr1 = abap_true.
    ENDIF.
    IF is_doc-corporate_grp IS NOT INITIAL.
      ls_data-customer-central_data-central-data-konzs  = is_doc-corporate_grp.
      ls_data-customer-central_data-central-datax-konzs = abap_true.
    ENDIF.

    " ---- customer: central texts, lines 2-5 of the XD01 text screen ------
    " The text IDs of those lines for account group ZDOF are 12 Profit_centre,
    " 13 Cost_centre, 14 Position_id, 15 Bhq (BP, customer 1040006269, QA
    " 03.12.2026). The remediation's Z002-Z005 do not exist - "Text ID Z005
    " is not valid for object KNA1" refused every employee. The ID is taken
    " as the system has it (TTXID): 12 or 0012.
    TYPES: BEGIN OF lty_txt,
             id  TYPE tdid,
             val TYPE string,
           END OF lty_txt,
           lty_txt_t TYPE STANDARD TABLE OF lty_txt WITH EMPTY KEY.
    DATA(lt_txt) = VALUE lty_txt_t(
      ( id = text_id( '12' ) val = condense( CONV string( is_doc-profit_centre ) ) )
      ( id = text_id( '13' ) val = condense( CONV string( is_doc-cost_centre ) ) )
      ( id = text_id( '14' ) val = condense( CONV string( is_doc-position_id ) ) )
      ( id = text_id( '15' ) val = condense( CONV string( is_doc-bhq ) ) ) ).
    LOOP AT lt_txt INTO DATA(ls_txt) WHERE val IS NOT INITIAL.
      DATA lv_txhave TYPE abap_bool.
      CLEAR lv_txhave.
      IF iv_create = abap_false.
        DATA(lv_tdname) = CONV tdobname( is_doc-kunnr ).
        SELECT SINGLE @abap_true FROM stxh
          WHERE tdobject = 'KNA1' AND tdname = @lv_tdname AND tdid = @ls_txt-id AND tdspras = @c_tlang
          INTO @lv_txhave.
      ENDIF.
      DATA ls_ctx TYPE cvis_ei_text.
      CLEAR ls_ctx.
      ls_ctx-task              = COND #( WHEN lv_txhave = abap_true THEN c_upd ELSE c_ins ).
      ls_ctx-data_key-text_id  = ls_txt-id.
      ls_ctx-data_key-langu    = c_tlang.
      APPEND VALUE tline( tdformat = '*' tdline = ls_txt-val ) TO ls_ctx-data.
      APPEND ls_ctx TO ls_data-customer-central_data-text-texts.
    ENDLOOP.

    " ---- customer: name and address (CVI keeps the partner in step) -----
    DATA(lv_title) = title_key( is_doc-title ).
    DATA ls_post TYPE cvis_ei_1vl.
    DEFINE _post.
      IF &2 IS NOT INITIAL.
        ls_post-data-&1  = &2.
        ls_post-datax-&1 = abap_true.
      ENDIF.
    END-OF-DEFINITION.
    _post title      lv_title.
    _post name       is_doc-name1.
    _post name_2     is_doc-name2.
    _post name_3     is_doc-name3.
    _post name_4     is_doc-name4.
    _post sort1      is_doc-search_term1.
    _post sort2      is_doc-search_term2.
    _post street     is_doc-street.
    _post str_suppl1 is_doc-street1.
    _post str_suppl2 is_doc-street2.
    _post str_suppl3 is_doc-street3.
    _post location   is_doc-street4.
    _post postl_cod1 is_doc-post_code.
    _post city       is_doc-city.
    _post country    is_doc-country.
    _post region     is_doc-region.
    _post langu      co_lang.
    ls_data-customer-central_data-address-task   = lv_task.
    ls_data-customer-central_data-address-postal = ls_post.

    " Mobile and e-mail of a change are not sent with the customer: in
    " S/4HANA SAP takes the address of a customer from its business partner
    " and ignores what comes with the customer. They go to the partner's
    " standard address - see "a change: address, mobile and e-mail" below.

    " ---- customer: tax classifications of India -------------------------
    " XD01 listed one line per tax category of the country; the batch input
    " typed 1, 0, 1, 1, 1, 1 into the lines in that order.
    DATA(lt_tvals) = VALUE string_table( ( `1` ) ( `0` ) ( `1` ) ( `1` ) ( `1` ) ( `1` ) ).
    DATA(lt_ttyp)  = tax_types( ).
    LOOP AT lt_ttyp INTO DATA(lv_tatyp).
      DATA(lv_tx) = sy-tabix.
      IF lv_tx > lines( lt_tvals ).
        EXIT.
      ENDIF.
      DATA lv_thave TYPE abap_bool.
      CLEAR lv_thave.
      IF iv_create = abap_false.
        SELECT SINGLE @abap_true FROM knvi
          WHERE kunnr = @is_doc-kunnr AND aland = @co_country AND tatyp = @lv_tatyp
          INTO @lv_thave.
      ENDIF.
      DATA ls_ti TYPE cmds_ei_tax_ind.
      CLEAR ls_ti.
      ls_ti-task           = COND #( WHEN lv_thave = abap_true THEN c_upd ELSE c_ins ).
      ls_ti-data_key-aland = co_country.
      ls_ti-data_key-tatyp = lv_tatyp.
      ls_ti-data-taxkd     = lt_tvals[ lv_tx ].
      ls_ti-datax-taxkd    = abap_true.
      APPEND ls_ti TO ls_data-customer-central_data-tax_ind-tax_ind.
    ENDLOOP.

    " ---- customer: company code 1000 -------------------------------------
    DATA lv_chave TYPE abap_bool.
    CLEAR lv_chave.
    IF iv_create = abap_false.
      SELECT SINGLE @abap_true FROM knb1 WHERE kunnr = @is_doc-kunnr AND bukrs = @co_bukrs INTO @lv_chave.
    ENDIF.
    DATA ls_cc TYPE cmds_ei_company.
    ls_cc-task           = COND #( WHEN lv_chave = abap_true THEN c_upd ELSE c_ins ).
    ls_cc-data_key-bukrs = co_bukrs.
    IF lv_chave = abap_false.
      " XD01 took the reconciliation account from somewhere the batch input
      " never typed it; the API needs it for a new company code.
      ls_cc-data-akont  = recon( ).
      ls_cc-datax-akont = abap_true.
    ENDIF.
    IF is_doc-sort_key IS NOT INITIAL.
      ls_cc-data-zuawa  = is_doc-sort_key.
      ls_cc-datax-zuawa = abap_true.
    ENDIF.
    ls_cc-data-xzver  = co_x.
    ls_cc-datax-xzver = abap_true.
    APPEND ls_cc TO ls_data-customer-company_data-company.

    " ---- customer: sales area 1000/10/11 ---------------------------------
    DATA lv_shave TYPE abap_bool.
    CLEAR lv_shave.
    IF iv_create = abap_false.
      SELECT SINGLE @abap_true FROM knvv
        WHERE kunnr = @is_doc-kunnr AND vkorg = @co_vkorg AND vtweg = @co_vtweg AND spart = @co_spart
        INTO @lv_shave.
    ENDIF.
    DATA ls_sa TYPE cmds_ei_sales.
    ls_sa-task           = COND #( WHEN lv_shave = abap_true THEN c_upd ELSE c_ins ).
    ls_sa-data_key-vkorg = co_vkorg.
    ls_sa-data_key-vtweg = co_vtweg.
    ls_sa-data_key-spart = co_spart.
    DEFINE _sale.
      IF &2 IS NOT INITIAL.
        ls_sa-data-&1  = &2.
        ls_sa-datax-&1 = abap_true.
      ENDIF.
    END-OF-DEFINITION.
    _sale kdgrp is_doc-cust_grp.
    _sale waers is_doc-currency.
    _sale kalks is_doc-cust_pric_proc.
    _sale versg is_doc-cust_stats_grp.
    _sale vsbed is_doc-shp_cond.
    _sale vwerk is_doc-dvl_plant.
    _sale ktgrd is_doc-acc_assmt_grp.
    _sale kvgr5 is_doc-cust_grp5.
    ls_sa-data-kzazu  = co_x.
    ls_sa-datax-kzazu = abap_true.
    APPEND ls_sa TO ls_data-customer-sales_data-sales.

    " ---- the business partner --------------------------------------------
    IF iv_create = abap_true.
      ls_data-partner-central_data-common-data-bp_control-category = c_org.
      SELECT SINGLE grouping FROM cvic_cust_to_bp1 WHERE account_group = @co_ktokd
        INTO @ls_data-partner-central_data-common-data-bp_control-grouping.
      IF ls_data-partner-central_data-common-data-bp_control-grouping IS INITIAL.
        err( EXPORTING iv_text = |Account group { co_ktokd } has no BP grouping in CVI customising | &&
                                 |(SM30 view CVIV_CUST_TO_BP1) - no customer can be created|
             CHANGING  ct_mess = et_mess ).
        RETURN.
      ENDIF.
      DATA lt_role TYPE tt_role.
      SELECT role FROM cvic_cust_to_bp2 WHERE account_group = @co_ktokd INTO TABLE @lt_role.
      IF NOT line_exists( lt_role[ table_line = 'FLCU00' ] ).
        APPEND 'FLCU00' TO lt_role.
      ENDIF.
      IF NOT line_exists( lt_role[ table_line = 'FLCU01' ] ).
        APPEND 'FLCU01' TO lt_role.
      ENDIF.
      LOOP AT lt_role INTO DATA(lv_role).
        APPEND VALUE bus_ei_bupa_roles( task = c_ins data_key = lv_role )
          TO ls_data-partner-central_data-role-roles.
      ENDLOOP.
    ENDIF.
    " Name, search terms and title are the partner's own fields: sent on a
    " creation and a change, so BP shows what the file says. A partner that
    " is a person has no organisation name; there the customer's stays.
    DATA(lv_isorg) = abap_true.
    IF iv_create = abap_false.
      SELECT SINGLE type FROM but000 WHERE partner = @lv_bp INTO @DATA(lv_bptype).
      lv_isorg = xsdbool( lv_bptype = c_org ).
    ENDIF.
    IF lv_isorg = abap_true.
      DEFINE _org.
        IF &2 IS NOT INITIAL.
          ls_data-partner-central_data-common-data-bp_organization-&1  = &2.
          ls_data-partner-central_data-common-datax-bp_organization-&1 = abap_true.
        ENDIF.
      END-OF-DEFINITION.
      _org name1 is_doc-name1.
      _org name2 is_doc-name2.
      _org name3 is_doc-name3.
      _org name4 is_doc-name4.
    ENDIF.
    DEFINE _cen.
      IF &2 IS NOT INITIAL.
        ls_data-partner-central_data-common-data-bp_centraldata-&1  = &2.
        ls_data-partner-central_data-common-datax-bp_centraldata-&1 = abap_true.
      ENDIF.
    END-OF-DEFINITION.
    _cen searchterm1 is_doc-search_term1.
    _cen searchterm2 is_doc-search_term2.
    _cen title_key   lv_title.

    " A new partner needs its address of its own, telephone and e-mail on it:
    " a new customer takes its address from the business partner, and what
    " was sent on the customer alone was dropped (Cipla, 26.11.2026).
    IF iv_create = abap_true.
      DATA ls_adr TYPE bus_ei_bupa_address.
      ls_adr-task = c_ins.
      DEFINE _bpa.
        IF &2 IS NOT INITIAL.
          ls_adr-data-postal-data-&1  = &2.
          ls_adr-data-postal-datax-&1 = abap_true.
        ENDIF.
      END-OF-DEFINITION.
      _bpa street     is_doc-street.
      _bpa str_suppl1 is_doc-street1.
      _bpa str_suppl2 is_doc-street2.
      _bpa str_suppl3 is_doc-street3.
      _bpa location   is_doc-street4.
      _bpa postl_cod1 is_doc-post_code.
      _bpa city       is_doc-city.
      _bpa country    is_doc-country.
      _bpa region     is_doc-region.
      _bpa langu      co_lang.
      IF is_doc-mbl IS NOT INITIAL.
        DATA ls_bph TYPE bus_ei_bupa_telephone.
        ls_bph-contact-task           = c_ins.
        ls_bph-contact-data-telephone = is_doc-mbl.
        ls_bph-contact-data-r_3_user  = c_mobile.
        ls_bph-contact-data-std_no    = abap_true.
        APPEND ls_bph TO ls_adr-data-communication-phone-phone.
      ENDIF.
      IF is_doc-email IS NOT INITIAL.
        DATA ls_bpm TYPE bus_ei_bupa_smtp.
        ls_bpm-contact-task        = c_ins.
        ls_bpm-contact-data-e_mail = is_doc-email.
        ls_bpm-contact-data-std_no = abap_true.
        APPEND ls_bpm TO ls_adr-data-communication-smtp-smtp.
      ENDIF.
      APPEND ls_adr TO ls_data-partner-central_data-address-addresses.
    ENDIF.

    " ---- a change: address, mobile and e-mail on the partner's address -----
    " In S/4HANA the address of a customer is its business partner's. Sent
    " with the customer alone, as until 11.12.2026, a changed street, mobile
    " number or e-mail address never reached BP - SAP answers "Address is
    " provided from the business partner" and drops it ("changes of address,
    " phone number, e-mail of an existing employee are not updated in BP").
    " The change goes to the partner's standard address, named by its GUID
    " (BUT020) - as the vendor interface ZFI_VEND_HONC does in production.
    DATA: lv_note  TYPE string,
          lv_aguid TYPE bu_address_guid,
          lv_padr  TYPE ad_addrnum.
    CLEAR: lv_note, lv_aguid, lv_padr.
    IF iv_create = abap_false.
      " The address the customer shares with its partner, else the partner's
      " standard address of today (BUT021_FS is kept by time).
      IF lv_adrn IS NOT INITIAL.
        SELECT SINGLE address_guid FROM but020
          WHERE partner = @lv_bp AND addrnumber = @lv_adrn INTO @lv_aguid.
        IF sy-subrc = 0.
          lv_padr = lv_adrn.
        ELSE.
          CLEAR lv_aguid.
        ENDIF.
      ENDIF.
      IF lv_aguid IS INITIAL.
        DATA lv_now TYPE timestamp.
        GET TIME STAMP FIELD lv_now.
        SELECT addrnumber FROM but021_fs
          WHERE partner = @lv_bp AND adr_kind = 'XXDEFAULT'
            AND valid_from <= @lv_now AND valid_to >= @lv_now
          ORDER BY valid_to DESCENDING
          INTO @lv_padr UP TO 1 ROWS.
        ENDSELECT.
        IF sy-subrc = 0 AND lv_padr IS NOT INITIAL.
          SELECT SINGLE address_guid FROM but020
            WHERE partner = @lv_bp AND addrnumber = @lv_padr INTO @lv_aguid.
          IF sy-subrc <> 0.
            CLEAR lv_aguid.
          ENDIF.
        ELSE.
          CLEAR lv_padr.
        ENDIF.
      ENDIF.
      IF lv_aguid IS INITIAL.
        lv_note = |Business partner { lv_bp ALPHA = OUT } has no standard address (BUT020) - address, | &&
                  |mobile and e-mail were NOT changed; maintain them in BP|.
      ELSE.
        DATA ls_pad TYPE bus_ei_bupa_address.
        CLEAR ls_pad.
        ls_pad-task               = c_upd.
        ls_pad-data_key-operation = 'XXDFLT'.      " the standard address
        ls_pad-data_key-guid      = lv_aguid.
        DEFINE mc_pad.
          IF &2 IS NOT INITIAL.
            ls_pad-data-postal-data-&1  = &2.
            ls_pad-data-postal-datax-&1 = abap_true.
          ENDIF.
        END-OF-DEFINITION.
        " The address of the file is ONE text, cut into five lines of 40
        " (street, street 2, 3, 4, 5). The five lines belong together: with
        " a shorter address than before, the lines it no longer fills have
        " to be emptied. Sent only when filled, as until 11.12.2026, the
        " new first line stood above the rest of the old address ("Raj 1234"
        " followed by streets 2-5 of the address before - CRQ, partner
        " 1040052984). XD02 in ECC wrote all five fields too. A file without
        " an address (street "NA") leaves the other lines as they are.
        DATA lv_lines TYPE abap_bool.
        CLEAR lv_lines.
        lv_lines = xsdbool( is_doc-street IS NOT INITIAL AND is_doc-street <> co_na ).
        IF lv_lines = abap_true.
          ls_pad-data-postal-data-street       = is_doc-street.
          ls_pad-data-postal-datax-street      = abap_true.
          ls_pad-data-postal-data-str_suppl1   = is_doc-street1.
          ls_pad-data-postal-datax-str_suppl1  = abap_true.
          ls_pad-data-postal-data-str_suppl2   = is_doc-street2.
          ls_pad-data-postal-datax-str_suppl2  = abap_true.
          ls_pad-data-postal-data-str_suppl3   = is_doc-street3.
          ls_pad-data-postal-datax-str_suppl3  = abap_true.
          ls_pad-data-postal-data-location     = is_doc-street4.
          ls_pad-data-postal-datax-location    = abap_true.
        ELSE.
          mc_pad street     is_doc-street.
          mc_pad str_suppl1 is_doc-street1.
          mc_pad str_suppl2 is_doc-street2.
          mc_pad str_suppl3 is_doc-street3.
          mc_pad location   is_doc-street4.
        ENDIF.
        mc_pad postl_cod1 is_doc-post_code.
        mc_pad city       is_doc-city.
        mc_pad country    is_doc-country.
        mc_pad region     is_doc-region.
        " Mobile: the entry the partner has is changed by its number, a new
        " one is added. Read without restricting to "no person" - a partner
        " that is a person keeps its numbers under its person number.
        IF is_doc-mbl IS NOT INITIAL.
          SELECT consnumber, tel_number FROM adr2
            WHERE addrnumber = @lv_padr AND ( r3_user = '2' OR r3_user = '3' )
            ORDER BY flgdefault DESCENDING, r3_user DESCENDING, consnumber
            INTO TABLE @DATA(lt_mob).
          IF NOT line_exists( lt_mob[ tel_number = is_doc-mbl ] ).
            DATA ls_pph TYPE bus_ei_bupa_telephone.
            CLEAR ls_pph.
            IF lt_mob IS INITIAL.
              ls_pph-contact-task           = c_ins.
              ls_pph-contact-data-telephone = is_doc-mbl.
              ls_pph-contact-data-r_3_user  = c_mobile.
            ELSE.
              ls_pph-contact-task            = c_upd.
              ls_pph-contact-data-consnumber = lt_mob[ 1 ]-consnumber.
              ls_pph-contact-data-telephone  = is_doc-mbl.
              ls_pph-contact-datax-telephone = abap_true.
            ENDIF.
            APPEND ls_pph TO ls_pad-data-communication-phone-phone.
          ENDIF.
        ENDIF.
        IF is_doc-email IS NOT INITIAL.
          SELECT consnumber, smtp_addr FROM adr6
            WHERE addrnumber = @lv_padr
            ORDER BY flgdefault DESCENDING, consnumber
            INTO TABLE @DATA(lt_mail).
          IF NOT line_exists( lt_mail[ smtp_addr = is_doc-email ] ).
            DATA ls_psm TYPE bus_ei_bupa_smtp.
            CLEAR ls_psm.
            IF lt_mail IS INITIAL.
              ls_psm-contact-task        = c_ins.
              ls_psm-contact-data-e_mail = is_doc-email.
            ELSE.
              ls_psm-contact-task            = c_upd.
              ls_psm-contact-data-consnumber = lt_mail[ 1 ]-consnumber.
              ls_psm-contact-data-e_mail     = is_doc-email.
              ls_psm-contact-datax-e_mail    = abap_true.
            ENDIF.
            APPEND ls_psm TO ls_pad-data-communication-smtp-smtp.
          ENDIF.
        ENDIF.
        IF ls_pad-data-postal-datax IS NOT INITIAL
        OR ls_pad-data-communication-phone-phone IS NOT INITIAL
        OR ls_pad-data-communication-smtp-smtp IS NOT INITIAL.
          APPEND ls_pad TO ls_data-partner-central_data-address-addresses.
        ENDIF.
      ENDIF.
    ENDIF.

    " ---- save --------------------------------------------------------------
    DATA(lv_saved) = save( EXPORTING is_data = ls_data CHANGING ct_mess = et_mess ).

    " A new mobile number SAP refuses does not cost the change. AM 605
    " "Assignment of usage AD_MBDEFAU to communication type TEL not unique"
    " refused a new mobile in the vendor interface and took the rest of the
    " record with it (ZFI_VEND_HONC, 09.12.2026). When that message is all
    " SAP has against the change, it is posted without the number it was to
    " add, and the log names the number.
    IF lv_saved = abap_false AND iv_create = abap_false AND et_mess IS NOT INITIAL.
      DATA(lv_only_tel) = abap_true.
      LOOP AT et_mess INTO DATA(ls_m5).
        IF NOT ( ls_m5-msgid = 'AM' AND ls_m5-msgnr = '605' ).
          lv_only_tel = abap_false.
        ENDIF.
      ENDLOOP.
      IF lv_only_tel = abap_true.
        " ---- 1. as a mobile number without the default flag ---------------
        " What SAP refuses is a new number flagged as the DEFAULT mobile
        " (R_3_USER 3) on an address that has numbers already - this system
        " keeps a default as a period (ADRU). Seen in ZFI_VEND_HONC (defect
        " 764) and in the customer general data upload (BP 1000669723,
        " 17.12.2026). The number is sent again as a mobile number without
        " that flag (R_3_USER 2), validated like every save.
        DATA: ls_plain TYPE cvis_ei_extern,
              lv_plain TYPE abap_bool,
              lt_mess1 LIKE et_mess.
        CLEAR: ls_plain, lv_plain, lt_mess1.
        ls_plain = ls_data.
        LOOP AT ls_plain-partner-central_data-address-addresses ASSIGNING FIELD-SYMBOL(<ls_ad6>).
          LOOP AT <ls_ad6>-data-communication-phone-phone ASSIGNING FIELD-SYMBOL(<ls_ph6>)
               WHERE contact-task = c_ins.
            IF <ls_ph6>-contact-data-r_3_user = c_mobile.
              <ls_ph6>-contact-data-r_3_user = '2'.
              lv_plain = abap_true.
            ENDIF.
          ENDLOOP.
        ENDLOOP.
        IF lv_plain = abap_true.
          lt_mess1 = et_mess.
          CLEAR et_mess.
          lv_saved = save( EXPORTING is_data = ls_plain CHANGING ct_mess = et_mess ).
          IF lv_saved = abap_true.
            " Saved with the number. Is it the default mobile number now?
            SELECT SINGLE @abap_true FROM adr2
              WHERE addrnumber = @lv_padr AND r3_user = '3' INTO @DATA(lv_dfmob).
            IF sy-subrc <> 0.
              lv_note = |Mobile { is_doc-mbl } was added to business partner { lv_bp ALPHA = OUT }, but not as | &&
                        |its default mobile number - SAP refused that (AM 605). Set it in BP if it has to | &&
                        |show as the mobile number|.
            ENDIF.
          ELSE.
            " Refused this way too: the first refusal stands, and the change
            " is posted without the number.
            et_mess = lt_mess1.
          ENDIF.
        ENDIF.

        " ---- 2. without the number ----------------------------------------
        IF lv_saved = abap_false.
          DATA ls_notel TYPE cvis_ei_extern.
          DATA lv_dropped TYPE abap_bool.
          CLEAR: ls_notel, lv_dropped.
          ls_notel = ls_data.
          CLEAR ls_notel-partner-central_data-address-addresses.
          LOOP AT ls_data-partner-central_data-address-addresses INTO DATA(ls_ad5).
            LOOP AT ls_ad5-data-communication-phone-phone TRANSPORTING NO FIELDS WHERE contact-task = c_ins.
              lv_dropped = abap_true.
            ENDLOOP.
            DELETE ls_ad5-data-communication-phone-phone WHERE contact-task = c_ins.
            IF ls_ad5-data-postal-datax IS NOT INITIAL
            OR ls_ad5-data-communication-phone-phone IS NOT INITIAL
            OR ls_ad5-data-communication-smtp-smtp IS NOT INITIAL.
              APPEND ls_ad5 TO ls_notel-partner-central_data-address-addresses.
            ENDIF.
            CLEAR ls_ad5.
          ENDLOOP.
          IF lv_dropped = abap_true.
            CLEAR et_mess.
            lv_saved = save( EXPORTING is_data = ls_notel CHANGING ct_mess = et_mess ).
            lv_note  = |Mobile { is_doc-mbl } was NOT added to business partner { lv_bp ALPHA = OUT } - SAP | &&
                       |refused it (AM 605); the rest is saved, enter the number in BP|.
            IF mv_addr_kept = abap_true.
              lv_note = |{ lv_note } (address memory not emptied)|.
            ENDIF.
          ENDIF.
        ENDIF.
      ENDIF.
    ENDIF.
    IF lv_saved = abap_false.
      RETURN.
    ENDIF.

    " ---- a creation: did SAP create the customer as well? -----------------
    IF iv_create = abap_true.
      DATA lv_kunnr TYPE kunnr.
      SELECT SINGLE customer FROM cvi_cust_link WHERE partner_guid = @lv_guid INTO @lv_kunnr.
      IF lv_kunnr IS INITIAL.
        SELECT SINGLE partner FROM but000 WHERE partner_guid = @lv_guid INTO @lv_bp.
        err( EXPORTING iv_text = COND string(
                         WHEN lv_bp IS INITIAL THEN `Nothing was created - no business partner, no customer`
                         ELSE |Business partner { lv_bp ALPHA = OUT } was saved, but no customer is linked | &&
                              |to it - SAP parked the reason in MDS_PPO2| )
             CHANGING  ct_mess = et_mess ).
        RETURN.
      ENDIF.
      " As XD01 said it: F2 170 "Customer &1 has been created for company
      " code &2 &3" - MESSAGE_LOG takes the number from it for the credit
      " limit.
      APPEND VALUE bdcmsgcoll( msgtyp = 'S' msgid = 'F2' msgnr = '170' msgspra = sy-langu
                               msgv1 = lv_kunnr msgv2 = co_bukrs msgv3 = co_bukrs ) TO et_mess.
      " "Created" means with its company code and its sales area: both are
      " read again. A customer saved without one of them was reported as
      " created like any other (Cipla, CRQ 07.12.2026: "not created in
      " sales area 1000/10/11").
      DATA: lv_cc_ok TYPE abap_bool,
            lv_sa_ok TYPE abap_bool.
      CLEAR: lv_cc_ok, lv_sa_ok.
      SELECT SINGLE @abap_true FROM knb1 WHERE kunnr = @lv_kunnr AND bukrs = @co_bukrs INTO @lv_cc_ok.
      SELECT SINGLE @abap_true FROM knvv
        WHERE kunnr = @lv_kunnr AND vkorg = @co_vkorg AND vtweg = @co_vtweg AND spart = @co_spart
        INTO @lv_sa_ok.
      IF lv_cc_ok = abap_false OR lv_sa_ok = abap_false.
        err( EXPORTING iv_text = |Customer { lv_kunnr ALPHA = OUT } was created WITHOUT | &&
                                 COND string( WHEN lv_cc_ok = abap_false AND lv_sa_ok = abap_false
                                              THEN |company code { co_bukrs } and sales area { co_vkorg }/{ co_vtweg }/{ co_spart }|
                                              WHEN lv_cc_ok = abap_false THEN |company code { co_bukrs }|
                                              ELSE |sales area { co_vkorg }/{ co_vtweg }/{ co_spart }| ) &&
                                 | - SAP did not save it (see MDS_PPO2); add it in BP|
             CHANGING  ct_mess = et_mess ).
      ENDIF.
    ELSE.
      " As XD02 said it: F2 056 "Changes have been made".
      APPEND VALUE bdcmsgcoll( msgtyp = 'S' msgid = 'F2' msgnr = '056' msgspra = sy-langu ) TO et_mess.
      " "Changed" means the address, the mobile and the e-mail are in BP:
      " they are read again. Until 11.12.2026 the log said "Changes have been
      " made" for a change SAP had dropped.
      IF lv_note IS NOT INITIAL.
        err( EXPORTING iv_text = lv_note CHANGING ct_mess = et_mess ).
      ELSEIF lv_padr IS NOT INITIAL.
        DATA lv_miss TYPE string.
        CLEAR lv_miss.
        IF is_doc-mbl IS NOT INITIAL.
          SELECT SINGLE @abap_true FROM adr2
            WHERE addrnumber = @lv_padr AND tel_number = @is_doc-mbl INTO @DATA(lv_mob_ok).
          IF sy-subrc <> 0.
            lv_miss = `mobile`.
          ENDIF.
        ENDIF.
        IF is_doc-email IS NOT INITIAL.
          SELECT SINGLE @abap_true FROM adr6
            WHERE addrnumber = @lv_padr AND smtp_addr = @is_doc-email INTO @DATA(lv_mail_ok).
          IF sy-subrc <> 0.
            lv_miss = COND #( WHEN lv_miss IS INITIAL THEN `e-mail` ELSE |{ lv_miss }, e-mail| ).
          ENDIF.
        ENDIF.
        IF is_doc-street IS NOT INITIAL OR is_doc-city IS NOT INITIAL OR is_doc-post_code IS NOT INITIAL.
          " The five lines of the address are checked as the set they were
          " sent as: a line of the old address still there is "not taken".
          DATA(lv_lines_chk) = xsdbool( is_doc-street IS NOT INITIAL AND is_doc-street <> co_na ).
          " IS_DOC-STREET4 has the dictionary type LOCATION, which is not a
          " character field in this system: TO_UPPER does not take it
          " ("must be a character-like data object", activation 11.12.2026).
          " Its content is compared through a field of the address's own type.
          DATA lv_line5 TYPE adrc-location.
          CLEAR lv_line5.
          lv_line5 = is_doc-street4.
          SELECT street, str_suppl1, str_suppl2, str_suppl3, location, city1, post_code1 FROM adrc
            WHERE addrnumber = @lv_padr AND nation = @space
              AND date_from <= @sy-datum AND date_to >= @sy-datum
            INTO @DATA(ls_adrc_now) UP TO 1 ROWS.
          ENDSELECT.
          IF sy-subrc <> 0
          OR ( lv_lines_chk = abap_true
               AND (    to_upper( ls_adrc_now-str_suppl1 ) <> to_upper( is_doc-street1 )
                     OR to_upper( ls_adrc_now-str_suppl2 ) <> to_upper( is_doc-street2 )
                     OR to_upper( ls_adrc_now-str_suppl3 ) <> to_upper( is_doc-street3 )
                     OR to_upper( ls_adrc_now-location )   <> to_upper( lv_line5 ) ) )
          OR ( is_doc-street    IS NOT INITIAL AND to_upper( ls_adrc_now-street )     <> to_upper( is_doc-street ) )
          OR ( is_doc-city      IS NOT INITIAL AND to_upper( ls_adrc_now-city1 )      <> to_upper( is_doc-city ) )
          OR ( is_doc-post_code IS NOT INITIAL AND ls_adrc_now-post_code1 <> is_doc-post_code ).
            lv_miss = COND #( WHEN lv_miss IS INITIAL THEN `address` ELSE |{ lv_miss }, address| ).
          ENDIF.
        ENDIF.
        IF lv_miss IS NOT INITIAL.
          err( EXPORTING iv_text = |NOT taken over by SAP: { lv_miss } of business partner { lv_bp ALPHA = OUT } - | &&
                                   |check it in BP and the postprocessing desk (MDS_PPO2)|
               CHANGING  ct_mess = et_mess ).
        ENDIF.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD save.
    rv = abap_false.
    DATA lt_map TYPE mdg_bs_bp_msgmap_t.
    TRY.
        cl_md_bp_maintain=>validate_single( EXPORTING i_data        = is_data
                                            IMPORTING et_return_map = lt_map ).
      CATCH cx_root INTO DATA(lx1).
        discard( ).
        err( EXPORTING iv_text = |Validation failed: { lx1->get_text( ) }| CHANGING ct_mess = ct_mess ).
        RETURN.
    ENDTRY.
    " What the validation left in the buffers goes before the real posting.
    discard( ).
    DATA(lv_bad) = abap_false.
    LOOP AT lt_map INTO DATA(ls_map) WHERE type CA 'EAX'.
      ret( EXPORTING is_ret = VALUE #( type = ls_map-type id = ls_map-id number = ls_map-number
                                       message = ls_map-message message_v1 = ls_map-message_v1
                                       message_v2 = ls_map-message_v2 message_v3 = ls_map-message_v3
                                       message_v4 = ls_map-message_v4 )
           CHANGING  ct_mess = ct_mess ).
      lv_bad = abap_true.
    ENDLOOP.
    IF lv_bad = abap_true.
      RETURN.
    ENDIF.

    DATA: lt_in  TYPE cvis_ei_extern_t,
          lt_ret TYPE bapiretm.
    APPEND is_data TO lt_in.
    TRY.
        cl_md_bp_maintain=>maintain( EXPORTING i_data   = lt_in
                                     IMPORTING e_return = lt_ret ).
      CATCH cx_root INTO DATA(lx2).
        discard( ).
        err( EXPORTING iv_text = |Maintain failed: { lx2->get_text( ) }| CHANGING ct_mess = ct_mess ).
        RETURN.
    ENDTRY.
    FIELD-SYMBOLS <lt_sub> TYPE ANY TABLE.
    LOOP AT lt_ret ASSIGNING FIELD-SYMBOL(<ls_ret>).
      ASSIGN COMPONENT 'OBJECT_MSG' OF STRUCTURE <ls_ret> TO <lt_sub>.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      LOOP AT <lt_sub> ASSIGNING FIELD-SYMBOL(<ls_sub>).
        DATA ls_r2 TYPE bapiret2.
        CLEAR ls_r2.
        MOVE-CORRESPONDING <ls_sub> TO ls_r2.
        IF ls_r2-type CA 'EAX'.
          ret( EXPORTING is_ret = ls_r2 CHANGING ct_mess = ct_mess ).
          lv_bad = abap_true.
        ENDIF.
      ENDLOOP.
    ENDLOOP.
    IF lv_bad = abap_true.
      discard( ).
      RETURN.
    ENDIF.

    DATA ls_cret TYPE bapiret2.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING wait   = abap_true
      IMPORTING return = ls_cret.
    reset_bp( ).
    IF ls_cret-type CA 'EAX'.
      err( EXPORTING iv_text = |The update did not go through - nothing was saved: { ls_cret-message }|
           CHANGING  ct_mess = ct_mess ).
      RETURN.
    ENDIF.
    rv = abap_true.
  ENDMETHOD.

  METHOD fresh_start.
    IF iv_undo = abap_true.
      discard( ).
    ELSE.
      reset_bp( ).
    ENDIF.
  ENDMETHOD.

  METHOD discard.
    " BAPI_TRANSACTION_ROLLBACK refreshes the buffers the business partner
    " functions registered; a bare ROLLBACK WORK does not.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
    reset_bp( ).
    " Address management (function group SZA0) keeps the address and its
    " numbers in a memory of its own. A number the validation put there must
    " not be met again by the posting (AM 605, ZFI_VEND_HONC 09.12.2026).
    " Nothing in that memory is wanted after a rollback.
    TRY.
        CALL FUNCTION 'ADDR_MEMORY_CLEAR'
          EXPORTING  force              = abap_true
          EXCEPTIONS unsaved_data_exist = 1
                     internal_error     = 2
                     error_message      = 3
                     OTHERS             = 4.
        IF sy-subrc <> 0.
          mv_addr_kept = abap_true.
        ENDIF.
      CATCH cx_sy_dyn_call_illegal_func.
        mv_addr_kept = abap_true.
    ENDTRY.
  ENDMETHOD.

  METHOD reset_bp.
    TRY.
        CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
      CATCH cx_sy_dyn_call_illegal_func ##NO_HANDLER.
    ENDTRY.
    " The customer API keeps a buffer of its own that neither commit nor
    " rollback empties - the next record met the one before (Cipla, WY 111 /
    " CVI_API 007, 27.11.2026).
    TRY.
        CALL METHOD ('CMD_EI_API')=>('INITIALIZE').
      CATCH cx_sy_dyn_call_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        CALL METHOD ('VMD_EI_API')=>('INITIALIZE').
      CATCH cx_sy_dyn_call_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.

*---------------------------------------------------------------------*
* S T A R T - O F - S E L E C T I O N                                 *
*---------------------------------------------------------------------*
START-OF-SELECTION.

  PERFORM read_al11_exec.

*&---------------------------------------------------------------------*
*&      Form  READ_AL11_EXEC
*&---------------------------------------------------------------------*
*       TEXT TO FETCH THE DATA FROM FILE ON APPLICATION SERVER AND
*       CALL THE BAPI
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM read_al11_exec .

  " EPS2FILI, not EPSFILI: EPS_GET_DIRECTORY_LISTING returns file names in
  " 40 characters and cuts longer ones (ZSD_MMS_RESIGNED_CUST_UPD, QA
  " 06.12.2026). Paths are strings: no length limit (see ARCHIVE_FILE).
  DATA : lta_files   TYPE TABLE OF eps2fili,
         lwa_files   TYPE eps2fili,
         lwa_line    TYPE string,
         lv_file     TYPE string,
         lv_filename TYPE string,
         lv_arcpath  TYPE string,
         lv_omsg     TYPE string.

  DATA : lv_path      TYPE rcgiedial-iefile,
         lv_dir       TYPE eps2filnam,
         lv_filecount TYPE p,
         lv_len       TYPE p.

  CONSTANTS: lc_ext     TYPE char4 VALUE '.csv',                  "'.csv',
             lc_extstr1 TYPE char3 VALUE 'csv',                   "'csv',
             lc_extstr2 TYPE char3 VALUE 'CSV'.


  REFRESH : lta_files,ta_msg.
  CLEAR   : lv_dir,lv_path,lv_filecount,lwa_line,lv_omsg,
            lv_file,lv_filename,lv_arcpath,lv_len,
            lwa_files,wa_msg,lv_arcpath.

  IF sy-batch = abap_false.
    MESSAGE TEXT-004 TYPE co_msgtyp.
    LEAVE LIST-PROCESSING.
  ELSE.
    "" FETCH FILE PATH FROM PARAM TABLE
    SELECT SINGLE param_name FROM zparam_table
           INTO lv_path WHERE id_name EQ co_id_path
                        AND id_number EQ co_id_num1.
    IF sy-subrc <> 0 OR lv_path IS INITIAL.
      " Said in the job log: before, a missing path ended the job without a word.
      MESSAGE |No AL11 path in ZPARAM_TABLE for ID_NAME { co_id_path } / ID_NUMBER { co_id_num1 }| TYPE 'S'.
    ENDIF.
    IF sy-subrc = 0 AND lv_path IS NOT INITIAL.

      " The path ends with the separator: the file name is put right behind
      " it (OPEN DATASET), and so is the Archive folder.
      CONDENSE lv_path.
      DATA(lv_plen) = strlen( lv_path ) - 1.
      IF lv_plen >= 0 AND lv_path+lv_plen(1) <> '/' AND lv_path+lv_plen(1) <> '\'.
        CONCATENATE lv_path '/' INTO lv_path.
      ENDIF.

      lv_dir = lv_path.

      CALL FUNCTION 'EPS2_GET_DIRECTORY_LISTING'
        EXPORTING
          iv_dir_name            = lv_dir
        TABLES
          dir_list               = lta_files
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
        MESSAGE |Directory { lv_path } could not be read (EPS2_GET_DIRECTORY_LISTING return code { sy-subrc }: | &&
                |4 = no authorization, 5 = cannot be read, 7 = empty)| TYPE 'S'.
      ENDIF.
      IF sy-subrc = 0."FM

        CLEAR lwa_files.
        LOOP AT lta_files INTO lwa_files.         " FOR MULTIPLE FILES TO BE PROCESSED INDIVIDUALLY

          "File Name not matches then go to next file
          IF NOT ( lwa_files-name CP co_file ).
            CONTINUE.
          ENDIF.

          lv_filecount = lv_filecount + 1.

          "" REFRESH DATA FOR NEW LOOP PASS
          CLEAR: lwa_line, lv_file, lv_filename, lv_arcpath, lv_len, ta_msg, ta_file.

          "" CHECK THE EXTENSION AND ALLOW VALID EXTENSION FILES
          " The text after the LAST dot: a name with a dot of its own
          " (report_IPROMO_071226161401.csv.csv, report_IPROMO_07.12.2026.csv)
          " was "no CSV" and was passed over without a word.
          DATA(lv_2) = to_upper( condense( substring_after( val = lwa_files-name sub = '.' occ = -1 ) ) ).
          IF lv_2 <> to_upper( lc_extstr1 ) AND lv_2 <> lc_extstr2.
            MESSAGE |File { lwa_files-name } skipped - not a .csv file| TYPE 'S'.
            CONTINUE.
          ENDIF.

          "file name
          lv_file = lwa_files-name.

          lv_filename = lv_file.
          CONCATENATE lv_path lv_file INTO lv_file.

          "OPEN THE FILE
          CLEAR lv_omsg.
          OPEN DATASET lv_file FOR INPUT IN TEXT MODE ENCODING DEFAULT MESSAGE lv_omsg.
          IF sy-subrc = 0.

            "get the data for State,Mini Region,Location Code
            PERFORM get_table_data.

            DO.
              READ DATASET lv_file INTO lwa_line.
              IF sy-subrc EQ 0.
                " An empty line - the last one of a file Excel saved - is no
                " employee: passed on, it became a customer without a name.
                DATA(lv_blank) = lwa_line.
                REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf(1) IN lv_blank WITH ``.
                CONDENSE lv_blank NO-GAPS.
                IF lv_blank CO ',|"'.
                  CONTINUE.
                ENDIF.
                IF sy-index > 1.
                  PERFORM convert_al11_wa USING lwa_line CHANGING wa_file.
                  APPEND wa_file TO ta_file.
                  CLEAR  wa_file.
                ENDIF.
              ELSE.
                EXIT.
              ENDIF.
            ENDDO.

            "" CLOSE THE FILE
            CLOSE DATASET lv_file.

            "" ARCHIVE FILE
            lv_arcpath = lv_path.
            PERFORM get_archive_path CHANGING lv_arcpath.

            CONCATENATE lv_arcpath lv_filename INTO lv_arcpath.

            PERFORM archive_file USING lv_file lv_arcpath.

          ELSE.
            wa_msg-message = TEXT-005.
            APPEND wa_msg TO ta_msg.
            CLEAR: wa_msg.
            MESSAGE |File { lv_file } could not be opened: { lv_omsg }| TYPE 'S'.
          ENDIF.

          IF ta_msg IS INITIAL.

            "If File Contains Employee Which is already Present, need to modify employee
            "Else Create New Employee
            PERFORM customer_chek.

            " Said in the job log, whatever the log table holds afterwards.
            MESSAGE |File { lv_filename }: { lines( ta_file ) } employee row(s) read, { lines( ta_xd01 ) } to create, | &&
                    |{ lines( ta_xd02 ) } to change| TYPE 'S'.

            IF ta_xd01[] IS NOT INITIAL.
              PERFORM run_bdc_xd01.
            ENDIF.

            IF ta_xd02[] IS NOT INITIAL.
              PERFORM run_bdc_xd02.
              PERFORM lic_chk_data_update.
            ENDIF.

            MESSAGE |File { lv_filename }: { lines( ta_msg ) } line(s) for the log table ZSD_MMS_SUC_FACT| TYPE 'S'.

            IF ta_msg IS NOT INITIAL.
              PERFORM upd_table.
            ENDIF.
          ELSE.
            PERFORM upd_err_table.
          ENDIF.

          CLEAR lwa_files.
        ENDLOOP.

        IF lv_filecount = 0.
          MESSAGE |No file named { co_file } in { lv_path } ({ lines( lta_files ) } other file(s) there)| TYPE 'S'.
        ENDIF.

      ENDIF."FM
    ENDIF.
  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  CONVERT_AL11_WA
*&---------------------------------------------------------------------*
*       MAP APPLICATION SERVER FILE ROW IN WORK AREA FIELDS
*----------------------------------------------------------------------*
*      -->P_LWA_LINE  text
*      <--P_WA_FILE  text
*----------------------------------------------------------------------*
FORM convert_al11_wa  USING    uwa_line
                      CHANGING cwa_file LIKE wa_file.

  TYPES : BEGIN OF lty_date,
            value TYPE char10,
          END OF lty_date.

  DATA: lv_val1  TYPE char100,
        lv_val2  TYPE char100,
        lv_val3  TYPE char100,
        lv_val4  TYPE char100,
        lv_val5  TYPE char100,
        lv_val6  TYPE char100,
        lv_val7  TYPE char100,
        lv_val8  TYPE char100,
        lv_val9  TYPE char100,
        lv_val10 TYPE char100,
        lv_val11 TYPE char100,
        lv_val12 TYPE char100,
        lv_val13 TYPE char100,
        lv_val14 TYPE char100,
        lv_val15 TYPE char100,
        lv_val16 TYPE char100,
        lv_val17 TYPE char100,
        lv_val18 TYPE char100,
        lv_val19 TYPE char100,
        lv_val20 TYPE char100,
        lv_val21 TYPE char100,
        lv_val22 TYPE char100,
        lv_val23 TYPE char255,
        lv_val24 TYPE char100,
        lv_val25 TYPE char100,
        lv_val26 TYPE char100,
        lv_val27 TYPE char100,
        lv_val28 TYPE char100,
        lv_val29 TYPE char100,
        lv_val30 TYPE char100,
        lv_val31 TYPE char100,
        lv_val32 TYPE char100,
        lv_val33 TYPE char100,
        lv_val34 TYPE char100,
        lv_val35 TYPE char100,
        lv_val36 TYPE char100,
        lv_val37 TYPE char100,
        lv_val38 TYPE char100,
        lv_val39 TYPE char100,
        lv_val40 TYPE char100,
        lv_val41 TYPE char100,
        lv_val42 TYPE char100.

  DATA : lv_name    TYPE char100,
         lv_street1 TYPE c LENGTH 60,
         lv_street2 TYPE c LENGTH 60,
         lv_street3 TYPE c LENGTH 60,
         lv_street4 TYPE c LENGTH 60,
         lv_street5 TYPE c LENGTH 60,
         lv_len     TYPE i,
         lv_atrb    TYPE char100,
         lv_mm      TYPE numc2,
         lv_dd      TYPE numc2,
         lv_yy      TYPE numc4,
         lv_reg     TYPE numc2,
         lv_reg_nm  TYPE text20,
         lv_data    TYPE string,
         lv_addr    TYPE string.

  DATA : lta_adr  TYPE TABLE OF swastrtab,
         lwa_adr  TYPE swastrtab,
         lta_date TYPE TABLE OF lty_date,
         lwa_date TYPE lty_date.

  REFRESH : lta_adr,lta_date.

  CLEAR : lv_val1,lv_val2,lv_val3,lv_val4,lv_val5,lv_val6,lv_val7,lv_val8,lv_val9,lv_val10,
          lv_val11,lv_val12,lv_val13,lv_val14,lv_val15,lv_val16,lv_val17,lv_val18,lv_val19,lv_val20,
          lv_val21,lv_val22,lv_val23,lv_val24,lv_val25,lv_val26,lv_val27,lv_val28,lv_val29,lv_val30,
          lv_val31,lv_val32,lv_val33,lv_val34,lv_val35,lv_val36,lv_val37,lv_val38,lv_val39,lv_val40,
          lv_val41,lv_val41,lv_data,lv_atrb,lv_len.


  lv_data = uwa_line.
  " S/4HANA, 02.12.2026: the CR of a Windows line end stayed in the last
  " column.
  REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf(1) IN lv_data WITH ``.

  " The line was split after turning "," into '|'. A value with a '|' of its
  " own (2 addresses in report_IPROMO_20261202) moved every later column one
  " place; and the file now has a 43rd column (Gender), which SPLIT put into
  " the 42nd value together with BHQ ("Bijapur|Male"). A quoted line is now
  " read value by value - the commas inside "..." belong to the value - and
  " only the first 42 columns are taken.
  " CRQ, 07.12.2026 (report_IPROMO_07260111.csv): 6 of 22 employees were
  " not created. Their lines have no quoted value at all - SuccessFactors
  " puts "..." only round a value with a comma in it - and a line without
  " quotes was split at '|': the whole line became the employee code. The
  " comma is the separator now whether or not the line has quotes; '|' only
  " for a line that has no quotes and more '|' than commas (the old layout).
  DATA lt_val TYPE string_table.
  DATA(lv_npipe)  = count( val = lv_data sub = `|` ).
  DATA(lv_ncomma) = count( val = lv_data sub = `,` ).
  IF NOT ( lv_data NS '"' AND lv_npipe > lv_ncomma ).
    DATA(lv_quote) = abap_false.
    DATA(lv_cell)  = ``.
    DATA(lv_pos)   = 0.
    DATA(lv_ln)    = strlen( lv_data ).
    WHILE lv_pos < lv_ln.
      DATA(lv_ch) = substring( val = lv_data off = lv_pos len = 1 ).
      IF lv_ch = '"'.
        lv_quote = xsdbool( lv_quote = abap_false ).
      ELSEIF lv_ch = ',' AND lv_quote = abap_false.
        APPEND lv_cell TO lt_val.
        CLEAR lv_cell.
      ELSE.
        lv_cell = lv_cell && lv_ch.
      ENDIF.
      lv_pos = lv_pos + 1.
    ENDWHILE.
    APPEND lv_cell TO lt_val.
  ELSE.
    SPLIT lv_data AT '|' INTO TABLE lt_val.
  ENDIF.
  FIELD-SYMBOLS <lv_valn> TYPE any.
  LOOP AT lt_val INTO DATA(lv_v) TO 42.
    DATA(lv_vname) = |LV_VAL{ sy-tabix }|.
    ASSIGN (lv_vname) TO <lv_valn>.
    IF sy-subrc = 0.
      <lv_valn> = condense( lv_v ).
    ENDIF.
  ENDLOOP.

  cwa_file-title         = lv_val35.

  CLEAR lv_name.
  CONCATENATE lv_val3 lv_val5 lv_val4 INTO lv_name SEPARATED BY space.
  " Without a middle name the separators left two blanks.
  CONDENSE lv_name.

  cwa_file-name1          = lv_name.
  cwa_file-name2          = lv_val29.

  CLEAR wa_hdquat.
  READ TABLE ta_hdquat INTO wa_hdquat WITH KEY hdq_code = lv_val16.
  IF sy-subrc = 0.
    cwa_file-name3          = wa_hdquat-hdq_name.
  ENDIF.

  IF lv_val36 IS NOT INITIAL.
    cwa_file-name4  = lv_val36.
  ENDIF.

  IF lv_val32 IS NOT INITIAL.
    cwa_file-mbl = lv_val32.
  ENDIF.

  IF lv_val33 IS NOT INITIAL.
    cwa_file-email = lv_val33.
  ENDIF.

  cwa_file-search_term1   = lv_val1.
  cwa_file-search_term2   = lv_val6.


  CLEAR : lv_street1,lv_street2,lv_street3,
          lv_street4,lv_street5.

  IF lv_val23 IS NOT INITIAL.

    CLEAR lv_addr.
    lv_addr = lv_val23.

**    CALL FUNCTION 'TR_SPLIT_TEXT'
**      EXPORTING
**        iv_text  = lv_val23
**        iv_len   = co_40
**      IMPORTING
**        et_lines = lta_adr.

    CALL FUNCTION 'SWA_STRING_SPLIT'
      EXPORTING
        input_string                 = lv_addr
        max_component_length         = co_40
      TABLES
        string_components            = lta_adr
      EXCEPTIONS
        max_component_length_invalid = 1
        OTHERS                       = 2.
    IF sy-subrc = 0.

      CLEAR lwa_adr.
      READ TABLE lta_adr INTO lwa_adr INDEX 1.
      IF sy-subrc = 0.
        cwa_file-street = lwa_adr-str.
      ENDIF.

      CLEAR lwa_adr.
      READ TABLE lta_adr INTO lwa_adr INDEX 2.
      IF sy-subrc = 0.
        cwa_file-street1 = lwa_adr-str.
      ENDIF.

      CLEAR lwa_adr.
      READ TABLE lta_adr INTO lwa_adr INDEX 3.
      IF sy-subrc = 0.
        cwa_file-street2 = lwa_adr-str.
      ENDIF.

      CLEAR lwa_adr.
      READ TABLE lta_adr INTO lwa_adr INDEX 4.
      IF sy-subrc = 0.
        cwa_file-street3 = lwa_adr-str.
      ENDIF.

      CLEAR lwa_adr.
      READ TABLE lta_adr INTO lwa_adr INDEX 5.
      IF sy-subrc = 0.
        cwa_file-street4 = lwa_adr-str.
      ENDIF.

    ENDIF.

  ELSE.

    cwa_file-street = co_na.

  ENDIF.

**  cwa_file-post_code      = lv_val20.
  cwa_file-post_code      = lv_val26.
  cwa_file-city           = lv_val24.
  cwa_file-country        = co_country.

  CLEAR : lv_reg,lv_reg_nm,lv_len,lv_atrb.
  IF lv_val38 IS NOT INITIAL.

    TRANSLATE lv_val38 TO UPPER CASE.

    lv_len  = strlen( lv_val38 ).
    lv_len  = lv_len - 1.
    lv_atrb = lv_val38+lv_len(1).
    IF lv_len > 0.
      IF lv_atrb CA sy-abcde.
        lv_reg_nm  = lv_val38.
      ELSE.
        lv_reg_nm  = lv_val38(lv_len).
      ENDIF.
    ENDIF.

    CLEAR wa_reg.
    READ TABLE ta_reg INTO wa_reg WITH KEY state = lv_reg_nm.
    IF sy-subrc = 0.
      lv_reg = wa_reg-regio_cd.
      cwa_file-region = lv_reg.
    ENDIF.

  ENDIF.

  IF lv_val2 IS NOT INITIAL.
    CLEAR wa_tvk1.
    READ TABLE ta_tvk1 INTO wa_tvk1 WITH KEY vtext = lv_val2.
    IF sy-subrc = 0.
      cwa_file-attribute1     = wa_tvk1-katr1.
    ENDIF.
  ENDIF.

  CLEAR : lv_len,lv_atrb.
  IF lv_val42 IS NOT INITIAL.

    TRANSLATE lv_val42 TO UPPER CASE.

    lv_len  = strlen( lv_val42 ).
    lv_len  = lv_len - 1.
    lv_atrb = lv_val42+lv_len(1).
    IF lv_len > 0.
      IF lv_atrb CA sy-abcde.
        cwa_file-bhq  = lv_val42.
      ELSE.
        cwa_file-bhq  = lv_val42(lv_len).
      ENDIF.
    ENDIF.
  ENDIF.


  cwa_file-corporate_grp  = lv_val7.
**  cwa_file-recon_acc      = co_recon.
  cwa_file-sort_key       = co_sort.
  cwa_file-cust_grp       = co_custgrp.
  cwa_file-currency       = co_curr.
  cwa_file-cust_pric_proc = co_custpric.
  cwa_file-cust_stats_grp = co_custstats.
  cwa_file-shp_cond       = co_shpcon.

  CLEAR wa_mini_reg.
  READ TABLE ta_mini_reg INTO wa_mini_reg WITH KEY mini_regio = lv_val31.
  IF sy-subrc = 0.
    cwa_file-dvl_plant      = wa_mini_reg-werks.
    cwa_file-act_plant      = wa_mini_reg-act_plant.
  ENDIF.

  cwa_file-max_part_dlv   = co_maxpartdlv.
  cwa_file-acc_assmt_grp  = co_accasgn.
  cwa_file-taxkd01        = co_tax1.
  cwa_file-taxkd02        = co_tax2.
  cwa_file-taxkd03        = co_tax3.
  cwa_file-taxkd04        = co_tax4.
  cwa_file-taxkd05        = co_tax5.
  cwa_file-taxkd06        = co_tax5.
  cwa_file-cust_grp5      = lv_val15.
  cwa_file-profit_centre  = lv_val39.
  cwa_file-cost_centre    = lv_val40.
  cwa_file-position_id    = lv_val41.

  IF lv_val9 IS NOT INITIAL.
    SPLIT lv_val9 AT '/' INTO TABLE lta_date.

    CLEAR : lwa_date,lv_dd.
    READ TABLE lta_date INTO lwa_date INDEX 1.
    IF sy-subrc = 0.
      lv_dd = lwa_date.
    ENDIF.

    CLEAR : lwa_date,lv_mm.
    READ TABLE lta_date INTO lwa_date INDEX 2.
    IF sy-subrc = 0.
      lv_mm = lwa_date.
    ENDIF.

    CLEAR : lwa_date,lv_yy.
    READ TABLE lta_date INTO lwa_date INDEX 3.
    IF sy-subrc = 0.
      lv_yy = lwa_date.
    ENDIF.

    CONCATENATE lv_dd lv_mm lv_yy INTO lv_val9 SEPARATED BY '.'.

    cwa_file-appoint_date   = lv_val9.

  ENDIF.


ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  GET_ARCHIVE_PATH
*&---------------------------------------------------------------------*
*      TO GET THE ARCHIVE FOLDER PATH ON APPLICATION SEREVR
*----------------------------------------------------------------------*
*      <--P_LV_ARCPATH  text
*----------------------------------------------------------------------*
FORM get_archive_path  CHANGING c_arcpath TYPE string.

  " The Archive folder under the inbound folder - the one Cipla keeps
  " (/AL11QA/MMS/INBOUND/SF_CMST/Archive) and ZSD_MMS_RESIGNED_CUST_UPD
  " archives to. The S/4 remediation of 25.10.2026 went one folder up to a
  " folder "Archieve" that does not exist: nothing was ever archived, and
  " the file was deleted all the same (CRQ, 07.12.2026).
  CONSTANTS lc_archive_folder TYPE string VALUE `Archive/`.

  c_arcpath = |{ c_arcpath }{ lc_archive_folder }|.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  ARCHIVE_FILE
*&---------------------------------------------------------------------*
*       TO ARCHIVE THE FILE(ON APPL. SERVER) ONCE USED IN PROGRAM
*----------------------------------------------------------------------*
*      -->P_LV_FILE  text
*      -->P_LV_ARCPATH  text
*----------------------------------------------------------------------*
FORM archive_file  USING    u_file    TYPE string
                            u_arcpath TYPE string.

  " Copied with OPEN DATASET, not with ARCHIVFILE_SERVER_TO_SERVER: that
  " function takes its paths as SAPB-SAPPFAD, 70 characters, and cuts a
  " longer one (ZSD_MMS_RESIGNED_CUST_UPD, CRQ 07.12.2026). And the file
  " was deleted whether or not it had reached the archive.
  DATA : lv_data TYPE xstring,
         lv_step TYPE string,
         lv_omsg TYPE string.
  CLEAR : lv_data, lv_step, lv_omsg.

  TRY.
      lv_step = `read`.
      OPEN DATASET u_file FOR INPUT IN BINARY MODE MESSAGE lv_omsg.
      IF sy-subrc = 0.
        " Into an XSTRING the whole file is read at once.
        READ DATASET u_file INTO lv_data.
        CLOSE DATASET u_file.
        lv_step = `write`.
        OPEN DATASET u_arcpath FOR OUTPUT IN BINARY MODE MESSAGE lv_omsg.
        IF sy-subrc = 0.
          TRANSFER lv_data TO u_arcpath.
          CLOSE DATASET u_arcpath.
          lv_step = ``.
        ENDIF.
      ENDIF.
    " CX_SY_FILE_ACCESS_ERROR covers CX_SY_FILE_AUTHORITY as well - both
    " in one CATCH is a syntax error.
    CATCH cx_sy_file_access_error INTO DATA(lx_file).
      lv_omsg = lx_file->get_text( ).
  ENDTRY.
  IF lv_step IS NOT INITIAL AND lv_omsg IS NOT INITIAL.
    lv_step = |{ lv_step } ({ lv_omsg })|.
  ENDIF.

  " Deleted only when it reached the archive.
  IF lv_step IS INITIAL.
    DELETE DATASET u_file.
  ELSE.
    MESSAGE |File { u_file } was processed but not archived to { u_arcpath } - could not { lv_step }. | &&
            |Check that the folder exists and SAP may write to it. The file stays and is read again by | &&
            |the next run| TYPE 'S'.
  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  RUN_BDC_XD01
*&---------------------------------------------------------------------*
*       TO EXECUTE BDC WITH DATA FROM FILE READ FOR XD01
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM run_bdc_xd01 .

  CLEAR wa_xd01.
  LOOP AT ta_xd01 INTO wa_xd01.


    " **begin of change by ABAP7 30.06.2026
    " Replace CALL TRANSACTION 'XD01' with CMD_EI_API=>MAINTAIN_BAPI

    " --- Original block (lines 867-1088) commented out ---
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0100'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'USE_ZAV'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '/00'.
*    PERFORM bdc_field       USING 'RF02D-BUKRS'
*                                  co_bukrs.
*    PERFORM bdc_field       USING 'RF02D-VKORG'
*                                  co_vkorg.
*    PERFORM bdc_field       USING 'RF02D-VTWEG'
*                                  co_vtweg.
*    PERFORM bdc_field       USING 'RF02D-SPART'
*                                  co_spart.
*    PERFORM bdc_field       USING 'RF02D-KTOKD'
*                                  co_ktokd.
*    PERFORM bdc_field       USING 'USE_ZAV'
*                                  co_x.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0111'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=ZUDA'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'ADDR1_DATA-REGION'.
*    PERFORM bdc_field       USING 'SZA1_D0100-TITLE_MEDI'
*                                  wa_xd01-title.
*    PERFORM bdc_field       USING 'ADDR1_DATA-NAME1'
*                                  wa_xd01-name1.
*    PERFORM bdc_field       USING 'ADDR1_DATA-NAME2'
*                                  wa_xd01-name2.
*    PERFORM bdc_field       USING 'ADDR1_DATA-NAME3'
*                                  wa_xd01-name3.
*    PERFORM bdc_field       USING 'ADDR1_DATA-NAME4'
*                                  wa_xd01-name4.
*    PERFORM bdc_field       USING 'ADDR1_DATA-SORT1'
*                                  wa_xd01-search_term1.
*    PERFORM bdc_field       USING 'ADDR1_DATA-SORT2'
*                                  wa_xd01-search_term2.
*    PERFORM bdc_field       USING 'ADDR1_DATA-STR_SUPPL1'
*                                  wa_xd01-street1.
*    PERFORM bdc_field       USING 'ADDR1_DATA-STR_SUPPL2'
*                                  wa_xd01-street2.
*    PERFORM bdc_field       USING 'ADDR1_DATA-STREET'
*                                  wa_xd01-street.
*    PERFORM bdc_field       USING 'ADDR1_DATA-STR_SUPPL3'
*                                  wa_xd01-street3.
*    PERFORM bdc_field       USING 'ADDR1_DATA-LOCATION'
*                                  wa_xd01-street4.
*    PERFORM bdc_field       USING 'ADDR1_DATA-POST_CODE1'
*                                  wa_xd01-post_code.
*    PERFORM bdc_field       USING 'ADDR1_DATA-CITY1'
*                                  wa_xd01-city.
*    PERFORM bdc_field       USING 'ADDR1_DATA-COUNTRY'
*                                   wa_xd01-country.
*    PERFORM bdc_field       USING 'ADDR1_DATA-REGION'
*                                  wa_xd01-region.
*    PERFORM bdc_field       USING 'ADDR1_DATA-LANGU'
*                                   co_lang.
*    PERFORM bdc_field       USING 'SZA1_D0100-MOB_NUMBER'
*                                  wa_xd01-mbl.
*    PERFORM bdc_field       USING 'SZA1_D0100-SMTP_ADDR'
*                                  wa_xd01-email.
*    PERFORM bdc_dynpro      USING 'SAPLV02Z' '0100'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNA1-KATR1'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=BACK'.
*    PERFORM bdc_field       USING 'KNA1-KATR1'
*                                  wa_xd01-attribute1.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0111'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=TEXT'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'ADDR1_DATA-REGION'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '3500'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '/00'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'RTEXT-LTEXT(05)'.
*    PERFORM bdc_field       USING 'RTEXT-LTEXT(02)'
*                                  wa_xd01-profit_centre.
*    PERFORM bdc_field       USING 'RTEXT-LTEXT(03)'
*                                  wa_xd01-cost_centre.
*    PERFORM bdc_field       USING 'RTEXT-LTEXT(04)'
*                                  wa_xd01-position_id.
*    PERFORM bdc_field       USING 'RTEXT-LTEXT(05)'
*                                  wa_xd01-bhq.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '3500'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=TEND'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0111'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0120'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNA1-KONZS'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'KNA1-KONZS'
*                                  wa_xd01-corporate_grp.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0125'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNA1-NIELS'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0130'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNBK-BANKS(01)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0360'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVK-NAMEV(01)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0210'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNB1-ZUAWA'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
***    PERFORM bdc_field       USING 'KNB1-AKONT'
***                                  wa_xd01-recon_acc.
*    PERFORM bdc_field       USING 'KNB1-ZUAWA'
*                                  wa_xd01-sort_key.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0215'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNB1-XZVER'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'KNB1-XZVER'
*                                  co_x.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0220'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNB5-MAHNA'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0610'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNBW-WITHT(01)'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0310'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVV-WAERS'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'KNVV-KDGRP'
*                                  wa_xd01-cust_grp.
*    PERFORM bdc_field       USING 'KNVV-WAERS'
*                                  wa_xd01-currency.
*    PERFORM bdc_field       USING 'KNVV-KALKS'
*                                  wa_xd01-cust_pric_proc.
*    PERFORM bdc_field       USING 'KNVV-VERSG'
*                                  wa_xd01-cust_stats_grp.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0315'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVV-ANTLF'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'KNVV-KZAZU'
*                                  co_x.
*    PERFORM bdc_field       USING 'KNVV-VSBED'
*                                  wa_xd01-shp_cond.
*    PERFORM bdc_field       USING 'KNVV-VWERK'
*                                  wa_xd01-dvl_plant.
**    PERFORM bdc_field       USING 'KNVV-ANTLF'
**                                  wa_file-max_part_dlv.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0320'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVV-KTGRD'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
***    PERFORM bdc_field       USING 'KNVV-ZTERM'
***                                  co_paymt.
*    PERFORM bdc_field       USING 'KNVV-KTGRD'
*                                  wa_xd01-acc_assmt_grp.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '1350'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVI-TAXKD(05)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(01)'
*                                  co_tax1.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(02)'
*                                  co_tax6.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(03)'
*                                  co_tax3.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(04)'
*                                  co_tax4.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(05)'
*                                  co_tax5.
***S.O.C By Prashant S #8000006749 #CRDK974132 27.10.2020
*    PERFORM bdc_field       USING 'KNVI-TAXKD(06)'
*                                  co_tax5.
***E.O.C By Prashant S #8000006749 #CRDK974132 27.10.2020
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0324'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVP-PARVW(01)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=ZUDA'.
*    PERFORM bdc_dynpro      USING 'SAPLV02Z' '0200'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVV-KVGR5'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=BACK'.
*    PERFORM bdc_field       USING 'KNVV-KVGR5'
*                                  wa_xd01-cust_grp5.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0324'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVP-PARVW(01)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=AO01'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '4000'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=UPDA'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'ZSD_LICENSE_CHK-APPOINT_DT'.
*    PERFORM bdc_field       USING 'ZSD_LICENSE_CHK-APPOINT_DT'
*                                  wa_xd01-appoint_date.
*    PERFORM bdc_field       USING 'ZSD_LICENSE_CHK-WERKS'
*                                  wa_xd01-act_plant.
*
*
*    CALL TRANSACTION 'XD01' USING ta_bdcdata OPTIONS FROM wa_ctu MESSAGES INTO ta_mess. "#EC CI_USAGE_OK[2226131]

    " S/4HANA, 02.12.2026: CMD_EI_API=>MAINTAIN_BAPI (remediation of
    " 30.06.2026) does not create a customer in S/4HANA - the business
    " partner API creates the partner and its customer role together
    " (LCL_DOC_BP).
    REFRESH ta_mess.
    lcl_doc_bp=>create( EXPORTING is_doc  = wa_xd01
                        IMPORTING et_mess = ta_mess[] ).

    " The appointment date and the plant went to ZSD_LICENSE_CHK through
    " XD01 screen 4000 (BAdI CUSTOMER_ADD_DATA), which BP does not call. They
    " are written here for a customer that was created - the date as a date:
    " the remediation wrote DD.MM.YYYY into the date field.
    READ TABLE ta_mess INTO DATA(ls_crt) WITH KEY msgid = 'F2' msgnr = '170' msgtyp = 'S'.
    IF sy-subrc = 0 AND ls_crt-msgv1 IS NOT INITIAL.
      DATA ls_lic TYPE zsd_license_chk.
      DATA lv_lic_kunnr TYPE kunnr.
      CLEAR: ls_lic, lv_lic_kunnr.
      lv_lic_kunnr = |{ ls_crt-msgv1 ALPHA = IN WIDTH = 10 }|.
      " A row already there keeps its other columns: only plant and date change.
      SELECT SINGLE * FROM zsd_license_chk WHERE kunnr = @lv_lic_kunnr INTO @ls_lic.
      ls_lic-kunnr = lv_lic_kunnr.
      ls_lic-werks = wa_xd01-act_plant.
      IF strlen( wa_xd01-appoint_date ) = 10.
        ls_lic-appoint_dt = |{ wa_xd01-appoint_date+6(4) }{ wa_xd01-appoint_date+3(2) }{ wa_xd01-appoint_date(2) }|.
      ENDIF.
      MODIFY zsd_license_chk FROM ls_lic.
      IF sy-subrc <> 0.
        " Nothing of this record is left for the next one.
        lcl_doc_bp=>fresh_start( iv_undo = abap_true ).
        MESSAGE |Customer { ls_crt-msgv1 }: appointment date / plant not written to ZSD_LICENSE_CHK| TYPE 'S'.
      ELSE.
        " Not a bare COMMIT WORK: the next employee starts with a clean
        " partner memory (ZSD_MMS_DOC_UPLD, CRQ 23.12.2026 - "Parameter
        " IV_X_SAVE is ' ' for FM BUPA_CREATE_FROM_DATA").
        DATA ls_lic_ret TYPE bapiret2.
        CLEAR ls_lic_ret.
        CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
          EXPORTING wait   = abap_true
          IMPORTING return = ls_lic_ret.
        lcl_doc_bp=>fresh_start( ).
        IF ls_lic_ret-type CA 'EAX'.
          MESSAGE |Customer { ls_crt-msgv1 }: appointment date / plant not saved in ZSD_LICENSE_CHK - | &&
                  |{ ls_lic_ret-message }| TYPE 'S'.
        ENDIF.
      ENDIF.
      CLEAR: ls_lic, lv_lic_kunnr.
    ENDIF.

    PERFORM message_log USING wa_xd01.


    REFRESH: ta_bdcdata[], ta_mess[].
    CLEAR wa_xd01.

  ENDLOOP.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  RUN_BDC_XD02
*&---------------------------------------------------------------------*
*       TO EXECUTE BDC WITH DATA FROM FILE READ FOR XD02
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM run_bdc_xd02.

  CONSTANTS : lc_tcode TYPE sy-tcode VALUE 'ZSD_MMS_SF_UPLD'.
  DATA : lv_tcode TYPE sy-tcode.

  " Nothing of the file before: its licence rows were written once more
  " with every later file of the same run.
  REFRESH ta_license.
  CLEAR wa_xd02.
  LOOP AT ta_xd02 INTO wa_xd02.

    "fill license table
    wa_license-kunnr = wa_xd02-kunnr.
    wa_license-werks = wa_xd02-act_plant.
    CONCATENATE wa_xd02-appoint_date+6(4)
                wa_xd02-appoint_date+3(2)
                wa_xd02-appoint_date+0(2)
                INTO wa_license-apt_dt.
    APPEND wa_license TO ta_license.
    CLEAR : wa_license,wa_xd02-appoint_date,wa_xd02-act_plant.

    CLEAR : lv_tcode.
    lv_tcode = lc_tcode.

    " **begin of change by ABAP7 30.06.2026
    " Replace CALL TRANSACTION 'XD02' with CMD_EI_API=>MAINTAIN_BAPI

    " --- Original block (lines 1128-1380) commented out ---
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0101'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=MALL'.
*    PERFORM bdc_field       USING 'RF02D-KUNNR'
*                                  wa_xd02-kunnr.
*    PERFORM bdc_field       USING 'RF02D-BUKRS'
*                                  co_bukrs.
*    PERFORM bdc_field       USING 'RF02D-VKORG'
*                                  co_vkorg.
*    PERFORM bdc_field       USING 'RF02D-VTWEG'
*                                  co_vtweg.
*    PERFORM bdc_field       USING 'RF02D-SPART'
*                                  co_spart.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0101'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'USE_ZAV'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '/00'.
*    PERFORM bdc_field       USING 'RF02D-D0110'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0210'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0120'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0215'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0125'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0220'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0130'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0230'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0340'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0610'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0370'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0360'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0310'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0315'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0320'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0326'
*                                   co_x.
*    PERFORM bdc_field       USING 'RF02D-D0324'
*                                   co_x.
*    PERFORM bdc_field       USING 'USE_ZAV'
*                                   co_x.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0111'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '/00'.
*    PERFORM bdc_field       USING 'SZA1_D0100-TITLE_MEDI'
*                                   wa_xd02-title.
*    PERFORM bdc_field       USING 'ADDR1_DATA-NAME1'
*                                  wa_xd02-name1.
*    PERFORM bdc_field       USING 'ADDR1_DATA-NAME2'
*                                  wa_xd02-name2.
*    PERFORM bdc_field       USING 'ADDR1_DATA-NAME3'
*                                  wa_xd02-name3.
*    PERFORM bdc_field       USING 'ADDR1_DATA-NAME4'
*                                  wa_xd02-name4.
*    PERFORM bdc_field       USING 'ADDR1_DATA-SORT1'
*                                  wa_xd02-search_term1.
*    PERFORM bdc_field       USING 'ADDR1_DATA-SORT2'
*                                  wa_xd02-search_term2.
*    PERFORM bdc_field       USING 'ADDR1_DATA-STR_SUPPL1'
*                                  wa_xd02-street1.
*    PERFORM bdc_field       USING 'ADDR1_DATA-STR_SUPPL2'
*                                  wa_xd02-street2.
*    PERFORM bdc_field       USING 'ADDR1_DATA-STREET'
*                                  wa_xd02-street.
*    PERFORM bdc_field       USING 'ADDR1_DATA-STR_SUPPL3'
*                                  wa_xd02-street3.
*    PERFORM bdc_field       USING 'ADDR1_DATA-LOCATION'
*                                  wa_xd02-street4.
*    PERFORM bdc_field       USING 'ADDR1_DATA-POST_CODE1'
*                                  wa_xd02-post_code.
*    PERFORM bdc_field       USING 'ADDR1_DATA-CITY1'
*                                  wa_xd02-city.
*    PERFORM bdc_field       USING 'ADDR1_DATA-COUNTRY'
*                                   wa_xd02-country.
*    PERFORM bdc_field       USING 'ADDR1_DATA-REGION'
*                                  wa_xd02-region.
*    PERFORM bdc_field       USING 'ADDR1_DATA-LANGU'
*                                   co_lang.
*    PERFORM bdc_field       USING 'SZA1_D0100-MOB_NUMBER'
*                                  wa_xd02-mbl.
*    PERFORM bdc_field       USING 'SZA1_D0100-SMTP_ADDR'
*                                  wa_xd02-email.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0120'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNA1-KONZS'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '/00'.
*    PERFORM bdc_field       USING 'KNA1-KONZS'
*                                   wa_xd02-corporate_grp.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0125'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNA1-NIELS'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=ZUDA'.
*    PERFORM bdc_dynpro      USING 'SAPLV02Z' '0100'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNA1-KATR1'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=BACK'.
*    PERFORM bdc_field       USING 'KNA1-KATR1'
*                                  wa_xd02-attribute1.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0125'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNA1-NIELS'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=TEXT'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '3500'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '/00'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'RTEXT-LTEXT(05)'.
*    PERFORM bdc_field       USING 'RTEXT-LTEXT(02)'
*                              wa_xd02-profit_centre.
*    PERFORM bdc_field       USING 'RTEXT-LTEXT(03)'
*                                  wa_xd02-cost_centre.
*    PERFORM bdc_field       USING 'RTEXT-LTEXT(04)'
*                                  wa_xd02-position_id.
*    PERFORM bdc_field       USING 'RTEXT-LTEXT(05)'
*                                  wa_xd02-bhq.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '3500'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=TEND'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'RTEXT-SELKZ(01)'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0125'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNA1-NIELS'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '/00'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0130'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNBK-BANKS(01)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0360'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVK-NAMEV(01)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0210'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNB1-ZUAWA'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
***    PERFORM bdc_field       USING 'KNB1-AKONT'
***                                 wa_xd02-recon_acc.
*    PERFORM bdc_field       USING 'KNB1-ZUAWA'
*                                  wa_xd02-sort_key.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0215'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNB1-XZVER'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'KNB1-XZVER'
*                                  co_x.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0220'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNB5-MAHNA'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0610'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNBW-WITHT(01)'.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0310'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVV-WAERS'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'KNVV-KDGRP'
*                                  wa_xd02-cust_grp.
*    PERFORM bdc_field       USING 'KNVV-WAERS'
*                                  wa_xd02-currency.
*    PERFORM bdc_field       USING 'KNVV-KALKS'
*                                  wa_xd02-cust_pric_proc.
*    PERFORM bdc_field       USING 'KNVV-VERSG'
*                                  wa_xd02-cust_stats_grp.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0315'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVV-ANTLF'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'KNVV-KZAZU'
*                                  co_x.
*    PERFORM bdc_field       USING 'KNVV-VSBED'
*                                  wa_xd02-shp_cond.
*    PERFORM bdc_field       USING 'KNVV-VWERK'
*                                  wa_xd02-dvl_plant.
**    PERFORM bdc_field       USING 'KNVV-ANTLF'
**                                  wa_xd02-max_part_dlv.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0320'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVV-KTGRD'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
***    PERFORM bdc_field       USING 'KNVV-ZTERM'
***                                  co_paymt.
*    PERFORM bdc_field       USING 'KNVV-KTGRD'
*                                  wa_xd02-acc_assmt_grp.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '1350'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVI-TAXKD(05)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=VW'.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(01)'
*                                  co_tax1.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(02)'
*                                  co_tax6.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(03)'
*                                  co_tax3.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(04)'
*                                  co_tax4.
*    PERFORM bdc_field       USING 'KNVI-TAXKD(05)'
*                                  co_tax5.
***S.O.C By Prashant S #8000006749 #CRDK974132 27.10.2020
*    PERFORM bdc_field       USING 'KNVI-TAXKD(06)'
*                                  co_tax5.
***S.O.C By Prashant S #8000006749 #CRDK974132 27.10.2020
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0324'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVP-PARVW(01)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=ZUDA'.
*    PERFORM bdc_dynpro      USING 'SAPLV02Z' '0200'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVV-KVGR5'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=BACK'.
*    PERFORM bdc_field       USING 'KNVV-KVGR5'
*                                  wa_xd02-cust_grp5.
*    PERFORM bdc_dynpro      USING 'SAPMF02D' '0324'.
*    PERFORM bdc_field       USING 'BDC_CURSOR'
*                                  'KNVP-PARVW(01)'.
*    PERFORM bdc_field       USING 'BDC_OKCODE'
*                                  '=ENTR'.
*
*    EXPORT lv_tcode FROM lv_tcode TO MEMORY ID 'MMS_SUCC_FACT'.
*
*    CALL TRANSACTION 'XD02' USING ta_bdcdata OPTIONS FROM wa_ctu MESSAGES INTO ta_mess. "#EC CI_USAGE_OK[2226131]

    " S/4HANA, 02.12.2026: the change goes through the business partner
    " API as well (LCL_DOC_BP), so BP and customer stay in step - and it is
    " committed: the remediation never committed it.
    REFRESH ta_mess.
    lcl_doc_bp=>change( EXPORTING is_doc  = wa_xd02
                        IMPORTING et_mess = ta_mess[] ).

    PERFORM message_log_xd02 USING wa_xd02.

    REFRESH: ta_bdcdata[], ta_mess[].
    CLEAR wa_xd02.


  ENDLOOP.

ENDFORM.


*&---------------------------------------------------------------------*
*&      Form  MESSAGE_LOG
*&---------------------------------------------------------------------*
*       IT WILL GIVE THE MESSAGE DESCRIPTION IN LOG TABLE
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM message_log USING u_wa_xd01 LIKE wa_xd01.

  CONSTANTS: lc_s TYPE char1 VALUE 'S',
             lc_e TYPE char1 VALUE 'E'.

  DATA: lwa_mess  LIKE LINE OF ta_mess,
        lv_str    TYPE string,
        lv_logged TYPE abap_bool,
        lv_other  TYPE string.
  CLEAR: lv_str, lv_logged, lv_other.

  LOOP AT ta_mess INTO lwa_mess.
    IF NOT ( lwa_mess-msgtyp = lc_s OR lwa_mess-msgtyp = lc_e ).
      " Kept for the employee nothing else is said about (see below).
      IF lv_other IS INITIAL.
        CALL FUNCTION 'FORMAT_MESSAGE'
          EXPORTING
            id        = lwa_mess-msgid
            lang      = lwa_mess-msgspra
            no        = lwa_mess-msgnr
            v1        = lwa_mess-msgv1
            v2        = lwa_mess-msgv2
            v3        = lwa_mess-msgv3
            v4        = lwa_mess-msgv4
          IMPORTING
            msg       = lv_other
          EXCEPTIONS
            not_found = 1
            OTHERS    = 2.
      ENDIF.
      CONTINUE.
    ENDIF.
    CLEAR lv_str.

    CALL FUNCTION 'FORMAT_MESSAGE'
      EXPORTING
        id        = lwa_mess-msgid
        lang      = lwa_mess-msgspra
        no        = lwa_mess-msgnr
        v1        = lwa_mess-msgv1
        v2        = lwa_mess-msgv2
        v3        = lwa_mess-msgv3
        v4        = lwa_mess-msgv4
      IMPORTING
        msg       = lv_str
      EXCEPTIONS
        not_found = 1
        OTHERS    = 2.

    " The creation in the words XD01 had: S/4HANA's own text of F2 170
    " begins "Account ..." - Cipla reads the log for "Customer <number>"
    " (CRQ, 07.12.2026).
    IF lwa_mess-msgid = 'F2' AND lwa_mess-msgnr = '170' AND lwa_mess-msgtyp = lc_s.
      lv_str = |Customer { condense( CONV string( lwa_mess-msgv1 ) ) } has been created for company code | &&
               |{ co_bukrs } sales area { co_vkorg }/{ co_vtweg }/{ co_spart }|.
    ENDIF.

    IF lv_str IS NOT INITIAL.
      wa_msg-old_emp    = u_wa_xd01-search_term1.
      wa_msg-cust_name  = u_wa_xd01-name1.
      wa_msg-message = lv_str.

      APPEND wa_msg TO ta_msg.
      CLEAR wa_msg.
      lv_logged = abap_true.
    ENDIF.

  ENDLOOP.

  " Every employee of the file has its line in the log: one SAP said
  " neither "created" nor an error about was not in it at all - "not
  " created, and no log why" (CRQ, 07.12.2026).
  IF lv_logged = abap_false.
    CLEAR wa_msg.
    wa_msg-old_emp   = u_wa_xd01-search_term1.
    wa_msg-cust_name = u_wa_xd01-name1.
    wa_msg-message   = |Customer not created - SAP returned neither a success nor an error message| &&
                       |{ COND string( WHEN lv_other IS NOT INITIAL THEN |; it said: { lv_other }| ) }|.
    APPEND wa_msg TO ta_msg.
    CLEAR wa_msg.
  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  MESSAGE_LOG
*&---------------------------------------------------------------------*
*       IT WILL GIVE THE MESSAGE DESCRIPTION IN LOG TABLE
*----------------------------------------------------------------------*
*  -->  p1        text
*  <--  p2        text
*----------------------------------------------------------------------*
FORM message_log_xd02 USING u_wa_xd02 LIKE wa_xd02.

  CONSTANTS: lc_s TYPE char1 VALUE 'S',
             lc_e TYPE char1 VALUE 'E'.

  DATA: lwa_mess    LIKE LINE OF ta_mess,
        lv_str      TYPE string,
        lv_msg_xd02 TYPE string,
        lv_logged   TYPE abap_bool.
  CLEAR: lv_str, lv_msg_xd02, lv_logged.

  LOOP AT ta_mess INTO lwa_mess.
    IF NOT ( lwa_mess-msgtyp = lc_s OR lwa_mess-msgtyp = lc_e ).
      CONTINUE.
    ENDIF.
    CLEAR lv_str.

    CALL FUNCTION 'FORMAT_MESSAGE'
      EXPORTING
        id        = lwa_mess-msgid
        lang      = lwa_mess-msgspra
        no        = lwa_mess-msgnr
        v1        = lwa_mess-msgv1
        v2        = lwa_mess-msgv2
        v3        = lwa_mess-msgv3
        v4        = lwa_mess-msgv4
      IMPORTING
        msg       = lv_str
      EXCEPTIONS
        not_found = 1
        OTHERS    = 2.

    IF lv_str IS NOT INITIAL.
      wa_msg-old_emp    = u_wa_xd02-search_term1.
      wa_msg-cust_name  = u_wa_xd02-name1.

      CLEAR lv_msg_xd02.
      CONCATENATE  'Customer' u_wa_xd02-kunnr lv_str INTO lv_msg_xd02 SEPARATED BY space.
      wa_msg-message = lv_msg_xd02.

      APPEND wa_msg TO ta_msg.
      CLEAR wa_msg.
      lv_logged = abap_true.
    ENDIF.

  ENDLOOP.

  " Every employee of the file has its line in the log (see MESSAGE_LOG).
  IF lv_logged = abap_false.
    CLEAR wa_msg.
    wa_msg-old_emp   = u_wa_xd02-search_term1.
    wa_msg-cust_name = u_wa_xd02-name1.
    wa_msg-message   = |Customer { u_wa_xd02-kunnr } not changed - SAP returned neither a success nor an error message|.
    APPEND wa_msg TO ta_msg.
    CLEAR wa_msg.
  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  BDC_DYNPRO
*&---------------------------------------------------------------------*
*       Start new screen
*----------------------------------------------------------------------*
*      -->P_1147   text
*      -->P_1148   text
*----------------------------------------------------------------------*
FORM bdc_dynpro  USING u_program u_dynpro.

  CLEAR ta_bdcdata.
  ta_bdcdata-program  = u_program.
  ta_bdcdata-dynpro   = u_dynpro.
  ta_bdcdata-dynbegin = abap_true.                      "'X'
  APPEND ta_bdcdata.
  CLEAR ta_bdcdata.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  BDC_FIELD
*&---------------------------------------------------------------------*
*        Insert field
*----------------------------------------------------------------------*
*      -->P_1152   text
*      -->P_1153   text
*----------------------------------------------------------------------*
FORM bdc_field  USING    u_fnam u_fval.

  CLEAR ta_bdcdata.
  ta_bdcdata-fnam = u_fnam.
  ta_bdcdata-fval = u_fval.
  APPEND ta_bdcdata.
  CLEAR ta_bdcdata.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  UPD_TABLE
*&---------------------------------------------------------------------*
*       Update Record in Table ZSD_MMS_SUC_FACT
*----------------------------------------------------------------------*
FORM upd_table .

  DATA : lv_time TYPE syst_uzeit.

  REFRESH : ta_suc_fact.
  CLEAR   : lv_time.

  CLEAR :wa_msg,wa_suc_fact.
  lv_time = sy-uzeit.
  " Not before the last line of today that is already in the log. The
  " lines are told apart by a time counted up one second per line: a
  " second file, or a second run, in the same seconds took the times -
  " and with them the lines - of the one before.
  DATA lv_last TYPE syst_uzeit.
  CLEAR lv_last.
  SELECT MAX( cr_time ) FROM zsd_mms_suc_fact WHERE cr_date = @sy-datum INTO @lv_last.
  IF lv_last > lv_time.
    lv_time = lv_last.
  ENDIF.

  LOOP AT ta_msg INTO wa_msg.

    wa_suc_fact-old_empcd = wa_msg-old_emp.
    wa_suc_fact-name    = wa_msg-cust_name.
    wa_suc_fact-status  = wa_msg-message.
    wa_suc_fact-cr_date = sy-datum.

    "for unique record seconds are incremented
    lv_time = lv_time + 1.
    wa_suc_fact-cr_time = lv_time.

    APPEND wa_suc_fact TO ta_suc_fact.
    CLEAR  wa_suc_fact.
    CLEAR  wa_msg.
  ENDLOOP.

  IF ta_suc_fact[] IS NOT INITIAL.
*    INSERT zsd_mms_suc_fact FROM TABLE ta_suc_fact.

    CALL FUNCTION 'ENQUEUE_E_TABLE'
      EXPORTING
        mode_rstable   = 'E'
        tabname        = 'ZSD_MMS_SUC_FACT'
        varkey         = ''
        x_tabname      = ' '
        x_varkey       = ' '
        _scope         = '2'
        _wait          = ' '
        _collect       = ' '
      EXCEPTIONS
        foreign_lock   = 1
        system_failure = 2
        OTHERS         = 3.
    IF sy-subrc = 0.
      MODIFY zsd_mms_suc_fact FROM TABLE ta_suc_fact.

      CALL FUNCTION 'DEQUEUE_E_TABLE'
        EXPORTING
          mode_rstable = 'E'
          tabname      = 'ZSD_MMS_SUC_FACT'
          varkey       = ' '
          x_tabname    = ' '
          x_varkey     = ' '
          _scope       = '3'
          _synchron    = ' '
          _collect     = ' '.

    ENDIF.

  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  UPD_ERR_TABLE
*&---------------------------------------------------------------------*
*       Update Table with error details
*----------------------------------------------------------------------*
FORM upd_err_table .
  DATA : lv_time TYPE syst_uzeit.

  REFRESH : ta_suc_fact.
  CLEAR   : lv_time.

  CLEAR :wa_msg,wa_suc_fact.
  lv_time = sy-uzeit.
  " Not before the last line of today that is already in the log. The
  " lines are told apart by a time counted up one second per line: a
  " second file, or a second run, in the same seconds took the times -
  " and with them the lines - of the one before.
  DATA lv_last TYPE syst_uzeit.
  CLEAR lv_last.
  SELECT MAX( cr_time ) FROM zsd_mms_suc_fact WHERE cr_date = @sy-datum INTO @lv_last.
  IF lv_last > lv_time.
    lv_time = lv_last.
  ENDIF.

  LOOP AT ta_msg INTO wa_msg.

    wa_suc_fact-old_empcd = wa_msg-old_emp.
    CONCATENATE 'Error' sy-datum INTO wa_msg-cust_name.
    wa_suc_fact-name    = wa_msg-cust_name.
    wa_suc_fact-status  = wa_msg-message.
    wa_suc_fact-cr_date = sy-datum.

    "for unique record seconds are incremented
    lv_time = lv_time + 1.
    wa_suc_fact-cr_time = lv_time.
    APPEND wa_suc_fact TO ta_suc_fact.
    CLEAR  wa_suc_fact.
    CLEAR wa_msg.
  ENDLOOP.

  IF ta_suc_fact[] IS NOT INITIAL.

    CALL FUNCTION 'ENQUEUE_E_TABLE'
      EXPORTING
        mode_rstable   = 'E'
        tabname        = 'ZSD_MMS_SUC_FACT'
        varkey         = ''
        x_tabname      = ' '
        x_varkey       = ' '
        _scope         = '2'
        _wait          = ' '
        _collect       = ' '
      EXCEPTIONS
        foreign_lock   = 1
        system_failure = 2
        OTHERS         = 3.
    IF sy-subrc = 0.
      MODIFY zsd_mms_suc_fact FROM TABLE ta_suc_fact.

      CALL FUNCTION 'DEQUEUE_E_TABLE'
        EXPORTING
          mode_rstable = 'E'
          tabname      = 'ZSD_MMS_SUC_FACT'
          varkey       = ' '
          x_tabname    = ' '
          x_varkey     = ' '
          _scope       = '3'
          _synchron    = ' '
          _collect     = ' '.

    ENDIF.

  ENDIF.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  GET_TABLE_DATA
*&---------------------------------------------------------------------*
*       Fetch Data from Table ZSD_MMS_REGION,ZSD_MMS_MINI_REG
*       ZSD_MMS_LOC_CODE
*----------------------------------------------------------------------*
FORM get_table_data .

  FIELD-SYMBOLS : <fs_reg> TYPE ty_reg.

  "Fetch data from Customer Master to fetch Attribute1 Details
  SELECT spras
         katr1
         vtext
         FROM tvk1t
         INTO TABLE ta_tvk1
         WHERE spras = 'E'.
  IF sy-subrc = 0.
    "do nothing
  ENDIF.


  "fetch data from State to Region Maintenance tab
  SELECT regio_cd
         state
         FROM zsd_mms_region
         INTO TABLE ta_reg.
  IF sy-subrc = 0.

    SORT ta_reg BY regio_cd state.

    UNASSIGN <fs_reg>.

    LOOP AT ta_reg ASSIGNING <fs_reg>.
      TRANSLATE <fs_reg>-state TO UPPER CASE.
    ENDLOOP.

  ENDIF.

  "fetch data from Mini Region to Plant Maintenance tab
  SELECT mini_regio
         werks
         act_plant
         FROM zsd_mms_mini_reg
         INTO TABLE ta_mini_reg.
  IF sy-subrc = 0.
    "do nothing
  ENDIF.

  "fetch dat from Location Code to Head Quarter Maintenance tab
  SELECT hdq_code
         hdq_name
         FROM zsd_mms_loc_code
         INTO TABLE ta_hdquat.
  IF sy-subrc = 0.
    "do nothing
  ENDIF.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  CUSTOMER_CHEK
*&---------------------------------------------------------------------*
*  Those Customers which are already present in Database, Update in
*  Internal Table ta_xd02 else update in ta_xd01
*  Check the Search Term field(Old Emp Code) to check the customer
*  is already present or not
*----------------------------------------------------------------------*
FORM customer_chek .

  FIELD-SYMBOLS : <fs_kna1> TYPE ty_kna1.

  " Nothing of the file before: with no address found for this file the
  " customers of the previous file were still in TA_KNA1.
  REFRESH : ta_adrc, ta_kna1.

  IF ta_file[] IS NOT INITIAL."ta_file

    SELECT addrnumber
           sort1
                FROM adrc
                INTO TABLE ta_adrc
                FOR ALL ENTRIES IN ta_file
                    WHERE sort1 = ta_file-search_term1.
    IF sy-subrc  = 0."ta_adrc

      SORT ta_adrc BY addrnumber.

      SELECT kunnr
             adrnr
             ktokd                                              "added by Gauri Tandel - 8000003597 - 27.06.2024
                  FROM kna1
                  INTO TABLE ta_kna1
                  FOR ALL ENTRIES IN ta_adrc
                      WHERE adrnr = ta_adrc-addrnumber.
      IF sy-subrc  = 0."ta_kna1
        SORT ta_kna1 BY kunnr.

        UNASSIGN <fs_kna1>.
        LOOP AT ta_kna1 ASSIGNING <fs_kna1>.

          CLEAR wa_adrc.
          READ TABLE ta_adrc INTO wa_adrc WITH KEY addrnumber = <fs_kna1>-adrnr
                                                   BINARY SEARCH.
          IF sy-subrc = 0.

            <fs_kna1>-sort1 = wa_adrc-sort1.

          ENDIF.

        ENDLOOP.


      ENDIF."ta_kna1
    ENDIF."ta_adrc

    " The employee code is also - in S/4HANA above all - the business
    " partner's search term (BUT000-BU_SORT1). The partner's address
    " interface has no search term, so an employee created in S/4HANA need
    " not carry the code on the address (ADRC-SORT1), and found only there
    " he was created again at every upload that named him: one duplicate
    " per change in the file (QA, 06.12.2026). Both ways are asked now.
    TYPES: BEGIN OF lty_code,
             code TYPE but000-bu_sort1,
           END OF lty_code.
    DATA : lta_code TYPE STANDARD TABLE OF lty_code,
           lwa_code TYPE lty_code.
    CLEAR lwa_code.
    LOOP AT ta_file INTO wa_file WHERE search_term1 IS NOT INITIAL.
      lwa_code-code = to_upper( condense( CONV string( wa_file-search_term1 ) ) ).
      APPEND lwa_code TO lta_code.
    ENDLOOP.
    CLEAR wa_file.
    SORT lta_code BY code.
    DELETE ADJACENT DUPLICATES FROM lta_code COMPARING code.
    IF lta_code IS NOT INITIAL.
      SELECT k~kunnr AS kunnr, k~adrnr AS adrnr, k~ktokd AS ktokd, b~bu_sort1 AS sort1
        FROM but000 AS b
        INNER JOIN cvi_cust_link AS l ON l~partner_guid = b~partner_guid
        INNER JOIN kna1 AS k ON k~kunnr = l~customer
        FOR ALL ENTRIES IN @lta_code
        WHERE b~bu_sort1 = @lta_code-code
          AND k~ktokd = @co_ktokd
        INTO TABLE @DATA(lta_bpcust).
      LOOP AT lta_bpcust INTO DATA(lwa_bpcust).
        IF NOT line_exists( ta_kna1[ kunnr = lwa_bpcust-kunnr ] ).
          APPEND CORRESPONDING #( lwa_bpcust ) TO ta_kna1.
        ENDIF.
      ENDLOOP.
    ENDIF.
    " The search terms as SAP keeps them (upper case); an employee with more
    " than one customer of group ZDOF - duplicates of earlier runs - is
    " changed in the oldest, and the others are named in the log.
    LOOP AT ta_kna1 ASSIGNING <fs_kna1>.
      <fs_kna1>-sort1 = to_upper( <fs_kna1>-sort1 ).
    ENDLOOP.
    SORT ta_kna1 BY sort1 ktokd kunnr.

    REFRESH : ta_xd02,ta_xd01."++Prashant S #8000006749 #CRDK974310 11.02.2020
    CLEAR : wa_file,wa_xd01,wa_xd02.
    LOOP AT ta_file INTO wa_file.

      CLEAR wa_kna1.
*      READ TABLE ta_kna1 INTO wa_kna1 WITH KEY sort1 = wa_file-search_term1. "added by Gauri Tandel - 8000003597 - 27.06.2024
      DATA(lv_code) = CONV adrc-sort1( to_upper( condense( CONV string( wa_file-search_term1 ) ) ) ).
      READ TABLE ta_kna1 INTO wa_kna1 WITH KEY sort1 = lv_code ktokd = co_ktokd BINARY SEARCH.
      IF sy-subrc = 0.

        " Several customers for one employee: said once per employee.
        DATA(lv_dupl) = ``.
        LOOP AT ta_kna1 INTO DATA(lwa_dupl) WHERE sort1 = lv_code AND ktokd = co_ktokd
                                               AND kunnr <> wa_kna1-kunnr.
          lv_dupl = |{ lv_dupl } { lwa_dupl-kunnr ALPHA = OUT }|.
        ENDLOOP.
        IF lv_dupl IS NOT INITIAL AND NOT line_exists( ta_msg[ old_emp = lv_code ] ).
          CLEAR wa_msg.
          wa_msg-old_emp = lv_code.
          wa_msg-message = |Employee { lv_code } has more than one customer in group { co_ktokd }: | &&
                           |{ wa_kna1-kunnr ALPHA = OUT } is changed; also{ lv_dupl } - block or delete | &&
                           |the duplicate(s)|.
          APPEND wa_msg TO ta_msg.
          CLEAR wa_msg.
        ENDIF.

        wa_xd02-kunnr           = wa_kna1-kunnr.
        wa_xd02-title           = wa_file-title.
        wa_xd02-name1           = wa_file-name1.
        wa_xd02-name2           = wa_file-name2.
        wa_xd02-name3           = wa_file-name3.
        wa_xd02-name4           = wa_file-name4.
        wa_xd02-search_term1    = wa_file-search_term1.
        wa_xd02-search_term2    = wa_file-search_term2.
        wa_xd02-street          = wa_file-street.
        wa_xd02-street1         = wa_file-street1.
        wa_xd02-street2         = wa_file-street2.
        wa_xd02-street3         = wa_file-street3.
        wa_xd02-street4         = wa_file-street4.
        wa_xd02-post_code       = wa_file-post_code.
        wa_xd02-city            = wa_file-city.
        wa_xd02-country         = wa_file-country.
        wa_xd02-region          = wa_file-region.
        wa_xd02-mbl             = wa_file-mbl.
        wa_xd02-email           = wa_file-email.
        wa_xd02-attribute1      = wa_file-attribute1.
        wa_xd02-corporate_grp   = wa_file-corporate_grp.
**        wa_xd02-recon_acc       = wa_file-recon_acc.
        wa_xd02-sort_key        = wa_file-sort_key.
        wa_xd02-cust_grp        = wa_file-cust_grp.
        wa_xd02-currency        = wa_file-currency.
        wa_xd02-cust_pric_proc  = wa_file-cust_pric_proc.
        wa_xd02-cust_stats_grp  = wa_file-cust_stats_grp.
        wa_xd02-shp_cond        = wa_file-shp_cond.
        wa_xd02-dvl_plant       = wa_file-dvl_plant.
        wa_xd02-max_part_dlv    = wa_file-max_part_dlv.
        wa_xd02-acc_assmt_grp   = wa_file-acc_assmt_grp.
        wa_xd02-taxkd01         = wa_file-taxkd01.
        wa_xd02-taxkd02         = wa_file-taxkd02.
        wa_xd02-taxkd03         = wa_file-taxkd03.
        wa_xd02-taxkd04         = wa_file-taxkd04.
        wa_xd02-taxkd05         = wa_file-taxkd05.
        wa_xd02-taxkd06         = wa_file-taxkd06.
        wa_xd02-cust_grp5       = wa_file-cust_grp5.
        wa_xd02-appoint_date    = wa_file-appoint_date.
        wa_xd02-act_plant       = wa_file-act_plant.
        wa_xd02-profit_centre   = wa_file-profit_centre.
        wa_xd02-cost_centre     = wa_file-cost_centre.
        wa_xd02-position_id     = wa_file-position_id.
        wa_xd02-bhq             = wa_file-bhq.

        APPEND wa_xd02 TO ta_xd02.
        CLEAR wa_xd02.

      ELSE.

        " A new employee named twice in one file is one new customer, with
        " the data of the later row - two creations were two customers.
        wa_xd01  = wa_file.
        READ TABLE ta_xd01 TRANSPORTING NO FIELDS WITH KEY search_term1 = wa_file-search_term1.
        IF sy-subrc = 0.
          MODIFY ta_xd01 FROM wa_xd01 INDEX sy-tabix.
        ELSE.
          APPEND wa_xd01 TO ta_xd01.
        ENDIF.
        CLEAR wa_xd01.

      ENDIF.

      CLEAR wa_file.
    ENDLOOP.

  ENDIF."ta_file


ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  LIC_CHK_DATA_UPDATE
*&---------------------------------------------------------------------*
*       text
*----------------------------------------------------------------------*
FORM lic_chk_data_update .

  DATA :  lta_lic_chk  TYPE TABLE OF zsd_license_chk.

  IF ta_license[] IS NOT INITIAL.
    SELECT * FROM zsd_license_chk
           INTO TABLE ta_lic_chk
           FOR ALL ENTRIES IN ta_license
           WHERE kunnr = ta_license-kunnr.

    IF sy-subrc = 0.
      SORT ta_lic_chk BY kunnr.
    ENDIF.

    CLEAR : wa_license, lta_lic_chk[].

    LOOP AT ta_license INTO wa_license.

      CLEAR : wa_lic_chk.
      READ TABLE ta_lic_chk INTO wa_lic_chk WITH KEY kunnr = wa_license-kunnr
                                                     BINARY SEARCH.
      IF sy-subrc = 0.

        IF wa_lic_chk-appoint_dt EQ wa_license-apt_dt AND
           wa_lic_chk-werks EQ wa_license-werks.

          "do nothing

        ELSE.

          CLEAR : wa_lic_chk-werks,wa_lic_chk-appoint_dt.
          wa_lic_chk-kunnr      = wa_license-kunnr.
          wa_lic_chk-werks      = wa_license-werks.
          wa_lic_chk-appoint_dt = wa_license-apt_dt.
          APPEND wa_lic_chk TO lta_lic_chk.

        ENDIF.

      ELSE.

        CLEAR : wa_lic_chk-werks,wa_lic_chk-appoint_dt.
        wa_lic_chk-kunnr      = wa_license-kunnr.
        wa_lic_chk-werks      = wa_license-werks.
        wa_lic_chk-appoint_dt = wa_license-apt_dt.
        APPEND wa_lic_chk TO lta_lic_chk.
      ENDIF.

      CLEAR : wa_license,wa_lic_chk.
    ENDLOOP.

    IF lta_lic_chk[] IS NOT INITIAL.
      CALL FUNCTION 'ENQUEUE_E_TABLE'
        EXPORTING
          mode_rstable   = 'E'
          tabname        = 'ZSD_LICENSE_CHK'
          varkey         = ''
          x_tabname      = ' '
          x_varkey       = ' '
          _scope         = '2'
          _wait          = ' '
          _collect       = ' '
        EXCEPTIONS
          foreign_lock   = 1
          system_failure = 2
          OTHERS         = 3.
      IF sy-subrc = 0.

        MODIFY zsd_license_chk FROM TABLE lta_lic_chk.
        IF sy-subrc = 0.

        ENDIF.

        CALL FUNCTION 'DEQUEUE_E_TABLE'
          EXPORTING
            mode_rstable = 'E'
            tabname      = 'ZSD_LICENSE_CHK'
            varkey       = ' '
            x_tabname    = ' '
            x_varkey     = ' '
            _scope       = '3'
            _synchron    = ' '
            _collect     = ' '.

      ENDIF.
    ENDIF.

  ENDIF.

ENDFORM.