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

  DATA : lta_files   TYPE TABLE OF epsfili,
         lwa_files   TYPE epsfili,
         lwa_line    TYPE string,
         lv_file     TYPE rcgiedial-iefile,
         lv_filename TYPE rcgiedial-iefile,
         lv_arcpath  TYPE rcgiedial-iefile.

  DATA : lv_path      TYPE rcgiedial-iefile,
         lv_dir       TYPE epsf-epsdirnam,
         lv_filecount TYPE p,
         lv_len       TYPE p.

  CONSTANTS: lc_ext     TYPE char4 VALUE '.csv',                  "'.csv',
             lc_extstr1 TYPE char3 VALUE 'csv',                   "'csv',
             lc_extstr2 TYPE char3 VALUE 'CSV'.


  REFRESH : lta_files,ta_msg.
  CLEAR   : lv_dir,lv_path,lv_filecount,lwa_line,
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
    IF sy-subrc = 0 AND lv_path IS NOT INITIAL.

      lv_dir = lv_path.

      CALL FUNCTION 'EPS_GET_DIRECTORY_LISTING'
        EXPORTING
          dir_name               = lv_dir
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
          SPLIT lwa_files-name AT '.' INTO DATA(lv_1) DATA(lv_2).

          IF lv_2 IS NOT INITIAL.

            "" SKIP THE FILE IF NOT TEXT FILE
            IF lv_2 NE lc_extstr1 AND lv_2 NE lc_extstr2.
              CONTINUE.
            ENDIF.

          ELSE.
            "" SKIP THE FILE IF NO EXTENSION
            CONTINUE.
          ENDIF.

          "file name
          lv_file = lwa_files-name.

          lv_filename = lv_file.
          CONCATENATE lv_path lv_file INTO lv_file.

          "OPEN THE FILE
          OPEN DATASET lv_file FOR INPUT IN TEXT MODE ENCODING DEFAULT.
          IF sy-subrc = 0.

            "get the data for State,Mini Region,Location Code
            PERFORM get_table_data.

            DO.
              READ DATASET lv_file INTO lwa_line.
              IF sy-subrc EQ 0.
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
          ENDIF.

          IF ta_msg IS INITIAL.

            "If File Contains Employee Which is already Present, need to modify employee
            "Else Create New Employee
            PERFORM customer_chek.

            IF ta_xd01[] IS NOT INITIAL.
              PERFORM run_bdc_xd01.
            ENDIF.

            IF ta_xd02[] IS NOT INITIAL.
              PERFORM run_bdc_xd02.
              PERFORM lic_chk_data_update.
            ENDIF.

            IF ta_msg IS NOT INITIAL.
              PERFORM upd_table.
            ENDIF.
          ELSE.
            PERFORM upd_err_table.
          ENDIF.

          CLEAR lwa_files.
        ENDLOOP.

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

  REPLACE ALL OCCURRENCES OF '","' IN lv_data WITH '|'.
  CONDENSE lv_data.

  REPLACE ALL OCCURRENCES OF '"' IN lv_data WITH space.
  CONDENSE lv_data.

  SPLIT lv_data AT '|'           "CL_ABAP_CHAR_UTILITIES=>HORIZONTAL_TAB
  INTO lv_val1  lv_val2  lv_val3  lv_val4  lv_val5  lv_val6
       lv_val7  lv_val8  lv_val9  lv_val10 lv_val11 lv_val12
       lv_val13 lv_val14 lv_val15 lv_val16 lv_val17 lv_val18
       lv_val19 lv_val20 lv_val21 lv_val22 lv_val23 lv_val24
       lv_val25 lv_val26 lv_val27 lv_val28 lv_val29 lv_val30
       lv_val31 lv_val32 lv_val33 lv_val34 lv_val35 lv_val36
       lv_val37 lv_val38 lv_val39 lv_val40 lv_val41 lv_val42.

  cwa_file-title         = lv_val35.

  CLEAR lv_name.
  CONCATENATE lv_val3 lv_val5 lv_val4 INTO lv_name SEPARATED BY space.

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
FORM get_archive_path  CHANGING c_arcpath.

**  CONSTANTS: lc_archive_folder TYPE char20 VALUE 'Archive\'.
  " Code Remediation S4 AL11 file path change **BEGIN OF CHANGE BY ABAP7 25.10.2026
* CONSTANTS: lc_archive_folder TYPE char20 VALUE '\Archieve\'.
**             lc_archive_folder TYPE char20 VALUE '\Archive\'.
*
* DATA: lv_cnt   TYPE p,
*       lv_whcnt TYPE p,
*       lv_len   TYPE p,
*       lv_level TYPE p,
*       lv_check TYPE p,
*       lv_str   TYPE char100 VALUE '0\'.
*
* lv_len = strlen( c_arcpath ).
*
* WHILE ( lv_whcnt <> lv_len ).
*   IF c_arcpath+lv_whcnt(1) EQ '\'.
*     lv_level = lv_level + 1.
*   ENDIF.
  CONSTANTS: lc_archive_folder TYPE char20 VALUE '/Archieve/'.
**             lc_archive_folder TYPE char20 VALUE '\Archive\'.

  DATA: lv_cnt   TYPE p,
        lv_whcnt TYPE p,
        lv_len   TYPE p,
        lv_level TYPE p,
        lv_check TYPE p,
        lv_str   TYPE char100 VALUE '0/'.

  lv_len = strlen( c_arcpath ).

  WHILE ( lv_whcnt <> lv_len ).
    IF c_arcpath+lv_whcnt(1) EQ '/'.
      lv_level = lv_level + 1.
    ENDIF.
    " Code Remediation S4 AL11 file path change **END OF CHANGE BY ABAP7 25.10.2026

    lv_whcnt = lv_whcnt + 1.
  ENDWHILE.

  lv_level = lv_level - 1.

  CLEAR: lv_whcnt.
  WHILE ( lv_whcnt <> lv_len ).
    " Code Remediation S4 AL11 file path change **BEGIN OF CHANGE BY ABAP7 25.10.2026
*   IF c_arcpath+lv_whcnt(1) EQ '\'.
*     lv_check = lv_check + 1.
*
*     IF lv_level = lv_check.
*       CONCATENATE c_arcpath+0(lv_whcnt) lc_archive_folder INTO lv_str.
*       EXIT.
*     ENDIF.
*   ENDIF.
    IF c_arcpath+lv_whcnt(1) EQ '/'.
      lv_check = lv_check + 1.

      IF lv_level = lv_check.
        CONCATENATE c_arcpath+0(lv_whcnt) lc_archive_folder INTO lv_str.
        EXIT.
      ENDIF.
    ENDIF.
    " Code Remediation S4 AL11 file path change **END OF CHANGE BY ABAP7 25.10.2026

    lv_whcnt = lv_whcnt + 1.
  ENDWHILE.

  "" PASS ARCHIVE DIRECTORY PATH
**  CONCATENATE c_arcpath lc_archive_folder INTO lv_str.
  c_arcpath = lv_str.


ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  ARCHIVE_FILE
*&---------------------------------------------------------------------*
*       TO ARCHIVE THE FILE(ON APPL. SERVER) ONCE USED IN PROGRAM
*----------------------------------------------------------------------*
*      -->P_LV_FILE  text
*      -->P_LV_ARCPATH  text
*----------------------------------------------------------------------*
FORM archive_file  USING    u_file
                            u_arcpath.

  CALL FUNCTION 'ARCHIVFILE_SERVER_TO_SERVER'
    EXPORTING
      sourcepath       = CONV sapb-sappfad( u_file )
      targetpath       = CONV sapb-sappfad( u_arcpath )
    EXCEPTIONS
      error_file       = 1
      no_authorization = 2
      OTHERS           = 3.

  DELETE DATASET u_file.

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

    " --- Data declarations ---
    DATA ls_IS_MASTER_DATA TYPE cmds_ei_main.
    DATA ls_ES_MASTER_DATA_CORRECT TYPE cmds_ei_main.
    DATA ls_ES_MESSAGE_CORRECT TYPE cvis_message.
    DATA ls_ES_MASTER_DATA_DEFECTIVE TYPE cmds_ei_main.
    DATA ls_ES_MESSAGE_DEFECTIVE TYPE cvis_message.
    DATA ls_company TYPE cmds_ei_company.
    DATA ls_sales TYPE cmds_ei_sales.
    DATA ls_customers TYPE cmds_ei_extern.
    DATA ls_smtp TYPE cvis_ei_smtp_str.
    DATA ls_tax_ind TYPE cmds_ei_tax_ind.

    "SOC by alefiya for 8000005161 on 27.11.2026
    CLEAR:
      ls_is_master_data,
      ls_es_master_data_correct,
      ls_es_message_correct,
      ls_es_master_data_defective,
      ls_es_message_defective,
      ls_company,
      ls_sales,
      ls_customers,
      ls_smtp,
      ls_tax_ind.
    "EOC by alefiya for 8000005161 on 27.11.2026

    " --- Auto-mapped field assignments (via DD03L rollname) ---
    " RF02D-BUKRS -> IS_MASTER_DATA-BUKRS (BUKRS)
    ls_company-data_key-bukrs = co_bukrs.
    " RF02D-VKORG -> IS_MASTER_DATA-VKORG (VKORG)
    ls_sales-data_key-vkorg = co_vkorg.
    " RF02D-VTWEG -> IS_MASTER_DATA-VTWEG (VTWEG)
    ls_sales-data_key-vtweg = co_vtweg.
    " RF02D-SPART -> IS_MASTER_DATA-SPART (SPART)
    ls_sales-data_key-spart = co_spart.
    " RF02D-KTOKD -> IS_MASTER_DATA-KTOKD (KTOKD)
    ls_customers-central_data-central-data-ktokd = co_ktokd.
    ls_customers-central_data-central-datax-ktokd = 'X'.
    " ADDR1_DATA-NAME1 -> IS_MASTER_DATA-NAME (AD_NAME1)
    ls_customers-central_data-address-postal-data-name = wa_xd01-name1.
    ls_customers-central_data-address-postal-datax-name = 'X'.
    " ADDR1_DATA-NAME2 -> IS_MASTER_DATA-NAME_2 (AD_NAME2)
    ls_customers-central_data-address-postal-data-name_2 = wa_xd01-name2.
    ls_customers-central_data-address-postal-datax-name_2 = 'X'.
    " ADDR1_DATA-NAME3 -> IS_MASTER_DATA-NAME_3 (AD_NAME3)
    ls_customers-central_data-address-postal-data-name_3 = wa_xd01-name3.
    ls_customers-central_data-address-postal-datax-name_3 = 'X'.
    " ADDR1_DATA-NAME4 -> IS_MASTER_DATA-NAME_4 (AD_NAME4)
    ls_customers-central_data-address-postal-data-name_4 = wa_xd01-name4.
    ls_customers-central_data-address-postal-datax-name_4 = 'X'.
    " ADDR1_DATA-STR_SUPPL1 -> IS_MASTER_DATA-STR_SUPPL1 (AD_STRSPP1)
    ls_customers-central_data-address-postal-data-str_suppl1 = wa_xd01-street1.
    ls_customers-central_data-address-postal-datax-str_suppl1 = 'X'.
    " ADDR1_DATA-STR_SUPPL2 -> IS_MASTER_DATA-STR_SUPPL2 (AD_STRSPP2)
    ls_customers-central_data-address-postal-data-str_suppl2 = wa_xd01-street2.
    ls_customers-central_data-address-postal-datax-str_suppl2 = 'X'.
    " ADDR1_DATA-STREET -> IS_MASTER_DATA-STREET (AD_STREET)
    ls_customers-central_data-address-postal-data-street = wa_xd01-street.
    ls_customers-central_data-address-postal-datax-street = 'X'.
    " ADDR1_DATA-STR_SUPPL3 -> IS_MASTER_DATA-STR_SUPPL3 (AD_STRSPP3)
    ls_customers-central_data-address-postal-data-str_suppl3 = wa_xd01-street3.
    ls_customers-central_data-address-postal-datax-str_suppl3 = 'X'.
    " ADDR1_DATA-LOCATION -> IS_MASTER_DATA-LOCATION (AD_LCTN)
    ls_customers-central_data-address-postal-data-location = wa_xd01-street4.
    ls_customers-central_data-address-postal-datax-location = 'X'.
    " ADDR1_DATA-POST_CODE1 -> IS_MASTER_DATA-POSTL_COD1 (AD_PSTCD1)
    ls_customers-central_data-address-postal-data-postl_cod1 = wa_xd01-post_code.
    ls_customers-central_data-address-postal-datax-postl_cod1 = 'X'.
    " ADDR1_DATA-CITY1 -> IS_MASTER_DATA-CITY (AD_CITY1)
    ls_customers-central_data-address-postal-data-city = wa_xd01-city.
    ls_customers-central_data-address-postal-datax-city = 'X'.
    " ADDR1_DATA-COUNTRY -> IS_MASTER_DATA-COUNTRY (LAND1)
    ls_customers-central_data-address-postal-data-country = wa_xd01-country.
    ls_customers-central_data-address-postal-datax-country = 'X'.
    " ADDR1_DATA-REGION -> IS_MASTER_DATA-REGION (REGIO)
    ls_customers-central_data-address-postal-data-region = wa_xd01-region.
    ls_customers-central_data-address-postal-datax-region = 'X'.
    " ADDR1_DATA-LANGU -> IS_MASTER_DATA-LANGU (SPRAS)
    ls_customers-central_data-address-postal-data-langu = co_lang.
    ls_customers-central_data-address-postal-datax-langu = 'X'.
    " SZA1_D0100-SMTP_ADDR -> IS_MASTER_DATA-E_MAIL (AD_SMTPADR)
    ls_smtp-contact-data-e_mail = wa_xd01-email.
    ls_smtp-contact-datax-e_mail = 'X'.
    " KNA1-KATR1 -> IS_MASTER_DATA-KATR1 (KATR1)
    ls_customers-central_data-central-data-katr1 = wa_xd01-attribute1.
    ls_customers-central_data-central-datax-katr1 = 'X'.
    " KNA1-KONZS -> IS_MASTER_DATA-KONZS (KONZS)
    ls_customers-central_data-central-data-konzs = wa_xd01-corporate_grp.
    ls_customers-central_data-central-datax-konzs = 'X'.
    " KNB1-ZUAWA -> IS_MASTER_DATA-ZUAWA (DZUAWA)
    ls_company-data-zuawa = wa_xd01-sort_key.
    ls_company-datax-zuawa = 'X'.
    " KNB1-XZVER -> IS_MASTER_DATA-XZVER (XZVER)
    ls_company-data-xzver = co_x.
    ls_company-datax-xzver = 'X'.
    " KNVV-KDGRP -> IS_MASTER_DATA-KDGRP (KDGRP)
    ls_sales-data-kdgrp = wa_xd01-cust_grp.
    ls_sales-datax-kdgrp = 'X'.
    " KNVV-WAERS -> IS_MASTER_DATA-WAERS (WAERS_V02D)
    ls_sales-data-waers = wa_xd01-currency.
    ls_sales-datax-waers = 'X'.
    " KNVV-KALKS -> IS_MASTER_DATA-KALKS (KALKS)
    ls_sales-data-kalks = wa_xd01-cust_pric_proc.
    ls_sales-datax-kalks = 'X'.
    " KNVV-VERSG -> IS_MASTER_DATA-VERSG (STGKU)
    ls_sales-data-versg = wa_xd01-cust_stats_grp.
    ls_sales-datax-versg = 'X'.
    " KNVV-KZAZU -> IS_MASTER_DATA-KZAZU (KZAZU_D)
    ls_sales-data-kzazu = co_x.
    ls_sales-datax-kzazu = 'X'.
    " KNVV-VSBED -> IS_MASTER_DATA-VSBED (VSBED)
    ls_sales-data-vsbed = wa_xd01-shp_cond.
    ls_sales-datax-vsbed = 'X'.
    " KNVV-VWERK -> IS_MASTER_DATA-VWERK (DWERK_EXT)
    ls_sales-data-vwerk = wa_xd01-dvl_plant.
    ls_sales-datax-vwerk = 'X'.
    " KNVV-KTGRD -> IS_MASTER_DATA-KTGRD (KTGRD)
    ls_sales-data-ktgrd = wa_xd01-acc_assmt_grp.
    ls_sales-datax-ktgrd = 'X'.
    " KNVI-TAXKD(01) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax1.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(02) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax6.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(03) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax3.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(04) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax4.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(05) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax5.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(06) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax5.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVV-KVGR5 -> IS_MASTER_DATA-KVGR5 (KVGR5)
    ls_sales-data-kvgr5 = wa_xd01-cust_grp5.
    ls_sales-datax-kvgr5 = 'X'.
    " ZSD_LICENSE_CHK-WERKS -> IS_MASTER_DATA-WERKS (WERKS_D)
    ls_customers-central_data-central-data-werks = wa_xd01-act_plant.
    ls_customers-central_data-central-datax-werks = 'X'.
    "Title Medi
    ls_customers-central_data-address-postal-data-title  = wa_xd01-title.
    ls_customers-central_data-address-postal-datax-title = abap_true.
    "Sort1
    ls_customers-central_data-address-postal-data-sort1  = wa_xd01-search_term1.
    ls_customers-central_data-address-postal-datax-sort1 = abap_true.
    "Sort2
    ls_customers-central_data-address-postal-data-sort2  = wa_xd01-search_term2.
    ls_customers-central_data-address-postal-datax-sort2 = abap_true.
    "Mobile Number
    DATA: lt_phone TYPE cvis_ei_phone_t,
          ls_phone TYPE cvis_ei_phone_str.

    CLEAR ls_phone.
    ls_phone-contact-data-tel_no    = wa_xd01-mbl.
    ls_phone-contact-datax-tel_no   = abap_true.
    ls_phone-contact-data-r_3_user  = '2'.           " '2' = Mobile
    ls_phone-contact-datax-r_3_user = abap_true.
    APPEND ls_phone TO lt_phone.
    ls_customers-central_data-address-communication-phone-phone = lt_phone.

    DATA: lt_text  TYPE cvis_ei_text_t,
          ls_text  TYPE cvis_ei_text,
          ls_tline TYPE tline.

    "--- Profit Centre ---
    CLEAR: ls_text, ls_tline.
    ls_text-task              = 'I'.
    ls_text-data_key-text_id     = 'Z002'.               " Text ID
    ls_text-data_key-langu  = co_lang.              " Language ← tdspras NOT spras

    ls_tline-tdformat         = '*'.                  " Paragraph format
    ls_tline-tdline           = wa_xd01-profit_centre." Text value
    APPEND ls_tline TO ls_text-data.                  " Append to DATA table directly
    APPEND ls_text TO lt_text.

    "--- Cost Centre ---
    CLEAR: ls_text, ls_tline.
    ls_text-task              = 'I'.
    ls_text-data_key-text_id    = 'Z003'.
    ls_text-data_key-langu  = co_lang.
    ls_tline-tdformat         = '*'.
    ls_tline-tdline           = wa_xd01-cost_centre.
    APPEND ls_tline TO ls_text-data.
    APPEND ls_text TO lt_text.

    "--- Position ID ---
    CLEAR: ls_text, ls_tline.
    ls_text-task              = 'I'.
    ls_text-data_key-text_id     = 'Z004'.
    ls_text-data_key-langu  = co_lang.
    ls_tline-tdformat         = '*'.
    ls_tline-tdline           = wa_xd01-position_id.
    APPEND ls_tline TO ls_text-data.
    APPEND ls_text TO lt_text.

    "--- BHQ ---
    CLEAR: ls_text, ls_tline.
    ls_text-task              = 'I'.
    ls_text-data_key-text_id     = 'Z005'.
    ls_text-data_key-langu  = co_lang.
    ls_tline-tdformat         = '*'.
    ls_tline-tdline           = wa_xd01-bhq.
    APPEND ls_tline TO ls_text-data.
    APPEND ls_text TO lt_text.

    "--- Assign to customer ---
    ls_customers-central_data-text-texts = lt_text.
    " --- APPEND stubs for internal table components (innermost first) ---
    APPEND ls_tax_ind TO ls_customers-central_data-tax_ind-tax_ind.
    APPEND ls_smtp TO ls_customers-central_data-address-communication-smtp-smtp.
    APPEND ls_sales TO ls_customers-sales_data-sales.
    APPEND ls_company TO ls_customers-company_data-company.
    APPEND ls_customers TO ls_is_master_data-customers.

    cmd_ei_api=>maintain_bapi(
      EXPORTING
        iv_test_run              = ' ' " TODO: fill value
        iv_collect_messages      = abap_true " TODO: fill value
        is_master_data           = ls_IS_MASTER_DATA
      IMPORTING
        es_master_data_correct   = ls_ES_MASTER_DATA_CORRECT
        es_message_correct       = ls_ES_MESSAGE_CORRECT
        es_master_data_defective = ls_ES_MASTER_DATA_DEFECTIVE
        es_message_defective     = ls_ES_MESSAGE_DEFECTIVE
    ).
    DATA: lv_kunnr TYPE kunnr.

    IF ls_ES_MESSAGE_DEFECTIVE-is_error IS INITIAL.

      "--- Read newly created KUNNR from response ---
      READ TABLE ls_ES_MASTER_DATA_CORRECT-customers
        INTO DATA(ls_created_customer)
        INDEX 1.

      IF sy-subrc = 0.
        lv_kunnr = ls_created_customer-header-object_instance-kunnr.
      ENDIF.

      "=== STEP 3 — Commit standard data ===
      COMMIT WORK AND WAIT.

      "=== STEP 4 — Update Z-table with new KUNNR ===
      IF lv_kunnr IS NOT INITIAL.
        DATA: ls_license TYPE zsd_license_chk.

        SELECT SINGLE *
          FROM zsd_license_chk
          INTO ls_license
          WHERE kunnr = lv_kunnr.

        IF sy-subrc = 0.
          "--- Update ---
          UPDATE zsd_license_chk
            SET appoint_dt = wa_xd01-appoint_date
                werks      = wa_xd01-act_plant
            WHERE kunnr = lv_kunnr.
        ELSE.
          "--- Insert new record ---
          CLEAR ls_license.
          ls_license-kunnr      = lv_kunnr.          " ← New KUNNR from BAPI
          ls_license-appoint_dt = wa_xd01-appoint_date.
          ls_license-werks      = wa_xd01-act_plant.
          INSERT zsd_license_chk FROM ls_license.
        ENDIF.

        COMMIT WORK AND WAIT.

      ENDIF.

    ELSE.
      ROLLBACK WORK.
    ENDIF.
    DATA(lt_msg) = ls_es_message_correct-messages.
    APPEND LINES OF ls_es_message_defective-messages TO lt_msg.
    ta_mess[] = VALUE #( FOR ls_msg IN lt_msg (
                         msgid  = ls_msg-id
                         msgtyp = ls_msg-type
                         msgnr  = ls_msg-log_msg_no
                         msgv1  = ls_msg-message_v1
                         msgv2  = ls_msg-message_v2
                         msgv3  = ls_msg-message_v3
                         msgv4  = ls_msg-message_v4
                         ) ).
    " * *End of change by ABAP7 30.06.2026

    PERFORM message_log USING wa_xd01.

    "SOC by alefiya for 8000005161 on 27.11.2026
    FREE:
  ls_is_master_data,
  ls_es_master_data_correct,
  ls_es_message_correct,
  ls_es_master_data_defective,
  ls_es_message_defective,
  lt_msg.
    "EOC by alefiya for 8000005161 on 27.11.2026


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

    " --- Data declarations ---
    DATA ls_IS_MASTER_DATA TYPE cmds_ei_main.
    DATA ls_ES_MASTER_DATA_CORRECT TYPE cmds_ei_main.
    DATA ls_ES_MESSAGE_CORRECT TYPE cvis_message.
    DATA ls_ES_MASTER_DATA_DEFECTIVE TYPE cmds_ei_main.
    DATA ls_ES_MESSAGE_DEFECTIVE TYPE cvis_message.
    DATA ls_company TYPE cmds_ei_company.
    DATA ls_sales TYPE cmds_ei_sales.
    DATA ls_customers TYPE cmds_ei_extern.
    DATA ls_smtp TYPE cvis_ei_smtp_str.
    DATA ls_tax_ind TYPE cmds_ei_tax_ind.

    "SOC by alefiya for 8000005161 on 27.11.2026
    CLEAR:
      ls_is_master_data,
      ls_es_master_data_correct,
      ls_es_message_correct,
      ls_es_master_data_defective,
      ls_es_message_defective,
      ls_company,
      ls_sales,
      ls_customers,
      ls_smtp,
      ls_tax_ind.
    "EOC by alefiya for 8000005161 on 27.11.2026

    " --- Auto-mapped field assignments (via DD03L rollname) ---
    " RF02D-BUKRS -> IS_MASTER_DATA-BUKRS (BUKRS)
    ls_company-data_key-bukrs = co_bukrs.
    " RF02D-VKORG -> IS_MASTER_DATA-VKORG (VKORG)
    ls_sales-data_key-vkorg = co_vkorg.
    " RF02D-VTWEG -> IS_MASTER_DATA-VTWEG (VTWEG)
    ls_sales-data_key-vtweg = co_vtweg.
    " RF02D-SPART -> IS_MASTER_DATA-SPART (SPART)
    ls_sales-data_key-spart = co_spart.
    " ADDR1_DATA-NAME1 -> IS_MASTER_DATA-NAME (AD_NAME1)
    ls_customers-central_data-address-postal-data-name = wa_xd02-name1.
    ls_customers-central_data-address-postal-datax-name = 'X'.
    " ADDR1_DATA-NAME2 -> IS_MASTER_DATA-NAME_2 (AD_NAME2)
    ls_customers-central_data-address-postal-data-name_2 = wa_xd02-name2.
    ls_customers-central_data-address-postal-datax-name_2 = 'X'.
    " ADDR1_DATA-NAME3 -> IS_MASTER_DATA-NAME_3 (AD_NAME3)
    ls_customers-central_data-address-postal-data-name_3 = wa_xd02-name3.
    ls_customers-central_data-address-postal-datax-name_3 = 'X'.
    " ADDR1_DATA-NAME4 -> IS_MASTER_DATA-NAME_4 (AD_NAME4)
    ls_customers-central_data-address-postal-data-name_4 = wa_xd02-name4.
    ls_customers-central_data-address-postal-datax-name_4 = 'X'.
    " ADDR1_DATA-STR_SUPPL1 -> IS_MASTER_DATA-STR_SUPPL1 (AD_STRSPP1)
    ls_customers-central_data-address-postal-data-str_suppl1 = wa_xd02-street1.
    ls_customers-central_data-address-postal-datax-str_suppl1 = 'X'.
    " ADDR1_DATA-STR_SUPPL2 -> IS_MASTER_DATA-STR_SUPPL2 (AD_STRSPP2)
    ls_customers-central_data-address-postal-data-str_suppl2 = wa_xd02-street2.
    ls_customers-central_data-address-postal-datax-str_suppl2 = 'X'.
    " ADDR1_DATA-STREET -> IS_MASTER_DATA-STREET (AD_STREET)
    ls_customers-central_data-address-postal-data-street = wa_xd02-street.
    ls_customers-central_data-address-postal-datax-street = 'X'.
    " ADDR1_DATA-STR_SUPPL3 -> IS_MASTER_DATA-STR_SUPPL3 (AD_STRSPP3)
    ls_customers-central_data-address-postal-data-str_suppl3 = wa_xd02-street3.
    ls_customers-central_data-address-postal-datax-str_suppl3 = 'X'.
    " ADDR1_DATA-LOCATION -> IS_MASTER_DATA-LOCATION (AD_LCTN)
    ls_customers-central_data-address-postal-data-location = wa_xd02-street4.
    ls_customers-central_data-address-postal-datax-location = 'X'.
    " ADDR1_DATA-POST_CODE1 -> IS_MASTER_DATA-POSTL_COD1 (AD_PSTCD1)
    ls_customers-central_data-address-postal-data-postl_cod1 = wa_xd02-post_code.
    ls_customers-central_data-address-postal-datax-postl_cod1 = 'X'.
    " ADDR1_DATA-CITY1 -> IS_MASTER_DATA-CITY (AD_CITY1)
    ls_customers-central_data-address-postal-data-city = wa_xd02-city.
    ls_customers-central_data-address-postal-datax-city = 'X'.
    " ADDR1_DATA-COUNTRY -> IS_MASTER_DATA-COUNTRY (LAND1)
    ls_customers-central_data-address-postal-data-country = wa_xd02-country.
    ls_customers-central_data-address-postal-datax-country = 'X'.
    " ADDR1_DATA-REGION -> IS_MASTER_DATA-REGION (REGIO)
    ls_customers-central_data-address-postal-data-region = wa_xd02-region.
    ls_customers-central_data-address-postal-datax-region = 'X'.
    " ADDR1_DATA-LANGU -> IS_MASTER_DATA-LANGU (SPRAS)
    ls_customers-central_data-address-postal-data-langu = co_lang.
    ls_customers-central_data-address-postal-datax-langu = 'X'.
    " SZA1_D0100-SMTP_ADDR -> IS_MASTER_DATA-E_MAIL (AD_SMTPADR)
    ls_smtp-contact-data-e_mail = wa_xd02-email.
    ls_smtp-contact-datax-e_mail = 'X'.
    " KNA1-KONZS -> IS_MASTER_DATA-KONZS (KONZS)
    ls_customers-central_data-central-data-konzs = wa_xd02-corporate_grp.
    ls_customers-central_data-central-datax-konzs = 'X'.
    " KNA1-KATR1 -> IS_MASTER_DATA-KATR1 (KATR1)
    ls_customers-central_data-central-data-katr1 = wa_xd02-attribute1.
    ls_customers-central_data-central-datax-katr1 = 'X'.
    " KNB1-ZUAWA -> IS_MASTER_DATA-ZUAWA (DZUAWA)
    ls_company-data-zuawa = wa_xd02-sort_key.
    ls_company-datax-zuawa = 'X'.
    " KNB1-XZVER -> IS_MASTER_DATA-XZVER (XZVER)
    ls_company-data-xzver = co_x.
    ls_company-datax-xzver = 'X'.
    " KNVV-KDGRP -> IS_MASTER_DATA-KDGRP (KDGRP)
    ls_sales-data-kdgrp = wa_xd02-cust_grp.
    ls_sales-datax-kdgrp = 'X'.
    " KNVV-WAERS -> IS_MASTER_DATA-WAERS (WAERS_V02D)
    ls_sales-data-waers = wa_xd02-currency.
    ls_sales-datax-waers = 'X'.
    " KNVV-KALKS -> IS_MASTER_DATA-KALKS (KALKS)
    ls_sales-data-kalks = wa_xd02-cust_pric_proc.
    ls_sales-datax-kalks = 'X'.
    " KNVV-VERSG -> IS_MASTER_DATA-VERSG (STGKU)
    ls_sales-data-versg = wa_xd02-cust_stats_grp.
    ls_sales-datax-versg = 'X'.
    " KNVV-KZAZU -> IS_MASTER_DATA-KZAZU (KZAZU_D)
    ls_sales-data-kzazu = co_x.
    ls_sales-datax-kzazu = 'X'.
    " KNVV-VSBED -> IS_MASTER_DATA-VSBED (VSBED)
    ls_sales-data-vsbed = wa_xd02-shp_cond.
    ls_sales-datax-vsbed = 'X'.
    " KNVV-VWERK -> IS_MASTER_DATA-VWERK (DWERK_EXT)
    ls_sales-data-vwerk = wa_xd02-dvl_plant.
    ls_sales-datax-vwerk = 'X'.
    " KNVV-KTGRD -> IS_MASTER_DATA-KTGRD (KTGRD)
    ls_sales-data-ktgrd = wa_xd02-acc_assmt_grp.
    ls_sales-datax-ktgrd = 'X'.
    " KNVI-TAXKD(01) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax1.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(02) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax6.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(03) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax3.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(04) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax4.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(05) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax5.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVI-TAXKD(06) -> IS_MASTER_DATA-TAXKD (TAKLD)
    ls_tax_ind-data-taxkd = co_tax5.
    ls_tax_ind-datax-taxkd = 'X'.
    " KNVV-KVGR5 -> IS_MASTER_DATA-KVGR5 (KVGR5)
    ls_sales-data-kvgr5 = wa_xd02-cust_grp5.
    ls_sales-datax-kvgr5 = 'X'.
    "kunnr
    ls_customers-header-object_instance-kunnr = wa_xd02-kunnr.
    ls_customers-header-object_task           = 'U'.    " U=Update existing
    "Title
    ls_customers-central_data-address-postal-data-title  = wa_xd02-title.
    ls_customers-central_data-address-postal-datax-title = abap_true.
    "Sort1 and Sort2
    ls_customers-central_data-address-postal-data-sort1  = wa_xd02-search_term1.
    ls_customers-central_data-address-postal-datax-sort1 = abap_true.

    ls_customers-central_data-address-postal-data-sort2  = wa_xd02-search_term2.
    ls_customers-central_data-address-postal-datax-sort2 = abap_true.
    "Mobile Number
    DATA: lt_phone TYPE cvis_ei_phone_t,
          ls_phone TYPE cvis_ei_phone_str.

    CLEAR ls_phone.
    ls_phone-contact-data-tel_no    = wa_xd02-mbl.
    ls_phone-contact-datax-tel_no   = abap_true.
    ls_phone-contact-data-r_3_user  = '2'.
    ls_phone-contact-datax-r_3_user = abap_true.
    APPEND ls_phone TO lt_phone.

    ls_customers-central_data-address-communication-phone-phone = lt_phone.
    DATA: lt_text  TYPE cvis_ei_text_t,
          ls_text  TYPE cvis_ei_text,
          ls_tline TYPE tline.

    "--- Profit Centre ---
    CLEAR: ls_text, ls_tline.
    ls_text-task              = 'I'.
    ls_text-data_key-text_id  = 'Z002'.
    ls_text-data_key-langu    = co_lang.
    ls_tline-tdformat         = '*'.
    ls_tline-tdline           = wa_xd02-profit_centre.
    APPEND ls_tline TO ls_text-data.
    APPEND ls_text TO lt_text.

    "--- Cost Centre ---
    CLEAR: ls_text, ls_tline.
    ls_text-task              = 'I'.
    ls_text-data_key-text_id  = 'Z003'.
    ls_text-data_key-langu    = co_lang.
    ls_tline-tdformat         = '*'.
    ls_tline-tdline           = wa_xd02-cost_centre.
    APPEND ls_tline TO ls_text-data.
    APPEND ls_text TO lt_text.

    "--- Position ID ---
    CLEAR: ls_text, ls_tline.
    ls_text-task              = 'I'.
    ls_text-data_key-text_id  = 'Z004'.
    ls_text-data_key-langu    = co_lang.
    ls_tline-tdformat         = '*'.
    ls_tline-tdline           = wa_xd02-position_id.
    APPEND ls_tline TO ls_text-data.
    APPEND ls_text TO lt_text.

    "--- BHQ ---
    CLEAR: ls_text, ls_tline.
    ls_text-task              = 'I'.
    ls_text-data_key-text_id  = 'Z005'.
    ls_text-data_key-langu    = co_lang.
    ls_tline-tdformat         = '*'.
    ls_tline-tdline           = wa_xd02-bhq.
    APPEND ls_tline TO ls_text-data.
    APPEND ls_text TO lt_text.

    "--- Assign to customer ---
    ls_customers-central_data-text-texts = lt_text.
    " --- APPEND stubs for internal table components (innermost first) ---
    APPEND ls_tax_ind TO ls_customers-central_data-tax_ind-tax_ind.
    APPEND ls_smtp TO ls_customers-central_data-address-communication-smtp-smtp.
    APPEND ls_sales TO ls_customers-sales_data-sales.
    APPEND ls_company TO ls_customers-company_data-company.
    APPEND ls_customers TO ls_is_master_data-customers.

    cmd_ei_api=>maintain_bapi(
      EXPORTING
        iv_test_run              = ' ' " TODO: fill value
        iv_collect_messages      = abap_true " TODO: fill value
        is_master_data           = ls_IS_MASTER_DATA
      IMPORTING
        es_master_data_correct   = ls_ES_MASTER_DATA_CORRECT
        es_message_correct       = ls_ES_MESSAGE_CORRECT
        es_master_data_defective = ls_ES_MASTER_DATA_DEFECTIVE
        es_message_defective     = ls_ES_MESSAGE_DEFECTIVE
    ).
    DATA(lt_msg) = ls_es_message_correct-messages.
    APPEND LINES OF ls_es_message_defective-messages TO lt_msg.
    ta_mess[] = VALUE #( FOR ls_msg IN lt_msg (
                         msgid  = ls_msg-id
                         msgtyp = ls_msg-type
                         msgnr  = ls_msg-log_msg_no
                         msgv1  = ls_msg-message_v1
                         msgv2  = ls_msg-message_v2
                         msgv3  = ls_msg-message_v3
                         msgv4  = ls_msg-message_v4
                         ) ).
    " * *End of change by ABAP7 30.06.2026

    PERFORM message_log_xd02 USING wa_xd02.
    "SOC by alefiya for 8000005161 on 27.11.2026
    FREE:
  ls_is_master_data,
  ls_es_master_data_correct,
  ls_es_message_correct,
  ls_es_master_data_defective,
  ls_es_message_defective,
  lt_msg.
    "EOC by alefiya for 8000005161 on 27.11.2026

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

  DATA: lwa_mess LIKE LINE OF ta_mess,
        lv_str   TYPE string.

  LOOP AT ta_mess INTO lwa_mess.
    IF NOT ( lwa_mess-msgtyp = lc_s OR lwa_mess-msgtyp = lc_e ).
      CONTINUE.
    ENDIF.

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
      wa_msg-old_emp    = u_wa_xd01-search_term1.
      wa_msg-cust_name  = u_wa_xd01-name1.
      wa_msg-message = lv_str.

      APPEND wa_msg TO ta_msg.
      CLEAR wa_msg.
    ENDIF.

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
FORM message_log_xd02 USING u_wa_xd02 LIKE wa_xd02.

  CONSTANTS: lc_s TYPE char1 VALUE 'S',
             lc_e TYPE char1 VALUE 'E'.

  DATA: lwa_mess    LIKE LINE OF ta_mess,
        lv_str      TYPE string,
        lv_msg_xd02 TYPE string.

  LOOP AT ta_mess INTO lwa_mess.
    IF NOT ( lwa_mess-msgtyp = lc_s OR lwa_mess-msgtyp = lc_e ).
      CONTINUE.
    ENDIF.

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
    ENDIF.

  ENDLOOP.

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

    REFRESH : ta_xd02,ta_xd01."++Prashant S #8000006749 #CRDK974310 11.02.2020
    CLEAR : wa_file,wa_xd01,wa_xd02.
    LOOP AT ta_file INTO wa_file.

      CLEAR wa_kna1.
*      READ TABLE ta_kna1 INTO wa_kna1 WITH KEY sort1 = wa_file-search_term1. "added by Gauri Tandel - 8000003597 - 27.06.2024
      READ TABLE ta_kna1 INTO wa_kna1 WITH KEY sort1 = wa_file-search_term1 ktokd = co_ktokd.
      IF sy-subrc = 0.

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

        wa_xd01  = wa_file.
        APPEND wa_xd01 TO ta_xd01.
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