*&---------------------------------------------------------------------*
*& Report  ZSD_MMS_RESIGNED_CUST_UPD
*&
*&---------------------------------------------------------------------*
* Title             : ZSD_MMS_RESIGNED_CUST_UPD
* Author            : Prashant Shetty
* Program Type      : Executable
* Creation Date     : 03.12.2019
* Transaction       : ZSD_MMS_RESG_EMP
* Functional design : Amit Dabholkar
* Technical design  : Prashant Shetty
* Change request    : 8000005658
* Transport request : CRDK966100
* Description       : Resigned Employee Update from AL11 for MMS Project
*&---------------------------------------------------------------------*
REPORT zsd_mms_resigned_cust_upd.

*----------------------------------------------------------------------*
*  T Y P E S                                                           *
*----------------------------------------------------------------------*
TYPES : BEGIN OF ty_msg,
          cust_no  TYPE kunnr,
          leave_dt TYPE zleave_dt,
          message  TYPE string,
        END OF ty_msg,

        BEGIN OF ty_file,
          empcd   TYPE adrc-sort1,
          leav_dt TYPE zleave_dt,
        END OF ty_file,

        BEGIN OF ty_adrc,
          addrnumber TYPE ad_addrnum,
          sort1	     TYPE ad_sort1,
        END OF ty_adrc,

        BEGIN OF ty_kna1,
          kunnr	TYPE kunnr,
          adrnr	TYPE adrnr,
          aufsd	TYPE aufsd,
        END OF ty_kna1,

        BEGIN OF ty_license_chk,
          kunnr    TYPE kunnr,
          leave_dt TYPE zbg_iss_dt,
          sys_dt   TYPE zbg_exp_dt,
        END OF ty_license_chk.

*----------------------------------------------------------------------*
*  D A T A                                                             *
*----------------------------------------------------------------------*
DATA :  ta_msg  TYPE TABLE OF ty_msg,
        wa_msg  TYPE ty_msg,
        ta_file TYPE TABLE OF ty_file,
        wa_file TYPE ty_file,
        ta_adrc TYPE TABLE OF ty_adrc,
        wa_adrc TYPE ty_adrc,
        ta_kna1 TYPE TABLE OF ty_kna1,
        wa_kna1 TYPE ty_kna1.

DATA : ta_resg_emp    TYPE TABLE OF zsd_mms_resg_emp,
       wa_resg_emp    TYPE zsd_mms_resg_emp,
       ta_license_chk TYPE TABLE OF ty_license_chk,
       wa_license_chk TYPE ty_license_chk.

DATA : ta_bdcdata LIKE bdcdata OCCURS 0 WITH HEADER LINE,
       ta_mess    LIKE bdcmsgcoll OCCURS 0 WITH HEADER LINE,
       wa_ctu     TYPE ctu_params.


*----------------------------------------------------------------------*
*  CONSTANTS                                                           *
*----------------------------------------------------------------------*
CONSTANTS :co_pfile   TYPE char10     VALUE 'P_FILE',
           co_msgtyp  TYPE char1      VALUE 'S',
           co_id_path TYPE char20     VALUE 'ZMMS_SFEMP', "Success Factor Resigned Employee
           co_file    TYPE char40     VALUE 'IPROMO_Terminated_employee*',
           co_id_num1 TYPE numc3      VALUE '001',
           co_update  TYPE char1 VALUE 'S',
           co_display TYPE char1 VALUE 'N'.


*----------------------------------------------------------------------*
*  S E L E C T - O P T I O N S  &  P A R A M E T E R S                 *
*----------------------------------------------------------------------*
PARAMETERS: p_file TYPE rlgrap-filename DEFAULT text-003. "OBLIGATORY.


*----------------------------------------------------------------------*
*  INITIALIZATION                                                      *
*----------------------------------------------------------------------*
INITIALIZATION.

  wa_ctu-updmode = co_update.
  wa_ctu-dismode = co_display.
  wa_ctu-defsize = abap_true.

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
    MESSAGE text-004 TYPE co_msgtyp.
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

            DO.
              READ DATASET lv_file INTO lwa_line.
              IF sy-subrc EQ 0.
                IF sy-index > 1.

                  PERFORM convert_al11_wa USING lwa_line CHANGING wa_file.
                  APPEND wa_file TO ta_file.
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
            wa_msg-message = text-005.
            APPEND wa_msg TO ta_msg.
            CLEAR: wa_msg.
          ENDIF.

          IF ta_msg IS INITIAL.
            PERFORM call_bapi.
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
*&      Form  GET_ARCHIVE_PATH
*&---------------------------------------------------------------------*
*      TO GET THE ARCHIVE FOLDER PATH ON APPLICATION SEREVR
*----------------------------------------------------------------------*
*      <--P_LV_ARCPATH  text
*----------------------------------------------------------------------*
FORM get_archive_path  CHANGING c_arcpath.

" Code Remediation S4 AL11 file path change **BEGIN OF CHANGE BY ABAP7 25.10.2026
* CONSTANTS: lc_archive_folder TYPE char20 VALUE 'Archive\'.
**           lc_archive_folder TYPE char20 VALUE '\Archive\'.
*
* DATA: lv_cnt   TYPE p,
*       lv_whcnt TYPE p,
*       lv_len   TYPE p,
*       lv_level TYPE p,
*       lv_check TYPE p,
*       lv_str   TYPE char100 VALUE '0\'.
  CONSTANTS: lc_archive_folder TYPE char20 VALUE 'Archive/'.
**           lc_archive_folder TYPE char20 VALUE '\Archive\'.

  DATA: lv_cnt   TYPE p,
        lv_whcnt TYPE p,
        lv_len   TYPE p,
        lv_level TYPE p,
        lv_check TYPE p,
        lv_str   TYPE char100 VALUE '0/'.
" Code Remediation S4 AL11 file path change **END OF CHANGE BY ABAP7 25.10.2026

**  lv_len = strlen( c_arcpath ).
**
**  WHILE ( lv_whcnt <> lv_len ).
**    IF c_arcpath+lv_whcnt(1) EQ '\'.
**      lv_level = lv_level + 1.
**    ENDIF.
**
**    lv_whcnt = lv_whcnt + 1.
**  ENDWHILE.
**
**  lv_level = lv_level - 1.
**
**  CLEAR: lv_whcnt.
**  WHILE ( lv_whcnt <> lv_len ).
**    IF c_arcpath+lv_whcnt(1) EQ '\'.
**      lv_check = lv_check + 1.
**
**      IF lv_level = lv_check.
**        CONCATENATE c_arcpath+0(lv_whcnt) lc_archive_folder INTO lv_str.
**        EXIT.
**      ENDIF.
**    ENDIF.
**
**    lv_whcnt = lv_whcnt + 1.
**  ENDWHILE.

  "pass archive directory path
  CONCATENATE c_arcpath lc_archive_folder INTO lv_str.
  c_arcpath = lv_str.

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

  DATA: lv_val1 TYPE char100,
        lv_val2 TYPE char100,
        lv_val3 TYPE char100,
        lv_val4 TYPE char100,
        lv_val5 TYPE char100.

  DATA : lta_date TYPE TABLE OF lty_date,
         lwa_date TYPE lty_date.


  DATA : lv_data TYPE string,
         lv_mm   TYPE numc2,
         lv_dd   TYPE numc2,
         lv_yy   TYPE numc4.

  REFRESH lta_date.
  CLEAR   : lv_val1,lv_val2,lv_val3,lv_val4,lv_val5,
            lwa_date.


  lv_data = uwa_line.

  REPLACE ALL OCCURRENCES OF '"' IN lv_data WITH space.
  CONDENSE lv_data.

  SPLIT lv_data AT ','           "CL_ABAP_CHAR_UTILITIES=>HORIZONTAL_TAB
  INTO lv_val1  lv_val2  lv_val3  lv_val4  lv_val5.

  cwa_file-empcd   = lv_val1.
**  cwa_file-leav_dt = lv_val2.

  IF lv_val2 IS NOT INITIAL.
    SPLIT lv_val2 AT '/' INTO TABLE lta_date.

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

    CONCATENATE lv_yy lv_mm lv_dd INTO lv_val2.
    CONDENSE lv_val2.

    cwa_file-leav_dt  = lv_val2.

  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  CALL_BAPI
*&---------------------------------------------------------------------*
*       BAPI Call to mark customer as Resigned
*----------------------------------------------------------------------*
FORM call_bapi .

  DATA : lta_lic_chk TYPE TABLE OF zsd_license_chk,
         lwa_lic_chk TYPE zsd_license_chk.

  DATA : lwa_kna1 TYPE kna1,
         lwa_kna2 TYPE kna1,
         lv_kunnr TYPE kna1-kunnr,
         lv_flag  TYPE c.

  FIELD-SYMBOLS : <fs_lic_chk> TYPE zsd_license_chk.

  CONSTANTS : co_aufsd TYPE aufsd_x VALUE '08',
              co_ktokd TYPE ktokd VALUE 'ZDOF'.

  REFRESH : ta_license_chk,lta_lic_chk.
  CLEAR : lwa_kna1,lwa_kna2,lwa_kna2,lv_flag.


  "get the sap employee code by passing search teram code of AL11 file
  IF ta_file[] IS NOT INITIAL.
    REFRESH ta_adrc.
    SELECT addrnumber
           sort1
                FROM adrc
                INTO TABLE ta_adrc
                FOR ALL ENTRIES IN ta_file
                  WHERE sort1 = ta_file-empcd.
    IF sy-subrc = 0.

      SORT ta_adrc BY sort1.

      REFRESH ta_kna1.
      SELECT kunnr
             adrnr
             aufsd
                  FROM kna1
                  INTO TABLE ta_kna1
                  FOR ALL ENTRIES IN ta_adrc
                    WHERE adrnr = ta_adrc-addrnumber.
      IF sy-subrc = 0.

        DELETE ta_kna1 WHERE aufsd = co_aufsd.
        SORT ta_kna1 BY adrnr.

      ENDIF.
    ENDIF.
  ENDIF.

  IF ta_file[] IS NOT INITIAL.

    CLEAR wa_file.
    LOOP AT ta_file INTO wa_file.

      CLEAR : lwa_kna1,lwa_kna2,
              lv_kunnr,lv_flag.

      CLEAR wa_adrc.
      READ TABLE ta_adrc INTO wa_adrc WITH KEY sort1 = wa_file-empcd
                                               BINARY SEARCH.
      IF sy-subrc = 0."wa_adrc

        CLEAR wa_kna1.
        READ TABLE ta_kna1 INTO wa_kna1 WITH KEY adrnr = wa_adrc-addrnumber
                                                 BINARY SEARCH.
        IF sy-subrc = 0."sort1

          lwa_kna1-kunnr = wa_kna1-kunnr.
          lwa_kna1-aufsd = co_aufsd.
          lwa_kna1-ktokd = co_ktokd.

          CALL FUNCTION 'SD_CUSTOMER_MAINTAIN_ALL'
            EXPORTING
              i_kna1                  = lwa_kna1
              pi_postflag             = abap_true
            IMPORTING
              e_kunnr                 = lv_kunnr
              o_kna1                  = lwa_kna2
              e_sd_cust_1321_done     = lv_flag
            EXCEPTIONS
              client_error            = 1
              kna1_incomplete         = 2
              knb1_incomplete         = 3
              knb5_incomplete         = 4
              knvv_incomplete         = 5
              kunnr_not_unique        = 6
              sales_area_not_unique   = 7
              sales_area_not_valid    = 8
              insert_update_conflict  = 9
              number_assignment_error = 10
              number_not_in_range     = 11
              number_range_not_extern = 12
              number_range_not_intern = 13
              account_group_not_valid = 14
              parnr_invalid           = 15
              bank_address_invalid    = 16
              tax_data_not_valid      = 17
              no_authority            = 18
              company_code_not_unique = 19
              dunning_data_not_valid  = 20
              knb1_reference_invalid  = 21
              cam_error               = 22
              OTHERS                  = 23.
          IF sy-subrc <> 0.
* Implement suitable error handling here
          ENDIF.

          IF lv_flag = abap_true.

            "Update Table ZSD_LICENSE_CHK
            CLEAR wa_license_chk.
            wa_license_chk-kunnr    = lwa_kna2-kunnr.
            wa_license_chk-leave_dt = wa_file-leav_dt.
            wa_license_chk-sys_dt   = sy-datum.
            APPEND wa_license_chk TO ta_license_chk.
            CLEAR  wa_license_chk.

            CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'.

          ELSE.
            CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK' .
          ENDIF.


          PERFORM message_log USING wa_file lwa_kna2 lv_flag.

          CLEAR wa_file.

        ENDIF."sort1
      ENDIF."wa_adrc
    ENDLOOP.
  ENDIF.

  "Update Field BG Issue Date,BG Expiry Date in ZSD_LICENSE_CHK
  "Above Dates are Employee Leave Date and System Date respectively
  IF ta_license_chk[] IS NOT INITIAL."ta_license_chk

    SORT ta_license_chk BY kunnr.

    SELECT * FROM zsd_license_chk
             INTO TABLE lta_lic_chk
             FOR ALL ENTRIES IN ta_license_chk
             WHERE kunnr = ta_license_chk-kunnr.
    IF sy-subrc = 0."lta_lic_chk

      CLEAR wa_license_chk.
" Code Remediation changes S4 2025_A Conversion **BEGIN OF CHANGE BY ABAP7 25.06.2026  FOR ATC
SORT lta_lic_chk BY kunnr .
" Code Remediation changes S4 2025_A Conversion * *END OF CHANGE BY ABAP7 25.06.2026 FOR ATC
      LOOP AT ta_license_chk INTO wa_license_chk.

        CLEAR lwa_lic_chk.
        READ TABLE lta_lic_chk INTO lwa_lic_chk WITH KEY kunnr = wa_license_chk-kunnr
                                                               BINARY SEARCH.
        IF sy-subrc = 0.
          lwa_lic_chk-bg_iss_dt = wa_license_chk-leave_dt.
          lwa_lic_chk-bg_exp_dt = wa_license_chk-sys_dt.
        ELSE.
          lwa_lic_chk-kunnr  = wa_license_chk-kunnr.
          lwa_lic_chk-bg_iss_dt = wa_license_chk-leave_dt.
          lwa_lic_chk-bg_exp_dt = wa_license_chk-sys_dt.
        ENDIF.
        APPEND lwa_lic_chk TO lta_lic_chk.
        CLEAR : lwa_lic_chk,wa_license_chk.
      ENDLOOP.

    ELSE.

      CLEAR wa_license_chk.
      LOOP AT ta_license_chk INTO wa_license_chk.
        lwa_lic_chk-kunnr  = wa_license_chk-kunnr.
        lwa_lic_chk-bg_iss_dt = wa_license_chk-leave_dt.
        lwa_lic_chk-bg_exp_dt = wa_license_chk-sys_dt.
        APPEND lwa_lic_chk TO lta_lic_chk.
        CLEAR : lwa_lic_chk,wa_license_chk.
      ENDLOOP.


    ENDIF."lta_lic_chk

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

  ENDIF."ta_license_chk

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  UPD_TABLE
*&---------------------------------------------------------------------*
*       Update Record in Table ZSD_MMS_RESG_EMP
*----------------------------------------------------------------------*
FORM upd_table .

  REFRESH : ta_resg_emp.
  CLEAR :wa_msg,wa_resg_emp.

  LOOP AT ta_msg INTO wa_msg.
    wa_resg_emp-kunnr    = wa_msg-cust_no.
    wa_resg_emp-leave_dt = wa_msg-leave_dt.
    wa_resg_emp-cr_date = sy-datum.
    wa_resg_emp-status   = wa_msg-message.

    APPEND wa_resg_emp TO ta_resg_emp.
    CLEAR  wa_resg_emp.
    CLEAR  wa_msg.
  ENDLOOP.

  IF ta_resg_emp[] IS NOT INITIAL.

    CALL FUNCTION 'ENQUEUE_E_TABLE'
      EXPORTING
        mode_rstable   = 'E'
        tabname        = 'ZSD_MMS_RESG_EMP'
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
      MODIFY zsd_mms_resg_emp FROM TABLE ta_resg_emp.

      CALL FUNCTION 'DEQUEUE_E_TABLE'
        EXPORTING
          mode_rstable = 'E'
          tabname      = 'ZSD_MMS_RESG_EMP'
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

  REFRESH : ta_resg_emp.
  CLEAR :wa_msg,wa_resg_emp.

  LOOP AT ta_msg INTO wa_msg.
    wa_resg_emp-kunnr    = wa_msg-cust_no.
    wa_resg_emp-leave_dt = wa_msg-leave_dt.
    wa_resg_emp-cr_date  = sy-datum.
    wa_resg_emp-status   = wa_msg-message.

    APPEND wa_resg_emp TO ta_resg_emp.
    CLEAR  wa_resg_emp.
    CLEAR  wa_msg.
  ENDLOOP.

  IF ta_resg_emp[] IS NOT INITIAL.

    CALL FUNCTION 'ENQUEUE_E_TABLE'
      EXPORTING
        mode_rstable   = 'E'
        tabname        = 'ZSD_MMS_RESG_EMP'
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
      MODIFY zsd_mms_resg_emp FROM TABLE ta_resg_emp.

      CALL FUNCTION 'DEQUEUE_E_TABLE'
        EXPORTING
          mode_rstable = 'E'
          tabname      = 'ZSD_MMS_RESG_EMP'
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
*&      Form  MESSAGE_LOG
*&---------------------------------------------------------------------*
*       IT WILL GIVE THE MESSAGE DESCRIPTION IN LOG TABLE
*----------------------------------------------------------------------*
FORM message_log  USING u_lwa_file LIKE wa_file
                        u_lwa_kna2 LIKE kna1
                        u_lv_flag.

  IF u_lv_flag = abap_true.

    wa_msg-cust_no  = u_lwa_file-empcd.
    wa_msg-leave_dt = u_lwa_file-leav_dt.
    wa_msg-message  = text-m01.

  ELSE.

    wa_msg-cust_no  = u_lwa_file-empcd.
    wa_msg-leave_dt = u_lwa_file-leav_dt.
    wa_msg-message  = text-m02.

  ENDIF.

  APPEND wa_msg TO ta_msg.
  CLEAR wa_msg.

ENDFORM.