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
*----------------------------------------------------------------------*
* Modification Information
* Date            : 03.12.2026
* Description     : S/4HANA - "it is not working" (QA, file
*                   IPROMO_Terminated_employee_20261202)
*   - The order block of a separated employee's customer was set with
*     SD_CUSTOMER_MAINTAIN_ALL, handed a KNA1 with three fields filled.
*     In S/4HANA a customer is maintained through its business partner:
*     the block is now set with CL_MD_BP_MAINTAIN (LCL_BP=>BLOCK), which
*     sends that one field, and the customer is read again afterwards.
*   - The customer was looked for by search term over every address in
*     the system and the first address found was taken: with a second
*     address under the employee code (an employee vendor, a contact)
*     no customer was found, and a customer of another account group
*     with that search term would have been blocked and moved to
*     account group ZDOF. Now: customers of account group ZDOF only,
*     every one that carries the employee code.
*   - An employee without a last working date took the date of the row
*     before (work area not cleared).
*   - ZSD_LICENSE_CHK: the rows were collected in the table they were
*     looked up in by binary search; a row not found again was written
*     with the customer and the two dates only, blanking every other
*     licence column of that customer. Each row now keeps its columns.
*   - The Z tables are committed before the next file: a rollback for a
*     customer of the next file undid them.
*   - The file is deleted only when it reached the archive folder.
*----------------------------------------------------------------------*
* Date            : 07.12.2026
* Description     : CRQ test (IPROMO_Terminated_employee_071226161401)
*   - The customer is also found through the business partner's search
*     term (BUT000-BU_SORT1): an employee customer created in S/4HANA
*     need not carry the code on its address and was never blocked.
*   - Every employee of the file has a line in the log table: without a
*     customer of group ZDOF, or blocked already, an employee had none.
*     The job log sums up blocked / blocked already / refused / no
*     customer.
*   - Who is blocked (Cipla, mail of 07.12.2026, points 3 and 4): every
*     employee of the file with a last working date, whatever column 3
*     (Employee_Status_SF) says; nobody without one. The filter on
*     "Active" of 03.12.2026 is gone. An employee without a last working
*     date has a line in the log saying so. The date is also read as
*     DD-MM-YYYY, DD.MM.YYYY and YYYY-MM-DD (a file saved in Excel).
*   - The job log says how many rows were read and how many employees are
*     to be blocked.
*   - The file is archived with OPEN DATASET instead of
*     ARCHIVFILE_SERVER_TO_SERVER, whose paths are cut at 70 characters:
*     the file was archived without its extension, or - a longer name -
*     not at all and read again at every run. A file that could not be
*     archived is said in the job log, with the target path.
*----------------------------------------------------------------------*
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
          status  TYPE char20,       " Employee_Status_SF, upper case
          lwd_txt TYPE char20,       " the last working date as the file has it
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
        wa_file TYPE ty_file.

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
* LCL_BP - the customer's order block, through the business partner API
*----------------------------------------------------------------------*
CLASS lcl_bp DEFINITION FINAL.
  PUBLIC SECTION.
    "! Sets the central order block of a customer. EV_TEXT says why not.
    CLASS-METHODS block
      IMPORTING iv_kunnr  TYPE kunnr
                iv_aufsd  TYPE aufsd_x
      EXPORTING ev_text   TYPE string
      RETURNING VALUE(rv) TYPE abap_bool.
  PRIVATE SECTION.
    CLASS-METHODS discard.
    CLASS-METHODS reset_bp.
ENDCLASS.

CLASS lcl_bp IMPLEMENTATION.

  METHOD block.
    rv = abap_false.
    CLEAR ev_text.
    DATA: ls_data TYPE cvis_ei_extern,
          lv_guid TYPE bu_partner_guid.
    SELECT SINGLE partner_guid FROM cvi_cust_link WHERE customer = @iv_kunnr INTO @lv_guid.
    IF lv_guid IS INITIAL.
      ev_text = |Customer { iv_kunnr ALPHA = OUT } has no business partner (CVI_CUST_LINK)|.
      RETURN.
    ENDIF.
    " Only the order block and its change flag: nothing else of the
    " customer is sent, so nothing else can change.
    ls_data-partner-header-object_task                  = 'U'.
    ls_data-partner-header-object_instance-bpartnerguid = lv_guid.
    ls_data-customer-header-object_task                 = 'U'.
    ls_data-customer-header-object_instance-kunnr       = iv_kunnr.
    ls_data-customer-central_data-central-data-aufsd    = iv_aufsd.
    ls_data-customer-central_data-central-datax-aufsd   = abap_true.

    DATA lt_map TYPE mdg_bs_bp_msgmap_t.
    TRY.
        cl_md_bp_maintain=>validate_single( EXPORTING i_data        = ls_data
                                            IMPORTING et_return_map = lt_map ).
      CATCH cx_root INTO DATA(lx1).
        discard( ).
        ev_text = |Validation failed: { lx1->get_text( ) }|.
        RETURN.
    ENDTRY.
    " What the validation left in the buffers goes before the real posting.
    discard( ).
    LOOP AT lt_map INTO DATA(ls_map) WHERE type CA 'EAX'.
      ev_text = |{ ls_map-message } [{ ls_map-id } { ls_map-number }]|.
      EXIT.
    ENDLOOP.
    IF ev_text IS NOT INITIAL.
      RETURN.
    ENDIF.

    DATA: lt_in  TYPE cvis_ei_extern_t,
          lt_ret TYPE bapiretm.
    APPEND ls_data TO lt_in.
    TRY.
        cl_md_bp_maintain=>maintain( EXPORTING i_data   = lt_in
                                     IMPORTING e_return = lt_ret ).
      CATCH cx_root INTO DATA(lx2).
        discard( ).
        ev_text = |Maintain failed: { lx2->get_text( ) }|.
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
        IF ls_r2-type CA 'EAX' AND ev_text IS INITIAL.
          ev_text = |{ ls_r2-message } [{ ls_r2-id } { ls_r2-number }]|.
        ENDIF.
      ENDLOOP.
    ENDLOOP.
    IF ev_text IS NOT INITIAL.
      discard( ).
      RETURN.
    ENDIF.

    " BAPI_TRANSACTION_COMMIT, not a bare COMMIT WORK: its RETURN is what
    " says whether the update ran.
    DATA ls_cret TYPE bapiret2.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING wait   = abap_true
      IMPORTING return = ls_cret.
    reset_bp( ).
    IF ls_cret-type CA 'EAX'.
      ev_text = |The update did not go through - nothing was saved: { ls_cret-message }|.
      RETURN.
    ENDIF.

    " "Saved" is not proof: with postprocessing active SAP saves the
    " partner and parks the customer's error (MDS_PPO2). The customer is
    " read again.
    DATA lv_now TYPE kna1-aufsd.
    SELECT SINGLE aufsd FROM kna1 WHERE kunnr = @iv_kunnr INTO @lv_now.
    IF lv_now <> iv_aufsd.
      ev_text = |SAP reported no error, but customer { iv_kunnr ALPHA = OUT } does not show order block | &&
                |{ iv_aufsd } - see the postprocessing desk (MDS_PPO2)|.
      RETURN.
    ENDIF.
    rv = abap_true.
  ENDMETHOD.

  METHOD discard.
    " BAPI_TRANSACTION_ROLLBACK refreshes the buffers the business partner
    " functions registered; a bare ROLLBACK WORK does not.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
    reset_bp( ).
  ENDMETHOD.

  METHOD reset_bp.
    TRY.
        CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
      CATCH cx_sy_dyn_call_illegal_func ##NO_HANDLER.
    ENDTRY.
    " The customer API keeps a buffer of its own that neither commit nor
    " rollback empties - the next customer met the one before (Cipla,
    " WY 111 / CVI_API 007, 27.11.2026).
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

  " EPS2: file names up to 200 characters. EPS_GET_DIRECTORY_LISTING cut
  " them at 40 - a file named IPROMO_Terminated_employee_<date>_<time>.csv
  " lost its ".csv" and was passed over in silence (QA, 06.12.2026: "the
  " program is not picking up the file from AL11"; CIMMRA, 30.11.2026).
  DATA : lta_files   TYPE TABLE OF eps2fili,
         lwa_files   TYPE eps2fili,
         lwa_line    TYPE string,
         " Strings: a path has no length limit here (see ARCHIVE_FILE).
         lv_file     TYPE string,
         lv_filename TYPE string,
         lv_arcpath  TYPE string,
         " The operating system's own words when a file cannot be opened.
         lv_omsg     TYPE string.

  DATA : lv_path      TYPE rcgiedial-iefile,
         lv_dir       TYPE eps2filnam,
         lv_seen      TYPE i.

  CONSTANTS: lc_extstr1 TYPE char3 VALUE 'csv',                   "'csv',
             lc_extstr2 TYPE char3 VALUE 'CSV'.


  REFRESH : lta_files,ta_msg.
  CLEAR   : lv_dir,lv_path,lv_seen,lwa_line,
            lv_file,lv_filename,lv_arcpath,
            lwa_files,wa_msg.


  IF sy-batch = abap_false.
    MESSAGE text-004 TYPE co_msgtyp.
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
          lv_seen = lv_seen + 1.

          "" REFRESH DATA FOR NEW LOOP PASS
          CLEAR: lwa_line, lv_file, lv_filename, lv_arcpath, ta_msg, ta_file.

          "" CHECK THE EXTENSION AND ALLOW VALID EXTENSION FILES
          " The text after the LAST dot: a name with a dot of its own
          " (IPROMO_Terminated_employee_02.12.2026.csv) was "no CSV".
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

            DO.
              READ DATASET lv_file INTO lwa_line.
              IF sy-subrc EQ 0.
                IF sy-index > 1.

                  PERFORM convert_al11_wa USING lwa_line CHANGING wa_file.
                  " An empty line - the last one of a file - is no employee.
                  IF wa_file-empcd IS NOT INITIAL.
                    APPEND wa_file TO ta_file.
                  ENDIF.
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
            MESSAGE |File { lv_file } could not be opened: { lv_omsg }| TYPE 'S'.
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

        IF lv_seen = 0.
          MESSAGE |No file named { co_file } in { lv_path } ({ lines( lta_files ) } other file(s) there)| TYPE 'S'.
        ENDIF.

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
FORM archive_file  USING    u_file    TYPE string
                            u_arcpath TYPE string.

  " Copied with OPEN DATASET, not with ARCHIVFILE_SERVER_TO_SERVER: that
  " function takes its paths as SAPB-SAPPFAD, 70 characters. A longer path
  " was cut (CRQ, 07.12.2026): the target of "..20261202 1.csv" was written
  " as Archive/IPROMO_Terminated_employee_202612 without its extension, and
  " the source path of IPROMO_Terminated_employee_071226161401.csv.csv (76
  " characters) named no file at all - return code 1, the file stayed.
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
    " in one CATCH is a syntax error (CRQ, 07.12.2026).
    CATCH cx_sy_file_access_error INTO DATA(lx_file).
      lv_omsg = lx_file->get_text( ).
  ENDTRY.
  IF lv_step IS NOT INITIAL AND lv_omsg IS NOT INITIAL.
    lv_step = |{ lv_step } ({ lv_omsg })|.
  ENDIF.

  " Deleted only when it reached the archive: a file that could not be
  " copied (no Archive folder, no authorization) stays where it is and is
  " read again by the next run - a customer blocked already is passed over.
  IF lv_step IS INITIAL.
    DELETE DATASET u_file.
  ELSE.
    " Said in the job log (CRQ, 07.12.2026: found only in the debugger).
    MESSAGE |File { u_file } was processed but not archived to { u_arcpath } - could not { lv_step }. | &&
            |Check that the folder exists and SAP may write to it. The file stays and is read again by | &&
            |the next run| TYPE 'S'.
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
        lv_str   TYPE string.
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


  " Nothing of the row before: an employee without a last working date
  " took the date of the employee above.
  CLEAR cwa_file.

  lv_data = uwa_line.

  " The file is written on Windows and read in text mode on Linux: the CR
  " of each line end stays at the end of the line.
  REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf(1) IN lv_data WITH ``.
  REPLACE ALL OCCURRENCES OF '"' IN lv_data WITH ``.

  " Employee code, last working date, status, last modified, division
  SPLIT lv_data AT ','           "CL_ABAP_CHAR_UTILITIES=>HORIZONTAL_TAB
  INTO lv_val1  lv_val2  lv_val3  lv_val4  lv_val5.
  CONDENSE: lv_val1, lv_val2, lv_val3.

  " The search term the customer carries is in upper case.
  TRANSLATE lv_val1 TO UPPER CASE.
  TRANSLATE lv_val3 TO UPPER CASE.
  cwa_file-empcd   = lv_val1.
  cwa_file-status  = lv_val3.
**  cwa_file-leav_dt = lv_val2.

  " The last working date decides whether the employee is blocked (see
  " CALL_BAPI): kept as the file has it, so the log can say what was there.
  cwa_file-lwd_txt = lv_val2.

  IF lv_val2 IS NOT INITIAL.
    " DD/MM/YYYY as SuccessFactors writes it. A file opened and saved in
    " Excel comes back as DD-MM-YYYY or DD.MM.YYYY, or year first
    " (YYYY-MM-DD): read as well - left unread, the employee had "no last
    " working date" and was not blocked.
    DATA(lv_dtx) = CONV string( lv_val2 ).
    REPLACE ALL OCCURRENCES OF '-' IN lv_dtx WITH '/'.
    REPLACE ALL OCCURRENCES OF '.' IN lv_dtx WITH '/'.
    CONDENSE lv_dtx NO-GAPS.
    SPLIT lv_dtx AT '/' INTO TABLE lta_date.

    IF lines( lta_date ) = 3.
      DATA: lv_p1 TYPE string,
            lv_p2 TYPE string,
            lv_p3 TYPE string.
      CLEAR: lv_p1, lv_p2, lv_p3, lv_dd, lv_mm, lv_yy.
      lv_p1 = lta_date[ 1 ]-value.
      lv_p2 = lta_date[ 2 ]-value.
      lv_p3 = lta_date[ 3 ]-value.
      IF lv_p1 CO '0123456789' AND lv_p2 CO '0123456789' AND lv_p3 CO '0123456789'
         AND strlen( lv_p2 ) <= 2.
        IF strlen( lv_p1 ) = 4 AND strlen( lv_p3 ) <= 2.          " year first
          lv_yy = lv_p1.
          lv_mm = lv_p2.
          lv_dd = lv_p3.
        ELSEIF strlen( lv_p1 ) <= 2 AND strlen( lv_p3 ) = 4.      " day first
          lv_dd = lv_p1.
          lv_mm = lv_p2.
          lv_yy = lv_p3.
        ENDIF.
      ENDIF.

      IF lv_dd BETWEEN 1 AND 31 AND lv_mm BETWEEN 1 AND 12 AND lv_yy > 1900.
        " A date the calendar has: 31/02 is none.
        DATA lv_chk TYPE sy-datum.
        lv_chk = |{ lv_yy }{ lv_mm }{ lv_dd }|.
        CALL FUNCTION 'DATE_CHECK_PLAUSIBILITY'
          EXPORTING
            date                      = lv_chk
          EXCEPTIONS
            plausibility_check_failed = 1
            OTHERS                    = 2.
        IF sy-subrc = 0.
          cwa_file-leav_dt = lv_chk.
        ENDIF.
      ENDIF.
    ENDIF.

  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  CALL_BAPI
*&---------------------------------------------------------------------*
*       BAPI Call to mark customer as Resigned
*----------------------------------------------------------------------*
FORM call_bapi .

  " The customers of the employees: account group ZDOF, employee code in
  " search term 1 (as ZSD_MMS_SUCC_FACT_UPLD creates them).
  TYPES: BEGIN OF lty_cust,
           sort1 TYPE adrc-sort1,
           kunnr TYPE kna1-kunnr,
           aufsd TYPE kna1-aufsd,
         END OF lty_cust.

  DATA : lta_cust TYPE STANDARD TABLE OF lty_cust,
         lwa_cust TYPE lty_cust,
         lta_emp  TYPE TABLE OF ty_file,
         lta_old  TYPE TABLE OF zsd_license_chk,
         lta_new  TYPE TABLE OF zsd_license_chk,
         lwa_lic  TYPE zsd_license_chk.

  DATA : lwa_kna2 TYPE kna1,
         lv_flag  TYPE c,
         lv_why   TYPE string.

  CONSTANTS : co_aufsd  TYPE aufsd_x VALUE '08',
              co_ktokd  TYPE ktokd   VALUE 'ZDOF'.

  REFRESH : ta_license_chk,lta_cust,lta_emp,lta_old,lta_new.
  CLEAR : lwa_kna2,lv_flag,lv_why.

  " Who is blocked (Cipla, mail "MMS employee code creation Stopped",
  " 07.12.2026): every employee in the file that has a last working date,
  " whatever the status column says - "Separated" and "Active" alike
  " (point 3) - and nobody without one, although he is in the file (point
  " 4). One line per employee - the same employee twice is the same
  " customer; the last working date kept is the latest.
  lta_emp[] = ta_file[].
  DATA(lv_rows) = lines( lta_emp ).
  DELETE lta_emp WHERE empcd IS INITIAL.
  SORT lta_emp BY empcd ASCENDING leav_dt DESCENDING.
  DELETE ADJACENT DUPLICATES FROM lta_emp COMPARING empcd.
  " Without a last working date: not blocked - and said in the log, so
  " the employee is not looked for in vain.
  DATA lv_nolwd TYPE i.
  CLEAR lv_nolwd.
  CLEAR wa_file.
  LOOP AT lta_emp INTO wa_file WHERE leav_dt IS INITIAL.
    CLEAR wa_msg.
    wa_msg-cust_no = wa_file-empcd.
    wa_msg-message = COND string(
      WHEN wa_file-lwd_txt IS INITIAL THEN `No last working date in the file - not blocked`
      ELSE |Last working date "{ wa_file-lwd_txt }" is not a date (DD/MM/YYYY) - not blocked| ).
    APPEND wa_msg TO ta_msg.
    CLEAR wa_msg.
    lv_nolwd = lv_nolwd + 1.
  ENDLOOP.
  CLEAR wa_file.
  DELETE lta_emp WHERE leav_dt IS INITIAL.
  " Said in the job log: before, a run that blocked nobody left no word.
  MESSAGE |{ lv_rows } employee row(s) read, { lv_nolwd } without a last working date - not blocked, | &&
          |{ lines( lta_emp ) } employee(s) to block| TYPE 'S'.

  IF lta_emp[] IS NOT INITIAL.

    " From the customer to its address, not from every address with the
    " search term to "its" customer: an employee vendor or a contact
    " person under the same employee code is not in the way, and a
    " customer of another account group is not touched.
    SELECT a~sort1, k~kunnr, k~aufsd
      FROM kna1 AS k INNER JOIN adrc AS a ON a~addrnumber = k~adrnr
      FOR ALL ENTRIES IN @lta_emp
      WHERE a~sort1 = @lta_emp-empcd
        AND k~ktokd = @co_ktokd
      INTO TABLE @lta_cust.
    " The employee code is - in S/4HANA above all - the business partner's
    " search term (BUT000-BU_SORT1). The partner's address interface has no
    " search term, so an employee customer created in S/4HANA (by
    " ZSD_MMS_SUCC_FACT_UPLD through the business partner) need not carry
    " the code on its address, and found only there it was never blocked.
    " Both ways are asked, as in ZSD_MMS_SUCC_FACT_UPLD (QA, 06.12.2026).
    SELECT b~bu_sort1 AS sort1, k~kunnr, k~aufsd
      FROM but000 AS b
      INNER JOIN cvi_cust_link AS l ON l~partner_guid = b~partner_guid
      INNER JOIN kna1 AS k ON k~kunnr = l~customer
      FOR ALL ENTRIES IN @lta_emp
      WHERE b~bu_sort1 = @lta_emp-empcd
        AND k~ktokd = @co_ktokd
      APPENDING CORRESPONDING FIELDS OF TABLE @lta_cust.
    SORT lta_cust BY sort1 kunnr.
    DELETE ADJACENT DUPLICATES FROM lta_cust COMPARING sort1 kunnr.

    " Every employee of the file has its line in the log: one without a
    " customer, or blocked already, had none - "blocking is not happening"
    " with nothing to see why (CRQ, 07.12.2026).
    DATA: lv_nblk  TYPE i,
          lv_nfail TYPE i,
          lv_nold  TYPE i,
          lv_nnone TYPE i.
    CLEAR: lv_nblk, lv_nfail, lv_nold, lv_nnone.

    CLEAR wa_file.
    LOOP AT lta_emp INTO wa_file.

      DATA(lv_found) = abap_false.
      LOOP AT lta_cust INTO lwa_cust WHERE sort1 = wa_file-empcd.
        lv_found = abap_true.

        " Blocked already (an earlier run): nothing to do - but said.
        IF lwa_cust-aufsd = co_aufsd.
          CLEAR wa_msg.
          wa_msg-cust_no  = wa_file-empcd.
          wa_msg-leave_dt = wa_file-leav_dt.
          wa_msg-message  = |Customer { lwa_cust-kunnr ALPHA = OUT } is blocked already (order block { co_aufsd })|.
          APPEND wa_msg TO ta_msg.
          CLEAR wa_msg.
          lv_nold = lv_nold + 1.
          CONTINUE.
        ENDIF.

        CLEAR : lwa_kna2,lv_flag,lv_why.
        lwa_kna2-kunnr = lwa_cust-kunnr.

        IF lcl_bp=>block( EXPORTING iv_kunnr = lwa_cust-kunnr
                                    iv_aufsd = co_aufsd
                          IMPORTING ev_text  = lv_why ) = abap_true.

          lv_flag = abap_true.

          "Update Table ZSD_LICENSE_CHK
          CLEAR wa_license_chk.
          wa_license_chk-kunnr    = lwa_cust-kunnr.
          wa_license_chk-leave_dt = wa_file-leav_dt.
          wa_license_chk-sys_dt   = sy-datum.
          APPEND wa_license_chk TO ta_license_chk.
          CLEAR  wa_license_chk.

        ENDIF.

        IF lv_flag = abap_true.
          lv_nblk = lv_nblk + 1.
        ELSE.
          lv_nfail = lv_nfail + 1.
        ENDIF.
        PERFORM message_log USING wa_file lwa_kna2 lv_flag lv_why.

      ENDLOOP.

      IF lv_found = abap_false.
        CLEAR wa_msg.
        wa_msg-cust_no  = wa_file-empcd.
        wa_msg-leave_dt = wa_file-leav_dt.
        wa_msg-message  = |No customer of account group { co_ktokd } has employee code { wa_file-empcd } as search | &&
                          |term - nothing to block|.
        APPEND wa_msg TO ta_msg.
        CLEAR wa_msg.
        lv_nnone = lv_nnone + 1.
      ENDIF.
    ENDLOOP.
    MESSAGE |{ lv_nblk } customer(s) blocked, { lv_nold } blocked already, { lv_nfail } refused by SAP, | &&
            |{ lv_nnone } employee(s) without a customer of group { co_ktokd }| TYPE 'S'.
  ENDIF.

  "Update Field BG Issue Date,BG Expiry Date in ZSD_LICENSE_CHK
  "Above Dates are Employee Leave Date and System Date respectively
  IF ta_license_chk[] IS NOT INITIAL."ta_license_chk

    SORT ta_license_chk BY kunnr.
    DELETE ADJACENT DUPLICATES FROM ta_license_chk COMPARING kunnr.

    SELECT * FROM zsd_license_chk
             INTO TABLE lta_old
             FOR ALL ENTRIES IN ta_license_chk
             WHERE kunnr = ta_license_chk-kunnr.
    SORT lta_old BY kunnr.

    " A row that is there keeps every other column (79 of them: drug
    " licences, bank guarantee, appointment date ...); only the two dates
    " change. The rows to write are collected in a table of their own -
    " appended to the table read by binary search, a row was not found
    " again and was written with the customer and the two dates alone.
    CLEAR wa_license_chk.
    LOOP AT ta_license_chk INTO wa_license_chk.

      CLEAR lwa_lic.
      READ TABLE lta_old INTO lwa_lic WITH KEY kunnr = wa_license_chk-kunnr
                                               BINARY SEARCH.
      lwa_lic-kunnr     = wa_license_chk-kunnr.
      lwa_lic-bg_iss_dt = wa_license_chk-leave_dt.
      lwa_lic-bg_exp_dt = wa_license_chk-sys_dt.
      APPEND lwa_lic TO lta_new.
      CLEAR : lwa_lic,wa_license_chk.
    ENDLOOP.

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

      MODIFY zsd_license_chk FROM TABLE lta_new.
      " Committed here: the rollback for a customer SAP refuses in the
      " next file would undo it.
      COMMIT WORK.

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
      COMMIT WORK.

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
      COMMIT WORK.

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
                        u_lv_flag
                        u_why      TYPE string.

  IF u_lv_flag = abap_true.

    wa_msg-cust_no  = u_lwa_file-empcd.
    wa_msg-leave_dt = u_lwa_file-leav_dt.
    wa_msg-message  = text-m01.

  ELSE.

    wa_msg-cust_no  = u_lwa_file-empcd.
    wa_msg-leave_dt = u_lwa_file-leav_dt.
    wa_msg-message  = text-m02.
    " Why SAP did not take the block - without it the log only said "failed".
    IF u_why IS NOT INITIAL.
      CONCATENATE wa_msg-message '-' u_why INTO wa_msg-message SEPARATED BY space.
    ENDIF.

  ENDIF.

  APPEND wa_msg TO ta_msg.
  CLEAR wa_msg.

ENDFORM.