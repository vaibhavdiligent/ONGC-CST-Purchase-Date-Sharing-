*----------------------------------------------------------------------*
* LCL_APP - the selection screen
*----------------------------------------------------------------------*
CLASS lcl_app DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS init.
    CLASS-METHODS output.
    CLASS-METHODS pai.
    CLASS-METHODS run.
ENDCLASS.


CLASS lcl_app IMPLEMENTATION.

  METHOD init.
    " Texts of the screen as text symbols, so they can be translated (CCBJI,
    " logon in Japanese, 09.12.2026); the literal is what is shown where the
    " symbol is not maintained.
    bt_fld = 'Choose fields'(008).
    " The version, so that a screenshot of this screen says which version of
    " the program the system runs.
    DATA(lv_ver) = CONV string( 'Program version &1'(035) ).
    REPLACE '&1' IN lv_ver WITH gc_version.
    cm_ver = lv_ver.
  ENDMETHOD.

  METHOD output.
    " 56 characters at most (see the COMMENT on the screen).
    DATA(lv_cm) = COND string( WHEN p_crt = abap_false
                               THEN '&1 field(s) chosen - the keys are added automatically'(009)
                               WHEN s_fld[] IS INITIAL
                               THEN 'None chosen - the file gets what a new record needs'(010)
                               ELSE '&1 chosen - keys and required fields are added'(011) ).
    REPLACE '&1' IN lv_cm WITH |{ lines( s_fld ) }|.
    cm_fld = lv_cm.
    LOOP AT SCREEN.
      " Account group and grouping: creation only.
      IF screen-name = 'P_KTOGR' OR screen-name = 'P_BPGRP'.
        screen-input = COND #( WHEN p_crt = abap_true THEN '1' ELSE '0' ).
        " Both are needed for a creation. Shown as required fields; checked
        " on execution (PAI), so a radio button click is not stopped.
        screen-required = COND #( WHEN p_crt = abap_true THEN '2' ELSE '0' ).
        MODIFY SCREEN.
      ENDIF.
      " Which fields and which records: download only. An upload takes its
      " fields from the file's first row.
      IF screen-name = 'BT_FLD' OR screen-name = 'P_MAX'
         OR screen-name CP 'S_NUM*' OR screen-name CP '%_S_NUM_*'
         OR screen-name CP 'S_BP*' OR screen-name CP '%_S_BP_*'
         OR screen-name CP 'S_BUKRS*' OR screen-name CP '%_S_BUKRS_*'
         OR screen-name CP 'S_ORG*' OR screen-name CP '%_S_ORG_*'.
        screen-input = COND #( WHEN p_down = abap_true THEN '1' ELSE '0' ).
        MODIFY SCREEN.
      ENDIF.
      " Test run and fixed values: upload only.
      IF screen-name = 'P_TEST'
         OR screen-name CP 'S_CONST*' OR screen-name CP '%_S_CONST_*'.
        screen-input = COND #( WHEN p_up = abap_true THEN '1' ELSE '0' ).
        MODIFY SCREEN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD pai.
    CASE sscrfields-ucomm.
      WHEN 'FLD'.
        lcl_sel=>choose( ).
        RETURN.
      WHEN 'ONLI' OR 'PRIN' OR 'SJOB'.
        " checked below
      WHEN OTHERS.
        " A radio button or Enter: nothing to complain about yet.
        RETURN.
    ENDCASE.

    IF p_crt = abap_true.
      IF p_ktogr IS INITIAL.
        MESSAGE 'Creation needs an account group'(016) TYPE 'E'.
      ENDIF.
      IF lcl_cfg=>ok_ktogr( p_ktogr ) = abap_false.
        " In a variable first: MESSAGE takes its text from a data object,
        " and the text has a Japanese form (LCL_T).
        DATA(lv_nokto) = |Account group { p_ktogr } does not exist|.
        MESSAGE lv_nokto TYPE 'E'.
      ENDIF.
      " The BP grouping is mandatory for a creation (CCBJI, 09.12.2026): it
      " decides the number range of the new partner, and is no longer left
      " to what CVI customising assigns to the account group.
      IF p_bpgrp IS INITIAL.
        MESSAGE 'Creation needs a BP grouping'(031) TYPE 'E'.
      ENDIF.
      IF lcl_cfg=>ok_bpgrp( p_bpgrp ) = abap_false.
        DATA(lv_nogrp) = |BP grouping { p_bpgrp } does not exist|.
        MESSAGE lv_nogrp TYPE 'E'.
      ENDIF.
    ENDIF.
    " A change needs to know what to change. A creation does not: without
    " a choice the file holds what a new record needs (LCL_SEL=>MINIMUM).
    IF p_down = abap_true AND p_chg = abap_true AND s_fld[] IS INITIAL.
      MESSAGE 'Choose the fields for the file first'(017) TYPE 'E'.
    ENDIF.
    IF p_down = abap_true.
      " 0 reads without a limit and then writes nothing; a negative number
      " ends the read in a short dump.
      IF p_max < 1.
        MESSAGE 'Records at most must be 1 or more'(032) TYPE 'E'.
      ENDIF.
      " Company code and organization limit which entries of a record are
      " written; they do not choose the records. Given alone, the file came
      " back with its headings only and nothing said.
      IF ( s_bukrs[] IS NOT INITIAL OR s_org[] IS NOT INITIAL )
         AND s_num[] IS INITIAL AND s_bp[] IS INITIAL.
        MESSAGE 'Give the numbers or business partners too - company code and organization only limit their entries'(033)
                TYPE 'E'.
      ENDIF.
    ENDIF.
    IF p_file IS INITIAL.
      MESSAGE 'Give a file name - F4 opens the file dialog'(018) TYPE 'E'.
    ENDIF.
    DATA(lv_name) = to_upper( CONV string( p_file ) ).
    IF p_xlsx = abap_true AND lv_name NP '*.XLSX'.
      MESSAGE 'Excel chosen - the file name must end in .xlsx'(019) TYPE 'E'.
    ELSEIF p_txt = abap_true AND lv_name NP '*.TXT'.
      MESSAGE 'Text chosen - the file name must end in .txt'(020) TYPE 'E'.
    ENDIF.
  ENDMETHOD.

  METHOD run.
    IF p_down = abap_true.
      lcl_dl=>run( ).
    ELSE.
      lcl_ul=>run( ).
    ENDIF.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Events
*----------------------------------------------------------------------*
INITIALIZATION.
  lcl_app=>init( ).

AT SELECTION-SCREEN OUTPUT.
  lcl_app=>output( ).

AT SELECTION-SCREEN ON VALUE-REQUEST FOR p_file.
  lcl_file=>f4( ).

AT SELECTION-SCREEN.
  lcl_app=>pai( ).

START-OF-SELECTION.
  lcl_app=>run( ).
