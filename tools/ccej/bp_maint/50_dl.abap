*----------------------------------------------------------------------*
* LCL_SEL - which fields go into the file
*   The user ticks fields in a list; the keys and the fields the system
*   needs are added. The choice lives in S_FLD, so a screen variant keeps
*   it.
*----------------------------------------------------------------------*
CLASS lcl_sel DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS choose.
    CLASS-METHODS chosen RETURNING VALUE(rt) TYPE string_table.
    " What a creation file holds when the user chose nothing: next to the
    " general data every new record needs (see COMPLETE), one company code
    " with its reconciliation account and one sales area / purchasing
    " organisation with its currency. A part left empty in a row is not
    " created.
    CLASS-METHODS minimum RETURNING VALUE(rt) TYPE string_table.
    " The fields the file is built from: the user's choice - for a creation
    " without one, the minimum.
    CLASS-METHODS names RETURNING VALUE(rt) TYPE string_table.
    " The complete list of columns, in file order: the number, the keys,
    " ACTION where a repeating part is chosen, then the data fields.
    " EV_ERR when the choice cannot go into one file.
    " IV_FREE: fields of several repeating parts and of any parts may stand
    " in one row - a file in LSMW layout that is uploaded, and the empty
    " template for new records (one bank account, one partner function,
    " one contact person ... per row).
    CLASS-METHODS complete
      IMPORTING it_names  TYPE string_table
                iv_create TYPE abap_bool
                iv_free   TYPE abap_bool DEFAULT abap_false
      EXPORTING et_fld     TYPE tt_fld
                ev_action  TYPE abap_bool
                ev_err     TYPE string
                " names the catalogue does not have - they are not in ET_FLD
                et_unknown TYPE string_table.
    " The one repeating part among these fields, if there is one.
    CLASS-METHODS rep_of
      IMPORTING it_fld    TYPE tt_fld
      RETURNING VALUE(rv) TYPE ty_grp.
    " Parts that may stand in a file next to a repeating part.
    CLASS-METHODS allowed_with
      IMPORTING iv_rep    TYPE ty_grp
      RETURNING VALUE(rt) TYPE string_table.
ENDCLASS.


CLASS lcl_sel IMPLEMENTATION.

  METHOD chosen.
    LOOP AT s_fld INTO DATA(ls_s) WHERE sign = 'I' AND option = 'EQ'.
      " A field taken out of the program since the choice was saved (a
      " variant with ADRC-EXTENSION1) is not part of the choice any more.
      IF lcl_cat=>retired( condense( CONV string( ls_s-low ) ) ) = abap_true.
        CONTINUE.
      ENDIF.
      APPEND condense( CONV string( ls_s-low ) ) TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD minimum.
    rt = VALUE #( ( COND string( WHEN gc_side = 'C' THEN `KNB1-AKONT` ELSE `LFB1-AKONT` ) )
                  ( COND string( WHEN gc_side = 'C' THEN `KNVV-WAERS` ELSE `LFM1-WAERS` ) ) ).
  ENDMETHOD.

  METHOD names.
    rt = chosen( ).
    IF rt IS INITIAL AND p_crt = abap_true.
      rt = minimum( ).
    ENDIF.
  ENDMETHOD.

  METHOD choose.
    TYPES: BEGIN OF ty_pick,
             sel  TYPE c LENGTH 1,
             part TYPE c LENGTH 30,
             name TYPE c LENGTH 60,
             text TYPE c LENGTH 120,
           END OF ty_pick.
    DATA lt_pick TYPE STANDARD TABLE OF ty_pick WITH EMPTY KEY.
    DATA(lt_now) = chosen( ).
    DATA(lt_all) = lcl_cat=>all( ).
    " A role of the business partner has no field but its key: the role
    " itself is what is chosen.
    " The keys of a part are listed too (CCBJI, 08.12.2026: "LFBK-BANKS,
    " -BANKL, -BANKN are not available - they are in the LSMW template").
    " They were left out because a file gets them by itself with any field
    " of the part - but a bank account that is only country, bank key and
    " account number could not be chosen at all, and a key that is not in
    " the list reads as a field the program does not have. Only the number
    " of the customer / supplier stays out: every file has it.
    DATA(lv_num) = lcl_cat=>num_name( ).
    LOOP AT lt_all INTO DATA(ls_f) WHERE name <> lv_num.
      " The name the LSMW template or XK01 / XD01 has for the field, where
      " it differs (LFA1-NAME1 is ADRC-NAME1 here, LFBK-DTAWS is LFA1-DTAWS).
      DATA(lv_also) = lcl_cat=>also( ls_f-name ).
      DATA(lv_text) = COND string( WHEN ls_f-key = abap_true AND ls_f-grp <> 'BPRL'
                                   THEN |(key) { ls_f-text }|
                                   ELSE ls_f-text ).
      IF lv_also IS NOT INITIAL.
        lv_text = |{ lv_text } - also { lv_also }|.
      ENDIF.
      APPEND VALUE #( sel  = COND #( WHEN line_exists( lt_now[ table_line = ls_f-name ] ) THEN 'X' )
                      part = lcl_cat=>grp( ls_f-grp )-text
                      name = ls_f-name
                      text = lv_text ) TO lt_pick.
    ENDLOOP.

    DATA lt_fcat TYPE slis_t_fieldcat_alv.
    lt_fcat = VALUE #( ( fieldname = 'PART' tabname = '1' seltext_l = 'Part'(013)        outputlen = 26 )
                       ( fieldname = 'NAME' tabname = '1' seltext_l = 'Field'(014)       outputlen = 34 )
                       ( fieldname = 'TEXT' tabname = '1' seltext_l = 'Description'(015) outputlen = 80 ) ).
    DATA lv_exit TYPE c LENGTH 1.
    CALL FUNCTION 'REUSE_ALV_POPUP_TO_SELECT'
      EXPORTING  i_title              = 'Choose the fields for the file'(012)
                 i_selection          = 'X'
                 i_zebra              = 'X'
                 i_checkbox_fieldname = 'SEL'
                 i_tabname            = '1'
                 it_fieldcat          = lt_fcat
                 i_screen_start_column = 5
                 i_screen_start_line   = 3
                 i_screen_end_column   = 125
                 i_screen_end_line     = 25
      IMPORTING  e_exit               = lv_exit
      TABLES     t_outtab             = lt_pick
      EXCEPTIONS OTHERS               = 1.
    IF sy-subrc <> 0 OR lv_exit = 'X'.
      RETURN.
    ENDIF.
    CLEAR s_fld[].
    LOOP AT lt_pick INTO DATA(ls_p) WHERE sel = 'X'.
      APPEND VALUE #( sign = 'I' option = 'EQ' low = ls_p-name ) TO s_fld.
    ENDLOOP.
  ENDMETHOD.

  METHOD rep_of.
    LOOP AT it_fld INTO DATA(ls_f).
      IF lcl_cat=>grp( ls_f-grp )-rep = abap_true.
        rv = ls_f-grp.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD allowed_with.
    rt = VALUE #( ( `CENT` ) ( `ADDR` ) ( `COMM` ) ( `TXTC` ) ( `BPGN` ) ( CONV string( iv_rep ) ) ).
    DATA(lv_p) = lcl_cat=>grp( iv_rep )-parent.
    IF lv_p IS NOT INITIAL.
      APPEND CONV string( lv_p ) TO rt.
      " the parent's texts
      LOOP AT lcl_cat=>groups( ) INTO DATA(ls_g) WHERE parent = lv_p AND rep = abap_false.
        APPEND CONV string( ls_g-grp ) TO rt.
      ENDLOOP.
    ENDIF.
  ENDMETHOD.

  METHOD complete.
    CLEAR: et_fld, ev_action, ev_err, et_unknown.
    DATA(lt_all) = lcl_cat=>all( ).
    DATA lt_pick TYPE tt_fld.
    DATA lv_rerr TYPE string.
    LOOP AT it_names INTO DATA(lv_n).
      READ TABLE lt_all INTO DATA(ls_f) WITH KEY name = lv_n.
      IF sy-subrc <> 0.
        " A name a saved variant kept from an earlier version (KNA1-ORT02,
        " which is ADRC-CITY2 now): the field it stands for today.
        CLEAR lv_rerr.
        lcl_cat=>resolve( EXPORTING iv_head = lv_n IMPORTING es_fld = ls_f ev_err = lv_rerr ).
        IF lv_rerr IS NOT INITIAL OR ls_f-name IS INITIAL.
          " Left out - and said: the caller decides what that means.
          APPEND lv_n TO et_unknown.
          CONTINUE.
        ENDIF.
      ENDIF.
      IF NOT line_exists( lt_pick[ name = ls_f-name ] ).
        APPEND ls_f TO lt_pick.
      ENDIF.
    ENDLOOP.

    " ---- at most one repeating part, and only what belongs next to it
    DATA lt_rep TYPE SORTED TABLE OF ty_grp WITH UNIQUE KEY table_line.
    LOOP AT lt_pick INTO ls_f.
      IF lcl_cat=>grp( ls_f-grp )-rep = abap_true.
        INSERT ls_f-grp INTO TABLE lt_rep.
      ENDIF.
    ENDLOOP.
    IF lines( lt_rep ) > 1 AND iv_free = abap_false.
      DATA lv_r TYPE string.
      LOOP AT lt_rep INTO DATA(lv_g).
        lv_r = COND #( WHEN lv_r IS INITIAL THEN lcl_cat=>grp( lv_g )-text
                       ELSE |{ lv_r }, { lcl_cat=>grp( lv_g )-text }| ).
      ENDLOOP.
      ev_err = |Fields of one repeating part per file only - this choice has { lv_r }|.
      RETURN.
    ENDIF.
    DATA(lv_rep) = VALUE ty_grp( lt_rep[ 1 ] OPTIONAL ).
    IF lv_rep IS NOT INITIAL.
      IF iv_free = abap_false.
        DATA(lt_ok) = allowed_with( lv_rep ).
        LOOP AT lt_pick INTO ls_f.
          IF NOT line_exists( lt_ok[ table_line = CONV string( ls_f-grp ) ] ).
            ev_err = |{ lcl_cat=>grp( lv_rep )-text } can only be combined with general data | &&
                     |and { lcl_cat=>grp( lcl_cat=>root_of( lv_rep ) )-text } - remove { ls_f-name }|.
            RETURN.
          ENDIF.
        ENDLOOP.
      ENDIF.
      " ACTION says what happens to the entry of the one repeating part. With
      " several in a row it could not say which it is for, and the upload
      " refuses it: an entry is then added when it is new.
      ev_action = xsdbool( lines( lt_rep ) = 1 ).
    ENDIF.

    " ---- the columns the system needs
    DATA lt_need TYPE string_table.
    APPEND lcl_cat=>num_name( ) TO lt_need.
    DATA lt_grp TYPE SORTED TABLE OF ty_grp WITH UNIQUE KEY table_line.
    LOOP AT lt_pick INTO ls_f.
      INSERT ls_f-grp INTO TABLE lt_grp.
    ENDLOOP.
    LOOP AT lt_grp INTO lv_g.
      APPEND LINES OF lcl_cat=>key_names( lv_g ) TO lt_need.
      " A text of a company code or a sales area needs that key too.
      DATA(lv_par) = lcl_cat=>grp( lv_g )-parent.
      IF lv_par IS NOT INITIAL.
        APPEND LINES OF lcl_cat=>key_names( lv_par ) TO lt_need.
      ENDIF.
    ENDLOOP.
    IF iv_create = abap_true.
      APPEND LINES OF VALUE string_table( ( `ADRC-NAME1` ) ( `ADRC-SORT1` )
                                          ( `ADRC-COUNTRY` ) ( `ADRC-LANGU` ) ) TO lt_need.
      DATA(lv_b) = COND string( WHEN gc_side = 'C' THEN `KNB1` ELSE `LFB1` ).
      IF line_exists( lt_grp[ table_line = 'COMP' ] ) OR line_exists( lt_grp[ table_line = 'DUNN' ] )
         OR line_exists( lt_grp[ table_line = 'WTAX' ] ) OR line_exists( lt_grp[ table_line = 'TXTB' ] ).
        APPEND |{ lv_b }-AKONT| TO lt_need.
      ENDIF.
      IF line_exists( lt_grp[ table_line = 'SALE' ] ) OR line_exists( lt_grp[ table_line = 'PURC' ] )
         OR line_exists( lt_grp[ table_line = 'PART' ] ) OR line_exists( lt_grp[ table_line = 'TXTS' ] ).
        APPEND COND string( WHEN gc_side = 'C' THEN `KNVV-WAERS` ELSE `LFM1-WAERS` ) TO lt_need.
      ENDIF.
    ENDIF.

    " ---- the number, then keys in part order, then the data fields
    DATA lt_names TYPE string_table.
    LOOP AT lt_need INTO lv_n.
      IF NOT line_exists( lt_names[ table_line = lv_n ] ) AND line_exists( lt_all[ name = lv_n ] )
         AND lt_all[ name = lv_n ]-key = abap_true.
        APPEND lv_n TO lt_names.
      ENDIF.
    ENDLOOP.
    LOOP AT lt_need INTO lv_n.
      IF NOT line_exists( lt_names[ table_line = lv_n ] ) AND line_exists( lt_all[ name = lv_n ] ).
        APPEND lv_n TO lt_names.
      ENDIF.
    ENDLOOP.
    LOOP AT lt_all INTO ls_f.
      IF line_exists( lt_pick[ name = ls_f-name ] ) AND NOT line_exists( lt_names[ table_line = ls_f-name ] ).
        APPEND ls_f-name TO lt_names.
      ENDIF.
    ENDLOOP.
    LOOP AT lt_names INTO lv_n.
      CLEAR ls_f.
      READ TABLE lt_all INTO ls_f WITH KEY name = lv_n.
      IF sy-subrc <> 0.
        " never a column with the field before it
        CONTINUE.
      ENDIF.
      IF line_exists( lt_need[ table_line = lv_n ] ).
        ls_f-must = abap_true.
      ENDIF.
      APPEND ls_f TO et_fld.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.


*----------------------------------------------------------------------*
* LCL_DL - the download
*----------------------------------------------------------------------*
CLASS lcl_dl DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS run.
  PRIVATE SECTION.
    "! EV_NOLINK: business partners of the selection that have no customer /
    "! supplier - they are not in the file, and the run says how many.
    CLASS-METHODS numbers
      EXPORTING ev_nolink TYPE i
      RETURNING VALUE(rt) TYPE string_table.
    " The first N parts of a key: "0801|Z1|Z0|ZR|000", 3 -> "0801|Z1|Z0".
    CLASS-METHODS prefix
      IMPORTING iv_key    TYPE string
                iv_n      TYPE i
      RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS in_scope
      IMPORTING iv_grp    TYPE ty_grp
                iv_key    TYPE string
      RETURNING VALUE(rv) TYPE abap_bool.
    "! A sample for new records with several repeating parts shows one
    "! entry of each: the first entry of part IV_GRP the record has under
    "! the company code (IV_CKEY) / the sales area or purchasing
    "! organisation (IV_SKEY) of the row. GC_NOENTRY when it has none.
    CLASS-METHODS first_entry
      IMPORTING io_db     TYPE REF TO lcl_db
                iv_grp    TYPE ty_grp
                iv_num    TYPE string
                iv_ckey   TYPE string
                iv_skey   TYPE string
      RETURNING VALUE(rv) TYPE string.
ENDCLASS.


CLASS lcl_dl IMPLEMENTATION.

  METHOD numbers.
    CLEAR ev_nolink.
    DATA lt_k TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    IF s_num[] IS NOT INITIAL.
      IF gc_side = 'C'.
        " Typed tables: one column read into an inline table gives a
        " structured line, which a string template cannot take.
        DATA lt_c TYPE STANDARD TABLE OF kunnr WITH EMPTY KEY.
        SELECT kunnr FROM kna1 WHERE kunnr IN @s_num ORDER BY kunnr
          INTO TABLE @lt_c UP TO @p_max ROWS.
        LOOP AT lt_c INTO DATA(lv_cust).
          INSERT |{ lv_cust }| INTO TABLE lt_k.
        ENDLOOP.
      ELSE.
        DATA lt_v TYPE STANDARD TABLE OF lifnr WITH EMPTY KEY.
        SELECT lifnr FROM lfa1 WHERE lifnr IN @s_num ORDER BY lifnr
          INTO TABLE @lt_v UP TO @p_max ROWS.
        LOOP AT lt_v INTO DATA(lv_vend).
          INSERT |{ lv_vend }| INTO TABLE lt_k.
        ENDLOOP.
      ENDIF.
    ENDIF.
    IF s_bp[] IS NOT INITIAL.
      DATA lt_bp TYPE STANDARD TABLE OF bu_partner WITH EMPTY KEY.
      SELECT partner FROM but000 WHERE partner IN @s_bp
        INTO TABLE @lt_bp UP TO @p_max ROWS.
      DATA(lt_n) = lcl_cfg=>nums_of_bp( lt_bp ).
      LOOP AT lt_n INTO DATA(lv_n).
        INSERT lv_n INTO TABLE lt_k.
      ENDLOOP.
      IF lines( lt_bp ) > lines( lt_n ).
        ev_nolink = lines( lt_bp ) - lines( lt_n ).
      ENDIF.
    ENDIF.
    LOOP AT lt_k INTO DATA(lv_k).
      IF lines( rt ) >= p_max.
        EXIT.
      ENDIF.
      APPEND lv_k TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD prefix.
    SPLIT iv_key AT `|` INTO TABLE DATA(lt_p).
    LOOP AT lt_p INTO DATA(lv_p) TO iv_n.
      rv = COND #( WHEN sy-tabix = 1 THEN lv_p ELSE |{ rv }\|{ lv_p }| ).
    ENDLOOP.
  ENDMETHOD.

  METHOD first_entry.
    rv = gc_noentry.
    IF io_db IS NOT BOUND.
      RETURN.
    ENDIF.
    " A part that hangs on a company code or an organisation (withholding
    " tax, dunning data, partner functions): only its entries there.
    DATA(lv_parent) = lcl_cat=>grp( iv_grp )-parent.
    DATA lv_pkey TYPE string.
    DATA lv_pn   TYPE i.
    CLEAR: lv_pkey, lv_pn.
    IF lv_parent IS NOT INITIAL.
      lv_pn   = lines( lcl_cat=>key_names( lv_parent ) ).
      lv_pkey = COND #( WHEN lcl_cat=>root_of( lv_parent ) = 'COMP' THEN iv_ckey ELSE iv_skey ).
      IF lv_pkey IS INITIAL.
        RETURN.                                  " the row has no company code / organisation
      ENDIF.
    ENDIF.
    LOOP AT io_db->records( iv_grp = iv_grp iv_num = iv_num ) INTO DATA(ls_e).
      IF in_scope( iv_grp = iv_grp iv_key = ls_e-key ) = abap_false.
        CONTINUE.
      ENDIF.
      IF lv_pn > 0 AND prefix( iv_key = ls_e-key iv_n = lv_pn ) <> lv_pkey.
        CONTINUE.
      ENDIF.
      rv = ls_e-key.
      RETURN.
    ENDLOOP.
  ENDMETHOD.

  METHOD in_scope.
    " The company code and sales area / purchasing organisation ranges on
    " the screen limit which entries are written.
    DATA(lv_root) = lcl_cat=>root_of( iv_grp ).
    SPLIT iv_key AT `|` INTO TABLE DATA(lt_p).
    " The first key part, moved into a field of the range's own type. Not
    " VALUE bukrs( lt_p[ 1 ] OPTIONAL ): the lines of LT_P are strings, and
    " a VALUE with a table expression takes only a compatible type.
    DATA: lv_first TYPE string,
          lv_bukrs TYPE bukrs,
          lv_org   TYPE @@ORGTYPE@@.
    READ TABLE lt_p INTO lv_first INDEX 1.
    rv = abap_true.
    CASE lv_root.
      WHEN 'COMP'.
        IF s_bukrs[] IS NOT INITIAL.
          lv_bukrs = lv_first.
          rv = xsdbool( lv_bukrs IN s_bukrs ).
        ENDIF.
      WHEN 'SALE' OR 'PURC'.
        IF s_org[] IS NOT INITIAL.
          lv_org = lv_first.
          rv = xsdbool( lv_org IN s_org ).
        ENDIF.
    ENDCASE.
  ENDMETHOD.

  METHOD run.
    DATA lt_fld TYPE tt_fld.
    DATA lv_act TYPE abap_bool.
    DATA lv_err TYPE string.
    DATA lt_unk TYPE string_table.
    " A template for new records - Create, and no numbers to copy from - may
    " hold every field: general data, company code, sales / purchasing data
    " and one entry of each repeating part (bank account, partner function,
    " contact person, tax classification ...) side by side in one row. There
    " is nothing of SAP to lay out in it, and the upload reads such a row
    " (CCBJI, 10.12.2026: "all fields chosen to create a vendor - the system
    " does not allow it"). Existing records are another matter: two bank
    " accounts and five partner functions of one record do not fit side by
    " side - see LV_STACK below.
    DATA(lv_free) = xsdbool( p_crt = abap_true AND s_num[] IS INITIAL AND s_bp[] IS INITIAL ).
    lcl_sel=>complete( EXPORTING it_names   = lcl_sel=>names( )
                                 iv_create  = p_crt
                                 iv_free    = lv_free
                       IMPORTING et_fld     = lt_fld
                                 ev_action  = lv_act
                                 ev_err     = lv_err
                                 et_unknown = lt_unk ).
    " A sample for new records (Create, WITH numbers) and fields of several
    " repeating parts: refused until 11.12.2026 with "Fields of one repeating
    " part per file only" although the same choice without a number was
    " written (CCBJI, Q4R, variant TEST1_CREAT_DO: 58 fields, supplier
    " 2839000004). The sample is a row to start a new record from, and a new
    " record takes one entry of each part per row: the file is written with
    " the FIRST entry of each repeating part, one row per company code /
    " organisation - and says so.
    " A download of existing records to change them (Change) and fields of
    " several repeating parts, or of a repeating part next to another
    " part's fields: refused until 16.12.2026 with the same message (CCBJI,
    " M4R: all 549 fields, and 11 fields with bank details and partner
    " functions). All entries of a record cannot stand side by side, but
    " they can stand one below the other: one row per entry, the cells of
    " the other repeating parts empty in it (LV_STACK). The upload reads
    " such a file as it is - an empty cell changes nothing, and a row
    " names an entry only of the part whose key cells it fills.
    DATA(lv_first) = abap_false.
    DATA(lv_stack) = abap_false.
    IF lv_err IS NOT INITIAL AND lv_free = abap_false.
      CLEAR: lt_fld, lv_act, lv_err, lt_unk.
      lcl_sel=>complete( EXPORTING it_names   = lcl_sel=>names( )
                                   iv_create  = p_crt
                                   iv_free    = abap_true
                         IMPORTING et_fld     = lt_fld
                                   ev_action  = lv_act
                                   ev_err     = lv_err
                                   et_unknown = lt_unk ).
      lv_first = xsdbool( lv_err IS INITIAL AND p_crt = abap_true ).
      lv_stack = xsdbool( lv_err IS INITIAL AND p_crt = abap_false ).
    ENDIF.
    IF lv_err IS NOT INITIAL.
      MESSAGE lv_err TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.
    " A field of the choice the program does not know (a variant saved with
    " an earlier version): the file is not written without it in silence.
    IF lt_unk IS NOT INITIAL.
      DATA(lv_unk) = |{ lines( lt_unk ) } chosen field(s) are not known (first: { lt_unk[ 1 ] }) - choose the | &&
                     |fields again. Nothing was written|.
      MESSAGE lv_unk TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    " ---- a change file with the keys of the sales area also gets the
    " three fields that hang on an organisational unit: sales office
    " (assigned to the sales area), sales group (to the sales office) and
    " delivering plant (to sales organization and distribution channel).
    " Copied to a sales area of another sales organization they do not fit;
    " the user gives the new ones in these columns (CCBJI, M4R, 23.12.2026:
    " "Office 2140 is not defined for sales area 0803 Z1 Z0" - "we need to
    " have the feasibility to change in template").
    IF gc_side = 'C' AND p_chg = abap_true AND line_exists( lt_fld[ key = abap_true grp = 'SALE' ] ).
      LOOP AT lcl_cat=>org_fields( ) INTO DATA(lv_orgf).
        DATA(ls_orgf) = lcl_cat=>by_name( lv_orgf ).
        IF ls_orgf-name IS NOT INITIAL AND NOT line_exists( lt_fld[ name = ls_orgf-name ] ).
          APPEND ls_orgf TO lt_fld.
        ENDIF.
      ENDLOOP.
    ENDIF.

    " ---- headings
    DATA lt_head TYPE tt_cell.
    DATA(lv_num) = lcl_cat=>num_name( ).
    DATA(lv_rep) = lcl_sel=>rep_of( lt_fld ).
    IF lv_first = abap_true.
      " No part decides the rows: one row per company code / organisation,
      " each repeating part with its first entry there (FIRST_ENTRY).
      CLEAR lv_rep.
    ENDIF.
    IF lv_stack = abap_true.
      " No one part decides the rows either: every repeating part of the
      " file gets its rows, one per entry.
      CLEAR lv_rep.
    ENDIF.
    " ACTION follows the last key column.
    DATA lv_last_key TYPE i.
    LOOP AT lt_fld INTO DATA(ls_f) WHERE key = abap_true.
      lv_last_key = sy-tabix.
    ENDLOOP.
    DATA lv_ix TYPE i.
    LOOP AT lt_fld INTO ls_f.
      lv_ix = lv_ix + 1.
      APPEND ls_f-name TO lt_head.
      IF lv_act = abap_true AND lv_ix = lv_last_key.
        APPEND gc_action TO lt_head.
      ENDIF.
    ENDLOOP.
    " COPY_FROM is the last column of a change file that has the keys of
    " the sales area / purchasing organisation, and each row says the one
    " it shows (0801/Z1/Z0). To give a record a further one, the user
    " overwrites the key columns with the new one and uploads the file -
    " COPY_FROM then says where its data comes from (CCBJI, 22.12.2026:
    " "why can't we add it when the user downloads sales data"). A row
    " left as it is copies nothing: its COPY_FROM is its own sales area.
    DATA(lv_copyg) = COND ty_grp( WHEN gc_side = 'C' THEN 'SALE' ELSE 'PURC' ).
    DATA(lv_copy)  = abap_false.
    IF p_chg = abap_true.
      LOOP AT lt_fld INTO ls_f WHERE key = abap_true AND grp = lv_copyg.
        lv_copy = abap_true.
        EXIT.
      ENDLOOP.
    ENDIF.
    " Before it, the columns of the partner functions (see below, once the
    " numbers are known). Not when the file has partner function columns of
    " its own.
    DATA(lv_ppar) = abap_false.
    DATA(lv_pvh)  = |{ lcl_cat=>grp( 'PART' )-tab }-PARVW|.
    IF lv_copy = abap_true AND NOT line_exists( lt_fld[ grp = 'PART' ] )
       AND lcl_cat=>by_name( lv_pvh )-name IS NOT INITIAL.
      lv_ppar = abap_true.
    ENDIF.
    IF lv_copy = abap_true.
      APPEND gc_copy TO lt_head.
    ENDIF.

    " ---- rows: none without numbers, the records of each number otherwise
    DATA lt_rows TYPE tt_row.
    DATA lv_nolink TYPE i.
    DATA(lt_nums) = numbers( IMPORTING ev_nolink = lv_nolink ).

    " ---- the partner function columns of a file that can add a sales area
    " A new sales area needs its mandatory partner functions, and the ones
    " of the sales area copied from often do not fit it: other customers
    " that are not created there, a personnel number SAP does not take
    " (CCBJI, M4R, 24.12.2026: "it is taking the partners which are there
    " ... we should have an option in the template to add all the partners
    " which are mandatory, SP SH PY BP and ZR"). The file gets one pair of
    " columns per mandatory partner function of the customer's partner
    " determination procedure - PARVW_nn the function, GPARN_nn its partner
    " - filled with what the sales area of the row has; the upload reads
    " each filled pair as a partner function of its own (SPLIT_PARTNERS).
    " Without a procedure: the two columns of one partner function, empty.
    TYPES: BEGIN OF ty_mand,
             num   TYPE string,
             roles TYPE string_table,
           END OF ty_mand.
    DATA lt_mand  TYPE STANDARD TABLE OF ty_mand WITH EMPTY KEY.
    DATA lv_npair TYPE i.
    CLEAR: lt_mand, lv_npair.
    IF lv_ppar = abap_true.
      LOOP AT lt_nums INTO DATA(lv_mnum).
        DATA(lt_mr) = lcl_cfg=>mand_roles( lv_mnum ).
        APPEND VALUE #( num = lv_mnum roles = lt_mr ) TO lt_mand.
        IF lines( lt_mr ) > lv_npair.
          lv_npair = lines( lt_mr ).
        ENDIF.
        CLEAR lt_mr.
      ENDLOOP.
      IF lv_npair > 30.
        lv_npair = 30.
      ENDIF.
      " COPY_FROM is the last heading: the pairs go in before it.
      DATA(lv_mpos) = lines( lt_head ).
      IF lv_npair = 0.
        INSERT lv_pvh INTO lt_head INDEX lv_mpos.
        INSERT lcl_cat=>partner_name( ) INTO lt_head INDEX lv_mpos + 1.
      ELSE.
        DO lv_npair TIMES.
          DATA(lv_mnn) = |{ sy-index WIDTH = 2 ALIGN = RIGHT PAD = '0' }|.
          INSERT |PARVW_{ lv_mnn }| INTO lt_head INDEX lv_mpos.
          INSERT |GPARN_{ lv_mnn }| INTO lt_head INDEX lv_mpos + 1.
          lv_mpos = lv_mpos + 2.
        ENDDO.
      ENDIF.
    ENDIF.
    DATA(ls_mpvf) = lcl_cat=>by_name( lv_pvh ).
    DATA(ls_mppf) = lcl_cat=>by_name( lcl_cat=>partner_name( ) ).
    IF lt_nums IS NOT INITIAL.
      DATA lt_g TYPE string_table.
      LOOP AT lt_fld INTO ls_f.
        IF NOT line_exists( lt_g[ table_line = CONV string( ls_f-grp ) ] ).
          APPEND CONV string( ls_f-grp ) TO lt_g.
        ENDIF.
        DATA(lv_root) = lcl_cat=>root_of( ls_f-grp ).
        IF NOT line_exists( lt_g[ table_line = CONV string( lv_root ) ] ).
          APPEND CONV string( lv_root ) TO lt_g.
        ENDIF.
      ENDLOOP.
      " The partners of the mandatory functions are read with the rest.
      IF lv_npair > 0 AND NOT line_exists( lt_g[ table_line = `PART` ] ).
        APPEND `PART` TO lt_g.
      ENDIF.
      DATA(lo_db) = NEW lcl_db( it_num = lt_nums it_grp = lt_g ).
      " A table that could not be read gives no file with empty cells: the
      " reason is said and nothing is written.
      DATA(lt_dberr) = lo_db->errors( ).
      IF lt_dberr IS NOT INITIAL.
        DATA(lv_dberr) = |Nothing was written. { lt_dberr[ 1 ] }|.
        MESSAGE lv_dberr TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
      ENDIF.

      " Which parts carry keys: a company code part, a sales part.
      DATA(lv_cgrp) = VALUE ty_grp( ).
      DATA(lv_sgrp) = VALUE ty_grp( ).
      LOOP AT lt_fld INTO ls_f.
        DATA(lv_r) = lcl_cat=>root_of( ls_f-grp ).
        IF lv_r = 'COMP'.
          lv_cgrp = 'COMP'.
        ELSEIF lv_r = 'SALE' OR lv_r = 'PURC'.
          lv_sgrp = lv_r.
        ENDIF.
      ENDLOOP.

      " Whether the file has a data field of the part a repeating part hangs
      " on (a company code field next to the withholding tax entries).
      DATA(lv_pdata) = abap_false.
      IF lv_rep IS NOT INITIAL AND lcl_cat=>grp( lv_rep )-parent IS NOT INITIAL.
        LOOP AT lt_fld INTO ls_f WHERE key = abap_false.
          IF lcl_cat=>grp( ls_f-grp )-rep = abap_false
             AND lcl_cat=>root_of( ls_f-grp ) = lcl_cat=>grp( lv_rep )-parent.
            lv_pdata = abap_true.
            EXIT.
          ENDIF.
        ENDLOOP.
      ENDIF.

      " One row per entry (LV_STACK): the repeating parts of the file in
      " the order of its columns, and whether the file has a field of the
      " company code / of the sales area or purchasing organisation itself.
      DATA lt_rg TYPE STANDARD TABLE OF ty_grp WITH EMPTY KEY.
      CLEAR lt_rg.
      DATA(lv_cdata) = abap_false.
      DATA(lv_sdata) = abap_false.
      LOOP AT lt_fld INTO ls_f.
        IF lcl_cat=>grp( ls_f-grp )-rep = abap_true.
          IF NOT line_exists( lt_rg[ table_line = ls_f-grp ] ).
            APPEND ls_f-grp TO lt_rg.
          ENDIF.
          CONTINUE.
        ENDIF.
        IF ls_f-key = abap_true.
          CONTINUE.
        ENDIF.
        CASE lcl_cat=>root_of( ls_f-grp ).
          WHEN 'COMP'.
            lv_cdata = abap_true.
          WHEN 'SALE' OR 'PURC'.
            lv_sdata = abap_true.
        ENDCASE.
      ENDLOOP.

      LOOP AT lt_nums INTO DATA(lv_n).
        " The entries one row stands for.
        TYPES: BEGIN OF ty_slot,
                 ckey TYPE string,   " company code key
                 skey TYPE string,   " sales / purchasing key
                 rgrp TYPE ty_grp,   " the repeating part of the row (one row per entry)
                 rkey TYPE string,   " repeating entry key
               END OF ty_slot.
        DATA lt_slot TYPE STANDARD TABLE OF ty_slot WITH EMPTY KEY.
        CLEAR lt_slot.
        IF lv_stack = abap_true.
          " ---- one row per entry of each repeating part. The row carries
          " the key of what the entry hangs on (its company code, its
          " purchasing organisation) and nothing of the other one.
          LOOP AT lt_rg INTO DATA(lv_rg).
            DATA(lv_rpar) = lcl_cat=>root_of( lv_rg ).
            DATA(lv_rpn)  = lines( lcl_cat=>key_names( lcl_cat=>grp( lv_rg )-parent ) ).
            LOOP AT lo_db->records( iv_grp = lv_rg iv_num = lv_n ) INTO DATA(ls_se).
              IF in_scope( iv_grp = lv_rg iv_key = ls_se-key ) = abap_false.
                CONTINUE.
              ENDIF.
              DATA(lv_spk) = COND string( WHEN lv_rpn > 0 THEN prefix( iv_key = ls_se-key iv_n = lv_rpn ) ).
              APPEND VALUE #( ckey = COND #( WHEN lv_rpar = 'COMP' THEN lv_spk )
                              skey = COND #( WHEN lv_rpar = 'SALE' OR lv_rpar = 'PURC' THEN lv_spk )
                              rgrp = lv_rg
                              rkey = ls_se-key ) TO lt_slot.
            ENDLOOP.
          ENDLOOP.
          " A company code / sales area / purchasing organisation no entry
          " stands for still has its own data: a row of its own, where the
          " file has a field of it.
          IF lv_cgrp IS NOT INITIAL AND lv_cdata = abap_true.
            LOOP AT lo_db->records( iv_grp = lv_cgrp iv_num = lv_n ) INTO DATA(ls_sc).
              IF in_scope( iv_grp = lv_cgrp iv_key = ls_sc-key ) = abap_false
                 OR line_exists( lt_slot[ ckey = ls_sc-key ] ).
                CONTINUE.
              ENDIF.
              APPEND VALUE #( ckey = ls_sc-key ) TO lt_slot.
            ENDLOOP.
          ENDIF.
          IF lv_sgrp IS NOT INITIAL AND lv_sdata = abap_true.
            LOOP AT lo_db->records( iv_grp = lv_sgrp iv_num = lv_n ) INTO DATA(ls_ss).
              IF in_scope( iv_grp = lv_sgrp iv_key = ls_ss-key ) = abap_false
                 OR line_exists( lt_slot[ skey = ls_ss-key ] ).
                CONTINUE.
              ENDIF.
              APPEND VALUE #( skey = ls_ss-key ) TO lt_slot.
            ENDLOOP.
          ENDIF.
        ELSEIF lv_rep IS NOT INITIAL.
          DATA(lv_pn) = lines( lcl_cat=>key_names( lcl_cat=>grp( lv_rep )-parent ) ).
          LOOP AT lo_db->records( iv_grp = lv_rep iv_num = lv_n ) INTO DATA(ls_e).
            IF in_scope( iv_grp = lv_rep iv_key = ls_e-key ) = abap_false.
              CONTINUE.
            ENDIF.
            DATA(lv_pk) = COND string( WHEN lv_pn > 0 THEN prefix( iv_key = ls_e-key iv_n = lv_pn ) ).
            APPEND VALUE #( ckey = COND #( WHEN lv_cgrp IS NOT INITIAL THEN lv_pk )
                            skey = COND #( WHEN lv_sgrp IS NOT INITIAL THEN lv_pk )
                            rkey = ls_e-key ) TO lt_slot.
          ENDLOOP.
          " A company code / sales area / purchasing organisation without an
          " entry of the repeating part still has its own data. Until
          " 09.12.2026 it got no row: its fields were empty in the file, or
          " missing, although the table has them. It gets a row of its own
          " when the file has a field of it; the entry's cells stay empty.
          DATA(lv_pgrp) = lcl_cat=>grp( lv_rep )-parent.
          IF lv_pgrp IS NOT INITIAL AND lv_pdata = abap_true.
            LOOP AT lo_db->records( iv_grp = lv_pgrp iv_num = lv_n ) INTO DATA(ls_pe).
              IF in_scope( iv_grp = lv_pgrp iv_key = ls_pe-key ) = abap_false
                 OR line_exists( lt_slot[ ckey = ls_pe-key ] ) OR line_exists( lt_slot[ skey = ls_pe-key ] ).
                CONTINUE.
              ENDIF.
              APPEND VALUE #( ckey = COND #( WHEN lv_cgrp IS NOT INITIAL THEN ls_pe-key )
                              skey = COND #( WHEN lv_sgrp IS NOT INITIAL THEN ls_pe-key ) ) TO lt_slot.
            ENDLOOP.
          ENDIF.
        ELSE.
          DATA lt_ck TYPE string_table.
          DATA lt_sk TYPE string_table.
          CLEAR: lt_ck, lt_sk.
          IF lv_cgrp IS NOT INITIAL.
            LOOP AT lo_db->records( iv_grp = lv_cgrp iv_num = lv_n ) INTO ls_e.
              IF in_scope( iv_grp = lv_cgrp iv_key = ls_e-key ) = abap_true.
                APPEND ls_e-key TO lt_ck.
              ENDIF.
            ENDLOOP.
          ENDIF.
          IF lv_sgrp IS NOT INITIAL.
            LOOP AT lo_db->records( iv_grp = lv_sgrp iv_num = lv_n ) INTO ls_e.
              IF in_scope( iv_grp = lv_sgrp iv_key = ls_e-key ) = abap_true.
                APPEND ls_e-key TO lt_sk.
              ENDIF.
            ENDLOOP.
          ENDIF.
          IF lt_ck IS INITIAL.
            APPEND `` TO lt_ck.
          ENDIF.
          IF lt_sk IS INITIAL.
            APPEND `` TO lt_sk.
          ENDIF.
          LOOP AT lt_ck INTO DATA(lv_ck).
            LOOP AT lt_sk INTO DATA(lv_sk).
              APPEND VALUE #( ckey = lv_ck skey = lv_sk ) TO lt_slot.
            ENDLOOP.
          ENDLOOP.
        ENDIF.
        IF lt_slot IS INITIAL.
          APPEND INITIAL LINE TO lt_slot.
        ENDIF.

        LOOP AT lt_slot INTO DATA(ls_slot).
          DATA ls_row TYPE ty_row.
          CLEAR ls_row.
          CLEAR lv_ix.
          LOOP AT lt_fld INTO ls_f.
            lv_ix = lv_ix + 1.
            DATA lv_cell TYPE string.
            CLEAR lv_cell.
            IF ls_f-name = lv_num.
              " A new record gets its number when it is created.
              lv_cell = COND #( WHEN p_crt = abap_false THEN lcl_val=>to_ext( is_f = ls_f iv_val = CONV @@NUMTYPE@@( lv_n ) ) ).
            ELSE.
              DATA(lv_g2) = lcl_cat=>root_of( ls_f-grp ).
              DATA(lv_key) = COND string(
                WHEN lcl_cat=>grp( ls_f-grp )-rep = abap_true AND lv_first = abap_true
                THEN first_entry( io_db   = lo_db
                                  iv_grp  = ls_f-grp
                                  iv_num  = lv_n
                                  iv_ckey = ls_slot-ckey
                                  iv_skey = ls_slot-skey )
                WHEN lcl_cat=>grp( ls_f-grp )-rep = abap_true THEN ls_slot-rkey
                WHEN lv_g2 = 'COMP'                           THEN ls_slot-ckey
                WHEN lv_g2 = 'SALE' OR lv_g2 = 'PURC'         THEN ls_slot-skey
                ELSE `` ).
              " One row per entry: the cells of another repeating part than
              " the row's own stay empty - its entries have rows of their own.
              DATA lr_v TYPE REF TO data.
              CLEAR lr_v.
              IF NOT ( lv_stack = abap_true AND lcl_cat=>grp( ls_f-grp )-rep = abap_true
                       AND ls_f-grp <> ls_slot-rgrp ).
                lr_v = lo_db->value( is_f = ls_f iv_num = lv_n iv_key = lv_key ).
              ENDIF.
              IF lr_v IS BOUND.
                ASSIGN lr_v->* TO FIELD-SYMBOL(<lv_v>).
                " An amount as the screen shows it, in its currency.
                lv_cell = lcl_val=>amount_ext( is_f     = ls_f
                                               iv_val   = <lv_v>
                                               iv_waers = lo_db->currency( is_f = ls_f iv_num = lv_n iv_key = lv_key ) ).
              ENDIF.
            ENDIF.
            APPEND lv_cell TO ls_row-cells.
            IF lv_act = abap_true AND lv_ix = lv_last_key.
              APPEND `` TO ls_row-cells.
            ENDIF.
          ENDLOOP.
          " COPY_FROM: the sales area / purchasing organisation of the row,
          " where the row has one the record really has.
          " The partner function columns: one empty pair for the user to
          " fill, or a pair per mandatory function with the first partner
          " the sales area of the row has for it.
          IF lv_ppar = abap_true AND lv_npair = 0.
            APPEND `` TO ls_row-cells.
            APPEND `` TO ls_row-cells.
          ENDIF.
          IF lv_ppar = abap_true AND lv_npair > 0.
            DATA lt_mroles TYPE string_table.
            CLEAR lt_mroles.
            READ TABLE lt_mand INTO DATA(ls_mand) WITH KEY num = lv_n.
            IF sy-subrc = 0.
              lt_mroles = ls_mand-roles.
            ENDIF.
            CLEAR ls_mand.
            DO lv_npair TIMES.
              DATA lv_mfun TYPE string.
              DATA lv_mpno TYPE string.
              DATA lv_mkey TYPE string.
              DATA lv_mpre TYPE string.
              CLEAR: lv_mfun, lv_mpno, lv_mkey, lv_mpre.
              READ TABLE lt_mroles INTO DATA(lv_mrole) INDEX sy-index.
              IF sy-subrc = 0 AND ls_slot-skey IS NOT INITIAL
                 AND lo_db->rec( iv_grp = lv_copyg iv_num = lv_n iv_key = ls_slot-skey ) IS BOUND.
                lv_mfun = lcl_val=>to_ext( is_f = ls_mpvf iv_val = CONV parvw( lv_mrole ) ).
                " the entry of the function with the lowest counter
                lv_mpre = |{ ls_slot-skey }\|{ lv_mrole }\||.
                LOOP AT lo_db->records( iv_grp = 'PART' iv_num = lv_n ) INTO DATA(ls_mrec).
                  IF strlen( ls_mrec-key ) > strlen( lv_mpre )
                     AND substring( val = ls_mrec-key len = strlen( lv_mpre ) ) = lv_mpre
                     AND ( lv_mkey IS INITIAL OR ls_mrec-key < lv_mkey ).
                    lv_mkey = ls_mrec-key.
                  ENDIF.
                ENDLOOP.
                IF lv_mkey IS NOT INITIAL.
                  DATA(lr_mval) = lo_db->value( is_f = ls_mppf iv_num = lv_n iv_key = lv_mkey ).
                  IF lr_mval IS BOUND.
                    ASSIGN lr_mval->* TO FIELD-SYMBOL(<lv_mval>).
                    lv_mpno = lcl_val=>to_ext( is_f = ls_mppf iv_val = <lv_mval> ).
                  ENDIF.
                  CLEAR lr_mval.
                ENDIF.
              ENDIF.
              CLEAR lv_mrole.
              APPEND lv_mfun TO ls_row-cells.
              APPEND lv_mpno TO ls_row-cells.
            ENDDO.
          ENDIF.
          IF lv_copy = abap_true.
            DATA lv_cfrom TYPE string.
            CLEAR lv_cfrom.
            IF ls_slot-skey IS NOT INITIAL
               AND lo_db->rec( iv_grp = lv_copyg iv_num = lv_n iv_key = ls_slot-skey ) IS BOUND.
              lv_cfrom = replace( val = ls_slot-skey sub = `|` with = `/` occ = 0 ).
            ENDIF.
            APPEND lv_cfrom TO ls_row-cells.
          ENDIF.
          ls_row-row = lines( lt_rows ) + 2.
          APPEND ls_row TO lt_rows.
        ENDLOOP.
      ENDLOOP.
    ENDIF.

    TRY.
        lcl_file=>write( it_head = lt_head it_rows = lt_rows ).
      CATCH lcx_dl INTO DATA(lx).
        DATA(lv_xt) = lx->get_text( ).
        MESSAGE lv_xt TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.
    " How many columns the program added to the user's choice: the number,
    " the keys, ACTION and what a new record needs.
    DATA(lt_own) = lcl_sel=>chosen( ).
    DATA(lv_auto) = 0.
    LOOP AT lt_head INTO DATA(lv_hd).
      IF NOT line_exists( lt_own[ table_line = lv_hd ] ).
        lv_auto = lv_auto + 1.
      ENDIF.
    ENDLOOP.
    DATA(lv_added) = COND string( WHEN lv_auto > 0
                                  THEN | ({ lv_auto } added automatically: keys{ COND string( WHEN p_crt = abap_true
                                         THEN ` and the fields a new record needs` ) })| ).
    DATA(lv_what) = COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` ).
    DATA(lv_nl) = COND string( WHEN lv_nolink > 0
                               THEN | - { lv_nolink } business partner(s) of the selection have no { lv_what } | &&
                                    |and are not in the file| ).
    IF lt_rows IS INITIAL AND ( s_num[] IS NOT INITIAL OR s_bp[] IS NOT INITIAL ).
      " A selection that finds nothing is not a template that was asked for.
      DATA(lv_none) = |No { lv_what } found for the selection - the file written to { p_file } has the | &&
                      |headings only{ lv_nl }|.
      MESSAGE lv_none TYPE 'S' DISPLAY LIKE 'W'.
    ELSEIF lt_rows IS INITIAL.
      DATA(lv_tmpl) = |Template with { lines( lt_head ) } columns{ lv_added } written to { p_file }|.
      MESSAGE lv_tmpl TYPE 'S'.
    ELSE.
      DATA(lv_done) = |{ lines( lt_rows ) } rows, { lines( lt_head ) } columns{ lv_added } written to | &&
                      |{ p_file }{ lv_nl }| &&
                      |{ COND string( WHEN lv_first = abap_true
                                      THEN ` - sample: the first entry of each repeating part` ) }| &&
                      |{ COND string( WHEN lv_stack = abap_true
                                      THEN ` - one row per entry (bank account, partner function ...); the cells of the other parts are empty in that row` ) }|.
      IF lv_nolink > 0.
        MESSAGE lv_done TYPE 'S' DISPLAY LIKE 'W'.
      ELSE.
        MESSAGE lv_done TYPE 'S'.
      ENDIF.
    ENDIF.
  ENDMETHOD.

ENDCLASS.

