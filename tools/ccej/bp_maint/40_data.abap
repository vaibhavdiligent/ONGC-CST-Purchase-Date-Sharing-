*----------------------------------------------------------------------*
* LCL_DB - what SAP holds today
*   Every record of every part asked for, read for all numbers at once
*   (in packages), and kept under the key the file uses: the parent's keys
*   followed by the part's own - a partner function of sales area
*   0801/Z1/Z0 is found under "0801|Z1|Z0|ZR|000".
*----------------------------------------------------------------------*
CLASS lcl_db DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_rec,
             grp TYPE ty_grp,
             num TYPE string,
             key TYPE string,
             rec TYPE REF TO data,
           END OF ty_rec,
           tt_rec TYPE SORTED TABLE OF ty_rec WITH NON-UNIQUE KEY grp num key.

    " IT_NUM: internal numbers (with their leading zeros).
    METHODS constructor
      IMPORTING it_num TYPE string_table
                it_grp TYPE string_table.
    "! What could not be read. A table that cannot be read is not a record
    "! that does not exist: the caller says so and stops, instead of taking
    "! every record for a new one (CCBJI, 09.12.2026).
    METHODS errors RETURNING VALUE(rt) TYPE string_table.
    METHODS records
      IMPORTING iv_grp    TYPE ty_grp
                iv_num    TYPE string
      RETURNING VALUE(rt) TYPE tt_rec.
    METHODS rec
      IMPORTING iv_grp    TYPE ty_grp
                iv_num    TYPE string
                iv_key    TYPE string
      RETURNING VALUE(rr) TYPE REF TO data.
    " The current value of a field, typed as the field. Unbound when the
    " record does not exist.
    METHODS value
      IMPORTING is_f      TYPE ty_fld
                iv_num    TYPE string
                iv_key    TYPE string
      RETURNING VALUE(rr) TYPE REF TO data.
    " The currency an amount of this record is kept in (LFM1-WAERS for the
    " minimum order value, the company code's for a company code amount).
    " Blank when the field is no amount or the currency is not known.
    METHODS currency
      IMPORTING is_f      TYPE ty_fld
                iv_num    TYPE string
                iv_key    TYPE string
      RETURNING VALUE(rv) TYPE waers.
    " The consecutive number of the communication entry a value lives in -
    " a change has to name it.
    METHODS consnumber
      IMPORTING is_f      TYPE ty_fld
                iv_num    TYPE string
      RETURNING VALUE(rv) TYPE ad_consnum.
    " The key a record is filed under, built from the record itself.
    CLASS-METHODS key_of
      IMPORTING iv_grp    TYPE ty_grp
                is_rec    TYPE any
      RETURNING VALUE(rv) TYPE string.
    " Text name (TDNAME) of a text object for a number and a key.
    CLASS-METHODS tdname
      IMPORTING iv_obj    TYPE tdobject
                iv_num    TYPE string
                iv_key    TYPE string
      RETURNING VALUE(rv) TYPE tdobname.
  PRIVATE SECTION.
    DATA mt_rec TYPE tt_rec.
    TYPES: BEGIN OF ty_txt,
             obj  TYPE tdobject,
             name TYPE tdobname,
             id   TYPE tdid,
             text TYPE string,
           END OF ty_txt.
    DATA mt_txt TYPE HASHED TABLE OF ty_txt WITH UNIQUE KEY obj name id.
    DATA mt_err TYPE string_table.
    METHODS load_tab
      IMPORTING is_g   TYPE ty_gdef
                it_num TYPE string_table.
    METHODS load_addr
      IMPORTING it_num TYPE string_table.
    "! The driver's transportation planning points (SAP DSD), filed under
    "! part DSDT: the first in key order is the value of the field.
    METHODS load_dsd
      IMPORTING it_num TYPE string_table.
    "! The invoice summary data of Japan (ISJPHIERARCHY) of each customer,
    "! filed under part ISJH with the company code as its key.
    METHODS load_isj
      IMPORTING it_num TYPE string_table.
    "! The risk class of SAP Credit Management of each customer's business
    "! partner, filed under part UKMC.
    METHODS load_ukm
      IMPORTING it_num TYPE string_table.
    METHODS load_bp
      IMPORTING is_g   TYPE ty_gdef
                it_num TYPE string_table.
    METHODS put
      IMPORTING iv_grp TYPE ty_grp
                iv_num TYPE string
                iv_key TYPE string
                ir_rec TYPE REF TO data.
    METHODS text
      IMPORTING iv_obj    TYPE tdobject
                iv_name   TYPE tdobname
                iv_id     TYPE tdid
      RETURNING VALUE(rv) TYPE string.
ENDCLASS.


CLASS lcl_db IMPLEMENTATION.

  METHOD constructor.
    IF it_num IS INITIAL.
      RETURN.
    ENDIF.
    LOOP AT lcl_cat=>groups( ) INTO DATA(ls_g).
      IF NOT line_exists( it_grp[ table_line = CONV string( ls_g-grp ) ] ).
        CONTINUE.
      ENDIF.
      CASE ls_g-grp.
        WHEN 'ADDR' OR 'COMM'.
          " Read together, below.
        WHEN 'TXTC' OR 'TXTB' OR 'TXTS'.
          " Read when asked for.
        WHEN 'BPGN' OR 'BPID' OR 'BPRL'.
          load_bp( is_g = ls_g it_num = it_num ).
        WHEN OTHERS.
          load_tab( is_g = ls_g it_num = it_num ).
      ENDCASE.
    ENDLOOP.
    IF line_exists( it_grp[ table_line = `ADDR` ] ) OR line_exists( it_grp[ table_line = `COMM` ] ).
      load_addr( it_num ).
    ENDIF.
    IF line_exists( it_grp[ table_line = `CENT` ] ) AND lcl_cat=>by_name( |{ gc_dsdtab }-TPLST| )-name IS NOT INITIAL.
      load_dsd( it_num ).
    ENDIF.
    IF line_exists( it_grp[ table_line = `COMP` ] ) AND lcl_cat=>by_name( |{ gc_isjtab }-INVSUMROLE| )-name IS NOT INITIAL.
      load_isj( it_num ).
    ENDIF.
    IF line_exists( it_grp[ table_line = `CENT` ] ) AND lcl_cat=>by_name( |{ gc_ukmtab }-RISK_CLASS| )-name IS NOT INITIAL.
      load_ukm( it_num ).
    ENDIF.
  ENDMETHOD.

  METHOD put.
    INSERT VALUE #( grp = iv_grp num = iv_num key = iv_key rec = ir_rec ) INTO TABLE mt_rec.
  ENDMETHOD.

  METHOD errors.
    rt = mt_err.
  ENDMETHOD.

  METHOD key_of.
    DATA(lt_k) = lcl_cat=>key_names( iv_grp ).
    DATA lv_n TYPE i.
    LOOP AT lt_k INTO DATA(lv_k).
      lv_n = lv_n + 1.
      DATA(lv_fld) = substring_after( val = lv_k sub = `-` ).
      ASSIGN COMPONENT lv_fld OF STRUCTURE is_rec TO FIELD-SYMBOL(<lv>).
      DATA(lv_v) = COND string( WHEN sy-subrc = 0 THEN condense( CONV string( <lv> ) ) ).
      rv = COND #( WHEN lv_n = 1 THEN lv_v ELSE |{ rv }\|{ lv_v }| ).
    ENDLOOP.
  ENDMETHOD.

  METHOD load_tab.
    " Read in packages of numbers, so one statement does not grow with the
    " file.
    "
    " The numbers go to the database as a selection table of the number's
    " own type. Until 09.12.2026 they went as a table of STRING in FOR ALL
    " ENTRIES: a comparison there needs a component compatible with the
    " column, a STRING is not compatible with a CHAR 10 number, and the read
    " ended in an exception that was caught without a word. Nothing was
    " loaded, and every record of an upload "did not exist" although it was
    " in the table (CCBJI, customer 0M41000460).
    CONSTANTS lc_pack TYPE i VALUE 500.
    DATA lr_tab TYPE REF TO data.
    FIELD-SYMBOLS <lt_tab> TYPE STANDARD TABLE.
    DATA lt_pack TYPE RANGE OF @@NUMTYPE@@.
    DATA(lv_cond) = |{ is_g-numfld } IN @LT_PACK|.

    DATA lv_from TYPE i.
    DATA lv_to   TYPE i.
    DATA(lv_i) = 0.
    WHILE lv_i < lines( it_num ).
      CLEAR lt_pack.
      lv_from = lv_i + 1.
      lv_to   = lv_i + lc_pack.
      LOOP AT it_num INTO DATA(lv_n) FROM lv_from TO lv_to.
        IF lv_n IS INITIAL.
          CONTINUE.
        ENDIF.
        APPEND VALUE #( sign = 'I' option = 'EQ' low = CONV @@NUMTYPE@@( lv_n ) ) TO lt_pack.
      ENDLOOP.
      lv_i = lv_to.
      " An empty selection table selects every record of the table.
      IF lt_pack IS INITIAL.
        CONTINUE.
      ENDIF.

      " A read that fails is said, with SAP's own reason - never taken for
      " "no record".
      TRY.
          CREATE DATA lr_tab TYPE STANDARD TABLE OF (is_g-tab).
          ASSIGN lr_tab->* TO <lt_tab>.
          SELECT * FROM (is_g-tab)
            WHERE (lv_cond)
            INTO TABLE @<lt_tab>.
        CATCH cx_root INTO DATA(lx_sql).
          APPEND |Table { is_g-tab } ({ is_g-text }) could not be read: { lx_sql->get_text( ) }| TO mt_err.
          RETURN.
      ENDTRY.
      LOOP AT <lt_tab> ASSIGNING FIELD-SYMBOL(<ls_r>).
        ASSIGN COMPONENT is_g-numfld OF STRUCTURE <ls_r> TO FIELD-SYMBOL(<lv_num>).
        IF sy-subrc <> 0 OR <lv_num> IS INITIAL.
          CONTINUE.
        ENDIF.
        DATA lr_r TYPE REF TO data.
        CLEAR lr_r.
        CREATE DATA lr_r LIKE <ls_r>.
        ASSIGN lr_r->* TO FIELD-SYMBOL(<ls_copy>).
        <ls_copy> = <ls_r>.
        put( iv_grp = is_g-grp iv_num = CONV string( <lv_num> )
             iv_key = key_of( iv_grp = is_g-grp is_rec = <ls_r> ) ir_rec = lr_r ).
      ENDLOOP.
    ENDWHILE.
  ENDMETHOD.

  METHOD load_bp.
    " A part of the business partner itself (BUT000, BUT0ID, BUT100) is
    " read by the partner's number and filed under the customer / supplier
    " the partner is linked to - the number every row of the file carries.
    TYPES: BEGIN OF ty_np,
             num     TYPE @@NUMTYPE@@,
             partner TYPE bu_partner,
           END OF ty_np.
    DATA lt_np TYPE STANDARD TABLE OF ty_np WITH EMPTY KEY.
    DATA lt_k  TYPE STANDARD TABLE OF @@NUMTYPE@@ WITH EMPTY KEY.
    LOOP AT it_num INTO DATA(lv_n).
      APPEND CONV @@NUMTYPE@@( lv_n ) TO lt_k.
    ENDLOOP.
    IF lt_k IS INITIAL.
      RETURN.
    ENDIF.
    IF gc_side = 'C'.
      SELECT l~customer AS num, b~partner AS partner
        FROM cvi_cust_link AS l INNER JOIN but000 AS b ON b~partner_guid = l~partner_guid
        FOR ALL ENTRIES IN @lt_k
        WHERE l~customer = @lt_k-table_line
        INTO CORRESPONDING FIELDS OF TABLE @lt_np.
    ELSE.
      SELECT l~vendor AS num, b~partner AS partner
        FROM cvi_vend_link AS l INNER JOIN but000 AS b ON b~partner_guid = l~partner_guid
        FOR ALL ENTRIES IN @lt_k
        WHERE l~vendor = @lt_k-table_line
        INTO CORRESPONDING FIELDS OF TABLE @lt_np.
    ENDIF.
    IF lt_np IS INITIAL.
      RETURN.
    ENDIF.

    " The partners in packages, as a selection table of the partner's own
    " type - the same rule as LOAD_TAB: no FOR ALL ENTRIES in a dynamic
    " condition, and a read that fails is said.
    CONSTANTS lc_pack TYPE i VALUE 500.
    DATA lr_tab TYPE REF TO data.
    FIELD-SYMBOLS <lt_tab> TYPE STANDARD TABLE.
    DATA lt_pack TYPE RANGE OF bu_partner.
    DATA(lv_cond) = `PARTNER IN @LT_PACK`.
    DATA lv_from TYPE i.
    DATA lv_to   TYPE i.
    DATA(lv_i) = 0.
    WHILE lv_i < lines( lt_np ).
      CLEAR lt_pack.
      lv_from = lv_i + 1.
      lv_to   = lv_i + lc_pack.
      LOOP AT lt_np INTO DATA(ls_pk) FROM lv_from TO lv_to.
        IF ls_pk-partner IS INITIAL.
          CONTINUE.
        ENDIF.
        APPEND VALUE #( sign = 'I' option = 'EQ' low = ls_pk-partner ) TO lt_pack.
      ENDLOOP.
      lv_i = lv_to.
      " An empty selection table selects every record of the table.
      IF lt_pack IS INITIAL.
        CONTINUE.
      ENDIF.
      TRY.
          CREATE DATA lr_tab TYPE STANDARD TABLE OF (is_g-tab).
          ASSIGN lr_tab->* TO <lt_tab>.
          SELECT * FROM (is_g-tab)
            WHERE (lv_cond)
            INTO TABLE @<lt_tab>.
        CATCH cx_root INTO DATA(lx_sql).
          APPEND |Table { is_g-tab } ({ is_g-text }) could not be read: { lx_sql->get_text( ) }| TO mt_err.
          RETURN.
      ENDTRY.
      LOOP AT <lt_tab> ASSIGNING FIELD-SYMBOL(<ls_r>).
        ASSIGN COMPONENT 'PARTNER' OF STRUCTURE <ls_r> TO FIELD-SYMBOL(<lv_bp>).
        IF sy-subrc <> 0 OR <lv_bp> IS INITIAL.
          CONTINUE.
        ENDIF.
        LOOP AT lt_np INTO DATA(ls_np) WHERE partner = <lv_bp>.
          DATA lr_r TYPE REF TO data.
          CLEAR lr_r.
          CREATE DATA lr_r LIKE <ls_r>.
          ASSIGN lr_r->* TO FIELD-SYMBOL(<ls_copy>).
          <ls_copy> = <ls_r>.
          put( iv_grp = is_g-grp iv_num = CONV string( ls_np-num )
               iv_key = key_of( iv_grp = is_g-grp is_rec = <ls_r> ) ir_rec = lr_r ).
        ENDLOOP.
      ENDLOOP.
    ENDWHILE.
  ENDMETHOD.

  METHOD load_addr.
    " The address number comes from the general data. Read it here when the
    " general data itself was not asked for.
    TYPES: BEGIN OF ty_an,
             num   TYPE string,
             adrnr TYPE ad_addrnum,
             pers  TYPE ad_persnum,
             cadr  TYPE ad_addrnum,   " the address the numbers hang on
           END OF ty_an.
    DATA lt_an TYPE STANDARD TABLE OF ty_an WITH EMPTY KEY.
    DATA lt_nr TYPE STANDARD TABLE OF ad_addrnum WITH EMPTY KEY.
    DATA lt_k  TYPE STANDARD TABLE OF @@NUMTYPE@@ WITH EMPTY KEY.
    LOOP AT it_num INTO DATA(lv_n).
      APPEND CONV @@NUMTYPE@@( lv_n ) TO lt_k.
    ENDLOOP.
    IF gc_side = 'C'.
      SELECT kunnr AS num, adrnr FROM kna1
        FOR ALL ENTRIES IN @lt_k WHERE kunnr = @lt_k-table_line
        INTO CORRESPONDING FIELDS OF TABLE @lt_an.
    ELSE.
      SELECT lifnr AS num, adrnr FROM lfa1
        FOR ALL ENTRIES IN @lt_k WHERE lifnr = @lt_k-table_line
        INTO CORRESPONDING FIELDS OF TABLE @lt_an.
    ENDIF.
    DELETE lt_an WHERE adrnr IS INITIAL.
    IF lt_an IS INITIAL.
      RETURN.
    ENDIF.
    " A partner that is a person keeps its telephone, fax and e-mail under
    " its person number, an organisation under none. Read under "no person"
    " only, a person's numbers were not seen: the file's number was added
    " as a second one - AM 605 - at every upload (Cipla, HONC, 11.2026).
    TYPES: BEGIN OF ty_pp,
             num  TYPE @@NUMTYPE@@,
             pers TYPE ad_persnum,
           END OF ty_pp.
    DATA lt_pp TYPE STANDARD TABLE OF ty_pp WITH EMPTY KEY.
    IF gc_side = 'C'.
      SELECT l~customer AS num, b~persnumber AS pers
        FROM cvi_cust_link AS l INNER JOIN but000 AS b ON b~partner_guid = l~partner_guid
        FOR ALL ENTRIES IN @lt_k
        WHERE l~customer = @lt_k-table_line AND b~persnumber <> @space
        INTO CORRESPONDING FIELDS OF TABLE @lt_pp.
    ELSE.
      SELECT l~vendor AS num, b~persnumber AS pers
        FROM cvi_vend_link AS l INNER JOIN but000 AS b ON b~partner_guid = l~partner_guid
        FOR ALL ENTRIES IN @lt_k
        WHERE l~vendor = @lt_k-table_line AND b~persnumber <> @space
        INTO CORRESPONDING FIELDS OF TABLE @lt_pp.
    ENDIF.
    LOOP AT lt_an ASSIGNING FIELD-SYMBOL(<ls_anp>).
      READ TABLE lt_pp INTO DATA(ls_pp) WITH KEY num = CONV @@NUMTYPE@@( <ls_anp>-num ).
      IF sy-subrc = 0.
        <ls_anp>-pers = ls_pp-pers.
      ENDIF.
    ENDLOOP.
    " An organisation's telephone, fax and e-mail hang on the address the
    " customer / supplier shares with its partner. A person's hang on the
    " partner's own standard address, under the person number - the customer
    " / supplier of a person has an address of its own beside it (Cipla,
    " HONC 11.2026). Read on the customer's / supplier's address only, a
    " person's numbers were not found: empty cells in the download, and an
    " upload that added the number again. The address is the one a change
    " is sent to (LCL_CFG=>STD_ADDR_GUID).
    LOOP AT lt_an ASSIGNING <ls_anp>.
      <ls_anp>-cadr = <ls_anp>-adrnr.
      IF <ls_anp>-pers IS NOT INITIAL.
        DATA(lv_sadr) = lcl_cfg=>std_addr_no( CONV @@NUMTYPE@@( <ls_anp>-num ) ).
        IF lv_sadr IS NOT INITIAL.
          <ls_anp>-cadr = lv_sadr.
        ENDIF.
      ENDIF.
    ENDLOOP.
    LOOP AT lt_an INTO DATA(ls_an).
      APPEND ls_an-adrnr TO lt_nr.
      IF ls_an-cadr <> ls_an-adrnr.
        APPEND ls_an-cadr TO lt_nr.
      ENDIF.
    ENDLOOP.

    SELECT * FROM adrc FOR ALL ENTRIES IN @lt_nr
      WHERE addrnumber = @lt_nr-table_line AND nation = @space
      INTO TABLE @DATA(lt_adrc).
    " Every entry of the address is read; which person's are the record's
    " own is decided below (LS_AN-PERS) - the entries of contact persons
    " hang on the same address number and are never taken.
    SELECT * FROM adr2 FOR ALL ENTRIES IN @lt_nr
      WHERE addrnumber = @lt_nr-table_line
      INTO TABLE @DATA(lt_adr2).
    SELECT * FROM adr3 FOR ALL ENTRIES IN @lt_nr
      WHERE addrnumber = @lt_nr-table_line
      INTO TABLE @DATA(lt_adr3).
    SELECT * FROM adr6 FOR ALL ENTRIES IN @lt_nr
      WHERE addrnumber = @lt_nr-table_line
      INTO TABLE @DATA(lt_adr6).
    " The notes on the address and on its numbers, in the logon language
    " (ADRCT, ADRT) - kept as records of their own (NOTE).
    SELECT * FROM adrct FOR ALL ENTRIES IN @lt_nr
      WHERE addrnumber = @lt_nr-table_line AND nation = @space AND langu = @sy-langu
      INTO TABLE @DATA(lt_adrct).
    SELECT * FROM adrt FOR ALL ENTRIES IN @lt_nr
      WHERE addrnumber = @lt_nr-table_line AND langu = @sy-langu
      INTO TABLE @DATA(lt_adrt).
    " The standard entry first, so the first one found is the one shown.
    SORT lt_adr2 BY addrnumber flgdefault DESCENDING consnumber.
    SORT lt_adr3 BY addrnumber flgdefault DESCENDING consnumber.
    SORT lt_adr6 BY addrnumber flgdefault DESCENDING consnumber.

    LOOP AT lt_an INTO ls_an.
      " The address valid today.
      LOOP AT lt_adrc INTO DATA(ls_adrc) WHERE addrnumber = ls_an-adrnr
                                           AND date_from <= sy-datum
                                           AND date_to   >= sy-datum.
        put( iv_grp = 'ADDR' iv_num = ls_an-num iv_key = `` ir_rec = NEW adrc( ls_adrc ) ).
        LOOP AT lt_adrct INTO DATA(ls_ct) WHERE addrnumber = ls_an-adrnr AND date_from = ls_adrc-date_from.
          put( iv_grp = 'NOTE' iv_num = ls_an-num iv_key = `ADRC` ir_rec = NEW adrct( ls_ct ) ).
          EXIT.
        ENDLOOP.
        EXIT.
      ENDLOOP.
      " Landline: R_3_USER space or 1. Mobile: 2 or 3.
      LOOP AT lt_adr2 INTO DATA(ls_2) WHERE addrnumber = ls_an-cadr AND persnumber = ls_an-pers
                                        AND ( r3_user = space OR r3_user = '1' ).
        put( iv_grp = 'COMM' iv_num = ls_an-num iv_key = `ADR2` ir_rec = NEW adr2( ls_2 ) ).
        LOOP AT lt_adrt INTO DATA(ls_t) WHERE addrnumber = ls_an-cadr AND persnumber = ls_an-pers
                                          AND comm_type = 'TEL' AND consnumber = ls_2-consnumber.
          put( iv_grp = 'NOTE' iv_num = ls_an-num iv_key = `ADR2` ir_rec = NEW adrt( ls_t ) ).
          EXIT.
        ENDLOOP.
        EXIT.
      ENDLOOP.
      LOOP AT lt_adr2 INTO ls_2 WHERE addrnumber = ls_an-cadr AND persnumber = ls_an-pers
                                  AND ( r3_user = '2' OR r3_user = '3' ).
        put( iv_grp = 'COMM' iv_num = ls_an-num iv_key = `MOB` ir_rec = NEW adr2( ls_2 ) ).
        EXIT.
      ENDLOOP.
      LOOP AT lt_adr3 INTO DATA(ls_3) WHERE addrnumber = ls_an-cadr AND persnumber = ls_an-pers.
        put( iv_grp = 'COMM' iv_num = ls_an-num iv_key = `ADR3` ir_rec = NEW adr3( ls_3 ) ).
        LOOP AT lt_adrt INTO ls_t WHERE addrnumber = ls_an-cadr AND persnumber = ls_an-pers
                                    AND comm_type = 'FAX' AND consnumber = ls_3-consnumber.
          put( iv_grp = 'NOTE' iv_num = ls_an-num iv_key = `ADR3` ir_rec = NEW adrt( ls_t ) ).
          EXIT.
        ENDLOOP.
        EXIT.
      ENDLOOP.
      LOOP AT lt_adr6 INTO DATA(ls_6) WHERE addrnumber = ls_an-cadr AND persnumber = ls_an-pers.
        put( iv_grp = 'COMM' iv_num = ls_an-num iv_key = `ADR6` ir_rec = NEW adr6( ls_6 ) ).
        LOOP AT lt_adrt INTO ls_t WHERE addrnumber = ls_an-cadr AND persnumber = ls_an-pers
                                    AND comm_type = 'INT' AND consnumber = ls_6-consnumber.
          put( iv_grp = 'NOTE' iv_num = ls_an-num iv_key = `ADR6` ir_rec = NEW adrt( ls_t ) ).
          EXIT.
        ENDLOOP.
        EXIT.
      ENDLOOP.
    ENDLOOP.
  ENDMETHOD.

  METHOD load_dsd.
    DATA lt_dk TYPE RANGE OF kna1-kunnr.
    CLEAR lt_dk.
    LOOP AT it_num INTO DATA(lv_dn).
      IF lv_dn IS NOT INITIAL.
        APPEND VALUE #( sign = 'I' option = 'EQ' low = CONV kna1-kunnr( lv_dn ) ) TO lt_dk.
      ENDIF.
    ENDLOOP.
    IF lt_dk IS INITIAL.
      RETURN.
    ENDIF.
    DATA lr_dt TYPE REF TO data.
    FIELD-SYMBOLS <lt_dt> TYPE STANDARD TABLE.
    " Named at run time: a system without SAP DSD has no such table - said,
    " not taken for "no planning point".
    TRY.
        CREATE DATA lr_dt TYPE STANDARD TABLE OF (gc_dsdtab).
        ASSIGN lr_dt->* TO <lt_dt>.
        SELECT * FROM (gc_dsdtab)
          WHERE kunnr IN @lt_dk
          ORDER BY PRIMARY KEY
          INTO TABLE @<lt_dt>.
      CATCH cx_root INTO DATA(lx_dsd).
        APPEND |Table { gc_dsdtab } (planning points of a driver) could not be read: { lx_dsd->get_text( ) }| TO mt_err.
        RETURN.
    ENDTRY.
    DATA lv_last TYPE string.
    CLEAR lv_last.
    LOOP AT <lt_dt> ASSIGNING FIELD-SYMBOL(<ls_dr>).
      ASSIGN COMPONENT 'KUNNR' OF STRUCTURE <ls_dr> TO FIELD-SYMBOL(<lv_dk>).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      " The first planning point of each driver (key order) is the value.
      IF CONV string( <lv_dk> ) = lv_last.
        CONTINUE.
      ENDIF.
      lv_last = <lv_dk>.
      DATA lr_dc TYPE REF TO data.
      CLEAR lr_dc.
      CREATE DATA lr_dc LIKE <ls_dr>.
      ASSIGN lr_dc->* TO FIELD-SYMBOL(<ls_dc>).
      <ls_dc> = <ls_dr>.
      put( iv_grp = 'DSDT' iv_num = CONV string( <lv_dk> ) iv_key = `` ir_rec = lr_dc ).
    ENDLOOP.
  ENDMETHOD.

  METHOD load_isj.
    IF gc_side <> 'C'.
      RETURN.
    ENDIF.
    DATA lt_jk TYPE RANGE OF kna1-kunnr.
    CLEAR lt_jk.
    LOOP AT it_num INTO DATA(lv_jn).
      IF lv_jn IS NOT INITIAL.
        APPEND VALUE #( sign = 'I' option = 'EQ' low = CONV kna1-kunnr( lv_jn ) ) TO lt_jk.
      ENDIF.
    ENDLOOP.
    IF lt_jk IS INITIAL.
      RETURN.
    ENDIF.
    DATA lr_jt TYPE REF TO data.
    FIELD-SYMBOLS <lt_jt> TYPE STANDARD TABLE.
    " Named at run time: a system without IS-JP has no such table - said,
    " not taken for "no invoice summary data".
    TRY.
        CREATE DATA lr_jt TYPE STANDARD TABLE OF (gc_isjtab).
        ASSIGN lr_jt->* TO <lt_jt>.
        SELECT * FROM (gc_isjtab)
          WHERE kunnr IN @lt_jk
          ORDER BY PRIMARY KEY
          INTO TABLE @<lt_jt>.
      CATCH cx_root INTO DATA(lx_isj).
        APPEND |Table { gc_isjtab } (invoice summary data, Japan) could not be read: { lx_isj->get_text( ) }| TO mt_err.
        RETURN.
    ENDTRY.
    LOOP AT <lt_jt> ASSIGNING FIELD-SYMBOL(<ls_jr>).
      ASSIGN COMPONENT 'KUNNR' OF STRUCTURE <ls_jr> TO FIELD-SYMBOL(<lv_jku>).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT 'BUKRS' OF STRUCTURE <ls_jr> TO FIELD-SYMBOL(<lv_jbu>).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      DATA lr_jc TYPE REF TO data.
      CLEAR lr_jc.
      CREATE DATA lr_jc LIKE <ls_jr>.
      ASSIGN lr_jc->* TO FIELD-SYMBOL(<ls_jc>).
      <ls_jc> = <ls_jr>.
      " Keyed as the company code data is (KEY_OF): the company code.
      put( iv_grp = 'ISJH' iv_num = CONV string( <lv_jku> ) iv_key = condense( CONV string( <lv_jbu> ) )
           ir_rec = lr_jc ).
    ENDLOOP.
  ENDMETHOD.

  METHOD load_ukm.
    IF gc_side <> 'C'.
      RETURN.
    ENDIF.
    DATA lt_uk TYPE RANGE OF kna1-kunnr.
    CLEAR lt_uk.
    LOOP AT it_num INTO DATA(lv_un).
      IF lv_un IS NOT INITIAL.
        APPEND VALUE #( sign = 'I' option = 'EQ' low = CONV kna1-kunnr( lv_un ) ) TO lt_uk.
      ENDIF.
    ENDLOOP.
    IF lt_uk IS INITIAL.
      RETURN.
    ENDIF.
    " Customer -> its business partner -> the partner's credit data. A
    " partner without credit data has no record: its cell stays empty.
    TYPES: BEGIN OF ty_uk,
             customer   TYPE kunnr,
             risk_class TYPE ukmbp_cms-risk_class,
           END OF ty_uk.
    DATA lt_ur TYPE STANDARD TABLE OF ty_uk WITH EMPTY KEY.
    CLEAR lt_ur.
    SELECT l~customer, c~risk_class
      FROM cvi_cust_link AS l
      INNER JOIN but000 AS b ON b~partner_guid = l~partner_guid
      INNER JOIN ukmbp_cms AS c ON c~partner = b~partner
      WHERE l~customer IN @lt_uk
      INTO TABLE @lt_ur.
    LOOP AT lt_ur INTO DATA(ls_ur).
      DATA lr_uc TYPE REF TO data.
      CLEAR lr_uc.
      CREATE DATA lr_uc TYPE ty_uk.
      ASSIGN lr_uc->* TO FIELD-SYMBOL(<ls_uc>).
      <ls_uc> = ls_ur.
      put( iv_grp = 'UKMC' iv_num = CONV string( ls_ur-customer ) iv_key = `` ir_rec = lr_uc ).
      CLEAR ls_ur.
    ENDLOOP.
  ENDMETHOD.

  METHOD records.
    LOOP AT mt_rec INTO DATA(ls_r) WHERE grp = iv_grp AND num = iv_num.
      INSERT ls_r INTO TABLE rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD rec.
    READ TABLE mt_rec INTO DATA(ls_r) WITH KEY grp = iv_grp num = iv_num key = iv_key.
    IF sy-subrc = 0.
      rr = ls_r-rec.
    ENDIF.
  ENDMETHOD.

  METHOD tdname.
    " KNA1: the number. KNB1: number + company code. KNVV: number + sales
    " area. The same for the supplier objects.
    DATA(lv_num) = iv_num.
    IF strlen( lv_num ) < 10.
      lv_num = |{ lv_num WIDTH = 10 }|.
    ENDIF.
    DATA(lv_key) = iv_key.
    REPLACE ALL OCCURRENCES OF `|` IN lv_key WITH ``.
    CASE iv_obj.
      WHEN 'KNA1' OR 'LFA1'.
        rv = lv_num.
      WHEN OTHERS.
        rv = |{ lv_num }{ lv_key }|.
    ENDCASE.
  ENDMETHOD.

  METHOD text.
    READ TABLE mt_txt INTO DATA(ls_t) WITH TABLE KEY obj = iv_obj name = iv_name id = iv_id.
    IF sy-subrc = 0.
      rv = ls_t-text.
      RETURN.
    ENDIF.
    DATA lt_line TYPE STANDARD TABLE OF tline WITH EMPTY KEY.
    CALL FUNCTION 'READ_TEXT'
      EXPORTING  id       = iv_id
                 language = p_tlang
                 name     = iv_name
                 object   = iv_obj
      TABLES     lines    = lt_line
      EXCEPTIONS OTHERS   = 1.
    IF sy-subrc = 0.
      LOOP AT lt_line INTO DATA(ls_l).
        rv = COND #( WHEN sy-tabix = 1 THEN CONV string( ls_l-tdline )
                     ELSE |{ rv }{ cl_abap_char_utilities=>newline }{ ls_l-tdline }| ).
      ENDLOOP.
    ENDIF.
    INSERT VALUE #( obj = iv_obj name = iv_name id = iv_id text = rv ) INTO TABLE mt_txt.
  ENDMETHOD.

  METHOD value.
    IF is_f-grp = 'TXTC' OR is_f-grp = 'TXTB' OR is_f-grp = 'TXTS'.
      rr = NEW string( text( iv_obj  = is_f-tdobj
                             iv_name = tdname( iv_obj = is_f-tdobj iv_num = iv_num iv_key = iv_key )
                             iv_id   = is_f-tdid ) ).
      RETURN.
    ENDIF.

    " The notes on the address and on a number are kept beside them
    " (ADRCT, ADRT): empty where the address / the number has none, no
    " value where the record has no address / no such number.
    IF ( is_f-grp = 'ADDR' AND is_f-api = 'ADR_NOTES' ) OR ( is_f-grp = 'COMM' AND is_f-api = 'COMM_NOTES' ).
      DATA(lr_base) = COND #( WHEN is_f-grp = 'ADDR' THEN rec( iv_grp = 'ADDR' iv_num = iv_num iv_key = `` )
                              ELSE rec( iv_grp = 'COMM' iv_num = iv_num iv_key = CONV string( is_f-tab ) ) ).
      IF lr_base IS NOT BOUND.
        RETURN.
      ENDIF.
      rr = lcl_val=>new_data( is_f ).
      DATA(lr_nt) = rec( iv_grp = 'NOTE' iv_num = iv_num iv_key = CONV string( is_f-tab ) ).
      IF lr_nt IS BOUND.
        ASSIGN lr_nt->* TO FIELD-SYMBOL(<ls_nt>).
        ASSIGN COMPONENT 'REMARK' OF STRUCTURE <ls_nt> TO FIELD-SYMBOL(<lv_nt>).
        IF sy-subrc = 0.
          ASSIGN rr->* TO FIELD-SYMBOL(<lv_no>).
          <lv_no> = <lv_nt>.
        ENDIF.
      ENDIF.
      RETURN.
    ENDIF.

    DATA lr_rec TYPE REF TO data.
    DATA lv_fld TYPE fieldname.
    lv_fld = is_f-fld.
    CASE is_f-grp.
      WHEN 'COMM'.
        DATA(lv_ck) = COND string( WHEN is_f-api = 'MOBILE' THEN `MOB` ELSE CONV string( is_f-tab ) ).
        lr_rec = rec( iv_grp = 'COMM' iv_num = iv_num iv_key = lv_ck ).
      WHEN OTHERS.
        " The driver's planning point (SAP DSD) has a table of its own.
        " The risk class (SAP Credit Management) too.
        lr_rec = rec( iv_grp = COND #( WHEN is_f-dsd = abap_true THEN 'DSDT'
                                       WHEN is_f-ukm = abap_true THEN 'UKMC'
                                       WHEN is_f-isj = abap_true THEN 'ISJH'
                                       ELSE is_f-grp )
                      iv_num = iv_num iv_key = iv_key ).
    ENDCASE.
    IF lr_rec IS NOT BOUND.
      RETURN.
    ENDIF.
    ASSIGN lr_rec->* TO FIELD-SYMBOL(<ls_rec>).

    rr = lcl_val=>new_data( is_f ).
    ASSIGN rr->* TO FIELD-SYMBOL(<lv_out>).

    " A partner function holds its partner in the field its partner type
    " uses (KNVP: KUNN2, LIFNR, PERNR, PARNR; WYT3: LIFN2, PERNR, PARNR).
    IF is_f-name = lcl_cat=>partner_name( ).
      " WYT3-LIFNR is the supplier itself, not a partner: not asked there.
      DATA(lt_pf) = COND string_table(
        WHEN gc_side = 'C' THEN VALUE #( ( `KUNN2` ) ( `LIFNR` ) ( `PERNR` ) ( `PARNR` ) )
        ELSE VALUE #( ( `LIFN2` ) ( `PERNR` ) ( `PARNR` ) ) ).
      LOOP AT lt_pf INTO DATA(lv_pf).
        ASSIGN COMPONENT lv_pf OF STRUCTURE <ls_rec> TO FIELD-SYMBOL(<lv_pv>).
        IF sy-subrc = 0 AND <lv_pv> IS NOT INITIAL.
          <lv_out> = <lv_pv>.
          RETURN.
        ENDIF.
      ENDLOOP.
      RETURN.
    ENDIF.

    ASSIGN COMPONENT lv_fld OF STRUCTURE <ls_rec> TO FIELD-SYMBOL(<lv_in>).
    IF sy-subrc = 0.
      <lv_out> = <lv_in>.
    ENDIF.
  ENDMETHOD.

  METHOD currency.
    CLEAR rv.
    IF is_f-curfld IS INITIAL.
      RETURN.
    ENDIF.
    IF is_f-curtab = is_f-tab.
      " The currency stands in the same record.
      DATA(lr_own) = rec( iv_grp = is_f-grp iv_num = iv_num iv_key = iv_key ).
      IF lr_own IS BOUND.
        ASSIGN lr_own->* TO FIELD-SYMBOL(<ls_own>).
        ASSIGN COMPONENT is_f-curfld OF STRUCTURE <ls_own> TO FIELD-SYMBOL(<lv_w>).
        IF sy-subrc = 0.
          rv = <lv_w>.
        ENDIF.
      ENDIF.
    ELSEIF is_f-curtab = 'T001' OR lcl_cat=>root_of( is_f-grp ) = 'COMP'.
      " The company code's currency; the company code leads the key.
      rv = lcl_val=>cc_currency( substring_before( val = |{ iv_key }\|| sub = `|` ) ).
    ENDIF.
  ENDMETHOD.

  METHOD consnumber.
    DATA(lv_ck) = COND string( WHEN is_f-api = 'MOBILE' THEN `MOB` ELSE CONV string( is_f-tab ) ).
    DATA(lr_rec) = rec( iv_grp = 'COMM' iv_num = iv_num iv_key = lv_ck ).
    IF lr_rec IS NOT BOUND.
      RETURN.
    ENDIF.
    ASSIGN lr_rec->* TO FIELD-SYMBOL(<ls_rec>).
    ASSIGN COMPONENT 'CONSNUMBER' OF STRUCTURE <ls_rec> TO FIELD-SYMBOL(<lv_c>).
    IF sy-subrc = 0.
      rv = <lv_c>.
    ENDIF.
  ENDMETHOD.

ENDCLASS.


*----------------------------------------------------------------------*
* LCL_FILE - the file on the PC: .xlsx, or text separated by tabs
*----------------------------------------------------------------------*
CLASS lcl_file DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS f4.
    CLASS-METHODS write
      IMPORTING it_head TYPE tt_cell
                it_rows TYPE tt_row
      RAISING   lcx_dl.
    CLASS-METHODS read
      EXPORTING et_head TYPE tt_cell
                et_rows TYPE tt_row
      RAISING   lcx_dl.
  PRIVATE SECTION.
    CLASS-METHODS save_bin
      IMPORTING iv_x TYPE xstring
      RAISING   lcx_dl.
    CLASS-METHODS load_bin
      RETURNING VALUE(rv) TYPE xstring
      RAISING   lcx_dl.
    CLASS-METHODS decode
      IMPORTING iv_x      TYPE xstring
      RETURNING VALUE(rv) TYPE string
      RAISING   lcx_dl.
ENDCLASS.


CLASS lcl_file IMPLEMENTATION.

  METHOD f4.
    DATA(lv_filter) = COND string( WHEN p_txt = abap_true
                                   THEN `Text, tab-separated (*.txt)|*.txt|`
                                   ELSE `Excel workbook (*.xlsx)|*.xlsx|` ).
    IF p_up = abap_true.
      DATA lt_ft TYPE filetable.
      DATA lv_rc TYPE i.
      DATA lv_ua TYPE i.
      " WINDOW_TITLE is typed STRING: a text symbol (type C) is refused there
      " with a syntax error (CCBJI, 09.12.2026) - handed over as a string.
      DATA(lv_wtitle) = CONV string( 'Select the file to upload'(021) ).
      cl_gui_frontend_services=>file_open_dialog(
        EXPORTING  window_title = lv_wtitle
                   file_filter  = lv_filter
        CHANGING   file_table   = lt_ft
                   rc           = lv_rc
                   user_action  = lv_ua
        EXCEPTIONS OTHERS       = 1 ).
      IF sy-subrc = 0 AND lv_ua = cl_gui_frontend_services=>action_ok AND lv_rc >= 1.
        DATA(lv_pick) = lt_ft[ 1 ]-filename.
        IF strlen( lv_pick ) > 255.
          MESSAGE 'That path is longer than 255 characters - move the file to a shorter path'(022)
                  TYPE 'S' DISPLAY LIKE 'E'.
        ELSE.
          p_file = lv_pick.
        ENDIF.
      ENDIF.
      RETURN.
    ENDIF.

    DATA: lv_name TYPE string,
          lv_path TYPE string,
          lv_full TYPE string.
    DATA(lv_ext) = COND string( WHEN p_txt = abap_true THEN `txt` ELSE `xlsx` ).
    DATA(lv_def) = |@@FILEBASE@@_{ sy-datum }.{ lv_ext }|.
    cl_gui_frontend_services=>file_save_dialog(
      EXPORTING  window_title      = 'Save the file'
                 default_extension = lv_ext
                 default_file_name = lv_def
                 file_filter       = lv_filter
      CHANGING   filename          = lv_name
                 path              = lv_path
                 fullpath          = lv_full
      EXCEPTIONS OTHERS            = 1 ).
    IF sy-subrc = 0 AND lv_full IS NOT INITIAL.
      IF strlen( lv_full ) > 255.
        MESSAGE 'That path is longer than 255 characters - pick a shorter folder'(023)
                TYPE 'S' DISPLAY LIKE 'E'.
      ELSE.
        p_file = lv_full.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD save_bin.
    DATA(lt_bin) = cl_bcs_convert=>xstring_to_solix( iv_x ).
    DATA(lv_len) = xstrlen( iv_x ).
    DATA(lv_file) = CONV string( p_file ).
    cl_gui_frontend_services=>gui_download(
      EXPORTING  bin_filesize = lv_len
                 filename     = lv_file
                 filetype     = 'BIN'
      CHANGING   data_tab     = lt_bin
      EXCEPTIONS OTHERS       = 1 ).
    IF sy-subrc <> 0.
      RAISE EXCEPTION NEW lcx_dl( |The file { p_file } could not be written - is it open in Excel?| ).
    ENDIF.
  ENDMETHOD.

  METHOD load_bin.
    DATA lt_bin TYPE solix_tab.
    DATA lv_len TYPE i.
    DATA(lv_file) = CONV string( p_file ).
    cl_gui_frontend_services=>gui_upload(
      EXPORTING  filename   = lv_file
                 filetype   = 'BIN'
      IMPORTING  filelength = lv_len
      CHANGING   data_tab   = lt_bin
      EXCEPTIONS OTHERS     = 1 ).
    IF sy-subrc <> 0.
      RAISE EXCEPTION NEW lcx_dl( |The file { p_file } could not be read| ).
    ENDIF.
    rv = cl_bcs_convert=>solix_to_xstring( it_solix = lt_bin iv_size = lv_len ).
  ENDMETHOD.

  METHOD decode.
    " A byte order mark says how the text is encoded. Without one, UTF-8 is
    " tried first and then Shift-JIS, the usual encoding of a Japanese
    " Windows text file.
    DATA lv_cp TYPE string.
    DATA lv_x  TYPE xstring.
    lv_x = iv_x.
    IF xstrlen( lv_x ) >= 3 AND lv_x(3) = 'EFBBBF'.
      lv_cp = `UTF-8`.
      lv_x = lv_x+3.
    ELSEIF xstrlen( lv_x ) >= 2 AND lv_x(2) = 'FFFE'.
      lv_cp = `UTF-16LE`.
      lv_x = lv_x+2.
    ELSEIF xstrlen( lv_x ) >= 2 AND lv_x(2) = 'FEFF'.
      lv_cp = `UTF-16BE`.
      lv_x = lv_x+2.
    ENDIF.
    IF lv_cp IS NOT INITIAL.
      TRY.
          rv = cl_abap_conv_codepage=>create_in( codepage = lv_cp )->convert( lv_x ).
          RETURN.
        CATCH cx_root INTO DATA(lx1).
          RAISE EXCEPTION NEW lcx_dl( |The file could not be read as { lv_cp }: { lx1->get_text( ) }| ).
      ENDTRY.
    ENDIF.
    TRY.
        rv = cl_abap_conv_codepage=>create_in( codepage = `UTF-8` )->convert( lv_x ).
      CATCH cx_root.
        TRY.
            rv = cl_abap_conv_codepage=>create_in( codepage = `Shift_JIS` )->convert( lv_x ).
          CATCH cx_root INTO DATA(lx2).
            RAISE EXCEPTION NEW lcx_dl( |The file's encoding is not recognised - save it as | &&
                                        |"Unicode Text" or UTF-8 ({ lx2->get_text( ) })| ).
        ENDTRY.
    ENDTRY.
  ENDMETHOD.

  METHOD write.
    IF p_xlsx = abap_true.
      save_bin( lcl_xlsx=>build( iv_sheet = 'Data' it_head = it_head it_row = it_rows ) ).
      RETURN.
    ENDIF.
    " Text: one line per row, cells separated by tabs. A line break inside
    " a cell - a text of several lines - is written as \n.
    DATA(lv_tab) = cl_abap_char_utilities=>horizontal_tab.
    DATA(lv_nl)  = cl_abap_char_utilities=>cr_lf.
    DATA(lv_out) = concat_lines_of( table = it_head sep = lv_tab ) && lv_nl.
    LOOP AT it_rows INTO DATA(ls_r).
      DATA lt_c TYPE tt_cell.
      lt_c = ls_r-cells.
      LOOP AT lt_c ASSIGNING FIELD-SYMBOL(<lv_c>).
        REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf IN <lv_c> WITH `\n`.
        REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>newline IN <lv_c> WITH `\n`.
        REPLACE ALL OCCURRENCES OF lv_tab IN <lv_c> WITH ` `.
      ENDLOOP.
      lv_out = lv_out && concat_lines_of( table = lt_c sep = lv_tab ) && lv_nl.
    ENDLOOP.
    DATA lv_x TYPE xstring.
    TRY.
        lv_x = cl_abap_conv_codepage=>create_out( codepage = `UTF-8` )->convert( lv_out ).
      CATCH cx_root INTO DATA(lx).
        RAISE EXCEPTION NEW lcx_dl( |The text file could not be encoded: { lx->get_text( ) }| ).
    ENDTRY.
    " The byte order mark makes Excel open the file as UTF-8.
    DATA lv_bom TYPE xstring VALUE 'EFBBBF'.
    CONCATENATE lv_bom lv_x INTO lv_x IN BYTE MODE.
    save_bin( lv_x ).
  ENDMETHOD.

  METHOD read.
    CLEAR: et_head, et_rows.
    DATA(lv_low) = to_lower( CONV string( p_file ) ).
    IF lv_low CP '*.xlsx'.
      DATA(lo_x) = NEW lcl_excel( ).
      DATA lv_sheet TYPE string.
      lo_x->read( EXPORTING iv_file    = CONV string( p_file )
                            iv_from_pc = abap_true
                            iv_sheet   = `Data`
                            iv_skip    = 1
                  IMPORTING et_head    = et_head
                            et_row     = et_rows
                            ev_sheet   = lv_sheet ).
      RETURN.
    ENDIF.

    DATA(lv_txt) = decode( load_bin( ) ).
    REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf IN lv_txt WITH cl_abap_char_utilities=>newline.
    SPLIT lv_txt AT cl_abap_char_utilities=>newline INTO TABLE DATA(lt_lines).
    LOOP AT lt_lines INTO DATA(lv_line).
      DATA(lv_no) = sy-tabix.
      SPLIT lv_line AT cl_abap_char_utilities=>horizontal_tab INTO TABLE DATA(lt_c).
      LOOP AT lt_c ASSIGNING FIELD-SYMBOL(<lv_c>).
        REPLACE ALL OCCURRENCES OF `\n` IN <lv_c> WITH cl_abap_char_utilities=>newline.
      ENDLOOP.
      IF lv_no = 1.
        et_head = lt_c.
        CONTINUE.
      ENDIF.
      " IS INITIAL takes a data object, not a built-in function.
      DATA(lv_trim) = condense( lv_line ).
      IF lv_trim IS INITIAL.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( row = lv_no cells = lt_c ) TO et_rows.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.


*----------------------------------------------------------------------*
* LCL_LOG - the result list
*----------------------------------------------------------------------*
CLASS lcl_log DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS add
      IMPORTING iv_row   TYPE i DEFAULT 0
                iv_obj   TYPE clike OPTIONAL
                iv_part  TYPE clike OPTIONAL
                iv_field TYPE clike OPTIONAL
                iv_old   TYPE clike OPTIONAL
                iv_new   TYPE clike OPTIONAL
                iv_type  TYPE ty_msgty
                iv_msg   TYPE clike.
    METHODS show
      IMPORTING iv_title TYPE clike.
  PRIVATE SECTION.
    DATA mt_log TYPE tt_log.
ENDCLASS.


CLASS lcl_log IMPLEMENTATION.

  METHOD add.
    DATA(lv_icon) = SWITCH icon_d( iv_type
                                   WHEN 'E' THEN icon_red_light
                                   WHEN 'W' THEN icon_yellow_light
                                   WHEN 'S' THEN icon_green_light
                                   ELSE icon_information ).
    APPEND VALUE #( status = lv_icon row = iv_row obj = iv_obj part = iv_part field = iv_field
                    old = iv_old new = iv_new type = iv_type msg = iv_msg ) TO mt_log.
  ENDMETHOD.

  METHOD show.
    IF mt_log IS INITIAL.
      MESSAGE 'Nothing to report'(024) TYPE 'S'.
      RETURN.
    ENDIF.
    " The ALV grid shows the first 128 characters of a cell and no more -
    " SAP's own limit, which a wider column does not lift (SAP Notes 422660,
    " 857823). A longer message lost its end: "... SAP: Customer 5000" (CCBJI,
    " M4R, 24.12.2026). It goes on in the next line(s) of the list, cut at
    " a blank, each beginning with "... ". The other columns are repeated,
    " so a filter or a sort keeps the lines of one message together.
    CONSTANTS lc_w TYPE i VALUE 120.
    DATA lt_out  TYPE tt_log.
    DATA ls_out  TYPE ty_log.
    DATA lv_rest TYPE string.
    DATA lv_head TYPE string.
    DATA lv_cut  TYPE i.
    DATA lv_sp   TYPE i.
    DATA lv_more TYPE abap_bool.
    CLEAR lt_out.
    LOOP AT mt_log INTO DATA(ls_l).
      " Nothing of the line before.
      CLEAR: ls_out, lv_rest, lv_head, lv_cut, lv_sp, lv_more.
      ls_out  = ls_l.
      lv_rest = ls_l-msg.
      WHILE strlen( lv_rest ) > lc_w.
        lv_head = substring( val = lv_rest len = lc_w ).
        " at the last blank of the width; a text without blanks (Japanese)
        " at the width itself
        lv_cut = lc_w.
        lv_sp  = find( val = lv_head sub = ` ` occ = -1 ).
        IF lv_sp > 60.
          lv_cut = lv_sp.
        ENDIF.
        lv_head    = substring( val = lv_rest len = lv_cut ).
        ls_out-msg = COND #( WHEN lv_more = abap_true THEN `... ` && lv_head ELSE lv_head ).
        APPEND ls_out TO lt_out.
        lv_rest = substring( val = lv_rest off = lv_cut ).
        SHIFT lv_rest LEFT DELETING LEADING ` `.
        lv_more = abap_true.
      ENDWHILE.
      IF lv_more = abap_false.
        APPEND ls_out TO lt_out.
      ELSEIF lv_rest IS NOT INITIAL.
        ls_out-msg = `... ` && lv_rest.
        APPEND ls_out TO lt_out.
      ENDIF.
      CLEAR: ls_out, lv_rest, lv_head, lv_cut, lv_sp, lv_more.
    ENDLOOP.
    TRY.
        cl_salv_table=>factory( IMPORTING r_salv_table = DATA(lo_alv)
                                CHANGING  t_table      = lt_out ).
        lo_alv->get_functions( )->set_all( abap_true ).
        lo_alv->get_columns( )->set_optimize( abap_true ).
        DATA(lo_cols) = lo_alv->get_columns( ).
        DATA(lt_txt) = VALUE string_table(
          ( `STATUS` ) ( CONV string( 'Status'(040) ) )        ( `ROW` )  ( CONV string( 'Row'(041) ) )
          ( `OBJ` )    ( CONV string( 'Number'(042) ) )        ( `PART` ) ( CONV string( 'Part'(013) ) )
          ( `FIELD` )  ( CONV string( 'Field'(014) ) )         ( `OLD` )  ( CONV string( 'Value in SAP'(043) ) )
          ( `NEW` )    ( CONV string( 'Value in file'(044) ) ) ( `TYPE` ) ( CONV string( 'Type'(045) ) )
          ( `MSG` )    ( CONV string( 'Message'(046) ) ) ).
        DATA lv_i TYPE i VALUE 1.
        WHILE lv_i < lines( lt_txt ).
          TRY.
              DATA(lo_c) = lo_cols->get_column( CONV lvc_fname( lt_txt[ lv_i ] ) ).
              DATA(lv_h) = lt_txt[ lv_i + 1 ].
              lo_c->set_long_text( CONV scrtext_l( lv_h ) ).
              lo_c->set_medium_text( CONV scrtext_m( lv_h ) ).
              lo_c->set_short_text( CONV scrtext_s( lv_h ) ).
            CATCH cx_salv_not_found.
              CLEAR lv_h.
          ENDTRY.
          lv_i = lv_i + 2.
        ENDWHILE.
        lo_alv->get_display_settings( )->set_list_header( CONV lvc_title( iv_title ) ).
        lo_alv->display( ).
      CATCH cx_salv_msg INTO DATA(lx).
        MESSAGE lx TYPE 'I'.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.

