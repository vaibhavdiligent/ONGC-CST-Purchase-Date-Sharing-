*----------------------------------------------------------------------*
* LCL_UL - the upload
*   1 read the file and match every heading to a field
*   2 convert and check every value, row by row
*   3 change: compare with SAP; create: take what is filled
*   4 one popup for the cells that would clear a field
*   5 build the API's structures with only what changes, and post - one
*     business partner at a time, so one bad record stops nobody else
*----------------------------------------------------------------------*
CLASS lcl_ul DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS run.
  PRIVATE SECTION.
    TYPES: BEGIN OF ty_col,
             idx TYPE i,
             fld TYPE ty_fld,
           END OF ty_col,
           tt_col TYPE STANDARD TABLE OF ty_col WITH EMPTY KEY.
    " One value going to SAP.
    TYPES: BEGIN OF ty_chg,
             row   TYPE i,
             grp   TYPE ty_grp,
             key   TYPE string,
             fld   TYPE ty_fld,
             new   TYPE REF TO data,
             oldx  TYPE string,
             newx  TYPE string,
             clear TYPE abap_bool,
             " taken from the sales area / purchasing organisation the row
             " copies from (COPY_AREA), not given by the file
             copied TYPE abap_bool,
           END OF ty_chg,
           tt_chg TYPE STANDARD TABLE OF ty_chg WITH EMPTY KEY.
    " One company code, sales area or repeating entry the record touches.
    TYPES: BEGIN OF ty_ent,
             grp  TYPE ty_grp,
             key  TYPE string,
             task TYPE c LENGTH 1,
             row  TYPE i,
           END OF ty_ent,
           tt_ent TYPE STANDARD TABLE OF ty_ent WITH EMPTY KEY.
    TYPES: BEGIN OF ty_obj,
             tag    TYPE string,
             num    TYPE string,
             row    TYPE i,
             exists TYPE abap_bool,
             err    TYPE abap_bool,
             " A company code, sales area or purchasing organisation new for
             " the record that lacks what it needs, and nothing else wrong:
             " SAP is asked - without posting - which fields it needs (PROBE).
             probe  TYPE abap_bool,
             rows   TYPE tt_row,
             chg    TYPE tt_chg,
             ent    TYPE tt_ent,
           END OF ty_obj,
           tt_obj TYPE STANDARD TABLE OF ty_obj WITH EMPTY KEY.
    " A line already placed in a table of the API structure.
    TYPES: BEGIN OF ty_line,
             key TYPE string,
             ref TYPE REF TO data,
           END OF ty_line.

    CLASS-DATA mo_log  TYPE REF TO lcl_log.
    CLASS-DATA mt_col  TYPE tt_col.
    " Fields whose column is in the file without a value in any row: the
    " column is not read, and CHECK_COLS says so where it needs it.
    CLASS-DATA mt_empty TYPE string_table.
    " Bank keys / account numbers whose leading zeros were restored, by row:
    " said once per row (ROW_KEY is asked several times for one row).
    CLASS-DATA mt_zero TYPE string_table.
    " Values of the file that differ from SAP's only by leading zeros and
    " were read as SAP's (no change): counted per column, said once at the
    " end of the run with an example.
    TYPES: BEGIN OF ty_zsame,
             name TYPE string,
             cnt  TYPE i,
             row  TYPE i,
             file TYPE string,
             sap  TYPE string,
           END OF ty_zsame.
    CLASS-DATA mt_zsame TYPE STANDARD TABLE OF ty_zsame WITH EMPTY KEY.
    " New contact persons of the file: one per row, taken out of the file
    " before its headings are read (TAKE_CONTACTS) and created after the
    " row's record is saved (ADD_CONTACTS).
    TYPES: BEGIN OF ty_cp,
             row   TYPE i,
             last  TYPE string,
             first TYPE string,
             abtnr TYPE string,
             pafkt TYPE string,
             done  TYPE abap_bool,
           END OF ty_cp.
    CLASS-DATA mt_cp    TYPE STANDARD TABLE OF ty_cp WITH EMPTY KEY.
    CLASS-DATA mv_cpgrp TYPE string.
    CLASS-DATA mv_act  TYPE i.
    " The column of the partner to be replaced (KTONR1 of the LSMW objects
    " UPD_KNVP / UPD_KNVP_3): it says which entry of the partner function
    " the row means; the new partner stands in KTONR2. 0: no such column.
    CLASS-DATA mv_old  TYPE i.
    " The column that names the sales area / purchasing organisation a new
    " one is copied from (GC_COPY, change only). 0: no such column.
    CLASS-DATA mv_copy TYPE i.
    CLASS-DATA mv_rep  TYPE ty_grp.
    CLASS-DATA mo_db   TYPE REF TO lcl_db.
    CLASS-DATA mt_line TYPE HASHED TABLE OF ty_line WITH UNIQUE KEY key.
    " The partner's bank details valid today and the next free ID - bank
    " details are the business partner's, keyed by ID (see BANK_LINE).
    CLASS-DATA mt_bk     TYPE lcl_cfg=>tt_bk.
    CLASS-DATA mv_bknext TYPE i.
    CLASS-DATA mt_bkused TYPE SORTED TABLE OF bu_bkvid WITH UNIQUE KEY table_line.
    " The parts the file touches - what is read before, and read again
    " after a save to see what SAP really took.
    CLASS-DATA mt_grp    TYPE string_table.
    " Values BUILD could not place in what goes to SAP, with the reason. A
    " record with one of these is not posted: sent without them it would be
    " reported as changed with a value missing.
    CLASS-DATA mt_skip   TYPE STANDARD TABLE OF ty_log WITH EMPTY KEY.
    " A value or an entry SAP does not show after the save.
    TYPES: BEGIN OF ty_bad,
             grp  TYPE ty_grp,
             key  TYPE string,
             name TYPE string,
             now  TYPE string,
           END OF ty_bad,
           tt_bad TYPE STANDARD TABLE OF ty_bad WITH EMPTY KEY.

    CLASS-METHODS map_cols
      IMPORTING it_head   TYPE tt_cell
                it_rows   TYPE tt_row
      RETURNING VALUE(rv) TYPE abap_bool.
    " IV_KNOWN: every heading of the file was matched to a field.
    CLASS-METHODS check_cols
      IMPORTING iv_known  TYPE abap_bool DEFAULT abap_true
      RETURNING VALUE(rv) TYPE abap_bool.
    CLASS-METHODS col_of
      IMPORTING iv_name   TYPE string
      RETURNING VALUE(rv) TYPE i.
    "! No row has a value in this column.
    CLASS-METHODS col_empty
      IMPORTING it_rows   TYPE tt_row
                iv_idx    TYPE i
      RETURNING VALUE(rv) TYPE abap_bool.
    "! The fixed values of the selection screen (S_CONST, FIELD=VALUE): each
    "! becomes a column of the file, with the value in every row - what the
    "! LSMW recording held as a constant. False: one of them cannot be used.
    CLASS-METHODS add_const
      CHANGING  ct_head   TYPE tt_cell
                ct_rows   TYPE tt_row
      RETURNING VALUE(rv) TYPE abap_bool.
    "! New contact persons (BIG_XK01_VENGEN, XD02_CRT_VISIT: NAME1_01,
    "! NAMEV_01, ABTNR_01, PAFKT_01 - no contact number): their columns are
    "! taken out of the file and kept per row. False: a contact without a
    "! last name, or contacts named by number and by name in one file.
    "! A file that names its records by business partner (column BP of
    "! the LSMW object UPD_RSK_CLS, transaction UKM_BP) and has no column
    "! of the number: each business partner is replaced by its @@WHAT1@@
    "! and the column becomes the number's. False: a business partner
    "! without one, or with several - nothing is posted then.
    CLASS-METHODS bp_column
      CHANGING  ct_head   TYPE tt_cell
                ct_rows   TYPE tt_row
      RETURNING VALUE(rv) TYPE abap_bool.
    "! Lines of one long text in columns of their own (LSMW object
    "! XD02_CCEJ_SD8: TXLINE_01, TXLINE_02 - lines 1 and 2 of the
    "! dispatcher instructions): joined into the first column, one line
    "! each, before the columns are read. The second column leaves the file.
    CLASS-METHODS join_lines
      CHANGING ct_head TYPE tt_cell
               ct_rows TYPE tt_row.
    CLASS-METHODS take_contacts
      CHANGING  ct_head   TYPE tt_cell
                ct_rows   TYPE tt_row
      RETURNING VALUE(rv) TYPE abap_bool.
    "! Creates the new contact persons of a record that is saved: each as a
    "! business partner (person) of its own, linked to the record's partner
    "! by the relationship "has contact person" (BUR001) - from which SAP
    "! writes the contact person of the customer / supplier. False: one of
    "! them could not be created.
    CLASS-METHODS add_contacts
      IMPORTING is_obj    TYPE ty_obj
                iv_num    TYPE string
                iv_obj    TYPE string
      RETURNING VALUE(rv) TYPE abap_bool.
    "! Whether the record has new contact persons in the file.
    CLASS-METHODS has_contacts
      IMPORTING is_obj    TYPE ty_obj
      RETURNING VALUE(rv) TYPE abap_bool.
    "! Several partners in one row - GPARN_01 ... GPARN_04 with their
    "! functions in PARVW_01 ... PARVW_04 (the LSMW object BIG_XK01_VEN_PU):
    "! each filled pair becomes a row of its own. False: a partner has no
    "! function, or the file names partners both ways.
    CLASS-METHODS split_partners
      CHANGING  ct_head   TYPE tt_cell
                ct_rows   TYPE tt_row
      RETURNING VALUE(rv) TYPE abap_bool.
    "! The key names no entry of this repeating part: the part's own keys
    "! that must be filled are all empty (a row without a partner function
    "! in a file that has partner function columns).
    CLASS-METHODS own_blank
      IMPORTING iv_grp    TYPE ty_grp
                iv_key    TYPE string
      RETURNING VALUE(rv) TYPE abap_bool.
    "! A partner function in a file without the counter column: the entry
    "! of the record the row means, read from the record - never assumed.
    "! IV_KEY is the key with counter 000; returned is the key to use, or
    "! one ending in GC_WHICH when the row does not say which entry.
    CLASS-METHODS part_entry
      IMPORTING is_row    TYPE ty_row
                iv_num    TYPE string
                iv_key    TYPE string
      RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS cell
      IMPORTING is_row    TYPE ty_row
                iv_idx    TYPE i
      RETURNING VALUE(rv) TYPE string.
    " The currency an amount of this row is meant in: the row's own
    " currency cell when it has one, else the record's, else the company
    " code's.
    CLASS-METHODS row_currency
      IMPORTING is_row    TYPE ty_row
                is_f      TYPE ty_fld
                iv_num    TYPE string
                iv_key    TYPE string
      RETURNING VALUE(rv) TYPE waers.
    " The key of part IV_GRP in this row, as LCL_DB files it. With IV_NUM a
    " bank account Excel shortened is matched to the record's own account.
    CLASS-METHODS row_key
      IMPORTING is_row    TYPE ty_row
                iv_grp    TYPE ty_grp
                iv_num    TYPE string OPTIONAL
      RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS gather
      IMPORTING it_rows   TYPE tt_row
      RETURNING VALUE(rt) TYPE tt_obj.
    CLASS-METHODS compare CHANGING cs_obj TYPE ty_obj.
    CLASS-METHODS add_chg
      IMPORTING is_chg TYPE ty_chg
      CHANGING  cs_obj TYPE ty_obj.
    "! A sales area / purchasing organisation that is new for the record
    "! and whose row names one to copy from (column GC_COPY): its fields
    "! and its partner functions are taken from that one, as XD01 / XK01
    "! "with reference" do. What the row gives itself stays. Nothing is
    "! copied to one the record has already, and one that is not there to
    "! copy from leaves the record with an error.
    CLASS-METHODS copy_area CHANGING cs_obj TYPE ty_obj.
    "! A sales office, sales group or delivering plant copied to a new
    "! sales area that is not assigned there (TVKBZ, TVBVK, TVKWZ): said on
    "! the row with the column to give the new value in and what is
    "! assigned, before SAP refuses the record for it ("Office ... is not
    "! defined for sales area ..." [F2 712]). Copied values only - what the
    "! file gives itself is SAP's to judge.
    CLASS-METHODS area_fit
      IMPORTING iv_row TYPE i
                iv_new TYPE string
                iv_ref TYPE string
      CHANGING  cs_obj TYPE ty_obj.
    CLASS-METHODS validate CHANGING cs_obj TYPE ty_obj.
    "! What a new record, or a company code new to a record, cannot be
    "! saved without - said here with row and column, before SAP refuses
    "! the record for it.
    CLASS-METHODS need_values CHANGING cs_obj TYPE ty_obj.
    CLASS-METHODS build
      IMPORTING is_obj  TYPE ty_obj
      EXPORTING es_ext  TYPE cvis_ei_extern
                ev_guid TYPE bu_partner_guid.
    CLASS-METHODS post
      IMPORTING is_ext    TYPE cvis_ei_extern
                is_obj    TYPE ty_obj
      RETURNING VALUE(rv) TYPE abap_bool.
    "! Asks SAP's own check which fields a company code, sales area or
    "! purchasing organisation new for the record needs, for a record that is NOT
    "! posted: VALIDATE_SINGLE only, never MAINTAIN, and what the check
    "! leaves in SAP's buffers is discarded. Each required field comes out
    "! as the column to add (SAP_MSG).
    CLASS-METHODS probe
      IMPORTING is_obj TYPE ty_obj
                iv_obj TYPE string.
    "! Partner functions copied with a sales area / purchasing organisation
    "! (COPY_AREA) whose partner SAP does not take for the new one - a
    "! customer that is not created in the new sales area ("Customer ...
    "! has not been created for sales area ..." [F2 672]), a personnel
    "! number without master record [F2 653]: the whole record was refused
    "! for them (CCBJI, M4R, 24.12.2026). SAP's own check is asked before
    "! the posting - nothing is saved by it - and a copied partner function
    "! whose partner a refusal names is left out and said on its row; the
    "! rest of the copy is posted. Copied ones only: what the file names
    "! itself is SAP's to judge, and the record is never taken away as its
    "! own partner.
    CLASS-METHODS fit_copied
      IMPORTING iv_obj TYPE string
      CHANGING  cs_obj TYPE ty_obj.
    CLASS-METHODS reset_bp.
    "! Undo what is not committed and refresh the partner's buffers.
    CLASS-METHODS discard.
    "! What SAP holds after the save, against what the file sent. "Saved"
    "! is not proof: with postprocessing active SAP saves the partner and
    "! parks the customer / supplier error (MDS_PPO2), CVI drops what is
    "! sent in the wrong place, and it derives some fields itself. Every
    "! one of these was reported as saved at Cipla before it was found -
    "! bank account not on the supplier, e-mail not on the customer,
    "! industry key unchanged (production, 11.2026).
    CLASS-METHODS verify
      IMPORTING is_obj    TYPE ty_obj
                iv_num    TYPE string
      RETURNING VALUE(rt) TYPE tt_bad.
    "! Why a number of a change file is no record here: the number of the
    "! other master record (a customer in the supplier program), a business
    "! partner whose customer / supplier has another number or is not
    "! created yet - or nothing at all.
    CLASS-METHODS why_missing
      IMPORTING iv_num    TYPE string
      RETURNING VALUE(rv) TYPE string.
    "! The file's value is SAP's value without its leading zeros: digits
    "! only, shorter, and SAP's value is zeros followed by it. What Excel
    "! leaves of 0600001 when the cell is not text.
    CLASS-METHODS zeros_only
      IMPORTING iv_file   TYPE any
                iv_sap    TYPE any
      RETURNING VALUE(rv) TYPE abap_bool.
    "! Counts a value read as SAP's (ZEROS_ONLY) for the line at the end.
    CLASS-METHODS zero_kept
      IMPORTING is_f      TYPE ty_fld
                iv_row    TYPE i
                iv_file   TYPE any
                iv_sap    TYPE any.
    "! A new value whose leading zeros SAP's own settings give back: a
    "! postal code of a country with an exact postal code length (T005),
    "! the bank control key of Japan (two digits). Empty: no rule.
    CLASS-METHODS zero_rule
      IMPORTING is_f      TYPE ty_fld
                iv_cell   TYPE string
                it_ctx    TYPE lcl_chk=>tt_ctx
      EXPORTING ev_why    TYPE string
      RETURNING VALUE(rv) TYPE string.
    "! Two values that are the same but for leading zeros and case.
    CLASS-METHODS alike
      IMPORTING iv_a      TYPE any
                iv_b      TYPE any
      RETURNING VALUE(rv) TYPE abap_bool.
    "! What a known SAP message means here and what to do about it.
    CLASS-METHODS hint
      IMPORTING is_ret    TYPE bapiret2
      RETURNING VALUE(rv) TYPE string.
    "! The address fields the business partner interface has no place for
    "! (TY_FLD-BAS: ADRC-EXTENSION1 / -EXTENSION2, which the LSMW object
    "! BIG_XK01_VENGEN filled): written to the record's address with SAP's
    "! address services once the record is saved - to the record's own
    "! address (KNA1 / LFA1-ADRNR) and to its business partner's, where
    "! that is another one. What does not arrive is said here with its
    "! reason, and found again by VERIFY.
    CLASS-METHODS addr_direct
      IMPORTING is_obj TYPE ty_obj
                iv_num TYPE string
                iv_obj TYPE string.
    "! The fields of IT_BAS the address does not hold as the file gives
    "! them, read from the database (ADRC) after the address services
    "! saved - their names, empty when all are there.
    CLASS-METHODS addr_missing
      IMPORTING iv_adr    TYPE ad_addrnum
                it_bas    TYPE tt_chg
      RETURNING VALUE(rv) TYPE string.
    "! The driver's transportation planning point of SAP Direct Store
    "! Delivery (TY_FLD-DSD, /DSD/RP_DRVTPLST-TPLST): written once the
    "! record is saved with DSD's own save function, as XD02 saves it. The
    "! cell is the driver's planning point: a new value replaces the
    "! planning points the driver has, #CLEAR removes them. What does not
    "! arrive is said here with its reason, and found again by VERIFY.
    CLASS-METHODS dsd_direct
      IMPORTING is_obj TYPE ty_obj
                iv_num TYPE string
                iv_obj TYPE string.
    "! The risk class of SAP Credit Management (TY_FLD-UKM,
    "! UKMBP_CMS-RISK_CLASS): written once the record is saved through the
    "! credit management classes, as transaction UKM_BP saves it - only for
    "! a partner that has credit data already. What does not arrive is said
    "! here with its reason, and found again by VERIFY.
    CLASS-METHODS ukm_direct
      IMPORTING is_obj TYPE ty_obj
                iv_num TYPE string
                iv_obj TYPE string.
    "! The invoice summary data of Japan (TY_FLD-ISJ, ISJPHIERARCHY): once
    "! the record is saved, the customer's rows with the file's values are
    "! handed to the BP interface's route for tables of their own
    "! (MAINTAIN_NON_CORE_VALUE -> CVIS_EI_EXTERN-EXT_APPL_DATA) and saved
    "! with a BP call of their own; then read again. SAP's checks of the BP
    "! tab apply. What does not arrive is said here with its reason.
    CLASS-METHODS isj_direct
      IMPORTING is_obj TYPE ty_obj
                iv_num TYPE string
                iv_obj TYPE string.
    "! The file of LSMW object ASG_VIR_ACC: its bank country and bank key
    "! (BANKS, BANKL) are those of the virtual account, not bank details -
    "! read as ISJPHIERARCHY-BANKS / -BANKK where the file has the virtual
    "! account and no bank account number.
    CLASS-METHODS isj_columns
      CHANGING ct_head TYPE tt_cell.
    "! The names of existing contact persons (TY_FLD-CPN, KNVK-NAME1 /
    "! KNVK-NAMEV): written once the record is saved to the contact's own
    "! business partner (a person), from which SAP writes KNVK.
    CLASS-METHODS cpn_direct
      IMPORTING is_obj TYPE ty_obj
                iv_num TYPE string
                iv_obj TYPE string.
    "! A change that is nothing but such address fields (or the driver's
    "! planning point): there is nothing to send through the business
    "! partner interface.
    CLASS-METHODS only_bas
      IMPORTING is_obj    TYPE ty_obj
      RETURNING VALUE(rv) TYPE abap_bool.
    "! Address values the business partner's address has no field for: SAP
    "! takes the address of a customer / supplier from its partner, so such
    "! a value would be posted and dropped. Each is a value BUILD cannot
    "! place (SKIP) - the record is not sent without it.
    CLASS-METHODS no_place
      IMPORTING is_obj  TYPE ty_obj
                it_lost TYPE string_table.
    "! A value BUILD cannot place: kept for RUN, which then does not post.
    CLASS-METHODS skip
      IMPORTING is_chg TYPE ty_chg
                iv_why TYPE clike.
    "! One message of SAP in the result list - under the file's own column
    "! and row where SAP names the field, with its message number and, for
    "! the ones known, what to do.
    CLASS-METHODS sap_msg
      IMPORTING is_obj   TYPE ty_obj
                iv_obj   TYPE string
                is_ret   TYPE bapiret2
                iv_field TYPE clike OPTIONAL.
    "! The field of the file a message of SAP about a required field means
    "! (CVI_API 003 "Cust.pric.procedure (KNVV-KALKS) is a required entry
    "! field", FSBP_GENERIC 008 "... field KALKS in table KNVV"): read from
    "! the message, taken only when the program has a field of that name.
    "! Initial for every other message.
    CLASS-METHODS required_field
      IMPORTING is_ret    TYPE bapiret2
      RETURNING VALUE(rs) TYPE ty_fld.

    " ---- generic access to the API structure
    CLASS-METHODS sub
      IMPORTING ir        TYPE REF TO data
                iv_path   TYPE string
      RETURNING VALUE(rr) TYPE REF TO data.
    CLASS-METHODS put
      IMPORTING ir      TYPE REF TO data
                iv_path TYPE string
                iv_val  TYPE any.
    CLASS-METHODS set_field
      IMPORTING ir_line TYPE REF TO data
                is_chg  TYPE ty_chg.
    CLASS-METHODS new_line
      IMPORTING ir_tab    TYPE REF TO data
      RETURNING VALUE(rr) TYPE REF TO data.
    " The line of a company code / sales area / repeating entry, created on
    " first use.
    CLASS-METHODS line_of
      IMPORTING ir_obj    TYPE REF TO data
                is_ent    TYPE ty_ent
      RETURNING VALUE(rr) TYPE REF TO data.
    CLASS-METHODS text_lines
      IMPORTING iv_text   TYPE string
      RETURNING VALUE(rt) TYPE tline_tab.
    " The line of a bank account on the BUSINESS PARTNER. In S/4HANA a
    " customer's or supplier's bank details come from its business partner:
    " sent on the customer / supplier (CENTRAL_DATA-BANKDETAIL) they are
    " ignored with CVI_EI 004 "Bank data is provided from the business
    " partner" - learnt at Cipla, production, 26.11.2026.
    CLASS-METHODS bank_line
      IMPORTING ir_ext    TYPE REF TO data
                is_ent    TYPE ty_ent
                iv_bkvid  TYPE clike OPTIONAL
      RETURNING VALUE(rr) TYPE REF TO data.
    " The line of an identification number or a role on the BUSINESS
    " PARTNER, created on first use - what LINE_OF is for the entries of the
    " customer / supplier.
    CLASS-METHODS bp_line
      IMPORTING ir_ext    TYPE REF TO data
                is_ent    TYPE ty_ent
      RETURNING VALUE(rr) TYPE REF TO data.
    " KNBK / LFBK field -> component of the partner's bank details.
    CLASS-METHODS bank_comp
      IMPORTING iv_api    TYPE clike
      RETURNING VALUE(rv) TYPE string.
ENDCLASS.


CLASS lcl_ul IMPLEMENTATION.

  METHOD cell.
    READ TABLE is_row-cells INTO rv INDEX iv_idx.
    IF sy-subrc <> 0.
      CLEAR rv.
    ENDIF.
  ENDMETHOD.

  METHOD row_currency.
    CLEAR rv.
    IF is_f-curfld IS INITIAL.
      RETURN.
    ENDIF.
    IF is_f-curtab = is_f-tab.
      DATA(lv_ci) = col_of( |{ is_f-curtab }-{ is_f-curfld }| ).
      IF lv_ci > 0.
        DATA(lv_cc) = to_upper( condense( cell( is_row = is_row iv_idx = lv_ci ) ) ).
        IF lv_cc IS NOT INITIAL AND lv_cc <> gc_keep AND lv_cc <> gc_wipe.
          rv = lv_cc.
          RETURN.
        ENDIF.
      ENDIF.
    ENDIF.
    IF mo_db IS BOUND.
      rv = mo_db->currency( is_f = is_f iv_num = iv_num iv_key = iv_key ).
    ENDIF.
    IF rv IS INITIAL AND ( is_f-curtab = 'T001' OR lcl_cat=>root_of( is_f-grp ) = 'COMP' ).
      rv = lcl_val=>cc_currency( substring_before( val = |{ iv_key }\|| sub = `|` ) ).
    ENDIF.
  ENDMETHOD.

  METHOD col_of.
    READ TABLE mt_col INTO DATA(ls_c) WITH KEY fld-name = iv_name.
    IF sy-subrc = 0.
      rv = ls_c-idx.
    ENDIF.
  ENDMETHOD.

  METHOD col_empty.
    rv = abap_true.
    LOOP AT it_rows INTO DATA(ls_r).
      " IS NOT INITIAL takes a data object, not a built-in function.
      DATA(lv_v) = condense( cell( is_row = ls_r iv_idx = iv_idx ) ).
      IF lv_v IS NOT INITIAL.
        rv = abap_false.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD has_contacts.
    rv = abap_false.
    LOOP AT mt_cp INTO DATA(ls_cp).
      IF line_exists( is_obj-rows[ row = ls_cp-row ] ).
        rv = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD bp_column.
    rv = abap_true.
    DATA(ls_bg)   = lcl_cat=>grp( 'CENT' ).
    DATA(lv_bkey) = |{ ls_bg-tab }-{ ls_bg-numfld }|.
    DATA: lv_bi TYPE i,
          lv_ki TYPE i.
    CLEAR: lv_bi, lv_ki.
    LOOP AT ct_head INTO DATA(lv_bh).
      DATA(lv_bu) = to_upper( condense( lv_bh ) ).
      IF lv_bu = `BP`.
        lv_bi = sy-tabix.
      ELSEIF lv_bu = lv_bkey OR lv_bu = ls_bg-numfld.
        lv_ki = sy-tabix.
      ENDIF.
      CLEAR lv_bu.
    ENDLOOP.
    IF lv_bi = 0.
      RETURN.
    ENDIF.
    DATA(lv_bw) = COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` ).
    DATA(lv_bb) = ``.
    " The file names the record itself as well: that column decides.
    IF lv_ki > 0.
      MODIFY ct_head FROM lv_bb INDEX lv_bi.
      mo_log->add( iv_type = 'I'
                   iv_msg = |Column BP ({ lcl_util=>col_letter( lv_bi ) }) is not read: the file names its | &&
                            |records by { lv_bw } number (column { lcl_util=>col_letter( lv_ki ) })| ).
      RETURN.
    ENDIF.
    LOOP AT ct_rows ASSIGNING FIELD-SYMBOL(<ls_br>).
      DATA: lv_bv  TYPE string,
            lv_bp  TYPE bu_partner,
            lt_bn  TYPE string_table,
            lt_bq  TYPE string_table.
      CLEAR: lv_bv, lv_bp, lt_bn, lt_bq.
      lv_bv = to_upper( condense( cell( is_row = <ls_br> iv_idx = lv_bi ) ) ).
      IF lv_bv IS INITIAL.
        mo_log->add( iv_row = <ls_br>-row iv_field = ct_head[ lv_bi ] iv_type = 'E'
                     iv_msg = |This row has no business partner (column { lcl_util=>col_letter( lv_bi ) }) - | &&
                              |the record cannot be found| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      IF strlen( lv_bv ) > 10.
        mo_log->add( iv_row = <ls_br>-row iv_field = ct_head[ lv_bi ] iv_new = lv_bv iv_type = 'E'
                     iv_msg = |"{ lv_bv }" is no business partner number (longer than 10 characters)| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      lv_bp = lv_bv.
      lv_bp = |{ lv_bp ALPHA = IN }|.
      APPEND CONV string( lv_bp ) TO lt_bq.
      lt_bn = lcl_cfg=>nums_of_bp( lt_bq ).
      IF lines( lt_bn ) <> 1.
        mo_log->add( iv_row = <ls_br>-row iv_field = ct_head[ lv_bi ] iv_new = lv_bv iv_type = 'E'
                     iv_msg = COND string( WHEN lt_bn IS INITIAL
                                THEN |Business partner { lv_bv } does not exist or has no { lv_bw }|
                                ELSE |Business partner { lv_bv } has { lines( lt_bn ) } { lv_bw }s - name the | &&
                                     |{ lv_bw } in a column { ls_bg-numfld } instead| ) ).
        rv = abap_false.
        CLEAR: lv_bv, lv_bp, lt_bn, lt_bq.
        CONTINUE.
      ENDIF.
      MODIFY <ls_br>-cells FROM lt_bn[ 1 ] INDEX lv_bi.
      CLEAR: lv_bv, lv_bp, lt_bn, lt_bq.
    ENDLOOP.
    IF rv = abap_false.
      RETURN.
    ENDIF.
    MODIFY ct_head FROM lv_bkey INDEX lv_bi.
    mo_log->add( iv_type = 'I'
                 iv_msg = |Column BP ({ lcl_util=>col_letter( lv_bi ) }) names business partners: each was read | &&
                          |as its { lv_bw } ({ lv_bkey })| ).
  ENDMETHOD.

  METHOD join_lines.
    IF gc_side <> 'C'.
      RETURN.
    ENDIF.
    DATA: lv_j1 TYPE i,
          lv_j2 TYPE i.
    CLEAR: lv_j1, lv_j2.
    LOOP AT ct_head INTO DATA(lv_jh).
      DATA(lv_ju) = to_upper( condense( lv_jh ) ).
      IF lv_ju = `TXLINE_01`.
        lv_j1 = sy-tabix.
      ELSEIF lv_ju = `TXLINE_02`.
        lv_j2 = sy-tabix.
      ENDIF.
      CLEAR lv_ju.
    ENDLOOP.
    " Line 1 alone is the whole text: read as it is (LSMW name).
    IF lv_j2 = 0.
      RETURN.
    ENDIF.
    DATA(lv_nl) = cl_abap_char_utilities=>newline.
    DATA(lv_jb) = ``.
    LOOP AT ct_rows ASSIGNING FIELD-SYMBOL(<ls_jr>).
      DATA: lv_l1 TYPE string,
            lv_l2 TYPE string.
      CLEAR: lv_l1, lv_l2.
      IF lv_j1 > 0.
        lv_l1 = cell( is_row = <ls_jr> iv_idx = lv_j1 ).
      ENDIF.
      lv_l2 = cell( is_row = <ls_jr> iv_idx = lv_j2 ).
      " Line 2 without line 1 keeps line 1 empty, as the LSMW wrote it.
      IF condense( lv_l2 ) <> ``.
        lv_l1 = |{ lv_l1 }{ lv_nl }{ lv_l2 }|.
      ENDIF.
      DATA(lv_jt) = COND i( WHEN lv_j1 > 0 THEN lv_j1 ELSE lv_j2 ).
      WHILE lines( <ls_jr>-cells ) < lv_jt.
        APPEND lv_jb TO <ls_jr>-cells.
      ENDWHILE.
      MODIFY <ls_jr>-cells FROM lv_l1 INDEX lv_jt.
      IF lv_j1 > 0 AND lv_j2 <= lines( <ls_jr>-cells ).
        MODIFY <ls_jr>-cells FROM lv_jb INDEX lv_j2.
      ENDIF.
      CLEAR: lv_l1, lv_l2, lv_jt.
    ENDLOOP.
    IF lv_j1 > 0.
      MODIFY ct_head FROM lv_jb INDEX lv_j2.
    ELSE.
      DATA(lv_jn) = `TXLINE_01`.
      MODIFY ct_head FROM lv_jn INDEX lv_j2.
    ENDIF.
    mo_log->add( iv_type = 'I'
                 iv_msg = |Columns TXLINE_01 and TXLINE_02 (LSMW object XD02_CCEJ_SD8) are lines 1 and 2 of one | &&
                          |text: read together as the dispatcher instructions (TEXT-KNVV-Z910)| ).
  ENDMETHOD.

  METHOD take_contacts.
    rv = abap_true.
    CLEAR: mt_cp, mv_cpgrp.
    " ---- the columns of a contact person
    DATA: lv_cl    TYPE i,
          lv_cf    TYPE i,
          lv_ca    TYPE i,
          lv_cp    TYPE i,
          lv_pn    TYPE i,
          lv_parnr TYPE abap_bool.
    CLEAR: lv_cl, lv_cf, lv_ca, lv_cp, lv_pn, lv_parnr.
    LOOP AT ct_head INTO DATA(lv_h).
      DATA(lv_i) = sy-tabix.
      DATA(lv_u) = to_upper( condense( lv_h ) ).
      IF lv_u IS INITIAL OR lv_u = gc_action.
        CONTINUE.
      ENDIF.
      " The name of the contact person: no field of the customer / supplier
      " interface - it is the name of a business partner of its own.
      IF lv_u = `KNVK-NAME1` OR lv_u = `NAME1_01`.
        lv_cl = lv_i.
        CONTINUE.
      ENDIF.
      IF lv_u = `KNVK-NAMEV` OR lv_u = `NAMEV_01` OR lv_u = `NAMEV`.
        lv_cf = lv_i.
        CONTINUE.
      ENDIF.
      DATA ls_hf   TYPE ty_fld.
      DATA lv_herr TYPE string.
      CLEAR: ls_hf, lv_herr.
      lcl_cat=>resolve( EXPORTING iv_head = lv_u IMPORTING es_fld = ls_hf ev_err = lv_herr ).
      CASE ls_hf-name.
        WHEN `KNVK-ABTNR`.
          lv_ca = lv_i.
        WHEN `KNVK-PAFKT`.
          lv_cp = lv_i.
        WHEN `KNVK-PARNR`.
          lv_pn = lv_i.
          IF col_empty( it_rows = ct_rows iv_idx = lv_i ) = abap_false.
            lv_parnr = abap_true.
          ENDIF.
      ENDCASE.
    ENDLOOP.
    " Contact persons named by their number (a file downloaded for a
    " change): the name columns are the names of these contacts - changed
    " on their business partners after the save (LCL_UL=>CPN_DIRECT, since
    " 14.12.2026; refused before). A row with a name and no number would be
    " a new contact person: not in such a file.
    IF lv_parnr = abap_true.
      LOOP AT ct_rows INTO DATA(ls_pr).
        DATA(lv_pnr) = condense( cell( is_row = ls_pr iv_idx = lv_pn ) ).
        IF lv_pnr IS NOT INITIAL.
          CONTINUE.
        ENDIF.
        DATA(lv_pnm) = COND string( WHEN lv_cl > 0 THEN condense( cell( is_row = ls_pr iv_idx = lv_cl ) ) ).
        IF lv_pnm IS INITIAL AND lv_cf > 0.
          lv_pnm = condense( cell( is_row = ls_pr iv_idx = lv_cf ) ).
        ENDIF.
        IF lv_pnm IS NOT INITIAL.
          mo_log->add( iv_row = ls_pr-row iv_field = ct_head[ lv_pn ] iv_type = 'E'
                       iv_msg = |This row names a contact person ({ lv_pnm }) without a contact number, in a file | &&
                                |that names contact persons by their number (column { lcl_util=>col_letter( lv_pn ) }) | &&
                                |- a new contact person has no number yet: put new contact persons in a file of | &&
                                |their own| ).
          rv = abap_false.
        ENDIF.
        CLEAR: lv_pnm, lv_pnr.
      ENDLOOP.
      RETURN.
    ENDIF.
    " No last name in any row: the file has no new contact person.
    IF lv_cl = 0.
      RETURN.
    ENDIF.
    IF col_empty( it_rows = ct_rows iv_idx = lv_cl ) = abap_true.
      RETURN.
    ENDIF.
    " ---- the grouping of the new partners, if the screen gives one
    " (CONTACT_GROUPING=0002); without it SAP takes its standard grouping
    " for internal numbers.
    LOOP AT s_const INTO DATA(ls_sc).
      DATA(lv_cst) = condense( CONV string( ls_sc-low ) ).
      IF to_upper( condense( substring_before( val = lv_cst sub = `=` ) ) ) = `CONTACT_GROUPING`.
        mv_cpgrp = to_upper( condense( substring_after( val = lv_cst sub = `=` ) ) ).
      ENDIF.
    ENDLOOP.
    " ---- one contact person per row; its columns leave the file
    DATA(lv_blank) = ``.
    DATA(lt_cols) = VALUE int4_table( ( lv_cl ) ( lv_cf ) ( lv_ca ) ( lv_cp ) ).
    LOOP AT ct_rows ASSIGNING FIELD-SYMBOL(<ls_r>).
      DATA ls_cp TYPE ty_cp.
      CLEAR ls_cp.
      ls_cp-row  = <ls_r>-row.
      ls_cp-last = condense( cell( is_row = <ls_r> iv_idx = lv_cl ) ).
      IF lv_cf > 0.
        ls_cp-first = condense( cell( is_row = <ls_r> iv_idx = lv_cf ) ).
      ENDIF.
      IF lv_ca > 0.
        ls_cp-abtnr = to_upper( condense( cell( is_row = <ls_r> iv_idx = lv_ca ) ) ).
        " a code Excel shortened: 1 for 0001
        IF ls_cp-abtnr IS NOT INITIAL AND ls_cp-abtnr CO '0123456789' AND strlen( ls_cp-abtnr ) < 4.
          ls_cp-abtnr = |{ ls_cp-abtnr WIDTH = 4 ALIGN = RIGHT PAD = '0' }|.
        ENDIF.
      ENDIF.
      IF lv_cp > 0.
        ls_cp-pafkt = to_upper( condense( cell( is_row = <ls_r> iv_idx = lv_cp ) ) ).
        IF ls_cp-pafkt IS NOT INITIAL AND ls_cp-pafkt CO '0123456789' AND strlen( ls_cp-pafkt ) < 2.
          ls_cp-pafkt = |{ ls_cp-pafkt WIDTH = 2 ALIGN = RIGHT PAD = '0' }|.
        ENDIF.
      ENDIF.
      IF ls_cp-last IS NOT INITIAL.
        APPEND ls_cp TO mt_cp.
      ELSEIF ls_cp-first IS NOT INITIAL OR ls_cp-abtnr IS NOT INITIAL OR ls_cp-pafkt IS NOT INITIAL.
        mo_log->add( iv_row = <ls_r>-row iv_field = ct_head[ lv_cl ] iv_type = 'E'
                     iv_msg = |This row has data of a contact person but no last name (column | &&
                              |{ lcl_util=>col_letter( lv_cl ) }) - a contact person is a business partner of its | &&
                              |own and needs one| ).
        rv = abap_false.
      ENDIF.
      LOOP AT lt_cols INTO DATA(lv_col).
        IF lv_col > 0 AND lv_col <= lines( <ls_r>-cells ).
          MODIFY <ls_r>-cells FROM lv_blank INDEX lv_col.
        ENDIF.
      ENDLOOP.
    ENDLOOP.
    IF rv = abap_false.
      CLEAR mt_cp.
      RETURN.
    ENDIF.
    LOOP AT lt_cols INTO lv_col.
      IF lv_col > 0.
        MODIFY ct_head FROM lv_blank INDEX lv_col.
      ENDIF.
    ENDLOOP.
    DATA(lv_whose) = COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` ).
    mo_log->add( iv_type = 'I'
                 iv_msg = |{ lines( mt_cp ) } new contact person(s) in the file: each is created as a business | &&
                          |partner (person) and linked to its { lv_whose } as contact person, after the record | &&
                          |itself is saved| ).
  ENDMETHOD.

  METHOD add_contacts.
    rv = abap_true.
    DATA(lv_part) = lcl_cat=>grp( 'CONT' )-text.
    DATA(lv_side) = COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` ).
    " The contact persons of this record the run has dealt with: a person
    " repeated on the record's further rows is one person.
    DATA lt_seen TYPE string_table.
    CLEAR lt_seen.
    LOOP AT mt_cp ASSIGNING FIELD-SYMBOL(<ls_cp>).
      IF NOT line_exists( is_obj-rows[ row = <ls_cp>-row ] ).
        CONTINUE.
      ENDIF.
      <ls_cp>-done = abap_true.
      DATA(lv_who) = COND string( WHEN <ls_cp>-first IS NOT INITIAL THEN |{ <ls_cp>-last }, { <ls_cp>-first }|
                                  ELSE <ls_cp>-last ).
      DATA(lv_same) = to_upper( |{ <ls_cp>-last }\|{ <ls_cp>-first }| ).
      IF line_exists( lt_seen[ table_line = lv_same ] ).
        CONTINUE.
      ENDIF.
      APPEND lv_same TO lt_seen.
      " One contact person that breaks stops nobody else: whatever goes wrong
      " is caught, said, and what is not saved is discarded.
      TRY.
        " ---- a contact person of this name the record has already: a file
        " uploaded twice must not create it twice
        DATA lv_last  TYPE knvk-name1.
        DATA lv_first TYPE knvk-namev.
        DATA lv_have  TYPE knvk-parnr.
        DATA lv_n     TYPE @@NUMTYPE@@.
        CLEAR: lv_last, lv_first, lv_have, lv_n.
        lv_last  = <ls_cp>-last.
        lv_first = <ls_cp>-first.
        lv_n     = iv_num.
        IF lv_n IS NOT INITIAL.
          SELECT SINGLE parnr FROM knvk
            WHERE @@NUMTYPE@@ = @lv_n AND name1 = @lv_last AND namev = @lv_first
            INTO @lv_have.
          IF sy-subrc = 0 AND lv_have IS NOT INITIAL.
            DATA(lv_old) = CONV string( lv_have ).
            SHIFT lv_old LEFT DELETING LEADING '0'.
            mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'I'
                         iv_msg = |Contact person { lv_who } exists already (contact { lv_old }) - | &&
                                  |not created again| ).
            CONTINUE.
          ENDIF.
        ENDIF.
        IF p_test = abap_true.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'I'
                       iv_msg = |Contact person { lv_who } would be created as a business partner and linked | &&
                                |(test run)| ).
          CONTINUE.
        ENDIF.
        DATA lv_orgbp  TYPE bu_partner.
        DATA lv_orggd  TYPE bu_partner_guid.
        CLEAR: lv_orgbp, lv_orggd.
        IF lv_n IS NOT INITIAL.
          lv_orgbp = lcl_cfg=>bp_of( lv_n ).
          lv_orggd = lcl_cfg=>guid_of( lv_n ).
        ENDIF.
        IF lv_orgbp IS INITIAL OR lv_orggd IS INITIAL.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = |Contact person { lv_who } was NOT created - the record has no business partner | &&
                                |to link it to| ).
          rv = abap_false.
          CONTINUE.
        ENDIF.
        " The messages of the two savings are logged with the contact's row;
        " EXISTS keeps POST from asking for a customer / supplier of the
        " person.
        DATA ls_po TYPE ty_obj.
        CLEAR ls_po.
        ls_po-tag    = is_obj-tag.
        ls_po-num    = iv_num.
        ls_po-row    = <ls_cp>-row.
        ls_po-exists = abap_true.

        " ---- 1. the person: a business partner of its own
        DATA ls_p  TYPE cvis_ei_extern.
        DATA lv_pg TYPE bu_partner_guid.
        CLEAR: ls_p, lv_pg.
        TRY.
            lv_pg = cl_system_uuid=>if_system_uuid_static~create_uuid_x16( ).
          CATCH cx_uuid_error.
            CLEAR lv_pg.
        ENDTRY.
        IF lv_pg IS INITIAL.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = |Contact person { lv_who } was NOT created - no GUID could be generated| ).
          rv = abap_false.
          CONTINUE.
        ENDIF.
        DATA lr_p TYPE REF TO data.
        CLEAR lr_p.
        GET REFERENCE OF ls_p INTO lr_p.
        put( ir = lr_p iv_path = `PARTNER-HEADER-OBJECT_TASK`                  iv_val = gc_ins ).
        put( ir = lr_p iv_path = `PARTNER-HEADER-OBJECT_INSTANCE-BPARTNERGUID` iv_val = lv_pg ).
        put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATA-BP_CONTROL-CATEGORY` iv_val = gc_person ).
        IF mv_cpgrp IS NOT INITIAL.
          put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATA-BP_CONTROL-GROUPING` iv_val = mv_cpgrp ).
        ENDIF.
        put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATA-BP_PERSON-LASTNAME`  iv_val = <ls_cp>-last ).
        put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATAX-BP_PERSON-LASTNAME` iv_val = abap_true ).
        IF <ls_cp>-first IS NOT INITIAL.
          put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATA-BP_PERSON-FIRSTNAME`  iv_val = <ls_cp>-first ).
          put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATAX-BP_PERSON-FIRSTNAME` iv_val = abap_true ).
        ENDIF.
        APPEND VALUE bus_ei_bupa_roles( task = gc_ins data_key = gc_cprole ) TO ls_p-partner-central_data-role-roles.
        IF post( is_ext = ls_p is_obj = ls_po ) = abap_false.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = |Contact person { lv_who } was NOT created - SAP refused its business partner for | &&
                                |the reason(s) above (lines starting "SAP:")| ).
          rv = abap_false.
          CONTINUE.
        ENDIF.
        DATA(lv_pbp) = lcl_cfg=>bp_by_guid( lv_pg ).
        IF lv_pbp IS INITIAL.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = |Contact person { lv_who } was NOT created - SAP shows no business partner for it | &&
                                |after the save| ).
          rv = abap_false.
          CONTINUE.
        ENDIF.

        " ---- 2. the relationship "has contact person" (BUR001) between the
        " record's partner and the person. The relationship part of SAP's
        " interface is reached by its component names at run time: a name
        " this release does not have is said in the log, not a syntax error.
        DATA ls_x TYPE cvis_ei_extern.
        CLEAR ls_x.
        DATA lr_x TYPE REF TO data.
        CLEAR lr_x.
        GET REFERENCE OF ls_x INTO lr_x.
        put( ir = lr_x iv_path = `PARTNER-HEADER-OBJECT_TASK`                  iv_val = gc_upd ).
        put( ir = lr_x iv_path = `PARTNER-HEADER-OBJECT_INSTANCE-BPARTNER`     iv_val = lv_orgbp ).
        put( ir = lr_x iv_path = `PARTNER-HEADER-OBJECT_INSTANCE-BPARTNERGUID` iv_val = lv_orggd ).
        DATA lr_rel TYPE REF TO data.
        CLEAR lr_rel.
        DATA(lr_rels) = sub( ir = lr_x iv_path = `PARTNER_RELATION` ).
        IF lr_rels IS BOUND.
          lr_rel = new_line( lr_rels ).
        ENDIF.
        IF lr_rel IS NOT BOUND
           OR sub( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-PARTNER1-BPARTNER` ) IS NOT BOUND
           OR sub( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-PARTNER2-BPARTNER` ) IS NOT BOUND
           OR sub( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-RELAT_CATEGORY` ) IS NOT BOUND
           OR sub( ir = lr_rel iv_path = `HEADER-OBJECT_TASK` ) IS NOT BOUND.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = |Business partner { lv_pbp ALPHA = OUT } ({ lv_who }) was created, but SAP's | &&
                                |interface has no place for the relationship here - link it in BP (relationship | &&
                                |"has contact person")| ).
          rv = abap_false.
          CONTINUE.
        ENDIF.
        put( ir = lr_rel iv_path = `HEADER-OBJECT_TASK`                              iv_val = gc_ins ).
        put( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-PARTNER1-BPARTNER`        iv_val = lv_orgbp ).
        put( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-PARTNER1-BPARTNERGUID`    iv_val = lv_orggd ).
        put( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-PARTNER2-BPARTNER`        iv_val = lv_pbp ).
        put( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-PARTNER2-BPARTNERGUID`    iv_val = lv_pg ).
        put( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-RELAT_CATEGORY`           iv_val = gc_cprel ).
        put( ir = lr_rel iv_path = `HEADER-OBJECT_INSTANCE-DATE_TO`                  iv_val = gc_forever ).
        put( ir = lr_rel iv_path = `CENTRAL_DATA-MAIN-TASK`                          iv_val = gc_ins ).
        put( ir = lr_rel iv_path = `CENTRAL_DATA-MAIN-DATA-DATE_FROM`                iv_val = sy-datum ).
        put( ir = lr_rel iv_path = `CENTRAL_DATA-MAIN-DATAX-DATE_FROM`               iv_val = abap_true ).
        " Department and function: the business partner's codes. CCBJI's CVI
        " assignment maps them 1:1 to the customer's / supplier's (CVIC_CP1_LINK,
        " CVIC_CP2_LINK, 09.12.2026), so the file's code is the partner's.
        DATA lt_attr TYPE string_table.
        CLEAR lt_attr.
        IF <ls_cp>-abtnr IS NOT INITIAL.
          APPEND |DEPARTMENT={ <ls_cp>-abtnr }| TO lt_attr.
        ENDIF.
        IF <ls_cp>-pafkt IS NOT INITIAL.
          APPEND |FUNCTION={ <ls_cp>-pafkt }| TO lt_attr.
        ENDIF.
        LOOP AT lt_attr INTO DATA(lv_attr).
          SPLIT lv_attr AT `=` INTO DATA(lv_an) DATA(lv_av).
          IF sub( ir = lr_rel iv_path = |CENTRAL_DATA-CONTACT-CENTRAL_DATA-DATA-{ lv_an }| ) IS NOT BOUND
             OR sub( ir = lr_rel iv_path = |CENTRAL_DATA-CONTACT-CENTRAL_DATA-DATAX-{ lv_an }| ) IS NOT BOUND.
            mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_av iv_type = 'W'
                         iv_msg = |{ to_lower( lv_an ) } { lv_av } of contact person { lv_who } was not set - SAP's | &&
                                  |interface has no place for it here| ).
            CONTINUE.
          ENDIF.
          put( ir = lr_rel iv_path = |CENTRAL_DATA-CONTACT-CENTRAL_DATA-DATA-{ lv_an }|  iv_val = lv_av ).
          put( ir = lr_rel iv_path = |CENTRAL_DATA-CONTACT-CENTRAL_DATA-DATAX-{ lv_an }| iv_val = abap_true ).
        ENDLOOP.
        IF post( is_ext = ls_x is_obj = ls_po ) = abap_false.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = |Business partner { lv_pbp ALPHA = OUT } ({ lv_who }) was created, but could NOT be | &&
                                |linked as contact person - see the reason(s) above; link it in BP (relationship | &&
                                |"has contact person") or delete it| ).
          rv = abap_false.
          CONTINUE.
        ENDIF.
        " ---- 3. what the customer / supplier shows now
        CLEAR lv_have.
        SELECT SINGLE parnr FROM knvk
          WHERE @@NUMTYPE@@ = @lv_n AND name1 = @lv_last AND namev = @lv_first
          INTO @lv_have.
        IF sy-subrc <> 0 OR lv_have IS INITIAL.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'W'
                       iv_msg = |Business partner { lv_pbp ALPHA = OUT } ({ lv_who }) was created and linked, but the | &&
                                |{ lv_side } shows no contact person of that name - check the relationship in BP | &&
                                |and MDS_PPO2| ).
          rv = abap_false.
        ELSE.
          DATA(lv_cno) = CONV string( lv_have ).
          SHIFT lv_cno LEFT DELETING LEADING '0'.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'S'
                       iv_msg = |Contact person { lv_who } created: business partner { lv_pbp ALPHA = OUT }, | &&
                                |contact { lv_cno }| ).
        ENDIF.
        CATCH cx_root INTO DATA(lx_cp).
          discard( ).
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = |Unexpected error while contact person { lv_who } was created: { lx_cp->get_text( ) } | &&
                                |- check in BP whether a business partner of that name was saved| ).
          rv = abap_false.
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.

  METHOD split_partners.
    rv = abap_true.
    " Both programs: the supplier's LSMW files have these columns, and the
    " customer download writes them for the mandatory partner functions of
    " a sales area (24.12.2026). Until then supplier only.
    " ---- the numbered columns: partner GPARN_nn, its function PARVW_nn
    TYPES: BEGIN OF ty_set,
             nn   TYPE string,
             cpar TYPE i,
             cfun TYPE i,
             fix  TYPE string,
           END OF ty_set.
    DATA lt_set TYPE SORTED TABLE OF ty_set WITH UNIQUE KEY nn.
    DATA ls_set TYPE ty_set.
    DATA lv_any TYPE abap_bool.
    CLEAR: lt_set, lv_any.
    LOOP AT ct_head INTO DATA(lv_h).
      DATA(lv_i) = sy-tabix.
      DATA(lv_u) = to_upper( condense( lv_h ) ).
      IF strlen( lv_u ) <> 8 OR NOT ( lv_u(6) = 'GPARN_' OR lv_u(6) = 'PARVW_' ) OR lv_u+6(2) CN '0123456789'.
        CONTINUE.
      ENDIF.
      CLEAR ls_set.
      READ TABLE lt_set INTO ls_set WITH TABLE KEY nn = lv_u+6(2).
      IF sy-subrc <> 0.
        CLEAR ls_set.
        ls_set-nn = lv_u+6(2).
        INSERT ls_set INTO TABLE lt_set.
      ENDIF.
      IF lv_u(6) = 'GPARN_'.
        ls_set-cpar = lv_i.
        IF col_empty( it_rows = ct_rows iv_idx = lv_i ) = abap_false.
          lv_any = abap_true.
        ENDIF.
      ELSE.
        ls_set-cfun = lv_i.
      ENDIF.
      MODIFY TABLE lt_set FROM ls_set.
    ENDLOOP.
    " No partner in any row: nothing to do - the columns are empty, or
    " screen-control columns as before.
    IF lv_any = abap_false.
      RETURN.
    ENDIF.
    " ---- the function as a fixed value of the selection screen
    " (PARVW_01=<function>): the LSMW recording held it as a constant.
    LOOP AT s_const INTO DATA(ls_sc).
      DATA(lv_cl) = condense( CONV string( ls_sc-low ) ).
      DATA(lv_cn) = to_upper( condense( substring_before( val = lv_cl sub = `=` ) ) ).
      IF strlen( lv_cn ) <> 8 OR lv_cn(6) <> 'PARVW_' OR lv_cn+6(2) CN '0123456789'.
        CONTINUE.
      ENDIF.
      CLEAR ls_set.
      READ TABLE lt_set INTO ls_set WITH TABLE KEY nn = lv_cn+6(2).
      IF sy-subrc <> 0.
        CONTINUE.                                " no partner column of that number
      ENDIF.
      ls_set-fix = to_upper( condense( substring_after( val = lv_cl sub = `=` ) ) ).
      MODIFY TABLE lt_set FROM ls_set.
    ENDLOOP.
    " ---- not next to partner function columns of the program's own layout
    DATA(lv_pvn) = |{ lcl_cat=>grp( 'PART' )-tab }-PARVW|.
    LOOP AT ct_head INTO lv_h.
      lv_i = sy-tabix.
      DATA(lv_hu) = to_upper( condense( lv_h ) ).
      IF lv_hu IS INITIAL OR lv_hu = gc_action.
        CONTINUE.
      ENDIF.
      DATA ls_hf   TYPE ty_fld.
      DATA lv_herr TYPE string.
      CLEAR: ls_hf, lv_herr.
      lcl_cat=>resolve( EXPORTING iv_head = lv_hu IMPORTING es_fld = ls_hf ev_err = lv_herr ).
      IF ( ls_hf-name = lv_pvn OR ls_hf-name = lcl_cat=>partner_name( ) )
         AND col_empty( it_rows = ct_rows iv_idx = lv_i ) = abap_false.
        mo_log->add( iv_field = lv_h iv_type = 'E'
                     iv_msg = |The file names partners in numbered columns (GPARN_01 ...) and in column | &&
                              |{ lcl_util=>col_letter( lv_i ) } "{ lv_h }" - use one of the two layouts| ).
        rv = abap_false.
      ENDIF.
    ENDLOOP.
    IF rv = abap_false.
      RETURN.
    ENDIF.
    " ---- one row per partner: the other columns repeated, the numbered
    " ones taken out, function and partner as two new columns
    DATA(lv_w) = lines( ct_head ).
    DATA(lv_blank) = ``.
    DATA lt_new TYPE tt_row.
    DATA lv_cnt TYPE i.
    CLEAR: lt_new, lv_cnt.
    LOOP AT ct_rows INTO DATA(ls_r).
      DATA ls_base TYPE ty_row.
      CLEAR ls_base.
      ls_base = ls_r.
      WHILE lines( ls_base-cells ) < lv_w.
        APPEND `` TO ls_base-cells.
      ENDWHILE.
      LOOP AT lt_set INTO ls_set.
        IF ls_set-cpar > 0.
          MODIFY ls_base-cells FROM lv_blank INDEX ls_set-cpar.
        ENDIF.
        IF ls_set-cfun > 0.
          MODIFY ls_base-cells FROM lv_blank INDEX ls_set-cfun.
        ENDIF.
      ENDLOOP.
      DATA lv_rows TYPE i.
      CLEAR lv_rows.
      LOOP AT lt_set INTO ls_set WHERE cpar > 0.
        DATA(lv_par) = condense( cell( is_row = ls_r iv_idx = ls_set-cpar ) ).
        IF lv_par IS INITIAL.
          CONTINUE.
        ENDIF.
        DATA lv_fun TYPE string.
        CLEAR lv_fun.
        IF ls_set-cfun > 0.
          lv_fun = condense( cell( is_row = ls_r iv_idx = ls_set-cfun ) ).
        ENDIF.
        IF lv_fun IS INITIAL.
          lv_fun = ls_set-fix.
        ENDIF.
        IF lv_fun IS INITIAL.
          mo_log->add( iv_row = ls_r-row iv_field = |GPARN_{ ls_set-nn }| iv_new = lv_par iv_type = 'E'
                       iv_msg = |Partner { lv_par } has no partner function: fill column PARVW_{ ls_set-nn }, | &&
                                |or give it as a fixed value on the selection screen (PARVW_{ ls_set-nn }=<function>) | &&
                                |- the LSMW recording held the function as a constant| ).
          rv = abap_false.
          CONTINUE.
        ENDIF.
        DATA ls_out TYPE ty_row.
        CLEAR ls_out.
        ls_out = ls_base.
        APPEND lv_fun TO ls_out-cells.
        APPEND lv_par TO ls_out-cells.
        APPEND ls_out TO lt_new.
        lv_rows = lv_rows + 1.
        lv_cnt  = lv_cnt + 1.
      ENDLOOP.
      IF lv_rows = 0.
        " a row without a partner: once, as it is
        APPEND `` TO ls_base-cells.
        APPEND `` TO ls_base-cells.
        APPEND ls_base TO lt_new.
      ENDIF.
    ENDLOOP.
    IF rv = abap_false.
      RETURN.
    ENDIF.
    LOOP AT lt_set INTO ls_set.
      IF ls_set-cpar > 0.
        MODIFY ct_head FROM lv_blank INDEX ls_set-cpar.
      ENDIF.
      IF ls_set-cfun > 0.
        MODIFY ct_head FROM lv_blank INDEX ls_set-cfun.
      ENDIF.
    ENDLOOP.
    APPEND lv_pvn TO ct_head.
    APPEND lcl_cat=>partner_name( ) TO ct_head.
    ct_rows = lt_new.
    mo_log->add( iv_type = 'I'
                 iv_msg = |Partners in numbered columns (GPARN_01 ...): { lv_cnt } partner(s) read, each as an | &&
                          |entry of its own ({ lv_pvn }, { lcl_cat=>partner_name( ) })| ).
  ENDMETHOD.

  METHOD add_const.
    rv = abap_true.
    LOOP AT s_const INTO DATA(ls_sc).
      DATA(lv_line) = condense( CONV string( ls_sc-low ) ).
      IF lv_line IS INITIAL.
        CONTINUE.
      ENDIF.
      " The function of a numbered partner column (PARVW_01=...) is taken
      " by SPLIT_PARTNERS - it is no column of its own.
      DATA(lv_pn) = to_upper( condense( substring_before( val = lv_line sub = `=` ) ) ).
      IF gc_side = 'V' AND strlen( lv_pn ) = 8 AND lv_pn CP 'PARVW_++' AND lv_pn+6(2) CO '0123456789'.
        CONTINUE.
      ENDIF.
      " The grouping of new contact persons is taken by TAKE_CONTACTS.
      IF lv_pn = `CONTACT_GROUPING`.
        CONTINUE.
      ENDIF.
      DATA lv_name TYPE string.
      DATA lv_val  TYPE string.
      CLEAR: lv_name, lv_val.
      IF lv_line CS '='.
        lv_name = to_upper( condense( substring_before( val = lv_line sub = `=` ) ) ).
        lv_val  = condense( substring_after( val = lv_line sub = `=` ) ).
      ENDIF.
      IF lv_name IS INITIAL OR lv_val IS INITIAL.
        mo_log->add( iv_field = lv_line iv_type = 'E'
                     iv_msg = |Fixed value "{ lv_line }" is not FIELD=VALUE - write it like | &&
                              |{ COND string( WHEN gc_side = 'C' THEN `KNVV-VTWEG=10` ELSE `LFM1-EKORG=1000` ) }| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      " ---- the field it stands for
      DATA ls_cf   TYPE ty_fld.
      DATA lv_cerr TYPE string.
      DATA lv_fname TYPE string.
      CLEAR: ls_cf, lv_cerr, lv_fname.
      IF lv_name = gc_action.
        lv_fname = gc_action.
      ELSE.
        lcl_cat=>resolve( EXPORTING iv_head = lv_name IMPORTING es_fld = ls_cf ev_err = lv_cerr ).
        lv_fname = ls_cf-name.
      ENDIF.
      IF lv_fname IS INITIAL.
        mo_log->add( iv_field = lv_name iv_type = 'E'
                     iv_msg = |Fixed value "{ lv_line }": { COND string( WHEN lv_cerr IS NOT INITIAL THEN lv_cerr
                              ELSE |{ lv_name } is not a field this program knows| ) } - name the field TABLE-FIELD| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      " ---- not next to a column of the file for the same field
      DATA(lv_dup) = ``.
      LOOP AT ct_head INTO DATA(lv_h).
        DATA(lv_hi) = sy-tabix.
        DATA(lv_hu) = to_upper( condense( lv_h ) ).
        IF lv_hu IS INITIAL.
          CONTINUE.
        ENDIF.
        DATA ls_hf    TYPE ty_fld.
        DATA lv_herr  TYPE string.
        DATA lv_hname TYPE string.
        CLEAR: ls_hf, lv_herr, lv_hname.
        IF lv_hu = gc_action.
          lv_hname = gc_action.
        ELSE.
          lcl_cat=>resolve( EXPORTING iv_head = lv_hu IMPORTING es_fld = ls_hf ev_err = lv_herr ).
          lv_hname = ls_hf-name.
        ENDIF.
        IF lv_hname <> lv_fname.
          CONTINUE.
        ENDIF.
        " A column without a value in any row is ignored anyway.
        IF col_empty( it_rows = ct_rows iv_idx = lv_hi ) = abap_true.
          CONTINUE.
        ENDIF.
        lv_dup = lv_h.
        EXIT.
      ENDLOOP.
      IF lv_dup IS NOT INITIAL.
        mo_log->add( iv_field = lv_fname iv_type = 'E'
                     iv_msg = |Fixed value "{ lv_line }": the file has the column "{ lv_dup }" for { lv_fname } | &&
                              |already - remove the fixed value or the column| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      " ---- one more column, the value in every row
      APPEND lv_fname TO ct_head.
      DATA(lv_idx) = lines( ct_head ).
      LOOP AT ct_rows ASSIGNING FIELD-SYMBOL(<ls_cr>).
        WHILE lines( <ls_cr>-cells ) < lv_idx - 1.
          APPEND `` TO <ls_cr>-cells.
        ENDWHILE.
        INSERT lv_val INTO <ls_cr>-cells INDEX lv_idx.
      ENDLOOP.
      mo_log->add( iv_field = lv_fname iv_new = lv_val iv_type = 'I'
                   iv_msg = |Fixed value of the selection screen: every row is read with { lv_fname } = { lv_val }| ).
    ENDLOOP.
  ENDMETHOD.

  METHOD own_blank.
    DATA(ls_g) = lcl_cat=>grp( iv_grp ).
    IF ls_g-rep = abap_false OR ls_g-keys IS INITIAL OR lcl_cat=>keys_optional( iv_grp ) = abap_true.
      RETURN.
    ENDIF.
    SPLIT ls_g-keys AT ` ` INTO TABLE DATA(lt_own).
    " The parent's keys come first in the key, then the part's own.
    DATA(lv_off) = lines( lcl_cat=>key_names( iv_grp ) ) - lines( lt_own ).
    " The closing # keeps the last part when it is empty: SPLIT drops an
    " empty part at the end.
    SPLIT |{ iv_key }\|#| AT `|` INTO TABLE DATA(lt_kv).
    rv = abap_true.
    LOOP AT lt_own INTO DATA(lv_o).
      DATA(lv_i) = lv_off + sy-tabix.
      IF lcl_cat=>key_optional( |{ ls_g-tab }-{ lv_o }| ) = abap_true.
        CONTINUE.
      ENDIF.
      DATA(lv_v) = VALUE string( lt_kv[ lv_i ] OPTIONAL ).
      IF lv_v IS NOT INITIAL.
        rv = abap_false.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD part_entry.
    rv = iv_key.
    " Everything before the counter: sales area / purchasing organisation
    " and the function.
    DATA(lv_pre) = substring_before( val = iv_key sub = `|` occ = -1 ).
    TYPES: BEGIN OF ty_pe,
             key     TYPE string,
             parza   TYPE string,
             partner TYPE string,
           END OF ty_pe.
    DATA lt_pe TYPE STANDARD TABLE OF ty_pe WITH EMPTY KEY.
    " The partner number of the entry (KNVP-PARTNER / WYT3-PARTNER).
    DATA(ls_pf) = lcl_cat=>by_name( lcl_cat=>partner_name( ) ).
    LOOP AT mo_db->records( iv_grp = 'PART' iv_num = iv_num ) INTO DATA(ls_pr).
      IF substring_before( val = ls_pr-key sub = `|` occ = -1 ) <> lv_pre.
        CONTINUE.
      ENDIF.
      DATA ls_pe TYPE ty_pe.
      CLEAR ls_pe.
      ls_pe-key   = ls_pr-key.
      ls_pe-parza = substring_after( val = ls_pr-key sub = `|` occ = -1 ).
      IF ls_pf-name IS NOT INITIAL.
        DATA(lr_pp) = mo_db->value( is_f = ls_pf iv_num = iv_num iv_key = ls_pr-key ).
        IF lr_pp IS BOUND.
          ASSIGN lr_pp->* TO FIELD-SYMBOL(<lv_pp>).
          ls_pe-partner = condense( CONV string( <lv_pp> ) ).
        ENDIF.
      ENDIF.
      APPEND ls_pe TO lt_pe.
    ENDLOOP.
    " ---- the partner to be replaced names the entry (KTONR1). The record
    " has no entry of the function with that partner: nothing is replaced -
    " never the first entry of the function, which is what the LSMW
    " recording overwrote when its search found nothing.
    DATA lv_oldp TYPE string.
    CLEAR lv_oldp.
    IF mv_old > 0.
      lv_oldp = condense( cell( is_row = is_row iv_idx = mv_old ) ).
    ENDIF.
    IF lv_oldp IS NOT INITIAL.
      LOOP AT lt_pe INTO ls_pe.
        IF alike( iv_a = ls_pe-partner iv_b = lv_oldp ) = abap_true.
          rv = ls_pe-key.
          RETURN.
        ENDIF.
      ENDLOOP.
      rv = |{ lv_pre }\|{ gc_nopar }|.
      RETURN.
    ENDIF.
    IF lt_pe IS INITIAL.
      RETURN.                                    " the function is new for the record: counter 000
    ENDIF.
    " ---- the entry that has the partner the row gives
    DATA lv_partner TYPE string.
    CLEAR lv_partner.
    IF ls_pf-name IS NOT INITIAL AND col_of( ls_pf-name ) > 0.
      lv_partner = condense( cell( is_row = is_row iv_idx = col_of( ls_pf-name ) ) ).
    ENDIF.
    IF lv_partner IS NOT INITIAL.
      LOOP AT lt_pe INTO ls_pe.
        IF alike( iv_a = ls_pe-partner iv_b = lv_partner ) = abap_true.
          rv = ls_pe-key.
          RETURN.
        ENDIF.
      ENDLOOP.
    ENDIF.
    " ---- what ACTION says
    DATA lv_act TYPE string.
    CLEAR lv_act.
    IF mv_act > 0.
      lv_act = to_upper( condense( cell( is_row = is_row iv_idx = mv_act ) ) ).
    ENDIF.
    IF lv_act = gc_ins.
      " A further entry of the function: the next free counter.
      DATA lv_max TYPE i.
      CLEAR lv_max.
      LOOP AT lt_pe INTO ls_pe.
        IF ls_pe-parza IS NOT INITIAL AND ls_pe-parza CO '0123456789' AND CONV i( ls_pe-parza ) > lv_max.
          lv_max = CONV i( ls_pe-parza ).
        ENDIF.
      ENDLOOP.
      DATA lv_next TYPE n LENGTH 3.
      lv_next = lv_max + 1.
      rv = |{ lv_pre }\|{ lv_next }|.
      RETURN.
    ENDIF.
    IF lines( lt_pe ) = 1 AND ( lv_partner IS INITIAL OR lv_act = gc_upd OR lv_act = gc_del ).
      rv = lt_pe[ 1 ]-key.
      RETURN.
    ENDIF.
    " Several entries, or one with another partner and no word on whether
    " the row replaces it or adds to it: not decided here.
    rv = |{ lv_pre }\|{ gc_which }|.
  ENDMETHOD.

  METHOD map_cols.
    rv = abap_true.
    CLEAR: mt_col, mv_act, mv_old, mt_empty.
    CLEAR mt_zero.
    CLEAR mt_zsame.
    CLEAR mv_copy.
    TYPES: BEGIN OF ty_pend,
             idx  TYPE i,
             head TYPE string,
             alt  TYPE string_table,
             err  TYPE string,
             lsmw TYPE string,
           END OF ty_pend.
    DATA lt_pend TYPE STANDARD TABLE OF ty_pend WITH EMPTY KEY.
    LOOP AT it_head INTO DATA(lv_h).
      DATA(lv_i) = sy-tabix.
      DATA(lv_hc) = condense( lv_h ).
      IF lv_hc IS INITIAL.
        " A column without a heading is only a problem if it has data.
        LOOP AT it_rows INTO DATA(ls_r).
          " IS NOT INITIAL takes a data object, not a built-in function.
          DATA(lv_cv) = condense( cell( is_row = ls_r iv_idx = lv_i ) ).
          IF lv_cv IS NOT INITIAL.
            mo_log->add( iv_row = ls_r-row iv_type = 'E'
                         iv_msg = |Column { lcl_util=>col_letter( lv_i ) } has data but no field name in row 1| ).
            rv = abap_false.
            EXIT.
          ENDIF.
        ENDLOOP.
        CONTINUE.
      ENDIF.
      IF to_upper( lv_hc ) = gc_action.
        mv_act = lv_i.
        CONTINUE.
      ENDIF.
      " The sales area / purchasing organisation a new one is copied from
      " (CCBJI, 22.12.2026: a file of customer and sales area only, to
      " extend customers to another sales area). No field of the record:
      " COPY_AREA reads it.
      IF to_upper( lv_hc ) = gc_copy.
        IF col_empty( it_rows = it_rows iv_idx = lv_i ) = abap_true.
          mo_log->add( iv_field = lv_hc iv_type = 'I'
                       iv_msg = |Column { lcl_util=>col_letter( lv_i ) } "{ lv_hc }" has no value in any row - ignored| ).
        ELSE.
          mv_copy = lv_i.
        ENDIF.
        CONTINUE.
      ENDIF.
      " The partner to be replaced. The LSMW objects UPD_KNVP / UPD_KNVP_3
      " (VD02) positioned the partner screen on function PARVW with partner
      " KTONR1 and typed KTONR2 over it. Until 11.12.2026 both columns were
      " refused as "several entries in one row" - they are one entry, before
      " and after. KTONR1 is no field: it names the entry (PART_ENTRY);
      " KTONR2 is the entry's partner (LCL_CAT=>ADD_ALIAS).
      IF gc_side = 'C' AND to_upper( lv_hc ) = gc_oldpar
         AND col_empty( it_rows = it_rows iv_idx = lv_i ) = abap_false.
        mv_old = lv_i.
        mo_log->add( iv_field = lv_hc iv_type = 'I'
                     iv_msg = |Column { lcl_util=>col_letter( lv_i ) } "{ lv_hc }" is read as the partner to be | &&
                              |replaced: the entry of the partner function that has this partner gets the partner | &&
                              |of column { gc_newpar } ({ lcl_cat=>partner_name( ) }) - as the LSMW object did| ).
        CONTINUE.
      ENDIF.
      " A column with no value in any row changes nothing - an empty cell
      " leaves the field as it is - and is not read: a file in the layout
      " of an old LSMW object has a column for every field that object
      " knew, and an empty one this program cannot take, or one of a part
      " the file has no keys for, must not stop the file. The field it
      " stands for is kept: CHECK_COLS says "has no value", not "is missing".
      IF col_empty( it_rows = it_rows iv_idx = lv_i ) = abap_true.
        DATA ls_ef   TYPE ty_fld.
        DATA lv_eerr TYPE string.
        CLEAR: ls_ef, lv_eerr.
        lcl_cat=>resolve( EXPORTING iv_head = lv_hc IMPORTING es_fld = ls_ef ev_err = lv_eerr ).
        IF ls_ef-name IS NOT INITIAL.
          APPEND ls_ef-name TO mt_empty.
        ENDIF.
        mo_log->add( iv_field = lv_hc iv_type = 'I'
                     iv_msg = |Column { lcl_util=>col_letter( lv_i ) } "{ lv_hc }" has no value in any row - ignored| ).
        CONTINUE.
      ENDIF.
      DATA ls_f TYPE ty_fld.
      DATA lv_err TYPE string.
      DATA lv_note TYPE string.
      DATA lv_skip TYPE abap_bool.
      DATA lt_alt TYPE string_table.
      CLEAR: ls_f, lv_err, lv_note, lv_skip, lt_alt.
      DATA lv_lsmw TYPE string.
      CLEAR lv_lsmw.
      lcl_cat=>resolve( EXPORTING iv_head = lv_hc
                        IMPORTING es_fld = ls_f ev_err = lv_err ev_note = lv_note ev_skip = lv_skip
                                  et_alt = lt_alt ev_lsmw = lv_lsmw ).
      " A field name two tables have (ZTERM of the company code and of the
      " sales area): decided below, when every other column is known.
      IF lt_alt IS NOT INITIAL.
        APPEND VALUE #( idx = lv_i head = lv_hc alt = lt_alt err = lv_err lsmw = lv_lsmw ) TO lt_pend.
        CONTINUE.
      ENDIF.
      IF lv_skip = abap_true.
        mo_log->add( iv_field = lv_hc iv_type = 'I'
                     iv_msg = COND string(
                       WHEN lv_note IS NOT INITIAL THEN lv_note
                       ELSE |Column { lcl_util=>col_letter( lv_i ) } "{ lv_hc }" was a screen-control column of the | &&
                            |LSMW recording and carried no data into SAP - ignored| ) ).
        CONTINUE.
      ENDIF.
      IF lv_err IS NOT INITIAL.
        mo_log->add( iv_field = lv_hc iv_type = 'E' iv_msg = lv_err ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      IF lv_note IS NOT INITIAL.
        mo_log->add( iv_field = lv_hc iv_type = 'I' iv_msg = lv_note ).
      ENDIF.
      IF line_exists( mt_col[ fld-name = ls_f-name ] ).
        mo_log->add( iv_field = lv_hc iv_type = 'E'
                     iv_msg = |{ ls_f-name } is in the file twice - columns { lcl_util=>col_letter( col_of( ls_f-name ) ) } | &&
                              |and { lcl_util=>col_letter( lv_i ) }| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( idx = lv_i fld = ls_f ) TO mt_col.
    ENDLOOP.

    " ---- a field name two tables have. The old LSMW files name a column
    " ZTERM whether it is the company code's or the purchasing
    " organisation's; which it is shows in the file's key columns. Taken is
    " the one field whose part has all its keys in the file - a field of
    " the general data only when no keyed part fits. Where the LSMW files
    " meant one field by the name, that has to be the same one; where the
    " keys say nothing, it decides. Two parts that fit, or keys and LSMW
    " that disagree: the column has to be named TABLE-FIELD, as before -
    " never a guess.
    " Two refinements, both read from the file itself:
    "   - a field another column of the file was read as is not what this
    "     column means (BUSAB2 is the accounting clerk, so BUSAB is the
    "     dunning clerk - XK01 company code object);
    "   - of two parts whose keys are in the file, the one the file has
    "     other fields of (ZTERM in a file of purchasing data that also
    "     carries the company code as a key - XK01 purchasing object).
    LOOP AT lt_pend INTO DATA(ls_p).
      DATA lt_keyed TYPE string_table.
      DATA lt_plain TYPE string_table.
      DATA lt_data  TYPE string_table.
      CLEAR: lt_keyed, lt_plain, lt_data.
      LOOP AT ls_p-alt INTO DATA(lv_alt).
        IF col_of( lv_alt ) > 0.
          CONTINUE.
        ENDIF.
        DATA(ls_af) = lcl_cat=>by_name( lv_alt ).
        DATA(lv_kg) = COND ty_grp( WHEN lcl_cat=>grp( ls_af-grp )-rep = abap_true THEN ls_af-grp
                                   ELSE lcl_cat=>root_of( ls_af-grp ) ).
        DATA(lt_kn) = lcl_cat=>key_names( lv_kg ).
        IF lt_kn IS INITIAL.
          APPEND lv_alt TO lt_plain.
          CONTINUE.
        ENDIF.
        DATA(lv_all) = abap_true.
        LOOP AT lt_kn INTO DATA(lv_kn).
          IF col_of( lv_kn ) = 0 AND lcl_cat=>key_optional( lv_kn ) = abap_false.
            lv_all = abap_false.
            EXIT.
          ENDIF.
        ENDLOOP.
        IF lv_all = abap_true.
          APPEND lv_alt TO lt_keyed.
          LOOP AT mt_col INTO DATA(ls_oc) WHERE fld-key = abap_false.
            DATA(lv_og) = COND ty_grp( WHEN lcl_cat=>grp( ls_oc-fld-grp )-rep = abap_true THEN ls_oc-fld-grp
                                       ELSE lcl_cat=>root_of( ls_oc-fld-grp ) ).
            IF lv_og = lv_kg.
              APPEND lv_alt TO lt_data.
              EXIT.
            ENDIF.
          ENDLOOP.
        ENDIF.
      ENDLOOP.
      IF lines( lt_keyed ) > 1 AND lines( lt_data ) = 1.
        lt_keyed = lt_data.
      ENDIF.
      DATA(lv_fit) = COND string( WHEN lines( lt_keyed ) = 1 THEN lt_keyed[ 1 ]
                                  WHEN lt_keyed IS INITIAL AND lines( lt_plain ) = 1 THEN lt_plain[ 1 ] ).
      DATA(lv_take) = COND string( WHEN lines( lt_keyed ) > 1 THEN ``
                                   WHEN ls_p-lsmw IS INITIAL THEN lv_fit
                                   WHEN lv_fit IS INITIAL OR lv_fit = ls_p-lsmw THEN ls_p-lsmw
                                   ELSE `` ).
      IF lv_take IS INITIAL.
        mo_log->add( iv_field = ls_p-head iv_type = 'E' iv_msg = ls_p-err ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      IF col_of( lv_take ) > 0.
        mo_log->add( iv_field = ls_p-head iv_type = 'E'
                     iv_msg = |{ lv_take } is in the file twice - columns { lcl_util=>col_letter( col_of( lv_take ) ) } | &&
                              |and { lcl_util=>col_letter( ls_p-idx ) }| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      DATA(ls_tf) = lcl_cat=>by_name( lv_take ).
      APPEND VALUE #( idx = ls_p-idx fld = ls_tf ) TO mt_col.
      mo_log->add( iv_field = ls_p-head iv_type = 'I'
                   iv_msg = |Column { lcl_util=>col_letter( ls_p-idx ) } "{ ls_p-head }" is read as { lv_take } | &&
                            |({ ls_tf-text }) - of { concat_lines_of( table = ls_p-alt sep = `, ` ) } the one | &&
                            |{ COND string( WHEN lv_fit IS INITIAL THEN `the LSMW files meant`
                                            ELSE `the key columns and the other fields of this file fit` ) }. Name the column | &&
                            |TABLE-FIELD if another is meant| ).
    ENDLOOP.
    SORT mt_col BY idx.
  ENDMETHOD.

  METHOD check_cols.
    rv = abap_true.
    DATA(lv_num) = lcl_cat=>num_name( ).
    " Every column the file lacks, for the one line that sums them up.
    DATA lt_miss TYPE string_table.
    IF p_chg = abap_true AND col_of( lv_num ) = 0.
      mo_log->add( iv_field = lv_num iv_type = 'E'
                   iv_msg = |A change needs the number column { lv_num }| ).
      APPEND lv_num TO lt_miss.
      rv = abap_false.
    ENDIF.

    DATA lt_fld TYPE tt_fld.
    LOOP AT mt_col INTO DATA(ls_c).
      APPEND ls_c-fld TO lt_fld.
    ENDLOOP.

    " ---- one repeating part at most, and only next to what it belongs to
    DATA lt_names TYPE string_table.
    " The keys of the customer's / supplier's parts are added by COMPLETE.
    " An identification number or a role of the business partner is named
    " by its key columns alone - a role has no other, and a file may add or
    " delete a number without any of its fields.
    LOOP AT lt_fld INTO DATA(ls_f).
      IF ls_f-key = abap_true AND lcl_cat=>is_bp( ls_f-grp ) = abap_false.
        CONTINUE.
      ENDIF.
      APPEND ls_f-name TO lt_names.
    ENDLOOP.
    DATA lt_dummy TYPE tt_fld.
    DATA lv_dact TYPE abap_bool.
    DATA lv_err TYPE string.
    lcl_sel=>complete( EXPORTING it_names  = lt_names
                                 iv_create = p_crt
                                 iv_free   = abap_true
                       IMPORTING et_fld    = lt_dummy
                                 ev_action = lv_dact
                                 ev_err    = lv_err ).
    IF lv_err IS NOT INITIAL.
      mo_log->add( iv_type = 'E' iv_msg = lv_err ).
      rv = abap_false.
      RETURN.
    ENDIF.
    mv_rep = lcl_sel=>rep_of( lt_dummy ).
    " A file in LSMW layout may carry several repeating parts in a row; an
    " ACTION column could not say which of them it is for.
    DATA lt_reps TYPE SORTED TABLE OF ty_grp WITH UNIQUE KEY table_line.
    LOOP AT lt_dummy INTO ls_f.
      IF lcl_cat=>grp( ls_f-grp )-rep = abap_true.
        INSERT ls_f-grp INTO TABLE lt_reps.
      ENDIF.
    ENDLOOP.
    IF lines( lt_reps ) > 1 AND mv_act > 0.
      mo_log->add( iv_field = gc_action iv_type = 'E'
                   iv_msg = |The ACTION column needs a file with one repeating part - this one has | &&
                            |{ lines( lt_reps ) }. Remove ACTION (an entry is added when it is new, changed | &&
                            |when it exists), or split the file| ).
      rv = abap_false.
    ENDIF.

    " ---- every column the system needs must be there
    LOOP AT lt_dummy INTO ls_f WHERE must = abap_true.
      IF ls_f-name = lv_num.
        CONTINUE.
      ENDIF.
      IF col_of( ls_f-name ) = 0.
        " A key that may be blank needs no column: without it the key is
        " the blank one (see ROW_KEY).
        IF lcl_cat=>key_optional( ls_f-name ) = abap_true.
          CONTINUE.
        ENDIF.
        mo_log->add( iv_field = ls_f-name iv_type = 'E'
                     iv_msg = |Column { ls_f-name } ({ ls_f-text }) { COND string(
                                WHEN line_exists( mt_empty[ table_line = ls_f-name ] )
                                THEN `has no value in any row` ELSE `is missing` ) } - { COND string(
                                WHEN ls_f-key = abap_true
                                THEN `it identifies the record` ELSE `a new record needs it` ) }| ).
        APPEND ls_f-name TO lt_miss.
        rv = abap_false.
      ENDIF.
    ENDLOOP.
    " A file of the user's own making: one line that says what it lacks
    " and where a file with everything comes from.
    IF lt_miss IS NOT INITIAL.
      mo_log->add( iv_type = 'E'
                   iv_msg = |This file cannot be used to { COND string( WHEN p_crt = abap_true THEN `create new records`
                            ELSE `change records` ) } as it is - { lines( lt_miss ) } column(s) are missing: | &&
                            |{ concat_lines_of( table = lt_miss sep = `, ` ) }. Add them to row 1 of the file, give | &&
                            |a value every row shares under "Fixed values" on the selection screen (FIELD=VALUE, as | &&
                            |the LSMW recording held it), or take a file written by "Download a file" - it has them| ).
    ENDIF.
    " ---- a new sales area / purchasing organisation as the copy of one
    " the record has (column COPY_FROM): a change only, and the new one
    " has to be named by its key columns.
    DATA(lv_cg) = COND ty_grp( WHEN gc_side = 'C' THEN 'SALE' ELSE 'PURC' ).
    DATA(lv_cwhat) = to_lower( lcl_cat=>grp( lv_cg )-text ).
    IF mv_copy > 0.
      IF p_crt = abap_true.
        mo_log->add( iv_field = gc_copy iv_type = 'E'
                     iv_msg = |Column { gc_copy } is for a change only - remove the column. | &&
                              |It copies a { lv_cwhat } the record has to a new one| ).
        rv = abap_false.
      ENDIF.
      LOOP AT lcl_cat=>key_names( lv_cg ) INTO DATA(lv_ck).
        IF col_of( lv_ck ) = 0.
          mo_log->add( iv_field = gc_copy iv_type = 'E'
                       iv_msg = |Column { gc_copy } needs the key column { lv_ck } of the new { lv_cwhat }| ).
          rv = abap_false.
        ENDIF.
      ENDLOOP.
    ENDIF.
    " A change with key columns only has nothing to change. Not said while
    " a heading is unknown: that column may be the one to change. With
    " COPY_FROM the key columns are the request: the new sales area.
    " Said with the way to add a sales area (CCBJI, 22.12.2026: a file of
    " customer and sales area, meant to extend the customers to it).
    IF p_chg = abap_true AND lt_names IS INITIAL AND rv = abap_true AND iv_known = abap_true
       AND mt_cp IS INITIAL.
      IF mv_copy = 0.
        mo_log->add( iv_type = 'E'
                     iv_msg = |The file has key columns only - there is nothing to change. | &&
                              |Add the columns of the fields to change. | &&
                              |To add a { lv_cwhat } to a record: name the new one in the key columns. | &&
                              |Then add column { gc_copy } with the one to copy from, or the columns of its fields| ).
        rv = abap_false.
      ENDIF.
    ENDIF.
    IF mv_rep IS INITIAL AND mv_act > 0.
      mo_log->add( iv_field = gc_action iv_type = 'W'
                   iv_msg = 'The ACTION column is only used with a repeating part - it is ignored' ).
    ENDIF.
  ENDMETHOD.

  METHOD row_key.
    DATA(lt_k) = lcl_cat=>key_names( iv_grp ).
    " ---- the key cells as SAP writes them
    TYPES: BEGIN OF ty_kv,
             fld TYPE ty_fld,
             val TYPE string,
           END OF ty_kv.
    DATA lt_kv  TYPE STANDARD TABLE OF ty_kv WITH EMPTY KEY.
    DATA lt_ctx TYPE lcl_chk=>tt_ctx.
    LOOP AT lt_k INTO DATA(lv_k).
      DATA(lv_i) = col_of( lv_k ).
      DATA ls_kv TYPE ty_kv.
      CLEAR ls_kv.
      " A key that may be blank and has no column in the file is the blank
      " one, written as SAP writes it (counter 000, dunning area space).
      IF lv_i > 0 OR lcl_cat=>key_optional( lv_k ) = abap_true.
        ls_kv-fld = lcl_cat=>by_name( lv_k ).
        DATA lr_v TYPE REF TO data.
        DATA lv_e TYPE string.
        CLEAR: lr_v, lv_e.
        lcl_val=>to_int( EXPORTING is_f = ls_kv-fld
                                   iv_in = COND string( WHEN lv_i > 0 THEN cell( is_row = is_row iv_idx = lv_i ) )
                         IMPORTING er_val = lr_v ev_err = lv_e ).
        IF lr_v IS BOUND.
          ASSIGN lr_v->* TO FIELD-SYMBOL(<lv>).
          ls_kv-val = condense( CONV string( <lv> ) ).
        ENDIF.
        IF ls_kv-fld-fld IS NOT INITIAL AND NOT line_exists( lt_ctx[ fld = ls_kv-fld-fld ] ).
          INSERT VALUE #( fld = ls_kv-fld-fld val = ls_kv-val ) INTO TABLE lt_ctx.
        ENDIF.
      ENDIF.
      APPEND ls_kv TO lt_kv.
    ENDLOOP.
    " ---- a key Excel shortened: 1 for 01, 8 for 0008. Taken as it stood
    " it named a sales area that does not exist. (A bank key is not
    " restored here: KNBK / LFBK-BANKL has no check table in the dictionary
    " - see "a new bank account" below.)
    DATA lv_n TYPE i.
    LOOP AT lt_kv INTO ls_kv.
      lv_n = lv_n + 1.
      IF ls_kv-val IS NOT INITIAL AND ls_kv-fld-name IS NOT INITIAL.
        ls_kv-val = lcl_chk=>norm( is_f = ls_kv-fld iv_val = ls_kv-val it_ctx = lt_ctx ).
        " The next key is checked with this one as it now reads: division
        " 0 of distribution channel 1 is 00 of 01.
        ASSIGN lt_ctx[ fld = ls_kv-fld-fld ] TO FIELD-SYMBOL(<ls_kctx>).
        IF sy-subrc = 0.
          <ls_kctx>-val = ls_kv-val.
        ENDIF.
      ENDIF.
      rv = COND #( WHEN lv_n = 1 THEN ls_kv-val ELSE |{ rv }\|{ ls_kv-val }| ).
    ENDLOOP.
    " ---- a partner function in a file without the counter column (the
    " old LSMW files): which entry of the record the row means is read from
    " the record. With the column in the file nothing changes - an empty
    " cell is counter 000, as before.
    " A row that names the partner to be replaced (KTONR1) means the entry
    " with that partner, whatever the counter column says.
    DATA lv_repl TYPE abap_bool.
    CLEAR lv_repl.
    IF mv_old > 0.
      DATA(lv_oldc) = condense( cell( is_row = is_row iv_idx = mv_old ) ).
      lv_repl = xsdbool( lv_oldc IS NOT INITIAL ).
    ENDIF.
    IF iv_grp = 'PART' AND iv_num IS NOT INITIAL AND mo_db IS BOUND
       AND ( col_of( |{ lcl_cat=>grp( 'PART' )-tab }-PARZA| ) = 0 OR lv_repl = abap_true )
       AND own_blank( iv_grp = 'PART' iv_key = rv ) = abap_false.
      rv = part_entry( is_row = is_row iv_num = iv_num iv_key = rv ).
    ENDIF.
    " ---- a bank account of the record that differs from the file's only
    " by leading zeros is that account - an account number has no check
    " table to restore them from, and "0123456" read as 123456 was added
    " as a second account.
    IF iv_grp = 'BANK' AND iv_num IS NOT INITIAL AND mo_db IS BOUND
       AND mo_db->rec( iv_grp = 'BANK' iv_num = iv_num iv_key = rv ) IS NOT BOUND.
      DATA lv_hit TYPE string.
      DATA lv_hits TYPE i.
      CLEAR: lv_hit, lv_hits.
      LOOP AT mo_db->records( iv_grp = 'BANK' iv_num = iv_num ) INTO DATA(ls_br).
        SPLIT ls_br-key AT `|` INTO DATA(lv_b1) DATA(lv_b2) DATA(lv_b3).
        SPLIT rv        AT `|` INTO DATA(lv_f1) DATA(lv_f2) DATA(lv_f3).
        IF alike( iv_a = lv_b1 iv_b = lv_f1 ) = abap_true AND alike( iv_a = lv_b2 iv_b = lv_f2 ) = abap_true
           AND alike( iv_a = lv_b3 iv_b = lv_f3 ) = abap_true.
          lv_hit  = ls_br-key.
          lv_hits = lv_hits + 1.
        ENDIF.
      ENDLOOP.
      IF lv_hits = 1.
        rv = lv_hit.
      ENDIF.
    ENDIF.
    " ---- a new bank account whose bank key and account number lost their
    " leading zeros in Excel (M4R, 15.12.2026: "Bank key 1001 does not exist
    " for country JP", account 202108 - the bank is 0001001, the account
    " 0202108). Until then the comment above claimed the bank key was
    " filled up from its check table; it has none, so nothing was. The bank
    " key is read from the bank master (the one key filled up with zeros
    " that exists for the country), the account number filled up to the
    " length the country demands exactly (T005). Said in the list.
    IF iv_grp = 'BANK'
       AND ( iv_num IS INITIAL OR mo_db IS NOT BOUND
             OR mo_db->rec( iv_grp = 'BANK' iv_num = iv_num iv_key = rv ) IS NOT BOUND ).
      DATA: lv_z1 TYPE string, lv_z2 TYPE string, lv_z3 TYPE string,
            lv_zl TYPE string, lv_zn TYPE string, lv_zlen TYPE i.
      CLEAR: lv_z1, lv_z2, lv_z3, lv_zl, lv_zn, lv_zlen.
      SPLIT rv AT `|` INTO lv_z1 lv_z2 lv_z3.
      lv_zl = lv_z2.
      lv_zn = lv_z3.
      IF lv_z1 IS NOT INITIAL AND lv_z2 IS NOT INITIAL.
        lv_zl = lcl_cfg=>bank_key_full( iv_banks = lv_z1 iv_bankl = lv_z2 ).
      ENDIF.
      IF lv_z1 IS NOT INITIAL AND lv_z3 IS NOT INITIAL AND lv_z3 CO '0123456789'.
        lv_zlen = lcl_cfg=>bank_acct_len( lv_z1 ).
        IF lv_zlen > 0 AND strlen( lv_z3 ) < lv_zlen.
          lv_zn = |{ lv_z3 WIDTH = lv_zlen ALIGN = RIGHT PAD = '0' }|.
        ENDIF.
      ENDIF.
      IF lv_zl <> lv_z2 OR lv_zn <> lv_z3.
        DATA(lv_zkey) = |{ lv_z1 }\|{ lv_zl }\|{ lv_zn }|.
        DATA(lv_zonce) = |{ is_row-row }/{ lv_zkey }|.
        IF NOT line_exists( mt_zero[ table_line = lv_zonce ] ).
          APPEND lv_zonce TO mt_zero.
          mo_log->add( iv_row = is_row-row iv_part = lcl_cat=>grp( 'BANK' )-text iv_field = lv_zkey iv_type = 'I'
                       iv_msg = |Leading zeros restored: the file's bank key { lv_z2 } / account { lv_z3 } is read | &&
                                |as { lv_zl } / { lv_zn }| &&
                                COND string( WHEN lv_zl <> lv_z2 THEN | - bank { lv_zl } is the one in the bank | &&
                                                                      |master of { lv_z1 }| ) &&
                                COND string( WHEN lv_zn <> lv_z3 THEN | - an account number of { lv_z1 } has | &&
                                                                      |{ lv_zlen } digits| ) &&
                                |. Format the columns as text in Excel to keep the zeros| ).
        ENDIF.
        rv = lv_zkey.
      ENDIF.
    ENDIF.
    " ---- the same for every other part with entries of its own (company
    " code, sales area, tax classification, unloading point, dunning area,
    " withholding tax type ...): an entry of the record whose key differs
    " from the row's only by leading zeros is that entry. Without it the
    " row named an entry "that does not exist", or added a second one.
    IF iv_grp <> 'BANK' AND iv_grp <> 'BPID' AND iv_grp <> 'PART' AND iv_grp <> 'CENT'
       AND iv_num IS NOT INITIAL AND mo_db IS BOUND AND rv CN '|'
       AND mo_db->rec( iv_grp = iv_grp iv_num = iv_num iv_key = rv ) IS NOT BOUND.
      DATA lv_ghit  TYPE string.
      DATA lv_ghits TYPE i.
      CLEAR: lv_ghit, lv_ghits.
      SPLIT rv AT `|` INTO TABLE DATA(lt_gf).
      LOOP AT mo_db->records( iv_grp = iv_grp iv_num = iv_num ) INTO DATA(ls_gr).
        SPLIT ls_gr-key AT `|` INTO TABLE DATA(lt_gs).
        IF lines( lt_gs ) <> lines( lt_gf ).
          CONTINUE.
        ENDIF.
        DATA(lv_gall) = abap_true.
        LOOP AT lt_gf INTO DATA(lv_gfp).
          IF alike( iv_a = lt_gs[ sy-tabix ] iv_b = lv_gfp ) = abap_false.
            lv_gall = abap_false.
            EXIT.
          ENDIF.
        ENDLOOP.
        IF lv_gall = abap_true.
          lv_ghit  = ls_gr-key.
          lv_ghits = lv_ghits + 1.
        ENDIF.
        CLEAR: lt_gs, lv_gall.
      ENDLOOP.
      IF lv_ghits = 1.
        rv = lv_ghit.
      ENDIF.
    ENDIF.
    " ---- the same for an identification number made of digits: 0012345
    " read by Excel as 12345 is that number, not a second one.
    IF iv_grp = 'BPID' AND iv_num IS NOT INITIAL AND mo_db IS BOUND
       AND mo_db->rec( iv_grp = 'BPID' iv_num = iv_num iv_key = rv ) IS NOT BOUND.
      DATA lv_ihit  TYPE string.
      DATA lv_ihits TYPE i.
      CLEAR: lv_ihit, lv_ihits.
      SPLIT rv AT `|` INTO DATA(lv_ft) DATA(lv_fn).
      IF lv_fn IS NOT INITIAL AND lv_fn CO '0123456789'.
        LOOP AT mo_db->records( iv_grp = 'BPID' iv_num = iv_num ) INTO DATA(ls_ir).
          SPLIT ls_ir-key AT `|` INTO DATA(lv_st) DATA(lv_sn).
          IF lv_st = lv_ft AND alike( iv_a = lv_sn iv_b = lv_fn ) = abap_true.
            lv_ihit  = ls_ir-key.
            lv_ihits = lv_ihits + 1.
          ENDIF.
        ENDLOOP.
        IF lv_ihits = 1.
          rv = lv_ihit.
        ENDIF.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD why_missing.
    DATA(lv_me)    = COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` ).
    DATA(lv_other) = COND string( WHEN gc_side = 'C' THEN `supplier` ELSE `customer` ).
    DATA(lv_oprog) = COND string( WHEN gc_side = 'C' THEN `/CCBJI/RUMMMDR_VEND_BP_MAINT`
                                  ELSE `/CCBJI/RUSDMDR_CUST_BP_MAINT` ).
    DATA: lv_n10 TYPE c LENGTH 10,
          lv_hit TYPE abap_bool,
          lv_bp  TYPE bu_partner,
          lt_bq  TYPE string_table,
          lt_own TYPE string_table.
    CLEAR: rv, lv_n10, lv_hit, lv_bp, lt_bq, lt_own.
    IF strlen( iv_num ) > 10.
      RETURN.
    ENDIF.
    lv_n10 = iv_num.
    " ---- the number of the other master record
    IF gc_side = 'C'.
      SELECT SINGLE @abap_true FROM lfa1 WHERE lifnr = @lv_n10 INTO @lv_hit.
    ELSE.
      SELECT SINGLE @abap_true FROM kna1 WHERE kunnr = @lv_n10 INTO @lv_hit.
    ENDIF.
    IF sy-subrc = 0 AND lv_hit = abap_true.
      rv = | - it is the number of a { lv_other }: use the { lv_other } program ({ lv_oprog })|.
      RETURN.
    ENDIF.
    " ---- a business partner of this number
    lv_bp = lv_n10.
    SELECT SINGLE partner FROM but000 WHERE partner = @lv_bp INTO @lv_bp.
    IF sy-subrc = 0.
      APPEND CONV string( lv_bp ) TO lt_bq.
      lt_own = lcl_cfg=>nums_of_bp( lt_bq ).
      IF lt_own IS INITIAL.
        rv = | - business partner { lv_bp } exists but has no { lv_me } in this client: create the { lv_me } | &&
             |for it in BP first|.
      ELSE.
        rv = | - business partner { lv_bp } exists and its { lv_me } number is | &&
             |{ concat_lines_of( table = lt_own sep = `, ` ) }: use that number|.
      ENDIF.
      RETURN.
    ENDIF.
    rv = ` - choose Create to create it`.
  ENDMETHOD.

  METHOD zeros_only.
    rv = abap_false.
    DATA(lv_zf) = condense( CONV string( iv_file ) ).
    DATA(lv_zs) = condense( CONV string( iv_sap ) ).
    IF lv_zf IS INITIAL OR lv_zf CN '0123456789' OR strlen( lv_zs ) <= strlen( lv_zf ).
      RETURN.
    ENDIF.
    DATA(lv_zd) = strlen( lv_zs ) - strlen( lv_zf ).
    IF lv_zs(lv_zd) CO '0' AND lv_zs+lv_zd = lv_zf.
      rv = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD zero_kept.
    READ TABLE mt_zsame ASSIGNING FIELD-SYMBOL(<ls_zk>) WITH KEY name = is_f-name.
    IF sy-subrc <> 0.
      APPEND VALUE #( name = is_f-name row = iv_row file = condense( CONV string( iv_file ) )
                      sap = condense( CONV string( iv_sap ) ) ) TO mt_zsame ASSIGNING <ls_zk>.
    ENDIF.
    <ls_zk>-cnt = <ls_zk>-cnt + 1.
  ENDMETHOD.

  METHOD zero_rule.
    CLEAR: rv, ev_why.
    IF is_f-inttype <> 'C' OR iv_cell IS INITIAL OR iv_cell CN '0123456789'.
      RETURN.
    ENDIF.
    DATA: lv_rland TYPE string,
          lv_rlen  TYPE i.
    CLEAR: lv_rland, lv_rlen.
    " ---- the postal codes of an address, by the address's country
    IF is_f-tab = 'ADRC' AND ( is_f-fld = 'POST_CODE1' OR is_f-fld = 'POST_CODE2' OR is_f-fld = 'POST_CODE3' ).
      READ TABLE it_ctx INTO DATA(ls_rc) WITH TABLE KEY fld = 'COUNTRY'.
      IF sy-subrc = 0.
        lv_rland = ls_rc-val.
      ENDIF.
      IF lv_rland IS INITIAL.
        RETURN.
      ENDIF.
      lv_rlen = lcl_cfg=>post_len( lv_rland ).
      IF lv_rlen > 0 AND strlen( iv_cell ) < lv_rlen.
        rv     = |{ iv_cell WIDTH = lv_rlen ALIGN = RIGHT PAD = '0' }|.
        ev_why = |a postal code of { lv_rland } has { lv_rlen } digits|.
      ENDIF.
      RETURN.
    ENDIF.
    " ---- the bank control key: no check table in the dictionary. In Japan
    " it is the account type, always two digits (01, 02, 04, 09).
    IF is_f-grp = 'BANK' AND is_f-fld = 'BKONT' AND strlen( iv_cell ) = 1.
      READ TABLE it_ctx INTO ls_rc WITH TABLE KEY fld = 'BANKS'.
      IF sy-subrc = 0 AND to_upper( ls_rc-val ) = 'JP'.
        rv     = |0{ iv_cell }|.
        ev_why = `the bank control key (account type) of JP has two digits`.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD alike.
    DATA(lv_a) = to_upper( condense( CONV string( iv_a ) ) ).
    DATA(lv_b) = to_upper( condense( CONV string( iv_b ) ) ).
    SHIFT lv_a LEFT DELETING LEADING '0'.
    SHIFT lv_b LEFT DELETING LEADING '0'.
    rv = xsdbool( lv_a = lv_b ).
  ENDMETHOD.

  METHOD gather.
    " Rows are grouped by number. On a creation a row with no number is a
    " record of its own.
    DATA(lv_ncol) = col_of( lcl_cat=>num_name( ) ).
    DATA(ls_nf)   = lcl_cat=>by_name( lcl_cat=>num_name( ) ).
    LOOP AT it_rows INTO DATA(ls_r).
      DATA lv_num TYPE string.
      CLEAR lv_num.
      IF lv_ncol > 0.
        DATA(lv_raw) = condense( cell( is_row = ls_r iv_idx = lv_ncol ) ).
        IF lv_raw IS NOT INITIAL.
          DATA lr_n TYPE REF TO data.
          DATA lv_e TYPE string.
          lcl_val=>to_int( EXPORTING is_f = ls_nf iv_in = lv_raw IMPORTING er_val = lr_n ev_err = lv_e ).
          IF lv_e IS NOT INITIAL.
            mo_log->add( iv_row = ls_r-row iv_field = ls_nf-name iv_new = lv_raw iv_type = 'E' iv_msg = lv_e ).
            CONTINUE.
          ENDIF.
          ASSIGN lr_n->* TO FIELD-SYMBOL(<lv_n>).
          lv_num = <lv_n>.
        ENDIF.
      ENDIF.
      IF lv_num IS INITIAL AND p_chg = abap_true.
        mo_log->add( iv_row = ls_r-row iv_field = ls_nf-name iv_type = 'E'
                     iv_msg = 'No number in this row - a change needs one' ).
        CONTINUE.
      ENDIF.
      DATA(lv_tag) = COND string( WHEN lv_num IS INITIAL THEN |#NEW{ ls_r-row }| ELSE lv_num ).
      READ TABLE rt ASSIGNING FIELD-SYMBOL(<ls_o>) WITH KEY tag = lv_tag.
      IF sy-subrc <> 0.
        APPEND VALUE #( tag = lv_tag num = lv_num row = ls_r-row ) TO rt ASSIGNING <ls_o>.
      ENDIF.
      APPEND ls_r TO <ls_o>-rows.
    ENDLOOP.
  ENDMETHOD.

  METHOD add_chg.
    " The same value from two rows of one record is fine; two different
    " values are a contradiction the program cannot settle.
    READ TABLE cs_obj-chg INTO DATA(ls_old)
         WITH KEY grp = is_chg-grp key = is_chg-key fld-name = is_chg-fld-name.
    IF sy-subrc = 0.
      IF ls_old-newx <> is_chg-newx.
        mo_log->add( iv_row = is_chg-row iv_obj = cs_obj-tag iv_field = is_chg-fld-name
                     iv_old = ls_old-newx iv_new = is_chg-newx iv_type = 'E'
                     iv_msg = |Row { ls_old-row } gives "{ ls_old-newx }" for the same field| ).
        cs_obj-err = abap_true.
      ENDIF.
      RETURN.
    ENDIF.
    APPEND is_chg TO cs_obj-chg.
  ENDMETHOD.

  METHOD compare.
    DATA(lv_create) = p_crt.
    LOOP AT cs_obj-rows INTO DATA(ls_r).
      " ---- the entries this row stands for
      DATA lv_act TYPE c LENGTH 1.
      CLEAR lv_act.
      IF mv_act > 0 AND mv_rep IS NOT INITIAL.
        lv_act = to_upper( condense( cell( is_row = ls_r iv_idx = mv_act ) ) ).
        IF lv_act NA ' IUD'.
          mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_field = gc_action iv_new = lv_act
                       iv_type = 'E' iv_msg = 'ACTION must be I (insert), U (update), D (delete) or empty' ).
          cs_obj-err = abap_true.
          CONTINUE.
        ENDIF.
      ENDIF.

      DATA lt_grp TYPE SORTED TABLE OF ty_grp WITH UNIQUE KEY table_line.
      CLEAR lt_grp.
      LOOP AT mt_col INTO DATA(ls_c).
        INSERT ls_c-fld-grp INTO TABLE lt_grp.
        DATA(lv_root) = lcl_cat=>root_of( ls_c-fld-grp ).
        INSERT lv_root INTO TABLE lt_grp.
      ENDLOOP.

      LOOP AT lt_grp INTO DATA(lv_g).
        DATA(ls_g) = lcl_cat=>grp( lv_g ).
        IF ls_g-keys IS INITIAL AND ls_g-rep = abap_false.
          CONTINUE.
        ENDIF.
        DATA(lv_k) = row_key( is_row = ls_r iv_grp = lv_g iv_num = cs_obj-num ).
        IF lv_k CO '|'.
          " no key in this row for this part
          CONTINUE.
        ENDIF.
        " A row that names no entry of this part (no partner function in a
        " row of a file that has partner function columns).
        IF own_blank( iv_grp = lv_g iv_key = lv_k ) = abap_true.
          CONTINUE.
        ENDIF.
        IF lv_k CS gc_nopar.
          mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_g-text iv_field = gc_oldpar
                       iv_new = condense( cell( is_row = ls_r iv_idx = mv_old ) ) iv_type = 'E'
                       iv_msg = |The record has no partner { condense( cell( is_row = ls_r iv_idx = mv_old ) ) } | &&
                                |in this partner function ({ lv_k }) - nothing to replace. Check the partner | &&
                                |function, the sales area and the partner of column { gc_oldpar }| ).
          cs_obj-err = abap_true.
          CONTINUE.
        ENDIF.
        " A partner to be replaced, and no new one: the row changes nothing
        " and must not pass as done.
        IF lv_g = 'PART' AND mv_old > 0 AND condense( cell( is_row = ls_r iv_idx = mv_old ) ) <> ``.
          DATA lv_newc TYPE i.
          DATA lv_newp TYPE string.
          CLEAR: lv_newc, lv_newp.
          lv_newc = col_of( lcl_cat=>partner_name( ) ).
          IF lv_newc > 0.
            lv_newp = condense( cell( is_row = ls_r iv_idx = lv_newc ) ).
          ENDIF.
          IF lv_newp IS INITIAL.
            mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_g-text iv_field = gc_oldpar
                         iv_new = condense( cell( is_row = ls_r iv_idx = mv_old ) ) iv_type = 'E'
                         iv_msg = |Column { gc_oldpar } names the partner to be replaced, but the row gives no new | &&
                                  |partner - fill column { gc_newpar } ({ lcl_cat=>partner_name( ) })| ).
            cs_obj-err = abap_true.
            CONTINUE.
          ENDIF.
        ENDIF.
        IF lv_k CS gc_which.
          mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_g-text iv_type = 'E'
                       iv_msg = |The file has no counter column ({ ls_g-tab }-PARZA) and this row does not say which | &&
                                |entry of the partner function it means - the record has several, or one with | &&
                                |another partner. Add the column, or say it with ACTION: I adds a further entry, | &&
                                |U changes the only one| ).
          cs_obj-err = abap_true.
          CONTINUE.
        ENDIF.
        DATA(lv_have) = xsdbool( cs_obj-exists = abap_true AND mo_db IS BOUND
                                 AND mo_db->rec( iv_grp = lv_g iv_num = cs_obj-num iv_key = lv_k ) IS BOUND ).
        DATA lv_task TYPE c LENGTH 1.
        CLEAR lv_task.
        IF ls_g-rep = abap_true.
          lv_task = lv_act.
          IF lv_task = space.
            lv_task = COND #( WHEN lv_have = abap_true THEN gc_upd ELSE gc_ins ).
          ENDIF.
          IF ( lv_task = gc_upd OR lv_task = gc_del ) AND lv_have = abap_false.
            mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_g-text iv_type = 'E'
                         iv_msg = |Entry { lv_k } does not exist - it cannot be { COND string( WHEN lv_task = gc_del
                                  THEN `deleted` ELSE `updated` ) }| ).
            cs_obj-err = abap_true.
            CONTINUE.
          ENDIF.
          IF lv_task = gc_ins AND lv_have = abap_true.
            mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_g-text iv_type = 'E'
                         iv_msg = |Entry { lv_k } exists already - use U to change it| ).
            cs_obj-err = abap_true.
            CONTINUE.
          ENDIF.
          " A new bank account needs its bank in the bank master. SAP says
          " so too, but only for the first one and after everything else was
          " checked (Cipla, CIMMRA, "Bank SVCB0000186 for country/region IN
          " does not exist", 30.11.2026) - said here it names row and cure.
          IF lv_g = 'BANK' AND lv_task = gc_ins.
            SPLIT lv_k AT `|` INTO DATA(lv_kbs) DATA(lv_kbl) DATA(lv_kbn).
            IF lv_kbs IS NOT INITIAL AND lv_kbl IS NOT INITIAL
               AND lcl_cfg=>bank_exists( iv_banks = lv_kbs iv_bankl = lv_kbl ) = abap_false.
              mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_g-text iv_field = lv_k iv_type = 'E'
                           iv_msg = |Bank key { lv_kbl } does not exist for country { lv_kbs } - create the bank | &&
                                    |first (FI01), or correct the key; account { lv_kbn } was not added| ).
              cs_obj-err = abap_true.
              CONTINUE.
            ENDIF.
          ENDIF.
          APPEND VALUE #( grp = lv_g key = lv_k task = lv_task row = ls_r-row ) TO cs_obj-ent.
        ELSEIF NOT line_exists( cs_obj-ent[ grp = lv_g key = lv_k ] ).
          APPEND VALUE #( grp = lv_g key = lv_k row = ls_r-row
                          task = COND #( WHEN lv_have = abap_true THEN gc_upd ELSE gc_ins ) ) TO cs_obj-ent.
        ENDIF.
      ENDLOOP.

      " ---- the values
      LOOP AT mt_col INTO ls_c WHERE fld-key = abap_false.
        DATA(ls_f) = ls_c-fld.
        DATA(lv_raw) = cell( is_row = ls_r iv_idx = ls_c-idx ).
        " An empty cell leaves the field as it is - in every file, as the
        " LSMW did (it posted the filled cells only). Until 08.12.2026 an
        " empty cell cleared the field after one question for the whole
        " file: a wide LSMW file, mostly empty, answered with "yes" would
        " have emptied every field it did not fill. "#" - then the mark for
        " "leave as it is" - is still read as that. To empty a field the
        " cell says so: #CLEAR.
        DATA(lv_rawe) = to_upper( condense( lv_raw ) ).
        IF lv_rawe IS INITIAL OR lv_rawe = gc_keep.
          CONTINUE.
        ENDIF.
        IF lv_rawe = gc_wipe.
          CLEAR lv_raw.
        ENDIF.
        DATA(lv_rg) = lcl_cat=>root_of( ls_f-grp ).
        DATA(lv_key) = COND string( WHEN lcl_cat=>grp( ls_f-grp )-rep = abap_true
                                    THEN row_key( is_row = ls_r iv_grp = ls_f-grp iv_num = cs_obj-num )
                                    WHEN lv_rg = 'CENT' THEN ``
                                    ELSE row_key( is_row = ls_r iv_grp = lv_rg ) ).
        " The entry the row could not name: said above, once.
        IF lv_key CS gc_which OR lv_key CS gc_nopar.
          CONTINUE.
        ENDIF.
        " A deleted entry takes no values.
        IF lcl_cat=>grp( ls_f-grp )-rep = abap_true
           AND line_exists( cs_obj-ent[ grp = ls_f-grp key = lv_key task = gc_del ] ).
          CONTINUE.
        ENDIF.
        " A value needs to know where it belongs: a company code field with
        " no company code in the row, a partner function with no sales area.
        " Passed on, the value went nowhere and the list said "Changed".
        DATA(lv_kg) = COND ty_grp( WHEN lcl_cat=>grp( ls_f-grp )-rep = abap_true THEN ls_f-grp ELSE lv_rg ).
        DATA(lt_kneed) = lcl_cat=>key_names( lv_kg ).
        DATA(lv_rawc) = condense( lv_raw ).
        IF lt_kneed IS NOT INITIAL AND lv_rawc IS NOT INITIAL
           AND ( lv_key CO '|' OR own_blank( iv_grp = ls_f-grp iv_key = lv_key ) = abap_true ).
          mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = lcl_cat=>grp( ls_f-grp )-text
                       iv_field = ls_f-name iv_new = lv_raw iv_type = 'E'
                       iv_msg = |{ ls_f-name } has a value, but this row does not say which | &&
                                |{ to_lower( lcl_cat=>grp( lv_kg )-text ) } it belongs to - fill | &&
                                |{ concat_lines_of( table = lt_kneed sep = `, ` ) }| ).
          cs_obj-err = abap_true.
          CONTINUE.
        ENDIF.

        DATA lr_new TYPE REF TO data.
        DATA lv_err TYPE string.
        lcl_val=>to_int( EXPORTING is_f = ls_f iv_in = lv_raw IMPORTING er_val = lr_new ev_err = lv_err ).
        IF lv_err IS NOT INITIAL.
          mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_field = ls_f-name iv_new = lv_raw
                       iv_type = 'E' iv_msg = lv_err ).
          cs_obj-err = abap_true.
          CONTINUE.
        ENDIF.
        ASSIGN lr_new->* TO FIELD-SYMBOL(<lv_new>).
        " ---- an amount stands in the file as the screen shows it (10000
        " for 10,000 JPY) and goes to SAP as the table holds it (100.00).
        " Taken as it stood, a yen amount of an LSMW file was posted a
        " hundredfold.
        DATA lv_waers TYPE waers.
        CLEAR lv_waers.
        IF ls_f-curfld IS NOT INITIAL.
          lv_waers = row_currency( is_row = ls_r is_f = ls_f iv_num = cs_obj-num iv_key = lv_key ).
          DATA(lv_fac) = lcl_val=>cur_factor( is_f = ls_f iv_waers = lv_waers ).
          IF lv_fac > 1 AND <lv_new> IS NOT INITIAL.
            DATA: lv_amt  TYPE decfloat34,
                  lv_back TYPE decfloat34.
            CLEAR: lv_amt, lv_back.
            lv_amt   = <lv_new>.
            <lv_new> = lv_amt / lv_fac.
            lv_back  = <lv_new>.
            IF lv_back * lv_fac <> lv_amt.
              mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_field = ls_f-name iv_new = lv_raw
                           iv_type = 'E'
                           iv_msg = |"{ lv_raw }" has more decimal places than the currency { lv_waers } has| ).
              cs_obj-err = abap_true.
              CONTINUE.
            ENDIF.
          ENDIF.
        ENDIF.
        " A code Excel shortened (8 for 0008) is read as the system has it,
        " before it is compared: left short it was "not in the check table",
        " and filled up later it went to SAP as a change that was none.
        IF ls_f-inttype = 'C' AND <lv_new> IS NOT INITIAL.
          DATA(lv_asis) = condense( CONV string( <lv_new> ) ).
          DATA(lv_nrm)  = lcl_chk=>norm( is_f = ls_f iv_val = lv_asis ).
          IF lv_nrm <> lv_asis.
            <lv_new> = lv_nrm.
          ENDIF.
        ENDIF.

        DATA lr_cur TYPE REF TO data.
        CLEAR lr_cur.
        IF lv_create = abap_false AND mo_db IS BOUND.
          lr_cur = mo_db->value( is_f = ls_f iv_num = cs_obj-num iv_key = lv_key ).
        ENDIF.
        DATA(lv_oldx) = ``.
        DATA(lv_same) = abap_false.
        IF lr_cur IS BOUND.
          ASSIGN lr_cur->* TO FIELD-SYMBOL(<lv_cur>).
          lv_oldx = lcl_val=>amount_ext( is_f = ls_f iv_val = <lv_cur>
                                         iv_waers = mo_db->currency( is_f = ls_f iv_num = cs_obj-num iv_key = lv_key ) ).
          lv_same = xsdbool( <lv_new> = <lv_cur> ).
          " SAP's value without its leading zeros (0600001 as 600001): what
          " Excel made of it, not a change. Taken as one it overwrote the
          " postal code, telephone number or account number of the record
          " with the shortened one - any field without a check table.
          IF lv_same = abap_false AND ls_f-inttype = 'C'
             AND zeros_only( iv_file = <lv_new> iv_sap = <lv_cur> ) = abap_true.
            zero_kept( is_f = ls_f iv_row = ls_r-row iv_file = <lv_new> iv_sap = <lv_cur> ).
            lv_same = abap_true.
          ENDIF.
        ELSE.
          lv_same = xsdbool( <lv_new> IS INITIAL ).
        ENDIF.
        IF lv_same = abap_true.
          CONTINUE.
        ENDIF.
        add_chg( EXPORTING is_chg = VALUE #( row = ls_r-row grp = ls_f-grp key = lv_key fld = ls_f new = lr_new
                                             oldx = lv_oldx
                                             newx = lcl_val=>amount_ext( is_f = ls_f iv_val = <lv_new> iv_waers = lv_waers )
                                             clear = xsdbool( <lv_new> IS INITIAL ) )
                 CHANGING  cs_obj = cs_obj ).
      ENDLOOP.
    ENDLOOP.

    " ---- Incoterms location. In S/4HANA the location of the Incoterms is
    " "Incoterms location 1" (INCO2_L); INCO2, the field of ECC and of the
    " LSMW files, only mirrors its first characters and SAP does not read it
    " on a posting. A file that gave INCO2 alone was refused: "Enter
    " incoterm location 1" [V2 860] (CCBJI, 10.12.2026). The value of INCO2
    " goes to INCO2_L too, where the file gives none for it.
    DATA(lt_i2) = cs_obj-chg.
    LOOP AT lt_i2 INTO DATA(ls_i2) WHERE clear = abap_false.
      IF ls_i2-fld-fld <> 'INCO2'.
        CONTINUE.
      ENDIF.
      DATA(ls_il) = lcl_cat=>by_name( |{ ls_i2-fld-tab }-INCO2_L| ).
      IF ls_il-name IS INITIAL
         OR line_exists( cs_obj-chg[ grp = ls_i2-grp key = ls_i2-key fld-name = ls_il-name ] ).
        CONTINUE.
      ENDIF.
      DATA lr_il  TYPE REF TO data.
      DATA lv_ile TYPE string.
      DATA lv_ilo TYPE string.
      CLEAR: lr_il, lv_ile, lv_ilo.
      lcl_val=>to_int( EXPORTING is_f = ls_il iv_in = ls_i2-newx IMPORTING er_val = lr_il ev_err = lv_ile ).
      IF lv_ile IS NOT INITIAL OR lr_il IS NOT BOUND.
        CONTINUE.
      ENDIF.
      ASSIGN lr_il->* TO FIELD-SYMBOL(<lv_il>).
      " What SAP has already is no change.
      IF mo_db IS BOUND AND cs_obj-exists = abap_true.
        DATA lr_ilc TYPE REF TO data.
        CLEAR lr_ilc.
        lr_ilc = mo_db->value( is_f = ls_il iv_num = cs_obj-num iv_key = ls_i2-key ).
        IF lr_ilc IS BOUND.
          ASSIGN lr_ilc->* TO FIELD-SYMBOL(<lv_ilc>).
          IF <lv_ilc> = <lv_il>.
            CONTINUE.
          ENDIF.
          lv_ilo = lcl_val=>to_ext( is_f = ls_il iv_val = <lv_ilc> ).
        ENDIF.
      ENDIF.
      add_chg( EXPORTING is_chg = VALUE #( row = ls_i2-row grp = ls_i2-grp key = ls_i2-key fld = ls_il new = lr_il
                                           oldx = lv_ilo newx = lcl_val=>to_ext( is_f = ls_il iv_val = <lv_il> ) )
               CHANGING  cs_obj = cs_obj ).
    ENDLOOP.

    " ---- a new entry of a part whose keys may all be blank (dunning data
    " without a dunning area) that no value of the file goes to: the row's
    " company code alone does not ask for one.
    LOOP AT cs_obj-ent INTO DATA(ls_oe) WHERE task = gc_ins.
      DATA(lv_oi) = sy-tabix.
      IF lcl_cat=>keys_optional( ls_oe-grp ) = abap_false
         OR line_exists( cs_obj-chg[ grp = ls_oe-grp key = ls_oe-key ] ).
        CONTINUE.
      ENDIF.
      DATA(lv_own) = substring_after( val = ls_oe-key sub = `|` occ = -1 ).
      IF lv_own IS INITIAL.
        DELETE cs_obj-ent INDEX lv_oi.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD copy_area.
    IF mv_copy = 0 OR mo_db IS NOT BOUND OR cs_obj-exists = abap_false.
      RETURN.
    ENDIF.
    DATA(lv_ag)   = COND ty_grp( WHEN gc_side = 'C' THEN 'SALE' ELSE 'PURC' ).
    DATA(ls_ag)   = lcl_cat=>grp( lv_ag ).
    DATA(lv_what) = to_lower( ls_ag-text ).
    DATA(lt_kn)   = lcl_cat=>key_names( lv_ag ).
    DATA(lv_keys) = concat_lines_of( table = lt_kn sep = `/` ).
    " The copies of this record so far: new key and the key copied from.
    TYPES: BEGIN OF ty_done,
             new TYPE string,
             ref TYPE string,
             row TYPE i,
           END OF ty_done.
    DATA lt_done TYPE STANDARD TABLE OF ty_done WITH EMPTY KEY.
    DATA ls_fake TYPE ty_row.
    DATA lt_part TYPE string_table.
    DATA lv_from TYPE string.
    DATA lv_ref  TYPE string.
    DATA lv_new  TYPE string.
    DATA lv_refx TYPE string.
    DATA lv_newx TYPE string.
    DATA lv_have TYPE string.
    DATA lv_nf   TYPE i.
    DATA lv_np   TYPE i.
    DATA lv_fpart TYPE abap_bool.
    LOOP AT cs_obj-rows INTO DATA(ls_r).
      " Nothing of one row reaches the next.
      CLEAR: ls_fake, lt_part, lv_from, lv_ref, lv_new, lv_refx, lv_newx, lv_have, lv_nf, lv_np.
      lv_from = condense( cell( is_row = ls_r iv_idx = mv_copy ) ).
      IF lv_from IS INITIAL.
        CONTINUE.
      ENDIF.
      " ---- the new one: the row's own key columns
      lv_new = row_key( is_row = ls_r iv_grp = lv_ag ).
      IF lv_new CO '|'.
        mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_ag-text iv_field = gc_copy
                     iv_new = lv_from iv_type = 'E'
                     iv_msg = |{ gc_copy } says { lv_from }, but the row does not name the new { lv_what }. | &&
                              |Fill { lv_keys }| ).
        cs_obj-err = abap_true.
        CONTINUE.
      ENDIF.
      " ---- the one to copy from, read as a key cell of the file is read
      " (0801/Z1/Z0; a part Excel shortened gets its zeros back)
      SPLIT lv_from AT `/` INTO TABLE lt_part.
      IF lines( lt_part ) <> lines( lt_kn ).
        mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_ag-text iv_field = gc_copy
                     iv_new = lv_from iv_type = 'E'
                     iv_msg = |{ gc_copy } "{ lv_from }" does not name a { lv_what }. | &&
                              |Give its key as { lv_keys }| ).
        cs_obj-err = abap_true.
        CONTINUE.
      ENDIF.
      ls_fake = ls_r.
      LOOP AT lt_kn INTO DATA(lv_kn).
        DATA(lv_kx) = sy-tabix.
        DATA(lv_ci) = col_of( lv_kn ).
        IF lv_ci = 0.
          " said by CHECK_COLS; the file is not read without the column
          CONTINUE.
        ENDIF.
        WHILE lines( ls_fake-cells ) < lv_ci.
          APPEND `` TO ls_fake-cells.
        ENDWHILE.
        READ TABLE lt_part INTO DATA(lv_part) INDEX lv_kx.
        IF sy-subrc = 0.
          lv_part = condense( lv_part ).
          MODIFY ls_fake-cells FROM lv_part INDEX lv_ci.
        ENDIF.
        CLEAR lv_part.
      ENDLOOP.
      lv_ref  = row_key( is_row = ls_fake iv_grp = lv_ag ).
      lv_refx = replace( val = lv_ref sub = `|` with = `/` occ = 0 ).
      lv_newx = replace( val = lv_new sub = `|` with = `/` occ = 0 ).
      " ---- a row as the download wrote it: COPY_FROM is its own sales
      " area. Nothing to copy - the row is a change of that one, or no
      " change at all. Only a NEW one cannot be its own source.
      IF lv_ref = lv_new.
        IF line_exists( cs_obj-ent[ grp = lv_ag key = lv_new task = gc_ins ] ).
          mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_ag-text iv_field = gc_copy
                       iv_new = lv_from iv_type = 'E'
                       iv_msg = |{ gc_copy } names the { lv_what } of the row itself ({ lv_refx }). | &&
                                |Give the one to copy from| ).
          cs_obj-err = abap_true.
        ENDIF.
        CONTINUE.
      ENDIF.
      " ---- once per new one; two rows that copy it from different ones
      " contradict each other
      READ TABLE lt_done INTO DATA(ls_done) WITH KEY new = lv_new.
      IF sy-subrc = 0.
        IF ls_done-ref <> lv_ref.
          mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_ag-text iv_field = gc_copy
                       iv_new = lv_from iv_type = 'E'
                       iv_msg = |Row { ls_done-row } copies { lv_newx } from another { lv_what } than this row ({ lv_refx })| ).
          cs_obj-err = abap_true.
        ENDIF.
        CLEAR ls_done.
        CONTINUE.
      ENDIF.
      CLEAR ls_done.
      " ---- the new one has to be new, the other one there
      READ TABLE cs_obj-ent INTO DATA(ls_ae) WITH KEY grp = lv_ag key = lv_new.
      IF sy-subrc <> 0.
        " the row's key was refused by COMPARE, with its reason
        CONTINUE.
      ENDIF.
      IF ls_ae-task <> gc_ins.
        mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_ag-text iv_field = gc_copy
                     iv_new = lv_from iv_type = 'I'
                     iv_msg = |The record has { lv_what } { lv_newx } already - nothing is copied to it from { lv_refx }| ).
        CLEAR ls_ae.
        CONTINUE.
      ENDIF.
      CLEAR ls_ae.
      IF mo_db->rec( iv_grp = lv_ag iv_num = cs_obj-num iv_key = lv_ref ) IS NOT BOUND.
        LOOP AT mo_db->records( iv_grp = lv_ag iv_num = cs_obj-num ) INTO DATA(ls_hr).
          DATA(lv_hk) = replace( val = ls_hr-key sub = `|` with = `/` occ = 0 ).
          lv_have = COND #( WHEN lv_have IS INITIAL THEN lv_hk ELSE |{ lv_have }, { lv_hk }| ).
        ENDLOOP.
        mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_ag-text iv_field = gc_copy
                     iv_new = lv_from iv_type = 'E'
                     iv_msg = |The record has no { lv_what } { lv_refx } to copy from - { lv_newx } is not created. | &&
                              |The record has: { lv_have }| ).
        cs_obj-err = abap_true.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( new = lv_new ref = lv_ref row = ls_r-row ) TO lt_done.

      " ---- its fields. What the row gives for the new one stays; the
      " deletion flag is not copied.
      LOOP AT lcl_cat=>all( ) INTO DATA(ls_f) WHERE grp = lv_ag AND key = abap_false.
        IF ls_f-fld = 'LOEVM'
           OR line_exists( cs_obj-chg[ grp = lv_ag key = lv_new fld-name = ls_f-name ] ).
          CONTINUE.
        ENDIF.
        DATA(lr_v) = mo_db->value( is_f = ls_f iv_num = cs_obj-num iv_key = lv_ref ).
        IF lr_v IS NOT BOUND.
          CONTINUE.
        ENDIF.
        ASSIGN lr_v->* TO FIELD-SYMBOL(<lv_v>).
        IF <lv_v> IS INITIAL.
          CONTINUE.
        ENDIF.
        add_chg( EXPORTING is_chg = VALUE #( row = ls_r-row grp = lv_ag key = lv_new fld = ls_f new = lr_v
                                             copied = abap_true
                                             newx = lcl_val=>amount_ext(
                                                      is_f = ls_f iv_val = <lv_v>
                                                      iv_waers = mo_db->currency( is_f = ls_f iv_num = cs_obj-num
                                                                                  iv_key = lv_ref ) ) )
                 CHANGING  cs_obj = cs_obj ).
        lv_nf = lv_nf + 1.
      ENDLOOP.
      " What was copied and hangs on an organisational unit has to fit the
      " new sales area.
      area_fit( EXPORTING iv_row = ls_r-row iv_new = lv_new iv_ref = lv_ref
                CHANGING  cs_obj = cs_obj ).

      " ---- its partner functions: SAP's interface does not add the
      " mandatory ones itself (CMD_API 100 "Mandatory partner role is
      " missing for sales area"). One the file names for the new sales
      " area stays as the file has it.
      " A row that names partner functions for the new one itself - the
      " columns of the download for the mandatory ones - decides them:
      " none is copied then. The partner functions of the one copied from
      " often do not belong to the new one (other customers that are not
      " created there - CCBJI, M4R, 24.12.2026: "it is taking the partners
      " which are there").
      CLEAR lv_fpart.
      LOOP AT cs_obj-ent INTO DATA(ls_fe) WHERE grp = 'PART'.
        IF strlen( ls_fe-key ) > strlen( lv_new ) + 1
           AND substring( val = ls_fe-key len = strlen( lv_new ) + 1 ) = |{ lv_new }\||.
          lv_fpart = abap_true.
          EXIT.
        ENDIF.
      ENDLOOP.
      LOOP AT mo_db->records( iv_grp = 'PART' iv_num = cs_obj-num ) INTO DATA(ls_pr).
        IF lv_fpart = abap_true.
          EXIT.
        ENDIF.
        " of the one copied from: its keys come first in the entry's key
        IF strlen( ls_pr-key ) <= strlen( lv_ref ) + 1.
          CONTINUE.
        ENDIF.
        IF substring( val = ls_pr-key len = strlen( lv_ref ) + 1 ) <> |{ lv_ref }\||.
          CONTINUE.
        ENDIF.
        DATA(lv_pk) = lv_new && substring( val = ls_pr-key off = strlen( lv_ref ) ).
        IF line_exists( cs_obj-ent[ grp = 'PART' key = lv_pk ] ).
          CONTINUE.
        ENDIF.
        APPEND VALUE #( grp = 'PART' key = lv_pk task = gc_ins row = ls_r-row ) TO cs_obj-ent.
        LOOP AT lcl_cat=>all( ) INTO ls_f WHERE grp = 'PART' AND key = abap_false.
          DATA(lr_pv) = mo_db->value( is_f = ls_f iv_num = cs_obj-num iv_key = ls_pr-key ).
          IF lr_pv IS NOT BOUND.
            CONTINUE.
          ENDIF.
          ASSIGN lr_pv->* TO FIELD-SYMBOL(<lv_pv>).
          IF <lv_pv> IS INITIAL.
            CONTINUE.
          ENDIF.
          add_chg( EXPORTING is_chg = VALUE #( row = ls_r-row grp = 'PART' key = lv_pk fld = ls_f new = lr_pv
                                               copied = abap_true
                                               newx = lcl_val=>to_ext( is_f = ls_f iv_val = <lv_pv> ) )
                   CHANGING  cs_obj = cs_obj ).
        ENDLOOP.
        lv_np = lv_np + 1.
      ENDLOOP.

      mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_ag-text iv_field = gc_copy
                   iv_new = lv_from iv_type = 'I'
                   iv_msg = |{ lv_newx } is new for this record: it is created as a copy of { lv_refx }. | &&
                            COND string(
                              WHEN lv_fpart = abap_true
                              THEN |Copied: { lv_nf } field(s); texts are not copied. | &&
                                   |The partner functions of { lv_newx } are the ones the file gives: none is copied. |
                              ELSE |Copied: { lv_nf } field(s) and { lv_np } partner function(s); texts are not copied. | ) &&
                            |A value that does not fit the new { lv_what } is named below. | &&
                            |Give the right one in a column of its own| ).
      CLEAR lv_fpart.
      CLEAR: ls_fake, lt_part, lv_from, lv_ref, lv_new, lv_refx, lv_newx, lv_have, lv_nf, lv_np.
    ENDLOOP.
  ENDMETHOD.

  METHOD area_fit.
    IF gc_side <> 'C'.
      RETURN.
    ENDIF.
    DATA: lv_vkorg TYPE vkorg,
          lv_vtweg TYPE vtweg,
          lv_spart TYPE spart,
          lv_off   TYPE vkbur,
          lv_offc  TYPE abap_bool,
          lv_offok TYPE abap_bool.
    CLEAR: lv_vkorg, lv_vtweg, lv_spart, lv_off, lv_offc, lv_offok.
    SPLIT iv_new AT `|` INTO DATA(lv_k1) DATA(lv_k2) DATA(lv_k3).
    " A key that is longer than its field names no sales area SAP has:
    " COMPARE and SAP say so; nothing to look up here.
    IF strlen( lv_k1 ) > 4 OR strlen( lv_k2 ) > 2 OR strlen( lv_k3 ) > 2.
      RETURN.
    ENDIF.
    lv_vkorg = lv_k1.
    lv_vtweg = lv_k2.
    lv_spart = lv_k3.
    DATA(lv_newx) = replace( val = iv_new sub = `|` with = `/` occ = 0 ).
    DATA(lv_refx) = replace( val = iv_ref sub = `|` with = `/` occ = 0 ).

    " ---- what is assigned to the new sales area
    DATA lt_off TYPE STANDARD TABLE OF vkbur WITH EMPTY KEY.
    DATA lt_grp TYPE STANDARD TABLE OF vkgrp WITH EMPTY KEY.
    DATA lt_wrk TYPE STANDARD TABLE OF werks_d WITH EMPTY KEY.
    CLEAR: lt_off, lt_grp, lt_wrk.
    SELECT vkbur FROM tvkbz
      WHERE vkorg = @lv_vkorg AND vtweg = @lv_vtweg AND spart = @lv_spart
      ORDER BY vkbur INTO TABLE @lt_off.
    SELECT werks FROM tvkwz
      WHERE vkorg = @lv_vkorg AND vtweg = @lv_vtweg
      ORDER BY werks INTO TABLE @lt_wrk.

    " ---- the sales office the new sales area will have: the file's or
    " the copied one. The sales group hangs on it.
    LOOP AT cs_obj-chg INTO DATA(ls_o) WHERE grp = 'SALE' AND key = iv_new AND clear = abap_false.
      IF ls_o-fld-fld <> 'VKBUR'.
        CONTINUE.
      ENDIF.
      ASSIGN ls_o-new->* TO FIELD-SYMBOL(<lv_o>).
      IF strlen( condense( CONV string( <lv_o> ) ) ) <= 4.
        lv_off = <lv_o>.
      ENDIF.
      lv_offc = ls_o-copied.
    ENDLOOP.
    " A copied office fits when it is assigned to the new sales area; one
    " the file gives is SAP's to judge and taken as it is.
    lv_offok = xsdbool( lv_offc = abap_false OR line_exists( lt_off[ table_line = lv_off ] ) ).
    IF lv_off IS NOT INITIAL AND lv_offok = abap_true.
      SELECT vkgrp FROM tvbvk WHERE vkbur = @lv_off ORDER BY vkgrp INTO TABLE @lt_grp.
    ENDIF.

    LOOP AT cs_obj-chg INTO DATA(ls_c) WHERE grp = 'SALE' AND key = iv_new AND copied = abap_true.
      DATA: lv_fits TYPE abap_bool,
            lv_list TYPE string,
            lv_chk  TYPE string,
            lv_n    TYPE i.
      CLEAR: lv_fits, lv_list, lv_chk, lv_n.
      ASSIGN ls_c-new->* TO FIELD-SYMBOL(<lv_v>).
      DATA(lv_val) = condense( CONV string( <lv_v> ) ).
      CASE ls_c-fld-fld.
        WHEN 'VKBUR'.
          lv_chk  = `TVKBZ`.
          lv_fits = xsdbool( line_exists( lt_off[ table_line = CONV vkbur( lv_val ) ] ) ).
          LOOP AT lt_off INTO DATA(lv_lo) TO 20.
            lv_list = COND #( WHEN lv_list IS INITIAL THEN lv_lo ELSE |{ lv_list }, { lv_lo }| ).
          ENDLOOP.
          lv_n = lines( lt_off ).
        WHEN 'VKGRP'.
          lv_chk  = `TVBVK`.
          lv_fits = xsdbool( lv_offok = abap_true AND line_exists( lt_grp[ table_line = CONV vkgrp( lv_val ) ] ) ).
          LOOP AT lt_grp INTO DATA(lv_lg) TO 20.
            lv_list = COND #( WHEN lv_list IS INITIAL THEN lv_lg ELSE |{ lv_list }, { lv_lg }| ).
          ENDLOOP.
          lv_n = lines( lt_grp ).
        WHEN 'VWERK'.
          lv_chk  = `TVKWZ`.
          lv_fits = xsdbool( line_exists( lt_wrk[ table_line = CONV werks_d( lv_val ) ] ) ).
          LOOP AT lt_wrk INTO DATA(lv_lw) TO 20.
            lv_list = COND #( WHEN lv_list IS INITIAL THEN lv_lw ELSE |{ lv_list }, { lv_lw }| ).
          ENDLOOP.
          lv_n = lines( lt_wrk ).
        WHEN OTHERS.
          CONTINUE.
      ENDCASE.
      IF lv_fits = abap_true.
        CONTINUE.
      ENDIF.
      IF lv_n > 20.
        lv_list = |{ lv_list } ... ({ lv_n } in all)|.
      ENDIF.
      mo_log->add( iv_row = iv_row iv_obj = cs_obj-tag iv_part = lcl_cat=>grp( 'SALE' )-text
                   iv_field = ls_c-fld-name iv_new = ls_c-newx iv_type = 'E'
                   iv_msg = |Copied from { lv_refx }, "{ lv_val }" does not fit { lv_newx }: it is not assigned there (table { lv_chk }). | &&
                            COND string(
                              WHEN ls_c-fld-fld = 'VKGRP' AND ( lv_offok = abap_false OR lv_off IS INITIAL )
                              THEN |Give the sales group of the new sales office in column { ls_c-fld-name }, or { gc_wipe } to leave it empty|
                              WHEN lv_list IS INITIAL
                              THEN |Give the value for { lv_newx } in column { ls_c-fld-name }, or { gc_wipe } to leave it empty - nothing is assigned yet|
                              ELSE |Give the value for { lv_newx } in column { ls_c-fld-name } (assigned: { lv_list }), or { gc_wipe } to leave it empty| ) ).
      cs_obj-err = abap_true.
    ENDLOOP.
  ENDMETHOD.

  METHOD validate.
    " Every value that goes to SAP is checked against its check table and
    " fixed values, with the other fields of the same record as context.
    LOOP AT cs_obj-chg INTO DATA(ls_c) WHERE clear = abap_false.
      DATA(lv_cix) = sy-tabix.
      DATA lt_ctx TYPE lcl_chk=>tt_ctx.
      CLEAR lt_ctx.
      " the record as it is
      IF mo_db IS BOUND AND cs_obj-exists = abap_true.
        DATA lr_rec TYPE REF TO data.
        lr_rec = mo_db->rec( iv_grp = ls_c-fld-grp iv_num = cs_obj-num iv_key = ls_c-key ).
        IF lr_rec IS BOUND.
          ASSIGN lr_rec->* TO FIELD-SYMBOL(<ls_rec>).
          DATA(lo_s) = CAST cl_abap_structdescr( cl_abap_typedescr=>describe_by_data( <ls_rec> ) ).
          LOOP AT lo_s->components INTO DATA(ls_comp).
            ASSIGN COMPONENT ls_comp-name OF STRUCTURE <ls_rec> TO FIELD-SYMBOL(<lv_rc>).
            IF sy-subrc = 0 AND ls_comp-type_kind CA 'CNDTg'.
              INSERT VALUE #( fld = ls_comp-name val = condense( CONV string( <lv_rc> ) ) ) INTO TABLE lt_ctx.
            ENDIF.
          ENDLOOP.
        ENDIF.
      ENDIF.
      " what the file sends, on top
      LOOP AT cs_obj-chg INTO DATA(ls_o) WHERE grp = ls_c-grp AND key = ls_c-key.
        ASSIGN ls_o-new->* TO FIELD-SYMBOL(<lv_o>).
        DELETE lt_ctx WHERE fld = ls_o-fld-fld.
        INSERT VALUE #( fld = ls_o-fld-fld val = condense( CONV string( <lv_o> ) ) ) INTO TABLE lt_ctx.
      ENDLOOP.
      " and the keys of the record
      DATA(lt_kn) = lcl_cat=>key_names( ls_c-grp ).
      SPLIT ls_c-key AT `|` INTO TABLE DATA(lt_kv).
      DATA lv_kx TYPE i.
      CLEAR lv_kx.
      LOOP AT lt_kn INTO DATA(lv_kn).
        lv_kx = lv_kx + 1.
        DATA(lv_kf) = CONV fieldname( substring_after( val = lv_kn sub = `-` ) ).
        IF NOT line_exists( lt_ctx[ fld = lv_kf ] ).
          INSERT VALUE #( fld = lv_kf val = VALUE #( lt_kv[ lv_kx ] OPTIONAL ) ) INTO TABLE lt_ctx.
        ENDIF.
      ENDLOOP.

      " The country, region and language of a record stand in its address
      " (ADRC), not in the general data the file can send - and many check
      " tables of the general data are keyed by them (the instruction key
      " by country). For a new record they are nowhere else.
      DATA(lt_am) = VALUE string_table( ( `LAND1=COUNTRY` ) ( `REGIO=REGION` ) ( `SPRAS=LANGU` ) ).
      LOOP AT lt_am INTO DATA(lv_am).
        SPLIT lv_am AT `=` INTO DATA(lv_gen) DATA(lv_adr).
        DATA lv_av TYPE string.
        CLEAR lv_av.
        " an own value of this part stays, except the general data's
        IF ls_c-grp <> 'CENT' AND line_exists( lt_ctx[ fld = CONV fieldname( lv_gen ) ] ).
          CONTINUE.
        ENDIF.
        LOOP AT cs_obj-chg INTO DATA(ls_ac) WHERE grp = 'ADDR' AND clear = abap_false.
          IF ls_ac-fld-fld = lv_adr.
            ASSIGN ls_ac-new->* TO FIELD-SYMBOL(<lv_ac>).
            lv_av = condense( CONV string( <lv_ac> ) ).
          ENDIF.
        ENDLOOP.
        IF lv_av IS INITIAL AND mo_db IS BOUND AND cs_obj-exists = abap_true.
          DATA lr_av TYPE REF TO data.
          CLEAR lr_av.
          lr_av = mo_db->value( is_f = lcl_cat=>by_name( |ADRC-{ lv_adr }| ) iv_num = cs_obj-num iv_key = `` ).
          IF lr_av IS BOUND.
            ASSIGN lr_av->* TO FIELD-SYMBOL(<lv_av>).
            lv_av = condense( CONV string( <lv_av> ) ).
          ENDIF.
        ENDIF.
        IF lv_av IS NOT INITIAL.
          DELETE lt_ctx WHERE fld = lv_gen.
          INSERT VALUE #( fld = CONV fieldname( lv_gen ) val = lv_av ) INTO TABLE lt_ctx.
        ENDIF.
      ENDLOOP.

      ASSIGN ls_c-new->* TO FIELD-SYMBOL(<lv_v>).
      DATA(lv_val) = condense( CONV string( <lv_v> ) ).
      " A code Excel shortened whose check table has a second key - region
      " 1 of country JP is 01. Here the rest of the record is known.
      IF ls_c-fld-inttype = 'C'.
        DATA(lv_fix) = lcl_chk=>norm( is_f = ls_c-fld iv_val = lv_val it_ctx = lt_ctx ).
        " No check table to read the zeros from: SAP's own rule for the
        " field, where it has one (postal code length of the country ...).
        IF lv_fix = lv_val.
          DATA lv_zwhy TYPE string.
          CLEAR lv_zwhy.
          DATA(lv_zr) = zero_rule( EXPORTING is_f = ls_c-fld iv_cell = lv_val it_ctx = lt_ctx
                                   IMPORTING ev_why = lv_zwhy ).
          IF lv_zr IS NOT INITIAL AND lv_zr <> lv_val.
            mo_log->add( iv_row = ls_c-row iv_obj = cs_obj-tag iv_field = ls_c-fld-name iv_new = lv_zr iv_type = 'I'
                         iv_msg = |Leading zeros restored: "{ lv_val }" of the file is read as "{ lv_zr }" - | &&
                                  |{ lv_zwhy }. Format the column as text in Excel to keep the zeros| ).
            lv_fix = lv_zr.
          ENDIF.
          CLEAR: lv_zr, lv_zwhy.
        ENDIF.
        IF lv_fix <> lv_val.
          <lv_v> = lv_fix.
          lv_val = lv_fix.
          " Read so, it may be what SAP has already: then it is no change.
          IF mo_db IS BOUND AND cs_obj-exists = abap_true.
            DATA(lr_same) = mo_db->value( is_f = ls_c-fld iv_num = cs_obj-num iv_key = ls_c-key ).
            IF lr_same IS BOUND.
              ASSIGN lr_same->* TO FIELD-SYMBOL(<lv_same>).
              IF <lv_same> = <lv_v>.
                DELETE cs_obj-chg INDEX lv_cix.
                CONTINUE.
              ENDIF.
            ENDIF.
          ENDIF.
          ls_c-newx = lcl_val=>to_ext( is_f = ls_c-fld iv_val = <lv_v> ).
          MODIFY cs_obj-chg FROM ls_c INDEX lv_cix TRANSPORTING newx.
        ENDIF.
      ENDIF.
      DATA(lv_msg) = lcl_chk=>check( is_f = ls_c-fld iv_val = lv_val it_ctx = lt_ctx ).
      IF lv_msg IS NOT INITIAL.
        mo_log->add( iv_row = ls_c-row iv_obj = cs_obj-tag iv_field = ls_c-fld-name iv_new = ls_c-newx
                     iv_type = 'E' iv_msg = lv_msg ).
        cs_obj-err = abap_true.
      ENDIF.
    ENDLOOP.

    " ---- business partner: a field of a person on an organisation, or the
    " other way round. SAP does not take it; said here it names the column.
    LOOP AT cs_obj-chg INTO DATA(ls_bg) WHERE grp = 'BPGN' AND clear = abap_false.
      DATA(lv_bneed) = SWITCH bu_type( ls_bg-fld-sub WHEN 'BP_PERSON'       THEN '1'
                                                     WHEN 'BP_ORGANIZATION' THEN '2'
                                                     WHEN 'BP_GROUP'        THEN '3' ).
      IF lv_bneed IS INITIAL.
        CONTINUE.
      ENDIF.
      " A new partner is created as an organisation (see BUILD).
      DATA(lv_bis) = COND bu_type( WHEN cs_obj-exists = abap_false THEN gc_org ).
      IF cs_obj-exists = abap_true AND mo_db IS BOUND.
        DATA(lr_bg) = mo_db->rec( iv_grp = 'BPGN' iv_num = cs_obj-num iv_key = `` ).
        IF lr_bg IS BOUND.
          ASSIGN lr_bg->* TO FIELD-SYMBOL(<ls_bg>).
          ASSIGN COMPONENT 'TYPE' OF STRUCTURE <ls_bg> TO FIELD-SYMBOL(<lv_bty>).
          IF sy-subrc = 0.
            lv_bis = <lv_bty>.
          ENDIF.
        ENDIF.
      ENDIF.
      IF lv_bis IS NOT INITIAL AND lv_bis <> lv_bneed.
        DATA(lv_bneedt) = SWITCH string( lv_bneed WHEN '1' THEN `a person` WHEN '2' THEN `an organisation`
                                                  ELSE `a group` ).
        DATA(lv_bist)   = SWITCH string( lv_bis   WHEN '1' THEN `a person` WHEN '2' THEN `an organisation`
                                                  ELSE `a group` ).
        mo_log->add( iv_row = ls_bg-row iv_obj = cs_obj-tag iv_part = lcl_cat=>grp( 'BPGN' )-text
                     iv_field = ls_bg-fld-name iv_new = ls_bg-newx iv_type = 'E'
                     iv_msg = |{ ls_bg-fld-name } is a field of { lv_bneedt }, but this business partner is | &&
                              |{ lv_bist } - leave the cell empty for it| ).
        cs_obj-err = abap_true.
      ENDIF.
    ENDLOOP.

    " ---- withholding tax: an exemption period that ends before it starts.
    " SAP refuses the whole record for it with "Enter a valid date interval
    " in line EXEMPT" and no word on which line (Cipla, CIMMRA, 28.11.2026).
    DATA(lv_wtab) = lcl_cat=>grp( 'WTAX' )-tab.
    LOOP AT cs_obj-ent INTO DATA(ls_we) WHERE grp = 'WTAX' AND task <> gc_del.
      DATA: lv_wfrom TYPE d,
            lv_wto   TYPE d.
      CLEAR: lv_wfrom, lv_wto.
      DATA(lt_wn) = VALUE string_table( ( `WT_EXDF` ) ( `WT_EXDT` ) ).
      LOOP AT lt_wn INTO DATA(lv_wn).
        DATA lr_wv TYPE REF TO data.
        CLEAR lr_wv.
        LOOP AT cs_obj-chg INTO DATA(ls_wc) WHERE grp = 'WTAX' AND key = ls_we-key.
          IF ls_wc-fld-fld = lv_wn.
            lr_wv = ls_wc-new.
          ENDIF.
        ENDLOOP.
        IF lr_wv IS NOT BOUND AND mo_db IS BOUND AND cs_obj-exists = abap_true.
          DATA(ls_wf) = lcl_cat=>by_name( |{ lv_wtab }-{ lv_wn }| ).
          IF ls_wf-name IS NOT INITIAL.
            lr_wv = mo_db->value( is_f = ls_wf iv_num = cs_obj-num iv_key = ls_we-key ).
          ENDIF.
        ENDIF.
        IF lr_wv IS BOUND.
          ASSIGN lr_wv->* TO FIELD-SYMBOL(<lv_wv>).
          IF lv_wn = `WT_EXDF`.
            lv_wfrom = <lv_wv>.
          ELSE.
            lv_wto = <lv_wv>.
          ENDIF.
        ENDIF.
      ENDLOOP.
      IF lv_wfrom IS NOT INITIAL AND lv_wto IS NOT INITIAL AND lv_wfrom > lv_wto.
        mo_log->add( iv_row = ls_we-row iv_obj = cs_obj-tag iv_part = `Withholding tax` iv_field = ls_we-key
                     iv_type = 'E'
                     iv_msg = |The exemption period ends before it starts ({ lv_wfrom DATE = ISO } to | &&
                              |{ lv_wto DATE = ISO }) - SAP refuses the record for it| ).
        cs_obj-err = abap_true.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD need_values.
    DATA(lv_what) = COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` ).
    " Nothing wrong with the record so far: where a company code, sales
    " area or purchasing organisation new for it lacks what it needs, SAP
    " is asked - without posting - for the whole list (see PROBE).
    DATA(lv_clean) = xsdbool( cs_obj-err = abap_false AND cs_obj-exists = abap_true ).
    " ---- a new record: its name and its country. A column the file does
    " not have at all is said by CHECK_COLS; here it is the empty cell.
    IF cs_obj-exists = abap_false AND p_crt = abap_true.
      DATA(lt_gen) = VALUE string_table( ( `ADRC-NAME1` ) ( `ADRC-COUNTRY` ) ).
      LOOP AT lt_gen INTO DATA(lv_gen).
        IF col_of( lv_gen ) = 0 OR line_exists( cs_obj-chg[ fld-name = lv_gen ] ).
          CONTINUE.
        ENDIF.
        mo_log->add( iv_row = cs_obj-row iv_obj = cs_obj-tag iv_part = lcl_cat=>grp( 'ADDR' )-text
                     iv_field = lv_gen iv_type = 'E'
                     iv_msg = |{ lv_gen } is empty - a new { lv_what } needs it| ).
        cs_obj-err = abap_true.
      ENDLOOP.
    ENDIF.
    " ---- a new record: an account group column that says another group
    " than the selection screen. The record is created with the screen's
    " (number range, grouping and roles follow it); a different one in the
    " file would have been sent over it.
    IF cs_obj-exists = abap_false AND p_crt = abap_true.
      DATA(lv_ktn) = COND string( WHEN gc_side = 'C' THEN `KNA1-KTOKD` ELSE `LFA1-KTOKK` ).
      LOOP AT cs_obj-chg INTO DATA(ls_kt) WHERE fld-name = lv_ktn.
        IF to_upper( condense( ls_kt-newx ) ) <> to_upper( condense( CONV string( p_ktogr ) ) ).
          mo_log->add( iv_row = ls_kt-row iv_obj = cs_obj-tag iv_field = lv_ktn iv_new = ls_kt-newx iv_type = 'E'
                       iv_msg = |The file says account group { ls_kt-newx }, the selection screen { p_ktogr } - a new | &&
                                |{ lv_what } is created with the one on the screen. Make them the same, or remove | &&
                                |the column| ).
          cs_obj-err = abap_true.
        ENDIF.
      ENDLOOP.
    ENDIF.

    " ---- a company code the record does not have yet (new record or
    " not): its reconciliation account.
    DATA(lv_ak) = COND string( WHEN gc_side = 'C' THEN `KNB1-AKONT` ELSE `LFB1-AKONT` ).
    LOOP AT cs_obj-ent INTO DATA(ls_e) WHERE grp = 'COMP' AND task = gc_ins.
      IF line_exists( cs_obj-chg[ grp = 'COMP' key = ls_e-key fld-name = lv_ak ] ).
        CONTINUE.
      ENDIF.
      mo_log->add( iv_row = ls_e-row iv_obj = cs_obj-tag iv_part = lcl_cat=>grp( 'COMP' )-text
                   iv_field = lv_ak iv_type = 'E'
                   iv_msg = COND string(
                     WHEN cs_obj-exists = abap_true
                     THEN |Company code { ls_e-key } is new for this { lv_what } - to add it the row needs its | &&
                          |reconciliation account ({ lv_ak }). If the company code is a typing error, correct it|
                     ELSE |{ lv_ak } is empty - company code { ls_e-key } of a new { lv_what } needs its | &&
                          |reconciliation account| ) ).
      cs_obj-err = abap_true.
      IF lv_clean = abap_true.
        cs_obj-probe = abap_true.
      ENDIF.
    ENDLOOP.

    " ---- a sales area / purchasing organisation an existing record does
    " not have yet, and nothing for it in the row: sent so, SAP would be
    " asked for an empty one. It needs its data - copied (COPY_FROM) or in
    " columns of the file. A typing error in a key shows here as well.
    DATA(lv_ag) = COND ty_grp( WHEN gc_side = 'C' THEN 'SALE' ELSE 'PURC' ).
    LOOP AT cs_obj-ent INTO DATA(ls_ae) WHERE grp = lv_ag AND task = gc_ins.
      IF cs_obj-exists = abap_false OR line_exists( cs_obj-chg[ grp = lv_ag key = ls_ae-key ] ).
        CONTINUE.
      ENDIF.
      DATA(lv_awhat) = to_lower( lcl_cat=>grp( lv_ag )-text ).
      " Nothing else wrong with the record: SAP is asked what the new one
      " needs, and the list names each field to add (see PROBE).
      IF lv_clean = abap_true.
        cs_obj-probe = abap_true.
      ENDIF.
      mo_log->add( iv_row = ls_ae-row iv_obj = cs_obj-tag iv_part = lcl_cat=>grp( lv_ag )-text
                   iv_field = replace( val = ls_ae-key sub = `|` with = `/` occ = 0 ) iv_type = 'E'
                   iv_msg = |This { lv_awhat } is new for this { lv_what } and the row gives no data for it. | &&
                            |To add it: name the { lv_awhat } to copy from in column { gc_copy }, or add the columns of its fields. | &&
                            |If it is a typing error, correct it| ).
      cs_obj-err = abap_true.
    ENDLOOP.
  ENDMETHOD.

  " ---- generic access to the API structure -----------------------------

  METHOD sub.
    IF ir IS NOT BOUND.
      RETURN.
    ENDIF.
    ASSIGN ir->* TO FIELD-SYMBOL(<ls_s>).
    SPLIT iv_path AT `-` INTO TABLE DATA(lt_p).
    LOOP AT lt_p INTO DATA(lv_p).
      ASSIGN COMPONENT lv_p OF STRUCTURE <ls_s> TO FIELD-SYMBOL(<lv_c>).
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
      ASSIGN <lv_c> TO <ls_s>.
    ENDLOOP.
    GET REFERENCE OF <ls_s> INTO rr.
  ENDMETHOD.

  METHOD put.
    DATA(lr) = sub( ir = ir iv_path = iv_path ).
    IF lr IS BOUND.
      ASSIGN lr->* TO FIELD-SYMBOL(<lv>).
      <lv> = iv_val.
    ENDIF.
  ENDMETHOD.

  METHOD new_line.
    FIELD-SYMBOLS <lt> TYPE STANDARD TABLE.
    ASSIGN ir_tab->* TO <lt>.
    IF sy-subrc = 0.
      DATA lr_new TYPE REF TO data.
      APPEND INITIAL LINE TO <lt> REFERENCE INTO lr_new.
      rr = lr_new.
    ENDIF.
  ENDMETHOD.

  METHOD set_field.
    " DATA-<component> takes the value, DATAX-<component> says "change it".
    " A value that finds no place is said so (SKIP) - returned from here in
    " silence it was not sent and the list still said "Changed".
    DATA(lr_d) = sub( ir = ir_line iv_path = |DATA-{ is_chg-fld-api }| ).
    IF lr_d IS NOT BOUND.
      skip( is_chg = is_chg
            iv_why = |SAP's interface has no place for { is_chg-fld-api } in this part of the record| ).
      RETURN.
    ENDIF.
    DATA(lr_x) = sub( ir = ir_line iv_path = |DATAX-{ is_chg-fld-api }| ).
    IF lr_x IS NOT BOUND.
      skip( is_chg = is_chg
            iv_why = |SAP's interface has no change flag for { is_chg-fld-api } - it would ignore the value| ).
      RETURN.
    ENDIF.
    ASSIGN lr_d->* TO FIELD-SYMBOL(<lv_d>).
    ASSIGN is_chg-new->* TO FIELD-SYMBOL(<lv_v>).
    TRY.
        <lv_d> = <lv_v>.
      CATCH cx_sy_conversion_error.
        skip( is_chg = is_chg iv_why = |The value does not fit the field { is_chg-fld-api } of SAP's interface| ).
        RETURN.
    ENDTRY.
    ASSIGN lr_x->* TO FIELD-SYMBOL(<lv_x>).
    <lv_x> = abap_true.
  ENDMETHOD.

  METHOD only_bas.
    rv = abap_false.
    IF is_obj-exists = abap_false OR is_obj-chg IS INITIAL OR has_contacts( is_obj ) = abap_true.
      RETURN.
    ENDIF.
    LOOP AT is_obj-ent TRANSPORTING NO FIELDS WHERE task = gc_ins OR task = gc_del.
      RETURN.
    ENDLOOP.
    LOOP AT is_obj-chg INTO DATA(ls_oc).
      IF ls_oc-fld-bas = abap_false AND ls_oc-fld-dsd = abap_false
         AND ls_oc-fld-ukm = abap_false AND ls_oc-fld-cpn = abap_false
         AND ls_oc-fld-isj = abap_false.
        RETURN.
      ENDIF.
    ENDLOOP.
    rv = abap_true.
  ENDMETHOD.

  METHOD addr_direct.
    DATA lt_bas TYPE tt_chg.
    CLEAR lt_bas.
    LOOP AT is_obj-chg INTO DATA(ls_bc) WHERE grp = 'ADDR'.
      IF ls_bc-fld-bas = abap_true.
        APPEND ls_bc TO lt_bas.
      ENDIF.
    ENDLOOP.
    IF lt_bas IS INITIAL OR iv_num IS INITIAL.
      RETURN.
    ENDIF.
    DATA(lv_part) = CONV string( lcl_cat=>grp( 'ADDR' )-text ).
    DATA lv_why TYPE string.
    CLEAR lv_why.

    " The addresses the value belongs on. First the record's own
    " (KNA1-ADRNR / LFA1-ADRNR): the one XD02 / XK02 and the LSMW wrote,
    " the one every program reads and the one VERIFY looks at. Then the
    " address of its business partner (BUT020), where that is another
    " number - a customer / supplier and its partner each have an address
    " of their own, kept alike by SAP for the fields the partner's address
    " has, and these fields are not among them.
    " Until 16.12.2026 the value went to the partner's address alone: the
    " address services saved it there without an error and the supplier's
    " address stayed as it was - "NOT taken over" on three new suppliers
    " and on the change of two existing ones (CCBJI, M4R, 15./16.12.2026).
    DATA lt_adr TYPE STANDARD TABLE OF ad_addrnum WITH EMPTY KEY.
    DATA lv_adr TYPE ad_addrnum.
    CLEAR: lt_adr, lv_adr.
    DATA(lv_own) = lcl_cfg=>own_addr_no( CONV @@NUMTYPE@@( iv_num ) ).
    DATA(lv_bpa) = lcl_cfg=>std_addr_no( CONV @@NUMTYPE@@( iv_num ) ).
    IF lv_own IS NOT INITIAL.
      APPEND lv_own TO lt_adr.
    ENDIF.
    IF lv_bpa IS NOT INITIAL AND lv_bpa <> lv_own.
      APPEND lv_bpa TO lt_adr.
    ENDIF.
    IF lv_own IS INITIAL.
      lv_why = `the record has no address of its own (KNA1 / LFA1, field ADRNR)`.
      CLEAR lt_adr.
    ENDIF.
    LOOP AT lt_adr INTO lv_adr.
      DATA: ls_sel  TYPE addr1_sel,
            ls_val  TYPE addr1_val,
            ls_dat  TYPE addr1_data,
            lt_err  TYPE STANDARD TABLE OF addr_error WITH EMPTY KEY,
            lv_rc   TYPE szad_field-returncode,
            lv_chg  TYPE c LENGTH 1,
            lv_miss TYPE string,
            lv_try  TYPE i.
      CLEAR: ls_sel, ls_val, ls_dat, lt_err, lv_rc, lv_chg, lv_miss, lv_try.
      " Two attempts, each from an empty memory of the address services -
      " the address is read from the database, not as an earlier save left
      " it there - and each read again from the database afterwards: "no
      " error" of the address services is not yet a value in ADRC.
      DO 2 TIMES.
        lv_try = sy-index.
        CLEAR: ls_sel, ls_val, ls_dat, lt_err, lv_rc, lv_chg, lv_miss, lv_why.
        ls_sel-addrnumber = lv_adr.
        TRY.
            CALL FUNCTION 'ADDR_MEMORY_CLEAR'
              EXPORTING
                force              = abap_true
              EXCEPTIONS
                unsaved_data_exist = 1
                internal_error     = 2
                OTHERS             = 3.
            IF sy-subrc <> 0.
              lv_why = |the memory of the address services could not be emptied before the change (ADDR_MEMORY_CLEAR, return code { sy-subrc })|.
            ENDIF.
            IF lv_why IS INITIAL.
              " The whole address as it stands: ADDR_UPDATE takes every field.
              CALL FUNCTION 'ADDR_GET'
                EXPORTING
                  address_selection = ls_sel
                IMPORTING
                  address_value     = ls_val
                EXCEPTIONS
                  parameter_error   = 1
                  address_not_exist = 2
                  version_not_exist = 3
                  internal_error    = 4
                  address_blocked   = 5
                  OTHERS            = 6.
              IF sy-subrc <> 0.
                lv_why = |address { lv_adr } could not be read (ADDR_GET, return code { sy-subrc })|.
              ELSE.
                MOVE-CORRESPONDING ls_val TO ls_dat.
                LOOP AT lt_bas INTO ls_bc.
                  ASSIGN COMPONENT ls_bc-fld-fld OF STRUCTURE ls_dat TO FIELD-SYMBOL(<lv_bd>).
                  IF sy-subrc <> 0.
                    lv_why = |SAP's address services have no field { ls_bc-fld-fld }|.
                    EXIT.
                  ENDIF.
                  ASSIGN ls_bc-new->* TO FIELD-SYMBOL(<lv_bn>).
                  <lv_bd> = <lv_bn>.
                ENDLOOP.
              ENDIF.
            ENDIF.
            IF lv_why IS INITIAL.
              " No new check of the postal data: nothing of it is changed here.
              CALL FUNCTION 'ADDR_UPDATE'
                EXPORTING
                  address_data      = ls_dat
                  address_number    = lv_adr
                  check_address     = space
                IMPORTING
                  returncode        = lv_rc
                  data_has_changed  = lv_chg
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
                lv_why = |address { lv_adr } could not be changed (ADDR_UPDATE, return code { sy-subrc })|.
              ELSEIF lv_rc = 'E'.
                lv_why = |SAP refused the change of address { lv_adr } (ADDR_UPDATE, { lines( lt_err ) } message(s))|.
              ENDIF.
            ENDIF.
            IF lv_why IS INITIAL.
              CALL FUNCTION 'ADDR_MEMORY_SAVE'
                EXCEPTIONS
                  address_number_missing = 1
                  person_number_missing  = 2
                  internal_error         = 3
                  database_error         = 4
                  reference_missing      = 5
                  OTHERS                 = 6.
              IF sy-subrc <> 0.
                lv_why = |address { lv_adr } could not be saved (ADDR_MEMORY_SAVE, return code { sy-subrc })|.
              ELSE.
                DATA ls_cr TYPE bapiret2.
                CLEAR ls_cr.
                CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
                  EXPORTING
                    wait   = abap_true
                  IMPORTING
                    return = ls_cr.
                IF ls_cr-type CA 'EAX'.
                  lv_why = |the update of address { lv_adr } did not go through: { ls_cr-message }|.
                ENDIF.
              ENDIF.
            ENDIF.
          CATCH cx_root INTO DATA(lx_bas).
            lv_why = lx_bas->get_text( ).
        ENDTRY.
        IF lv_why IS NOT INITIAL.
          EXIT.
        ENDIF.
        " ---- what the database holds now: no error is not yet a value
        lv_miss = addr_missing( iv_adr = lv_adr it_bas = lt_bas ).
        IF lv_miss IS INITIAL.
          EXIT.
        ENDIF.
      ENDDO.
      IF lv_why IS INITIAL AND lv_miss IS NOT INITIAL.
        lv_why = |SAP's address services reported no error, but address { lv_adr } does not hold the value: { lv_miss } | &&
                 |({ lv_try } attempt(s), ADDR_UPDATE: changed "{ lv_chg }", return code "{ lv_rc }")|.
      ENDIF.
      " An address that failed stops the rest: the reason is said once.
      IF lv_why IS NOT INITIAL.
        EXIT.
      ENDIF.
    ENDLOOP.

    IF lv_why IS NOT INITIAL.
      " Nothing half done stays behind - neither in the database nor in the
      " memory of the address services.
      discard( ).
      TRY.
          CALL FUNCTION 'ADDR_MEMORY_CLEAR'
            EXPORTING
              force              = abap_true
            EXCEPTIONS
              unsaved_data_exist = 1
              internal_error     = 2
              OTHERS             = 3.
          IF sy-subrc <> 0.
            lv_why = |{ lv_why }; the memory of the address services could not be emptied|.
          ENDIF.
        CATCH cx_sy_dyn_call_illegal_func INTO DATA(lx_mc).
          lv_why = |{ lv_why }; { lx_mc->get_text( ) }|.
      ENDTRY.
      " The record's own address is written and read again by then when
      " it is the partner's address that failed: said as that. "NOT
      " written" is for the address of the record itself.
      DATA(lv_only_bp) = xsdbool( lv_own IS NOT INITIAL AND lv_adr IS NOT INITIAL AND lv_adr <> lv_own ).
      DATA(lv_say) = |NOT written - { lv_why }. Enter the value in BP (address)|.
      IF lv_only_bp = abap_true.
        lv_say = |Written to the address of the record ({ lv_own }). On the address of its business partner | &&
                 |({ lv_adr }) the value was not changed: { lv_why }|.
      ENDIF.
      LOOP AT lt_bas INTO ls_bc.
        mo_log->add( iv_row = ls_bc-row iv_obj = iv_obj iv_part = lv_part iv_field = ls_bc-fld-name
                     iv_old = ls_bc-oldx iv_new = ls_bc-newx
                     iv_type = COND #( WHEN lv_only_bp = abap_true THEN 'I' ELSE 'W' )
                     iv_msg = lv_say ).
      ENDLOOP.
    ELSE.
      " Written: nothing of this record's address stays in the memory of
      " the address services for the record that follows.
      TRY.
          CALL FUNCTION 'ADDR_MEMORY_CLEAR'
            EXPORTING
              force              = abap_true
            EXCEPTIONS
              unsaved_data_exist = 1
              internal_error     = 2
              OTHERS             = 3.
          IF sy-subrc <> 0.
            lcl_note=>add( |The memory of the address services could not be emptied after address { lv_adr } was written (return code { sy-subrc }). | &&
                           |Check the address fields of the records after { iv_obj } in BP| ).
          ENDIF.
        CATCH cx_sy_dyn_call_illegal_func INTO DATA(lx_mc2).
          lcl_note=>add( |The memory of the address services could not be emptied after address { lv_adr } was written ({ lx_mc2->get_text( ) }). | &&
                         |Check the address fields of the records after { iv_obj } in BP| ).
      ENDTRY.
    ENDIF.
  ENDMETHOD.

  METHOD addr_missing.
    CLEAR rv.
    " The address valid today, in the standard version - the row LCL_DB
    " reads, and the one VERIFY will look at.
    SELECT * FROM adrc
      WHERE addrnumber = @iv_adr AND nation = @space
        AND date_from <= @sy-datum AND date_to >= @sy-datum
      INTO TABLE @DATA(lt_now).
    IF sy-subrc <> 0 OR lt_now IS INITIAL.
      rv = `a row valid today (table ADRC)`.
      RETURN.
    ENDIF.
    SORT lt_now BY date_from DESCENDING.
    READ TABLE lt_now INTO DATA(ls_now) INDEX 1.
    IF sy-subrc <> 0.
      rv = `a row valid today (table ADRC)`.
      RETURN.
    ENDIF.
    LOOP AT it_bas INTO DATA(ls_b).
      IF ls_b-new IS NOT BOUND.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_b-fld-fld OF STRUCTURE ls_now TO FIELD-SYMBOL(<lv_db>).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      ASSIGN ls_b-new->* TO FIELD-SYMBOL(<lv_nw>).
      " Upper and lower case are SAP's to decide, not a value lost.
      IF to_upper( |{ <lv_db> }| ) <> to_upper( |{ <lv_nw> }| ).
        rv = COND #( WHEN rv IS INITIAL THEN |{ ls_b-fld-fld }| ELSE |{ rv }, { ls_b-fld-fld }| ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD dsd_direct.
    DATA ls_dc TYPE ty_chg.
    CLEAR ls_dc.
    LOOP AT is_obj-chg INTO DATA(ls_d1) WHERE grp = 'CENT'.
      IF ls_d1-fld-dsd = abap_true.
        ls_dc = ls_d1.
        EXIT.
      ENDIF.
    ENDLOOP.
    IF ls_dc-fld-name IS INITIAL OR iv_num IS INITIAL.
      RETURN.
    ENDIF.
    DATA(lv_dpart) = CONV string( lcl_cat=>grp( 'CENT' )-text ).
    DATA: lv_why  TYPE string,
          lv_dgone TYPE string,
          lv_kunnr TYPE kna1-kunnr,
          lv_tplst TYPE c LENGTH 4.
    CLEAR: lv_why, lv_dgone, lv_kunnr, lv_tplst.
    lv_kunnr = iv_num.
    IF ls_dc-new IS BOUND.
      ASSIGN ls_dc-new->* TO FIELD-SYMBOL(<lv_dnew>).
      lv_tplst = <lv_dnew>.
    ENDIF.

    DATA: lr_all TYPE REF TO data, lr_ins TYPE REF TO data, lr_del TYPE REF TO data,
          lr_li  TYPE REF TO data, lr_ld  TYPE REF TO data,
          lr_ki  TYPE REF TO data, lr_kd  TYPE REF TO data, lr_ku TYPE REF TO data,
          lr_vso TYPE REF TO data, lr_geo TYPE REF TO data.
    FIELD-SYMBOLS: <lt_all> TYPE STANDARD TABLE, <lt_ins> TYPE STANDARD TABLE,
                   <lt_del> TYPE STANDARD TABLE, <lt_li> TYPE STANDARD TABLE,
                   <lt_ld>  TYPE STANDARD TABLE, <lt_ki> TYPE STANDARD TABLE,
                   <lt_kd>  TYPE STANDARD TABLE, <lt_ku> TYPE STANDARD TABLE,
                   <ls_vso> TYPE any, <ls_geo> TYPE any.
    TRY.
        " The tables and structures of SAP DSD, named at run time: a
        " system without DSD gives a reason here, not a dump.
        CREATE DATA lr_all TYPE STANDARD TABLE OF (gc_dsdtab).
        CREATE DATA lr_ins TYPE STANDARD TABLE OF (gc_dsdtab).
        CREATE DATA lr_del TYPE STANDARD TABLE OF (gc_dsdtab).
        CREATE DATA lr_li  TYPE STANDARD TABLE OF ('/DSD/RP_DRVLIC').
        CREATE DATA lr_ld  TYPE STANDARD TABLE OF ('/DSD/RP_DRVLIC').
        CREATE DATA lr_ki  TYPE STANDARD TABLE OF ('/DSD/RP_DRVLOCK').
        CREATE DATA lr_kd  TYPE STANDARD TABLE OF ('/DSD/RP_DRVLOCK').
        CREATE DATA lr_ku  TYPE STANDARD TABLE OF ('/DSD/RP_DRVLOCK').
        DATA(lv_tvso) = `/VSO/R_CUST`.
        DATA(lv_tgeo) = `/DSD/RP_DEBGEO`.
        CREATE DATA lr_vso TYPE (lv_tvso).
        CREATE DATA lr_geo TYPE (lv_tgeo).
        ASSIGN: lr_all->* TO <lt_all>, lr_ins->* TO <lt_ins>, lr_del->* TO <lt_del>,
                lr_li->* TO <lt_li>, lr_ld->* TO <lt_ld>, lr_ki->* TO <lt_ki>,
                lr_kd->* TO <lt_kd>, lr_ku->* TO <lt_ku>,
                lr_vso->* TO <ls_vso>, lr_geo->* TO <ls_geo>.

        SELECT * FROM (gc_dsdtab)
          WHERE kunnr = @lv_kunnr
          ORDER BY PRIMARY KEY
          INTO TABLE @<lt_all>.
        " The other DSD data of the driver goes to the save function as it
        " stands, with "no change": nothing of it may move.
        SELECT SINGLE * FROM (lv_tvso) WHERE kunnr = @lv_kunnr INTO @<ls_vso>.
        IF sy-subrc <> 0.
          CLEAR <ls_vso>.
        ENDIF.
        SELECT SINGLE * FROM (lv_tgeo) WHERE kunnr = @lv_kunnr INTO @<ls_geo>.
        IF sy-subrc <> 0.
          CLEAR <ls_geo>.
        ENDIF.

        " ---- what goes, what comes: the driver keeps the file's planning
        " point only (#CLEAR: none)
        DATA lv_have TYPE abap_bool.
        CLEAR lv_have.
        LOOP AT <lt_all> ASSIGNING FIELD-SYMBOL(<ls_old>).
          ASSIGN COMPONENT 'TPLST' OF STRUCTURE <ls_old> TO FIELD-SYMBOL(<lv_otp>).
          IF sy-subrc <> 0.
            CONTINUE.
          ENDIF.
          IF lv_tplst IS NOT INITIAL AND <lv_otp> = lv_tplst.
            lv_have = abap_true.
            CONTINUE.
          ENDIF.
          APPEND <ls_old> TO <lt_del>.
          lv_dgone = COND #( WHEN lv_dgone IS INITIAL THEN |{ <lv_otp> }| ELSE |{ lv_dgone }, { <lv_otp> }| ).
        ENDLOOP.
        IF lv_tplst IS NOT INITIAL AND lv_have = abap_false.
          APPEND INITIAL LINE TO <lt_ins> ASSIGNING FIELD-SYMBOL(<ls_new>).
          ASSIGN COMPONENT 'MANDT' OF STRUCTURE <ls_new> TO FIELD-SYMBOL(<lv_nm>).
          IF sy-subrc = 0.
            <lv_nm> = sy-mandt.
          ENDIF.
          ASSIGN COMPONENT 'KUNNR' OF STRUCTURE <ls_new> TO FIELD-SYMBOL(<lv_nk>).
          IF sy-subrc = 0.
            <lv_nk> = lv_kunnr.
          ENDIF.
          ASSIGN COMPONENT 'TPLST' OF STRUCTURE <ls_new> TO FIELD-SYMBOL(<lv_nt>).
          IF sy-subrc = 0.
            <lv_nt> = lv_tplst.
          ELSE.
            lv_why = |table { gc_dsdtab } has no field TPLST|.
          ENDIF.
        ENDIF.

        IF lv_why IS INITIAL AND ( <lt_ins> IS NOT INITIAL OR <lt_del> IS NOT INITIAL ).
          " As XD02 does it: the driver's DSD data read into the function
          " group first, then saved - planning points with "update", the
          " rest without a change indicator.
          CALL FUNCTION '/DSD/RP_CUST_READ_DEBI_DATA'
            EXPORTING
              i_kunnr       = lv_kunnr
            EXCEPTIONS
              error_message = 1
              OTHERS        = 2.
          IF sy-subrc <> 0.
            lv_why = |the driver's DSD data could not be read (/DSD/RP_CUST_READ_DEBI_DATA, return code { sy-subrc })|.
          ENDIF.
        ENDIF.
        IF lv_why IS INITIAL AND ( <lt_ins> IS NOT INITIAL OR <lt_del> IS NOT INITIAL ).
          CALL FUNCTION '/DSD/RP_CUST_SAVE_DEBI_DATA'
            EXPORTING
              i_activity         = 'V'
              i_kunnr            = lv_kunnr
              i_vso_cust         = <ls_vso>
              i_dsd_geo          = <ls_geo>
              i_upd_vso_cust     = space
              i_upd_dsd_drvtplst = 'U'
              i_upd_dsd_drvlic   = space
              i_upd_dsd_drvlock  = space
              i_upd_dsd_geo      = space
            TABLES
              t_drvtplst_ins     = <lt_ins>
              t_drvtplst_del     = <lt_del>
              t_drvlic_ins       = <lt_li>
              t_drvlic_del       = <lt_ld>
              t_drvlock_ins      = <lt_ki>
              t_drvlock_del      = <lt_kd>
              t_drvlock_upd      = <lt_ku>
            EXCEPTIONS
              error_message      = 1
              OTHERS             = 2.
          IF sy-subrc <> 0.
            lv_why = |SAP refused the planning point (/DSD/RP_CUST_SAVE_DEBI_DATA, return code { sy-subrc }| &&
                      |{ COND string( WHEN sy-msgid IS NOT INITIAL THEN |, { sy-msgid } { sy-msgno }| ) })|.
          ELSE.
            DATA ls_dcr TYPE bapiret2.
            CLEAR ls_dcr.
            CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
              EXPORTING
                wait   = abap_true
              IMPORTING
                return = ls_dcr.
            IF ls_dcr-type CA 'EAX'.
              lv_why = |the update did not go through: { ls_dcr-message }|.
            ENDIF.
          ENDIF.
        ENDIF.
      CATCH cx_root INTO DATA(lx_dsdw).
        lv_why = lx_dsdw->get_text( ).
    ENDTRY.

    IF lv_why IS NOT INITIAL.
      " Nothing half done stays behind.
      discard( ).
      mo_log->add( iv_row = ls_dc-row iv_obj = iv_obj iv_part = lv_dpart iv_field = ls_dc-fld-name
                   iv_old = ls_dc-oldx iv_new = ls_dc-newx iv_type = 'W'
                   iv_msg = |NOT written - { lv_why }. Enter the planning point in XD02 / BP (DSD route planning)| ).
      RETURN.
    ENDIF.
    IF lv_dgone IS NOT INITIAL.
      mo_log->add( iv_row = ls_dc-row iv_obj = iv_obj iv_part = lv_dpart iv_field = ls_dc-fld-name
                   iv_old = ls_dc-oldx iv_new = ls_dc-newx iv_type = 'I'
                   iv_msg = |Planning point(s) { lv_dgone } of the driver replaced by { COND string(
                              WHEN lv_tplst IS INITIAL THEN `none (#CLEAR)` ELSE CONV string( lv_tplst ) ) }| ).
    ENDIF.
  ENDMETHOD.

  METHOD ukm_direct.
    DATA ls_uc TYPE ty_chg.
    CLEAR ls_uc.
    LOOP AT is_obj-chg INTO DATA(ls_u1) WHERE grp = 'CENT'.
      IF ls_u1-fld-ukm = abap_true.
        ls_uc = ls_u1.
        EXIT.
      ENDIF.
    ENDLOOP.
    IF ls_uc-fld-name IS INITIAL OR iv_num IS INITIAL.
      RETURN.
    ENDIF.
    DATA(lv_upart) = CONV string( lcl_cat=>grp( 'CENT' )-text ).
    DATA: lv_why  TYPE string,
          lv_umsg TYPE string,
          lv_bp   TYPE bu_partner,
          lv_rc   TYPE ukmbp_cms-risk_class,
          lv_rnow TYPE ukmbp_cms-risk_class,
          ls_cms0 TYPE ukmbp_cms.
    CLEAR: lv_why, lv_umsg, lv_bp, lv_rc, lv_rnow, ls_cms0.
    IF ls_uc-new IS BOUND.
      ASSIGN ls_uc-new->* TO FIELD-SYMBOL(<lv_unew>).
      IF sy-subrc = 0.
        lv_rc = <lv_unew>.
      ENDIF.
    ENDIF.

    " Only a partner with credit data (role UKM000): the credit profile
    " - rules, limits, segments - is not the file's to invent.
    lv_bp = lcl_cfg=>bp_of( CONV @@NUMTYPE@@( iv_num ) ).
    IF lv_bp IS INITIAL.
      lv_why = `the customer has no business partner`.
    ELSE.
      SELECT SINGLE * FROM ukmbp_cms WHERE partner = @lv_bp INTO @ls_cms0.
      IF sy-subrc <> 0.
        CLEAR ls_cms0.
        lv_why = |business partner { lv_bp ALPHA = OUT } has no credit management data - give it the role | &&
                 |UKM000 (credit profile) in BP or UKM_BP first, then upload the risk class again|.
      ENDIF.
    ENDIF.

    DATA lo_ubf TYPE REF TO cl_ukm_bupa_factory.
    CLEAR lo_ubf.
    IF lv_why IS INITIAL.
      TRY.
          " As UKM_BP does it: the partner's credit data read, the risk class
          " set, everything else as it stands, saved in the update task.
          DATA(lo_ufc) = cl_ukm_facade=>create( i_activity           = cl_ukm_cnst_eventing=>bp_maintenance
                                                i_default_limit_rule = ls_cms0-limit_rule ).
          lo_ubf = lo_ufc->get_bupa_factory( ).
          DATA(lo_ubp) = lo_ubf->get_business_partner( lv_bp ).
          IF lo_ubp IS NOT BOUND.
            lv_why = |the credit data of business partner { lv_bp ALPHA = OUT } could not be read|.
          ELSE.
            DATA ls_ucms TYPE ukm_s_bp_cms.
            CLEAR ls_ucms.
            lo_ubp->get_bp_cms( EXPORTING i_check_validity = space
                                IMPORTING es_bp_cms        = ls_ucms ).
            ls_ucms-risk_class = lv_rc.
            lo_ubp->set_bp_cms( is_bp_cms = ls_ucms ).
            DATA lt_uret TYPE ukm_t_monitor_return.
            CLEAR lt_uret.
            CALL METHOD lo_ubf->save_all
              RECEIVING
                et_return = lt_uret
              EXCEPTIONS
                failed    = 1
                OTHERS    = 2.
            DATA(lv_usub) = sy-subrc.
            " SAP's messages, by component name: the line type of the
            " return table is not the BAPI's.
            LOOP AT lt_uret ASSIGNING FIELD-SYMBOL(<ls_urt>).
              ASSIGN COMPONENT 'MSGTY' OF STRUCTURE <ls_urt> TO FIELD-SYMBOL(<lv_uty>).
              IF sy-subrc <> 0.
                CONTINUE.
              ENDIF.
              ASSIGN COMPONENT 'MSGID' OF STRUCTURE <ls_urt> TO FIELD-SYMBOL(<lv_uid>).
              IF sy-subrc <> 0.
                CONTINUE.
              ENDIF.
              ASSIGN COMPONENT 'MSGNO' OF STRUCTURE <ls_urt> TO FIELD-SYMBOL(<lv_uno>).
              IF sy-subrc <> 0.
                CONTINUE.
              ENDIF.
              IF <lv_uty> NA 'EAX'.
                CONTINUE.
              ENDIF.
              DATA: lv_uv1 TYPE symsgv, lv_uv2 TYPE symsgv, lv_uv3 TYPE symsgv, lv_uv4 TYPE symsgv,
                    lv_ut  TYPE string.
              CLEAR: lv_uv1, lv_uv2, lv_uv3, lv_uv4, lv_ut.
              ASSIGN COMPONENT 'MSGV1' OF STRUCTURE <ls_urt> TO FIELD-SYMBOL(<lv_uv>).
              IF sy-subrc = 0.
                lv_uv1 = <lv_uv>.
              ENDIF.
              ASSIGN COMPONENT 'MSGV2' OF STRUCTURE <ls_urt> TO <lv_uv>.
              IF sy-subrc = 0.
                lv_uv2 = <lv_uv>.
              ENDIF.
              ASSIGN COMPONENT 'MSGV3' OF STRUCTURE <ls_urt> TO <lv_uv>.
              IF sy-subrc = 0.
                lv_uv3 = <lv_uv>.
              ENDIF.
              ASSIGN COMPONENT 'MSGV4' OF STRUCTURE <ls_urt> TO <lv_uv>.
              IF sy-subrc = 0.
                lv_uv4 = <lv_uv>.
              ENDIF.
              DATA lv_uidc TYPE symsgid.
              DATA lv_unoc TYPE symsgno.
              CLEAR: lv_uidc, lv_unoc.
              lv_uidc = <lv_uid>.
              lv_unoc = <lv_uno>.
              MESSAGE ID lv_uidc TYPE 'I' NUMBER lv_unoc WITH lv_uv1 lv_uv2 lv_uv3 lv_uv4 INTO lv_ut.
              lv_umsg = COND #( WHEN lv_umsg IS INITIAL THEN lv_ut ELSE |{ lv_umsg }; { lv_ut }| ).
              CLEAR: lv_uv1, lv_uv2, lv_uv3, lv_uv4, lv_ut, lv_uidc, lv_unoc.
            ENDLOOP.
            IF lv_usub <> 0 OR lv_umsg IS NOT INITIAL.
              lv_why = |SAP refused the risk class (CL_UKM_BUPA_FACTORY->SAVE_ALL, return code { lv_usub })| &&
                       |{ COND string( WHEN lv_umsg IS NOT INITIAL THEN |: { lv_umsg }| ) }|.
            ELSE.
              DATA ls_ucr TYPE bapiret2.
              CLEAR ls_ucr.
              CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
                EXPORTING
                  wait   = abap_true
                IMPORTING
                  return = ls_ucr.
              IF ls_ucr-type CA 'EAX'.
                lv_why = |the update did not go through: { ls_ucr-message }|.
              ENDIF.
            ENDIF.
          ENDIF.
        CATCH cx_root INTO DATA(lx_ukm).
          lv_why = lx_ukm->get_text( ).
      ENDTRY.
    ENDIF.
    " The credit data of this partner leaves the buffer: a later row of
    " the file reads it from the database again.
    IF lo_ubf IS BOUND.
      TRY.
          lo_ubf->free_all( ).
        CATCH cx_root INTO DATA(lx_ufree).
          IF lv_why IS INITIAL.
            lv_why = |the credit data buffer could not be released: { lx_ufree->get_text( ) }|.
          ENDIF.
      ENDTRY.
    ENDIF.

    " What SAP holds now.
    IF lv_why IS INITIAL.
      SELECT SINGLE risk_class FROM ukmbp_cms WHERE partner = @lv_bp INTO @lv_rnow.
      IF sy-subrc <> 0.
        lv_why = |business partner { lv_bp ALPHA = OUT } has no credit data after the save|.
      ELSEIF lv_rnow <> lv_rc.
        lv_why = |SAP shows risk class '{ lv_rnow }' after the save|.
      ENDIF.
    ENDIF.

    IF lv_why IS NOT INITIAL.
      discard( ).
      mo_log->add( iv_row = ls_uc-row iv_obj = iv_obj iv_part = lv_upart iv_field = ls_uc-fld-name
                   iv_old = ls_uc-oldx iv_new = ls_uc-newx iv_type = 'W'
                   iv_msg = |NOT written - { lv_why }. Enter the risk class in BP (role UKM000) or UKM_BP| ).
      RETURN.
    ENDIF.
    mo_log->add( iv_row = ls_uc-row iv_obj = iv_obj iv_part = lv_upart iv_field = ls_uc-fld-name
                 iv_old = ls_uc-oldx iv_new = ls_uc-newx iv_type = 'I'
                 iv_msg = |Risk class of business partner { lv_bp ALPHA = OUT } set by hand - SAP keeps it | &&
                          |until it is changed again, its own risk class calculation no longer replaces it| ).
  ENDMETHOD.

  METHOD isj_columns.
    IF gc_side <> 'C'.
      RETURN.
    ENDIF.
    DATA: lv_cv TYPE i,
          lv_cn TYPE i,
          lv_cs TYPE i,
          lv_cl TYPE i.
    CLEAR: lv_cv, lv_cn, lv_cs, lv_cl.
    LOOP AT ct_head INTO DATA(lv_ch).
      DATA(lv_cu) = to_upper( condense( lv_ch ) ).
      CASE lv_cu.
        WHEN `VIRTACCTNR` OR `ISJPHIERARCHY-VIRTACCTNR`.
          lv_cv = sy-tabix.
        WHEN `BANKN` OR `KNBK-BANKN`.
          lv_cn = sy-tabix.
        WHEN `BANKS`.
          lv_cs = sy-tabix.
        WHEN `BANKL`.
          lv_cl = sy-tabix.
      ENDCASE.
      CLEAR lv_cu.
    ENDLOOP.
    " Bank details need the account number: a file with it is one of bank
    " details, and its BANKS / BANKL stay what they are.
    IF lv_cv = 0 OR lv_cn > 0 OR ( lv_cs = 0 AND lv_cl = 0 ).
      RETURN.
    ENDIF.
    IF lv_cs > 0.
      DATA(lv_ns) = |{ gc_isjtab }-BANKS|.
      MODIFY ct_head FROM lv_ns INDEX lv_cs.
    ENDIF.
    IF lv_cl > 0.
      DATA(lv_nl) = |{ gc_isjtab }-BANKK|.
      MODIFY ct_head FROM lv_nl INDEX lv_cl.
    ENDIF.
    mo_log->add( iv_type = 'I'
                 iv_msg = |The file has the virtual account (VIRTACCTNR) and no bank account number: its columns | &&
                          |BANKS / BANKL are read as the bank of the virtual account ({ gc_isjtab }-BANKS / | &&
                          |{ gc_isjtab }-BANKK), not as bank details| ).
  ENDMETHOD.

  METHOD isj_direct.
    IF gc_side <> 'C'.
      RETURN.
    ENDIF.
    DATA lt_jc TYPE tt_chg.
    CLEAR lt_jc.
    LOOP AT is_obj-chg INTO DATA(ls_j1) WHERE grp = 'COMP'.
      IF ls_j1-fld-isj = abap_true.
        APPEND ls_j1 TO lt_jc.
      ENDIF.
    ENDLOOP.
    IF lt_jc IS INITIAL OR iv_num IS INITIAL.
      RETURN.
    ENDIF.
    DATA(lv_jpart) = CONV string( lcl_cat=>grp( 'COMP' )-text ).
    DATA: lv_why   TYPE string,
          lv_kunnr TYPE kna1-kunnr,
          lv_jbp   TYPE bu_partner,
          lv_jgd   TYPE bu_partner_guid,
          lv_jtn   TYPE table_name,
          lt_jext  TYPE tt_ext_data,
          lt_jmsg  TYPE bapiret2_t,
          ls_jx    TYPE cvis_ei_extern,
          ls_jpo   TYPE ty_obj,
          lr_jx    TYPE REF TO data,
          lr_jall  TYPE REF TO data,
          lr_jnow  TYPE REF TO data.
    FIELD-SYMBOLS: <lt_jall> TYPE STANDARD TABLE,
                   <lt_jnow> TYPE STANDARD TABLE,
                   <ls_jrow> TYPE any.
    CLEAR: lv_why, lv_kunnr, lv_jbp, lv_jgd, lv_jtn, lt_jext, lt_jmsg, ls_jx, ls_jpo, lr_jx, lr_jall, lr_jnow.
    lv_kunnr = iv_num.
    lv_jtn   = gc_isjtab.
    lv_jbp   = lcl_cfg=>bp_of( lv_kunnr ).
    lv_jgd   = lcl_cfg=>guid_of( lv_kunnr ).
    IF lv_jbp IS INITIAL OR lv_jgd IS INITIAL.
      lv_why = `the customer has no business partner`.
    ENDIF.

    IF lv_why IS INITIAL.
      TRY.
          " ---- the customer's rows as they stand (every company code), with
          " the file's values put in: what is not in the file does not move
          CREATE DATA lr_jall TYPE STANDARD TABLE OF (gc_isjtab).
          ASSIGN lr_jall->* TO <lt_jall>.
          SELECT * FROM (gc_isjtab)
            WHERE kunnr = @lv_kunnr
            ORDER BY PRIMARY KEY
            INTO TABLE @<lt_jall>.
          LOOP AT lt_jc INTO DATA(ls_j2).
            UNASSIGN <ls_jrow>.
            LOOP AT <lt_jall> ASSIGNING FIELD-SYMBOL(<ls_ja>).
              ASSIGN COMPONENT 'BUKRS' OF STRUCTURE <ls_ja> TO FIELD-SYMBOL(<lv_jab>).
              IF sy-subrc = 0 AND condense( CONV string( <lv_jab> ) ) = ls_j2-key.
                ASSIGN <ls_ja> TO <ls_jrow>.
                EXIT.
              ENDIF.
            ENDLOOP.
            IF <ls_jrow> IS NOT ASSIGNED.
              " No invoice summary data in this company code yet.
              APPEND INITIAL LINE TO <lt_jall> ASSIGNING <ls_jrow>.
              ASSIGN COMPONENT 'MANDT' OF STRUCTURE <ls_jrow> TO FIELD-SYMBOL(<lv_jm>).
              IF sy-subrc = 0.
                <lv_jm> = sy-mandt.
              ENDIF.
              ASSIGN COMPONENT 'BUKRS' OF STRUCTURE <ls_jrow> TO FIELD-SYMBOL(<lv_jb>).
              IF sy-subrc = 0.
                <lv_jb> = ls_j2-key.
              ENDIF.
              ASSIGN COMPONENT 'KUNNR' OF STRUCTURE <ls_jrow> TO FIELD-SYMBOL(<lv_jk>).
              IF sy-subrc = 0.
                <lv_jk> = lv_kunnr.
              ENDIF.
            ENDIF.
            ASSIGN COMPONENT ls_j2-fld-fld OF STRUCTURE <ls_jrow> TO FIELD-SYMBOL(<lv_jf>).
            IF sy-subrc <> 0.
              lv_why = |table { gc_isjtab } has no field { ls_j2-fld-fld }|.
              EXIT.
            ENDIF.
            IF ls_j2-new IS BOUND AND ls_j2-clear = abap_false.
              ASSIGN ls_j2-new->* TO FIELD-SYMBOL(<lv_jnew>).
              IF sy-subrc = 0.
                <lv_jf> = <lv_jnew>.
              ENDIF.
            ELSE.
              CLEAR <lv_jf>.
            ENDIF.
            CLEAR ls_j2.
          ENDLOOP.

          " ---- handed to the BP interface: SAP packs the rows, the request
          " carries them with the customer, SAP's own save writes them
          IF lv_why IS INITIAL.
            cl_md_bp_maintain=>maintain_non_core_value(
              EXPORTING i_tabname    = lv_jtn
                        i_table      = <lt_jall>
              IMPORTING et_table_ext = lt_jext
                        e_messages   = lt_jmsg ).
            LOOP AT lt_jmsg INTO DATA(ls_jm) WHERE type CA 'EAX'.
              lv_why = |SAP did not take the invoice summary data over (MAINTAIN_NON_CORE_VALUE): { ls_jm-message }|.
              EXIT.
            ENDLOOP.
            IF lv_why IS INITIAL AND lt_jext IS INITIAL.
              lv_why = `SAP did not take the invoice summary data over (MAINTAIN_NON_CORE_VALUE gave nothing back)`.
            ENDIF.
          ENDIF.
          IF lv_why IS INITIAL.
            GET REFERENCE OF ls_jx INTO lr_jx.
            put( ir = lr_jx iv_path = `PARTNER-HEADER-OBJECT_TASK`                  iv_val = gc_upd ).
            put( ir = lr_jx iv_path = `PARTNER-HEADER-OBJECT_INSTANCE-BPARTNER`     iv_val = lv_jbp ).
            put( ir = lr_jx iv_path = `PARTNER-HEADER-OBJECT_INSTANCE-BPARTNERGUID` iv_val = lv_jgd ).
            put( ir = lr_jx iv_path = `CUSTOMER-HEADER-OBJECT_TASK`                 iv_val = gc_upd ).
            put( ir = lr_jx iv_path = `CUSTOMER-HEADER-OBJECT_INSTANCE-KUNNR`       iv_val = lv_kunnr ).
            " The company codes the data belongs to, named as changed.
            DATA lt_jbk TYPE string_table.
            CLEAR lt_jbk.
            DATA(lr_jcos) = sub( ir = lr_jx iv_path = `CUSTOMER-COMPANY_DATA-COMPANY` ).
            LOOP AT lt_jc INTO DATA(ls_j4).
              IF line_exists( lt_jbk[ table_line = ls_j4-key ] ) OR lr_jcos IS NOT BOUND.
                CONTINUE.
              ENDIF.
              APPEND ls_j4-key TO lt_jbk.
              DATA(lr_jco) = new_line( lr_jcos ).
              IF lr_jco IS BOUND.
                put( ir = lr_jco iv_path = `TASK`           iv_val = gc_upd ).
                put( ir = lr_jco iv_path = `DATA_KEY-BUKRS` iv_val = ls_j4-key ).
              ENDIF.
              CLEAR ls_j4.
            ENDLOOP.
            ls_jx-ext_appl_data = lt_jext.
            " The messages are logged with the record's row; EXISTS: the
            " customer is there.
            ls_jpo-tag    = is_obj-tag.
            ls_jpo-num    = iv_num.
            ls_jpo-row    = lt_jc[ 1 ]-row.
            ls_jpo-exists = abap_true.
            IF post( is_ext = ls_jx is_obj = ls_jpo ) = abap_false.
              lv_why = `SAP refused the invoice summary data for the reason(s) above (lines starting "SAP:")`.
            ENDIF.
          ENDIF.
        CATCH cx_root INTO DATA(lx_isjw).
          discard( ).
          lv_why = lx_isjw->get_text( ).
      ENDTRY.
    ENDIF.

    " ---- what SAP holds now, field by field
    IF lv_why IS INITIAL.
      TRY.
          CREATE DATA lr_jnow TYPE STANDARD TABLE OF (gc_isjtab).
          ASSIGN lr_jnow->* TO <lt_jnow>.
          SELECT * FROM (gc_isjtab)
            WHERE kunnr = @lv_kunnr
            ORDER BY PRIMARY KEY
            INTO TABLE @<lt_jnow>.
        CATCH cx_root INTO DATA(lx_isjr).
          lv_why = |the invoice summary data could not be read again: { lx_isjr->get_text( ) }|.
      ENDTRY.
    ENDIF.
    LOOP AT lt_jc INTO DATA(ls_j3).
      DATA: lv_jbad TYPE string,
            lv_jhit TYPE abap_bool.
      CLEAR: lv_jbad, lv_jhit.
      lv_jbad = lv_why.
      IF lv_jbad IS INITIAL.
        LOOP AT <lt_jnow> ASSIGNING FIELD-SYMBOL(<ls_jn>).
          ASSIGN COMPONENT 'BUKRS' OF STRUCTURE <ls_jn> TO FIELD-SYMBOL(<lv_jnb>).
          IF sy-subrc <> 0 OR condense( CONV string( <lv_jnb> ) ) <> ls_j3-key.
            CONTINUE.
          ENDIF.
          lv_jhit = abap_true.
          ASSIGN COMPONENT ls_j3-fld-fld OF STRUCTURE <ls_jn> TO FIELD-SYMBOL(<lv_jnf>).
          IF sy-subrc <> 0.
            lv_jbad = |table { gc_isjtab } has no field { ls_j3-fld-fld }|.
          ELSEIF ls_j3-new IS BOUND AND ls_j3-clear = abap_false.
            ASSIGN ls_j3-new->* TO FIELD-SYMBOL(<lv_jwant>).
            IF sy-subrc = 0 AND <lv_jnf> <> <lv_jwant>.
              lv_jbad = |SAP shows "{ <lv_jnf> }" after the save|.
            ENDIF.
          ELSEIF <lv_jnf> IS NOT INITIAL.
            lv_jbad = |SAP shows "{ <lv_jnf> }" after the save|.
          ENDIF.
          EXIT.
        ENDLOOP.
        " No row at all: right only where the file emptied the field.
        IF lv_jhit = abap_false AND ls_j3-clear = abap_false.
          lv_jbad = |company code { ls_j3-key } has no invoice summary data after the save|.
        ENDIF.
      ENDIF.
      IF lv_jbad IS NOT INITIAL.
        mo_log->add( iv_row = ls_j3-row iv_obj = iv_obj iv_part = lv_jpart iv_field = ls_j3-fld-name
                     iv_old = ls_j3-oldx iv_new = ls_j3-newx iv_type = 'W'
                     iv_msg = |NOT written - { lv_jbad }. Enter it in BP (role FI Customer, company code | &&
                              |{ ls_j3-key }, tab "Customer: Ctry-Spec. Enh.")| ).
      ENDIF.
      CLEAR: ls_j3, lv_jbad, lv_jhit.
    ENDLOOP.
  ENDMETHOD.

  METHOD cpn_direct.
    DATA lt_cn TYPE tt_chg.
    CLEAR lt_cn.
    LOOP AT is_obj-chg INTO DATA(ls_n1) WHERE grp = 'CONT'.
      IF ls_n1-fld-cpn = abap_true.
        APPEND ls_n1 TO lt_cn.
      ENDIF.
    ENDLOOP.
    IF lt_cn IS INITIAL OR iv_num IS INITIAL.
      RETURN.
    ENDIF.
    DATA(lv_npart) = CONV string( lcl_cat=>grp( 'CONT' )-text ).
    " One contact person per key (its number), both names in one change.
    DATA lt_nk TYPE string_table.
    CLEAR lt_nk.
    LOOP AT lt_cn INTO DATA(ls_n2).
      IF NOT line_exists( lt_nk[ table_line = ls_n2-key ] ).
        APPEND ls_n2-key TO lt_nk.
      ENDIF.
    ENDLOOP.
    LOOP AT lt_nk INTO DATA(lv_nkey).
      DATA: lv_why   TYPE string,
            lv_parnr TYPE knvk-parnr,
            lv_pg    TYPE bu_partner_guid,
            lv_pbp   TYPE bu_partner,
            lv_last  TYPE string,
            lv_first TYPE string,
            lv_hl    TYPE abap_bool,
            lv_hf    TYPE abap_bool,
            ls_nrow  TYPE ty_chg,
            ls_p     TYPE cvis_ei_extern,
            ls_po    TYPE ty_obj,
            lr_p     TYPE REF TO data.
      CLEAR: lv_why, lv_parnr, lv_pg, lv_pbp, lv_last, lv_first, lv_hl, lv_hf, ls_nrow, ls_p, ls_po, lr_p.
      LOOP AT lt_cn INTO DATA(ls_n3) WHERE key = lv_nkey.
        DATA lv_nv TYPE string.
        CLEAR lv_nv.
        IF ls_n3-new IS BOUND.
          ASSIGN ls_n3-new->* TO FIELD-SYMBOL(<lv_nn>).
          IF sy-subrc = 0.
            lv_nv = condense( CONV string( <lv_nn> ) ).
          ENDIF.
        ENDIF.
        CASE ls_n3-fld-api.
          WHEN 'NAME1'.
            lv_hl   = abap_true.
            lv_last = lv_nv.
          WHEN 'NAMEV'.
            lv_hf    = abap_true.
            lv_first = lv_nv.
        ENDCASE.
        IF ls_nrow-fld-name IS INITIAL OR ls_n3-fld-api = 'NAME1'.
          ls_nrow = ls_n3.
        ENDIF.
        CLEAR: ls_n3, lv_nv.
      ENDLOOP.
      TRY.
          lv_parnr = condense( lv_nkey ).
          IF lv_parnr IS INITIAL.
            lv_why = `the row has no contact number`.
          ELSEIF lv_hl = abap_true AND lv_last IS INITIAL.
            lv_why = `a contact person is a business partner of its own and needs a last name - it cannot be emptied`.
          ENDIF.
          " The contact's own business partner (a person).
          IF lv_why IS INITIAL.
            IF gc_side = 'C'.
              SELECT SINGLE person_guid FROM cvi_cust_ct_link WHERE customer_cont = @lv_parnr INTO @lv_pg.
            ELSE.
              SELECT SINGLE person_guid FROM cvi_vend_ct_link WHERE vendor_cont = @lv_parnr INTO @lv_pg.
            ENDIF.
            IF sy-subrc <> 0 OR lv_pg IS INITIAL.
              CLEAR lv_pg.
              lv_why = |contact { lv_parnr ALPHA = OUT } has no business partner of its own (| &&
                       |{ COND string( WHEN gc_side = 'C' THEN `CVI_CUST_CT_LINK` ELSE `CVI_VEND_CT_LINK` ) })|.
            ELSE.
              lv_pbp = lcl_cfg=>bp_by_guid( lv_pg ).
              IF lv_pbp IS INITIAL.
                lv_why = |the business partner of contact { lv_parnr ALPHA = OUT } was not found|.
              ENDIF.
            ENDIF.
          ENDIF.
          IF lv_why IS INITIAL.
            GET REFERENCE OF ls_p INTO lr_p.
            put( ir = lr_p iv_path = `PARTNER-HEADER-OBJECT_TASK`                  iv_val = gc_upd ).
            put( ir = lr_p iv_path = `PARTNER-HEADER-OBJECT_INSTANCE-BPARTNER`     iv_val = lv_pbp ).
            put( ir = lr_p iv_path = `PARTNER-HEADER-OBJECT_INSTANCE-BPARTNERGUID` iv_val = lv_pg ).
            IF lv_hl = abap_true.
              put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATA-BP_PERSON-LASTNAME`  iv_val = lv_last ).
              put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATAX-BP_PERSON-LASTNAME` iv_val = abap_true ).
            ENDIF.
            IF lv_hf = abap_true.
              put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATA-BP_PERSON-FIRSTNAME`  iv_val = lv_first ).
              put( ir = lr_p iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATAX-BP_PERSON-FIRSTNAME` iv_val = abap_true ).
            ENDIF.
            " The messages are logged with the contact's row; EXISTS keeps
            " POST from asking for a customer / supplier of the person.
            ls_po-tag    = is_obj-tag.
            ls_po-num    = iv_num.
            ls_po-row    = ls_nrow-row.
            ls_po-exists = abap_true.
            IF post( is_ext = ls_p is_obj = ls_po ) = abap_false.
              lv_why = |SAP refused the name of business partner { lv_pbp ALPHA = OUT } for the reason(s) | &&
                       |above (lines starting "SAP:")|.
            ENDIF.
          ENDIF.
        CATCH cx_root INTO DATA(lx_cpn).
          discard( ).
          lv_why = lx_cpn->get_text( ).
      ENDTRY.
      IF lv_why IS NOT INITIAL.
        mo_log->add( iv_row = ls_nrow-row iv_obj = iv_obj iv_part = lv_npart iv_field = ls_nrow-fld-name
                     iv_old = ls_nrow-oldx iv_new = ls_nrow-newx iv_type = 'W'
                     iv_msg = |NOT written - { lv_why }. Change the name of contact person { lv_nkey } in BP| ).
      ENDIF.
      CLEAR: lv_why, lv_parnr, lv_pg, lv_pbp, lv_last, lv_first, lv_hl, lv_hf, ls_nrow, ls_p, ls_po, lr_p.
    ENDLOOP.
  ENDMETHOD.

  METHOD no_place.
    LOOP AT it_lost INTO DATA(lv_lost).
      " Name, search terms and title go to the partner's own data.
      IF lcl_cat=>own_of_bp( lv_lost ) = abap_true.
        CONTINUE.
      ENDIF.
      LOOP AT is_obj-chg INTO DATA(ls_lc) WHERE grp = 'ADDR'.
        IF ls_lc-fld-api = lv_lost.
          skip( is_chg = ls_lc
                iv_why = |The address of a business partner has no field for { ls_lc-fld-name } - SAP takes | &&
                         |the address of a customer / supplier from its partner and would drop the value| ).
        ENDIF.
      ENDLOOP.
    ENDLOOP.
  ENDMETHOD.

  METHOD skip.
    APPEND VALUE #( row = is_chg-row part = lcl_cat=>grp( is_chg-grp )-text field = is_chg-fld-name
                    old = is_chg-oldx new = is_chg-newx type = 'E' msg = iv_why ) TO mt_skip.
  ENDMETHOD.

  METHOD sap_msg.
    " The column of the file SAP's field belongs to: the one value of this
    " record that goes into a field of that name.
    DATA(lv_api) = to_upper( condense( CONV string( iv_field ) ) ).
    IF lv_api CS '-'.
      lv_api = substring_after( val = lv_api sub = `-` occ = -1 ).
    ENDIF.
    DATA ls_hit TYPE ty_chg.
    DATA lv_hits TYPE i.
    CLEAR: ls_hit, lv_hits.
    IF lv_api IS NOT INITIAL.
      LOOP AT is_obj-chg INTO DATA(ls_c) WHERE fld-api = lv_api.
        IF lv_hits = 0 OR ls_c-fld-name <> ls_hit-fld-name.
          lv_hits = lv_hits + 1.
        ENDIF.
        ls_hit = ls_c.
      ENDLOOP.
    ENDIF.
    " "Address is provided from the business partner" [CVI_EI 012] comes
    " with every record: the address is sent with the customer / supplier
    " as well as with its partner, and SAP says which of the two it takes.
    " It is how the program works, nothing about the record - shown on every
    " row it read as a warning to act on (CCBJI, 10.12.2026).
    IF is_ret-id = 'CVI_EI' AND is_ret-number = '012' AND is_ret-type = 'W'.
      RETURN.
    ENDIF.
    " "...: Plausibility check failed" [CVI_API 007] as a WARNING says
    " nothing of its own: it follows the warning that names the reason, and
    " doubled every line of a list (CCBJI, M4R, 24.12.2026). As an error it
    " is shown.
    IF is_ret-id = 'CVI_API' AND is_ret-number = '007' AND is_ret-type = 'W'.
      RETURN.
    ENDIF.
    DATA(lv_no) = COND string( WHEN is_ret-id IS NOT INITIAL THEN | [{ is_ret-id } { is_ret-number }]| ).
    DATA(lv_ty) = COND ty_msgty( WHEN is_ret-type = 'W' THEN 'W' ELSE 'E' ).
    " ---- a required field the record is refused for, and the file gives
    " no value for it: said as the column of the file - whether the column
    " is missing or its cell is empty, and that a sales area, company code
    " or purchasing organisation new for the record cannot be added without
    " it (CCBJI, 22.12.2026: "system should tell this field is not
    " selected"). Which fields are required is SAP's own answer, from the
    " field status of the account group - the program does not guess it.
    " A column that is in the file with no value in any row is "empty",
    " not "not in the file".
    DATA(ls_req) = required_field( is_ret ).
    IF ls_req-name IS NOT INITIAL AND NOT line_exists( is_obj-chg[ fld-name = ls_req-name ] ).
      DATA(lv_rg)   = lcl_cat=>root_of( ls_req-grp ).
      DATA(lv_rrow) = is_obj-row.
      DATA(lv_rnew) = ``.
      LOOP AT is_obj-ent INTO DATA(ls_re) WHERE grp = lv_rg AND task = gc_ins.
        lv_rrow = ls_re-row.
        lv_rnew = replace( val = ls_re-key sub = `|` with = `/` occ = 0 ).
        EXIT.
      ENDLOOP.
      mo_log->add( iv_row = lv_rrow iv_obj = iv_obj iv_part = lcl_cat=>grp( ls_req-grp )-text
                   iv_field = ls_req-name iv_type = lv_ty
                   iv_msg = COND string(
                              WHEN col_of( ls_req-name ) = 0
                               AND NOT line_exists( mt_empty[ table_line = ls_req-name ] )
                              THEN |Required field { ls_req-name } ({ ls_req-text }) is not in the file - add the column and fill it. |
                              ELSE |Required field { ls_req-name } ({ ls_req-text }) is empty - fill it. | ) &&
                            COND string(
                              WHEN lv_rnew IS NOT INITIAL AND is_obj-exists = abap_true
                              THEN |{ lcl_cat=>grp( lv_rg )-text } { lv_rnew } is new for this record and cannot be added without it. | ) &&
                            |SAP: { is_ret-message }{ lv_no }| ).
      RETURN.
    ENDIF.
    IF lv_hits = 1.
      mo_log->add( iv_row = ls_hit-row iv_obj = iv_obj iv_part = lcl_cat=>grp( ls_hit-grp )-text
                   iv_field = ls_hit-fld-name iv_old = ls_hit-oldx iv_new = ls_hit-newx iv_type = lv_ty
                   iv_msg = |SAP: { is_ret-message }{ lv_no }{ hint( is_ret ) }| ).
    ELSE.
      mo_log->add( iv_row = is_obj-row iv_obj = iv_obj iv_field = iv_field iv_type = lv_ty
                   iv_msg = |SAP: { is_ret-message }{ lv_no }{ hint( is_ret ) }| ).
    ENDIF.
  ENDMETHOD.

  METHOD required_field.
    IF NOT ( ( is_ret-id = 'CVI_API' AND is_ret-number = '003' )
          OR ( is_ret-id = 'FSBP_GENERIC' AND is_ret-number = '008' ) ).
      RETURN.
    ENDIF.
    DATA(lv_m) = to_upper( CONV string( is_ret-message ) ).
    " TABLE-FIELD, as CVI_API 003 writes it: "... (KNVV-KALKS) is a ..."
    FIND ALL OCCURRENCES OF PCRE `[A-Z/][A-Z0-9_/]*-[A-Z/][A-Z0-9_/]*` IN lv_m RESULTS DATA(lt_m).
    LOOP AT lt_m INTO DATA(ls_m).
      rs = lcl_cat=>by_name( substring( val = lv_m off = ls_m-offset len = ls_m-length ) ).
      IF rs-name IS NOT INITIAL.
        RETURN.
      ENDIF.
    ENDLOOP.
    " "... field KALKS in table KNVV": two words of the message that are,
    " together, a field the program has.
    DATA lt_tok TYPE string_table.
    FIND ALL OCCURRENCES OF PCRE `[A-Z/][A-Z0-9_/]+` IN lv_m RESULTS DATA(lt_w).
    LOOP AT lt_w INTO DATA(ls_w).
      APPEND substring( val = lv_m off = ls_w-offset len = ls_w-length ) TO lt_tok.
    ENDLOOP.
    LOOP AT lt_tok INTO DATA(lv_a).
      LOOP AT lt_tok INTO DATA(lv_b).
        IF lv_a = lv_b.
          CONTINUE.
        ENDIF.
        rs = lcl_cat=>by_name( |{ lv_a }-{ lv_b }| ).
        IF rs-name IS NOT INITIAL.
          RETURN.
        ENDIF.
      ENDLOOP.
    ENDLOOP.
    CLEAR rs.
  ENDMETHOD.

  METHOD line_of.
    DATA(ls_g) = lcl_cat=>grp( is_ent-grp ).
    DATA(lv_id) = |{ is_ent-grp }/{ is_ent-key }|.
    READ TABLE mt_line INTO DATA(ls_l) WITH TABLE KEY key = lv_id.
    IF sy-subrc = 0.
      rr = ls_l-ref.
      RETURN.
    ENDIF.

    " Where the part's table sits: on the record itself, or inside the line
    " of its company code / sales area / purchasing organisation.
    DATA lr_owner TYPE REF TO data.
    DATA lv_path TYPE string.
    lr_owner = ir_obj.
    CASE is_ent-grp.
      WHEN 'COMP'. lv_path = `COMPANY_DATA-COMPANY`.
      WHEN 'SALE'. lv_path = `SALES_DATA-SALES`.
      WHEN 'PURC'. lv_path = `PURCHASING_DATA-PURCHASING`.
      WHEN 'TAXI'. lv_path = `CENTRAL_DATA-TAX_IND-TAX_IND`.
      WHEN 'UNLD'. lv_path = `CENTRAL_DATA-LOADING-LOADING`.
      WHEN 'BANK'. lv_path = `CENTRAL_DATA-BANKDETAIL-BANKDETAILS`.
      WHEN 'CONT'. lv_path = `CENTRAL_DATA-CONTACT-CONTACTS`.
      WHEN 'PART' OR 'DUNN' OR 'WTAX'.
        " Inside the parent's line.
        DATA(lv_pn) = lines( lcl_cat=>key_names( ls_g-parent ) ).
        SPLIT is_ent-key AT `|` INTO TABLE DATA(lt_kp).
        DATA lv_pk TYPE string.
        CLEAR lv_pk.
        LOOP AT lt_kp INTO DATA(lv_kp) TO lv_pn.
          lv_pk = COND #( WHEN sy-tabix = 1 THEN lv_kp ELSE |{ lv_pk }\|{ lv_kp }| ).
        ENDLOOP.
        " The parent's own entry sets its real task when it is placed.
        lr_owner = line_of( ir_obj = ir_obj is_ent = VALUE #( grp = ls_g-parent key = lv_pk task = gc_upd ) ).
        lv_path = SWITCH #( is_ent-grp WHEN 'PART' THEN `FUNCTIONS-FUNCTIONS`
                                       WHEN 'DUNN' THEN `DUNNING-DUNNING`
                                       ELSE `WTAX_TYPE-WTAX_TYPE` ).
      WHEN OTHERS.
        RETURN.
    ENDCASE.

    rr = new_line( sub( ir = lr_owner iv_path = lv_path ) ).
    IF rr IS NOT BOUND.
      RETURN.
    ENDIF.
    put( ir = rr iv_path = `TASK` iv_val = is_ent-task ).
    " DATA_KEY: the part's own keys, the last parts of the entry key.
    " By position: the parent's keys come first. Not counted from what
    " SPLIT returns - it drops an empty last part, and a blank dunning area
    " then took the company code as its value.
    SPLIT ls_g-keys AT ` ` INTO TABLE DATA(lt_own).
    SPLIT is_ent-key AT `|` INTO TABLE DATA(lt_kv).
    DATA(lv_off) = lines( lcl_cat=>key_names( is_ent-grp ) ) - lines( lt_own ).
    DATA lv_ki TYPE i.
    LOOP AT lt_own INTO DATA(lv_own).
      lv_ki = lv_off + sy-tabix.
      DATA(lv_val) = VALUE string( lt_kv[ lv_ki ] OPTIONAL ).
      put( ir = rr iv_path = |DATA_KEY-{ lv_own }| iv_val = lv_val ).
    ENDLOOP.
    INSERT VALUE #( key = lv_id ref = rr ) INTO TABLE mt_line.
  ENDMETHOD.

  METHOD text_lines.
    " A cell may hold several lines; a line longer than a text line is
    " carried on in the next.
    DATA(lv) = iv_text.
    REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf IN lv WITH cl_abap_char_utilities=>newline.
    SPLIT lv AT cl_abap_char_utilities=>newline INTO TABLE DATA(lt_p).
    LOOP AT lt_p INTO DATA(lv_p).
      DATA(lv_first) = abap_true.
      WHILE lv_first = abap_true OR lv_p IS NOT INITIAL.
        DATA ls_l TYPE tline.
        CLEAR ls_l.
        ls_l-tdformat = COND #( WHEN lv_first = abap_true THEN '*' ELSE '=' ).
        ls_l-tdline   = lv_p.
        APPEND ls_l TO rt.
        lv_first = abap_false.
        lv_p = COND #( WHEN strlen( lv_p ) > 132 THEN substring( val = lv_p off = 132 ) ELSE `` ).
      ENDWHILE.
    ENDLOOP.
  ENDMETHOD.

  METHOD bank_comp.
    rv = SWITCH #( to_upper( iv_api )
                   WHEN 'KOINH' THEN `ACCOUNTHOLDER`
                   WHEN 'BKONT' THEN `CTRL_KEY`
                   WHEN 'BKREF' THEN `BANK_REF`
                   WHEN 'XEZER' THEN `COLL_AUTH`
                   WHEN 'BANKS' THEN `BANK_CTRY`
                   WHEN 'BANKL' THEN `BANK_KEY`
                   WHEN 'BANKN' THEN `BANK_ACCT`
                   ELSE `` ).
  ENDMETHOD.

  METHOD bank_line.
    DATA(lv_id) = |BANK/{ is_ent-key }|.
    READ TABLE mt_line INTO DATA(ls_l) WITH TABLE KEY key = lv_id.
    IF sy-subrc = 0.
      rr = ls_l-ref.
      RETURN.
    ENDIF.
    SPLIT is_ent-key AT `|` INTO DATA(lv_banks) DATA(lv_bankl) DATA(lv_bankn).
    lv_banks = to_upper( condense( lv_banks ) ).
    lv_bankl = to_upper( condense( lv_bankl ) ).
    lv_bankn = condense( lv_bankn ).
    " The partner's ID of this account, if it has the account today.
    DATA lv_bkvid TYPE bu_bkvid.
    LOOP AT mt_bk INTO DATA(ls_bk) WHERE banks = lv_banks AND bankn = lv_bankn.
      IF to_upper( ls_bk-bankl ) = lv_bankl.
        lv_bkvid = ls_bk-bkvid.
        EXIT.
      ENDIF.
    ENDLOOP.
    DATA lv_task TYPE c LENGTH 1.
    IF is_ent-task = gc_del.
      IF lv_bkvid IS INITIAL.
        mo_log->add( iv_row = is_ent-row iv_type = 'W' iv_part = `Bank details` iv_field = is_ent-key
                     iv_msg = 'The business partner does not have this bank account today - nothing to delete' ).
        RETURN.
      ENDIF.
      lv_task = gc_del.
    ELSEIF lv_bkvid IS NOT INITIAL.
      lv_task = gc_upd.
    ELSE.
      lv_task  = gc_ins.
      " The ID the file asks for (KNBK / LFBK-BVTYP) if the partner does not
      " use it, else the next free one.
      DATA(lv_ask) = CONV bu_bkvid( to_upper( condense( CONV string( iv_bkvid ) ) ) ).
      IF lv_ask IS NOT INITIAL AND NOT line_exists( mt_bk[ bkvid = lv_ask ] )
         AND NOT line_exists( mt_bkused[ table_line = lv_ask ] ).
        lv_bkvid = lv_ask.
      ELSE.
        lv_bkvid = |{ mv_bknext WIDTH = 4 ALIGN = RIGHT PAD = '0' }|.
        mv_bknext = mv_bknext + 1.
      ENDIF.
      INSERT lv_bkvid INTO TABLE mt_bkused.
    ENDIF.
    rr = new_line( sub( ir = ir_ext iv_path = `PARTNER-CENTRAL_DATA-BANKDETAIL-BANKDETAILS` ) ).
    IF rr IS NOT BOUND.
      RETURN.
    ENDIF.
    put( ir = rr iv_path = `TASK`     iv_val = lv_task ).
    put( ir = rr iv_path = `DATA_KEY` iv_val = lv_bkvid ).
    IF lv_task = gc_ins.
      put( ir = rr iv_path = `DATA-BANK_CTRY`  iv_val = lv_banks ).
      put( ir = rr iv_path = `DATAX-BANK_CTRY` iv_val = abap_true ).
      put( ir = rr iv_path = `DATA-BANK_KEY`   iv_val = lv_bankl ).
      put( ir = rr iv_path = `DATAX-BANK_KEY`  iv_val = abap_true ).
      put( ir = rr iv_path = `DATA-BANK_ACCT`  iv_val = lv_bankn ).
      put( ir = rr iv_path = `DATAX-BANK_ACCT` iv_val = abap_true ).
    ENDIF.
    INSERT VALUE #( key = lv_id ref = rr ) INTO TABLE mt_line.
  ENDMETHOD.

  METHOD bp_line.
    DATA(lv_id) = |{ is_ent-grp }/{ is_ent-key }|.
    READ TABLE mt_line INTO DATA(ls_l) WITH TABLE KEY key = lv_id.
    IF sy-subrc = 0.
      rr = ls_l-ref.
      RETURN.
    ENDIF.
    DATA(lv_path) = SWITCH string( is_ent-grp
                      WHEN 'BPID' THEN `PARTNER-CENTRAL_DATA-IDENT_NUMBER-IDENT_NUMBERS`
                      WHEN 'BPRL' THEN `PARTNER-CENTRAL_DATA-ROLE-ROLES`
                      ELSE `` ).
    IF lv_path IS INITIAL.
      RETURN.
    ENDIF.
    rr = new_line( sub( ir = ir_ext iv_path = lv_path ) ).
    IF rr IS NOT BOUND.
      RETURN.
    ENDIF.
    put( ir = rr iv_path = `TASK` iv_val = is_ent-task ).
    IF is_ent-grp = 'BPRL'.
      " The role is the key itself.
      put( ir = rr iv_path = `DATA_KEY` iv_val = is_ent-key ).
    ELSE.
      " Type and number; a number may hold the separator, so the rest of
      " the key is the number.
      SPLIT is_ent-key AT `|` INTO DATA(lv_ityp) DATA(lv_inum).
      put( ir = rr iv_path = `DATA_KEY-IDENTIFICATIONCATEGORY` iv_val = lv_ityp ).
      put( ir = rr iv_path = `DATA_KEY-IDENTIFICATIONNUMBER`   iv_val = lv_inum ).
    ENDIF.
    INSERT VALUE #( key = lv_id ref = rr ) INTO TABLE mt_line.
  ENDMETHOD.

  METHOD build.
    CLEAR: es_ext, ev_guid, mt_line, mt_bk, mv_bknext, mt_bkused, mt_skip.
    DATA(lv_create) = xsdbool( is_obj-exists = abap_false ).
    DATA(lv_task) = COND #( WHEN lv_create = abap_true THEN gc_ins ELSE gc_upd ).
    DATA lr_ext TYPE REF TO data.
    GET REFERENCE OF es_ext INTO lr_ext.
    DATA(lr_obj) = sub( ir = lr_ext iv_path = COND #( WHEN gc_side = 'C' THEN `CUSTOMER` ELSE `VENDOR` ) ).
    DATA(lv_bp0) = COND bu_partner( WHEN lv_create = abap_false
                                    THEN lcl_cfg=>bp_of( CONV @@NUMTYPE@@( is_obj-num ) ) ).
    mt_bk     = lcl_cfg=>bp_banks( lv_bp0 ).
    mv_bknext = lcl_cfg=>bp_bank_next( lv_bp0 ).

    " ---- the customer / supplier
    put( ir = lr_obj iv_path = `HEADER-OBJECT_TASK` iv_val = lv_task ).
    IF is_obj-num IS NOT INITIAL.
      put( ir = lr_obj iv_path = |HEADER-OBJECT_INSTANCE-{ lcl_cat=>grp( 'CENT' )-numfld }| iv_val = is_obj-num ).
    ENDIF.
    DATA(lr_cd)  = sub( ir = lr_obj iv_path = `CENTRAL_DATA-CENTRAL` ).
    IF lv_create = abap_true.
      DATA(lv_ktf) = COND string( WHEN gc_side = 'C' THEN `KTOKD` ELSE `KTOKK` ).
      put( ir = lr_cd iv_path = |DATA-{ lv_ktf }| iv_val = p_ktogr ).
      put( ir = lr_cd iv_path = |DATAX-{ lv_ktf }| iv_val = abap_true ).
    ENDIF.

    " ---- the entries: company codes, sales areas, repeating entries
    LOOP AT is_obj-ent INTO DATA(ls_e).
      IF ls_e-grp = 'BANK'.
        " A new or a deleted account gets its line here; an existing one
        " only when one of its fields changes (see the values below) - an
        " update line with nothing in it is not sent.
        IF ls_e-task = gc_ins OR ls_e-task = gc_del.
          DATA(lv_bvask) = ``.
          LOOP AT is_obj-chg INTO DATA(ls_bv) WHERE grp = 'BANK' AND key = ls_e-key.
            IF ls_bv-fld-api = 'BVTYP'.
              ASSIGN ls_bv-new->* TO FIELD-SYMBOL(<lv_bvv>).
              lv_bvask = <lv_bvv>.
            ENDIF.
          ENDLOOP.
          bank_line( ir_ext = lr_ext is_ent = ls_e iv_bkvid = lv_bvask ).
        ENDIF.
        CONTINUE.
      ENDIF.
      " An identification number or a role of the business partner: its
      " line is on the partner. One that exists and changes nothing is not
      " sent, as below.
      IF lcl_cat=>is_bp( ls_e-grp ) = abap_true.
        IF ls_e-task = gc_ins OR ls_e-task = gc_del
           OR line_exists( is_obj-chg[ grp = ls_e-grp key = ls_e-key ] ).
          DATA(lr_bpl) = bp_line( ir_ext = lr_ext is_ent = ls_e ).
          IF lr_bpl IS NOT BOUND.
            APPEND VALUE #( row = ls_e-row part = lcl_cat=>grp( ls_e-grp )-text field = ls_e-key type = 'E'
                            msg = |SAP's interface has no place for { to_lower( lcl_cat=>grp( ls_e-grp )-text ) } here| )
                   TO mt_skip.
          ENDIF.
        ENDIF.
        CONTINUE.
      ENDIF.
      " A company code, sales area or entry that exists and changes nothing
      " is not sent. An update line with nothing in it still made SAP check
      " that part of the record again - at Cipla unchanged supplier data sent
      " along was what a change was refused for (HONC, CRS 20.11.2026). What
      " hangs under it - an entry, a text - places its line when it needs it.
      IF ls_e-task = gc_upd AND NOT line_exists( is_obj-chg[ grp = ls_e-grp key = ls_e-key ] ).
        CONTINUE.
      ENDIF.
      DATA(lr_l) = line_of( ir_obj = lr_obj is_ent = ls_e ).
      " The task of a line created as a parent is the parent's own.
      IF lr_l IS BOUND.
        put( ir = lr_l iv_path = `TASK` iv_val = ls_e-task ).
      ENDIF.
    ENDLOOP.

    " ---- the values
    DATA lv_addr TYPE abap_bool.
    " What a number carries besides itself: country, "standard", "do not use".
    TYPES: BEGIN OF ty_catt,
             api TYPE fieldname,
             val TYPE string,
             chg TYPE ty_chg,
           END OF ty_catt,
           tt_catt TYPE STANDARD TABLE OF ty_catt WITH EMPTY KEY.
    TYPES: BEGIN OF ty_com,
             kind TYPE string,
             cons TYPE ad_consnum,
             val  TYPE string,
             ext  TYPE string,
             xval TYPE abap_bool,
             xext TYPE abap_bool,
             del  TYPE abap_bool,
             att  TYPE tt_catt,
           END OF ty_com.
    DATA lt_com TYPE STANDARD TABLE OF ty_com WITH EMPTY KEY.
    " the address notes of this record, for the partner's address of a new record
    DATA lv_anote TYPE string.
    CLEAR lv_anote.
    TYPES: BEGIN OF ty_tax,
             digit TYPE string,
             chg   TYPE ty_chg,
           END OF ty_tax.
    DATA lt_tax TYPE STANDARD TABLE OF ty_tax WITH EMPTY KEY.
    DATA ls_brs TYPE ty_chg.
    DATA lv_brs TYPE abap_bool.
    CLEAR: ls_brs, lv_brs.
    LOOP AT is_obj-chg INTO DATA(ls_c).
      " The driver's planning point (SAP DSD), the risk class (SAP Credit
      " Management) and the names of existing contact persons: no place in
      " the request - written after the save (DSD_DIRECT, UKM_DIRECT,
      " CPN_DIRECT).
      IF ls_c-fld-dsd = abap_true OR ls_c-fld-ukm = abap_true OR ls_c-fld-cpn = abap_true.
        CONTINUE.
      ENDIF.
      " The invoice summary data of Japan: a table of its own - handed to
      " the BP interface in a call of its own after the save (ISJ_DIRECT).
      IF ls_c-fld-isj = abap_true.
        CONTINUE.
      ENDIF.
      ASSIGN ls_c-new->* TO FIELD-SYMBOL(<lv_new>).
      CASE ls_c-fld-grp.
        WHEN 'CENT'.
          " The industry key is decided after the loop (see "industry key").
          IF ls_c-fld-api = 'BRSCH' AND ls_c-clear = abap_false.
            ls_brs = ls_c.
            lv_brs = abap_true.
            CONTINUE.
          ENDIF.
          " Tax numbers belong to the business partner, under a category of
          " country and digit (IN3, JP1 ...). Written into KNA1 / LFA1 only,
          " the number does not show in BP and the next BP save can lose it
          " (Cipla Incident 542). Where the country has no such category the
          " number stays on the customer / supplier, as before.
          DATA(lv_tdig) = SWITCH string( ls_c-fld-api WHEN 'STCD1' THEN `1` WHEN 'STCD2' THEN `2`
                                                      WHEN 'STCD3' THEN `3` WHEN 'STCD4' THEN `4`
                                                      WHEN 'STCD5' THEN `5` WHEN 'STCD6' THEN `6`
                                                      WHEN 'STCEG' THEN `0` ELSE `` ).
          IF lv_tdig IS NOT INITIAL.
            APPEND VALUE #( digit = lv_tdig chg = ls_c ) TO lt_tax.
            CONTINUE.
          ENDIF.
          set_field( ir_line = lr_cd is_chg = ls_c ).

        WHEN 'BANK'.
          READ TABLE is_obj-ent INTO DATA(ls_bke) WITH KEY grp = 'BANK' key = ls_c-key.
          IF sy-subrc <> 0.
            skip( is_chg = ls_c iv_why = 'The row names no bank account (country, bank key, account) this value belongs to' ).
            CONTINUE.
          ENDIF.
          IF ls_c-fld-api = 'BVTYP'.
            " The bank details ID: taken for a new account (above); the ID
            " of an existing account is its key and cannot be changed.
            IF ls_bke-task <> gc_ins.
              mo_log->add( iv_row = ls_c-row iv_obj = is_obj-num iv_type = 'W' iv_part = `Bank details`
                           iv_field = ls_c-fld-name
                           iv_msg = 'The bank details ID of an existing account cannot be changed - left as it is' ).
            ENDIF.
            CONTINUE.
          ENDIF.
          DATA(lv_bcomp) = bank_comp( ls_c-fld-api ).
          IF lv_bcomp IS INITIAL.
            mo_log->add( iv_row = ls_c-row iv_obj = is_obj-num iv_type = 'W' iv_part = `Bank details`
                         iv_field = ls_c-fld-name
                         iv_msg = |{ ls_c-fld-name } is not part of the business partner's bank details | &&
                                  |in S/4HANA - not changed| ).
            CONTINUE.
          ENDIF.
          DATA(lr_bkl) = bank_line( ir_ext = lr_ext is_ent = ls_bke ).
          IF lr_bkl IS BOUND.
            ASSIGN ls_c-new->* TO FIELD-SYMBOL(<lv_bkv>).
            put( ir = lr_bkl iv_path = |DATA-{ lv_bcomp }|  iv_val = <lv_bkv> ).
            put( ir = lr_bkl iv_path = |DATAX-{ lv_bcomp }| iv_val = abap_true ).
          ELSEIF ls_bke-task <> gc_del.
            skip( is_chg = ls_c iv_why = 'The bank account of this row could not be placed on the business partner' ).
          ENDIF.

        WHEN 'ADDR'.
          " Written through Business Address Services after the save
          " (ADDR_DIRECT): the request has no place for it.
          IF ls_c-fld-bas = abap_true.
            CONTINUE.
          ENDIF.
          IF ls_c-fld-api = 'ADR_NOTES'.
            " The address notes: a line of their own beside the postal
            " data, in the logon language.
            DATA(lr_an) = new_line( sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-REMARK-REMARKS` ) ).
            IF lr_an IS NOT BOUND.
              skip( is_chg = ls_c iv_why = `SAP's interface has no place for the address notes here` ).
              CONTINUE.
            ENDIF.
            put( ir = lr_an iv_path = `TASK`
                 iv_val = COND string( WHEN ls_c-clear = abap_true   THEN gc_del
                                       WHEN ls_c-oldx IS NOT INITIAL THEN gc_upd
                                       ELSE gc_ins ) ).
            put( ir = lr_an iv_path = `DATA-LANGU`      iv_val = sy-langu ).
            put( ir = lr_an iv_path = `DATA-ADR_NOTES`  iv_val = <lv_new> ).
            put( ir = lr_an iv_path = `DATAX-LANGU`     iv_val = abap_true ).
            put( ir = lr_an iv_path = `DATAX-ADR_NOTES` iv_val = abap_true ).
            lv_anote = <lv_new>.
          ELSE.
            set_field( ir_line = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-POSTAL` ) is_chg = ls_c ).
          ENDIF.
          lv_addr = abap_true.

        WHEN 'BPGN'.
          " The partner's general data: the value in the central data, in
          " the part the field belongs to, and its change flag beside it.
          DATA(lv_gsub) = COND string( WHEN ls_c-fld-sub IS NOT INITIAL THEN |-{ ls_c-fld-sub }| ).
          DATA(lr_gd) = sub( ir = lr_ext iv_path = |PARTNER-CENTRAL_DATA-COMMON-DATA{ lv_gsub }-{ ls_c-fld-api }| ).
          DATA(lr_gx) = sub( ir = lr_ext iv_path = |PARTNER-CENTRAL_DATA-COMMON-DATAX{ lv_gsub }-{ ls_c-fld-api }| ).
          IF lr_gd IS NOT BOUND OR lr_gx IS NOT BOUND.
            skip( is_chg = ls_c
                  iv_why = |SAP's interface has no place or no change flag for { ls_c-fld-api } in the | &&
                           |business partner's central data| ).
            CONTINUE.
          ENDIF.
          ASSIGN lr_gd->* TO FIELD-SYMBOL(<lv_gd>).
          ASSIGN lr_gx->* TO FIELD-SYMBOL(<lv_gx>).
          TRY.
              <lv_gd> = <lv_new>.
            CATCH cx_sy_conversion_error.
              skip( is_chg = ls_c iv_why = |The value does not fit the field { ls_c-fld-api } of SAP's interface| ).
              CONTINUE.
          ENDTRY.
          <lv_gx> = abap_true.

        WHEN 'BPID' OR 'BPRL'.
          " A field of an identification number: in the number's own line.
          READ TABLE is_obj-ent INTO DATA(ls_pe) WITH KEY grp = ls_c-fld-grp key = ls_c-key.
          IF sy-subrc <> 0.
            skip( is_chg = ls_c
                  iv_why = |The row does not say which { to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) } this value belongs to| ).
            CONTINUE.
          ENDIF.
          DATA(lr_pel) = bp_line( ir_ext = lr_ext is_ent = ls_pe ).
          IF lr_pel IS NOT BOUND.
            skip( is_chg = ls_c
                  iv_why = |SAP's interface has no place for { to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) } here| ).
            CONTINUE.
          ENDIF.
          set_field( ir_line = lr_pel is_chg = ls_c ).

        WHEN 'COMM'.
          " One line per kind of number: the standard telephone, the
          " mobile, the fax, the e-mail.
          DATA(lv_kind) = COND string( WHEN ls_c-fld-api = 'MOBILE' THEN `MOB`
                                       WHEN ls_c-fld-tab = 'ADR2'   THEN `TEL`
                                       WHEN ls_c-fld-tab = 'ADR3'   THEN `FAX`
                                       ELSE `SMTP` ).
          READ TABLE lt_com ASSIGNING FIELD-SYMBOL(<ls_com>) WITH KEY kind = lv_kind.
          IF sy-subrc <> 0.
            APPEND VALUE #( kind = lv_kind cons = COND #( WHEN mo_db IS BOUND
                                                          THEN mo_db->consnumber( is_f = ls_c-fld iv_num = is_obj-num ) ) )
                   TO lt_com ASSIGNING <ls_com>.
          ENDIF.
          IF ls_c-fld-api = 'EXTENSION'.
            <ls_com>-ext  = <lv_new>.
            <ls_com>-xext = abap_true.
          ELSEIF ls_c-fld-api = 'COUNTRY' OR ls_c-fld-api = 'STD_NO' OR ls_c-fld-api = 'FLG_NOUSE'
                 OR ls_c-fld-api = 'COMM_NOTES'.
            APPEND VALUE #( api = ls_c-fld-api val = <lv_new> chg = ls_c ) TO <ls_com>-att.
          ELSE.
            <ls_com>-val  = <lv_new>.
            <ls_com>-xval = abap_true.
            <ls_com>-del  = ls_c-clear.
          ENDIF.
          lv_addr = abap_true.

        WHEN 'TXTC' OR 'TXTB' OR 'TXTS'.
          DATA lr_tt TYPE REF TO data.
          CLEAR lr_tt.
          IF ls_c-fld-grp = 'TXTC'.
            lr_tt = sub( ir = lr_obj iv_path = `CENTRAL_DATA-TEXT-TEXTS` ).
          ELSE.
            DATA(lv_pg) = lcl_cat=>grp( ls_c-fld-grp )-parent.
            DATA(lr_pl) = line_of( ir_obj = lr_obj is_ent = VALUE #( grp = lv_pg key = ls_c-key
                                     task = VALUE #( is_obj-ent[ grp = lv_pg key = ls_c-key ]-task DEFAULT gc_upd ) ) ).
            lr_tt = sub( ir = lr_pl iv_path = `TEXTS-TEXTS` ).
          ENDIF.
          DATA(lr_tl) = new_line( lr_tt ).
          IF lr_tl IS BOUND.
            DATA lr_old TYPE REF TO data.
            CLEAR lr_old.
            IF mo_db IS BOUND.
              lr_old = mo_db->value( is_f = ls_c-fld iv_num = is_obj-num iv_key = ls_c-key ).
            ENDIF.
            DATA(lv_had) = abap_false.
            IF lr_old IS BOUND.
              ASSIGN lr_old->* TO FIELD-SYMBOL(<lv_old>).
              lv_had = xsdbool( <lv_old> IS NOT INITIAL ).
            ENDIF.
            put( ir = lr_tl iv_path = `TASK`
                 iv_val = COND string( WHEN ls_c-clear = abap_true THEN gc_del
                                       WHEN lv_had = abap_true    THEN gc_upd
                                       ELSE gc_ins ) ).
            put( ir = lr_tl iv_path = `DATA_KEY-TEXT_ID` iv_val = ls_c-fld-tdid ).
            put( ir = lr_tl iv_path = `DATA_KEY-LANGU`   iv_val = p_tlang ).
            IF ls_c-clear = abap_false.
              put( ir = lr_tl iv_path = `DATA` iv_val = text_lines( CONV string( <lv_new> ) ) ).
            ENDIF.
          ELSE.
            skip( is_chg = ls_c iv_why = 'SAP''s interface has no place for this text here' ).
          ENDIF.

        WHEN OTHERS.
          " A company code, a sales area or a repeating entry.
          READ TABLE is_obj-ent INTO DATA(ls_en) WITH KEY grp = ls_c-fld-grp key = ls_c-key.
          IF sy-subrc <> 0.
            skip( is_chg = ls_c
                  iv_why = |The row does not say which { to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) } this value belongs to| ).
            CONTINUE.
          ENDIF.
          DATA(lr_el) = line_of( ir_obj = lr_obj is_ent = ls_en ).
          IF lr_el IS NOT BOUND.
            skip( is_chg = ls_c
                  iv_why = |SAP's interface has no place for { to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) } here| ).
            CONTINUE.
          ENDIF.
          IF ls_c-fld-name = lcl_cat=>partner_name( ).
            " The partner number has the length its partner type uses:
            " a personnel number has 8 digits, the others 10.
            DATA(lv_parvw) = CONV parvw( segment( val = ls_c-key index = lines( lcl_cat=>key_names( ls_c-fld-grp ) ) - 1 sep = `|` ) ).
            DATA(lv_pv) = condense( CONV string( <lv_new> ) ).
            IF lv_pv CO '0123456789'.
              DATA(lv_len) = COND i( WHEN lcl_cfg=>nrart( lv_parvw ) = 'PE' THEN 8 ELSE 10 ).
              lv_pv = lcl_util=>alpha( iv_in = lv_pv iv_len = lv_len ).
            ENDIF.
            put( ir = lr_el iv_path = `DATA-PARTNER`  iv_val = lv_pv ).
            put( ir = lr_el iv_path = `DATAX-PARTNER` iv_val = abap_true ).
          ELSE.
            set_field( ir_line = lr_el is_chg = ls_c ).
          ENDIF.
      ENDCASE.
    ENDLOOP.

    " ---- industry key
    " In S/4HANA KNA1 / LFA1-BRSCH is derived at every save from the business
    " partner's STANDARD industry (CVI "Assign Industries", SAP KBA 3581473).
    " A key sent on the customer / supplier alone did not take, or the save
    " was refused with CVI_MAPPING 002 "Industry ... could not be assigned"
    " because the partner's old standard industry stayed in the way (Cipla,
    " HONC and MASS, 11.2026). Where CVI assigns a partner industry to the
    " key, that industry is made the partner's standard one; SAP then gives
    " the customer / supplier the key. Without such an assignment the key is
    " sent as before and the check after the save says whether it took.
    IF lv_brs = abap_true.
      ASSIGN ls_brs-new->* TO FIELD-SYMBOL(<lv_brn>).
      DATA(lt_icand) = lcl_cfg=>inds_for( <lv_brn> ).
      DATA(lt_ihave) = lcl_cfg=>bp_inds( lv_bp0 ).
      DATA ls_itgt TYPE lcl_cfg=>ty_ind.
      CLEAR ls_itgt.
      " Nothing to do on the partner when its standard industry gives the key.
      DATA(lv_istd) = abap_false.
      LOOP AT lt_icand INTO DATA(ls_ic).
        IF line_exists( lt_ihave[ istype = ls_ic-istype ind_sector = ls_ic-ind_sector isdef = abap_true ] ).
          lv_istd = abap_true.
          EXIT.
        ENDIF.
      ENDLOOP.
      IF lv_istd = abap_false.
        " The industry CVI itself assigns to the key; else the only one.
        READ TABLE lt_icand INTO ls_itgt WITH KEY isdef = abap_true.
        IF sy-subrc <> 0 AND lines( lt_icand ) = 1.
          ls_itgt = lt_icand[ 1 ].
        ENDIF.
      ENDIF.
      IF ls_itgt-ind_sector IS NOT INITIAL.
        DATA ls_ins TYPE bus_ei_bupa_industrysector.
        LOOP AT lt_ihave INTO DATA(ls_ih) WHERE istype = ls_itgt-istype AND isdef = abap_true.
          IF ls_ih-ind_sector = ls_itgt-ind_sector.
            CONTINUE.
          ENDIF.
          " The old standard industry only loses the flag; it stays.
          CLEAR ls_ins.
          ls_ins-task                = gc_upd.
          ls_ins-data_key-keysystem  = ls_ih-istype.
          ls_ins-data_key-ind_sector = ls_ih-ind_sector.
          ls_ins-data-ind_default    = abap_false.
          ls_ins-datax-ind_default   = abap_true.
          APPEND ls_ins TO es_ext-partner-central_data-industry-industries.
        ENDLOOP.
        CLEAR ls_ins.
        ls_ins-task                = COND #( WHEN line_exists( lt_ihave[ istype     = ls_itgt-istype
                                                                          ind_sector = ls_itgt-ind_sector ] )
                                             THEN gc_upd ELSE gc_ins ).
        ls_ins-data_key-keysystem  = ls_itgt-istype.
        ls_ins-data_key-ind_sector = ls_itgt-ind_sector.
        ls_ins-data-ind_default    = abap_true.
        ls_ins-datax-ind_default   = abap_true.
        APPEND ls_ins TO es_ext-partner-central_data-industry-industries.
        mo_log->add( iv_row = ls_brs-row iv_obj = is_obj-num iv_type = 'I' iv_field = ls_brs-fld-name
                     iv_new = ls_brs-newx
                     iv_msg = |Industry { ls_itgt-ind_sector } (industry system { ls_itgt-istype }) is made the | &&
                              |business partner's standard industry - SAP derives the industry key from it| ).
      ENDIF.
      " The key itself: on a creation, and wherever the partner's industries
      " are not touched. On a change that switches the standard industry it
      " is left out - sent as well, CVI assigned the industry to the partner
      " a second time (HONC, CRS 19.11.2026).
      IF lv_create = abap_true OR ls_itgt-ind_sector IS INITIAL.
        set_field( ir_line = lr_cd is_chg = ls_brs ).
      ENDIF.
    ENDIF.

    " ---- telephone, mobile, fax, e-mail
    LOOP AT lt_com INTO DATA(ls_cm).
      DATA(lv_tpath) = SWITCH string( ls_cm-kind WHEN `TEL` OR `MOB` THEN `CENTRAL_DATA-ADDRESS-COMMUNICATION-PHONE-PHONE`
                                                 WHEN `FAX`          THEN `CENTRAL_DATA-ADDRESS-COMMUNICATION-FAX-FAX`
                                                 ELSE                     `CENTRAL_DATA-ADDRESS-COMMUNICATION-SMTP-SMTP` ).
      DATA(lv_vfld) = SWITCH string( ls_cm-kind WHEN `TEL` OR `MOB` THEN `TELEPHONE`
                                                WHEN `FAX`          THEN `FAX`
                                                ELSE                     `E_MAIL` ).
      " The country or a flag of a number the record does not have and the
      " row does not give: nowhere to put it - said, not sent as an empty
      " new number.
      IF ls_cm-cons IS INITIAL AND ls_cm-xval = abap_false AND ls_cm-att IS NOT INITIAL.
        LOOP AT ls_cm-att INTO DATA(ls_at0).
          skip( is_chg = ls_at0-chg
                iv_why = |{ ls_at0-chg-fld-name } belongs to a number the record does not have and this | &&
                         |row does not give - give the number in the same row| ).
        ENDLOOP.
        CONTINUE.
      ENDIF.
      DATA(lr_cl) = new_line( sub( ir = lr_obj iv_path = lv_tpath ) ).
      IF lr_cl IS NOT BOUND.
        CONTINUE.
      ENDIF.
      DATA(lv_ctask) = COND string( WHEN ls_cm-cons IS INITIAL                 THEN gc_ins
                                    WHEN ls_cm-del = abap_true                 THEN gc_del
                                    ELSE gc_upd ).
      put( ir = lr_cl iv_path = `CONTACT-TASK` iv_val = lv_ctask ).
      IF ls_cm-cons IS NOT INITIAL.
        put( ir = lr_cl iv_path = `CONTACT-DATA-CONSNUMBER`  iv_val = ls_cm-cons ).
        put( ir = lr_cl iv_path = `CONTACT-DATAX-CONSNUMBER` iv_val = abap_true ).
      ELSE.
        " One standard number per address: a new mobile is the standard
        " number only when there is no landline, in SAP or in this row.
        DATA(lv_stdno) = abap_true.
        IF ls_cm-kind = `MOB`.
          IF line_exists( lt_com[ kind = `TEL` del = abap_false ] ).
            lv_stdno = abap_false.
          ELSEIF mo_db IS BOUND AND lv_create = abap_false
                 AND mo_db->rec( iv_grp = 'COMM' iv_num = is_obj-num iv_key = `ADR2` ) IS BOUND.
            lv_stdno = abap_false.
          ENDIF.
        ENDIF.
        IF lv_stdno = abap_true.
          put( ir = lr_cl iv_path = `CONTACT-DATA-STD_NO`  iv_val = abap_true ).
          put( ir = lr_cl iv_path = `CONTACT-DATAX-STD_NO` iv_val = abap_true ).
        ENDIF.
      ENDIF.
      IF ls_cm-xval = abap_true.
        put( ir = lr_cl iv_path = |CONTACT-DATA-{ lv_vfld }|  iv_val = ls_cm-val ).
        put( ir = lr_cl iv_path = |CONTACT-DATAX-{ lv_vfld }| iv_val = abap_true ).
      ENDIF.
      IF ls_cm-xext = abap_true.
        put( ir = lr_cl iv_path = `CONTACT-DATA-EXTENSION`  iv_val = ls_cm-ext ).
        put( ir = lr_cl iv_path = `CONTACT-DATAX-EXTENSION` iv_val = abap_true ).
      ENDIF.
      IF ls_cm-kind = `MOB`.
        put( ir = lr_cl iv_path = `CONTACT-DATA-R_3_USER`  iv_val = gc_mobile ).
        put( ir = lr_cl iv_path = `CONTACT-DATAX-R_3_USER` iv_val = abap_true ).
      ENDIF.
      " Country, "standard number", "do not use" - what the file says, also
      " over the standard flag set for a new number above.
      LOOP AT ls_cm-att INTO DATA(ls_at).
        " The notes on the number: a line of their own beside it, in the
        " logon language.
        IF ls_at-api = 'COMM_NOTES'.
          DATA(lr_cn) = new_line( sub( ir = lr_cl iv_path = `REMARK-REMARKS` ) ).
          IF lr_cn IS NOT BOUND.
            skip( is_chg = ls_at-chg iv_why = `SAP's interface has no place for the notes on this number` ).
            CONTINUE.
          ENDIF.
          put( ir = lr_cn iv_path = `TASK`
               iv_val = COND string( WHEN ls_at-chg-clear = abap_true   THEN gc_del
                                     WHEN ls_at-chg-oldx IS NOT INITIAL THEN gc_upd
                                     ELSE gc_ins ) ).
          put( ir = lr_cn iv_path = `DATA-LANGU`       iv_val = sy-langu ).
          put( ir = lr_cn iv_path = `DATA-COMM_NOTES`  iv_val = ls_at-val ).
          put( ir = lr_cn iv_path = `DATAX-LANGU`      iv_val = abap_true ).
          put( ir = lr_cn iv_path = `DATAX-COMM_NOTES` iv_val = abap_true ).
          CONTINUE.
        ENDIF.
        IF sub( ir = lr_cl iv_path = |CONTACT-DATA-{ ls_at-api }| ) IS NOT BOUND
           OR sub( ir = lr_cl iv_path = |CONTACT-DATAX-{ ls_at-api }| ) IS NOT BOUND.
          skip( is_chg = ls_at-chg
                iv_why = |SAP's interface has no place or no change flag for { ls_at-api } on this number| ).
          CONTINUE.
        ENDIF.
        put( ir = lr_cl iv_path = |CONTACT-DATA-{ ls_at-api }|  iv_val = ls_at-val ).
        put( ir = lr_cl iv_path = |CONTACT-DATAX-{ ls_at-api }| iv_val = abap_true ).
      ENDLOOP.
    ENDLOOP.

    " ---- tax numbers: on the business partner where the country has the category
    IF lt_tax IS NOT INITIAL.
      DATA lv_tcty TYPE string.
      DATA(lr_tcp) = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-POSTAL-DATA-COUNTRY` ).
      IF lr_tcp IS BOUND.
        ASSIGN lr_tcp->* TO FIELD-SYMBOL(<lv_tcp>).
        lv_tcty = <lv_tcp>.
      ENDIF.
      IF lv_tcty IS INITIAL AND mo_db IS BOUND AND lv_create = abap_false.
        DATA(lr_tdb) = mo_db->value( is_f = lcl_cat=>by_name( `ADRC-COUNTRY` ) iv_num = is_obj-num iv_key = `` ).
        IF lr_tdb IS BOUND.
          ASSIGN lr_tdb->* TO FIELD-SYMBOL(<lv_tdb>).
          lv_tcty = <lv_tdb>.
        ENDIF.
      ENDIF.
      LOOP AT lt_tax INTO DATA(ls_tx).
        DATA(lv_tcat) = COND bptaxtype( WHEN lv_tcty IS NOT INITIAL
                                        THEN lcl_cfg=>tax_cat( iv_country = lv_tcty iv_digit = ls_tx-digit ) ).
        IF lv_tcat IS INITIAL.
          set_field( ir_line = lr_cd is_chg = ls_tx-chg ).     " no category: as before
          CONTINUE.
        ENDIF.
        DATA: lv_told   TYPE bptaxnum,
              lv_toldxl TYPE bptaxnumxl.
        DATA(lv_thas) = lcl_cfg=>taxnum_of( EXPORTING iv_bp = lv_bp0 iv_type = lv_tcat
                                            IMPORTING ev_num = lv_told ev_numxl = lv_toldxl ).
        DATA ls_tn TYPE bus_ei_bupa_taxnumber.
        CLEAR ls_tn.
        ls_tn-data_key-taxtype = lv_tcat.
        IF ls_tx-chg-clear = abap_true.
          IF lv_thas = abap_false.
            CONTINUE.                            " nothing there to remove
          ENDIF.
          ls_tn-task               = gc_del.
          ls_tn-data_key-taxnumber = lv_told.
          ls_tn-data_key-taxnumxl  = lv_toldxl.
        ELSE.
          ASSIGN ls_tx-chg-new->* TO FIELD-SYMBOL(<lv_tnv>).
          DATA(lv_tnum) = condense( CONV string( <lv_tnv> ) ).
          ls_tn-task = COND #( WHEN lv_thas = abap_true THEN gc_upd ELSE gc_ins ).
          " Up to 20 characters the number is TAXNUM; a longer one only fits
          " TAXNUMXL, which is where BP itself keeps it.
          IF strlen( lv_tnum ) > 20.
            ls_tn-data_key-taxnumxl  = lv_tnum.
          ELSE.
            ls_tn-data_key-taxnumber = lv_tnum.
          ENDIF.
        ENDIF.
        APPEND ls_tn TO es_ext-partner-central_data-taxnumber-taxnumbers.
      ENDLOOP.
    ENDIF.

    IF lv_addr = abap_true.
      put( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-TASK` iv_val = lv_task ).
      " A postal code is checked against its country: a row that changes
      " the one without the other sends the country SAP already has.
      DATA(lr_px) = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-POSTAL-DATAX` ).
      FIELD-SYMBOLS: <lv_xp> TYPE any,
                     <lv_xc> TYPE any.
      IF lr_px IS BOUND.
        ASSIGN lr_px->* TO FIELD-SYMBOL(<ls_px>).
        ASSIGN COMPONENT 'POSTL_COD1' OF STRUCTURE <ls_px> TO <lv_xp>.
        ASSIGN COMPONENT 'COUNTRY' OF STRUCTURE <ls_px> TO <lv_xc>.
      ENDIF.
      IF <lv_xp> IS ASSIGNED AND <lv_xc> IS ASSIGNED AND <lv_xp> = abap_true AND <lv_xc> <> abap_true
         AND mo_db IS BOUND.
        DATA(lr_cty) = mo_db->value( is_f = lcl_cat=>by_name( `ADRC-COUNTRY` ) iv_num = is_obj-num iv_key = `` ).
        IF lr_cty IS BOUND.
          ASSIGN lr_cty->* TO FIELD-SYMBOL(<lv_cty>).
          put( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-POSTAL-DATA-COUNTRY` iv_val = <lv_cty> ).
          <lv_xc> = abap_true.
        ENDIF.
      ENDIF.
    ENDIF.

    " ---- the business partner
    es_ext-partner-header-object_task = lv_task.
    IF lv_create = abap_true.
      TRY.
          ev_guid = cl_system_uuid=>if_system_uuid_static~create_uuid_x16( ).
        CATCH cx_uuid_error INTO DATA(lx_uu).
          " Without a GUID nothing can be created: the record is not sent.
          CLEAR ev_guid.
          APPEND VALUE #( row = is_obj-row type = 'E'
                          msg = |No GUID could be generated for the new business partner ({ lx_uu->get_text( ) })| )
                 TO mt_skip.
      ENDTRY.
    ELSE.
      ev_guid = lcl_cfg=>guid_of( CONV @@NUMTYPE@@( is_obj-num ) ).
    ENDIF.
    es_ext-partner-header-object_instance-bpartnerguid = ev_guid.

    DATA(lv_bp) = lv_bp0.
    DATA lt_role TYPE lcl_cfg=>tt_role.
    DATA(lv_area) = abap_false.
    LOOP AT is_obj-ent INTO ls_e WHERE grp = 'SALE' OR grp = 'PURC'.
      lv_area = abap_true.
    ENDLOOP.
    IF lv_create = abap_true.
      es_ext-partner-central_data-common-data-bp_control-category = gc_org.
      es_ext-partner-central_data-common-data-bp_control-grouping =
        COND #( WHEN p_bpgrp IS NOT INITIAL THEN p_bpgrp ELSE lcl_cfg=>bp_group( p_ktogr ) ).
      " A number given in the file is the partner's number too when its
      " grouping takes numbers from outside; without it SAP asks for one.
      IF is_obj-num IS NOT INITIAL
         AND lcl_cfg=>bp_ext( es_ext-partner-central_data-common-data-bp_control-grouping ) = abap_true.
        es_ext-partner-header-object_instance-bpartner = is_obj-num.
      ENDIF.
      lt_role = lcl_cfg=>bp_roles( p_ktogr ).
      IF lt_role IS INITIAL.
        APPEND COND bu_role( WHEN gc_side = 'C' THEN 'FLCU00' ELSE 'FLVN00' ) TO lt_role.
      ENDIF.
    ENDIF.
    " A company code added to an existing record needs the FI role, as a
    " sales area / purchasing organisation needs its own.
    IF lv_create = abap_false AND line_exists( is_obj-ent[ grp = 'COMP' task = gc_ins ] ).
      DATA(lv_brole) = COND bu_role( WHEN gc_side = 'C' THEN 'FLCU00' ELSE 'FLVN00' ).
      IF NOT line_exists( lt_role[ table_line = lv_brole ] ).
        APPEND lv_brole TO lt_role.
      ENDIF.
    ENDIF.
    IF lv_area = abap_true.
      DATA(lv_arole) = COND bu_role( WHEN gc_side = 'C' THEN 'FLCU01' ELSE 'FLVN01' ).
      IF NOT line_exists( lt_role[ table_line = lv_arole ] ).
        APPEND lv_arole TO lt_role.
      ENDIF.
    ENDIF.
    LOOP AT lt_role INTO DATA(lv_role).
      IF lv_create = abap_false AND lcl_cfg=>has_role( iv_bp = lv_bp iv_role = lv_role ) = abap_true.
        CONTINUE.
      ENDIF.
      " A role the file names itself (BP roles) has its line already.
      IF line_exists( es_ext-partner-central_data-role-roles[ data_key = lv_role ] ).
        CONTINUE.
      ENDIF.
      APPEND VALUE bus_ei_bupa_roles( task = gc_ins data_key = lv_role ) TO es_ext-partner-central_data-role-roles.
    ENDLOOP.

    " The partner's own name, search terms and title - they are fields of
    " the business partner, not of its address. Sent on a creation and on a
    " change, so BP shows what the file says.
    " A partner that is a person has no organisation name: there the name
    " stays with the customer / supplier address, as before.
    DATA(lv_isorg) = xsdbool( lv_create = abap_true OR lcl_cfg=>bp_is_org( lv_bp0 ) = abap_true ).
    LOOP AT is_obj-chg INTO DATA(ls_nb) WHERE grp = 'ADDR'.
      DATA(lv_bpo) = COND string( WHEN lv_isorg = abap_true THEN
                       SWITCH string( ls_nb-fld-api WHEN 'NAME'   THEN `NAME1` WHEN 'NAME_2' THEN `NAME2`
                                                    WHEN 'NAME_3' THEN `NAME3` WHEN 'NAME_4' THEN `NAME4`
                                                    ELSE `` ) ).
      DATA(lv_bpc) = SWITCH string( ls_nb-fld-api WHEN 'SORT1' THEN `SEARCHTERM1` WHEN 'SORT2' THEN `SEARCHTERM2`
                                                  WHEN 'TITLE' THEN `TITLE_KEY`
                                                  ELSE `` ).
      IF lv_bpo IS INITIAL AND lv_bpc IS INITIAL.
        CONTINUE.
      ENDIF.
      ASSIGN ls_nb-new->* TO FIELD-SYMBOL(<lv_nbv>).
      FIELD-SYMBOLS: <lv_nbd> TYPE any,
                     <lv_nbx> TYPE any.
      UNASSIGN: <lv_nbd>, <lv_nbx>.
      IF lv_bpo IS NOT INITIAL.
        ASSIGN COMPONENT lv_bpo OF STRUCTURE es_ext-partner-central_data-common-data-bp_organization TO <lv_nbd>.
        ASSIGN COMPONENT lv_bpo OF STRUCTURE es_ext-partner-central_data-common-datax-bp_organization TO <lv_nbx>.
      ELSE.
        ASSIGN COMPONENT lv_bpc OF STRUCTURE es_ext-partner-central_data-common-data-bp_centraldata TO <lv_nbd>.
        ASSIGN COMPONENT lv_bpc OF STRUCTURE es_ext-partner-central_data-common-datax-bp_centraldata TO <lv_nbx>.
      ENDIF.
      IF <lv_nbd> IS ASSIGNED AND <lv_nbx> IS ASSIGNED.
        <lv_nbd> = <lv_nbv>.
        <lv_nbx> = abap_true.
      ENDIF.
    ENDLOOP.

    " A new partner needs its name and address of its own. On a change the
    " address goes to the partner's standard address as well - see the end
    " of this method.
    IF lv_create = abap_true.
      DATA(lr_pd) = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-POSTAL-DATA` ).
      DATA(lr_pdx) = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-POSTAL-DATAX` ).
      ASSIGN lr_pd->* TO FIELD-SYMBOL(<ls_pd>).
      ASSIGN lr_pdx->* TO FIELD-SYMBOL(<ls_pdx>).
      DATA(lt_nm) = VALUE string_table( ( `NAME` ) ( `NAME1` ) ( `NAME_2` ) ( `NAME2` ) ( `NAME_3` ) ( `NAME3` )
                                        ( `NAME_4` ) ( `NAME4` ) ).
      DATA lv_i TYPE i VALUE 1.
      DATA lv_from TYPE string.
      DATA lv_to   TYPE string.
      WHILE lv_i < lines( lt_nm ).
        lv_from = lt_nm[ lv_i ].
        lv_to   = lt_nm[ lv_i + 1 ].
        ASSIGN COMPONENT lv_from OF STRUCTURE <ls_pd> TO FIELD-SYMBOL(<lv_nm>).
        IF sy-subrc = 0 AND <lv_nm> IS NOT INITIAL.
          ASSIGN COMPONENT lv_to OF STRUCTURE es_ext-partner-central_data-common-data-bp_organization
                 TO FIELD-SYMBOL(<lv_bn>).
          IF sy-subrc = 0.
            <lv_bn> = <lv_nm>.
            ASSIGN COMPONENT lv_to OF STRUCTURE es_ext-partner-central_data-common-datax-bp_organization
                   TO FIELD-SYMBOL(<lv_bx>).
            IF sy-subrc = 0.
              <lv_bx> = abap_true.
            ENDIF.
          ENDIF.
        ENDIF.
        lv_i = lv_i + 2.
      ENDWHILE.
      ASSIGN COMPONENT 'SORT1' OF STRUCTURE <ls_pd> TO FIELD-SYMBOL(<lv_s1>).
      IF sy-subrc = 0 AND <lv_s1> IS NOT INITIAL.
        es_ext-partner-central_data-common-data-bp_centraldata-searchterm1  = <lv_s1>.
        es_ext-partner-central_data-common-datax-bp_centraldata-searchterm1 = abap_true.
      ENDIF.
      DATA ls_adr TYPE bus_ei_bupa_address.
      CLEAR ls_adr.
      ls_adr-task = gc_ins.
      DATA lt_lost TYPE string_table.
      CLEAR lt_lost.
      lcl_util=>copy_like( EXPORTING is_from  = <ls_pd>
                                     is_fromx = <ls_pdx>
                           IMPORTING et_lost  = lt_lost
                           CHANGING  cs_to    = ls_adr-data-postal-data
                                     cs_tox   = ls_adr-data-postal-datax ).
      no_place( is_obj = is_obj it_lost = lt_lost ).
      " Telephone, mobile, fax and e-mail go with the partner's address too:
      " a new customer / supplier takes its address from the business
      " partner, and numbers sent on the customer alone were dropped (Cipla,
      " ZBP_CREATE_CUST, production, 26.11.2026). The first telephone or
      " mobile is the standard number.
      DATA(lv_std) = abap_true.
      LOOP AT lt_com INTO DATA(ls_nc) WHERE val IS NOT INITIAL AND del = abap_false.
        CASE ls_nc-kind.
          WHEN `TEL` OR `MOB`.
            DATA ls_nph TYPE bus_ei_bupa_telephone.
            CLEAR ls_nph.
            ls_nph-contact-task           = gc_ins.
            ls_nph-contact-data-telephone = ls_nc-val.
            ls_nph-contact-data-extension = ls_nc-ext.
            ls_nph-contact-data-std_no    = lv_std.
            IF ls_nc-kind = `MOB`.
              ls_nph-contact-data-r_3_user = gc_mobile.
            ENDIF.
            lv_std = abap_false.
            LOOP AT ls_nc-att INTO DATA(ls_na) WHERE api <> 'STD_NO'.
              IF ls_na-api = 'COMM_NOTES'.
                IF ls_na-val IS NOT INITIAL.
                  APPEND VALUE #( task  = gc_ins
                                  data  = VALUE #( langu = sy-langu comm_notes = ls_na-val )
                                  datax = VALUE #( langu = abap_true comm_notes = abap_true ) )
                         TO ls_nph-remark-remarks.
                ENDIF.
                CONTINUE.
              ENDIF.
              ASSIGN COMPONENT ls_na-api OF STRUCTURE ls_nph-contact-data TO FIELD-SYMBOL(<lv_na>).
              IF sy-subrc = 0.
                <lv_na> = ls_na-val.
              ENDIF.
            ENDLOOP.
            APPEND ls_nph TO ls_adr-data-communication-phone-phone.
          WHEN `FAX`.
            DATA ls_nfx TYPE bus_ei_bupa_fax.
            CLEAR ls_nfx.
            ls_nfx-contact-task        = gc_ins.
            ls_nfx-contact-data-fax    = ls_nc-val.
            ls_nfx-contact-data-std_no = abap_true.
            LOOP AT ls_nc-att INTO ls_na WHERE api <> 'STD_NO'.
              IF ls_na-api = 'COMM_NOTES'.
                IF ls_na-val IS NOT INITIAL.
                  APPEND VALUE #( task  = gc_ins
                                  data  = VALUE #( langu = sy-langu comm_notes = ls_na-val )
                                  datax = VALUE #( langu = abap_true comm_notes = abap_true ) )
                         TO ls_nfx-remark-remarks.
                ENDIF.
                CONTINUE.
              ENDIF.
              ASSIGN COMPONENT ls_na-api OF STRUCTURE ls_nfx-contact-data TO FIELD-SYMBOL(<lv_nf>).
              IF sy-subrc = 0.
                <lv_nf> = ls_na-val.
              ENDIF.
            ENDLOOP.
            APPEND ls_nfx TO ls_adr-data-communication-fax-fax.
          WHEN OTHERS.
            DATA ls_nsm TYPE bus_ei_bupa_smtp.
            CLEAR ls_nsm.
            ls_nsm-contact-task        = gc_ins.
            ls_nsm-contact-data-e_mail = ls_nc-val.
            ls_nsm-contact-data-std_no = abap_true.
            LOOP AT ls_nc-att INTO ls_na WHERE api <> 'STD_NO'.
              IF ls_na-api = 'COMM_NOTES'.
                IF ls_na-val IS NOT INITIAL.
                  APPEND VALUE #( task  = gc_ins
                                  data  = VALUE #( langu = sy-langu comm_notes = ls_na-val )
                                  datax = VALUE #( langu = abap_true comm_notes = abap_true ) )
                         TO ls_nsm-remark-remarks.
                ENDIF.
                CONTINUE.
              ENDIF.
              ASSIGN COMPONENT ls_na-api OF STRUCTURE ls_nsm-contact-data TO FIELD-SYMBOL(<lv_ns>).
              IF sy-subrc = 0.
                <lv_ns> = ls_na-val.
              ENDIF.
            ENDLOOP.
            APPEND ls_nsm TO ls_adr-data-communication-smtp-smtp.
        ENDCASE.
      ENDLOOP.
      IF lv_anote IS NOT INITIAL.
        APPEND VALUE #( task  = gc_ins
                        data  = VALUE #( langu = sy-langu adr_notes = lv_anote )
                        datax = VALUE #( langu = abap_true adr_notes = abap_true ) )
               TO ls_adr-data-remark-remarks.
      ENDIF.
      IF ls_adr-data-postal-datax IS NOT INITIAL
         OR ls_adr-data-communication IS NOT INITIAL.
        APPEND ls_adr TO es_ext-partner-central_data-address-addresses.
      ENDIF.
    ENDIF.

    " ---- a change: address, telephone, fax and e-mail are the partner's ----
    " SAP takes the address of a customer / supplier from its business
    " partner. A creation has always sent it there (above). A change sent it
    " on the customer / supplier alone, in the belief that CVI keeps the two
    " in step - it does so from the partner to the customer / supplier, not
    " back (Cipla: ZFI_VEND_HONC changes the partner's standard address since
    " 11.2026; ZSD_MMS_SF_UPLD, 09.12.2026: "address, phone number and e-mail
    " not updated in BP"). The change now goes to the partner's standard
    " address, keyed by its GUID (BUT020):
    "   - the postal fields are sent there as well (and stay where they were);
    "   - telephone, mobile, fax, e-mail and the notes are MOVED there: sent
    "     twice, a new number could be added twice.
    IF lv_create = abap_false.
      FIELD-SYMBOLS: <ls_ca>  TYPE any,
                     <ls_cpd> TYPE any,
                     <ls_cpx> TYPE any,
                     <ls_cc>  TYPE any,
                     <ls_cr>  TYPE any.
      UNASSIGN: <ls_ca>, <ls_cpd>, <ls_cpx>, <ls_cc>, <ls_cr>.
      DATA(lr_ca)  = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS` ).
      DATA(lr_cpd) = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-POSTAL-DATA` ).
      DATA(lr_cpx) = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-POSTAL-DATAX` ).
      DATA(lr_cc)  = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-COMMUNICATION` ).
      DATA(lr_cr)  = sub( ir = lr_obj iv_path = `CENTRAL_DATA-ADDRESS-REMARK` ).
      IF lr_ca IS BOUND.
        ASSIGN lr_ca->* TO <ls_ca>.
      ENDIF.
      IF lr_cpd IS BOUND.
        ASSIGN lr_cpd->* TO <ls_cpd>.
      ENDIF.
      IF lr_cpx IS BOUND.
        ASSIGN lr_cpx->* TO <ls_cpx>.
      ENDIF.
      IF lr_cc IS BOUND.
        ASSIGN lr_cc->* TO <ls_cc>.
      ENDIF.
      IF lr_cr IS BOUND.
        ASSIGN lr_cr->* TO <ls_cr>.
      ENDIF.
      IF <ls_ca> IS ASSIGNED AND <ls_ca> IS NOT INITIAL.
        DATA lv_aguid TYPE bu_address_guid.
        CLEAR lv_aguid.
        lv_aguid = lcl_cfg=>std_addr_guid( CONV @@NUMTYPE@@( is_obj-num ) ).
        IF lv_aguid IS INITIAL.
          " Nothing to key the change by: it stays on the customer /
          " supplier, and the check after the save says what SAP took.
          DATA(lv_onlyon) = COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` ).
          mo_log->add( iv_row = is_obj-row iv_obj = is_obj-num iv_part = lcl_cat=>grp( 'ADDR' )-text iv_type = 'W'
                       iv_msg = |The business partner has no standard address (BUT020) - address, telephone | &&
                                |and e-mail are sent on the { lv_onlyon } only| ).
        ELSE.
          DATA ls_pa TYPE bus_ei_bupa_address.
          CLEAR ls_pa.
          ls_pa-task               = gc_upd.
          ls_pa-data_key-operation = gc_stdadr.
          ls_pa-data_key-guid      = lv_aguid.
          IF <ls_cpd> IS ASSIGNED AND <ls_cpx> IS ASSIGNED.
            DATA lt_lost2 TYPE string_table.
            CLEAR lt_lost2.
            lcl_util=>copy_like( EXPORTING is_from  = <ls_cpd>
                                           is_fromx = <ls_cpx>
                                 IMPORTING et_lost  = lt_lost2
                                 CHANGING  cs_to    = ls_pa-data-postal-data
                                           cs_tox   = ls_pa-data-postal-datax ).
            no_place( is_obj = is_obj it_lost = lt_lost2 ).
          ENDIF.
          IF <ls_cc> IS ASSIGNED AND <ls_cc> IS NOT INITIAL.
            MOVE-CORRESPONDING <ls_cc> TO ls_pa-data-communication EXPANDING NESTED TABLES.
            CLEAR <ls_cc>.
          ENDIF.
          IF <ls_cr> IS ASSIGNED AND <ls_cr> IS NOT INITIAL.
            MOVE-CORRESPONDING <ls_cr> TO ls_pa-data-remark EXPANDING NESTED TABLES.
            CLEAR <ls_cr>.
          ENDIF.
          IF ls_pa-data-postal-datax IS NOT INITIAL
             OR ls_pa-data-communication IS NOT INITIAL
             OR ls_pa-data-remark IS NOT INITIAL.
            APPEND ls_pa TO es_ext-partner-central_data-address-addresses.
          ENDIF.
          " Nothing postal in this row: the customer / supplier gets no
          " address at all - an address task without fields changes nothing.
          IF <ls_cpx> IS ASSIGNED AND <ls_cpx> IS INITIAL.
            CLEAR <ls_ca>.
          ENDIF.
        ENDIF.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD probe.
    DATA ls_ext  TYPE cvis_ei_extern.
    DATA lv_guid TYPE bu_partner_guid.
    DATA lt_map  TYPE mdg_bs_bp_msgmap_t.
    DATA lv_n    TYPE i.
    CLEAR: ls_ext, lv_guid, lt_map, lv_n.
    " What is new on the record: "Company code 1000, Sales area 0803/Z1/Z0".
    DATA lv_what TYPE string.
    CLEAR lv_what.
    LOOP AT is_obj-ent INTO DATA(ls_ne) WHERE task = gc_ins.
      IF ls_ne-grp <> 'COMP' AND ls_ne-grp <> 'SALE' AND ls_ne-grp <> 'PURC'.
        CONTINUE.
      ENDIF.
      DATA(lv_nk)  = replace( val = ls_ne-key sub = `|` with = `/` occ = 0 ).
      DATA(lv_one) = |{ lcl_cat=>grp( ls_ne-grp )-text } { lv_nk }|.
      lv_what = COND #( WHEN lv_what IS INITIAL THEN lv_one ELSE |{ lv_what }, { lv_one }| ).
    ENDLOOP.
    TRY.
        build( EXPORTING is_obj = is_obj IMPORTING es_ext = ls_ext ev_guid = lv_guid ).
        cl_md_bp_maintain=>validate_single( EXPORTING i_data        = ls_ext
                                            IMPORTING et_return_map = lt_map ).
      CATCH cx_root INTO DATA(lx).
        discard( ).
        mo_log->add( iv_row = is_obj-row iv_obj = iv_obj iv_type = 'W'
                     iv_msg = |SAP could not be asked which fields { lv_what } needs: { lx->get_text( ) }| ).
        RETURN.
    ENDTRY.
    " Nothing of the check stays in SAP's buffers.
    discard( ).
    LOOP AT lt_map INTO DATA(ls_map) WHERE type CA 'EAX'.
      sap_msg( is_obj   = is_obj
               iv_obj   = iv_obj
               is_ret   = VALUE #( type = 'E' id = ls_map-id number = ls_map-number message = ls_map-message )
               iv_field = COND string( WHEN ls_map-bapifldnm IS NOT INITIAL
                                       THEN |{ ls_map-bapistrucname }-{ ls_map-bapifldnm }| ) ).
      lv_n = lv_n + 1.
    ENDLOOP.
    IF lv_n = 0.
      mo_log->add( iv_row = is_obj-row iv_obj = iv_obj iv_type = 'I'
                   iv_msg = |SAP's check names no further required field for { lv_what }| ).
    ENDIF.
  ENDMETHOD.

  METHOD fit_copied.
    DATA(lv_pn) = lcl_cat=>partner_name( ).
    IF NOT line_exists( cs_obj-chg[ grp = 'PART' copied = abap_true ] ).
      RETURN.
    ENDIF.
    DATA(ls_pg) = lcl_cat=>grp( 'PART' ).
    " The keys a partner function has of its own (PARVW PARZA; a
    " supplier's: LTSNR WERKS PARVW PARZA). What stands before them in the
    " key of an entry is its sales area / purchasing organisation.
    DATA lt_pk TYPE string_table.
    CLEAR lt_pk.
    DATA(lv_pkeys) = condense( CONV string( ls_pg-keys ) ).
    SPLIT lv_pkeys AT ` ` INTO TABLE lt_pk.
    DATA(lv_fx) = line_index( lt_pk[ table_line = `PARVW` ] ).
    " The record itself is never taken away as its own partner.
    DATA(lv_own) = condense( cs_obj-num ).
    SHIFT lv_own LEFT DELETING LEADING '0'.

    DATA ls_ext  TYPE cvis_ei_extern.
    DATA lv_guid TYPE bu_partner_guid.
    DATA lt_map  TYPE mdg_bs_bp_msgmap_t.
    DATA lt_data TYPE cvis_ei_extern_t.
    DATA lt_ret  TYPE bapiretm.
    DATA lt_msg  TYPE STANDARD TABLE OF bapiret2 WITH EMPTY KEY.
    DATA lt_drop TYPE string_table.
    DATA lt_seg  TYPE string_table.
    DATA ls_why  TYPE bapiret2.
    DATA ls_r2   TYPE bapiret2.
    DATA lv_num  TYPE string.
    DATA lv_hit  TYPE abap_bool.
    DATA lv_area TYPE string.
    DATA lv_fn   TYPE string.
    DATA lv_na   TYPE i.
    FIELD-SYMBOLS: <lt_sub> TYPE ANY TABLE,
                   <ls_sub> TYPE any.
    " A partner left out can uncover the next refusal: asked again, a few
    " times at most.
    DO 3 TIMES.
      CLEAR: ls_ext, lv_guid, lt_map, lt_data, lt_ret, lt_msg, lt_drop.
      TRY.
          build( EXPORTING is_obj = cs_obj IMPORTING es_ext = ls_ext ev_guid = lv_guid ).
          IF lines( mt_skip ) > 0.
            " A value that has no place in what goes to SAP: RUN builds the
            " record again and says it.
            RETURN.
          ENDIF.
          cl_md_bp_maintain=>validate_single( EXPORTING i_data        = ls_ext
                                              IMPORTING et_return_map = lt_map ).
          LOOP AT lt_map INTO DATA(ls_map) WHERE type CA 'EAX'.
            APPEND VALUE #( id = ls_map-id number = ls_map-number message = ls_map-message ) TO lt_msg.
          ENDLOOP.
          IF lt_msg IS INITIAL.
            " The check found nothing: what the posting itself would say -
            " as a test run, nothing is saved.
            discard( ).
            APPEND ls_ext TO lt_data.
            cl_md_bp_maintain=>maintain( EXPORTING i_data     = lt_data
                                                   i_test_run = abap_true
                                         IMPORTING e_return   = lt_ret ).
            LOOP AT lt_ret ASSIGNING FIELD-SYMBOL(<ls_ret>).
              ASSIGN COMPONENT 'OBJECT_MSG' OF STRUCTURE <ls_ret> TO <lt_sub>.
              IF sy-subrc <> 0.
                CONTINUE.
              ENDIF.
              LOOP AT <lt_sub> ASSIGNING <ls_sub>.
                CLEAR ls_r2.
                MOVE-CORRESPONDING <ls_sub> TO ls_r2.
                IF ls_r2-type CA 'EAX'.
                  APPEND ls_r2 TO lt_msg.
                ENDIF.
              ENDLOOP.
            ENDLOOP.
          ENDIF.
        CATCH cx_root INTO DATA(lx).
          discard( ).
          mo_log->add( iv_row = cs_obj-row iv_obj = iv_obj iv_part = ls_pg-text iv_type = 'W'
                       iv_msg = |SAP could not be asked whether the copied partner functions fit: { lx->get_text( ) }| ).
          RETURN.
      ENDTRY.
      " Nothing of the check stays in SAP's buffers.
      discard( ).
      IF lt_msg IS INITIAL.
        EXIT.
      ENDIF.
      LOOP AT cs_obj-chg INTO DATA(ls_c) WHERE grp = 'PART' AND copied = abap_true.
        " Nothing of the entry before.
        CLEAR: ls_why, lv_num, lv_hit, lv_area, lv_fn, lv_na, lt_seg.
        IF ls_c-fld-name <> lv_pn.
          CONTINUE.
        ENDIF.
        lv_num = condense( ls_c-newx ).
        SHIFT lv_num LEFT DELETING LEADING '0'.
        " A number too short to be told from another number in a message
        " is not judged by it.
        IF strlen( lv_num ) < 4 OR lv_num = lv_own.
          CONTINUE.
        ENDIF.
        LOOP AT lt_msg INTO DATA(ls_m).
          CLEAR lv_hit.
          IF lv_num CO '0123456789'.
            " the number as a whole, with or without its leading zeros
            FIND PCRE |(?<![0-9])0*{ lv_num }(?![0-9])| IN ls_m-message.
            lv_hit = xsdbool( sy-subrc = 0 ).
          ELSE.
            lv_hit = xsdbool( ls_m-message CS lv_num ).
          ENDIF.
          " SAP's own reason rather than the "plausibility check failed"
          " [CVI_API] that follows every one of them.
          IF lv_hit = abap_true AND ( ls_why IS INITIAL OR ls_m-id <> 'CVI_API' ).
            ls_why = ls_m.
          ENDIF.
        ENDLOOP.
        IF ls_why IS INITIAL.
          CONTINUE.
        ENDIF.
        SPLIT ls_c-key AT `|` INTO TABLE lt_seg.
        lv_na = lines( lt_seg ) - lines( lt_pk ).
        LOOP AT lt_seg INTO DATA(lv_seg).
          IF sy-tabix <= lv_na.
            lv_area = COND #( WHEN lv_area IS INITIAL THEN lv_seg ELSE |{ lv_area }/{ lv_seg }| ).
          ELSEIF sy-tabix = lv_na + lv_fx.
            lv_fn = lv_seg.
          ENDIF.
        ENDLOOP.
        mo_log->add( iv_row = ls_c-row iv_obj = iv_obj iv_part = ls_pg-text iv_field = lv_pn
                     iv_new = ls_c-newx iv_type = 'W'
                     iv_msg = |Partner function { lv_fn } with partner { ls_c-newx } is NOT copied to { lv_area }: | &&
                              |SAP does not take the partner there. | &&
                              |SAP: { ls_why-message } [{ ls_why-id } { ls_why-number }]. | &&
                              |The copy goes on without it. | &&
                              |To add this partner function later: make the partner valid for { lv_area }, then upload it in a row of its own| ).
        APPEND ls_c-key TO lt_drop.
      ENDLOOP.
      IF lt_drop IS INITIAL.
        EXIT.
      ENDIF.
      LOOP AT lt_drop INTO DATA(lv_dk).
        DELETE cs_obj-chg WHERE grp = 'PART' AND key = lv_dk.
        DELETE cs_obj-ent WHERE grp = 'PART' AND key = lv_dk.
      ENDLOOP.
    ENDDO.
  ENDMETHOD.

  METHOD reset_bp.
    " The business partner keeps a global memory for the unit of work just
    " closed - the save mode included - and a COMMIT does not clear it.
    " Without this the next record is refused with "Parameter IV_X_SAVE".
    TRY.
        CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
      CATCH cx_sy_dyn_call_illegal_func INTO DATA(lx_r1).
        lcl_note=>add( |The business partner's memory could not be reset between records (BUP_MEMORY_CENTRAL_INIT: | &&
                       |{ lx_r1->get_text( ) }) - a record after the first may be refused for it| ).
    ENDTRY.
    " The customer and the supplier API keep a buffer of their own, which
    " neither BAPI_TRANSACTION_COMMIT nor BAPI_TRANSACTION_ROLLBACK empties.
    " Left there, every new record after the first was checked against the
    " one before - WY 111 "Supplier ##1 does not match interval of number
    " range" and CVI_API 007 "Account group: Plausibility check failed" on
    " rows 3 and 4 of a file, never on row 2 (Cipla, ZMMS_BP_MASS_UPLOAD,
    " productive run 27.11.2026). Called by name: a release without the
    " method skips it.
    TRY.
        CALL METHOD ('CMD_EI_API')=>('INITIALIZE').
      CATCH cx_sy_dyn_call_error INTO DATA(lx_r2).
        lcl_note=>add( |The customer API's buffer could not be reset between records (CMD_EI_API=>INITIALIZE: | &&
                       |{ lx_r2->get_text( ) }) - a new record after the first may be refused for it| ).
    ENDTRY.
    TRY.
        CALL METHOD ('VMD_EI_API')=>('INITIALIZE').
      CATCH cx_sy_dyn_call_error INTO DATA(lx_r3).
        lcl_note=>add( |The supplier API's buffer could not be reset between records (VMD_EI_API=>INITIALIZE: | &&
                       |{ lx_r3->get_text( ) }) - a new record after the first may be refused for it| ).
    ENDTRY.
  ENDMETHOD.

  METHOD hint.
    rv = COND #(
      WHEN is_ret-id = 'CVI_MAPPING' AND is_ret-number = '002'
      THEN ` - the business partner's standard industry has no industry key assigned in CVI ` &&
           `"Assign Industries" (direction business partner to customer / supplier), SAP KBA 3581473`
      WHEN is_ret-id = 'AM' AND is_ret-number = '228'
      THEN ` - a warning only: the street is saved in full, some forms print 35 characters of it`
      " A required indicator: XK01 / BP let a required checkbox stay empty,
      " the business partner interface does not (CCBJI, 10.12.2026: LFM1-WEBRE
      " and LFB1-REPRF, empty on the existing suppliers).
      WHEN is_ret-id = 'CVI_API' AND is_ret-number = '003'
      THEN ` - the field is a required entry in the field status of the account group (or of the company ` &&
           `code / the activity). A required indicator must be X in the file; if it may stay empty, as on ` &&
           `existing records, the field status has to be set to optional`
      " A new sales area sent without its partner functions: the interface
      " does not add the mandatory ones itself, as the BP screen does.
      WHEN is_ret-id = 'CMD_API' AND is_ret-number = '100'
      THEN ` - a new sales area needs its mandatory partner functions: add them to the file ` &&
           `(KNVP-PARVW with KNVP-PARTNER), or copy the sales area with column COPY_FROM` &&
           `. A partner function that could not be copied is named in a line above`
      " A sales office that is not assigned to the sales area, a sales
      " group that is not assigned to the sales office (CCBJI, M4R,
      " 23.12.2026 - a sales area copied to another sales organization).
      WHEN is_ret-id = 'F2' AND is_ret-number = '712'
      THEN ` - give a sales office that is assigned to this sales area in column KNVV-VKBUR`
      " "...: Plausibility check failed" [CVI_API 007] gets no advice: it
      " follows every refusal of a customer's / supplier's field, whatever
      " the field. Until 24.12.2026 it said "the sales group has to belong
      " to the sales office" - below refused partner functions and a
      " personnel number as well (CCBJI, M4R).
      " A personnel number that exists in HR and is refused all the same
      " (CCBJI, M4R, 24.12.2026: 2000001, active in PA20, not in the search
      " help of the partner number; another number of that help was taken).
      WHEN is_ret-id = 'F2' AND is_ret-number = '653'
      THEN ` - SAP does not accept this personnel number as a partner: ` &&
           `give one it accepts (the search help of the partner number in BP lists them)`
      WHEN is_ret-id = 'F2' AND is_ret-number = '672'
      THEN ` - a partner function names this customer, but it is not created in that sales area: ` &&
           `create it there first, or name another partner`
      WHEN is_ret-id = 'V2' AND is_ret-number = '860'
      THEN ` - with Incoterms (INCO1) SAP needs "Incoterms location 1": fill INCO2_L (or INCO2) in the ` &&
           `same row, or leave the Incoterms empty`
      WHEN is_ret-message CS 'EXEMPT'
      THEN ` - a withholding tax line with an exemption reason, number or rate needs its exemption ` &&
           `period (WT_EXDF to WT_EXDT); leave all exemption columns empty where there is none`
      ELSE `` ).
  ENDMETHOD.

  METHOD verify.
    IF iv_num IS INITIAL.
      RETURN.
    ENDIF.
    DATA(lo_db) = NEW lcl_db( it_num = VALUE #( ( iv_num ) ) it_grp = mt_grp ).
    " Not read again is not "not taken over": said as it is.
    DATA(lt_vderr) = lo_db->errors( ).
    IF lt_vderr IS NOT INITIAL.
      LOOP AT lt_vderr INTO DATA(lv_vderr).
        mo_log->add( iv_row = is_obj-row iv_obj = iv_num iv_type = 'W'
                     iv_msg = |The record could not be read again after the save - check it in BP. { lv_vderr }| ).
      ENDLOOP.
      RETURN.
    ENDIF.
    LOOP AT is_obj-chg INTO DATA(ls_c).
      " Long texts come back in lines; the bank details ID may be another
      " than the file asked for (the next free one). Neither is compared.
      IF ls_c-fld-inttype = 'g' OR ls_c-grp = 'TXTC' OR ls_c-grp = 'TXTB' OR ls_c-grp = 'TXTS'
         OR ( ls_c-grp = 'BANK' AND ls_c-fld-api = 'BVTYP' ).
        CONTINUE.
      ENDIF.
      " A value of an entry the file deletes is not looked for.
      IF line_exists( is_obj-ent[ grp = ls_c-grp key = ls_c-key task = gc_del ] ).
        CONTINUE.
      ENDIF.
      ASSIGN ls_c-new->* TO FIELD-SYMBOL(<lv_new>).
      DATA(lr_cur) = lo_db->value( is_f = ls_c-fld iv_num = iv_num iv_key = ls_c-key ).
      DATA(lv_ok)  = abap_false.
      DATA(lv_now) = ``.
      IF lr_cur IS BOUND.
        ASSIGN lr_cur->* TO FIELD-SYMBOL(<lv_cur>).
        lv_ok  = xsdbool( <lv_cur> = <lv_new> OR alike( iv_a = <lv_cur> iv_b = <lv_new> ) = abap_true ).
        " an amount as the file has it, in its currency
        lv_now = lcl_val=>amount_ext( is_f = ls_c-fld iv_val = <lv_cur>
                                      iv_waers = lo_db->currency( is_f = ls_c-fld iv_num = iv_num iv_key = ls_c-key ) ).
      ELSE.
        lv_ok = xsdbool( <lv_new> IS INITIAL ).
      ENDIF.
      IF lv_ok = abap_false.
        APPEND VALUE #( grp = ls_c-grp key = ls_c-key name = ls_c-fld-name now = lv_now ) TO rt.
      ENDIF.
    ENDLOOP.
    " Entries added or deleted: are they there, are they gone.
    LOOP AT is_obj-ent INTO DATA(ls_e) WHERE task = gc_ins OR task = gc_del.
      DATA(lv_there) = xsdbool( lo_db->rec( iv_grp = ls_e-grp iv_num = iv_num iv_key = ls_e-key ) IS BOUND ).
      IF ( ls_e-task = gc_ins AND lv_there = abap_false ) OR ( ls_e-task = gc_del AND lv_there = abap_true ).
        APPEND VALUE #( grp = ls_e-grp key = ls_e-key ) TO rt.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD post.
    rv = abap_true.
    DATA(lv_obj) = COND string( WHEN is_obj-num IS NOT INITIAL THEN is_obj-num ELSE |new (row { is_obj-row })| ).

    DATA lt_map TYPE mdg_bs_bp_msgmap_t.
    TRY.
        cl_md_bp_maintain=>validate_single( EXPORTING i_data        = is_ext
                                            IMPORTING et_return_map = lt_map ).
      CATCH cx_root INTO DATA(lx1).
        discard( ).
        mo_log->add( iv_row = is_obj-row iv_obj = lv_obj iv_type = 'E'
                     iv_msg = |Validation failed: { lx1->get_text( ) }| ).
        rv = abap_false.
        RETURN.
    ENDTRY.
    " What the validation left in the partner's buffers goes before the
    " real posting, and a refused record leaves nothing behind: a failed
    " row's partner otherwise came up at a later row's COMMIT and ended the
    " job in CX_FSBP_PARTNER_INCONSISTENT (Cipla, HONC, 20.11.2026).
    discard( ).
    LOOP AT lt_map INTO DATA(ls_map) WHERE type CA 'EAX'.
      sap_msg( is_obj   = is_obj
               iv_obj   = lv_obj
               is_ret   = VALUE #( type = 'E' id = ls_map-id number = ls_map-number message = ls_map-message )
               iv_field = COND string( WHEN ls_map-bapifldnm IS NOT INITIAL
                                       THEN |{ ls_map-bapistrucname }-{ ls_map-bapifldnm }| ) ).
      rv = abap_false.
    ENDLOOP.
    IF rv = abap_false.
      RETURN.
    ENDIF.

    DATA: lt_data TYPE cvis_ei_extern_t,
          lt_ret  TYPE bapiretm.
    APPEND is_ext TO lt_data.
    TRY.
        cl_md_bp_maintain=>maintain( EXPORTING i_data     = lt_data
                                               i_test_run = p_test
                                     IMPORTING e_return   = lt_ret ).
      CATCH cx_root INTO DATA(lx2).
        discard( ).
        mo_log->add( iv_row = is_obj-row iv_obj = lv_obj iv_type = 'E'
                     iv_msg = |Maintain failed: { lx2->get_text( ) }| ).
        rv = abap_false.
        RETURN.
    ENDTRY.

    FIELD-SYMBOLS: <lt_sub> TYPE ANY TABLE,
                   <ls_sub> TYPE any.
    LOOP AT lt_ret ASSIGNING FIELD-SYMBOL(<ls_ret>).
      ASSIGN COMPONENT 'OBJECT_MSG' OF STRUCTURE <ls_ret> TO <lt_sub>.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      LOOP AT <lt_sub> ASSIGNING <ls_sub>.
        DATA ls_r2 TYPE bapiret2.
        CLEAR ls_r2.
        MOVE-CORRESPONDING <ls_sub> TO ls_r2.
        IF ls_r2-type CA 'EAX'.
          ls_r2-type = 'E'.
          sap_msg( is_obj = is_obj iv_obj = lv_obj is_ret = ls_r2 iv_field = ls_r2-field ).
          rv = abap_false.
        ELSEIF ls_r2-type = 'W'.
          " Warnings do not stop the posting, but they are what explains a
          " record that went half way - they are shown, not swallowed.
          sap_msg( is_obj = is_obj iv_obj = lv_obj is_ret = ls_r2 iv_field = ls_r2-field ).
        ENDIF.
      ENDLOOP.
    ENDLOOP.
    IF rv = abap_false OR p_test = abap_true.
      discard( ).
      RETURN.
    ENDIF.

    " BAPI_TRANSACTION_COMMIT, not a bare COMMIT WORK: the business partner
    " hangs its own end of the unit of work on it, and its RETURN is the only
    " thing that says whether the update actually ran.
    DATA ls_cret TYPE bapiret2.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING wait   = abap_true
      IMPORTING return = ls_cret.
    reset_bp( ).
    IF ls_cret-type CA 'EAX'.
      mo_log->add( iv_row = is_obj-row iv_obj = lv_obj iv_type = 'E'
                   iv_msg = |The update did not go through - nothing was saved: { ls_cret-message } | &&
                            |{ COND string( WHEN ls_cret-id IS NOT INITIAL THEN |[{ ls_cret-id } { ls_cret-number }] | ) }| &&
                            |- see the update requests (SM13)| ).
      rv = abap_false.
      RETURN.
    ENDIF.

    " A new record: did SAP create the customer / supplier as well? With
    " postprocessing active it saves the business partner and parks the
    " customer / supplier error in MDS_PPO2 instead of returning it - 13
    " partners without supplier at Cipla, production, 23.11.2026.
    IF is_obj-exists = abap_false.
      DATA(lv_ng) = CONV bu_partner_guid( is_ext-partner-header-object_instance-bpartnerguid ).
      IF lv_ng IS NOT INITIAL AND lcl_cfg=>num_by_guid( lv_ng ) IS INITIAL.
        DATA(lv_nbp) = lcl_cfg=>bp_by_guid( lv_ng ).
        mo_log->add( iv_row = is_obj-row iv_obj = lv_obj iv_type = 'E'
                     iv_msg = COND string(
                       WHEN lv_nbp IS INITIAL
                       THEN `Nothing was created - no business partner and no ` &&
                            COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` )
                       ELSE |Business partner { lv_nbp ALPHA = OUT } was saved, but no | &&
                            |{ COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` ) } | &&
                            |is linked to it - SAP parked the reason in MDS_PPO2| ) ).
        rv = abap_false.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD discard.
    " BAPI_TRANSACTION_ROLLBACK also refreshes the buffers the business
    " partner functions registered; a bare ROLLBACK WORK does not.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
    reset_bp( ).
  ENDMETHOD.

  METHOD run.
    mo_log = NEW lcl_log( ).
    CLEAR mo_db.

    DATA lt_head TYPE tt_cell.
    DATA lt_rows TYPE tt_row.
    TRY.
        lcl_file=>read( IMPORTING et_head = lt_head et_rows = lt_rows ).
      CATCH lcx_dl INTO DATA(lx).
        DATA(lv_xt) = lx->get_text( ).
        MESSAGE lv_xt TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.
    IF lt_head IS INITIAL OR lt_rows IS INITIAL.
      MESSAGE 'The file has no data rows - row 1 holds the field names, the data starts in row 2'(025)
              TYPE 'S' DISPLAY LIKE 'E'.
      RETURN.
    ENDIF.

    " ---- 0. new contact persons: their columns out of the file
    IF take_contacts( CHANGING ct_head = lt_head ct_rows = lt_rows ) = abap_false.
      mo_log->show( 'The contact person columns of the file cannot be read - nothing was posted'(029) ).
      RETURN.
    ENDIF.

    " ---- 0. records named by business partner (column BP)
    IF bp_column( CHANGING ct_head = lt_head ct_rows = lt_rows ) = abap_false.
      mo_log->show( 'The business partner column (BP) of the file cannot be read - nothing was posted'(034) ).
      RETURN.
    ENDIF.

    " ---- 0. bank of the virtual account (ASG_VIR_ACC: BANKS / BANKL)
    isj_columns( CHANGING ct_head = lt_head ).

    " ---- 0. lines of one text in two columns (TXLINE_01 / TXLINE_02)
    join_lines( CHANGING ct_head = lt_head ct_rows = lt_rows ).

    " ---- 0. several partners in one row, each to a row of its own
    IF split_partners( CHANGING ct_head = lt_head ct_rows = lt_rows ) = abap_false.
      mo_log->show( 'The partner columns of the file cannot be read - nothing was posted'(026) ).
      RETURN.
    ENDIF.

    " ---- 0. the fixed values of the selection screen, as columns
    IF add_const( CHANGING ct_head = lt_head ct_rows = lt_rows ) = abap_false.
      mo_log->show( 'A fixed value of the selection screen cannot be used - nothing was posted'(027) ).
      RETURN.
    ENDIF.

    " ---- 1. headings
    " Both checks, always: a file of the user's own making is told every
    " column the program does not know AND every column it lacks in one go.
    DATA(lv_cols) = map_cols( it_head = lt_head it_rows = lt_rows ).
    IF check_cols( lv_cols ) = abap_false.
      lv_cols = abap_false.
    ENDIF.
    IF lv_cols = abap_false.
      mo_log->show( 'The file cannot be used as it is - nothing was posted. See what is missing or unknown below'(028) ).
      RETURN.
    ENDIF.

    " ---- 2. records
    DATA(lt_obj) = gather( lt_rows ).
    DATA lt_num TYPE string_table.
    LOOP AT lt_obj INTO DATA(ls_o) WHERE num IS NOT INITIAL.
      APPEND ls_o-num TO lt_num.
    ENDLOOP.
    " The parts the file touches - also for a creation, whose result is
    " read back after the save.
    DATA lt_g TYPE string_table.
    LOOP AT mt_col INTO DATA(ls_c).
      IF NOT line_exists( lt_g[ table_line = CONV string( ls_c-fld-grp ) ] ).
        APPEND CONV string( ls_c-fld-grp ) TO lt_g.
      ENDIF.
      DATA(lv_rt) = lcl_cat=>root_of( ls_c-fld-grp ).
      IF NOT line_exists( lt_g[ table_line = CONV string( lv_rt ) ] ).
        APPEND CONV string( lv_rt ) TO lt_g.
      ENDIF.
    ENDLOOP.
    " The general data always, to know whether the record exists.
    IF NOT line_exists( lt_g[ table_line = `CENT` ] ).
      APPEND `CENT` TO lt_g.
    ENDIF.
    " A copy reads the partner functions of the sales area / purchasing
    " organisation it copies from - and, after the save, the new ones.
    IF mv_copy > 0 AND NOT line_exists( lt_g[ table_line = `PART` ] ).
      APPEND `PART` TO lt_g.
    ENDIF.
    mt_grp = lt_g.
    IF lt_num IS NOT INITIAL.
      mo_db = NEW lcl_db( it_num = lt_num it_grp = lt_g ).
      " A table that could not be read is not "the record does not exist":
      " the reason is said and nothing is posted.
      DATA(lt_dberr) = mo_db->errors( ).
      IF lt_dberr IS NOT INITIAL.
        LOOP AT lt_dberr INTO DATA(lv_dberr).
          mo_log->add( iv_type = 'E' iv_msg = lv_dberr ).
        ENDLOOP.
        mo_log->show( 'The master data could not be read - nothing was posted'(030) ).
        RETURN.
      ENDIF.
    ENDIF.

    LOOP AT lt_obj ASSIGNING FIELD-SYMBOL(<ls_o>).
      <ls_o>-exists = xsdbool( <ls_o>-num IS NOT INITIAL AND mo_db IS BOUND
                               AND mo_db->rec( iv_grp = 'CENT' iv_num = <ls_o>-num iv_key = `` ) IS BOUND ).
      IF p_chg = abap_true AND <ls_o>-exists = abap_false.
        " Said with where it was looked for and what was found instead (M4R,
        " 15.12.2026: "507F013001 does not exist - choose Create to create
        " it" - "not sure why it is giving error"): the client and system,
        " the other master record, a business partner of that number.
        mo_log->add( iv_row = <ls_o>-row iv_obj = <ls_o>-tag iv_type = 'E'
                     iv_msg = |{ <ls_o>-num } does not exist as { COND string( WHEN gc_side = 'C' THEN `customer`
                                ELSE `supplier` ) } in client { sy-mandt } of system { sy-sysid } | &&
                              |(table { lcl_cat=>grp( 'CENT' )-tab })| && why_missing( <ls_o>-num ) ).
        <ls_o>-err = abap_true.
        CONTINUE.
      ENDIF.
      IF p_crt = abap_true AND <ls_o>-exists = abap_true.
        mo_log->add( iv_row = <ls_o>-row iv_obj = <ls_o>-tag iv_type = 'E'
                     iv_msg = |{ <ls_o>-num } exists already - choose Change to change it| ).
        <ls_o>-err = abap_true.
        CONTINUE.
      ENDIF.
      compare( CHANGING cs_obj = <ls_o> ).
      copy_area( CHANGING cs_obj = <ls_o> ).
      validate( CHANGING cs_obj = <ls_o> ).
      need_values( CHANGING cs_obj = <ls_o> ).
    ENDLOOP.

    " ---- 3. (no question for cleared fields any more: a field is emptied
    " only by a cell that says #CLEAR, and the list shows it as "Cleared")

    " A check that could not be made is said, once.
    DATA(lv_chknote) = lcl_chk=>note( ).
    IF lv_chknote IS NOT INITIAL.
      mo_log->add( iv_type = 'W' iv_msg = lv_chknote ).
    ENDIF.
    LOOP AT lcl_note=>take( ) INTO DATA(lv_note1).
      mo_log->add( iv_type = 'W' iv_msg = lv_note1 ).
    ENDLOOP.

    " ---- 4. post
    DATA lv_ok TYPE i.
    DATA lv_bad TYPE i.
    DATA lv_none TYPE i.
    DATA lv_part TYPE i.
    LOOP AT lt_obj INTO ls_o.
      DATA(lv_obj) = COND string( WHEN ls_o-num IS NOT INITIAL THEN ls_o-num ELSE |new (row { ls_o-row })| ).
      " A new company code, sales area or purchasing organisation that
      " lacks what it needs: which fields, from SAP's own check. Nothing
      " is posted - the record has its error and is passed over below.
      IF ls_o-err = abap_true AND ls_o-probe = abap_true.
        probe( is_obj = ls_o iv_obj = lv_obj ).
      ENDIF.
      IF ls_o-err = abap_true.
        " One line that says what the errors above mean for the record.
        mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'E'
                     iv_msg = 'NOT POSTED - this record has the errors listed above. Nothing of it was changed; ' &&
                              'correct the cells named and upload the record again' ).
        lv_bad = lv_bad + 1.
        CONTINUE.
      ENDIF.
      IF ls_o-chg IS INITIAL AND NOT line_exists( ls_o-ent[ task = gc_del ] )
         AND NOT line_exists( ls_o-ent[ task = gc_ins ] ) AND ls_o-exists = abap_true.
        " Nothing of the record itself changes - its new contact persons
        " are created all the same.
        IF has_contacts( ls_o ) = abap_true.
          IF add_contacts( is_obj = ls_o iv_num = ls_o-num iv_obj = lv_obj ) = abap_true.
            lv_ok = lv_ok + 1.
          ELSE.
            lv_bad = lv_bad + 1.
          ENDIF.
          CONTINUE.
        ENDIF.
        mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'I' iv_msg = 'No change - the file matches SAP' ).
        lv_none = lv_none + 1.
        CONTINUE.
      ENDIF.

      DATA ls_ext TYPE cvis_ei_extern.
      DATA lv_guid TYPE bu_partner_guid.
      " Nothing of the record before: BUILD clears both as well, but a record
      " must not depend on that.
      CLEAR: ls_ext, lv_guid.
      DATA lt_bad TYPE tt_bad.
      CLEAR lt_bad.
      DATA lv_posted TYPE abap_bool.
      DATA lv_saved  TYPE string.
      CLEAR: lv_posted, lv_saved.
      " A partner function copied with a new sales area that SAP does not
      " take there is left out, so the rest of the copy can be posted.
      fit_copied( EXPORTING iv_obj = lv_obj CHANGING cs_obj = ls_o ).
      " One record that breaks stops nobody else: whatever goes wrong while
      " it is built, posted or read again is caught, said, and discarded.
      TRY.
          build( EXPORTING is_obj = ls_o IMPORTING es_ext = ls_ext ev_guid = lv_guid ).
          " A value that found no place in what goes to SAP: the record is
          " not sent without it.
          IF mt_skip IS NOT INITIAL.
            LOOP AT mt_skip INTO DATA(ls_sk).
              mo_log->add( iv_row = ls_sk-row iv_obj = lv_obj iv_part = ls_sk-part iv_field = ls_sk-field
                           iv_old = ls_sk-old iv_new = ls_sk-new iv_type = 'E' iv_msg = ls_sk-msg ).
            ENDLOOP.
            mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'E'
                         iv_msg = 'NOT POSTED - the value(s) above cannot be sent to SAP. Nothing of this record was changed' ).
            lv_bad = lv_bad + 1.
            CONTINUE.
          ENDIF.
          " A change of nothing but fields the address services write has
          " nothing for the business partner interface.
          IF only_bas( ls_o ) = abap_true.
            lv_posted = abap_true.
          ELSE.
            lv_posted = post( is_ext = ls_ext is_obj = ls_o ).
          ENDIF.

          " ---- what SAP holds now, against what the file sent
          lv_saved = COND string( WHEN ls_o-exists = abap_true THEN ls_o-num
                                  WHEN lv_posted = abap_true AND p_test = abap_false
                                  THEN lcl_cfg=>num_by_guid( lv_guid ) ).
          IF lv_posted = abap_true AND p_test = abap_false.
            " The address fields the interface has no place for, now that
            " the record and its address exist; VERIFY reads them as well.
            addr_direct( is_obj = ls_o iv_num = lv_saved
                         iv_obj = COND string( WHEN lv_saved IS NOT INITIAL THEN lv_saved ELSE lv_obj ) ).
            dsd_direct( is_obj = ls_o iv_num = lv_saved
                        iv_obj = COND string( WHEN lv_saved IS NOT INITIAL THEN lv_saved ELSE lv_obj ) ).
            ukm_direct( is_obj = ls_o iv_num = lv_saved
                        iv_obj = COND string( WHEN lv_saved IS NOT INITIAL THEN lv_saved ELSE lv_obj ) ).
            cpn_direct( is_obj = ls_o iv_num = lv_saved
                        iv_obj = COND string( WHEN lv_saved IS NOT INITIAL THEN lv_saved ELSE lv_obj ) ).
            isj_direct( is_obj = ls_o iv_num = lv_saved
                        iv_obj = COND string( WHEN lv_saved IS NOT INITIAL THEN lv_saved ELSE lv_obj ) ).
            lt_bad = verify( is_obj = ls_o iv_num = lv_saved ).
          ENDIF.
        CATCH cx_root INTO DATA(lx_rec).
          discard( ).
          mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'E'
                       iv_msg = |Unexpected error in this record: { lx_rec->get_text( ) }. | &&
                                COND string( WHEN lv_posted = abap_true AND p_test = abap_false
                                             THEN `The record WAS saved - check it in BP`
                                             ELSE `It was not posted; the other records are not affected` ) ).
          IF lv_posted = abap_false OR p_test = abap_true.
            lv_bad = lv_bad + 1.
            CONTINUE.
          ENDIF.
      ENDTRY.

      " The fields, with what they were and what they become.
      LOOP AT ls_o-chg INTO DATA(ls_ch).
        READ TABLE lt_bad INTO DATA(ls_bad) WITH KEY grp = ls_ch-grp key = ls_ch-key name = ls_ch-fld-name.
        DATA(lv_nottaken) = xsdbool( sy-subrc = 0 ).
        mo_log->add( iv_row = ls_ch-row iv_obj = lv_obj iv_part = lcl_cat=>grp( ls_ch-grp )-text
                     iv_field = ls_ch-fld-name iv_old = ls_ch-oldx iv_new = ls_ch-newx
                     iv_type = COND #( WHEN lv_posted = abap_false OR lv_nottaken = abap_true THEN 'W'
                                       WHEN p_test = abap_true    THEN 'I'
                                       ELSE 'S' )
                     iv_msg = COND string(
                       WHEN lv_posted = abap_false THEN `Not saved - see the error above`
                       WHEN lv_nottaken = abap_true
                       THEN |NOT taken over - SAP shows "{ ls_bad-now }" after the save. | &&
                            COND string( WHEN ls_ch-fld-api = 'BRSCH'
                                         THEN `SAP derives the industry key from the business partner's ` &&
                                              `standard industry (CVI "Assign Industries")`
                                         ELSE `Check the record in BP and the postprocessing desk (MDS_PPO2)` )
                       WHEN p_test = abap_true    THEN `Would change (test run)`
                       WHEN ls_ch-clear = abap_true THEN `Cleared`
                       ELSE `Changed` ) ).
      ENDLOOP.
      LOOP AT ls_o-ent INTO DATA(ls_en) WHERE task = gc_del OR ( task = gc_ins AND grp <> 'COMP' AND grp <> 'SALE' AND grp <> 'PURC' ).
        DATA(lv_entbad) = xsdbool( line_exists( lt_bad[ grp = ls_en-grp key = ls_en-key name = `` ] ) ).
        mo_log->add( iv_row = ls_en-row iv_obj = lv_obj iv_part = lcl_cat=>grp( ls_en-grp )-text
                     iv_field = ls_en-key
                     iv_type = COND #( WHEN lv_posted = abap_true AND lv_entbad = abap_false THEN 'I' ELSE 'W' )
                     iv_msg = COND string(
                       WHEN lv_entbad = abap_true AND ls_en-task = gc_del
                       THEN `Entry NOT deleted - SAP still shows it after the save`
                       WHEN lv_entbad = abap_true
                       THEN |Entry NOT added - it is not on the { COND string( WHEN gc_side = 'C' THEN `customer`
                             ELSE `supplier` ) } after the save. Check the record in BP and MDS_PPO2|
                       WHEN ls_en-task = gc_del THEN `Entry deleted` ELSE `Entry added` ) ).
      ENDLOOP.
      " A company code, sales area or purchasing organisation that did not arrive.
      LOOP AT ls_o-ent INTO ls_en WHERE task = gc_ins AND ( grp = 'COMP' OR grp = 'SALE' OR grp = 'PURC' ).
        IF line_exists( lt_bad[ grp = ls_en-grp key = ls_en-key name = `` ] ).
          mo_log->add( iv_row = ls_en-row iv_obj = lv_obj iv_part = lcl_cat=>grp( ls_en-grp )-text
                       iv_field = ls_en-key iv_type = 'W'
                       iv_msg = `NOT created - SAP does not show it after the save. Check the record in BP and MDS_PPO2` ).
        ENDIF.
      ENDLOOP.

      IF lv_posted = abap_false.
        mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'E'
                     iv_msg = 'NOT POSTED - SAP refused the record for the reason(s) above (lines starting ' &&
                              '"SAP:"). Nothing of it was changed' ).
        lv_bad = lv_bad + 1.
        CONTINUE.
      ENDIF.
      lv_ok = lv_ok + 1.
      IF p_test = abap_true.
        mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'S'
                     iv_msg = 'Test run OK - nothing was posted' ).
      ELSE.
        " "Saved" only for what SAP shows; the rest is said, with its count.
        DATA(lv_nb) = lines( lt_bad ).
        IF lv_nb > 0.
          lv_part = lv_part + 1.
        ENDIF.
        DATA(lv_rest) = COND string( WHEN lv_nb > 0
                                     THEN | - but { lv_nb } value(s) or entr(ies) were NOT taken over, see the | &&
                                          |yellow lines above| ).
        IF ls_o-exists = abap_false.
          mo_log->add( iv_row = ls_o-row iv_obj = lv_saved iv_type = COND #( WHEN lv_nb > 0 THEN 'W' ELSE 'S' )
                       iv_msg = |Created { lv_saved } - business partner { lcl_cfg=>bp_by_guid( lv_guid ) }{ lv_rest }| ).
        ELSE.
          mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = COND #( WHEN lv_nb > 0 THEN 'W' ELSE 'S' )
                       iv_msg = |Saved{ lv_rest }| ).
        ENDIF.
      ENDIF.
      " ---- the record's new contact persons, now that it is saved
      IF has_contacts( ls_o ) = abap_true.
        IF add_contacts( is_obj = ls_o iv_num = lv_saved iv_obj = COND string( WHEN lv_saved IS NOT INITIAL
                                                                                THEN lv_saved ELSE lv_obj ) ) = abap_false
           AND lt_bad IS INITIAL.
          " (a record with values not taken over is counted already)
          lv_part = lv_part + 1.
        ENDIF.
      ENDIF.
    ENDLOOP.
    " A contact person whose record was not posted: said, not dropped.
    LOOP AT mt_cp INTO DATA(ls_left) WHERE done = abap_false.
      mo_log->add( iv_row = ls_left-row iv_part = lcl_cat=>grp( 'CONT' )-text iv_new = ls_left-last iv_type = 'W'
                   iv_msg = |Contact person { ls_left-last } was not created - its record was not posted (see the | &&
                            |lines of row { ls_left-row } above)| ).
    ENDLOOP.

    " Values that were SAP's but for their leading zeros: read as SAP's.
    LOOP AT mt_zsame INTO DATA(ls_zs).
      mo_log->add( iv_row = ls_zs-row iv_field = ls_zs-name iv_old = ls_zs-sap iv_new = ls_zs-file iv_type = 'I'
                   iv_msg = |{ ls_zs-name }: { ls_zs-cnt } value(s) of the file are SAP's value without its leading | &&
                            |zeros (row { ls_zs-row }: "{ ls_zs-file }" for "{ ls_zs-sap }") - read as SAP's value, | &&
                            |nothing changed. Format the column as text in Excel to keep the zeros; to really | &&
                            |remove them, change the value in BP| ).
      CLEAR ls_zs.
    ENDLOOP.

    " What could not be read, checked or reset while the records were posted.
    LOOP AT lcl_note=>take( ) INTO DATA(lv_note2).
      mo_log->add( iv_type = 'W' iv_msg = lv_note2 ).
    ENDLOOP.

    mo_log->show( |{ COND string( WHEN p_test = abap_true THEN `TEST RUN - ` ) }| &&
                  |{ lv_ok } record(s) { COND string( WHEN p_test = abap_true THEN `would be posted` ELSE `posted` ) }| &&
                  |{ COND string( WHEN lv_part > 0 THEN | ({ lv_part } of them not completely - see the yellow lines)| ) }, | &&
                  |{ lv_bad } with errors, { lv_none } unchanged| ).
  ENDMETHOD.

ENDCLASS.

