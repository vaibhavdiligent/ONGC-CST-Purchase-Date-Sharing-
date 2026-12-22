*&---------------------------------------------------------------------*
*& Include ZFI_CIMMRA_BP
*&---------------------------------------------------------------------*
* Title       : CIMMRA vendor interface - post the vendor as a business
*               partner (S/4HANA)
* Used by     : ZFI_CIMMRA_VENDOR_CREATE, ZFI_CIMMRA_EMPVEND,
*               ZFI_CIMMRA_EMPVEND_UPD, ZFI_CIMMRA_VENDOR_EXT,
*               ZFI_CIMMRA_VENDOR_BLK
* Description : In ECC the three reports called the RFCs
*               ZMM_RFC_VENDOR_CREATE and ZMM_RFC_VENDOR_CHANGE, which
*               maintained the vendor (LFA1/LFB1/LFM1) on its own. In
*               S/4HANA a supplier is a business partner: it is created
*               through CL_MD_BP_MAINTAIN with a BP grouping, the supplier
*               roles and the partner's own address and tax numbers, and
*               CVI writes the supplier from it. LCL_CIMMRA_BP=>CREATE and
*               =>CHANGE take exactly what the reports passed to the RFCs and
*               hand back LT_ERROR / LT_SUCCESS in the RFC's format - the
*               success message is "<vendor>;<address number> <text>" - so
*               the rest of each report, the response file included, is
*               unchanged.
*
*               What moves where in S/4HANA:
*               - name, title, search term, address, telephone, fax, e-mail
*                 -> the business partner (BUT000 / ADRC)
*               - GSTIN (STCD3) and STCD5 -> the partner's tax numbers,
*                 category <country>3 / <country>5 (DFKKBPTAXNUM); CVI
*                 copies them to LFA1. Written into LFA1 directly they are
*                 not shown in BP and the next save in BP can lose them.
*               - account group -> BP grouping (CVIC_VEND_TO_BP1) and the
*                 supplier roles (CVIC_VEND_TO_BP2)
*               - bank details -> the business partner (BUT0BK); CVI
*                 writes LFBK from them (28.11.2026 - sent on the supplier
*                 they were dropped, CVI_EI 004)
*               - PAN, GST classification, MSME (J_1IPANNO, VEN_CLASS,
*                 J_1ISSIST), company code, purchasing org and
*                 withholding tax -> the supplier part, as before
*               - TAN exemptions -> J_1ITAN_EXEM_SAVE, as before
* Change      : S/4HANA conversion, November 2026
*               28.11.2026: bank details on the partner; validation and
*               failed rows discarded with BAPI_TRANSACTION_ROLLBACK, not a
*               bare ROLLBACK WORK; supplier API buffer emptied after each
*               vendor; exemption placeholder and TO_DATE (CIMMRA QA, 1199)
*               11.12.2026: duplicate vendor check in CREATE and CHANGE -
*               a PAN or a bank account another vendor already has is
*               refused, the message names that vendor (LCL_CIMMRA_BP=>
*               DUPLICATE). PAN from LFA1-J_1IPANNO (the India vendor
*               table of ECC is not read), bank account from LFBK. Flagged
*               vendors are not counted. On a change only a PAN or an
*               account that is new for the vendor is checked.
*
* ABAP Cloud  : CL_MD_BP_MAINTAIN, CVI_VEND_LINK and the CVIC_* mapping
*               tables are not released for ABAP Cloud - this is classic
*               ABAP (tier 2). Run ATC with variant ABAP_CLOUD_READINESS
*               and record these as known exemptions.
*----------------------------------------------------------------------*
CLASS lcl_cimmra_bp DEFINITION FINAL.
  PUBLIC SECTION.
    "! A new vendor. IV_LIFNR only for an account group with external
    "! numbering; the business partner then gets the same number.
    CLASS-METHODS create
      IMPORTING iv_lifnr   TYPE lifnr OPTIONAL
                is_central TYPE vmds_ei_vmd_central
                is_postal  TYPE cvis_ei_1vl
                is_company TYPE any
                is_cin     TYPE any
                is_purch   TYPE any
                it_mobile  TYPE ANY TABLE OPTIONAL
                it_fax     TYPE ANY TABLE OPTIONAL
                it_smtp    TYPE ANY TABLE OPTIONAL
                it_bank    TYPE ANY TABLE OPTIONAL
                it_wtax    TYPE ANY TABLE OPTIONAL
                it_tan     TYPE ANY TABLE OPTIONAL
      EXPORTING et_error   TYPE bapiret2_t
                et_success TYPE bapiret2_t.

    "! An existing vendor. Only filled fields are changed; telephone, fax
    "! and e-mail entries the partner does not have yet are added.
    CLASS-METHODS change
      IMPORTING iv_lifnr   TYPE lifnr
                is_central TYPE vmds_ei_vmd_central
                is_postal  TYPE cvis_ei_1vl
                is_company TYPE any
                is_cin     TYPE any
                is_purch   TYPE any
                it_mobile  TYPE ANY TABLE OPTIONAL
                it_fax     TYPE ANY TABLE OPTIONAL
                it_smtp    TYPE ANY TABLE OPTIONAL
                it_bank    TYPE ANY TABLE OPTIONAL
                it_wtax    TYPE ANY TABLE OPTIONAL
                it_tan     TYPE ANY TABLE OPTIONAL
      EXPORTING et_error   TYPE bapiret2_t
                et_success TYPE bapiret2_t.

    "! Blocks of an existing vendor (was XK05 by batch input, and the payment
    "! block through VMD_EI_API). As in XK05 the row is the block state: a
    "! blank cell removes that block. The purchasing blocks are set only with a
    "! purchasing organisation, the company code blocks only with a company
    "! code - as the XK05 screen offered them.
    CLASS-METHODS block
      IMPORTING iv_lifnr    TYPE lifnr
                iv_bukrs    TYPE bukrs OPTIONAL
                iv_ekorg    TYPE ekorg OPTIONAL
                iv_sperr    TYPE clike OPTIONAL   " posting block, all company codes
                iv_sperr_cc TYPE clike OPTIONAL   " posting block, the company code
                iv_sperm    TYPE clike OPTIONAL   " purchasing block, all purch. orgs
                iv_sperm_po TYPE clike OPTIONAL   " purchasing block, the purch. org
                iv_sperq    TYPE clike OPTIONAL   " block function
                iv_zahls    TYPE clike OPTIONAL   " payment block, the company code
      EXPORTING et_error    TYPE bapiret2_t
                et_success  TYPE bapiret2_t.

    "! An existing vendor extended to a company code and a purchasing
    "! organisation, copied from a reference company code and purchasing
    "! organisation of the same vendor (was XK01 with reference, then
    "! VMD_EI_API). Blocks and deletion flags are not copied. Supplier roles
    "! the partner lacks for its account group are added.
    CLASS-METHODS extend
      IMPORTING iv_lifnr     TYPE lifnr
                iv_bukrs     TYPE bukrs OPTIONAL
                iv_ekorg     TYPE ekorg OPTIONAL
                iv_ref_bukrs TYPE bukrs OPTIONAL
                iv_ref_ekorg TYPE ekorg OPTIONAL
                iv_akont     TYPE clike OPTIONAL
                iv_zterm     TYPE clike OPTIONAL
                iv_zwels     TYPE clike OPTIONAL
                iv_waers     TYPE clike OPTIONAL
                iv_telf1     TYPE clike OPTIONAL
      EXPORTING et_error     TYPE bapiret2_t
                et_success   TYPE bapiret2_t.

    "! A date from the file - DD.MM.YYYY, DD-MM-YYYY, DD/MM/YYYY, DDMMYYYY
    "! or YYYYMMDD - as a date; initial when it is none of these.
    CLASS-METHODS to_date
      IMPORTING iv_in     TYPE clike
      RETURNING VALUE(rv) TYPE d.
    "! YYYYMMDD that is a calendar date.
    CLASS-METHODS plausible
      IMPORTING iv        TYPE clike
      RETURNING VALUE(rv) TYPE abap_bool.

  PRIVATE SECTION.
    CONSTANTS: c_insert TYPE c LENGTH 1 VALUE 'I',
               c_update TYPE c LENGTH 1 VALUE 'U'.

    "! Duplicate vendor check (Cipla, 11.12.2026): another vendor, not
    "! flagged for deletion, has the PAN of IS_CIN or a bank account of
    "! IT_BANK. Returned is the message for the response file; empty when
    "! there is none. On a change a PAN the vendor has already and a bank
    "! account its partner has already are not checked - a vendor that
    "! shares one with another since before is still changed.
    CLASS-METHODS duplicate
      IMPORTING iv_change TYPE abap_bool
                iv_lifnr  TYPE lifnr
                iv_bp     TYPE bu_partner
                iv_land   TYPE land1
                is_cin    TYPE any
                it_bank   TYPE ANY TABLE OPTIONAL
      RETURNING VALUE(rv) TYPE string.

    CLASS-METHODS post
      IMPORTING iv_change  TYPE abap_bool
                iv_lifnr   TYPE lifnr
                is_central TYPE vmds_ei_vmd_central
                is_postal  TYPE cvis_ei_1vl
                is_company TYPE any
                is_cin     TYPE any
                is_purch   TYPE any
                it_mobile  TYPE ANY TABLE OPTIONAL
                it_fax     TYPE ANY TABLE OPTIONAL
                it_smtp    TYPE ANY TABLE OPTIONAL
                it_bank    TYPE ANY TABLE OPTIONAL
                it_wtax    TYPE ANY TABLE OPTIONAL
                it_tan     TYPE ANY TABLE OPTIONAL
      EXPORTING et_error   TYPE bapiret2_t
                et_success TYPE bapiret2_t.

    "! Moves the filled elementary components of IS_SRC into the
    "! same-named components of CS_DATA and flags them in CS_DATAX. IV_ONLY
    "! and IV_SKIP are comma-separated component names.
    CLASS-METHODS copy
      IMPORTING is_src   TYPE any
                iv_only  TYPE string OPTIONAL
                iv_skip  TYPE string OPTIONAL
      CHANGING  cs_data  TYPE any
                cs_datax TYPE any.

    CLASS-METHODS set
      IMPORTING iv_comp  TYPE clike
                iv_value TYPE any
      CHANGING  cs_data  TYPE any
                cs_datax TYPE any.

    "! One elementary component of a structure as text; empty when the
    "! structure has no such component.
    CLASS-METHODS comp
      IMPORTING is_any    TYPE any
                iv_comp   TYPE clike
      RETURNING VALUE(rv) TYPE string.

    "! The title key (0001, 0003 ...) for a key or a title text.
    CLASS-METHODS title_key
      IMPORTING iv_in     TYPE clike
      RETURNING VALUE(rv) TYPE ad_title.

    CLASS-METHODS add
      IMPORTING iv_type TYPE bapi_mtype DEFAULT 'E'
                iv_text TYPE clike
      CHANGING  ct      TYPE bapiret2_t.

    "! BUP_MEMORY_CENTRAL_INIT: the partner keeps its memory of the LUW
    "! just closed, and the next vendor is refused without a fresh start.
    CLASS-METHODS reset_bp.

    "! Throws away what is open: BAPI_TRANSACTION_ROLLBACK and a fresh
    "! partner memory.
    CLASS-METHODS discard.

    "! Validate, maintain, commit. False when anything stopped it; the
    "! reasons are in CT_ERROR.
    CLASS-METHODS save
      IMPORTING is_data   TYPE cvis_ei_extern
      CHANGING  ct_error  TYPE bapiret2_t
      RETURNING VALUE(rv) TYPE abap_bool.

    "! The headers of a change of an existing vendor: the partner by its
    "! GUID (CVI_VEND_LINK), the supplier by its number.
    "! The fields of IS_SRC that hold a value and differ from the same-named
    "! fields of IS_SAP (a record read after the save), as "TAB-FIELD file /
    "! SAP" texts. IV_ONLY / IV_SKIP as for COPY. Leading zeros, case and
    "! the notation of a number do not count as a difference.
    CLASS-METHODS differ
      IMPORTING is_src  TYPE any
                is_sap  TYPE any
                iv_tab  TYPE clike
                iv_only TYPE string OPTIONAL
                iv_skip TYPE string OPTIONAL
      CHANGING  ct_diff TYPE string_table.

    "! The standard industry system (TB038, the one flagged), initial when
    "! it cannot be told. As in ZFI_VEND_HONC.
    CLASS-METHODS std_system
      RETURNING VALUE(rv) TYPE bu_istype.

    "! Whether a customizing table has a row that holds both values.
    CLASS-METHODS row_has
      IMPORTING iv_tab    TYPE tabname
                iv_a      TYPE clike
                iv_b      TYPE clike
      RETURNING VALUE(rv) TYPE abap_bool.

    CLASS-METHODS change_head
      IMPORTING iv_lifnr  TYPE lifnr
      EXPORTING ev_bp     TYPE bu_partner
      CHANGING  cs_data   TYPE cvis_ei_extern
                ct_error  TYPE bapiret2_t
      RETURNING VALUE(rv) TYPE abap_bool.
ENDCLASS.


CLASS lcl_cimmra_bp IMPLEMENTATION.

  METHOD create.
    post( EXPORTING iv_change  = abap_false
                    iv_lifnr   = iv_lifnr
                    is_central = is_central
                    is_postal  = is_postal
                    is_company = is_company
                    is_cin     = is_cin
                    is_purch   = is_purch
                    it_mobile  = it_mobile
                    it_fax     = it_fax
                    it_smtp    = it_smtp
                    it_bank    = it_bank
                    it_wtax    = it_wtax
                    it_tan     = it_tan
          IMPORTING et_error   = et_error
                    et_success = et_success ).
  ENDMETHOD.

  METHOD change.
    post( EXPORTING iv_change  = abap_true
                    iv_lifnr   = iv_lifnr
                    is_central = is_central
                    is_postal  = is_postal
                    is_company = is_company
                    is_cin     = is_cin
                    is_purch   = is_purch
                    it_mobile  = it_mobile
                    it_fax     = it_fax
                    it_smtp    = it_smtp
                    it_bank    = it_bank
                    it_wtax    = it_wtax
                    it_tan     = it_tan
          IMPORTING et_error   = et_error
                    et_success = et_success ).
  ENDMETHOD.

  METHOD to_date.
    CLEAR rv.
    DATA(lv) = CONV string( iv_in ).
    " Only digits and separators: a CR of a Windows line end, a tab or a
    " blank around the date made it unreadable (CIMMRA QA, 28.11.2026).
    REPLACE ALL OCCURRENCES OF PCRE '[^0-9./\-]' IN lv WITH ``.
    IF lv IS INITIAL.
      RETURN.
    ENDIF.
    " The year leads when the text starts with four digits and a separator
    " (2026-11-28); with a separator after two digits the day leads
    " (28-11-2026). Without separators DDMMYYYY is taken when it gives a
    " date: "20112026" looks like a year 2011 but is 20.11.2026 - every
    " day from the 19th to the 29th was read as a year before (28.11.2026).
    DATA(lv_ymd) = xsdbool( matches( val = lv pcre = `^\d{4}[./\-]\d{1,2}[./\-]\d{1,2}$` ) ).
    DATA(lv_dmy) = xsdbool( matches( val = lv pcre = `^\d{1,2}[./\-]\d{1,2}[./\-]\d{4}$` ) ).
    IF lv_ymd = abap_true OR lv_dmy = abap_true.
      DATA(lv_norm) = lv.
      REPLACE ALL OCCURRENCES OF PCRE '[./\-]' IN lv_norm WITH `|`.
      SPLIT lv_norm AT '|' INTO DATA(lv_p1) DATA(lv_p2) DATA(lv_p3).
      IF lv_ymd = abap_true.
        lv = |{ lv_p1 }{ lv_p2 WIDTH = 2 ALIGN = RIGHT PAD = '0' }{ lv_p3 WIDTH = 2 ALIGN = RIGHT PAD = '0' }|.
      ELSE.
        lv = |{ lv_p3 }{ lv_p2 WIDTH = 2 ALIGN = RIGHT PAD = '0' }{ lv_p1 WIDTH = 2 ALIGN = RIGHT PAD = '0' }|.
      ENDIF.
    ELSE.
      IF strlen( lv ) <> 8 OR lv CN '0123456789'.
        RETURN.
      ENDIF.
      DATA(lv_from_dmy) = |{ lv+4(4) }{ lv+2(2) }{ lv(2) }|.
      lv = COND #( WHEN plausible( lv_from_dmy ) = abap_true THEN lv_from_dmy ELSE lv ).
    ENDIF.
    IF strlen( lv ) = 8 AND lv CO '0123456789' AND plausible( lv ) = abap_true.
      rv = lv.
    ENDIF.
  ENDMETHOD.

  METHOD duplicate.
    CLEAR rv.

    " ---- 1. PAN (LFA1-J_1IPANNO - in S/4HANA the PAN is a field of the
    " supplier's general data; the India vendor table of ECC is not read)
    DATA lv_pan TYPE lfa1-j_1ipanno.
    CLEAR lv_pan.
    lv_pan = to_upper( comp( is_any = is_cin iv_comp = 'J_1IPANNO' ) ).
    IF lv_pan IS NOT INITIAL.
      DATA lv_pan_own TYPE lfa1-j_1ipanno.
      CLEAR lv_pan_own.
      IF iv_change = abap_true.
        SELECT SINGLE j_1ipanno FROM lfa1
          WHERE lifnr = @iv_lifnr INTO @lv_pan_own.
        IF sy-subrc <> 0.
          CLEAR lv_pan_own.
        ENDIF.
      ENDIF.
      " A change that leaves the vendor's PAN as it is has nothing new to check.
      IF iv_change = abap_false OR lv_pan_own <> lv_pan.
        DATA lv_pan_of TYPE lifnr.
        CLEAR lv_pan_of.
        SELECT lifnr FROM lfa1
          WHERE j_1ipanno = @lv_pan
            AND lifnr    <> @iv_lifnr
            AND loevm     = @space
          ORDER BY lifnr
          INTO @lv_pan_of
          UP TO 1 ROWS.
        ENDSELECT.
        IF sy-subrc = 0.
          rv = |Vendor { lv_pan_of ALPHA = OUT } already exists with PAN number { lv_pan }|.
          RETURN.
        ENDIF.
      ENDIF.
    ENDIF.

    " ---- 2. bank account: bank country, bank key and account number, read
    " as POST sends them. LFBK holds the accounts of every supplier (CVI
    " writes it from the partner's bank details).
    IF it_bank IS NOT SUPPLIED.
      RETURN.
    ENDIF.
    LOOP AT it_bank ASSIGNING FIELD-SYMBOL(<ls_dbank>).
      DATA: lv_dbanks TYPE banks,
            lv_dbankl TYPE bankk,
            lv_dbankn TYPE bankn,
            lv_bk_of  TYPE lifnr.
      CLEAR: lv_dbanks, lv_dbankl, lv_dbankn, lv_bk_of.
      lv_dbankn = condense( comp( is_any = <ls_dbank> iv_comp = 'BANKN' ) ).
      lv_dbankl = to_upper( condense( comp( is_any = <ls_dbank> iv_comp = 'BANKL' ) ) ).
      lv_dbanks = to_upper( comp( is_any = <ls_dbank> iv_comp = 'BANKS' ) ).
      IF lv_dbanks IS INITIAL.
        lv_dbanks = iv_land.
      ENDIF.
      IF lv_dbankn IS INITIAL OR lv_dbankl IS INITIAL.
        CONTINUE.                                  " POST does not send it either
      ENDIF.
      " An account the vendor's own partner has already: nothing new.
      IF iv_change = abap_true AND iv_bp IS NOT INITIAL.
        SELECT SINGLE @abap_true FROM but0bk
          WHERE partner = @iv_bp
            AND banks   = @lv_dbanks
            AND bankl   = @lv_dbankl
            AND bankn   = @lv_dbankn
          INTO @DATA(lv_has).
        IF sy-subrc = 0 AND lv_has = abap_true.
          CLEAR lv_has.
          CONTINUE.
        ENDIF.
        CLEAR lv_has.
      ENDIF.
      SELECT b~lifnr FROM lfbk AS b
        INNER JOIN lfa1 AS a ON a~lifnr = b~lifnr
        WHERE b~banks  = @lv_dbanks
          AND b~bankl  = @lv_dbankl
          AND b~bankn  = @lv_dbankn
          AND b~lifnr <> @iv_lifnr
          AND a~loevm  = @space
        ORDER BY b~lifnr
        INTO @lv_bk_of
        UP TO 1 ROWS.
      ENDSELECT.
      IF sy-subrc = 0.
        rv = |Vendor { lv_bk_of ALPHA = OUT } already exists with bank account number { lv_dbankn } | &&
             |(bank key { lv_dbankl })|.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD plausible.
    rv = abap_false.
    IF strlen( iv ) <> 8 OR iv CN '0123456789'.
      RETURN.
    ENDIF.
    DATA(lv_y) = CONV i( iv(4) ).
    DATA(lv_m) = CONV i( iv+4(2) ).
    DATA(lv_d) = CONV i( iv+6(2) ).
    IF lv_y < 1900 OR lv_m < 1 OR lv_m > 12 OR lv_d < 1.
      RETURN.
    ENDIF.
    " The last day of the month: the first of the next one, less a day.
    DATA lv_next TYPE d.
    lv_next = COND #( WHEN lv_m = 12 THEN |{ lv_y + 1 WIDTH = 4 ALIGN = RIGHT PAD = '0' }0101|
                      ELSE |{ lv_y WIDTH = 4 ALIGN = RIGHT PAD = '0' }{ lv_m + 1 WIDTH = 2 ALIGN = RIGHT PAD = '0' }01| ).
    DATA lv_last TYPE d.
    lv_last = lv_next - 1.
    rv = xsdbool( lv_d <= CONV i( lv_last+6(2) ) ).
  ENDMETHOD.

  METHOD add.
    APPEND VALUE bapiret2( type = iv_type message = iv_text ) TO ct.
  ENDMETHOD.

  METHOD reset_bp.
    TRY.
        CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
      CATCH cx_sy_dyn_call_illegal_func ##NO_HANDLER.
    ENDTRY.
    " The supplier and customer APIs keep a buffer of their own, which
    " neither BAPI_TRANSACTION_COMMIT nor _ROLLBACK empties: the next new
    " vendor was checked against the last one - WY 111 "Supplier ##1 does not
    " match interval of number range" and CVI_API 007 (ZMMS_BP_MASS_UPLOAD,
    " productive run 27.11.2026). Called by name: skipped where absent.
    TRY.
        CALL METHOD ('VMD_EI_API')=>('INITIALIZE').
      CATCH cx_sy_dyn_call_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        CALL METHOD ('CMD_EI_API')=>('INITIALIZE').
      CATCH cx_sy_dyn_call_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD discard.
    " BAPI_TRANSACTION_ROLLBACK refreshes the buffers the business partner
    " functions registered; a bare ROLLBACK WORK does not.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
    reset_bp( ).
  ENDMETHOD.

  METHOD comp.
    CLEAR rv.
    ASSIGN COMPONENT iv_comp OF STRUCTURE is_any TO FIELD-SYMBOL(<lv_v>).
    IF sy-subrc = 0.
      rv = <lv_v>.
      CONDENSE rv.
    ENDIF.
  ENDMETHOD.

  METHOD set.
    ASSIGN COMPONENT iv_comp OF STRUCTURE cs_data TO FIELD-SYMBOL(<lv_t>).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    TRY.
        <lv_t> = iv_value.
      CATCH cx_sy_conversion_error.
        RETURN.
    ENDTRY.
    ASSIGN COMPONENT iv_comp OF STRUCTURE cs_datax TO FIELD-SYMBOL(<lv_x>).
    IF sy-subrc = 0.
      <lv_x> = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD copy.
    DATA lo_sd TYPE REF TO cl_abap_structdescr.
    TRY.
        lo_sd ?= cl_abap_typedescr=>describe_by_data( is_src ).
      CATCH cx_sy_move_cast_error.
        RETURN.
    ENDTRY.
    DATA(lv_only) = |,{ to_upper( iv_only ) },|.
    DATA(lv_skip) = |,{ to_upper( iv_skip ) },|.
    LOOP AT lo_sd->components INTO DATA(ls_c).
      IF ls_c-type_kind = cl_abap_typedescr=>typekind_struct1
      OR ls_c-type_kind = cl_abap_typedescr=>typekind_struct2
      OR ls_c-type_kind = cl_abap_typedescr=>typekind_table.
        CONTINUE.
      ENDIF.
      DATA(lv_key) = |,{ ls_c-name },|.
      IF iv_only IS NOT INITIAL AND lv_only NS lv_key.
        CONTINUE.
      ENDIF.
      IF iv_skip IS NOT INITIAL AND lv_skip CS lv_key.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_c-name OF STRUCTURE is_src TO FIELD-SYMBOL(<lv_v>).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      IF <lv_v> IS INITIAL.
        CONTINUE.
      ENDIF.
      set( EXPORTING iv_comp = ls_c-name iv_value = <lv_v>
           CHANGING  cs_data = cs_data cs_datax = cs_datax ).
    ENDLOOP.
  ENDMETHOD.

  METHOD differ.
    DATA lo_sd TYPE REF TO cl_abap_structdescr.
    TRY.
        lo_sd ?= cl_abap_typedescr=>describe_by_data( is_src ).
      CATCH cx_sy_move_cast_error.
        RETURN.
    ENDTRY.
    DATA(lv_only) = |,{ to_upper( iv_only ) },|.
    DATA(lv_skip) = |,{ to_upper( iv_skip ) },|.
    LOOP AT lo_sd->components INTO DATA(ls_c).
      IF ls_c-type_kind = cl_abap_typedescr=>typekind_struct1
      OR ls_c-type_kind = cl_abap_typedescr=>typekind_struct2
      OR ls_c-type_kind = cl_abap_typedescr=>typekind_table.
        CONTINUE.
      ENDIF.
      DATA(lv_key) = |,{ ls_c-name },|.
      IF ( iv_only IS NOT INITIAL AND lv_only NS lv_key )
      OR ( iv_skip IS NOT INITIAL AND lv_skip CS lv_key ).
        CONTINUE.
      ENDIF.
      DATA(lv_f) = to_upper( condense( comp( is_any = is_src iv_comp = ls_c-name ) ) ).
      IF lv_f IS INITIAL OR lv_f CO '0., '.
        CONTINUE.                               " nothing sent
      ENDIF.
      ASSIGN COMPONENT ls_c-name OF STRUCTURE is_sap TO FIELD-SYMBOL(<lv_sap>).
      IF sy-subrc <> 0.
        CONTINUE.                               " not a field of that table
      ENDIF.
      DATA(lv_s) = to_upper( condense( CONV string( <lv_sap> ) ) ).
      IF lv_s = lv_f.
        CONTINUE.
      ENDIF.
      " 0050 = 50, 1.00 = 1
      DATA(lv_f0) = lv_f.
      DATA(lv_s0) = lv_s.
      SHIFT lv_f0 LEFT DELETING LEADING '0'.
      SHIFT lv_s0 LEFT DELETING LEADING '0'.
      IF lv_f0 = lv_s0.
        CONTINUE.
      ENDIF.
      TRY.
          IF CONV decfloat34( lv_f ) = CONV decfloat34( lv_s ).
            CONTINUE.
          ENDIF.
        CATCH cx_sy_conversion_error ##NO_HANDLER.
      ENDTRY.
      APPEND |{ iv_tab }-{ ls_c-name } file "{ lv_f }" / SAP "{ lv_s }"| TO ct_diff.
    ENDLOOP.
  ENDMETHOD.

  METHOD title_key.
    CLEAR rv.
    DATA(lv_in) = condense( CONV string( iv_in ) ).
    IF lv_in IS INITIAL.
      RETURN.
    ENDIF.
    IF lv_in CO '0123456789'.
      rv = |{ lv_in ALPHA = IN WIDTH = 4 }|.
      RETURN.
    ENDIF.
    DATA(lv_up) = to_upper( lv_in ).
    SELECT title, title_medi FROM tsad3t
      WHERE langu = @sy-langu INTO TABLE @DATA(lt_t).
    LOOP AT lt_t INTO DATA(ls_t).
      IF to_upper( CONV string( ls_t-title_medi ) ) = lv_up.
        rv = ls_t-title.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD save.
    rv = abap_false.
    DATA lt_map TYPE mdg_bs_bp_msgmap_t.
    TRY.
        cl_md_bp_maintain=>validate_single(
          EXPORTING i_data        = is_data
          IMPORTING et_return_map = lt_map ).
      CATCH cx_root INTO DATA(lx_val).
        discard( ).
        add( EXPORTING iv_text = |Validation failed: { lx_val->get_text( ) }|
             CHANGING  ct      = ct_error ).
        RETURN.
    ENDTRY.
    " What the validation left in the partner's buffers goes before the real
    " posting - left there, a new bank account or number met itself and a
    " failed vendor ended the run at COMMIT WORK with the short dump
    " CX_FSBP_PARTNER_INCONSISTENT (HONC, CRS 20.11.2026).
    discard( ).
    DATA(lv_bad) = abap_false.
    LOOP AT lt_map INTO DATA(ls_map) WHERE type CA 'EAX'.
      APPEND VALUE bapiret2( type = ls_map-type id = ls_map-id number = ls_map-number
                             message = ls_map-message ) TO ct_error.
      lv_bad = abap_true.
    ENDLOOP.
    IF lv_bad = abap_true.
      RETURN.
    ENDIF.

    DATA: lt_in  TYPE cvis_ei_extern_t,
          lt_ret TYPE bapiretm.
    APPEND is_data TO lt_in.
    TRY.
        cl_md_bp_maintain=>maintain(
          EXPORTING i_data   = lt_in
          IMPORTING e_return = lt_ret ).
      CATCH cx_root INTO DATA(lx_mnt).
        discard( ).
        add( EXPORTING iv_text = |Maintain failed: { lx_mnt->get_text( ) }|
             CHANGING  ct      = ct_error ).
        RETURN.
    ENDTRY.

    " BAPIRETM lines carry a nested message table; read it generically so a
    " release-dependent component name cannot break the program.
    FIELD-SYMBOLS: <lt_sub> TYPE ANY TABLE.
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
          APPEND ls_r2 TO ct_error.
          lv_bad = abap_true.
        ENDIF.
      ENDLOOP.
    ENDLOOP.
    IF lv_bad = abap_true.
      discard( ).
      RETURN.
    ENDIF.

    " BAPI_TRANSACTION_COMMIT, not a bare COMMIT WORK: the business partner
    " hangs its end-of-LUW processing off it, and WAIT makes RETURN say
    " whether the update actually ran.
    DATA ls_cret TYPE bapiret2.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING wait   = abap_true
      IMPORTING return = ls_cret.
    reset_bp( ).
    IF ls_cret-type CA 'EAX'.
      add( EXPORTING iv_text = |The update did not go through - nothing was saved: { ls_cret-message } | &&
                               |(SM13)|
           CHANGING  ct      = ct_error ).
      RETURN.
    ENDIF.
    rv = abap_true.
  ENDMETHOD.

  METHOD std_system.
    " TB038 is read without relying on the name of its flag: the standard
    " industry system is the one row with a one-character field set to X.
    DATA lr_tab TYPE REF TO data.
    FIELD-SYMBOLS: <lt_any> TYPE STANDARD TABLE,
                   <ls_any> TYPE any,
                   <lv_any> TYPE any,
                   <lv_sys> TYPE any.
    CLEAR rv.
    DATA(lv_n) = 0.
    TRY.
        CREATE DATA lr_tab TYPE STANDARD TABLE OF ('TB038').
        ASSIGN lr_tab->* TO <lt_any>.
        SELECT * FROM ('TB038') INTO TABLE @<lt_any>.
        LOOP AT <lt_any> ASSIGNING <ls_any>.
          ASSIGN COMPONENT 'ISTYPE' OF STRUCTURE <ls_any> TO <lv_sys>.
          IF sy-subrc <> 0.
            RETURN.
          ENDIF.
          DATA(lv_flag) = abap_false.
          DO.
            ASSIGN COMPONENT sy-index OF STRUCTURE <ls_any> TO <lv_any>.
            IF sy-subrc <> 0.
              EXIT.
            ENDIF.
            DATA(lo_td) = cl_abap_typedescr=>describe_by_data( <lv_any> ).
            IF lo_td->type_kind = cl_abap_typedescr=>typekind_char
            AND lo_td->length = cl_abap_char_utilities=>charsize.
              IF <lv_any> = 'X'.
                lv_flag = abap_true.
              ENDIF.
            ENDIF.
          ENDDO.
          IF lv_flag = abap_true.
            lv_n = lv_n + 1.
            rv = <lv_sys>.
          ENDIF.
        ENDLOOP.
      CATCH cx_root.
        CLEAR rv.
        RETURN.
    ENDTRY.
    IF lv_n <> 1.
      CLEAR rv.
    ENDIF.
  ENDMETHOD.

  METHOD row_has.
    DATA lr_tab TYPE REF TO data.
    FIELD-SYMBOLS: <lt_any> TYPE STANDARD TABLE,
                   <ls_any> TYPE any,
                   <lv_any> TYPE any.
    rv = abap_false.
    TRY.
        CREATE DATA lr_tab TYPE STANDARD TABLE OF (iv_tab).
        ASSIGN lr_tab->* TO <lt_any>.
        SELECT * FROM (iv_tab) INTO TABLE @<lt_any> UP TO 20000 ROWS.
        LOOP AT <lt_any> ASSIGNING <ls_any>.
          DATA(lv_ha) = abap_false.
          DATA(lv_hb) = abap_false.
          DO.
            ASSIGN COMPONENT sy-index OF STRUCTURE <ls_any> TO <lv_any>.
            IF sy-subrc <> 0.
              EXIT.
            ENDIF.
            IF sy-index = 1.
              CONTINUE.
            ENDIF.
            DATA(lv_val) = condense( CONV string( <lv_any> ) ).
            IF lv_val = iv_a AND lv_ha = abap_false.
              lv_ha = abap_true.
            ELSEIF lv_val = iv_b.
              lv_hb = abap_true.
            ENDIF.
          ENDDO.
          IF lv_ha = abap_true AND lv_hb = abap_true.
            rv = abap_true.
            RETURN.
          ENDIF.
        ENDLOOP.
      CATCH cx_root.
        rv = abap_false.
    ENDTRY.
  ENDMETHOD.

  METHOD change_head.
    rv = abap_false.
    CLEAR ev_bp.
    DATA lv_guid TYPE bu_partner_guid.
    SELECT SINGLE partner_guid FROM cvi_vend_link
      WHERE vendor = @iv_lifnr INTO @lv_guid.
    IF lv_guid IS INITIAL.
      add( EXPORTING iv_text = |Vendor { iv_lifnr ALPHA = OUT } has no business partner (CVI_VEND_LINK)|
           CHANGING  ct      = ct_error ).
      RETURN.
    ENDIF.
    SELECT SINGLE partner FROM but000
      WHERE partner_guid = @lv_guid INTO @ev_bp.
    cs_data-partner-header-object_task                  = c_update.
    cs_data-partner-header-object_instance-bpartnerguid = lv_guid.
    cs_data-vendor-header-object_task                   = c_update.
    cs_data-vendor-header-object_instance-lifnr         = iv_lifnr.
    rv = abap_true.
  ENDMETHOD.

  METHOD block.
    CLEAR: et_error, et_success.
    DATA: ls_data TYPE cvis_ei_extern,
          lv_bp   TYPE bu_partner.
    IF change_head( EXPORTING iv_lifnr = iv_lifnr
                    IMPORTING ev_bp    = lv_bp
                    CHANGING  cs_data  = ls_data
                              ct_error = et_error ) = abap_false.
      RETURN.
    ENDIF.

    " The block function is a two digit code; the file may carry 1 for 01.
    DATA(lv_sperq) = condense( CONV string( iv_sperq ) ).
    IF lv_sperq IS NOT INITIAL AND lv_sperq CO '0123456789'.
      lv_sperq = |{ lv_sperq WIDTH = 2 ALIGN = RIGHT PAD = '0' }|.
    ENDIF.

    " Central blocks - a blank value is sent too: it removes the block.
    set( EXPORTING iv_comp = 'SPERR' iv_value = to_upper( condense( CONV string( iv_sperr ) ) )
         CHANGING  cs_data  = ls_data-vendor-central_data-central-data
                   cs_datax = ls_data-vendor-central_data-central-datax ).
    set( EXPORTING iv_comp = 'SPERQ' iv_value = lv_sperq
         CHANGING  cs_data  = ls_data-vendor-central_data-central-data
                   cs_datax = ls_data-vendor-central_data-central-datax ).
    IF iv_ekorg IS NOT INITIAL.
      set( EXPORTING iv_comp = 'SPERM' iv_value = to_upper( condense( CONV string( iv_sperm ) ) )
           CHANGING  cs_data  = ls_data-vendor-central_data-central-data
                     cs_datax = ls_data-vendor-central_data-central-datax ).
    ENDIF.

    IF iv_bukrs IS NOT INITIAL.
      DATA lv_chave TYPE abap_bool.
      SELECT SINGLE @abap_true FROM lfb1
        WHERE lifnr = @iv_lifnr AND bukrs = @iv_bukrs INTO @lv_chave.
      IF lv_chave = abap_false.
        add( EXPORTING iv_text = |Vendor { iv_lifnr ALPHA = OUT } is not created in company code { iv_bukrs }|
             CHANGING  ct      = et_error ).
        RETURN.
      ENDIF.
      DATA ls_cc TYPE vmds_ei_company.
      ls_cc-task           = c_update.
      ls_cc-data_key-bukrs = iv_bukrs.
      set( EXPORTING iv_comp = 'SPERR' iv_value = to_upper( condense( CONV string( iv_sperr_cc ) ) )
           CHANGING  cs_data = ls_cc-data cs_datax = ls_cc-datax ).
      set( EXPORTING iv_comp = 'ZAHLS' iv_value = to_upper( condense( CONV string( iv_zahls ) ) )
           CHANGING  cs_data = ls_cc-data cs_datax = ls_cc-datax ).
      APPEND ls_cc TO ls_data-vendor-company_data-company.
    ENDIF.

    IF iv_ekorg IS NOT INITIAL.
      DATA lv_phave TYPE abap_bool.
      SELECT SINGLE @abap_true FROM lfm1
        WHERE lifnr = @iv_lifnr AND ekorg = @iv_ekorg INTO @lv_phave.
      IF lv_phave = abap_false.
        add( EXPORTING iv_text = |Vendor { iv_lifnr ALPHA = OUT } is not created in purchasing | &&
                                 |organisation { iv_ekorg }|
             CHANGING  ct      = et_error ).
        RETURN.
      ENDIF.
      DATA ls_po TYPE vmds_ei_purchasing.
      ls_po-task           = c_update.
      ls_po-data_key-ekorg = iv_ekorg.
      set( EXPORTING iv_comp = 'SPERM' iv_value = to_upper( condense( CONV string( iv_sperm_po ) ) )
           CHANGING  cs_data = ls_po-data cs_datax = ls_po-datax ).
      APPEND ls_po TO ls_data-vendor-purchasing_data-purchasing.
    ENDIF.

    IF save( EXPORTING is_data = ls_data CHANGING ct_error = et_error ) = abap_false.
      RETURN.
    ENDIF.
    APPEND VALUE bapiret2( type = 'S'
                           message = |Blocks of vendor { iv_lifnr ALPHA = OUT } updated| &&
                                     |{ COND string( WHEN iv_bukrs IS NOT INITIAL
                                                     THEN | - company code { iv_bukrs }| ) }| &&
                                     |{ COND string( WHEN iv_ekorg IS NOT INITIAL
                                                     THEN | - purchasing org { iv_ekorg }| ) }| )
           TO et_success.
  ENDMETHOD.

  METHOD extend.
    CLEAR: et_error, et_success.
    DATA: ls_data TYPE cvis_ei_extern,
          lv_bp   TYPE bu_partner.
    IF change_head( EXPORTING iv_lifnr = iv_lifnr
                    IMPORTING ev_bp    = lv_bp
                    CHANGING  cs_data  = ls_data
                              ct_error = et_error ) = abap_false.
      RETURN.
    ENDIF.

    " ---- the supplier roles of the account group the partner lacks ------
    " A vendor that never had a purchasing organisation may lack the
    " purchasing role, and the purchasing data is refused without it.
    DATA lv_ktokk TYPE ktokk.
    SELECT SINGLE ktokk FROM lfa1 WHERE lifnr = @iv_lifnr INTO @lv_ktokk.
    SELECT account_group, role FROM cvic_vend_to_bp2
      WHERE account_group = @lv_ktokk INTO TABLE @DATA(lt_role).
    LOOP AT lt_role INTO DATA(ls_role_db).
      DATA lv_rhave TYPE abap_bool.
      CLEAR lv_rhave.
      SELECT SINGLE @abap_true FROM but100
        WHERE partner = @lv_bp AND rltyp = @ls_role_db-role INTO @lv_rhave.
      IF lv_rhave = abap_false.
        DATA ls_role TYPE bus_ei_bupa_roles.
        CLEAR ls_role.
        ls_role-task     = c_insert.
        ls_role-data_key = ls_role_db-role.
        APPEND ls_role TO ls_data-partner-central_data-role-roles.
      ENDIF.
    ENDLOOP.

    DATA lv_done TYPE string.

    " ---- company code ----------------------------------------------------
    IF iv_bukrs IS NOT INITIAL.
      DATA lv_chave TYPE abap_bool.
      SELECT SINGLE @abap_true FROM lfb1
        WHERE lifnr = @iv_lifnr AND bukrs = @iv_bukrs INTO @lv_chave.
      IF lv_chave = abap_false.
        DATA ls_cc TYPE vmds_ei_company.
        ls_cc-task           = c_insert.
        ls_cc-data_key-bukrs = iv_bukrs.
        IF iv_ref_bukrs IS NOT INITIAL.
          SELECT SINGLE * FROM lfb1
            WHERE lifnr = @iv_lifnr AND bukrs = @iv_ref_bukrs INTO @DATA(ls_rlfb1).
          IF sy-subrc <> 0.
            add( EXPORTING iv_text = |Vendor { iv_lifnr ALPHA = OUT } is not created in reference | &&
                                     |company code { iv_ref_bukrs }|
                 CHANGING  ct      = et_error ).
            RETURN.
          ENDIF.
          " What XK01 with reference copied - but not the blocks, the deletion
          " flags or who created the record.
          copy( EXPORTING is_src  = ls_rlfb1
                          iv_skip = `MANDT,LIFNR,BUKRS,ERDAT,ERNAM,LOEVM,SPERR,NODEL,ZAHLS,` &&
                                    `CONFS,UPDAT,UPTIM,CVP_XBLCK_B`
                CHANGING  cs_data  = ls_cc-data
                          cs_datax = ls_cc-datax ).
          " Withholding tax types and codes of the reference company code.
          SELECT witht, wt_withcd, wt_subjct, qsrec FROM lfbw
            WHERE lifnr = @iv_lifnr AND bukrs = @iv_ref_bukrs INTO TABLE @DATA(lt_rw).
          LOOP AT lt_rw INTO DATA(ls_rw).
            DATA ls_wtx TYPE vmds_ei_wtax_type.
            CLEAR ls_wtx.
            ls_wtx-task           = c_insert.
            ls_wtx-data_key-witht = ls_rw-witht.
            copy( EXPORTING is_src  = ls_rw
                            iv_skip = `WITHT`
                  CHANGING  cs_data  = ls_wtx-data
                            cs_datax = ls_wtx-datax ).
            APPEND ls_wtx TO ls_cc-wtax_type-wtax_type.
          ENDLOOP.
        ENDIF.
        " The file's values over the reference's.
        DATA(lv_akont) = condense( CONV string( iv_akont ) ).
        IF lv_akont IS NOT INITIAL.
          IF lv_akont CO '0123456789'.
            lv_akont = |{ lv_akont ALPHA = IN WIDTH = 10 }|.
          ENDIF.
          set( EXPORTING iv_comp = 'AKONT' iv_value = lv_akont
               CHANGING  cs_data = ls_cc-data cs_datax = ls_cc-datax ).
        ENDIF.
        IF iv_zterm IS NOT INITIAL.
          set( EXPORTING iv_comp = 'ZTERM' iv_value = iv_zterm
               CHANGING  cs_data = ls_cc-data cs_datax = ls_cc-datax ).
        ENDIF.
        IF iv_zwels IS NOT INITIAL.
          set( EXPORTING iv_comp = 'ZWELS' iv_value = iv_zwels
               CHANGING  cs_data = ls_cc-data cs_datax = ls_cc-datax ).
        ENDIF.
        set( EXPORTING iv_comp = 'ALTKN' iv_value = iv_lifnr
             CHANGING  cs_data = ls_cc-data cs_datax = ls_cc-datax ).
        set( EXPORTING iv_comp = 'REPRF' iv_value = abap_true
             CHANGING  cs_data = ls_cc-data cs_datax = ls_cc-datax ).
        APPEND ls_cc TO ls_data-vendor-company_data-company.
        lv_done = |company code { iv_bukrs }|.
      ENDIF.
    ENDIF.

    " ---- purchasing organisation ----------------------------------------
    IF iv_ekorg IS NOT INITIAL.
      DATA lv_phave TYPE abap_bool.
      SELECT SINGLE @abap_true FROM lfm1
        WHERE lifnr = @iv_lifnr AND ekorg = @iv_ekorg INTO @lv_phave.
      IF lv_phave = abap_false.
        DATA ls_po TYPE vmds_ei_purchasing.
        ls_po-task           = c_insert.
        ls_po-data_key-ekorg = iv_ekorg.
        IF iv_ref_ekorg IS NOT INITIAL.
          SELECT SINGLE * FROM lfm1
            WHERE lifnr = @iv_lifnr AND ekorg = @iv_ref_ekorg INTO @DATA(ls_rlfm1).
          IF sy-subrc <> 0.
            add( EXPORTING iv_text = |Vendor { iv_lifnr ALPHA = OUT } is not created in reference | &&
                                     |purchasing organisation { iv_ref_ekorg }|
                 CHANGING  ct      = et_error ).
            RETURN.
          ENDIF.
          copy( EXPORTING is_src  = ls_rlfm1
                          iv_skip = `MANDT,LIFNR,EKORG,ERDAT,ERNAM,LOEVM,SPERM`
                CHANGING  cs_data  = ls_po-data
                          cs_datax = ls_po-datax ).
        ENDIF.
        IF iv_waers IS NOT INITIAL.
          set( EXPORTING iv_comp = 'WAERS' iv_value = iv_waers
               CHANGING  cs_data = ls_po-data cs_datax = ls_po-datax ).
        ENDIF.
        IF iv_telf1 IS NOT INITIAL.
          set( EXPORTING iv_comp = 'TELF1' iv_value = iv_telf1
               CHANGING  cs_data = ls_po-data cs_datax = ls_po-datax ).
        ENDIF.
        APPEND ls_po TO ls_data-vendor-purchasing_data-purchasing.
        lv_done = COND #( WHEN lv_done IS INITIAL THEN |purchasing organisation { iv_ekorg }|
                          ELSE |{ lv_done } and purchasing organisation { iv_ekorg }| ).
      ENDIF.
    ENDIF.

    IF lv_done IS INITIAL.
      APPEND VALUE bapiret2( type = 'I' message = 'Vendor already extended' ) TO et_success.
      RETURN.
    ENDIF.

    IF save( EXPORTING is_data = ls_data CHANGING ct_error = et_error ) = abap_false.
      RETURN.
    ENDIF.
    APPEND VALUE bapiret2( type = 'S'
                           message = |Vendor { iv_lifnr ALPHA = OUT } extended to { lv_done }| )
           TO et_success.
  ENDMETHOD.

  METHOD post.
    CLEAR: et_error, et_success.

    DATA: ls_data  TYPE cvis_ei_extern,
          lv_guid  TYPE bu_partner_guid,
          lv_lifnr TYPE lifnr,
          lv_land  TYPE land1,
          lv_adrnr TYPE adrnr,
          lv_bp    TYPE bu_partner.

    lv_lifnr = iv_lifnr.
    DATA(lv_task) = COND char1( WHEN iv_change = abap_true THEN c_update ELSE c_insert ).

    " ---- the partner behind the vendor ----------------------------------
    IF iv_change = abap_true.
      SELECT SINGLE partner_guid FROM cvi_vend_link
        WHERE vendor = @lv_lifnr INTO @lv_guid.
      IF lv_guid IS INITIAL.
        add( EXPORTING iv_text = |Vendor { lv_lifnr ALPHA = OUT } has no business partner (CVI_VEND_LINK)|
             CHANGING  ct      = et_error ).
        RETURN.
      ENDIF.
      SELECT SINGLE land1, adrnr FROM lfa1
        WHERE lifnr = @lv_lifnr INTO (@lv_land, @lv_adrnr).
      SELECT SINGLE partner FROM but000
        WHERE partner_guid = @lv_guid INTO @lv_bp.
    ELSE.
      " A new partner has no number until it is saved; the message names it
      " by a GUID generated here, which becomes its PARTNER_GUID.
      TRY.
          lv_guid = cl_system_uuid=>if_system_uuid_static~create_uuid_x16( ).
        CATCH cx_uuid_error.
          add( EXPORTING iv_text = 'No GUID could be generated for the new business partner'
               CHANGING  ct      = et_error ).
          RETURN.
      ENDTRY.
    ENDIF.
    IF is_postal-data-country IS NOT INITIAL.
      lv_land = is_postal-data-country.
    ENDIF.

    " ---- duplicate vendor: the same PAN, the same bank account ----------
    " Before anything is built or posted. The message goes to the response
    " file like every other refusal.
    DATA(lv_dup) = duplicate( iv_change = iv_change
                              iv_lifnr  = lv_lifnr
                              iv_bp     = lv_bp
                              iv_land   = lv_land
                              is_cin    = is_cin
                              it_bank   = it_bank ).
    IF lv_dup IS NOT INITIAL.
      add( EXPORTING iv_text = lv_dup
           CHANGING  ct      = et_error ).
      RETURN.
    ENDIF.

    ls_data-partner-header-object_task                  = lv_task.
    ls_data-partner-header-object_instance-bpartnerguid = lv_guid.
    ls_data-vendor-header-object_task                   = lv_task.
    ls_data-vendor-header-object_instance-lifnr         = lv_lifnr.
    IF iv_change = abap_false AND lv_lifnr IS NOT INITIAL.
      " External numbering: the partner takes the vendor's number.
      ls_data-partner-header-object_instance-bpartner = lv_lifnr.
    ENDIF.

    " ---- business partner: grouping, roles, name -----------------------
    DATA(lv_ktokk) = is_central-data-ktokk.
    IF iv_change = abap_false.
      ls_data-partner-central_data-common-data-bp_control-category = '2'.  " organisation
      DATA lv_grp TYPE bu_group.
      SELECT SINGLE grouping FROM cvic_vend_to_bp1
        WHERE account_group = @lv_ktokk INTO @lv_grp.
      IF lv_grp IS INITIAL.
        add( EXPORTING iv_text = |Account group { lv_ktokk } has no BP grouping (CVIC_VEND_TO_BP1)|
             CHANGING  ct      = et_error ).
        RETURN.
      ENDIF.
      ls_data-partner-central_data-common-data-bp_control-grouping = lv_grp.

      SELECT account_group, role FROM cvic_vend_to_bp2
        WHERE account_group = @lv_ktokk INTO TABLE @DATA(lt_role).
      IF lt_role IS INITIAL.
        add( EXPORTING iv_text = |Account group { lv_ktokk } has no supplier roles (CVIC_VEND_TO_BP2)|
             CHANGING  ct      = et_error ).
        RETURN.
      ENDIF.
      LOOP AT lt_role INTO DATA(ls_role_db).
        DATA ls_role TYPE bus_ei_bupa_roles.
        CLEAR ls_role.
        ls_role-task     = c_insert.
        ls_role-data_key = ls_role_db-role.
        APPEND ls_role TO ls_data-partner-central_data-role-roles.
      ENDLOOP.
    ENDIF.

    DATA(lv_title) = title_key( is_postal-data-title ).
    IF lv_title IS NOT INITIAL.
      set( EXPORTING iv_comp = 'TITLE_KEY' iv_value = lv_title
           CHANGING  cs_data  = ls_data-partner-central_data-common-data-bp_centraldata
                     cs_datax = ls_data-partner-central_data-common-datax-bp_centraldata ).
    ENDIF.
    IF is_postal-data-sort1 IS NOT INITIAL.
      set( EXPORTING iv_comp = 'SEARCHTERM1' iv_value = is_postal-data-sort1
           CHANGING  cs_data  = ls_data-partner-central_data-common-data-bp_centraldata
                     cs_datax = ls_data-partner-central_data-common-datax-bp_centraldata ).
    ENDIF.
    IF is_postal-data-sort2 IS NOT INITIAL.
      set( EXPORTING iv_comp = 'SEARCHTERM2' iv_value = is_postal-data-sort2
           CHANGING  cs_data  = ls_data-partner-central_data-common-data-bp_centraldata
                     cs_datax = ls_data-partner-central_data-common-datax-bp_centraldata ).
    ENDIF.
    DATA(lt_name) = VALUE string_table( ( |NAME1;NAME| ) ( |NAME2;NAME_2| )
                                        ( |NAME3;NAME_3| ) ( |NAME4;NAME_4| ) ).
    LOOP AT lt_name INTO DATA(lv_np).
      SPLIT lv_np AT ';' INTO DATA(lv_to) DATA(lv_from).
      DATA(lv_nm) = comp( is_any = is_postal-data iv_comp = lv_from ).
      IF lv_nm IS NOT INITIAL.
        set( EXPORTING iv_comp = lv_to iv_value = lv_nm
             CHANGING  cs_data  = ls_data-partner-central_data-common-data-bp_organization
                       cs_datax = ls_data-partner-central_data-common-datax-bp_organization ).
      ENDIF.
    ENDLOOP.

    " ---- business partner: address and communication -------------------
    DATA ls_adr TYPE bus_ei_bupa_address.
    CLEAR ls_adr.
    ls_adr-task = lv_task.
    IF iv_change = abap_true.
      ls_adr-data_key-operation = 'XXDFLT'.      " the standard address
    ENDIF.
    copy( EXPORTING is_src  = is_postal-data
                    iv_only = `CITY,DISTRICT,POSTL_COD1,STREET,HOUSE_NO,STR_SUPPL1,` &&
                              `STR_SUPPL2,STR_SUPPL3,LOCATION,COUNTRY,REGION,LANGU`
          CHANGING  cs_data  = ls_adr-data-postal-data
                    cs_datax = ls_adr-data-postal-datax ).

    " What the partner already has - a change adds only what is new.
    DATA: lt_have_tel  TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line,
          lt_have_fax  TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line,
          lt_have_mail TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    IF iv_change = abap_true AND lv_adrnr IS NOT INITIAL.
      SELECT addrnumber, tel_number FROM adr2
        WHERE addrnumber = @lv_adrnr INTO TABLE @DATA(lt_a2).
      DATA lv_have TYPE string.
      LOOP AT lt_a2 INTO DATA(ls_a2).
        lv_have = condense( CONV string( ls_a2-tel_number ) ).
        INSERT lv_have INTO TABLE lt_have_tel.
      ENDLOOP.
      SELECT addrnumber, fax_number FROM adr3
        WHERE addrnumber = @lv_adrnr INTO TABLE @DATA(lt_a3).
      LOOP AT lt_a3 INTO DATA(ls_a3).
        lv_have = condense( CONV string( ls_a3-fax_number ) ).
        INSERT lv_have INTO TABLE lt_have_fax.
      ENDLOOP.
      SELECT addrnumber, smtp_addr FROM adr6
        WHERE addrnumber = @lv_adrnr INTO TABLE @DATA(lt_a6).
      LOOP AT lt_a6 INTO DATA(ls_a6).
        lv_have = to_upper( condense( CONV string( ls_a6-smtp_addr ) ) ).
        INSERT lv_have INTO TABLE lt_have_mail.
      ENDLOOP.
    ENDIF.

    DATA lv_first TYPE abap_bool.
    lv_first = xsdbool( iv_change = abap_false ).
    IF it_mobile IS SUPPLIED.
      LOOP AT it_mobile ASSIGNING FIELD-SYMBOL(<ls_mob>).
        DATA(lv_tel) = comp( is_any = <ls_mob> iv_comp = 'TELEPHONE' ).
        IF lv_tel IS INITIAL OR line_exists( lt_have_tel[ table_line = lv_tel ] ).
          CONTINUE.
        ENDIF.
        INSERT lv_tel INTO TABLE lt_have_tel.
        DATA ls_tel TYPE bus_ei_bupa_telephone.
        CLEAR ls_tel.
        ls_tel-contact-task           = c_insert.
        ls_tel-contact-data-telephone = lv_tel.
        " R_3_USER is a code, not a flag: space or 1 a landline, 2 or 3 a
        " mobile - anything else stops the save with MESSAGE_TYPE_X.
        DATA(lv_r3) = comp( is_any = <ls_mob> iv_comp = 'R_3_USER' ).
        IF lv_r3 CA '123'.
          ls_tel-contact-data-r_3_user = lv_r3.
        ENDIF.
        ls_tel-contact-data-std_no = lv_first.
        lv_first = abap_false.
        APPEND ls_tel TO ls_adr-data-communication-phone-phone.
      ENDLOOP.
    ENDIF.

    lv_first = xsdbool( iv_change = abap_false ).
    IF it_fax IS SUPPLIED.
      LOOP AT it_fax ASSIGNING FIELD-SYMBOL(<ls_fx>).
        DATA(lv_fax) = comp( is_any = <ls_fx> iv_comp = 'FAX' ).
        IF lv_fax IS INITIAL OR line_exists( lt_have_fax[ table_line = lv_fax ] ).
          CONTINUE.
        ENDIF.
        INSERT lv_fax INTO TABLE lt_have_fax.
        DATA ls_fax TYPE bus_ei_bupa_fax.
        CLEAR ls_fax.
        ls_fax-contact-task        = c_insert.
        ls_fax-contact-data-fax    = lv_fax.
        ls_fax-contact-data-std_no = lv_first.
        lv_first = abap_false.
        APPEND ls_fax TO ls_adr-data-communication-fax-fax.
      ENDLOOP.
    ENDIF.

    lv_first = xsdbool( iv_change = abap_false ).
    IF it_smtp IS SUPPLIED.
      LOOP AT it_smtp ASSIGNING FIELD-SYMBOL(<ls_sm>).
        DATA(lv_mail) = comp( is_any = <ls_sm> iv_comp = 'E_MAIL' ).
        DATA(lv_mkey) = to_upper( lv_mail ).
        IF lv_mail IS INITIAL OR line_exists( lt_have_mail[ table_line = lv_mkey ] ).
          CONTINUE.
        ENDIF.
        INSERT lv_mkey INTO TABLE lt_have_mail.
        DATA ls_smt TYPE bus_ei_bupa_smtp.
        CLEAR ls_smt.
        ls_smt-contact-task        = c_insert.
        ls_smt-contact-data-e_mail = lv_mail.
        ls_smt-contact-data-std_no = lv_first.
        lv_first = abap_false.
        APPEND ls_smt TO ls_adr-data-communication-smtp-smtp.
      ENDLOOP.
    ENDIF.

    IF iv_change = abap_false
    OR ls_adr-data-postal-datax IS NOT INITIAL
    OR ls_adr-data-communication-phone-phone IS NOT INITIAL
    OR ls_adr-data-communication-fax-fax IS NOT INITIAL
    OR ls_adr-data-communication-smtp-smtp IS NOT INITIAL.
      APPEND ls_adr TO ls_data-partner-central_data-address-addresses.
    ENDIF.

    " ---- business partner: tax numbers ----------------------------------
    " GSTIN (tax number 3) and tax number 5 belong to the partner, filed under
    " category <country>3 / <country>5. CVI copies them to LFA1.
    DATA(lt_txn) = VALUE string_table( ( |3;{ is_central-data-stcd3 }| )
                                       ( |5;{ is_central-data-stcd5 }| ) ).
    LOOP AT lt_txn INTO DATA(lv_tp).
      SPLIT lv_tp AT ';' INTO DATA(lv_digit) DATA(lv_num).
      CONDENSE lv_num.
      IF lv_num IS INITIAL.
        CONTINUE.
      ENDIF.
      IF lv_land IS INITIAL.
        add( EXPORTING iv_text = |Tax number { lv_num } needs the vendor's country - | &&
                                 |the tax number category is chosen by country|
             CHANGING  ct      = et_error ).
        RETURN.
      ENDIF.
      DATA lv_ttype TYPE bptaxtype.
      lv_ttype = |{ lv_land }{ lv_digit }|.
      DATA lv_tok TYPE abap_bool.
      CLEAR lv_tok.
      SELECT SINGLE @abap_true FROM tfktaxnumtype
        WHERE taxtype = @lv_ttype INTO @lv_tok.
      IF lv_tok = abap_false.
        add( EXPORTING iv_text = |Tax number { lv_num }: tax number category { lv_ttype } does not | &&
                                 |exist (Business Partner > Basic Settings > Tax Numbers)|
             CHANGING  ct      = et_error ).
        RETURN.
      ENDIF.
      DATA: lv_old   TYPE bptaxnum,
            lv_oldxl TYPE bptaxnumxl.
      CLEAR: lv_old, lv_oldxl.
      IF lv_bp IS NOT INITIAL.
        SELECT SINGLE taxnum, taxnumxl FROM dfkkbptaxnum
          WHERE partner = @lv_bp AND taxtype = @lv_ttype
          INTO (@lv_old, @lv_oldxl).
      ENDIF.
      DATA(lv_has) = xsdbool( lv_old IS NOT INITIAL OR lv_oldxl IS NOT INITIAL ).
      IF lv_has = abap_true AND ( lv_old = lv_num OR lv_oldxl = lv_num ).
        CONTINUE.                                  " unchanged
      ENDIF.
      DATA ls_tx TYPE bus_ei_bupa_taxnumber.
      CLEAR ls_tx.
      ls_tx-task             = COND #( WHEN lv_has = abap_true THEN c_update ELSE c_insert ).
      ls_tx-data_key-taxtype = lv_ttype.
      IF strlen( lv_num ) > 20.
        ls_tx-data_key-taxnumxl = lv_num.
      ELSE.
        ls_tx-data_key-taxnumber = lv_num.
      ENDIF.
      APPEND ls_tx TO ls_data-partner-central_data-taxnumber-taxnumbers.
    ENDLOOP.

    " ---- supplier: central data -----------------------------------------
    DATA ls_vc TYPE vmds_ei_vmd_central.
    CLEAR ls_vc.
    copy( EXPORTING is_src  = is_central-data
                    iv_skip = COND string( WHEN iv_change = abap_true
                                           THEN `STCD3,STCD5,KTOKK`
                                           ELSE `STCD3,STCD5` )
          CHANGING  cs_data  = ls_vc-data
                    cs_datax = ls_vc-datax ).
    " PAN, GST vendor classification and MSME status are supplier fields.
    copy( EXPORTING is_src  = is_cin
                    iv_only = `J_1IPANNO,VEN_CLASS,J_1ISSIST`
          CHANGING  cs_data  = ls_vc-data
                    cs_datax = ls_vc-datax ).
    " ---- industry key ----------------------------------------------------
    " CIMMRA QA, 08.12.2026: "Industry key is not getting populated". ECC
    " kept it in LFA1-BRSCH. In S/4HANA the supplier's industry key is
    " derived from the business partner's standard industry (CVI, Assign
    " Industries); sent on the supplier alone it does not stay (SAP KBA
    " 3581473). The rules are those of ZFI_VEND_HONC, learnt on this system
    " (CRS, 19./20.11.2026):
    "   - the key goes to the partner as its industry, under the industry
    "     system that holds it (TB038A; of several, the standard system or
    "     the one CVI has an assignment for), as the standard industry;
    "   - it stays on the supplier as BRSCH only on a creation and when T016
    "     has it;
    "   - a partner that has an industry keeps it on a change, and an
    "     unchanged key is not sent on a change: CVI would assign the
    "     partner's industry again and refuse the whole change (CVI_MAPPING
    "     002 "Industry ... could not be assigned").
    DATA(lv_ind) = to_upper( condense( CONV string( is_central-data-brsch ) ) ).
    ASSIGN COMPONENT 'BRSCH' OF STRUCTURE ls_vc-data  TO FIELD-SYMBOL(<lv_brv>).
    ASSIGN COMPONENT 'BRSCH' OF STRUCTURE ls_vc-datax TO FIELD-SYMBOL(<lv_brx>).
    DATA lv_bp_has_ind TYPE abap_bool.
    CLEAR lv_bp_has_ind.
    IF lv_ind IS NOT INITIAL AND iv_change = abap_true AND lv_bp IS NOT INITIAL.
      SELECT SINGLE @abap_true FROM but0is
        WHERE partner = @lv_bp INTO @lv_bp_has_ind.
      IF lv_bp_has_ind = abap_true.
        CLEAR lv_ind.
      ENDIF.
    ENDIF.
    IF lv_ind IS NOT INITIAL.
      DATA lv_brsch TYPE brsch.
      lv_brsch = lv_ind.
      DATA lv_t016 TYPE abap_bool.
      CLEAR lv_t016.
      SELECT SINGLE @abap_true FROM t016 WHERE brsch = @lv_brsch INTO @lv_t016.
      " Not an industry key of T016: not sent on the supplier.
      IF lv_t016 = abap_false AND <lv_brv> IS ASSIGNED AND <lv_brx> IS ASSIGNED.
        CLEAR: <lv_brv>, <lv_brx>.
      ENDIF.
      DATA lv_sec TYPE bu_indsect.
      lv_sec = lv_ind.
      SELECT istype FROM tb038a WHERE ind_sector = @lv_sec
        ORDER BY istype INTO TABLE @DATA(lt_istype).
      " An industry filed under no industry system is not one a partner can
      " have (Cipla's TB038A holds some industries under a blank system too).
      DELETE lt_istype WHERE istype IS INITIAL.
      DATA lv_istype TYPE bu_istype.
      CLEAR lv_istype.
      IF lines( lt_istype ) = 1.
        lv_istype = lt_istype[ 1 ]-istype.
      ELSEIF lines( lt_istype ) > 1.
        DATA(lv_stdsys) = std_system( ).
        IF lv_stdsys IS NOT INITIAL AND line_exists( lt_istype[ istype = lv_stdsys ] ).
          lv_istype = lv_stdsys.
        ELSE.
          " Else the one system for which CVI has the industry assigned.
          DATA(lv_nmap) = 0.
          LOOP AT lt_istype INTO DATA(ls_cand).
            IF row_has( iv_tab = 'TP038M1' iv_a = ls_cand-istype iv_b = lv_sec ) = abap_true
            OR row_has( iv_tab = 'TP038M2' iv_a = ls_cand-istype iv_b = lv_sec ) = abap_true.
              lv_nmap   = lv_nmap + 1.
              lv_istype = ls_cand-istype.
            ENDIF.
          ENDLOOP.
          IF lv_nmap <> 1.
            CLEAR lv_istype.
          ENDIF.
        ENDIF.
      ENDIF.
      IF lv_istype IS NOT INITIAL.
        DATA lv_ihave TYPE abap_bool.
        CLEAR lv_ihave.
        IF lv_bp IS NOT INITIAL.
          SELECT SINGLE @abap_true FROM but0is
            WHERE partner = @lv_bp AND istype = @lv_istype AND ind_sector = @lv_sec
            INTO @lv_ihave.
        ENDIF.
        IF lv_ihave = abap_false.
          DATA ls_is TYPE bus_ei_bupa_industrysector.
          CLEAR ls_is.
          ls_is-task                = c_insert.
          ls_is-data_key-keysystem  = lv_istype.
          ls_is-data_key-ind_sector = lv_sec.
          " The partner's first industry: its standard one.
          ls_is-data-ind_default  = abap_true.
          ls_is-datax-ind_default = abap_true.
          APPEND ls_is TO ls_data-partner-central_data-industry-industries.
        ENDIF.
      ELSE.
        " Not left unsaid: the vendor is saved, without an industry - the
        " response file says why (a line of type W beside "created").
        add( EXPORTING iv_type = 'W'
                       iv_text = |Industry key { lv_ind } was not set: | &&
                                 |{ COND string( WHEN lt_istype IS INITIAL
                                                 THEN `it is in no industry system of the business partner ` &&
                                                      `(BP customizing, Industries - TB038A)`
                                                 ELSE |it is in { lines( lt_istype ) } industry systems and none of | &&
                                                      |them is the standard one or has a CVI assignment| ) }| &&
                                 |{ COND string( WHEN lv_t016 = abap_false THEN `, and it is no industry key of T016` ) }|
             CHANGING  ct      = et_error ).
      ENDIF.
    ENDIF.
    " An unchanged industry key is not sent on a change (see above).
    IF iv_change = abap_true AND <lv_brv> IS ASSIGNED AND <lv_brx> IS ASSIGNED AND <lv_brx> = abap_true.
      DATA lv_brsch_now TYPE brsch.
      CLEAR lv_brsch_now.
      SELECT SINGLE brsch FROM lfa1 WHERE lifnr = @lv_lifnr INTO @lv_brsch_now.
      IF lv_brsch_now = <lv_brv> OR lv_bp_has_ind = abap_true.
        CLEAR: <lv_brv>, <lv_brx>.
      ENDIF.
    ENDIF.

    " The trading partner has an ALPHA domain (RCOMP, 6).
    DATA(lv_vbund) = comp( is_any = ls_vc-data iv_comp = 'VBUND' ).
    IF lv_vbund IS NOT INITIAL AND lv_vbund CO '0123456789'.
      set( EXPORTING iv_comp = 'VBUND' iv_value = |{ lv_vbund ALPHA = IN WIDTH = 6 }|
           CHANGING  cs_data = ls_vc-data cs_datax = ls_vc-datax ).
    ENDIF.
    ls_data-vendor-central_data-central = ls_vc.

    " ---- bank details: on the business partner ---------------------------
    " In S/4HANA the partner's bank details (BUT0BK) lead and CVI writes the
    " supplier's (LFBK) from them. Sent on the supplier, as in ECC, they were
    " dropped without an error - CVI_EI 004 "Bank data is provided from the
    " business partner" - and the vendor came without its account (the same
    " fault as ZFI_EMP_UPLD and ZMMS_BP_MASS_UPLOAD, 11.2026). Each line is
    " keyed by its bank details ID; a new account takes the next free one, an
    " account the partner has is left as it is (its holder updated).
    TYPES: BEGIN OF lty_bk,
             bkvid TYPE bu_bkvid,
             banks TYPE banks,
             bankl TYPE bankk,
             bankn TYPE bankn,
             koinh TYPE koinh_fi,
           END OF lty_bk.
    DATA: lt_bk_old TYPE STANDARD TABLE OF lty_bk WITH EMPTY KEY,
          lt_bk_new TYPE STANDARD TABLE OF lty_bk WITH EMPTY KEY,
          lv_bk_max TYPE i.
    IF it_bank IS SUPPLIED.
      IF lv_bp IS NOT INITIAL.
        SELECT bkvid, banks, bankl, bankn, koinh FROM but0bk
          WHERE partner = @lv_bp
          ORDER BY bkvid
          INTO CORRESPONDING FIELDS OF TABLE @lt_bk_old.
      ENDIF.
      LOOP AT lt_bk_old INTO DATA(ls_bk_old).
        IF ls_bk_old-bkvid CO '0123456789 ' AND ls_bk_old-bkvid IS NOT INITIAL.
          IF CONV i( ls_bk_old-bkvid ) > lv_bk_max.
            lv_bk_max = CONV i( ls_bk_old-bkvid ).
          ENDIF.
        ENDIF.
      ENDLOOP.
      LOOP AT it_bank ASSIGNING FIELD-SYMBOL(<ls_bank>).
        DATA ls_bk_in TYPE lty_bk.
        CLEAR ls_bk_in.
        ls_bk_in-bankn = condense( comp( is_any = <ls_bank> iv_comp = 'BANKN' ) ).
        ls_bk_in-bankl = to_upper( condense( comp( is_any = <ls_bank> iv_comp = 'BANKL' ) ) ).
        ls_bk_in-banks = to_upper( comp( is_any = <ls_bank> iv_comp = 'BANKS' ) ).
        IF ls_bk_in-banks IS INITIAL.
          ls_bk_in-banks = lv_land.
        ENDIF.
        IF ls_bk_in-bankn IS INITIAL OR ls_bk_in-bankl IS INITIAL.
          CONTINUE.
        ENDIF.
        IF line_exists( lt_bk_new[ banks = ls_bk_in-banks bankl = ls_bk_in-bankl bankn = ls_bk_in-bankn ] ).
          CONTINUE.                                " twice in the file
        ENDIF.
        DATA(lv_koinh) = comp( is_any = <ls_bank> iv_comp = 'KOINH' ).
        DATA ls_bk TYPE bus_ei_bupa_bankdetail.
        CLEAR ls_bk.
        READ TABLE lt_bk_old INTO DATA(ls_bk_same)
          WITH KEY banks = ls_bk_in-banks bankl = ls_bk_in-bankl bankn = ls_bk_in-bankn.
        IF sy-subrc = 0.
          " The partner has this account: only a different holder is sent.
          IF lv_koinh IS INITIAL
          OR to_upper( lv_koinh ) = to_upper( condense( CONV string( ls_bk_same-koinh ) ) ).
            CONTINUE.
          ENDIF.
          ls_bk-task     = c_update.
          ls_bk-data_key = ls_bk_same-bkvid.
        ELSE.
          lv_bk_max += 1.
          ls_bk-task     = c_insert.
          ls_bk-data_key = |{ lv_bk_max WIDTH = 4 ALIGN = RIGHT PAD = '0' }|.
          set( EXPORTING iv_comp = 'BANK_CTRY' iv_value = ls_bk_in-banks
               CHANGING  cs_data = ls_bk-data cs_datax = ls_bk-datax ).
          set( EXPORTING iv_comp = 'BANK_KEY' iv_value = ls_bk_in-bankl
               CHANGING  cs_data = ls_bk-data cs_datax = ls_bk-datax ).
          set( EXPORTING iv_comp = 'BANK_ACCT' iv_value = ls_bk_in-bankn
               CHANGING  cs_data = ls_bk-data cs_datax = ls_bk-datax ).
          APPEND ls_bk_in TO lt_bk_new.
        ENDIF.
        IF lv_koinh IS NOT INITIAL.
          set( EXPORTING iv_comp = 'ACCOUNTHOLDER' iv_value = lv_koinh
               CHANGING  cs_data = ls_bk-data cs_datax = ls_bk-datax ).
        ENDIF.
        APPEND ls_bk TO ls_data-partner-central_data-bankdetail-bankdetails.
      ENDLOOP.
    ENDIF.

    " ---- supplier: company code and withholding tax ---------------------
    DATA lv_bukrs TYPE bukrs.
    ASSIGN COMPONENT 'DATA_KEY' OF STRUCTURE is_company TO FIELD-SYMBOL(<ls_ck>).
    IF sy-subrc = 0.
      lv_bukrs = comp( is_any = <ls_ck> iv_comp = 'BUKRS' ).
    ENDIF.
    IF lv_bukrs IS NOT INITIAL.
      DATA ls_cc TYPE vmds_ei_company.
      CLEAR ls_cc.
      DATA lv_chave TYPE abap_bool.
      CLEAR lv_chave.
      IF iv_change = abap_true.
        SELECT SINGLE @abap_true FROM lfb1
          WHERE lifnr = @lv_lifnr AND bukrs = @lv_bukrs INTO @lv_chave.
      ENDIF.
      ls_cc-task           = COND #( WHEN lv_chave = abap_true THEN c_update ELSE c_insert ).
      ls_cc-data_key-bukrs = lv_bukrs.
      ASSIGN COMPONENT 'DATA' OF STRUCTURE is_company TO FIELD-SYMBOL(<ls_cd>).
      IF sy-subrc = 0.
        copy( EXPORTING is_src  = <ls_cd>
              CHANGING  cs_data  = ls_cc-data
                        cs_datax = ls_cc-datax ).
      ENDIF.
      " Reconciliation account and planning group carry the ALPHA exit.
      DATA(lt_alpha) = VALUE string_table( ( `AKONT` ) ( `FDGRV` ) ).
      LOOP AT lt_alpha INTO DATA(lv_af).
        DATA(lv_av) = comp( is_any = ls_cc-data iv_comp = lv_af ).
        IF lv_av IS NOT INITIAL AND lv_av CO '0123456789'.
          set( EXPORTING iv_comp = lv_af iv_value = |{ lv_av ALPHA = IN WIDTH = 10 }|
               CHANGING  cs_data = ls_cc-data cs_datax = ls_cc-datax ).
        ENDIF.
      ENDLOOP.

      IF it_wtax IS SUPPLIED.
        LOOP AT it_wtax ASSIGNING FIELD-SYMBOL(<ls_wt>).
          DATA(lv_witht) = to_upper( comp( is_any = <ls_wt> iv_comp = 'WITHT' ) ).
          IF lv_witht IS INITIAL.
            CONTINUE.
          ENDIF.
          DATA lv_whave TYPE abap_bool.
          CLEAR lv_whave.
          " Compared through a field of the column's own type: a value
          " longer than the column is no type the vendor can have, and handed
          " to the database as it is it stops the program (SAPSQL_DATA_LOSS).
          DATA lv_wkey TYPE lfbw-witht.
          CLEAR lv_wkey.
          DESCRIBE FIELD lv_wkey LENGTH DATA(lv_wlen) IN CHARACTER MODE.
          IF iv_change = abap_true AND strlen( lv_witht ) <= lv_wlen.
            lv_wkey = lv_witht.
            SELECT SINGLE @abap_true FROM lfbw
              WHERE lifnr = @lv_lifnr AND bukrs = @lv_bukrs AND witht = @lv_wkey
              INTO @lv_whave.
            IF sy-subrc <> 0.
              CLEAR lv_whave.
            ENDIF.
          ENDIF.
          " An exemption period needs both dates, the end not before the start.
          " Without this check SAP refused the whole supplier with "Enter a
          " valid date interval in line EXEMPT" and no word on the values
          " (CIMMRA QA, 28.11.2026: the end date had not been read).
          DATA(lv_exdf) = comp( is_any = <ls_wt> iv_comp = 'WT_EXDF' ).
          DATA(lv_exdt) = comp( is_any = <ls_wt> iv_comp = 'WT_EXDT' ).
          IF lv_exdf CO '0 '.
            CLEAR lv_exdf.
          ENDIF.
          IF lv_exdt CO '0 '.
            CLEAR lv_exdt.
          ENDIF.
          IF ( lv_exdf IS INITIAL AND lv_exdt IS NOT INITIAL )
          OR ( lv_exdf IS NOT INITIAL AND lv_exdt IS INITIAL )
          OR ( lv_exdf IS NOT INITIAL AND lv_exdt IS NOT INITIAL AND lv_exdf > lv_exdt ).
            add( EXPORTING iv_text = |Withholding tax type { lv_witht }: the exemption period | &&
                                     |"{ lv_exdf }" to "{ lv_exdt }" (YYYYMMDD) is not valid - both | &&
                                     |dates are needed and the end may not be before the start. Check | &&
                                     |ExemptionFrom / ExemptionTo in the file (DD.MM.YYYY or DD-MM-YYYY)|
                 CHANGING  ct      = et_error ).
            RETURN.
          ENDIF.
          DATA ls_wtx TYPE vmds_ei_wtax_type.
          CLEAR ls_wtx.
          ls_wtx-task           = COND #( WHEN lv_whave = abap_true THEN c_update ELSE c_insert ).
          ls_wtx-data_key-witht = lv_witht.
          copy( EXPORTING is_src  = <ls_wt>
                          iv_skip = `WITHT`
                CHANGING  cs_data  = ls_wtx-data
                          cs_datax = ls_wtx-datax ).
          APPEND ls_wtx TO ls_cc-wtax_type-wtax_type.
        ENDLOOP.
      ENDIF.
      APPEND ls_cc TO ls_data-vendor-company_data-company.
    ENDIF.

    " ---- supplier: purchasing organisation ------------------------------
    DATA lv_ekorg TYPE ekorg.
    ASSIGN COMPONENT 'DATA_KEY' OF STRUCTURE is_purch TO FIELD-SYMBOL(<ls_pk>).
    IF sy-subrc = 0.
      lv_ekorg = comp( is_any = <ls_pk> iv_comp = 'EKORG' ).
    ENDIF.
    IF lv_ekorg IS NOT INITIAL.
      DATA ls_po TYPE vmds_ei_purchasing.
      CLEAR ls_po.
      DATA lv_phave TYPE abap_bool.
      CLEAR lv_phave.
      IF iv_change = abap_true.
        SELECT SINGLE @abap_true FROM lfm1
          WHERE lifnr = @lv_lifnr AND ekorg = @lv_ekorg INTO @lv_phave.
      ENDIF.
      ls_po-task           = COND #( WHEN lv_phave = abap_true THEN c_update ELSE c_insert ).
      ls_po-data_key-ekorg = lv_ekorg.
      ASSIGN COMPONENT 'DATA' OF STRUCTURE is_purch TO FIELD-SYMBOL(<ls_pd>).
      IF sy-subrc = 0.
        copy( EXPORTING is_src  = <ls_pd>
              CHANGING  cs_data  = ls_po-data
                        cs_datax = ls_po-datax ).
      ENDIF.
      APPEND ls_po TO ls_data-vendor-purchasing_data-purchasing.
    ENDIF.

    " ---- validate, maintain, commit -------------------------------------
    IF save( EXPORTING is_data = ls_data CHANGING ct_error = et_error ) = abap_false.
      RETURN.
    ENDIF.

    " ---- the vendor CVI made ---------------------------------------------
    DATA lv_new TYPE lifnr.
    SELECT SINGLE vendor FROM cvi_vend_link
      WHERE partner_guid = @lv_guid INTO @lv_new.
    SELECT SINGLE partner FROM but000
      WHERE partner_guid = @lv_guid INTO @lv_bp.
    IF lv_new IS INITIAL.
      add( EXPORTING iv_text = COND string(
                       WHEN lv_bp IS INITIAL
                       THEN `Nothing was created: no business partner and no supplier exist for this record`
                       ELSE |Business partner { lv_bp ALPHA = OUT } was saved, but no supplier is | &&
                            |linked to it - check its supplier roles (CVIC_VEND_TO_BP2)| )
           CHANGING  ct      = et_error ).
      RETURN.
    ENDIF.
    SELECT SINGLE adrnr FROM lfa1 WHERE lifnr = @lv_new INTO @lv_adrnr.

    " ---- the new bank accounts, read back from the supplier ---------------
    " "Created" alone hid a vendor without its account; the response file
    " now says so, with where to look.
    LOOP AT lt_bk_new INTO DATA(ls_bk_chk).
      DATA lv_bkok TYPE abap_bool.
      CLEAR lv_bkok.
      SELECT SINGLE @abap_true FROM lfbk
        WHERE lifnr = @lv_new AND banks = @ls_bk_chk-banks
          AND bankl = @ls_bk_chk-bankl AND bankn = @ls_bk_chk-bankn
        INTO @lv_bkok.
      IF lv_bkok = abap_false.
        add( EXPORTING iv_type = 'W'
                       iv_text = |Vendor { lv_new ALPHA = OUT } was saved, but bank account | &&
                                 |{ ls_bk_chk-bankn } / { ls_bk_chk-bankl } is not on the vendor | &&
                                 |(LFBK) - check business partner { lv_bp ALPHA = OUT } in BP and MDS_PPO2|
             CHANGING  ct      = et_error ).
      ENDIF.
    ENDLOOP.

    " ---- the supplier's fields, read back -------------------------------
    " A field the API has no place for is dropped without a word - COPY
    " finds no component and moves on. PAN, MSME status and GST class are
    " such candidates: they are LFA1 fields of the Indian localisation, not
    " part of the standard supplier API structure in every release. And
    " CVI derives some fields itself (the industry key from the partner's
    " industry). What the file sent is compared with what the supplier now
    " holds; a difference goes into the response file instead of being
    " hidden behind "created" (02.12.2026).
    DATA lt_diff TYPE string_table.
    DATA ls_lfa1 TYPE lfa1.
    SELECT SINGLE * FROM lfa1 WHERE lifnr = @lv_new INTO @ls_lfa1.
    differ( EXPORTING is_src  = is_central-data
                      is_sap  = ls_lfa1
                      iv_tab  = 'LFA1'
                      iv_skip = COND string( WHEN iv_change = abap_true THEN `KTOKK` ELSE `` )
            CHANGING  ct_diff = lt_diff ).
    differ( EXPORTING is_src  = is_cin
                      is_sap  = ls_lfa1
                      iv_tab  = 'LFA1'
                      iv_only = `J_1IPANNO,VEN_CLASS,J_1ISSIST`
            CHANGING  ct_diff = lt_diff ).
    IF lv_bukrs IS NOT INITIAL.
      DATA ls_lfb1 TYPE lfb1.
      SELECT SINGLE * FROM lfb1 WHERE lifnr = @lv_new AND bukrs = @lv_bukrs INTO @ls_lfb1.
      ASSIGN COMPONENT 'DATA' OF STRUCTURE is_company TO FIELD-SYMBOL(<ls_cdat>).
      IF sy-subrc = 0.
        differ( EXPORTING is_src = <ls_cdat> is_sap = ls_lfb1 iv_tab = 'LFB1' CHANGING ct_diff = lt_diff ).
      ENDIF.
      IF it_wtax IS SUPPLIED.
        LOOP AT it_wtax ASSIGNING FIELD-SYMBOL(<ls_wtc>).
          DATA(lv_wtc) = to_upper( comp( is_any = <ls_wtc> iv_comp = 'WITHT' ) ).
          IF lv_wtc IS INITIAL.
            CONTINUE.
          ENDIF.
          DATA ls_lfbw TYPE lfbw.
          CLEAR ls_lfbw.
          DATA lv_wkc TYPE lfbw-witht.
          CLEAR lv_wkc.
          DESCRIBE FIELD lv_wkc LENGTH DATA(lv_wlc) IN CHARACTER MODE.
          IF strlen( lv_wtc ) <= lv_wlc.
            lv_wkc = lv_wtc.
            SELECT SINGLE * FROM lfbw
              WHERE lifnr = @lv_new AND bukrs = @lv_bukrs AND witht = @lv_wkc INTO @ls_lfbw.
            IF sy-subrc <> 0.
              CLEAR ls_lfbw.
            ENDIF.
          ENDIF.
          differ( EXPORTING is_src = <ls_wtc> is_sap = ls_lfbw iv_tab = |LFBW({ lv_wtc })|
                            iv_skip = `WITHT`
                  CHANGING  ct_diff = lt_diff ).
        ENDLOOP.
      ENDIF.
    ENDIF.
    IF lv_ekorg IS NOT INITIAL.
      DATA ls_lfm1 TYPE lfm1.
      SELECT SINGLE * FROM lfm1 WHERE lifnr = @lv_new AND ekorg = @lv_ekorg INTO @ls_lfm1.
      ASSIGN COMPONENT 'DATA' OF STRUCTURE is_purch TO FIELD-SYMBOL(<ls_pdat>).
      IF sy-subrc = 0.
        differ( EXPORTING is_src = <ls_pdat> is_sap = ls_lfm1 iv_tab = 'LFM1' CHANGING ct_diff = lt_diff ).
      ENDIF.
    ENDIF.
    IF lt_diff IS NOT INITIAL.
      add( EXPORTING iv_type = 'W'
                     iv_text = |Vendor { lv_new ALPHA = OUT } was saved, but not as the file says: | &&
                               |{ concat_lines_of( table = lt_diff sep = `; ` ) }|
           CHANGING  ct      = et_error ).
    ENDIF.

    " ---- TAN exemptions (J_1ITAN_EXEM_SAVE, as in ECC) -------------------
    IF it_tan IS SUPPLIED AND lv_bukrs IS NOT INITIAL.
      DATA lt_exem TYPE STANDARD TABLE OF fiwtin_tan_exem WITH EMPTY KEY.
      DATA(lv_pan) = comp( is_any = is_cin iv_comp = 'J_1IPANNO' ).
      LOOP AT it_tan ASSIGNING FIELD-SYMBOL(<ls_tan>).
        DATA(lv_twt) = comp( is_any = <ls_tan> iv_comp = 'WITHT' ).
        IF lv_twt IS INITIAL.
          CONTINUE.
        ENDIF.
        DATA ls_ex TYPE fiwtin_tan_exem.
        CLEAR ls_ex.
        MOVE-CORRESPONDING <ls_tan> TO ls_ex.
        ls_ex-bukrs            = lv_bukrs.
        ls_ex-koart            = 'K'.
        ls_ex-accno            = lv_new.
        ls_ex-fiwtin_tanex_sub = abap_true.
        IF ls_ex-pan_no IS INITIAL.
          ls_ex-pan_no = lv_pan.
        ENDIF.
        APPEND ls_ex TO lt_exem.
      ENDLOOP.
      IF lt_exem IS NOT INITIAL.
        CALL FUNCTION 'J_1ITAN_EXEM_SAVE' IN UPDATE TASK
          TABLES it_tan_exem = lt_exem.
        COMMIT WORK AND WAIT.
        IF sy-subrc <> 0.
          add( EXPORTING iv_type = 'W'
                         iv_text = |Vendor { lv_new ALPHA = OUT } was saved, but the TAN exemption | &&
                                   |update terminated (SM13)|
               CHANGING  ct      = et_error ).
        ENDIF.
      ENDIF.
    ENDIF.

    " The RFC's format: "<vendor>;<address number> <text>".
    APPEND VALUE bapiret2(
      type    = 'S'
      message = |{ lv_new };{ lv_adrnr } Vendor { lv_new ALPHA = OUT } | &&
                |{ COND string( WHEN iv_change = abap_true THEN `changed` ELSE `created` ) } | &&
                |as business partner { lv_bp ALPHA = OUT }| ) TO et_success.
  ENDMETHOD.

ENDCLASS.
