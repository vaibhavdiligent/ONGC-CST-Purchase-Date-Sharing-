*&---------------------------------------------------------------------*
*& Report  ZMMS_BP_MASS_UPLOAD
*&---------------------------------------------------------------------*
*& Title       : Business Partner / Supplier Master Download / Upload
*& Module      : MM (supplier master) incl. FI company-code data
*& Package     : ZMMS_BP_UPLOAD          Transaction : ZMMS_BPUPL
*& Source book : "Vendor LSMW with Template.xlsx" - one tab per scenario
*&
*& Purpose
*&   One program for every vendor/BP mass create and change scenario, in
*&   both directions. The scenario is chosen by radio button and drives
*&   which tab of the customer workbook is written or read. Column layouts
*&   are exactly the customer's existing templates, so no re-keying is
*&   needed.
*&     Download  reads existing vendors and writes them into the scenario's
*&               tab - a correctly laid-out file to start from, filled with
*&               real values. It changes nothing.
*&     Upload    reads a filled tab and posts it.
*&   Both are laid out by one column map, LCL_MAP, so a file this program
*&   writes is a file it reads back. This replaces ZBCS_MASS_UPLOAD_EXTRACT,
*&   which did the download on its own from a copy of the same headings.
*&
*& 15.12.2026 - Cipla, CRS, employee creation template (ZBP_CREATE_SUPP):
*&   "Business partner GUID is blank" (R11 119) on every row. Tab "Vendor
*&   creation for All CC" took every number in column 2 (LIFNR) for an
*&   existing vendor and sent a change; the employee vendors of account
*&   group Z008 are new and numbered by employee code. A number that is
*&   no vendor yet is now a creation with that number, where the account
*&   group or its BP grouping takes numbers from outside (T077K / TB001 /
*&   NRIV); otherwise the row says why not. A change of a vendor that has
*&   no business partner (CVI_VEND_LINK) is said as that, not as R11 119.
*&
*& 16.12.2026 - "Address update" (tenth option, class LCL_H_ADR): name,
*&   address, language and industry key of EXISTING vendors, with the MDM
*&   team's template "Template for Missing address_contact details" (12
*&   columns). Download writes what the business partner holds - and,
*&   where the partner has nothing, what the vendor's own address (LFA1)
*&   has; upload posts what differs from the partner, so a downloaded
*&   file gives a partner that lost its address at go-live its address
*&   back. An empty cell changes nothing; a partner without address gets
*&   one. The rules are held by tools/audit_vendor_address.py.
*&
*& 18.12.2026 (2) - from the CRS test of the MDM team:
*&   - A new vendor with a number of its own (employee vendors, account
*&     group Z008): its business partner takes that number too. It did so
*&     only where the program read the grouping's number range as
*&     external; in CRS the partners were numbered 161024 ... and BP did
*&     not find the employee code. A grouping that numbers itself now
*&     refuses the row, and the log says what to change.
*&   - Tab "Block_Unblocked": a row is the vendor's block state, as in
*&     XK05 - a filled cell sets the block, an empty cell removes it. An
*&     empty cell used to mean "leave alone" and every unblocking row
*&     ended as "No block indicator supplied - row skipped".
*&
*& 18.12.2026 - tab "Vendor creation for All CC", a row whose vendor
*& exists: its name, address, telephone and e-mail were sent as NEW (a
*& second address for the partner, with the row's numbers as its default
*& ones) and its roles again. Such a row now adds company code,
*& purchasing, bank and tax data only, and the roles the partner lacks.
*&
*& Why the engine changed
*&   The templates are ECC-era LSMW/BDC recordings (ZSD_XK05, ZXD01_PFADD_VND,
*&   ZXK02_CIN, ZLSMW_BANK ...) against XK01/XK02/XK05/XD01. Under the S/4HANA
*&   Business Partner approach (SAP Note 2265093) those transactions are
*&   redirected to BP or removed, so the recordings cannot run. The layouts are
*&   kept; the execution engine is the CVI/BP API.
*&
*& APIs - no INSERT/UPDATE/MODIFY on any table anywhere in this program
*&   CL_MD_BP_MAINTAIN=>VALIDATE_SINGLE   field-level validation (message map)
*&   CL_MD_BP_MAINTAIN=>MAINTAIN          post, native I_TEST_RUN
*&   BAPI_BANK_CREATE / BAPI_BANK_CHANGE  bank master (not a BP object)
*&   J_1ITAN_EXEM_SAVE                    India TAN exemption (update module)
*&   VMD_EI_API_EXTRACT=>GET_DATA         read, for the download
*&   Reads use SELECT / BAPI_BUPA_* / VMD_EI_API_EXTRACT only.
*&
*& Gross-segment rule
*&   VALIDATE_SINGLE expects GROSS data per segment: a partial list for bank
*&   details, withholding tax or partner functions DELETES what was left out.
*&   Those segments are therefore read from the database and merged before
*&   they are sent. See the merge_* methods.
*&
*& Naming convention
*&   Z<MODULE>_ pattern from Cipla_Checklist Part 1.1. That checklist is a
*&   request-for-inputs, not a filled-in standard - per its own Part 1 this
*&   draft convention still needs client approval.
*&
*& Clean core positioning (SAP S/4HANA 2502 / ABAP Cloud)
*&   ABAP Cloud is SAP's recommended model but is NOT mandatory for
*&   S/4HANA private cloud and on-premise; classic ABAP extensibility
*&   remains supported. This program is deliberately TIER 2:
*&     - CL_MD_BP_MAINTAIN is flagged "Not released", so a strict tier-1
*&       build cannot use it, and no released ABAP API exists for supplier
*&       master maintenance. The tier-1 alternative is the OData service
*&       API_BUSINESS_PARTNER, which cannot sensibly be driven from a
*&       GUI report doing an Excel mass upload.
*&     - Reads are confined to LCL_CFG and the MERGE_* methods so they can
*&       be swapped for released CDS views (I_Supplier and friends) without
*&       touching any handler.
*&   Everything else follows clean-core practice: modern ABAP syntax, local
*&   classes behind an interface, no obsolete statements, and no INSERT /
*&   UPDATE / MODIFY on any table.
*&   Run ATC with variant ABAP_CLOUD_READINESS and record the tier-2
*&   exemptions above in the review checklist.
*&
*& Structure paths verified against DD03L from system CRS
*&   BUS_EI_EXTERN-CENTRAL_DATA-COMMON / -ADDRESS / -ROLE / -BANKDETAIL
*&   BUS_EI_BUPA_CENTRAL-DATA-BP_CONTROL-CATEGORY / -GROUPING
*&   BUS_EI_STRUC_CENTRAL-TITLE_KEY / -SEARCHTERM1 / -SEARCHTERM2
*&   BUS_EI_BUPA_ADDRESS-DATA-POSTAL-DATA (BUS_EI_STRUC_ADDRESS) / -DATAX
*&   BUS_EI_BUPA_ADDRESS-DATA-COMMUNICATION-PHONE-PHONE / -SMTP-SMTP / -FAX-FAX
*&   BUS_EI_BUPA_TELEPHONE|SMTP|FAX-CONTACT-TASK / -CONTACT-DATA-*
*&     telephone TELEPHONE/EXTENSION/STD_NO/R_3_USER, e-mail E_MAIL, fax FAX
*&   BUS_EI_BUPA_ROLES-TASK / -DATA_KEY (BU_ROLE element, NOT a structure)
*&   CVIS_EI_BANKDETAIL-BANKDETAILS (CVIS_EI_BANKDETAIL_T)
*&     line CVIS_EI_CVI_BANKDETAIL: TASK / DATA_KEY (BANKS,BANKL,BANKN) / DATA / DATAX
*&   VMDS_EI_COMPANY-WTAX_TYPE-WTAX_TYPE, VMDS_EI_PURCHASING-FUNCTIONS-FUNCTIONS
*&   VMDS_EI_FUNCTIONS-DATA-PARTNER (not LIFN2); LTSNR/WERKS live in DATA_KEY
*&---------------------------------------------------------------------*
REPORT zmms_bp_mass_upload.

*----------------------------------------------------------------------*
* Types and constants
*----------------------------------------------------------------------*
" RETURNING parameters must be fully typed, so the packed type used for
" exemption rates and threshold amounts is declared here rather than inline.
TYPES ty_dec TYPE p LENGTH 13 DECIMALS 2.

" Local table of BP roles - avoids depending on a DDIC table type name.
TYPES ty_roles TYPE STANDARD TABLE OF bu_role WITH EMPTY KEY.

" The file path. RLGRAP-FILENAME, which this parameter used to have, is
" CHAR 128, and the file dialog hands back a STRING. A path longer than 128
" characters - which a OneDrive or Teams synchronised folder reaches easily -
" was therefore cut off on the way into the parameter, taking the ".xlsx" at
" the end of it with it. The file then looked to the program like a file of
" some other type. 255 is the widest a screen field goes.
TYPES ty_path TYPE c LENGTH 255.

TYPES: tt_cell TYPE STANDARD TABLE OF string WITH EMPTY KEY.

TYPES: BEGIN OF ty_row,
         row   TYPE i,
         cells TYPE tt_cell,
       END OF ty_row,
       tt_row TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.

" The heading that belongs above each column this program reads. It is what
" lets a file be loaded whose columns have been moved, added or removed - and
" what lets the right tab be found whatever the tab is called.
TYPES: BEGIN OF ty_hdr,
         scen TYPE char2,
         col  TYPE i,
         hdr  TYPE char40,
       END OF ty_hdr,
       tt_hdr TYPE STANDARD TABLE OF ty_hdr WITH EMPTY KEY.

TYPES: BEGIN OF ty_msg,
         icon    TYPE icon_d,
         xlsrow  TYPE i,
         key1    TYPE char20,
         key2    TYPE char10,
         key3    TYPE char10,
         msgty   TYPE bapi_mtype,
         msgid   TYPE symsgid,
         msgno   TYPE symsgno,
         struc   TYPE char30,
         fldnm   TYPE char30,
         message TYPE bapi_msg,
       END OF ty_msg,
       tt_msg TYPE STANDARD TABLE OF ty_msg WITH EMPTY KEY.

" One column of one scenario's tab: where it sits, what it is headed, which
" part of the master record fills it on a download, and how the value is
" written. See LCL_MAP.
TYPES: BEGIN OF ty_col,
         scen TYPE char2,
         col  TYPE i,
         hdr  TYPE char60,
         node TYPE char1,
         fld  TYPE char30,
         fmt  TYPE char2,
       END OF ty_col,
       tt_col TYPE STANDARD TABLE OF ty_col WITH EMPTY KEY.

" A line of the download's own list. The upload's (TY_MSG) counts rows
" posted and failed, which a download has none of.
TYPES: BEGIN OF ty_dmsg,
         icon    TYPE icon_d,
         objkey  TYPE char20,
         message TYPE string,
       END OF ty_dmsg,
       tt_dmsg TYPE STANDARD TABLE OF ty_dmsg WITH EMPTY KEY.

" The task the extract interface expects on a read request. It is not the
" task of a change - the maintain interface takes I or U - it is what tells
" the extractor which record to assemble.
CONSTANTS gc_task_read TYPE cmd_ei_object_task VALUE 'M'.

" What R_3_USER holds for a mobile number. See the note where it is set.
CONSTANTS gc_mobile TYPE c LENGTH 1 VALUE '3'.

CONSTANTS:
  gc_i     TYPE cmd_ei_object_task VALUE 'I',   " insert
  gc_u     TYPE cmd_ei_object_task VALUE 'U',   " update
  gc_m     TYPE cmd_ei_object_task VALUE 'M',   " modify
  gc_d     TYPE cmd_ei_object_task VALUE 'D',   " delete
  gc_clear TYPE string             VALUE '#BLANK#'.

" Tab names in "Vendor LSMW with Template.xlsx"
CONSTANTS:
  gc_sh_create TYPE string VALUE 'Vendor creation for All CC',
  gc_sh_tds    TYPE string VALUE 'TDS upload',
  gc_sh_tan    TYPE string VALUE 'TAN details',
  gc_sh_bkey   TYPE string VALUE 'BANK Key creation',
  gc_sh_bank   TYPE string VALUE 'Bank details update',
  gc_sh_ext    TYPE string VALUE 'Vendor extension',
  gc_sh_cin    TYPE string VALUE 'CIN details',
  gc_sh_pfn    TYPE string VALUE 'Patner function',   " sic - customer spelling
  gc_sh_blk    TYPE string VALUE 'Block_Unblocked',
  " Not a tab of that workbook: the MDM team's own template "Template for
  " Missing address_contact details" (16.12.2026).
  gc_sh_adr    TYPE string VALUE 'Address update'.

" The selection screen's own function code, so a radio button click can be
" told apart from the user asking to run.
TABLES sscrfields.

" Data objects the SELECT-OPTIONS are built over, and the scenario the
" proposed download file name follows.
DATA: gv_bp      TYPE bu_partner,
      gv_lifnr   TYPE lifnr,
      gv_dl_scen TYPE char2,
      gv_dl_file TYPE ty_path.          " the name last proposed for a download

*----------------------------------------------------------------------*
* Selection screen
*----------------------------------------------------------------------*
SELECTION-SCREEN BEGIN OF BLOCK b0 WITH FRAME TITLE TEXT-006.
PARAMETERS: p_down RADIOBUTTON GROUP g0 USER-COMMAND md DEFAULT 'X',
            p_up   RADIOBUTTON GROUP g0.
SELECTION-SCREEN END OF BLOCK b0.

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE TEXT-001.
PARAMETERS:
  p_r1 RADIOBUTTON GROUP g1 USER-COMMAND rb DEFAULT 'X',  " Vendor / BP creation - all CC
  p_r2 RADIOBUTTON GROUP g1,              " Withholding tax / TDS
  p_r3 RADIOBUTTON GROUP g1,              " TAN exemption details
  p_r4 RADIOBUTTON GROUP g1,              " Bank key creation
  p_r5 RADIOBUTTON GROUP g1,              " Vendor bank details
  p_r6 RADIOBUTTON GROUP g1,              " Vendor extension
  p_r7 RADIOBUTTON GROUP g1,              " CIN details
  p_r8 RADIOBUTTON GROUP g1,              " Partner functions
  p_r9 RADIOBUTTON GROUP g1,              " Block / unblock
  p_r10 RADIOBUTTON GROUP g1.             " Address update (existing vendors)
SELECTION-SCREEN END OF BLOCK b1.

" Which vendors a download writes. Ignored on an upload.
SELECTION-SCREEN BEGIN OF BLOCK b4 WITH FRAME TITLE TEXT-004.
SELECT-OPTIONS: s_bp    FOR gv_bp    NO INTERVALS,
                s_lifnr FOR gv_lifnr NO INTERVALS.
PARAMETERS:     p_max   TYPE i DEFAULT 20.
SELECTION-SCREEN END OF BLOCK b4.

" What an upload run does with what it reads. Ignored on a download.
SELECTION-SCREEN BEGIN OF BLOCK b3 WITH FRAME TITLE TEXT-003.
PARAMETERS: p_test AS CHECKBOX DEFAULT 'X',   " simulate - nothing is posted
            p_stop AS CHECKBOX,               " stop at the first faulty row
            p_skip TYPE i DEFAULT 1.          " leading lines treated as heading
SELECTION-SCREEN END OF BLOCK b3.

" Not OBLIGATORY: a required field that is empty stops every radio button
" click with "Fill in all required entry fields". It is checked when the
" program is run instead.
SELECTION-SCREEN BEGIN OF BLOCK b2 WITH FRAME TITLE TEXT-002.
PARAMETERS: p_file  TYPE ty_path LOWER CASE,
            p_pc    RADIOBUTTON GROUP g2 DEFAULT 'X',   " file on the PC
            p_srv   RADIOBUTTON GROUP g2,               " file on the app server
            p_blank AS CHECKBOX.                        " download: headings only
SELECTION-SCREEN END OF BLOCK b2.

*----------------------------------------------------------------------*
* Exception
*----------------------------------------------------------------------*
CLASS lcx_upl DEFINITION INHERITING FROM cx_static_check FINAL.
  PUBLIC SECTION.
    DATA mv_text TYPE string.
    METHODS constructor IMPORTING iv_text TYPE string.
    METHODS get_text REDEFINITION.
ENDCLASS.

CLASS lcx_upl IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    mv_text = iv_text.
  ENDMETHOD.
  METHOD get_text.
    result = mv_text.
  ENDMETHOD.
ENDCLASS.

*----------------------------------------------------------------------*
* Utility
*----------------------------------------------------------------------*
CLASS lcl_util DEFINITION FINAL.
  PUBLIC SECTION.
    "! The character length of a field, or 0 when it has none. DESCRIBE
    "! FIELD ... IN CHARACTER MODE only takes a character-like operand: a
    "! packed field such as KNVV-ANTLF, an integer, or a STRING terminates
    "! the program with OBJECTS_NOT_CHAR, and a dynamically assigned field
    "! symbol can be any of those.
    CLASS-METHODS char_len
      IMPORTING iv_any    TYPE any
      RETURNING VALUE(rv) TYPE i.

    "! Write a component into DATA and raise the matching DATAX flag.
    "! Empty value  -> ignored, so untouched template columns stay untouched.
    "! gc_clear     -> clears the field (DATA = space, DATAX = 'X').
    CLASS-METHODS set
      IMPORTING iv_comp  TYPE string
                iv_value TYPE string
                iv_force TYPE abap_bool DEFAULT abap_false
      CHANGING  cs_data  TYPE any
                cs_datax TYPE any.

    CLASS-METHODS cell    IMPORTING is_row TYPE ty_row iv_col TYPE i RETURNING VALUE(rv) TYPE string.
    "! One bank detail of the BUSINESS PARTNER (BUT0BK). In S/4HANA a
    "! supplier's bank details come from its business partner: sent on the
    "! supplier (CVIS_EI_EXTERN-VENDOR-...-BANKDETAIL) they are ignored with
    "! CVI_EI 004 "Bank data is provided from the business partner".
    CLASS-METHODS bp_bank IMPORTING iv_task   TYPE clike
                                    iv_bkvid  TYPE bu_bkvid
                                    iv_banks  TYPE clike
                                    iv_bankl  TYPE clike
                                    iv_bankn  TYPE clike
                                    iv_koinh  TYPE clike OPTIONAL
                                    iv_bkont  TYPE clike OPTIONAL
                          RETURNING VALUE(rs) TYPE bus_ei_bupa_bankdetail.
    CLASS-METHODS to_date IMPORTING iv_in  TYPE string RETURNING VALUE(rv) TYPE d.
    CLASS-METHODS to_dec  IMPORTING iv_in  TYPE string RETURNING VALUE(rv) TYPE ty_dec.
    "! Generic ALPHA conversion for fields whose domain carries the exit.
    "! IV_LEN is the length of the field the value is going into. Without it
    "! nothing is padded - see the comment in the implementation.
    CLASS-METHODS alpha   IMPORTING iv_in     TYPE string
                                    iv_len    TYPE i DEFAULT 0
                          RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS lifnr   IMPORTING iv_in  TYPE string RETURNING VALUE(rv) TYPE lifnr.
    "! A language. The templates carry the two letter ISO code - EN, ES, NL -
    "! and SAP's own language key is one character, which is NOT the first
    "! letter of the ISO code: Spanish is ES but S, Swedish SV but V, Danish
    "! DA but K. Cutting the code to one character therefore files a Spanish
    "! address under English and a Swedish one under Spanish, without a word.
    "! Domain SPRAS carries conversion exit ISOLA for exactly this.
    "! An unknown code comes back empty so the caller can say so.
    CLASS-METHODS lang    IMPORTING iv_in  TYPE string RETURNING VALUE(rv) TYPE spras.
    CLASS-METHODS gl      IMPORTING iv_in  TYPE string RETURNING VALUE(rv) TYPE saknr.
    "! A one character flag written as a word. Excel turns a tick into TRUE
    "! and some files carry YES or 1, all of which would land in a CHAR 1
    "! field as its first letter - T, Y, 1 - none of which SAP reads as set.
    CLASS-METHODS flag      IMPORTING iv_in  TYPE clike RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS is_empty  IMPORTING is_row TYPE ty_row RETURNING VALUE(rv) TYPE abap_bool.
    "! TRUE for one of the customer template's own rows between the technical
    "! name line and the data - the field type row, the field length row, the
    "! mandatory/optional row, and the description and guideline rows. Only
    "! ever applied to the unbroken run of rows directly under the heading,
    "! so a data row further down is never touched by it.
    CLASS-METHODS header_matter
      IMPORTING is_row    TYPE ty_row
                iv_keycol TYPE i
      RETURNING VALUE(rv) TYPE abap_bool.
    "! TRUE for one of the template's own descriptive header lines
    "! (field type / length / mandatory / guideline / LSMW project ...).
    "! Central row filter. Data begins in row 2 on every tab; anything above
    "! that, blank rows, sample rows and leftover header lines are skipped.
    CLASS-METHODS skip_row  IMPORTING is_row TYPE ty_row RETURNING VALUE(rv) TYPE abap_bool.
    "! Heading text reduced to letters and digits in upper case, so that
    "! "Vendor  code", "vendor_code" and "VENDOR CODE" are one and the same.
    CLASS-METHODS squash    IMPORTING iv_in  TYPE clike RETURNING VALUE(rv) TYPE string.

    " ---- for the download ------------------------------------------------
    " IV_FMT is the conversion the upload applies on the way in:
    "   DT date   NM whole number   AL / GL leading zeros   TT title key
    CLASS-METHODS text
      IMPORTING iv_value  TYPE any
                iv_fmt    TYPE clike DEFAULT ''
      RETURNING VALUE(rv) TYPE string.

    CLASS-METHODS xml_escape
      IMPORTING iv_in     TYPE string
      RETURNING VALUE(rv) TYPE string.

    " 1 -> A, 27 -> AA, as the spreadsheet format wants it.
    CLASS-METHODS col_letter
      IMPORTING iv_col    TYPE i
      RETURNING VALUE(rv) TYPE string.
ENDCLASS.

CLASS lcl_util IMPLEMENTATION.

  METHOD char_len.
    rv = 0.
    DATA(lv_kind) = cl_abap_typedescr=>describe_by_data( iv_any )->type_kind.
    IF lv_kind = cl_abap_typedescr=>typekind_char
    OR lv_kind = cl_abap_typedescr=>typekind_num
    OR lv_kind = cl_abap_typedescr=>typekind_date
    OR lv_kind = cl_abap_typedescr=>typekind_time.
      DESCRIBE FIELD iv_any LENGTH rv IN CHARACTER MODE.
    ENDIF.
  ENDMETHOD.

  METHOD set.
    FIELD-SYMBOLS: <lv_d> TYPE any, <lv_x> TYPE any.

    DATA(lv_comp) = to_upper( iv_comp ).
    ASSIGN COMPONENT lv_comp OF STRUCTURE cs_data TO <lv_d>.
    IF sy-subrc <> 0.
      RETURN.                                    " field not present in this release
    ENDIF.

    IF iv_value IS INITIAL AND iv_force = abap_false.
      RETURN.                                    " column not supplied
    ENDIF.

    IF iv_value = gc_clear.
      CLEAR <lv_d>.
    ELSE.
      " A word in a one character field is a flag written out in full.
      DATA(lv_w) = char_len( <lv_d> ).
      DATA(lv_v) = iv_value.        " already a string - no CONV needed
      IF lv_w = 1 AND strlen( condense( lv_v ) ) > 1.
        lv_v = flag( lv_v ).
      ENDIF.
      TRY.
          <lv_d> = lv_v.
        CATCH cx_sy_conversion_error.
          RETURN.
      ENDTRY.
    ENDIF.

    ASSIGN COMPONENT lv_comp OF STRUCTURE cs_datax TO <lv_x>.
    IF sy-subrc = 0.
      <lv_x> = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD bp_bank.
    rs-task     = iv_task.
    rs-data_key = iv_bkvid.
    set( EXPORTING iv_comp = 'BANK_CTRY'     iv_value = to_upper( condense( CONV string( iv_banks ) ) )
         CHANGING  cs_data = rs-data cs_datax = rs-datax ).
    set( EXPORTING iv_comp = 'BANK_KEY'      iv_value = to_upper( condense( CONV string( iv_bankl ) ) )
         CHANGING  cs_data = rs-data cs_datax = rs-datax ).
    set( EXPORTING iv_comp = 'BANK_ACCT'     iv_value = condense( CONV string( iv_bankn ) )
         CHANGING  cs_data = rs-data cs_datax = rs-datax ).
    set( EXPORTING iv_comp = 'ACCOUNTHOLDER' iv_value = condense( CONV string( iv_koinh ) )
         CHANGING  cs_data = rs-data cs_datax = rs-datax ).
    set( EXPORTING iv_comp = 'CTRL_KEY'      iv_value = condense( CONV string( iv_bkont ) )
         CHANGING  cs_data = rs-data cs_datax = rs-datax ).
  ENDMETHOD.

  METHOD cell.
    CLEAR rv.
    IF iv_col < 1.
      RETURN.
    ENDIF.
    READ TABLE is_row-cells INTO rv INDEX iv_col.
    IF sy-subrc <> 0.
      CLEAR rv.
    ENDIF.
    rv = condense( rv ).
  ENDMETHOD.

  METHOD to_date.
    DATA(lv) = condense( iv_in ).
    IF lv IS INITIAL.
      RETURN.
    ENDIF.

    " Excel hands a date over in whatever shape the cell had: with a time
    " behind it, with slashes or dashes, the year in front, or - when the
    " cell was a real date and the format was lost - as its serial number.
    IF lv CS ` `.
      " Excel hands a date over with the time behind it. Only the date is
      " wanted; SPLIT needed somewhere to put the rest, and that somewhere
      " was a variable nothing ever read.
      lv = substring_before( val = lv sub = ` ` ).
    ENDIF.
    REPLACE ALL OCCURRENCES OF '/' IN lv WITH '.'.
    REPLACE ALL OCCURRENCES OF '-' IN lv WITH '.'.

    IF lv CS '.'.
      SPLIT lv AT '.' INTO DATA(lv_1) DATA(lv_2) DATA(lv_3).
      IF lv_1 IS INITIAL OR lv_2 IS INITIAL OR lv_3 IS INITIAL
         OR lv_1 CN '0123456789' OR lv_2 CN '0123456789' OR lv_3 CN '0123456789'.
        RETURN.
      ENDIF.

      DATA: lv_d TYPE string,
            lv_m TYPE string,
            lv_y TYPE string.
      IF strlen( lv_1 ) = 4.
        lv_y = lv_1. lv_m = lv_2. lv_d = lv_3.        " 2026-12-31
      ELSEIF CONV i( lv_1 ) > 12 OR CONV i( lv_2 ) <= 12.
        lv_d = lv_1. lv_m = lv_2. lv_y = lv_3.        " 31.12.2026
      ELSE.
        lv_m = lv_1. lv_d = lv_2. lv_y = lv_3.        " 12/31/2026
      ENDIF.
      IF strlen( lv_y ) = 2.
        " Two-digit years in these templates are always this century.
        lv_y = |20{ lv_y }|.
      ENDIF.
      IF strlen( lv_y ) <> 4.
        RETURN.
      ENDIF.
      rv = |{ lv_y }{ lv_m ALPHA = IN WIDTH = 2 }{ lv_d ALPHA = IN WIDTH = 2 }|.

    ELSEIF strlen( lv ) = 8 AND lv CO '0123456789'.
      rv = lv.

    ELSEIF strlen( lv ) BETWEEN 4 AND 6 AND lv CO '0123456789'.
      " A spreadsheet serial: day 1 is 01.01.1900, and the sheet counts a
      " 29.02.1900 that never existed, which is why the epoch is the 30th
      " of December 1899. Only a sensible range is taken.
      DATA(lv_ser) = CONV i( lv ).
      IF lv_ser >= 20000 AND lv_ser <= 80000.
        DATA lv_base TYPE d VALUE '18991230'.
        DATA lv_dat  TYPE d.
        lv_dat = lv_base + lv_ser.
        rv = lv_dat.
      ENDIF.
    ENDIF.

    " Guard against 20260231 and friends: a real date survives a round trip
    " through a date field, an invalid one does not.
    IF rv IS NOT INITIAL.
      DATA lv_chk TYPE d.
      DATA lv_days TYPE i.
      lv_chk = rv.
      lv_days = lv_chk - 1.
      lv_chk = lv_days + 1.
      IF lv_chk <> rv.
        CLEAR rv.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD to_dec.
    DATA(lv) = condense( iv_in ).
    IF lv IS INITIAL.
      RETURN.
    ENDIF.
    CONDENSE lv NO-GAPS.

    " A trailing minus is how SAP writes a negative number, and Excel hands
    " it over that way too.
    DATA(lv_neg) = abap_false.
    IF substring( val = lv off = strlen( lv ) - 1 len = 1 ) = '-'.
      lv_neg = abap_true.
      lv = substring( val = lv len = strlen( lv ) - 1 ).
    ENDIF.

    " Which separator is the decimal one: the LAST of the two. 500,000.00
    " and 500.000,00 are the same number written in two conventions, and
    " taking the comma out of both would turn the second into 500.00.
    DATA(lv_dot) = 0.
    DATA(lv_com) = 0.
    FIND ALL OCCURRENCES OF '.' IN lv MATCH COUNT DATA(lv_ndot).
    FIND ALL OCCURRENCES OF ',' IN lv MATCH COUNT DATA(lv_ncom).
    IF lv_ndot > 0.
      FIND ALL OCCURRENCES OF '.' IN lv RESULTS DATA(lt_dot).
      lv_dot = lt_dot[ lines( lt_dot ) ]-offset + 1.
    ENDIF.
    IF lv_ncom > 0.
      FIND ALL OCCURRENCES OF ',' IN lv RESULTS DATA(lt_com).
      lv_com = lt_com[ lines( lt_com ) ]-offset + 1.
    ENDIF.

    IF lv_dot > 0 AND lv_com > 0.
      IF lv_com > lv_dot.
        REPLACE ALL OCCURRENCES OF '.' IN lv WITH ``.
        REPLACE ALL OCCURRENCES OF ',' IN lv WITH '.'.
      ELSE.
        REPLACE ALL OCCURRENCES OF ',' IN lv WITH ``.
      ENDIF.
    ELSEIF lv_ncom = 1.
      " One comma and only two digits behind it is a decimal comma;
      " anything else is a thousands separator.
      IF strlen( lv ) - lv_com = 2.
        REPLACE ALL OCCURRENCES OF ',' IN lv WITH '.'.
      ELSE.
        REPLACE ALL OCCURRENCES OF ',' IN lv WITH ``.
      ENDIF.
    ELSEIF lv_ncom > 1.
      REPLACE ALL OCCURRENCES OF ',' IN lv WITH ``.
    ENDIF.

    TRY.
        rv = lv.
      CATCH cx_sy_conversion_error.
        " The superclass, so an overflow is caught as well as a value that
        " is not a number at all.
        CLEAR rv.
        RETURN.
    ENDTRY.
    IF lv_neg = abap_true.
      rv = rv * -1.
    ENDIF.
  ENDMETHOD.

  METHOD lang.
    CLEAR rv.
    DATA(lv) = to_upper( condense( iv_in ) ).
    IF lv IS INITIAL.
      RETURN.
    ENDIF.

    " One character is already the internal key - a file downloaded from
    " this system carries it that way.
    IF strlen( lv ) = 1.
      rv = lv.
      RETURN.
    ENDIF.

    DATA lv_out TYPE spras.
    CALL FUNCTION 'CONVERSION_EXIT_ISOLA_INPUT'
      EXPORTING  input            = lv
      IMPORTING  output           = lv_out
      EXCEPTIONS unknown_language = 1
                 OTHERS           = 2.
    IF sy-subrc = 0.
      rv = lv_out.
    ENDIF.
  ENDMETHOD.

  METHOD alpha.
    " Leading-zero conversion, done here rather than through
    " CONVERSION_EXIT_ALPHA_INPUT.
    "
    " That function module pads to the length of its OUTPUT parameter. This
    " method used to hand it a STRING, which has no fixed length, so it had
    " nothing to pad to and the zeros were never added: a reconciliation
    " account keyed as 1120001 stayed 1120001 instead of becoming
    " 0001120001, and every SKB1 lookup missed.
    "
    " Padding to IV_LEN here removes the dependency on that behaviour.
    " Only purely numeric values are padded, which is what ALPHA does.
    CLEAR rv.
    rv = condense( iv_in ).
    IF rv IS INITIAL.
      RETURN.
    ENDIF.
    IF iv_len > 0 AND rv CO '0123456789' AND strlen( rv ) < iv_len.
      rv = repeat( val = '0' occ = iv_len - strlen( rv ) ) && rv.
    ENDIF.
  ENDMETHOD.

  METHOD lifnr.
    " LFA1-LIFNR, WYT3-LIFN2 and VMDS_EI_FUNCTIONS_DATA-PARTNER (domain KTONR)
    " all carry the ALPHA exit.
    CLEAR rv.
    DATA(lv) = to_upper( condense( iv_in ) ).
    IF lv IS INITIAL.
      RETURN.
    ENDIF.
    rv = alpha( iv_in = lv iv_len = 10 ).
  ENDMETHOD.

  METHOD gl.
    " AKONT / SAKNR - domain SAKNR carries the ALPHA exit, and SAKNR is
    " CHAR 10, so 1120001 has to become 0001120001.
    CLEAR rv.
    DATA(lv) = condense( iv_in ).
    IF lv IS INITIAL.
      RETURN.
    ENDIF.
    rv = alpha( iv_in = lv iv_len = 10 ).
  ENDMETHOD.


  METHOD is_empty.
    rv = abap_true.
    LOOP AT is_row-cells INTO DATA(lv).
      IF lv IS NOT INITIAL.
        rv = abap_false.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD header_matter.
    rv = abap_false.

    " Column 1 of these tabs is a label - "Field Type", "Field Length",
    " "Guideline ->" - except where it carries the key itself, so it is
    " weighed both ways: a row counts if every cell matches, or if every
    " cell but the first does.
    DATA: lv_all TYPE i, lv_type TYPE i, lv_dig TYPE i, lv_mo TYPE i,
          lv_c1t TYPE abap_bool, lv_c1d TYPE abap_bool, lv_c1m TYPE abap_bool,
          lv_long TYPE abap_bool.
    " X is deliberately NOT a type letter here. It is the commonest cell
    " value in these files, and a row whose only filled cells are flags -
    " the CIN tab's "address view" rows are exactly that - would otherwise
    " be read as the field type row and thrown away.
    CONSTANTS lc_types TYPE string
      VALUE ',C,N,D,T,P,I,F,CHAR,NUMC,DATS,TIMS,CURR,DEC,QUAN,UNIT,CUKY,LANG,RAW,'.

    LOOP AT is_row-cells INTO DATA(lv_cell).
      DATA(lv_ix) = sy-tabix.
      DATA(lv_v)  = to_upper( condense( lv_cell ) ).
      IF lv_v IS INITIAL.
        CONTINUE.
      ENDIF.
      lv_all = lv_all + 1.
      DATA(lv_is_type) = xsdbool( lc_types CS |,{ lv_v },| ).
      DATA(lv_is_dig)  = xsdbool( lv_v CO '0123456789' ).
      DATA(lv_is_mo)   = xsdbool( lv_v = 'M' OR lv_v = 'O' OR lv_v = 'M/O' ).
      IF lv_is_type = abap_true. lv_type = lv_type + 1. ENDIF.
      IF lv_is_dig  = abap_true.
        lv_dig = lv_dig + 1.
        " A DDIC length is at most three digits. A company code is four and
        " a vendor number more, so a row of real keys is never mistaken for
        " the field length row.
        IF strlen( lv_v ) > 3.
          lv_long = abap_true.
        ENDIF.
      ENDIF.
      IF lv_is_mo = abap_true. lv_mo = lv_mo + 1. ENDIF.
      IF lv_ix = 1.
        lv_c1t = lv_is_type.
        lv_c1d = lv_is_dig.
        lv_c1m = lv_is_mo.
      ENDIF.
    ENDLOOP.

    IF lv_all < 2.
      RETURN.
    ENDIF.

    " How many cells a row is allowed to have that do not match. One is the
    " label in column 1. The Bank key tab needs a second: every one of its
    " header rows carries prose in the last column - "Swift Code" where the
    " others say Char, "Optional" where they say O - so a row there never
    " matches outright. Two stragglers are only allowed on a row wide enough
    " for them to be stragglers.
    DATA(lv_slack) = COND i( WHEN lv_all >= 4 THEN 2 ELSE 1 ).

    " the field type row
    IF lv_type >= lv_all - lv_slack AND lv_type > 0
       AND ( lv_c1t = abap_true OR lv_type < lv_all ).
      rv = abap_true.
      RETURN.
    ENDIF.
    " the field length row
    IF lv_long = abap_false AND lv_dig > 0 AND lv_dig >= lv_all - lv_slack.
      rv = abap_true.
      RETURN.
    ENDIF.
    " the mandatory/optional row
    IF lv_mo > 0 AND lv_mo >= lv_all - lv_slack.
      rv = abap_true.
      RETURN.
    ENDIF.

    " the description and guideline rows. No key in any of these templates
    " can hold a space, so a key cell that has one is prose, not a key.
    DATA(lv_key) = condense( cell( is_row = is_row iv_col = iv_keycol ) ).
    IF lv_key IS NOT INITIAL AND lv_key CS ` `.
      rv = abap_true.
    ENDIF.
  ENDMETHOD.


  METHOD flag.
    DATA(lv) = to_upper( condense( CONV string( iv_in ) ) ).
    rv = lv.
    IF strlen( lv ) <= 1.
      RETURN.
    ENDIF.
    CASE lv.
      WHEN 'TRUE' OR 'YES' OR 'JA' OR 'Y' OR 'J' OR '1' OR 'SET' OR 'CHECKED'.
        rv = 'X'.
      WHEN 'FALSE' OR 'NO' OR 'NEIN' OR 'N' OR '0' OR 'UNCHECKED'.
        CLEAR rv.
    ENDCASE.
  ENDMETHOD.

  METHOD squash.
    rv = to_upper( CONV string( iv_in ) ).
    REPLACE ALL OCCURRENCES OF PCRE '[^A-Z0-9]' IN rv WITH ''.
    " The key is kept in a 40 character field, so a longer heading has to be
    " cut to the same length here - otherwise the file's key is 41 characters
    " long, the map's is 40, and a column with a long heading could never
    " match. "Key for sorting according to assignment numbers" is one.
    IF strlen( rv ) > 40.
      rv = rv(40).
    ENDIF.
  ENDMETHOD.

  METHOD skip_row.
    " Which rows are data is decided by POSITION alone - the heading rows
    " are dropped by the reader according to P_SKIP. Nothing in the row's
    " content causes it to be skipped.
    "
    " Column A of these templates is a label column carrying "Field Tech
    " name", "Sample data" and so on. It used to be read as a marker, which
    " meant a file copied from the sample tab and edited - the way people
    " actually work - loaded nothing at all. It is ignored entirely now.
    rv = is_empty( is_row ).
  ENDMETHOD.

  METHOD text.
    FIELD-SYMBOLS <lv> TYPE any.
    ASSIGN iv_value TO <lv>.
    IF <lv> IS NOT ASSIGNED OR <lv> IS INITIAL.
      RETURN.
    ENDIF.

    DATA(lv_kind) = cl_abap_typedescr=>describe_by_data( <lv> )->type_kind.

    " A column name can land on a table or a structure inside the master
    " data - there is no text for those, and assigning one to a string
    " would terminate the program.
    IF lv_kind = cl_abap_typedescr=>typekind_table
    OR lv_kind = cl_abap_typedescr=>typekind_struct1
    OR lv_kind = cl_abap_typedescr=>typekind_struct2
    OR lv_kind = cl_abap_typedescr=>typekind_oref
    OR lv_kind = cl_abap_typedescr=>typekind_dref.
      RETURN.
    ENDIF.

    IF lv_kind = cl_abap_typedescr=>typekind_date.
      DATA lv_d TYPE d.
      lv_d = <lv>.
      IF lv_d IS INITIAL.
        RETURN.
      ENDIF.
      rv = |{ lv_d+6(2) }.{ lv_d+4(2) }.{ lv_d(4) }|.
      RETURN.
    ENDIF.

    IF lv_kind = cl_abap_typedescr=>typekind_packed
    OR lv_kind = cl_abap_typedescr=>typekind_float
    OR lv_kind = cl_abap_typedescr=>typekind_int
    OR lv_kind = cl_abap_typedescr=>typekind_int1
    OR lv_kind = cl_abap_typedescr=>typekind_int2.
      DATA lv_p TYPE p LENGTH 16 DECIMALS 4.
      lv_p = <lv>.
      rv = |{ lv_p NUMBER = RAW }|.
      rv = condense( rv ).
      " trailing zeros after the point say nothing on a template
      IF rv CS '.'.
        WHILE substring( val = rv off = strlen( rv ) - 1 len = 1 ) = '0'.
          rv = substring( val = rv len = strlen( rv ) - 1 ).
        ENDWHILE.
        IF substring( val = rv off = strlen( rv ) - 1 len = 1 ) = '.'.
          rv = substring( val = rv len = strlen( rv ) - 1 ).
        ENDIF.
      ENDIF.
      RETURN.
    ENDIF.

    " Everything else is character-like: a plain assignment converts it.
    DATA lv_c TYPE string.
    lv_c = <lv>.
    rv   = condense( lv_c ).

    " Leading zeros come off: the upload puts them back, and a
    " file full of 0000147341 is harder to read and to edit.
    IF ( iv_fmt = 'AL' OR iv_fmt = 'GL' ) AND rv CO '0123456789'.
      SHIFT rv LEFT DELETING LEADING '0'.
    ENDIF.
  ENDMETHOD.

  METHOD xml_escape.
    rv = iv_in.
    REPLACE ALL OCCURRENCES OF '&'  IN rv WITH '&amp;'.
    REPLACE ALL OCCURRENCES OF '<'  IN rv WITH '&lt;'.
    REPLACE ALL OCCURRENCES OF '>'  IN rv WITH '&gt;'.
    REPLACE ALL OCCURRENCES OF '"'  IN rv WITH '&quot;'.
    REPLACE ALL OCCURRENCES OF `'`  IN rv WITH '&apos;'.
    " Tabs and line breaks inside a cell would break the sheet.
    REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf   IN rv WITH ` `.
    REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>newline IN rv WITH ` `.
    REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>horizontal_tab IN rv WITH ` `.
  ENDMETHOD.

  METHOD col_letter.
    DATA lv_n TYPE i.
    DATA lv_r TYPE i.
    lv_n = iv_col.
    WHILE lv_n > 0.
      lv_r = ( lv_n - 1 ) MOD 26.
      rv   = |{ sy-abcde+lv_r(1) }{ rv }|.
      lv_n = ( lv_n - 1 ) DIV 26.
    ENDWHILE.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* LCL_MAP - the columns of each scenario's tab, in both directions
*   The download writes its heading line from HDR and fills each column
*   from the node and field named here. The upload finds its tab and its
*   columns by the same headings (LCL_HDR takes them from here), so a
*   downloaded file and the upload cannot disagree about what a column is
*   called. What the upload WRITES from a column is its handler's business:
*   each of the nine has rules of its own - merging bank details with the
*   ones already held, checking a company code exists before its tax data
*   - that a column map cannot express.
*----------------------------------------------------------------------*
CLASS lcl_map DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS for   IMPORTING iv_scen   TYPE char2
                        RETURNING VALUE(rt) TYPE tt_col.
    CLASS-METHODS sheet IMPORTING iv_scen   TYPE char2
                        RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS name  IMPORTING iv_scen   TYPE char2
                        RETURNING VALUE(rv) TYPE string.
  PRIVATE SECTION.
    CLASS-DATA mt TYPE tt_col.
    CLASS-METHODS build RETURNING VALUE(rt) TYPE tt_col.
ENDCLASS.

CLASS lcl_map IMPLEMENTATION.

  METHOD for.
    IF mt IS INITIAL.
      mt = build( ).
    ENDIF.
    rt = VALUE #( FOR ls IN mt WHERE ( scen = iv_scen ) ( ls ) ).
    SORT rt BY col.
  ENDMETHOD.

  METHOD sheet.
    " The tab names of the vendor workbook, the same ones the handlers give.
    rv = SWITCH string( iv_scen
           WHEN 'R1' THEN gc_sh_create
           WHEN 'R2' THEN gc_sh_tds
           WHEN 'R3' THEN gc_sh_tan
           WHEN 'R4' THEN gc_sh_bkey
           WHEN 'R5' THEN gc_sh_bank
           WHEN 'R6' THEN gc_sh_ext
           WHEN 'R7' THEN gc_sh_cin
           WHEN 'R8' THEN gc_sh_pfn
           WHEN 'R9' THEN gc_sh_blk
           WHEN 'RA' THEN gc_sh_adr
           ELSE           'Sheet1' ).
  ENDMETHOD.

  METHOD name.
    rv = |{ sheet( iv_scen ) }_sample|.
    " Backquotes, not quotes: a text field literal drops its trailing
    " blanks, so ' ' is an empty search pattern and REPLACE terminates with
    " CX_SY_REPLACE_INFINITE_LOOP.
    REPLACE ALL OCCURRENCES OF ` ` IN rv WITH `_`.
  ENDMETHOD.

  METHOD build.
    " V1 - Vendor creation for All CC (64 columns)
    APPEND LINES OF VALUE tt_col(
      ( scen = 'R1' col = 1    hdr = 'Field Tech name' node = '-' fld = '' fmt = '' )
      ( scen = 'R1' col = 2    hdr = 'LIFNR' node = 'K' fld = 'LIFNR' fmt = 'AL' )
      ( scen = 'R1' col = 3    hdr = 'BUKRS' node = 'K' fld = 'BUKRS' fmt = '' )
      ( scen = 'R1' col = 4    hdr = 'EKORG' node = 'K' fld = 'EKORG' fmt = '' )
      ( scen = 'R1' col = 5    hdr = 'KTOKK' node = 'V' fld = 'KTOKK' fmt = '' )
      ( scen = 'R1' col = 6    hdr = 'TITLE_MEDI' node = 'A' fld = 'TITLE' fmt = 'TT' )
      ( scen = 'R1' col = 7    hdr = 'NAME1' node = 'A' fld = 'NAME' fmt = '' )
      ( scen = 'R1' col = 8    hdr = 'NAME2' node = 'A' fld = 'NAME_2' fmt = '' )
      ( scen = 'R1' col = 9    hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' )
      ( scen = 'R1' col = 10   hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' )
      ( scen = 'R1' col = 11   hdr = 'SORT1' node = 'A' fld = 'SORT1' fmt = '' )
      ( scen = 'R1' col = 12   hdr = 'SORT2' node = 'A' fld = 'SORT2' fmt = '' )
      ( scen = 'R1' col = 13   hdr = 'STR_SUPPL1' node = 'A' fld = 'STR_SUPPL1' fmt = '' )
      ( scen = 'R1' col = 14   hdr = 'STR_SUPPL2' node = 'A' fld = 'STR_SUPPL2' fmt = '' )
      ( scen = 'R1' col = 15   hdr = 'STREET' node = 'A' fld = 'STREET' fmt = '' )
      ( scen = 'R1' col = 16   hdr = 'STR_SUPPL3' node = 'A' fld = 'STR_SUPPL3' fmt = '' )
      ( scen = 'R1' col = 17   hdr = 'CITY2' node = 'A' fld = 'DISTRICT' fmt = '' )
      ( scen = 'R1' col = 18   hdr = 'POST_CODE1' node = 'A' fld = 'POSTL_COD1' fmt = '' )
      ( scen = 'R1' col = 19   hdr = 'CITY1' node = 'A' fld = 'CITY' fmt = '' )
      ( scen = 'R1' col = 20   hdr = 'COUNTRY' node = 'A' fld = 'COUNTRY' fmt = '' )
      ( scen = 'R1' col = 21   hdr = 'REGION' node = 'A' fld = 'REGION' fmt = '' )
      ( scen = 'R1' col = 22   hdr = 'LANGU' node = 'A' fld = 'LANGU' fmt = '' )
      ( scen = 'R1' col = 23   hdr = 'TEL_NUMBER' node = 'M' fld = 'TEL' fmt = '' )
      ( scen = 'R1' col = 24   hdr = 'TEL_EXTENS' node = 'M' fld = 'TELX' fmt = '' )
      ( scen = 'R1' col = 25   hdr = 'TEL_NUMBER2' node = 'M' fld = 'TEL2' fmt = '' )
      ( scen = 'R1' col = 26   hdr = 'TEL_EXTENS2' node = 'M' fld = 'TELX2' fmt = '' )
      ( scen = 'R1' col = 27   hdr = 'MOB_NUMBER' node = 'M' fld = 'MOB' fmt = '' )
      ( scen = 'R1' col = 28   hdr = 'MOB_NUMBER2' node = 'M' fld = 'MOB2' fmt = '' )
      ( scen = 'R1' col = 29   hdr = 'FAX_NUMBER' node = 'M' fld = 'FAX' fmt = '' )
      ( scen = 'R1' col = 30   hdr = 'SMTP_ADDR' node = 'M' fld = 'SMT' fmt = '' )
      ( scen = 'R1' col = 31   hdr = 'SMTP_ADDR2' node = 'M' fld = 'SMT2' fmt = '' )
      ( scen = 'R1' col = 32   hdr = 'KUNNR' node = 'V' fld = 'KUNNR' fmt = 'AL' )
      ( scen = 'R1' col = 33   hdr = 'VBUND' node = 'V' fld = 'VBUND' fmt = 'AL' )
      ( scen = 'R1' col = 34   hdr = 'KONZS' node = 'V' fld = 'KONZS' fmt = '' )
      ( scen = 'R1' col = 35   hdr = 'STCD3' node = 'V' fld = 'STCD3' fmt = '' )
      ( scen = 'R1' col = 36   hdr = 'STCD5' node = 'V' fld = 'STCD5' fmt = '' )
      ( scen = 'R1' col = 37   hdr = 'STCEG' node = 'V' fld = 'STCEG' fmt = '' )
      ( scen = 'R1' col = 38   hdr = 'J_1KFTBUS' node = 'V' fld = 'J_1KFTBUS' fmt = '' )
      ( scen = 'R1' col = 39   hdr = 'STENR' node = 'V' fld = 'STENR' fmt = '' )
      ( scen = 'R1' col = 40   hdr = 'IND_SECTOR' node = 'I' fld = 'IND_SECTOR' fmt = '' )
      ( scen = 'R1' col = 41   hdr = 'BANKS_01' node = 'N' fld = 'BANKS#1' fmt = '' )
      ( scen = 'R1' col = 42   hdr = 'BANKL_01' node = 'N' fld = 'BANKL#1' fmt = '' )
      ( scen = 'R1' col = 43   hdr = 'BANKN_01' node = 'N' fld = 'BANKN#1' fmt = '' )
      ( scen = 'R1' col = 44   hdr = 'KOINH_01' node = 'N' fld = 'KOINH#1' fmt = '' )
      ( scen = 'R1' col = 45   hdr = 'BKONT' node = 'N' fld = 'BKONT#1' fmt = '' )
      ( scen = 'R1' col = 46   hdr = 'IBAN' node = 'N' fld = 'IBAN#1' fmt = '' )
      ( scen = 'R1' col = 47   hdr = 'AKONT' node = 'B' fld = 'AKONT' fmt = 'GL' )
      ( scen = 'R1' col = 48   hdr = 'FDGRV' node = 'B' fld = 'FDGRV' fmt = '' )
      ( scen = 'R1' col = 49   hdr = 'ALTKN' node = 'B' fld = 'ALTKN' fmt = '' )
      ( scen = 'R1' col = 50   hdr = 'ZTERM company code' node = 'B' fld = 'ZTERM' fmt = '' )
      ( scen = 'R1' col = 51   hdr = 'REPRF' node = 'B' fld = 'REPRF' fmt = '' )
      ( scen = 'R1' col = 52   hdr = 'ZWELS' node = 'B' fld = 'ZWELS' fmt = '' )
      ( scen = 'R1' col = 53   hdr = 'ZAHLS' node = 'B' fld = 'ZAHLS' fmt = '' )
      ( scen = 'R1' col = 54   hdr = 'HBKID' node = 'B' fld = 'HBKID' fmt = '' )
      ( scen = 'R1' col = 55   hdr = 'VEN_CLASS' node = 'V' fld = 'VEN_CLASS' fmt = '' )
      ( scen = 'R1' col = 56   hdr = 'J_1ISSIST' node = 'V' fld = 'J_1ISSIST' fmt = '' )
      ( scen = 'R1' col = 57   hdr = 'J_1IPANNO' node = 'V' fld = 'J_1IPANNO' fmt = '' )
      ( scen = 'R1' col = 58   hdr = 'QLAND' node = 'B' fld = 'QLAND' fmt = '' )
      ( scen = 'R1' col = 59   hdr = 'WITHT' node = 'W' fld = 'WITHT#1' fmt = '' )
      ( scen = 'R1' col = 60   hdr = 'WT_WITHCD' node = 'W' fld = 'WT_WITHCD#1' fmt = '' )
      ( scen = 'R1' col = 61   hdr = 'WAERS' node = 'P' fld = 'WAERS' fmt = '' )
      ( scen = 'R1' col = 62   hdr = 'ZTERM purch. org' node = 'P' fld = 'ZTERM' fmt = '' )
      ( scen = 'R1' col = 63   hdr = 'KALSK' node = 'P' fld = 'KALSK' fmt = '' )
      ( scen = 'R1' col = 64   hdr = 'WEBRE' node = 'P' fld = 'WEBRE' fmt = '' )
      ( scen = 'R1' col = 65   hdr = 'INCO1' node = 'P' fld = 'INCO1' fmt = '' )
      ( scen = 'R1' col = 66   hdr = 'INCO2' node = 'P' fld = 'INCO2' fmt = '' )
    ) TO rt.

    " V2 - TDS upload (64 columns)
    APPEND LINES OF VALUE tt_col(
      ( scen = 'R2' col = 2    hdr = 'LIFNR' node = 'K' fld = 'LIFNR' fmt = 'AL' )
      ( scen = 'R2' col = 3    hdr = 'BUKRS' node = 'K' fld = 'BUKRS' fmt = '' )
      ( scen = 'R2' col = 4    hdr = 'D0610' node = '-' fld = '' fmt = '' )
      ( scen = 'R2' col = 5    hdr = 'QLAND' node = 'B' fld = 'QLAND' fmt = '' )
      ( scen = 'R2' col = 6    hdr = 'WITHT_01' node = 'W' fld = 'WITHT#1' fmt = '' )
      ( scen = 'R2' col = 7    hdr = 'WITHT_02' node = 'W' fld = 'WITHT#2' fmt = '' )
      ( scen = 'R2' col = 8    hdr = 'WITHT_03' node = 'W' fld = 'WITHT#3' fmt = '' )
      ( scen = 'R2' col = 9    hdr = 'WITHT_04' node = 'W' fld = 'WITHT#4' fmt = '' )
      ( scen = 'R2' col = 10   hdr = 'WITHT_05' node = 'W' fld = 'WITHT#5' fmt = '' )
      ( scen = 'R2' col = 11   hdr = 'WITHT_06' node = 'W' fld = 'WITHT#6' fmt = '' )
      ( scen = 'R2' col = 12   hdr = 'WT_WITHCD_01' node = 'W' fld = 'WT_WITHCD#1' fmt = '' )
      ( scen = 'R2' col = 13   hdr = 'WT_WITHCD_02' node = 'W' fld = 'WT_WITHCD#2' fmt = '' )
      ( scen = 'R2' col = 14   hdr = 'WT_WITHCD_03' node = 'W' fld = 'WT_WITHCD#3' fmt = '' )
      ( scen = 'R2' col = 15   hdr = 'WT_WITHCD_04' node = 'W' fld = 'WT_WITHCD#4' fmt = '' )
      ( scen = 'R2' col = 16   hdr = 'WT_WITHCD_05' node = 'W' fld = 'WT_WITHCD#5' fmt = '' )
      ( scen = 'R2' col = 17   hdr = 'WT_WITHCD_06' node = 'W' fld = 'WT_WITHCD#6' fmt = '' )
      ( scen = 'R2' col = 18   hdr = 'WT_SUBJCT_01' node = 'W' fld = 'WT_SUBJCT#1' fmt = '' )
      ( scen = 'R2' col = 19   hdr = 'WT_SUBJCT_02' node = 'W' fld = 'WT_SUBJCT#2' fmt = '' )
      ( scen = 'R2' col = 20   hdr = 'WT_SUBJCT_03' node = 'W' fld = 'WT_SUBJCT#3' fmt = '' )
      ( scen = 'R2' col = 21   hdr = 'WT_SUBJCT_04' node = 'W' fld = 'WT_SUBJCT#4' fmt = '' )
      ( scen = 'R2' col = 22   hdr = 'WT_SUBJCT_05' node = 'W' fld = 'WT_SUBJCT#5' fmt = '' )
      ( scen = 'R2' col = 23   hdr = 'WT_SUBJCT_06' node = 'W' fld = 'WT_SUBJCT#6' fmt = '' )
      ( scen = 'R2' col = 24   hdr = 'QSREC_01' node = 'W' fld = 'QSREC#1' fmt = '' )
      ( scen = 'R2' col = 25   hdr = 'QSREC_02' node = 'W' fld = 'QSREC#2' fmt = '' )
      ( scen = 'R2' col = 26   hdr = 'QSREC_03' node = 'W' fld = 'QSREC#3' fmt = '' )
      ( scen = 'R2' col = 27   hdr = 'QSREC_04' node = 'W' fld = 'QSREC#4' fmt = '' )
      ( scen = 'R2' col = 28   hdr = 'QSREC_05' node = 'W' fld = 'QSREC#5' fmt = '' )
      ( scen = 'R2' col = 29   hdr = 'QSREC_06' node = 'W' fld = 'QSREC#6' fmt = '' )
      ( scen = 'R2' col = 30   hdr = 'WT_WTSTCD_01' node = 'W' fld = 'WT_WTSTCD#1' fmt = '' )
      ( scen = 'R2' col = 31   hdr = 'WT_WTSTCD_02' node = 'W' fld = 'WT_WTSTCD#2' fmt = '' )
      ( scen = 'R2' col = 32   hdr = 'WT_WTSTCD_03' node = 'W' fld = 'WT_WTSTCD#3' fmt = '' )
      ( scen = 'R2' col = 33   hdr = 'WT_WTSTCD_04' node = 'W' fld = 'WT_WTSTCD#4' fmt = '' )
      ( scen = 'R2' col = 34   hdr = 'WT_WTSTCD_05' node = 'W' fld = 'WT_WTSTCD#5' fmt = '' )
      ( scen = 'R2' col = 35   hdr = 'WT_WTSTCD_06' node = 'W' fld = 'WT_WTSTCD#6' fmt = '' )
      ( scen = 'R2' col = 36   hdr = 'WT_EXNR_01' node = 'W' fld = 'WT_EXNR#1' fmt = '' )
      ( scen = 'R2' col = 37   hdr = 'WT_EXNR_02' node = 'W' fld = 'WT_EXNR#2' fmt = '' )
      ( scen = 'R2' col = 38   hdr = 'WT_EXNR_03' node = 'W' fld = 'WT_EXNR#3' fmt = '' )
      ( scen = 'R2' col = 39   hdr = 'WT_EXNR_04' node = 'W' fld = 'WT_EXNR#4' fmt = '' )
      ( scen = 'R2' col = 40   hdr = 'WT_EXNR_05' node = 'W' fld = 'WT_EXNR#5' fmt = '' )
      ( scen = 'R2' col = 41   hdr = 'WT_EXNR_06' node = 'W' fld = 'WT_EXNR#6' fmt = '' )
      ( scen = 'R2' col = 42   hdr = 'WT_EXRT_01' node = 'W' fld = 'WT_EXRT#1' fmt = '' )
      ( scen = 'R2' col = 43   hdr = 'WT_EXRT_02' node = 'W' fld = 'WT_EXRT#2' fmt = '' )
      ( scen = 'R2' col = 44   hdr = 'WT_EXRT_03' node = 'W' fld = 'WT_EXRT#3' fmt = '' )
      ( scen = 'R2' col = 45   hdr = 'WT_EXRT_04' node = 'W' fld = 'WT_EXRT#4' fmt = '' )
      ( scen = 'R2' col = 46   hdr = 'WT_EXRT_05' node = 'W' fld = 'WT_EXRT#5' fmt = '' )
      ( scen = 'R2' col = 47   hdr = 'WT_EXRT_06' node = 'W' fld = 'WT_EXRT#6' fmt = '' )
      ( scen = 'R2' col = 48   hdr = 'WT_WTEXRS_01' node = 'W' fld = 'WT_WTEXRS#1' fmt = '' )
      ( scen = 'R2' col = 49   hdr = 'WT_WTEXRS_02' node = 'W' fld = 'WT_WTEXRS#2' fmt = '' )
      ( scen = 'R2' col = 50   hdr = 'WT_WTEXRS_03' node = 'W' fld = 'WT_WTEXRS#3' fmt = '' )
      ( scen = 'R2' col = 51   hdr = 'WT_WTEXRS_04' node = 'W' fld = 'WT_WTEXRS#4' fmt = '' )
      ( scen = 'R2' col = 52   hdr = 'WT_WTEXRS_05' node = 'W' fld = 'WT_WTEXRS#5' fmt = '' )
      ( scen = 'R2' col = 53   hdr = 'WT_WTEXRS_06' node = 'W' fld = 'WT_WTEXRS#6' fmt = '' )
      ( scen = 'R2' col = 54   hdr = 'WT_EXDF_01' node = 'W' fld = 'WT_EXDF#1' fmt = '' )
      ( scen = 'R2' col = 55   hdr = 'WT_EXDF_02' node = 'W' fld = 'WT_EXDF#2' fmt = '' )
      ( scen = 'R2' col = 56   hdr = 'WT_EXDF_03' node = 'W' fld = 'WT_EXDF#3' fmt = '' )
      ( scen = 'R2' col = 57   hdr = 'WT_EXDF_04' node = 'W' fld = 'WT_EXDF#4' fmt = '' )
      ( scen = 'R2' col = 58   hdr = 'WT_EXDF_05' node = 'W' fld = 'WT_EXDF#5' fmt = '' )
      ( scen = 'R2' col = 59   hdr = 'WT_EXDF_06' node = 'W' fld = 'WT_EXDF#6' fmt = '' )
      ( scen = 'R2' col = 60   hdr = 'WT_EXDT_01' node = 'W' fld = 'WT_EXDT#1' fmt = '' )
      ( scen = 'R2' col = 61   hdr = 'WT_EXDT_02' node = 'W' fld = 'WT_EXDT#2' fmt = '' )
      ( scen = 'R2' col = 62   hdr = 'WT_EXDT_03' node = 'W' fld = 'WT_EXDT#3' fmt = '' )
      ( scen = 'R2' col = 63   hdr = 'WT_EXDT_04' node = 'W' fld = 'WT_EXDT#4' fmt = '' )
      ( scen = 'R2' col = 64   hdr = 'WT_EXDT_05' node = 'W' fld = 'WT_EXDT#5' fmt = '' )
      ( scen = 'R2' col = 65   hdr = 'WT_EXDT_06' node = 'W' fld = 'WT_EXDT#6' fmt = '' )
    ) TO rt.

    " V3 - TAN details (21 columns)
    APPEND LINES OF VALUE tt_col(
      ( scen = 'R3' col = 1    hdr = 'Vendor' node = 'K' fld = 'LIFNR' fmt = 'AL' )
      ( scen = 'R3' col = 2    hdr = 'Company' node = 'K' fld = 'BUKRS' fmt = '' )
      ( scen = 'R3' col = 3    hdr = 'Address' node = '-' fld = '' fmt = '' )
      ( scen = 'R3' col = 4    hdr = 'Section_code_1' node = 'X' fld = 'SECCODE#1' fmt = '' )
      ( scen = 'R3' col = 5    hdr = 'Section_code_2' node = 'X' fld = 'SECCODE#2' fmt = '' )
      ( scen = 'R3' col = 6    hdr = 'Certificate_1' node = 'X' fld = 'WT_EXNR#1' fmt = '' )
      ( scen = 'R3' col = 7    hdr = 'Certificate_2' node = 'X' fld = 'WT_EXNR#2' fmt = '' )
      ( scen = 'R3' col = 8    hdr = 'Exemption_rate_1' node = 'X' fld = 'WT_EXRT#1' fmt = '' )
      ( scen = 'R3' col = 9    hdr = 'Exemption_rate_2' node = 'X' fld = 'WT_EXRT#2' fmt = '' )
      ( scen = 'R3' col = 10   hdr = 'Validfrom_1' node = 'X' fld = 'WT_EXDF#1' fmt = '' )
      ( scen = 'R3' col = 11   hdr = 'Validfrom2' node = 'X' fld = 'WT_EXDF#2' fmt = '' )
      ( scen = 'R3' col = 12   hdr = 'Validto_1' node = 'X' fld = 'WT_EXDT#1' fmt = '' )
      ( scen = 'R3' col = 13   hdr = 'Validto_2' node = 'X' fld = 'WT_EXDT#2' fmt = '' )
      ( scen = 'R3' col = 14   hdr = 'taxtype_1' node = 'X' fld = 'WITHT#1' fmt = '' )
      ( scen = 'R3' col = 15   hdr = 'Taxtype_2' node = 'X' fld = 'WITHT#2' fmt = '' )
      ( scen = 'R3' col = 16   hdr = 'taxcode_1' node = 'X' fld = 'WT_WITHCD#1' fmt = '' )
      ( scen = 'R3' col = 17   hdr = 'Taxcode_2' node = 'X' fld = 'WT_WITHCD#2' fmt = '' )
      ( scen = 'R3' col = 18   hdr = 'threshold_1' node = 'X' fld = 'FIWTIN_EXEM_THR#1' fmt = '' )
      ( scen = 'R3' col = 19   hdr = 'threshold_2' node = 'X' fld = 'FIWTIN_EXEM_THR#2' fmt = '' )
      ( scen = 'R3' col = 20   hdr = 'Currency_1' node = 'X' fld = 'WAERS#1' fmt = '' )
      ( scen = 'R3' col = 21   hdr = 'Currency_2' node = 'X' fld = 'WAERS#2' fmt = '' )
    ) TO rt.

    " V4 - BANK Key creation (9 columns)
    APPEND LINES OF VALUE tt_col(
      ( scen = 'R4' col = 1    hdr = 'Field Technical Name' node = '-' fld = '' fmt = '' )
      ( scen = 'R4' col = 2    hdr = 'BANKS' node = 'N' fld = 'BANKS#1' fmt = '' )
      ( scen = 'R4' col = 3    hdr = 'BANKL' node = 'N' fld = 'BANKL#1' fmt = '' )
      ( scen = 'R4' col = 4    hdr = 'BANKA' node = 'Y' fld = 'BANKA' fmt = '' )
      ( scen = 'R4' col = 5    hdr = 'PROVZ' node = 'Y' fld = 'PROVZ' fmt = '' )
      ( scen = 'R4' col = 6    hdr = 'STRAS' node = 'Y' fld = 'STRAS' fmt = '' )
      ( scen = 'R4' col = 7    hdr = 'ORT01' node = 'Y' fld = 'ORT01' fmt = '' )
      ( scen = 'R4' col = 8    hdr = 'BRNCH' node = 'Y' fld = 'BRNCH' fmt = '' )
      ( scen = 'R4' col = 9    hdr = 'SWIFT' node = 'Y' fld = 'SWIFT' fmt = '' )
    ) TO rt.

    " V5 - Bank details update (8 columns)
    APPEND LINES OF VALUE tt_col(
      ( scen = 'R5' col = 1    hdr = 'Field Technical Name' node = '-' fld = '' fmt = '' )
      ( scen = 'R5' col = 2    hdr = 'LIFNR' node = 'K' fld = 'LIFNR' fmt = 'AL' )
      ( scen = 'R5' col = 3    hdr = 'BUKRS' node = 'K' fld = 'BUKRS' fmt = '' )
      ( scen = 'R5' col = 4    hdr = 'BANKS' node = 'N' fld = 'BANKS#1' fmt = '' )
      ( scen = 'R5' col = 5    hdr = 'BANKL' node = 'N' fld = 'BANKL#1' fmt = '' )
      ( scen = 'R5' col = 6    hdr = 'BANKN' node = 'N' fld = 'BANKN#1' fmt = '' )
      ( scen = 'R5' col = 7    hdr = 'KOINH' node = 'N' fld = 'KOINH#1' fmt = '' )
      ( scen = 'R5' col = 8    hdr = 'IBAN' node = 'N' fld = 'IBAN#1' fmt = '' )
    ) TO rt.

    " V6 - Vendor extension (12 columns)
    APPEND LINES OF VALUE tt_col(
      ( scen = 'R6' col = 1    hdr = 'Field Technical Name' node = '-' fld = '' fmt = '' )
      ( scen = 'R6' col = 2    hdr = 'LIFNR' node = 'K' fld = 'LIFNR' fmt = 'AL' )
      ( scen = 'R6' col = 3    hdr = 'BUKRS' node = 'K' fld = 'BUKRS' fmt = '' )
      ( scen = 'R6' col = 4    hdr = 'EKORG' node = 'K' fld = 'EKORG' fmt = '' )
      ( scen = 'R6' col = 5    hdr = 'REF LIFNR' node = 'K' fld = 'RLIFNR' fmt = 'AL' )
      ( scen = 'R6' col = 6    hdr = 'REF BUKRS' node = 'K' fld = 'RBUKRS' fmt = '' )
      ( scen = 'R6' col = 7    hdr = 'REF EKORG' node = 'K' fld = 'REKORG' fmt = '' )
      " Column 8 has no heading on the template - "Char" over it is the
      " Field Type row below the heading line, not a name.
      ( scen = 'R6' col = 8    hdr = '' node = '-' fld = '' fmt = '' )
      ( scen = 'R6' col = 9    hdr = 'AKONT' node = 'B' fld = 'AKONT' fmt = 'GL' )
      ( scen = 'R6' col = 10   hdr = 'ZWELS' node = 'B' fld = 'ZWELS' fmt = '' )
      ( scen = 'R6' col = 11   hdr = 'REPRF' node = 'B' fld = 'REPRF' fmt = '' )
      ( scen = 'R6' col = 12   hdr = 'WAERS' node = 'P' fld = 'WAERS' fmt = '' )
      ( scen = 'R6' col = 13   hdr = 'KALSK' node = 'P' fld = 'KALSK' fmt = '' )
      ( scen = 'R6' col = 14   hdr = 'WEBRE' node = 'P' fld = 'WEBRE' fmt = '' )
    ) TO rt.

    " V7 - CIN details (15 columns)
    APPEND LINES OF VALUE tt_col(
      ( scen = 'R7' col = 1    hdr = 'Vendor Account Number' node = 'K' fld = 'LIFNR' fmt = 'AL' )
      ( scen = 'R7' col = 2    hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' )
      ( scen = 'R7' col = 3    hdr = 'Address View' node = '-' fld = '' fmt = '' )
      ( scen = 'R7' col = 4    hdr = 'ECC Number' node = 'V' fld = 'J_1IEXCD' fmt = '' )
      ( scen = 'R7' col = 5    hdr = 'Excise Registration Number' node = 'V' fld = 'J_1IEXRN' fmt = '' )
      ( scen = 'R7' col = 6    hdr = 'Excise Range' node = 'V' fld = 'J_1IEXRG' fmt = '' )
      ( scen = 'R7' col = 7    hdr = 'Excise Division' node = 'V' fld = 'J_1IEXDI' fmt = '' )
      ( scen = 'R7' col = 8    hdr = 'Excise Commissionerate' node = 'V' fld = 'J_1IEXCO' fmt = '' )
      ( scen = 'R7' col = 9    hdr = 'Central Sales Tax Number' node = 'V' fld = 'J_1ICSTNO' fmt = '' )
      ( scen = 'R7' col = 10   hdr = 'Local Sales Tax Number' node = 'V' fld = 'J_1ILSTNO' fmt = '' )
      ( scen = 'R7' col = 11   hdr = 'Service Tax Registration Number' node = 'V' fld = 'J_1ISERN' fmt = '' )
      ( scen = 'R7' col = 12   hdr = 'Permanent Account Number' node = 'V' fld = 'J_1IPANNO' fmt = '' )
      ( scen = 'R7' col = 13   hdr = 'SSI status' node = 'V' fld = 'J_1ISSIST' fmt = '' )
      ( scen = 'R7' col = 14   hdr = 'Exc.Tax Ind. Vendor' node = 'V' fld = 'J_1IEXCIVE' fmt = '' )
      ( scen = 'R7' col = 15   hdr = 'Type of Vendor' node = 'V' fld = 'J_1IVTYP' fmt = '' )
    ) TO rt.

    " V8 - Patner function (35 columns)
    APPEND LINES OF VALUE tt_col(
      ( scen = 'R8' col = 1    hdr = 'LIFNR' node = 'K' fld = 'LIFNR' fmt = 'AL' )
      ( scen = 'R8' col = 2    hdr = 'BUKRS' node = 'K' fld = 'BUKRS' fmt = '' )
      ( scen = 'R8' col = 3    hdr = 'EKORG' node = 'K' fld = 'EKORG' fmt = '' )
      ( scen = 'R8' col = 4    hdr = 'D0320' node = '-' fld = '' fmt = '' )
      ( scen = 'R8' col = 5    hdr = 'USE_ZAV' node = '-' fld = '' fmt = '' )
      ( scen = 'R8' col = 6    hdr = 'PARVW_05' node = 'F' fld = 'PARVW#5' fmt = '' )
      ( scen = 'R8' col = 7    hdr = 'PARVW_06' node = 'F' fld = 'PARVW#6' fmt = '' )
      ( scen = 'R8' col = 8    hdr = 'PARVW_07' node = 'F' fld = 'PARVW#7' fmt = '' )
      ( scen = 'R8' col = 9    hdr = 'PARVW_08' node = 'F' fld = 'PARVW#8' fmt = '' )
      ( scen = 'R8' col = 10   hdr = 'PARVW_09' node = 'F' fld = 'PARVW#9' fmt = '' )
      ( scen = 'R8' col = 11   hdr = 'PARVW_10' node = 'F' fld = 'PARVW#10' fmt = '' )
      ( scen = 'R8' col = 12   hdr = 'PARVW_11' node = 'F' fld = 'PARVW#11' fmt = '' )
      ( scen = 'R8' col = 13   hdr = 'PARVW_12' node = 'F' fld = 'PARVW#12' fmt = '' )
      ( scen = 'R8' col = 14   hdr = 'PARVW_13' node = 'F' fld = 'PARVW#13' fmt = '' )
      ( scen = 'R8' col = 15   hdr = 'PARVW_14' node = 'F' fld = 'PARVW#14' fmt = '' )
      ( scen = 'R8' col = 16   hdr = 'PARVW_15' node = 'F' fld = 'PARVW#15' fmt = '' )
      ( scen = 'R8' col = 17   hdr = 'GPARN_05' node = 'F' fld = 'PARTNER#5' fmt = '' )
      ( scen = 'R8' col = 18   hdr = 'GPARN_06' node = 'F' fld = 'PARTNER#6' fmt = '' )
      ( scen = 'R8' col = 19   hdr = 'GPARN_07' node = 'F' fld = 'PARTNER#7' fmt = '' )
      ( scen = 'R8' col = 20   hdr = 'GPARN_08' node = 'F' fld = 'PARTNER#8' fmt = '' )
      ( scen = 'R8' col = 21   hdr = 'GPARN_09' node = 'F' fld = 'PARTNER#9' fmt = '' )
      ( scen = 'R8' col = 22   hdr = 'GPARN_10' node = 'F' fld = 'PARTNER#10' fmt = '' )
      ( scen = 'R8' col = 23   hdr = 'GPARN_11' node = 'F' fld = 'PARTNER#11' fmt = '' )
      ( scen = 'R8' col = 24   hdr = 'GPARN_12' node = 'F' fld = 'PARTNER#12' fmt = '' )
      ( scen = 'R8' col = 25   hdr = 'GPARN_13' node = 'F' fld = 'PARTNER#13' fmt = '' )
      ( scen = 'R8' col = 26   hdr = 'GPARN_14' node = 'F' fld = 'PARTNER#14' fmt = '' )
      ( scen = 'R8' col = 27   hdr = 'GPARN_15' node = 'F' fld = 'PARTNER#15' fmt = '' )
      ( scen = 'R8' col = 28   hdr = 'PARVW_01' node = 'F' fld = 'PARVW#1' fmt = '' )
      ( scen = 'R8' col = 29   hdr = 'PARVW_02' node = 'F' fld = 'PARVW#2' fmt = '' )
      ( scen = 'R8' col = 30   hdr = 'PARVW_03' node = 'F' fld = 'PARVW#3' fmt = '' )
      ( scen = 'R8' col = 31   hdr = 'PARVW_04' node = 'F' fld = 'PARVW#4' fmt = '' )
      ( scen = 'R8' col = 32   hdr = 'GPARN_01' node = 'F' fld = 'PARTNER#1' fmt = '' )
      ( scen = 'R8' col = 33   hdr = 'GPARN_02' node = 'F' fld = 'PARTNER#2' fmt = '' )
      ( scen = 'R8' col = 34   hdr = 'GPARN_03' node = 'F' fld = 'PARTNER#3' fmt = '' )
      ( scen = 'R8' col = 35   hdr = 'GPARN_04' node = 'F' fld = 'PARTNER#4' fmt = '' )
    ) TO rt.

    " V9 - Block_Unblocked (9 columns)
    APPEND LINES OF VALUE tt_col(
      ( scen = 'R9' col = 1    hdr = 'Tech name' node = '-' fld = '' fmt = '' )
      ( scen = 'R9' col = 2    hdr = 'LIFNR' node = 'K' fld = 'LIFNR' fmt = 'AL' )
      ( scen = 'R9' col = 3    hdr = 'BUKRS' node = 'K' fld = 'BUKRS' fmt = '' )
      ( scen = 'R9' col = 4    hdr = 'EKORG' node = 'K' fld = 'EKORG' fmt = '' )
      ( scen = 'R9' col = 5    hdr = 'SPERR' node = 'V' fld = 'SPERR' fmt = '' )
      ( scen = 'R9' col = 6    hdr = 'SPERR_1' node = 'B' fld = 'SPERR' fmt = '' )
      ( scen = 'R9' col = 7    hdr = 'SPERM' node = 'V' fld = 'SPERM' fmt = '' )
      ( scen = 'R9' col = 8    hdr = 'SPERM_1' node = 'P' fld = 'SPERM' fmt = '' )
      ( scen = 'R9' col = 9    hdr = 'SPERQ' node = 'V' fld = 'SPERQ' fmt = '' )
    ) TO rt.
    " V10 - Address update (12 columns): the MDM team's template "Template
    " for Missing address_contact details", headed by the field names of
    " its second row. No label column - the vendor is column 1.
    APPEND LINES OF VALUE tt_col(
      ( scen = 'RA' col = 1    hdr = 'LIFNR' node = 'K' fld = 'LIFNR' fmt = 'AL' )
      ( scen = 'RA' col = 2    hdr = 'NAME1' node = 'A' fld = 'NAME' fmt = '' )
      ( scen = 'RA' col = 3    hdr = 'NAME2' node = 'A' fld = 'NAME_2' fmt = '' )
      ( scen = 'RA' col = 4    hdr = 'STR_SUPPL1' node = 'A' fld = 'STR_SUPPL1' fmt = '' )
      ( scen = 'RA' col = 5    hdr = 'STR_SUPPL2' node = 'A' fld = 'STR_SUPPL2' fmt = '' )
      ( scen = 'RA' col = 6    hdr = 'STREET' node = 'A' fld = 'STREET' fmt = '' )
      ( scen = 'RA' col = 7    hdr = 'POST_CODE1' node = 'A' fld = 'POSTL_COD1' fmt = '' )
      ( scen = 'RA' col = 8    hdr = 'CITY1' node = 'A' fld = 'CITY' fmt = '' )
      ( scen = 'RA' col = 9    hdr = 'COUNTRY' node = 'A' fld = 'COUNTRY' fmt = '' )
      ( scen = 'RA' col = 10   hdr = 'REGION' node = 'A' fld = 'REGION' fmt = '' )
      ( scen = 'RA' col = 11   hdr = 'LANGU' node = 'A' fld = 'LANGU' fmt = '' )
      ( scen = 'RA' col = 12   hdr = 'IND_SECTOR' node = 'I' fld = 'IND_SECTOR' fmt = '' )
    ) TO rt.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Excel reader
*----------------------------------------------------------------------*
*----------------------------------------------------------------------*
* LCL_HDR - the heading that belongs above each column
*   Taken from LCL_MAP, one entry per column of the tab, reduced to letters
*   and digits. Two things are built on it:
*     - the right tab is the one whose heading line carries most of these,
*       so the tab NAME does not decide anything;
*     - each column is then read from wherever its heading actually is, so
*       inserted, deleted or reordered columns load correctly.
*   Columns whose heading is blank or appears twice on the same tab are not
*   listed - those keep their position.
*----------------------------------------------------------------------*
CLASS lcl_hdr DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS for  IMPORTING iv_scen   TYPE char2
                       RETURNING VALUE(rt) TYPE tt_hdr.
ENDCLASS.

CLASS lcl_hdr IMPLEMENTATION.

  METHOD for.
    " The headings are the column map's - the same rows the download writes
    " its heading line from - reduced to letters and digits.
    LOOP AT lcl_map=>for( iv_scen ) INTO DATA(ls_m).
      DATA(lv_h) = lcl_util=>squash( ls_m-hdr ).
      IF lv_h IS NOT INITIAL.
        APPEND VALUE ty_hdr( scen = ls_m-scen col = ls_m-col hdr = lv_h ) TO rt.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

CLASS lcl_excel DEFINITION FINAL.
  PUBLIC SECTION.
    "! Returns the data rows of the tab that carries this scenario's columns.
    "! IT_HDR says which heading belongs above which column: the tab is chosen
    "! by how many of those headings its heading line has - so the tab NAME
    "! does not matter - and every cell is then taken from the column that
    "! actually carries its heading, whatever position that is.
    "! IV_SHEET is only the tie-breaker and the fallback.
    METHODS read
      IMPORTING iv_file       TYPE string
                iv_sheet      TYPE string
                iv_from_pc    TYPE abap_bool
                it_hdr        TYPE tt_hdr OPTIONAL
                iv_keycol     TYPE i DEFAULT 2
      EXPORTING et_row        TYPE tt_row
                ev_sheet      TYPE string
                ev_moved      TYPE i
                ev_skipped    TYPE i
      RAISING   lcx_upl.
  PRIVATE SECTION.
    TYPES: BEGIN OF ty_pos,
             tgt TYPE i,
             src TYPE i,
           END OF ty_pos.

    METHODS load_bin IMPORTING iv_file TYPE string iv_from_pc TYPE abap_bool
                     RETURNING VALUE(rv) TYPE xstring RAISING lcx_upl.

    "! One worksheet as a table of rows, heading lines included.
    METHODS sheet_rows
      IMPORTING io_xl     TYPE REF TO cl_fdt_xl_spreadsheet
                iv_name   TYPE string
      RETURNING VALUE(rt) TYPE tt_row
      RAISING   lcx_upl.

    "! How many of the scenario's headings this line carries.
    METHODS score
      IMPORTING it_head   TYPE tt_cell
                it_hdr    TYPE tt_hdr
      RETURNING VALUE(rv) TYPE i.
ENDCLASS.

CLASS lcl_excel IMPLEMENTATION.

  METHOD load_bin.
    IF iv_from_pc = abap_true.
      DATA: lt_bin TYPE solix_tab,
            lv_len TYPE i.
      cl_gui_frontend_services=>gui_upload(
        EXPORTING filename   = iv_file
                  filetype   = 'BIN'
        IMPORTING filelength = lv_len
        CHANGING  data_tab   = lt_bin
        EXCEPTIONS OTHERS    = 1 ).
      IF sy-subrc <> 0.
        RAISE EXCEPTION NEW lcx_upl( |Cannot read the file from the PC: { iv_file }| ).
      ENDIF.
      rv = cl_bcs_convert=>solix_to_xstring( it_solix = lt_bin iv_size = lv_len ).
    ELSE.
      TRY.
          DATA lv_osmsg TYPE string.
          OPEN DATASET iv_file FOR INPUT IN BINARY MODE MESSAGE lv_osmsg.
          IF sy-subrc <> 0.
            RAISE EXCEPTION NEW lcx_upl( |Cannot open the server file { iv_file }: { lv_osmsg }| ).
          ENDIF.
          READ DATASET iv_file INTO rv.
          CLOSE DATASET iv_file.
        CATCH cx_sy_file_open cx_sy_file_authority.
          RAISE EXCEPTION NEW lcx_upl( |No authorisation for the server file: { iv_file }| ).
      ENDTRY.
    ENDIF.
  ENDMETHOD.

  METHOD sheet_rows.
    DATA lo_ref TYPE REF TO data.
    TRY.
        lo_ref = io_xl->if_fdt_doc_spreadsheet~get_itab_from_worksheet( iv_name ).
      CATCH cx_root INTO DATA(lx2).
        RAISE EXCEPTION NEW lcx_upl(
          |Tab "{ iv_name }" could not be converted: { lx2->get_text( ) }| ).
    ENDTRY.

    FIELD-SYMBOLS: <lt_tab> TYPE STANDARD TABLE,
                   <ls_lin> TYPE any,
                   <lv_val> TYPE any.
    ASSIGN lo_ref->* TO <lt_tab>.
    IF <lt_tab> IS NOT ASSIGNED.
      RETURN.
    ENDIF.

    DATA lv_r TYPE i.
    LOOP AT <lt_tab> ASSIGNING <ls_lin>.
      lv_r = lv_r + 1.
      DATA ls_row TYPE ty_row.
      CLEAR ls_row.
      ls_row-row = lv_r.
      DATA lv_c TYPE i.
      CLEAR lv_c.
      DO.
        lv_c = lv_c + 1.
        ASSIGN COMPONENT lv_c OF STRUCTURE <ls_lin> TO <lv_val>.
        IF sy-subrc <> 0.
          EXIT.
        ENDIF.
        APPEND condense( CONV string( <lv_val> ) ) TO ls_row-cells.
      ENDDO.
      APPEND ls_row TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD score.
    DATA lt_k TYPE SORTED TABLE OF string WITH NON-UNIQUE KEY table_line.
    LOOP AT it_head INTO DATA(lv_h).
      DATA(lv_k) = lcl_util=>squash( lv_h ).
      IF lv_k IS NOT INITIAL.
        INSERT lv_k INTO TABLE lt_k.
      ENDIF.
    ENDLOOP.
    LOOP AT it_hdr INTO DATA(ls_w).
      IF line_exists( lt_k[ table_line = CONV string( ls_w-hdr ) ] ).
        rv = rv + 1.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD read.
    CLEAR: et_row, ev_sheet, ev_moved, ev_skipped.
    DATA(lv_x) = load_bin( iv_file = iv_file iv_from_pc = iv_from_pc ).

    DATA lo_xl TYPE REF TO cl_fdt_xl_spreadsheet.
    TRY.
        lo_xl = NEW cl_fdt_xl_spreadsheet( document_name = iv_file
                                           xdocument     = lv_x ).
      CATCH cx_root INTO DATA(lx).
        RAISE EXCEPTION NEW lcx_upl( |The file is not a readable .xlsx workbook: { lx->get_text( ) }| ).
    ENDTRY.

    lo_xl->if_fdt_doc_spreadsheet~get_worksheet_names( IMPORTING worksheet_names = DATA(lt_ws) ).
    IF lt_ws IS INITIAL.
      RAISE EXCEPTION NEW lcx_upl( |{ iv_file } contains no worksheet.| ).
    ENDIF.

    " The tab whose name matches, if there is one. Names are compared on
    " letters and digits only, so trailing blanks, capitalisation and spaces
    " against underscores make no difference.
    DATA lv_named TYPE string.
    DATA(lv_want) = lcl_util=>squash( iv_sheet ).
    LOOP AT lt_ws INTO DATA(lv_ws).
      IF lcl_util=>squash( lv_ws ) = lv_want.
        lv_named = lv_ws.
        EXIT.
      ENDIF.
    ENDLOOP.

    " What decides is the heading line: over every tab, and over the first
    " few lines of each, the line carrying most of this scenario's headings
    " wins. That way the tab name does not matter, and neither does a title
    " line sitting above the headings. Equally good tabs go to the one named
    " for the scenario.
    CONSTANTS lc_scan TYPE i VALUE 10.
    DATA lv_use  TYPE string.
    DATA lt_hit  TYPE tt_row.
    DATA lv_best TYPE i.
    DATA lv_hrow TYPE i.
    IF it_hdr IS NOT INITIAL.
      LOOP AT lt_ws INTO DATA(lv_w2).
        DATA(lt_r) = sheet_rows( io_xl = lo_xl iv_name = lv_w2 ).
        DATA(lv_max) = COND i( WHEN lines( lt_r ) < lc_scan THEN lines( lt_r )
                               ELSE lc_scan ).
        DO lv_max TIMES.
          DATA(lv_i)  = sy-index.
          DATA(lv_sc) = score( it_head = lt_r[ lv_i ]-cells it_hdr = it_hdr ).
          IF lv_sc > lv_best
          OR ( lv_sc > 0 AND lv_sc = lv_best AND lv_w2 = lv_named AND lv_use <> lv_named ).
            lv_best = lv_sc.
            lv_use  = lv_w2.
            lt_hit  = lt_r.
            lv_hrow = lv_i.
          ENDIF.
        ENDDO.
      ENDLOOP.
    ENDIF.

    " Nothing recognisable - fall back to the name, then to the only tab
    " there is, and to P_SKIP for the number of heading lines.
    IF lv_best = 0.
      CLEAR lt_hit.
      lv_use  = lv_named.
      lv_hrow = p_skip.
      IF lv_use IS INITIAL AND lines( lt_ws ) = 1.
        lv_use = lt_ws[ 1 ].
      ENDIF.
    ENDIF.

    IF lv_use IS INITIAL.
      DATA lv_have TYPE string.
      LOOP AT lt_ws INTO DATA(lv_n).
        lv_have = COND string( WHEN lv_have IS INITIAL THEN lv_n ELSE |{ lv_have }, { lv_n }| ).
      ENDLOOP.
      RAISE EXCEPTION NEW lcx_upl(
        |No tab in this workbook carries the columns of "{ iv_sheet }". Tabs found: { lv_have }| ).
    ENDIF.

    IF lt_hit IS INITIAL.
      lt_hit = sheet_rows( io_xl = lo_xl iv_name = lv_use ).
    ENDIF.
    ev_sheet = lv_use.
    IF lt_hit IS INITIAL.
      RAISE EXCEPTION NEW lcx_upl( |Tab "{ lv_use }" is empty.| ).
    ENDIF.

    " The customer workbook does not put its data directly under the
    " technical name line: below it come the field type row, the field
    " length row, the mandatory/optional row and the description and
    " guideline rows - five lines on some tabs, four on Block_Unblocked.
    " Those were read as data and each produced a row saying the vendor
    " "C", "16" or "Vendor Account Number" does not exist. Only the
    " unbroken run of them under the heading is passed over: the moment a
    " line is not one of them the skipping stops, so a data row further
    " down is never at risk. The heading row itself is bound first, below,
    " which is why only LV_DATA moves and LV_HROW stays where it is.
    DATA(lv_data) = lv_hrow.
    WHILE lv_data < lines( lt_hit ).
      DATA(lv_peek) = lt_hit[ lv_data + 1 ].
      " A blank line is not the template's own, so it ends the run too.
      IF lcl_util=>is_empty( lv_peek ) = abap_true
      OR lcl_util=>header_matter( is_row = lv_peek iv_keycol = iv_keycol ) = abap_false.
        EXIT.
      ENDIF.
      lv_data    = lv_data + 1.
      ev_skipped = ev_skipped + 1.
    ENDWHILE.

    " Bind each column to the position where its heading really is. A heading
    " that appears twice on the tab is ambiguous and is left alone, as is one
    " the file does not have at all - those columns keep their position.
    TYPES: BEGIN OF ty_h, key TYPE string, col TYPE i, n TYPE i, END OF ty_h.
    DATA lt_h   TYPE SORTED TABLE OF ty_h WITH UNIQUE KEY key.
    DATA lt_pos TYPE SORTED TABLE OF ty_pos WITH UNIQUE KEY tgt.
    DATA lt_src TYPE SORTED TABLE OF i WITH NON-UNIQUE KEY table_line.
    IF lv_hrow > 0 AND lv_hrow <= lines( lt_hit ) AND it_hdr IS NOT INITIAL.
      DATA lv_hc TYPE i.
      DATA(lt_head) = lt_hit[ lv_hrow ]-cells.
      " A tab may spread its headings over two lines: a blank heading is
      " filled from the next line, but only when that line is itself part of
      " the heading block - a line carrying none of this scenario's headings
      " is data and is left alone.
      IF lv_hrow < lines( lt_hit ).
        DATA(lt_next) = lt_hit[ lv_hrow + 1 ]-cells.
        IF score( it_head = lt_next it_hdr = it_hdr ) > 0.
          DATA lv_fc TYPE i.
          LOOP AT lt_next INTO DATA(lv_fill).
            lv_fc = sy-tabix.
            IF lv_fill IS INITIAL.
              CONTINUE.
            ENDIF.
            IF lv_fc > lines( lt_head ).
              APPEND INITIAL LINE TO lt_head.
            ENDIF.
            READ TABLE lt_head ASSIGNING FIELD-SYMBOL(<lv_hd>) INDEX lv_fc.
            IF sy-subrc = 0 AND <lv_hd> IS INITIAL.
              <lv_hd> = lv_fill.
            ENDIF.
          ENDLOOP.
        ENDIF.
      ENDIF.
      LOOP AT lt_head INTO DATA(lv_ht).
        lv_hc = sy-tabix.
        DATA(lv_key) = lcl_util=>squash( lv_ht ).
        IF lv_key IS INITIAL.
          CONTINUE.
        ENDIF.
        READ TABLE lt_h ASSIGNING FIELD-SYMBOL(<ls_h>) WITH KEY key = lv_key.
        IF sy-subrc = 0.
          <ls_h>-n = <ls_h>-n + 1.
        ELSE.
          INSERT VALUE ty_h( key = lv_key col = lv_hc n = 1 ) INTO TABLE lt_h.
        ENDIF.
      ENDLOOP.
      DATA lt_lost TYPE SORTED TABLE OF i WITH NON-UNIQUE KEY table_line.
      LOOP AT it_hdr INTO DATA(ls_w).
        READ TABLE lt_h INTO DATA(ls_h) WITH KEY key = CONV string( ls_w-hdr ).
        IF sy-subrc = 0 AND ls_h-n = 1.
          INSERT VALUE ty_pos( tgt = ls_w-col src = ls_h-col ) INTO TABLE lt_pos.
          INSERT ls_h-col INTO TABLE lt_src.
          IF ls_h-col <> ls_w-col.
            ev_moved = ev_moved + 1.
          ENDIF.
        ELSE.
          INSERT ls_w-col INTO TABLE lt_lost.
        ENDIF.
      ENDLOOP.

      " A column whose heading is nowhere in this file is read from where the
      " template puts it - but only while the file is laid out as the
      " template is. Once something has moved, that position holds the
      " neighbour's value, and a wrong value is worse than none.
      IF ev_moved > 0.
        LOOP AT lt_lost INTO DATA(lv_lost).
          IF NOT line_exists( lt_pos[ tgt = lv_lost ] ).
            INSERT VALUE ty_pos( tgt = lv_lost src = 0 ) INTO TABLE lt_pos.
          ENDIF.
        ENDLOOP.
      ENDIF.
    ENDIF.

    " Widest position the handlers may ask for.
    DATA lv_wide TYPE i.
    LOOP AT lt_pos INTO DATA(ls_p).
      IF ls_p-tgt > lv_wide.
        lv_wide = ls_p-tgt.
      ENDIF.
    ENDLOOP.

    LOOP AT lt_hit INTO DATA(ls_src).
      IF ls_src-row <= lv_data.
        CONTINUE.
      ENDIF.

      DATA ls_out TYPE ty_row.
      CLEAR ls_out.
      ls_out-row = ls_src-row.
      IF lt_pos IS INITIAL.
        ls_out-cells = ls_src-cells.
      ELSE.
        DATA(lv_n2) = COND i( WHEN lines( ls_src-cells ) > lv_wide
                              THEN lines( ls_src-cells ) ELSE lv_wide ).
        DO lv_n2 TIMES.
          DATA(lv_t) = sy-index.
          DATA lv_s TYPE i.
          READ TABLE lt_pos INTO ls_p WITH KEY tgt = lv_t.
          IF sy-subrc = 0.
            lv_s = ls_p-src.
          ELSEIF line_exists( lt_src[ table_line = lv_t ] ).
            " This position has no heading of its own and the column sitting
            " there belongs to another field - so there is nothing to read.
            lv_s = 0.
          ELSE.
            lv_s = lv_t.
          ENDIF.
          DATA lv_v TYPE string.
          CLEAR lv_v.
          IF lv_s > 0 AND lv_s <= lines( ls_src-cells ).
            lv_v = ls_src-cells[ lv_s ].
          ENDIF.
          APPEND lv_v TO ls_out-cells.
        ENDDO.
      ENDIF.

      APPEND ls_out TO et_row.
    ENDLOOP.

    IF et_row IS INITIAL.
      RAISE EXCEPTION NEW lcx_upl(
        |Tab "{ lv_use }" has { lines( lt_hit ) } line(s); the headings were found on | &&
        |line { lv_hrow } and the data would start on line { lv_data + 1 }, but there is | &&
        |nothing there. Check that the data sits under the headings on this tab.| ).
    ENDIF.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Log
*----------------------------------------------------------------------*
CLASS lcl_log DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS add
      IMPORTING iv_row TYPE i
                iv_k1  TYPE clike OPTIONAL
                iv_k2  TYPE clike OPTIONAL
                iv_k3  TYPE clike OPTIONAL
                iv_ty  TYPE bapi_mtype
                iv_txt TYPE clike
                iv_id  TYPE symsgid OPTIONAL
                iv_no  TYPE symsgno OPTIONAL
                iv_st  TYPE clike OPTIONAL
                iv_fl  TYPE clike OPTIONAL.
    METHODS add_ret
      IMPORTING iv_row TYPE i
                iv_k1  TYPE clike OPTIONAL
                iv_k2  TYPE clike OPTIONAL
                iv_k3  TYPE clike OPTIONAL
                is_ret TYPE bapiret2.
    " A creation is logged before its number exists; this puts the number
    " on the lines already written for that row so the list shows it.
    METHODS set_key
      IMPORTING iv_row TYPE i
                iv_k1  TYPE clike.
    METHODS has_error IMPORTING iv_row TYPE i RETURNING VALUE(rv) TYPE abap_bool.
    "! Nothing was written at all - no row of the file reached a handler.
    METHODS is_empty RETURNING VALUE(rv) TYPE abap_bool.
    METHODS display.
  PRIVATE SECTION.
    DATA mt_msg TYPE tt_msg.
ENDCLASS.

CLASS lcl_log IMPLEMENTATION.

  METHOD add.
    APPEND VALUE #(
      " A green light is an OUTCOME and nothing else. The lines that say what
      " the program noticed on the way - which vendor a business partner
      " number resolved to, which country a postal code was checked against,
      " how many bank accounts were kept - used to wear one too, so a row
      " that failed showed green and red together and read as though half of
      " it had worked.
      icon    = COND #( WHEN iv_ty CA 'EAX' THEN icon_red_light
                        WHEN iv_ty = 'W'    THEN icon_yellow_light
                        WHEN iv_ty = 'S'    THEN icon_green_light
                        ELSE                     icon_information )
      xlsrow  = iv_row
      key1    = iv_k1
      key2    = iv_k2
      key3    = iv_k3
      msgty   = iv_ty
      msgid   = iv_id
      msgno   = iv_no
      struc   = iv_st
      fldnm   = iv_fl
      message = iv_txt ) TO mt_msg.
  ENDMETHOD.

  METHOD add_ret.
    IF is_ret-type IS INITIAL AND is_ret-message IS INITIAL.
      RETURN.
    ENDIF.
    add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
         iv_ty  = is_ret-type iv_id = is_ret-id iv_no = is_ret-number
         iv_fl  = is_ret-field iv_txt = is_ret-message ).
  ENDMETHOD.

  METHOD set_key.
    IF iv_k1 IS INITIAL.
      RETURN.
    ENDIF.
    LOOP AT mt_msg ASSIGNING FIELD-SYMBOL(<ls_m>) WHERE xlsrow = iv_row.
      IF <ls_m>-key1 IS INITIAL.
        <ls_m>-key1 = iv_k1.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD has_error.
    rv = xsdbool( line_exists( mt_msg[ xlsrow = iv_row msgty = 'E' ] )
               OR line_exists( mt_msg[ xlsrow = iv_row msgty = 'A' ] ) ).
  ENDMETHOD.

  METHOD is_empty.
    rv = xsdbool( mt_msg IS INITIAL ).
  ENDMETHOD.

  METHOD display.
    IF mt_msg IS INITIAL.
      " Every way a run can end now writes something here first, so this is
      " a last resort and says only what it knows. It used to say "No data
      " rows were found to process." - a diagnosis it was in no position to
      " make, and one that overwrote the real reason in the status bar.
      MESSAGE 'The run ended without a single message - please send the file in.'
              TYPE 'S' DISPLAY LIKE 'W'.
      RETURN.
    ENDIF.

    " Count the rows of the file. A line written against row 0 is about the
    " run, not about a row, so it is left out - it used to be counted as a
    " row that had gone well.
    DATA lt_r TYPE SORTED TABLE OF i WITH UNIQUE KEY table_line.
    LOOP AT mt_msg INTO DATA(ls).
      IF ls-xlsrow > 0.
        INSERT ls-xlsrow INTO TABLE lt_r.
      ENDIF.
    ENDLOOP.
    " Three outcomes, not two. A row is OK because something was DONE to it
    " and said so, not merely because nothing went wrong: a row passed over
    " for want of a partner function, or of a block indicator, used to be
    " counted among the successes.
    DATA: lv_ok TYPE i, lv_er TYPE i, lv_sk TYPE i.
    LOOP AT lt_r INTO DATA(lv_rr).
      IF has_error( lv_rr ) = abap_true.
        lv_er = lv_er + 1.
      ELSEIF line_exists( mt_msg[ xlsrow = lv_rr msgty = 'S' ] ).
        lv_ok = lv_ok + 1.
      ELSE.
        lv_sk = lv_sk + 1.
      ENDIF.
    ENDLOOP.

    TRY.
        cl_salv_table=>factory( IMPORTING r_salv_table = DATA(lo_alv)
                                CHANGING  t_table      = mt_msg ).
        lo_alv->get_functions( )->set_all( abap_true ).
        lo_alv->get_columns( )->set_optimize( abap_true ).

        DATA(lo_cols) = lo_alv->get_columns( ).
        DATA(lt_lbl) = VALUE string_table(
          ( |ICON;Status| ) ( |XLSROW;Excel row| ) ( |KEY1;Vendor / key| )
          ( |KEY2;Comp.code| ) ( |KEY3;Purch.org| ) ( |MSGTY;Type| )
          ( |MSGID;MsgID| ) ( |MSGNO;MsgNo| ) ( |STRUC;API structure| )
          ( |FLDNM;API field| ) ( |MESSAGE;Message| ) ).
        LOOP AT lt_lbl INTO DATA(lv_pair).
          SPLIT lv_pair AT ';' INTO DATA(lv_c) DATA(lv_t).
          TRY.
              DATA(lo_col) = lo_cols->get_column( CONV lvc_fname( lv_c ) ).
              lo_col->set_short_text( CONV scrtext_s( lv_t ) ).
              lo_col->set_medium_text( CONV scrtext_m( lv_t ) ).
              lo_col->set_long_text( CONV scrtext_l( lv_t ) ).
            CATCH cx_salv_not_found.
          ENDTRY.
        ENDLOOP.

        DATA(lv_hdr) = |{ COND string( WHEN p_test = abap_true
                                       THEN 'TEST RUN - nothing was posted'
                                       ELSE 'PRODUCTIVE RUN' ) }| &&
                       |    Rows OK: { lv_ok }    Rows with errors: { lv_er }| &&
                       COND string( WHEN lv_sk > 0 THEN |    Rows skipped: { lv_sk }| ELSE `` ).
        lo_alv->get_display_settings( )->set_list_header( CONV lvc_title( lv_hdr ) ).
        lo_alv->display( ).

      CATCH cx_salv_msg INTO DATA(lx).
        " MESSAGE takes a data object, not an expression.
        DATA(lv_err) = lx->get_text( ).
        MESSAGE lv_err TYPE 'E'.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Configuration buffer
*----------------------------------------------------------------------*
CLASS lcl_cfg DEFINITION FINAL CREATE PRIVATE.
  PUBLIC SECTION.
    CLASS-METHODS get RETURNING VALUE(ro) TYPE REF TO lcl_cfg.

    METHODS ok_bukrs IMPORTING iv TYPE clike RETURNING VALUE(rv) TYPE abap_bool.
    METHODS ok_ekorg IMPORTING iv TYPE clike RETURNING VALUE(rv) TYPE abap_bool.
    METHODS ok_ktokk IMPORTING iv TYPE clike RETURNING VALUE(rv) TYPE abap_bool.
    METHODS ok_parvw IMPORTING iv TYPE clike RETURNING VALUE(rv) TYPE abap_bool.
    METHODS ok_land1 IMPORTING iv TYPE clike RETURNING VALUE(rv) TYPE abap_bool.
    METHODS ok_bankl IMPORTING iv_banks TYPE clike iv_bankl TYPE clike RETURNING VALUE(rv) TYPE abap_bool.
    "! The values the GST vendor classification (LFA1-VEN_CLASS) takes, as
    "! "value = text" - the fixed values of its domain in this system.
    METHODS ven_classes RETURNING VALUE(rt) TYPE string_table.
    METHODS ok_akont IMPORTING iv_bukrs TYPE clike iv_saknr TYPE clike RETURNING VALUE(rv) TYPE abap_bool.
    METHODS ok_witht IMPORTING iv_land1 TYPE clike iv_witht TYPE clike RETURNING VALUE(rv) TYPE abap_bool.
    METHODS ok_wcode IMPORTING iv_land1 TYPE clike iv_witht TYPE clike iv_wcd TYPE clike
                     RETURNING VALUE(rv) TYPE abap_bool.

    "! BP grouping for an account group. NOT identity - CVIC_VEND_TO_BP1 maps
    "! e.g. Z002->Z0X2, Z003->Z0X3, Z009->Z019, Z012->Z022, Z007->ZPLN.
    METHODS bp_group  IMPORTING iv_ktokk TYPE clike RETURNING VALUE(rv) TYPE bu_group.
    METHODS bp_roles  IMPORTING iv_ktokk TYPE clike RETURNING VALUE(rt) TYPE ty_roles.
    METHODS title_key IMPORTING iv_text  TYPE clike RETURNING VALUE(rv) TYPE tsad3t-title.

    METHODS vend_exists IMPORTING iv_lifnr TYPE lifnr RETURNING VALUE(rv) TYPE abap_bool.
    "! A business partner of this number exists (BUT000).
    METHODS bp_exists IMPORTING iv_bp TYPE bu_partner RETURNING VALUE(rv) TYPE abap_bool.
    "! The BP grouping takes its numbers from outside: X yes, space no,
    "! ? its number range could not be read (TB001 / NRIV).
    METHODS grp_external IMPORTING iv_group TYPE bu_group RETURNING VALUE(rv) TYPE char1.
    "! The vendor account group takes its numbers from outside (T077K / NRIV).
    METHODS ktokk_external IMPORTING iv_ktokk TYPE ktokk RETURNING VALUE(rv) TYPE abap_bool.

    "! The API takes no "modify" task, so every node has to say insert or
    "! update. These answer which one it is.
    METHODS has_lfb1 IMPORTING VALUE(iv_lifnr) TYPE lifnr
                               VALUE(iv_bukrs) TYPE bukrs
                     RETURNING VALUE(rv)       TYPE abap_bool.
    METHODS has_lfm1 IMPORTING VALUE(iv_lifnr) TYPE lifnr
                               VALUE(iv_ekorg) TYPE ekorg
                     RETURNING VALUE(rv)       TYPE abap_bool.
    METHODS has_lfbw IMPORTING VALUE(iv_lifnr) TYPE lifnr
                               VALUE(iv_bukrs) TYPE bukrs
                               VALUE(iv_witht) TYPE witht
                     RETURNING VALUE(rv)       TYPE abap_bool.
    METHODS has_wyt3 IMPORTING VALUE(iv_lifnr) TYPE lifnr
                               VALUE(iv_ekorg) TYPE ekorg
                               VALUE(iv_parvw) TYPE parvw
                     RETURNING VALUE(rv)       TYPE abap_bool.
    METHODS vend_land1  IMPORTING iv_lifnr TYPE lifnr RETURNING VALUE(rv) TYPE land1.
    METHODS vend_pan    IMPORTING iv_lifnr TYPE lifnr RETURNING VALUE(rv) TYPE j_1ipanno.
    METHODS vend_guid   IMPORTING iv_lifnr TYPE lifnr RETURNING VALUE(rv) TYPE bu_partner_guid.
    "! The business partner behind a vendor, through the CVI link.
    METHODS vend_bp     IMPORTING iv_lifnr TYPE lifnr RETURNING VALUE(rv) TYPE bu_partner.

    "! Tax numbers belong to the business partner (DFKKBPTAXNUM), filed by
    "! tax number category (TFKTAXNUMTYPE); CVI copies them to LFA1-STCD*.
    METHODS tax_type_ok IMPORTING VALUE(iv_type) TYPE bptaxtype
                        RETURNING VALUE(rv)      TYPE abap_bool.
    "! The categories a country has, for the message when one is missing.
    METHODS tax_types_of IMPORTING VALUE(iv_land) TYPE land1
                         RETURNING VALUE(rv)      TYPE string.
    "! The industry systems (TB038A) that hold an industry sector.
    METHODS ind_systems IMPORTING VALUE(iv_sector) TYPE bu_indsect
                        RETURNING VALUE(rt)        TYPE string_table.
    "! A business partner's bank details that are valid today (BUT0BK),
    "! lowest ID first.
    TYPES: BEGIN OF ty_bk,
             bkvid TYPE bu_bkvid,
             banks TYPE banks,
             bankl TYPE bankk,
             bankn TYPE bankn,
           END OF ty_bk,
           tt_bk TYPE STANDARD TABLE OF ty_bk WITH EMPTY KEY.
    METHODS bp_banks IMPORTING VALUE(iv_partner) TYPE bu_partner
                     RETURNING VALUE(rt)         TYPE tt_bk.
    "! The next free bank details ID of a partner, ended ones counted.
    METHODS bp_bank_next IMPORTING VALUE(iv_partner) TYPE bu_partner
                         RETURNING VALUE(rv)         TYPE bu_bkvid.
    "! Whether a partner already has an industry sector (BUT0IS).
    METHODS has_industry IMPORTING VALUE(iv_partner) TYPE bu_partner
                                   VALUE(iv_istype)  TYPE bu_istype
                                   VALUE(iv_sector)  TYPE bu_indsect
                         RETURNING VALUE(rv)         TYPE abap_bool.
    "! The number a partner holds under a category, empty if none.
    METHODS taxnum_of   IMPORTING VALUE(iv_partner) TYPE bu_partner
                                  VALUE(iv_type)    TYPE bptaxtype
                        EXPORTING ev_num            TYPE bptaxnum
                                  ev_numxl          TYPE bptaxnumxl
                        RETURNING VALUE(rv)         TYPE abap_bool.
    " The other way round: a vendor created with internal numbering has its
    " number only after the save, and the GUID the header carried is what
    " leads to it.
    METHODS vend_by_guid IMPORTING VALUE(iv_guid) TYPE bu_partner_guid
                         RETURNING VALUE(rv)      TYPE lifnr.
    " The business partner behind the same GUID. Unless the grouping is
    " flagged for the same number in CVIC_VEND_TO_BP1, the partner is
    " numbered from its own range and does not match the vendor - so the
    " run has to say which one it is.
    METHODS bp_by_guid   IMPORTING VALUE(iv_guid) TYPE bu_partner_guid
                         RETURNING VALUE(rv)      TYPE bu_partner.

    " The key column asks for a vendor, but a user working in BP sees the
    " partner number and the two are only the same where the grouping is
    " flagged for it. A number that is not a vendor is therefore tried as a
    " partner, and the vendor behind it is what the row is applied to.
    METHODS vend_of
      IMPORTING VALUE(iv_in) TYPE lifnr
      EXPORTING ev_lifnr     TYPE lifnr
                ev_from_bp   TYPE bu_partner.

  PRIVATE SECTION.
    CLASS-DATA go TYPE REF TO lcl_cfg.
    METHODS constructor.

    TYPES: BEGIN OF ty_g2b, ktokk TYPE ktokk, grouping TYPE bu_group, END OF ty_g2b,
           BEGIN OF ty_r2b, ktokk TYPE ktokk, role     TYPE bu_role,       END OF ty_r2b,
           BEGIN OF ty_ttl, txt   TYPE tsad3t-title_medi, key TYPE tsad3t-title, END OF ty_ttl.

    DATA: mt_bukrs TYPE SORTED TABLE OF bukrs  WITH UNIQUE KEY table_line,
          mt_ekorg TYPE SORTED TABLE OF ekorg  WITH UNIQUE KEY table_line,
          mt_ktokk TYPE SORTED TABLE OF ktokk  WITH UNIQUE KEY table_line,
          mt_parvw TYPE SORTED TABLE OF parvw  WITH UNIQUE KEY table_line,
          mt_land1 TYPE SORTED TABLE OF land1  WITH UNIQUE KEY table_line,
          mt_g2b   TYPE SORTED TABLE OF ty_g2b WITH UNIQUE KEY ktokk,
          mt_r2b   TYPE SORTED TABLE OF ty_r2b WITH NON-UNIQUE KEY ktokk,
          mt_ttl   TYPE STANDARD TABLE OF ty_ttl WITH EMPTY KEY.
ENDCLASS.

CLASS lcl_cfg IMPLEMENTATION.

  METHOD get.
    IF go IS INITIAL.
      go = NEW #( ).
    ENDIF.
    ro = go.
  ENDMETHOD.

  METHOD constructor.
    " Every one of these targets is declared WITH UNIQUE KEY, and moving a
    " result set that contains duplicates into such a table raises
    " ITAB_DUPLICATE_KEY - a short dump, not a catchable error.
    "
    " T052 bit once: it holds one row per instalment, so a payment term
    " with three instalments appeared three times. T005 has a row per
    " country, but the same applies the moment any of these tables is
    " configured with more than one row per code. DISTINCT removes the
    " duplicates in the database, so the move can never fail.
    SELECT DISTINCT bukrs FROM t001  INTO TABLE @DATA(lt1). mt_bukrs = lt1.
    SELECT DISTINCT ekorg FROM t024e INTO TABLE @DATA(lt2). mt_ekorg = lt2.
    SELECT DISTINCT ktokk FROM t077k INTO TABLE @DATA(lt3). mt_ktokk = lt3.
    SELECT DISTINCT parvw FROM tpar  INTO TABLE @DATA(lt5). mt_parvw = lt5.
    SELECT DISTINCT land1 FROM t005  INTO TABLE @DATA(lt6). mt_land1 = lt6.

    " MT_G2B is keyed on the account group alone. If the customising ever
    " maps one account group to more than one BP grouping, INSERT reports
    " it with SY-SUBRC 4 and the first entry wins, instead of dumping.
    SELECT account_group AS ktokk, grouping
      FROM cvic_vend_to_bp1 INTO TABLE @DATA(lt_g2b).
    LOOP AT lt_g2b INTO DATA(ls_g2b).
      INSERT VALUE ty_g2b( ktokk    = ls_g2b-ktokk
                           grouping = ls_g2b-grouping ) INTO TABLE mt_g2b.
    ENDLOOP.

    SELECT account_group AS ktokk, role
      FROM cvic_vend_to_bp2 INTO CORRESPONDING FIELDS OF TABLE @mt_r2b.

    SELECT title_medi AS txt, title AS key
      FROM tsad3t WHERE langu = @sy-langu
      INTO CORRESPONDING FIELDS OF TABLE @mt_ttl.
  ENDMETHOD.

  METHOD ok_bukrs.
    rv = xsdbool( line_exists( mt_bukrs[ table_line = CONV bukrs( iv ) ] ) ).
  ENDMETHOD.
  METHOD ok_ekorg.
    rv = xsdbool( line_exists( mt_ekorg[ table_line = CONV ekorg( iv ) ] ) ).
  ENDMETHOD.
  METHOD ok_ktokk.
    rv = xsdbool( line_exists( mt_ktokk[ table_line = CONV ktokk( iv ) ] ) ).
  ENDMETHOD.
  METHOD ok_parvw.
    rv = xsdbool( line_exists( mt_parvw[ table_line = CONV parvw( iv ) ] ) ).
  ENDMETHOD.
  METHOD ok_land1.
    rv = xsdbool( line_exists( mt_land1[ table_line = CONV land1( iv ) ] ) ).
  ENDMETHOD.

  METHOD ven_classes.
    TRY.
        DATA(lo_el) = CAST cl_abap_elemdescr( cl_abap_typedescr=>describe_by_name( 'LFA1-VEN_CLASS' ) ).
        LOOP AT lo_el->get_ddic_fixed_values( ) INTO DATA(ls_fv).
          APPEND |{ COND string( WHEN ls_fv-low IS INITIAL THEN `blank` ELSE CONV string( ls_fv-low ) ) }| &&
                 | = { ls_fv-ddtext }| TO rt.
        ENDLOOP.
      CATCH cx_root.
        CLEAR rt.
    ENDTRY.
  ENDMETHOD.

  METHOD ok_bankl.
    DATA lv TYPE abap_bool.
    SELECT SINGLE @abap_true FROM bnka
      WHERE banks = @iv_banks AND bankl = @iv_bankl AND loevm = @space
      INTO @lv.
    rv = xsdbool( lv = abap_true ).
  ENDMETHOD.

  METHOD ok_akont.
    DATA lv TYPE abap_bool.
    SELECT SINGLE @abap_true FROM skb1
      WHERE bukrs = @iv_bukrs AND saknr = @iv_saknr AND mitkz = 'K'
      INTO @lv.
    rv = xsdbool( lv = abap_true ).
  ENDMETHOD.

  METHOD ok_witht.
    DATA lv TYPE abap_bool.
    SELECT SINGLE @abap_true FROM t059p
      WHERE land1 = @iv_land1 AND witht = @iv_witht INTO @lv.
    rv = xsdbool( lv = abap_true ).
  ENDMETHOD.

  METHOD ok_wcode.
    DATA lv TYPE abap_bool.
    SELECT SINGLE @abap_true FROM t059z
      WHERE land1 = @iv_land1 AND witht = @iv_witht AND wt_withcd = @iv_wcd
      INTO @lv.
    rv = xsdbool( lv = abap_true ).
  ENDMETHOD.

  METHOD bp_group.
    CLEAR rv.
    TRY.
        rv = mt_g2b[ ktokk = CONV ktokk( iv_ktokk ) ]-grouping.
      CATCH cx_sy_itab_line_not_found.
        CLEAR rv.
    ENDTRY.
  ENDMETHOD.

  METHOD bp_roles.
    LOOP AT mt_r2b INTO DATA(ls) WHERE ktokk = iv_ktokk.
      APPEND ls-role TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD title_key.
    CLEAR rv.
    IF iv_text IS INITIAL.
      RETURN.
    ENDIF.
    " Templates hold the title TEXT ("Company"); the API needs the key (0003).
    LOOP AT mt_ttl INTO DATA(ls).
      IF to_upper( CONV string( ls-txt ) ) = to_upper( CONV string( iv_text ) ).
        rv = ls-key.
        RETURN.
      ENDIF.
    ENDLOOP.
    IF iv_text CO '0123456789 '.
      rv = iv_text.
    ENDIF.
  ENDMETHOD.

  METHOD has_lfb1.
    SELECT SINGLE @abap_true FROM lfb1
      WHERE lifnr = @iv_lifnr AND bukrs = @iv_bukrs INTO @rv.
  ENDMETHOD.

  METHOD has_lfm1.
    SELECT SINGLE @abap_true FROM lfm1
      WHERE lifnr = @iv_lifnr AND ekorg = @iv_ekorg INTO @rv.
  ENDMETHOD.

  METHOD has_lfbw.
    SELECT SINGLE @abap_true FROM lfbw
      WHERE lifnr = @iv_lifnr AND bukrs = @iv_bukrs AND witht = @iv_witht INTO @rv.
  ENDMETHOD.


  METHOD has_wyt3.
    SELECT SINGLE @abap_true FROM wyt3
      WHERE lifnr = @iv_lifnr AND ekorg = @iv_ekorg AND parvw = @iv_parvw INTO @rv.
  ENDMETHOD.

  METHOD vend_exists.
    DATA lv TYPE abap_bool.
    SELECT SINGLE @abap_true FROM lfa1 WHERE lifnr = @iv_lifnr INTO @lv.
    rv = xsdbool( lv = abap_true ).
  ENDMETHOD.

  METHOD bp_exists.
    DATA lv TYPE abap_bool.
    CLEAR lv.
    SELECT SINGLE @abap_true FROM but000 WHERE partner = @iv_bp INTO @lv.
    rv = xsdbool( sy-subrc = 0 AND lv = abap_true ).
  ENDMETHOD.

  METHOD grp_external.
    DATA: lv_nr TYPE nrnr,
          lv_x  TYPE nriv-externind.
    CLEAR: rv, lv_nr, lv_x.
    IF iv_group IS INITIAL.
      RETURN.
    ENDIF.
    " The number range of the grouping, by the field's name at run time: a
    " release that names it otherwise answers "?", not a syntax error.
    TRY.
        SELECT SINGLE ('NRRNG') FROM tb001 WHERE bu_group = @iv_group INTO @lv_nr.
        IF sy-subrc <> 0.
          rv = '?'.
          RETURN.
        ENDIF.
      CATCH cx_root.
        rv = '?'.
        RETURN.
    ENDTRY.
    SELECT SINGLE externind FROM nriv
      WHERE object = 'BU_PARTNER' AND nrrangenr = @lv_nr INTO @lv_x.
    IF sy-subrc <> 0.
      rv = '?'.
      RETURN.
    ENDIF.
    rv = COND #( WHEN lv_x = abap_true THEN 'X' ELSE space ).
  ENDMETHOD.

  METHOD ktokk_external.
    DATA: lv_nk TYPE t077k-numkr,
          lv_kx TYPE nriv-externind.
    CLEAR: rv, lv_nk, lv_kx.
    SELECT SINGLE numkr FROM t077k WHERE ktokk = @iv_ktokk INTO @lv_nk.
    IF sy-subrc <> 0 OR lv_nk IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE externind FROM nriv
      WHERE object = 'KREDITOR' AND nrrangenr = @lv_nk INTO @lv_kx.
    IF sy-subrc = 0 AND lv_kx = abap_true.
      rv = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD vend_land1.
    SELECT SINGLE land1 FROM lfa1 WHERE lifnr = @iv_lifnr INTO @rv.
  ENDMETHOD.

  METHOD vend_pan.
    SELECT SINGLE j_1ipanno FROM lfa1 WHERE lifnr = @iv_lifnr INTO @rv.
  ENDMETHOD.

  METHOD vend_guid.
    SELECT SINGLE partner_guid FROM cvi_vend_link WHERE vendor = @iv_lifnr INTO @rv.
  ENDMETHOD.

  METHOD vend_bp.
    rv = bp_by_guid( vend_guid( iv_lifnr ) ).
  ENDMETHOD.

  METHOD tax_type_ok.
    DATA lv TYPE abap_bool.
    SELECT SINGLE @abap_true FROM tfktaxnumtype WHERE taxtype = @iv_type INTO @lv.
    rv = xsdbool( lv = abap_true ).
  ENDMETHOD.

  METHOD tax_types_of.
    DATA lt_t TYPE STANDARD TABLE OF bptaxtype WITH EMPTY KEY.
    DATA(lv_pat) = |{ iv_land }%|.
    SELECT taxtype FROM tfktaxnumtype WHERE taxtype LIKE @lv_pat
      ORDER BY taxtype INTO TABLE @lt_t.
    LOOP AT lt_t INTO DATA(lv_t).
      rv = COND #( WHEN rv IS INITIAL THEN |{ lv_t }| ELSE |{ rv }, { lv_t }| ).
    ENDLOOP.
  ENDMETHOD.

  METHOD ind_systems.
    " Rows without an industry system are left out: Cipla's TB038A has the
    " sectors 0009-0015 under system 0001 and again under a blank system,
    " and the sector was refused as ambiguous ("is in industry systems
    " 0001, " - production, sector 0010, 26.11.2026). A partner's industry
    " always belongs to a system.
    DATA lt_sys TYPE STANDARD TABLE OF bu_istype WITH EMPTY KEY.
    SELECT istype FROM tb038a WHERE ind_sector = @iv_sector AND istype <> @space
      ORDER BY istype INTO TABLE @lt_sys.
    LOOP AT lt_sys INTO DATA(lv_sys).
      APPEND CONV string( lv_sys ) TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD bp_banks.
    IF iv_partner IS INITIAL.
      RETURN.
    ENDIF.
    DATA lv_now TYPE timestamp.
    GET TIME STAMP FIELD lv_now.
    SELECT bkvid, banks, bankl, bankn, bk_valid_from, bk_valid_to FROM but0bk
      WHERE partner = @iv_partner ORDER BY bkvid INTO TABLE @DATA(lt_db).
    LOOP AT lt_db INTO DATA(ls_db).
      IF ( ls_db-bk_valid_from IS NOT INITIAL AND ls_db-bk_valid_from > lv_now )
      OR ( ls_db-bk_valid_to   IS NOT INITIAL AND ls_db-bk_valid_to   < lv_now ).
        CONTINUE.                               " not valid today
      ENDIF.
      APPEND VALUE #( bkvid = ls_db-bkvid banks = ls_db-banks
                      bankl = ls_db-bankl bankn = ls_db-bankn ) TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD bp_bank_next.
    rv = '0001'.
    IF iv_partner IS INITIAL.
      RETURN.
    ENDIF.
    SELECT bkvid FROM but0bk WHERE partner = @iv_partner INTO TABLE @DATA(lt_id).
    DATA lv_max TYPE i.
    LOOP AT lt_id INTO DATA(ls_id).
      IF ls_id-bkvid CO '0123456789' AND CONV i( ls_id-bkvid ) > lv_max.
        lv_max = CONV i( ls_id-bkvid ).
      ENDIF.
    ENDLOOP.
    rv = |{ lv_max + 1 WIDTH = 4 ALIGN = RIGHT PAD = '0' }|.
  ENDMETHOD.

  METHOD has_industry.
    IF iv_partner IS INITIAL.
      RETURN.
    ENDIF.
    DATA lv TYPE abap_bool.
    SELECT SINGLE @abap_true FROM but0is
      WHERE partner = @iv_partner AND istype = @iv_istype AND ind_sector = @iv_sector
      INTO @lv.
    rv = xsdbool( lv = abap_true ).
  ENDMETHOD.

  METHOD taxnum_of.
    CLEAR: ev_num, ev_numxl.
    IF iv_partner IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE taxnum, taxnumxl FROM dfkkbptaxnum
      WHERE partner = @iv_partner AND taxtype = @iv_type
      INTO (@ev_num, @ev_numxl).
    rv = xsdbool( sy-subrc = 0 ).
  ENDMETHOD.

  METHOD vend_by_guid.
    IF iv_guid IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE vendor FROM cvi_vend_link
      WHERE partner_guid = @iv_guid INTO @rv.
  ENDMETHOD.

  METHOD bp_by_guid.
    IF iv_guid IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE partner FROM but000
      WHERE partner_guid = @iv_guid INTO @rv.
  ENDMETHOD.

  METHOD vend_of.
    CLEAR: ev_lifnr, ev_from_bp.
    IF iv_in IS INITIAL.
      RETURN.
    ENDIF.

    " A vendor number wins - that is what the column asks for, and the same
    " digits can be a vendor and, separately, someone else's partner.
    IF vend_exists( iv_in ) = abap_true.
      ev_lifnr = iv_in.
      RETURN.
    ENDIF.

    " BUT000-PARTNER and LFA1-LIFNR are both CHAR 10 with the ALPHA exit,
    " so the number as it stands can be looked up either way round.
    SELECT SINGLE partner_guid FROM but000
      WHERE partner = @iv_in INTO @DATA(lv_guid).
    IF sy-subrc <> 0 OR lv_guid IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE vendor FROM cvi_vend_link
      WHERE partner_guid = @lv_guid INTO @ev_lifnr.
    IF ev_lifnr IS NOT INITIAL.
      ev_from_bp = iv_in.
    ENDIF.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* CVI poster - VALIDATE_SINGLE then MAINTAIN
*----------------------------------------------------------------------*
CLASS lcl_cvis DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS constructor IMPORTING io_log TYPE REF TO lcl_log.
    METHODS post
      IMPORTING iv_row  TYPE i
                iv_k1   TYPE clike OPTIONAL
                iv_k2   TYPE clike OPTIONAL
                iv_k3   TYPE clike OPTIONAL
                is_data TYPE cvis_ei_extern
      RETURNING VALUE(rv_ok) TYPE abap_bool.

    "! Commits, and says whether the update actually went through.
    "! BAPI_TRANSACTION_COMMIT reports a failed update in RETURN, and that
    "! was being thrown away everywhere it was called - so a row whose
    "! update terminated was still logged "Posted successfully". WAIT = X is
    "! what makes RETURN worth reading: the call comes back only once the
    "! update task has run.
    METHODS commit
      IMPORTING iv_row    TYPE i
                iv_k1     TYPE clike OPTIONAL
                iv_k2     TYPE clike OPTIONAL
                iv_k3     TYPE clike OPTIONAL
      RETURNING VALUE(rv) TYPE abap_bool.
  PRIVATE SECTION.
    " The business partner keeps a global memory for the logical unit of work
    " that has just been closed - including the save mode. A COMMIT does not
    " clear it, and the next row is then refused with "Parameter IV_X_SAVE is
    " ' ' for FM BUPA_CREATE_FROM_DATA. It should be 'A'". Initialising the
    " memory gives every row a clean start.
    METHODS reset_bp.
    "! Undo what is not committed and refresh the buffers of the business
    "! partner and the supplier API. A bare ROLLBACK WORK does not refresh
    "! them, and what one row left behind showed up on the next.
    METHODS discard.
    DATA mo_log TYPE REF TO lcl_log.
ENDCLASS.

CLASS lcl_cvis IMPLEMENTATION.

  METHOD constructor.
    mo_log = io_log.
  ENDMETHOD.

  METHOD reset_bp.
    TRY.
        CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
      CATCH cx_sy_dyn_call_illegal_func ##NO_HANDLER.
    ENDTRY.
    " The supplier and customer APIs keep a buffer of their own - "global
    " and current vendor buffer" - which neither BAPI_TRANSACTION_COMMIT nor
    " BAPI_TRANSACTION_ROLLBACK empties. Left there, the next new supplier
    " (temporary number ##1) was checked against the one just created: WY 111
    " "Supplier ##1 does not match interval of number range Z001" and
    " CVI_API 007 "Account group: Plausibility check failed" on every row
    " after the first, warnings only - the suppliers were created correctly
    " (Cipla, productive run 27.11.2026, rows 3 and 4; row 2 clean).
    " Called by name: a release without the method skips it.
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
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
    reset_bp( ).
  ENDMETHOD.

  METHOD commit.
    DATA ls_ret TYPE bapiret2.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING wait   = abap_true
      IMPORTING return = ls_ret.
    rv = xsdbool( ls_ret-type NA 'EAX' ).
    IF rv = abap_false.
      mo_log->add_ret( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
                       is_ret = ls_ret ).
      mo_log->add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
                   iv_ty = 'E'
                   iv_txt = 'The update did not go through - nothing was saved for this row' ).
    ENDIF.
  ENDMETHOD.

  METHOD post.
    rv_ok = abap_true.

    " ---- 0. a change names the partner by its GUID (HEADER). A vendor
    "      that has no business partner has none, and SAP answers every such
    "      row with "Business partner GUID is blank" (R11 119), which names
    "      neither the vendor nor the cure (Cipla, CRS, 15.12.2026).
    IF is_data-partner-header-object_task = gc_u
       AND is_data-partner-header-object_instance-bpartnerguid IS INITIAL
       AND is_data-partner-header-object_instance-bpartner IS INITIAL.
      mo_log->add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3 iv_ty = 'E'
                   iv_txt = |Vendor { iv_k1 } has no business partner linked to it (CVI_VEND_LINK) - | &&
                            |SAP cannot change it through the business partner interface. Synchronise the | &&
                            |vendor to a business partner first (MDS_LOAD_COCKPIT), then upload the row again| ).
      rv_ok = abap_false.
      RETURN.
    ENDIF.

    " ---- 1. validation. Runs in test AND productive mode. --------------
    "      ET_RETURN_MAP carries BAPISTRUCNAME / BAPIFLDNM so the user can be
    "      pointed at the offending template column.
    DATA lt_map TYPE mdg_bs_bp_msgmap_t.
    TRY.
        cl_md_bp_maintain=>validate_single(
          EXPORTING i_data        = is_data
          IMPORTING et_return_map = lt_map ).
      CATCH cx_root INTO DATA(lx1).
        discard( ).
        mo_log->add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
                     iv_ty = 'E' iv_txt = |Validation failed: { lx1->get_text( ) }| ).
        rv_ok = abap_false.
        RETURN.
    ENDTRY.
    " What the validation left in the buffers goes before the real posting
    " (Cipla, 27.11.2026). Same rule as ZFI_VEND_HONC since 20.11.2026. The
    " supplier API's own buffer is emptied in RESET_BP, after every row.
    discard( ).

    LOOP AT lt_map INTO DATA(ls_map) WHERE type CA 'EAX'.
      mo_log->add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
                   iv_ty  = ls_map-type iv_id = ls_map-id iv_no = ls_map-number
                   iv_st  = ls_map-bapistrucname iv_fl = ls_map-bapifldnm
                   iv_txt = ls_map-message ).
      rv_ok = abap_false.
    ENDLOOP.
    IF rv_ok = abap_false.
      RETURN.
    ENDIF.

    " ---- 2. maintain. I_TEST_RUN is honoured by the API itself. --------
    DATA: lt_data TYPE cvis_ei_extern_t,
          lt_ret  TYPE bapiretm.
    APPEND is_data TO lt_data.

    TRY.
        cl_md_bp_maintain=>maintain(
          EXPORTING i_data     = lt_data
                    i_test_run = p_test
          IMPORTING e_return   = lt_ret ).
      CATCH cx_root INTO DATA(lx2).
        discard( ).
        mo_log->add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
                     iv_ty = 'E' iv_txt = |Maintain failed: { lx2->get_text( ) }| ).
        rv_ok = abap_false.
        RETURN.
    ENDTRY.

    " BAPIRETM lines carry a nested message table; read it generically so a
    " release-dependent component name cannot break the program.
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
          mo_log->add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
                       iv_ty  = ls_r2-type iv_id = ls_r2-id iv_no = ls_r2-number
                       iv_fl  = ls_r2-field iv_txt = ls_r2-message ).
          rv_ok = abap_false.
        ELSEIF ls_r2-type = 'W'.
          " Warnings do not stop the posting, but they are what explains a
          " creation that went half way - a partner without its supplier.
          mo_log->add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
                       iv_ty  = ls_r2-type iv_id = ls_r2-id iv_no = ls_r2-number
                       iv_fl  = ls_r2-field iv_txt = ls_r2-message ).
        ENDIF.
      ENDLOOP.
    ENDLOOP.

    IF rv_ok = abap_false.
      discard( ).
      RETURN.
    ENDIF.

    IF p_test = abap_true.
      discard( ).
      mo_log->add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
                   iv_ty = 'S' iv_txt = 'Test run OK - would post' ).
    ELSE.
      " BAPI_TRANSACTION_COMMIT, not a bare COMMIT WORK: the business partner
      " hangs its own end-of-LUW processing off it. Its verdict decides what
      " the row is told - "Posted successfully" is only said once the update
      " has run and reported nothing against it.
      DATA(lv_done) = commit( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3 ).
      reset_bp( ).
      IF lv_done = abap_false.
        rv_ok = abap_false.
        RETURN.
      ENDIF.
      mo_log->add( iv_row = iv_row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_k3 = iv_k3
                   iv_ty = 'S' iv_txt = 'Posted successfully' ).
    ENDIF.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Handler interface and base
*----------------------------------------------------------------------*
INTERFACE lif_h.
  METHODS sheet     RETURNING VALUE(rv) TYPE string.
  METHODS run       IMPORTING it_row TYPE tt_row.
  "! The column a row is recognised by. A row whose key column is empty is
  "! passed over in silence - which is right for the blank lines at the
  "! bottom of a tab and wrong for a file whose columns are somewhere else,
  "! where every row is passed over and the run ends with nothing said. The
  "! column is named here so that the run can say which one it read.
  METHODS key_col   RETURNING VALUE(rv) TYPE i.
ENDINTERFACE.

CLASS lcl_base DEFINITION ABSTRACT.
  PUBLIC SECTION.
    " KEY_COL is deliberately not in the ABSTRACT list: LCL_BASE implements
    " it, returning column 2, and the handlers whose tab starts with the
    " vendor rather than with a label column redefine it. It needs no
    " declaration of its own here - INTERFACES has already declared it, and
    " an interface method may carry the tilde only on a REDEFINITION.
    INTERFACES lif_h ABSTRACT METHODS sheet run.
    METHODS constructor IMPORTING io_log TYPE REF TO lcl_log.
  PROTECTED SECTION.
    DATA: mo_log  TYPE REF TO lcl_log,
          mo_cfg  TYPE REF TO lcl_cfg,
          mo_cvis TYPE REF TO lcl_cvis.

    "! The vendor a key cell names, whether it holds the vendor number or
    "! the business partner number. An unknown number is handed back as it
    "! stands, so the caller's own "does not exist" check still speaks.
    METHODS key_lifnr
      IMPORTING is_row    TYPE ty_row
                iv_col    TYPE i
      RETURNING VALUE(rv) TYPE lifnr.

    "! An amount or a rate. TO_DEC hands back zero for a cell it cannot read
    "! - "1,00,000" written the Indian way, a stray "NA", a number Excel
    "! exported with a currency sign - and a rate read as zero is not a blank
    "! rate, it is a wrong posting. A cell that held something and converted
    "! to nothing is said so here rather than passed on in silence.
    METHODS dec_cell
      IMPORTING is_row    TYPE ty_row
                iv_col    TYPE i
                iv_what   TYPE clike
                iv_k1     TYPE clike OPTIONAL
                iv_k2     TYPE clike OPTIONAL
      RETURNING VALUE(rv) TYPE ty_dec.

    "! The same for a date. TO_DATE gives back an empty date both for a cell
    "! that is empty and for one it cannot read, and the two mean very
    "! different things to a validity period.
    METHODS date_cell
      IMPORTING is_row    TYPE ty_row
                iv_col    TYPE i
                iv_what   TYPE clike
                iv_k1     TYPE clike OPTIONAL
                iv_k2     TYPE clike OPTIONAL
      RETURNING VALUE(rv) TYPE d.

    METHODS header
      IMPORTING iv_lifnr TYPE lifnr
                iv_task  TYPE cmd_ei_object_task
                " A new partner whose grouping takes its number from
                " outside: the number it is created with.
                iv_bpartner TYPE bu_partner OPTIONAL
      " The GUID is handed back rather than read off the header again:
      " BUS_EI_INSTANCE-BPARTNERGUID is BU_PARTNER_GUID_BAPI, a CHAR 32
      " holding the hexadecimal digits, and the link table's PARTNER_GUID
      " is BU_PARTNER_GUID, a RAW 16. The two do not convert into one
      " another on their own.
      EXPORTING ev_guid  TYPE bu_partner_guid
      CHANGING  cs_data  TYPE cvis_ei_extern.


    "! Gross merge for LFBW.
    METHODS merge_wtax
      IMPORTING iv_lifnr TYPE lifnr
                iv_bukrs TYPE bukrs
      CHANGING  ct_wtax  TYPE vmds_ei_wtax_type_t.

    "! Gross merge for WYT3. Account groups auto-create LF/RS/WL pointing at
    "! the vendor itself - those must survive.
    METHODS merge_funcs
      IMPORTING iv_lifnr TYPE lifnr
                iv_ekorg TYPE ekorg
      CHANGING  ct_func  TYPE vmds_ei_functions_t.
ENDCLASS.

CLASS lcl_base IMPLEMENTATION.

  METHOD constructor.
    mo_log  = io_log.
    mo_cfg  = lcl_cfg=>get( ).
    mo_cvis = NEW lcl_cvis( io_log ).
  ENDMETHOD.

  " Column 2 on every tab that carries LIFNR there; redefined where the tab
  " starts with the vendor instead of with a label column.
  METHOD lif_h~key_col.
    rv = 2.
  ENDMETHOD.

  METHOD dec_cell.
    DATA(lv_txt) = lcl_util=>cell( is_row = is_row iv_col = iv_col ).
    IF lv_txt IS INITIAL.
      RETURN.
    ENDIF.
    rv = lcl_util=>to_dec( lv_txt ).
    IF rv IS INITIAL AND lv_txt CN ' 0.,-'.
      " Something was written there, and it was not a way of writing zero.
      mo_log->add( iv_row = is_row-row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_ty = 'W'
                   iv_txt = |"{ lv_txt }" in column { iv_col } is not a number - | &&
                            |{ iv_what } is sent as zero| ).
    ENDIF.
  ENDMETHOD.

  METHOD date_cell.
    DATA(lv_txt) = lcl_util=>cell( is_row = is_row iv_col = iv_col ).
    IF lv_txt IS INITIAL.
      RETURN.
    ENDIF.
    rv = lcl_util=>to_date( lv_txt ).
    IF rv IS INITIAL.
      mo_log->add( iv_row = is_row-row iv_k1 = iv_k1 iv_k2 = iv_k2 iv_ty = 'W'
                   iv_txt = |"{ lv_txt }" in column { iv_col } is not a date - | &&
                            |{ iv_what } is sent empty| ).
    ENDIF.
  ENDMETHOD.

  METHOD key_lifnr.
    rv = lcl_util=>lifnr( lcl_util=>cell( is_row = is_row iv_col = iv_col ) ).
    IF rv IS INITIAL.
      RETURN.
    ENDIF.

    DATA: lv_lifnr TYPE lifnr,
          lv_bp    TYPE bu_partner.
    mo_cfg->vend_of( EXPORTING iv_in      = rv
                     IMPORTING ev_lifnr   = lv_lifnr
                               ev_from_bp = lv_bp ).
    IF lv_bp IS INITIAL OR lv_lifnr IS INITIAL.
      RETURN.                            " a vendor number, or neither
    ENDIF.

    mo_log->add( iv_row = is_row-row iv_k1 = lv_lifnr iv_ty = 'I'
                 iv_txt = |{ rv ALPHA = OUT } is business partner | &&
                          |{ lv_bp ALPHA = OUT } - vendor | &&
                          |{ lv_lifnr ALPHA = OUT } is used| ).
    rv = lv_lifnr.
  ENDMETHOD.

  METHOD header.
    cs_data-vendor-header-object_instance-lifnr = iv_lifnr.
    cs_data-vendor-header-object_task           = iv_task.
    cs_data-partner-header-object_task          = iv_task.

    " The partner has to be identified in the message either way, or the API
    " answers "Specify at least one number for the business partner"
    " (message R11 123). A change names the partner by its GUID; a creation
    " has no number yet - it comes from the grouping's range - so it is
    " identified by a GUID generated here, which becomes the new partner's
    " PARTNER_GUID.
    DATA lv_guid TYPE bu_partner_guid.
    IF iv_task = gc_i.
      TRY.
          lv_guid = cl_system_uuid=>if_system_uuid_static~create_uuid_x16( ).
        CATCH cx_uuid_error.
          CLEAR lv_guid.
      ENDTRY.
    ELSE.
      lv_guid = mo_cfg->vend_guid( iv_lifnr ).
    ENDIF.
    IF lv_guid IS NOT INITIAL.
      cs_data-partner-header-object_instance-bpartnerguid = lv_guid.
    ENDIF.
    IF iv_task = gc_i AND iv_bpartner IS NOT INITIAL.
      cs_data-partner-header-object_instance-bpartner = iv_bpartner.
    ENDIF.
    ev_guid = lv_guid.
  ENDMETHOD.


  METHOD merge_wtax.
    SELECT witht, wt_withcd, wt_subjct, qsrec, wt_wtstcd,
           wt_exnr, wt_exrt, wt_wtexrs, wt_exdf, wt_exdt
      FROM lfbw WHERE lifnr = @iv_lifnr AND bukrs = @iv_bukrs
      INTO TABLE @DATA(lt_db).

    LOOP AT lt_db INTO DATA(ls_db).
      IF line_exists( ct_wtax[ data_key-witht = ls_db-witht ] ).
        CONTINUE.
      ENDIF.
      DATA ls_keep TYPE vmds_ei_wtax_type.
      CLEAR ls_keep.
      ls_keep-task           = gc_u.
      ls_keep-data_key-witht = ls_db-witht.
      lcl_util=>set( EXPORTING iv_comp = 'WT_WITHCD' iv_value = CONV string( ls_db-wt_withcd )
                     CHANGING cs_data = ls_keep-data cs_datax = ls_keep-datax ).
      lcl_util=>set( EXPORTING iv_comp = 'WT_SUBJCT' iv_value = CONV string( ls_db-wt_subjct )
                     CHANGING cs_data = ls_keep-data cs_datax = ls_keep-datax ).
      lcl_util=>set( EXPORTING iv_comp = 'QSREC' iv_value = CONV string( ls_db-qsrec )
                     CHANGING cs_data = ls_keep-data cs_datax = ls_keep-datax ).
      lcl_util=>set( EXPORTING iv_comp = 'WT_WTSTCD' iv_value = CONV string( ls_db-wt_wtstcd )
                     CHANGING cs_data = ls_keep-data cs_datax = ls_keep-datax ).
      lcl_util=>set( EXPORTING iv_comp = 'WT_EXNR' iv_value = CONV string( ls_db-wt_exnr )
                     CHANGING cs_data = ls_keep-data cs_datax = ls_keep-datax ).
      APPEND ls_keep TO ct_wtax.
    ENDLOOP.
  ENDMETHOD.

  METHOD merge_funcs.
    SELECT parvw, parza, lifn2, defpa
      FROM wyt3 WHERE lifnr = @iv_lifnr AND ekorg = @iv_ekorg
      INTO TABLE @DATA(lt_db).

    LOOP AT lt_db INTO DATA(ls_db).
      IF line_exists( ct_func[ data_key-parvw = ls_db-parvw
                               data_key-parza = ls_db-parza ] ).
        CONTINUE.
      ENDIF.
      DATA ls_keep TYPE vmds_ei_functions.
      CLEAR ls_keep.
      ls_keep-task           = gc_u.
      ls_keep-data_key-parvw = ls_db-parvw.
      ls_keep-data_key-parza = ls_db-parza.
      lcl_util=>set( EXPORTING iv_comp = 'PARTNER' iv_value = CONV string( ls_db-lifn2 )
                     CHANGING cs_data = ls_keep-data cs_datax = ls_keep-datax ).
      lcl_util=>set( EXPORTING iv_comp = 'DEFPA' iv_value = CONV string( ls_db-defpa )
                     CHANGING cs_data = ls_keep-data cs_datax = ls_keep-datax ).
      APPEND ls_keep TO ct_func.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Tab 1 - Vendor creation for All CC  (66 columns, data from row 4)
*----------------------------------------------------------------------*
CLASS lcl_h_create DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~key_col   REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
  PRIVATE SECTION.
    METHODS fill_partner IMPORTING is_row TYPE ty_row iv_ktokk TYPE ktokk
                                   iv_lifnr TYPE lifnr OPTIONAL
                         EXPORTING ev_bad  TYPE abap_bool
                         CHANGING  cs_data TYPE cvis_ei_extern.
    METHODS fill_central IMPORTING is_row TYPE ty_row
                         CHANGING  cs_data TYPE cvis_ei_extern.
    "! Tax number 3, tax number 5 and the VAT registration number, as the
    "! business partner's tax numbers.
    METHODS fill_tax     IMPORTING is_row   TYPE ty_row
                                   iv_lifnr TYPE lifnr OPTIONAL
                         EXPORTING ev_bad   TYPE abap_bool
                         CHANGING  cs_data  TYPE cvis_ei_extern.
    "! Column 40, the business partner's industry sector (BP > Industries).
    METHODS fill_industry IMPORTING is_row   TYPE ty_row
                                    iv_lifnr TYPE lifnr OPTIONAL
                          EXPORTING ev_bad   TYPE abap_bool
                          CHANGING  cs_data  TYPE cvis_ei_extern.
ENDCLASS.

CLASS lcl_h_create IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_create. ENDMETHOD.
  METHOD lif_h~key_col.   rv = 5. ENDMETHOD.

  METHOD fill_partner.
    CLEAR ev_bad.
    " A number in column 2 that is a vendor makes the row a change (see
    " LIF_H~RUN): the partner has its category, grouping, name, roles and
    " address already.
    DATA(lv_exists) = xsdbool( iv_lifnr IS NOT INITIAL AND mo_cfg->vend_exists( iv_lifnr ) = abap_true ).
    DATA(lv_bp)     = COND bu_partner( WHEN lv_exists = abap_true THEN mo_cfg->vend_bp( iv_lifnr ) ).

    IF lv_exists = abap_false.
      " --- BP central ------------------------------------------------------
      " BP_CONTROL holds the control fields CATEGORY and GROUPING. It has no
      " DATAX counterpart - BUS_EI_BUPA_CENTRAL_DATA_XFLAG contains only
      " BP_CENTRALDATA, BP_PERSON and BP_ORGANIZATION - so these are simply set.
      cs_data-partner-central_data-common-data-bp_control-category = '2'.  " organisation
      cs_data-partner-central_data-common-data-bp_control-grouping = mo_cfg->bp_group( iv_ktokk ).

      DATA(lv_title) = mo_cfg->title_key( lcl_util=>cell( is_row = is_row iv_col = 6 ) ).

      lcl_util=>set( EXPORTING iv_comp = 'TITLE_KEY' iv_value = CONV string( lv_title )
                     CHANGING  cs_data  = cs_data-partner-central_data-common-data-bp_centraldata
                               cs_datax = cs_data-partner-central_data-common-datax-bp_centraldata ).
      lcl_util=>set( EXPORTING iv_comp = 'SEARCHTERM1' iv_value = lcl_util=>cell( is_row = is_row iv_col = 11 )
                     CHANGING  cs_data  = cs_data-partner-central_data-common-data-bp_centraldata
                               cs_datax = cs_data-partner-central_data-common-datax-bp_centraldata ).
      lcl_util=>set( EXPORTING iv_comp = 'SEARCHTERM2' iv_value = lcl_util=>cell( is_row = is_row iv_col = 12 )
                     CHANGING  cs_data  = cs_data-partner-central_data-common-data-bp_centraldata
                               cs_datax = cs_data-partner-central_data-common-datax-bp_centraldata ).

      DATA(lt_name) = VALUE string_table( ( |NAME1;7| ) ( |NAME2;8| ) ( |NAME3;9| ) ( |NAME4;10| ) ).
      LOOP AT lt_name INTO DATA(lv_p).
        SPLIT lv_p AT ';' INTO DATA(lv_f) DATA(lv_c).
        lcl_util=>set( EXPORTING iv_comp = lv_f iv_value = lcl_util=>cell( is_row = is_row iv_col = CONV i( lv_c ) )
                       CHANGING  cs_data  = cs_data-partner-central_data-common-data-bp_organization
                                 cs_datax = cs_data-partner-central_data-common-datax-bp_organization ).
      ENDLOOP.
    ENDIF.

    " --- roles, from CVIC_VEND_TO_BP2 (every group maps to FLVN00+FLVN01) --
    "     DATA_KEY is an element of type BU_ROLE, not a structure.
    "     A partner that exists gets only the roles it does not have.
    DATA ls_role TYPE bus_ei_bupa_roles.
    DATA lv_has  TYPE abap_bool.
    LOOP AT mo_cfg->bp_roles( iv_ktokk ) INTO DATA(lv_role).
      CLEAR: ls_role, lv_has.
      IF lv_exists = abap_true AND lv_bp IS NOT INITIAL.
        SELECT SINGLE @abap_true FROM but100
          WHERE partner = @lv_bp AND rltyp = @lv_role INTO @lv_has.
        IF sy-subrc = 0 AND lv_has = abap_true.
          CONTINUE.
        ENDIF.
      ENDIF.
      ls_role-task     = gc_i.
      ls_role-data_key = lv_role.
      APPEND ls_role TO cs_data-partner-central_data-role-roles.
    ENDLOOP.

    " A vendor that exists keeps its name, its address and its numbers: this
    " tab adds company code, purchasing, bank and tax data to it. Sent here,
    " they went as NEW (task I) - a second address for the partner, with the
    " row's numbers as its default ones. The tab "Address update" changes
    " name and address. The row says so when it carries such cells.
    IF lv_exists = abap_true.
      DATA lv_cc   TYPE i.
      DATA lv_fill TYPE abap_bool.
      CLEAR: lv_cc, lv_fill.
      DO 26 TIMES.
        lv_cc = sy-index + 5.                  " columns 6 to 31
        IF lcl_util=>cell( is_row = is_row iv_col = lv_cc ) IS NOT INITIAL.
          lv_fill = abap_true.
          EXIT.
        ENDIF.
      ENDDO.
      IF lv_fill = abap_true.
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'I' iv_st = 'ADDRESS'
                     iv_txt = |Vendor { iv_lifnr ALPHA = OUT } exists: its name, address, telephone and e-mail | &&
                              |(columns 6 to 31) are left as they are - tab "{ gc_sh_adr }" changes name and address| ).
      ENDIF.
      RETURN.
    ENDIF.

    " --- address ---------------------------------------------------------
    DATA ls_adr TYPE bus_ei_bupa_address.
    CLEAR ls_adr.
    ls_adr-task = gc_i.

    DATA(lt_post) = VALUE string_table(
      ( |STR_SUPPL1;13| ) ( |STR_SUPPL2;14| ) ( |STREET;15| ) ( |STR_SUPPL3;16| )
      ( |DISTRICT;17| )   ( |POSTL_COD1;18| ) ( |CITY;19| )   ( |COUNTRY;20| )
      ( |REGION;21| ) ).
    LOOP AT lt_post INTO DATA(lv_pp).
      SPLIT lv_pp AT ';' INTO DATA(lv_pf) DATA(lv_pc).
      lcl_util=>set( EXPORTING iv_comp = lv_pf iv_value = lcl_util=>cell( is_row = is_row iv_col = CONV i( lv_pc ) )
                     CHANGING  cs_data  = ls_adr-data-postal-data
                               cs_datax = ls_adr-data-postal-datax ).
    ENDLOOP.

    " The language (column 22) is set on its own. LANGU is one character and
    " holds SAP's own key; the templates carry the two letter ISO code. Sent
    " through the generic path the code would be read as a flag written out
    " in full - NO, the code for Norwegian, clears the field and JA, the code
    " for Japanese, sets it to X - and whatever survived that would be cut to
    " its first letter, which files ES under English and SV under Spanish.
    DATA(lv_lgin) = lcl_util=>cell( is_row = is_row iv_col = 22 ).
    IF lv_lgin IS NOT INITIAL.
      DATA(lv_spras) = lcl_util=>lang( lv_lgin ).
      IF lv_spras IS INITIAL.
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'W'
                     iv_st = 'ADDRESS' iv_fl = 'LANGU'
                     iv_txt = |"{ lv_lgin }" is not a language key (column 22) - | &&
                              |the address keeps the language it would get by default| ).
      ELSE.
        lcl_util=>set( EXPORTING iv_comp = 'LANGU' iv_value = CONV string( lv_spras )
                       CHANGING  cs_data  = ls_adr-data-postal-data
                                 cs_datax = ls_adr-data-postal-datax ).
      ENDIF.
    ENDIF.

    " India's postal codes are six digits, Spain's five, and SAP tests the
    " one against the other. A row that gives a postal code but leaves the
    " country cell empty sends no country at all, and the code is then
    " measured against the wrong country - "Postal code has the wrong
    " length" on a perfectly good six digit code. The country the supplier
    " already has is sent with it.
    IF ls_adr-data-postal-datax-postl_cod1 = abap_true
       AND ls_adr-data-postal-datax-country <> abap_true.
      DATA(lv_land) = mo_cfg->vend_land1( iv_lifnr ).
      IF lv_land IS INITIAL.
        ev_bad = abap_true.
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E'
                     iv_st = 'ADDRESS' iv_fl = 'COUNTRY'
                     iv_txt = 'A postal code needs its country - fill the country key column (20)' ).
      ELSE.
        ls_adr-data-postal-data-country  = lv_land.
        ls_adr-data-postal-datax-country = abap_true.
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'I'
                     iv_st = 'ADDRESS' iv_fl = 'COUNTRY'
                     iv_txt = |No country in this row - the postal code is checked against { lv_land }| ).
      ENDIF.
    ENDIF.

    " telephone / mobile - "number column;extension column;mobile flag"
    DATA: ls_tel TYPE bus_ei_bupa_telephone,
          ls_fax TYPE bus_ei_bupa_fax,
          ls_smt TYPE bus_ei_bupa_smtp,
          lt_tel TYPE string_table.

    " R_3_USER is NOT a flag. SAP's own CL_ADDR_MAP=>CONVERT_ADTEL_TO_TELEPHONE
    " reads it as a number and accepts four values and no others:
    "
    "   CASE is_adtel-r3_user.
    "     WHEN space OR '1'.  CLEAR rs_telephone-mobile_phone.
    "     WHEN '2'   OR '3'.  rs_telephone-mobile_phone = c_true.
    "     WHEN OTHERS.        MESSAGE x890(am) WITH 'ADTEL-R3_USER'.
    "   ENDCASE.
    "
    " An X there is WHEN OTHERS, and that MESSAGE is type X: the whole
    " transaction goes down with MESSAGE_TYPE_X, "Internal error - value
    " range of ADTEL-R3_USER", before anything is written. 3 is the mobile.
    " "number column;extension column;M when the column is a mobile"
    lt_tel = VALUE #( ( `23;24;` ) ( `25;26;` ) ( `27;;M` ) ( `28;;M` ) ).

    LOOP AT lt_tel INTO DATA(lv_tp).
      SPLIT lv_tp AT ';' INTO DATA(lv_n) DATA(lv_x) DATA(lv_u).
      DATA(lv_num) = lcl_util=>cell( is_row = is_row iv_col = CONV i( lv_n ) ).
      IF lv_num IS INITIAL.
        CONTINUE.
      ENDIF.
      CLEAR ls_tel.
      ls_tel-contact-task           = gc_i.
      ls_tel-contact-data-telephone = lv_num.
      IF lv_x IS NOT INITIAL.
        ls_tel-contact-data-extension = lcl_util=>cell( is_row = is_row iv_col = CONV i( lv_x ) ).
      ENDIF.
      IF lv_u = 'M'.
        ls_tel-contact-data-r_3_user = gc_mobile.
      ENDIF.
      IF lv_n = '23'.
        ls_tel-contact-data-std_no = abap_true.
      ENDIF.
      APPEND ls_tel TO ls_adr-data-communication-phone-phone.
    ENDLOOP.

    DATA(lv_fax) = lcl_util=>cell( is_row = is_row iv_col = 29 ).
    IF lv_fax IS NOT INITIAL.
      CLEAR ls_fax.
      ls_fax-contact-task        = gc_i.
      ls_fax-contact-data-fax    = lv_fax.
      ls_fax-contact-data-std_no = abap_true.
      APPEND ls_fax TO ls_adr-data-communication-fax-fax.
    ENDIF.

    DO 2 TIMES.
      DATA lv_mc TYPE i.
      lv_mc = COND #( WHEN sy-index = 1 THEN 30 ELSE 31 ).
      DATA(lv_mail) = lcl_util=>cell( is_row = is_row iv_col = lv_mc ).
      IF lv_mail IS INITIAL.
        CONTINUE.
      ENDIF.
      CLEAR ls_smt.
      ls_smt-contact-task        = gc_i.
      ls_smt-contact-data-e_mail = lv_mail.
      IF sy-index = 1.
        ls_smt-contact-data-std_no = abap_true.
      ENDIF.
      APPEND ls_smt TO ls_adr-data-communication-smtp-smtp.
    ENDDO.

    APPEND ls_adr TO cs_data-partner-central_data-address-addresses.
  ENDMETHOD.

  METHOD fill_central.
    " "FIELD;column;length" - a length means the field's domain carries the
    " ALPHA exit, so a numeric value is zero-padded to that length before it
    " goes to the API. The LENGTH matters, not just the fact of the exit:
    " KUNNR is CHAR 10 and VBUND is CHAR 6, so they pad differently.
    "   KUNNR  domain KUNNR  - ALPHA, 10
    "   VBUND  domain RCOMP  - ALPHA, 6
    " KONZS, J_1I* and VEN_CLASS have no conversion exit and are passed
    " through unchanged.
    "
    " Column 40 was BRSCH, the supplier's industry key. Cipla's template of
    " November 2026 heads it IND_SECTOR: it is the business partner's
    " industry sector, which FILL_INDUSTRY sends - LFA1-BRSCH is not written.
    "
    " STCD3, STCD5 and STCEG (columns 35 to 37) are not sent here. Written
    " into the supplier they reached LFA1 and nothing else: SE16N showed the
    " number, transaction BP showed no tax number at all, and the next save
    " in BP - which maps the partner's tax numbers onto LFA1 - could lose it.
    " FILL_TAX sends them to the business partner instead.
    DATA(lt_map) = VALUE string_table(
      ( |KTOKK;5;|  ) ( |KUNNR;32;10| ) ( |VBUND;33;6| ) ( |KONZS;34;| )
      ( |J_1KFTBUS;38;| )
      ( |STENR;39;| )
      " CIN - LFA1 fields, confirmed present in VMDS_EI_VMD_CENTRAL
      ( |VEN_CLASS;55;| ) ( |J_1ISSIST;56;| ) ( |J_1IPANNO;57;| ) ).

    LOOP AT lt_map INTO DATA(lv_p).
      SPLIT lv_p AT ';' INTO DATA(lv_f) DATA(lv_c) DATA(lv_a).
      DATA(lv_v) = lcl_util=>cell( is_row = is_row iv_col = CONV i( lv_c ) ).
      IF lv_a IS NOT INITIAL.
        lv_v = lcl_util=>alpha( iv_in = lv_v iv_len = CONV i( lv_a ) ).
      ENDIF.
      lcl_util=>set( EXPORTING iv_comp = lv_f iv_value = lv_v
                     CHANGING  cs_data  = cs_data-vendor-central_data-central-data
                               cs_datax = cs_data-vendor-central_data-central-datax ).
    ENDLOOP.
  ENDMETHOD.

  METHOD fill_industry.
    " The business partner's industry sector, filed under an industry
    " system (TB038A): BP > Industries, table BUT0IS. The cell gives the
    " sector ("0001"); the system is the one that holds it. Where several
    " systems hold the same sector the cell names the system as well,
    " SYSTEM/SECTOR. A new partner's industry is its standard one.
    CLEAR ev_bad.
    DATA(lv_cell) = to_upper( condense( lcl_util=>cell( is_row = is_row iv_col = 40 ) ) ).
    IF lv_cell IS INITIAL.
      RETURN.
    ENDIF.

    DATA: lv_sys TYPE bu_istype,
          lv_sec TYPE bu_indsect.
    IF lv_cell CA '/'.
      SPLIT lv_cell AT '/' INTO DATA(lv_s1) DATA(lv_s2).
      lv_sys = condense( lv_s1 ).
      lv_sec = condense( lv_s2 ).
    ELSE.
      lv_sec = lv_cell.
    ENDIF.

    DATA(lt_sys) = mo_cfg->ind_systems( lv_sec ).
    DATA lv_list TYPE string.
    LOOP AT lt_sys INTO DATA(lv_one).
      lv_list = COND #( WHEN lv_list IS INITIAL THEN lv_one ELSE |{ lv_list }, { lv_one }| ).
    ENDLOOP.
    IF lt_sys IS INITIAL.
      mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E'
                   iv_st = 'INDUSTRY' iv_fl = 'IND_SECTOR'
                   iv_txt = |Industry sector "{ lv_sec }" (column 40) is in no industry system | &&
                            |(TB038A) - maintain it, or correct the file| ).
      ev_bad = abap_true.
      RETURN.
    ENDIF.
    DATA(lv_first) = lt_sys[ 1 ].
    IF lv_sys IS INITIAL.
      IF lines( lt_sys ) > 1.
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E'
                     iv_st = 'INDUSTRY' iv_fl = 'IND_SECTOR'
                     iv_txt = |Industry sector "{ lv_sec }" (column 40) is in industry systems | &&
                              |{ lv_list } - write it as SYSTEM/SECTOR, e.g. { lv_first }/{ lv_sec }| ).
        ev_bad = abap_true.
        RETURN.
      ENDIF.
      lv_sys = lv_first.
    ELSE.
      DATA(lv_want) = CONV string( lv_sys ).
      IF NOT line_exists( lt_sys[ table_line = lv_want ] ).
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E'
                     iv_st = 'INDUSTRY' iv_fl = 'IND_SECTOR'
                     iv_txt = |Industry sector "{ lv_sec }" (column 40) is not in industry system | &&
                              |{ lv_sys } - it is in { lv_list }| ).
        ev_bad = abap_true.
        RETURN.
      ENDIF.
    ENDIF.

    " Already there - nothing to send. A second insert would be refused.
    DATA lv_bp TYPE bu_partner.
    IF iv_lifnr IS NOT INITIAL.
      lv_bp = mo_cfg->vend_bp( iv_lifnr ).
    ENDIF.
    IF mo_cfg->has_industry( iv_partner = lv_bp iv_istype = lv_sys iv_sector = lv_sec ) = abap_true.
      RETURN.
    ENDIF.

    DATA ls_is TYPE bus_ei_bupa_industrysector.
    CLEAR ls_is.
    ls_is-task                = gc_i.
    ls_is-data_key-keysystem  = lv_sys.
    ls_is-data_key-ind_sector = lv_sec.
    IF lv_bp IS INITIAL.
      ls_is-data-ind_default  = abap_true.
      ls_is-datax-ind_default = abap_true.
    ENDIF.
    APPEND ls_is TO cs_data-partner-central_data-industry-industries.
  ENDMETHOD.

  METHOD fill_tax.
    " In S/4HANA a tax number belongs to the business partner, filed under a
    " tax number category: the country and a digit, the digit saying which
    " LFA1 field CVI fills from it - IN3 for India's tax number 3 (GSTIN),
    " IN0 for a VAT registration number. The category has to exist in
    " TFKTAXNUMTYPE; where it does not, the partner cannot hold the number
    " and the row says so instead of writing it where BP does not look.
    "   "field;column;digit of the category" - the same order as FILL_CENTRAL
    CLEAR ev_bad.
    DATA(lt_tax) = VALUE string_table( ( |STCD3;35;3| ) ( |STCD5;36;5| ) ( |STCEG;37;0| ) ).
    DATA: lv_land TYPE land1,
          lv_bp   TYPE bu_partner,
          lv_look TYPE abap_bool.

    LOOP AT lt_tax INTO DATA(lv_t).
      SPLIT lv_t AT ';' INTO DATA(lv_f) DATA(lv_c) DATA(lv_d).
      DATA(lv_v) = lcl_util=>cell( is_row = is_row iv_col = CONV i( lv_c ) ).
      IF lv_v IS INITIAL.
        CONTINUE.
      ENDIF.

      " Country and partner are looked up once, and only for a row that
      " carries a tax number.
      IF lv_look = abap_false.
        lv_look = abap_true.
        lv_land = to_upper( lcl_util=>cell( is_row = is_row iv_col = 20 ) ).
        IF iv_lifnr IS NOT INITIAL.
          IF lv_land IS INITIAL.
            lv_land = mo_cfg->vend_land1( iv_lifnr ).
          ENDIF.
          lv_bp = mo_cfg->vend_bp( iv_lifnr ).
        ENDIF.
      ENDIF.
      IF lv_land IS INITIAL.
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E'
                     iv_st = 'TAXNUMBER' iv_fl = lv_f
                     iv_txt = |{ lv_f } (column { lv_c }) needs the supplier's country (column 20) - | &&
                              |the tax number category is chosen by country| ).
        ev_bad = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_type) = CONV bptaxtype( |{ lv_land }{ lv_d }| ).
      IF mo_cfg->tax_type_ok( lv_type ) = abap_false.
        " Say which categories the country does have: Kenya, Morocco and
        " Uganda have no xx0, the UAE no AE3 - the number then belongs in
        " another column, or the category has to be maintained.
        DATA(lv_have) = mo_cfg->tax_types_of( lv_land ).
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E'
                     iv_st = 'TAXNUMBER' iv_fl = lv_f
                     iv_txt = |{ lv_f } "{ lv_v }" (column { lv_c }): the business partner files it | &&
                              |under tax number category { lv_type }, which does not exist. | &&
                              |{ lv_land } has: { COND string( WHEN lv_have IS INITIAL THEN `none`
                                                              ELSE lv_have ) } - put the number in | &&
                              |the column of one of those, or maintain { lv_type } (Business Partner > | &&
                              |Basic Settings > Tax Numbers > Maintain Tax Number Categories)| ).
        ev_bad = abap_true.
        CONTINUE.
      ENDIF.

      DATA: lv_old   TYPE bptaxnum,
            lv_oldxl TYPE bptaxnumxl.
      DATA(lv_has) = mo_cfg->taxnum_of( EXPORTING iv_partner = lv_bp iv_type = lv_type
                                        IMPORTING ev_num     = lv_old ev_numxl = lv_oldxl ).
      DATA ls_tx TYPE bus_ei_bupa_taxnumber.
      CLEAR ls_tx.
      ls_tx-data_key-taxtype = lv_type.
      IF lv_v = gc_clear.
        IF lv_has = abap_false.
          CONTINUE.                              " nothing there to remove
        ENDIF.
        ls_tx-task               = gc_d.
        ls_tx-data_key-taxnumber = lv_old.
        ls_tx-data_key-taxnumxl  = lv_oldxl.
      ELSE.
        ls_tx-task = COND #( WHEN lv_has = abap_true THEN gc_u ELSE gc_i ).
        " Up to 20 characters the number is TAXNUM; longer ones only fit
        " TAXNUMXL, which is where BP itself keeps them.
        IF strlen( lv_v ) > 20.
          ls_tx-data_key-taxnumxl  = lv_v.
        ELSE.
          ls_tx-data_key-taxnumber = lv_v.
        ENDIF.
      ENDIF.
      APPEND ls_tx TO cs_data-partner-central_data-taxnumber-taxnumbers.
    ENDLOOP.
  ENDMETHOD.

  METHOD lif_h~run.
    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_lifnr) = key_lifnr( is_row = ls_row iv_col = 2 ).
      DATA(lv_bukrs) = CONV bukrs( lcl_util=>cell( is_row = ls_row iv_col = 3 ) ).
      DATA(lv_ekorg) = CONV ekorg( lcl_util=>cell( is_row = ls_row iv_col = 4 ) ).
      DATA(lv_ktokk) = CONV ktokk( to_upper( lcl_util=>cell( is_row = ls_row iv_col = 5 ) ) ).

      IF lv_ktokk IS INITIAL AND lv_bukrs IS INITIAL.
        CONTINUE.
      ENDIF.

      " ---- validation before anything is built ----
      DATA lv_bad TYPE abap_bool.
      CLEAR lv_bad.

      " IS INITIAL takes a data object, not an expression, so the derived
      " BP grouping is read into a variable first.
      DATA lv_grp TYPE bu_group.
      CLEAR lv_grp.
      IF lv_ktokk IS NOT INITIAL.
        lv_grp = mo_cfg->bp_group( lv_ktokk ).
      ENDIF.

      IF mo_cfg->ok_ktokk( lv_ktokk ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_ty = 'E'
                     iv_txt = |Account group { lv_ktokk } does not exist (column 5, KTOKK)| ).
        lv_bad = abap_true.
      ELSEIF lv_grp IS INITIAL.
        mo_log->add( iv_row = ls_row-row iv_ty = 'E'
                     iv_txt = |Account group { lv_ktokk } has no BP grouping in CVIC_VEND_TO_BP1| ).
        lv_bad = abap_true.
      ENDIF.
      IF mo_cfg->ok_bukrs( lv_bukrs ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k2 = lv_bukrs iv_ty = 'E'
                     iv_txt = |Company code { lv_bukrs } does not exist (column 3, BUKRS)| ).
        lv_bad = abap_true.
      ENDIF.
      IF lv_ekorg IS NOT INITIAL AND mo_cfg->ok_ekorg( lv_ekorg ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k3 = lv_ekorg iv_ty = 'E'
                     iv_txt = |Purchasing organisation { lv_ekorg } does not exist (column 4, EKORG)| ).
        lv_bad = abap_true.
      ENDIF.

      DATA(lv_akont) = lcl_util=>gl( lcl_util=>cell( is_row = ls_row iv_col = 47 ) ).
      IF lv_akont IS INITIAL.
        mo_log->add( iv_row = ls_row-row iv_ty = 'E'
                     iv_txt = 'Reconciliation account is mandatory (column 47, AKONT)' ).
        lv_bad = abap_true.
      ELSEIF mo_cfg->ok_akont( iv_bukrs = lv_bukrs iv_saknr = lv_akont ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k2 = lv_bukrs iv_ty = 'E'
                     iv_txt = |{ lv_akont } is not a vendor reconciliation account in { lv_bukrs } (column 47)| ).
        lv_bad = abap_true.
      ENDIF.

      DATA(lv_banks) = to_upper( lcl_util=>cell( is_row = ls_row iv_col = 41 ) ).
      DATA(lv_bankl) = lcl_util=>cell( is_row = ls_row iv_col = 42 ).
      DATA(lv_bankn) = lcl_util=>cell( is_row = ls_row iv_col = 43 ).
      IF lv_bankl IS NOT INITIAL
         AND mo_cfg->ok_bankl( iv_banks = lv_banks iv_bankl = lv_bankl ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_ty = 'E'
                     iv_txt = |Bank key { lv_banks }/{ lv_bankl } does not exist - create it first (tab "BANK Key creation")| ).
        lv_bad = abap_true.
      ENDIF.

      " GST vendor classification: one character. A longer value was cut to
      " its first character - a GSTIN "27AAACB3262C3Z5" in this column made
      " the vendor class 2, Special Economic Zone in S/4HANA, and the GSTIN
      " reached no tax number (Cipla production, 26.11.2026).
      DATA(lv_vclass) = lcl_util=>cell( is_row = ls_row iv_col = 55 ).
      IF lv_vclass IS NOT INITIAL.
        DATA(lt_vclass) = mo_cfg->ven_classes( ).
        DATA(lv_vc_ok) = xsdbool( strlen( lv_vclass ) = 1 ).
        IF lv_vc_ok = abap_true AND lt_vclass IS NOT INITIAL.
          lv_vc_ok = abap_false.
          LOOP AT lt_vclass INTO DATA(lv_vc_one).
            IF lv_vc_one CP |{ lv_vclass } = *|.
              lv_vc_ok = abap_true.
              EXIT.
            ENDIF.
          ENDLOOP.
        ENDIF.
        IF lv_vc_ok = abap_false.
          mo_log->add( iv_row = ls_row-row iv_ty = 'E' iv_st = 'VENDOR' iv_fl = 'VEN_CLASS'
                       iv_txt = |"{ lv_vclass }" is not a GST vendor classification (column 55, VEN_CLASS)| &&
                                COND string( WHEN strlen( lv_vclass ) = 15
                                             THEN ` - it is a GSTIN: put it in column 35 (STCD3)` ) &&
                                | - allowed: { concat_lines_of( table = lt_vclass sep = `; ` ) }| ).
          lv_bad = abap_true.
        ENDIF.
      ENDIF.

      " A number in column 2 that is no vendor yet: a vendor to be created
      " with that number - the employee vendors of account group Z008,
      " numbered by employee code. Until 15.12.2026 every number in column 2
      " was taken for an existing vendor and sent as a change: the partner
      " had no GUID and SAP answered "Business partner GUID is blank"
      " (R11 119) for every row (Cipla, CRS, employee creation template,
      " vendors 177268 / 176498 / 178103 / 177733).
      DATA: lv_newext TYPE abap_bool,
            lv_newbp  TYPE bu_partner.
      CLEAR: lv_newext, lv_newbp.
      " What the program read about the number range of the BP grouping
      " (X external, space internal, ? not readable) - for the log only.
      DATA lv_gkind TYPE c LENGTH 1.
      CLEAR lv_gkind.
      IF lv_bad = abap_false AND lv_lifnr IS NOT INITIAL
         AND mo_cfg->vend_exists( CONV lifnr( lv_lifnr ) ) = abap_false.
        DATA(lv_gext) = mo_cfg->grp_external( lv_grp ).
        DATA(lv_kext) = mo_cfg->ktokk_external( lv_ktokk ).
        IF mo_cfg->bp_exists( CONV bu_partner( lv_lifnr ) ) = abap_true.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'E'
                       iv_txt = |Vendor { lv_lifnr ALPHA = OUT } does not exist, but a business partner of | &&
                                |that number does - a new vendor cannot be created under it. Give that | &&
                                |business partner the vendor roles in BP, or use another number (column 2, LIFNR)| ).
          lv_bad = abap_true.
        ELSEIF lv_gext = 'X' OR lv_kext = abap_true.
          lv_newext = abap_true.
          lv_gkind  = lv_gext.
          " The partner takes the vendor's number - always. Until 18.12.2026
          " it did so only where the program had read the grouping's number
          " range as external; otherwise SAP numbered the partner itself:
          " vendors 177269 / 176497 / 178104 / 177732 got partners 161024 to
          " 161027 (Cipla, CRS), and BP did not find the employee code. A
          " vendor and its partner under two numbers is not what anybody
          " asked for. SAP decides whether the grouping takes the number: a
          " grouping that numbers itself refuses the row, and the log says
          " what to change (see below the post).
          lv_newbp = lv_lifnr.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'I'
                       iv_txt = |Vendor { lv_lifnr ALPHA = OUT } does not exist yet: it is created with this | &&
                                |number, and so is its business partner (account group { lv_ktokk }, BP | &&
                                |grouping { lv_grp })| ).
        ELSE.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'E'
                       iv_txt = |Vendor { lv_lifnr ALPHA = OUT } does not exist, and it cannot be created with | &&
                                |this number: account group { lv_ktokk } and BP grouping { lv_grp } | &&
                                COND string( WHEN lv_gext = '?'
                                             THEN `(number range of the grouping could not be read) `
                                             ELSE `assign their numbers themselves ` ) &&
                                |- leave column 2 (LIFNR) empty for a new vendor, or correct the number| ).
          lv_bad = abap_true.
        ENDIF.
      ENDIF.

      IF lv_bad = abap_true.
        IF p_stop = abap_true.
          EXIT.
        ENDIF.
        CONTINUE.
      ENDIF.

      " ---- build ----
      DATA ls_data TYPE cvis_ei_extern.
      CLEAR ls_data.
      DATA lv_guid TYPE bu_partner_guid.
      CLEAR lv_guid.
      header( EXPORTING iv_lifnr    = lv_lifnr
                        iv_task     = COND #( WHEN lv_lifnr IS INITIAL OR lv_newext = abap_true
                                              THEN gc_i ELSE gc_u )
                        iv_bpartner = lv_newbp
              IMPORTING ev_guid     = lv_guid
              CHANGING  cs_data     = ls_data ).

      DATA lv_nocty TYPE abap_bool.
      CLEAR lv_nocty.
      fill_partner( EXPORTING is_row = ls_row iv_ktokk = lv_ktokk iv_lifnr = lv_lifnr
                    IMPORTING ev_bad = lv_nocty
                    CHANGING  cs_data = ls_data ).
      IF lv_nocty = abap_true.
        IF p_stop = abap_true.
          EXIT.
        ENDIF.
        CONTINUE.
      ENDIF.
      fill_central( EXPORTING is_row = ls_row CHANGING cs_data = ls_data ).
      DATA lv_badtax TYPE abap_bool.
      CLEAR lv_badtax.
      fill_tax( EXPORTING is_row = ls_row iv_lifnr = lv_lifnr
                IMPORTING ev_bad = lv_badtax
                CHANGING  cs_data = ls_data ).
      IF lv_badtax = abap_true.
        IF p_stop = abap_true.
          EXIT.
        ENDIF.
        CONTINUE.
      ENDIF.
      DATA lv_badind TYPE abap_bool.
      CLEAR lv_badind.
      fill_industry( EXPORTING is_row = ls_row iv_lifnr = lv_lifnr
                     IMPORTING ev_bad = lv_badind
                     CHANGING  cs_data = ls_data ).
      IF lv_badind = abap_true.
        IF p_stop = abap_true.
          EXIT.
        ENDIF.
        CONTINUE.
      ENDIF.

      " bank details - on the business partner. Sent on the supplier they
      " were ignored ("CVI_EI 004 Bank data is provided from the business
      " partner") and new suppliers had none (Cipla production, 26.11.2026).
      " An account the partner already has is not sent again.
      IF lv_bankl IS NOT INITIAL AND lv_bankn IS NOT INITIAL.
        DATA(lv_bk_bp) = COND bu_partner( WHEN lv_lifnr IS NOT INITIAL
                                          THEN mo_cfg->vend_bp( CONV lifnr( lv_lifnr ) ) ).
        DATA(lt_bk_has) = mo_cfg->bp_banks( lv_bk_bp ).
        IF NOT line_exists( lt_bk_has[ banks = to_upper( lv_banks ) bankl = to_upper( lv_bankl )
                                       bankn = lv_bankn ] ).
          APPEND lcl_util=>bp_bank( iv_task  = gc_i
                                    iv_bkvid = mo_cfg->bp_bank_next( lv_bk_bp )
                                    iv_banks = lv_banks
                                    iv_bankl = lv_bankl
                                    iv_bankn = lv_bankn
                                    iv_koinh = lcl_util=>cell( is_row = ls_row iv_col = 44 )
                                    iv_bkont = lcl_util=>cell( is_row = ls_row iv_col = 45 ) )
                 TO ls_data-partner-central_data-bankdetail-bankdetails.
        ENDIF.
      ENDIF.

      " company code data
      DATA ls_cc TYPE vmds_ei_company.
      CLEAR ls_cc.
      ls_cc-task           = COND #( WHEN lv_lifnr IS NOT INITIAL
                                      AND mo_cfg->has_lfb1( iv_lifnr = CONV lifnr( lv_lifnr ) iv_bukrs = CONV bukrs( lv_bukrs ) ) = abap_true
                                     THEN gc_u ELSE gc_i ).
      ls_cc-data_key-bukrs = lv_bukrs.
      " "FIELD;column;length" - same convention as FILL_CENTRAL: a length
      " means the domain carries the ALPHA exit and the value is padded to
      " that length. Confirmed from DD01L: SAKNR (AKONT) and FDGRP (FDGRV)
      " carry it, both CHAR 10; ZTERM, REPRF, ZWELS, ZAHLS, HBKID, QLAND
      " and CHAR10 (ALTKN) do not.
      DATA(lt_cc) = VALUE string_table(
        ( |AKONT;47;10| ) ( |FDGRV;48;10| ) ( |ALTKN;49;| ) ( |ZTERM;50;| )
        ( |REPRF;51;|   ) ( |ZWELS;52;|   ) ( |ZAHLS;53;| ) ( |HBKID;54;| )
        ( |QLAND;58;|   ) ).
      LOOP AT lt_cc INTO DATA(lv_cp).
        SPLIT lv_cp AT ';' INTO DATA(lv_cf) DATA(lv_cn) DATA(lv_ca).
        DATA(lv_cv) = lcl_util=>cell( is_row = ls_row iv_col = CONV i( lv_cn ) ).
        IF lv_cf = 'AKONT'.
          lv_cv = lv_akont.                      " already ALPHA-converted
        ELSEIF lv_ca IS NOT INITIAL.
          lv_cv = lcl_util=>alpha( iv_in = lv_cv iv_len = CONV i( lv_ca ) ).
        ENDIF.
        lcl_util=>set( EXPORTING iv_comp = lv_cf iv_value = lv_cv
                       CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
      ENDLOOP.

      " withholding tax on the creation tab (single type/code pair)
      DATA(lv_witht) = to_upper( lcl_util=>cell( is_row = ls_row iv_col = 59 ) ).
      IF lv_witht IS NOT INITIAL.
        DATA ls_wt TYPE vmds_ei_wtax_type.
        CLEAR ls_wt.
        ls_wt-task           = gc_i.
        ls_wt-data_key-witht = lv_witht.
        lcl_util=>set( EXPORTING iv_comp = 'WT_WITHCD' iv_value = to_upper( lcl_util=>cell( is_row = ls_row iv_col = 60 ) )
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).
        lcl_util=>set( EXPORTING iv_comp = 'WT_SUBJCT' iv_value = 'X'
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).
        APPEND ls_wt TO ls_cc-wtax_type-wtax_type.
      ENDIF.
      APPEND ls_cc TO ls_data-vendor-company_data-company.

      " purchasing data
      IF lv_ekorg IS NOT INITIAL.
        DATA ls_po TYPE vmds_ei_purchasing.
        CLEAR ls_po.
        ls_po-task           = COND #( WHEN lv_lifnr IS NOT INITIAL
                                        AND mo_cfg->has_lfm1( iv_lifnr = CONV lifnr( lv_lifnr ) iv_ekorg = CONV ekorg( lv_ekorg ) ) = abap_true
                                       THEN gc_u ELSE gc_i ).
        ls_po-data_key-ekorg = lv_ekorg.
        DATA(lt_po) = VALUE string_table(
          ( |WAERS;61| ) ( |ZTERM;62| ) ( |KALSK;63| )
          ( |WEBRE;64| ) ( |INCO1;65| ) ( |INCO2;66| ) ).
        LOOP AT lt_po INTO DATA(lv_op).
          SPLIT lv_op AT ';' INTO DATA(lv_of) DATA(lv_on).
          lcl_util=>set( EXPORTING iv_comp = lv_of iv_value = lcl_util=>cell( is_row = ls_row iv_col = CONV i( lv_on ) )
                         CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
        ENDLOOP.
        APPEND ls_po TO ls_data-vendor-purchasing_data-purchasing.
      ENDIF.

      DATA(lv_ok) = mo_cvis->post( iv_row = ls_row-row iv_k1 = lv_lifnr
                                   iv_k2 = lv_bukrs iv_k3 = lv_ekorg
                                   is_data = ls_data ).

      " A new vendor with a number of its own that SAP refused, where the
      " grouping of its partner numbers itself (or could not be read): SAP's
      " message is about a number, and this says where that comes from.
      IF lv_ok = abap_false AND lv_newext = abap_true AND lv_gkind <> 'X'.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'I'
                     iv_txt = |The business partner of vendor { lv_lifnr ALPHA = OUT } was to take the same | &&
                              |number. BP grouping { lv_grp } | &&
                              COND string( WHEN lv_gkind = '?'
                                           THEN `has a number range this program could not read`
                                           ELSE `assigns its numbers itself in this system (internal number range)` ) &&
                              | - if SAP's message above is about the partner's number, give the grouping an | &&
                              |external number range (BUCF / SPRO, as the vendor account group has), then | &&
                              |load the row again| ).
      ENDIF.

      " A vendor created with internal numbering has no number until the
      " save is through. The GUID the header put in the message is the way
      " back to it, so the run says which vendor it made instead of leaving
      " the column empty.
      IF lv_ok = abap_true AND ( lv_lifnr IS INITIAL OR lv_newext = abap_true ) AND p_test = abap_false.
        DATA(lv_new) = mo_cfg->vend_by_guid( lv_guid ).
        DATA(lv_bp)  = mo_cfg->bp_by_guid( lv_guid ).
        IF lv_new IS INITIAL.
          " The update went through and reported nothing against it, yet no
          " supplier is linked to the partner it was posted under. Which of
          " the two halves is missing decides what to look at, so it is said.
          IF lv_bp IS INITIAL.
            mo_log->add( iv_row = ls_row-row iv_ty = 'E'
                         iv_txt = |Nothing was created: the update reported no error, but neither a | &&
                                  |business partner nor a supplier exists under the GUID this row was | &&
                                  |posted with. See the warnings above for this row| ).
          ELSE.
            mo_log->add( iv_row = ls_row-row iv_k1 = lv_bp iv_ty = 'E'
                         iv_txt = |Business partner { lv_bp ALPHA = OUT } was created, but no supplier | &&
                                  |is linked to it (CVI_VEND_LINK). Check in BP that it has the supplier | &&
                                  |roles of account group { lv_ktokk } (CVIV_VEND_TO_BP2) and the | &&
                                  |warnings above for this row; do not load the row again until it is | &&
                                  |cleared, or a second partner is created| ).
          ENDIF.
        ELSE.
          mo_log->set_key( iv_row = ls_row-row iv_k1 = lv_new ).
          DATA(lv_made) = |Vendor { lv_new ALPHA = OUT } created|.
          IF lv_bp IS INITIAL.
            lv_made = lv_made && ' - but BUT000 holds no partner for its GUID; check the CVI link'.
          ELSE.
            lv_made = lv_made && | as business partner { lv_bp ALPHA = OUT }|.
          ENDIF.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_new iv_k2 = lv_bukrs
                       iv_k3 = lv_ekorg
                       iv_ty  = COND #( WHEN lv_bp IS INITIAL THEN 'W' ELSE 'S' )
                       iv_txt = lv_made ).
          " Two numbers for one vendor: said in a line of its own, because
          " "created as business partner 161024" was read as "created".
          IF lv_bp IS NOT INITIAL AND lv_bp <> lv_new.
            mo_log->add( iv_row = ls_row-row iv_k1 = lv_new iv_k2 = lv_bukrs iv_k3 = lv_ekorg iv_ty = 'W'
                         iv_txt = |The business partner has ANOTHER number than the vendor: in BP search for | &&
                                  |{ lv_bp ALPHA = OUT }, not for { lv_new ALPHA = OUT }. The BP grouping of | &&
                                  |account group { lv_ktokk } assigns its own numbers in this system| ).
          ENDIF.
        ENDIF.
      ENDIF.

      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Tab 2 - TDS upload  (65 columns, six repeating blocks, data from row 3)
*----------------------------------------------------------------------*
CLASS lcl_h_tds DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
ENDCLASS.

CLASS lcl_h_tds IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_tds. ENDMETHOD.

  METHOD lif_h~run.
    " Column bases for the six blocks _01.._06 (offset = block - 1)
    CONSTANTS: lc_witht  TYPE i VALUE 6,   lc_withcd TYPE i VALUE 12,
               lc_subjct TYPE i VALUE 18,  lc_qsrec  TYPE i VALUE 24,
               lc_wtstcd TYPE i VALUE 30,  lc_exnr   TYPE i VALUE 36,
               lc_exrt   TYPE i VALUE 42,  lc_wtexrs TYPE i VALUE 48,
               lc_exdf   TYPE i VALUE 54,  lc_exdt   TYPE i VALUE 60.

    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_lifnr) = key_lifnr( is_row = ls_row iv_col = 2 ).
      DATA(lv_bukrs) = CONV bukrs( lcl_util=>cell( is_row = ls_row iv_col = 3 ) ).
      DATA(lv_qland) = to_upper( lcl_util=>cell( is_row = ls_row iv_col = 5 ) ).
      " column 4 = D0610, an XK02 screen flag - deliberately ignored

      IF lv_lifnr IS INITIAL.
        CONTINUE.
      ENDIF.
      IF mo_cfg->vend_exists( lv_lifnr ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'E'
                     iv_txt = |Vendor { lv_lifnr } does not exist| ).
        CONTINUE.
      ENDIF.
      IF mo_cfg->ok_bukrs( lv_bukrs ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                     iv_txt = |Company code { lv_bukrs } does not exist| ).
        CONTINUE.
      ENDIF.

      " This tab adds withholding tax to a company code the vendor already
      " has; it cannot create one. The row carries QLAND and the tax types
      " and nothing else, so where the vendor has no LFB1 the API takes the
      " segment as a creation and asks for the fields a company code needs -
      " "Reconciliation acct (LFB1-AKONT) is a required entry field", the
      " same for REPRF and ZWELS - naming three fields this tab does not
      " have and giving no hint that the company code is the problem.
      IF mo_cfg->has_lfb1( iv_lifnr = lv_lifnr iv_bukrs = lv_bukrs ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                     iv_txt = |Vendor { lv_lifnr } is not extended to company code { lv_bukrs } - | &&
                              |extend it there first (tab "Vendor extension"). This tab only adds | &&
                              |withholding tax to a company code the vendor already has| ).
        CONTINUE.
      ENDIF.

      DATA(lv_land) = COND land1( WHEN lv_qland IS NOT INITIAL THEN lv_qland
                                  ELSE mo_cfg->vend_land1( lv_lifnr ) ).

      DATA lt_wt TYPE vmds_ei_wtax_type_t.
      CLEAR lt_wt.
      DATA lv_bad TYPE abap_bool.
      CLEAR lv_bad.

      DO 6 TIMES.
        DATA(lv_o)  = sy-index - 1.
        DATA(lv_wt) = to_upper( lcl_util=>cell( is_row = ls_row iv_col = lc_witht + lv_o ) ).
        IF lv_wt IS INITIAL.
          CONTINUE.
        ENDIF.

        DATA(lv_cd) = to_upper( lcl_util=>cell( is_row = ls_row iv_col = lc_withcd + lv_o ) ).

        IF mo_cfg->ok_witht( iv_land1 = lv_land iv_witht = lv_wt ) = abap_false.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                       iv_txt = |Block { sy-index }: tax type { lv_wt } is not defined for country { lv_land }| ).
          lv_bad = abap_true.
          CONTINUE.
        ENDIF.
        IF lv_cd IS NOT INITIAL
           AND mo_cfg->ok_wcode( iv_land1 = lv_land iv_witht = lv_wt iv_wcd = lv_cd ) = abap_false.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                       iv_txt = |Block { sy-index }: tax code { lv_cd } is not valid for type { lv_wt }| ).
          lv_bad = abap_true.
          CONTINUE.
        ENDIF.

        DATA ls_wt TYPE vmds_ei_wtax_type.
        CLEAR ls_wt.
        " CONV at the call: the cell was read as a STRING, and a parameter
        " typed with a dictionary type does not take one as it stands.
        ls_wt-task           = COND #( WHEN mo_cfg->has_lfbw( iv_lifnr = lv_lifnr
                                                              iv_bukrs = lv_bukrs
                                                              iv_witht = CONV witht( lv_wt ) ) = abap_true
                                       THEN gc_u ELSE gc_i ).
        ls_wt-data_key-witht = lv_wt.

        lcl_util=>set( EXPORTING iv_comp = 'WT_WITHCD' iv_value = lv_cd
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).
        lcl_util=>set( EXPORTING iv_comp = 'WT_SUBJCT'
                       iv_value = to_upper( lcl_util=>cell( is_row = ls_row iv_col = lc_subjct + lv_o ) )
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).
        lcl_util=>set( EXPORTING iv_comp = 'QSREC'
                       iv_value = to_upper( lcl_util=>cell( is_row = ls_row iv_col = lc_qsrec + lv_o ) )
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).
        lcl_util=>set( EXPORTING iv_comp = 'WT_WTSTCD'
                       iv_value = lcl_util=>cell( is_row = ls_row iv_col = lc_wtstcd + lv_o )
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).
        lcl_util=>set( EXPORTING iv_comp = 'WT_EXNR'
                       iv_value = lcl_util=>cell( is_row = ls_row iv_col = lc_exnr + lv_o )
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).
        " WT_EXRT is a packed field, the one field on this tab the generic
        " setter has to convert. Its conversion guard is silent, so the rate
        " is read here instead and a cell that is not a number is reported.
        DATA(lv_rtxt) = lcl_util=>cell( is_row = ls_row iv_col = lc_exrt + lv_o ).
        IF lv_rtxt IS NOT INITIAL.
          DATA(lv_rate) = dec_cell( is_row = ls_row iv_col = lc_exrt + lv_o
                                    iv_what = |block { sy-index } exemption rate|
                                    iv_k1 = lv_lifnr iv_k2 = lv_bukrs ).
          lcl_util=>set( EXPORTING iv_comp = 'WT_EXRT' iv_value = CONV string( lv_rate )
                         iv_force = abap_true
                         CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).
        ENDIF.
        lcl_util=>set( EXPORTING iv_comp = 'WT_WTEXRS'
                       iv_value = to_upper( lcl_util=>cell( is_row = ls_row iv_col = lc_wtexrs + lv_o ) )
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).

        DATA(lv_df) = date_cell( is_row = ls_row iv_col = lc_exdf + lv_o
                                 iv_what = |block { sy-index } "valid from"|
                                 iv_k1 = lv_lifnr iv_k2 = lv_bukrs ).
        DATA(lv_dt) = date_cell( is_row = ls_row iv_col = lc_exdt + lv_o
                                 iv_what = |block { sy-index } "valid to"|
                                 iv_k1 = lv_lifnr iv_k2 = lv_bukrs ).
        lcl_util=>set( EXPORTING iv_comp = 'WT_EXDF' iv_value = CONV string( lv_df )
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).
        lcl_util=>set( EXPORTING iv_comp = 'WT_EXDT' iv_value = CONV string( lv_dt )
                       CHANGING cs_data = ls_wt-data cs_datax = ls_wt-datax ).

        APPEND ls_wt TO lt_wt.
      ENDDO.

      IF lv_bad = abap_true.
        IF p_stop = abap_true.
          EXIT.
        ENDIF.
        CONTINUE.
      ENDIF.
      IF lt_wt IS INITIAL.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'W'
                     iv_txt = 'No withholding tax type supplied - row skipped' ).
        CONTINUE.
      ENDIF.

      " gross segment: keep the types already on the vendor
      merge_wtax( EXPORTING iv_lifnr = lv_lifnr iv_bukrs = lv_bukrs CHANGING ct_wtax = lt_wt ).

      DATA ls_data TYPE cvis_ei_extern.
      CLEAR ls_data.
      header( EXPORTING iv_lifnr = lv_lifnr iv_task = gc_u CHANGING cs_data = ls_data ).

      DATA ls_cc TYPE vmds_ei_company.
      CLEAR ls_cc.
      " Always a change: the row was turned away above if the company code
      " was not already on the vendor.
      ls_cc-task           = gc_u.
      ls_cc-data_key-bukrs = lv_bukrs.
      lcl_util=>set( EXPORTING iv_comp = 'QLAND' iv_value = lv_qland
                     CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
      ls_cc-wtax_type-wtax_type = lt_wt.
      APPEND ls_cc TO ls_data-vendor-company_data-company.

      mo_cvis->post( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs is_data = ls_data ).

      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Tab 3 - TAN details -> FIWTIN_TAN_EXEM via J_1ITAN_EXEM_SAVE
*
*   The FM is an UPDATE MODULE: it returns no messages, so everything is
*   validated here and the call is simply skipped in a test run.
*   PAN_NO is part of the primary key but is NOT in the template - it is
*   read from LFA1-J_1IPANNO.
*----------------------------------------------------------------------*
CLASS lcl_h_tan DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~key_col   REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
ENDCLASS.

CLASS lcl_h_tan IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_tan. ENDMETHOD.
  METHOD lif_h~key_col.   rv = 1. ENDMETHOD.

  METHOD lif_h~run.
    DATA lt_exem TYPE STANDARD TABLE OF fiwtin_tan_exem.

    " Where each exemption line came from, so that the outcome of the one
    " save at the end can be told against the row the user is looking at.
    TYPES: BEGIN OF ty_from,
             row   TYPE i,
             lifnr TYPE lifnr,
             bukrs TYPE bukrs,
             n     TYPE i,
           END OF ty_from.
    DATA lt_from TYPE SORTED TABLE OF ty_from WITH UNIQUE KEY row.

    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_lifnr) = key_lifnr( is_row = ls_row iv_col = 1 ).
      DATA(lv_bukrs) = CONV bukrs( lcl_util=>cell( is_row = ls_row iv_col = 2 ) ).
      IF lv_lifnr IS INITIAL.
        CONTINUE.
      ENDIF.

      IF mo_cfg->vend_exists( lv_lifnr ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'E'
                     iv_txt = |Vendor { lv_lifnr } does not exist| ).
        CONTINUE.
      ENDIF.
      IF mo_cfg->ok_bukrs( lv_bukrs ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                     iv_txt = |Company code { lv_bukrs } does not exist| ).
        CONTINUE.
      ENDIF.

      DATA(lv_pan) = mo_cfg->vend_pan( lv_lifnr ).
      IF lv_pan IS INITIAL.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                     iv_txt = 'PAN_NO belongs to the key but LFA1-J_1IPANNO is empty - maintain PAN first' ).
        CONTINUE.
      ENDIF.

      DATA(lv_land) = mo_cfg->vend_land1( lv_lifnr ).

      DO 2 TIMES.
        DATA(lv_o) = sy-index - 1.

        DATA(lv_wt) = to_upper( lcl_util=>cell( is_row = ls_row iv_col = 14 + lv_o ) ).
        IF lv_wt IS INITIAL.
          CONTINUE.
        ENDIF.
        DATA(lv_cd) = to_upper( lcl_util=>cell( is_row = ls_row iv_col = 16 + lv_o ) ).
        DATA(lv_df) = date_cell( is_row = ls_row iv_col = 10 + lv_o
                                 iv_what = |block { sy-index } "valid from"|
                                 iv_k1 = lv_lifnr iv_k2 = lv_bukrs ).

        IF lv_df IS INITIAL.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                       iv_txt = |Block { sy-index }: "valid from" is a key field and must be filled| ).
          CONTINUE.
        ENDIF.
        IF mo_cfg->ok_witht( iv_land1 = lv_land iv_witht = lv_wt ) = abap_false.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                       iv_txt = |Block { sy-index }: tax type { lv_wt } is not defined for country { lv_land }| ).
          CONTINUE.
        ENDIF.

        DATA ls_ex TYPE fiwtin_tan_exem.
        CLEAR ls_ex.
        ls_ex-bukrs            = lv_bukrs.
        ls_ex-koart            = 'K'.
        ls_ex-accno            = lv_lifnr.
        ls_ex-fiwtin_tanex_sub = abap_true.
        ls_ex-seccode          = lcl_util=>cell( is_row = ls_row iv_col = 4 + lv_o ).
        ls_ex-witht            = lv_wt.
        ls_ex-wt_withcd        = lv_cd.
        ls_ex-wt_exdf          = lv_df.
        ls_ex-pan_no           = lv_pan.
        ls_ex-wt_exdt          = date_cell( is_row = ls_row iv_col = 12 + lv_o
                                           iv_what = |block { sy-index } "valid to"|
                                           iv_k1 = lv_lifnr iv_k2 = lv_bukrs ).
        ls_ex-wt_exnr          = lcl_util=>cell( is_row = ls_row iv_col = 6 + lv_o ).
        ls_ex-wt_exrt          = dec_cell( is_row = ls_row iv_col = 8 + lv_o
                                          iv_what = |block { sy-index } exemption rate|
                                          iv_k1 = lv_lifnr iv_k2 = lv_bukrs ).
        ls_ex-fiwtin_exem_thr  = dec_cell( is_row = ls_row iv_col = 18 + lv_o
                                           iv_what = |block { sy-index } threshold amount|
                                           iv_k1 = lv_lifnr iv_k2 = lv_bukrs ).
        ls_ex-waers            = to_upper( lcl_util=>cell( is_row = ls_row iv_col = 20 + lv_o ) ).

        APPEND ls_ex TO lt_exem.
        " Which row each exemption line came from, so the outcome of the
        " save can be reported against the row the user can see, instead of
        " as one line against row 0.
        READ TABLE lt_from ASSIGNING FIELD-SYMBOL(<ls_fr>) WITH KEY row = ls_row-row.
        IF sy-subrc = 0.
          <ls_fr>-n = <ls_fr>-n + 1.
        ELSE.
          INSERT VALUE ty_from( row = ls_row-row lifnr = lv_lifnr
                                bukrs = lv_bukrs n = 1 ) INTO TABLE lt_from.
        ENDIF.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'S'
                     iv_txt = |Block { sy-index } ({ lv_wt }/{ lv_cd }, from { lv_df DATE = USER }) | &&
                              |{ COND string( WHEN p_test = abap_true THEN 'validated - would be saved'
                                              ELSE 'validated' ) }| ).
      ENDDO.

      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.

    IF lt_exem IS INITIAL.
      RETURN.
    ENDIF.

    IF p_test = abap_true.
      LOOP AT lt_from INTO DATA(ls_fr).
        mo_log->add( iv_row = ls_fr-row iv_k1 = ls_fr-lifnr iv_k2 = ls_fr-bukrs iv_ty = 'S'
                     iv_txt = |Test run OK - { ls_fr-n } TAN exemption row(s) would be saved| ).
      ENDLOOP.
      RETURN.
    ENDIF.

    " J_1ITAN_EXEM_SAVE is an update module: the call only registers the
    " work, and nothing has happened when it returns. The COMMIT is what
    " runs it, AND WAIT is what makes the program wait for the answer, and
    " SY-SUBRC is that answer - non-zero means the update was terminated and
    " nothing was saved. It was not being read, so the run said "rows sent
    " to J_1ITAN_EXEM_SAVE" either way: true, and no use to anyone.
    CALL FUNCTION 'J_1ITAN_EXEM_SAVE' IN UPDATE TASK
      TABLES it_tan_exem = lt_exem.
    COMMIT WORK AND WAIT.
    DATA(lv_sub) = sy-subrc.

    LOOP AT lt_from INTO DATA(ls_f2).
      IF lv_sub = 0.
        mo_log->add( iv_row = ls_f2-row iv_k1 = ls_f2-lifnr iv_k2 = ls_f2-bukrs iv_ty = 'S'
                     iv_txt = |{ ls_f2-n } TAN exemption row(s) saved| ).
      ELSE.
        mo_log->add( iv_row = ls_f2-row iv_k1 = ls_f2-lifnr iv_k2 = ls_f2-bukrs iv_ty = 'E'
                     iv_txt = |The update that saves the TAN exemptions was terminated | &&
                              |(COMMIT WORK returned { lv_sub }) - nothing was saved for this | &&
                              |row. Look for the short dump under SM13.| ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Tab 4 - BANK Key creation  (BAPI_BANK_CREATE / _CHANGE, data from row 7)
*----------------------------------------------------------------------*
CLASS lcl_h_bkey DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
ENDCLASS.

CLASS lcl_h_bkey IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_bkey. ENDMETHOD.

  METHOD lif_h~run.
    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_banks) = CONV banks( to_upper( lcl_util=>cell( is_row = ls_row iv_col = 2 ) ) ).
      DATA(lv_bankl) = CONV bankk( lcl_util=>cell( is_row = ls_row iv_col = 3 ) ).
      DATA(lv_key)   = |{ lv_banks }/{ lv_bankl }|.

      IF lv_banks IS INITIAL OR lv_bankl IS INITIAL.
        CONTINUE.
      ENDIF.
      IF mo_cfg->ok_land1( lv_banks ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_key iv_ty = 'E'
                     iv_txt = |Bank country { lv_banks } does not exist (column 2, BANKS)| ).
        CONTINUE.
      ENDIF.

      DATA ls_adr TYPE bapi1011_address.
      CLEAR ls_adr.
      ls_adr-bank_name   = lcl_util=>cell( is_row = ls_row iv_col = 4 ).
      ls_adr-region      = lcl_util=>cell( is_row = ls_row iv_col = 5 ).
      ls_adr-street      = lcl_util=>cell( is_row = ls_row iv_col = 6 ).
      ls_adr-city        = lcl_util=>cell( is_row = ls_row iv_col = 7 ).
      ls_adr-bank_branch = lcl_util=>cell( is_row = ls_row iv_col = 8 ).
      ls_adr-swift_code  = lcl_util=>cell( is_row = ls_row iv_col = 9 ).

      IF ls_adr-bank_name IS INITIAL.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_key iv_ty = 'E'
                     iv_txt = 'Bank name is mandatory (column 4, BANKA)' ).
        CONTINUE.
      ENDIF.

      DATA(lv_exists) = mo_cfg->ok_bankl( iv_banks = lv_banks iv_bankl = lv_bankl ).
      DATA ls_ret TYPE bapiret2.
      CLEAR ls_ret.

      IF lv_exists = abap_true.
        " BAPI_BANK_CHANGE uses BANKCOUNTRY / BANKKEY
        CALL FUNCTION 'BAPI_BANK_CHANGE'
          EXPORTING bankcountry         = lv_banks
                    bankkey             = lv_bankl
                    bank_address        = ls_adr
                    bank_addressx       = VALUE bapi1011_addressx(
                                            bank_name   = abap_true
                                            region      = abap_true
                                            street      = abap_true
                                            city        = abap_true
                                            bank_branch = abap_true
                                            swift_code  = abap_true )
                    i_check_before_save = p_test
          IMPORTING return              = ls_ret.
      ELSE.
        " BAPI_BANK_CREATE uses BANK_CTRY / BANK_KEY - different names.
        " I_NO_OVERWRITE is not part of the function module in every release
        " (it is not in the published interface; SAP KBA 3785855 names it),
        " and a parameter a function module does not have is a short dump,
        " CALL_FUNCTION_PARM_UNKNOWN. So it is asked for with the parameter
        " and, where the system does not know it, without: the bank is only
        " created when it does not exist (LV_EXISTS above), so nothing is
        " overwritten either way.
        TRY.
            CALL FUNCTION 'BAPI_BANK_CREATE'
              EXPORTING bank_ctry           = lv_banks
                        bank_key            = lv_bankl
                        bank_address        = ls_adr
                        i_check_before_save = p_test
                        i_no_overwrite      = abap_true
              IMPORTING return              = ls_ret.
          CATCH cx_sy_dyn_call_param_not_found.
            CLEAR ls_ret.
            CALL FUNCTION 'BAPI_BANK_CREATE'
              EXPORTING bank_ctry           = lv_banks
                        bank_key            = lv_bankl
                        bank_address        = ls_adr
                        i_check_before_save = p_test
              IMPORTING return              = ls_ret.
        ENDTRY.
      ENDIF.

      IF ls_ret-type CA 'EAX'.
        CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
        mo_log->add_ret( iv_row = ls_row-row iv_k1 = lv_key is_ret = ls_ret ).
      ELSEIF p_test = abap_true.
        CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_key iv_ty = 'S'
                     iv_txt = COND string( WHEN lv_exists = abap_true THEN 'Test run OK - would change the bank'
                                                                 ELSE 'Test run OK - would create the bank' ) ).
      ELSEIF mo_cvis->commit( iv_row = ls_row-row iv_k1 = lv_key ) = abap_true.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_key iv_ty = 'S'
                     iv_txt = COND string( WHEN lv_exists = abap_true THEN 'Bank changed' ELSE 'Bank created' ) ).
      ENDIF.

      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Tab 5 - Bank details update  (8 columns, data from row 7)
*   Rows are grouped per vendor so that all of a vendor's accounts go in
*   one call, then merged with what is already on the vendor.
*----------------------------------------------------------------------*
CLASS lcl_h_bank DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
  PRIVATE SECTION.
    TYPES: BEGIN OF ty_in,
             row   TYPE i,
             lifnr TYPE lifnr,
             bukrs TYPE bukrs,
             banks TYPE banks,
             bankl TYPE bankk,
             bankn TYPE bankn,
             koinh TYPE koinh_fi,
             iban  TYPE iban,
           END OF ty_in,
           tt_in TYPE STANDARD TABLE OF ty_in WITH EMPTY KEY.
    METHODS flush IMPORTING iv_lifnr TYPE lifnr it_grp TYPE tt_in.
ENDCLASS.

CLASS lcl_h_bank IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_bank. ENDMETHOD.

  METHOD flush.
    DATA: lv_row TYPE i,
          lv_cc  TYPE bukrs.
    lv_row = VALUE #( it_grp[ 1 ]-row   OPTIONAL ).
    lv_cc  = VALUE #( it_grp[ 1 ]-bukrs OPTIONAL ).

    IF mo_cfg->vend_exists( iv_lifnr ) = abap_false.
      mo_log->add( iv_row = lv_row iv_k1 = iv_lifnr iv_ty = 'E'
                   iv_txt = |Vendor { iv_lifnr } does not exist| ).
      RETURN.
    ENDIF.

    " On the business partner - see LCL_UTIL=>BP_BANK. An account the
    " partner already has gets the file's holder; a new one the next ID.
    DATA lt_bank TYPE bus_ei_bupa_bankdetail_t.
    CLEAR lt_bank.
    DATA lv_bad TYPE abap_bool.
    CLEAR lv_bad.
    DATA(lv_bp)   = mo_cfg->vend_bp( iv_lifnr ).
    DATA(lt_has)  = mo_cfg->bp_banks( lv_bp ).
    DATA(lv_next) = CONV i( mo_cfg->bp_bank_next( lv_bp ) ).

    LOOP AT it_grp INTO DATA(ls_in).
      IF ls_in-bankl IS INITIAL OR ls_in-bankn IS INITIAL.
        mo_log->add( iv_row = ls_in-row iv_k1 = iv_lifnr iv_ty = 'E'
                     iv_txt = 'Bank key and bank account number are both mandatory' ).
        lv_bad = abap_true.
        CONTINUE.
      ENDIF.
      IF mo_cfg->ok_bankl( iv_banks = ls_in-banks iv_bankl = ls_in-bankl ) = abap_false.
        mo_log->add( iv_row = ls_in-row iv_k1 = iv_lifnr iv_ty = 'E'
                     iv_txt = |Bank key { ls_in-banks }/{ ls_in-bankl } does not exist - create it first| ).
        lv_bad = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_old) = VALUE #( lt_has[ banks = to_upper( ls_in-banks ) bankl = to_upper( ls_in-bankl )
                                      bankn = condense( CONV string( ls_in-bankn ) ) ]-bkvid OPTIONAL ).
      DATA(lv_holder) = condense( CONV string( ls_in-koinh ) ).
      IF lv_old IS NOT INITIAL.
        IF lv_holder IS INITIAL.
          mo_log->add( iv_row = ls_in-row iv_k1 = iv_lifnr iv_ty = 'I'
                       iv_txt = |Bank account { ls_in-bankl } { ls_in-bankn } is already on business partner | &&
                                |{ lv_bp ALPHA = OUT } (ID { lv_old }) - nothing to change| ).
          CONTINUE.
        ENDIF.
        APPEND lcl_util=>bp_bank( iv_task = gc_u iv_bkvid = lv_old
                                  iv_banks = ls_in-banks iv_bankl = ls_in-bankl iv_bankn = ls_in-bankn
                                  iv_koinh = ls_in-koinh ) TO lt_bank.
      ELSE.
        APPEND lcl_util=>bp_bank( iv_task  = gc_i
                                  iv_bkvid = CONV bu_bkvid( |{ lv_next WIDTH = 4 ALIGN = RIGHT PAD = '0' }| )
                                  iv_banks = ls_in-banks iv_bankl = ls_in-bankl iv_bankn = ls_in-bankn
                                  iv_koinh = ls_in-koinh ) TO lt_bank.
        lv_next = lv_next + 1.
      ENDIF.
    ENDLOOP.

    IF lv_bad = abap_true OR lt_bank IS INITIAL.
      RETURN.
    ENDIF.

    " The partner's other accounts are not sent and stay as they are: the
    " partner's bank details are changed line by line (task per ID).
    DATA ls_data TYPE cvis_ei_extern.
    CLEAR ls_data.
    header( EXPORTING iv_lifnr = iv_lifnr iv_task = gc_u CHANGING cs_data = ls_data ).
    ls_data-partner-central_data-bankdetail-bankdetails = lt_bank.

    mo_cvis->post( iv_row = lv_row iv_k1 = iv_lifnr iv_k2 = lv_cc is_data = ls_data ).
  ENDMETHOD.

  METHOD lif_h~run.
    DATA lt_in TYPE tt_in.

    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.
      DATA(lv_l) = key_lifnr( is_row = ls_row iv_col = 2 ).
      IF lv_l IS INITIAL.
        CONTINUE.
      ENDIF.
      APPEND VALUE ty_in(
        row   = ls_row-row
        lifnr = lv_l
        bukrs = lcl_util=>cell( is_row = ls_row iv_col = 3 )
        banks = to_upper( lcl_util=>cell( is_row = ls_row iv_col = 4 ) )
        bankl = lcl_util=>cell( is_row = ls_row iv_col = 5 )
        bankn = lcl_util=>cell( is_row = ls_row iv_col = 6 )
        koinh = lcl_util=>cell( is_row = ls_row iv_col = 7 )
        iban  = lcl_util=>cell( is_row = ls_row iv_col = 8 ) ) TO lt_in.
    ENDLOOP.

    SORT lt_in BY lifnr row.

    DATA: lv_prev TYPE lifnr,
          lt_grp  TYPE tt_in.
    LOOP AT lt_in INTO DATA(ls_in).
      IF lv_prev IS NOT INITIAL AND ls_in-lifnr <> lv_prev.
        DATA lv_frow TYPE i.
        lv_frow = VALUE #( lt_grp[ 1 ]-row OPTIONAL ).
        flush( iv_lifnr = lv_prev it_grp = lt_grp ).
        CLEAR lt_grp.
        IF p_stop = abap_true AND mo_log->has_error( lv_frow ) = abap_true.
          RETURN.
        ENDIF.
      ENDIF.
      APPEND ls_in TO lt_grp.
      lv_prev = ls_in-lifnr.
    ENDLOOP.
    IF lt_grp IS NOT INITIAL.
      flush( iv_lifnr = lv_prev it_grp = lt_grp ).
    ENDIF.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Tab 6 - Vendor extension  (14 columns, data from row 7)
*   cols 2-4 target LIFNR/BUKRS/EKORG, cols 5-7 the reference org units,
*   col 8 "always X" is an LSMW artifact and is ignored.
*----------------------------------------------------------------------*
CLASS lcl_h_ext DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
ENDCLASS.

CLASS lcl_h_ext IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_ext. ENDMETHOD.

  METHOD lif_h~run.
    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_lifnr) = key_lifnr( is_row = ls_row iv_col = 2 ).
      DATA(lv_bukrs) = CONV bukrs( lcl_util=>cell( is_row = ls_row iv_col = 3 ) ).
      DATA(lv_ekorg) = CONV ekorg( lcl_util=>cell( is_row = ls_row iv_col = 4 ) ).
      DATA(lv_rbuk)  = CONV bukrs( lcl_util=>cell( is_row = ls_row iv_col = 6 ) ).
      DATA(lv_reko)  = CONV ekorg( lcl_util=>cell( is_row = ls_row iv_col = 7 ) ).
      " Column 5 is the reference VENDOR - the supplier whose company code
      " and purchasing data this extension is copied from. It used to be
      " passed over, so the copy was always taken from the vendor being
      " extended, and a reference vendor typed in the file did nothing at
      " all. Left empty it still means the vendor itself, which is how a
      " second company code is added to a supplier that already has one.
      DATA(lv_rlif)  = key_lifnr( is_row = ls_row iv_col = 5 ).

      IF lv_lifnr IS INITIAL.
        CONTINUE.
      ENDIF.
      IF mo_cfg->vend_exists( lv_lifnr ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'E'
                     iv_txt = |Vendor { lv_lifnr } does not exist| ).
        CONTINUE.
      ENDIF.
      IF mo_cfg->ok_bukrs( lv_bukrs ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                     iv_txt = |Target company code { lv_bukrs } does not exist| ).
        CONTINUE.
      ENDIF.
      IF lv_ekorg IS NOT INITIAL AND mo_cfg->ok_ekorg( lv_ekorg ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k3 = lv_ekorg iv_ty = 'E'
                     iv_txt = |Target purchasing organisation { lv_ekorg } does not exist| ).
        CONTINUE.
      ENDIF.

      IF lv_rlif IS NOT INITIAL AND mo_cfg->vend_exists( lv_rlif ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'E'
                     iv_txt = |Reference vendor { lv_rlif } does not exist (column 5)| ).
        CONTINUE.
      ENDIF.
      IF lv_rlif IS INITIAL.
        lv_rlif = lv_lifnr.
      ENDIF.

      " already extended?
      SELECT SINGLE @abap_true FROM lfb1
        WHERE lifnr = @lv_lifnr AND bukrs = @lv_bukrs INTO @DATA(lv_has_cc).
      IF lv_has_cc = abap_true.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'W'
                     iv_txt = |Vendor is already extended to { lv_bukrs } - existing data will be updated| ).
      ENDIF.

      DATA ls_data TYPE cvis_ei_extern.
      CLEAR ls_data.
      header( EXPORTING iv_lifnr = lv_lifnr iv_task = gc_u CHANGING cs_data = ls_data ).

      " ---- company code: copy from the reference, then overlay ----------
      DATA ls_cc TYPE vmds_ei_company.
      CLEAR ls_cc.
      ls_cc-task           = COND #( WHEN mo_cfg->has_lfb1( iv_lifnr = CONV lifnr( lv_lifnr ) iv_bukrs = CONV bukrs( lv_bukrs ) ) = abap_true
                                     THEN gc_u ELSE gc_i ).
      ls_cc-data_key-bukrs = lv_bukrs.

      IF lv_rbuk IS NOT INITIAL.
        SELECT SINGLE akont, zterm, zwels, reprf, fdgrv
          FROM lfb1 WHERE lifnr = @lv_rlif AND bukrs = @lv_rbuk
          INTO @DATA(ls_ref).
        IF sy-subrc = 0.
          lcl_util=>set( EXPORTING iv_comp = 'AKONT' iv_value = CONV string( ls_ref-akont )
                         CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
          lcl_util=>set( EXPORTING iv_comp = 'ZTERM' iv_value = CONV string( ls_ref-zterm )
                         CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
          lcl_util=>set( EXPORTING iv_comp = 'ZWELS' iv_value = CONV string( ls_ref-zwels )
                         CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
          lcl_util=>set( EXPORTING iv_comp = 'REPRF' iv_value = CONV string( ls_ref-reprf )
                         CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
          lcl_util=>set( EXPORTING iv_comp = 'FDGRV' iv_value = CONV string( ls_ref-fdgrv )
                         CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
        ELSE.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'W'
                       iv_txt = |Vendor { lv_rlif } has no data in reference company code { lv_rbuk } | &&
                                |(columns 5/6) - nothing was copied, and { lv_bukrs } is extended with | &&
                                |the values in columns 9 to 11 only| ).
        ENDIF.
      ENDIF.

      " overlay: col 9 AKONT, col 10 payment method, col 11 double-invoice check
      DATA(lv_akont) = lcl_util=>gl( lcl_util=>cell( is_row = ls_row iv_col = 9 ) ).
      IF lv_akont IS NOT INITIAL.
        IF mo_cfg->ok_akont( iv_bukrs = lv_bukrs iv_saknr = lv_akont ) = abap_false.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'E'
                       iv_txt = |{ lv_akont } is not a vendor reconciliation account in { lv_bukrs }| ).
          CONTINUE.
        ENDIF.
        lcl_util=>set( EXPORTING iv_comp = 'AKONT' iv_value = CONV string( lv_akont )
                       CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
      ENDIF.
      lcl_util=>set( EXPORTING iv_comp = 'ZWELS' iv_value = lcl_util=>cell( is_row = ls_row iv_col = 10 )
                     CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
      lcl_util=>set( EXPORTING iv_comp = 'REPRF' iv_value = lcl_util=>cell( is_row = ls_row iv_col = 11 )
                     CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
      APPEND ls_cc TO ls_data-vendor-company_data-company.

      " ---- purchasing org: copy from the reference, then overlay --------
      IF lv_ekorg IS NOT INITIAL.
        DATA ls_po TYPE vmds_ei_purchasing.
        CLEAR ls_po.
        ls_po-task           = COND #( WHEN mo_cfg->has_lfm1( iv_lifnr = CONV lifnr( lv_lifnr ) iv_ekorg = CONV ekorg( lv_ekorg ) ) = abap_true
                                       THEN gc_u ELSE gc_i ).
        ls_po-data_key-ekorg = lv_ekorg.

        IF lv_reko IS NOT INITIAL.
          SELECT SINGLE waers, zterm, kalsk, webre, inco1, inco2
            FROM lfm1 WHERE lifnr = @lv_rlif AND ekorg = @lv_reko
            INTO @DATA(ls_rp).
          IF sy-subrc = 0.
            lcl_util=>set( EXPORTING iv_comp = 'WAERS' iv_value = CONV string( ls_rp-waers )
                           CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
            lcl_util=>set( EXPORTING iv_comp = 'ZTERM' iv_value = CONV string( ls_rp-zterm )
                           CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
            lcl_util=>set( EXPORTING iv_comp = 'KALSK' iv_value = CONV string( ls_rp-kalsk )
                           CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
            lcl_util=>set( EXPORTING iv_comp = 'WEBRE' iv_value = CONV string( ls_rp-webre )
                           CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
            lcl_util=>set( EXPORTING iv_comp = 'INCO1' iv_value = CONV string( ls_rp-inco1 )
                           CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
            lcl_util=>set( EXPORTING iv_comp = 'INCO2' iv_value = CONV string( ls_rp-inco2 )
                           CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
          ELSE.
            " The company code branch says so and this one did not, so a
            " purchasing organisation quietly came through with nothing but
            " the file's own three columns on it.
            mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k3 = lv_ekorg iv_ty = 'W'
                         iv_txt = |Vendor { lv_rlif } has no data in reference purchasing | &&
                                  |organisation { lv_reko } (columns 5/7) - nothing was copied, and | &&
                                  |{ lv_ekorg } is extended with the values in columns 12 to 14 only| ).
          ENDIF.
        ENDIF.

        lcl_util=>set( EXPORTING iv_comp = 'WAERS' iv_value = to_upper( lcl_util=>cell( is_row = ls_row iv_col = 12 ) )
                       CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
        lcl_util=>set( EXPORTING iv_comp = 'KALSK' iv_value = lcl_util=>cell( is_row = ls_row iv_col = 13 )
                       CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
        lcl_util=>set( EXPORTING iv_comp = 'WEBRE' iv_value = lcl_util=>cell( is_row = ls_row iv_col = 14 )
                       CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
        APPEND ls_po TO ls_data-vendor-purchasing_data-purchasing.
      ENDIF.

      mo_cvis->post( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_k3 = lv_ekorg
                     is_data = ls_data ).

      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Tab 7 - CIN details  (15 columns, data from row 2)
*   All fields live on LFA1 and are reachable through VMDS_EI_VMD_CENTRAL.
*   Column 3 "Address View" is an XK02 screen flag and is ignored.
*----------------------------------------------------------------------*
CLASS lcl_h_cin DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~key_col   REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
ENDCLASS.

CLASS lcl_h_cin IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_cin. ENDMETHOD.
  METHOD lif_h~key_col.   rv = 1. ENDMETHOD.

  METHOD lif_h~run.
    " column -> LFA1 field
    DATA(lt_map) = VALUE string_table(
      ( |J_1IEXCD;4|   ) ( |J_1IEXRN;5|   ) ( |J_1IEXRG;6|  ) ( |J_1IEXDI;7| )
      ( |J_1IEXCO;8|   ) ( |J_1ICSTNO;9|  ) ( |J_1ILSTNO;10| ) ( |J_1ISERN;11| )
      ( |J_1IPANNO;12| ) ( |J_1ISSIST;13| ) ( |J_1IEXCIVE;14| ) ( |J_1IVTYP;15| ) ).

    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_lifnr) = key_lifnr( is_row = ls_row iv_col = 1 ).
      DATA(lv_bukrs) = CONV bukrs( lcl_util=>cell( is_row = ls_row iv_col = 2 ) ).
      IF lv_lifnr IS INITIAL.
        CONTINUE.
      ENDIF.
      IF mo_cfg->vend_exists( lv_lifnr ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'E'
                     iv_txt = |Vendor { lv_lifnr } does not exist| ).
        CONTINUE.
      ENDIF.

      DATA ls_data TYPE cvis_ei_extern.
      CLEAR ls_data.
      header( EXPORTING iv_lifnr = lv_lifnr iv_task = gc_u CHANGING cs_data = ls_data ).

      DATA lv_any TYPE abap_bool.
      CLEAR lv_any.
      LOOP AT lt_map INTO DATA(lv_p).
        SPLIT lv_p AT ';' INTO DATA(lv_f) DATA(lv_c).
        DATA(lv_v) = lcl_util=>cell( is_row = ls_row iv_col = CONV i( lv_c ) ).
        IF lv_v IS INITIAL.
          CONTINUE.
        ENDIF.
        lv_any = abap_true.
        lcl_util=>set( EXPORTING iv_comp = lv_f iv_value = lv_v
                       CHANGING  cs_data  = ls_data-vendor-central_data-central-data
                                 cs_datax = ls_data-vendor-central_data-central-datax ).
      ENDLOOP.

      IF lv_any = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'W'
                     iv_txt = 'No CIN value supplied - row skipped' ).
        CONTINUE.
      ENDIF.

      mo_cvis->post( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs is_data = ls_data ).

      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Tab 8 - Partner function  (35 columns, data from row 10)
*   Note the column order: PARVW_05..15 come BEFORE PARVW_01..04, so the
*   pairs are addressed explicitly rather than by a simple offset.
*   Columns 4 (D0320) and 5 (USE_ZAV) are LSMW artifacts and are ignored.
*----------------------------------------------------------------------*
CLASS lcl_h_pfn DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~key_col   REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
ENDCLASS.

CLASS lcl_h_pfn IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_pfn. ENDMETHOD.
  METHOD lif_h~key_col.   rv = 1. ENDMETHOD.

  METHOD lif_h~run.
    " "PARVW column;GPARN column" for the 15 slots, in template order
    DATA(lt_pair) = VALUE string_table(
      ( |6;17|  ) ( |7;18|  ) ( |8;19|  ) ( |9;20|  ) ( |10;21| )
      ( |11;22| ) ( |12;23| ) ( |13;24| ) ( |14;25| ) ( |15;26| ) ( |16;27| )
      ( |28;32| ) ( |29;33| ) ( |30;34| ) ( |31;35| ) ).

    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_lifnr) = key_lifnr( is_row = ls_row iv_col = 1 ).
      DATA(lv_bukrs) = CONV bukrs( lcl_util=>cell( is_row = ls_row iv_col = 2 ) ).
      DATA(lv_ekorg) = CONV ekorg( lcl_util=>cell( is_row = ls_row iv_col = 3 ) ).

      IF lv_lifnr IS INITIAL.
        CONTINUE.
      ENDIF.
      IF mo_cfg->vend_exists( lv_lifnr ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'E'
                     iv_txt = |Vendor { lv_lifnr } does not exist| ).
        CONTINUE.
      ENDIF.
      IF mo_cfg->ok_ekorg( lv_ekorg ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k3 = lv_ekorg iv_ty = 'E'
                     iv_txt = |Purchasing organisation { lv_ekorg } does not exist| ).
        CONTINUE.
      ENDIF.

      DATA lt_fn TYPE vmds_ei_functions_t.
      CLEAR lt_fn.
      DATA lv_bad TYPE abap_bool.
      CLEAR lv_bad.

      LOOP AT lt_pair INTO DATA(lv_pair).
        SPLIT lv_pair AT ';' INTO DATA(lv_pc) DATA(lv_gc).
        DATA(lv_parvw) = CONV parvw( to_upper( lcl_util=>cell( is_row = ls_row iv_col = CONV i( lv_pc ) ) ) ).
        DATA(lv_partn) = key_lifnr( is_row = ls_row iv_col = CONV i( lv_gc ) ).

        IF lv_parvw IS INITIAL AND lv_partn IS INITIAL.
          CONTINUE.
        ENDIF.
        IF lv_parvw IS INITIAL OR lv_partn IS INITIAL.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k3 = lv_ekorg iv_ty = 'E'
                       iv_txt = |Columns { lv_pc }/{ lv_gc }: partner function and partner number must both be filled| ).
          lv_bad = abap_true.
          CONTINUE.
        ENDIF.
        IF mo_cfg->ok_parvw( lv_parvw ) = abap_false.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k3 = lv_ekorg iv_ty = 'E'
                       iv_txt = |Partner function { lv_parvw } does not exist (column { lv_pc })| ).
          lv_bad = abap_true.
          CONTINUE.
        ENDIF.
        IF mo_cfg->vend_exists( lv_partn ) = abap_false.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k3 = lv_ekorg iv_ty = 'E'
                       iv_txt = |Partner vendor { lv_partn } does not exist (column { lv_gc })| ).
          lv_bad = abap_true.
          CONTINUE.
        ENDIF.
        " The partner must be a supplier of this purchasing organisation, not
        " merely a supplier: without LFM1 the API answers F2 165, "has not
        " been created for purchasing organization", naming the partner - a
        " message that reads as though the row's own vendor were at fault.
        IF mo_cfg->has_lfm1( iv_lifnr = CONV lifnr( lv_partn )
                             iv_ekorg = CONV ekorg( lv_ekorg ) ) = abap_false.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k3 = lv_ekorg iv_ty = 'E'
                       iv_txt = |Partner { lv_partn } (column { lv_gc }) is not extended to purchasing | &&
                                |organisation { lv_ekorg } - extend it there first (tab "Vendor extension")| ).
          lv_bad = abap_true.
          CONTINUE.
        ENDIF.

        DATA ls_fn TYPE vmds_ei_functions.
        CLEAR ls_fn.
        ls_fn-task           = COND #( WHEN mo_cfg->has_wyt3( iv_lifnr = CONV lifnr( lv_lifnr )
                                                              iv_ekorg = CONV ekorg( lv_ekorg )
                                                              iv_parvw = CONV parvw( lv_parvw ) ) = abap_true
                                       THEN gc_u ELSE gc_i ).
        ls_fn-data_key-parvw = lv_parvw.
        ls_fn-data_key-parza = '000'.
        lcl_util=>set( EXPORTING iv_comp = 'PARTNER' iv_value = CONV string( lv_partn )
                       CHANGING cs_data = ls_fn-data cs_datax = ls_fn-datax ).
        APPEND ls_fn TO lt_fn.
      ENDLOOP.

      IF lv_bad = abap_true.
        IF p_stop = abap_true.
          EXIT.
        ENDIF.
        CONTINUE.
      ENDIF.
      IF lt_fn IS INITIAL.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'W'
                     iv_txt = 'No partner function supplied - row skipped' ).
        CONTINUE.
      ENDIF.

      " Account groups auto-create LF/RS/WL pointing at the vendor itself;
      " those must be sent back or the API removes them.
      merge_funcs( EXPORTING iv_lifnr = lv_lifnr iv_ekorg = lv_ekorg CHANGING ct_func = lt_fn ).

      DATA ls_data TYPE cvis_ei_extern.
      CLEAR ls_data.
      header( EXPORTING iv_lifnr = lv_lifnr iv_task = gc_u CHANGING cs_data = ls_data ).

      DATA ls_po TYPE vmds_ei_purchasing.
      CLEAR ls_po.
      ls_po-task              = COND #( WHEN mo_cfg->has_lfm1( iv_lifnr = CONV lifnr( lv_lifnr ) iv_ekorg = CONV ekorg( lv_ekorg ) ) = abap_true
                                        THEN gc_u ELSE gc_i ).
      ls_po-data_key-ekorg    = lv_ekorg.
      ls_po-functions-functions = lt_fn.
      APPEND ls_po TO ls_data-vendor-purchasing_data-purchasing.

      mo_cvis->post( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_k3 = lv_ekorg
                     is_data = ls_data ).

      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Tab 9 - Block_Unblocked  (9 columns, data from row 9)
*   col1 transaction code (LSMW artifact, ignored) | col2 LIFNR
*   col3 BUKRS | col4 EKORG | col5 SPERR | col6 SPERR_1
*   col7 SPERM | col8 SPERM_1 | col9 SPERQ
*
*   A blank cell means "leave this flag alone". To CLEAR a flag the cell
*   must contain UNBLOCK (or #BLANK#) - without that marker an unblock
*   cannot be expressed at all. This is the agreed template addition.
*----------------------------------------------------------------------*
CLASS lcl_h_blk DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
  PRIVATE SECTION.
    METHODS flag IMPORTING iv_cell TYPE string RETURNING VALUE(rv) TYPE string.
ENDCLASS.

CLASS lcl_h_blk IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_blk. ENDMETHOD.

  METHOD flag.
    DATA(lv) = to_upper( condense( iv_cell ) ).
    CASE lv.
      WHEN ''.                              CLEAR rv.
      WHEN 'UNBLOCK' OR 'U' OR gc_clear.    rv = gc_clear.
      WHEN 'BLOCK'.                         rv = 'X'.
      WHEN OTHERS.                          rv = lv.
    ENDCASE.
  ENDMETHOD.

  METHOD lif_h~run.
    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.

      DATA(lv_lifnr) = key_lifnr( is_row = ls_row iv_col = 2 ).
      DATA(lv_bukrs) = CONV bukrs( lcl_util=>cell( is_row = ls_row iv_col = 3 ) ).
      DATA(lv_ekorg) = CONV ekorg( lcl_util=>cell( is_row = ls_row iv_col = 4 ) ).

      IF lv_lifnr IS INITIAL.
        CONTINUE.
      ENDIF.
      IF mo_cfg->vend_exists( lv_lifnr ) = abap_false.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'E'
                     iv_txt = |Vendor { lv_lifnr } does not exist| ).
        CONTINUE.
      ENDIF.

      DATA(lv_s)   = flag( lcl_util=>cell( is_row = ls_row iv_col = 5 ) ).   " central posting
      DATA(lv_s1)  = flag( lcl_util=>cell( is_row = ls_row iv_col = 6 ) ).   " CC posting
      DATA(lv_m)   = flag( lcl_util=>cell( is_row = ls_row iv_col = 7 ) ).   " central purchasing
      DATA(lv_m1)  = flag( lcl_util=>cell( is_row = ls_row iv_col = 8 ) ).   " POrg purchasing
      DATA(lv_q)   = flag( lcl_util=>cell( is_row = ls_row iv_col = 9 ) ).   " function block

      " A block can only be set where the vendor is extended. An employee
      " supplier has no purchasing organisation at all, so a row that asks
      " for a purchasing-organisation block without naming one is not a
      " mistake to turn away - Cipla's own note on the test file reads
      " "Purchase Org is not applicable to Employee code". The block is put
      " where that vendor does carry one, centrally, and the row says so.
      IF lv_s1 IS NOT INITIAL AND lv_bukrs IS INITIAL.
        DATA(lv_s1w) = COND string(
          WHEN lv_s IS INITIAL
          THEN 'no company code in column 3 - the posting block was applied centrally (SPERR) instead'
          ELSE 'no company code in column 3 - the central posting block in column 5 covers this vendor' ).
        IF lv_s IS INITIAL.
          lv_s = lv_s1.
        ENDIF.
        CLEAR lv_s1.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'W'
                     iv_txt = |SPERR_1 (company-code block): { lv_s1w }| ).
      ENDIF.
      IF lv_m1 IS NOT INITIAL AND lv_ekorg IS INITIAL.
        DATA(lv_m1w) = COND string(
          WHEN lv_m IS INITIAL
          THEN 'no purchasing organisation in column 4 - the purchasing block was applied centrally (SPERM) instead'
          ELSE 'no purchasing organisation in column 4 - the central purchasing block in column 7 covers this vendor' ).
        IF lv_m IS INITIAL.
          lv_m = lv_m1.
        ENDIF.
        CLEAR lv_m1.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'W'
                     iv_txt = |SPERM_1 (purch.org block): { lv_m1w }| ).
      ENDIF.

      " SPERQ together with a company-code or purchasing-organisation block.
      " The template's guideline above column 9 says it should be blank then,
      " and that rule used to turn the row away. Cipla's own practice is the
      " other way round - "SPERQ cannot be blank in case of a vendor total
      " block" - and their row means both at once. So the row is no longer
      " refused here: it says what it is doing and goes to SAP, which is the
      " only place that can say whether the combination stands.
      IF lv_q IS NOT INITIAL AND lv_q <> gc_clear
         AND ( lv_s1 IS NOT INITIAL OR lv_m1 IS NOT INITIAL ).
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'W'
                     iv_txt = |SPERQ { lv_q } is set together with a block at company code or | &&
                              |purchasing organisation level - the template's guideline has SPERQ | &&
                              |blank in that case, and both are being sent as the row asks| ).
      ENDIF.
      " 01, 02 and 99 are what the template lists. Anything else is passed
      " on as it stands - the domain may know more - but it is worth saying.
      IF lv_q IS NOT INITIAL AND lv_q <> gc_clear
         AND lv_q <> '01' AND lv_q <> '02' AND lv_q <> '99'.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'W'
                     iv_txt = |SPERQ "{ lv_q }" is not one of the values the template lists - | &&
                              |01 block purchase order, 02 block quotation request and purchase | &&
                              |order, 99 total block| ).
      ENDIF.
      " ---- the row is the vendor's block state, as XK05 showed it -------
      " Until 18.12.2026 an empty cell meant "leave alone", and a block was
      " removed only by UNBLOCK / U / #BLANK# in the cell. The MDM team's
      " files have the cells of a vendor to be unblocked empty - as the XK05
      " recording took them, which set every flag of the screen to the
      " file's value - and each row ended as "No block indicator supplied -
      " row skipped" (Cipla, CRS, vendors 900003376 to 900003383). Now a
      " filled cell sets the block and an empty cell removes it, at the
      " levels the row names: the vendor as a whole always, the company code
      " and the purchasing organisation where the row gives one. Only what
      " differs from what the vendor has is sent, and each change is said.
      DATA: lv_cs   TYPE lfa1-sperr,          " what the vendor has now
            lv_cm   TYPE lfa1-sperm,
            lv_cq   TYPE lfa1-sperq,
            lv_cs1  TYPE lfb1-sperr,
            lv_cm1  TYPE lfm1-sperm,
            lv_hasb TYPE abap_bool,
            lv_hasm TYPE abap_bool,
            lv_chg  TYPE i.
      CLEAR: lv_cs, lv_cm, lv_cq, lv_cs1, lv_cm1, lv_hasb, lv_hasm, lv_chg.
      SELECT SINGLE sperr, sperm, sperq FROM lfa1 WHERE lifnr = @lv_lifnr
        INTO (@lv_cs, @lv_cm, @lv_cq).
      IF sy-subrc <> 0.
        CLEAR: lv_cs, lv_cm, lv_cq.
      ENDIF.
      IF lv_bukrs IS NOT INITIAL.
        SELECT SINGLE sperr FROM lfb1 WHERE lifnr = @lv_lifnr AND bukrs = @lv_bukrs INTO @lv_cs1.
        IF sy-subrc = 0.
          lv_hasb = abap_true.
        ELSE.
          CLEAR lv_cs1.
        ENDIF.
      ENDIF.
      IF lv_ekorg IS NOT INITIAL.
        SELECT SINGLE sperm FROM lfm1 WHERE lifnr = @lv_lifnr AND ekorg = @lv_ekorg INTO @lv_cm1.
        IF sy-subrc = 0.
          lv_hasm = abap_true.
        ELSE.
          CLEAR lv_cm1.
        ENDIF.
      ENDIF.
      " What the row wants: a block, or none.
      DATA(lv_ws)  = xsdbool( lv_s  IS NOT INITIAL AND lv_s  <> gc_clear ).
      DATA(lv_wm)  = xsdbool( lv_m  IS NOT INITIAL AND lv_m  <> gc_clear ).
      DATA(lv_ws1) = xsdbool( lv_s1 IS NOT INITIAL AND lv_s1 <> gc_clear ).
      DATA(lv_wm1) = xsdbool( lv_m1 IS NOT INITIAL AND lv_m1 <> gc_clear ).
      DATA(lv_wq)  = COND string( WHEN lv_q = gc_clear THEN `` ELSE lv_q ).

      DATA ls_data TYPE cvis_ei_extern.
      CLEAR ls_data.
      header( EXPORTING iv_lifnr = lv_lifnr iv_task = gc_u CHANGING cs_data = ls_data ).

      " ---- the vendor as a whole
      IF lv_ws <> xsdbool( lv_cs IS NOT INITIAL ).
        lcl_util=>set( EXPORTING iv_comp = 'SPERR' iv_value = COND string( WHEN lv_ws = abap_true THEN lv_s ELSE gc_clear )
                                 iv_force = abap_true
                       CHANGING  cs_data  = ls_data-vendor-central_data-central-data
                                 cs_datax = ls_data-vendor-central_data-central-datax ).
        lv_chg = lv_chg + 1.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'I' iv_st = 'LFA1' iv_fl = 'SPERR'
                     iv_txt = |Posting block, all company codes (SPERR): | &&
                              COND string( WHEN lv_ws = abap_true THEN `set` ELSE `removed` ) ).
      ENDIF.
      IF lv_wm <> xsdbool( lv_cm IS NOT INITIAL ).
        lcl_util=>set( EXPORTING iv_comp = 'SPERM' iv_value = COND string( WHEN lv_wm = abap_true THEN lv_m ELSE gc_clear )
                                 iv_force = abap_true
                       CHANGING  cs_data  = ls_data-vendor-central_data-central-data
                                 cs_datax = ls_data-vendor-central_data-central-datax ).
        lv_chg = lv_chg + 1.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'I' iv_st = 'LFA1' iv_fl = 'SPERM'
                     iv_txt = |Purchasing block, all purchasing organisations (SPERM): | &&
                              COND string( WHEN lv_wm = abap_true THEN `set` ELSE `removed` ) ).
      ENDIF.
      IF lv_wq <> condense( CONV string( lv_cq ) ).
        lcl_util=>set( EXPORTING iv_comp = 'SPERQ' iv_value = COND string( WHEN lv_wq IS NOT INITIAL THEN lv_wq ELSE gc_clear )
                                 iv_force = abap_true
                       CHANGING  cs_data  = ls_data-vendor-central_data-central-data
                                 cs_datax = ls_data-vendor-central_data-central-datax ).
        lv_chg = lv_chg + 1.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'I' iv_st = 'LFA1' iv_fl = 'SPERQ'
                     iv_txt = |Function block (SPERQ): "{ lv_cq }" -> "{ lv_wq }"| ).
      ENDIF.

      " ---- the company code of the row
      IF lv_bukrs IS NOT INITIAL.
        IF lv_hasb = abap_false.
          IF lv_ws1 = abap_true.
            mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'W'
                         iv_txt = |Vendor { lv_lifnr ALPHA = OUT } is not in company code { lv_bukrs } - there is | &&
                                  |nothing to block there (SPERR_1)| ).
          ENDIF.
        ELSEIF lv_ws1 <> xsdbool( lv_cs1 IS NOT INITIAL ).
          DATA ls_cc TYPE vmds_ei_company.
          CLEAR ls_cc.
          ls_cc-task           = gc_u.
          ls_cc-data_key-bukrs = lv_bukrs.
          lcl_util=>set( EXPORTING iv_comp = 'SPERR' iv_value = COND string( WHEN lv_ws1 = abap_true THEN lv_s1 ELSE gc_clear )
                                   iv_force = abap_true
                         CHANGING cs_data = ls_cc-data cs_datax = ls_cc-datax ).
          APPEND ls_cc TO ls_data-vendor-company_data-company.
          lv_chg = lv_chg + 1.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_ty = 'I' iv_st = 'LFB1' iv_fl = 'SPERR'
                       iv_txt = |Posting block in company code { lv_bukrs } (SPERR_1): | &&
                                COND string( WHEN lv_ws1 = abap_true THEN `set` ELSE `removed` ) ).
        ENDIF.
      ENDIF.

      " ---- the purchasing organisation of the row
      IF lv_ekorg IS NOT INITIAL.
        IF lv_hasm = abap_false.
          IF lv_wm1 = abap_true.
            mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k3 = lv_ekorg iv_ty = 'W'
                         iv_txt = |Vendor { lv_lifnr ALPHA = OUT } is not in purchasing organisation { lv_ekorg } - | &&
                                  |there is nothing to block there (SPERM_1)| ).
          ENDIF.
        ELSEIF lv_wm1 <> xsdbool( lv_cm1 IS NOT INITIAL ).
          DATA ls_po TYPE vmds_ei_purchasing.
          CLEAR ls_po.
          ls_po-task           = gc_u.
          ls_po-data_key-ekorg = lv_ekorg.
          lcl_util=>set( EXPORTING iv_comp = 'SPERM' iv_value = COND string( WHEN lv_wm1 = abap_true THEN lv_m1 ELSE gc_clear )
                                   iv_force = abap_true
                         CHANGING cs_data = ls_po-data cs_datax = ls_po-datax ).
          APPEND ls_po TO ls_data-vendor-purchasing_data-purchasing.
          lv_chg = lv_chg + 1.
          mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k3 = lv_ekorg iv_ty = 'I' iv_st = 'LFM1' iv_fl = 'SPERM'
                       iv_txt = |Purchasing block in purchasing organisation { lv_ekorg } (SPERM_1): | &&
                                COND string( WHEN lv_wm1 = abap_true THEN `set` ELSE `removed` ) ).
        ENDIF.
      ENDIF.

      IF lv_chg = 0.
        mo_log->add( iv_row = ls_row-row iv_k1 = lv_lifnr iv_ty = 'W'
                     iv_txt = |Nothing to change - vendor { lv_lifnr ALPHA = OUT } has exactly the blocks of this row | &&
                              |already (a filled cell is a block, an empty cell is none)| ).
        CONTINUE.
      ENDIF.

      mo_cvis->post( iv_row = ls_row-row iv_k1 = lv_lifnr iv_k2 = lv_bukrs iv_k3 = lv_ekorg
                     is_data = ls_data ).

      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* LCL_XLSX - writes a workbook
*   An .xlsx is a zip of OpenXML parts. Only four are needed for a plain
*   sheet, and every value is written as an inline string so no shared
*   string table or styles are required - which is also what keeps the
*   file readable by CL_FDT_XL_SPREADSHEET on the way back in.
*----------------------------------------------------------------------*
CLASS lcl_xlsx DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS build
      IMPORTING iv_sheet  TYPE clike
                it_head   TYPE tt_cell
                it_row    TYPE tt_row
      RETURNING VALUE(rv) TYPE xstring
      RAISING   lcx_upl.
  PRIVATE SECTION.
    " The workbook is read back by CL_FDT_XL_SPREADSHEET, which is not a
    " general .xlsx reader: it takes the text of a cell from the shared
    " string table and nowhere else, and it expects the parts Excel itself
    " writes. A four-part package of inline strings loads in Excel and is
    " refused by it, so every part below is written and every text cell
    " points into xl/sharedStrings.xml.
    TYPES: BEGIN OF ty_si,
             text TYPE string,
             idx  TYPE i,
           END OF ty_si.
    CLASS-DATA mt_si  TYPE HASHED TABLE OF ty_si WITH UNIQUE KEY text.
    CLASS-DATA mt_txt TYPE string_table.
    CLASS-DATA mv_use TYPE i.

    CLASS-METHODS si
      IMPORTING iv_text   TYPE string
      RETURNING VALUE(rv) TYPE i.
    CLASS-METHODS row_xml
      IMPORTING it_cells  TYPE tt_cell
                iv_row    TYPE i
      RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS to_x
      IMPORTING iv_in     TYPE string
      RETURNING VALUE(rv) TYPE xstring
      RAISING   lcx_upl.
ENDCLASS.

CLASS lcl_xlsx IMPLEMENTATION.

  METHOD to_x.
    TRY.
        rv = cl_abap_conv_codepage=>create_out( codepage = `UTF-8` )->convert( iv_in ).
      CATCH cx_root INTO DATA(lx).
        RAISE EXCEPTION NEW lcx_upl( |The workbook could not be encoded: { lx->get_text( ) }| ).
    ENDTRY.
  ENDMETHOD.

  METHOD si.
    " The index of a text in the shared string table, adding it if it is
    " not there yet. MV_USE counts the cells that point at one, which is
    " what the sst element's "count" attribute means.
    mv_use = mv_use + 1.
    READ TABLE mt_si WITH TABLE KEY text = iv_text INTO DATA(ls_si).
    IF sy-subrc = 0.
      rv = ls_si-idx.
      RETURN.
    ENDIF.
    APPEND iv_text TO mt_txt.
    rv = lines( mt_txt ) - 1.
    INSERT VALUE ty_si( text = iv_text idx = rv ) INTO TABLE mt_si.
  ENDMETHOD.

  METHOD row_xml.
    rv = |<row r="{ iv_row }">|.
    LOOP AT it_cells INTO DATA(lv_cell).
      " Taken before anything else runs: READ TABLE inside SI( ) sets
      " SY-TABIX, and the column number is wanted, not that.
      DATA(lv_col) = sy-tabix.
      " Column A is always written, empty or not. CL_FDT_XL_SPREADSHEET
      " builds its table from the cells it finds, so a row that starts at B
      " comes back one column short and every value sits one place to the
      " left of where the template says it is. The templates whose first
      " column is a label leave A empty, which is exactly that case.
      IF lv_cell IS INITIAL AND lv_col > 1.
        CONTINUE.                              " an empty cell is left out
      ENDIF.
      DATA(lv_ix) = si( lv_cell ).
      rv = rv && |<c r="{ lcl_util=>col_letter( lv_col ) }{ iv_row }" t="s">| &&
                 |<v>{ lv_ix }</v></c>|.
    ENDLOOP.
    rv = rv && |</row>|.
  ENDMETHOD.

  METHOD build.
    CLEAR: mt_si, mt_txt, mv_use.

    " Excel limits a sheet name to 31 characters and forbids : \ / ? * [ ]
    DATA(lv_name) = condense( CONV string( iv_sheet ) ).
    REPLACE ALL OCCURRENCES OF PCRE '[:\\\\/?*\[\]]' IN lv_name WITH ` `.
    IF strlen( lv_name ) > 31.
      lv_name = lv_name(31).
    ENDIF.
    IF lv_name IS INITIAL.
      lv_name = 'Sheet1'.
    ENDIF.

    " ---- the sheet, and with it the shared string table ----------------
    DATA(lv_body) = row_xml( it_cells = it_head iv_row = 1 ).
    DATA(lv_wide) = lines( it_head ).
    LOOP AT it_row INTO DATA(ls_row).
      lv_body = lv_body && row_xml( it_cells = ls_row-cells iv_row = sy-tabix + 1 ).
      IF lines( ls_row-cells ) > lv_wide.
        lv_wide = lines( ls_row-cells ).
      ENDIF.
    ENDLOOP.
    IF lv_wide < 1.
      lv_wide = 1.
    ENDIF.
    DATA(lv_dim) = |A1:{ lcl_util=>col_letter( lv_wide ) }{ lines( it_row ) + 1 }|.

    DATA(lv_sheet) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" | &&
      |xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">| &&
      |<dimension ref="{ lv_dim }"/>| &&
      |<sheetViews><sheetView tabSelected="1" workbookViewId="0"/></sheetViews>| &&
      |<sheetFormatPr defaultRowHeight="15"/>| &&
      |<sheetData>| && lv_body && |</sheetData>| &&
      |</worksheet>|.

    " ---- shared strings -------------------------------------------------
    DATA(lv_sst) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<sst xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" | &&
      |count="{ mv_use }" uniqueCount="{ lines( mt_txt ) }">|.
    LOOP AT mt_txt INTO DATA(lv_t).
      lv_sst = lv_sst && |<si><t xml:space="preserve">{ lcl_util=>xml_escape( lv_t ) }</t></si>|.
    ENDLOOP.
    lv_sst = lv_sst && |</sst>|.

    " ---- styles: one font, one format, which is all that is referenced --
    DATA(lv_sty) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<styleSheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">| &&
      |<fonts count="1"><font><sz val="11"/><name val="Calibri"/><family val="2"/></font></fonts>| &&
      |<fills count="2"><fill><patternFill patternType="none"/></fill>| &&
      |<fill><patternFill patternType="gray125"/></fill></fills>| &&
      |<borders count="1"><border><left/><right/><top/><bottom/><diagonal/></border></borders>| &&
      |<cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs>| &&
      |<cellXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0"/></cellXfs>| &&
      |<cellStyles count="1"><cellStyle name="Normal" xfId="0" builtinId="0"/></cellStyles>| &&
      |</styleSheet>|.

    DATA(lv_types) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">| &&
      |<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>| &&
      |<Default Extension="xml" ContentType="application/xml"/>| &&
      |<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>| &&
      |<Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>| &&
      |<Override PartName="/xl/sharedStrings.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sharedStrings+xml"/>| &&
      |<Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/>| &&
      |<Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/>| &&
      |<Override PartName="/docProps/app.xml" ContentType="application/vnd.openxmlformats-officedocument.extended-properties+xml"/>| &&
      |</Types>|.

    DATA(lv_rels) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">| &&
      |<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>| &&
      |<Relationship Id="rId2" Type="http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/>| &&
      |<Relationship Id="rId3" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/extended-properties" Target="docProps/app.xml"/>| &&
      |</Relationships>|.

    DATA(lv_wb) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" | &&
      |xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">| &&
      |<bookViews><workbookView/></bookViews>| &&
      |<sheets><sheet name="{ lcl_util=>xml_escape( lv_name ) }" sheetId="1" r:id="rId1"/></sheets>| &&
      |</workbook>|.

    DATA(lv_wbrels) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">| &&
      |<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/>| &&
      |<Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>| &&
      |<Relationship Id="rId3" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/sharedStrings" Target="sharedStrings.xml"/>| &&
      |</Relationships>|.

    DATA(lv_core) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<cp:coreProperties | &&
      |xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties" | &&
      |xmlns:dc="http://purl.org/dc/elements/1.1/" | &&
      |xmlns:dcterms="http://purl.org/dc/terms/" | &&
      |xmlns:dcmitype="http://purl.org/dc/dcmitype/" | &&
      |xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">| &&
      |<dc:creator>ZMMS_BP_MASS_UPLOAD</dc:creator>| &&
      |<cp:lastModifiedBy>ZMMS_BP_MASS_UPLOAD</cp:lastModifiedBy>| &&
      |</cp:coreProperties>|.

    DATA(lv_app) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<Properties | &&
      |xmlns="http://schemas.openxmlformats.org/officeDocument/2006/extended-properties" | &&
      |xmlns:vt="http://schemas.openxmlformats.org/officeDocument/2006/docPropsVTypes">| &&
      |<Application>SAP</Application>| &&
      |</Properties>|.

    DATA(lo_zip) = NEW cl_abap_zip( ).
    lo_zip->add( name = '[Content_Types].xml'        content = to_x( lv_types ) ).
    lo_zip->add( name = '_rels/.rels'                content = to_x( lv_rels ) ).
    lo_zip->add( name = 'docProps/core.xml'          content = to_x( lv_core ) ).
    lo_zip->add( name = 'docProps/app.xml'           content = to_x( lv_app ) ).
    lo_zip->add( name = 'xl/workbook.xml'            content = to_x( lv_wb ) ).
    lo_zip->add( name = 'xl/_rels/workbook.xml.rels' content = to_x( lv_wbrels ) ).
    lo_zip->add( name = 'xl/styles.xml'              content = to_x( lv_sty ) ).
    lo_zip->add( name = 'xl/sharedStrings.xml'       content = to_x( lv_sst ) ).
    lo_zip->add( name = 'xl/worksheets/sheet1.xml'   content = to_x( lv_sheet ) ).
    rv = lo_zip->save( ).
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* The download half
*   Reads existing vendors and writes them into the scenario's tab, laid
*   out as LCL_MAP says - the file the upload half reads. It changes
*   nothing in the system.
*
* LCL_DL_SRC - reads the master data
*   Through the same external interface the upload writes through, so the
*   structures line up field for field. Read only.
*----------------------------------------------------------------------*
CLASS lcl_dl_src DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_key,
             lifnr   TYPE lifnr,
             partner TYPE bu_partner,
           END OF ty_key,
           tt_key TYPE STANDARD TABLE OF ty_key WITH EMPTY KEY.

    " What the selection screen asked for: suppliers, plus whatever sits
    " behind the business partners it names.
    CLASS-METHODS keys
      RETURNING VALUE(rt) TYPE tt_key.

    CLASS-METHODS vendor
      IMPORTING iv_lifnr TYPE lifnr
      EXPORTING es_data  TYPE vmds_ei_extern
      RAISING   lcx_upl.

    CLASS-METHODS title_text
      IMPORTING iv_title  TYPE clike
      RETURNING VALUE(rv) TYPE string.

    " The business partner's standard industry sector (BUT0IS) - column 40.
    CLASS-METHODS industry
      IMPORTING VALUE(iv_lifnr)   TYPE lifnr
                VALUE(iv_partner) TYPE bu_partner
      RETURNING VALUE(rv)         TYPE string.

    " Two things the supplier interface does not carry: the bank master
    " behind the vendor's own bank details, and the TAN exemption blocks.
    " Passed by value with the dictionary type they are read with: an Open
    " SQL host variable needs a type the compiler knows, and a by-reference
    " parameter of a fixed type will not take anything else.
    CLASS-METHODS bank_master
      IMPORTING VALUE(iv_banks) TYPE banks
                VALUE(iv_bankl) TYPE bankl
      EXPORTING es_bnka         TYPE bnka.

    " Component names are the table's own, so a column can be looked up by
    " the same field name the upload writes.
    TYPES: BEGIN OF ty_tan,
             seccode         TYPE string,
             witht           TYPE string,
             wt_withcd       TYPE string,
             wt_exnr         TYPE string,
             wt_exrt         TYPE string,
             wt_exdf         TYPE string,
             wt_exdt         TYPE string,
             fiwtin_exem_thr TYPE string,
             waers           TYPE string,
           END OF ty_tan,
           tt_tan TYPE STANDARD TABLE OF ty_tan WITH EMPTY KEY.

    CLASS-METHODS tan_exem
      IMPORTING VALUE(iv_lifnr) TYPE lifnr
                VALUE(iv_bukrs) TYPE bukrs
      RETURNING VALUE(rt)       TYPE tt_tan.

    " Withholding tax, read from the table the interface writes to. The
    " company-code node of the extract carries it, but only when the
    " interface chooses to fill that node - and a sample with no tax type
    " in it looks exactly like a vendor with no tax type. Reading LFBW
    " settles which of the two it is.
    TYPES: BEGIN OF ty_wtax,
             witht     TYPE string,
             wt_withcd TYPE string,
             wt_subjct TYPE string,
             qsrec     TYPE string,
             wt_wtstcd TYPE string,
             wt_exnr   TYPE string,
             wt_exrt   TYPE string,
             wt_wtexrs TYPE string,
             wt_exdf   TYPE string,
             wt_exdt   TYPE string,
           END OF ty_wtax,
           tt_wtax TYPE STANDARD TABLE OF ty_wtax WITH EMPTY KEY.

    CLASS-METHODS wtax
      IMPORTING VALUE(iv_lifnr) TYPE lifnr
                VALUE(iv_bukrs) TYPE bukrs
      RETURNING VALUE(rt)       TYPE tt_wtax.
  PRIVATE SECTION.
    CLASS-METHODS first_error
      IMPORTING is_error  TYPE cvis_message
      RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS pick
      IMPORTING is_row    TYPE any
                iv_fld    TYPE clike
      RETURNING VALUE(rv) TYPE string.
ENDCLASS.

CLASS lcl_dl_src IMPLEMENTATION.

  METHOD keys.
    DATA ls_key TYPE ty_key.

    IF s_lifnr[] IS NOT INITIAL.
      SELECT lifnr FROM lfa1 WHERE lifnr IN @s_lifnr
        ORDER BY lifnr INTO TABLE @DATA(lt_v) UP TO @p_max ROWS.
      LOOP AT lt_v INTO DATA(lv_v).
        CLEAR ls_key.
        ls_key-lifnr = lv_v-lifnr.
        APPEND ls_key TO rt.
      ENDLOOP.
    ENDIF.
    IF s_bp[] IS NOT INITIAL.
      SELECT b~partner, l~vendor FROM but000 AS b
        INNER JOIN cvi_vend_link AS l ON l~partner_guid = b~partner_guid
        WHERE b~partner IN @s_bp
        ORDER BY b~partner INTO TABLE @DATA(lt_bv) UP TO @p_max ROWS.
      LOOP AT lt_bv INTO DATA(ls_bv).
        IF line_exists( rt[ lifnr = ls_bv-vendor ] ).
          CONTINUE.
        ENDIF.
        CLEAR ls_key.
        ls_key-lifnr   = ls_bv-vendor.
        ls_key-partner = ls_bv-partner.
        APPEND ls_key TO rt.
      ENDLOOP.
    ENDIF.
  ENDMETHOD.

  METHOD first_error.
    FIELD-SYMBOLS <lt_msg> TYPE ANY TABLE.
    ASSIGN COMPONENT 'MESSAGES' OF STRUCTURE is_error TO <lt_msg>.
    IF <lt_msg> IS NOT ASSIGNED.
      RETURN.
    ENDIF.
    LOOP AT <lt_msg> ASSIGNING FIELD-SYMBOL(<ls_msg>).
      DATA ls_ret TYPE bapiret2.
      CLEAR ls_ret.
      MOVE-CORRESPONDING <ls_msg> TO ls_ret.
      IF ls_ret-message IS NOT INITIAL.
        rv = ls_ret-message.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.


  METHOD vendor.
    CLEAR es_data.
    DATA ls_in TYPE vmds_ei_main.
    APPEND VALUE vmds_ei_extern( header-object_task           = gc_task_read
                                 header-object_instance-lifnr = iv_lifnr ) TO ls_in-vendors.

    DATA ls_out TYPE vmds_ei_main.
    DATA ls_err TYPE cvis_message.
    TRY.
        vmd_ei_api_extract=>get_data( EXPORTING is_master_data = ls_in
                                      IMPORTING es_master_data = ls_out
                                                es_error       = ls_err ).
      CATCH cx_root INTO DATA(lx).
        RAISE EXCEPTION NEW lcx_upl( |Supplier { iv_lifnr } could not be read: { lx->get_text( ) }| ).
    ENDTRY.

    IF ls_err-is_error = abap_true.
      DATA(lv_t) = first_error( ls_err ).
      RAISE EXCEPTION NEW lcx_upl( |Supplier { iv_lifnr } could not be read: { lv_t }| ).
    ENDIF.
    IF ls_out-vendors IS INITIAL.
      RAISE EXCEPTION NEW lcx_upl( |Supplier { iv_lifnr } does not exist| ).
    ENDIF.
    es_data = ls_out-vendors[ 1 ].
  ENDMETHOD.

  METHOD bank_master.
    CLEAR es_bnka.
    IF iv_banks IS INITIAL OR iv_bankl IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE * FROM bnka
      WHERE banks = @iv_banks AND bankl = @iv_bankl
      INTO @es_bnka.
  ENDMETHOD.

  METHOD tan_exem.
    " FIWTIN_TAN_EXEM is the table behind J_1ITAN_EXEM_SAVE, which the
    " upload writes through. It belongs to the India localisation,
    " so the table is looked up before it is read - a system without it
    " gets an empty result rather than a short dump.
    SELECT SINGLE @abap_true FROM dd02l
      WHERE tabname = 'FIWTIN_TAN_EXEM' AND tabclass = 'TRANSP' AND as4local = 'A'
      INTO @DATA(lv_there).
    IF lv_there <> abap_true.
      RETURN.
    ENDIF.

    DATA lr_tab TYPE REF TO data.
    FIELD-SYMBOLS <lt> TYPE STANDARD TABLE.

    TRY.
        CREATE DATA lr_tab TYPE STANDARD TABLE OF ('FIWTIN_TAN_EXEM').
        ASSIGN lr_tab->* TO <lt>.
        IF <lt> IS NOT ASSIGNED.
          RETURN.
        ENDIF.
        SELECT * FROM ('FIWTIN_TAN_EXEM')
          WHERE koart = 'K' AND accno = @iv_lifnr AND bukrs = @iv_bukrs
          INTO CORRESPONDING FIELDS OF TABLE @<lt> UP TO 2 ROWS.
      CATCH cx_root.
        RETURN.
    ENDTRY.

    FIELD-SYMBOLS <ls> TYPE any.
    LOOP AT <lt> ASSIGNING <ls>.
      DATA ls_t TYPE ty_tan.
      CLEAR ls_t.
      ls_t-seccode         = pick( is_row = <ls> iv_fld = 'SECCODE' ).
      ls_t-witht           = pick( is_row = <ls> iv_fld = 'WITHT' ).
      ls_t-wt_withcd       = pick( is_row = <ls> iv_fld = 'WT_WITHCD' ).
      ls_t-wt_exnr         = pick( is_row = <ls> iv_fld = 'WT_EXNR' ).
      ls_t-wt_exrt         = pick( is_row = <ls> iv_fld = 'WT_EXRT' ).
      ls_t-wt_exdf         = pick( is_row = <ls> iv_fld = 'WT_EXDF' ).
      ls_t-wt_exdt         = pick( is_row = <ls> iv_fld = 'WT_EXDT' ).
      ls_t-fiwtin_exem_thr = pick( is_row = <ls> iv_fld = 'FIWTIN_EXEM_THR' ).
      ls_t-waers           = pick( is_row = <ls> iv_fld = 'WAERS' ).
      APPEND ls_t TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD wtax.
    SELECT witht, wt_withcd, wt_subjct, qsrec, wt_wtstcd,
           wt_exnr, wt_exrt, wt_wtexrs, wt_exdf, wt_exdt
      FROM lfbw
      WHERE lifnr = @iv_lifnr AND bukrs = @iv_bukrs
      ORDER BY witht
      INTO TABLE @DATA(lt_w) UP TO 6 ROWS.

    LOOP AT lt_w INTO DATA(ls_w).
      DATA ls_r TYPE ty_wtax.
      CLEAR ls_r.
      ls_r-witht     = lcl_util=>text( iv_value = ls_w-witht     iv_fmt = '' ).
      ls_r-wt_withcd = lcl_util=>text( iv_value = ls_w-wt_withcd iv_fmt = '' ).
      ls_r-wt_subjct = lcl_util=>text( iv_value = ls_w-wt_subjct iv_fmt = '' ).
      ls_r-qsrec     = lcl_util=>text( iv_value = ls_w-qsrec     iv_fmt = '' ).
      ls_r-wt_wtstcd = lcl_util=>text( iv_value = ls_w-wt_wtstcd iv_fmt = '' ).
      ls_r-wt_exnr   = lcl_util=>text( iv_value = ls_w-wt_exnr   iv_fmt = '' ).
      ls_r-wt_exrt   = lcl_util=>text( iv_value = ls_w-wt_exrt   iv_fmt = '' ).
      ls_r-wt_wtexrs = lcl_util=>text( iv_value = ls_w-wt_wtexrs iv_fmt = '' ).
      ls_r-wt_exdf   = lcl_util=>text( iv_value = ls_w-wt_exdf   iv_fmt = '' ).
      ls_r-wt_exdt   = lcl_util=>text( iv_value = ls_w-wt_exdt   iv_fmt = '' ).
      APPEND ls_r TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD pick.
    FIELD-SYMBOLS <lv> TYPE any.
    ASSIGN COMPONENT iv_fld OF STRUCTURE is_row TO <lv>.
    IF sy-subrc = 0.
      rv = lcl_util=>text( iv_value = <lv> iv_fmt = '' ).
    ENDIF.
  ENDMETHOD.

  METHOD industry.
    DATA(lv_bp) = iv_partner.
    IF lv_bp IS INITIAL.
      SELECT SINGLE b~partner FROM but000 AS b
        INNER JOIN cvi_vend_link AS l ON l~partner_guid = b~partner_guid
        WHERE l~vendor = @iv_lifnr INTO @lv_bp.
    ENDIF.
    IF lv_bp IS INITIAL.
      RETURN.
    ENDIF.
    " The standard one first; a partner with industries but none marked
    " standard still shows one.
    SELECT istype, ind_sector, isdef FROM but0is WHERE partner = @lv_bp
      ORDER BY isdef DESCENDING, istype, ind_sector
      INTO TABLE @DATA(lt_is) UP TO 1 ROWS.
    READ TABLE lt_is INTO DATA(ls_is) INDEX 1.
    IF sy-subrc = 0.
      rv = ls_is-ind_sector.
    ENDIF.
  ENDMETHOD.

  METHOD title_text.
    " The templates carry the title as text, the master data as a key.
    DATA(lv_key) = CONV ad_title( iv_title ).
    IF lv_key IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE title_medi FROM tsad3t
      WHERE langu = @sy-langu AND title = @lv_key INTO @rv.
    IF sy-subrc <> 0.
      rv = lv_key.
    ENDIF.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* LCL_DL_ENG - turns master data into rows of the scenario's tab
*----------------------------------------------------------------------*
CLASS lcl_dl_eng DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS constructor IMPORTING iv_scen TYPE char2.
    METHODS run.
    METHODS head RETURNING VALUE(rt) TYPE tt_cell.
    METHODS rows RETURNING VALUE(rt) TYPE tt_row.
    METHODS log  RETURNING VALUE(rt) TYPE tt_dmsg.
  PRIVATE SECTION.
    DATA mv_scen TYPE char2.
    DATA mt_col  TYPE tt_col.
    DATA mt_row  TYPE tt_row.
    DATA mt_dmsg  TYPE tt_dmsg.
    DATA mv_wide TYPE i.

    METHODS add_msg IMPORTING iv_key TYPE clike iv_type TYPE char1 iv_text TYPE clike.
    METHODS put     IMPORTING iv_col TYPE i iv_val TYPE clike CHANGING cs_row TYPE ty_row.
    METHODS comp    IMPORTING is_any TYPE any iv_fld TYPE clike iv_fmt TYPE clike
                    RETURNING VALUE(rv) TYPE string.
    METHODS empty_row RETURNING VALUE(rs) TYPE ty_row.

    METHODS vend IMPORTING is_key TYPE lcl_dl_src=>ty_key.
    METHODS split_occ IMPORTING iv_in  TYPE clike
                      EXPORTING ev_fld TYPE string
                                ev_occ TYPE i.
ENDCLASS.

CLASS lcl_dl_eng IMPLEMENTATION.

  METHOD constructor.
    mv_scen = iv_scen.
    mt_col  = lcl_map=>for( iv_scen ).
    LOOP AT mt_col INTO DATA(ls_cl).
      IF ls_cl-col > mv_wide.
        mv_wide = ls_cl-col.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD head.
    DO mv_wide TIMES.
      APPEND INITIAL LINE TO rt.
    ENDDO.
    LOOP AT mt_col INTO DATA(ls_cl).
      READ TABLE rt ASSIGNING FIELD-SYMBOL(<lv>) INDEX ls_cl-col.
      IF sy-subrc = 0.
        <lv> = ls_cl-hdr.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD rows.
    rt = mt_row.
  ENDMETHOD.

  METHOD log.
    rt = mt_dmsg.
  ENDMETHOD.

  METHOD add_msg.
    APPEND VALUE ty_dmsg(
      icon    = COND #( WHEN iv_type = 'E' THEN icon_red_light
                        WHEN iv_type = 'W' THEN icon_yellow_light
                        WHEN iv_type = 'S' THEN icon_green_light
                        ELSE                    icon_information )
      objkey  = iv_key
      message = iv_text ) TO mt_dmsg.
  ENDMETHOD.

  METHOD empty_row.
    DO mv_wide TIMES.
      APPEND INITIAL LINE TO rs-cells.
    ENDDO.
  ENDMETHOD.

  METHOD put.
    IF iv_col < 1 OR iv_col > lines( cs_row-cells ) OR iv_val IS INITIAL.
      RETURN.
    ENDIF.
    READ TABLE cs_row-cells ASSIGNING FIELD-SYMBOL(<lv>) INDEX iv_col.
    IF sy-subrc = 0.
      <lv> = iv_val.
    ENDIF.
  ENDMETHOD.

  METHOD comp.
    FIELD-SYMBOLS <lv> TYPE any.
    ASSIGN COMPONENT iv_fld OF STRUCTURE is_any TO <lv>.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    rv = lcl_util=>text( iv_value = <lv> iv_fmt = iv_fmt ).
  ENDMETHOD.

  METHOD run.
    CLEAR mt_row.
    DATA(lt_key)  = lcl_dl_src=>keys( ).

    IF lt_key IS INITIAL.
      add_msg( iv_key = '' iv_type = 'W'
               iv_text = 'Nothing was found for the numbers given - the file has headings only' ).
      RETURN.
    ENDIF.

    LOOP AT lt_key INTO DATA(ls_key).
      IF lines( mt_row ) >= p_max.
        add_msg( iv_key = '' iv_type = 'W'
                 iv_text = |Stopped at { p_max } row(s) - raise "Rows at most" for more| ).
        EXIT.
      ENDIF.
      vend( ls_key ).
    ENDLOOP.
  ENDMETHOD.



  METHOD vend.
    DATA ls_v TYPE vmds_ei_extern.
    TRY.
        lcl_dl_src=>vendor( EXPORTING iv_lifnr = is_key-lifnr IMPORTING es_data = ls_v ).
      CATCH lcx_upl INTO DATA(lx).
        DATA(lv_t) = lx->get_text( ).
        add_msg( iv_key = is_key-lifnr iv_type = 'E' iv_text = lv_t ).
        RETURN.
    ENDTRY.

    DATA(lt_comp) = ls_v-company_data-company.
    DATA(lt_pur)  = ls_v-purchasing_data-purchasing.
    DATA(lt_bank) = ls_v-central_data-bankdetail-bankdetails.
    DATA ls_comp TYPE vmds_ei_company.
    DATA ls_pur  TYPE vmds_ei_purchasing.

    " The bank master behind the vendor's first bank detail - the only
    " source for the bank-key tab, which the supplier interface does not
    " carry at all.
    DATA ls_bnka TYPE bnka.
    DATA ls_bk1  TYPE cvis_ei_cvi_bankdetail.
    READ TABLE lt_bank INTO ls_bk1 INDEX 1.
    IF sy-subrc = 0.
      lcl_dl_src=>bank_master( EXPORTING iv_banks = CONV banks( ls_bk1-data_key-banks )
                                      iv_bankl = CONV bankl( ls_bk1-data_key-bankl )
                            IMPORTING es_bnka  = ls_bnka ).
    ENDIF.

    " Telephone, mobile, fax and e-mail, in the order they are held, so a
    " column asking for "the second one" gets the second one.
    DATA: lt_teln TYPE string_table,
          lt_telx TYPE string_table,
          lt_mobn TYPE string_table,
          lt_faxn TYPE string_table,
          lt_smtp TYPE string_table.
    LOOP AT ls_v-central_data-address-communication-phone-phone INTO DATA(ls_ph).
      " R_3_USER is a number, not a flag: space and 1 are a landline,
      " 2 and 3 a mobile.
      IF ls_ph-contact-data-r_3_user CA '23'.
        APPEND CONV string( ls_ph-contact-data-telephone ) TO lt_mobn.
      ELSE.
        APPEND CONV string( ls_ph-contact-data-telephone ) TO lt_teln.
        APPEND CONV string( ls_ph-contact-data-extension ) TO lt_telx.
      ENDIF.
    ENDLOOP.
    LOOP AT ls_v-central_data-address-communication-fax-fax INTO DATA(ls_fx).
      APPEND CONV string( ls_fx-contact-data-fax ) TO lt_faxn.
    ENDLOOP.
    LOOP AT ls_v-central_data-address-communication-smtp-smtp INTO DATA(ls_sm).
      APPEND CONV string( ls_sm-contact-data-e_mail ) TO lt_smtp.
    ENDLOOP.

    DATA lv_ci TYPE i.
    DATA lv_pi TYPE i.
    DATA(lv_cn) = COND i( WHEN lt_comp IS INITIAL THEN 1 ELSE lines( lt_comp ) ).
    DATA(lv_pn) = COND i( WHEN lt_pur  IS INITIAL THEN 1 ELSE lines( lt_pur ) ).

    lv_ci = 1.
    WHILE lv_ci <= lv_cn.
      CLEAR ls_comp.
      READ TABLE lt_comp INTO ls_comp INDEX lv_ci.
      DATA(lt_wt)  = ls_comp-wtax_type-wtax_type.
      DATA(lt_lfbw) = lcl_dl_src=>wtax( iv_lifnr = is_key-lifnr
                                     iv_bukrs = CONV bukrs( ls_comp-data_key-bukrs ) ).
      DATA(lt_tan) = lcl_dl_src=>tan_exem( iv_lifnr = is_key-lifnr
                                        iv_bukrs = CONV bukrs( ls_comp-data_key-bukrs ) ).
      lv_pi = 1.
      WHILE lv_pi <= lv_pn.
        CLEAR ls_pur.
        READ TABLE lt_pur INTO ls_pur INDEX lv_pi.
        DATA(lt_fn) = ls_pur-functions-functions.

        IF lines( mt_row ) >= p_max.
          lv_pi = lv_pn + 1.
          lv_ci = lv_cn + 1.
          EXIT.
        ENDIF.

        DATA(ls_row) = empty_row( ).
        LOOP AT mt_col INTO DATA(ls_col).
          DATA lv_val TYPE string.
          DATA lv_fld TYPE string.
          DATA lv_occ TYPE i.
          CLEAR lv_val.
          split_occ( EXPORTING iv_in  = ls_col-fld
                     IMPORTING ev_fld = lv_fld ev_occ = lv_occ ).

          CASE ls_col-node.
            WHEN 'K'.
              CASE lv_fld.
                " RLIFNR is the vendor the extension copies from. The
                " sample names the vendor itself, which is what an empty
                " cell means, so a downloaded row reads back unchanged.
                WHEN 'LIFNR' OR 'RLIFNR'.
                  lv_val = lcl_util=>text( iv_value = is_key-lifnr iv_fmt = 'AL' ).
                WHEN 'BUKRS' OR 'RBUKRS'. lv_val = ls_comp-data_key-bukrs.
                WHEN 'EKORG' OR 'REKORG'. lv_val = ls_pur-data_key-ekorg.
              ENDCASE.

            WHEN 'V'.
              lv_val = comp( is_any = ls_v-central_data-central-data
                             iv_fld = lv_fld iv_fmt = ls_col-fmt ).

            WHEN 'I'.
              lv_val = lcl_dl_src=>industry( iv_lifnr   = is_key-lifnr
                                             iv_partner = is_key-partner ).

            WHEN 'A'.
              lv_val = comp( is_any = ls_v-central_data-address-postal-data
                             iv_fld = lv_fld iv_fmt = ls_col-fmt ).
              IF ls_col-fmt = 'TT' AND lv_val IS NOT INITIAL.
                lv_val = lcl_dl_src=>title_text( lv_val ).
              ENDIF.

            WHEN 'M'.
              CASE lv_fld.
                WHEN 'TEL'.   READ TABLE lt_teln INTO lv_val INDEX 1.
                WHEN 'TELX'.  READ TABLE lt_telx INTO lv_val INDEX 1.
                WHEN 'TEL2'.  READ TABLE lt_teln INTO lv_val INDEX 2.
                WHEN 'TELX2'. READ TABLE lt_telx INTO lv_val INDEX 2.
                WHEN 'MOB'.   READ TABLE lt_mobn INTO lv_val INDEX 1.
                WHEN 'MOB2'.  READ TABLE lt_mobn INTO lv_val INDEX 2.
                WHEN 'FAX'.   READ TABLE lt_faxn INTO lv_val INDEX 1.
                WHEN 'SMT'.   READ TABLE lt_smtp INTO lv_val INDEX 1.
                WHEN 'SMT2'.  READ TABLE lt_smtp INTO lv_val INDEX 2.
              ENDCASE.
              IF sy-subrc <> 0.
                CLEAR lv_val.
              ENDIF.

            WHEN 'B'.
              lv_val = comp( is_any = ls_comp-data iv_fld = lv_fld iv_fmt = ls_col-fmt ).

            WHEN 'P'.
              lv_val = comp( is_any = ls_pur-data iv_fld = lv_fld iv_fmt = ls_col-fmt ).

            WHEN 'N'.
              DATA ls_bk TYPE cvis_ei_cvi_bankdetail.
              CLEAR ls_bk.
              READ TABLE lt_bank INTO ls_bk INDEX lv_occ.
              IF sy-subrc = 0.
                lv_val = comp( is_any = ls_bk-data_key iv_fld = lv_fld iv_fmt = ls_col-fmt ).
                IF lv_val IS INITIAL.
                  lv_val = comp( is_any = ls_bk-data iv_fld = lv_fld iv_fmt = ls_col-fmt ).
                ENDIF.
              ENDIF.

            WHEN 'W'.
              DATA ls_wt TYPE vmds_ei_wtax_type.
              CLEAR ls_wt.
              READ TABLE lt_wt INTO ls_wt INDEX lv_occ.
              IF sy-subrc = 0.
                lv_val = comp( is_any = ls_wt-data_key iv_fld = lv_fld iv_fmt = ls_col-fmt ).
                IF lv_val IS INITIAL.
                  lv_val = comp( is_any = ls_wt-data iv_fld = lv_fld iv_fmt = ls_col-fmt ).
                ENDIF.
              ELSE.
                " The interface returned no tax types - LFBW says whether
                " there are none or the node simply was not filled.
                DATA ls_lfbw TYPE lcl_dl_src=>ty_wtax.
                CLEAR ls_lfbw.
                READ TABLE lt_lfbw INTO ls_lfbw INDEX lv_occ.
                IF sy-subrc = 0.
                  lv_val = comp( is_any = ls_lfbw iv_fld = lv_fld iv_fmt = ls_col-fmt ).
                ENDIF.
              ENDIF.

            WHEN 'F'.
              DATA ls_fn TYPE vmds_ei_functions.
              CLEAR ls_fn.
              READ TABLE lt_fn INTO ls_fn INDEX lv_occ.
              IF sy-subrc = 0.
                lv_val = comp( is_any = ls_fn-data_key iv_fld = lv_fld iv_fmt = ls_col-fmt ).
                IF lv_val IS INITIAL.
                  lv_val = comp( is_any = ls_fn-data iv_fld = lv_fld iv_fmt = 'AL' ).
                ENDIF.
              ENDIF.

            WHEN 'X'.
              DATA ls_tan TYPE lcl_dl_src=>ty_tan.
              CLEAR ls_tan.
              READ TABLE lt_tan INTO ls_tan INDEX lv_occ.
              IF sy-subrc = 0.
                lv_val = comp( is_any = ls_tan iv_fld = lv_fld iv_fmt = ls_col-fmt ).
              ENDIF.

            WHEN 'Y'.
              lv_val = comp( is_any = ls_bnka iv_fld = lv_fld iv_fmt = ls_col-fmt ).
          ENDCASE.

          put( EXPORTING iv_col = ls_col-col iv_val = lv_val CHANGING cs_row = ls_row ).
        ENDLOOP.

        APPEND ls_row TO mt_row.
        add_msg( iv_key = is_key-lifnr iv_type = 'S'
                 iv_text = |Row { lines( mt_row ) }: { ls_comp-data_key-bukrs } { ls_pur-data_key-ekorg }| ).
        lv_pi = lv_pi + 1.
      ENDWHILE.
      lv_ci = lv_ci + 1.
    ENDWHILE.
  ENDMETHOD.

  METHOD split_occ.
    " A repeating node is addressed as FIELD#n in the map - the field name
    " on its own means the first occurrence.
    ev_fld = iv_in.
    ev_occ = 1.
    IF iv_in CS '#'.
      SPLIT iv_in AT '#' INTO DATA(lv_f) DATA(lv_n).
      ev_fld = lv_f.
      ev_occ = CONV i( lv_n ).
    ENDIF.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* LCL_DL - the download: which scenario, build the workbook, write it out
*----------------------------------------------------------------------*
*----------------------------------------------------------------------*
* Tab 10 - Address update  (12 columns)              Cipla, 16.12.2026
*   The template "Template for Missing address_contact details": name,
*   address, language and industry key of EXISTING vendors.
*
*   Why it exists: at go-live business partners lost their address while
*   the vendor (LFA1) kept its own. The download shows what the partner
*   holds - and, where the partner has nothing, what the vendor's own
*   address has; the upload posts what differs from the PARTNER. So a
*   downloaded file, uploaded as it is, gives the partner its address
*   back.
*
*   The rules are those of the customers' "General data change" (MDM
*   team, 08.12. / 11.12.2026): an empty cell changes nothing, nothing is
*   emptied, only what differs is sent, a row with a fault is not posted,
*   and a productive post is read again.
*----------------------------------------------------------------------*
CLASS lcl_h_adr DEFINITION INHERITING FROM lcl_base FINAL.
  PUBLIC SECTION.
    METHODS lif_h~sheet     REDEFINITION.
    METHODS lif_h~key_col   REDEFINITION.
    METHODS lif_h~run       REDEFINITION.
    " One row per vendor asked for, with what SAP holds today.
    CLASS-METHODS download
      EXPORTING et_row TYPE tt_row
                et_msg TYPE tt_dmsg.
  PRIVATE SECTION.
    CONSTANTS: gc_cols   TYPE i VALUE 12,
               " the standard address of a business partner
               gc_stdadr TYPE c LENGTH 6 VALUE 'XXDFLT',
               gc_adkind TYPE c LENGTH 10 VALUE 'XXDEFAULT',
               gc_person TYPE bu_type VALUE '1',
               gc_group  TYPE bu_type VALUE '3',
               " the columns of the template
               gc_c_lifnr TYPE i VALUE 1,
               gc_c_name1 TYPE i VALUE 2,
               gc_c_name2 TYPE i VALUE 3,
               gc_c_adr1  TYPE i VALUE 4,
               gc_c_land  TYPE i VALUE 9,
               gc_c_regio TYPE i VALUE 10,
               gc_c_langu TYPE i VALUE 11,
               gc_c_ind   TYPE i VALUE 12.

    " An industry of the partner (BUT0IS).
    TYPES: BEGIN OF ty_ind,
             istype     TYPE bu_istype,
             ind_sector TYPE bu_indsect,
             isdef      TYPE bu_isdef,
           END OF ty_ind,
           tt_ind TYPE STANDARD TABLE OF ty_ind WITH EMPTY KEY.
    " What SAP holds for one vendor: the 12 cells as the download writes
    " them, and what the upload needs beside them.
    TYPES: BEGIN OF ty_now,
             partner TYPE bu_partner,
             type    TYPE bu_type,
             adrnr   TYPE ad_addrnum,
             aguid   TYPE bu_address_guid,
             land    TYPE land1,
             cells   TYPE tt_cell,
             ind     TYPE tt_ind,
             " The vendor's own address (LFA1-ADRNR), where it is another
             " one than the partner's - or the partner has none.
             kadr    TYPE ad_addrnum,
             kcells  TYPE tt_cell,
           END OF ty_now.

    CLASS-METHODS now
      IMPORTING iv_lifnr   TYPE lifnr
                iv_partner TYPE bu_partner
      RETURNING VALUE(rs)  TYPE ty_now.
    " One address as the template shows it: the cells 4 to 11.
    CLASS-METHODS read_adr
      IMPORTING iv_adrnr TYPE ad_addrnum
      EXPORTING et_cells TYPE tt_cell
                ev_land  TYPE land1.
    " The address field of the interface (BAPIBUS1006_ADDRESS) behind a
    " column of the template, empty for a column that is no address field.
    CLASS-METHODS adr_field
      IMPORTING iv_col    TYPE i
      RETURNING VALUE(rv) TYPE string.
    " The heading of a column, for the messages.
    CLASS-METHODS col_name
      IMPORTING iv_col    TYPE i
      RETURNING VALUE(rv) TYPE string.

    METHODS one IMPORTING is_row TYPE ty_row.
    " The industry key of the row: the partner's standard industry. False
    " for a row with a fault.
    METHODS industry
      IMPORTING is_row    TYPE ty_row
                is_now    TYPE ty_now
                iv_lifnr  TYPE lifnr
      EXPORTING ev_any    TYPE abap_bool
      CHANGING  cs_data   TYPE cvis_ei_extern
      RETURNING VALUE(rv) TYPE abap_bool.
    " After a productive run: what the vendor holds now, against the row.
    METHODS verify
      IMPORTING is_row   TYPE ty_row
                iv_lifnr TYPE lifnr
                iv_bp    TYPE bu_partner
                it_chg   TYPE string_table.
ENDCLASS.

CLASS lcl_h_adr IMPLEMENTATION.

  METHOD lif_h~sheet.     rv = gc_sh_adr. ENDMETHOD.
  METHOD lif_h~key_col.   rv = 1. ENDMETHOD.

  METHOD adr_field.
    rv = SWITCH #( iv_col
           WHEN 4  THEN `STR_SUPPL1`
           WHEN 5  THEN `STR_SUPPL2`
           WHEN 6  THEN `STREET`
           WHEN 7  THEN `POSTL_COD1`
           WHEN 8  THEN `CITY`
           WHEN 9  THEN `COUNTRY`
           WHEN 10 THEN `REGION`
           WHEN 11 THEN `LANGU`
           ELSE `` ).
  ENDMETHOD.

  METHOD col_name.
    LOOP AT lcl_map=>for( 'RA' ) INTO DATA(ls_m) WHERE col = iv_col.
      rv = ls_m-hdr.
      EXIT.
    ENDLOOP.
  ENDMETHOD.

  METHOD read_adr.
    CLEAR: et_cells, ev_land.
    DO gc_cols TIMES.
      APPEND INITIAL LINE TO et_cells.
    ENDDO.
    IF iv_adrnr IS INITIAL.
      RETURN.
    ENDIF.
    " The address valid today, in the standard version.
    SELECT str_suppl1, str_suppl2, street, post_code1, city1, country, region, langu
      FROM adrc
      WHERE addrnumber = @iv_adrnr AND nation = @space
        AND date_from <= @sy-datum AND date_to >= @sy-datum
      ORDER BY date_from DESCENDING
      INTO TABLE @DATA(lt_a) UP TO 1 ROWS.
    IF sy-subrc = 0.
      READ TABLE lt_a INTO DATA(ls_a) INDEX 1.
      IF sy-subrc = 0.
        et_cells[ 4 ]  = |{ ls_a-str_suppl1 }|.
        et_cells[ 5 ]  = |{ ls_a-str_suppl2 }|.
        et_cells[ 6 ]  = |{ ls_a-street }|.
        et_cells[ 7 ]  = |{ ls_a-post_code1 }|.
        et_cells[ 8 ]  = |{ ls_a-city1 }|.
        et_cells[ 9 ]  = |{ ls_a-country }|.
        et_cells[ 10 ] = |{ ls_a-region }|.
        et_cells[ 11 ] = |{ ls_a-langu }|.
        ev_land = ls_a-country.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD now.
    CLEAR rs.
    rs-partner = iv_partner.
    DO gc_cols TIMES.
      APPEND INITIAL LINE TO rs-cells.
    ENDDO.
    rs-cells[ gc_c_lifnr ] = |{ iv_lifnr ALPHA = OUT }|.

    " ---- the vendor's own address number
    DATA lv_kadr TYPE ad_addrnum.
    CLEAR lv_kadr.
    SELECT SINGLE adrnr FROM lfa1 WHERE lifnr = @iv_lifnr INTO @lv_kadr.
    IF sy-subrc <> 0.
      CLEAR lv_kadr.
    ENDIF.

    IF iv_partner IS NOT INITIAL.
      " ---- the partner: its category decides where the name stands
      SELECT SINGLE type, name_org1, name_org2, name_first, name_last, name_grp1, name_grp2
        FROM but000 WHERE partner = @iv_partner INTO @DATA(ls_b).
      IF sy-subrc <> 0.
        CLEAR rs-partner.
      ELSE.
        rs-type = ls_b-type.
        CASE ls_b-type.
          WHEN gc_person.
            rs-cells[ gc_c_name1 ] = |{ ls_b-name_last }|.
            rs-cells[ gc_c_name2 ] = |{ ls_b-name_first }|.
          WHEN gc_group.
            rs-cells[ gc_c_name1 ] = |{ ls_b-name_grp1 }|.
            rs-cells[ gc_c_name2 ] = |{ ls_b-name_grp2 }|.
          WHEN OTHERS.
            rs-cells[ gc_c_name1 ] = |{ ls_b-name_org1 }|.
            rs-cells[ gc_c_name2 ] = |{ ls_b-name_org2 }|.
        ENDCASE.
      ENDIF.
    ENDIF.

    IF rs-partner IS NOT INITIAL.
      " ---- the standard address of the partner, as of today
      DATA lv_ts TYPE timestamp.
      GET TIME STAMP FIELD lv_ts.
      SELECT addrnumber FROM but021_fs
        WHERE partner = @iv_partner AND adr_kind = @gc_adkind
          AND valid_from <= @lv_ts AND valid_to >= @lv_ts
        ORDER BY valid_to DESCENDING
        INTO TABLE @DATA(lt_std) UP TO 1 ROWS.
      IF sy-subrc = 0.
        READ TABLE lt_std INTO DATA(ls_std) INDEX 1.
        IF sy-subrc = 0.
          rs-adrnr = ls_std-addrnumber.
        ENDIF.
      ENDIF.
      IF rs-adrnr IS INITIAL.
        " No usage "standard address": a partner with one address has that one.
        SELECT addrnumber FROM but020 WHERE partner = @iv_partner INTO TABLE @DATA(lt_all).
        IF sy-subrc = 0 AND lines( lt_all ) = 1.
          READ TABLE lt_all INTO DATA(ls_all) INDEX 1.
          IF sy-subrc = 0.
            rs-adrnr = ls_all-addrnumber.
          ENDIF.
        ENDIF.
      ENDIF.

      DATA lv_i TYPE i.
      CLEAR lv_i.
      IF rs-adrnr IS NOT INITIAL.
        SELECT SINGLE address_guid FROM but020
          WHERE partner = @iv_partner AND addrnumber = @rs-adrnr INTO @rs-aguid.
        IF sy-subrc <> 0.
          CLEAR rs-aguid.
        ENDIF.
        DATA lt_ac TYPE tt_cell.
        CLEAR lt_ac.
        read_adr( EXPORTING iv_adrnr = rs-adrnr IMPORTING et_cells = lt_ac ev_land = rs-land ).
        DATA(lv_span) = gc_c_langu - gc_c_adr1 + 1.
        DO lv_span TIMES.
          lv_i = gc_c_adr1 + sy-index - 1.
          rs-cells[ lv_i ] = VALUE string( lt_ac[ lv_i ] OPTIONAL ).
        ENDDO.
      ENDIF.

      " ---- the industries of the partner; the standard one is the key
      SELECT istype, ind_sector, isdef FROM but0is WHERE partner = @iv_partner
        ORDER BY isdef DESCENDING, istype, ind_sector
        INTO TABLE @DATA(lt_is).
      IF sy-subrc = 0.
        LOOP AT lt_is INTO DATA(ls_is).
          APPEND VALUE #( istype = ls_is-istype ind_sector = ls_is-ind_sector isdef = ls_is-isdef ) TO rs-ind.
        ENDLOOP.
        READ TABLE rs-ind INTO DATA(ls_i1) INDEX 1.
        IF sy-subrc = 0.
          rs-cells[ gc_c_ind ] = |{ ls_i1-ind_sector }|.
        ENDIF.
      ENDIF.
    ENDIF.

    " ---- the vendor's own address, where it is another one
    IF lv_kadr IS NOT INITIAL AND lv_kadr <> rs-adrnr.
      DATA lv_kland TYPE land1.
      CLEAR lv_kland.
      rs-kadr = lv_kadr.
      read_adr( EXPORTING iv_adrnr = lv_kadr IMPORTING et_cells = rs-kcells ev_land = lv_kland ).
      IF rs-adrnr IS INITIAL.
        rs-land = lv_kland.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD download.
    CLEAR: et_row, et_msg.
    DATA(lo_cfg) = lcl_cfg=>get( ).
    DATA(lt_key) = lcl_dl_src=>keys( ).
    IF lt_key IS INITIAL.
      APPEND VALUE #( icon = icon_yellow_light objkey = ''
                      message = 'Nothing was found for the numbers given - the file has headings only' ) TO et_msg.
      RETURN.
    ENDIF.
    LOOP AT lt_key INTO DATA(ls_key).
      IF lines( et_row ) >= p_max.
        APPEND VALUE #( icon = icon_yellow_light objkey = ''
                        message = |Stopped at { p_max } row(s) - raise "Rows at most" for more| ) TO et_msg.
        EXIT.
      ENDIF.
      DATA(lv_bp) = COND bu_partner( WHEN ls_key-partner IS NOT INITIAL THEN ls_key-partner
                                     ELSE lo_cfg->vend_bp( ls_key-lifnr ) ).
      DATA(ls_now) = now( iv_lifnr = ls_key-lifnr iv_partner = lv_bp ).
      DATA ls_row TYPE ty_row.
      CLEAR ls_row.
      ls_row-row   = lines( et_row ) + 2.
      ls_row-cells = ls_now-cells.

      " ---- what the partner lacks and the vendor's own address has: the
      " row shows the vendor's value, and the upload - which compares with
      " the partner - writes it to the partner.
      DATA lv_from TYPE i.
      DATA lv_c    TYPE i.
      CLEAR: lv_from, lv_c.
      IF ls_now-partner IS NOT INITIAL AND ls_now-kadr IS NOT INITIAL.
        DATA(lv_span) = gc_c_langu - gc_c_adr1 + 1.
        DO lv_span TIMES.
          lv_c = gc_c_adr1 + sy-index - 1.
          DATA(lv_kv) = VALUE string( ls_now-kcells[ lv_c ] OPTIONAL ).
          IF lv_kv IS NOT INITIAL AND VALUE string( ls_row-cells[ lv_c ] OPTIONAL ) IS INITIAL.
            ls_row-cells[ lv_c ] = lv_kv.
            lv_from = lv_from + 1.
          ENDIF.
        ENDDO.
      ENDIF.
      APPEND ls_row TO et_row.

      DATA(lv_ty) = COND bapi_mtype( WHEN ls_now-partner IS INITIAL OR ls_now-adrnr IS INITIAL OR lv_from > 0
                                     THEN 'W' ELSE 'S' ).
      DATA(lv_text) = COND string(
        WHEN ls_now-partner IS INITIAL
        THEN `The vendor has no business partner (CVI_VEND_LINK) - synchronise it first (MDS_LOAD_COCKPIT); the row ` &&
             `holds its number only`
        WHEN ls_now-adrnr IS INITIAL AND lv_from > 0
        THEN |The business partner has no address: { lv_from } cell(s) show the vendor's own address (LFA1) - | &&
             |upload the row to give the partner its address|
        WHEN ls_now-adrnr IS INITIAL
        THEN `The business partner has no address, and the vendor has none of its own - fill the address cells and upload`
        WHEN lv_from > 0
        THEN |{ lv_from } cell(s) show what the vendor's own address (LFA1) has and the business partner lacks - | &&
             |upload the row to write them to the partner|
        ELSE `Written` ).
      APPEND VALUE #( icon    = COND #( WHEN lv_ty = 'S' THEN icon_green_light ELSE icon_yellow_light )
                      objkey  = |{ ls_key-lifnr ALPHA = OUT }|
                      message = lv_text ) TO et_msg.
    ENDLOOP.
  ENDMETHOD.

  METHOD lif_h~run.
    LOOP AT it_row INTO DATA(ls_row).
      IF lcl_util=>skip_row( ls_row ) = abap_true.
        CONTINUE.
      ENDIF.
      IF lcl_util=>cell( is_row = ls_row iv_col = gc_c_lifnr ) IS INITIAL.
        CONTINUE.
      ENDIF.
      one( ls_row ).
      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD industry.
    rv = abap_true.
    CLEAR ev_any.
    DATA(lv_cell) = to_upper( condense( lcl_util=>cell( is_row = is_row iv_col = gc_c_ind ) ) ).
    IF lv_cell IS INITIAL.
      RETURN.
    ENDIF.
    IF lv_cell = gc_clear.
      mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E' iv_st = 'INDUSTRY' iv_fl = 'IND_SECTOR'
                   iv_txt = |IND_SECTOR: { gc_clear } is not read here - this option adds and changes, it does | &&
                            |not remove an industry| ).
      rv = abap_false.
      RETURN.
    ENDIF.

    " The cell gives the sector ("0001"); the industry system is the one
    " that holds it. Where several hold it, the cell names the system too:
    " SYSTEM/SECTOR.
    DATA: lv_sys TYPE bu_istype,
          lv_sec TYPE bu_indsect.
    CLEAR: lv_sys, lv_sec.
    IF lv_cell CA '/'.
      SPLIT lv_cell AT '/' INTO DATA(lv_s1) DATA(lv_s2).
      lv_sys = condense( lv_s1 ).
      lv_sec = condense( lv_s2 ).
    ELSE.
      lv_sec = lv_cell.
    ENDIF.
    DATA(lt_sys) = mo_cfg->ind_systems( lv_sec ).
    DATA lv_list TYPE string.
    CLEAR lv_list.
    LOOP AT lt_sys INTO DATA(lv_one).
      lv_list = COND #( WHEN lv_list IS INITIAL THEN lv_one ELSE |{ lv_list }, { lv_one }| ).
    ENDLOOP.
    IF lt_sys IS INITIAL.
      mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E' iv_st = 'INDUSTRY' iv_fl = 'IND_SECTOR'
                   iv_txt = |Industry sector "{ lv_sec }" is in no industry system (TB038A) - maintain it, or | &&
                            |correct the file| ).
      rv = abap_false.
      RETURN.
    ENDIF.
    " The first system that holds the sector: the one taken where it is the
    " only one, the one named as the example where there are several.
    DATA lv_first TYPE string.
    CLEAR lv_first.
    READ TABLE lt_sys INTO lv_first INDEX 1.
    IF sy-subrc <> 0.
      CLEAR lv_first.
    ENDIF.
    IF lv_sys IS INITIAL.
      IF lines( lt_sys ) > 1.
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E' iv_st = 'INDUSTRY' iv_fl = 'IND_SECTOR'
                     iv_txt = |Industry sector "{ lv_sec }" is in industry systems { lv_list } - write it as | &&
                              |SYSTEM/SECTOR, e.g. { lv_first }/{ lv_sec }| ).
        rv = abap_false.
        RETURN.
      ENDIF.
      lv_sys = lv_first.
    ELSEIF NOT line_exists( lt_sys[ table_line = |{ lv_sys }| ] ).
      mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'E' iv_st = 'INDUSTRY' iv_fl = 'IND_SECTOR'
                   iv_txt = |Industry sector "{ lv_sec }" is not in industry system { lv_sys } - it is in { lv_list }| ).
      rv = abap_false.
      RETURN.
    ENDIF.

    " ---- already the partner's standard industry: nothing to send
    READ TABLE is_now-ind INTO DATA(ls_have) WITH KEY istype = lv_sys ind_sector = lv_sec.
    DATA(lv_has) = xsdbool( sy-subrc = 0 ).
    IF lv_has = abap_true AND ls_have-isdef = abap_true.
      RETURN.
    ENDIF.
    " ---- it becomes the standard industry - the one the vendor's industry
    " key (LFA1-BRSCH) follows; the standard one before it stays, as one
    " more industry of the partner.
    DATA ls_is TYPE bus_ei_bupa_industrysector.
    CLEAR ls_is.
    ls_is-task                = COND #( WHEN lv_has = abap_true THEN gc_u ELSE gc_i ).
    ls_is-data_key-keysystem  = lv_sys.
    ls_is-data_key-ind_sector = lv_sec.
    ls_is-data-ind_default    = abap_true.
    ls_is-datax-ind_default   = abap_true.
    APPEND ls_is TO cs_data-partner-central_data-industry-industries.
    LOOP AT is_now-ind INTO DATA(ls_old) WHERE isdef = abap_true.
      IF ls_old-istype = lv_sys AND ls_old-ind_sector = lv_sec.
        CONTINUE.
      ENDIF.
      CLEAR ls_is.
      ls_is-task                = gc_u.
      ls_is-data_key-keysystem  = ls_old-istype.
      ls_is-data_key-ind_sector = ls_old-ind_sector.
      ls_is-data-ind_default    = abap_false.
      ls_is-datax-ind_default   = abap_true.
      APPEND ls_is TO cs_data-partner-central_data-industry-industries.
    ENDLOOP.
    ev_any = abap_true.
    mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'I' iv_st = 'INDUSTRY' iv_fl = 'IND_SECTOR'
                 iv_txt = |IND_SECTOR: "{ VALUE string( is_now-cells[ gc_c_ind ] OPTIONAL ) }" -> "{ lv_sec }" | &&
                          |(industry system { lv_sys }), the partner's standard industry| ).
  ENDMETHOD.

  METHOD one.
    DATA(lv_row) = is_row-row.

    " ---- 1. the vendor, by its number or by its business partner
    DATA(lv_lifnr) = key_lifnr( is_row = is_row iv_col = gc_c_lifnr ).
    IF lv_lifnr IS INITIAL.
      RETURN.
    ENDIF.
    IF mo_cfg->vend_exists( lv_lifnr ) = abap_false.
      mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E'
                   iv_txt = |Vendor { lv_lifnr ALPHA = OUT } does not exist| ).
      RETURN.
    ENDIF.
    DATA(lv_bp) = mo_cfg->vend_bp( lv_lifnr ).
    IF lv_bp IS INITIAL.
      mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E'
                   iv_txt = |Vendor { lv_lifnr ALPHA = OUT } has no business partner linked to it (CVI_VEND_LINK) - | &&
                            |synchronise it first (MDS_LOAD_COCKPIT), then upload the row again| ).
      RETURN.
    ENDIF.

    " ---- 2. what SAP holds, and what the row wants changed
    DATA(ls_now) = now( iv_lifnr = lv_lifnr iv_partner = lv_bp ).
    IF ls_now-partner IS INITIAL.
      mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E'
                   iv_txt = |Business partner { lv_bp ALPHA = OUT } could not be read (BUT000)| ).
      RETURN.
    ENDIF.

    DATA ls_data TYPE cvis_ei_extern.
    DATA ls_adr  TYPE bus_ei_bupa_address.
    DATA lt_chg  TYPE string_table.         " the columns the row changes
    DATA lv_c    TYPE i.
    DATA lv_any  TYPE abap_bool.
    CLEAR: ls_data, ls_adr, lt_chg, lv_c, lv_any.
    header( EXPORTING iv_lifnr = lv_lifnr iv_task = gc_u CHANGING cs_data = ls_data ).
    " Only the partner changes: the vendor follows it on the save.
    CLEAR ls_data-vendor.

    " ---- 3. name and address: a cell that is filled and differs
    DATA(lv_cells) = gc_c_langu - gc_c_name1 + 1.
    DO lv_cells TIMES.
      lv_c = gc_c_name1 + sy-index - 1.
      DATA(lv_new) = lcl_util=>cell( is_row = is_row iv_col = lv_c ).
      DATA(lv_old) = VALUE string( ls_now-cells[ lv_c ] OPTIONAL ).
      DATA(lv_hd)  = col_name( lv_c ).
      IF lv_new IS INITIAL.
        CONTINUE.
      ENDIF.
      IF lv_new = gc_clear.
        mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_hd
                     iv_txt = |{ lv_hd }: { gc_clear } is not read here - this option adds and changes, | &&
                              |it does not empty a field| ).
        CONTINUE.
      ENDIF.
      IF lv_c = gc_c_land OR lv_c = gc_c_regio.
        lv_new = to_upper( lv_new ).
      ENDIF.
      IF lv_c = gc_c_langu.
        " The file carries the two letter ISO code or SAP's own key.
        DATA(lv_spras) = lcl_util=>lang( lv_new ).
        IF lv_spras IS INITIAL.
          mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_st = 'ADDRESS' iv_fl = lv_hd
                       iv_txt = |{ lv_hd } "{ lv_new }" is not a language key| ).
          CONTINUE.
        ENDIF.
        lv_new = lv_spras.
      ENDIF.
      IF lv_new = lv_old.
        CONTINUE.
      ENDIF.

      IF lv_c <= gc_c_name2.
        " ---- the name, where the partner's category keeps it
        DATA(lv_n) = lv_c - gc_c_name1 + 1.
        DATA(lv_comp) = COND string( WHEN ls_now-type = gc_person THEN COND string( WHEN lv_n = 1 THEN `LASTNAME`
                                                                                    ELSE `FIRSTNAME` )
                                     WHEN ls_now-type = gc_group  THEN |NAMEGROUP{ lv_n }|
                                     ELSE |NAME{ lv_n }| ).
        DATA(lv_part) = COND string( WHEN ls_now-type = gc_person THEN `BP_PERSON`
                                     WHEN ls_now-type = gc_group  THEN `BP_GROUP`
                                     ELSE `BP_ORGANIZATION` ).
        ASSIGN COMPONENT lv_part OF STRUCTURE ls_data-partner-central_data-common-data TO FIELD-SYMBOL(<ls_nd>).
        IF sy-subrc <> 0.
          mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_hd
                       iv_txt = |{ lv_hd }: SAP's interface has no place for the name of this kind of business partner| ).
          CONTINUE.
        ENDIF.
        ASSIGN COMPONENT lv_part OF STRUCTURE ls_data-partner-central_data-common-datax TO FIELD-SYMBOL(<ls_nx>).
        IF sy-subrc <> 0.
          mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_hd
                       iv_txt = |{ lv_hd }: SAP's interface has no change flags for the name of this kind of business partner| ).
          CONTINUE.
        ENDIF.
        ASSIGN COMPONENT lv_comp OF STRUCTURE <ls_nd> TO FIELD-SYMBOL(<lv_nd>).
        IF sy-subrc <> 0.
          mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_hd
                       iv_txt = |{ lv_hd }: SAP's interface has no field { lv_comp }| ).
          CONTINUE.
        ENDIF.
        ASSIGN COMPONENT lv_comp OF STRUCTURE <ls_nx> TO FIELD-SYMBOL(<lv_nx>).
        IF sy-subrc <> 0.
          mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_hd
                       iv_txt = |{ lv_hd }: SAP's interface has no change flag for { lv_comp }| ).
          CONTINUE.
        ENDIF.
        TRY.
            <lv_nd> = lv_new.
            <lv_nx> = abap_true.
          CATCH cx_sy_conversion_error.
            mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_hd
                         iv_txt = |{ lv_hd }: "{ lv_new }" does not fit the field of SAP's interface| ).
            CONTINUE.
        ENDTRY.
      ELSE.
        " ---- a field of the standard address
        DATA(lv_af) = adr_field( lv_c ).
        ASSIGN COMPONENT lv_af OF STRUCTURE ls_adr-data-postal-data TO FIELD-SYMBOL(<lv_ad>).
        IF sy-subrc <> 0.
          mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_hd
                       iv_txt = |{ lv_hd }: SAP's interface has no address field { lv_af }| ).
          CONTINUE.
        ENDIF.
        ASSIGN COMPONENT lv_af OF STRUCTURE ls_adr-data-postal-datax TO FIELD-SYMBOL(<lv_ax>).
        IF sy-subrc <> 0.
          mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_hd
                       iv_txt = |{ lv_hd }: SAP's interface has no change flag for address field { lv_af }| ).
          CONTINUE.
        ENDIF.
        TRY.
            <lv_ad> = lv_new.
            <lv_ax> = abap_true.
          CATCH cx_sy_conversion_error.
            mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_hd
                         iv_txt = |{ lv_hd }: "{ lv_new }" does not fit the field of SAP's interface| ).
            CONTINUE.
        ENDTRY.
      ENDIF.
      APPEND lv_hd TO lt_chg.
      lv_any = abap_true.
      mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'I' iv_fl = lv_hd
                   iv_txt = |{ lv_hd }: "{ lv_old }" -> "{ lv_new }"| ).
    ENDDO.

    " ---- 3a. a partner without address gets one with this row. What the
    " row leaves empty is taken out of the vendor's own address (LFA1):
    " SAP makes the vendor's address like the partner's on the save, and a
    " new address with the row's cells alone would empty the rest of it.
    " Only for a row that is about the address.
    DATA lv_rowadr TYPE abap_bool.
    DATA lv_rc     TYPE i.
    DATA lv_kept   TYPE i.
    CLEAR: lv_rowadr, lv_rc, lv_kept.
    DATA(lv_rcells) = gc_c_langu - gc_c_adr1 + 1.
    DO lv_rcells TIMES.
      lv_rc = gc_c_adr1 + sy-index - 1.
      IF lcl_util=>cell( is_row = is_row iv_col = lv_rc ) IS NOT INITIAL.
        lv_rowadr = abap_true.
        EXIT.
      ENDIF.
    ENDDO.
    DATA(lv_newadr) = xsdbool( ls_now-aguid IS INITIAL AND lv_rowadr = abap_true ).
    IF lv_newadr = abap_true.
      DO lv_rcells TIMES.
        lv_rc = gc_c_adr1 + sy-index - 1.
        DATA(lv_kval) = VALUE string( ls_now-kcells[ lv_rc ] OPTIONAL ).
        IF lv_kval IS INITIAL.
          CONTINUE.
        ENDIF.
        DATA(lv_kf) = adr_field( lv_rc ).
        ASSIGN COMPONENT lv_kf OF STRUCTURE ls_adr-data-postal-datax TO FIELD-SYMBOL(<lv_kx>).
        IF sy-subrc <> 0 OR <lv_kx> = abap_true.
          CONTINUE.                      " no such field, or the row gives it
        ENDIF.
        ASSIGN COMPONENT lv_kf OF STRUCTURE ls_adr-data-postal-data TO FIELD-SYMBOL(<lv_kd>).
        IF sy-subrc <> 0.
          CONTINUE.
        ENDIF.
        TRY.
            <lv_kd> = lv_kval.
            <lv_kx> = abap_true.
            lv_kept = lv_kept + 1.
          CATCH cx_sy_conversion_error.
            mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_fl = lv_kf
                         iv_txt = |{ lv_kf } "{ lv_kval }" of the vendor's own address does not fit SAP's interface| ).
        ENDTRY.
      ENDDO.
    ENDIF.

    " A postal code or a region is checked against its country: where the
    " row changes one of them and not the country, the country the address
    " has goes with it - sent alone, the code was measured against no
    " country at all ("Postal code has the wrong length").
    IF ( ls_adr-data-postal-datax-postl_cod1 = abap_true OR ls_adr-data-postal-datax-region = abap_true )
       AND ls_adr-data-postal-datax-country = abap_false AND ls_now-land IS NOT INITIAL.
      ls_adr-data-postal-data-country  = ls_now-land.
      ls_adr-data-postal-datax-country = abap_true.
    ENDIF.

    " ---- 4. the address goes to the partner's standard address
    IF ls_adr-data-postal-datax IS NOT INITIAL.
      IF lv_newadr = abap_true.
        " ---- no address to change: one is created. It needs its country.
        IF ls_adr-data-postal-datax-country = abap_false OR ls_adr-data-postal-data-country IS INITIAL.
          mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_st = 'ADDRESS'
                       iv_txt = |Business partner { lv_bp ALPHA = OUT } has no address (BUT020) and the vendor has | &&
                                |none of its own to take the country out of - fill COUNTRY (and the address) in | &&
                                |this row, so that an address can be created| ).
        ELSE.
          ls_adr-task = gc_i.
          APPEND ls_adr TO ls_data-partner-central_data-address-addresses.
          lv_any = abap_true.
          mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'I' iv_st = 'ADDRESS'
                       iv_txt = |Business partner { lv_bp ALPHA = OUT } has no address: one is created with the data | &&
                                |of this row{ COND string( WHEN lv_kept > 0
                                                THEN |, with { lv_kept } field(s) the row leaves empty taken out | &&
                                                     |of the vendor's own address (LFA1)| ) }| ).
        ENDIF.
      ELSEIF ls_now-aguid IS INITIAL.
        mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E' iv_st = 'ADDRESS'
                     iv_txt = |Business partner { lv_bp ALPHA = OUT } has no address (BUT020) - fill the address | &&
                              |cells of this row, so that an address can be created| ).
      ELSE.
        ls_adr-task               = gc_u.
        ls_adr-data_key-operation = gc_stdadr.
        ls_adr-data_key-guid      = ls_now-aguid.
        APPEND ls_adr TO ls_data-partner-central_data-address-addresses.
      ENDIF.
    ENDIF.

    " ---- 5. the industry key
    DATA lv_iany TYPE abap_bool.
    CLEAR lv_iany.
    DATA(lv_ok_in) = industry( EXPORTING is_row = is_row is_now = ls_now iv_lifnr = lv_lifnr
                               IMPORTING ev_any = lv_iany
                               CHANGING  cs_data = ls_data ).
    IF lv_iany = abap_true.
      lv_any = abap_true.
      APPEND col_name( gc_c_ind ) TO lt_chg.
    ENDIF.

    " ---- 6. a row with a fault is not posted, in part or at all
    IF mo_log->has_error( lv_row ) = abap_true OR lv_ok_in = abap_false.
      mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'E'
                   iv_txt = 'Row not posted - correct the errors above and load it again' ).
      RETURN.
    ENDIF.
    IF lv_any = abap_false.
      mo_log->add( iv_row = lv_row iv_k1 = lv_lifnr iv_ty = 'W'
                   iv_txt = 'Nothing to change - every filled cell of the row is what the vendor has already' ).
      RETURN.
    ENDIF.

    " ---- 7. post, and read again what a productive run posted
    DATA(lv_ok) = mo_cvis->post( iv_row = lv_row iv_k1 = lv_lifnr is_data = ls_data ).
    IF lv_ok = abap_true AND p_test = abap_false.
      verify( is_row = is_row iv_lifnr = lv_lifnr iv_bp = lv_bp it_chg = lt_chg ).
    ENDIF.
  ENDMETHOD.

  METHOD verify.
    DATA(ls_now) = now( iv_lifnr = iv_lifnr iv_partner = iv_bp ).
    DATA lv_c TYPE i.
    CLEAR lv_c.
    DATA(lv_cells) = gc_c_ind - gc_c_name1 + 1.
    DO lv_cells TIMES.
      lv_c = gc_c_name1 + sy-index - 1.
      DATA(lv_hd) = col_name( lv_c ).
      IF NOT line_exists( it_chg[ table_line = lv_hd ] ).
        CONTINUE.
      ENDIF.
      DATA(lv_want) = to_upper( lcl_util=>cell( is_row = is_row iv_col = lv_c ) ).
      IF lv_c = gc_c_langu.
        lv_want = to_upper( CONV string( lcl_util=>lang( lv_want ) ) ).
      ELSEIF lv_c = gc_c_ind AND lv_want CA '/'.
        lv_want = condense( substring_after( val = lv_want sub = `/` ) ).
      ENDIF.
      DATA(lv_have) = to_upper( VALUE string( ls_now-cells[ lv_c ] OPTIONAL ) ).
      IF lv_want <> lv_have.
        mo_log->add( iv_row = is_row-row iv_k1 = iv_lifnr iv_ty = 'W' iv_fl = lv_hd
                     iv_txt = |{ lv_hd }: NOT taken over - SAP shows "{ lv_have }" after the save, the file has | &&
                              |"{ lv_want }". Check the vendor in BP and the postprocessing desk (MDS_PPO2)| ).
      ENDIF.
    ENDDO.
  ENDMETHOD.

ENDCLASS.

CLASS lcl_dl DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS scenario RETURNING VALUE(rv) TYPE char2.
    CLASS-METHODS propose_file.
    CLASS-METHODS run.
  PRIVATE SECTION.
    CLASS-METHODS write
      IMPORTING iv_xstring TYPE xstring
      RAISING   lcx_upl.
    CLASS-METHODS show
      IMPORTING it_msg TYPE tt_dmsg.
ENDCLASS.

CLASS lcl_dl IMPLEMENTATION.

  METHOD scenario.
    rv = COND char2(
      WHEN p_r1 = abap_true THEN 'R1' WHEN p_r2 = abap_true THEN 'R2'
      WHEN p_r3 = abap_true THEN 'R3' WHEN p_r4 = abap_true THEN 'R4'
      WHEN p_r5 = abap_true THEN 'R5' WHEN p_r6 = abap_true THEN 'R6'
      WHEN p_r7 = abap_true THEN 'R7' WHEN p_r8 = abap_true THEN 'R8'
      WHEN p_r10 = abap_true THEN 'RA'
      ELSE                       'R9' ).
  ENDMETHOD.

  METHOD propose_file.
    " An upload reads a file that is already there; its name is the user's.
    IF p_up = abap_true.
      " The name this program proposed for a download is not a file anyone
      " picked to upload. Left in place it would be read the moment the user
      " pressed F8 - the sample just written, or nothing at all.
      IF p_file = gv_dl_file.
        CLEAR: p_file, gv_dl_file, gv_dl_scen.
      ENDIF.
      RETURN.
    ENDIF.
    " The file name follows the radio button, so two scenarios never land in
    " the same workbook. Only a change of scenario rewrites it - a folder the
    " user picked in the file dialog is kept, and so is a name they typed,
    " until they move to a different scenario.
    DATA(lv_now) = scenario( ).
    IF lv_now = gv_dl_scen AND p_file IS NOT INITIAL.
      RETURN.
    ENDIF.
    gv_dl_scen = lv_now.

    " Whatever stands in front of the last separator is the folder, and the
    " separator is a backslash on the PC and a slash on the server.
    DATA(lv_old) = CONV string( p_file ).
    DATA(lv_dir) = `C:\temp\`.
    DATA(lv_i)   = strlen( lv_old ).
    WHILE lv_i > 0.
      lv_i = lv_i - 1.
      IF lv_old+lv_i(1) = '\' OR lv_old+lv_i(1) = '/'.
        lv_dir = lv_old(lv_i) && lv_old+lv_i(1).
        EXIT.
      ENDIF.
    ENDWHILE.

    p_file = |{ lv_dir }{ lcl_map=>name( gv_dl_scen ) }.xlsx|.
    gv_dl_file = p_file.
  ENDMETHOD.

  METHOD write.
    IF p_pc = abap_true.
      DATA(lt_bin) = cl_bcs_convert=>xstring_to_solix( iv_xstring ).
      cl_gui_frontend_services=>gui_download(
        EXPORTING bin_filesize            = xstrlen( iv_xstring )
                  filename                = CONV string( p_file )
                  filetype                = 'BIN'
        CHANGING  data_tab                = lt_bin
        EXCEPTIONS file_write_error        = 1
                   no_batch                = 2
                   gui_refuse_filetransfer = 3
                   invalid_type            = 4
                   no_authority            = 5
                   access_denied           = 6
                   disk_full               = 7
                   file_not_found          = 8
                   not_supported_by_gui    = 9
                   error_no_gui            = 10
                   OTHERS                  = 11 ).
      IF sy-subrc <> 0.
        DATA(lv_why) = SWITCH string( sy-subrc
          WHEN 1  THEN 'the file could not be written - it is open in Excel, or read-only'
          WHEN 2  THEN 'the program is running in the background, where there is no PC to write to'
          WHEN 5  THEN 'no authorisation to write there'
          WHEN 6  THEN 'access denied - the folder does not allow it'
          WHEN 7  THEN 'the disk is full'
          WHEN 8  THEN 'the folder does not exist'
          WHEN 10 THEN 'there is no SAP GUI - write to the application server instead'
          ELSE         |the download failed with reason { sy-subrc }| ).
        RAISE EXCEPTION NEW lcx_upl( |{ p_file }: { lv_why }| ).
      ENDIF.
    ELSE.
      DATA lv_msg TYPE string.
      OPEN DATASET p_file FOR OUTPUT IN BINARY MODE MESSAGE lv_msg.
      IF sy-subrc <> 0.
        RAISE EXCEPTION NEW lcx_upl( |{ p_file } could not be opened on the server: { lv_msg }| ).
      ENDIF.
      TRANSFER iv_xstring TO p_file.
      CLOSE DATASET p_file.
    ENDIF.
  ENDMETHOD.

  METHOD show.
    IF it_msg IS INITIAL.
      RETURN.
    ENDIF.
    DATA lt_msg TYPE tt_dmsg.
    lt_msg = it_msg.
    DATA lo_alv TYPE REF TO cl_salv_table.
    TRY.
        cl_salv_table=>factory( IMPORTING r_salv_table = lo_alv
                                CHANGING  t_table      = lt_msg ).
        lo_alv->get_functions( )->set_all( abap_true ).
        lo_alv->get_columns( )->set_optimize( abap_true ).
        lo_alv->get_columns( )->get_column( 'OBJKEY' )->set_short_text( 'Master rec' ).
        lo_alv->display( ).
      CATCH cx_salv_msg cx_salv_not_found.
        LOOP AT lt_msg INTO DATA(ls_m).
          WRITE: / ls_m-objkey, ls_m-message.
        ENDLOOP.
    ENDTRY.
  ENDMETHOD.

  METHOD run.
    DATA(lv_scen) = scenario( ).
    DATA(lo_eng)  = NEW lcl_dl_eng( lv_scen ).

    DATA lt_row  TYPE tt_row.
    DATA lt_amsg TYPE tt_dmsg.
    IF p_blank = abap_false.
      IF lv_scen = 'RA'.
        " The address update writes what the PARTNER holds, and the
        " vendor's own value only where the partner has none - not the
        " vendor's record as the extract gives it.
        lcl_h_adr=>download( IMPORTING et_row = lt_row et_msg = lt_amsg ).
      ELSE.
        lo_eng->run( ).
        lt_row = lo_eng->rows( ).
      ENDIF.
    ENDIF.

    DATA(lt_head) = lo_eng->head( ).

    TRY.
        DATA(lv_x) = lcl_xlsx=>build( iv_sheet = lcl_map=>sheet( lv_scen )
                                      it_head  = lt_head
                                      it_row   = lt_row ).
        write( lv_x ).
      CATCH lcx_upl INTO DATA(lx).
        DATA(lv_t) = lx->get_text( ).
        MESSAGE lv_t TYPE 'S' DISPLAY LIKE 'E'.
        RETURN.
    ENDTRY.

    DATA lv_sum TYPE string.
    lv_sum = |{ lcl_map=>sheet( lv_scen ) }: { lines( lt_head ) } column(s), | &&
             |{ lines( lt_row ) } data row(s) written to { p_file }|.
    MESSAGE lv_sum TYPE 'S'.
    IF lv_scen = 'RA'.
      show( lt_amsg ).
    ELSE.
      show( lo_eng->log( ) ).
    ENDIF.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Factory
*----------------------------------------------------------------------*
CLASS lcl_factory DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS create IMPORTING io_log TYPE REF TO lcl_log
                         RETURNING VALUE(ro) TYPE REF TO lif_h.
ENDCLASS.

CLASS lcl_factory IMPLEMENTATION.
  METHOD create.
    CASE abap_true.
      WHEN p_r1. ro = NEW lcl_h_create( io_log ).
      WHEN p_r2. ro = NEW lcl_h_tds( io_log ).
      WHEN p_r3. ro = NEW lcl_h_tan( io_log ).
      WHEN p_r4. ro = NEW lcl_h_bkey( io_log ).
      WHEN p_r5. ro = NEW lcl_h_bank( io_log ).
      WHEN p_r6. ro = NEW lcl_h_ext( io_log ).
      WHEN p_r7. ro = NEW lcl_h_cin( io_log ).
      WHEN p_r8. ro = NEW lcl_h_pfn( io_log ).
      WHEN p_r9. ro = NEW lcl_h_blk( io_log ).
      WHEN p_r10. ro = NEW lcl_h_adr( io_log ).
    ENDCASE.
  ENDMETHOD.
ENDCLASS.

*----------------------------------------------------------------------*
* Selection-screen events
*----------------------------------------------------------------------*
INITIALIZATION.
  lcl_dl=>propose_file( ).

AT SELECTION-SCREEN OUTPUT.
  " Which vendors to put in the file is a download question; how to post
  " what is read is an upload one. Each block is closed while the other
  " direction is chosen, so nobody fills in options that do nothing.
  LOOP AT SCREEN.
    CASE screen-name.
      WHEN 'S_BP-LOW' OR 'S_LIFNR-LOW' OR 'P_MAX' OR 'P_BLANK'
        OR '%_S_BP_%_APP_%-VALU_PUSH' OR '%_S_LIFNR_%_APP_%-VALU_PUSH'.
        screen-input = COND #( WHEN p_down = abap_true THEN 1 ELSE 0 ).
        MODIFY SCREEN.
      WHEN 'P_TEST' OR 'P_STOP' OR 'P_SKIP'.
        screen-input = COND #( WHEN p_up = abap_true THEN 1 ELSE 0 ).
        MODIFY SCREEN.
    ENDCASE.
  ENDLOOP.
  " Show the file name that belongs to the scenario now selected. The radio
  " buttons carry a USER-COMMAND, so a click comes straight back here.
  lcl_dl=>propose_file( ).

AT SELECTION-SCREEN ON VALUE-REQUEST FOR p_file.
  " An upload reads a file that is already there, so it is picked; a
  " download writes one, so it is named.
  IF p_up = abap_true.
    DATA: lt_ft TYPE filetable,
          lv_rc TYPE i,
          lv_ua TYPE i.
    cl_gui_frontend_services=>file_open_dialog(
      EXPORTING window_title = 'Select the vendor upload workbook'
                file_filter  = 'Excel workbook (*.xlsx)|*.xlsx|All files (*.*)|*.*'
      CHANGING  file_table   = lt_ft
                rc           = lv_rc
                user_action  = lv_ua
      " Without this a dialog that cannot open - no SAP GUI, a control error -
      " ends the program instead of leaving the field as it was.
      EXCEPTIONS OTHERS      = 1 ).
    IF sy-subrc = 0 AND lv_ua = cl_gui_frontend_services=>action_ok AND lv_rc >= 1.
      READ TABLE lt_ft INTO DATA(ls_ft) INDEX 1.
      " The dialog hands back a STRING and the parameter is 255 characters.
      " A path longer than that is refused here rather than silently cut
      " short - a cut short path names no file and cannot be read.
      IF strlen( ls_ft-filename ) > 255.
        MESSAGE 'That path is longer than 255 characters - move the file to a shorter path' TYPE 'S' DISPLAY LIKE 'E'.
      ELSE.
        p_file = ls_ft-filename.
      ENDIF.
    ENDIF.
    RETURN.
  ENDIF.
  DATA: lv_path TYPE string,
        lv_name TYPE string,
        lv_full TYPE string.
  cl_gui_frontend_services=>file_save_dialog(
    EXPORTING window_title      = 'Save the vendor workbook'
              default_extension = 'xlsx'
              default_file_name = |{ lcl_map=>name( lcl_dl=>scenario( ) ) }.xlsx|
              file_filter       = |Excel workbook (*.xlsx)\|*.xlsx\||
    CHANGING  filename          = lv_name
              path              = lv_path
              fullpath          = lv_full
    EXCEPTIONS OTHERS           = 1 ).
  IF sy-subrc = 0 AND lv_full IS NOT INITIAL.
    " A path longer than the parameter is refused rather than silently cut
    " short - a cut short path writes the file somewhere else, or not at all.
    IF strlen( lv_full ) > 255.
      MESSAGE 'That path is longer than 255 characters - pick a shorter folder' TYPE 'S' DISPLAY LIKE 'E'.
    ELSE.
      p_file = lv_full.
    ENDIF.
  ENDIF.

AT SELECTION-SCREEN.
  " Runs before START-OF-SELECTION as well, so the download file name is
  " right even when the user picks a scenario and presses F8 at once.
  lcl_dl=>propose_file( ).

  " A radio button click is only that refresh - the user has not asked for
  " anything yet, so there is nothing to complain about.
  CHECK sscrfields-ucomm <> 'RB' AND sscrfields-ucomm <> 'MD'.

  IF p_down = abap_true.
    IF s_bp[] IS INITIAL AND s_lifnr[] IS INITIAL AND p_blank = abap_false.
      MESSAGE 'Give a business partner or a supplier - or tick "Headings only"' TYPE 'E'.
    ENDIF.
    IF p_max < 1.
      MESSAGE 'Rows at most must be 1 or more' TYPE 'E'.
    ENDIF.
    IF p_file IS INITIAL.
      MESSAGE 'Name the file to write, or pick a folder with F4' TYPE 'E'.
    ENDIF.
  ELSE.
    IF p_file IS INITIAL.
      MESSAGE 'Pick the workbook to upload with F4' TYPE 'E'.
    ENDIF.
    " Only .xlsx can be read - CL_FDT_XL_SPREADSHEET reads the OpenXML
    " package and nothing else. What is tested is the end of the name, not
    " whether ".xlsx" appears somewhere in it: a folder called "xlsx files"
    " used to be enough to let a .xls through, and a path that had been cut
    " short was enough to hold a perfectly good .xlsx back.
    DATA gv_ext TYPE string.
    gv_ext = to_upper( CONV string( p_file ) ).
    IF gv_ext NP '*.XLSX'.
      IF gv_ext CP '*.XLS' OR gv_ext CP '*.XLSM' OR gv_ext CP '*.XLSB'
      OR gv_ext CP '*.CSV' OR gv_ext CP '*.TXT'.
        MESSAGE 'This program reads .xlsx only - open the file in Excel and save it as "Excel Workbook (*.xlsx)"' TYPE 'E'.
      ELSE.
        MESSAGE 'The file name does not end in .xlsx - pick the workbook with F4' TYPE 'E'.
      ENDIF.
    ENDIF.
  ENDIF.

*----------------------------------------------------------------------*
* Main
*----------------------------------------------------------------------*
START-OF-SELECTION.

  " Declared here, not above: a DATA statement after AT SELECTION-SCREEN
  " belongs to that event block, which SAP runs as a procedure, so it would
  " be local to it ("Field GO_LOG is unknown"). START-OF-SELECTION is not a
  " procedure, so this is global and END-OF-SELECTION sees it.
  DATA go_log TYPE REF TO lcl_log.

  " A download reads, writes its workbook and shows its own list. The rest
  " of this block is the upload.
  IF p_down = abap_true.
    lcl_dl=>run( ).
    RETURN.
  ENDIF.

  go_log = NEW lcl_log( ).
  DATA(go_h)   = lcl_factory=>create( go_log ).

  " Why every stop below writes to the LOG and returns, rather than sending
  " a message:
  "   MESSAGE ... TYPE 'E' here writes the status bar and ends this event
  "   block. END-OF-SELECTION still runs, and the first thing DISPLAY does
  "   for an empty log is write the status bar again - with "No data rows
  "   were found to process." The real reason was overwritten by the generic
  "   one, every time, and that generic line is all a tester ever saw. The
  "   reason now goes into the list, where it stays put and can be read,
  "   copied and sent on.
  IF go_h IS INITIAL.
    go_log->add( iv_row = 0 iv_ty = 'E' iv_txt = 'No scenario selected.' ).
    RETURN.
  ENDIF.

  " Up-front check for a clean message. CL_MD_BP_MAINTAIN performs its own
  " checks per company code and purchasing organisation as well.
  AUTHORITY-CHECK OBJECT 'F_LFA1_BUK' ID 'BUKRS' DUMMY ID 'ACTVT' FIELD '02'.
  IF sy-subrc <> 0.
    go_log->add( iv_row = 0 iv_ty = 'E'
                 iv_txt = 'No authorisation to change supplier master data (F_LFA1_BUK).' ).
    RETURN.
  ENDIF.
  IF p_test = abap_false.
    AUTHORITY-CHECK OBJECT 'F_LFA1_BUK' ID 'BUKRS' DUMMY ID 'ACTVT' FIELD '01'.
    IF sy-subrc <> 0.
      go_log->add( iv_row = 0 iv_ty = 'E'
                   iv_txt = 'No authorisation for a productive run - please use the test run.' ).
      RETURN.
    ENDIF.
  ENDIF.

  DATA(gv_scen) = COND char2(
    WHEN p_r1 = abap_true THEN 'R1'
    WHEN p_r2 = abap_true THEN 'R2'
    WHEN p_r3 = abap_true THEN 'R3'
    WHEN p_r4 = abap_true THEN 'R4'
    WHEN p_r5 = abap_true THEN 'R5'
    WHEN p_r6 = abap_true THEN 'R6'
    WHEN p_r7 = abap_true THEN 'R7'
    WHEN p_r8 = abap_true THEN 'R8'
    WHEN p_r10 = abap_true THEN 'RA'
    ELSE                       'R9' ).

  DATA lt_rows  TYPE tt_row.
  DATA gv_sheet TYPE string.
  DATA gv_moved TYPE i.
  DATA gv_skip  TYPE i.
  TRY.
      NEW lcl_excel( )->read(
        " P_FILE is a screen field, C(255); IV_FILE is a STRING taken by
        " reference, and a by-reference parameter takes nothing but its own
        " type - no conversion happens on the way in. Hence the conversion
        " here, in the one place the path crosses that boundary.
        EXPORTING iv_file    = CONV string( p_file )
                  iv_sheet   = go_h->sheet( )
                  iv_from_pc = p_pc
                  it_hdr     = lcl_hdr=>for( gv_scen )
                  iv_keycol  = go_h->key_col( )
        IMPORTING et_row     = lt_rows
                  ev_sheet   = gv_sheet
                  ev_moved   = gv_moved
                  ev_skipped = gv_skip ).
    CATCH lcx_upl INTO DATA(gx).
      go_log->add( iv_row = 0 iv_ty = 'E' iv_txt = gx->get_text( ) ).
      RETURN.
  ENDTRY.

  IF lt_rows IS INITIAL.
    go_log->add( iv_row = 0 iv_ty = 'E'
                 iv_txt = |Tab "{ gv_sheet }" holds no data rows below its heading| ).
    RETURN.
  ENDIF.

  IF gv_skip > 0.
    go_log->add( iv_row = 0 iv_ty = 'I'
                 iv_txt = |{ gv_skip } line(s) below the heading are the template's own | &&
                          |field type, length, mandatory and guideline rows - they were | &&
                          |passed over, not read as data| ).
  ENDIF.

  " Say so when the file's columns are not where the template has them - the
  " data is read correctly either way, but it is worth knowing.
  IF gv_moved > 0.
    go_log->add( iv_row = 0 iv_ty = 'I'
                 iv_txt = |{ gv_moved } column(s) sit elsewhere in this file than in the | &&
                          |template - each was read from where its heading is| ).
  ENDIF.

  go_h->run( lt_rows ).

  " A run that says nothing at all is the hardest kind to act on: the rows
  " were read, every one of them was passed over for want of a key, and the
  " list came up empty. Say which tab was read, how many rows sat under its
  " heading and which column was looked in - that is enough to see at a
  " glance that the heading line, or the column, is not where it is expected.
  IF go_log->is_empty( ) = abap_true AND lt_rows IS NOT INITIAL.
    DATA gv_kcol TYPE i.
    DATA gv_khdr TYPE string.
    gv_kcol = go_h->key_col( ).
    " READ TABLE takes a table, not a method call, so the headings are read
    " into a variable of their own first.
    DATA gt_kh TYPE tt_hdr.
    gt_kh = lcl_hdr=>for( gv_scen ).
    READ TABLE gt_kh INTO DATA(gs_kh) WITH KEY col = gv_kcol.
    IF sy-subrc = 0.
      gv_khdr = | ({ gs_kh-hdr })|.
    ENDIF.
    go_log->add( iv_row = 0 iv_ty = 'W'
                 iv_txt = |Tab "{ gv_sheet }" has { lines( lt_rows ) } row(s) below its heading | &&
                          |line, and column { gv_kcol }{ gv_khdr } is empty on every one of them - | &&
                          |nothing was processed. Check that the heading line sits directly above | &&
                          |the data and that this column is filled| ).
  ENDIF.

END-OF-SELECTION.
  " A download has shown its own list already, and has no upload log.
  IF go_log IS BOUND.
    go_log->display( ).
  ENDIF.
