*&---------------------------------------------------------------------*
*& Report  ZSDS_CUST_TMPL_DOWNLOAD
*&---------------------------------------------------------------------*
*& Customer master templates, in both directions: DOWNLOAD writes a
*& template - empty, or filled with the data of the customers asked for -
*& and UPLOAD reads a filled one back and creates or changes the customers
*& in it through the business partner interface.
*&
*& LSMW is gone in S/4HANA - XD01 no longer exists and the customer is
*& maintained as a business partner - so the templates Cipla used to load
*& through it are now loaded here.
*&
*& Why one program and not two: the two directions read the same column
*& map. The download writes a template's heading row from it; the upload
*& reads the same rows to decide which column feeds which field, through
*& the conversion the map carries (CNV) - a date, a number, a language key,
*& leading zeros. With one map a file this program writes is a file it can
*& read, by construction. tools/cipla/sim_roundtrip.py walks all 1986
*& columns of all 24 templates to prove it.
*&
*& 16.12.2026 - request 1103, "General data change" (fifth template
*& choice): name, standard address, telephone / mobile / e-mail, GSTIN,
*& PAN and VAT registration number of existing customers, with the MDM
*& team's own 28 columns. Download writes what the business partner
*& holds - and, where the partner lacks it, what the customer's own
*& address (KNA1) still has; upload posts what differs from the partner.
*&
*& 18.12.2026 - Credit Management view of a new customer (request of
*& 18.12.2026, P. Sharma): a customer created here was not extended to
*& BP role UKM000, the MDM team did that by hand in BP for every customer.
*& After a creation the program now adds the role, sets the credit check
*& rule the request names for the region (India 03; US, SAGA, Europe Z05;
*& doctors Z04) and a credit limit of 1 in the credit segment of the row's
*& company code - for account groups that are sold-to party or payer
*& (TPAKD) and for the doctor groups. Class LCL_CREDIT_VIEW. What it
*& cannot do is a warning on the row; the customer stays created.
*& 19.12.2026, P. Sharma's answers: the account groups are those SAP
*& takes for the partner function payer; Australia, Dubai, Kenya, Morocco
*& and QCIL get check rule Z05 as well; every customer gets risk class
*& 001.
*&
*& 22.12.2026 - short dump SAPSQL_DATA_LOSS "Data was lost while copying
*& a value" on the credit limit template (CRS, customer 147357, file
*& CREDIT_LIMIT.xlsx): the cell "Z1 Interest Indicator & Interest cycle"
*& held ADD, and the check of that value against its check table handed
*& SAP three characters for a field of two. A value longer than its field
*& is now answered "does not exist" without asking the database, and what
*& the database refuses of such a check is caught. ADD in that cell is
*& read as what the heading says: set interest indicator Z1.
*& The credit limit 1 of a new customer's credit view is written as an
*& authorised change: without that SAP kept it as a limit request and the
*& segment showed 0 (CRS, 22.12.2026).
*&
*& 18.12.2026 - "General data change", telephone / mobile / e-mail of a
*& partner that has numbers already (Cipla, 17.12.2026: BP 1000669723,
*& AM 605 "Assignment of usage AD_DEFAULT / AD_MBDEFAU to communication
*& type TEL not unique", the whole row refused). This system keeps the
*& default of a number as a period (ADRU, "Default from / to" in BP);
*& taking the flag from one entry and giving it to a new one in the same
*& change is refused. The program no longer moves a default: number 1 of
*& the row is written INTO the entry that is the default of its kind, and
*& the number that stood there is kept as a further entry. Flags are sent
*& only for the first numbers of an address that has none.
*& An empty cell changes nothing, numbers are added and never replaced,
*& number 1 is the standard one, a GSTIN is checked against PAN and
*& region, and a partner without address gets one. Class LCL_GEN; the
*& rules are held by tools/audit_general_data.py.
*&
*& Pick a region and an account group and the template follows: the
*& workbooks Cipla supplied hold 27 layouts over 84 region and account
*& group combinations, and a region and an account group name exactly one
*& of them. It is a region and not a country because the two do not line
*& up - Europe is four countries on one template, and the United States is
*& three entities, Exelan, Invagen and Cipla INC, with account groups in
*& common.
*&
*& The upload replaces ZSDS_CUST_MASS_UPLOAD, which is retired. That
*& program's seven hand-written layouts belong to the earlier LSMW workbook
*& and none of them matches a current template. Its one other tab, the
*& FSCM credit limit, is here as the fourth template choice, "Credit limit
*& template": Cipla's FD32 workbook layout, downloaded with each customer's
*& credit segments and uploaded into SAP Credit Management (CL_UKM_FACADE)
*& - see LCL_CREDIT. The credit representative group (SBGRP) has no place
*& in Credit Management at Cipla and is not loaded, by decision.
*&
*& The data is read through the same interface the upload program writes
*& through - CMD_EI_API_EXTRACT=>GET_DATA - so a column that can be loaded
*& is a column that can be read back, in the same structures. Two things
*& the interface does not carry are read directly, as the upload program
*& writes them directly: ZSD_LICENSE_CHK for the licence, bank guarantee
*& and routing data, and BUT0ID for the Aadhaar number. A download changes
*& nothing. An upload writes through CL_MD_BP_MAINTAIN, with the one
*& authorised direct write the earlier upload also made - MODIFY on
*& ZSD_LICENSE_CHK, which has no API - and checks F_KNA1_BUK itself first,
*& because one transaction cannot ask S_TCODE a read question and a change
*& question at once.
*&
*& The workbook is written as a real .xlsx - a zip of OpenXML parts built
*& with CL_ABAP_ZIP - with every text cell pointing into the shared string
*& table and column A always written, because that is what
*& CL_FDT_XL_SPREADSHEET needs to read it back.
*&
*& Naming convention
*&   Z<MODULE>_ pattern from Cipla_Checklist Part 1.1.
*&
*& S/4HANA
*&   Nothing here is obsolete in S/4HANA. The program reads the customer
*&   through CMD_EI_API_EXTRACT, which is the interface the customer is
*&   maintained through as a business partner, and the tables it reads
*&   besides - BUT000, BUT0ID and CVI_CUST_LINK for the partner, KNVK for
*&   the contact person, T005T, T077X and TSAD3T for texts - are all
*&   current. The program writes nothing at all: no INSERT, no UPDATE, no
*&   MODIFY, no COMMIT, no BAPI, no CALL TRANSACTION and no batch input.
*&
*&   XD01 and XD05 are obsolete in S/4HANA - a customer is maintained as a
*&   business partner - and they appear here only as the contents of a
*&   template column, never as a call. The transaction code column is taken
*&   from each template's own sample row, so it says what the template says.
*&   The block and unblock template has no such column at all; its blocking
*&   flags are read from the general data, the company code and the sales
*&   area, which is where a business partner keeps them.
*&
*& Clean core positioning (S/4HANA 2502 / ABAP Cloud)
*&   Deliberately TIER 2. CMD_EI_API_EXTRACT and CL_MD_BP_MAINTAIN are
*&   "Not released", and the released alternatives (the CDS views behind
*&   I_Customer, the Business Partner RAP BO) do not carry the licence
*&   record or the identification numbers the templates need.
*&   CL_GUI_FRONTEND_SERVICES is classic GUI only, which is what a file on
*&   a user's PC means. Every read is confined to LCL_SRC, so it can be
*&   swapped for released CDS views without touching the engine.
*&   Run ATC with variant ABAP_CLOUD_READINESS and record those exemptions
*&   and the one direct write, MODIFY ZSD_LICENSE_CHK. A download changes
*&   no data at all.
*&
*& The column map below is generated from the template workbook by
*& tools/cipla/gen_download_program.py, so a change to a template is a
*& regeneration rather than an edit.
*&---------------------------------------------------------------------*
REPORT zsds_cust_tmpl_download.

" One row of a sheet, in either direction. The download builds these to
" write; the upload reads them, and needs the Excel row number to report
" against. Both halves hand CELLS to by-reference parameters - the writer
" typed TT_CELL, the reader typed STRING_TABLE - and a by-reference
" parameter takes nothing but its own type, so TT_CELL IS STRING_TABLE.
TYPES: tt_cell TYPE string_table.

TYPES: BEGIN OF ty_row,
         row   TYPE i,
         cells TYPE tt_cell,
       END OF ty_row,
       tt_row TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.

" One line of the upload's result list: which row, which customer, which
" field, and what SAP or the program said about it. The download keeps a
" record of its own (TY_MSG), much slimmer, for what it read.
TYPES: BEGIN OF ty_ulog,
         icon    TYPE icon_d,
         xlsrow  TYPE i,
         kunnr   TYPE char16,
         bukrs   TYPE char4,
         vkorg   TYPE char4,
         msgty   TYPE bapi_mtype,
         msgid   TYPE symsgid,
         msgno   TYPE symsgno,
         struc   TYPE char30,
         fldnm   TYPE char30,
         message TYPE bapi_msg,
       END OF ty_ulog,
       tt_ulog TYPE STANDARD TABLE OF ty_ulog WITH EMPTY KEY.

" RETURNING parameters must be fully typed, so the packed type used for
" amounts, rates and day counts read from the file is declared here.
TYPES ty_dec TYPE p LENGTH 15 DECIMALS 2.

" One line per column of one template: where it sits, what it is called,
" which part of the master record holds it, and how to write it.
" One column of one template, read in both directions. FMT says how a stored
" value is written into the file; CNV says how a cell is read back out of it.
" They differ because writing only has to undo the exits - leading zeros, the
" title key - while reading has to turn a cell into a date, a number or a
" language key as well.
TYPES: BEGIN OF ty_col,
         tmpl TYPE char8,
         col  TYPE i,
         hdr  TYPE char60,
         node TYPE char1,
         fld  TYPE char30,
         fmt  TYPE char2,
         cnv  TYPE char2,
       END OF ty_col,
       tt_col TYPE STANDARD TABLE OF ty_col WITH EMPTY KEY.

" Which template a region and an account group resolve to.
"
" The workbook is organised by REGION, not by country, and the two do not
" line up. Europe is one template for four countries; the United States has
" three entities, Exelan, Invagen and Cipla INC, sharing account groups
" between them. A country and an account group therefore do not name one template,
" which is why the screen asks for the region. The country is carried along
" for the file name and the heading - it is derived, never typed.
TYPES: BEGIN OF ty_combi,
         regn  TYPE char2,
         land  TYPE land1,
         ktokd TYPE ktokd,
         tmpl  TYPE char8,
       END OF ty_combi,
       tt_combi TYPE STANDARD TABLE OF ty_combi WITH EMPTY KEY.

" The regions the dropdown offers, each with its countries in brackets.
" TAB is the region's tab in Cipla's workbook ("Moroccco" for Morocco), so
" an upload can tell two tabs of the same layout apart by their names.
TYPES: BEGIN OF ty_regn,
         regn TYPE char2,
         text TYPE char40,
         tab  TYPE char30,
       END OF ty_regn,
       tt_regn TYPE STANDARD TABLE OF ty_regn WITH EMPTY KEY.

" The file path. RLGRAP-FILENAME, which this parameter used to have, is
" CHAR 128, and the file dialog hands the chosen path back as a STRING. A
" path longer than 128 characters - which a OneDrive or Teams synchronised
" folder reaches on its own - was cut short on the way into the parameter,
" taking the ".xlsx" at the end of it with it. 255 is the widest a screen
" field goes.
TYPES ty_path TYPE c LENGTH 255.

TYPES: tt_land  TYPE STANDARD TABLE OF land1 WITH EMPTY KEY,
       tt_ktokd TYPE STANDARD TABLE OF ktokd WITH EMPTY KEY.

TYPES: BEGIN OF ty_msg,
         icon    TYPE icon_d,
         objkey  TYPE char20,
         message TYPE string,
       END OF ty_msg,
       tt_msg TYPE STANDARD TABLE OF ty_msg WITH EMPTY KEY.

" The identification category the customer programs keep the Aadhaar
" number in. Created by Cipla, not delivered by SAP.
CONSTANTS gc_id_aadhaar TYPE bu_id_type VALUE 'X90003'.

" The task the extract interface expects on a read request. It is not the
" task of a change - the maintain interface takes I or U - it is what
" tells the extractor which record to assemble.
CONSTANTS gc_task_read TYPE cmd_ei_object_task VALUE 'M'.

" Which node of the customer record a column belongs to. The same letters
" the map carries, read now in both directions.
CONSTANTS:
  gc_n_key  TYPE char1 VALUE 'K',
  gc_n_addr TYPE char1 VALUE 'A',
  gc_n_comm TYPE char1 VALUE 'M',
  gc_n_cent TYPE char1 VALUE 'C',
  gc_n_comp TYPE char1 VALUE 'B',
  gc_n_sale TYPE char1 VALUE 'S',
  gc_n_tax  TYPE char1 VALUE 'T',
  gc_n_lic  TYPE char1 VALUE 'Z',
  gc_n_iden TYPE char1 VALUE 'I',
  gc_n_cont TYPE char1 VALUE 'P',
  " A column the program does not load - bank details, partner functions,
  " credit fields on a creation tab. Written empty, warned about when filled.
  gc_n_skip TYPE char1 VALUE 'N',
  gc_n_const TYPE char1 VALUE 'X'.

CONSTANTS:
  gc_i     TYPE cmd_ei_object_task VALUE 'I',   " insert
  gc_u     TYPE cmd_ei_object_task VALUE 'U',   " update
  gc_d     TYPE cmd_ei_object_task VALUE 'D',   " delete
  gc_clear TYPE string             VALUE '#BLANK#'.

CONSTANTS:
  gc_role_fi TYPE bu_role VALUE 'FLCU00',
  gc_role_sd TYPE bu_role VALUE 'FLCU01',
  gc_org     TYPE bu_type VALUE '2'.

" What R_3_USER holds for a mobile number. Not a flag: SAP reads space and
" 1 as a landline, 2 and 3 as a mobile, and brings the run down on anything
" else.
CONSTANTS gc_mobile TYPE c LENGTH 1 VALUE '3'.

" The two templates that do not belong to a country: the extension
" template and the XD05 block / unblock template.
CONSTANTS: gc_any       TYPE land1 VALUE '*',
           gc_tmpl_extn TYPE char8 VALUE 'EXTN',
           gc_tmpl_blk  TYPE char8 VALUE 'BLOCK',
           " The credit limit template - not a customer master layout, so
           " not in the column map; LCL_CREDIT reads and writes it.
           gc_tmpl_cred TYPE char8 VALUE 'CREDIT',
           " The general data change - the MDM team's own 28 columns, read
           " and written by LCL_GEN (request 1103).
           gc_tmpl_gen  TYPE char8 VALUE 'GENERAL'.

TABLES sscrfields.

DATA: gv_bp    TYPE bu_partner,
      gv_kunnr TYPE kunnr,
      gv_key   TYPE string.

*----------------------------------------------------------------------*
* Selection screen
*----------------------------------------------------------------------*
" Download writes the template, upload reads a filled one back. One map
" serves both, which is the point of doing them in one program: a file this
" program writes is a file it can read, by construction rather than by
" agreement between two maps.
SELECTION-SCREEN BEGIN OF BLOCK b0 WITH FRAME TITLE TEXT-006.
PARAMETERS: p_down RADIOBUTTON GROUP g0 USER-COMMAND md DEFAULT 'X',
            p_up   RADIOBUTTON GROUP g0.
SELECTION-SCREEN END OF BLOCK b0.

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE TEXT-001.
PARAMETERS: p_crt RADIOBUTTON GROUP g1 USER-COMMAND rb DEFAULT 'X',
            p_ext RADIOBUTTON GROUP g1,
            p_blk RADIOBUTTON GROUP g1,
            p_crd RADIOBUTTON GROUP g1,
            p_gen RADIOBUTTON GROUP g1.
SELECTION-SCREEN END OF BLOCK b1.

SELECTION-SCREEN BEGIN OF BLOCK b2 WITH FRAME TITLE TEXT-002.
" A dropdown, not a free text country key. Half the workbook's sheets are
" named for something that is not a country - Dubai is a city, Europe is
" four countries, SAGA and QCIL are entities - so a user who had to type a
" country key had to know it, and the ones who did not got "Country key not
" found" from the dynpro before the program was ever reached.
PARAMETERS: p_regn  TYPE char2 AS LISTBOX VISIBLE LENGTH 40
                    USER-COMMAND rg,
            p_ktokd TYPE ktokd.
SELECTION-SCREEN END OF BLOCK b2.

SELECTION-SCREEN BEGIN OF BLOCK b3 WITH FRAME TITLE TEXT-003.
SELECT-OPTIONS: s_bp    FOR gv_bp    NO INTERVALS,
                s_kunnr FOR gv_kunnr NO INTERVALS.
PARAMETERS:     p_max   TYPE i DEFAULT 100.
SELECTION-SCREEN END OF BLOCK b3.

" What an upload run does with what it reads. Ignored on a download.
SELECTION-SCREEN BEGIN OF BLOCK b5 WITH FRAME TITLE TEXT-005.
PARAMETERS: p_test  AS CHECKBOX DEFAULT 'X',
            p_stop  AS CHECKBOX,
            p_bpgrp TYPE bu_group,
            p_skip  TYPE i DEFAULT 1.
SELECTION-SCREEN END OF BLOCK b5.

SELECTION-SCREEN BEGIN OF BLOCK b4 WITH FRAME TITLE TEXT-004.
PARAMETERS: p_file  TYPE ty_path LOWER CASE,
            p_pc    RADIOBUTTON GROUP g2 DEFAULT 'X',
            p_srv   RADIOBUTTON GROUP g2,
            p_empty AS CHECKBOX.
SELECTION-SCREEN END OF BLOCK b4.

*----------------------------------------------------------------------*
* Exception
*----------------------------------------------------------------------*
CLASS lcx_dl DEFINITION INHERITING FROM cx_static_check FINAL.
  PUBLIC SECTION.
    DATA text TYPE string.
    METHODS constructor IMPORTING iv_text TYPE string.
    METHODS get_text REDEFINITION.
ENDCLASS.

CLASS lcx_dl IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    text = iv_text.
  ENDMETHOD.
  METHOD get_text.
    result = text.
  ENDMETHOD.
ENDCLASS.

*----------------------------------------------------------------------*
* LCL_UTIL - writing a stored value the way the upload reads it back
*----------------------------------------------------------------------*
CLASS lcl_util DEFINITION FINAL.
  PUBLIC SECTION.
    " IV_FMT is the conversion the upload program applies on the way in:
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

    " Reads cell IV_COL of IS_ROW. Returns an empty string when the column
    " is beyond the end of the row, which is normal for short rows.
    CLASS-METHODS cell
      IMPORTING is_row    TYPE ty_row
                iv_col    TYPE i
      RETURNING VALUE(rv) TYPE string.

    " Accepts DD.MM.YYYY, DD/MM/YYYY, DD-MM-YYYY and YYYYMMDD. Returns
    " initial for anything it cannot parse - the caller decides whether an
    " unparsable date is an error.
    CLASS-METHODS to_date
      IMPORTING iv_in     TYPE string
      RETURNING VALUE(rv) TYPE d.

    CLASS-METHODS to_dec
      IMPORTING iv_in     TYPE string
      RETURNING VALUE(rv) TYPE ty_dec.

    CLASS-METHODS to_int
      IMPORTING iv_in     TYPE string
      RETURNING VALUE(rv) TYPE i.

    " Conversion exits live on the DOMAIN, not on the field, so they are
    " applied here by target field rather than read from DD03L-CONROUT.
    "   KUNNR / LIFNR / VBUND -> ALPHA        AKONT -> ALPHA (SAKNR)
    "   FDGRV -> ALPHA (domain FDGRP)
    " IV_LEN is the length of the field the value is going into. Without it
    " nothing is padded - see the comment in the implementation.
    " The character length of a field, or 0 when it has none. DESCRIBE
    " FIELD ... IN CHARACTER MODE only takes a character-like operand: a
    " packed field such as KNVV-ANTLF, an integer, or a STRING terminates
    " the program with OBJECTS_NOT_CHAR, and a dynamically assigned field
    " symbol can be any of those.
    CLASS-METHODS char_len
      IMPORTING iv_any    TYPE any
      RETURNING VALUE(rv) TYPE i.

    CLASS-METHODS alpha
      IMPORTING iv_in     TYPE string
                iv_len    TYPE i DEFAULT 0
      RETURNING VALUE(rv) TYPE string.

    " A language. The templates carry the two letter ISO code - EN, ES, NL -
    " and SAP's own language key is one character, which is NOT the first
    " letter of the ISO code: Spanish is ES but S, Swedish SV but V, Danish
    " DA but K. Cutting the code to one character therefore files a Spanish
    " address under English and a Swedish one under Spanish, without a word.
    " Domain SPRAS carries conversion exit ISOLA for exactly this.
    " An unknown code comes back empty so the caller can say so.
    CLASS-METHODS lang
      IMPORTING iv_in     TYPE string
      RETURNING VALUE(rv) TYPE spras.

    " Upper-cases and strips everything except letters and digits, so tab
    " names and column headings can be compared without being defeated by
    " spacing, punctuation or capitalisation.
    CLASS-METHODS squash
      IMPORTING iv_in     TYPE clike
      RETURNING VALUE(rv) TYPE string.

    " A one character flag written as a word. Excel turns a tick into TRUE
    " and some files carry YES or 1, all of which would land in a CHAR 1
    " field as its first letter - T, Y, 1 - none of which SAP reads as set.
    CLASS-METHODS flag
      IMPORTING iv_in     TYPE clike
      RETURNING VALUE(rv) TYPE string.

    CLASS-METHODS is_empty
      IMPORTING is_row    TYPE ty_row
      RETURNING VALUE(rv) TYPE abap_bool.

    " Copies the components that were actually filled - those whose flag is
    " set in IS_FROMX - into the like-named components of CS_TO, raising the
    " same flags there. Used to give the business partner the address the
    " customer was given, without writing the mapping out twice.
    CLASS-METHODS copy_like
      IMPORTING is_from  TYPE any
                is_fromx TYPE any
      CHANGING  cs_to    TYPE any
                cs_tox   TYPE any.
ENDCLASS.

CLASS lcl_util IMPLEMENTATION.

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

    " Leading zeros come off: the upload program puts them back, and a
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


  METHOD cell.
    IF iv_col > 0 AND iv_col <= lines( is_row-cells ).
      rv = condense( is_row-cells[ iv_col ] ).
    ENDIF.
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

  METHOD to_int.
    DATA(lv_p) = to_dec( iv_in ).
    rv = round( val = lv_p dec = 0 ).
  ENDMETHOD.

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
    IF rv IS INITIAL OR rv = gc_clear.
      RETURN.
    ENDIF.
    IF iv_len > 0 AND rv CO '0123456789' AND strlen( rv ) < iv_len.
      rv = repeat( val = '0' occ = iv_len - strlen( rv ) ) && rv.
    ENDIF.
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

  METHOD copy_like.
    FIELD-SYMBOLS: <lv_fx> TYPE any, <lv_f>  TYPE any,
                   <lv_tx> TYPE any, <lv_t>  TYPE any.
    DATA lo_str TYPE REF TO cl_abap_structdescr.
    lo_str ?= cl_abap_typedescr=>describe_by_data( is_fromx ).
    LOOP AT lo_str->components INTO DATA(ls_cmp).
      ASSIGN COMPONENT ls_cmp-name OF STRUCTURE is_fromx TO <lv_fx>.
      IF sy-subrc <> 0 OR <lv_fx> IS INITIAL.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_cmp-name OF STRUCTURE cs_tox TO <lv_tx>.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_cmp-name OF STRUCTURE is_from TO <lv_f>.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_cmp-name OF STRUCTURE cs_to TO <lv_t>.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      <lv_t>  = <lv_f>.
      <lv_tx> = <lv_fx>.
    ENDLOOP.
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

  METHOD is_empty.
    " IS INITIAL takes a data object, not an expression, so the result of
    " CONDENSE is put in a variable first.
    DATA lv_c TYPE string.
    rv = abap_true.
    LOOP AT is_row-cells INTO DATA(lv).
      lv_c = condense( lv ).
      IF lv_c IS NOT INITIAL.
        rv = abap_false.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* LCL_XLSX - writes the workbook
*   An .xlsx is a zip of OpenXML parts. CL_FDT_XL_SPREADSHEET, which the
*   upload program reads it back with, is not a general reader: it takes
*   the text of a cell from the shared string table and nowhere else, and
*   it expects the parts Excel itself writes. So every part below is
*   written and every text cell points into xl/sharedStrings.xml.
*----------------------------------------------------------------------*
CLASS lcl_xlsx DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS build
      IMPORTING iv_sheet  TYPE clike
                it_head   TYPE tt_cell
                it_row    TYPE tt_row
      RETURNING VALUE(rv) TYPE xstring
      RAISING   lcx_dl.
  PRIVATE SECTION.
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
      RAISING   lcx_dl.
ENDCLASS.

CLASS lcl_xlsx IMPLEMENTATION.

  METHOD to_x.
    TRY.
        rv = cl_abap_conv_codepage=>create_out( codepage = `UTF-8` )->convert( iv_in ).
      CATCH cx_root INTO DATA(lx).
        RAISE EXCEPTION NEW lcx_dl( |The workbook could not be encoded: { lx->get_text( ) }| ).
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
      " builds its table from the cells it finds, so a row that starts at
      " B comes back one column short and every value sits one place to
      " the left of where the template says it is.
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

    " ---- shared strings ------------------------------------------------
    DATA(lv_sst) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<sst xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" | &&
      |count="{ mv_use }" uniqueCount="{ lines( mt_txt ) }">|.
    LOOP AT mt_txt INTO DATA(lv_t).
      lv_sst = lv_sst && |<si><t xml:space="preserve">{ lcl_util=>xml_escape( lv_t ) }</t></si>|.
    ENDLOOP.
    lv_sst = lv_sst && |</sst>|.

    " ---- styles: one font, one format, which is all that is referenced -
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
      |<dc:creator>ZSDS_CUST_TMPL_DOWNLOAD</dc:creator>| &&
      |<cp:lastModifiedBy>ZSDS_CUST_TMPL_DOWNLOAD</cp:lastModifiedBy>| &&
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
* LCL_TMPL - the templates, and which combination uses which
*   Generated from "customer code templates.xlsx". The workbook is LSMW
*   shaped: every sheet is a country or a legal entity and the templates
*   are stacked inside it, one per account group. 61 blocks collapse to
*   27 distinct column lists over 84 combinations, and a region with an
*   account group names exactly one of them.
*----------------------------------------------------------------------*
CLASS lcl_tmpl DEFINITION FINAL.
  PUBLIC SECTION.
    " The template a region and an account group resolve to, empty when the
    " workbook does not cover the combination.
    CLASS-METHODS resolve
      IMPORTING iv_regn   TYPE char2
                iv_ktokd  TYPE ktokd
      RETURNING VALUE(rv) TYPE char8.

    " The country a region stands for - the first of them where a region
    " covers several, which is only Europe. Used for the file name and the
    " heading; nothing is selected by it.
    CLASS-METHODS land_of
      IMPORTING iv_regn   TYPE char2
      RETURNING VALUE(rv) TYPE land1.

    " Every region the workbook holds, in the order the dropdown shows them.
    CLASS-METHODS regions RETURNING VALUE(rt) TYPE tt_regn.
    CLASS-METHODS region_text
      IMPORTING iv_regn   TYPE char2
      RETURNING VALUE(rv) TYPE char40.

    " What a tab name holds when the tab is this region's: its name without
    " the countries ("Invagen") and its tab in Cipla's workbook ("Moroccco"),
    " squashed. Exelan and Invagen share a layout, so their tabs look alike
    " to the reader and only the name says which is which.
    CLASS-METHODS region_hints
      IMPORTING iv_regn   TYPE char2
      RETURNING VALUE(rt) TYPE string_table.

    CLASS-METHODS cols
      IMPORTING iv_tmpl   TYPE char8
      RETURNING VALUE(rt) TYPE tt_col.

    " Every account group the workbook covers for one region - what the F4 on
    " the selection screen offers once a region is chosen.
    CLASS-METHODS groups
      IMPORTING iv_regn   TYPE char2
      RETURNING VALUE(rt) TYPE tt_ktokd.

  PRIVATE SECTION.
    CLASS-DATA mt_col   TYPE tt_col.
    CLASS-DATA mt_combi TYPE tt_combi.
    CLASS-DATA mt_regn  TYPE tt_regn.
    CLASS-METHODS load.
    CLASS-METHODS map_1 RETURNING VALUE(rt) TYPE tt_col.
    CLASS-METHODS map_2 RETURNING VALUE(rt) TYPE tt_col.
    CLASS-METHODS map_3 RETURNING VALUE(rt) TYPE tt_col.
    CLASS-METHODS map_4 RETURNING VALUE(rt) TYPE tt_col.
    CLASS-METHODS map_5 RETURNING VALUE(rt) TYPE tt_col.
    CLASS-METHODS map_6 RETURNING VALUE(rt) TYPE tt_col.
ENDCLASS.

CLASS lcl_tmpl IMPLEMENTATION.

  METHOD load.
    IF mt_col IS NOT INITIAL.
      RETURN.
    ENDIF.
    APPEND LINES OF map_1( ) TO mt_col.
    APPEND LINES OF map_2( ) TO mt_col.
    APPEND LINES OF map_3( ) TO mt_col.
    APPEND LINES OF map_4( ) TO mt_col.
    APPEND LINES OF map_5( ) TO mt_col.
    APPEND LINES OF map_6( ) TO mt_col.
    mt_combi = VALUE tt_combi(
      ( regn = 'AE' land = 'AE' ktokd = 'ZEXP' tmpl = 'ab38ead5' )
      ( regn = 'AE' land = 'AE' ktokd = 'ZSHP' tmpl = '80d23dd8' )
      ( regn = 'AU' land = 'AU' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'AU' land = 'AU' ktokd = 'ZDOM' tmpl = 'f7e2b95a' )
      ( regn = 'AU' land = 'AU' ktokd = 'ZEXP' tmpl = 'ab38ead5' )
      ( regn = 'AU' land = 'AU' ktokd = 'ZPLN' tmpl = '42895e0e' )
      ( regn = 'AU' land = 'AU' ktokd = 'ZSHP' tmpl = '8a74041a' )
      ( regn = 'CI' land = 'US' ktokd = 'YSHP' tmpl = 'e891845c' )
      ( regn = 'CI' land = 'US' ktokd = 'YVMI' tmpl = '8e77bb9c' )
      ( regn = 'CI' land = 'US' ktokd = 'YVSP' tmpl = '4387ad5a' )
      ( regn = 'EU' land = 'BE' ktokd = 'YSHP' tmpl = '43156406' )
      ( regn = 'EU' land = 'ES' ktokd = 'YSHP' tmpl = '43156406' )
      ( regn = 'EU' land = 'GB' ktokd = 'YSHP' tmpl = '43156406' )
      ( regn = 'EU' land = 'NL' ktokd = 'YSHP' tmpl = '43156406' )
      ( regn = 'EU' land = 'BE' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'EU' land = 'ES' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'EU' land = 'GB' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'EU' land = 'NL' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'EU' land = 'BE' ktokd = 'ZDOM' tmpl = 'e10ec770' )
      ( regn = 'EU' land = 'ES' ktokd = 'ZDOM' tmpl = 'e10ec770' )
      ( regn = 'EU' land = 'GB' ktokd = 'ZDOM' tmpl = 'e10ec770' )
      ( regn = 'EU' land = 'NL' ktokd = 'ZDOM' tmpl = 'e10ec770' )
      ( regn = 'EU' land = 'BE' ktokd = 'ZEXP' tmpl = 'ab38ead5' )
      ( regn = 'EU' land = 'ES' ktokd = 'ZEXP' tmpl = 'ab38ead5' )
      ( regn = 'EU' land = 'GB' ktokd = 'ZEXP' tmpl = 'ab38ead5' )
      ( regn = 'EU' land = 'NL' ktokd = 'ZEXP' tmpl = 'ab38ead5' )
      ( regn = 'EU' land = 'BE' ktokd = 'ZPLN' tmpl = '42895e0e' )
      ( regn = 'EU' land = 'ES' ktokd = 'ZPLN' tmpl = '42895e0e' )
      ( regn = 'EU' land = 'GB' ktokd = 'ZPLN' tmpl = '42895e0e' )
      ( regn = 'EU' land = 'NL' ktokd = 'ZPLN' tmpl = '42895e0e' )
      ( regn = 'EU' land = 'BE' ktokd = 'ZSHP' tmpl = '8a74041a' )
      ( regn = 'EU' land = 'ES' ktokd = 'ZSHP' tmpl = '8a74041a' )
      ( regn = 'EU' land = 'GB' ktokd = 'ZSHP' tmpl = '8a74041a' )
      ( regn = 'EU' land = 'NL' ktokd = 'ZSHP' tmpl = '8a74041a' )
      ( regn = 'EX' land = 'US' ktokd = 'YSHP' tmpl = '43156406' )
      ( regn = 'EX' land = 'US' ktokd = 'YVMI' tmpl = '6e6467eb' )
      ( regn = 'EX' land = 'US' ktokd = 'YVSP' tmpl = '6e6467eb' )
      ( regn = 'EX' land = 'US' ktokd = 'YVTO' tmpl = '6e6467eb' )
      ( regn = 'EX' land = 'US' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'EX' land = 'US' ktokd = 'ZPLN' tmpl = '42895e0e' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZBMR' tmpl = '647cd8ca' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZDOC' tmpl = '1f487b03' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZDOD' tmpl = '1f487b03' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZDOF' tmpl = '1f487b03' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZDOM' tmpl = 'fb40b09b' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZEXP' tmpl = 'da47e4b3' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZMPC' tmpl = '42895e0e' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZNOT' tmpl = '84513e29' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZOTC' tmpl = '42895e0e' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZPLN' tmpl = '42895e0e' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZPY1' tmpl = '32831d38' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZREM' tmpl = '06551ad0' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZSHM' tmpl = '67849f38' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZSHP' tmpl = '6c94ea65' )
      ( regn = 'IN' land = 'IN' ktokd = 'ZSUB' tmpl = 'f10a66f5' )
      ( regn = 'IV' land = 'US' ktokd = 'YVMI' tmpl = '6e6467eb' )
      ( regn = 'IV' land = 'US' ktokd = 'YVSP' tmpl = '6e6467eb' )
      ( regn = 'IV' land = 'US' ktokd = 'YVTO' tmpl = '6e6467eb' )
      ( regn = 'IV' land = 'US' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'IV' land = 'US' ktokd = 'ZDOM' tmpl = '6d2ec22f' )
      ( regn = 'IV' land = 'US' ktokd = 'ZEXP' tmpl = 'ab38ead5' )
      ( regn = 'IV' land = 'US' ktokd = 'ZPLN' tmpl = '42895e0e' )
      ( regn = 'IV' land = 'US' ktokd = 'ZSHP' tmpl = '80d23dd8' )
      ( regn = 'KE' land = 'KE' ktokd = 'YDOM' tmpl = '08585a5a' )
      ( regn = 'KE' land = 'KE' ktokd = 'YVTO' tmpl = '6e6467eb' )
      ( regn = 'KE' land = 'KE' ktokd = 'ZEXP' tmpl = 'ab38ead5' )
      ( regn = 'MA' land = 'MA' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'MA' land = 'MA' ktokd = 'ZDOM' tmpl = 'f7e2b95a' )
      ( regn = 'MA' land = 'MA' ktokd = 'ZOTC' tmpl = '9c914100' )
      ( regn = 'MA' land = 'MA' ktokd = 'ZPLN' tmpl = '42895e0e' )
      ( regn = 'UG' land = 'UG' ktokd = 'YSHP' tmpl = '43156406' )
      ( regn = 'UG' land = 'UG' ktokd = 'ZCDP' tmpl = '9c914100' )
      ( regn = 'UG' land = 'UG' ktokd = 'ZDOM' tmpl = 'd7ee33bb' )
      ( regn = 'UG' land = 'UG' ktokd = 'ZEXP' tmpl = 'd7ee33bb' )
      ( regn = 'UG' land = 'UG' ktokd = 'ZOTC' tmpl = '9c914100' )
      ( regn = 'UG' land = 'UG' ktokd = 'ZSHP' tmpl = '8a74041a' )
      ( regn = 'UG' land = 'UG' ktokd = 'ZSUB' tmpl = 'f10a66f5' )
      ( regn = 'ZA' land = 'ZA' ktokd = 'YDOM' tmpl = '08585a5a' )
      ( regn = 'ZA' land = 'ZA' ktokd = 'YINT' tmpl = '08585a5a' )
      ( regn = 'ZA' land = 'ZA' ktokd = 'YTDR' tmpl = '08585a5a' )
      ( regn = 'ZA' land = 'ZA' ktokd = 'ZDOM' tmpl = 'e10ec770' )
      ( regn = 'ZA' land = 'ZA' ktokd = 'ZEXP' tmpl = 'ab38ead5' )
      ( regn = 'ZA' land = 'ZA' ktokd = 'ZPLN' tmpl = '42895e0e' )
    ).

    mt_regn = VALUE tt_regn(
      ( regn = 'AU' text = 'Australia (AU)' tab = 'Australia' )
      ( regn = 'CI' text = 'Cipla INC (US)' tab = 'Cipla INC' )
      ( regn = 'AE' text = 'Dubai (AE)' tab = 'Dubai' )
      ( regn = 'EU' text = 'Europe (GB/BE/ES/NL)' tab = 'Europe' )
      ( regn = 'EX' text = 'Exelan (US)' tab = 'Exelan' )
      ( regn = 'IN' text = 'India (IN)' tab = 'India' )
      ( regn = 'IV' text = 'Invagen (US)' tab = 'Invagen' )
      ( regn = 'KE' text = 'Kenya (KE)' tab = 'Kenya' )
      ( regn = 'MA' text = 'Morocco (MA)' tab = 'Moroccco' )
      ( regn = 'UG' text = 'QCIL (UG)' tab = 'QCIL' )
      ( regn = 'ZA' text = 'SAGA (ZA)' tab = 'SAGA' )
    ).
  ENDMETHOD.

  METHOD resolve.
    load( ).
    READ TABLE mt_combi INTO DATA(ls_cb)
         WITH KEY regn = iv_regn ktokd = iv_ktokd.
    IF sy-subrc = 0.
      rv = ls_cb-tmpl.
    ENDIF.
  ENDMETHOD.

  METHOD land_of.
    load( ).
    READ TABLE mt_combi INTO DATA(ls_cb) WITH KEY regn = iv_regn.
    IF sy-subrc = 0.
      rv = ls_cb-land.
    ENDIF.
  ENDMETHOD.

  METHOD regions.
    load( ).
    rt = mt_regn.
  ENDMETHOD.

  METHOD region_text.
    load( ).
    READ TABLE mt_regn INTO DATA(ls_rg) WITH KEY regn = iv_regn.
    IF sy-subrc = 0.
      rv = ls_rg-text.
    ENDIF.
  ENDMETHOD.

  METHOD region_hints.
    load( ).
    READ TABLE mt_regn INTO DATA(ls_rg) WITH KEY regn = iv_regn.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    DATA: lv_name TYPE string,
          lv_rest TYPE string.
    SPLIT ls_rg-text AT '(' INTO lv_name lv_rest.
    DATA(lv_h1) = lcl_util=>squash( lv_name ).
    DATA(lv_h2) = lcl_util=>squash( ls_rg-tab ).
    IF lv_h1 IS NOT INITIAL.
      APPEND lv_h1 TO rt.
    ENDIF.
    IF lv_h2 IS NOT INITIAL AND lv_h2 <> lv_h1.
      APPEND lv_h2 TO rt.
    ENDIF.
  ENDMETHOD.

  METHOD cols.
    load( ).
    LOOP AT mt_col INTO DATA(ls_col) WHERE tmpl = iv_tmpl.
      APPEND ls_col TO rt.
    ENDLOOP.
    SORT rt BY col.
  ENDMETHOD.


  METHOD groups.
    load( ).
    LOOP AT mt_combi INTO DATA(ls_cb) WHERE regn = iv_regn.
      READ TABLE rt TRANSPORTING NO FIELDS WITH KEY table_line = ls_cb-ktokd.
      IF sy-subrc <> 0.
        APPEND ls_cb-ktokd TO rt.
      ENDIF.
    ENDLOOP.
    SORT rt.
  ENDMETHOD.

  METHOD map_1.
    rt = VALUE tt_col(
    "  06551ad0 - 64 columns - IN/ZREM
      ( tmpl = '06551ad0' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 2   hdr = 'Ref Customer Code  as sample' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '06551ad0' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 8   hdr = 'Number of contact person' node = 'P' fld = 'PARNR' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 9   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 10  hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 11  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 12  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 13  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 14  hdr = 'aLWAYS x' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 15  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '06551ad0' col = 16  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 17  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 18  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 19  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 20  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 21  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 22  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 23  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 24  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 25  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 26  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 27  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 28  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 29  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 30  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 31  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 32  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 33  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 34  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '06551ad0' col = 35  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 36  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 37  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 38  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 39  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 40  hdr = 'Exch. Rate Type M' node = 'S' fld = 'KURST' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 41  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 42  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 43  hdr = 'Price List' node = 'S' fld = 'PLTYP' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 44  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 45  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 46  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 47  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 48  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 49  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '06551ad0' col = 50  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 51  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 52  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 53  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 54  hdr = 'JOIG IN:Central GST - OP' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 55  hdr = 'JTC1 IN: 206C(1H) Goods' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 56  hdr = 'JTX1 Tax Jurisdict.Code d' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 57  hdr = 'JTX2 Tax Jurisdict.Code d' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 58  hdr = 'JTX3 Tax Jurisdict.Code d' node = 'T' fld = 'JTX3' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 59  hdr = 'JTX4 Tax Jurisdict.Code d' node = 'T' fld = 'JTX4' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 60  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 61  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 62  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 63  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '06551ad0' col = 64  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
    "  08585a5a - 83 columns - KE/YDOM, ZA/YDOM, ZA/YINT, ZA/YTDR
      ( tmpl = '08585a5a' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 2   hdr = 'Customer number' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '08585a5a' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 8   hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 9   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '08585a5a' col = 10  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 11  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 12  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 13  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 14  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 15  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 16  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 17  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 18  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 19  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 20  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 21  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 22  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 23  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 24  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 25  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '08585a5a' col = 26  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 27  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 28  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 29  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 30  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 31  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '08585a5a' col = 32  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '08585a5a' col = 33  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 34  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 35  hdr = 'VAT Registration Number' node = 'C' fld = 'STCEG' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 36  hdr = 'Tax Number 5' node = 'C' fld = 'STCD5' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 37  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 38  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = '08585a5a' col = 39  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 40  hdr = 'Previous Master Record Number' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '08585a5a' col = 41  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 42  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 43  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 44  hdr = 'Memo' node = 'B' fld = 'KVERM' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 45  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 46  hdr = 'Order probability of the item' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 47  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 48  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 49  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 50  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 51  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 52  hdr = 'Exchange Rate Type' node = 'S' fld = 'KURST' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 53  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 54  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 55  hdr = 'Price list type' node = 'S' fld = 'PLTYP' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 56  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 57  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 58  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 59  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 60  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 61  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '08585a5a' col = 62  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 63  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 64  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 65  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 66  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 67  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 68  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 69  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 70  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 71  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 72  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 73  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 74  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '08585a5a' col = 75  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 76  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 77  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '08585a5a' col = 78  hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '08585a5a' col = 79  hdr = 'Destination of Booking' node = 'Z' fld = 'DST_BOOKING' fmt = '' cnv = '' )
      ( tmpl = '08585a5a' col = 80  hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '08585a5a' col = 81  hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '08585a5a' col = 82  hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '08585a5a' col = 83  hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
    "  1f487b03 - 136 columns - IN/ZDOC, IN/ZDOD, IN/ZDOF
      ( tmpl = '1f487b03' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 2   hdr = 'New Customer Code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '1f487b03' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 9   hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 10  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 11  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 12  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 13  hdr = 'ALWAYS X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '1f487b03' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 25  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 26  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 27  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 28  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 29  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 30  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 31  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 32  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 33  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '1f487b03' col = 34  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 35  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 36  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 37  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 38  hdr = 'Attribute 1' node = 'C' fld = 'KATR1' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 39  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 40  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 41  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '1f487b03' col = 42  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '1f487b03' col = 43  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 44  hdr = 'Tax Number 3 ( GST Number)' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 45  hdr = 'Permanent Account Number' node = 'C' fld = 'J_1IPANNO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 46  hdr = 'GST TDS Registration' node = 'C' fld = 'GST_TDS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 47  hdr = 'Aadhaar Number' node = 'I' fld = 'X90003' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 48  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = '1f487b03' col = 49  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 50  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '1f487b03' col = 51  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 52  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 53  hdr = 'Previous Master Record Number' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '1f487b03' col = 54  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 55  hdr = 'Tolerance group for the business partner/G/L account' node = 'B' fld = 'TOGRU' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 56  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 57  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 58  hdr = 'Block Key for Payment' node = 'B' fld = 'ZAHLS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 59  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 60  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 61  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 62  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 63  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 64  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 65  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 66  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 67  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 68  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 69  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 70  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 71  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 72  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '1f487b03' col = 73  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 74  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 75  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 76  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 77  hdr = 'JOIG IN:Central GST - OP' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 78  hdr = 'JTC1 IN: 206C(1H) Goods' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 79  hdr = 'JTX1 Tax Jurisdict.Code d' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 80  hdr = 'JTX2 Tax Jurisdict.Code d' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 81  hdr = 'JTX3 Tax Jurisdict.Code d' node = 'T' fld = 'JTX3' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 82  hdr = 'JTX4 Tax Jurisdict.Code d' node = 'T' fld = 'JTX4' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 83  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 84  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 85  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 86  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 87  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 88  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 89  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 90  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '1f487b03' col = 91  hdr = '20B. Lic. No' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 92  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 93  hdr = '21B. Lic. No' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 94  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 95  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 96  hdr = 'Food Lic' node = 'Z' fld = 'FOODSLICENSE' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 97  hdr = 'Food Lic Valid Date' node = 'Z' fld = 'FL_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 98  hdr = 'Sch. X Wh.Sale Lic No' node = 'Z' fld = 'SCHXNO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 99  hdr = 'Schedule-X Wh.Sale Lic. Exp. Date' node = 'Z' fld = 'SCHX_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 100 hdr = 'Sch. X Retail Lic No' node = 'Z' fld = 'SCHXRNO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 101 hdr = 'Sch. X Retail Lic Exp. Date' node = 'Z' fld = 'SCHXR_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 102 hdr = 'Retails Lic No (20 and 21 )' node = 'Z' fld = 'RETAIL_LIC_NO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 103 hdr = 'SC_EXEMPT' node = 'Z' fld = 'SC_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 104 hdr = 'Retails Lic Exp date' node = 'Z' fld = 'RETAIL_EXP' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 105 hdr = 'Mfg License (Gen) Number' node = 'Z' fld = 'MFGLIC1NO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 106 hdr = 'Mfg License (Nar) Number' node = 'Z' fld = 'MFGLIC2NO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 107 hdr = 'Mfg License (CC) Number' node = 'Z' fld = 'MFGLIC3NO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 108 hdr = 'Bank Guarantee(Y/N)' node = 'Z' fld = 'BGYN' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 109 hdr = 'Bank Guarantee No' node = 'Z' fld = 'BG_NO' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 110 hdr = 'BG Amount' node = 'Z' fld = 'BG_AMT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 111 hdr = 'SD Document Currency' node = 'Z' fld = 'CURRENCY' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 112 hdr = 'BG Issue Date' node = 'Z' fld = 'BG_ISS_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 113 hdr = 'BG Expiry Date' node = 'Z' fld = 'BG_EXP_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 114 hdr = 'BG Issuing Bank' node = 'Z' fld = 'BG_ISS_BANK' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 115 hdr = 'Agreement Expiry Date' node = 'Z' fld = 'AGGR_EXPDT' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 116 hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 117 hdr = 'Customer group' node = 'Z' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 118 hdr = 'AIOCD Code' node = 'Z' fld = 'AIOCD_CODE' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 119 hdr = 'Customer Bank Name' node = 'Z' fld = 'CUST_BNK_NAME' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 120 hdr = 'Destination of Booking' node = 'Z' fld = 'DST_BOOKING' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 121 hdr = 'Route Code' node = 'Z' fld = 'ZTROUT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 122 hdr = 'Extension' node = 'Z' fld = 'EXTENSION' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 123 hdr = 'Route' node = 'Z' fld = 'ZCROUT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 124 hdr = 'GLN URI Format' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 125 hdr = 'DUNS_Number' node = 'Z' fld = 'DUNS_NUMBER' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 126 hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 127 hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 128 hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 129 hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 130 hdr = 'Import_License/MIA' node = 'Z' fld = 'ZIMP_LIC_MIA' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 131 hdr = 'IMPL/MIA_From_Date' node = 'Z' fld = 'ZIMP_FROMDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 132 hdr = 'IMPL/MIA_Valid_Date' node = 'Z' fld = 'ZIMP_VALIDDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '1f487b03' col = 133 hdr = 'Check Digit' node = 'Z' fld = 'CHECK_DIGIT' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 134 hdr = 'Global Company Prefix' node = 'Z' fld = 'GLOBAL_COM' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 135 hdr = 'Backorder Days' node = 'Z' fld = 'BO_DAYS' fmt = '' cnv = '' )
      ( tmpl = '1f487b03' col = 136 hdr = 'Location Number' node = 'Z' fld = 'LOCATION_NUMBER' fmt = '' cnv = '' )
    "  28573fa5 - 49 columns - */ZDOM
      ( tmpl = 'EXTN' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 2   hdr = 'Customer Account Number' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'EXTN' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 9   hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 10  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 11  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 12  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 13  hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 14  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 15  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 16  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 17  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 18  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 19  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 20  hdr = 'Pricing procedure assigned to this custome' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 21  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 22  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 23  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 24  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 25  hdr = 'Maximum Number of Partial Deliveries Allow' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = 'EXTN' col = 26  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 27  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 28  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 29  hdr = 'Tax classification for customer' node = 'T' fld = '#2' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 30  hdr = 'Tax classification for customer' node = 'T' fld = '#3' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 31  hdr = 'Tax classification for customer' node = 'T' fld = '#4' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 32  hdr = 'Tax classification for customer' node = 'T' fld = '#5' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 33  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 34  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 35  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 36  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 37  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 38  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 39  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 40  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = 'EXTN' col = 41  hdr = '20B. Lic. No' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 42  hdr = '21B. Lic. No' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 43  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'EXTN' col = 44  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = 'EXTN' col = 45  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 46  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 47  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 48  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = 'EXTN' col = 49  hdr = 'Exchange Rate Type' node = 'S' fld = 'KURST' fmt = '' cnv = '' )
    "  32831d38 - 88 columns - IN/ZPY1
      ( tmpl = '32831d38' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 2   hdr = 'Ref Customer Code  as sample' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '32831d38' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 9   hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 10  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 11  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 12  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 13  hdr = 'aLWAYS x' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '32831d38' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 25  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 26  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 27  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 28  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 29  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 30  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 31  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 32  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 33  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '32831d38' col = 34  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 35  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 36  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 37  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 38  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '32831d38' col = 39  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '32831d38' col = 40  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 41  hdr = 'Tax Number 3 ( GST Number)' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 42  hdr = 'Permanent Account Number' node = 'C' fld = 'J_1IPANNO' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 43  hdr = 'GST TDS Registration' node = 'C' fld = 'GST_TDS' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 44  hdr = 'Aadhaar Number' node = 'I' fld = 'X90003' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 45  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = '32831d38' col = 46  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 47  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '32831d38' col = 48  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 49  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 50  hdr = 'Previous Master Record Number' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '32831d38' col = 51  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 52  hdr = 'Tolerance group for the business partner/G/L account' node = 'B' fld = 'TOGRU' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 53  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 54  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 55  hdr = 'Block Key for Payment' node = 'B' fld = 'ZAHLS' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 56  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
    ).
  ENDMETHOD.

  METHOD map_2.
    rt = VALUE tt_col(
      ( tmpl = '32831d38' col = 57  hdr = 'Order probab.' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 58  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 59  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 60  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 61  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 62  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 63  hdr = 'Exch. Rate Type M' node = 'S' fld = 'KURST' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 64  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 65  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 66  hdr = 'Price List' node = 'S' fld = 'PLTYP' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 67  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 68  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 69  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 70  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 71  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 72  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '32831d38' col = 73  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 74  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 75  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 76  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 77  hdr = 'JOIG IN:Central GST - OP' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 78  hdr = 'JTC1 IN: 206C(1H) Goods' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 79  hdr = 'JTX1 Tax Jurisdict.Code d' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 80  hdr = 'JTX2 Tax Jurisdict.Code d' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 81  hdr = 'JTX3 Tax Jurisdict.Code d' node = 'T' fld = 'JTX3' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 82  hdr = 'JTX4 Tax Jurisdict.Code d' node = 'T' fld = 'JTX4' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 83  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 84  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 85  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 86  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 87  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '32831d38' col = 88  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
    "  42895e0e - 139 columns - AU/ZPLN, BE/ZPLN, ES/ZPLN, GB/ZPLN, IN/ZMPC, IN/ZOTC, IN/ZPLN, MA/ZPLN, NL/ZPLN, US/ZPLN, ZA/ZPLN
      ( tmpl = '42895e0e' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 2   hdr = 'Ref Customer Code  as sample' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '42895e0e' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 9   hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 10  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 11  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 12  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 13  hdr = 'aLWAYS x' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '42895e0e' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 25  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 26  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 27  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 28  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 29  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 30  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 31  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 32  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 33  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '42895e0e' col = 34  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 35  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 36  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 37  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 38  hdr = 'Attribute 1' node = 'C' fld = 'KATR1' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 39  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 40  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 41  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '42895e0e' col = 42  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '42895e0e' col = 43  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 44  hdr = 'Tax Number 3 ( GST Number)' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 45  hdr = 'Permanent Account Number' node = 'C' fld = 'J_1IPANNO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 46  hdr = 'GST TDS Registration' node = 'C' fld = 'GST_TDS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 47  hdr = 'Aadhaar Number' node = 'I' fld = 'X90003' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 48  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = '42895e0e' col = 49  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 50  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '42895e0e' col = 51  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 52  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 53  hdr = 'Previous Master Record Number' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '42895e0e' col = 54  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 55  hdr = 'Tolerance group for the business partner/G/L account' node = 'B' fld = 'TOGRU' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 56  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 57  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 58  hdr = 'Block Key for Payment' node = 'B' fld = 'ZAHLS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 59  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 60  hdr = 'Order probab.' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 61  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 62  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 63  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 64  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 65  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 66  hdr = 'Exch. Rate Type M' node = 'S' fld = 'KURST' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 67  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 68  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 69  hdr = 'Price List' node = 'S' fld = 'PLTYP' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 70  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 71  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 72  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 73  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 74  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 75  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '42895e0e' col = 76  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 77  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 78  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 79  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 80  hdr = 'JOIG IN:Central GST - OP' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 81  hdr = 'JTC1 IN: 206C(1H) Goods' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 82  hdr = 'JTX1 Tax Jurisdict.Code d' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 83  hdr = 'JTX2 Tax Jurisdict.Code d' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 84  hdr = 'JTX3 Tax Jurisdict.Code d' node = 'T' fld = 'JTX3' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 85  hdr = 'JTX4 Tax Jurisdict.Code d' node = 'T' fld = 'JTX4' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 86  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 87  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 88  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 89  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 90  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 91  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 92  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 93  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '42895e0e' col = 94  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 95  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 96  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 97  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 98  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 99  hdr = 'Food Lic' node = 'Z' fld = 'FOODSLICENSE' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 100 hdr = 'Food Lic Valid Date' node = 'Z' fld = 'FL_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 101 hdr = 'Sch. X Wh.Sale Lic No' node = 'Z' fld = 'SCHXNO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 102 hdr = 'Schedule-X Wh.Sale Lic. Exp. Date' node = 'Z' fld = 'SCHX_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 103 hdr = 'Sch. X Retail Lic No' node = 'Z' fld = 'SCHXRNO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 104 hdr = 'Sch. X Retail Lic Exp. Date' node = 'Z' fld = 'SCHXR_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 105 hdr = 'Retails Lic No (20 and 21 )' node = 'Z' fld = 'RETAIL_LIC_NO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 106 hdr = 'SC_EXEMPT' node = 'Z' fld = 'SC_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 107 hdr = 'Retails Lic Exp date' node = 'Z' fld = 'RETAIL_EXP' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 108 hdr = 'Mfg License (Gen) Number' node = 'Z' fld = 'MFGLIC1NO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 109 hdr = 'Mfg License (Nar) Number' node = 'Z' fld = 'MFGLIC2NO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 110 hdr = 'Mfg License (CC) Number' node = 'Z' fld = 'MFGLIC3NO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 111 hdr = 'Bank Guarantee(Y/N)' node = 'Z' fld = 'BGYN' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 112 hdr = 'Bank Guarantee No' node = 'Z' fld = 'BG_NO' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 113 hdr = 'BG Amount' node = 'Z' fld = 'BG_AMT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 114 hdr = 'SD Document Currency' node = 'Z' fld = 'CURRENCY' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 115 hdr = 'BG Issue Date' node = 'Z' fld = 'BG_ISS_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 116 hdr = 'BG Expiry Date' node = 'Z' fld = 'BG_EXP_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 117 hdr = 'BG Issuing Bank' node = 'Z' fld = 'BG_ISS_BANK' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 118 hdr = 'Agreement Expiry Date' node = 'Z' fld = 'AGGR_EXPDT' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 119 hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 120 hdr = 'Customer group' node = 'Z' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 121 hdr = 'AIOCD Code' node = 'Z' fld = 'AIOCD_CODE' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 122 hdr = 'Customer Bank Name' node = 'Z' fld = 'CUST_BNK_NAME' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 123 hdr = 'Destination of Booking' node = 'Z' fld = 'DST_BOOKING' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 124 hdr = 'Route Code' node = 'Z' fld = 'ZTROUT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 125 hdr = 'Extension' node = 'Z' fld = 'EXTENSION' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 126 hdr = 'Route' node = 'Z' fld = 'ZCROUT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 127 hdr = 'GLN URI Format' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 128 hdr = 'DUNS_Number' node = 'Z' fld = 'DUNS_NUMBER' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 129 hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 130 hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 131 hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 132 hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 133 hdr = 'Import_License/MIA' node = 'Z' fld = 'ZIMP_LIC_MIA' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 134 hdr = 'IMPL/MIA_From_Date' node = 'Z' fld = 'ZIMP_FROMDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 135 hdr = 'IMPL/MIA_Valid_Date' node = 'Z' fld = 'ZIMP_VALIDDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '42895e0e' col = 136 hdr = 'Check Digit' node = 'Z' fld = 'CHECK_DIGIT' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 137 hdr = 'Global Company Prefix' node = 'Z' fld = 'GLOBAL_COM' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 138 hdr = 'Backorder Days' node = 'Z' fld = 'BO_DAYS' fmt = '' cnv = '' )
      ( tmpl = '42895e0e' col = 139 hdr = 'Location Number' node = 'Z' fld = 'LOCATION_NUMBER' fmt = '' cnv = '' )
    "  43156406 - 63 columns - BE/YSHP, ES/YSHP, GB/YSHP, NL/YSHP, UG/YSHP, US/YSHP
      ( tmpl = '43156406' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 2   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 3   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 4   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 5   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 6   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 7   hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 8   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '43156406' col = 9   hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 10  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 11  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 12  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 13  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 14  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 15  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 16  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 17  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 18  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 19  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 20  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 21  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 22  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 23  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 24  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 25  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 26  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '43156406' col = 27  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 28  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 29  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 30  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 31  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 32  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 33  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 34  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 35  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 36  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 37  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 38  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 39  hdr = 'ABC class' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 40  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 41  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 42  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 43  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 44  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 45  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '43156406' col = 46  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 47  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 48  hdr = 'Customer Account Assignment Group' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 49  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 50  hdr = 'Tax classification for customer' node = 'T' fld = '#2' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 51  hdr = 'Tax classification for customer' node = 'T' fld = '#3' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 52  hdr = 'Tax classification for customer' node = 'T' fld = '#4' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 53  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 54  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 55  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 56  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 57  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 58  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 59  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 60  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '43156406' col = 61  hdr = '20B. Lic. No' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 62  hdr = '21B. Lic. No' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '43156406' col = 63  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
    "  4387ad5a - 76 columns - US/YVSP
      ( tmpl = '4387ad5a' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 2   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 3   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 4   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 5   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 6   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 7   hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 8   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '4387ad5a' col = 9   hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 10  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 11  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 12  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 13  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 14  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 15  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 16  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 17  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 18  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 19  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 20  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 21  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 22  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 23  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 24  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 25  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '4387ad5a' col = 26  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 27  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 28  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 29  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 30  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 31  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 32  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 33  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 34  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = '4387ad5a' col = 35  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 36  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '4387ad5a' col = 37  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 38  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 39  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 40  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 41  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 42  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 43  hdr = 'Order probability of the item' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 44  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 45  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 46  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 47  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 48  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 49  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 50  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 51  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 52  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 53  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 54  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 55  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '4387ad5a' col = 56  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 57  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 58  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 59  hdr = 'Customer Account Assignment Group' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 60  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 61  hdr = 'Tax classification for customer' node = 'T' fld = '#2' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 62  hdr = 'Tax classification for customer' node = 'T' fld = '#3' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 63  hdr = 'Tax classification for customer' node = 'T' fld = '#4' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 64  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 65  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 66  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 67  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 68  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 69  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 70  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 71  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '4387ad5a' col = 72  hdr = '20B. Lic. No' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 73  hdr = '21B. Lic. No' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 74  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '4387ad5a' col = 75  hdr = 'Lock Box' node = 'B' fld = 'LOCKB' fmt = '' cnv = '' )
      ( tmpl = '4387ad5a' col = 76  hdr = 'GLN' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
    "  647cd8ca - 24 columns - IN/ZBMR
      ( tmpl = '647cd8ca' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 2   hdr = 'Customer Code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '647cd8ca' col = 3   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 4   hdr = 'aLWAYS x' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 5   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '647cd8ca' col = 6   hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 7   hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 8   hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 9   hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 10  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 11  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 12  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 13  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 14  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 15  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 16  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 17  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 18  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 19  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 20  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 21  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 22  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 23  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '647cd8ca' col = 24  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
    "  67849f38 - 108 columns - IN/ZSHM
      ( tmpl = '67849f38' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 2   hdr = 'Customer Account Number' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '67849f38' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 9   hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 10  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 11  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 12  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 13  hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '67849f38' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 25  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 26  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 27  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 28  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 29  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 30  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 31  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 32  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '67849f38' col = 33  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 34  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 35  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 36  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 37  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 38  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 39  hdr = 'Permanent Account Number' node = 'C' fld = 'J_1IPANNO' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 40  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 41  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 42  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 43  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 44  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 45  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 46  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 47  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '67849f38' col = 48  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 49  hdr = 'Tax classification for customer' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 50  hdr = 'Tax classification for customer' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 51  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 52  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 53  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX3' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 54  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX4' fmt = '' cnv = '' )
    ).
  ENDMETHOD.

  METHOD map_3.
    rt = VALUE tt_col(
      ( tmpl = '67849f38' col = 55  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 56  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 57  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 58  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 59  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 60  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 61  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 62  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '67849f38' col = 63  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 64  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 65  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 66  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 67  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 68  hdr = 'Food Lic' node = 'Z' fld = 'FOODSLICENSE' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 69  hdr = 'Food Lic Valid Date' node = 'Z' fld = 'FL_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 70  hdr = 'Sch. X Wh.Sale Lic No' node = 'Z' fld = 'SCHXNO' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 71  hdr = 'Schedule-X Wh.Sale Lic. Exp. Date' node = 'Z' fld = 'SCHX_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 72  hdr = 'Sch. X Retail Lic No' node = 'Z' fld = 'SCHXRNO' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 73  hdr = 'Sch. X Retail Lic Exp. Date' node = 'Z' fld = 'SCHXR_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 74  hdr = 'Retails Lic No (20 and 21 )' node = 'Z' fld = 'RETAIL_LIC_NO' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 75  hdr = 'SC_EXEMPT' node = 'Z' fld = 'SC_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 76  hdr = 'Retails Lic Exp date' node = 'Z' fld = 'RETAIL_EXP' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 77  hdr = 'Mfg License (Gen) Number' node = 'Z' fld = 'MFGLIC1NO' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 78  hdr = 'Mfg License (Nar) Number' node = 'Z' fld = 'MFGLIC2NO' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 79  hdr = 'Mfg License (CC) Number' node = 'Z' fld = 'MFGLIC3NO' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 80  hdr = 'Bank Guarantee(Y/N)' node = 'Z' fld = 'BGYN' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 81  hdr = 'Bank Guarantee No' node = 'Z' fld = 'BG_NO' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 82  hdr = 'BG Amount' node = 'Z' fld = 'BG_AMT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 83  hdr = 'SD Document Currency' node = 'Z' fld = 'CURRENCY' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 84  hdr = 'BG Issue Date' node = 'Z' fld = 'BG_ISS_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 85  hdr = 'BG Expiry Date' node = 'Z' fld = 'BG_EXP_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 86  hdr = 'BG Issuing Bank' node = 'Z' fld = 'BG_ISS_BANK' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 87  hdr = 'Agreement Expiry Date' node = 'Z' fld = 'AGGR_EXPDT' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 88  hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 89  hdr = 'Customer group' node = 'Z' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 90  hdr = 'AIOCD Code' node = 'Z' fld = 'AIOCD_CODE' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 91  hdr = 'Customer Bank Name' node = 'Z' fld = 'CUST_BNK_NAME' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 92  hdr = 'Destination of Booking' node = 'Z' fld = 'DST_BOOKING' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 93  hdr = 'Route Code' node = 'Z' fld = 'ZTROUT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 94  hdr = 'Extension' node = 'Z' fld = 'EXTENSION' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 95  hdr = 'Route' node = 'Z' fld = 'ZCROUT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 96  hdr = 'GLN URI Format' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 97  hdr = 'DUNS_Number' node = 'Z' fld = 'DUNS_NUMBER' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 98  hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 99  hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 100 hdr = 'Import_License/MIA' node = 'Z' fld = 'ZIMP_LIC_MIA' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 101 hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 102 hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 103 hdr = 'IMPL/MIA_From_Date' node = 'Z' fld = 'ZIMP_FROMDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 104 hdr = 'IMPL/MIA_Valid_Date' node = 'Z' fld = 'ZIMP_VALIDDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '67849f38' col = 105 hdr = 'Check Digit' node = 'Z' fld = 'CHECK_DIGIT' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 106 hdr = 'Global Company Prefix' node = 'Z' fld = 'GLOBAL_COM' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 107 hdr = 'Backorder Days' node = 'Z' fld = 'BO_DAYS' fmt = '' cnv = '' )
      ( tmpl = '67849f38' col = 108 hdr = 'Location Number' node = 'Z' fld = 'LOCATION_NUMBER' fmt = '' cnv = '' )
    "  6c94ea65 - 77 columns - IN/ZSHP
      ( tmpl = '6c94ea65' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 2   hdr = 'Customer code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '6c94ea65' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 9   hdr = 'Ref Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 10  hdr = 'Ref Sales Organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 11  hdr = 'Ref Distribution Channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 12  hdr = 'Ref Division' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 13  hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '6c94ea65' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 25  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 26  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 27  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 28  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 29  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 30  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 31  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 32  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '6c94ea65' col = 33  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 34  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 35  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 36  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 37  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 38  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 39  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '6c94ea65' col = 40  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '6c94ea65' col = 41  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 42  hdr = 'Tax Number 2' node = 'C' fld = 'STCD2' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 43  hdr = 'Tax Number 1' node = 'C' fld = 'STCD1' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 44  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 45  hdr = 'VAT Registration Number' node = 'C' fld = 'STCEG' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 46  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 47  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 48  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 49  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 50  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 51  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 52  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 53  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 54  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 55  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 56  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 57  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '6c94ea65' col = 58  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 59  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 60  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 61  hdr = 'Tax classification for customer' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 62  hdr = 'Tax classification for customer' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 63  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 64  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 65  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX3' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 66  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 67  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 68  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 69  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 70  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 71  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 72  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 73  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 74  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 75  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 76  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '6c94ea65' col = 77  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
    "  6d2ec22f - 132 columns - US/ZDOM
      ( tmpl = '6d2ec22f' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 2   hdr = 'Customer Code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '6d2ec22f' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 9   hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 10  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 11  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 12  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 13  hdr = 'aLWAYS x' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '6d2ec22f' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 25  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 26  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 27  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 28  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 29  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 30  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 31  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 32  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 33  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '6d2ec22f' col = 34  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 35  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 36  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 37  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 38  hdr = 'Attribute 1' node = 'C' fld = 'KATR1' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 39  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 40  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 41  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '6d2ec22f' col = 42  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '6d2ec22f' col = 43  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 44  hdr = 'GST TDS Registration' node = 'C' fld = 'GST_TDS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 45  hdr = 'Aadhaar Number' node = 'I' fld = 'X90003' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 46  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = '6d2ec22f' col = 47  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 48  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '6d2ec22f' col = 49  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 50  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 51  hdr = 'Previous Master Record Number' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '6d2ec22f' col = 52  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 53  hdr = 'Tolerance group for the business partner/G/L account' node = 'B' fld = 'TOGRU' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 54  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 55  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 56  hdr = 'Block Key for Payment' node = 'B' fld = 'ZAHLS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 57  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 58  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 59  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 60  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 61  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 62  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 63  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 64  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 65  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 66  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 67  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 68  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 69  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 70  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '6d2ec22f' col = 71  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 72  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 73  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 74  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 75  hdr = 'JOIG IN:Central GST - OP' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 76  hdr = 'JTC1 IN: 206C(1H) Goods' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 77  hdr = 'JTX1 Tax Jurisdict.Code d' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 78  hdr = 'JTX2 Tax Jurisdict.Code d' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 79  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 80  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 81  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 82  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 83  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 84  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 85  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 86  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '6d2ec22f' col = 87  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 88  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 89  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 90  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 91  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 92  hdr = 'Food Lic' node = 'Z' fld = 'FOODSLICENSE' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 93  hdr = 'Food Lic Valid Date' node = 'Z' fld = 'FL_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 94  hdr = 'Sch. X Wh.Sale Lic No' node = 'Z' fld = 'SCHXNO' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 95  hdr = 'Schedule-X Wh.Sale Lic. Exp. Date' node = 'Z' fld = 'SCHX_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 96  hdr = 'Sch. X Retail Lic No' node = 'Z' fld = 'SCHXRNO' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 97  hdr = 'Sch. X Retail Lic Exp. Date' node = 'Z' fld = 'SCHXR_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 98  hdr = 'Retails Lic No (20 and 21 )' node = 'Z' fld = 'RETAIL_LIC_NO' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 99  hdr = 'SC_EXEMPT' node = 'Z' fld = 'SC_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 100 hdr = 'Retails Lic Exp date' node = 'Z' fld = 'RETAIL_EXP' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 101 hdr = 'Mfg License (Gen) Number' node = 'Z' fld = 'MFGLIC1NO' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 102 hdr = 'Mfg License (Nar) Number' node = 'Z' fld = 'MFGLIC2NO' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 103 hdr = 'Mfg License (CC) Number' node = 'Z' fld = 'MFGLIC3NO' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 104 hdr = 'Bank Guarantee(Y/N)' node = 'Z' fld = 'BGYN' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 105 hdr = 'Bank Guarantee No' node = 'Z' fld = 'BG_NO' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 106 hdr = 'BG Amount' node = 'Z' fld = 'BG_AMT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 107 hdr = 'SD Document Currency' node = 'Z' fld = 'CURRENCY' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 108 hdr = 'BG Issue Date' node = 'Z' fld = 'BG_ISS_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 109 hdr = 'BG Expiry Date' node = 'Z' fld = 'BG_EXP_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 110 hdr = 'BG Issuing Bank' node = 'Z' fld = 'BG_ISS_BANK' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 111 hdr = 'Agreement Expiry Date' node = 'Z' fld = 'AGGR_EXPDT' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 112 hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 113 hdr = 'Customer group' node = 'Z' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 114 hdr = 'AIOCD Code' node = 'Z' fld = 'AIOCD_CODE' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 115 hdr = 'Customer Bank Name' node = 'Z' fld = 'CUST_BNK_NAME' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 116 hdr = 'Destination of Booking' node = 'Z' fld = 'DST_BOOKING' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 117 hdr = 'Route Code' node = 'Z' fld = 'ZTROUT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 118 hdr = 'Extension' node = 'Z' fld = 'EXTENSION' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 119 hdr = 'Route' node = 'Z' fld = 'ZCROUT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 120 hdr = 'GLN URI Format' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 121 hdr = 'DUNS_Number' node = 'Z' fld = 'DUNS_NUMBER' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 122 hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 123 hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 124 hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 125 hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 126 hdr = 'Import_License/MIA' node = 'Z' fld = 'ZIMP_LIC_MIA' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 127 hdr = 'IMPL/MIA_From_Date' node = 'Z' fld = 'ZIMP_FROMDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 128 hdr = 'IMPL/MIA_Valid_Date' node = 'Z' fld = 'ZIMP_VALIDDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '6d2ec22f' col = 129 hdr = 'Check Digit' node = 'Z' fld = 'CHECK_DIGIT' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 130 hdr = 'Global Company Prefix' node = 'Z' fld = 'GLOBAL_COM' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 131 hdr = 'Backorder Days' node = 'Z' fld = 'BO_DAYS' fmt = '' cnv = '' )
      ( tmpl = '6d2ec22f' col = 132 hdr = 'Location Number' node = 'Z' fld = 'LOCATION_NUMBER' fmt = '' cnv = '' )
    "  6e6467eb - 75 columns - KE/YVTO, US/YVMI, US/YVSP, US/YVTO
      ( tmpl = '6e6467eb' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 2   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 3   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 4   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 5   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 6   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 7   hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 8   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '6e6467eb' col = 9   hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 10  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 11  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 12  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 13  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 14  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 15  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 16  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 17  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 18  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 19  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 20  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 21  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 22  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 23  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 24  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 25  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '6e6467eb' col = 26  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 27  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 28  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 29  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 30  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 31  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 32  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 33  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 34  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = '6e6467eb' col = 35  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 36  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '6e6467eb' col = 37  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 38  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 39  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 40  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 41  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 42  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 43  hdr = 'Order probability of the item' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 44  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 45  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 46  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 47  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 48  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 49  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 50  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 51  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 52  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 53  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 54  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 55  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '6e6467eb' col = 56  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 57  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 58  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 59  hdr = 'Customer Account Assignment Group' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 60  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 61  hdr = 'Tax classification for customer' node = 'T' fld = '#2' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 62  hdr = 'Tax classification for customer' node = 'T' fld = '#3' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 63  hdr = 'Tax classification for customer' node = 'T' fld = '#4' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 64  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 65  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 66  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 67  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 68  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 69  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 70  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 71  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '6e6467eb' col = 72  hdr = '20B. Lic. No' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 73  hdr = '21B. Lic. No' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '6e6467eb' col = 74  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '6e6467eb' col = 75  hdr = 'Lock Box' node = 'B' fld = 'LOCKB' fmt = '' cnv = '' )
    "  80d23dd8 - 76 columns - AE/ZSHP, US/ZSHP
      ( tmpl = '80d23dd8' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 2   hdr = 'Customer code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '80d23dd8' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 9   hdr = 'Ref Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 10  hdr = 'Ref Sales Organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 11  hdr = 'Ref Distribution Channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 12  hdr = 'Ref Division' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 13  hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '80d23dd8' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 25  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 26  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 27  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 28  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 29  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 30  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 31  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 32  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '80d23dd8' col = 33  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 34  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 35  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 36  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 37  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 38  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 39  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '80d23dd8' col = 40  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '80d23dd8' col = 41  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 42  hdr = 'Tax Number 2' node = 'C' fld = 'STCD2' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 43  hdr = 'Tax Number 1' node = 'C' fld = 'STCD1' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 44  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 45  hdr = 'VAT Registration Number' node = 'C' fld = 'STCEG' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 46  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 47  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 48  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 49  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 50  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 51  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
    ).
  ENDMETHOD.

  METHOD map_4.
    rt = VALUE tt_col(
      ( tmpl = '80d23dd8' col = 52  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 53  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 54  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 55  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 56  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 57  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '80d23dd8' col = 58  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 59  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 60  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 61  hdr = 'Tax classification for customer' node = 'T' fld = 'MWST' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 62  hdr = 'UTX2' node = 'T' fld = 'UTX2' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 63  hdr = 'UTX3' node = 'T' fld = 'UTX3' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 64  hdr = 'UTXJ' node = 'T' fld = 'UTXJ' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 65  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 66  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 67  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 68  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 69  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 70  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 71  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 72  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 73  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 74  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 75  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '80d23dd8' col = 76  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
    "  84513e29 - 38 columns - IN/ZNOT
      ( tmpl = '84513e29' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 2   hdr = 'Ref Customer Code  as sample' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '84513e29' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 8   hdr = 'Number of contact person' node = 'P' fld = 'PARNR' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 9   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 10  hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 11  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 12  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 13  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 14  hdr = 'aLWAYS x' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 15  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '84513e29' col = 16  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 17  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 18  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 19  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 20  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 21  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 22  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 23  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 24  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 25  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 26  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 27  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 28  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 29  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 30  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 31  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 32  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 33  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 34  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '84513e29' col = 35  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 36  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 37  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '84513e29' col = 38  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
    "  8a74041a - 73 columns - AU/ZSHP, BE/ZSHP, ES/ZSHP, GB/ZSHP, NL/ZSHP, UG/ZSHP
      ( tmpl = '8a74041a' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 2   hdr = 'Customer code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '8a74041a' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 9   hdr = 'Ref Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 10  hdr = 'Ref Sales Organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 11  hdr = 'Ref Distribution Channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 12  hdr = 'Ref Division' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 13  hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '8a74041a' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 25  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 26  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 27  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 28  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 29  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 30  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 31  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 32  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '8a74041a' col = 33  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 34  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 35  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 36  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 37  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 38  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 39  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '8a74041a' col = 40  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '8a74041a' col = 41  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 42  hdr = 'Tax Number 2' node = 'C' fld = 'STCD2' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 43  hdr = 'Tax Number 1' node = 'C' fld = 'STCD1' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 44  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 45  hdr = 'VAT Registration Number' node = 'C' fld = 'STCEG' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 46  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 47  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 48  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 49  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 50  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 51  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 52  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 53  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 54  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 55  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 56  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 57  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '8a74041a' col = 58  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 59  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 60  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 61  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 62  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 63  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 64  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 65  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 66  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 67  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 68  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 69  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 70  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 71  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 72  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '8a74041a' col = 73  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
    "  8e77bb9c - 197 columns - US/YVMI
      ( tmpl = '8e77bb9c' col = 1   hdr = 'Customer Code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '8e77bb9c' col = 2   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 3   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 4   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 5   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 6   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 7   hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 8   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '8e77bb9c' col = 9   hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 10  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 11  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 12  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 13  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 14  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 15  hdr = 'C/O Name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 16  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 17  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 18  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 19  hdr = 'House No' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 20  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 21  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 22  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 23  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 24  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 25  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 26  hdr = 'Region (State Province County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 27  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '8e77bb9c' col = 28  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 29  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 30  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 31  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 32  hdr = 'Second Email Address' node = 'N' fld = 'OTHER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 33  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 34  hdr = 'Attribute 5' node = 'C' fld = 'KATR5' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 35  hdr = 'Attribute 8' node = 'C' fld = 'KATR8' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 36  hdr = 'Customer Classification' node = 'C' fld = 'KUKLA' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 37  hdr = 'Corporate Group' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 38  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 39  hdr = 'Pan No' node = 'C' fld = 'J_1IPANNO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 40  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = '8e77bb9c' col = 41  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 42  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '8e77bb9c' col = 43  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 44  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 45  hdr = 'Prev. Account No.' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '8e77bb9c' col = 46  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 47  hdr = 'Tolerance group' node = 'B' fld = 'TOGRU' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 48  hdr = 'Indicator: Record Payment History' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 49  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 50  hdr = 'Lockbox' node = 'B' fld = 'LOCKB' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 51  hdr = 'Clerk Abbrev.' node = 'B' fld = 'BUSAB' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 52  hdr = 'Account Statement' node = 'B' fld = 'XAUSZ' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 53  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 54  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 55  hdr = 'Order probab.   100' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 56  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 57  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 58  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 59  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 60  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 61  hdr = 'Price group' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 62  hdr = 'Cust.pric.proc.' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 63  hdr = 'Cust.Stats.Grp' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 64  hdr = 'Delivery Prior.' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 65  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 66  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 67  hdr = 'Delivering Plant' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 68  hdr = 'Complete Delivery CheckBox' node = 'S' fld = 'AUTLF' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 69  hdr = 'Partial delivery per item' node = 'S' fld = 'KZTLF' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 70  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '8e77bb9c' col = 71  hdr = 'Incoterms' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 72  hdr = 'Incoterms2' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 73  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 74  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 75  hdr = 'Tax classification for MWST' node = 'T' fld = 'MWST' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 76  hdr = 'Tax classification for UTX2' node = 'T' fld = 'UTX2' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 77  hdr = 'Tax classification for UTX3' node = 'T' fld = 'UTX3' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 78  hdr = 'Tax classification for UTXJ' node = 'T' fld = 'UTXJ' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 79  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 80  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 81  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 82  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 83  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 84  hdr = 'Bank Country 1' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 85  hdr = 'Bank Key 1' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 86  hdr = 'Bank Account Number 1' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 87  hdr = 'Bank Account Holder Name 1' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 88  hdr = 'Partner Bank Type 1' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 89  hdr = 'Reference Details 1' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 90  hdr = 'Collection Authorisation 1' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 91  hdr = 'Bank Control Key 1' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 92  hdr = 'Bank Name 1' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 93  hdr = 'Bank Country 2' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 94  hdr = 'Bank Key 2' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 95  hdr = 'Bank Account Number 2' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 96  hdr = 'Bank Accoutn Holder Name 2' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 97  hdr = 'Partner Bank Type 2' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 98  hdr = 'Reference Details 2' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 99  hdr = 'Collection Authorisation 2' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 100 hdr = 'Bank Control Key 2' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 101 hdr = 'Bank Name 2' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 102 hdr = 'Bank Country 3' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 103 hdr = 'Bank Key 3' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 104 hdr = 'Bank Account Number 3' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 105 hdr = 'Bank Accoutn Holder Name 3' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 106 hdr = 'Partner Bank Type 3' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 107 hdr = 'Reference Details 3' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 108 hdr = 'Collection Authorisation 3' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 109 hdr = 'Bank Control Key 3' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 110 hdr = 'Bank Name 3' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 111 hdr = 'Bank Country 4' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 112 hdr = 'Bank Key 4' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 113 hdr = 'Bank Account Number 4' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 114 hdr = 'Bank Accoutn Holder Name 4' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 115 hdr = 'Partner Bank Type 4' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 116 hdr = 'Reference Details 4' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 117 hdr = 'Collection Authorisation 4' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 118 hdr = 'Bank Control Key 4' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 119 hdr = 'Bank Name 4' node = 'N' fld = 'BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 120 hdr = 'Partner Functn add Ship to party' node = 'N' fld = 'PARTNER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 121 hdr = 'Partner Functn add Payer' node = 'N' fld = 'PARTNER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 122 hdr = 'Partner Functn add Bill to Party' node = 'N' fld = 'PARTNER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 123 hdr = 'Ship to party code' node = 'N' fld = 'PARTNER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 124 hdr = 'Payercode' node = 'N' fld = 'PARTNER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 125 hdr = 'Bill to party  code' node = 'N' fld = 'PARTNER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 126 hdr = 'Default Partner' node = 'N' fld = 'PARTNER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 127 hdr = 'Default Partner' node = 'N' fld = 'PARTNER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 128 hdr = 'Default Partner' node = 'N' fld = 'PARTNER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 129 hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 130 hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 131 hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '8e77bb9c' col = 132 hdr = '20B. Lic. No' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 133 hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 134 hdr = '21B. Lic. No' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 135 hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 136 hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 137 hdr = 'Food Lic' node = 'Z' fld = 'FOODSLICENSE' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 138 hdr = 'Food Lic Valid Date' node = 'Z' fld = 'FL_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 139 hdr = 'Sch. X Wh.Sale Lic No' node = 'Z' fld = 'SCHXNO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 140 hdr = 'Schedule-X Wh.Sale Lic. Exp. Date' node = 'Z' fld = 'SCHX_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 141 hdr = 'Sch. X Retail Lic No' node = 'Z' fld = 'SCHXRNO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 142 hdr = 'Sch. X Retail Lic Exp. Date' node = 'Z' fld = 'SCHXR_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 143 hdr = 'Retails Lic No (20 and 21 )' node = 'Z' fld = 'RETAIL_LIC_NO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 144 hdr = 'SC_EXEMPT' node = 'Z' fld = 'SC_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 145 hdr = 'Retails Lic Exp date' node = 'Z' fld = 'RETAIL_EXP' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 146 hdr = 'Mfg License (Gen) Number' node = 'Z' fld = 'MFGLIC1NO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 147 hdr = 'Mfg License (Nar) Number' node = 'Z' fld = 'MFGLIC2NO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 148 hdr = 'Mfg License (CC) Number' node = 'Z' fld = 'MFGLIC3NO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 149 hdr = 'Bank Guarantee(Y/N)' node = 'Z' fld = 'BGYN' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 150 hdr = 'Bank Guarantee No' node = 'Z' fld = 'BG_NO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 151 hdr = 'BG Amount' node = 'Z' fld = 'BG_AMT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 152 hdr = 'SD Document Currency' node = 'Z' fld = 'CURRENCY' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 153 hdr = 'BG Issue Date' node = 'Z' fld = 'BG_ISS_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 154 hdr = 'BG Expiry Date' node = 'Z' fld = 'BG_EXP_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 155 hdr = 'BG Issuing Bank' node = 'Z' fld = 'BG_ISS_BANK' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 156 hdr = 'Agreement Expiry Date' node = 'Z' fld = 'AGGR_EXPDT' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 157 hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 158 hdr = 'Customer group' node = 'Z' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 159 hdr = 'AIOCD Code' node = 'Z' fld = 'AIOCD_CODE' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 160 hdr = 'Customer Bank Name' node = 'Z' fld = 'CUST_BNK_NAME' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 161 hdr = 'Destination of Booking' node = 'Z' fld = 'DST_BOOKING' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 162 hdr = 'Route Code' node = 'Z' fld = 'ZTROUT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 163 hdr = 'Extension' node = 'Z' fld = 'EXTENSION' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 164 hdr = 'Route' node = 'Z' fld = 'ZCROUT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 165 hdr = 'GLN URI Format' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 166 hdr = 'DUNS_Number' node = 'Z' fld = 'DUNS_NUMBER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 167 hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 168 hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 169 hdr = 'Import_License/MIA' node = 'Z' fld = 'ZIMP_LIC_MIA' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 170 hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 171 hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 172 hdr = 'IMPL/MIA_From_Date' node = 'Z' fld = 'ZIMP_FROMDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 173 hdr = 'IMPL/MIA_To_Date' node = 'Z' fld = 'ZIMP_VALIDDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '8e77bb9c' col = 174 hdr = 'CHECK_DIGIT' node = 'Z' fld = 'CHECK_DIGIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 175 hdr = 'Global Company Prefi' node = 'Z' fld = 'GLOBAL_COM' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 176 hdr = 'Location Number' node = 'Z' fld = 'LOCATION_NUMBER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 177 hdr = 'Backorder Days' node = 'Z' fld = 'BO_DAYS' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 178 hdr = 'SHIP_FULL_LOT' node = 'N' fld = 'OTHER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 179 hdr = 'Credit Control Area' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 180 hdr = 'Credit limit: Total limit across all control areas' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 181 hdr = 'Credit limit: Limit for individual control area' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 182 hdr = 'Currency Key' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 183 hdr = 'Customer''s credit limit' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 184 hdr = 'Customer''s account number with credit limit reference' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 185 hdr = 'Date of credit horizon' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 186 hdr = 'Credit management: Risk category' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 187 hdr = 'Indicator: Blocked by credit management ?' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 188 hdr = 'Credit representative group for credit management' node = 'N' fld = 'CREDIT' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 189 hdr = 'Company Code' node = 'N' fld = 'COMPANY' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 190 hdr = 'Tolerance' node = 'N' fld = 'COMPANY' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 191 hdr = 'UPS Text' node = 'N' fld = 'OTHER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 192 hdr = 'ZFDX' node = 'N' fld = 'OTHER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 193 hdr = 'ZUPS' node = 'N' fld = 'OTHER' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 194 hdr = 'Attribute 7' node = 'C' fld = 'KATR7' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 195 hdr = 'PDP ID' node = 'Z' fld = 'PDPID' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 196 hdr = 'NPI_NO' node = 'Z' fld = 'NPI_NO' fmt = '' cnv = '' )
      ( tmpl = '8e77bb9c' col = 197 hdr = 'AUTH_CODE' node = 'Z' fld = 'AUTH_CODE' fmt = '' cnv = '' )
    "  9c914100 - 140 columns - AU/ZCDP, BE/ZCDP, ES/ZCDP, GB/ZCDP, IN/ZCDP, MA/ZCDP, MA/ZOTC, NL/ZCDP, UG/ZCDP, UG/ZOTC, US/ZCDP
      ( tmpl = '9c914100' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 2   hdr = 'Ref Customer Code  as sample' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '9c914100' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 8   hdr = 'Number of contact person' node = 'P' fld = 'PARNR' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 9   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 10  hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 11  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 12  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 13  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 14  hdr = 'aLWAYS x' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 15  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = '9c914100' col = 16  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 17  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 18  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 19  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 20  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 21  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 22  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 23  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 24  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 25  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 26  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 27  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 28  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 29  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 30  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 31  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 32  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 33  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 34  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = '9c914100' col = 35  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 36  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 37  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 38  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 39  hdr = 'Attribute 1' node = 'C' fld = 'KATR1' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 40  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 41  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 42  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '9c914100' col = 43  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '9c914100' col = 44  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 45  hdr = 'Tax Number 3 ( GST Number)' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 46  hdr = 'Permanent Account Number' node = 'C' fld = 'J_1IPANNO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 47  hdr = 'GST TDS Registration' node = 'C' fld = 'GST_TDS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 48  hdr = 'Aadhaar Number' node = 'I' fld = 'X90003' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 49  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = '9c914100' col = 50  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 51  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '9c914100' col = 52  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 53  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 54  hdr = 'Previous Master Record Number' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = '9c914100' col = 55  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 56  hdr = 'Tolerance group for the business partner/G/L account' node = 'B' fld = 'TOGRU' fmt = '' cnv = '' )
    ).
  ENDMETHOD.

  METHOD map_5.
    rt = VALUE tt_col(
      ( tmpl = '9c914100' col = 57  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 58  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 59  hdr = 'Block Key for Payment' node = 'B' fld = 'ZAHLS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 60  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 61  hdr = 'Order probab.' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 62  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 63  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 64  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 65  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 66  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 67  hdr = 'Exch. Rate Type M' node = 'S' fld = 'KURST' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 68  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 69  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 70  hdr = 'Price List' node = 'S' fld = 'PLTYP' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 71  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 72  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 73  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 74  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 75  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 76  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = '9c914100' col = 77  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 78  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 79  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 80  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 81  hdr = 'JOIG IN:Central GST - OP' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 82  hdr = 'JTC1 IN: 206C(1H) Goods' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 83  hdr = 'JTX1 Tax Jurisdict.Code d' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 84  hdr = 'JTX2 Tax Jurisdict.Code d' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 85  hdr = 'JTX3 Tax Jurisdict.Code d' node = 'T' fld = 'JTX3' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 86  hdr = 'JTX4 Tax Jurisdict.Code d' node = 'T' fld = 'JTX4' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 87  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 88  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 89  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 90  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 91  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 92  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 93  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 94  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = '9c914100' col = 95  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 96  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 97  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 98  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 99  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 100 hdr = 'Food Lic' node = 'Z' fld = 'FOODSLICENSE' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 101 hdr = 'Food Lic Valid Date' node = 'Z' fld = 'FL_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 102 hdr = 'Sch. X Wh.Sale Lic No' node = 'Z' fld = 'SCHXNO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 103 hdr = 'Schedule-X Wh.Sale Lic. Exp. Date' node = 'Z' fld = 'SCHX_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 104 hdr = 'Sch. X Retail Lic No' node = 'Z' fld = 'SCHXRNO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 105 hdr = 'Sch. X Retail Lic Exp. Date' node = 'Z' fld = 'SCHXR_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 106 hdr = 'Retails Lic No (20 and 21 )' node = 'Z' fld = 'RETAIL_LIC_NO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 107 hdr = 'SC_EXEMPT' node = 'Z' fld = 'SC_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 108 hdr = 'Retails Lic Exp date' node = 'Z' fld = 'RETAIL_EXP' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 109 hdr = 'Mfg License (Gen) Number' node = 'Z' fld = 'MFGLIC1NO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 110 hdr = 'Mfg License (Nar) Number' node = 'Z' fld = 'MFGLIC2NO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 111 hdr = 'Mfg License (CC) Number' node = 'Z' fld = 'MFGLIC3NO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 112 hdr = 'Bank Guarantee(Y/N)' node = 'Z' fld = 'BGYN' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 113 hdr = 'Bank Guarantee No' node = 'Z' fld = 'BG_NO' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 114 hdr = 'BG Amount' node = 'Z' fld = 'BG_AMT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 115 hdr = 'SD Document Currency' node = 'Z' fld = 'CURRENCY' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 116 hdr = 'BG Issue Date' node = 'Z' fld = 'BG_ISS_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 117 hdr = 'BG Expiry Date' node = 'Z' fld = 'BG_EXP_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 118 hdr = 'BG Issuing Bank' node = 'Z' fld = 'BG_ISS_BANK' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 119 hdr = 'Agreement Expiry Date' node = 'Z' fld = 'AGGR_EXPDT' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 120 hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 121 hdr = 'Customer group' node = 'Z' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 122 hdr = 'AIOCD Code' node = 'Z' fld = 'AIOCD_CODE' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 123 hdr = 'Customer Bank Name' node = 'Z' fld = 'CUST_BNK_NAME' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 124 hdr = 'Destination of Booking' node = 'Z' fld = 'DST_BOOKING' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 125 hdr = 'Route Code' node = 'Z' fld = 'ZTROUT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 126 hdr = 'Extension' node = 'Z' fld = 'EXTENSION' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 127 hdr = 'Route' node = 'Z' fld = 'ZCROUT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 128 hdr = 'GLN URI Format' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 129 hdr = 'DUNS_Number' node = 'Z' fld = 'DUNS_NUMBER' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 130 hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 131 hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 132 hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 133 hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 134 hdr = 'Import_License/MIA' node = 'Z' fld = 'ZIMP_LIC_MIA' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 135 hdr = 'IMPL/MIA_From_Date' node = 'Z' fld = 'ZIMP_FROMDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 136 hdr = 'IMPL/MIA_Valid_Date' node = 'Z' fld = 'ZIMP_VALIDDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = '9c914100' col = 137 hdr = 'Check Digit' node = 'Z' fld = 'CHECK_DIGIT' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 138 hdr = 'Global Company Prefix' node = 'Z' fld = 'GLOBAL_COM' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 139 hdr = 'Backorder Days' node = 'Z' fld = 'BO_DAYS' fmt = '' cnv = '' )
      ( tmpl = '9c914100' col = 140 hdr = 'Location Number' node = 'Z' fld = 'LOCATION_NUMBER' fmt = '' cnv = '' )
    "  ab38ead5 - 79 columns - AE/ZEXP, AU/ZEXP, BE/ZEXP, ES/ZEXP, GB/ZEXP, KE/ZEXP, NL/ZEXP, US/ZEXP, ZA/ZEXP
      ( tmpl = 'ab38ead5' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 2   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 3   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 4   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 5   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 6   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 7   hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 8   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = 'ab38ead5' col = 9   hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 10  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 11  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 12  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 13  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 14  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 15  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 16  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 17  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 18  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 19  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 20  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 21  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 22  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 23  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 24  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 25  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 26  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = 'ab38ead5' col = 27  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 28  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 29  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 30  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 31  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 32  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 33  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'ab38ead5' col = 34  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'ab38ead5' col = 35  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 36  hdr = 'Permanent Account Number' node = 'C' fld = 'J_1IPANNO' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 37  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 38  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = 'ab38ead5' col = 39  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 40  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'ab38ead5' col = 41  hdr = 'Value Adjustment Key' node = 'B' fld = 'WBRSL' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 42  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 43  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 44  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 45  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 46  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 47  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 48  hdr = 'Order probability of the item' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 49  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 50  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 51  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 52  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 53  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 54  hdr = 'Exchange Rate Type' node = 'S' fld = 'KURST' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 55  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 56  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 57  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 58  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 59  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 60  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 61  hdr = 'Partial delivery at item level' node = 'S' fld = 'KZTLF' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 62  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = 'ab38ead5' col = 63  hdr = 'Underdelivery Tolerance Limit' node = 'S' fld = 'UNTTO' fmt = '' cnv = 'NM' )
      ( tmpl = 'ab38ead5' col = 64  hdr = 'Overdelivery Tolerance Limit' node = 'S' fld = 'UEBTO' fmt = '' cnv = 'NM' )
      ( tmpl = 'ab38ead5' col = 65  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 66  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 67  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 68  hdr = 'Customer Account Assignment Group' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 69  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 70  hdr = 'Tax classification for customer' node = 'T' fld = '#2' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 71  hdr = 'Tax classification for customer' node = 'T' fld = '#3' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 72  hdr = 'Tax classification for customer' node = 'T' fld = '#4' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 73  hdr = 'Tax classification for customer' node = 'T' fld = '#5' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 74  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 75  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 76  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 77  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 78  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = 'ab38ead5' col = 79  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
    "  c9c1a8dd - 16 columns - */*
      ( tmpl = 'BLOCK' col = 1   hdr = 'Blocking or unblocking' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 2   hdr = 'Customer Account Number' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'BLOCK' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 7   hdr = 'Central posting block' node = 'C' fld = 'SPERR' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 8   hdr = 'Posting block for company code' node = 'B' fld = 'SPERR' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 9   hdr = 'Central order block for customer' node = 'C' fld = 'AUFSD' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 10  hdr = 'Customer order block (sales area)' node = 'S' fld = 'AUFSD' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 11  hdr = 'Central delivery block for the customer' node = 'C' fld = 'LIFSD' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 12  hdr = 'Customer delivery block (sales area)' node = 'S' fld = 'LIFSD' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 13  hdr = 'Central billing block for customer' node = 'C' fld = 'FAKSD' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 14  hdr = 'Billing block for customer (sales and distribution)' node = 'S' fld = 'FAKSD' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 15  hdr = 'Central sales block for customer' node = 'C' fld = 'CASSD' fmt = '' cnv = '' )
      ( tmpl = 'BLOCK' col = 16  hdr = 'Sales block for customer (sales area)' node = 'S' fld = 'CASSD' fmt = '' cnv = '' )
    "  d7ee33bb - 65 columns - UG/ZDOM, UG/ZEXP
      ( tmpl = 'd7ee33bb' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 2   hdr = 'Customer code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'd7ee33bb' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 8   hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 9   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = 'd7ee33bb' col = 10  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 11  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 12  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 13  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 14  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 15  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 16  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 17  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 18  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 19  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 20  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 21  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 22  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 23  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 24  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 25  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 26  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 27  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 28  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 29  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 30  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 31  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = 'd7ee33bb' col = 32  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 33  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'd7ee33bb' col = 34  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 35  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 36  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 37  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 38  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 39  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 40  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 41  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 42  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 43  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 44  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 45  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 46  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 47  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 48  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 49  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 50  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 51  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = 'd7ee33bb' col = 52  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 53  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 54  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 55  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 56  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 57  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 58  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 59  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 60  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 61  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 62  hdr = 'TIN No' node = 'Z' fld = 'TIN' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 63  hdr = 'Taxpayer Type' node = 'Z' fld = 'TAXP_TYPE' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 64  hdr = 'NINBRN' node = 'Z' fld = 'NINBRN' fmt = '' cnv = '' )
      ( tmpl = 'd7ee33bb' col = 65  hdr = 'Legal Name' node = 'Z' fld = 'LEGL_NAME' fmt = '' cnv = '' )
    "  da47e4b3 - 76 columns - IN/ZEXP
      ( tmpl = 'da47e4b3' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 2   hdr = 'Customer code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'da47e4b3' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 8   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = 'da47e4b3' col = 9   hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 10  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 11  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 12  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 13  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 14  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 15  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 16  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 17  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 18  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 19  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 20  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 21  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 22  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 23  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 24  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 25  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 26  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 27  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = 'da47e4b3' col = 28  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 29  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 30  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 31  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 32  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 33  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = 'da47e4b3' col = 34  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 35  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 36  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 37  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 38  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 39  hdr = 'Order probability of the item' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 40  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 41  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 42  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 43  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 44  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 45  hdr = 'Exchange Rate Type' node = 'S' fld = 'KURST' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 46  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 47  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 48  hdr = 'Price list type' node = 'S' fld = 'PLTYP' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 49  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 50  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 51  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 52  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 53  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 54  hdr = 'Partial delivery at item level' node = 'S' fld = 'KZTLF' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 55  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = 'da47e4b3' col = 56  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 57  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 58  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 59  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 60  hdr = 'Tax classification for customer' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 61  hdr = 'Tax classification for customer' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 62  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 63  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 64  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX3' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 65  hdr = 'Tax classification for customer' node = 'T' fld = 'JTX4' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 66  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 67  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 68  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 69  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 70  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 71  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 72  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 73  hdr = 'TIN No' node = 'Z' fld = 'TIN' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 74  hdr = 'Taxpayer Type' node = 'Z' fld = 'TAXP_TYPE' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 75  hdr = 'NINBRN' node = 'Z' fld = 'NINBRN' fmt = '' cnv = '' )
      ( tmpl = 'da47e4b3' col = 76  hdr = 'Legal Name' node = 'Z' fld = 'LEGL_NAME' fmt = '' cnv = '' )
    "  e10ec770 - 137 columns - BE/ZDOM, ES/ZDOM, GB/ZDOM, NL/ZDOM, ZA/ZDOM
      ( tmpl = 'e10ec770' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 2   hdr = 'Customer Account Number' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'e10ec770' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 9   hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 10  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 11  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 12  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 13  hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = 'e10ec770' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 25  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 26  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 27  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 28  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 29  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 30  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 31  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 32  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 33  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = 'e10ec770' col = 34  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 35  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 36  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 37  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 38  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 39  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 40  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'e10ec770' col = 41  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'e10ec770' col = 42  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 43  hdr = 'Tax Number 1' node = 'C' fld = 'STCD1' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 44  hdr = 'Tax Number 2' node = 'C' fld = 'STCD2' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 45  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 46  hdr = 'Liable for VAT' node = 'C' fld = 'STKZU' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 47  hdr = 'Account number of the master record with the fiscal address' node = 'C' fld = 'FISKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'e10ec770' col = 48  hdr = 'VAT Registration Number' node = 'C' fld = 'STCEG' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 49  hdr = 'First name' node = 'P' fld = 'NAMEV' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 50  hdr = 'Name 1' node = 'P' fld = 'NAME1' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 51  hdr = 'Contact person department' node = 'P' fld = 'ABTNR' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 52  hdr = 'Contact person function' node = 'P' fld = 'PAFKT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 53  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = 'e10ec770' col = 54  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 55  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'e10ec770' col = 56  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 57  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 58  hdr = 'Previous Master Record Number' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'e10ec770' col = 59  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 60  hdr = 'Tolerance group for the business partner/G/L account' node = 'B' fld = 'TOGRU' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 61  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 62  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 63  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 64  hdr = 'Order probab.' node = 'S' fld = 'AWAHR' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 65  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 66  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 67  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 68  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
    ).
  ENDMETHOD.

  METHOD map_6.
    rt = VALUE tt_col(
      ( tmpl = 'e10ec770' col = 69  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 70  hdr = 'Exch. Rate Type' node = 'S' fld = 'KURST' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 71  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 72  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 73  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 74  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 75  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 76  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 77  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 78  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = 'e10ec770' col = 79  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 80  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 81  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 82  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 83  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 84  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 85  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 86  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 87  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 88  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 89  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 90  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 91  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = 'e10ec770' col = 92  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 93  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 94  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 95  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 96  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 97  hdr = 'Food Lic' node = 'Z' fld = 'FOODSLICENSE' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 98  hdr = 'Food Lic Valid Date' node = 'Z' fld = 'FL_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 99  hdr = 'Sch. X Wh.Sale Lic No' node = 'Z' fld = 'SCHXNO' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 100 hdr = 'Schedule-X Wh.Sale Lic. Exp. Date' node = 'Z' fld = 'SCHX_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 101 hdr = 'Sch. X Retail Lic No' node = 'Z' fld = 'SCHXRNO' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 102 hdr = 'Sch. X Retail Lic Exp. Date' node = 'Z' fld = 'SCHXR_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 103 hdr = 'Retails Lic No (20 and 21 )' node = 'Z' fld = 'RETAIL_LIC_NO' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 104 hdr = 'SC_EXEMPT' node = 'Z' fld = 'SC_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 105 hdr = 'Retails Lic Exp date' node = 'Z' fld = 'RETAIL_EXP' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 106 hdr = 'Mfg License (Gen) Number' node = 'Z' fld = 'MFGLIC1NO' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 107 hdr = 'Mfg License (Nar) Number' node = 'Z' fld = 'MFGLIC2NO' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 108 hdr = 'Mfg License (CC) Number' node = 'Z' fld = 'MFGLIC3NO' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 109 hdr = 'Bank Guarantee(Y/N)' node = 'Z' fld = 'BGYN' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 110 hdr = 'Bank Guarantee No' node = 'Z' fld = 'BG_NO' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 111 hdr = 'BG Amount' node = 'Z' fld = 'BG_AMT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 112 hdr = 'SD Document Currency' node = 'Z' fld = 'CURRENCY' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 113 hdr = 'BG Issue Date' node = 'Z' fld = 'BG_ISS_DT' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 114 hdr = 'BG Expiry Date' node = 'Z' fld = 'BG_EXP_DT' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 115 hdr = 'BG Issuing Bank' node = 'Z' fld = 'BG_ISS_BANK' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 116 hdr = 'Agreement Expiry Date' node = 'Z' fld = 'AGGR_EXPDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 117 hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 118 hdr = 'Customer group' node = 'Z' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 119 hdr = 'AIOCD Code' node = 'Z' fld = 'AIOCD_CODE' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 120 hdr = 'Customer Bank Name' node = 'Z' fld = 'CUST_BNK_NAME' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 121 hdr = 'Destination of Booking' node = 'Z' fld = 'DST_BOOKING' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 122 hdr = 'Route Code' node = 'Z' fld = 'ZTROUT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 123 hdr = 'Extension' node = 'Z' fld = 'EXTENSION' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 124 hdr = 'Route' node = 'Z' fld = 'ZCROUT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 125 hdr = 'GLN URI Format' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 126 hdr = 'DUNS_Number' node = 'Z' fld = 'DUNS_NUMBER' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 127 hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 128 hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 129 hdr = 'Import_License/MIA' node = 'Z' fld = 'ZIMP_LIC_MIA' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 130 hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 131 hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 132 hdr = 'IMPL/MIA_From_Date' node = 'Z' fld = 'ZIMP_FROMDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 133 hdr = 'IMPL/MIA_Valid_Date' node = 'Z' fld = 'ZIMP_VALIDDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = 'e10ec770' col = 134 hdr = 'Check Digit' node = 'Z' fld = 'CHECK_DIGIT' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 135 hdr = 'Global Company Prefix' node = 'Z' fld = 'GLOBAL_COM' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 136 hdr = 'Backorder Days' node = 'Z' fld = 'BO_DAYS' fmt = '' cnv = '' )
      ( tmpl = 'e10ec770' col = 137 hdr = 'Location Number' node = 'Z' fld = 'LOCATION_NUMBER' fmt = '' cnv = '' )
    "  e891845c - 64 columns - US/YSHP
      ( tmpl = 'e891845c' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 2   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 3   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 4   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 5   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 6   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 7   hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 8   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = 'e891845c' col = 9   hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 10  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 11  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 12  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 13  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 14  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 15  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 16  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 17  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 18  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 19  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 20  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 21  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 22  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 23  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 24  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 25  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 26  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = 'e891845c' col = 27  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 28  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 29  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 30  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 31  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 32  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 33  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 34  hdr = 'ID for mainly non-military use' node = 'C' fld = 'CIVVE' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 35  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 36  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 37  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 38  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 39  hdr = 'ABC class' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 40  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 41  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 42  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 43  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 44  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 45  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = 'e891845c' col = 46  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 47  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 48  hdr = 'Customer Account Assignment Group' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 49  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 50  hdr = 'Tax classification for customer' node = 'T' fld = '#2' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 51  hdr = 'Tax classification for customer' node = 'T' fld = '#3' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 52  hdr = 'Tax classification for customer' node = 'T' fld = '#4' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 53  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 54  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 55  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 56  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 57  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 58  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 59  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 60  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = 'e891845c' col = 61  hdr = '20B. Lic. No' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 62  hdr = '21B. Lic. No' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = 'e891845c' col = 63  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'e891845c' col = 64  hdr = 'GLN' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
    "  f10a66f5 - 36 columns - IN/ZSUB, UG/ZSUB
      ( tmpl = 'f10a66f5' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 2   hdr = 'Customer Code  as sample' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'f10a66f5' col = 3   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 4   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 5   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 6   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 7   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 8   hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 9   hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 10  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 11  hdr = 'aLWAYS x' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 12  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = 'f10a66f5' col = 13  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 14  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 15  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 16  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 17  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 18  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 19  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 20  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 21  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 22  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 23  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 24  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 25  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 26  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 27  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 28  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 29  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 30  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 31  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = 'f10a66f5' col = 32  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 33  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 34  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 35  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = 'f10a66f5' col = 36  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
    "  f7e2b95a - 83 columns - AU/ZDOM, MA/ZDOM
      ( tmpl = 'f7e2b95a' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 2   hdr = 'Customer Account Number' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'f7e2b95a' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 8   hdr = 'Always X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 9   hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = 'f7e2b95a' col = 10  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 11  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 12  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 13  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 14  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 15  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 16  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 17  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 18  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 19  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 20  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 21  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 22  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 23  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 24  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 25  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 26  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 27  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = 'f7e2b95a' col = 28  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 29  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 30  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 31  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 32  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 33  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 34  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'f7e2b95a' col = 35  hdr = 'Tax Number 3' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 36  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = 'f7e2b95a' col = 37  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 38  hdr = 'Previous Master Record Number' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'f7e2b95a' col = 39  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 40  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 41  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 42  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 43  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 44  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 45  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 46  hdr = 'ABC class' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 47  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 48  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 49  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 50  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 51  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 52  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 53  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 54  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = 'f7e2b95a' col = 55  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 56  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 57  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 58  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 59  hdr = 'Tax classification for customer' node = 'T' fld = '#1' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 60  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 61  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 62  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 63  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 64  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 65  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 66  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 67  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = 'f7e2b95a' col = 68  hdr = '20B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 69  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 70  hdr = '21B. Lic. No.' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 71  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 72  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'f7e2b95a' col = 73  hdr = 'Food Lic' node = 'Z' fld = 'FOODSLICENSE' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 74  hdr = 'Food Lic Valid Date' node = 'Z' fld = 'FL_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'f7e2b95a' col = 75  hdr = 'Sch. X Wh.Sale Lic No' node = 'Z' fld = 'SCHXNO' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 76  hdr = 'Schedule-X Wh.Sale Lic. Exp. Date' node = 'Z' fld = 'SCHX_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'f7e2b95a' col = 77  hdr = 'Sch. X Retail Lic No' node = 'Z' fld = 'SCHXRNO' fmt = '' cnv = '' )
      ( tmpl = 'f7e2b95a' col = 78  hdr = 'Sch. X Retail Lic Exp. Date' node = 'Z' fld = 'SCHXR_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'f7e2b95a' col = 79  hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = 'f7e2b95a' col = 80  hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'f7e2b95a' col = 81  hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'f7e2b95a' col = 82  hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'f7e2b95a' col = 83  hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
    "  fb40b09b - 136 columns - IN/ZDOM
      ( tmpl = 'fb40b09b' col = 1   hdr = 'Transaction Code' node = 'X' fld = 'XD01' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 2   hdr = 'New Customer Code' node = 'K' fld = 'KUNNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'fb40b09b' col = 3   hdr = 'Company Code' node = 'K' fld = 'BUKRS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 4   hdr = 'Sales Organization' node = 'K' fld = 'VKORG' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 5   hdr = 'Distribution Channel' node = 'K' fld = 'VTWEG' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 6   hdr = 'Division' node = 'K' fld = 'SPART' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 7   hdr = 'Customer Account Group' node = 'K' fld = 'KTOKD' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 8   hdr = 'Reference for customer (matchcode field)' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 9   hdr = 'Reference Company Code' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 10  hdr = 'Reference sales organization' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 11  hdr = 'Reference distribution channel' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 12  hdr = 'Division that is used as a reference' node = '-' fld = '' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 13  hdr = 'ALWAYS X' node = 'X' fld = 'X' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 14  hdr = 'Title text' node = 'A' fld = 'TITLE' fmt = 'TT' cnv = 'TT' )
      ( tmpl = 'fb40b09b' col = 15  hdr = 'Name 1' node = 'A' fld = 'NAME' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 16  hdr = 'Name 2' node = 'A' fld = 'NAME_2' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 17  hdr = 'Name 3' node = 'A' fld = 'NAME_3' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 18  hdr = 'Name 4' node = 'A' fld = 'NAME_4' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 19  hdr = 'Search Term 1' node = 'A' fld = 'SORT1' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 20  hdr = 'Search Term 2' node = 'A' fld = 'SORT2' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 21  hdr = 'c/o name' node = 'A' fld = 'C_O_NAME' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 22  hdr = 'Street 2' node = 'A' fld = 'STR_SUPPL1' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 23  hdr = 'Street 3' node = 'A' fld = 'STR_SUPPL2' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 24  hdr = 'Street' node = 'A' fld = 'STREET' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 25  hdr = 'House Number' node = 'A' fld = 'HOUSE_NO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 26  hdr = 'Street 4' node = 'A' fld = 'STR_SUPPL3' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 27  hdr = 'Street 5' node = 'A' fld = 'LOCATION' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 28  hdr = 'District' node = 'A' fld = 'DISTRICT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 29  hdr = 'City postal code' node = 'A' fld = 'POSTL_COD1' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 30  hdr = 'City' node = 'A' fld = 'CITY' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 31  hdr = 'Country Key' node = 'A' fld = 'COUNTRY' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 32  hdr = 'Region (State, Province, County)' node = 'A' fld = 'REGION' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 33  hdr = 'Language Key' node = 'A' fld = 'LANGU' fmt = '' cnv = 'LG' )
      ( tmpl = 'fb40b09b' col = 34  hdr = 'First telephone no.: dialling code+number' node = 'M' fld = 'TEL' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 35  hdr = 'First Mobile Telephone No.: Dialing Code + Number' node = 'M' fld = 'MOB' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 36  hdr = 'First fax no.: dialling code+number' node = 'M' fld = 'FAX' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 37  hdr = 'E-Mail Address' node = 'M' fld = 'SMT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 38  hdr = 'Attribute 1' node = 'C' fld = 'KATR1' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 39  hdr = 'Attribute 3' node = 'C' fld = 'KATR3' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 40  hdr = 'Attribute 4' node = 'C' fld = 'KATR4' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 41  hdr = 'Account Number of Vendor or Creditor' node = 'C' fld = 'LIFNR' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'fb40b09b' col = 42  hdr = 'Company ID of Trading Partner' node = 'C' fld = 'VBUND' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'fb40b09b' col = 43  hdr = 'Group key' node = 'C' fld = 'KONZS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 44  hdr = 'Tax Number 3 ( GST Number)' node = 'C' fld = 'STCD3' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 45  hdr = 'Permanent Account Number' node = 'C' fld = 'J_1IPANNO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 46  hdr = 'GST TDS Registration' node = 'C' fld = 'GST_TDS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 47  hdr = 'Aadhaar Number' node = 'I' fld = 'X90003' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 48  hdr = 'Reconciliation Account in General Ledger' node = 'B' fld = 'AKONT' fmt = 'GL' cnv = 'GL' )
      ( tmpl = 'fb40b09b' col = 49  hdr = 'Key for sorting according to assignment numbers' node = 'B' fld = 'ZUAWA' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 50  hdr = 'Planning group' node = 'B' fld = 'FDGRV' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'fb40b09b' col = 51  hdr = 'Interest calculation indicator' node = 'B' fld = 'VZSKZ' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 52  hdr = 'Interest calculation frequency in months' node = 'B' fld = 'ZINRT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 53  hdr = 'Previous Master Record Number' node = 'B' fld = 'ALTKN' fmt = 'AL' cnv = 'AL' )
      ( tmpl = 'fb40b09b' col = 54  hdr = 'Terms of Payment Key' node = 'B' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 55  hdr = 'Tolerance group for the business partner/G/L account' node = 'B' fld = 'TOGRU' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 56  hdr = 'Indicator: Record Payment History ?' node = 'B' fld = 'XZVER' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 57  hdr = 'List of the Payment Methods to be Considered' node = 'B' fld = 'ZWELS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 58  hdr = 'Block Key for Payment' node = 'B' fld = 'ZAHLS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 59  hdr = 'Sales district' node = 'S' fld = 'BZIRK' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 60  hdr = 'Sales Office' node = 'S' fld = 'VKBUR' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 61  hdr = 'Sales Group' node = 'S' fld = 'VKGRP' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 62  hdr = 'Customer group' node = 'S' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 63  hdr = 'Customer classification (ABC analysis)' node = 'S' fld = 'KLABC' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 64  hdr = 'Currency' node = 'S' fld = 'WAERS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 65  hdr = 'Price group (customer)' node = 'S' fld = 'KONDA' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 66  hdr = 'Pricing procedure assigned to this customer' node = 'S' fld = 'KALKS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 67  hdr = 'Customer Statistics Group' node = 'S' fld = 'VERSG' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 68  hdr = 'Delivery Priority' node = 'S' fld = 'LPRIO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 69  hdr = 'Order Combination Indicator' node = 'S' fld = 'KZAZU' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 70  hdr = 'Shipping Conditions' node = 'S' fld = 'VSBED' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 71  hdr = 'Delivering Plant (Own or External)' node = 'S' fld = 'VWERK' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 72  hdr = 'Maximum Number of Partial Deliveries Allowed Per Item' node = 'S' fld = 'ANTLF' fmt = '' cnv = 'NM' )
      ( tmpl = 'fb40b09b' col = 73  hdr = 'Incoterms (Part 1)' node = 'S' fld = 'INCO1' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 74  hdr = 'Incoterms (Part 2)' node = 'S' fld = 'INCO2' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 75  hdr = 'Terms of Payment Key' node = 'S' fld = 'ZTERM' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 76  hdr = 'Account Assignment Group for Customer' node = 'S' fld = 'KTGRD' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 77  hdr = 'JOIG IN:Central GST - OP' node = 'T' fld = 'JOCG' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 78  hdr = 'JTC1 IN: 206C(1H) Goods' node = 'T' fld = 'JTC1' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 79  hdr = 'JTX1 Tax Jurisdict.Code d' node = 'T' fld = 'JTX1' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 80  hdr = 'JTX2 Tax Jurisdict.Code d' node = 'T' fld = 'JTX2' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 81  hdr = 'JTX3 Tax Jurisdict.Code d' node = 'T' fld = 'JTX3' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 82  hdr = 'JTX4 Tax Jurisdict.Code d' node = 'T' fld = 'JTX4' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 83  hdr = 'Customer group 1' node = 'S' fld = 'KVGR1' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 84  hdr = 'Customer group 2' node = 'S' fld = 'KVGR2' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 85  hdr = 'Customer group 3' node = 'S' fld = 'KVGR3' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 86  hdr = 'Customer group 4' node = 'S' fld = 'KVGR4' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 87  hdr = 'Customer group 5' node = 'S' fld = 'KVGR5' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 88  hdr = 'Plant' node = 'Z' fld = 'WERKS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 89  hdr = 'Transit Day' node = 'Z' fld = 'CUST_TRNST_DAYS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 90  hdr = 'Distance in kms.' node = 'Z' fld = 'KMSUM' fmt = '' cnv = 'NM' )
      ( tmpl = 'fb40b09b' col = 91  hdr = '20B. Lic. No' node = 'Z' fld = 'DRUGLICENSE1' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 92  hdr = 'DEA_exempt' node = 'Z' fld = 'DEA_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 93  hdr = '21B. Lic. No' node = 'Z' fld = 'DRUGLICENSE2' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 94  hdr = 'SL_EXEMPT' node = 'Z' fld = 'SL_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 95  hdr = '20B and 21B Expiry Date' node = 'Z' fld = 'DL1_DL2_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 96  hdr = 'Food Lic' node = 'Z' fld = 'FOODSLICENSE' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 97  hdr = 'Food Lic Valid Date' node = 'Z' fld = 'FL_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 98  hdr = 'Sch. X Wh.Sale Lic No' node = 'Z' fld = 'SCHXNO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 99  hdr = 'Schedule-X Wh.Sale Lic. Exp. Date' node = 'Z' fld = 'SCHX_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 100 hdr = 'Sch. X Retail Lic No' node = 'Z' fld = 'SCHXRNO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 101 hdr = 'Sch. X Retail Lic Exp. Date' node = 'Z' fld = 'SCHXR_VALIDDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 102 hdr = 'Retails Lic No (20 and 21 )' node = 'Z' fld = 'RETAIL_LIC_NO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 103 hdr = 'SC_EXEMPT' node = 'Z' fld = 'SC_EXEMPT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 104 hdr = 'Retails Lic Exp date' node = 'Z' fld = 'RETAIL_EXP' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 105 hdr = 'Mfg License (Gen) Number' node = 'Z' fld = 'MFGLIC1NO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 106 hdr = 'Mfg License (Nar) Number' node = 'Z' fld = 'MFGLIC2NO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 107 hdr = 'Mfg License (CC) Number' node = 'Z' fld = 'MFGLIC3NO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 108 hdr = 'Bank Guarantee(Y/N)' node = 'Z' fld = 'BGYN' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 109 hdr = 'Bank Guarantee No' node = 'Z' fld = 'BG_NO' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 110 hdr = 'BG Amount' node = 'Z' fld = 'BG_AMT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 111 hdr = 'SD Document Currency' node = 'Z' fld = 'CURRENCY' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 112 hdr = 'BG Issue Date' node = 'Z' fld = 'BG_ISS_DT' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 113 hdr = 'BG Expiry Date' node = 'Z' fld = 'BG_EXP_DT' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 114 hdr = 'BG Issuing Bank' node = 'Z' fld = 'BG_ISS_BANK' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 115 hdr = 'Agreement Expiry Date' node = 'Z' fld = 'AGGR_EXPDT' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 116 hdr = 'Appointment Date' node = 'Z' fld = 'APPOINT_DT' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 117 hdr = 'Customer group' node = 'Z' fld = 'KDGRP' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 118 hdr = 'AIOCD Code' node = 'Z' fld = 'AIOCD_CODE' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 119 hdr = 'Customer Bank Name' node = 'Z' fld = 'CUST_BNK_NAME' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 120 hdr = 'Destination of Booking' node = 'Z' fld = 'DST_BOOKING' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 121 hdr = 'Route Code' node = 'Z' fld = 'ZTROUT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 122 hdr = 'Extension' node = 'Z' fld = 'EXTENSION' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 123 hdr = 'Route' node = 'Z' fld = 'ZCROUT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 124 hdr = 'GLN URI Format' node = 'Z' fld = 'GLN_URI_FORMAT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 125 hdr = 'DUNS_Number' node = 'Z' fld = 'DUNS_NUMBER' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 126 hdr = 'DEA From Date' node = 'Z' fld = 'DEA_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 127 hdr = 'DEA To Date' node = 'Z' fld = 'DEA_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 128 hdr = 'State From Date' node = 'Z' fld = 'STATE_FROM_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 129 hdr = 'State To Date' node = 'Z' fld = 'STATE_TO_DATE' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 130 hdr = 'Import_License/MIA' node = 'Z' fld = 'ZIMP_LIC_MIA' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 131 hdr = 'IMPL/MIA_From_Date' node = 'Z' fld = 'ZIMP_FROMDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 132 hdr = 'IMPL/MIA_Valid_Date' node = 'Z' fld = 'ZIMP_VALIDDT_MIA' fmt = '' cnv = 'DT' )
      ( tmpl = 'fb40b09b' col = 133 hdr = 'Check Digit' node = 'Z' fld = 'CHECK_DIGIT' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 134 hdr = 'Global Company Prefix' node = 'Z' fld = 'GLOBAL_COM' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 135 hdr = 'Backorder Days' node = 'Z' fld = 'BO_DAYS' fmt = '' cnv = '' )
      ( tmpl = 'fb40b09b' col = 136 hdr = 'Location Number' node = 'Z' fld = 'LOCATION_NUMBER' fmt = '' cnv = '' )
    ).
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* LCL_SRC - everything the program reads
*   The master data comes through the extract interface, which is the
*   mirror of the interface the upload program writes through. The three
*   things that interface does not carry are read directly.
*----------------------------------------------------------------------*
CLASS lcl_src DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_key,
             kunnr   TYPE kunnr,
             partner TYPE bu_partner,
           END OF ty_key,
           tt_key TYPE STANDARD TABLE OF ty_key WITH EMPTY KEY.

    " The customers asked for, whether they were given as a customer
    " number or as a business partner number.
    CLASS-METHODS keys
      IMPORTING it_bp     TYPE STANDARD TABLE
                it_kunnr  TYPE STANDARD TABLE
      RETURNING VALUE(rt) TYPE tt_key.

    CLASS-METHODS customer
      IMPORTING iv_kunnr TYPE kunnr
      EXPORTING es_data  TYPE cmds_ei_extern
      RAISING   lcx_dl.

    " The medium title text behind a title key, which is what the
    " template carries and what the upload program looks up on the way in.
    CLASS-METHODS title_text
      IMPORTING iv_title  TYPE any
      RETURNING VALUE(rv) TYPE string.

    CLASS-METHODS licence
      IMPORTING iv_kunnr  TYPE kunnr
      RETURNING VALUE(rs) TYPE zsd_license_chk.

    CLASS-METHODS aadhaar
      IMPORTING iv_partner TYPE bu_partner
      RETURNING VALUE(rv)  TYPE string.

    CLASS-METHODS contact
      IMPORTING iv_kunnr  TYPE kunnr
      RETURNING VALUE(rs) TYPE knvk.

  PRIVATE SECTION.
    CLASS-METHODS first_error
      IMPORTING is_err    TYPE cvis_message
      RETURNING VALUE(rv) TYPE string.
ENDCLASS.

CLASS lcl_src IMPLEMENTATION.

  METHOD keys.
    DATA ls_key TYPE ty_key.

    " A customer number given outright.
    LOOP AT it_kunnr ASSIGNING FIELD-SYMBOL(<ls_k>).
      ASSIGN COMPONENT 'LOW' OF STRUCTURE <ls_k> TO FIELD-SYMBOL(<lv_low>).
      IF <lv_low> IS NOT ASSIGNED OR <lv_low> IS INITIAL.
        CONTINUE.
      ENDIF.
      CLEAR ls_key.
      ls_key-kunnr = <lv_low>.
      APPEND ls_key TO rt.
    ENDLOOP.

    " A business partner number, resolved through the CVI link table -
    " the same resolution the upload program does, so a user may give
    " either number.
    LOOP AT it_bp ASSIGNING FIELD-SYMBOL(<ls_b>).
      ASSIGN COMPONENT 'LOW' OF STRUCTURE <ls_b> TO FIELD-SYMBOL(<lv_bp>).
      IF <lv_bp> IS NOT ASSIGNED OR <lv_bp> IS INITIAL.
        CONTINUE.
      ENDIF.
      DATA lv_partner TYPE bu_partner.
      lv_partner = <lv_bp>.
      SELECT SINGLE partner_guid FROM but000
        WHERE partner = @lv_partner INTO @DATA(lv_guid).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      SELECT SINGLE customer FROM cvi_cust_link
        WHERE partner_guid = @lv_guid INTO @DATA(lv_kunnr).
      IF sy-subrc <> 0 OR lv_kunnr IS INITIAL.
        CONTINUE.
      ENDIF.
      CLEAR ls_key.
      ls_key-kunnr   = lv_kunnr.
      ls_key-partner = lv_partner.
      APPEND ls_key TO rt.
    ENDLOOP.

    SORT rt BY kunnr.
    DELETE ADJACENT DUPLICATES FROM rt COMPARING kunnr.

    " The partner behind a customer given by customer number, for the
    " Aadhaar read.
    LOOP AT rt ASSIGNING FIELD-SYMBOL(<ls_r>) WHERE partner IS INITIAL.
      SELECT SINGLE partner_guid FROM cvi_cust_link
        WHERE customer = @<ls_r>-kunnr INTO @DATA(lv_g2).
      IF sy-subrc = 0.
        SELECT SINGLE partner FROM but000
          WHERE partner_guid = @lv_g2 INTO @<ls_r>-partner.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD customer.
    CLEAR es_data.
    " OBJECT_TASK has to be there as well as the number. Without it the
    " extractor answers with an entry that carries no data at all.
    DATA ls_in TYPE cmds_ei_main.
    APPEND VALUE cmds_ei_extern( header-object_task           = gc_task_read
                                 header-object_instance-kunnr = iv_kunnr ) TO ls_in-customers.

    DATA ls_out TYPE cmds_ei_main.
    DATA ls_err TYPE cvis_message.
    TRY.
        cmd_ei_api_extract=>get_data( EXPORTING is_master_data = ls_in
                                      IMPORTING es_master_data = ls_out
                                                es_error       = ls_err ).
      CATCH cx_root INTO DATA(lx).
        RAISE EXCEPTION NEW lcx_dl( |Customer { iv_kunnr } could not be read: { lx->get_text( ) }| ).
    ENDTRY.

    IF ls_err-is_error = abap_true.
      RAISE EXCEPTION NEW lcx_dl( |Customer { iv_kunnr } could not be read: { first_error( ls_err ) }| ).
    ENDIF.
    IF ls_out-customers IS INITIAL.
      RAISE EXCEPTION NEW lcx_dl( |Customer { iv_kunnr } does not exist| ).
    ENDIF.
    es_data = ls_out-customers[ 1 ].
  ENDMETHOD.

  METHOD first_error.
    FIELD-SYMBOLS <lt_msg> TYPE ANY TABLE.
    ASSIGN COMPONENT 'MESSAGES' OF STRUCTURE is_err TO <lt_msg>.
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

  METHOD title_text.
    DATA lv_title TYPE ad_title.
    lv_title = iv_title.
    IF lv_title IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE title_medi FROM tsad3t
      WHERE title = @lv_title AND langu = @sy-langu INTO @rv.
    IF sy-subrc <> 0.
      rv = lv_title.
    ENDIF.
  ENDMETHOD.

  METHOD licence.
    " ZSD_LICENSE_CHK is keyed on the customer alone - WERKS is a field of
    " the record, not part of its key - so there is one row per customer.
    SELECT SINGLE * FROM zsd_license_chk
      WHERE kunnr = @iv_kunnr INTO @rs.
  ENDMETHOD.

  METHOD aadhaar.
    IF iv_partner IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE idnumber FROM but0id
      WHERE partner = @iv_partner AND type = @gc_id_aadhaar INTO @rv.
  ENDMETHOD.

  METHOD contact.
    " The templates carry one contact person, so the first is the one.
    SELECT * FROM knvk
      WHERE kunnr = @iv_kunnr
      ORDER BY parnr
      INTO @rs UP TO 1 ROWS.
    ENDSELECT.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* LCL_ENG - builds the rows
*----------------------------------------------------------------------*
CLASS lcl_eng DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS constructor IMPORTING iv_tmpl TYPE char8.
    METHODS run.
    METHODS head RETURNING VALUE(rt) TYPE tt_cell.
    METHODS rows RETURNING VALUE(rt) TYPE tt_row.
    METHODS log  RETURNING VALUE(rt) TYPE tt_msg.
  PRIVATE SECTION.
    DATA mv_tmpl TYPE char8.
    DATA mt_col  TYPE tt_col.
    DATA mt_row  TYPE tt_row.
    DATA mt_msg  TYPE tt_msg.
    DATA mv_wide TYPE i.

    METHODS add_msg   IMPORTING iv_key TYPE clike iv_type TYPE char1 iv_text TYPE clike.
    METHODS put       IMPORTING iv_col TYPE i iv_val TYPE clike CHANGING cs_row TYPE ty_row.
    METHODS comp      IMPORTING is_any TYPE any iv_fld TYPE clike iv_fmt TYPE clike
                      RETURNING VALUE(rv) TYPE string.
    METHODS empty_row RETURNING VALUE(rs) TYPE ty_row.
    METHODS cust      IMPORTING is_key TYPE lcl_src=>ty_key.
ENDCLASS.

CLASS lcl_eng IMPLEMENTATION.

  METHOD constructor.
    mv_tmpl = iv_tmpl.
    mt_col  = lcl_tmpl=>cols( iv_tmpl ).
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
    rt = mt_msg.
  ENDMETHOD.

  METHOD add_msg.
    " Green is an outcome and nothing else - the same rule the upload's list
    " follows. A remark the read makes on the way is information.
    APPEND VALUE ty_msg(
      icon    = COND #( WHEN iv_type = 'E' THEN icon_red_light
                        WHEN iv_type = 'W' THEN icon_yellow_light
                        WHEN iv_type = 'S' THEN icon_green_light
                        ELSE                    icon_information )
      objkey  = iv_key
      message = iv_text ) TO mt_msg.
  ENDMETHOD.

  METHOD empty_row.
    DO mv_wide TIMES.
      APPEND INITIAL LINE TO rs-cells.
    ENDDO.
  ENDMETHOD.

  METHOD put.
    READ TABLE cs_row-cells ASSIGNING FIELD-SYMBOL(<lv>) INDEX iv_col.
    IF sy-subrc = 0.
      <lv> = iv_val.
    ENDIF.
  ENDMETHOD.

  METHOD comp.
    " A column name that is not a component of the structure it was mapped
    " to is a fault in the map, not in the data - it is reported once and
    " the cell is left empty rather than terminating the run.
    FIELD-SYMBOLS <lv> TYPE any.
    ASSIGN COMPONENT iv_fld OF STRUCTURE is_any TO <lv>.
    IF <lv> IS NOT ASSIGNED.
      RETURN.
    ENDIF.
    rv = lcl_util=>text( iv_value = <lv> iv_fmt = iv_fmt ).
  ENDMETHOD.

  METHOD run.
    DATA(lt_key) = lcl_src=>keys( it_bp = s_bp[] it_kunnr = s_kunnr[] ).
    IF lt_key IS INITIAL.
      add_msg( iv_key = '' iv_type = 'W'
               iv_text = 'Nothing was selected - the file carries the headings only' ).
      RETURN.
    ENDIF.
    LOOP AT lt_key INTO DATA(ls_key).
      IF lines( mt_row ) >= p_max.
        add_msg( iv_key = '' iv_type = 'W'
                 iv_text = |Stopped at { p_max } row(s) - raise "Rows at most" for more| ).
        EXIT.
      ENDIF.
      cust( ls_key ).
    ENDLOOP.
  ENDMETHOD.

  METHOD cust.
    DATA ls_c TYPE cmds_ei_extern.
    TRY.
        lcl_src=>customer( EXPORTING iv_kunnr = is_key-kunnr IMPORTING es_data = ls_c ).
      CATCH lcx_dl INTO DATA(lx).
        DATA(lv_t) = lx->get_text( ).
        add_msg( iv_key = is_key-kunnr iv_type = 'E' iv_text = lv_t ).
        RETURN.
    ENDTRY.

    " The template is chosen by account group, the customers by number, and
    " nothing forces the two to agree. A customer whose own account group is
    " not the one the template is for still downloads - the file simply has
    " that template's layout - but the user is told, because a file whose
    " account group column disagrees with its layout is easy to misread.
    IF p_crt = abap_true AND p_ktokd IS NOT INITIAL.
      DATA(lv_ktokd) = comp( is_any = ls_c-central_data-central-data
                             iv_fld = 'KTOKD' iv_fmt = '' ).
      IF lv_ktokd IS NOT INITIAL AND lv_ktokd <> p_ktokd.
        add_msg( iv_key = is_key-kunnr iv_type = 'W'
                 iv_text = |Account group { lv_ktokd }, but the template is | &&
                           |for { p_ktokd } - the file has the { p_ktokd } layout| ).
      ENDIF.
    ENDIF.

    DATA(ls_lic) = lcl_src=>licence( is_key-kunnr ).
    DATA(lv_adh) = lcl_src=>aadhaar( is_key-partner ).
    DATA(ls_knvk) = lcl_src=>contact( is_key-kunnr ).

    DATA(lt_comp) = ls_c-company_data-company.
    DATA(lt_sale) = ls_c-sales_data-sales.
    DATA ls_comp TYPE cmds_ei_company.
    DATA ls_sale TYPE cmds_ei_sales.

    " One row per company code and sales area the customer has, because
    " that is how the templates are keyed. Nothing there - one row anyway,
    " with those columns empty.
    DATA lv_ci TYPE i.
    DATA lv_si TYPE i.
    DATA(lv_cn) = COND i( WHEN lt_comp IS INITIAL THEN 1 ELSE lines( lt_comp ) ).
    DATA(lv_sn) = COND i( WHEN lt_sale IS INITIAL THEN 1 ELSE lines( lt_sale ) ).

    lv_ci = 1.
    WHILE lv_ci <= lv_cn.
      CLEAR ls_comp.
      READ TABLE lt_comp INTO ls_comp INDEX lv_ci.
      lv_si = 1.
      WHILE lv_si <= lv_sn.
        CLEAR ls_sale.
        READ TABLE lt_sale INTO ls_sale INDEX lv_si.

        IF lines( mt_row ) >= p_max.
          lv_si = lv_sn + 1.
          lv_ci = lv_cn + 1.
          EXIT.
        ENDIF.

        DATA(ls_row) = empty_row( ).
        LOOP AT mt_col INTO DATA(ls_col).
          DATA lv_val TYPE string.
          CLEAR lv_val.

          CASE ls_col-node.
              " A column the template fills with a constant: the
              " transaction code, and the flag that is always X.
            WHEN 'X'.
              lv_val = ls_col-fld.

              " Copying from a reference is an XD01 feature. A customer
              " that exists has no reference, so the column stays empty.
              " N is a column the program does not load (bank details,
              " partner functions, credit fields); it stays empty as well.
            WHEN '-' OR 'N'.
              CLEAR lv_val.

            WHEN 'K'.
              CASE ls_col-fld.
                WHEN 'KUNNR'. lv_val = lcl_util=>text( iv_value = is_key-kunnr iv_fmt = 'AL' ).
                WHEN 'BUKRS'. lv_val = ls_comp-data_key-bukrs.
                WHEN 'VKORG'. lv_val = ls_sale-data_key-vkorg.
                WHEN 'VTWEG'. lv_val = ls_sale-data_key-vtweg.
                WHEN 'SPART'. lv_val = ls_sale-data_key-spart.
                WHEN 'KTOKD'. lv_val = comp( is_any = ls_c-central_data-central-data
                                             iv_fld = 'KTOKD' iv_fmt = '' ).
              ENDCASE.

            WHEN 'C'.
              lv_val = comp( is_any = ls_c-central_data-central-data
                             iv_fld = ls_col-fld iv_fmt = ls_col-fmt ).

            WHEN 'A'.
              lv_val = comp( is_any = ls_c-central_data-address-postal-data
                             iv_fld = ls_col-fld iv_fmt = ls_col-fmt ).
              " The template carries the title text, not the title key.
              IF ls_col-fmt = 'TT' AND lv_val IS NOT INITIAL.
                lv_val = lcl_src=>title_text( lv_val ).
              ENDIF.

            WHEN 'M'.
              CASE ls_col-fld.
                WHEN 'TEL' OR 'MOB'.
                  " R_3_USER is not a flag: SAP reads space and 1 as a
                  " landline and 2 and 3 as a mobile, and refuses anything
                  " else. Testing it against X never matched, so a mobile
                  " came back as a landline.
                  LOOP AT ls_c-central_data-address-communication-phone-phone INTO DATA(ls_ph).
                    DATA(lv_mob) = xsdbool( ls_ph-contact-data-r_3_user CA '23' ).
                    IF xsdbool( ls_col-fld = 'MOB' ) = lv_mob.
                      lv_val = ls_ph-contact-data-telephone.
                      EXIT.
                    ENDIF.
                  ENDLOOP.
                WHEN 'FAX'.
                  LOOP AT ls_c-central_data-address-communication-fax-fax INTO DATA(ls_fx).
                    lv_val = ls_fx-contact-data-fax.
                    EXIT.
                  ENDLOOP.
                WHEN 'SMT'.
                  LOOP AT ls_c-central_data-address-communication-smtp-smtp INTO DATA(ls_sm).
                    lv_val = ls_sm-contact-data-e_mail.
                    EXIT.
                  ENDLOOP.
              ENDCASE.

            WHEN 'B'.
              lv_val = comp( is_any = ls_comp-data iv_fld = ls_col-fld iv_fmt = ls_col-fmt ).

            WHEN 'S'.
              lv_val = comp( is_any = ls_sale-data iv_fld = ls_col-fld iv_fmt = ls_col-fmt ).

            WHEN 'T'.
              " A template that names the tax category is read by
              " category; one that does not is read by position, which is
              " the nth tax classification the customer carries.
              DATA lv_nth TYPE i.
              CLEAR lv_nth.
              IF ls_col-fld(1) = '#'.
                lv_nth = CONV i( ls_col-fld+1 ).
                READ TABLE ls_c-central_data-tax_ind-tax_ind INTO DATA(ls_tx) INDEX lv_nth.
                IF sy-subrc = 0.
                  lv_val = ls_tx-data-taxkd.
                ENDIF.
              ELSE.
                LOOP AT ls_c-central_data-tax_ind-tax_ind INTO ls_tx.
                  IF ls_tx-data_key-tatyp = ls_col-fld.
                    lv_val = ls_tx-data-taxkd.
                    EXIT.
                  ENDIF.
                ENDLOOP.
              ENDIF.

            WHEN 'Z'.
              lv_val = comp( is_any = ls_lic iv_fld = ls_col-fld iv_fmt = ls_col-fmt ).

            WHEN 'P'.
              lv_val = comp( is_any = ls_knvk iv_fld = ls_col-fld iv_fmt = ls_col-fmt ).

            WHEN 'I'.
              lv_val = lv_adh.
          ENDCASE.

          put( EXPORTING iv_col = ls_col-col iv_val = lv_val CHANGING cs_row = ls_row ).
        ENDLOOP.

        APPEND ls_row TO mt_row.
        add_msg( iv_key = is_key-kunnr iv_type = 'S'
                 iv_text = |Row { lines( mt_row ) }: { ls_comp-data_key-bukrs } | &&
                           |{ ls_sale-data_key-vkorg }/{ ls_sale-data_key-vtweg }/{ ls_sale-data_key-spart }| ).
        lv_si = lv_si + 1.
      ENDWHILE.
      lv_ci = lv_ci + 1.
    ENDWHILE.
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* LCL_MAIN - the selection screen, the file, and the log
*----------------------------------------------------------------------*
*----------------------------------------------------------------------*
* The upload half
*   The same template map read the other way round: a cell becomes the
*   field the map names, through the conversion the map carries. Brought
*   over from ZSDS_CUST_MASS_UPLOAD, whose seven hand-written layouts this
*   replaces - none of them matched the workbook Cipla now uses.
*----------------------------------------------------------------------*
CLASS lcl_log DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS add
      IMPORTING iv_row   TYPE i
                iv_kunnr TYPE clike OPTIONAL
                iv_bukrs TYPE clike OPTIONAL
                iv_vkorg TYPE clike OPTIONAL
                iv_type  TYPE bapi_mtype
                iv_text  TYPE clike
                iv_struc TYPE clike OPTIONAL
                iv_fld   TYPE clike OPTIONAL.

    " A creation is logged before its number exists; this puts the number
    " on the lines already written for that row so the list shows it.
    METHODS set_key
      IMPORTING iv_row   TYPE i
                iv_kunnr TYPE clike.

    METHODS has_error
      IMPORTING iv_row    TYPE i
      RETURNING VALUE(rv) TYPE abap_bool.

    " What SAP had against a row, as one text - for a step whose refusal is
    " reported as a remark on the row, not as its failure.
    METHODS errors_of
      IMPORTING iv_row    TYPE i
      RETURNING VALUE(rv) TYPE string.

    METHODS counts
      EXPORTING ev_ok   TYPE i
                ev_err  TYPE i
                ev_skip TYPE i.

    METHODS display.
  PRIVATE SECTION.
    DATA mt_msg TYPE tt_ulog.
ENDCLASS.


CLASS lcl_log IMPLEMENTATION.

  METHOD add.
    APPEND VALUE ty_ulog(
      " A green light is an OUTCOME and nothing else. The lines that say what
      " the program noticed on the way used to wear one too, so a row that
      " failed showed green and red together and read as though half of it
      " had worked.
      icon    = COND #( WHEN iv_type = 'E' OR iv_type = 'A' THEN icon_red_light
                        WHEN iv_type = 'W'                  THEN icon_yellow_light
                        WHEN iv_type = 'S'                  THEN icon_green_light
                        ELSE                                     icon_information )
      xlsrow  = iv_row
      kunnr   = iv_kunnr
      bukrs   = iv_bukrs
      vkorg   = iv_vkorg
      msgty   = iv_type
      struc   = iv_struc
      fldnm   = iv_fld
      message = iv_text ) TO mt_msg.
  ENDMETHOD.

  METHOD set_key.
    IF iv_kunnr IS INITIAL.
      RETURN.
    ENDIF.
    LOOP AT mt_msg ASSIGNING FIELD-SYMBOL(<ls_m>) WHERE xlsrow = iv_row.
      IF <ls_m>-kunnr IS INITIAL.
        <ls_m>-kunnr = iv_kunnr.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD has_error.
    rv = xsdbool( line_exists( mt_msg[ xlsrow = iv_row msgty = 'E' ] )
               OR line_exists( mt_msg[ xlsrow = iv_row msgty = 'A' ] ) ).
  ENDMETHOD.

  METHOD errors_of.
    CLEAR rv.
    LOOP AT mt_msg INTO DATA(ls_m) WHERE xlsrow = iv_row AND ( msgty = 'E' OR msgty = 'A' OR msgty = 'X' ).
      rv = COND #( WHEN rv IS INITIAL THEN CONV string( ls_m-message ) ELSE |{ rv } / { ls_m-message }| ).
    ENDLOOP.
  ENDMETHOD.

  METHOD counts.
    " Three outcomes, not two. A row is OK because something was DONE to it
    " and said so, not merely because nothing went wrong, and a line written
    " against row 0 is about the run rather than about a row.
    DATA lt_bad TYPE SORTED TABLE OF i WITH UNIQUE KEY table_line.
    DATA lt_win TYPE SORTED TABLE OF i WITH UNIQUE KEY table_line.
    DATA lt_all TYPE SORTED TABLE OF i WITH UNIQUE KEY table_line.
    LOOP AT mt_msg INTO DATA(ls).
      IF ls-xlsrow <= 0.
        CONTINUE.
      ENDIF.
      INSERT ls-xlsrow INTO TABLE lt_all.
      IF ls-msgty = 'E' OR ls-msgty = 'A'.
        INSERT ls-xlsrow INTO TABLE lt_bad.
      ELSEIF ls-msgty = 'S'.
        INSERT ls-xlsrow INTO TABLE lt_win.
      ENDIF.
    ENDLOOP.
    ev_err = lines( lt_bad ).
    LOOP AT lt_bad INTO DATA(lv_b).
      DELETE lt_win WHERE table_line = lv_b.
    ENDLOOP.
    ev_ok   = lines( lt_win ).
    ev_skip = lines( lt_all ) - ev_err - ev_ok.
  ENDMETHOD.

  METHOD display.
    IF mt_msg IS INITIAL.
      " Every way a run can end writes something here first, so this says
      " only what it knows rather than diagnosing a file it never read.
      MESSAGE 'The run ended without a single message - please send the file in.'
              TYPE 'S' DISPLAY LIKE 'W'.
      RETURN.
    ENDIF.
    DATA lo_alv TYPE REF TO cl_salv_table.
    TRY.
        cl_salv_table=>factory( IMPORTING r_salv_table = lo_alv
                                CHANGING  t_table      = mt_msg ).
        lo_alv->get_functions( )->set_all( abap_true ).
        lo_alv->get_columns( )->set_optimize( abap_true ).
        DATA(lo_cols) = lo_alv->get_columns( ).
        lo_cols->get_column( 'ICON' )->set_short_text( 'Status' ).
        lo_cols->get_column( 'XLSROW' )->set_short_text( 'Excel row' ).
        lo_cols->get_column( 'STRUC' )->set_short_text( 'Structure' ).
        lo_cols->get_column( 'FLDNM' )->set_short_text( 'Field' ).
        lo_alv->display( ).
      CATCH cx_salv_msg cx_salv_not_found.
        LOOP AT mt_msg INTO DATA(ls_m).
          WRITE: / ls_m-xlsrow, ls_m-msgty, ls_m-message.
        ENDLOOP.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.


CLASS lcl_cfg DEFINITION FINAL CREATE PRIVATE.
  PUBLIC SECTION.
    CLASS-METHODS get RETURNING VALUE(ro) TYPE REF TO lcl_cfg.

    METHODS cust_exists IMPORTING VALUE(iv_kunnr) TYPE kunnr
                        RETURNING VALUE(rv)       TYPE abap_bool.

    " The Business Partner behind a customer, through the CVI link. A change
    " has to name the partner it is changing, otherwise the API reads the
    " request as a creation and asks for a number.
    " The country of the address the customer already has. A postal code is
    " checked against its country's rules, so a row that changes the one
    " without naming the other has to carry it.
    METHODS cust_land1  IMPORTING VALUE(iv_kunnr) TYPE kunnr
                        RETURNING VALUE(rv)       TYPE land1.

    METHODS cust_guid   IMPORTING VALUE(iv_kunnr) TYPE kunnr
                        RETURNING VALUE(rv)       TYPE bu_partner_guid.
    METHODS cust_bp     IMPORTING VALUE(iv_kunnr) TYPE kunnr
                        RETURNING VALUE(rv)       TYPE bu_partner.

    " CVI customising: which business partner grouping and which BP roles a
    " customer account group creates. Maintained with SM30, views
    " CVIV_CUST_TO_BP1 and CVIV_CUST_TO_BP2. A creation must state the
    " grouping - it is what gives the new partner its number range.
    " The customer number that ended up behind a GUID we created.
    METHODS cust_by_guid IMPORTING VALUE(iv_guid) TYPE bu_partner_guid
                         RETURNING VALUE(rv)      TYPE kunnr.
    " The business partner behind the same GUID. Unless the grouping is
    " flagged for the same number in CVIC_CUST_TO_BP1, the partner is
    " numbered from its own range and does not match the customer - so the
    " run has to say which one it is.
    METHODS bp_by_guid   IMPORTING VALUE(iv_guid) TYPE bu_partner_guid
                         RETURNING VALUE(rv)      TYPE bu_partner.

    " The key column asks for a customer, but a user working in BP sees the
    " partner number and the two are only the same where the grouping is
    " flagged for it. A number that is not a customer is therefore tried as
    " a partner, and the customer behind it is what the row is applied to.
    METHODS cust_of
      IMPORTING VALUE(iv_in) TYPE kunnr
      EXPORTING ev_kunnr     TYPE kunnr
                ev_from_bp   TYPE bu_partner.

    METHODS bp_group    IMPORTING iv_ktokd  TYPE clike
                        RETURNING VALUE(rv) TYPE bu_group.
    TYPES tt_role TYPE STANDARD TABLE OF bu_role WITH EMPTY KEY.
    METHODS bp_roles    IMPORTING iv_ktokd  TYPE clike
                        RETURNING VALUE(rt) TYPE tt_role.

    " The API does not take a "modify" task on the customer side, so every
    " node has to say insert or update. These answer which one it is.
    " By value, not by reference: a by-reference parameter demands an actual
    " parameter of exactly the same type, and these are called with whatever
    " the row happened to give.
    METHODS has_knb1    IMPORTING VALUE(iv_kunnr) TYPE kunnr
                                  VALUE(iv_bukrs) TYPE bukrs
                        RETURNING VALUE(rv)       TYPE abap_bool.
    METHODS has_knvv    IMPORTING VALUE(iv_kunnr) TYPE kunnr
                                  VALUE(iv_vkorg) TYPE vkorg
                                  VALUE(iv_vtweg) TYPE vtweg
                                  VALUE(iv_spart) TYPE spart
                        RETURNING VALUE(rv)       TYPE abap_bool.
    METHODS has_knvi    IMPORTING VALUE(iv_kunnr) TYPE kunnr
                                  VALUE(iv_aland) TYPE land1
                                  VALUE(iv_tatyp) TYPE tatyp
                        RETURNING VALUE(rv)       TYPE abap_bool.
    METHODS has_role    IMPORTING VALUE(iv_partner) TYPE bu_partner
                                  VALUE(iv_role)    TYPE bu_role
                        RETURNING VALUE(rv)         TYPE abap_bool.
    METHODS has_ident   IMPORTING VALUE(iv_partner) TYPE bu_partner
                                  VALUE(iv_cat)     TYPE bu_id_type
                        RETURNING VALUE(rv)         TYPE abap_bool.

    " Title text -> title key (ADRC-TITLE). The templates carry the text
    " ("Company", "Mr."), the API wants the key.
    METHODS title_key   IMPORTING iv_text   TYPE clike
                        RETURNING VALUE(rv) TYPE ad_title.

    " Departure country for the tax classification. KNVI-ALAND is the
    " country of the sales organisation's company code, not the customer's.
    METHODS aland_of    IMPORTING iv_vkorg  TYPE vkorg
                        RETURNING VALUE(rv) TYPE land1.

    " Nth configured tax category for a country, in TSTL-LFDNR order. This
    " is what TAXKD_01..TAXKD_05 mean on the positional tabs.
    METHODS tax_cat_nth IMPORTING iv_aland  TYPE land1
                                  iv_nth    TYPE i
                        RETURNING VALUE(rv) TYPE tatyp.

    METHODS tax_cat_ok  IMPORTING iv_aland  TYPE land1
                                  iv_tatyp  TYPE tatyp
                        RETURNING VALUE(rv) TYPE abap_bool.

    " Check table of customer group 3. The API reports a failed check as a
    " bare "Entry X does not exist in TVV3", which says neither which field
    " nor where the value came from - so the value is checked here first.
    METHODS ok_kvgr3    IMPORTING iv        TYPE clike
                        RETURNING VALUE(rv) TYPE abap_bool.

    " Sales areas of a customer whose STORED customer group 3 is no longer
    " in TVV3. The API validates the whole customer, so one such row blocks
    " every update of that customer until it is corrected.
    TYPES: BEGIN OF ty_bad_sa,
             vkorg TYPE vkorg,
             vtweg TYPE vtweg,
             spart TYPE spart,
             kvgr3 TYPE kvgr3,
           END OF ty_bad_sa,
           tt_bad_sa TYPE STANDARD TABLE OF ty_bad_sa WITH EMPTY KEY.
    METHODS bad_kvgr3   IMPORTING VALUE(iv_kunnr) TYPE kunnr
                        RETURNING VALUE(rt)       TYPE tt_bad_sa.

    METHODS ok_ktokd    IMPORTING iv        TYPE clike
                        RETURNING VALUE(rv) TYPE abap_bool.

    " The company code and sales area a row copies from - XD01's "reference"
    " columns. Read only: what is copied goes to the API like any other value.
    " Tax numbers belong to the business partner (DFKKBPTAXNUM), filed by
    " tax number category (TFKTAXNUMTYPE); CVI copies them to KNA1-STCD*.
    METHODS tax_type_ok IMPORTING VALUE(iv_type) TYPE bptaxtype
                        RETURNING VALUE(rv)      TYPE abap_bool.
    " The categories a country has, for the message when one is missing.
    METHODS tax_types_of IMPORTING VALUE(iv_land) TYPE land1
                         RETURNING VALUE(rv)      TYPE string.
    " The number a partner holds under a category; RV says whether it has one.
    METHODS taxnum_of   IMPORTING VALUE(iv_partner) TYPE bu_partner
                                  VALUE(iv_type)    TYPE bptaxtype
                        EXPORTING ev_num            TYPE bptaxnum
                                  ev_numxl          TYPE bptaxnumxl
                        RETURNING VALUE(rv)         TYPE abap_bool.

    " A digits-only code as the check table of TAB-FLD knows it: "1" stays
    " "1" when that key exists, becomes "01" when only that one does.
    METHODS code_padded IMPORTING iv_tab    TYPE clike
                                  iv_fld    TYPE clike
                                  iv_val    TYPE string
                                  iv_len    TYPE i
                        RETURNING VALUE(rv) TYPE string.

    METHODS ref_knb1    IMPORTING VALUE(iv_kunnr) TYPE kunnr
                                  VALUE(iv_bukrs) TYPE bukrs
                        RETURNING VALUE(rs)       TYPE knb1.

    " ---- SAP Credit Management, for the credit limit template ----------
    TYPES tt_bukrs TYPE STANDARD TABLE OF bukrs WITH EMPTY KEY.
    TYPES: BEGIN OF ty_sarea,
             vkorg TYPE vkorg,
             vtweg TYPE vtweg,
             spart TYPE spart,
           END OF ty_sarea,
           tt_sarea TYPE STANDARD TABLE OF ty_sarea WITH EMPTY KEY.
    TYPES: BEGIN OF ty_csgm,
             sgmnt   TYPE ukm_credit_sgmnt,
             amount  TYPE ty_dec,
             blocked TYPE abap_bool,
           END OF ty_csgm,
           tt_csgm TYPE STANDARD TABLE OF ty_csgm WITH EMPTY KEY.
    " Credit control area <-> credit segment (UKM_KKBER2SGM, 1:1 at Cipla).
    METHODS segment_of   IMPORTING VALUE(iv_kkber) TYPE kkber
                         RETURNING VALUE(rv)       TYPE ukm_credit_sgmnt.
    METHODS kkber_of     IMPORTING VALUE(iv_sgmnt) TYPE ukm_credit_sgmnt
                         RETURNING VALUE(rv)       TYPE kkber.
    METHODS segment_curr IMPORTING VALUE(iv_sgmnt) TYPE ukm_credit_sgmnt
                         RETURNING VALUE(rv)       TYPE waers.
    METHODS segments_of  IMPORTING VALUE(iv_partner) TYPE bu_partner
                         RETURNING VALUE(rt)         TYPE tt_csgm.
    " CRED_LIM_REQ is where SAP keeps a limit waiting for approval.
    METHODS stored_limit
      IMPORTING VALUE(iv_partner) TYPE bu_partner
                VALUE(iv_sgmnt)   TYPE ukm_credit_sgmnt
      EXPORTING ev_limit          TYPE ty_dec
                ev_block          TYPE abap_bool
                ev_found          TYPE abap_bool
                ev_requested      TYPE ty_dec.
    METHODS stored_risk  IMPORTING VALUE(iv_partner) TYPE bu_partner
                         RETURNING VALUE(rv)         TYPE string.
    " A value against the check table the dictionary gives TAB-FLD.
    METHODS value_ok     IMPORTING iv_tab    TYPE clike
                                   iv_fld    TYPE clike
                                   iv_val    TYPE string
                         RETURNING VALUE(rv) TYPE abap_bool.
    METHODS kkber_bukrs  IMPORTING VALUE(iv_kkber) TYPE kkber
                         RETURNING VALUE(rt)       TYPE tt_bukrs.
    METHODS cust_bukrs   IMPORTING VALUE(iv_kunnr) TYPE kunnr
                         RETURNING VALUE(rt)       TYPE tt_bukrs.
    METHODS cust_sales   IMPORTING VALUE(iv_kunnr) TYPE kunnr
                         RETURNING VALUE(rt)       TYPE tt_sarea.
    METHODS ref_knvv    IMPORTING VALUE(iv_kunnr) TYPE kunnr
                                  VALUE(iv_vkorg) TYPE vkorg
                                  VALUE(iv_vtweg) TYPE vtweg
                                  VALUE(iv_spart) TYPE spart
                        RETURNING VALUE(rs)       TYPE knvv.

  PRIVATE SECTION.
    CLASS-DATA mo TYPE REF TO lcl_cfg.

    TYPES: BEGIN OF ty_tstl,
             talnd TYPE land1,
             lfdnr TYPE n LENGTH 3,
             tatyp TYPE tatyp,
           END OF ty_tstl.

    DATA mt_tstl  TYPE SORTED TABLE OF ty_tstl
                       WITH NON-UNIQUE KEY talnd lfdnr.
    DATA mt_ktokd TYPE SORTED TABLE OF ktokd WITH UNIQUE KEY table_line.
    DATA mt_kvgr3 TYPE SORTED TABLE OF kvgr3 WITH UNIQUE KEY table_line.

    TYPES: BEGIN OF ty_g2b, ktokd TYPE ktokd, grouping TYPE bu_group, END OF ty_g2b,
           BEGIN OF ty_r2b, ktokd TYPE ktokd, role     TYPE bu_role,  END OF ty_r2b.
    DATA mt_g2b TYPE SORTED TABLE OF ty_g2b WITH UNIQUE KEY ktokd.
    DATA mt_r2b TYPE SORTED TABLE OF ty_r2b WITH NON-UNIQUE KEY ktokd.

    TYPES: BEGIN OF ty_pad,
             tab TYPE tabname,
             fld TYPE fieldname,
             val TYPE string,
             out TYPE string,
           END OF ty_pad.
    DATA mt_pad TYPE HASHED TABLE OF ty_pad WITH UNIQUE KEY tab fld val.

    METHODS constructor.
ENDCLASS.


CLASS lcl_cfg IMPLEMENTATION.

  METHOD get.
    IF mo IS INITIAL.
      mo = NEW lcl_cfg( ).
    ENDIF.
    ro = mo.
  ENDMETHOD.

  METHOD constructor.
    " MT_TSTL is NON-UNIQUE, so it can be filled directly.
    SELECT talnd, lfdnr, tatyp FROM tstl
      INTO CORRESPONDING FIELDS OF TABLE @mt_tstl.

    " Everything below is declared WITH UNIQUE KEY. Filling such a table
    " from a result set that contains duplicates raises ITAB_DUPLICATE_KEY,
    " which is a short dump and not catchable - so duplicates are removed
    " before the move, never after.
    "
    " These config tables are keyed on the code today, so DISTINCT is
    " belt and braces. The supplier program dumped on exactly this pattern
    " against T052, which does hold several rows per code.
    SELECT DISTINCT ktokd FROM t077d INTO TABLE @mt_ktokd.
    SELECT DISTINCT kvgr3 FROM tvv3 INTO TABLE @mt_kvgr3.

    " Keyed on the account group alone. Should the customising ever map one
    " account group to two groupings, INSERT reports it with SY-SUBRC 4 and
    " the first wins, instead of dumping on a duplicate key.
    SELECT account_group AS ktokd, grouping
      FROM cvic_cust_to_bp1 INTO TABLE @DATA(lt_g2b).
    LOOP AT lt_g2b INTO DATA(ls_g2b).
      INSERT VALUE ty_g2b( ktokd    = ls_g2b-ktokd
                           grouping = ls_g2b-grouping ) INTO TABLE mt_g2b.
    ENDLOOP.

    SELECT account_group AS ktokd, role
      FROM cvic_cust_to_bp2 INTO CORRESPONDING FIELDS OF TABLE @mt_r2b.
  ENDMETHOD.

  METHOD cust_exists.
    SELECT SINGLE @abap_true FROM kna1 WHERE kunnr = @iv_kunnr INTO @rv.
  ENDMETHOD.

  METHOD cust_land1.
    IF iv_kunnr IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE land1 FROM kna1 WHERE kunnr = @iv_kunnr INTO @rv.
  ENDMETHOD.

  METHOD cust_guid.
    SELECT SINGLE partner_guid FROM cvi_cust_link
      WHERE customer = @iv_kunnr INTO @rv.
  ENDMETHOD.

  METHOD bp_by_guid.
    IF iv_guid IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE partner FROM but000
      WHERE partner_guid = @iv_guid INTO @rv.
  ENDMETHOD.

  METHOD cust_of.
    CLEAR: ev_kunnr, ev_from_bp.
    IF iv_in IS INITIAL.
      RETURN.
    ENDIF.

    " A customer number wins - that is what the column asks for, and the
    " same digits can be a customer and, separately, someone else's partner.
    IF cust_exists( iv_in ) = abap_true.
      ev_kunnr = iv_in.
      RETURN.
    ENDIF.

    " BUT000-PARTNER and KNA1-KUNNR are both CHAR 10 with the ALPHA exit,
    " so the number as it stands can be looked up either way round.
    SELECT SINGLE partner_guid FROM but000
      WHERE partner = @iv_in INTO @DATA(lv_guid).
    IF sy-subrc <> 0 OR lv_guid IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE customer FROM cvi_cust_link
      WHERE partner_guid = @lv_guid INTO @ev_kunnr.
    IF ev_kunnr IS NOT INITIAL.
      ev_from_bp = iv_in.
    ENDIF.
  ENDMETHOD.

  METHOD cust_bp.
    SELECT SINGLE b~partner FROM but000 AS b
      INNER JOIN cvi_cust_link AS l ON l~partner_guid = b~partner_guid
      WHERE l~customer = @iv_kunnr INTO @rv.
  ENDMETHOD.

  METHOD has_knb1.
    SELECT SINGLE @abap_true FROM knb1
      WHERE kunnr = @iv_kunnr AND bukrs = @iv_bukrs INTO @rv.
  ENDMETHOD.

  METHOD has_knvv.
    SELECT SINGLE @abap_true FROM knvv
      WHERE kunnr = @iv_kunnr AND vkorg = @iv_vkorg
        AND vtweg = @iv_vtweg AND spart = @iv_spart INTO @rv.
  ENDMETHOD.

  METHOD has_knvi.
    SELECT SINGLE @abap_true FROM knvi
      WHERE kunnr = @iv_kunnr AND aland = @iv_aland AND tatyp = @iv_tatyp INTO @rv.
  ENDMETHOD.

  METHOD has_role.
    IF iv_partner IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE @abap_true FROM but100
      WHERE partner = @iv_partner AND rltyp = @iv_role INTO @rv.
  ENDMETHOD.

  METHOD has_ident.
    IF iv_partner IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE @abap_true FROM but0id
      WHERE partner = @iv_partner AND type = @iv_cat INTO @rv.
  ENDMETHOD.

  METHOD title_key.
    DATA(lv_t) = to_upper( condense( CONV string( iv_text ) ) ).
    IF lv_t IS INITIAL.
      RETURN.
    ENDIF.
    " Already a key (numeric, e.g. 0003) - take it as given.
    IF lv_t CO '0123456789'.
      rv = |{ lv_t ALPHA = IN WIDTH = 4 }|.
      RETURN.
    ENDIF.
    " Compared through a field of the column's own type: a text of the file
    " that is longer than the column is no title, and handed to the
    " database as it is it stops the program (SAPSQL_DATA_LOSS).
    DATA lv_tm TYPE tsad3t-title_medi.
    CLEAR lv_tm.
    IF strlen( lv_t ) > lcl_util=>char_len( lv_tm ).
      RETURN.
    ENDIF.
    lv_tm = lv_t.
    SELECT SINGLE title FROM tsad3t
      WHERE langu = @sy-langu AND title_medi = @lv_tm
      INTO @rv.
    IF sy-subrc <> 0.
      SELECT SINGLE title FROM tsad3t
        WHERE title_medi = @lv_tm
        INTO @rv.
    ENDIF.
  ENDMETHOD.

  METHOD aland_of.
    DATA lv_bukrs TYPE bukrs.
    SELECT SINGLE bukrs FROM tvko WHERE vkorg = @iv_vkorg INTO @lv_bukrs.
    IF sy-subrc = 0.
      SELECT SINGLE land1 FROM t001 WHERE bukrs = @lv_bukrs INTO @rv.
    ENDIF.
  ENDMETHOD.

  METHOD tax_cat_nth.
    DATA lv_n TYPE i.
    LOOP AT mt_tstl INTO DATA(ls) WHERE talnd = iv_aland.
      lv_n = lv_n + 1.
      IF lv_n = iv_nth.
        rv = ls-tatyp.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD tax_cat_ok.
    rv = xsdbool( line_exists( mt_tstl[ talnd = iv_aland tatyp = iv_tatyp ] ) ).
  ENDMETHOD.

  METHOD cust_by_guid.
    IF iv_guid IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE customer FROM cvi_cust_link
      WHERE partner_guid = @iv_guid INTO @rv.
  ENDMETHOD.

  METHOD bp_group.
    rv = VALUE #( mt_g2b[ ktokd = CONV ktokd( iv_ktokd ) ]-grouping OPTIONAL ).
  ENDMETHOD.

  METHOD bp_roles.
    LOOP AT mt_r2b INTO DATA(ls_r) WHERE ktokd = iv_ktokd.
      APPEND ls_r-role TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD ok_kvgr3.
    rv = xsdbool( line_exists( mt_kvgr3[ table_line = iv ] ) ).
  ENDMETHOD.

  METHOD bad_kvgr3.
    SELECT vkorg, vtweg, spart, kvgr3 FROM knvv
      WHERE kunnr = @iv_kunnr AND kvgr3 <> @space
      INTO TABLE @DATA(lt_sa).
    LOOP AT lt_sa INTO DATA(ls_sa).
      IF ok_kvgr3( ls_sa-kvgr3 ) = abap_false.
        APPEND CORRESPONDING #( ls_sa ) TO rt.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD ok_ktokd.
    rv = xsdbool( line_exists( mt_ktokd[ table_line = iv ] ) ).
  ENDMETHOD.

  METHOD code_padded.
    rv = iv_val.
    IF iv_val IS INITIAL OR iv_val CN '0123456789' OR strlen( iv_val ) >= iv_len OR iv_len > 10.
      RETURN.
    ENDIF.
    DATA: lv_tab TYPE tabname,
          lv_fld TYPE fieldname.
    lv_tab = iv_tab.
    lv_fld = iv_fld.
    READ TABLE mt_pad INTO DATA(ls_pad) WITH TABLE KEY tab = lv_tab fld = lv_fld val = iv_val.
    IF sy-subrc = 0.
      rv = ls_pad-out.
      RETURN.
    ENDIF.

    DATA(lv_pad) = iv_val.
    WHILE strlen( lv_pad ) < iv_len.
      lv_pad = |0{ lv_pad }|.
    ENDWHILE.

    " The field's check table, from the dictionary. Its key field carries the
    " field's own name (TVSB-VSBED, TVKT-KTGRD, T151-KDGRP); where it does
    " not, the dynamic read fails and the value is left as it is.
    DATA: lv_obj   TYPE ddobjname,
          lv_lfld  TYPE dfies-lfieldname,
          ls_dfies TYPE dfies.
    lv_obj  = lv_tab.
    lv_lfld = lv_fld.
    CALL FUNCTION 'DDIF_FIELDINFO_GET'
      EXPORTING
        tabname    = lv_obj
        lfieldname = lv_lfld
      IMPORTING
        dfies_wa   = ls_dfies
      EXCEPTIONS
        OTHERS     = 1.
    " A value longer than the field is in no check table, and the database
    " does not answer such a comparison - it stops the program (see VALUE_OK).
    IF sy-subrc = 0 AND ls_dfies-checktable IS NOT INITIAL AND ls_dfies-checktable <> '*'
       AND strlen( iv_val ) <= CONV i( ls_dfies-leng ) AND strlen( lv_pad ) <= CONV i( ls_dfies-leng ).
      DATA(lv_ct) = CONV string( ls_dfies-checktable ).
      " Digits only, checked above - safe to write as literals.
      DATA(lv_w_raw) = |{ lv_fld } = '{ iv_val }'|.
      DATA(lv_w_pad) = |{ lv_fld } = '{ lv_pad }'|.
      DATA: lv_raw TYPE abap_bool,
            lv_hit TYPE abap_bool.
      TRY.
          SELECT SINGLE @abap_true FROM (lv_ct) WHERE (lv_w_raw) INTO @lv_raw.
          IF lv_raw = abap_false.
            SELECT SINGLE @abap_true FROM (lv_ct) WHERE (lv_w_pad) INTO @lv_hit.
            IF lv_hit = abap_true.
              rv = lv_pad.
            ENDIF.
          ENDIF.
        CATCH cx_sy_dynamic_osql_error.
          rv = iv_val.
        CATCH cx_sy_open_sql_error.
          rv = iv_val.
      ENDTRY.
    ENDIF.
    INSERT VALUE #( tab = lv_tab fld = lv_fld val = iv_val out = rv ) INTO TABLE mt_pad.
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

  METHOD segment_of.
    SELECT SINGLE credit_sgmnt FROM ukm_kkber2sgm WHERE kkber = @iv_kkber INTO @rv.
  ENDMETHOD.

  METHOD kkber_of.
    SELECT SINGLE kkber FROM ukm_kkber2sgm WHERE credit_sgmnt = @iv_sgmnt INTO @rv.
  ENDMETHOD.

  METHOD segment_curr.
    SELECT SINGLE currency FROM ukmcred_sgm0c WHERE credit_sgmnt = @iv_sgmnt INTO @rv.
  ENDMETHOD.

  METHOD segments_of.
    IF iv_partner IS INITIAL.
      RETURN.
    ENDIF.
    SELECT credit_sgmnt AS sgmnt, credit_limit AS amount, xblocked AS blocked
      FROM ukmbp_cms_sgm WHERE partner = @iv_partner
      ORDER BY credit_sgmnt INTO CORRESPONDING FIELDS OF TABLE @rt.
  ENDMETHOD.

  METHOD stored_limit.
    CLEAR: ev_limit, ev_block, ev_found, ev_requested.
    SELECT SINGLE credit_limit, xblocked, cred_lim_req FROM ukmbp_cms_sgm
      WHERE partner = @iv_partner AND credit_sgmnt = @iv_sgmnt
      INTO (@ev_limit, @ev_block, @ev_requested).
    ev_found = xsdbool( sy-subrc = 0 ).
  ENDMETHOD.

  METHOD stored_risk.
    DATA lv_r TYPE ukm_s_bp_cms-risk_class.
    SELECT SINGLE risk_class FROM ukmbp_cms WHERE partner = @iv_partner INTO @lv_r.
    rv = lv_r.
  ENDMETHOD.

  METHOD value_ok.
    rv = abap_true.
    IF iv_val IS INITIAL.
      RETURN.
    ENDIF.
    DATA: lv_obj   TYPE ddobjname,
          lv_lfld  TYPE dfies-lfieldname,
          ls_dfies TYPE dfies.
    lv_obj  = iv_tab.
    lv_lfld = iv_fld.
    CALL FUNCTION 'DDIF_FIELDINFO_GET'
      EXPORTING
        tabname    = lv_obj
        lfieldname = lv_lfld
      IMPORTING
        dfies_wa   = ls_dfies
      EXCEPTIONS
        OTHERS     = 1.
    IF sy-subrc <> 0 OR ls_dfies-checktable IS INITIAL OR ls_dfies-checktable = '*'.
      RETURN.
    ENDIF.
    " A value longer than its field cannot be in the check table. Handed to
    " the database all the same, it is not answered "no" but stops the
    " program: SAPSQL_DATA_LOSS "Data was lost while copying a value" (CRS,
    " 22.12.2026 - interest indicator "ADD" against T056-VZSKZ, two long).
    IF strlen( iv_val ) > CONV i( ls_dfies-leng ).
      rv = abap_false.
      RETURN.
    ENDIF.
    DATA(lv_ct) = CONV string( ls_dfies-checktable ).
    DATA(lv_v) = iv_val.
    REPLACE ALL OCCURRENCES OF `'` IN lv_v WITH `''`.
    " The check table's key field carries the field's own name (T052-ZTERM,
    " T056-VZSKZ, UKM_RISK_CL-RISK_CLASS); where it does not, the read
    " fails and the value is left for the API to judge.
    DATA(lv_w) = |{ ls_dfies-fieldname } = '{ lv_v }'|.
    DATA lv_hit TYPE abap_bool.
    TRY.
        SELECT SINGLE @abap_true FROM (lv_ct) WHERE (lv_w) INTO @lv_hit.
        rv = lv_hit.
      CATCH cx_sy_dynamic_osql_error.
        rv = abap_true.
      CATCH cx_sy_open_sql_error.
        " The database refused the comparison itself: the value is left
        " for the API to judge, as for a table that cannot be read.
        rv = abap_true.
    ENDTRY.
  ENDMETHOD.

  METHOD kkber_bukrs.
    SELECT bukrs FROM t001 WHERE kkber = @iv_kkber ORDER BY bukrs INTO TABLE @rt.
  ENDMETHOD.

  METHOD cust_bukrs.
    SELECT bukrs FROM knb1 WHERE kunnr = @iv_kunnr ORDER BY bukrs INTO TABLE @rt.
  ENDMETHOD.

  METHOD cust_sales.
    SELECT vkorg, vtweg, spart FROM knvv WHERE kunnr = @iv_kunnr
      ORDER BY vkorg, vtweg, spart INTO TABLE @rt.
  ENDMETHOD.

  METHOD ref_knb1.
    SELECT SINGLE * FROM knb1
      WHERE kunnr = @iv_kunnr AND bukrs = @iv_bukrs INTO @rs.
  ENDMETHOD.

  METHOD ref_knvv.
    SELECT SINGLE * FROM knvv
      WHERE kunnr = @iv_kunnr AND vkorg = @iv_vkorg
        AND vtweg = @iv_vtweg AND spart = @iv_spart INTO @rs.
  ENDMETHOD.

ENDCLASS.


CLASS lcl_cvis DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS constructor IMPORTING io_log TYPE REF TO lcl_log.
    METHODS post
      IMPORTING is_data   TYPE cvis_ei_extern
                iv_row    TYPE i
                iv_kunnr  TYPE clike
      RETURNING VALUE(rv) TYPE abap_bool.
  PRIVATE SECTION.
    DATA mo_log TYPE REF TO lcl_log.

    " The business partner keeps a global memory for the logical unit of work
    " that has just been closed - including the save mode. A COMMIT does not
    " clear it, and the next row is then refused with "Parameter IV_X_SAVE is
    " ' ' for FM BUPA_CREATE_FROM_DATA. It should be 'A'". Initialising the
    " memory gives every row a clean start.
    METHODS reset_bp.
ENDCLASS.


CLASS lcl_cvis IMPLEMENTATION.

  METHOD constructor.
    mo_log = io_log.
  ENDMETHOD.

  METHOD reset_bp.
    TRY.
        CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
      CATCH cx_sy_dyn_call_illegal_func.
        RETURN.
    ENDTRY.
  ENDMETHOD.

  METHOD post.
    rv = abap_true.

    " ---- 0. a change names the partner by its GUID. A customer that has
    "         no business partner has none, and SAP answers such a row with
    "         "Business partner GUID is blank" (R11 119), which names neither
    "         the customer nor the cure (seen in the supplier program,
    "         Cipla, CRS, 15.12.2026).
    IF is_data-partner-header-object_task = gc_u
       AND is_data-partner-header-object_instance-bpartnerguid IS INITIAL
       AND is_data-partner-header-object_instance-bpartner IS INITIAL.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E'
                   iv_text = |Customer { iv_kunnr } has no business partner linked to it (CVI_CUST_LINK) - | &&
                             |SAP cannot change it through the business partner interface. Synchronise the | &&
                             |customer to a business partner first (MDS_LOAD_COCKPIT), then upload the row again| ).
      rv = abap_false.
      RETURN.
    ENDIF.

    " ---- 1. validate. ET_RETURN_MAP carries BAPISTRUCNAME / BAPIFLDNM so
    "         the user can be pointed at the offending template column.
    DATA lt_map TYPE mdg_bs_bp_msgmap_t.
    TRY.
        cl_md_bp_maintain=>validate_single(
          EXPORTING i_data        = is_data
          IMPORTING et_return_map = lt_map ).
      CATCH cx_root INTO DATA(lx1).
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E'
                     iv_text = |Validation failed: { lx1->get_text( ) }| ).
        rv = abap_false.
        RETURN.
    ENDTRY.

    LOOP AT lt_map INTO DATA(ls_map) WHERE type CA 'EAX'.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr
                   iv_type  = ls_map-type
                   iv_text  = ls_map-message
                   iv_struc = ls_map-bapistrucname
                   iv_fld   = ls_map-bapifldnm ).
      rv = abap_false.
    ENDLOOP.
    IF rv = abap_false.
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
        ROLLBACK WORK.
        reset_bp( ).
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E'
                     iv_text = |Maintain failed: { lx2->get_text( ) }| ).
        rv = abap_false.
        RETURN.
    ENDTRY.

    " BAPIRETM lines carry a nested message table. Read it generically so a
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
          mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr
                       iv_type = ls_r2-type iv_text = ls_r2-message
                       iv_fld  = ls_r2-field ).
          rv = abap_false.
        ENDIF.
      ENDLOOP.
    ENDLOOP.

    IF rv = abap_false.
      ROLLBACK WORK.
      reset_bp( ).
      RETURN.
    ENDIF.

    IF p_test = abap_true.
      ROLLBACK WORK.
      reset_bp( ).
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'S'
                   iv_text = 'Test run OK - customer would be posted' ).
    ELSE.
      " BAPI_TRANSACTION_COMMIT, not a bare COMMIT WORK: the business
      " partner hangs its own end-of-LUW processing off it. Its RETURN is
      " read, because it is the only thing that says whether the update
      " actually ran - without it "Customer posted" was a claim, not a fact.
      DATA ls_cret TYPE bapiret2.
      CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
        EXPORTING wait   = abap_true
        IMPORTING return = ls_cret.
      reset_bp( ).
      IF ls_cret-type CA 'EAX'.
        " "Updating could not be completed": the update task terminated
        " while writing - the API had accepted the row, so a test run is
        " clean. Why it terminated is recorded in SM13 only (and in ST22
        " when it was a dump), so the log says where to look.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E'
                     iv_text = |The update did not go through - nothing was saved | &&
                               |for this row: { ls_cret-message }. SAP records the reason in | &&
                               |SM13 (user { sy-uname }, { sy-datum DATE = USER } | &&
                               |{ sy-uzeit TIME = USER }) and, for a dump, in ST22| ).
        rv = abap_false.
        RETURN.
      ENDIF.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'S'
                   iv_text = 'Customer posted' ).
    ENDIF.
  ENDMETHOD.

ENDCLASS.


CLASS lcl_lic DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS constructor IMPORTING io_log TYPE REF TO lcl_log.

    METHODS set
      IMPORTING iv_fld  TYPE clike
                iv_val  TYPE clike
                iv_cnv  TYPE clike
                iv_row  TYPE i.

    METHODS save
      IMPORTING iv_kunnr TYPE kunnr
                iv_row   TYPE i.

    METHODS reset.
    METHODS touched RETURNING VALUE(rv) TYPE abap_bool.
  PRIVATE SECTION.
    DATA mo_log    TYPE REF TO lcl_log.
    DATA ms_new    TYPE zsd_license_chk.
    DATA mt_fld    TYPE SORTED TABLE OF fieldname WITH UNIQUE KEY table_line.
ENDCLASS.


CLASS lcl_lic IMPLEMENTATION.

  METHOD constructor.
    mo_log = io_log.
  ENDMETHOD.

  METHOD reset.
    CLEAR ms_new.
    CLEAR mt_fld.
  ENDMETHOD.

  METHOD touched.
    rv = xsdbool( mt_fld IS NOT INITIAL ).
  ENDMETHOD.

  METHOD set.
    ASSIGN COMPONENT iv_fld OF STRUCTURE ms_new TO FIELD-SYMBOL(<lv>).
    IF sy-subrc <> 0.
      mo_log->add( iv_row = iv_row iv_type = 'E'
                   iv_struc = 'ZSD_LICENSE_CHK' iv_fld = iv_fld
                   iv_text = |Field { iv_fld } does not exist on ZSD_LICENSE_CHK| ).
      RETURN.
    ENDIF.

    DATA(lv_in) = condense( CONV string( iv_val ) ).
    IF lv_in = gc_clear.
      CLEAR <lv>.
      INSERT CONV fieldname( iv_fld ) INTO TABLE mt_fld.
      RETURN.
    ENDIF.
    IF lv_in IS INITIAL.
      RETURN.
    ENDIF.

    " The licence table has amounts and day counts in it, so the same guard
    " applies here: a cell that will not convert is logged, not dumped.
    TRY.
        CASE iv_cnv.
          WHEN 'DT'.
            DATA(lv_d) = lcl_util=>to_date( lv_in ).
            IF lv_d IS INITIAL.
              mo_log->add( iv_row = iv_row iv_type = 'E'
                           iv_struc = 'ZSD_LICENSE_CHK' iv_fld = iv_fld
                           iv_text = |"{ lv_in }" is not a valid date| ).
              RETURN.
            ENDIF.
            <lv> = lv_d.
          WHEN 'NM'.
            <lv> = lcl_util=>to_int( lv_in ).
          WHEN OTHERS.
            <lv> = lv_in.
        ENDCASE.
      CATCH cx_sy_conversion_error.
        mo_log->add( iv_row = iv_row iv_type = 'E'
                     iv_struc = 'ZSD_LICENSE_CHK' iv_fld = iv_fld
                     iv_text = |"{ lv_in }" does not fit { iv_fld }| ).
        RETURN.
    ENDTRY.
    INSERT CONV fieldname( iv_fld ) INTO TABLE mt_fld.
  ENDMETHOD.

  METHOD save.
    IF touched( ) = abap_false.
      RETURN.
    ENDIF.

    " ---- read the current row -----------------------------------------
    DATA ls_db TYPE zsd_license_chk.
    SELECT SINGLE * FROM zsd_license_chk
      WHERE kunnr = @iv_kunnr
      INTO @ls_db.
    DATA(lv_exists) = xsdbool( sy-subrc = 0 ).

    " ---- merge: only the columns this template carries -----------------
    ls_db-kunnr = iv_kunnr.
    LOOP AT mt_fld INTO DATA(lv_f).
      ASSIGN COMPONENT lv_f OF STRUCTURE ms_new TO FIELD-SYMBOL(<lv_s>).
      CHECK sy-subrc = 0.
      ASSIGN COMPONENT lv_f OF STRUCTURE ls_db  TO FIELD-SYMBOL(<lv_t>).
      CHECK sy-subrc = 0.
      <lv_t> = <lv_s>.
    ENDLOOP.

    IF p_test = abap_true.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'S'
                   iv_struc = 'ZSD_LICENSE_CHK'
                   iv_text = COND string(
                     WHEN lv_exists = abap_true
                     THEN |Test run OK - would update { lines( mt_fld ) } licence field(s)|
                     ELSE |Test run OK - would create the licence record| ) ).
      RETURN.
    ENDIF.

    " Authorised direct write - see the header comment of this report.
    MODIFY zsd_license_chk FROM ls_db.
    IF sy-subrc = 0.
      " The MODIFY succeeding is not the same as the record being there: the
      " COMMIT is what makes it so, and its SY-SUBRC is what says the work
      " went through.
      COMMIT WORK AND WAIT.
      DATA(lv_csub) = sy-subrc.
      IF lv_csub <> 0.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E'
                     iv_struc = 'ZSD_LICENSE_CHK'
                     iv_text = |The update was terminated (COMMIT WORK returned { lv_csub }) | &&
                               |- the licence record was not written| ).
        RETURN.
      ENDIF.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'S'
                   iv_struc = 'ZSD_LICENSE_CHK'
                   iv_text = COND string(
                     WHEN lv_exists = abap_true
                     THEN |Licence record updated ({ lines( mt_fld ) } field(s))|
                     ELSE 'Licence record created' ) ).
    ELSE.
      ROLLBACK WORK.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E'
                   iv_struc = 'ZSD_LICENSE_CHK'
                   iv_text = 'Licence record could not be written' ).
    ENDIF.
  ENDMETHOD.

ENDCLASS.


CLASS lcl_excel DEFINITION FINAL.
  PUBLIC SECTION.
    " Returns the data rows of the tab that carries the columns of this
    " scenario. IT_WANT holds the headings the scenario expects; the tab is
    " picked by how many of them it has, so the tab NAME does not matter -
    " a renamed tab, a single-sheet copy or the master workbook all load the
    " same way. IV_SHEET is only the tie-breaker and the fallback.
    METHODS read
      IMPORTING iv_file    TYPE string
                iv_from_pc TYPE abap_bool
                iv_sheet   TYPE string
                iv_skip    TYPE i DEFAULT 1
                it_want    TYPE string_table OPTIONAL
                it_hint    TYPE string_table OPTIONAL
      EXPORTING et_head    TYPE string_table
                et_row     TYPE tt_row
                ev_sheet   TYPE string
      RAISING   lcx_dl.
  PRIVATE SECTION.
    METHODS load_bin
      IMPORTING iv_file    TYPE string
                iv_from_pc TYPE abap_bool
      RETURNING VALUE(rv)  TYPE xstring
      RAISING   lcx_dl.

    " One worksheet as a table of rows, heading rows included.
    METHODS sheet_rows
      IMPORTING io_xl     TYPE REF TO cl_fdt_xl_spreadsheet
                iv_name   TYPE string
      RETURNING VALUE(rt) TYPE tt_row
      RAISING   lcx_dl.

    " How many of the expected headings this heading row carries.
    METHODS score
      IMPORTING it_head   TYPE string_table
                it_want   TYPE string_table
      RETURNING VALUE(rv) TYPE i.
ENDCLASS.


CLASS lcl_excel IMPLEMENTATION.

  METHOD load_bin.
    DATA lt_bin  TYPE solix_tab.
    DATA lv_len  TYPE i.

    IF iv_from_pc = abap_true.
      cl_gui_frontend_services=>gui_upload(
        EXPORTING filename   = iv_file
                  filetype   = 'BIN'
        IMPORTING filelength = lv_len
        CHANGING  data_tab   = lt_bin
        EXCEPTIONS OTHERS    = 1 ).
      IF sy-subrc <> 0.
        RAISE EXCEPTION TYPE lcx_dl
          EXPORTING iv_text = |Cannot read { iv_file } from the PC|.
      ENDIF.
      " SCMS_BINARY_TO_XSTRING rather than a utility class, so no method
      " signature outside this program has to be right for it to compile.
      CALL FUNCTION 'SCMS_BINARY_TO_XSTRING'
        EXPORTING input_length = lv_len
        IMPORTING buffer       = rv
        TABLES    binary_tab   = lt_bin
        EXCEPTIONS failed      = 1
                   OTHERS      = 2.
      IF sy-subrc <> 0.
        RAISE EXCEPTION TYPE lcx_dl
          EXPORTING iv_text = |{ iv_file } could not be converted|.
      ENDIF.
    ELSE.
      DATA lv_msg TYPE string.
      DATA lv_x   TYPE xstring.
      " MESSAGE addition is mandatory - without it a failed open dumps.
      OPEN DATASET iv_file FOR INPUT IN BINARY MODE MESSAGE lv_msg.
      IF sy-subrc <> 0.
        RAISE EXCEPTION TYPE lcx_dl
          EXPORTING iv_text = |Cannot open { iv_file } on the server: { lv_msg }|.
      ENDIF.
      READ DATASET iv_file INTO lv_x.
      CLOSE DATASET iv_file.
      rv = lv_x.
    ENDIF.

    IF rv IS INITIAL.
      RAISE EXCEPTION TYPE lcx_dl EXPORTING iv_text = |{ iv_file } is empty|.
    ENDIF.
  ENDMETHOD.

  METHOD sheet_rows.
    DATA(lo_data) = io_xl->if_fdt_doc_spreadsheet~get_itab_from_worksheet(
                      worksheet_name = iv_name ).
    FIELD-SYMBOLS <lt_tab> TYPE STANDARD TABLE.
    ASSIGN lo_data->* TO <lt_tab>.
    IF <lt_tab> IS NOT ASSIGNED.
      RAISE EXCEPTION TYPE lcx_dl
        EXPORTING iv_text = |Tab "{ iv_name }" could not be converted|.
    ENDIF.

    DATA lv_idx TYPE i.
    LOOP AT <lt_tab> ASSIGNING FIELD-SYMBOL(<ls_line>).
      lv_idx = sy-tabix.
      DATA ls_row TYPE ty_row.
      CLEAR ls_row.
      ls_row-row = lv_idx.
      DO.
        ASSIGN COMPONENT sy-index OF STRUCTURE <ls_line> TO FIELD-SYMBOL(<lv_c>).
        IF sy-subrc <> 0.
          EXIT.
        ENDIF.
        DATA lv_cellv TYPE string.
        lv_cellv = <lv_c>.
        APPEND lv_cellv TO ls_row-cells.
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
    LOOP AT it_want INTO DATA(lv_w).
      IF line_exists( lt_k[ table_line = lv_w ] ).
        rv = rv + 1.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD read.
    CLEAR: et_head, et_row, ev_sheet.
    DATA(lv_bin) = load_bin( iv_file = iv_file iv_from_pc = iv_from_pc ).

    DATA lo_xl TYPE REF TO cl_fdt_xl_spreadsheet.
    TRY.
        lo_xl = NEW cl_fdt_xl_spreadsheet(
                      document_name = iv_file
                      xdocument     = lv_bin ).
      CATCH cx_root INTO DATA(lx).
        RAISE EXCEPTION TYPE lcx_dl
          EXPORTING iv_text = |Workbook cannot be parsed: { lx->get_text( ) }|.
    ENDTRY.

    DATA lt_names TYPE if_fdt_doc_spreadsheet=>t_worksheet_names.
    lo_xl->if_fdt_doc_spreadsheet~get_worksheet_names( IMPORTING worksheet_names = lt_names ).
    IF lt_names IS INITIAL.
      RAISE EXCEPTION TYPE lcx_dl
        EXPORTING iv_text = |{ iv_file } contains no worksheet|.
    ENDIF.

    " The tab whose name matches, if there is one. Names are compared on
    " letters and digits only, so trailing blanks, capitalisation and
    " spaces against underscores make no difference.
    DATA lv_named TYPE string.
    DATA(lv_wnm) = lcl_util=>squash( iv_sheet ).
    LOOP AT lt_names INTO DATA(lv_nm).
      IF lcl_util=>squash( lv_nm ) = lv_wnm.
        lv_named = lv_nm.
        EXIT.
      ENDIF.
    ENDLOOP.

    " What actually decides is the heading row: over every tab, and over the
    " first few lines of each, the line carrying the most of the columns this
    " scenario expects wins. So the tab name does not matter, and neither
    " does a title line above the headings.
    "
    " Two tabs can be equally good: Exelan's and Invagen's YVSP tabs have
    " the same columns, and so do Australia's and Morocco's ZDOM. Taking the
    " first loaded the Exelan rows when Invagen was chosen. A tie goes to the
    " tab named for the scenario, then to the one whose name holds the
    " region (IT_HINT); a tie nothing resolves stops the upload rather than
    " guess.
    CONSTANTS lc_scan TYPE i VALUE 10.
    TYPES: BEGIN OF ty_tsc,
             name TYPE string,
             sc   TYPE i,
             row  TYPE i,
           END OF ty_tsc.
    DATA lt_tsc  TYPE STANDARD TABLE OF ty_tsc WITH EMPTY KEY.
    DATA lv_hit  TYPE string.
    DATA lt_hit  TYPE tt_row.
    DATA lv_best TYPE i.
    DATA lv_hrow TYPE i.
    IF it_want IS NOT INITIAL.
      LOOP AT lt_names INTO DATA(lv_n2).
        DATA(lt_r) = sheet_rows( io_xl = lo_xl iv_name = lv_n2 ).
        DATA(lv_max) = COND i( WHEN lines( lt_r ) < lc_scan THEN lines( lt_r )
                               ELSE lc_scan ).
        DATA(ls_tsc) = VALUE ty_tsc( name = lv_n2 ).
        DO lv_max TIMES.
          DATA(lv_r)  = sy-index.
          DATA(lv_sc) = score( it_head = lt_r[ lv_r ]-cells it_want = it_want ).
          IF lv_sc > ls_tsc-sc.
            ls_tsc-sc  = lv_sc.
            ls_tsc-row = lv_r.
          ENDIF.
        ENDDO.
        IF ls_tsc-sc > lv_best.
          lv_best = ls_tsc-sc.
        ENDIF.
        APPEND ls_tsc TO lt_tsc.
      ENDLOOP.
      DELETE lt_tsc WHERE sc < lv_best OR sc = 0.

      IF lines( lt_tsc ) > 1.
        DATA ls_pick TYPE ty_tsc.
        READ TABLE lt_tsc INTO ls_pick WITH KEY name = lv_named.
        IF sy-subrc <> 0.
          DATA lt_hinted LIKE lt_tsc.
          LOOP AT lt_tsc INTO DATA(ls_t).
            DATA(lv_tn) = lcl_util=>squash( ls_t-name ).
            LOOP AT it_hint INTO DATA(lv_hn) WHERE table_line IS NOT INITIAL.
              IF lv_tn CS lv_hn.
                APPEND ls_t TO lt_hinted.
                EXIT.
              ENDIF.
            ENDLOOP.
          ENDLOOP.
          IF lines( lt_hinted ) <> 1.
            DATA lv_tie TYPE string.
            LOOP AT lt_tsc INTO DATA(ls_t2).
              lv_tie = COND string( WHEN lv_tie IS INITIAL THEN |"{ ls_t2-name }"|
                                    ELSE |{ lv_tie }, "{ ls_t2-name }"| ).
            ENDLOOP.
            RAISE EXCEPTION TYPE lcx_dl
              EXPORTING iv_text = |Tabs { lv_tie } all carry the columns of "{ iv_sheet }" | &&
                                  |and none is named for the region - keep only the tab to | &&
                                  |load in the file, or put the region in its name|.
          ENDIF.
          ls_pick = lt_hinted[ 1 ].
        ENDIF.
        lt_tsc = VALUE #( ( ls_pick ) ).
      ENDIF.

      IF lt_tsc IS NOT INITIAL.
        lv_hit  = lt_tsc[ 1 ]-name.
        lv_hrow = lt_tsc[ 1 ]-row.
        lt_hit  = sheet_rows( io_xl = lo_xl iv_name = lv_hit ).
      ENDIF.
    ENDIF.

    " No tab recognisable by its headings - fall back to the name, then to
    " the only tab there is, and to IV_SKIP for the heading row.
    IF lv_best = 0.
      CLEAR lt_hit.
      lv_hit  = lv_named.
      lv_hrow = iv_skip.
      IF lv_hit IS INITIAL AND lines( lt_names ) = 1.
        lv_hit = lt_names[ 1 ].
      ENDIF.
    ENDIF.

    IF lv_hit IS INITIAL.
      DATA lv_have TYPE string.
      LOOP AT lt_names INTO DATA(lv_n3).
        lv_have = COND string( WHEN lv_have IS INITIAL THEN lv_n3
                               ELSE |{ lv_have }, { lv_n3 }| ).
      ENDLOOP.
      RAISE EXCEPTION TYPE lcx_dl
        EXPORTING iv_text = |No tab in this workbook carries the columns of "{ iv_sheet }". | &&
                            |Tabs found: { lv_have }|.
    ENDIF.

    IF lt_hit IS INITIAL.
      lt_hit = sheet_rows( io_xl = lo_xl iv_name = lv_hit ).
    ENDIF.
    ev_sheet = lv_hit.

    " Everything down to and including the heading line is dropped; the
    " heading line itself is handed back, because it is what the columns are
    " matched on. Whether CL_FDT_XL_SPREADSHEET returns the heading row as
    " its first line or consumes it as the column names is release-dependent,
    " which is exactly why the heading is located rather than assumed.
    LOOP AT lt_hit INTO DATA(ls_l).
      IF ls_l-row < lv_hrow.
        CONTINUE.
      ELSEIF ls_l-row = lv_hrow.
        et_head = ls_l-cells.
        CONTINUE.
      ENDIF.
      IF ls_l-row = lv_hrow + 1.
        " Some tabs spread the headings over two lines - technical names on
        " one line and, for the columns that have no technical name, the
        " description on the next. A blank
        " heading is therefore filled from the neighbouring line, but only
        " from a line that is itself part of the heading block: a line that
        " carries none of this scenario's headings is data and is left
        " alone.
        IF score( it_head = ls_l-cells it_want = it_want ) > 0.
          DATA lv_hc TYPE i.
          LOOP AT ls_l-cells INTO DATA(lv_fill).
            lv_hc = sy-tabix.
            IF lv_fill IS INITIAL.
              CONTINUE.
            ENDIF.
            IF lv_hc > lines( et_head ).
              APPEND INITIAL LINE TO et_head.
            ENDIF.
            READ TABLE et_head ASSIGNING FIELD-SYMBOL(<lv_hd>) INDEX lv_hc.
            IF sy-subrc = 0 AND <lv_hd> IS INITIAL.
              <lv_hd> = lv_fill.
            ENDIF.
          ENDLOOP.
        ENDIF.
      ENDIF.
      IF lcl_util=>is_empty( ls_l ) = abap_false.
        APPEND ls_l TO et_row.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.


*----------------------------------------------------------------------*
* LCL_CREDIT_VIEW - the Credit Management view of a new customer
*
*   Request of 18.12.2026: a customer created with ZBP_CREATE_CUST is to
*   have BP role UKM000 (SAP Credit Management) without anybody opening BP:
*
*     who     account groups SAP takes for the partner function payer -
*             read from SAP's own table of the account groups a partner
*             function takes (TPAKD, function RG; confirmed 19.12.2026) -
*             and the doctor groups
*     rule    India 03, every other region Z05, doctors Z04 (no check)
*     risk    risk class 001 for every customer (19.12.2026)
*     limit   1, in the credit segment of the customer's credit control
*             area (UKM_KKBER2SGM). The area is that of the row's company
*             code (T001-KKBER); a row without company code data - the
*             MDM team creates customers without them - takes it from its
*             sales area (TVTA-KKBER), then from the company code of its
*             sales organization (TVKO-BUKRS). Until 22.12.2026 only the
*             row's company code was asked: without one the role was
*             created and no limit (CRS, customers 147357 / 147358).
*
*   The role goes through the business partner interface, the credit
*   profile and the limit through SAP Credit Management's own classes
*   (CL_UKM_FACADE), as the credit limit template does. It runs after the
*   customer is saved: nothing of it can undo the customer, and what SAP
*   refuses is a warning on the row that says what to do in BP.
*----------------------------------------------------------------------*
CLASS lcl_credit_view DEFINITION FINAL.
  PUBLIC SECTION.
    CONSTANTS: gc_role  TYPE bu_role VALUE 'UKM000',
               gc_limit TYPE ty_dec  VALUE 1,
               " "001 - High Risk customer", for every customer (19.12.2026)
               gc_risk  TYPE ukm_risk_class VALUE '001'.
    " The check rule the request names for a region and an account group.
    " EV_WHY says why there is none: such a customer gets no credit view.
    CLASS-METHODS rule_of
      IMPORTING iv_regn  TYPE clike
                iv_ktokd TYPE ktokd
      EXPORTING ev_rule  TYPE ukm_check_rule
                ev_why   TYPE string.
    " The credit segment of the customer's credit control area: of the
    " row's company code, else of its sales area, else of the company code
    " of its sales organization - the first that has a segment. EV_HOW says
    " where it was found, EV_WHY what was looked at when there is none.
    CLASS-METHODS segment
      IMPORTING iv_bukrs TYPE bukrs
                iv_vkorg TYPE vkorg OPTIONAL
                iv_vtweg TYPE vtweg OPTIONAL
                iv_spart TYPE spart OPTIONAL
      EXPORTING ev_sgmnt TYPE ukm_credit_sgmnt
                ev_how   TYPE string
                ev_why   TYPE string.
    " A test run: what a productive run would do for this row.
    CLASS-METHODS preview
      IMPORTING io_log   TYPE REF TO lcl_log
                iv_row   TYPE i
                iv_regn  TYPE clike
                iv_ktokd TYPE ktokd
                iv_bukrs TYPE bukrs
                iv_vkorg TYPE vkorg OPTIONAL
                iv_vtweg TYPE vtweg OPTIONAL
                iv_spart TYPE spart OPTIONAL.
    " A customer that has just been created: role, check rule, limit.
    CLASS-METHODS extend
      IMPORTING io_log     TYPE REF TO lcl_log
                iv_row     TYPE i
                iv_kunnr   TYPE kunnr
                iv_partner TYPE bu_partner
                iv_guid    TYPE bu_partner_guid
                iv_regn    TYPE clike
                iv_ktokd   TYPE ktokd
                iv_bukrs   TYPE bukrs
                iv_vkorg   TYPE vkorg OPTIONAL
                iv_vtweg   TYPE vtweg OPTIONAL
                iv_spart   TYPE spart OPTIONAL.
  PRIVATE SECTION.
    CLASS-METHODS reset_bp.
    " One place the credit control area may come from: taken when it has
    " a credit segment, noted in CV_WHY when not.
    CLASS-METHODS try_area
      IMPORTING iv_kkber TYPE kkber
                iv_from  TYPE string
      CHANGING  cv_sgmnt TYPE ukm_credit_sgmnt
                cv_how   TYPE string
                cv_why   TYPE string.
ENDCLASS.


CLASS lcl_credit_view IMPLEMENTATION.

  METHOD reset_bp.
    TRY.
        CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
      CATCH cx_sy_dyn_call_illegal_func.
        RETURN.
    ENDTRY.
  ENDMETHOD.

  METHOD rule_of.
    CLEAR: ev_rule, ev_why.
    DATA(lv_regn) = to_upper( condense( CONV string( iv_regn ) ) ).
    " ---- the doctors: named by the request itself, rule "no check"
    IF iv_ktokd = 'ZDOC' OR iv_ktokd = 'ZDOD' OR iv_ktokd = 'ZDOF'.
      ev_rule = 'Z04'.
      RETURN.
    ENDIF.
    " ---- an account group SAP takes for the partner function payer (RG):
    " the credit account of an order is its payer. Sold-to party groups are
    " payers too; a ship-to party group is not.
    DATA lv_is TYPE abap_bool.
    CLEAR lv_is.
    SELECT SINGLE @abap_true FROM tpakd
      WHERE ktokd = @iv_ktokd AND parvw = 'RG'
      INTO @lv_is.
    IF sy-subrc <> 0 OR lv_is = abap_false.
      ev_why = |account group { iv_ktokd } is not allowed as payer (TPAKD, partner function RG)|.
      RETURN.
    ENDIF.
    " ---- the rule of the company / region
    CASE lv_regn.
      WHEN 'IN'.
        ev_rule = '03'.
      WHEN 'CI' OR 'EX' OR 'IV' OR 'ZA' OR 'EU'       " US (Cipla INC, Exelan, Invagen), SAGA, Europe
        OR 'AU' OR 'AE' OR 'KE' OR 'MA' OR 'UG'.      " Australia, Dubai, Kenya, Morocco, QCIL (19.12.2026)
        ev_rule = 'Z05'.
      WHEN OTHERS.
        ev_why = |no credit check rule is named for { lcl_tmpl=>region_text( iv_regn ) }|.
    ENDCASE.
  ENDMETHOD.

  METHOD try_area.
    IF cv_sgmnt IS NOT INITIAL.
      RETURN.
    ENDIF.
    DATA(lv_note) = ``.
    IF iv_kkber IS INITIAL.
      lv_note = |{ iv_from } has no credit control area|.
    ELSE.
      cv_sgmnt = lcl_cfg=>get( )->segment_of( iv_kkber ).
      IF cv_sgmnt IS NOT INITIAL.
        cv_how = |credit control area { iv_kkber } of { iv_from }|.
        RETURN.
      ENDIF.
      lv_note = |credit control area { iv_kkber } of { iv_from } has no credit segment (UKM_KKBER2SGM)|.
    ENDIF.
    cv_why = COND #( WHEN cv_why IS INITIAL THEN lv_note ELSE |{ cv_why }; { lv_note }| ).
  ENDMETHOD.

  METHOD segment.
    CLEAR: ev_sgmnt, ev_how, ev_why.
    DATA: lv_kkber TYPE kkber,
          lv_bukrs TYPE bukrs.
    CLEAR: lv_kkber, lv_bukrs.
    " ---- 1. the company code of the row
    IF iv_bukrs IS NOT INITIAL.
      SELECT SINGLE kkber FROM t001 WHERE bukrs = @iv_bukrs INTO @lv_kkber.
      IF sy-subrc <> 0.
        CLEAR lv_kkber.
      ENDIF.
      try_area( EXPORTING iv_kkber = lv_kkber iv_from = |company code { iv_bukrs }|
                CHANGING  cv_sgmnt = ev_sgmnt cv_how = ev_how cv_why = ev_why ).
    ENDIF.
    " ---- 2. the sales area of the row (the area SAP takes for its orders)
    IF ev_sgmnt IS INITIAL AND iv_vkorg IS NOT INITIAL.
      CLEAR lv_kkber.
      SELECT SINGLE kkber FROM tvta
        WHERE vkorg = @iv_vkorg AND vtweg = @iv_vtweg AND spart = @iv_spart
        INTO @lv_kkber.
      IF sy-subrc <> 0.
        CLEAR lv_kkber.
      ENDIF.
      try_area( EXPORTING iv_kkber = lv_kkber iv_from = |sales area { iv_vkorg }/{ iv_vtweg }/{ iv_spart }|
                CHANGING  cv_sgmnt = ev_sgmnt cv_how = ev_how cv_why = ev_why ).
    ENDIF.
    " ---- 3. the company code the sales organization belongs to
    IF ev_sgmnt IS INITIAL AND iv_vkorg IS NOT INITIAL.
      SELECT SINGLE bukrs FROM tvko WHERE vkorg = @iv_vkorg INTO @lv_bukrs.
      IF sy-subrc = 0 AND lv_bukrs IS NOT INITIAL AND lv_bukrs <> iv_bukrs.
        CLEAR lv_kkber.
        SELECT SINGLE kkber FROM t001 WHERE bukrs = @lv_bukrs INTO @lv_kkber.
        IF sy-subrc <> 0.
          CLEAR lv_kkber.
        ENDIF.
        try_area( EXPORTING iv_kkber = lv_kkber
                            iv_from  = |company code { lv_bukrs } (sales organization { iv_vkorg })|
                  CHANGING  cv_sgmnt = ev_sgmnt cv_how = ev_how cv_why = ev_why ).
      ENDIF.
    ENDIF.
    IF ev_sgmnt IS NOT INITIAL.
      CLEAR ev_why.
    ELSEIF ev_why IS INITIAL.
      ev_why = `the row has neither a company code nor a sales organization`.
    ENDIF.
  ENDMETHOD.

  METHOD preview.
    DATA: lv_rule TYPE ukm_check_rule,
          lv_why  TYPE string.
    CLEAR: lv_rule, lv_why.
    rule_of( EXPORTING iv_regn = iv_regn iv_ktokd = iv_ktokd
             IMPORTING ev_rule = lv_rule ev_why = lv_why ).
    IF lv_rule IS INITIAL.
      io_log->add( iv_row = iv_row iv_type = 'I' iv_struc = 'CREDIT'
                   iv_text = |Credit Management view (role { gc_role }) would not be created: { lv_why }| ).
      RETURN.
    ENDIF.
    DATA: lv_sgmnt TYPE ukm_credit_sgmnt,
          lv_how   TYPE string,
          lv_nosg  TYPE string.
    CLEAR: lv_sgmnt, lv_how, lv_nosg.
    segment( EXPORTING iv_bukrs = iv_bukrs iv_vkorg = iv_vkorg iv_vtweg = iv_vtweg iv_spart = iv_spart
             IMPORTING ev_sgmnt = lv_sgmnt ev_how = lv_how ev_why = lv_nosg ).
    io_log->add( iv_row = iv_row iv_type = COND #( WHEN lv_sgmnt IS NOT INITIAL THEN 'I' ELSE 'W' ) iv_struc = 'CREDIT'
                 iv_text = |Credit Management view (role { gc_role }) would be created: check rule { lv_rule }, | &&
                           |risk class { gc_risk }, | &&
                           COND string( WHEN lv_sgmnt IS NOT INITIAL
                                        THEN |credit limit { gc_limit } in credit segment { lv_sgmnt } ({ lv_how })|
                                        ELSE |but NO credit limit - no credit segment found: { lv_nosg }| ) ).
  ENDMETHOD.

  METHOD extend.
    DATA: lv_rule  TYPE ukm_check_rule,
          lv_why   TYPE string,
          lv_sgmnt TYPE ukm_credit_sgmnt,
          lv_set   TYPE abap_bool,
          ls_cv    TYPE cvis_ei_extern,
          ls_role  TYPE bus_ei_bupa_roles,
          ls_cms   TYPE ukm_s_bp_cms,
          ls_sgm   TYPE ukm_s_bp_cms_sgm,
          ls_ret   TYPE bapiret2.
    DATA: lv_how  TYPE string,
          lv_nosg TYPE string.
    CLEAR: lv_rule, lv_why, lv_sgmnt, lv_set, ls_cv, ls_role, ls_cms, ls_sgm, ls_ret, lv_how, lv_nosg.
    DATA(lo_cfg)  = lcl_cfg=>get( ).
    DATA(lv_tail) = |extend the customer to role { gc_role } in BP|.

    " ---- 1. is this a customer the request means, and with which rule
    rule_of( EXPORTING iv_regn = iv_regn iv_ktokd = iv_ktokd
             IMPORTING ev_rule = lv_rule ev_why = lv_why ).
    IF lv_rule IS INITIAL.
      io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'CREDIT'
                   iv_text = |Credit Management view (role { gc_role }) not created: { lv_why }| ).
      RETURN.
    ENDIF.
    IF iv_partner IS INITIAL OR iv_guid IS INITIAL.
      io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT'
                   iv_text = |Credit Management view not created: the business partner of the new customer | &&
                             |could not be read - { lv_tail }| ).
      RETURN.
    ENDIF.
    " The rule has to exist in this system (check table of UKMBP_CMS-CHECK_RULE).
    IF lo_cfg->value_ok( iv_tab = 'UKMBP_CMS' iv_fld = 'CHECK_RULE' iv_val = CONV string( lv_rule ) ) = abap_false.
      io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT' iv_fld = 'CHECK_RULE'
                   iv_text = |Credit Management view not created: check rule { lv_rule } does not exist in this | &&
                             |system (UKM_CHCK_RULE) - { lv_tail }| ).
      RETURN.
    ENDIF.

    " The risk class has to exist too; without it the profile is saved with
    " the rule alone, and the row says so.
    DATA lv_risk TYPE ukm_risk_class.
    CLEAR lv_risk.
    lv_risk = gc_risk.
    IF lo_cfg->value_ok( iv_tab = 'UKMBP_CMS' iv_fld = 'RISK_CLASS' iv_val = CONV string( lv_risk ) ) = abap_false.
      io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT' iv_fld = 'RISK_CLASS'
                   iv_text = |Risk class { gc_risk } does not exist in this system (UKM_RISK_CL) - the credit | &&
                             |profile is created without it; enter the risk class in BP| ).
      CLEAR lv_risk.
    ENDIF.

    " ---- 2. the role, through the business partner interface. Its outcome
    " is collected in a log of its own: a refusal is a warning on the row.
    IF lo_cfg->has_role( iv_partner = iv_partner iv_role = gc_role ) = abap_false.
      ls_cv-partner-header-object_task                  = gc_u.
      ls_cv-partner-header-object_instance-bpartnerguid = iv_guid.
      ls_role-task     = gc_i.
      ls_role-data_key = gc_role.
      APPEND ls_role TO ls_cv-partner-central_data-role-roles.
      DATA(lo_own)  = NEW lcl_log( ).
      DATA(lo_cvis) = NEW lcl_cvis( lo_own ).
      IF lo_cvis->post( is_data = ls_cv iv_row = iv_row iv_kunnr = iv_kunnr ) = abap_false.
        io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT' iv_fld = 'ROLE'
                     iv_text = |Credit Management view not created: SAP refused role { gc_role } - | &&
                               |{ lo_own->errors_of( iv_row ) }. The customer is created; { lv_tail }| ).
        RETURN.
      ENDIF.
    ENDIF.

    " ---- 3. the credit profile and the limit, through SAP Credit Management
    segment( EXPORTING iv_bukrs = iv_bukrs iv_vkorg = iv_vkorg iv_vtweg = iv_vtweg iv_spart = iv_spart
             IMPORTING ev_sgmnt = lv_sgmnt ev_how = lv_how ev_why = lv_nosg ).
    TRY.
        DATA(lo_facade)  = cl_ukm_facade=>create( i_activity = cl_ukm_cnst_eventing=>bp_maintenance ).
        DATA(lo_factory) = lo_facade->get_bupa_factory( ).
        DATA(lo_bp)      = lo_factory->get_business_partner( i_partner = iv_partner ).
        lo_bp->get_bp_cms( IMPORTING es_bp_cms = ls_cms ).
        ls_cms-check_rule = lv_rule.
        IF lv_risk IS NOT INITIAL.
          ls_cms-risk_class = lv_risk.
        ENDIF.
        " The rule for scoring and limit calculation: SAP's default for a new
        " partner, where the profile does not carry one yet.
        IF ls_cms-limit_rule IS INITIAL.
          SELECT SINGLE limit_rule FROM ukm_limit_rules
            WHERE default_rule = @abap_true INTO @DATA(lv_lrule).
          IF sy-subrc = 0.
            ls_cms-limit_rule = lv_lrule.
          ENDIF.
        ENDIF.
        lo_bp->set_bp_cms( is_bp_cms = ls_cms ).
        IF lv_sgmnt IS NOT INITIAL.
          DATA(lo_account) = lo_factory->get_credit_account( i_partner      = iv_partner
                                                             i_credit_sgmnt = lv_sgmnt ).
          lo_account->get_bp_cms_sgm( IMPORTING es_bp_cms_sgm = ls_sgm ).
          " A limit the segment has is not written over.
          IF ls_sgm-credit_limit IS INITIAL.
            ls_sgm-credit_limit   = gc_limit.
            ls_sgm-limit_chg_date = sy-datum.
            " As an authorised change: without the flag SAP treats a limit
            " set by a program as a request that waits for approval, and the
            " segment keeps 0 (CRS, customer 147357, 22.12.2026). The default
            " of 1 is what the MDM team asked for on every new customer.
            lo_account->set_bp_cms_sgm( is_bp_cms_sgm   = ls_sgm
                                        i_is_authorized = abap_true ).
            lv_set = abap_true.
          ENDIF.
        ENDIF.
        lo_factory->save_all( EXPORTING  i_upd_task = abap_false
                              EXCEPTIONS OTHERS     = 1 ).
        IF sy-subrc <> 0.
          CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
          reset_bp( ).
          io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT'
                       iv_text = |Role { gc_role } added, but SAP Credit Management did not save the credit | &&
                                 |profile - enter check rule { lv_rule } and the credit limit in BP| ).
          RETURN.
        ENDIF.
      CATCH cx_root INTO DATA(lx).
        CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
        reset_bp( ).
        io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT'
                     iv_text = |Role { gc_role } added, but the credit profile was not saved: { lx->get_text( ) } - | &&
                               |enter check rule { lv_rule } and the credit limit in BP| ).
        RETURN.
    ENDTRY.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING wait   = abap_true
      IMPORTING return = ls_ret.
    reset_bp( ).
    IF ls_ret-type CA 'EAX'.
      io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT'
                   iv_text = |Role { gc_role } added, but the update of the credit profile did not go through: | &&
                             |{ ls_ret-message } - enter check rule { lv_rule } and the credit limit in BP| ).
      RETURN.
    ENDIF.

    " ---- 4. read again what SAP holds: saved is what is there, not what was sent
    DATA: lv_rnow TYPE ukm_check_rule,
          lv_lnow TYPE ty_dec,
          lv_blk  TYPE abap_bool,
          lv_fnd  TYPE abap_bool,
          lv_req  TYPE ty_dec.
    CLEAR: lv_rnow, lv_lnow, lv_blk, lv_fnd, lv_req.
    SELECT SINGLE check_rule FROM ukmbp_cms WHERE partner = @iv_partner INTO @lv_rnow.
    IF sy-subrc <> 0.
      CLEAR lv_rnow.
    ENDIF.
    IF lo_cfg->has_role( iv_partner = iv_partner iv_role = gc_role ) = abap_false OR lv_rnow <> lv_rule.
      io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT' iv_fld = 'CHECK_RULE'
                   iv_text = |Credit Management view: after the save SAP holds check rule "{ lv_rnow }", | &&
                             |not { lv_rule } - check the customer in BP, role { gc_role }| ).
      RETURN.
    ENDIF.
    DATA(lv_risknow) = lo_cfg->stored_risk( iv_partner ).
    IF lv_risk IS NOT INITIAL AND lv_risknow <> lv_risk.
      io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT' iv_fld = 'RISK_CLASS'
                   iv_text = |Credit Management view: after the save SAP holds risk class "{ lv_risknow }", | &&
                             |not { lv_risk } - enter it in BP, role { gc_role }| ).
    ENDIF.
    IF lv_sgmnt IS INITIAL.
      io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT' iv_fld = 'CREDIT_LIMIT'
                   iv_text = |Credit Management view created (role { gc_role }, check rule { lv_rule }), but | &&
                             |WITHOUT a credit limit - no credit segment found: { lv_nosg }. Enter the limit | &&
                             |in BP, or give the row its company code / sales area| ).
      RETURN.
    ENDIF.
    lo_cfg->stored_limit( EXPORTING iv_partner = iv_partner iv_sgmnt = lv_sgmnt
                          IMPORTING ev_limit = lv_lnow ev_block = lv_blk ev_found = lv_fnd
                                    ev_requested = lv_req ).
    IF lv_set = abap_true AND ( lv_fnd = abap_false OR lv_lnow <> gc_limit ).
      io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT' iv_fld = 'CREDIT_LIMIT'
                   iv_text = |Credit Management view created (role { gc_role }, check rule { lv_rule }), but the | &&
                             |credit limit of segment { lv_sgmnt } is { lv_lnow }| &&
                             |{ COND string( WHEN lv_req = gc_limit THEN `, the limit waits for approval`
                                             ELSE `, not ` && |{ gc_limit }| ) } - check it in BP| ).
      RETURN.
    ENDIF.
    io_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'S' iv_struc = 'CREDIT'
                 iv_text = |Credit Management view created: role { gc_role }, check rule { lv_rule }, risk class | &&
                           |{ lv_risknow }, credit limit { lv_lnow } in segment { lv_sgmnt } ({ lv_how })| ).
  ENDMETHOD.

ENDCLASS.


CLASS lcl_engine DEFINITION FINAL.
  PUBLIC SECTION.
    METHODS constructor
      IMPORTING iv_tmpl TYPE char8
                io_log  TYPE REF TO lcl_log.
    METHODS run   IMPORTING it_row TYPE tt_row.

    " The headings this scenario expects, as matching keys. Used to find the
    " right tab whatever it is called.
    METHODS headings RETURNING VALUE(rt) TYPE string_table.

    " Re-points every map entry at the column that actually carries its
    " heading in this file. Entries whose heading is blank, duplicated or
    " absent keep the position they were built with.
    METHODS bind_columns IMPORTING it_head TYPE string_table.

  PRIVATE SECTION.
    DATA mv_tmpl  TYPE char8.
    DATA mo_log   TYPE REF TO lcl_log.
    DATA mo_cvis  TYPE REF TO lcl_cvis.
    DATA mo_lic   TYPE REF TO lcl_lic.
    " The template's columns, the same rows the download writes from.
    DATA mt_map   TYPE tt_col.

    " The customer a key cell names - see the method for what it resolves.
    " TYPE STRING, not CLIKE: LCL_UTIL=>ALPHA takes a string by reference
    " and a generically typed actual cannot reach it. Both callers read the
    " cell with LCL_UTIL=>CELL( ), which returns a string.
    METHODS key_kunnr
      IMPORTING iv_cell   TYPE string
                iv_row    TYPE i
      RETURNING VALUE(rv) TYPE kunnr.

    " Moves IV_VAL into component IV_FLD of CS_DATA and flags the matching
    " component of CS_DATAX. RETURNING cannot be combined with CHANGING, so
    " this reports problems through the log instead of a return code.
    METHODS set_comp
      IMPORTING iv_fld   TYPE clike
                iv_val   TYPE clike
                iv_cnv   TYPE clike
                iv_row   TYPE i
                iv_struc TYPE clike
      CHANGING  cs_data  TYPE any
                cs_datax TYPE any.

    " Moves one component of the customer's address into a differently
    " named component of the business partner, when it was filled.
    METHODS bp_copy
      IMPORTING iv_from  TYPE clike
                iv_to    TYPE clike
                iv_row   TYPE i
                is_post  TYPE any
      CHANGING  cs_data  TYPE any
                cs_datax TYPE any.

    METHODS master IMPORTING is_row TYPE ty_row.

    " A company code or sales area key from the file, with the leading
    " zeros Excel dropped put back (KNB1-BUKRS, KNVV-VKORG/VTWEG/SPART).
    METHODS key_padded IMPORTING iv_fld   TYPE clike
                                 iv_val   TYPE string
                                 iv_len   TYPE i
                                 iv_row   TYPE i
                       RETURNING VALUE(rv) TYPE string.

    " Why a column of the kind IV_WHAT (BANK, PARTNER, CREDIT, COMPANY,
    " OTHER) is not loaded, and where it is maintained instead.
    METHODS skip_reason IMPORTING iv_what   TYPE clike
                        RETURNING VALUE(rv) TYPE string.

    " Fills, from a stored KNB1 or KNVV row, every field of the API data the
    " file did not fill itself - what XD01 did with its reference columns.
    " The file always wins: a field whose DATAX flag is already set is left
    " as the file gave it. IV_EXCEPT lists, comma-wrapped, the fields that
    " belong to the record copied from and never to a new one (keys, blocks,
    " deletion flags, who created it).
    METHODS ref_fill
      IMPORTING is_ref   TYPE any
                iv_except TYPE string
      EXPORTING ev_n     TYPE i
      CHANGING  cs_data  TYPE any
                cs_datax TYPE any.

    " The API validates the customer as a whole, so a value already stored
    " against one of its sales areas can reject an update that has nothing
    " to do with it. This says which one, instead of leaving the user with
    " a bare "Entry X does not exist in TVV3".
    METHODS warn_stored
      IMPORTING iv_kunnr TYPE kunnr
                iv_row   TYPE i
                is_sale  TYPE cmds_ei_sales.

    " Technical field names that occur only once in this scenario, and so
    " can identify a column on a file headed with field names.
    METHODS fld_keys RETURNING VALUE(rt) TYPE string_table.

    " The column's field written as TABLE-FIELD and squashed - KNB1AKONT -
    " or nothing for a column that is not a field of one table.
    METHODS tab_key
      IMPORTING is_col    TYPE ty_col
      RETURNING VALUE(rv) TYPE string.
ENDCLASS.


CLASS lcl_engine IMPLEMENTATION.

  METHOD constructor.
    mv_tmpl = iv_tmpl.
    mo_log  = io_log.
    mo_cvis = NEW lcl_cvis( io_log ).
    mo_lic  = NEW lcl_lic( io_log ).

    " The template's own columns, the same rows the download writes from.
    " HDR is squashed here rather than at every use: the download keeps the
    " workbook's heading as it stands, because it writes it into the file,
    " and the upload compares it with what a file carries, which is the same
    " heading typed by hand, re-cased, or with a space moved.
    "
    " A heading the template uses more than once - the five "Tax
    " classification for customer" columns - is kept too. BIND_COLUMNS
    " matches the nth in the file to the nth in the template, so a column
    " inserted or deleted in front of them cannot shift one tax
    " classification into the next.
    LOOP AT lcl_tmpl=>cols( iv_tmpl ) INTO DATA(ls_col).
      DATA ls_m TYPE ty_col.
      ls_m = ls_col.
      ls_m-hdr = lcl_util=>squash( ls_col-hdr ).
      APPEND ls_m TO mt_map.
    ENDLOOP.
  ENDMETHOD.

  METHOD headings.
    " Both spellings count: the heading the template carries ("Company
    " Code") and the technical field name ("BUKRS"). Files arrive headed
    " either way, and a field name is only usable where it occurs once.
    DATA lt_k TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT mt_map INTO DATA(ls_m).
      IF ls_m-hdr IS NOT INITIAL.
        INSERT CONV string( ls_m-hdr ) INTO TABLE lt_k.
      ENDIF.
    ENDLOOP.
    DATA(lt_fk) = fld_keys( ).
    LOOP AT lt_fk INTO DATA(lv_f).
      INSERT lv_f INTO TABLE lt_k.
    ENDLOOP.
    " And TABLE-FIELD, as the field names are written in SAP itself.
    LOOP AT mt_map INTO DATA(ls_q).
      DATA(lv_q) = tab_key( ls_q ).
      IF lv_q IS NOT INITIAL.
        INSERT lv_q INTO TABLE lt_k.
      ENDIF.
    ENDLOOP.
    rt = VALUE #( FOR lv IN lt_k ( lv ) ).
  ENDMETHOD.

  METHOD tab_key.
    DATA(lv_tab) = SWITCH string( is_col-node
                     WHEN gc_n_cent THEN `KNA1`
                     WHEN gc_n_comp THEN `KNB1`
                     WHEN gc_n_sale THEN `KNVV`
                     WHEN gc_n_lic  THEN `ZSD_LICENSE_CHK`
                     ELSE `` ).
    IF lv_tab IS INITIAL OR is_col-fld IS INITIAL.
      RETURN.
    ENDIF.
    rv = lcl_util=>squash( |{ lv_tab }-{ is_col-fld }| ).
  ENDMETHOD.

  METHOD fld_keys.
    TYPES: BEGIN OF ty_f, key TYPE string, n TYPE i, END OF ty_f.
    DATA lt_f TYPE SORTED TABLE OF ty_f WITH UNIQUE KEY key.
    LOOP AT mt_map INTO DATA(ls_m).
      DATA(lv_k) = lcl_util=>squash( ls_m-fld ).
      IF lv_k IS INITIAL.
        CONTINUE.
      ENDIF.
      READ TABLE lt_f ASSIGNING FIELD-SYMBOL(<ls_f>) WITH KEY key = lv_k.
      IF sy-subrc = 0.
        <ls_f>-n = <ls_f>-n + 1.
      ELSE.
        INSERT VALUE ty_f( key = lv_k n = 1 ) INTO TABLE lt_f.
      ENDIF.
    ENDLOOP.
    LOOP AT lt_f INTO DATA(ls_f) WHERE n = 1.
      APPEND ls_f-key TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD bind_columns.
    IF it_head IS INITIAL.
      RETURN.
    ENDIF.

    " ---- what the file's heading line holds ---------------------------
    " Every occurrence of every heading, in file order. A heading that
    " appears more than once is not thrown away: the second "Terms of
    " payment key" in the file belongs to the second one in the template.
    TYPES: BEGIN OF ty_h,   key TYPE string, col TYPE i, n TYPE i, END OF ty_h.
    TYPES: BEGIN OF ty_occ, key TYPE string, seq TYPE i, col TYPE i, END OF ty_occ.
    TYPES: BEGIN OF ty_bc,  col TYPE i,      key TYPE string, END OF ty_bc.
    DATA lt_cnt   TYPE SORTED TABLE OF ty_h   WITH UNIQUE KEY key.
    DATA lt_occ   TYPE SORTED TABLE OF ty_occ WITH UNIQUE KEY key seq.
    DATA lt_bycol TYPE SORTED TABLE OF ty_bc  WITH UNIQUE KEY col.

    LOOP AT it_head INTO DATA(lv_h).
      " The column number has to be taken here, before anything else runs.
      " READ TABLE on a sorted table is a binary search, and SAP sets
      " SY-TABIX to the position the key WOULD be inserted at when it finds
      " nothing - so reading SY-TABIX after it gives the heading's place in
      " the alphabet instead of its place in the file.
      DATA(lv_col) = sy-tabix.
      DATA(lv_k)   = lcl_util=>squash( lv_h ).
      IF lv_k IS INITIAL.
        CONTINUE.
      ENDIF.
      DATA lv_seq TYPE i.
      READ TABLE lt_cnt ASSIGNING FIELD-SYMBOL(<ls_c>) WITH KEY key = lv_k.
      IF sy-subrc = 0.
        <ls_c>-n = <ls_c>-n + 1.
        lv_seq   = <ls_c>-n.
      ELSE.
        INSERT VALUE ty_h( key = lv_k col = lv_col n = 1 ) INTO TABLE lt_cnt.
        lv_seq = 1.
      ENDIF.
      INSERT VALUE ty_occ( key = lv_k seq = lv_seq col = lv_col ) INTO TABLE lt_occ.
      INSERT VALUE ty_bc( col = lv_col key = lv_k ) INTO TABLE lt_bycol.
    ENDLOOP.

    " ---- and how often the template uses each heading ------------------
    DATA lt_mcnt TYPE SORTED TABLE OF ty_h WITH UNIQUE KEY key.
    LOOP AT mt_map INTO DATA(ls_c1) WHERE hdr IS NOT INITIAL.
      DATA(lv_ck) = CONV string( ls_c1-hdr ).
      READ TABLE lt_mcnt ASSIGNING FIELD-SYMBOL(<ls_mc>) WITH KEY key = lv_ck.
      IF sy-subrc = 0.
        <ls_mc>-n = <ls_mc>-n + 1.
      ELSE.
        INSERT VALUE ty_h( key = lv_ck n = 1 ) INTO TABLE lt_mcnt.
      ENDIF.
    ENDLOOP.

    DATA lt_done TYPE SORTED TABLE OF i WITH NON-UNIQUE KEY table_line.
    DATA lt_used TYPE SORTED TABLE OF i WITH NON-UNIQUE KEY table_line.
    DATA lt_seen TYPE SORTED TABLE OF ty_h WITH UNIQUE KEY key.
    DATA lv_moved TYPE i.
    DATA lv_namb  TYPE i.

    " ---- first pass: the heading the template carries above the column --
    " A repeated heading is matched by its occurrence, and only when the
    " file repeats it exactly as often as the template does - otherwise
    " there is no way to tell which is which and the column stays put.
    LOOP AT mt_map ASSIGNING FIELD-SYMBOL(<ls_m>) WHERE hdr IS NOT INITIAL.
      DATA(lv_ix) = sy-tabix.
      DATA(lv_key) = CONV string( <ls_m>-hdr ).

      DATA lv_mseq TYPE i.
      READ TABLE lt_seen ASSIGNING FIELD-SYMBOL(<ls_s>) WITH KEY key = lv_key.
      IF sy-subrc = 0.
        <ls_s>-n = <ls_s>-n + 1.
        lv_mseq  = <ls_s>-n.
      ELSE.
        INSERT VALUE ty_h( key = lv_key n = 1 ) INTO TABLE lt_seen.
        lv_mseq = 1.
      ENDIF.

      READ TABLE lt_cnt  INTO DATA(ls_fc) WITH KEY key = lv_key.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      READ TABLE lt_mcnt INTO DATA(ls_mc) WITH KEY key = lv_key.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      " The file must repeat the heading at least as often as the template
      " does; the nth in the template is then the nth in the file. Fewer in
      " the file than in the template means one of them was removed and
      " there is no telling which. Reading them by position would load each
      " with its neighbour's value, so they are left empty instead.
      IF ls_fc-n < ls_mc-n.
        <ls_m>-col = 0.
        lv_namb = lv_namb + 1.
        INSERT lv_ix INTO TABLE lt_done.
        CONTINUE.
      ENDIF.
      READ TABLE lt_occ INTO DATA(ls_o) WITH KEY key = lv_key seq = lv_mseq.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.

      IF ls_o-col <> <ls_m>-col.
        lv_moved = lv_moved + 1.
      ENDIF.
      <ls_m>-col = ls_o-col.
      INSERT lv_ix   INTO TABLE lt_done.
      INSERT ls_o-col INTO TABLE lt_used.
    ENDLOOP.

    " ---- second pass: the technical field name -------------------------
    " For files headed with field names rather than the template wording.
    " Only names that occur once in this scenario, once in the file, and
    " only columns no heading has already claimed.
    DATA(lt_fk) = fld_keys( ).
    LOOP AT mt_map ASSIGNING <ls_m>.
      DATA(lv_ix2) = sy-tabix.
      IF line_exists( lt_done[ table_line = lv_ix2 ] ).
        CONTINUE.
      ENDIF.
      DATA(lv_fk) = lcl_util=>squash( <ls_m>-fld ).
      IF lv_fk IS INITIAL.
        CONTINUE.
      ENDIF.
      " TABLE-FIELD - KNB1-AKONT, KNVV-ZTERM - names the field outright, so
      " it is taken even for a name the template uses in two places.
      DATA(lv_tq) = tab_key( <ls_m> ).
      DATA lv_hit TYPE abap_bool.
      lv_hit = abap_false.
      IF lv_tq IS NOT INITIAL.
        READ TABLE lt_cnt INTO ls_fc WITH KEY key = lv_tq.
        lv_hit = xsdbool( sy-subrc = 0 ).
      ENDIF.
      IF lv_hit = abap_false.
        IF NOT line_exists( lt_fk[ table_line = lv_fk ] ).
          CONTINUE.
        ENDIF.
        READ TABLE lt_cnt INTO ls_fc WITH KEY key = lv_fk.
        IF sy-subrc <> 0.
          CONTINUE.
        ENDIF.
      ENDIF.
      IF ls_fc-n <> 1
         OR line_exists( lt_used[ table_line = ls_fc-col ] ).
        CONTINUE.
      ENDIF.
      IF ls_fc-col <> <ls_m>-col.
        lv_moved = lv_moved + 1.
      ENDIF.
      <ls_m>-col = ls_fc-col.
      INSERT lv_ix2   INTO TABLE lt_done.
      INSERT ls_fc-col INTO TABLE lt_used.
    ENDLOOP.

    IF lt_done IS INITIAL.
      " No heading in this file was recognised at all, so there is nothing
      " to say and nothing to protect against - the file is read exactly as
      " the template is laid out.
      RETURN.
    ENDIF.

    " ---- what is left is read by position ------------------------------
    " And a position another field has already been found at cannot be
    " read: on a file with a column inserted or removed it holds the
    " neighbour's value, and a wrong value is worse than none.
    DATA lv_miss  TYPE string.
    DATA lv_nmiss TYPE i.
    DATA lv_nblank TYPE i.
    LOOP AT mt_map ASSIGNING <ls_m>.
      DATA(lv_ix3) = sy-tabix.
      IF line_exists( lt_done[ table_line = lv_ix3 ] ).
        CONTINUE.
      ENDIF.
      lv_nmiss = lv_nmiss + 1.
      IF lv_nmiss <= 12.
        lv_miss = COND string( WHEN lv_miss IS INITIAL
                               THEN |{ <ls_m>-fld }({ <ls_m>-col })|
                               ELSE |{ lv_miss }, { <ls_m>-fld }({ <ls_m>-col })| ).
      ENDIF.
      " Two reasons not to read the position after all. Either another
      " field has already been found there, or the heading sitting there is
      " one this scenario knows and it belongs to a different field. Both
      " mean the column has moved and the position now holds someone else's
      " value, which is worse than none.
      DATA(lv_blank) = xsdbool( line_exists( lt_used[ table_line = <ls_m>-col ] ) ).
      IF lv_blank = abap_false.
        READ TABLE lt_bycol INTO DATA(ls_bc) WITH KEY col = <ls_m>-col.
        IF sy-subrc = 0
           AND ls_bc-key <> CONV string( <ls_m>-hdr )
           AND ls_bc-key <> lcl_util=>squash( <ls_m>-fld )
           AND ( line_exists( lt_mcnt[ key = ls_bc-key ] )
              OR line_exists( lt_fk[ table_line = ls_bc-key ] ) ).
          lv_blank = abap_true.
        ENDIF.
      ENDIF.
      IF lv_blank = abap_true.
        <ls_m>-col = 0.
        lv_nblank = lv_nblank + 1.
      ENDIF.
    ENDLOOP.

    " One line each, not one per column.
    IF lv_moved > 0.
      mo_log->add( iv_row = 0 iv_type = 'I'
                   iv_text = |{ lv_moved } column(s) sit elsewhere in this file than in | &&
                             |the template - each was read from where its heading is| ).
    ENDIF.
    IF lv_nmiss > 0.
      mo_log->add( iv_row = 0 iv_type = 'I'
                   iv_text = |{ lv_nmiss } column(s) carry no heading this program recognises | &&
                             |and were read by position: { lv_miss }| ).
    ENDIF.
    IF lv_nblank > 0.
      mo_log->add( iv_row = 0 iv_type = 'W'
                   iv_text = |{ lv_nblank } of those sit where another field was found, so they | &&
                             |were left empty rather than loaded with a neighbour's value - | &&
                             |give those columns their template heading| ).
    ENDIF.
    IF lv_namb > 0.
      mo_log->add( iv_row = 0 iv_type = 'W'
                   iv_text = |{ lv_namb } column(s) carry a heading the template repeats, and this | &&
                             |file repeats it fewer times - which is which cannot be told, so | &&
                             |they were left empty. Restore the template's columns| ).
    ENDIF.
  ENDMETHOD.

  METHOD run.
    LOOP AT it_row INTO DATA(ls_row).
      master( ls_row ).
      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        mo_log->add( iv_row = ls_row-row iv_type = 'W'
                     iv_text = 'Stopped at the first faulty row' ).
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD key_kunnr.
    " The customer a key cell names, whether it holds the customer number
    " or the business partner number. An unknown number is handed back as
    " it stands, so the caller's own "does not exist" check still speaks.
    rv = lcl_util=>alpha( iv_in = iv_cell iv_len = 10 ).
    IF rv IS INITIAL.
      RETURN.
    ENDIF.

    DATA: lv_kunnr TYPE kunnr,
          lv_bp    TYPE bu_partner.
    lcl_cfg=>get( )->cust_of( EXPORTING iv_in      = rv
                              IMPORTING ev_kunnr   = lv_kunnr
                                        ev_from_bp = lv_bp ).
    IF lv_bp IS INITIAL OR lv_kunnr IS INITIAL.
      RETURN.                            " a customer number, or neither
    ENDIF.

    mo_log->add( iv_row = iv_row iv_kunnr = lv_kunnr iv_type = 'I'
                 iv_text = |{ rv ALPHA = OUT } is business partner | &&
                           |{ lv_bp ALPHA = OUT } - customer | &&
                           |{ lv_kunnr ALPHA = OUT } is used| ).
    rv = lv_kunnr.
  ENDMETHOD.

  METHOD key_padded.
    DATA(lv_tab) = COND string( WHEN iv_fld = 'BUKRS' THEN `KNB1` ELSE `KNVV` ).
    rv = lcl_cfg=>get( )->code_padded( iv_tab = lv_tab iv_fld = iv_fld
                                       iv_val = iv_val iv_len = iv_len ).
    IF rv <> iv_val.
      mo_log->add( iv_row = iv_row iv_type = 'I' iv_struc = lv_tab iv_fld = iv_fld
                   iv_text = |"{ iv_val }" read as "{ rv }" - Excel drops the leading zero of a code| ).
    ENDIF.
  ENDMETHOD.

  METHOD skip_reason.
    CASE iv_what.
      WHEN 'BANK'.
        rv = `bank details belong to the business partner; maintain them in transaction BP`.
      WHEN 'PARTNER'.
        rv = `partner functions are not loaded here; maintain them in transaction BP, ` &&
             `sales area data, Partner Functions`.
      WHEN 'CREDIT'.
        rv = `credit limits are loaded with the Credit limit template of this program`.
      WHEN 'COMPANY'.
        rv = `only one company code is loaded from a row; a further one is added with the ` &&
             `Customer extension template`.
      WHEN OTHERS.
        rv = `this program has no customer master field for it`.
    ENDCASE.
  ENDMETHOD.


  METHOD set_comp.
    ASSIGN COMPONENT iv_fld OF STRUCTURE cs_data TO FIELD-SYMBOL(<lv_t>).
    IF sy-subrc <> 0.
      mo_log->add( iv_row = iv_row iv_type = 'E'
                   iv_struc = iv_struc iv_fld = iv_fld
                   iv_text = |Field { iv_fld } does not exist on { iv_struc }| ).
      RETURN.
    ENDIF.

    DATA(lv_in) = condense( CONV string( iv_val ) ).

    IF lv_in = gc_clear.
      CLEAR <lv_t>.
    ELSEIF lv_in IS INITIAL.
      " A blank cell means "leave alone", so no DATAX flag is set.
      RETURN.
    ELSE.
      " Every branch below writes into a field the caller named at runtime,
      " so the target can be a number or a date. A cell that is not one
      " belongs in the log, not in a short dump.
      TRY.
        CASE iv_cnv.
          WHEN 'AL' OR 'GL'.
            " GL was never handled here, so the seven AKONT columns fell
            " through to WHEN OTHERS and reached the API with no conversion
            " at all. Both codes now take the same path.
            "
            " The padding length is read from the target field itself, so it
            " is always the real DDIC length - 10 for KUNNR, LIFNR, AKONT and
            " FDGRV, 6 for VBUND - and cannot drift out of step with a table.
            DATA(lv_len) = lcl_util=>char_len( <lv_t> ).
            IF lv_len > 0.
              <lv_t> = lcl_util=>alpha( iv_in = lv_in iv_len = lv_len ).
            ELSE.
              " not a character field, so there is nothing to pad
              <lv_t> = lv_in.
            ENDIF.
          WHEN 'DT'.
            DATA(lv_d) = lcl_util=>to_date( lv_in ).
            IF lv_d IS INITIAL.
              mo_log->add( iv_row = iv_row iv_type = 'E'
                           iv_struc = iv_struc iv_fld = iv_fld
                           iv_text = |"{ lv_in }" is not a valid date| ).
              RETURN.
            ENDIF.
            <lv_t> = lv_d.
          WHEN 'NM'.
            <lv_t> = lcl_util=>to_int( lv_in ).
          WHEN 'TT'.
            <lv_t> = lcl_cfg=>get( )->title_key( lv_in ).
          WHEN 'LG'.
            " Never through WHEN OTHERS: LANGU is one character, so a two
            " letter ISO code would be read there as a flag written out in
            " full - NO, the code for Norwegian, clears the field and JA,
            " the code for Japanese, sets it to X - and what survived that
            " would be cut to its first letter, filing ES under English.
            DATA(lv_lg) = lcl_util=>lang( lv_in ).
            IF lv_lg IS INITIAL.
              mo_log->add( iv_row = iv_row iv_type = 'W'
                           iv_struc = iv_struc iv_fld = iv_fld
                           iv_text = |"{ lv_in }" is not a language key - the field is left alone| ).
              RETURN.
            ENDIF.
            <lv_t> = lv_lg.
          WHEN OTHERS.
            " A word in a one character field is a flag written out in full.
            DATA(lv_w) = lcl_util=>char_len( <lv_t> ).
            IF lv_w = 1 AND strlen( lv_in ) > 1.
              <lv_t> = lcl_util=>flag( lv_in ).
            ELSE.
              " Excel turns a code typed as 01 into the number 1. Shipping
              " conditions, account assignment group, customer group and the
              " like are character keys, and "1" is not "01" in their check
              " table. A digits-only value shorter than the field is padded
              " when only the padded key exists there.
              DATA lv_kind TYPE c LENGTH 1.
              DESCRIBE FIELD <lv_t> TYPE lv_kind.
              DATA(lv_pv) = lv_in.
              IF lv_kind = 'C' AND lv_w > 1.
                lv_pv = lcl_cfg=>get( )->code_padded( iv_tab = iv_struc iv_fld = iv_fld
                                                      iv_val = lv_in    iv_len = lv_w ).
                IF lv_pv <> lv_in.
                  mo_log->add( iv_row = iv_row iv_type = 'I'
                               iv_struc = iv_struc iv_fld = iv_fld
                               iv_text = |"{ lv_in }" read as "{ lv_pv }" - Excel drops the leading | &&
                                         |zero of a code| ).
                ENDIF.
              ENDIF.
              <lv_t> = lv_pv.
            ENDIF.
        ENDCASE.
        CATCH cx_sy_conversion_error.
          mo_log->add( iv_row = iv_row iv_type = 'E'
                       iv_struc = iv_struc iv_fld = iv_fld
                       iv_text = |"{ lv_in }" does not fit { iv_fld }| ).
          RETURN.
      ENDTRY.
    ENDIF.

    " DATAX carries the same component names as DATA.
    ASSIGN COMPONENT iv_fld OF STRUCTURE cs_datax TO FIELD-SYMBOL(<lv_x>).
    IF sy-subrc = 0.
      <lv_x> = abap_true.
    ENDIF.
  ENDMETHOD.

  METHOD bp_copy.
    FIELD-SYMBOLS <lv_v> TYPE any.
    ASSIGN COMPONENT iv_from OF STRUCTURE is_post TO <lv_v>.
    IF sy-subrc <> 0 OR <lv_v> IS INITIAL.
      RETURN.
    ENDIF.
    set_comp( EXPORTING iv_fld = iv_to iv_val = <lv_v>
                        iv_cnv = '' iv_row = iv_row iv_struc = 'BP'
              CHANGING  cs_data  = cs_data
                        cs_datax = cs_datax ).
  ENDMETHOD.

  METHOD ref_fill.
    CLEAR ev_n.
    " The included view, not COMPONENTS: the API structures carry includes,
    " and every field inside one has to be reached by its own name.
    DATA(lo_sd) = CAST cl_abap_structdescr( cl_abap_typedescr=>describe_by_data( cs_data ) ).
    DATA(lt_comp) = lo_sd->get_included_view( ).
    LOOP AT lt_comp INTO DATA(ls_c).
      DATA(lv_name) = CONV string( ls_c-name ).
      IF iv_except CS |,{ lv_name },|.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT lv_name OF STRUCTURE is_ref TO FIELD-SYMBOL(<lv_r>).
      IF sy-subrc <> 0 OR <lv_r> IS INITIAL.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT lv_name OF STRUCTURE cs_datax TO FIELD-SYMBOL(<lv_x>).
      IF sy-subrc <> 0 OR <lv_x> IS NOT INITIAL.
        CONTINUE.                                " the file gave this one
      ENDIF.
      ASSIGN COMPONENT lv_name OF STRUCTURE cs_data TO FIELD-SYMBOL(<lv_d>).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      TRY.
          <lv_d> = <lv_r>.
        CATCH cx_sy_conversion_error.
          CONTINUE.
      ENDTRY.
      <lv_x> = abap_true.
      ev_n = ev_n + 1.
    ENDLOOP.
  ENDMETHOD.

  METHOD master.
    DATA(lo_cfg) = lcl_cfg=>get( ).
    mo_lic->reset( ).

    " ---- 1. keys -------------------------------------------------------
    DATA: lv_kunnr TYPE kunnr,
          lv_bukrs TYPE bukrs,
          lv_vkorg TYPE vkorg,
          lv_vtweg TYPE vtweg,
          lv_spart TYPE spart,
          lv_ktokd TYPE ktokd.
    DATA: lv_kt   TYPE string,
          lv_code TYPE string,
          lv_rest TYPE string.

    LOOP AT mt_map INTO DATA(ls_k) WHERE node = gc_n_key.
      DATA(lv_v) = lcl_util=>cell( is_row = is_row iv_col = ls_k-col ).
      CASE ls_k-fld.
        WHEN 'KUNNR'. lv_kunnr = key_kunnr( iv_cell = lv_v iv_row = is_row-row ).
          " Excel turns a key typed as 01 into the number 1, and sales area
          " 1000/1/0 is then not the customer's 1000/01/00 - the row was
          " told "not in sales area" and nothing was blocked or unblocked
          " there. A digits-only key is padded when only the padded one is
          " in its check table.
        WHEN 'BUKRS'. lv_bukrs = key_padded( iv_fld = 'BUKRS' iv_val = lv_v iv_len = 4 iv_row = is_row-row ).
        WHEN 'VKORG'. lv_vkorg = key_padded( iv_fld = 'VKORG' iv_val = lv_v iv_len = 4 iv_row = is_row-row ).
        WHEN 'VTWEG'. lv_vtweg = key_padded( iv_fld = 'VTWEG' iv_val = lv_v iv_len = 2 iv_row = is_row-row ).
        WHEN 'SPART'. lv_spart = key_padded( iv_fld = 'SPART' iv_val = lv_v iv_len = 2 iv_row = is_row-row ).
        WHEN 'KTOKD'.
          " Some tabs put a picking list in this cell, for example
          " "ZDOM - Sold-to Customer" followed by more lines. Keep only the
          " code in front, and do it on the string before the value is
          " truncated into a CHAR4 field.
          lv_kt = lv_v.
          REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>newline
                  IN lv_kt WITH ` `.
          REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>cr_lf
                  IN lv_kt WITH ` `.
          IF lv_kt CA ` `.
            SPLIT lv_kt AT ` ` INTO lv_code lv_rest.
            lv_kt = lv_code.
          ENDIF.
          lv_ktokd = lv_kt.
      ENDCASE.
    ENDLOOP.

    IF lv_ktokd IS NOT INITIAL AND lo_cfg->ok_ktokd( lv_ktokd ) = abap_false.
      mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'
                   iv_fld = 'KTOKD'
                   iv_text = |Account group { lv_ktokd } does not exist| ).
      RETURN.
    ENDIF.
    " One file per account group: Cipla INC sends YVSP, YSHP and YVMI as
    " three tabs or three files, and the screen names the one being loaded.
    " A row of another account group whose template has other columns was
    " laid out for that template - read with this one, its cells would land
    " in the wrong fields. Account groups sharing a layout (Exelan's YVSP,
    " YVMI and YVTO) may still share a file.
    IF p_crt = abap_true AND lv_ktokd IS NOT INITIAL AND lv_ktokd <> p_ktokd.
      DATA(lv_rtmpl) = lcl_tmpl=>resolve( iv_regn = p_regn iv_ktokd = lv_ktokd ).
      IF lv_rtmpl <> mv_tmpl.
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'
                     iv_fld = 'KTOKD'
                     iv_text = COND #(
                       WHEN lv_rtmpl IS INITIAL
                       THEN |Account group { lv_ktokd } is not offered for | &&
                            |{ lcl_tmpl=>region_text( p_regn ) } - the row is not loaded|
                       ELSE |Row is account group { lv_ktokd }, but { p_ktokd } is selected | &&
                            |and the two have different columns - choose { lv_ktokd } on the | &&
                            |screen and load its own file or tab| ) ).
        RETURN.
      ENDIF.
    ENDIF.

    DATA(lv_exists) = COND abap_bool(
      WHEN lv_kunnr IS INITIAL THEN abap_false
      ELSE lo_cfg->cust_exists( lv_kunnr ) ).
    DATA(lv_task) = COND cmd_ei_object_task(
      WHEN lv_exists = abap_true THEN gc_u ELSE gc_i ).

    IF lv_kunnr IS INITIAL AND lv_ktokd IS INITIAL.
      mo_log->add( iv_row = is_row-row iv_type = 'E'
                   iv_text = 'Neither a customer number nor an account group is given' ).
      RETURN.
    ENDIF.

    " ---- 1a. the columns that are not fields ----------------------------
    " The reference columns are XD01's "create with reference": the company
    " code and sales area named there are copied, and the row's own cells
    " override them. The extension tab relies on them for everything it does
    " not carry - reconciliation account, sort key, Incoterms, exchange rate
    " type. The XD05 tab's first column says whether the row blocks or
    " unblocks; the workbook's own example writes "for Unblocking" with every
    " block cell empty.
    DATA: lv_rkunnr TYPE kunnr,
          lv_rbukrs TYPE bukrs,
          lv_rvkorg TYPE vkorg,
          lv_rvtweg TYPE vtweg,
          lv_rspart TYPE spart,
          lv_unblk  TYPE abap_bool,
          lv_blklbl TYPE abap_bool.
    LOOP AT mt_map INTO DATA(ls_r) WHERE node = '-'.
      DATA(lv_rv) = lcl_util=>cell( is_row = is_row iv_col = ls_r-col ).
      IF lv_rv IS INITIAL.
        CONTINUE.
      ENDIF.
      CASE ls_r-hdr.
        WHEN 'REFERENCEFORCUSTOMERMATCHCODEFIELD'.
          lv_rkunnr = key_kunnr( iv_cell = lv_rv iv_row = is_row-row ).
        WHEN 'REFERENCECOMPANYCODE' OR 'REFCOMPANYCODE'.
          lv_rbukrs = lv_rv.
        WHEN 'REFERENCESALESORGANIZATION' OR 'REFSALESORGANIZATION'.
          lv_rvkorg = lv_rv.
        WHEN 'REFERENCEDISTRIBUTIONCHANNEL' OR 'REFDISTRIBUTIONCHANNEL'.
          lv_rvtweg = lv_rv.
        WHEN 'DIVISIONTHATISUSEDASAREFERENCE' OR 'REFDIVISION'.
          lv_rspart = lv_rv.
        WHEN 'BLOCKINGORUNBLOCKING'.
          " "for Unblocking", "Unblock", "UNBLK" - and the workbook's own
          " "for Ubblocking".
          DATA(lv_lbl) = lcl_util=>squash( lv_rv ).
          lv_unblk = xsdbool( lv_lbl CS 'UNBL' OR lv_lbl CS 'UBBL'
                           OR lv_lbl CS 'UNLOCK' OR lv_lbl = 'U' ).
          lv_blklbl = xsdbool( lv_unblk = abap_false
                               AND ( lv_lbl CS 'BLOCK' OR lv_lbl = 'B' ) ).
      ENDCASE.
    ENDLOOP.

    " The block template is the customer's block state, as the XD05
    " recording it replaces was: a filled cell sets a block, an empty cell
    " removes it. Cipla's own XD05 file has no "Blocking or unblocking"
    " column at all (November 2026), and with empty meaning "leave alone"
    " it could block but never unblock. Only a row that says "for
    " Blocking" in that column keeps the old reading - an empty cell leaves
    " the block as it is.
    DATA(lv_state) = xsdbool( lv_unblk = abap_true
                              OR ( mv_tmpl = gc_tmpl_blk AND lv_blklbl = abap_false ) ).

    " ---- 2. build the customer node ------------------------------------
    DATA ls_cust TYPE cmds_ei_extern.
    CLEAR ls_cust.
    ls_cust-header-object_instance-kunnr = lv_kunnr.
    ls_cust-header-object_task           = lv_task.
    " Only when the row gives one: the XD05 tab has no account group column,
    " and a blank sent with its flag set asks the API to clear it.
    IF lv_ktokd IS NOT INITIAL.
      ls_cust-central_data-central-data-ktokd  = lv_ktokd.
      ls_cust-central_data-central-datax-ktokd = abap_true.
    ENDIF.
    ls_cust-central_data-address-task        = lv_task.

    DATA ls_comp TYPE cmds_ei_company.
    DATA ls_sale TYPE cmds_ei_sales.
    CLEAR: ls_comp, ls_sale.
    " "Modify" is not a task the customer API accepts - every node has to
    " say whether it is an insert or an update, so each one is asked for.
    ls_comp-task = COND #( WHEN lv_exists = abap_true
                            AND lo_cfg->has_knb1( iv_kunnr = lv_kunnr
                                                  iv_bukrs = lv_bukrs ) = abap_true
                           THEN gc_u ELSE gc_i ).
    ls_comp-data_key-bukrs = lv_bukrs.
    ls_sale-task = COND #( WHEN lv_exists = abap_true
                            AND lo_cfg->has_knvv( iv_kunnr = lv_kunnr
                                                  iv_vkorg = lv_vkorg
                                                  iv_vtweg = lv_vtweg
                                                  iv_spart = lv_spart ) = abap_true
                           THEN gc_u ELSE gc_i ).
    ls_sale-data_key-vkorg = lv_vkorg.
    ls_sale-data_key-vtweg = lv_vtweg.
    ls_sale-data_key-spart = lv_spart.

    DATA(lv_aland) = lo_cfg->aland_of( lv_vkorg ).

    DATA: lv_tel TYPE string,
          lv_mob TYPE string,
          lv_fax TYPE string,
          lv_smt TYPE string,
          lv_adh TYPE string.

    " Which tax column of the template this is, counted over every tax
    " column whether its cell is filled or not.
    DATA lv_tnth TYPE i.

    " The tax number columns (STCD1 .. STCD6, STCEG) of the row. They go to
    " the business partner, not into KNA1 - see step 5a.
    TYPES: BEGIN OF ty_txn,
             fld TYPE fieldname,
             val TYPE string,
             col TYPE i,
           END OF ty_txn.
    DATA lt_txn TYPE STANDARD TABLE OF ty_txn WITH EMPTY KEY.

    LOOP AT mt_map INTO DATA(ls_m) WHERE node <> gc_n_key.
      DATA(lv_cell) = lcl_util=>cell( is_row = is_row iv_col = ls_m-col ).
      IF ls_m-node = gc_n_tax.
        lv_tnth = lv_tnth + 1.
      ENDIF.
      " An unblocking row - and a block row that does not say "for
      " Blocking" - clears every block its cells leave empty. Without this
      " an empty cell meant "leave alone", as it does everywhere else, so an
      " unblocking row was posted and changed nothing.
      IF lv_state = abap_true AND lv_cell IS INITIAL
         AND ( ls_m-node = gc_n_cent OR ls_m-node = gc_n_comp OR ls_m-node = gc_n_sale ).
        lv_cell = gc_clear.
      ELSEIF lv_unblk = abap_true AND lv_cell <> gc_clear
         AND ( ls_m-node = gc_n_cent OR ls_m-node = gc_n_comp OR ls_m-node = gc_n_sale ).
        " A filled block cell keeps that block, also on an unblocking row -
        " so one block can be kept while the others go. But the download
        " writes the customer's current blocks into these cells, and a
        " downloaded file marked "for Unblocking" and uploaded as it was
        " sent every block back unchanged, with no word in the log.
        DATA(lv_bst) = SWITCH string( ls_m-node WHEN gc_n_cent THEN `KNA1`
                                                WHEN gc_n_comp THEN `KNB1`
                                                ELSE `KNVV` ).
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'W'
                     iv_struc = lv_bst iv_fld = ls_m-fld
                     iv_text = |Column { ls_m-col } ({ lv_bst }-{ ls_m-fld }) holds "{ lv_cell }" on an | &&
                               |unblocking row, so that block is kept - empty the cell to remove it| ).
      ENDIF.
      IF lv_cell IS INITIAL.
        CONTINUE.
      ENDIF.

      CASE ls_m-node.

        WHEN gc_n_cent.
          IF ls_m-fld = 'STCEG' OR ( ls_m-fld CP 'STCD+' AND ls_m-fld+4(1) CA '123456' ).
            APPEND VALUE #( fld = ls_m-fld val = lv_cell col = ls_m-col ) TO lt_txn.
            CONTINUE.
          ENDIF.
          set_comp( EXPORTING iv_fld = ls_m-fld iv_val = lv_cell
                              iv_cnv = ls_m-cnv iv_row = is_row-row
                              iv_struc = 'KNA1'
                    CHANGING  cs_data  = ls_cust-central_data-central-data
                              cs_datax = ls_cust-central_data-central-datax ).

        WHEN gc_n_addr.
          set_comp( EXPORTING iv_fld = ls_m-fld iv_val = lv_cell
                              iv_cnv = ls_m-cnv iv_row = is_row-row
                              iv_struc = 'ADDRESS'
                    CHANGING  cs_data  = ls_cust-central_data-address-postal-data
                              cs_datax = ls_cust-central_data-address-postal-datax ).

        WHEN gc_n_comp.
          set_comp( EXPORTING iv_fld = ls_m-fld iv_val = lv_cell
                              iv_cnv = ls_m-cnv iv_row = is_row-row
                              iv_struc = 'KNB1'
                    CHANGING  cs_data  = ls_comp-data
                              cs_datax = ls_comp-datax ).

        WHEN gc_n_sale.
          IF ls_m-fld = 'KVGR3' AND lo_cfg->ok_kvgr3( lv_cell ) = abap_false.
            mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'
                         iv_struc = 'KNVV' iv_fld = 'KVGR3'
                         iv_text = |Customer group 3 "{ lv_cell }" (column { ls_m-col }) is not in TVV3 | &&
                                   |- maintain it with SM30 view V_TVV3 or correct the file| ).
            CONTINUE.
          ENDIF.
          set_comp( EXPORTING iv_fld = ls_m-fld iv_val = lv_cell
                              iv_cnv = ls_m-cnv iv_row = is_row-row
                              iv_struc = 'KNVV'
                    CHANGING  cs_data  = ls_sale-data
                              cs_datax = ls_sale-datax ).

        WHEN gc_n_comm.
          CASE ls_m-fld.
            WHEN 'TEL'. lv_tel = lv_cell.
            WHEN 'MOB'. lv_mob = lv_cell.
            WHEN 'FAX'. lv_fax = lv_cell.
            WHEN 'SMT'. lv_smt = lv_cell.
          ENDCASE.

        WHEN gc_n_tax.
          " The named tabs give the tax category outright; the positional
          " tabs give an ordinal (#1 .. #5) resolved against TSTL.
          DATA lv_tatyp TYPE tatyp.
          CLEAR lv_tatyp.
          IF ls_m-fld(1) = '#'.
            lv_tatyp = lo_cfg->tax_cat_nth(
                         iv_aland = lv_aland
                         iv_nth   = CONV i( ls_m-fld+1 ) ).
          ELSE.
            lv_tatyp = ls_m-fld.
            " A heading that names a category of another country. Invagen's
            " domestic tab was copied from India's and still heads its tax
            " columns JOCG, JTC1, JTX1 and JTX2, which the US does not have,
            " so a US customer was refused for all four even with zeros in
            " them. The column is then what it was to the recording it came
            " from: the nth tax classification of the row's own country, in
            " TSTL order - the order the customer master screen shows them.
            IF lo_cfg->tax_cat_ok( iv_aland = lv_aland iv_tatyp = lv_tatyp ) = abap_false.
              DATA(lv_named) = lv_tatyp.
              lv_tatyp = lo_cfg->tax_cat_nth( iv_aland = lv_aland iv_nth = lv_tnth ).
              IF lv_tatyp IS NOT INITIAL.
                mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'I'
                             iv_struc = 'KNVI' iv_fld = lv_tatyp
                             iv_text = |Column { ls_m-col } is headed { lv_named }, which is not a tax | &&
                                       |category of { lv_aland } - its value goes to { lv_tatyp }, | &&
                                       |tax category { lv_tnth } of { lv_aland }| ).
              ENDIF.
            ENDIF.
          ENDIF.
          IF lv_tatyp IS INITIAL.
            mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'W'
                         iv_struc = 'KNVI' iv_fld = ls_m-fld
                         iv_text = |Country { lv_aland } has no tax category { lv_tnth } in TSTL - | &&
                                   |column { ls_m-col } ("{ lv_cell }") is not loaded| ).
            CONTINUE.
          ENDIF.
          IF lo_cfg->tax_cat_ok( iv_aland = lv_aland iv_tatyp = lv_tatyp ) = abap_false.
            mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'
                         iv_struc = 'KNVI' iv_fld = lv_tatyp
                         iv_text = |Tax category { lv_tatyp } is not configured for country { lv_aland }| ).
            CONTINUE.
          ENDIF.
          DATA lv_ttask TYPE cmd_ei_object_task.
          lv_ttask = gc_i.
          IF lv_exists = abap_true
             AND lo_cfg->has_knvi( iv_kunnr = lv_kunnr
                                   iv_aland = lv_aland
                                   iv_tatyp = lv_tatyp ) = abap_true.
            lv_ttask = gc_u.
          ENDIF.
          APPEND VALUE cmds_ei_tax_ind(
            task              = lv_ttask
            data_key-aland    = lv_aland
            data_key-tatyp    = lv_tatyp
            data-taxkd        = lv_cell
            datax-taxkd       = abap_true ) TO ls_cust-central_data-tax_ind-tax_ind.

        WHEN gc_n_lic.
          mo_lic->set( iv_fld = ls_m-fld iv_val = lv_cell
                       iv_cnv = ls_m-cnv iv_row = is_row-row ).

        WHEN gc_n_iden.
          lv_adh = lv_cell.

        WHEN gc_n_cont.
          " A contact person is a business partner of its own in S/4HANA,
          " tied to the customer by a relationship - not a field on the
          " customer record. The ZDOC, ZDOD, ZDOF and European ZDOM
          " templates carry contact columns, and the program that this
          " replaces never loaded them either. They are reported rather than
          " dropped, so the file's owner knows to maintain them in BP.
          mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'W'
                       iv_struc = 'KNVK' iv_fld = ls_m-fld
                       iv_text = |Column { ls_m-col } ({ ls_m-fld }) is a contact person | &&
                                 |field - contact persons are separate business partners and | &&
                                 |are not loaded here; maintain them in transaction BP| ).

        WHEN gc_n_skip.
          " Cipla INC's YVMI tab carries columns this program has nowhere to
          " put: four bank blocks, partner functions, the credit fields, a
          " second company code. A filled cell is reported, never dropped
          " silently, so the file's owner knows to maintain it elsewhere.
          mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'W'
                       iv_struc = 'FILE' iv_fld = ls_m-fld
                       iv_text = |Column { ls_m-col } is not loaded - { skip_reason( ls_m-fld ) }| ).

        WHEN gc_n_const OR '-'.
          " The transaction code the old recording carried, the "always X"
          " screen flags, and columns the map knows are not fields: the
          " download writes them so the file looks as the workbook does,
          " and there is nothing on the customer for them to go into.

      ENDCASE.
    ENDLOOP.

    " ---- 2a. a postal code is checked against its country ---------------
    " India's postal codes are six digits, Spain's five, and SAP tests the
    " one against the other. A row that gives a postal code but leaves the
    " country cell empty sends no country at all, and the code is then
    " measured against the wrong country - "Postal code has the wrong
    " length" on a perfectly good six digit code. The country the customer
    " already has is sent with it.
    IF ls_cust-central_data-address-postal-datax-postl_cod1 = abap_true
       AND ls_cust-central_data-address-postal-datax-country <> abap_true.
      DATA(lv_land) = lo_cfg->cust_land1( lv_kunnr ).
      IF lv_land IS INITIAL.
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'
                     iv_struc = 'ADDRESS' iv_fld = 'COUNTRY'
                     iv_text = 'A postal code needs its country - fill the country key column' ).
        RETURN.
      ENDIF.
      ls_cust-central_data-address-postal-data-country  = lv_land.
      ls_cust-central_data-address-postal-datax-country = abap_true.
      mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'I'
                   iv_struc = 'ADDRESS' iv_fld = 'COUNTRY'
                   iv_text = |No country in this row - the postal code is checked against { lv_land }| ).
    ENDIF.

    " ---- 3. communication ----------------------------------------------
    " The line type of CVIS_EI_PHONE_T is CVIS_EI_PHONE_STR, which wraps
    " CVIS_EI_PHONE in a component called CONTACT (plus a REMARK). The same
    " holds for fax and e-mail, so every field goes through CONTACT-.
    IF lv_tel IS NOT INITIAL.
      APPEND VALUE cvis_ei_phone_str(
               contact-task            = gc_i
               contact-data-telephone  = lv_tel
               contact-datax-telephone = abap_true
             ) TO ls_cust-central_data-address-communication-phone-phone.
    ENDIF.
    IF lv_mob IS NOT INITIAL.
      " A mobile number is a telephone entry marked as mobile in R_3_USER.
      " That field is not a flag: SAP's CL_ADDR_MAP=>CONVERT_ADTEL_TO_TELEPHONE
      " takes space or 1 as a landline, 2 or 3 as a mobile, and answers
      " anything else - an X included - with a type X message that brings the
      " transaction down before anything is written.
      APPEND VALUE cvis_ei_phone_str(
               contact-task            = gc_i
               contact-data-telephone  = lv_mob
               contact-data-r_3_user   = gc_mobile
               contact-datax-telephone = abap_true
               contact-datax-r_3_user  = abap_true
             ) TO ls_cust-central_data-address-communication-phone-phone.
    ENDIF.
    IF lv_fax IS NOT INITIAL.
      APPEND VALUE cvis_ei_fax_str(
               contact-task      = gc_i
               contact-data-fax  = lv_fax
               contact-datax-fax = abap_true
             ) TO ls_cust-central_data-address-communication-fax-fax.
    ENDIF.
    IF lv_smt IS NOT INITIAL.
      APPEND VALUE cvis_ei_smtp_str(
               contact-task         = gc_i
               contact-data-e_mail  = lv_smt
               contact-datax-e_mail = abap_true
             ) TO ls_cust-central_data-address-communication-smtp-smtp.
    ENDIF.

    " ---- 3a. copy from the reference company code and sales area -------
    " The reference customer is the one named, or else the row's own
    " customer - an extension usually copies one of its own company codes.
    DATA(lv_refk) = COND kunnr( WHEN lv_rkunnr IS NOT INITIAL THEN lv_rkunnr
                                ELSE lv_kunnr ).
    DATA lv_ncopy TYPE i.
    IF lv_rbukrs IS NOT INITIAL AND lv_bukrs IS NOT INITIAL.
      DATA(ls_rknb1) = lo_cfg->ref_knb1( iv_kunnr = lv_refk iv_bukrs = lv_rbukrs ).
      " A reference without that company code is not an error: ZREM and ZNOT
      " rows name a reference customer that has no company code data at
      " all, because those account groups have none. Nothing is copied and
      " the row goes on with what it carries itself.
      IF ls_rknb1 IS INITIAL.
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_bukrs = lv_bukrs iv_type = 'I'
                     iv_struc = 'KNB1'
                     iv_text = |Reference customer { lv_refk ALPHA = OUT } has no company code | &&
                               |{ lv_rbukrs } - no company code data copied| ).
      ELSE.
        ref_fill( EXPORTING is_ref  = ls_rknb1
                            iv_except = `,MANDT,KUNNR,BUKRS,ERDAT,ERNAM,SPERR,LOEVM,NODEL,ALTKN,` &&
                                      `EIKTO,ZSABE,TLFNS,TLFXS,INTAD,KVERM,ZINDT,DATLZ,`
                  IMPORTING ev_n    = lv_ncopy
                  CHANGING  cs_data = ls_comp-data cs_datax = ls_comp-datax ).
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_bukrs = lv_bukrs iv_type = 'I'
                     iv_struc = 'KNB1'
                     iv_text = |{ lv_ncopy } company code field(s) copied from customer | &&
                               |{ lv_refk ALPHA = OUT }, company code { lv_rbukrs }| ).
      ENDIF.
    ENDIF.
    IF lv_rvkorg IS NOT INITIAL AND lv_vkorg IS NOT INITIAL.
      DATA(lv_rvt) = COND vtweg( WHEN lv_rvtweg IS NOT INITIAL THEN lv_rvtweg ELSE lv_vtweg ).
      DATA(lv_rsp) = COND spart( WHEN lv_rspart IS NOT INITIAL THEN lv_rspart ELSE lv_spart ).
      DATA(ls_rknvv) = lo_cfg->ref_knvv( iv_kunnr = lv_refk iv_vkorg = lv_rvkorg
                                         iv_vtweg = lv_rvt  iv_spart = lv_rsp ).
      IF ls_rknvv IS INITIAL.
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_vkorg = lv_vkorg iv_type = 'I'
                     iv_struc = 'KNVV'
                     iv_text = |Reference customer { lv_refk ALPHA = OUT } has no sales area | &&
                               |{ lv_rvkorg }/{ lv_rvt }/{ lv_rsp } - no sales area data copied| ).
      ELSE.
        ref_fill( EXPORTING is_ref  = ls_rknvv
                            iv_except = `,MANDT,KUNNR,VKORG,VTWEG,SPART,ERDAT,ERNAM,LOEVM,` &&
                                      `AUFSD,LIFSD,FAKSD,CASSD,EIKTO,`
                  IMPORTING ev_n    = lv_ncopy
                  CHANGING  cs_data = ls_sale-data cs_datax = ls_sale-datax ).
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_vkorg = lv_vkorg iv_type = 'I'
                     iv_struc = 'KNVV'
                     iv_text = |{ lv_ncopy } sales area field(s) copied from customer | &&
                               |{ lv_refk ALPHA = OUT }, sales area { lv_rvkorg }/{ lv_rvt }/{ lv_rsp }| ).
      ENDIF.
    ENDIF.

    " ---- 4. company code and sales area --------------------------------
    " A row names a company code because the tab has the column, not because
    " it brings company code data. The ship-to tabs (ZSHP, YSHP) and ZREM and
    " ZNOT carry the column and no company code field at all - those account
    " groups have no company code view. Sent as a bare key, the company code
    " was created without a reconciliation account and the API refused the
    " whole customer: "Required entry field Reconciliation acct is not
    " filled". A company code therefore goes only with data for it.
    IF lv_bukrs IS NOT INITIAL.
      IF ls_comp-task = gc_i AND mv_tmpl = gc_tmpl_blk.
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_bukrs = lv_bukrs iv_type = 'W'
                     iv_text = |The customer is not in company code { lv_bukrs } - there is | &&
                               |nothing there to block or unblock| ).
      ELSEIF ls_comp-datax IS NOT INITIAL.
        APPEND ls_comp TO ls_cust-company_data-company.
      ELSEIF ls_comp-task = gc_i.
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_bukrs = lv_bukrs iv_type = 'I'
                     iv_text = |No company code data in this row, so the customer is not set up | &&
                               |in company code { lv_bukrs } (account groups such as ship-to have | &&
                               |no company code data)| ).
      ENDIF.
    ENDIF.
    " An unblocking row without a sales area cannot reach the sales area
    " blocks, nor one without a company code the posting block there.
    IF lv_state = abap_true AND lv_vkorg IS INITIAL.
      mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'W'
                   iv_text = |No sales area in this row (sales organization, distribution channel, | &&
                             |division) - the sales area blocks are not changed| ).
    ENDIF.
    IF lv_state = abap_true AND lv_bukrs IS INITIAL.
      mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'W'
                   iv_text = |No company code in this row - the company code posting block is not changed| ).
    ENDIF.
    IF lv_vkorg IS NOT INITIAL.
      IF ls_sale-task = gc_i AND mv_tmpl = gc_tmpl_blk.
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_vkorg = lv_vkorg iv_type = 'W'
                     iv_text = |The customer is not in sales area { lv_vkorg }/{ lv_vtweg }/{ lv_spart } | &&
                               |- there is nothing there to block or unblock| ).
      ELSEIF ls_sale-datax IS NOT INITIAL OR ls_sale-task = gc_i.
        APPEND ls_sale TO ls_cust-sales_data-sales.
      ENDIF.
    ENDIF.

    IF mv_tmpl = gc_tmpl_blk AND lv_state = abap_false
       AND ls_cust-central_data-central-datax IS INITIAL
       AND ls_cust-company_data-company IS INITIAL
       AND ls_cust-sales_data-sales IS INITIAL.
      mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'W'
                   iv_text = 'Nothing to block in this row - it says "for Blocking" and every block cell is empty' ).
      RETURN.
    ENDIF.

    " ---- 5. the BP node: category, grouping, roles, Aadhaar ------------
    DATA ls_bp TYPE bus_ei_extern.
    CLEAR ls_bp.
    ls_bp-header-object_task     = lv_task.

    " The partner has to be identified in the message either way - the API
    " answers "Specify at least one number for the business partner"
    " otherwise (message R11 123). A change names the partner it changes by
    " its GUID. A creation has no number yet, because the number comes from
    " the grouping's range, so it is identified by a GUID generated here:
    " that GUID becomes the new partner's PARTNER_GUID.
    DATA lv_guid TYPE bu_partner_guid.
    IF lv_task = gc_i.
      TRY.
          lv_guid = cl_system_uuid=>if_system_uuid_static~create_uuid_x16( ).
        CATCH cx_uuid_error INTO DATA(lx_uuid).
          DATA(lv_ut) = lx_uuid->get_text( ).
          mo_log->add( iv_row = is_row-row iv_type = 'E' iv_text = lv_ut ).
          RETURN.
      ENDTRY.
    ELSEIF lv_kunnr IS NOT INITIAL.
      lv_guid = lo_cfg->cust_guid( lv_kunnr ).
    ENDIF.
    IF lv_guid IS NOT INITIAL.
      ls_bp-header-object_instance-bpartnerguid = lv_guid.
    ENDIF.
    ls_bp-central_data-common-data-bp_control-category = gc_org.

    " A creation has to state the grouping: it is what gives the new partner
    " its number range, and without it the API answers "Specify at least one
    " number for the business partner". It is not derived from the account
    " group on its own - the mapping is CVI customising, SM30 view
    " CVIV_CUST_TO_BP1. The selection screen overrides it.
    IF lv_task = gc_i.
      DATA lv_grp TYPE bu_group.
      lv_grp = p_bpgrp.
      IF lv_grp IS INITIAL.
        lv_grp = lo_cfg->bp_group( lv_ktokd ).
      ENDIF.
      IF lv_grp IS INITIAL.
        mo_log->add( iv_row = is_row-row iv_type = 'E' iv_fld = 'KTOKD'
                     iv_text = |Account group { lv_ktokd } has no business partner grouping in | &&
                               |CVIC_CUST_TO_BP1 - maintain it with SM30 view CVIV_CUST_TO_BP1, | &&
                               |or give a grouping on the selection screen| ).
        RETURN.
      ENDIF.
      ls_bp-central_data-common-data-bp_control-grouping = lv_grp.
    ELSEIF p_bpgrp IS NOT INITIAL.
      ls_bp-central_data-common-data-bp_control-grouping = p_bpgrp.
    ENDIF.

    " The roles the account group creates are CVI customising too, SM30 view
    " CVIV_CUST_TO_BP2. Where that is not maintained, the two standard
    " customer roles are used: FI, plus SD when the row carries a sales area.
    DATA(lv_bp) = COND bu_partner( WHEN lv_task <> gc_i AND lv_kunnr IS NOT INITIAL
                                   THEN lo_cfg->cust_bp( lv_kunnr ) ).
    DATA(lt_roles) = lo_cfg->bp_roles( lv_ktokd ).
    IF lt_roles IS INITIAL.
      APPEND gc_role_fi TO lt_roles.
      IF lv_vkorg IS NOT INITIAL.
        APPEND gc_role_sd TO lt_roles.
      ENDIF.
    ENDIF.

    " A role the partner already has is an update, a new one an insert.
    DATA lv_rtask TYPE cmd_ei_object_task.
    LOOP AT lt_roles INTO DATA(lv_role).
      lv_rtask = COND #( WHEN lo_cfg->has_role( iv_partner = lv_bp
                                                iv_role    = lv_role ) = abap_true
                         THEN gc_u ELSE gc_i ).
      APPEND VALUE bus_ei_bupa_roles(
        task     = lv_rtask
        data_key = lv_role ) TO ls_bp-central_data-role-roles.
    ENDLOOP.

    " A new business partner needs a name and an address of its own. The
    " customer's are what they are, so they are copied across rather than
    " mapped a second time. On a change the partner already has both, and
    " CVI keeps them in step with the customer.
    IF lv_task = gc_i.
      " NAME -> NAME1 and so on: the customer address structure and the BP
      " organisation structure name the same things differently.
      bp_copy( EXPORTING iv_from = 'NAME'   iv_to = 'NAME1' iv_row = is_row-row
                         is_post = ls_cust-central_data-address-postal-data
               CHANGING  cs_data = ls_bp-central_data-common-data-bp_organization
                         cs_datax = ls_bp-central_data-common-datax-bp_organization ).
      bp_copy( EXPORTING iv_from = 'NAME_2' iv_to = 'NAME2' iv_row = is_row-row
                         is_post = ls_cust-central_data-address-postal-data
               CHANGING  cs_data = ls_bp-central_data-common-data-bp_organization
                         cs_datax = ls_bp-central_data-common-datax-bp_organization ).
      bp_copy( EXPORTING iv_from = 'NAME_3' iv_to = 'NAME3' iv_row = is_row-row
                         is_post = ls_cust-central_data-address-postal-data
               CHANGING  cs_data = ls_bp-central_data-common-data-bp_organization
                         cs_datax = ls_bp-central_data-common-datax-bp_organization ).
      bp_copy( EXPORTING iv_from = 'NAME_4' iv_to = 'NAME4' iv_row = is_row-row
                         is_post = ls_cust-central_data-address-postal-data
               CHANGING  cs_data = ls_bp-central_data-common-data-bp_organization
                         cs_datax = ls_bp-central_data-common-datax-bp_organization ).
      bp_copy( EXPORTING iv_from = 'SORT1' iv_to = 'SEARCHTERM1' iv_row = is_row-row
                         is_post = ls_cust-central_data-address-postal-data
               CHANGING  cs_data = ls_bp-central_data-common-data-bp_centraldata
                         cs_datax = ls_bp-central_data-common-datax-bp_centraldata ).
      bp_copy( EXPORTING iv_from = 'SORT2' iv_to = 'SEARCHTERM2' iv_row = is_row-row
                         is_post = ls_cust-central_data-address-postal-data
               CHANGING  cs_data = ls_bp-central_data-common-data-bp_centraldata
                         cs_datax = ls_bp-central_data-common-datax-bp_centraldata ).

      DATA ls_adr TYPE bus_ei_bupa_address.
      CLEAR ls_adr.
      ls_adr-task = gc_i.
      lcl_util=>copy_like(
        EXPORTING is_from  = ls_cust-central_data-address-postal-data
                  is_fromx = ls_cust-central_data-address-postal-datax
        CHANGING  cs_to    = ls_adr-data-postal-data
                  cs_tox   = ls_adr-data-postal-datax ).
      " Telephone, mobile, fax and e-mail go with the partner's address too.
      " A new customer takes its address from the business partner, so the
      " numbers sent on the customer alone were dropped - new customers had
      " no e-mail, mobile or telephone (Cipla production, 26.11.2026). The
      " first telephone or mobile is the standard number.
      DATA ls_bph TYPE bus_ei_bupa_telephone.
      DATA(lv_std) = abap_true.
      IF lv_tel IS NOT INITIAL.
        CLEAR ls_bph.
        ls_bph-contact-task           = gc_i.
        ls_bph-contact-data-telephone = lv_tel.
        ls_bph-contact-data-std_no    = lv_std.
        lv_std = abap_false.
        APPEND ls_bph TO ls_adr-data-communication-phone-phone.
      ENDIF.
      IF lv_mob IS NOT INITIAL.
        CLEAR ls_bph.
        ls_bph-contact-task           = gc_i.
        ls_bph-contact-data-telephone = lv_mob.
        ls_bph-contact-data-r_3_user  = gc_mobile.
        ls_bph-contact-data-std_no    = lv_std.
        APPEND ls_bph TO ls_adr-data-communication-phone-phone.
      ENDIF.
      IF lv_fax IS NOT INITIAL.
        DATA ls_bpf TYPE bus_ei_bupa_fax.
        CLEAR ls_bpf.
        ls_bpf-contact-task        = gc_i.
        ls_bpf-contact-data-fax    = lv_fax.
        ls_bpf-contact-data-std_no = abap_true.
        APPEND ls_bpf TO ls_adr-data-communication-fax-fax.
      ENDIF.
      IF lv_smt IS NOT INITIAL.
        DATA ls_bpm TYPE bus_ei_bupa_smtp.
        CLEAR ls_bpm.
        ls_bpm-contact-task        = gc_i.
        ls_bpm-contact-data-e_mail = lv_smt.
        ls_bpm-contact-data-std_no = abap_true.
        APPEND ls_bpm TO ls_adr-data-communication-smtp-smtp.
      ENDIF.
      IF ls_adr-data-postal-datax IS NOT INITIAL
         OR ls_adr-data-communication IS NOT INITIAL.
        APPEND ls_adr TO ls_bp-central_data-address-addresses.
      ENDIF.
    ENDIF.

    " ---- 5a. tax numbers --------------------------------------------------
    " In S/4HANA a tax number belongs to the business partner, filed under a
    " tax number category: the country and a digit, the digit saying which
    " KNA1 field CVI fills from it - IN3 is India's tax number 3 (GSTIN) in
    " STCD3, xx0 the VAT registration number in STCEG. Written into KNA1
    " instead, the number showed in SE16N and not in BP, and the next save
    " in BP could lose it (the same fault the supplier upload had).
    IF lt_txn IS NOT INITIAL.
      DATA(lv_tland) = COND land1(
        WHEN ls_cust-central_data-address-postal-datax-country = abap_true
        THEN ls_cust-central_data-address-postal-data-country
        ELSE lo_cfg->cust_land1( lv_kunnr ) ).
      LOOP AT lt_txn INTO DATA(ls_txn).
        IF lv_tland IS INITIAL.
          mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'
                       iv_struc = 'TAXNUMBER' iv_fld = ls_txn-fld
                       iv_text = |{ ls_txn-fld } (column { ls_txn-col }) needs the customer's country - | &&
                                 |the tax number category is chosen by country| ).
          CONTINUE.
        ENDIF.
        DATA(lv_digit) = COND string( WHEN ls_txn-fld = 'STCEG' THEN `0` ELSE ls_txn-fld+4(1) ).
        DATA(lv_ttype) = CONV bptaxtype( |{ lv_tland }{ lv_digit }| ).
        IF lo_cfg->tax_type_ok( lv_ttype ) = abap_false.
          DATA(lv_have_t) = lo_cfg->tax_types_of( lv_tland ).
          mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'
                       iv_struc = 'TAXNUMBER' iv_fld = ls_txn-fld
                       iv_text = |{ ls_txn-fld } "{ ls_txn-val }" (column { ls_txn-col }): the business | &&
                                 |partner files it under tax number category { lv_ttype }, which does not | &&
                                 |exist. { lv_tland } has: { COND string( WHEN lv_have_t IS INITIAL THEN `none`
                                                                         ELSE lv_have_t ) } - put the number | &&
                                 |in the column of one of those, or maintain { lv_ttype }| ).
          CONTINUE.
        ENDIF.
        DATA: lv_told   TYPE bptaxnum,
              lv_toldxl TYPE bptaxnumxl.
        DATA(lv_thas) = lo_cfg->taxnum_of( EXPORTING iv_partner = lv_bp iv_type = lv_ttype
                                           IMPORTING ev_num = lv_told ev_numxl = lv_toldxl ).
        DATA ls_ctx TYPE bus_ei_bupa_taxnumber.
        CLEAR ls_ctx.
        ls_ctx-data_key-taxtype = lv_ttype.
        IF ls_txn-val = gc_clear.
          IF lv_thas = abap_false.
            CONTINUE.                            " nothing there to remove
          ENDIF.
          ls_ctx-task               = gc_d.
          ls_ctx-data_key-taxnumber = lv_told.
          ls_ctx-data_key-taxnumxl  = lv_toldxl.
        ELSE.
          ls_ctx-task = COND #( WHEN lv_thas = abap_true THEN gc_u ELSE gc_i ).
          " Up to 20 characters the number is TAXNUM; longer ones only fit
          " TAXNUMXL, which is where BP itself keeps them.
          IF strlen( ls_txn-val ) > 20.
            ls_ctx-data_key-taxnumxl  = ls_txn-val.
          ELSE.
            ls_ctx-data_key-taxnumber = ls_txn-val.
          ENDIF.
        ENDIF.
        APPEND ls_ctx TO ls_bp-central_data-taxnumber-taxnumbers.
      ENDLOOP.
    ENDIF.

    IF lv_adh IS NOT INITIAL.
      DATA lv_itask TYPE cmd_ei_object_task.
      lv_itask = COND #( WHEN lo_cfg->has_ident( iv_partner = lv_bp
                                                 iv_cat     = CONV bu_id_type( gc_id_aadhaar ) ) = abap_true
                         THEN gc_u ELSE gc_i ).
      APPEND VALUE bus_ei_bupa_identification(
        task                            = lv_itask
        data_key-identificationcategory = gc_id_aadhaar
        data_key-identificationnumber   = lv_adh
      ) TO ls_bp-central_data-ident_number-ident_numbers.
    ENDIF.

    " ---- 6. post --------------------------------------------------------
    DATA ls_cvis TYPE cvis_ei_extern.
    CLEAR ls_cvis.
    ls_cvis-partner  = ls_bp.
    ls_cvis-customer = ls_cust.

    IF lv_exists = abap_true.
      warn_stored( iv_kunnr = lv_kunnr iv_row = is_row-row is_sale = ls_sale ).
    ENDIF.

    " A row the program has already found fault with is not posted. It used
    " to be: the faulty column was dropped and the rest went through, so the
    " list said "Customer posted" under four red lines and the customer was
    " created without its tax classification.
    IF mo_log->has_error( is_row-row ) = abap_true.
      mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr iv_type = 'E'
                   iv_text = 'Row not posted - correct the errors above and load it again' ).
      RETURN.
    ENDIF.

    DATA(lv_ok) = mo_cvis->post( is_data  = ls_cvis
                                 iv_row   = is_row-row
                                 iv_kunnr = lv_kunnr ).

    " ---- 7. the licence record, only once the BP is safely in ----------
    " A customer created with internal numbering has its number only after
    " the save, and the GUID is what leads to it.
    IF lv_ok = abap_true AND lv_task = gc_i AND lv_kunnr IS INITIAL
       AND p_test = abap_false.
      lv_kunnr = lo_cfg->cust_by_guid( lv_guid ).
      IF lv_kunnr IS INITIAL.
        mo_log->add( iv_row = is_row-row iv_type = 'W'
                     iv_text = 'Posted, but the new customer number could not be read back from CVI_CUST_LINK' ).
      ELSE.
        mo_log->set_key( iv_row = is_row-row iv_kunnr = lv_kunnr ).
        DATA(lv_bp2)  = lo_cfg->bp_by_guid( lv_guid ).
        DATA(lv_made) = |Customer { lv_kunnr ALPHA = OUT } created|.
        IF lv_bp2 IS INITIAL.
          lv_made = lv_made && ' - but BUT000 holds no partner for its GUID; check the CVI link'.
        ELSE.
          lv_made = lv_made && | as business partner { lv_bp2 ALPHA = OUT }|.
        ENDIF.
        mo_log->add( iv_row = is_row-row iv_kunnr = lv_kunnr
                     iv_type = COND #( WHEN lv_bp2 IS INITIAL THEN 'W' ELSE 'S' )
                     iv_text = lv_made ).
      ENDIF.
    ENDIF.

    " ---- 7a. the Credit Management view of a new customer (role UKM000,
    " check rule, credit limit 1 - request of 18.12.2026). After the
    " customer is saved, so that nothing of it can cost the customer.
    IF lv_ok = abap_true AND lv_task = gc_i AND p_crt = abap_true.
      IF p_test = abap_true.
        lcl_credit_view=>preview( io_log   = mo_log
                                  iv_row   = is_row-row
                                  iv_regn  = p_regn
                                  iv_ktokd = lv_ktokd
                                  iv_bukrs = lv_bukrs
                                  iv_vkorg = lv_vkorg
                                  iv_vtweg = lv_vtweg
                                  iv_spart = lv_spart ).
      ELSEIF lv_kunnr IS NOT INITIAL.
        lcl_credit_view=>extend( io_log     = mo_log
                                 iv_row     = is_row-row
                                 iv_kunnr   = lv_kunnr
                                 iv_partner = lo_cfg->bp_by_guid( lv_guid )
                                 iv_guid    = lv_guid
                                 iv_regn    = p_regn
                                 iv_ktokd   = lv_ktokd
                                 iv_bukrs   = lv_bukrs
                                 iv_vkorg   = lv_vkorg
                                 iv_vtweg   = lv_vtweg
                                 iv_spart   = lv_spart ).
      ENDIF.
    ENDIF.

    IF lv_ok = abap_true AND mo_lic->touched( ) = abap_true.
      IF lv_kunnr IS INITIAL.
        mo_log->add( iv_row = is_row-row iv_type = 'W'
                     iv_struc = 'ZSD_LICENSE_CHK'
                     iv_text = 'Licence data skipped - the customer number is assigned internally and is not known in a test run; the productive run writes it' ).
      ELSE.
        mo_lic->save( iv_kunnr = lv_kunnr iv_row = is_row-row ).
      ENDIF.
    ENDIF.
  ENDMETHOD.


  METHOD warn_stored.
    DATA(lt_bad) = lcl_cfg=>get( )->bad_kvgr3( iv_kunnr ).
    LOOP AT lt_bad INTO DATA(ls_bad).
      " Corrected by this run if the file writes that same sales area.
      IF is_sale-datax-kvgr3     = abap_true
     AND is_sale-data_key-vkorg = ls_bad-vkorg
     AND is_sale-data_key-vtweg = ls_bad-vtweg
     AND is_sale-data_key-spart = ls_bad-spart.
        CONTINUE.
      ENDIF.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W'
                   iv_struc = 'KNVV' iv_fld = 'KVGR3'
                   iv_text = |Sales area { ls_bad-vkorg }/{ ls_bad-vtweg }/{ ls_bad-spart } of this | &&
                             |customer already holds Customer group 3 "{ ls_bad-kvgr3 }", which is not | &&
                             |in TVV3. The API checks the whole customer, so it rejects the update until | &&
                             |that value is maintained in SM30 view V_TVV3 or replaced from the file| ).
    ENDLOOP.
  ENDMETHOD.


ENDCLASS.


*----------------------------------------------------------------------*
* LCL_CREDIT - the credit limit template
*
*   Cipla's FD32 LSMW workbook "Customer change Credit limit", downloaded
*   and uploaded in its own layout. In S/4HANA the ECC credit tables KNKK /
*   KNKA are replaced by SAP Credit Management:
*
*     KKBER  credit control area   -> credit segment (UKM_KKBER2SGM, 1:1)
*     KLIMK  customer's credit limit, or KLIME  ->  segment credit limit
*     KLIMG  total across all areas            ->  main segment 0000, only
*                                                  in its own currency
*     WAERS  currency                          ->  checked, never written
*     CTLPC  risk category                     ->  risk class, one per BP
*                                                  (001-010 as in ECC)
*     CRBLB  blocked                           ->  blocked in credit mgmt
*     Payment terms, customer group 3, interest indicator (and cycle)
*                                              ->  customer master
*
*   SBGRP, the credit representative group, has no place in SAP Credit
*   Management at Cipla (T024B-SBGRP_FSCM is empty, no BP relationship) and
*   was dropped by decision: the column is kept for the layout and read for
*   nothing. D0105 .. D0220 were the recording's screen flags.
*
*   A cell that is empty or reads NO CHANGE / TBU leaves the field as it
*   is. Credit data goes through CL_UKM_FACADE, the customer master fields
*   through LCL_CVIS; after a productive run the limit is read back, so a
*   limit SAP kept back (approval, CRED_LIM_REQ) is not reported as saved.
*----------------------------------------------------------------------*
CLASS lcl_credit DEFINITION FINAL.
  PUBLIC SECTION.
    " The heading row the download writes - the workbook's own names.
    CLASS-METHODS head RETURNING VALUE(rt) TYPE tt_cell.
    " The same, squashed, for the reader to find the heading row by.
    CLASS-METHODS want RETURNING VALUE(rt) TYPE string_table.
    " One row per credit segment of each customer asked for.
    CLASS-METHODS download
      IMPORTING it_key TYPE lcl_src=>tt_key
      EXPORTING et_row TYPE tt_row
                et_msg TYPE tt_msg.

    METHODS constructor IMPORTING io_log TYPE REF TO lcl_log.
    METHODS run IMPORTING it_head TYPE string_table
                          it_row  TYPE tt_row.
  PRIVATE SECTION.
    CONSTANTS gc_main TYPE ukm_credit_sgmnt VALUE '0000'.

    DATA mo_log  TYPE REF TO lcl_log.
    DATA mo_cfg  TYPE REF TO lcl_cfg.
    DATA mo_cvis TYPE REF TO lcl_cvis.
    " Column of each field in this file.
    DATA: mv_kunnr TYPE i,
          mv_kkber TYPE i,
          mv_klimg TYPE i,
          mv_klime TYPE i,
          mv_waers TYPE i,
          mv_klimk TYPE i,
          mv_ctlpc TYPE i,
          mv_crblb TYPE i,
          mv_zterm TYPE i,
          mv_kvgr3 TYPE i,
          mv_vzskz TYPE i.
    " The risk class each partner has been given by this file so far: ECC's
    " risk category was per credit control area, a risk class is per BP.
    TYPES: BEGIN OF ty_risk,
             partner TYPE bu_partner,
             risk    TYPE string,
             row     TYPE i,
           END OF ty_risk.
    DATA mt_risk TYPE HASHED TABLE OF ty_risk WITH UNIQUE KEY partner.

    CLASS-METHODS no_change
      IMPORTING iv_in     TYPE string
      RETURNING VALUE(rv) TYPE abap_bool.
    " An amount; EV_OK false for a cell that is not one (KLIMG holds X).
    CLASS-METHODS amount
      IMPORTING iv_in  TYPE string
      EXPORTING ev_dec TYPE ty_dec
                ev_ok  TYPE abap_bool.

    METHODS columns IMPORTING it_head TYPE string_table.
    METHODS one     IMPORTING is_row  TYPE ty_row.
    METHODS post_credit
      IMPORTING iv_row     TYPE i
                iv_kunnr   TYPE kunnr
                iv_partner TYPE bu_partner
                iv_sgmnt   TYPE ukm_credit_sgmnt
                iv_limit   TYPE ty_dec
                iv_set_lim TYPE abap_bool
                iv_block   TYPE string
                iv_risk    TYPE string.
    METHODS post_master
      IMPORTING iv_row   TYPE i
                iv_kunnr TYPE kunnr
                iv_kkber TYPE kkber
                iv_zterm TYPE string
                iv_kvgr3 TYPE string
                iv_vzskz TYPE string.
    METHODS reset_bp.
ENDCLASS.


CLASS lcl_credit IMPLEMENTATION.

  METHOD head.
    rt = VALUE #( ( `Customer code` ) ( `KKBER` ) ( `D0105` ) ( `D0110` ) ( `D0120` )
                  ( `D0210` ) ( `D0220` ) ( `KLIMG` ) ( `KLIME` ) ( `WAERS` ) ( `KLIMK` )
                  ( `CTLPC` ) ( `CRBLB` ) ( `SBGRP` ) ( `` ) ( `Payment Terms` )
                  ( `Cust Grp 3` ) ( `Z1 Interest Indicator & Interest cycle` ) ).
  ENDMETHOD.

  METHOD want.
    LOOP AT head( ) INTO DATA(lv_h).
      DATA(lv_k) = lcl_util=>squash( lv_h ).
      IF lv_k IS NOT INITIAL AND lv_k NP 'D0+++' AND lv_k <> 'SBGRP'.
        APPEND lv_k TO rt.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD no_change.
    DATA(lv_k) = lcl_util=>squash( iv_in ).
    rv = xsdbool( lv_k IS INITIAL OR lv_k = 'NOCHANGE' OR lv_k = 'TBU' ).
  ENDMETHOD.

  METHOD amount.
    CLEAR: ev_dec, ev_ok.
    DATA(lv) = condense( iv_in ).
    REPLACE ALL OCCURRENCES OF `,` IN lv WITH ``.
    REPLACE ALL OCCURRENCES OF ` ` IN lv WITH ``.
    IF lv IS INITIAL OR lv CN '0123456789.-E+e'.
      RETURN.
    ENDIF.
    TRY.
        DATA lv_f TYPE decfloat34.
        lv_f = lv.
        ev_dec = round( val = lv_f dec = 2 ).
        ev_ok  = abap_true.
      CATCH cx_sy_conversion_error cx_sy_arithmetic_error.
        CLEAR ev_dec.
    ENDTRY.
  ENDMETHOD.

  METHOD download.
    CLEAR: et_row, et_msg.
    DATA(lo_cfg) = lcl_cfg=>get( ).
    DATA(lv_cols) = lines( head( ) ).
    LOOP AT it_key INTO DATA(ls_key).
      IF lines( et_row ) >= p_max.
        EXIT.
      ENDIF.
      DATA(lv_bp) = COND bu_partner( WHEN ls_key-partner IS NOT INITIAL THEN ls_key-partner
                                     ELSE lo_cfg->cust_bp( ls_key-kunnr ) ).
      DATA(lv_cust) = |{ ls_key-kunnr ALPHA = OUT }|.
      DATA(lt_sgm) = lo_cfg->segments_of( lv_bp ).
      DATA(lv_risk) = lo_cfg->stored_risk( lv_bp ).
      DATA lv_n TYPE i.
      CLEAR lv_n.
      LOOP AT lt_sgm INTO DATA(ls_sgm).
        DATA(lv_kkber) = lo_cfg->kkber_of( ls_sgm-sgmnt ).
        IF lv_kkber IS INITIAL.
          CONTINUE.                    " the main segment and the like
        ENDIF.
        DATA ls_row TYPE ty_row.
        CLEAR ls_row.
        DO lv_cols TIMES.
          APPEND INITIAL LINE TO ls_row-cells.
        ENDDO.
        ls_row-cells[ 1 ]  = lv_cust.
        ls_row-cells[ 2 ]  = lv_kkber.
        ls_row-cells[ 10 ] = lo_cfg->segment_curr( ls_sgm-sgmnt ).
        ls_row-cells[ 11 ] = |{ ls_sgm-amount }|.
        ls_row-cells[ 12 ] = lv_risk.
        ls_row-cells[ 13 ] = ls_sgm-blocked.
        ls_row-cells[ 16 ] = `NO CHANGE`.
        ls_row-cells[ 17 ] = `NO CHANGE`.
        ls_row-cells[ 18 ] = `NO CHANGE`.
        APPEND ls_row TO et_row.
        lv_n = lv_n + 1.
      ENDLOOP.
      DATA(lv_ty) = COND bapi_mtype( WHEN lv_n > 0 THEN 'S' ELSE 'W' ).
      APPEND VALUE #( icon    = COND #( WHEN lv_ty = 'S' THEN icon_green_light
                                        ELSE icon_yellow_light )
                      objkey  = lv_cust
                      message = COND #( WHEN lv_n > 0 THEN |{ lv_n } credit segment(s) written|
                                        ELSE `No credit segment yet - add a row with the credit control area to create one` ) )
             TO et_msg.
    ENDLOOP.
  ENDMETHOD.

  METHOD constructor.
    mo_log  = io_log.
    mo_cfg  = lcl_cfg=>get( ).
    mo_cvis = NEW lcl_cvis( io_log ).
  ENDMETHOD.

  METHOD reset_bp.
    TRY.
        CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
      CATCH cx_sy_dyn_call_illegal_func.
        RETURN.
    ENDTRY.
  ENDMETHOD.

  METHOD columns.
    " The workbook's own places, used where a heading is not found.
    mv_kunnr = 1.  mv_kkber = 2.  mv_klimg = 8.  mv_klime = 9.
    mv_waers = 10. mv_klimk = 11. mv_ctlpc = 12. mv_crblb = 13.
    mv_zterm = 16. mv_kvgr3 = 17. mv_vzskz = 18.
    DATA lv_c TYPE i.
    LOOP AT it_head INTO DATA(lv_h).
      lv_c = lv_c + 1.
      DATA(lv_hk) = lcl_util=>squash( lv_h ).
      CASE lv_hk.
        WHEN 'KUNNR' OR 'CUSTOMERCODE'.                      mv_kunnr = lv_c.
        WHEN 'KKBER' OR 'CREDITCONTROLAREA'.                 mv_kkber = lv_c.
        WHEN 'KLIMG'.                                        mv_klimg = lv_c.
        WHEN 'KLIME'.                                        mv_klime = lv_c.
        WHEN 'WAERS' OR 'CURRENCYKEY'.                       mv_waers = lv_c.
        WHEN 'KLIMK' OR 'CUSTOMERSCREDITLIMIT'.              mv_klimk = lv_c.
        WHEN 'CTLPC' OR 'RISKCATEGORY' OR 'RISKCLASS'.       mv_ctlpc = lv_c.
        WHEN 'CRBLB'.                                        mv_crblb = lv_c.
        WHEN 'ZTERM' OR 'PAYMENTTERMS'.                      mv_zterm = lv_c.
        WHEN 'KVGR3' OR 'CUSTGRP3' OR 'CUSTOMERGROUP3'.      mv_kvgr3 = lv_c.
        WHEN 'VZSKZ' OR 'Z1INTERESTINDICATORINTERESTCYCLE'.  mv_vzskz = lv_c.
      ENDCASE.
    ENDLOOP.
  ENDMETHOD.

  METHOD run.
    columns( it_head ).
    LOOP AT it_row INTO DATA(ls_row).
      " A data row is one whose customer cell holds a number; the
      " workbook's description and type rows hold words there.
      DATA(lv_k) = lcl_util=>cell( is_row = ls_row iv_col = mv_kunnr ).
      IF lv_k IS INITIAL OR lv_k CN '0123456789'.
        CONTINUE.
      ENDIF.
      one( ls_row ).
      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD one.
    DATA(lv_row) = is_row-row.
    DATA(lv_in)  = lcl_util=>alpha( iv_in = lcl_util=>cell( is_row = is_row iv_col = mv_kunnr ) iv_len = 10 ).
    DATA: lv_kunnr TYPE kunnr,
          lv_frbp  TYPE bu_partner.
    mo_cfg->cust_of( EXPORTING iv_in = CONV kunnr( lv_in )
                     IMPORTING ev_kunnr = lv_kunnr ev_from_bp = lv_frbp ).
    IF lv_kunnr IS INITIAL.
      mo_log->add( iv_row = lv_row iv_type = 'E'
                   iv_text = |{ lv_in ALPHA = OUT } is neither a customer nor the business partner of one| ).
      RETURN.
    ENDIF.
    DATA(lv_bp) = mo_cfg->cust_bp( lv_kunnr ).
    IF lv_bp IS INITIAL.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E'
                   iv_text = 'The customer has no business partner (CVI_CUST_LINK) - credit data belongs to the partner' ).
      RETURN.
    ENDIF.

    " ---- credit control area -> segment
    DATA lv_kkber TYPE kkber.
    lv_kkber = lcl_util=>cell( is_row = is_row iv_col = mv_kkber ).
    IF lv_kkber IS INITIAL.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'KKBER'
                   iv_text = 'No credit control area in this row' ).
      RETURN.
    ENDIF.
    DATA(lv_sgmnt) = mo_cfg->segment_of( lv_kkber ).
    IF lv_sgmnt IS INITIAL.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'KKBER'
                   iv_text = |Credit control area { lv_kkber } has no credit segment (UKM_KKBER2SGM)| ).
      RETURN.
    ENDIF.

    " ---- the segment limit: KLIMK, or KLIME where KLIMK is empty
    DATA: lv_lim  TYPE ty_dec,
          lv_ok   TYPE abap_bool,
          lv_lim2 TYPE ty_dec,
          lv_ok2  TYPE abap_bool,
          lv_setl TYPE abap_bool.
    DATA(lv_klimk) = lcl_util=>cell( is_row = is_row iv_col = mv_klimk ).
    DATA(lv_klime) = lcl_util=>cell( is_row = is_row iv_col = mv_klime ).
    IF no_change( lv_klimk ) = abap_false.
      amount( EXPORTING iv_in = lv_klimk IMPORTING ev_dec = lv_lim ev_ok = lv_ok ).
      IF lv_ok = abap_false.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'KLIMK'
                     iv_text = |"{ lv_klimk }" is not an amount| ).
      ELSE.
        lv_setl = abap_true.
      ENDIF.
    ENDIF.
    IF no_change( lv_klime ) = abap_false.
      amount( EXPORTING iv_in = lv_klime IMPORTING ev_dec = lv_lim2 ev_ok = lv_ok2 ).
      IF lv_ok2 = abap_false.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'KLIME'
                     iv_text = |"{ lv_klime }" is not an amount| ).
      ELSEIF lv_setl = abap_false.
        lv_lim  = lv_lim2.
        lv_setl = abap_true.
      ELSEIF lv_lim2 <> lv_lim.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'W' iv_fld = 'KLIME'
                     iv_text = |KLIMK and KLIME differ - a segment has one limit; KLIMK { lv_lim } is used| ).
      ENDIF.
    ENDIF.

    " ---- the total across all areas -> the main segment. KLIMG holds X on
    " every row of the workbook: a flag of the old recording, not an amount.
    DATA: lv_tot TYPE ty_dec,
          lv_okt TYPE abap_bool.
    DATA(lv_klimg) = lcl_util=>cell( is_row = is_row iv_col = mv_klimg ).
    IF no_change( lv_klimg ) = abap_false.
      amount( EXPORTING iv_in = lv_klimg IMPORTING ev_dec = lv_tot ev_ok = lv_okt ).
      IF lv_okt = abap_false.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'I' iv_fld = 'KLIMG'
                     iv_text = |"{ lv_klimg }" in KLIMG is not an amount - the main segment is left as it is| ).
      ELSE.
        " The main segment has its own currency (EUR at Cipla), the file's
        " amounts are in the credit control area's. Never across currencies.
        DATA(lv_mcur) = mo_cfg->segment_curr( gc_main ).
        DATA(lv_rcur) = mo_cfg->segment_curr( lv_sgmnt ).
        IF lv_mcur <> lv_rcur.
          mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'KLIMG'
                       iv_text = |The main segment { gc_main } is held in { lv_mcur }, segment { lv_sgmnt } | &&
                                 |in { lv_rcur } - leave KLIMG empty, or give the total in { lv_mcur }| ).
        ENDIF.
      ENDIF.
    ENDIF.

    " ---- currency: the limit is held in the segment's currency
    DATA lv_waers TYPE waers.
    lv_waers = to_upper( lcl_util=>cell( is_row = is_row iv_col = mv_waers ) ).
    IF lv_waers IS NOT INITIAL.
      DATA(lv_scur) = mo_cfg->segment_curr( lv_sgmnt ).
      IF lv_scur IS NOT INITIAL AND lv_scur <> lv_waers.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'WAERS'
                     iv_text = |Currency { lv_waers } - segment { lv_sgmnt } is held in { lv_scur }| ).
      ENDIF.
    ENDIF.

    " ---- risk class (one per partner) and blocked
    DATA(lv_risk) = to_upper( lcl_util=>cell( is_row = is_row iv_col = mv_ctlpc ) ).
    IF no_change( lv_risk ) = abap_true.
      CLEAR lv_risk.
    ELSEIF mo_cfg->value_ok( iv_tab = 'UKMBP_CMS' iv_fld = 'RISK_CLASS' iv_val = lv_risk ) = abap_false.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'CTLPC'
                   iv_text = |Risk class { lv_risk } does not exist in SAP Credit Management (UKM_RISK_CL)| ).
    ELSE.
      READ TABLE mt_risk INTO DATA(ls_rk) WITH TABLE KEY partner = lv_bp.
      IF sy-subrc = 0 AND ls_rk-risk <> lv_risk.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'W' iv_fld = 'CTLPC'
                     iv_text = |The risk class is one per business partner - row { ls_rk-row } gives | &&
                               |{ ls_rk-risk }, so { lv_risk } from this row is not used| ).
        CLEAR lv_risk.
      ELSEIF sy-subrc <> 0.
        INSERT VALUE #( partner = lv_bp risk = lv_risk row = lv_row ) INTO TABLE mt_risk.
      ENDIF.
    ENDIF.
    DATA(lv_block) = to_upper( lcl_util=>cell( is_row = is_row iv_col = mv_crblb ) ).
    IF no_change( lv_block ) = abap_true.
      CLEAR lv_block.
    ENDIF.

    IF mo_log->has_error( lv_row ) = abap_true.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E'
                   iv_text = 'Row not posted - correct the errors above and load it again' ).
      RETURN.
    ENDIF.

    IF lv_setl = abap_true OR lv_block IS NOT INITIAL OR lv_risk IS NOT INITIAL.
      post_credit( iv_row = lv_row iv_kunnr = lv_kunnr iv_partner = lv_bp iv_sgmnt = lv_sgmnt
                   iv_limit = lv_lim iv_set_lim = lv_setl iv_block = lv_block iv_risk = lv_risk ).
    ENDIF.
    IF lv_okt = abap_true.
      post_credit( iv_row = lv_row iv_kunnr = lv_kunnr iv_partner = lv_bp iv_sgmnt = gc_main
                   iv_limit = lv_tot iv_set_lim = abap_true iv_block = `` iv_risk = `` ).
    ENDIF.

    post_master( iv_row   = lv_row
                 iv_kunnr = lv_kunnr
                 iv_kkber = lv_kkber
                 iv_zterm = lcl_util=>cell( is_row = is_row iv_col = mv_zterm )
                 iv_kvgr3 = lcl_util=>cell( is_row = is_row iv_col = mv_kvgr3 )
                 iv_vzskz = lcl_util=>cell( is_row = is_row iv_col = mv_vzskz ) ).
  ENDMETHOD.

  METHOD post_credit.
    DATA: lv_old   TYPE ty_dec,
          lv_oblk  TYPE abap_bool,
          lv_found TYPE abap_bool,
          lv_oreq  TYPE ty_dec.
    mo_cfg->stored_limit( EXPORTING iv_partner = iv_partner iv_sgmnt = iv_sgmnt
                          IMPORTING ev_limit = lv_old ev_block = lv_oblk ev_found = lv_found
                                    ev_requested = lv_oreq ).
    DATA(lv_orisk) = mo_cfg->stored_risk( iv_partner ).
    IF lv_oreq IS NOT INITIAL AND lv_oreq <> lv_old.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'I' iv_fld = 'CRED_LIM_REQ'
                   iv_text = |Segment { iv_sgmnt }: a limit request of { lv_oreq } is already waiting for approval| ).
    ENDIF.

    TRY.
        " CL_UKM_FACADE is built through CREATE; BP_MAINTENANCE is the
        " activity for maintaining credit master data. The partner is the
        " one behind the customer in CVI_CUST_LINK.
        DATA(lo_facade)  = cl_ukm_facade=>create( i_activity = cl_ukm_cnst_eventing=>bp_maintenance ).
        DATA(lo_factory) = lo_facade->get_bupa_factory( ).
        IF iv_set_lim = abap_true OR iv_block IS NOT INITIAL.
          DATA(lo_account) = lo_factory->get_credit_account( i_partner      = iv_partner
                                                             i_credit_sgmnt = iv_sgmnt ).
          DATA ls_sgm TYPE ukm_s_bp_cms_sgm.
          lo_account->get_bp_cms_sgm( IMPORTING es_bp_cms_sgm = ls_sgm ).
          IF iv_set_lim = abap_true.
            ls_sgm-credit_limit   = iv_limit.
            ls_sgm-limit_chg_date = sy-datum.
          ENDIF.
          IF iv_block IS NOT INITIAL.
            ls_sgm-xblocked = xsdbool( iv_block = 'X' OR iv_block = 'Y' OR iv_block = 'YES' ).
          ENDIF.
          lo_account->set_bp_cms_sgm( is_bp_cms_sgm = ls_sgm ).
        ENDIF.
        IF iv_risk IS NOT INITIAL.
          DATA(lo_bp) = lo_factory->get_business_partner( i_partner = iv_partner ).
          DATA ls_cms TYPE ukm_s_bp_cms.
          lo_bp->get_bp_cms( IMPORTING es_bp_cms = ls_cms ).
          ls_cms-risk_class = iv_risk.
          lo_bp->set_bp_cms( is_bp_cms = ls_cms ).
        ENDIF.
        lo_factory->save_all( i_testrun = p_test i_upd_task = abap_false ).
      CATCH cx_root INTO DATA(lx).
        CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
        reset_bp( ).
        DATA(lv_xt) = lx->get_text( ).
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'CREDIT'
                     iv_text = |Segment { iv_sgmnt }: credit data not saved - { lv_xt }| ).
        RETURN.
    ENDTRY.

    IF p_test = abap_true.
      CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
      reset_bp( ).
      IF iv_set_lim = abap_true.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'CREDIT' iv_fld = 'CREDIT_LIMIT'
                     iv_text = |Segment { iv_sgmnt }: limit { COND string( WHEN lv_found = abap_true
                                                                           THEN |{ lv_old }| ELSE `(new segment)` ) } | &&
                               |-> { iv_limit } (test run)| ).
      ENDIF.
      IF iv_risk IS NOT INITIAL.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'CREDIT' iv_fld = 'RISK_CLASS'
                     iv_text = |Risk class { lv_orisk } -> { iv_risk } (test run)| ).
      ENDIF.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'S' iv_struc = 'CREDIT'
                   iv_text = |Segment { iv_sgmnt }: test run OK - nothing was posted| ).
      RETURN.
    ENDIF.

    DATA ls_ret TYPE bapiret2.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING wait   = abap_true
      IMPORTING return = ls_ret.
    reset_bp( ).
    IF ls_ret-type CA 'EAX'.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'CREDIT'
                   iv_text = |Segment { iv_sgmnt }: the update did not go through - { ls_ret-message }| ).
      RETURN.
    ENDIF.

    " Read back: a limit SAP kept back must not be reported as saved.
    IF iv_set_lim = abap_true.
      DATA: lv_now  TYPE ty_dec,
            lv_nblk TYPE abap_bool,
            lv_nfnd TYPE abap_bool,
            lv_req  TYPE ty_dec.
      mo_cfg->stored_limit( EXPORTING iv_partner = iv_partner iv_sgmnt = iv_sgmnt
                            IMPORTING ev_limit = lv_now ev_block = lv_nblk ev_found = lv_nfnd
                                      ev_requested = lv_req ).
      IF lv_nfnd = abap_true AND lv_now <> iv_limit AND lv_req = iv_limit.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'CREDIT' iv_fld = 'CREDIT_LIMIT'
                     iv_text = |Segment { iv_sgmnt }: { iv_limit } requested - the limit stays { lv_now } | &&
                               |until the request is approved| ).
        RETURN.
      ELSEIF lv_nfnd = abap_false OR lv_now <> iv_limit.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'CREDIT' iv_fld = 'CREDIT_LIMIT'
                     iv_text = |Segment { iv_sgmnt }: SAP holds { lv_now } after the save - { iv_limit } was not taken| ).
        RETURN.
      ENDIF.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'S' iv_struc = 'CREDIT' iv_fld = 'CREDIT_LIMIT'
                   iv_text = |Segment { iv_sgmnt }: limit { lv_old } -> { iv_limit } saved| ).
    ENDIF.
    IF iv_risk IS NOT INITIAL.
      DATA(lv_nrisk) = mo_cfg->stored_risk( iv_partner ).
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = COND #( WHEN lv_nrisk = iv_risk THEN 'S' ELSE 'E' )
                   iv_struc = 'CREDIT' iv_fld = 'RISK_CLASS'
                   iv_text = COND string( WHEN lv_nrisk = iv_risk THEN |Risk class { lv_orisk } -> { iv_risk } saved|
                                          ELSE |SAP holds risk class { lv_nrisk } after the save| ) ).
    ENDIF.
    IF iv_block IS NOT INITIAL.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'S' iv_struc = 'CREDIT' iv_fld = 'XBLOCKED'
                   iv_text = |Segment { iv_sgmnt }: blocked { lv_oblk } -> { iv_block } saved| ).
    ENDIF.
  ENDMETHOD.

  METHOD post_master.
    DATA(lv_zterm) = to_upper( iv_zterm ).
    DATA(lv_kvgr3) = to_upper( iv_kvgr3 ).
    DATA(lv_int)   = to_upper( iv_vzskz ).
    IF no_change( lv_zterm ) = abap_true.
      CLEAR lv_zterm.
    ENDIF.
    IF no_change( lv_kvgr3 ) = abap_true.
      CLEAR lv_kvgr3.
    ENDIF.
    IF no_change( lv_int ) = abap_true.
      CLEAR lv_int.
    ENDIF.
    IF lv_zterm IS INITIAL AND lv_kvgr3 IS INITIAL AND lv_int IS INITIAL.
      RETURN.
    ENDIF.

    " "Z1 3", "Z1/3": the indicator, then the interest cycle (KNB1-ZINRT).
    DATA: lv_ind TYPE string,
          lv_cyc TYPE string,
          lv_rem TYPE abap_bool.
    CLEAR: lv_ind, lv_cyc, lv_rem.
    IF lv_int IS NOT INITIAL.
      REPLACE ALL OCCURRENCES OF `/` IN lv_int WITH ` `.
      REPLACE ALL OCCURRENCES OF `-` IN lv_int WITH ` `.
      CONDENSE lv_int.
      SPLIT lv_int AT ` ` INTO lv_ind lv_cyc.
      " The column is headed "Z1 Interest Indicator & Interest cycle", and
      " the MDM team writes ADD into it: set the indicator the heading
      " names. "ADD 3" sets the cycle with it.
      " ADD alone is interest cycle 1 (MDM, 24.12.2026: "ADD always means
      " interest indicator Z1 along with interest cycle 1"). Until then ADD
      " alone left the cycle as it was - CRQ, customer 144302 / BP 1038420:
      " "the interest indicator Z1 is getting updated whereas interest
      " cycle 1 is not".
      IF to_upper( lv_ind ) = 'ADD'.
        lv_ind = 'Z1'.
        IF lv_cyc IS INITIAL.
          lv_cyc = '1'.
        ENDIF.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'KNB1' iv_fld = 'VZSKZ'
                     iv_text = |"ADD" in the interest column is read as interest indicator Z1 with interest | &&
                               |cycle { lv_cyc }| ).
      ENDIF.
      " REMOVE (the MDM team's word; DELETE is read the same): the customer
      " is taken out of interest calculation - indicator and cycle are
      " emptied. Until 23.12.2026 the word was looked up as an indicator:
      " "Interest indicator REMOVE does not exist", and nothing of the row's
      " payment terms / customer group 3 was written (CRS, customer 147357).
      IF to_upper( lv_ind ) = 'REMOVE' OR to_upper( lv_ind ) = 'DELETE'.
        lv_rem = abap_true.
        CLEAR: lv_ind, lv_cyc.
      ENDIF.
    ENDIF.

    DATA lv_bad TYPE abap_bool.
    IF lv_zterm IS NOT INITIAL AND mo_cfg->value_ok( iv_tab = 'KNB1' iv_fld = 'ZTERM' iv_val = lv_zterm ) = abap_false.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'KNB1' iv_fld = 'ZTERM'
                   iv_text = |Payment terms { lv_zterm } do not exist| ).
      lv_bad = abap_true.
    ENDIF.
    IF lv_kvgr3 IS NOT INITIAL AND mo_cfg->ok_kvgr3( lv_kvgr3 ) = abap_false.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'KNVV' iv_fld = 'KVGR3'
                   iv_text = |Customer group 3 { lv_kvgr3 } is not in TVV3| ).
      lv_bad = abap_true.
    ENDIF.
    IF lv_ind IS NOT INITIAL AND mo_cfg->value_ok( iv_tab = 'KNB1' iv_fld = 'VZSKZ' iv_val = lv_ind ) = abap_false.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'KNB1' iv_fld = 'VZSKZ'
                   iv_text = |Interest indicator { lv_ind } does not exist| ).
      lv_bad = abap_true.
    ENDIF.
    IF lv_bad = abap_true.
      RETURN.
    ENDIF.

    DATA ls_cust TYPE cmds_ei_extern.
    ls_cust-header-object_instance-kunnr = iv_kunnr.
    ls_cust-header-object_task           = gc_u.

    " ---- where the customer is: its company codes and its sales areas,
    " and which of them belong to the credit control area of the row.
    " Until 22.12.2026 the company code had to be one whose own credit
    " control area (T001-KKBER) is the row's. In CRS customer 147357 was
    " "in 0 company code(s) of credit control area 1000" and its payment
    " terms were not written: the area is also assigned by sales area
    " (TVTA-KKBER), and a customer with one company code needs no choice.
    DATA(lt_b) = mo_cfg->cust_bukrs( iv_kunnr ).
    DATA(lt_s) = mo_cfg->cust_sales( iv_kunnr ).
    DATA lt_sk TYPE lcl_cfg=>tt_sarea.
    DATA lt_n  TYPE lcl_cfg=>tt_bukrs.
    CLEAR: lt_sk, lt_n.
    " The sales areas of the credit control area, and their company codes.
    " A sales area belongs to the credit control area SAP takes for its
    " orders: the customer's own (KNVV-KKBER), else the sales area's
    " (TVTA-KKBER), else that of the sales organization's company code.
    DATA(lv_areas) = ``.
    DATA lv_nokk TYPE i.
    CLEAR lv_nokk.
    LOOP AT lt_s INTO DATA(ls_sa).
      DATA: lv_sakk TYPE kkber,
            lv_sabk TYPE bukrs.
      CLEAR: lv_sakk, lv_sabk.
      SELECT SINGLE bukrs FROM tvko WHERE vkorg = @ls_sa-vkorg INTO @lv_sabk.
      IF sy-subrc <> 0.
        CLEAR lv_sabk.
      ENDIF.
      SELECT SINGLE kkber FROM knvv
        WHERE kunnr = @iv_kunnr AND vkorg = @ls_sa-vkorg AND vtweg = @ls_sa-vtweg AND spart = @ls_sa-spart
        INTO @lv_sakk.
      IF sy-subrc <> 0.
        CLEAR lv_sakk.
      ENDIF.
      IF lv_sakk IS INITIAL.
        SELECT SINGLE kkber FROM tvta
          WHERE vkorg = @ls_sa-vkorg AND vtweg = @ls_sa-vtweg AND spart = @ls_sa-spart
          INTO @lv_sakk.
        IF sy-subrc <> 0.
          CLEAR lv_sakk.
        ENDIF.
      ENDIF.
      IF lv_sakk IS INITIAL AND lv_sabk IS NOT INITIAL.
        SELECT SINGLE kkber FROM t001 WHERE bukrs = @lv_sabk INTO @lv_sakk.
        IF sy-subrc <> 0.
          CLEAR lv_sakk.
        ENDIF.
      ENDIF.
      DATA(lv_one) = |{ ls_sa-vkorg }/{ ls_sa-vtweg }/{ ls_sa-spart } ({ COND string( WHEN lv_sakk IS INITIAL
                        THEN `no credit control area` ELSE CONV string( lv_sakk ) ) })|.
      lv_areas = COND #( WHEN lv_areas IS INITIAL THEN lv_one ELSE |{ lv_areas }, { lv_one }| ).
      IF lv_sakk IS INITIAL.
        lv_nokk = lv_nokk + 1.
      ENDIF.
      IF lv_sakk = iv_kkber AND iv_kkber IS NOT INITIAL.
        APPEND ls_sa TO lt_sk.
        IF lv_sabk IS NOT INITIAL AND line_exists( lt_b[ table_line = lv_sabk ] )
           AND NOT line_exists( lt_n[ table_line = lv_sabk ] ).
          APPEND lv_sabk TO lt_n.
        ENDIF.
      ENDIF.
    ENDLOOP.
    " the company codes whose own credit control area it is
    DATA(lt_k) = mo_cfg->kkber_bukrs( iv_kkber ).
    LOOP AT lt_b INTO DATA(lv_b).
      IF line_exists( lt_k[ table_line = lv_b ] ) AND NOT line_exists( lt_n[ table_line = lv_b ] ).
        APPEND lv_b TO lt_n.
      ENDIF.
    ENDLOOP.
    " One company code in all: that is the one. Several: the one of the
    " credit control area. Never a guess between two.
    DATA lv_bukrs TYPE bukrs.
    CLEAR lv_bukrs.
    IF lines( lt_b ) = 1.
      lv_bukrs = lt_b[ 1 ].
    ELSEIF lines( lt_n ) = 1.
      lv_bukrs = lt_n[ 1 ].
    ENDIF.
    " The customer's only sales area, when SAP has no credit control area
    " for it anywhere (customer, sales area, company code): nothing says
    " it belongs to another one, and it is taken for the row's - with a
    " line that says so. With a credit control area of its own that is
    " another one, it is left alone.
    DATA lv_taken TYPE abap_bool.
    CLEAR lv_taken.
    IF lt_sk IS INITIAL AND lines( lt_s ) = 1 AND lv_nokk = 1.
      lt_sk    = lt_s.
      lv_taken = abap_true.
    ENDIF.
    DATA(lv_codes) = ``.
    LOOP AT lt_b INTO lv_b.
      lv_codes = COND #( WHEN lv_codes IS INITIAL THEN |{ lv_b }| ELSE |{ lv_codes }, { lv_b }| ).
    ENDLOOP.

    " ---- the company code: payment terms and interest
    " The payment terms stand in the company code data AND in the sales
    " data of a customer (BP, FI Customer > Payment Transactions and
    " Customer > Billing); the sheet has one column, and both are written
    " (MDM team, 23.12.2026: "payment terms exist in both company data
    " and sales data ... updated in company data but not in sales data").
    " In the sales data: every sales area the customer is extended to that
    " belongs to the credit control area of the row (P. Sharma, 23.12.2026:
    " "The payment terms must be updated across all already extended
    " customer sales areas that belong to the Credit Control Area specified
    " in the upload file").
    DATA lv_zsale TYPE abap_bool.
    CLEAR lv_zsale.
    lv_zsale = xsdbool( lv_zterm IS NOT INITIAL ).
    IF lv_zterm IS NOT INITIAL OR lv_ind IS NOT INITIAL OR lv_rem = abap_true.
      IF lv_bukrs IS NOT INITIAL.
        DATA ls_comp TYPE cmds_ei_company.
        CLEAR ls_comp.
        ls_comp-task           = gc_u.
        ls_comp-data_key-bukrs = lv_bukrs.
        IF lv_zterm IS NOT INITIAL.
          ls_comp-data-zterm  = lv_zterm.
          ls_comp-datax-zterm = abap_true.
        ENDIF.
        IF lv_ind IS NOT INITIAL.
          ls_comp-data-vzskz  = lv_ind.
          ls_comp-datax-vzskz = abap_true.
          IF lv_cyc IS NOT INITIAL AND lv_cyc CO '0123456789'.
            ls_comp-data-zinrt  = lv_cyc.
            ls_comp-datax-zinrt = abap_true.
          ENDIF.
        ENDIF.
        IF lv_rem = abap_true.
          " both emptied: the change flag with an empty value
          CLEAR: ls_comp-data-vzskz, ls_comp-data-zinrt.
          ls_comp-datax-vzskz = abap_true.
          ls_comp-datax-zinrt = abap_true.
        ENDIF.
        APPEND ls_comp TO ls_cust-company_data-company.
      ELSEIF lt_b IS INITIAL.
        " A customer without company code data (ship-to, doctor ...): the
        " payment terms it has are those of its sales area; the interest
        " indicator is a company code field and has no place.
        IF lv_ind IS NOT INITIAL.
          mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'KNB1' iv_fld = 'VZSKZ'
                       iv_text = |Interest indicator { lv_ind } not written - the customer is not set up in any | &&
                                 |company code (KNB1), and the indicator is a company code field| ).
        ENDIF.
        IF lv_rem = abap_true.
          mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'KNB1' iv_fld = 'VZSKZ'
                       iv_text = |REMOVE in the interest column: the customer is not set up in any company code | &&
                                 |(KNB1) - there is no interest indicator to remove| ).
        ENDIF.
      ELSE.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'KNB1'
                     iv_text = |Payment terms / interest not written - the customer is in company codes | &&
                               |{ lv_codes }, and { lines( lt_n ) } of them belong to credit control area | &&
                               |{ iv_kkber }: the program cannot tell which one is meant| ).
      ENDIF.
    ENDIF.

    " ---- the sales data: payment terms and customer group 3 in every
    " sales area the customer is extended to that belongs to the credit
    " control area of the row (P. Sharma, 23.12.2026, for the payment
    " terms; customer group 3 follows the same rule, confirmed 23.12.2026)
    DATA lt_sale LIKE ls_cust-sales_data-sales.
    DATA ls_sale TYPE cmds_ei_sales.
    DATA lv_zdone TYPE string.
    CLEAR: lt_sale, ls_sale, lv_zdone.
    IF lv_zsale = abap_true OR lv_kvgr3 IS NOT INITIAL.
      DATA(lv_swhat) = COND string(
        WHEN lv_zsale = abap_true AND lv_kvgr3 IS NOT INITIAL
        THEN |Payment terms { lv_zterm } and customer group 3 { lv_kvgr3 }|
        WHEN lv_zsale = abap_true THEN |Payment terms { lv_zterm }|
        ELSE |Customer group 3 { lv_kvgr3 }| ).
      LOOP AT lt_sk INTO ls_sa.
        CLEAR ls_sale.
        ls_sale-task           = gc_u.
        ls_sale-data_key-vkorg = ls_sa-vkorg.
        ls_sale-data_key-vtweg = ls_sa-vtweg.
        ls_sale-data_key-spart = ls_sa-spart.
        IF lv_zsale = abap_true.
          ls_sale-data-zterm  = lv_zterm.
          ls_sale-datax-zterm = abap_true.
        ENDIF.
        IF lv_kvgr3 IS NOT INITIAL.
          ls_sale-data-kvgr3  = lv_kvgr3.
          ls_sale-datax-kvgr3 = abap_true.
        ENDIF.
        APPEND ls_sale TO lt_sale.
        lv_zdone = COND #( WHEN lv_zdone IS INITIAL THEN |{ ls_sa-vkorg }/{ ls_sa-vtweg }/{ ls_sa-spart }|
                           ELSE |{ lv_zdone }, { ls_sa-vkorg }/{ ls_sa-vtweg }/{ ls_sa-spart }| ).
      ENDLOOP.
      IF lt_sk IS NOT INITIAL.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'KNVV'
                     iv_text = |{ lv_swhat } go to { lines( lt_sk ) } sales area(s) of credit control area | &&
                               |{ iv_kkber }: { lv_zdone }| &&
                               COND string( WHEN lv_taken = abap_true
                                            THEN ` - the customer's only sales area; SAP has no credit ` &&
                                                 `control area assigned for it` ) ).
      ELSEIF lt_s IS INITIAL.
        " No sales area at all: customer group 3 has no place; the payment
        " terms have the company code, when there is one.
        IF lv_kvgr3 IS NOT INITIAL.
          mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'KNVV' iv_fld = 'KVGR3'
                       iv_text = |Customer group 3 { lv_kvgr3 } not written - the customer has no sales area| ).
        ENDIF.
        IF lv_zsale = abap_true AND lv_bukrs IS INITIAL.
          mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'KNVV' iv_fld = 'ZTERM'
                       iv_text = |Payment terms { lv_zterm } not written - the customer has neither a company | &&
                                 |code nor a sales area| ).
        ELSEIF lv_zsale = abap_true.
          mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'KNVV' iv_fld = 'ZTERM'
                       iv_text = |The customer has no sales area - the payment terms are written to the company | &&
                                 |code only| ).
        ENDIF.
      ELSE.
        " Sales areas, but none of the credit control area of the row: a
        " sales area of another credit control area is not touched. An
        " error where the row's value then lands nowhere.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_struc = 'KNVV'
                     iv_type = COND #( WHEN lv_kvgr3 IS NOT INITIAL OR lv_bukrs IS INITIAL THEN 'E' ELSE 'W' )
                     iv_text = |{ lv_swhat } not written to the sales data - none of the customer's | &&
                               |sales areas belongs to credit control area { iv_kkber }: { lv_areas }| ).
      ENDIF.
    ENDIF.
    APPEND LINES OF lt_sale TO ls_cust-sales_data-sales.
    " What went where, for the result list.
    IF lv_bukrs IS NOT INITIAL AND lv_rem = abap_true.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_bukrs = lv_bukrs iv_type = 'I' iv_struc = 'KNB1'
                   iv_fld = 'VZSKZ'
                   iv_text = |REMOVE in the interest column: interest indicator and interest cycle are emptied in | &&
                             |company code { lv_bukrs }| ).
    ENDIF.
    IF lv_bukrs IS NOT INITIAL AND ( lv_zterm IS NOT INITIAL OR lv_ind IS NOT INITIAL ).
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_bukrs = lv_bukrs iv_type = 'I' iv_struc = 'KNB1'
                   iv_text = |{ COND string( WHEN lv_zterm IS NOT INITIAL AND lv_ind IS NOT INITIAL
                                             THEN |Payment terms { lv_zterm } and interest indicator { lv_ind }|
                                             WHEN lv_zterm IS NOT INITIAL THEN |Payment terms { lv_zterm }|
                                             ELSE |Interest indicator { lv_ind }| ) } go to company code { lv_bukrs }| &&
                             COND string( WHEN lv_ind IS NOT INITIAL AND lv_cyc IS NOT INITIAL AND lv_cyc CO '0123456789'
                                          THEN |, with interest cycle { lv_cyc }| ) ).
    ENDIF.

    IF ls_cust-company_data-company IS INITIAL AND ls_cust-sales_data-sales IS INITIAL.
      RETURN.
    ENDIF.

    DATA ls_cvis TYPE cvis_ei_extern.
    ls_cvis-partner-header-object_task                  = gc_u.
    ls_cvis-partner-header-object_instance-bpartnerguid = mo_cfg->cust_guid( iv_kunnr ).
    ls_cvis-customer = ls_cust.
    DATA(lv_posted) = mo_cvis->post( is_data = ls_cvis iv_row = iv_row iv_kunnr = iv_kunnr ).
    " "Removed" is what SAP holds after the save, not what was sent.
    IF lv_posted = abap_true AND p_test = abap_false AND lv_rem = abap_true AND lv_bukrs IS NOT INITIAL.
      DATA lv_vnow TYPE knb1-vzskz.
      CLEAR lv_vnow.
      SELECT SINGLE vzskz FROM knb1 WHERE kunnr = @iv_kunnr AND bukrs = @lv_bukrs INTO @lv_vnow.
      IF sy-subrc = 0 AND lv_vnow IS NOT INITIAL.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_bukrs = lv_bukrs iv_type = 'W' iv_struc = 'KNB1'
                     iv_fld = 'VZSKZ'
                     iv_text = |Interest indicator NOT removed - company code { lv_bukrs } still holds | &&
                               |{ lv_vnow } after the save. Remove it in BP| ).
      ENDIF.
    ENDIF.
    " The interest cycle as well: "updated" is what SAP holds after the save.
    IF lv_posted = abap_true AND p_test = abap_false AND lv_ind IS NOT INITIAL AND lv_bukrs IS NOT INITIAL
       AND lv_cyc IS NOT INITIAL AND lv_cyc CO '0123456789'.
      DATA: lv_znow  TYPE knb1-zinrt,
            lv_zwant TYPE knb1-zinrt.
      CLEAR: lv_znow, lv_zwant.
      lv_zwant = lv_cyc.
      SELECT SINGLE zinrt FROM knb1 WHERE kunnr = @iv_kunnr AND bukrs = @lv_bukrs INTO @lv_znow.
      IF sy-subrc <> 0 OR lv_znow <> lv_zwant.
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_bukrs = lv_bukrs iv_type = 'W' iv_struc = 'KNB1'
                     iv_fld = 'ZINRT'
                     iv_text = |Interest cycle { lv_cyc } NOT saved - company code { lv_bukrs } holds | &&
                               |"{ lv_znow }" after the save. Enter it in BP| ).
      ENDIF.
    ENDIF.
  ENDMETHOD.

ENDCLASS.


*----------------------------------------------------------------------*
* General data change (request 1103, 16.12.2026)
*----------------------------------------------------------------------*
" Mass change of the general data of existing customers: name, standard
" address, telephone / mobile / e-mail, GSTIN (tax number 3), PAN and VAT
" registration number - the 28 columns of the MDM team's template
" "Customer general data update template". Download writes what SAP holds,
" upload posts what differs from it.
"
" The rules, as the MDM team confirmed them on 08.12. and 11.12.2026:
"   - an empty cell changes nothing; a field cannot be emptied here;
"   - telephone, mobile and e-mail are ADDED to what the customer has,
"     never replaced; number 1 of each is the standard one;
"   - the standard address only;
"   - a person carries first and last name together in "Name";
"   - a GSTIN whose PAN part or state code does not fit is refused;
"   - no authorisation of its own - who may upload may use it.
"
" Everything goes through the business partner (CL_MD_BP_MAINTAIN): name,
" address, numbers and tax numbers on the partner, the PAN on the customer.
CLASS lcl_gen DEFINITION FINAL.
  PUBLIC SECTION.
    " The heading row - the template's own names, in its order.
    CLASS-METHODS head RETURNING VALUE(rt) TYPE tt_cell.
    " The same, squashed, for the reader to find the heading row by.
    CLASS-METHODS want RETURNING VALUE(rt) TYPE string_table.
    " One row per customer asked for, with what SAP holds today.
    CLASS-METHODS download
      IMPORTING it_key TYPE lcl_src=>tt_key
      EXPORTING et_row TYPE tt_row
                et_msg TYPE tt_msg.

    METHODS constructor IMPORTING io_log TYPE REF TO lcl_log.
    METHODS run IMPORTING it_head TYPE string_table
                          it_row  TYPE tt_row.
  PRIVATE SECTION.
    CONSTANTS: gc_cols   TYPE i VALUE 28,
               " the standard address of a business partner
               gc_stdadr TYPE c LENGTH 6 VALUE 'XXDFLT',
               gc_adkind TYPE c LENGTH 10 VALUE 'XXDEFAULT',
               gc_person TYPE bu_type VALUE '1',
               gc_group  TYPE bu_type VALUE '3',
               " ADR2-R3_USER of a mobile that is not the standard one; the
               " standard mobile is GC_MOBILE (3)
               gc_mob    TYPE c LENGTH 1 VALUE '2',
               " the columns of the template
               gc_c_kunnr TYPE i VALUE 1,
               gc_c_bp    TYPE i VALUE 2,
               gc_c_name1 TYPE i VALUE 3,
               gc_c_name4 TYPE i VALUE 6,
               gc_c_adr1  TYPE i VALUE 7,
               gc_c_pstlz TYPE i VALUE 13,
               gc_c_land  TYPE i VALUE 15,
               gc_c_regio TYPE i VALUE 16,
               gc_c_tel1  TYPE i VALUE 17,
               gc_c_mob1  TYPE i VALUE 20,
               gc_c_mail1 TYPE i VALUE 23,
               gc_c_stcd3 TYPE i VALUE 26,
               gc_c_pan   TYPE i VALUE 27,
               gc_c_stceg TYPE i VALUE 28.

    " A telephone number or an e-mail address as the address holds it.
    TYPES: BEGIN OF ty_com,
             cons TYPE ad_consnum,
             val  TYPE string,
             r3   TYPE c LENGTH 1,     " ADR2-R3_USER
             dflt TYPE abap_bool,      " FLGDEFAULT - the standard number
           END OF ty_com,
           tt_com TYPE STANDARD TABLE OF ty_com WITH EMPTY KEY.
    " What SAP holds for one customer: the 28 cells as the download writes
    " them, and what the upload needs beside them.
    TYPES: BEGIN OF ty_now,
             partner TYPE bu_partner,
             type    TYPE bu_type,
             guid    TYPE bu_partner_guid,
             adrnr   TYPE ad_addrnum,
             aguid   TYPE bu_address_guid,
             land    TYPE land1,
             regio   TYPE regio,
             cells   TYPE tt_cell,
             tel     TYPE tt_com,      " landlines, the standard one first
             mob     TYPE tt_com,      " mobiles, the standard one first
             mail    TYPE tt_com,      " e-mail addresses, the standard one first
             " The customer's own address (KNA1-ADRNR), where it is another
             " one than the partner's - or the partner has none: at go-live
             " partners lost their address while the customer kept it.
             kadr    TYPE ad_addrnum,
             kcells  TYPE tt_cell,
             ktel    TYPE tt_com,
             kmob    TYPE tt_com,
             kmail   TYPE tt_com,
           END OF ty_now.
    " A number the row (K: its place 1 to 6 / 1 to 3) or the customer's own
    " address (K = 0) wants on the partner's address.
    TYPES: BEGIN OF ty_want,
             val  TYPE string,
             mob  TYPE abap_bool,
             k    TYPE i,
             what TYPE string,
           END OF ty_want,
           tt_want TYPE STANDARD TABLE OF ty_want WITH EMPTY KEY.
    " What shall become of one entry of the address: an existing one (CONS)
    " or a new one. An existing entry keeps its flags; what can change is
    " the number (or e-mail address) it holds.
    TYPES: BEGIN OF ty_plan,
             cons TYPE ad_consnum,
             val  TYPE string,
             mob  TYPE abap_bool,
             r3   TYPE c LENGTH 1,
             std  TYPE abap_bool,
             new  TYPE abap_bool,
             xval TYPE abap_bool,      " the entry gets another number
             was  TYPE string,         " ... the one it held
             kept TYPE abap_bool,      " a new entry for a number that lost its place
             flag TYPE abap_bool,      " a new entry sent with its default flag
           END OF ty_plan,
           tt_plan TYPE STANDARD TABLE OF ty_plan WITH EMPTY KEY.

    DATA mo_log  TYPE REF TO lcl_log.
    DATA mo_cfg  TYPE REF TO lcl_cfg.
    DATA mo_cvis TYPE REF TO lcl_cvis.
    " The column of each of the 28 template fields in this file.
    DATA mt_col TYPE STANDARD TABLE OF i WITH EMPTY KEY.

    CLASS-METHODS now
      IMPORTING iv_kunnr   TYPE kunnr
                iv_partner TYPE bu_partner
      RETURNING VALUE(rs)  TYPE ty_now.
    " One address as the template shows it: the address cells (7 to 16),
    " its telephone, mobile and e-mail entries, the standard one first.
    CLASS-METHODS read_adr
      IMPORTING iv_adrnr TYPE ad_addrnum
                iv_pers  TYPE ad_persnum
      EXPORTING et_cells TYPE tt_cell
                et_tel   TYPE tt_com
                et_mob   TYPE tt_com
                et_mail  TYPE tt_com
                ev_land  TYPE land1
                ev_regio TYPE regio.
    " The address field of the interface (BAPIBUS1006_ADDRESS) behind a
    " column of the template, empty for a column that is no address field.
    CLASS-METHODS adr_field
      IMPORTING iv_col    TYPE i
      RETURNING VALUE(rv) TYPE string.
    " A number without what people write into it: blanks, hyphens, brackets.
    CLASS-METHODS norm
      IMPORTING iv_in     TYPE clike
      RETURNING VALUE(rv) TYPE string.
    " The standard entry of a list to its front.
    CLASS-METHODS std_first
      IMPORTING iv_mobile TYPE abap_bool DEFAULT abap_false
      CHANGING  ct_com    TYPE tt_com.

    METHODS columns IMPORTING it_head TYPE string_table.
    METHODS val
      IMPORTING is_row    TYPE ty_row
                iv_col    TYPE i
      RETURNING VALUE(rv) TYPE string.
    METHODS one IMPORTING is_row TYPE ty_row.
    " The telephone and mobile numbers of the row: what is new is added;
    " number 1 is written into the entry that is the default of its kind,
    " and the number that stood there is kept. No default is moved (see
    " the note of 18.12.2026). Returns false for a row with a fault.
    METHODS phones
      IMPORTING is_row    TYPE ty_row
                is_now    TYPE ty_now
                iv_kunnr  TYPE kunnr
                iv_keep   TYPE abap_bool DEFAULT abap_false
      CHANGING  cs_adr    TYPE bus_ei_bupa_address
      RETURNING VALUE(rv) TYPE abap_bool.
    METHODS mails
      IMPORTING is_row    TYPE ty_row
                is_now    TYPE ty_now
                iv_kunnr  TYPE kunnr
                iv_keep   TYPE abap_bool DEFAULT abap_false
      CHANGING  cs_adr    TYPE bus_ei_bupa_address
      RETURNING VALUE(rv) TYPE abap_bool.
    " A GSTIN: 15 characters, the customer's PAN inside it and the GST
    " state code of the customer's region in front. False when it does
    " not fit - said in the log.
    METHODS gstin_ok
      IMPORTING iv_row    TYPE i
                iv_kunnr  TYPE kunnr
                iv_gstin  TYPE string
                iv_pan    TYPE string
                iv_land   TYPE land1
                iv_regio  TYPE regio
      RETURNING VALUE(rv) TYPE abap_bool.
    " After a productive run: "Telephone No 1" / "Mobile no 1" of the row
    " that went in as the first number of its kind on an address with other
    " numbers was sent without a default flag. Where SAP has not made it
    " the default of its kind itself, that is asked for in a save of its
    " own; a refusal is a remark on the row, not its failure.
    METHODS first_of_kind
      IMPORTING is_row   TYPE ty_row
                iv_kunnr TYPE kunnr
                iv_bp    TYPE bu_partner.
    " After a productive run: what the customer holds now, against what
    " the row asked for.
    METHODS verify
      IMPORTING is_row   TYPE ty_row
                iv_kunnr TYPE kunnr
                iv_bp    TYPE bu_partner
                it_chg   TYPE string_table.
ENDCLASS.


CLASS lcl_gen IMPLEMENTATION.

  METHOD head.
    rt = VALUE #( ( `Customer` ) ( `Business Partner` ) ( `Name` ) ( `Name 2` ) ( `Name 3` ) ( `Name 4` )
                  ( `Street` ) ( `Street 2` ) ( `Street 3` ) ( `Street 4` ) ( `Street 5` ) ( `District` )
                  ( `Postal Code` ) ( `City` ) ( `Country / Region` ) ( `Region` )
                  ( `Telephone No 1` ) ( `Telephone No 2` ) ( `Telephone No 3` )
                  ( `Mobile no 1` ) ( `Mobile no 2` ) ( `Mobile no 3` )
                  ( `emailid 1` ) ( `emailid 2` ) ( `emailid 3` )
                  ( `Tax Number 3` ) ( `Permanent account number` ) ( `VAT Registration No.` ) ).
  ENDMETHOD.

  METHOD want.
    LOOP AT head( ) INTO DATA(lv_h).
      DATA(lv_k) = lcl_util=>squash( lv_h ).
      IF lv_k IS NOT INITIAL.
        APPEND lv_k TO rt.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD adr_field.
    rv = SWITCH #( iv_col
           WHEN 7  THEN `STREET`
           WHEN 8  THEN `STR_SUPPL1`
           WHEN 9  THEN `STR_SUPPL2`
           WHEN 10 THEN `STR_SUPPL3`
           WHEN 11 THEN `LOCATION`
           WHEN 12 THEN `DISTRICT`
           WHEN 13 THEN `POSTL_COD1`
           WHEN 14 THEN `CITY`
           WHEN 15 THEN `COUNTRY`
           WHEN 16 THEN `REGION`
           ELSE `` ).
  ENDMETHOD.

  METHOD norm.
    rv = to_upper( condense( CONV string( iv_in ) ) ).
    REPLACE ALL OCCURRENCES OF PCRE '[\s\-()/.]' IN rv WITH ''.
  ENDMETHOD.

  METHOD std_first.
    DATA lv_at TYPE i.
    CLEAR lv_at.
    LOOP AT ct_com INTO DATA(ls_c).
      IF ( iv_mobile = abap_true AND ls_c-r3 = gc_mobile )
         OR ( iv_mobile = abap_false AND ( ls_c-dflt = abap_true OR ls_c-r3 = '1' ) ).
        lv_at = sy-tabix.
        EXIT.
      ENDIF.
    ENDLOOP.
    IF lv_at > 1.
      DELETE ct_com INDEX lv_at.
      INSERT ls_c INTO ct_com INDEX 1.
    ENDIF.
  ENDMETHOD.

  METHOD now.
    CLEAR rs.
    rs-partner = iv_partner.
    DO gc_cols TIMES.
      APPEND INITIAL LINE TO rs-cells.
    ENDDO.
    rs-cells[ gc_c_kunnr ] = |{ iv_kunnr ALPHA = OUT }|.
    rs-cells[ gc_c_bp ]    = |{ iv_partner ALPHA = OUT }|.
    IF iv_partner IS INITIAL.
      RETURN.
    ENDIF.
    DATA(lo_cfg) = lcl_cfg=>get( ).

    " ---- the partner: its category decides where the name stands
    SELECT SINGLE type, partner_guid, persnumber, name_org1, name_org2, name_org3, name_org4,
                  name_first, name_last, name_grp1, name_grp2
      FROM but000 WHERE partner = @iv_partner INTO @DATA(ls_b).
    IF sy-subrc <> 0.
      CLEAR rs-partner.
      RETURN.
    ENDIF.
    rs-type = ls_b-type.
    rs-guid = ls_b-partner_guid.
    CASE ls_b-type.
      WHEN gc_person.
        " First and last name together, as the MDM team keeps them.
        rs-cells[ 3 ] = condense( |{ ls_b-name_first } { ls_b-name_last }| ).
      WHEN gc_group.
        rs-cells[ 3 ] = |{ ls_b-name_grp1 }|.
        rs-cells[ 4 ] = |{ ls_b-name_grp2 }|.
      WHEN OTHERS.
        rs-cells[ 3 ] = |{ ls_b-name_org1 }|.
        rs-cells[ 4 ] = |{ ls_b-name_org2 }|.
        rs-cells[ 5 ] = |{ ls_b-name_org3 }|.
        rs-cells[ 6 ] = |{ ls_b-name_org4 }|.
    ENDCASE.

    " ---- the customer: its PAN, and its own address number
    DATA lv_kadr TYPE ad_addrnum.
    CLEAR lv_kadr.
    SELECT SINGLE adrnr, j_1ipanno FROM kna1 WHERE kunnr = @iv_kunnr INTO @DATA(ls_k).
    IF sy-subrc = 0.
      rs-cells[ gc_c_pan ] = |{ ls_k-j_1ipanno }|.
      lv_kadr = ls_k-adrnr.
    ENDIF.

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
      " A person's numbers hang on the address under the person number,
      " an organisation's under none.
      DATA lt_ac TYPE tt_cell.
      CLEAR lt_ac.
      read_adr( EXPORTING iv_adrnr = rs-adrnr iv_pers = ls_b-persnumber
                IMPORTING et_cells = lt_ac    et_tel   = rs-tel  et_mob   = rs-mob
                          et_mail  = rs-mail  ev_land  = rs-land ev_regio = rs-regio ).
      DATA(lv_span) = gc_c_stcd3 - gc_c_adr1.
      DO lv_span TIMES.
        lv_i = gc_c_adr1 + sy-index - 1.
        rs-cells[ lv_i ] = VALUE string( lt_ac[ lv_i ] OPTIONAL ).
      ENDDO.
    ENDIF.

    " ---- the customer's own address, where it is another one
    IF lv_kadr IS NOT INITIAL AND lv_kadr <> rs-adrnr.
      DATA: lv_kland  TYPE land1,
            lv_kregio TYPE regio.
      CLEAR: lv_kland, lv_kregio.
      rs-kadr = lv_kadr.
      read_adr( EXPORTING iv_adrnr = lv_kadr   iv_pers  = space
                IMPORTING et_cells = rs-kcells et_tel   = rs-ktel et_mob   = rs-kmob
                          et_mail  = rs-kmail  ev_land  = lv_kland ev_regio = lv_kregio ).
      " A partner without address: country and region of the customer
      " are what its tax numbers and its GSTIN are measured against.
      IF rs-adrnr IS INITIAL.
        rs-land  = lv_kland.
        rs-regio = lv_kregio.
      ENDIF.
    ENDIF.

    " ---- the tax numbers of the partner: <country>3 is tax number 3 (the
    " GSTIN in India), <country>0 the VAT registration number
    DATA(lv_land) = COND land1( WHEN rs-land IS NOT INITIAL THEN rs-land ELSE lo_cfg->cust_land1( iv_kunnr ) ).
    IF rs-land IS INITIAL.
      rs-land = lv_land.
    ENDIF.
    IF lv_land IS NOT INITIAL.
      DATA: lv_num   TYPE bptaxnum,
            lv_numxl TYPE bptaxnumxl.
      CLEAR: lv_num, lv_numxl.
      DATA(lv_has3) = lo_cfg->taxnum_of( EXPORTING iv_partner = iv_partner iv_type = CONV bptaxtype( |{ lv_land }3| )
                                         IMPORTING ev_num = lv_num ev_numxl = lv_numxl ).
      IF lv_has3 = abap_true.
        rs-cells[ gc_c_stcd3 ] = COND string( WHEN lv_numxl IS NOT INITIAL THEN |{ lv_numxl }| ELSE |{ lv_num }| ).
      ENDIF.
      CLEAR: lv_num, lv_numxl.
      DATA(lv_has0) = lo_cfg->taxnum_of( EXPORTING iv_partner = iv_partner iv_type = CONV bptaxtype( |{ lv_land }0| )
                                         IMPORTING ev_num = lv_num ev_numxl = lv_numxl ).
      IF lv_has0 = abap_true.
        rs-cells[ gc_c_stceg ] = COND string( WHEN lv_numxl IS NOT INITIAL THEN |{ lv_numxl }| ELSE |{ lv_num }| ).
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD read_adr.
    CLEAR: et_cells, et_tel, et_mob, et_mail, ev_land, ev_regio.
    DO gc_cols TIMES.
      APPEND INITIAL LINE TO et_cells.
    ENDDO.
    IF iv_adrnr IS INITIAL.
      RETURN.
    ENDIF.
    " ---- the address valid today, in the standard version
    SELECT street, str_suppl1, str_suppl2, str_suppl3, location, city2, post_code1, city1, country, region
      FROM adrc
      WHERE addrnumber = @iv_adrnr AND nation = @space
        AND date_from <= @sy-datum AND date_to >= @sy-datum
      ORDER BY date_from DESCENDING
      INTO TABLE @DATA(lt_a) UP TO 1 ROWS.
    IF sy-subrc = 0.
      READ TABLE lt_a INTO DATA(ls_a) INDEX 1.
      IF sy-subrc = 0.
        et_cells[ 7 ]  = |{ ls_a-street }|.
        et_cells[ 8 ]  = |{ ls_a-str_suppl1 }|.
        et_cells[ 9 ]  = |{ ls_a-str_suppl2 }|.
        et_cells[ 10 ] = |{ ls_a-str_suppl3 }|.
        et_cells[ 11 ] = |{ ls_a-location }|.
        et_cells[ 12 ] = |{ ls_a-city2 }|.
        et_cells[ 13 ] = |{ ls_a-post_code1 }|.
        et_cells[ 14 ] = |{ ls_a-city1 }|.
        et_cells[ 15 ] = |{ ls_a-country }|.
        et_cells[ 16 ] = |{ ls_a-region }|.
        ev_land  = ls_a-country.
        ev_regio = ls_a-region.
      ENDIF.
    ENDIF.

    " ---- telephone and mobile numbers
    SELECT consnumber, tel_number, flgdefault, r3_user FROM adr2
      WHERE addrnumber = @iv_adrnr AND persnumber = @iv_pers
      ORDER BY consnumber
      INTO TABLE @DATA(lt_2).
    IF sy-subrc = 0.
      LOOP AT lt_2 INTO DATA(ls_2).
        DATA ls_c2 TYPE ty_com.
        CLEAR ls_c2.
        ls_c2-cons = ls_2-consnumber.
        ls_c2-val  = |{ ls_2-tel_number }|.
        ls_c2-r3   = ls_2-r3_user.
        ls_c2-dflt = ls_2-flgdefault.
        IF ls_2-r3_user = gc_mob OR ls_2-r3_user = gc_mobile.
          APPEND ls_c2 TO et_mob.
        ELSE.
          APPEND ls_c2 TO et_tel.
        ENDIF.
      ENDLOOP.
    ENDIF.
    std_first( CHANGING ct_com = et_tel ).
    std_first( EXPORTING iv_mobile = abap_true CHANGING ct_com = et_mob ).

    " ---- e-mail addresses
    SELECT consnumber, smtp_addr, flgdefault FROM adr6
      WHERE addrnumber = @iv_adrnr AND persnumber = @iv_pers
      ORDER BY consnumber
      INTO TABLE @DATA(lt_6).
    IF sy-subrc = 0.
      LOOP AT lt_6 INTO DATA(ls_6).
        DATA ls_c6 TYPE ty_com.
        CLEAR ls_c6.
        ls_c6-cons = ls_6-consnumber.
        ls_c6-val  = |{ ls_6-smtp_addr }|.
        ls_c6-dflt = ls_6-flgdefault.
        APPEND ls_c6 TO et_mail.
      ENDLOOP.
    ENDIF.
    std_first( CHANGING ct_com = et_mail ).

    DATA lv_i TYPE i.
    CLEAR lv_i.
    LOOP AT et_tel INTO DATA(ls_t) TO 3.
      lv_i = sy-tabix.
      et_cells[ gc_c_tel1 + lv_i - 1 ] = ls_t-val.
    ENDLOOP.
    LOOP AT et_mob INTO DATA(ls_m) TO 3.
      lv_i = sy-tabix.
      et_cells[ gc_c_mob1 + lv_i - 1 ] = ls_m-val.
    ENDLOOP.
    LOOP AT et_mail INTO DATA(ls_e) TO 3.
      lv_i = sy-tabix.
      et_cells[ gc_c_mail1 + lv_i - 1 ] = ls_e-val.
    ENDLOOP.
  ENDMETHOD.

  METHOD download.
    CLEAR: et_row, et_msg.
    DATA(lo_cfg) = lcl_cfg=>get( ).
    LOOP AT it_key INTO DATA(ls_key).
      IF lines( et_row ) >= p_max.
        EXIT.
      ENDIF.
      DATA(lv_bp) = COND bu_partner( WHEN ls_key-partner IS NOT INITIAL THEN ls_key-partner
                                     ELSE lo_cfg->cust_bp( ls_key-kunnr ) ).
      DATA(ls_now) = now( iv_kunnr = ls_key-kunnr iv_partner = lv_bp ).
      DATA ls_row TYPE ty_row.
      CLEAR ls_row.
      ls_row-row   = lines( et_row ) + 2.
      ls_row-cells = ls_now-cells.

      " ---- what the partner lacks and the customer's own address has.
      " At go-live partners lost address, telephone and e-mail while the
      " customer (KNA1) kept them: the row shows the customer's value where
      " the partner has none, and the upload - which compares with the
      " partner - writes it to the partner. An address cell by itself; the
      " numbers of a kind only where the partner has none of that kind.
      DATA lv_from TYPE i.
      DATA lv_c    TYPE i.
      CLEAR: lv_from, lv_c.
      IF ls_now-partner IS NOT INITIAL AND ls_now-kadr IS NOT INITIAL.
        DATA(lv_span) = gc_c_stcd3 - gc_c_adr1.
        DO lv_span TIMES.
          lv_c = gc_c_adr1 + sy-index - 1.
          IF lv_c >= gc_c_tel1 AND lv_c < gc_c_mob1 AND ls_now-tel IS NOT INITIAL.
            CONTINUE.
          ENDIF.
          IF lv_c >= gc_c_mob1 AND lv_c < gc_c_mail1 AND ls_now-mob IS NOT INITIAL.
            CONTINUE.
          ENDIF.
          IF lv_c >= gc_c_mail1 AND ls_now-mail IS NOT INITIAL.
            CONTINUE.
          ENDIF.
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
        THEN `The customer has no business partner (CVI_CUST_LINK) - the row holds its number only`
        WHEN ls_now-adrnr IS INITIAL AND lv_from > 0
        THEN |The business partner has no address: { lv_from } cell(s) show the customer's own address (KNA1) - | &&
             |upload the row to give the partner its address|
        WHEN ls_now-adrnr IS INITIAL
        THEN `The business partner has no address, and the customer has none of its own - fill the address cells and upload`
        WHEN lv_from > 0
        THEN |{ lv_from } cell(s) show what the customer's own address (KNA1) has and the business partner lacks - | &&
             |upload the row to write them to the partner|
        ELSE `Written` ).
      APPEND VALUE #( icon    = COND #( WHEN lv_ty = 'S' THEN icon_green_light ELSE icon_yellow_light )
                      objkey  = |{ ls_key-kunnr ALPHA = OUT }|
                      message = lv_text ) TO et_msg.
    ENDLOOP.
  ENDMETHOD.

  METHOD constructor.
    mo_log  = io_log.
    mo_cfg  = lcl_cfg=>get( ).
    mo_cvis = NEW lcl_cvis( io_log ).
  ENDMETHOD.

  METHOD columns.
    " The template's own places, used where a heading is not found.
    CLEAR mt_col.
    DO gc_cols TIMES.
      APPEND sy-index TO mt_col.
    ENDDO.
    DATA(lt_want) = want( ).
    DATA lv_c TYPE i.
    CLEAR lv_c.
    LOOP AT it_head INTO DATA(lv_h).
      lv_c = lv_c + 1.
      DATA(lv_hk) = lcl_util=>squash( lv_h ).
      IF lv_hk IS INITIAL.
        CONTINUE.
      ENDIF.
      READ TABLE lt_want TRANSPORTING NO FIELDS WITH KEY table_line = lv_hk.
      IF sy-subrc = 0.
        DATA(lv_n) = sy-tabix.
        MODIFY mt_col FROM lv_c INDEX lv_n.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD val.
    CLEAR rv.
    READ TABLE mt_col INTO DATA(lv_at) INDEX iv_col.
    IF sy-subrc = 0.
      rv = lcl_util=>cell( is_row = is_row iv_col = lv_at ).
    ENDIF.
  ENDMETHOD.

  METHOD run.
    columns( it_head ).
    LOOP AT it_row INTO DATA(ls_row).
      " A data row names a customer or a business partner.
      IF val( is_row = ls_row iv_col = gc_c_kunnr ) IS INITIAL
         AND val( is_row = ls_row iv_col = gc_c_bp ) IS INITIAL.
        CONTINUE.
      ENDIF.
      one( ls_row ).
      IF p_stop = abap_true AND mo_log->has_error( ls_row-row ) = abap_true.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD gstin_ok.
    rv = abap_true.
    DATA(lv_g) = to_upper( condense( iv_gstin ) ).
    IF strlen( lv_g ) <> 15.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = 'STCD3'
                   iv_text = |GSTIN "{ lv_g }" has { strlen( lv_g ) } characters - a GSTIN has 15| ).
      rv = abap_false.
      RETURN.
    ENDIF.
    " ---- characters 3 to 12 are the PAN
    DATA(lv_p) = to_upper( condense( iv_pan ) ).
    IF lv_p IS INITIAL.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = 'STCD3'
                   iv_text = |GSTIN "{ lv_g }" cannot be checked: the customer has no PAN and the row gives none - | &&
                             |fill "Permanent account number" in the same row| ).
      rv = abap_false.
    ELSEIF lv_g+2(10) <> lv_p.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = 'STCD3'
                   iv_text = |GSTIN "{ lv_g }" holds PAN { lv_g+2(10) }, the customer's PAN is { lv_p } - | &&
                             |the two must be the same| ).
      rv = abap_false.
    ENDIF.
    " ---- the first two are the GST state code of the customer's region.
    " The table is read by name: a system without it says so and does not
    " stop at the first row.
    IF iv_regio IS INITIAL.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = 'STCD3'
                   iv_text = |GSTIN "{ lv_g }" cannot be checked: the customer has no region and the row gives none - | &&
                             |fill "Region" in the same row| ).
      rv = abap_false.
      RETURN.
    ENDIF.
    DATA lv_sc TYPE c LENGTH 2.
    CLEAR lv_sc.
    TRY.
        SELECT SINGLE ('LEGAL_STATE_CODE') FROM ('J_1ISTATECDM')
          WHERE ('LAND1 = @IV_LAND AND STD_STATE_CODE = @IV_REGIO')
          INTO @lv_sc.
        IF sy-subrc <> 0 OR lv_sc IS INITIAL.
          mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = 'STCD3'
                       iv_text = |GSTIN "{ lv_g }" cannot be checked: region { iv_regio } of { iv_land } has no GST | &&
                                 |state code (table J_1ISTATECDM) - maintain it, or correct the region| ).
          rv = abap_false.
          RETURN.
        ENDIF.
      CATCH cx_sy_dynamic_osql_error INTO DATA(lx_sc).
        mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = 'STCD3'
                     iv_text = |GSTIN "{ lv_g }" cannot be checked: the GST state codes could not be read | &&
                               |(table J_1ISTATECDM: { lx_sc->get_text( ) })| ).
        rv = abap_false.
        RETURN.
    ENDTRY.
    IF lv_g(2) <> lv_sc.
      mo_log->add( iv_row = iv_row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = 'STCD3'
                   iv_text = |GSTIN "{ lv_g }" starts with state code { lv_g(2) }, region { iv_regio } has GST state | &&
                             |code { lv_sc } - the two must be the same| ).
      rv = abap_false.
    ENDIF.
  ENDMETHOD.

  METHOD phones.
    rv = abap_true.
    " ---- what the address holds, as the starting point
    DATA lt_plan TYPE tt_plan.
    CLEAR lt_plan.
    LOOP AT is_now-tel INTO DATA(ls_h).
      APPEND VALUE #( cons = ls_h-cons val = ls_h-val r3 = ls_h-r3 std = ls_h-dflt ) TO lt_plan.
    ENDLOOP.
    LOOP AT is_now-mob INTO ls_h.
      APPEND VALUE #( cons = ls_h-cons val = ls_h-val mob = abap_true r3 = ls_h-r3 std = ls_h-dflt ) TO lt_plan.
    ENDLOOP.

    " An address without any number takes its first numbers with their
    " default flags - that is how a new address gets them, and SAP takes it.
    " An address that has numbers keeps every flag as it is.
    DATA(lv_empty) = xsdbool( lt_plan IS INITIAL ).

    " ---- the numbers of the row
    DATA lv_k TYPE i.
    DATA lt_want TYPE tt_want.
    CLEAR: lv_k, lt_want.
    DO 6 TIMES.
      lv_k = sy-index.
      DATA(lv_ismob) = xsdbool( lv_k > 3 ).
      DATA(lv_col) = COND i( WHEN lv_ismob = abap_true THEN gc_c_mob1 + lv_k - 4 ELSE gc_c_tel1 + lv_k - 1 ).
      DATA(lv_cellv) = val( is_row = is_row iv_col = lv_col ).
      IF lv_cellv IS INITIAL.
        CONTINUE.
      ENDIF.
      DATA(lv_name) = COND string( WHEN lv_ismob = abap_true THEN |Mobile no { lv_k - 3 }| ELSE |Telephone No { lv_k }| ).
      IF lv_cellv = gc_clear.
        mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'ADDRESS' iv_fld = lv_name
                     iv_text = |{ lv_name }: { gc_clear } is not read here - this option adds and changes, | &&
                               |it does not remove a number| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( val = lv_cellv mob = lv_ismob k = lv_k what = lv_name ) TO lt_want.
    ENDDO.
    " A partner that gets its address with this row: the numbers of the
    " customer's own address go with it - SAP then makes the customer's
    " address like the partner's, and what the partner lacks would be gone.
    IF iv_keep = abap_true.
      LOOP AT is_now-ktel INTO DATA(ls_kt).
        APPEND VALUE #( val = ls_kt-val what = `Telephone` ) TO lt_want.
      ENDLOOP.
      LOOP AT is_now-kmob INTO ls_kt.
        APPEND VALUE #( val = ls_kt-val mob = abap_true what = `Mobile` ) TO lt_want.
      ENDLOOP.
    ENDIF.

    DATA: lv_hit  TYPE i,
          lv_slot TYPE i,
          lv_nn   TYPE string,
          lv_old  TYPE string.
    CLEAR: lv_hit, lv_slot, lv_nn, lv_old.

    " ---- number 1 of each kind: into the place of the default of its kind
    LOOP AT lt_want INTO DATA(ls_w) WHERE k = 1 OR k = 4.
      CLEAR: lv_hit, lv_slot, lv_old.
      lv_nn = norm( ls_w-val ).
      LOOP AT lt_plan INTO DATA(ls_p).
        IF lv_hit = 0 AND norm( ls_p-val ) = lv_nn.
          lv_hit = sy-tabix.
        ENDIF.
        " The entries the address has stand first, the default of each kind
        " before the others (READ_ADR): the first of the kind is the place.
        IF lv_slot = 0 AND ls_p-new = abap_false AND ls_p-mob = ls_w-mob.
          lv_slot = sy-tabix.
        ENDIF.
      ENDLOOP.
      IF lv_hit > 0.
        READ TABLE lt_plan ASSIGNING FIELD-SYMBOL(<ls_h>) INDEX lv_hit.
        IF sy-subrc <> 0.
          CONTINUE.
        ENDIF.
        IF <ls_h>-mob <> ls_w-mob.
          " The number is there, as the other kind: not added a second time.
          mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'ADDRESS' iv_fld = ls_w-what
                       iv_text = |{ ls_w-what } { ls_w-val }: the customer has this number already as a | &&
                                 |{ COND string( WHEN <ls_h>-mob = abap_true THEN `mobile` ELSE `telephone` ) } number - | &&
                                 |not added again| ).
          CONTINUE.
        ENDIF.
        IF lv_hit = lv_slot OR lv_slot = 0.
          CONTINUE.                      " it has the place already
        ENDIF.
        " The number is on the address, in another entry: the two entries
        " change their numbers, each keeps its flags.
        READ TABLE lt_plan ASSIGNING FIELD-SYMBOL(<ls_s>) INDEX lv_slot.
        IF sy-subrc <> 0.
          CONTINUE.
        ENDIF.
        lv_old       = <ls_s>-val.
        <ls_s>-was   = COND #( WHEN <ls_s>-xval = abap_true THEN <ls_s>-was ELSE <ls_s>-val ).
        <ls_s>-val   = <ls_h>-val.
        <ls_s>-xval  = abap_true.
        <ls_h>-was   = COND #( WHEN <ls_h>-xval = abap_true THEN <ls_h>-was ELSE <ls_h>-val ).
        <ls_h>-val   = lv_old.
        <ls_h>-xval  = abap_true.
      ELSEIF lv_slot > 0.
        " A number the address does not hold: it is written into the place,
        " and the number that stood there gets an entry of its own.
        READ TABLE lt_plan ASSIGNING <ls_s> INDEX lv_slot.
        IF sy-subrc <> 0.
          CONTINUE.
        ENDIF.
        lv_old      = <ls_s>-val.
        <ls_s>-was  = lv_old.
        <ls_s>-val  = ls_w-val.
        <ls_s>-xval = abap_true.
        APPEND VALUE #( val = lv_old mob = ls_w-mob new = abap_true kept = abap_true
                        r3  = COND #( WHEN ls_w-mob = abap_true THEN gc_mob ) ) TO lt_plan.
      ELSE.
        " The first number of its kind.
        APPEND VALUE #( val = ls_w-val mob = ls_w-mob new = abap_true
                        r3  = COND #( WHEN ls_w-mob = abap_true THEN gc_mob ) ) TO lt_plan.
      ENDIF.
    ENDLOOP.

    " ---- the other numbers: what the address does not hold is added
    LOOP AT lt_want INTO ls_w WHERE k <> 1 AND k <> 4.
      CLEAR lv_hit.
      lv_nn = norm( ls_w-val ).
      LOOP AT lt_plan INTO ls_p.
        IF norm( ls_p-val ) = lv_nn.
          lv_hit = sy-tabix.
          EXIT.
        ENDIF.
      ENDLOOP.
      IF lv_hit > 0.
        READ TABLE lt_plan INTO ls_p INDEX lv_hit.
        IF sy-subrc = 0 AND ls_p-mob <> ls_w-mob AND ls_w-k > 0.
          mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'ADDRESS' iv_fld = ls_w-what
                       iv_text = |{ ls_w-what } { ls_w-val }: the customer has this number already as a | &&
                                 |{ COND string( WHEN ls_p-mob = abap_true THEN `mobile` ELSE `telephone` ) } number - | &&
                                 |not added again| ).
        ENDIF.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( val = ls_w-val mob = ls_w-mob new = abap_true
                      r3  = COND #( WHEN ls_w-mob = abap_true THEN gc_mob ) ) TO lt_plan.
    ENDLOOP.

    " ---- the first numbers of an address that has none get their flags:
    " the first landline (else the first number) is the standard number,
    " the first mobile the default mobile.
    IF lv_empty = abap_true.
      LOOP AT lt_plan ASSIGNING FIELD-SYMBOL(<ls_o>) WHERE mob = abap_false.
        <ls_o>-std  = abap_true.
        <ls_o>-flag = abap_true.
        EXIT.
      ENDLOOP.
      IF NOT line_exists( lt_plan[ std = abap_true ] ).
        LOOP AT lt_plan ASSIGNING <ls_o>.
          <ls_o>-std  = abap_true.
          <ls_o>-flag = abap_true.
          EXIT.
        ENDLOOP.
      ENDIF.
      LOOP AT lt_plan ASSIGNING <ls_o> WHERE mob = abap_true.
        <ls_o>-r3   = gc_mobile.
        <ls_o>-flag = abap_true.
        EXIT.
      ENDLOOP.
    ENDIF.

    " ---- what changes goes into the request
    LOOP AT lt_plan INTO ls_p WHERE new = abap_true OR xval = abap_true.
      DATA ls_ph TYPE bus_ei_bupa_telephone.
      CLEAR ls_ph.
      DATA(lv_kind) = COND string( WHEN ls_p-mob = abap_true THEN `Mobile` ELSE `Telephone` ).
      IF ls_p-new = abap_true.
        ls_ph-contact-task            = gc_i.
        ls_ph-contact-data-telephone  = ls_p-val.
        ls_ph-contact-datax-telephone = abap_true.
        IF ls_p-std = abap_true.
          ls_ph-contact-data-std_no  = abap_true.
          ls_ph-contact-datax-std_no = abap_true.
        ENDIF.
        IF ls_p-mob = abap_true.
          " R_3_USER is a code, not a flag: 3 the default mobile, 2 a mobile.
          IF ls_p-r3 = gc_mobile.
            ls_ph-contact-data-r_3_user = gc_mobile.
          ELSE.
            ls_ph-contact-data-r_3_user = '2'.
          ENDIF.
          ls_ph-contact-datax-r_3_user = abap_true.
        ENDIF.
      ELSE.
        " The entry stays what it is - its flags, its default period: only
        " the number in it changes.
        ls_ph-contact-task            = gc_u.
        ls_ph-contact-data-consnumber = ls_p-cons.
        ls_ph-contact-data-telephone  = ls_p-val.
        ls_ph-contact-datax-telephone = abap_true.
      ENDIF.
      APPEND ls_ph TO cs_adr-data-communication-phone-phone.
      mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'ADDRESS' iv_fld = lv_kind
                   iv_text = |{ lv_kind } { ls_p-val }: | &&
                             |{ COND string( WHEN ls_p-xval = abap_true THEN |written into the entry that held { ls_p-was }|
                                             WHEN ls_p-kept = abap_true THEN `kept, as a further number`
                                             WHEN ls_p-flag = abap_true AND ls_p-mob = abap_false THEN `added, the standard number`
                                             WHEN ls_p-flag = abap_true THEN `added, the default mobile`
                                             ELSE `added` ) }| ).
    ENDLOOP.
  ENDMETHOD.

  METHOD mails.
    rv = abap_true.
    DATA lt_plan TYPE tt_plan.
    CLEAR lt_plan.
    LOOP AT is_now-mail INTO DATA(ls_h).
      APPEND VALUE #( cons = ls_h-cons val = ls_h-val std = ls_h-dflt ) TO lt_plan.
    ENDLOOP.

    " As in PHONES: flags only for the first addresses of an address that
    " has none; otherwise "emailid 1" is written into the standard entry.
    DATA(lv_empty) = xsdbool( lt_plan IS INITIAL ).
    DATA lv_k TYPE i.
    DATA lt_want TYPE tt_want.
    CLEAR: lv_k, lt_want.
    DO 3 TIMES.
      lv_k = sy-index.
      DATA(lv_cellv) = val( is_row = is_row iv_col = gc_c_mail1 + lv_k - 1 ).
      IF lv_cellv IS INITIAL.
        CONTINUE.
      ENDIF.
      IF lv_cellv = gc_clear.
        mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'ADDRESS' iv_fld = |emailid { lv_k }|
                     iv_text = |emailid { lv_k }: { gc_clear } is not read here - this option adds and changes, | &&
                               |it does not remove an e-mail address| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      IF lv_cellv NS '@'.
        mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'E' iv_struc = 'ADDRESS' iv_fld = |emailid { lv_k }|
                     iv_text = |emailid { lv_k } "{ lv_cellv }" is not an e-mail address| ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( val = lv_cellv k = lv_k ) TO lt_want.
    ENDDO.
    " A partner that gets its address with this row keeps the e-mail
    " addresses of the customer's own address (see PHONES).
    IF iv_keep = abap_true.
      LOOP AT is_now-kmail INTO DATA(ls_km).
        APPEND VALUE #( val = ls_km-val ) TO lt_want.
      ENDLOOP.
    ENDIF.

    DATA: lv_hit TYPE i,
          lv_old TYPE string.
    CLEAR: lv_hit, lv_old.

    " ---- "emailid 1": into the standard entry (the first one, READ_ADR)
    LOOP AT lt_want INTO DATA(ls_w) WHERE k = 1.
      CLEAR: lv_hit, lv_old.
      LOOP AT lt_plan INTO DATA(ls_p).
        IF to_upper( condense( ls_p-val ) ) = to_upper( ls_w-val ).
          lv_hit = sy-tabix.
          EXIT.
        ENDIF.
      ENDLOOP.
      IF lv_empty = abap_true.
        APPEND VALUE #( val = ls_w-val new = abap_true ) TO lt_plan.
        CONTINUE.
      ENDIF.
      IF lv_hit = 1.
        CONTINUE.                        " it is the standard entry already
      ENDIF.
      READ TABLE lt_plan ASSIGNING FIELD-SYMBOL(<ls_s>) INDEX 1.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      lv_old = <ls_s>-val.
      IF lv_hit > 1.
        " On the address, in another entry: the two change their addresses.
        READ TABLE lt_plan ASSIGNING FIELD-SYMBOL(<ls_h>) INDEX lv_hit.
        IF sy-subrc <> 0.
          CONTINUE.
        ENDIF.
        <ls_s>-was  = lv_old.
        <ls_s>-val  = <ls_h>-val.
        <ls_s>-xval = abap_true.
        <ls_h>-was  = <ls_h>-val.
        <ls_h>-val  = lv_old.
        <ls_h>-xval = abap_true.
      ELSE.
        <ls_s>-was  = lv_old.
        <ls_s>-val  = ls_w-val.
        <ls_s>-xval = abap_true.
        APPEND VALUE #( val = lv_old new = abap_true kept = abap_true ) TO lt_plan.
      ENDIF.
    ENDLOOP.

    " ---- the other addresses: what the address does not hold is added
    LOOP AT lt_want INTO ls_w WHERE k <> 1.
      CLEAR lv_hit.
      LOOP AT lt_plan INTO ls_p.
        IF to_upper( condense( ls_p-val ) ) = to_upper( ls_w-val ).
          lv_hit = sy-tabix.
          EXIT.
        ENDIF.
      ENDLOOP.
      IF lv_hit = 0.
        APPEND VALUE #( val = ls_w-val new = abap_true ) TO lt_plan.
      ENDIF.
    ENDLOOP.

    " ---- the first address of an address that has none is its standard one
    IF lv_empty = abap_true.
      LOOP AT lt_plan ASSIGNING FIELD-SYMBOL(<ls_o>).
        <ls_o>-std  = abap_true.
        <ls_o>-flag = abap_true.
        EXIT.
      ENDLOOP.
    ENDIF.

    LOOP AT lt_plan INTO ls_p WHERE new = abap_true OR xval = abap_true.
      DATA ls_sm TYPE bus_ei_bupa_smtp.
      CLEAR ls_sm.
      IF ls_p-new = abap_true.
        ls_sm-contact-task         = gc_i.
        ls_sm-contact-data-e_mail  = ls_p-val.
        ls_sm-contact-datax-e_mail = abap_true.
        IF ls_p-std = abap_true.
          ls_sm-contact-data-std_no  = abap_true.
          ls_sm-contact-datax-std_no = abap_true.
        ENDIF.
      ELSE.
        ls_sm-contact-task            = gc_u.
        ls_sm-contact-data-consnumber = ls_p-cons.
        ls_sm-contact-data-e_mail     = ls_p-val.
        ls_sm-contact-datax-e_mail    = abap_true.
      ENDIF.
      APPEND ls_sm TO cs_adr-data-communication-smtp-smtp.
      mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'ADDRESS' iv_fld = 'E-mail'
                   iv_text = |E-mail { ls_p-val }: | &&
                             |{ COND string( WHEN ls_p-xval = abap_true THEN |written into the entry that held { ls_p-was }|
                                             WHEN ls_p-kept = abap_true THEN `kept, as a further address`
                                             WHEN ls_p-flag = abap_true THEN `added, the standard address`
                                             ELSE `added` ) }| ).
    ENDLOOP.
  ENDMETHOD.

  METHOD one.
    DATA(lv_row) = is_row-row.

    " ---- 1. the customer: by its number, by its business partner, or both
    DATA: lv_kunnr TYPE kunnr,
          lv_k2    TYPE kunnr,
          lv_frbp  TYPE bu_partner.
    CLEAR: lv_kunnr, lv_k2, lv_frbp.
    DATA(lv_in1) = lcl_util=>alpha( iv_in = val( is_row = is_row iv_col = gc_c_kunnr ) iv_len = 10 ).
    DATA(lv_in2) = lcl_util=>alpha( iv_in = val( is_row = is_row iv_col = gc_c_bp ) iv_len = 10 ).
    IF lv_in1 IS NOT INITIAL.
      mo_cfg->cust_of( EXPORTING iv_in = CONV kunnr( lv_in1 ) IMPORTING ev_kunnr = lv_kunnr ev_from_bp = lv_frbp ).
      IF lv_kunnr IS INITIAL.
        mo_log->add( iv_row = lv_row iv_type = 'E'
                     iv_text = |{ lv_in1 ALPHA = OUT } is neither a customer nor the business partner of one| ).
        RETURN.
      ENDIF.
    ENDIF.
    IF lv_in2 IS NOT INITIAL.
      mo_cfg->cust_of( EXPORTING iv_in = CONV kunnr( lv_in2 ) IMPORTING ev_kunnr = lv_k2 ev_from_bp = lv_frbp ).
      IF lv_k2 IS INITIAL.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E'
                     iv_text = |Business partner { lv_in2 ALPHA = OUT } is not the business partner of a customer| ).
        RETURN.
      ENDIF.
      IF lv_kunnr IS NOT INITIAL AND lv_k2 <> lv_kunnr.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E'
                     iv_text = |Customer { lv_kunnr ALPHA = OUT } and business partner { lv_in2 ALPHA = OUT } | &&
                               |(customer { lv_k2 ALPHA = OUT }) are not the same record - the row is not loaded| ).
        RETURN.
      ENDIF.
      lv_kunnr = lv_k2.
    ENDIF.
    DATA(lv_bp) = mo_cfg->cust_bp( lv_kunnr ).
    IF lv_bp IS INITIAL.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E'
                   iv_text = |The customer has no business partner linked to it (CVI_CUST_LINK) - synchronise it | &&
                             |first (MDS_LOAD_COCKPIT), then upload the row again| ).
      RETURN.
    ENDIF.

    " ---- 2. what SAP holds, and what the row wants changed
    DATA(ls_now) = now( iv_kunnr = lv_kunnr iv_partner = lv_bp ).
    IF ls_now-partner IS INITIAL OR ls_now-guid IS INITIAL.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E'
                   iv_text = |Business partner { lv_bp ALPHA = OUT } could not be read (BUT000)| ).
      RETURN.
    ENDIF.

    DATA ls_bp   TYPE bus_ei_extern.
    DATA ls_cust TYPE cmds_ei_extern.
    DATA ls_adr  TYPE bus_ei_bupa_address.
    DATA lt_chg  TYPE string_table.         " the columns the row changes
    DATA lt_head TYPE tt_cell.
    DATA lv_c    TYPE i.
    DATA lv_any  TYPE abap_bool.
    DATA lv_pcust TYPE abap_bool.
    CLEAR: ls_bp, ls_cust, ls_adr, lt_chg, lt_head, lv_c, lv_any, lv_pcust.
    lt_head = head( ).

    ls_bp-header-object_task                  = gc_u.
    ls_bp-header-object_instance-bpartnerguid = ls_now-guid.

    " ---- 3. name and address: a cell that is filled and differs
    DATA(lv_cells) = gc_c_regio - gc_c_name1 + 1.
    DO lv_cells TIMES.
      lv_c = gc_c_name1 + sy-index - 1.
      DATA(lv_new) = val( is_row = is_row iv_col = lv_c ).
      DATA(lv_old) = VALUE string( ls_now-cells[ lv_c ] OPTIONAL ).
      DATA(lv_hd)  = VALUE string( lt_head[ lv_c ] OPTIONAL ).
      IF lv_new IS INITIAL.
        CONTINUE.
      ENDIF.
      IF lv_new = gc_clear.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                     iv_text = |{ lv_hd }: { gc_clear } is not read here - this option adds and changes, | &&
                               |it does not empty a field| ).
        CONTINUE.
      ENDIF.
      IF lv_c = gc_c_land OR lv_c = gc_c_regio.
        lv_new = to_upper( lv_new ).
      ENDIF.
      IF lv_new = lv_old.
        CONTINUE.
      ENDIF.

      IF lv_c <= gc_c_name4.
        " ---- the name, where the partner's category keeps it
        DATA(lv_n) = lv_c - gc_c_name1 + 1.
        CASE ls_now-type.
          WHEN gc_person.
            IF lv_n > 1.
              mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                           iv_text = |{ lv_hd }: business partner { lv_bp ALPHA = OUT } is a person - a person | &&
                                     |has "Name" only (first and last name together). Leave { lv_hd } empty| ).
              CONTINUE.
            ENDIF.
            " First and last name together in "Name" (MDM team, 08.12.2026):
            " the whole of it is the last name, the first name field goes.
            ls_bp-central_data-common-data-bp_person-lastname   = lv_new.
            ls_bp-central_data-common-datax-bp_person-lastname  = abap_true.
            ls_bp-central_data-common-data-bp_person-firstname  = space.
            ls_bp-central_data-common-datax-bp_person-firstname = abap_true.
            mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'I' iv_fld = lv_hd
                         iv_text = |The business partner is a person: "{ lv_new }" is written as its last name and the | &&
                                   |first name field is emptied - first and last name stand together in "Name"| ).
          WHEN gc_group.
            IF lv_n > 2.
              mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                           iv_text = |{ lv_hd }: business partner { lv_bp ALPHA = OUT } is a group - a group has | &&
                                     |"Name" and "Name 2" only. Leave { lv_hd } empty| ).
              CONTINUE.
            ENDIF.
            ASSIGN COMPONENT |NAMEGROUP{ lv_n }| OF STRUCTURE ls_bp-central_data-common-data-bp_group
                   TO FIELD-SYMBOL(<lv_gn>).
            IF sy-subrc <> 0.
              mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                           iv_text = |{ lv_hd }: SAP's interface has no field NAMEGROUP{ lv_n } for a group| ).
              CONTINUE.
            ENDIF.
            ASSIGN COMPONENT |NAMEGROUP{ lv_n }| OF STRUCTURE ls_bp-central_data-common-datax-bp_group
                   TO FIELD-SYMBOL(<lv_gx>).
            IF sy-subrc <> 0.
              mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                           iv_text = |{ lv_hd }: SAP's interface has no change flag NAMEGROUP{ lv_n } for a group| ).
              CONTINUE.
            ENDIF.
            TRY.
                <lv_gn> = lv_new.
                <lv_gx> = abap_true.
              CATCH cx_sy_conversion_error.
                mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                             iv_text = |{ lv_hd }: "{ lv_new }" does not fit the field of SAP's interface| ).
                CONTINUE.
            ENDTRY.
          WHEN OTHERS.
            ASSIGN COMPONENT |NAME{ lv_n }| OF STRUCTURE ls_bp-central_data-common-data-bp_organization
                   TO FIELD-SYMBOL(<lv_on>).
            IF sy-subrc <> 0.
              mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                           iv_text = |{ lv_hd }: SAP's interface has no field NAME{ lv_n } for an organisation| ).
              CONTINUE.
            ENDIF.
            ASSIGN COMPONENT |NAME{ lv_n }| OF STRUCTURE ls_bp-central_data-common-datax-bp_organization
                   TO FIELD-SYMBOL(<lv_ox>).
            IF sy-subrc <> 0.
              mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                           iv_text = |{ lv_hd }: SAP's interface has no change flag NAME{ lv_n } for an organisation| ).
              CONTINUE.
            ENDIF.
            TRY.
                <lv_on> = lv_new.
                <lv_ox> = abap_true.
              CATCH cx_sy_conversion_error.
                mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                             iv_text = |{ lv_hd }: "{ lv_new }" does not fit the field of SAP's interface| ).
                CONTINUE.
            ENDTRY.
        ENDCASE.
      ELSE.
        " ---- a field of the standard address
        DATA(lv_af) = adr_field( lv_c ).
        ASSIGN COMPONENT lv_af OF STRUCTURE ls_adr-data-postal-data TO FIELD-SYMBOL(<lv_ad>).
        IF sy-subrc <> 0.
          mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                       iv_text = |{ lv_hd }: SAP's interface has no address field { lv_af }| ).
          CONTINUE.
        ENDIF.
        ASSIGN COMPONENT lv_af OF STRUCTURE ls_adr-data-postal-datax TO FIELD-SYMBOL(<lv_ax>).
        IF sy-subrc <> 0.
          mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                       iv_text = |{ lv_hd }: SAP's interface has no change flag for address field { lv_af }| ).
          CONTINUE.
        ENDIF.
        TRY.
            <lv_ad> = lv_new.
            <lv_ax> = abap_true.
          CATCH cx_sy_conversion_error.
            mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_hd
                         iv_text = |{ lv_hd }: "{ lv_new }" does not fit the field of SAP's interface| ).
            CONTINUE.
        ENDTRY.
      ENDIF.
      APPEND lv_hd TO lt_chg.
      lv_any = abap_true.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'I' iv_fld = lv_hd
                   iv_text = |{ lv_hd }: "{ lv_old }" -> "{ lv_new }"| ).
    ENDDO.

    " ---- 3a. a partner without address gets one with this row. What the
    " row leaves empty is taken from the customer's own address (KNA1): SAP
    " makes the customer's address like the partner's on the save, and a
    " new address with the row's cells alone would empty the rest of it.
    " Only for a row that is about the address: one that changes a name or
    " a tax number alone leaves the address question alone.
    DATA lv_rowadr TYPE abap_bool.
    DATA lv_rc     TYPE i.
    CLEAR: lv_rowadr, lv_rc.
    DATA(lv_rcells) = gc_c_stcd3 - gc_c_adr1.
    DO lv_rcells TIMES.
      lv_rc = gc_c_adr1 + sy-index - 1.
      IF val( is_row = is_row iv_col = lv_rc ) IS NOT INITIAL.
        lv_rowadr = abap_true.
        EXIT.
      ENDIF.
    ENDDO.
    DATA(lv_newadr) = xsdbool( ls_now-aguid IS INITIAL AND lv_rowadr = abap_true ).
    IF lv_newadr = abap_true.
      DATA lv_kc   TYPE i.
      DATA lv_kept TYPE i.
      CLEAR: lv_kc, lv_kept.
      DATA(lv_kcells) = gc_c_regio - gc_c_adr1 + 1.
      DO lv_kcells TIMES.
        lv_kc = gc_c_adr1 + sy-index - 1.
        DATA(lv_kval) = VALUE string( ls_now-kcells[ lv_kc ] OPTIONAL ).
        IF lv_kval IS INITIAL.
          CONTINUE.
        ENDIF.
        DATA(lv_kf) = adr_field( lv_kc ).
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
            mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = lv_kf
                         iv_text = |{ lv_kf } "{ lv_kval }" of the customer's own address does not fit SAP's interface| ).
        ENDTRY.
      ENDDO.
    ENDIF.

    " A postal code or a region is checked against its country: where the
    " row changes one of them and not the country, the country the address
    " has goes with it - sent alone, the code was measured against no
    " country at all ("Postal code has the wrong length", supplier upload).
    DATA(lv_land) = COND land1( WHEN ls_adr-data-postal-datax-country = abap_true
                                THEN ls_adr-data-postal-data-country ELSE ls_now-land ).
    DATA(lv_regio) = COND regio( WHEN ls_adr-data-postal-datax-region = abap_true
                                 THEN ls_adr-data-postal-data-region ELSE ls_now-regio ).
    IF ( ls_adr-data-postal-datax-postl_cod1 = abap_true OR ls_adr-data-postal-datax-region = abap_true )
       AND ls_adr-data-postal-datax-country = abap_false AND ls_now-land IS NOT INITIAL.
      ls_adr-data-postal-data-country  = ls_now-land.
      ls_adr-data-postal-datax-country = abap_true.
    ENDIF.

    " ---- 4. telephone, mobile, e-mail: added, number 1 the standard one
    DATA(lv_ok_ph) = phones( EXPORTING is_row = is_row is_now = ls_now iv_kunnr = lv_kunnr iv_keep = lv_newadr
                             CHANGING  cs_adr = ls_adr ).
    DATA(lv_ok_ml) = mails( EXPORTING is_row = is_row is_now = ls_now iv_kunnr = lv_kunnr iv_keep = lv_newadr
                            CHANGING  cs_adr = ls_adr ).
    IF ls_adr-data-communication IS NOT INITIAL.
      lv_any = abap_true.
      APPEND `Telephone / mobile / e-mail` TO lt_chg.
    ENDIF.

    " ---- 5. the address goes to the partner's standard address
    IF ls_adr-data-postal-datax IS NOT INITIAL OR ls_adr-data-communication IS NOT INITIAL.
      IF lv_newadr = abap_true.
        " ---- no address to change: one is created. It needs its country.
        IF ls_adr-data-postal-datax-country = abap_false OR ls_adr-data-postal-data-country IS INITIAL.
          mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_struc = 'ADDRESS'
                       iv_text = |Business partner { lv_bp ALPHA = OUT } has no address (BUT020) and the customer has | &&
                                 |none of its own to take the country from - fill "Country / Region" (and the | &&
                                 |address) in this row, so that an address can be created| ).
        ELSE.
          ls_adr-task = gc_i.
          APPEND ls_adr TO ls_bp-central_data-address-addresses.
          lv_any = abap_true.
          mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'I' iv_struc = 'ADDRESS'
                       iv_text = |Business partner { lv_bp ALPHA = OUT } has no address: one is created with the data of this row| &&
                                 |{ COND string( WHEN lv_kept > 0
                                                 THEN |, with { lv_kept } field(s) the row leaves empty taken from | &&
                                                      |the customer's own address (KNA1)| ) }| ).
        ENDIF.
      ELSE.
        ls_adr-task               = gc_u.
        ls_adr-data_key-operation = gc_stdadr.
        ls_adr-data_key-guid      = ls_now-aguid.
        APPEND ls_adr TO ls_bp-central_data-address-addresses.
      ENDIF.
    ENDIF.

    " ---- 6. PAN - a field of the customer
    DATA(lv_pan_new) = to_upper( val( is_row = is_row iv_col = gc_c_pan ) ).
    DATA(lv_pan_old) = to_upper( VALUE string( ls_now-cells[ gc_c_pan ] OPTIONAL ) ).
    DATA(lv_pan)     = COND string( WHEN lv_pan_new IS NOT INITIAL THEN lv_pan_new ELSE lv_pan_old ).
    IF lv_pan_new = gc_clear.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'J_1IPANNO'
                   iv_text = |Permanent account number: { gc_clear } is not read here - this option does not empty a field| ).
    ELSEIF lv_pan_new IS NOT INITIAL AND lv_pan_new <> lv_pan_old.
      IF NOT matches( val = lv_pan_new pcre = `^[A-Z]{5}[0-9]{4}[A-Z]$` ).
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'J_1IPANNO'
                     iv_text = |Permanent account number "{ lv_pan_new }" is not a PAN - five letters, four digits, | &&
                               |one letter| ).
      ELSE.
        ASSIGN COMPONENT 'J_1IPANNO' OF STRUCTURE ls_cust-central_data-central-data TO FIELD-SYMBOL(<lv_pn>).
        IF sy-subrc <> 0.
          mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'J_1IPANNO'
                       iv_text = |Permanent account number: SAP's customer interface has no field J_1IPANNO in this system| ).
        ELSE.
          ASSIGN COMPONENT 'J_1IPANNO' OF STRUCTURE ls_cust-central_data-central-datax TO FIELD-SYMBOL(<lv_px>).
          IF sy-subrc <> 0.
            mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'J_1IPANNO'
                         iv_text = |Permanent account number: SAP's customer interface has no change flag for J_1IPANNO| ).
          ELSE.
            TRY.
                <lv_pn> = lv_pan_new.
                <lv_px> = abap_true.
                lv_pcust = abap_true.
                lv_any   = abap_true.
                APPEND VALUE string( lt_head[ gc_c_pan ] OPTIONAL ) TO lt_chg.
                mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'I' iv_fld = 'J_1IPANNO'
                             iv_text = |Permanent account number: "{ lv_pan_old }" -> "{ lv_pan_new }"| ).
              CATCH cx_sy_conversion_error.
                mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_fld = 'J_1IPANNO'
                             iv_text = |Permanent account number "{ lv_pan_new }" does not fit the field of SAP's interface| ).
            ENDTRY.
          ENDIF.
        ENDIF.
      ENDIF.
    ENDIF.

    " ---- 7. tax numbers - on the business partner, under the country's
    " category: <country>3 is tax number 3 (the GSTIN in India), <country>0
    " the VAT registration number.
    DATA lv_t TYPE i.
    CLEAR lv_t.
    DO 2 TIMES.
      lv_t = sy-index.
      DATA(lv_tcol)  = COND i( WHEN lv_t = 1 THEN gc_c_stcd3 ELSE gc_c_stceg ).
      DATA(lv_tfld)  = COND string( WHEN lv_t = 1 THEN `STCD3` ELSE `STCEG` ).
      DATA(lv_thd)   = VALUE string( lt_head[ lv_tcol ] OPTIONAL ).
      DATA(lv_tnew)  = to_upper( val( is_row = is_row iv_col = lv_tcol ) ).
      DATA(lv_tolds) = to_upper( VALUE string( ls_now-cells[ lv_tcol ] OPTIONAL ) ).
      IF lv_tnew IS INITIAL OR lv_tnew = lv_tolds.
        CONTINUE.
      ENDIF.
      IF lv_tnew = gc_clear.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = lv_tfld
                     iv_text = |{ lv_thd }: { gc_clear } is not read here - this option does not empty a field| ).
        CONTINUE.
      ENDIF.
      IF lv_land IS INITIAL.
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = lv_tfld
                     iv_text = |{ lv_thd } needs the customer's country - the tax number category is chosen by | &&
                               |country. Fill "Country / Region" in the same row| ).
        CONTINUE.
      ENDIF.
      " A GSTIN is checked before it is sent (India only).
      IF lv_t = 1 AND lv_land = 'IN'
         AND gstin_ok( iv_row = lv_row iv_kunnr = lv_kunnr iv_gstin = lv_tnew iv_pan = lv_pan
                       iv_land = lv_land iv_regio = lv_regio ) = abap_false.
        CONTINUE.
      ENDIF.
      DATA(lv_ttype) = CONV bptaxtype( |{ lv_land }{ COND string( WHEN lv_t = 1 THEN `3` ELSE `0` ) }| ).
      IF mo_cfg->tax_type_ok( lv_ttype ) = abap_false.
        DATA(lv_have_t) = mo_cfg->tax_types_of( lv_land ).
        mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E' iv_struc = 'TAXNUMBER' iv_fld = lv_tfld
                     iv_text = |{ lv_thd } "{ lv_tnew }": the business partner files it under tax number category | &&
                               |{ lv_ttype }, which does not exist. { lv_land } has: | &&
                               |{ COND string( WHEN lv_have_t IS INITIAL THEN `none` ELSE lv_have_t ) }| ).
        CONTINUE.
      ENDIF.
      DATA: lv_told   TYPE bptaxnum,
            lv_toldxl TYPE bptaxnumxl.
      CLEAR: lv_told, lv_toldxl.
      DATA(lv_thas) = mo_cfg->taxnum_of( EXPORTING iv_partner = lv_bp iv_type = lv_ttype
                                         IMPORTING ev_num = lv_told ev_numxl = lv_toldxl ).
      DATA ls_tx TYPE bus_ei_bupa_taxnumber.
      CLEAR ls_tx.
      ls_tx-task             = COND #( WHEN lv_thas = abap_true THEN gc_u ELSE gc_i ).
      ls_tx-data_key-taxtype = lv_ttype.
      " Up to 20 characters the number is TAXNUM; longer ones only fit
      " TAXNUMXL, which is where BP itself keeps them.
      IF strlen( lv_tnew ) > 20.
        ls_tx-data_key-taxnumxl  = lv_tnew.
      ELSE.
        ls_tx-data_key-taxnumber = lv_tnew.
      ENDIF.
      APPEND ls_tx TO ls_bp-central_data-taxnumber-taxnumbers.
      APPEND lv_thd TO lt_chg.
      lv_any = abap_true.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'I' iv_struc = 'TAXNUMBER' iv_fld = lv_tfld
                   iv_text = |{ lv_thd }: "{ lv_tolds }" -> "{ lv_tnew }" (category { lv_ttype })| ).
    ENDDO.

    " ---- 8. a row with a fault is not posted, in part or at all
    IF mo_log->has_error( lv_row ) = abap_true OR lv_ok_ph = abap_false OR lv_ok_ml = abap_false.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'E'
                   iv_text = 'Row not posted - correct the errors above and load it again' ).
      RETURN.
    ENDIF.
    IF lv_any = abap_false.
      mo_log->add( iv_row = lv_row iv_kunnr = lv_kunnr iv_type = 'W'
                   iv_text = 'Nothing to change - every filled cell of the row is what the customer has already' ).
      RETURN.
    ENDIF.

    " ---- 9. post
    DATA ls_cvis TYPE cvis_ei_extern.
    CLEAR ls_cvis.
    ls_cvis-partner = ls_bp.
    IF lv_pcust = abap_true.
      ls_cust-header-object_instance-kunnr = lv_kunnr.
      ls_cust-header-object_task           = gc_u.
      ls_cvis-customer = ls_cust.
    ENDIF.
    DATA(lv_ok) = mo_cvis->post( is_data = ls_cvis iv_row = lv_row iv_kunnr = lv_kunnr ).

    " ---- 10. what the customer holds now
    IF lv_ok = abap_true AND p_test = abap_false.
      first_of_kind( is_row = is_row iv_kunnr = lv_kunnr iv_bp = lv_bp ).
      verify( is_row = is_row iv_kunnr = lv_kunnr iv_bp = lv_bp it_chg = lt_chg ).
    ENDIF.
  ENDMETHOD.

  METHOD first_of_kind.
    DATA(ls_now) = now( iv_kunnr = iv_kunnr iv_partner = iv_bp ).
    IF ls_now-guid IS INITIAL OR ls_now-aguid IS INITIAL.
      RETURN.
    ENDIF.
    DATA: lv_kind  TYPE i,
          lv_found TYPE abap_bool,
          lv_hasdf TYPE abap_bool,
          ls_mine  TYPE ty_com,
          lt_have  TYPE tt_com,
          ls_cv    TYPE cvis_ei_extern,
          ls_adr   TYPE bus_ei_bupa_address,
          ls_ph    TYPE bus_ei_bupa_telephone,
          lv_r3now TYPE ad_flgmob.
    DO 2 TIMES.
      lv_kind = sy-index.                " 1 the landline, 2 the mobile
      CLEAR: lv_found, lv_hasdf, ls_mine, lt_have, ls_cv, ls_adr, ls_ph, lv_r3now.
      DATA(lv_mob)  = xsdbool( lv_kind = 2 ).
      DATA(lv_what) = COND string( WHEN lv_mob = abap_true THEN `Mobile no 1` ELSE `Telephone No 1` ).
      DATA(lv_num)  = val( is_row = is_row iv_col = COND i( WHEN lv_mob = abap_true THEN gc_c_mob1 ELSE gc_c_tel1 ) ).
      IF lv_num IS INITIAL.
        CONTINUE.
      ENDIF.
      IF lv_mob = abap_true.
        lt_have = ls_now-mob.
      ELSE.
        lt_have = ls_now-tel.
      ENDIF.
      LOOP AT lt_have INTO DATA(ls_c).
        " The default of its kind: R3_USER 3 for a mobile, 1 for a landline -
        " or, for a landline of an old record, the standard flag.
        IF ( lv_mob = abap_true AND ls_c-r3 = gc_mobile )
           OR ( lv_mob = abap_false AND ( ls_c-r3 = '1' OR ls_c-dflt = abap_true ) ).
          lv_hasdf = abap_true.
        ENDIF.
        IF lv_found = abap_false AND norm( ls_c-val ) = norm( lv_num ).
          ls_mine  = ls_c.
          lv_found = abap_true.
        ENDIF.
      ENDLOOP.
      IF lv_found = abap_false OR lv_hasdf = abap_true OR ls_mine-cons IS INITIAL.
        CONTINUE.                        " not there (VERIFY says so), or a default exists
      ENDIF.

      " ---- the entry is made the default of its kind: a change of the
      " entry itself, validated and posted like every change. Its outcome is
      " collected in a log of its own - a refusal does not undo the row.
      ls_cv-partner-header-object_task                  = gc_u.
      ls_cv-partner-header-object_instance-bpartnerguid = ls_now-guid.
      ls_adr-task               = gc_u.
      ls_adr-data_key-operation = gc_stdadr.
      ls_adr-data_key-guid      = ls_now-aguid.
      ls_ph-contact-task            = gc_u.
      ls_ph-contact-data-consnumber = ls_mine-cons.
      IF lv_mob = abap_true.
        ls_ph-contact-data-r_3_user = gc_mobile.
      ELSE.
        ls_ph-contact-data-r_3_user = '1'.
      ENDIF.
      ls_ph-contact-datax-r_3_user  = abap_true.
      APPEND ls_ph TO ls_adr-data-communication-phone-phone.
      APPEND ls_adr TO ls_cv-partner-central_data-address-addresses.
      DATA(lo_own)  = NEW lcl_log( ).
      DATA(lo_cvis) = NEW lcl_cvis( lo_own ).
      DATA(lv_done) = lo_cvis->post( is_data = ls_cv iv_row = is_row-row iv_kunnr = iv_kunnr ).
      " Read again: a change SAP accepts is not yet a flag SAP has set.
      IF lv_done = abap_true.
        SELECT SINGLE r3_user FROM adr2
          WHERE addrnumber = @ls_now-adrnr AND consnumber = @ls_mine-cons
          INTO @lv_r3now.
        IF sy-subrc <> 0.
          CLEAR lv_r3now.
        ENDIF.
      ENDIF.
      IF lv_done = abap_true AND ( ( lv_mob = abap_true AND lv_r3now = gc_mobile )
                                OR ( lv_mob = abap_false AND lv_r3now = '1' ) ).
        mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'I' iv_struc = 'ADDRESS' iv_fld = lv_what
                     iv_text = |{ lv_what } { lv_num }: made the default | &&
                               |{ COND string( WHEN lv_mob = abap_true THEN `mobile` ELSE `telephone` ) } number, | &&
                               |in a save of its own| ).
      ELSE.
        mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'W' iv_struc = 'ADDRESS' iv_fld = lv_what
                     iv_text = |{ lv_what } { lv_num } is on the address, but not as its default | &&
                               |{ COND string( WHEN lv_mob = abap_true THEN `mobile` ELSE `telephone` ) } number - | &&
                               |set it in BP. { COND string( WHEN lv_done = abap_true
                                                             THEN `SAP accepted the change and did not set it`
                                                             ELSE |SAP: { lo_own->errors_of( is_row-row ) }| ) }| ).
      ENDIF.
    ENDDO.
  ENDMETHOD.

  METHOD verify.
    DATA(ls_now)  = now( iv_kunnr = iv_kunnr iv_partner = iv_bp ).
    DATA(lt_head) = head( ).
    DATA lv_c TYPE i.
    CLEAR lv_c.
    " ---- the fields: the cell of the file against the cell SAP has now
    LOOP AT lt_head INTO DATA(lv_hd).
      lv_c = sy-tabix.
      IF lv_c < gc_c_name1 OR ( lv_c >= gc_c_tel1 AND lv_c < gc_c_stcd3 ).
        CONTINUE.
      ENDIF.
      IF NOT line_exists( it_chg[ table_line = lv_hd ] ).
        CONTINUE.
      ENDIF.
      DATA(lv_want) = to_upper( val( is_row = is_row iv_col = lv_c ) ).
      DATA(lv_have) = to_upper( VALUE string( ls_now-cells[ lv_c ] OPTIONAL ) ).
      IF lv_want <> lv_have.
        mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'W' iv_fld = lv_hd
                     iv_text = |{ lv_hd }: NOT taken over - SAP shows "{ lv_have }" after the save, the file has | &&
                               |"{ lv_want }". Check the customer in BP and the postprocessing desk (MDS_PPO2)| ).
      ENDIF.
    ENDLOOP.
    " ---- the numbers: each one of the row is on the address
    DATA lv_k TYPE i.
    CLEAR lv_k.
    DO 9 TIMES.
      lv_k = sy-index.
      lv_c = gc_c_tel1 + lv_k - 1.
      DATA(lv_num) = val( is_row = is_row iv_col = lv_c ).
      IF lv_num IS INITIAL.
        CONTINUE.
      ENDIF.
      DATA(lv_there) = abap_false.
      IF lv_k <= 6.
        LOOP AT ls_now-tel INTO DATA(ls_c).
          IF norm( ls_c-val ) = norm( lv_num ).
            lv_there = abap_true.
            EXIT.
          ENDIF.
        ENDLOOP.
        LOOP AT ls_now-mob INTO ls_c.
          IF norm( ls_c-val ) = norm( lv_num ).
            lv_there = abap_true.
            EXIT.
          ENDIF.
        ENDLOOP.
      ELSE.
        LOOP AT ls_now-mail INTO ls_c.
          IF to_upper( condense( ls_c-val ) ) = to_upper( lv_num ).
            lv_there = abap_true.
            EXIT.
          ENDIF.
        ENDLOOP.
      ENDIF.
      DATA(lv_nh) = VALUE string( lt_head[ lv_c ] OPTIONAL ).
      IF lv_there = abap_false.
        mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'W' iv_fld = lv_nh
                     iv_text = |{ lv_nh } { lv_num }: NOT taken over - it is not on the customer's address after the | &&
                               |save. Check the customer in BP and the postprocessing desk (MDS_PPO2)| ).
      ELSEIF lv_k = 1 OR lv_k = 4 OR lv_k = 7.
        " Number 1 is the one BP shows: it has to stand first of its kind.
        DATA(lv_1st) = VALUE string( ls_now-cells[ lv_c ] OPTIONAL ).
        IF ( lv_k = 7 AND to_upper( condense( lv_1st ) ) <> to_upper( lv_num ) )
           OR ( lv_k < 7 AND norm( lv_1st ) <> norm( lv_num ) ).
          mo_log->add( iv_row = is_row-row iv_kunnr = iv_kunnr iv_type = 'W' iv_fld = lv_nh
                       iv_text = |{ lv_nh } { lv_num } is on the address, but BP shows "{ lv_1st }" as the first of | &&
                                 |its kind - check the customer in BP| ).
        ENDIF.
      ENDIF.
    ENDDO.
  ENDMETHOD.

ENDCLASS.

CLASS lcl_main DEFINITION FINAL.
  PUBLIC SECTION.
    " The template the selection screen currently points at, empty when
    " the country and account group given are not covered.
    CLASS-METHODS chosen RETURNING VALUE(rv) TYPE char8.
    " The name the file and the sheet carry. LABEL reads the program's own
    " values, which is what PBO and PAI want; LABEL_SCREEN reads the screen,
    " which is what a value help wants.
    CLASS-METHODS label RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS label_screen RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS propose_file.
    " Fills the region dropdown. A listbox is filled once, before the screen
    " is shown, and the key it stores is the region - never a country key.
    CLASS-METHODS fill_regions.
    " The account groups of the region on the screen this moment.
    CLASS-METHODS f4_ktokd.
    " The region as it stands on the screen this moment.
    CLASS-METHODS screen_regn RETURNING VALUE(rv) TYPE char2.
    CLASS-METHODS screen_val IMPORTING iv_field  TYPE clike
                             RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS label_of IMPORTING iv_regn   TYPE clike
                                     iv_ktokd  TYPE clike
                           RETURNING VALUE(rv) TYPE string.
    CLASS-METHODS validate.
    CLASS-METHODS run.
  PRIVATE SECTION.
    CLASS-METHODS download.
    CLASS-METHODS upload.
    TYPES tt_hkey TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    " The other template whose columns the file carries better than the
    " chosen one's - the block file uploaded with "Customer extension"
    " chosen - or empty when the chosen one fits best.
    CLASS-METHODS other_fit IMPORTING it_head   TYPE string_table
                                      iv_tmpl   TYPE char8
                            RETURNING VALUE(rv) TYPE string.
    " How many of a template's headings the file's heading line carries.
    CLASS-METHODS fit IMPORTING it_keys   TYPE tt_hkey
                                iv_tmpl   TYPE char8
                      RETURNING VALUE(rv) TYPE i.
    CLASS-DATA mv_last TYPE string.
    " The file name last proposed for a download.
    CLASS-DATA mv_file TYPE ty_path.
    CLASS-METHODS write IMPORTING iv_x TYPE xstring.
    CLASS-METHODS show  IMPORTING it_msg TYPE tt_msg.
ENDCLASS.

CLASS lcl_main IMPLEMENTATION.

  METHOD other_fit.
    DATA lt_k TYPE tt_hkey.
    LOOP AT it_head INTO DATA(lv_h).
      DATA(lv_k) = lcl_util=>squash( lv_h ).
      IF lv_k IS NOT INITIAL.
        INSERT lv_k INTO TABLE lt_k.
      ENDIF.
    ENDLOOP.
    IF lt_k IS INITIAL.
      RETURN.
    ENDIF.

    TYPES: BEGIN OF ty_cand,
             tmpl TYPE char8,
             name TYPE string,
           END OF ty_cand.
    DATA lt_cand TYPE STANDARD TABLE OF ty_cand WITH EMPTY KEY.
    lt_cand = VALUE #( ( tmpl = gc_tmpl_blk  name = `Block / unblock` )
                       ( tmpl = gc_tmpl_extn name = `Customer extension` )
                       ( tmpl = gc_tmpl_cred name = `Credit limit` )
                       ( tmpl = gc_tmpl_gen  name = `General data change` ) ).
    IF p_regn IS NOT INITIAL AND p_ktokd IS NOT INITIAL.
      DATA(lv_crt) = lcl_tmpl=>resolve( iv_regn = p_regn iv_ktokd = p_ktokd ).
      IF lv_crt IS NOT INITIAL.
        APPEND VALUE #( tmpl = lv_crt name = |Customer creation, { p_ktokd }| ) TO lt_cand.
      ENDIF.
    ENDIF.

    DATA(lv_own) = fit( it_keys = lt_k iv_tmpl = iv_tmpl ).
    DATA lv_best TYPE i.
    LOOP AT lt_cand INTO DATA(ls_cand) WHERE tmpl <> iv_tmpl.
      DATA(lv_sc) = fit( it_keys = lt_k iv_tmpl = ls_cand-tmpl ).
      IF lv_sc > lv_own AND lv_sc > lv_best.
        lv_best = lv_sc.
        rv = ls_cand-name.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD fit.
    DATA lt_want TYPE string_table.
    IF iv_tmpl = gc_tmpl_cred.
      lt_want = lcl_credit=>want( ).
    ELSEIF iv_tmpl = gc_tmpl_gen.
      lt_want = lcl_gen=>want( ).
    ELSE.
      DATA(lo_eng) = NEW lcl_engine( iv_tmpl = iv_tmpl io_log = NEW lcl_log( ) ).
      lt_want = lo_eng->headings( ).
    ENDIF.
    LOOP AT lt_want INTO DATA(lv_w).
      IF line_exists( it_keys[ table_line = lv_w ] ).
        rv = rv + 1.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD chosen.
    CASE abap_true.
      WHEN p_ext. rv = gc_tmpl_extn.
      WHEN p_blk. rv = gc_tmpl_blk.
      WHEN p_crd. rv = gc_tmpl_cred.
      WHEN p_gen. rv = gc_tmpl_gen.
      WHEN OTHERS.
        rv = lcl_tmpl=>resolve( iv_regn = p_regn iv_ktokd = p_ktokd ).
    ENDCASE.
  ENDMETHOD.

  METHOD label_of.
    CASE abap_true.
      WHEN p_ext. rv = 'CUST_EXTN'.
      WHEN p_blk. rv = 'BLOCK_UNBLOCK'.
      WHEN p_crd. rv = 'CREDIT_LIMIT'.
      WHEN p_gen. rv = 'GENERAL_DATA'.
      WHEN OTHERS.
        " The file keeps the country in its name, which is what the MDM
        " team files it under. Europe's four countries share one template,
        " so the region stands in its own name there.
        DATA(lv_land) = lcl_tmpl=>land_of( CONV char2( iv_regn ) ).
        rv = |{ lv_land }_{ iv_ktokd }|.
        IF iv_regn = 'EU'.
          rv = |EUROPE_{ iv_ktokd }|.
        ENDIF.
        IF iv_regn IS INITIAL OR iv_ktokd IS INITIAL.
          rv = 'CUSTOMER'.
        ENDIF.
    ENDCASE.
  ENDMETHOD.

  METHOD label.
    rv = label_of( iv_regn = p_regn iv_ktokd = p_ktokd ).
  ENDMETHOD.

  METHOD label_screen.
    " The template radio buttons carry USER-COMMAND, so a click on one has
    " already been through PAI and the program holds the current choice. The
    " country and the account group are plain input fields with no round trip
    " of their own, so those two are read off the screen.
    rv = label_of( iv_regn = screen_regn( ) iv_ktokd = screen_val( 'P_KTOKD' ) ).
  ENDMETHOD.

  METHOD propose_file.
    " Keep the folder the user chose and swap the file name, so that
    " changing the country or the account group does not quietly leave
    " the previous template's name on the file.
    "
    " Not on an upload: there the file is the one the user picked, and
    " renaming it after the region would point the run at a file that
    " does not exist.
    IF p_up = abap_true.
      " The name this program proposed for a download is not a file anyone
      " picked to upload. Left in place it would be read the moment the user
      " pressed F8 - the sample just written, or nothing at all.
      IF p_file = mv_file.
        CLEAR: p_file, mv_file, mv_last.
      ENDIF.
      RETURN.
    ENDIF.
    DATA(lv_now) = label( ).
    IF lv_now = mv_last AND p_file IS NOT INITIAL.
      RETURN.
    ENDIF.
    mv_last = lv_now.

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
    p_file = |{ lv_dir }{ lv_now }.xlsx|.
    mv_file = p_file.
  ENDMETHOD.

  METHOD fill_regions.
    " The dropdown is filled once, before the screen is shown. Its key is the
    " region and its text carries the country in brackets, so the user picks
    " "Europe (GB/BE/ES/NL)" and never has to know that Dubai is AE.
    DATA lt_vrm TYPE vrm_values.
    LOOP AT lcl_tmpl=>regions( ) INTO DATA(ls_rg).
      APPEND VALUE vrm_value( key = ls_rg-regn text = ls_rg-text ) TO lt_vrm.
    ENDLOOP.
    CALL FUNCTION 'VRM_SET_VALUES'
      EXPORTING  id     = 'P_REGN'
                 values = lt_vrm
      EXCEPTIONS OTHERS = 1.
  ENDMETHOD.

  METHOD f4_ktokd.
    " Only the account groups the chosen region actually has. With the region
    " picked from a list there is one field left to fill, so the value comes
    " back the ordinary way and no second field has to be written behind it.
    DATA(lv_regn) = screen_regn( ).
    IF lv_regn IS INITIAL.
      MESSAGE 'Choose a region first' TYPE 'S' DISPLAY LIKE 'W'.
      RETURN.
    ENDIF.

    DATA(lt_grp) = lcl_tmpl=>groups( lv_regn ).
    IF lt_grp IS INITIAL.
      MESSAGE |No customer template exists for { lcl_tmpl=>region_text( lv_regn ) }|
              TYPE 'S' DISPLAY LIKE 'W'.
      RETURN.
    ENDIF.

    TYPES: BEGIN OF ty_f4,
             ktokd TYPE ktokd,
             txt30 TYPE text30,
             cols  TYPE char5,
           END OF ty_f4.
    DATA lt_f4 TYPE STANDARD TABLE OF ty_f4 WITH EMPTY KEY.

    " The whole (small) text table rather than FOR ALL ENTRIES: LT_GRP is a
    " table of a single field, and FOR ALL ENTRIES has no component to drive
    " itself from there.
    SELECT ktokd, txt30 FROM t077x
      WHERE spras = @sy-langu
      INTO TABLE @DATA(lt_txt).

    LOOP AT lt_grp INTO DATA(lv_k).
      DATA ls_f4 TYPE ty_f4.
      CLEAR ls_f4.
      ls_f4-ktokd = lv_k.
      READ TABLE lt_txt INTO DATA(ls_t) WITH KEY ktokd = lv_k.
      IF sy-subrc = 0.
        ls_f4-txt30 = ls_t-txt30.
      ENDIF.
      ls_f4-cols = lines( lcl_tmpl=>cols(
        lcl_tmpl=>resolve( iv_regn = lv_regn iv_ktokd = lv_k ) ) ).
      SHIFT ls_f4-cols LEFT DELETING LEADING '0'.
      APPEND ls_f4 TO lt_f4.
    ENDLOOP.
    SORT lt_f4 BY ktokd.

    " WINDOW_TITLE is a C field on this function module, and a classic
    " function module takes nothing else there - a string template builds a
    " STRING and the call dies with CALL_FUNCTION_CONFLICT_GEN_TYP before it
    " has done anything. The title is built into a character field first.
    DATA lv_title TYPE char70.
    lv_title = |Account groups for { lcl_tmpl=>region_text( lv_regn ) }|.

    CALL FUNCTION 'F4IF_INT_TABLE_VALUE_REQUEST'
      EXPORTING  retfield     = 'KTOKD'
                 dynpprog     = sy-repid
                 dynpnr       = sy-dynnr
                 dynprofield  = 'P_KTOKD'
                 window_title = lv_title
                 value_org    = 'S'
      TABLES     value_tab    = lt_f4
      EXCEPTIONS OTHERS       = 1.
  ENDMETHOD.

  METHOD screen_regn.
    rv = screen_val( 'P_REGN' ).
    IF rv IS INITIAL.
      rv = p_regn.
    ENDIF.
  ENDMETHOD.

  METHOD screen_val.
    " A value help runs before the screen has been handed to the program, so
    " the program variable still holds whatever the last round trip left in
    " it - nothing at all the first time the screen is used. The value has to
    " be read off the screen itself.
    DATA lt_dynp TYPE TABLE OF dynpread.
    DATA ls_dynp TYPE dynpread.
    ls_dynp-fieldname = iv_field.
    APPEND ls_dynp TO lt_dynp.
    CALL FUNCTION 'DYNP_VALUES_READ'
      EXPORTING  dyname             = sy-repid
                 dynumb             = sy-dynnr
                 translate_to_upper = abap_true
      TABLES     dynpfields         = lt_dynp
      EXCEPTIONS OTHERS             = 1.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    READ TABLE lt_dynp INTO ls_dynp INDEX 1.
    IF sy-subrc = 0.
      rv = condense( ls_dynp-fieldvalue ).
    ENDIF.
  ENDMETHOD.

  METHOD validate.
    IF p_crt = abap_true.
      IF p_regn IS INITIAL.
        MESSAGE 'Choose a region' TYPE 'E'.
      ENDIF.
      IF p_ktokd IS INITIAL.
        MESSAGE 'Give a customer account group' TYPE 'E'.
      ENDIF.
      " A region the workbook does not cover, and a region it does cover but
      " not with this account group, are two different messages - the user
      " should not have to guess which of the two is wrong.
      IF lcl_tmpl=>groups( p_regn ) IS INITIAL.
        MESSAGE |No customer template exists for { lcl_tmpl=>region_text( p_regn ) }|
                TYPE 'E'.
      ENDIF.
      IF lcl_tmpl=>resolve( iv_regn = p_regn iv_ktokd = p_ktokd ) IS INITIAL.
        MESSAGE |No customer template exists for { lcl_tmpl=>region_text( p_regn ) } | &&
                |with account group { p_ktokd }| TYPE 'E'.
      ENDIF.
    ENDIF.

    " Which customers go into the file is a download question only - an
    " upload takes whatever rows the file holds.
    IF p_down = abap_true.
      IF p_empty = abap_false AND s_bp[] IS INITIAL AND s_kunnr[] IS INITIAL.
        MESSAGE 'Give a business partner or a customer - or tick "Template only"' TYPE 'E'.
      ENDIF.
      IF p_max < 1.
        MESSAGE 'Rows at most must be 1 or more' TYPE 'E'.
      ENDIF.
    ENDIF.
    IF p_up = abap_true AND p_skip < 1.
      MESSAGE 'Heading rows to skip must be 1 or more' TYPE 'E'.
    ENDIF.
    IF p_file IS INITIAL.
      " MESSAGE takes a data object, not an expression.
      DATA(lv_nofile) = COND string( WHEN p_up = abap_true
                                     THEN `Pick the filled template to upload`
                                     ELSE `Give a file name` ).
      MESSAGE lv_nofile TYPE 'E'.
    ENDIF.
    " Only .xlsx can be read - CL_FDT_XL_SPREADSHEET reads the OpenXML
    " package and nothing else - and the end of the name is what says so.
    IF p_up = abap_true.
      DATA(lv_ext) = to_upper( CONV string( p_file ) ).
      IF lv_ext NP '*.XLSX'.
        MESSAGE 'Only .xlsx can be uploaded - open the file in Excel and save it as "Excel Workbook (*.xlsx)"'
                TYPE 'E'.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD write.
    DATA lt_bin TYPE solix_tab.
    DATA lv_len TYPE i.
    lv_len = xstrlen( iv_x ).
    lt_bin = cl_bcs_convert=>xstring_to_solix( iv_x ).

    IF p_pc = abap_true.
      DATA(lv_name) = CONV string( p_file ).
      cl_gui_frontend_services=>gui_download(
        EXPORTING bin_filesize = lv_len
                  filename     = lv_name
                  filetype     = 'BIN'
        CHANGING  data_tab     = lt_bin
        EXCEPTIONS OTHERS      = 1 ).
      IF sy-subrc <> 0.
        MESSAGE |The file could not be written to { p_file }| TYPE 'E'.
      ENDIF.
    ELSE.
      OPEN DATASET p_file FOR OUTPUT IN BINARY MODE.
      IF sy-subrc <> 0.
        MESSAGE |The file could not be opened on the server: { p_file }| TYPE 'E'.
      ENDIF.
      TRANSFER iv_x TO p_file.
      CLOSE DATASET p_file.
    ENDIF.
  ENDMETHOD.

  METHOD show.
    IF it_msg IS INITIAL.
      RETURN.
    ENDIF.
    DATA lt_msg TYPE tt_msg.
    lt_msg = it_msg.
    TRY.
        cl_salv_table=>factory( IMPORTING r_salv_table = DATA(lo_alv)
                                CHANGING  t_table      = lt_msg ).
        lo_alv->get_functions( )->set_all( abap_true ).
        lo_alv->get_columns( )->set_optimize( abap_true ).
        lo_alv->get_columns( )->get_column( 'OBJKEY' )->set_short_text( 'Customer' ).
        lo_alv->display( ).
      CATCH cx_salv_msg cx_salv_not_found.
        LOOP AT lt_msg INTO DATA(ls_m).
          WRITE: / ls_m-objkey, ls_m-message.
        ENDLOOP.
    ENDTRY.
  ENDMETHOD.

  METHOD run.
    IF p_up = abap_true.
      upload( ).
    ELSE.
      download( ).
    ENDIF.
  ENDMETHOD.

  METHOD upload.
    DATA(lv_tmpl) = chosen( ).
    IF lv_tmpl IS INITIAL.
      MESSAGE |No customer template exists for { lcl_tmpl=>region_text( p_regn ) } | &&
              |with account group { p_ktokd }| TYPE 'E'.
      RETURN.
    ENDIF.

    " The run's own authorisation. Downloading is a read; uploading changes
    " master data, and one transaction cannot ask S_TCODE two different
    " questions, so the program asks this one itself.
    AUTHORITY-CHECK OBJECT 'F_KNA1_BUK' ID 'BUKRS' DUMMY ID 'ACTVT' FIELD '02'.
    IF sy-subrc <> 0.
      MESSAGE 'No authorisation to change customer master data (F_KNA1_BUK)' TYPE 'E'.
      RETURN.
    ENDIF.

    DATA(lo_log) = NEW lcl_log( ).

    " The credit limit template has a reader and a poster of its own.
    IF lv_tmpl = gc_tmpl_cred.
      DATA lt_crow TYPE tt_row.
      DATA lt_chead TYPE string_table.
      DATA lv_ctab TYPE string.
      TRY.
          NEW lcl_excel( )->read(
            EXPORTING iv_file    = CONV string( p_file )
                      iv_from_pc = p_pc
                      iv_sheet   = label( )
                      iv_skip    = p_skip
                      it_want    = lcl_credit=>want( )
            IMPORTING et_head    = lt_chead
                      et_row     = lt_crow
                      ev_sheet   = lv_ctab ).
        CATCH lcx_dl INTO DATA(lx_cr).
          lo_log->add( iv_row = 0 iv_type = 'E' iv_text = lx_cr->get_text( ) ).
          lo_log->display( ).
          RETURN.
      ENDTRY.
      DATA(lv_cfit) = other_fit( it_head = lt_chead iv_tmpl = lv_tmpl ).
      IF lv_cfit IS NOT INITIAL.
        lo_log->add( iv_row = 0 iv_type = 'E'
                     iv_text = |This file has the columns of the { lv_cfit } template, not of the | &&
                               |Credit limit template chosen on the screen - choose { lv_cfit } and | &&
                               |upload again. Nothing was loaded| ).
        lo_log->display( ).
        RETURN.
      ENDIF.
      DATA(lo_cred) = NEW lcl_credit( lo_log ).
      lo_cred->run( it_head = lt_chead it_row = lt_crow ).
      DATA: lv_cok   TYPE i,
            lv_cerr  TYPE i,
            lv_cskip TYPE i.
      lo_log->counts( IMPORTING ev_ok = lv_cok ev_err = lv_cerr ev_skip = lv_cskip ).
      DATA(lv_csum) = |{ label( ) }: { lv_cok } row(s) processed, { lv_cerr } with errors| &&
                      COND string( WHEN lv_cskip > 0 THEN |, { lv_cskip } with nothing to change| ELSE `` ).
      MESSAGE lv_csum TYPE 'S'.
      lo_log->display( ).
      RETURN.
    ENDIF.

    " The general data change has a reader and a poster of its own too.
    IF lv_tmpl = gc_tmpl_gen.
      DATA lt_grow  TYPE tt_row.
      DATA lt_ghead TYPE string_table.
      DATA lv_gtab  TYPE string.
      TRY.
          NEW lcl_excel( )->read(
            EXPORTING iv_file    = CONV string( p_file )
                      iv_from_pc = p_pc
                      iv_sheet   = label( )
                      iv_skip    = p_skip
                      it_want    = lcl_gen=>want( )
            IMPORTING et_head    = lt_ghead
                      et_row     = lt_grow
                      ev_sheet   = lv_gtab ).
        CATCH lcx_dl INTO DATA(lx_gr).
          lo_log->add( iv_row = 0 iv_type = 'E' iv_text = lx_gr->get_text( ) ).
          lo_log->display( ).
          RETURN.
      ENDTRY.
      IF lt_grow IS INITIAL.
        lo_log->add( iv_row = 0 iv_type = 'E'
                     iv_text = |Tab "{ lv_gtab }" holds no data below its heading row| ).
        lo_log->display( ).
        RETURN.
      ENDIF.
      DATA(lv_gfit) = other_fit( it_head = lt_ghead iv_tmpl = lv_tmpl ).
      IF lv_gfit IS NOT INITIAL.
        lo_log->add( iv_row = 0 iv_type = 'E'
                     iv_text = |This file has the columns of the { lv_gfit } template, not of the | &&
                               |General data change template chosen on the screen - choose { lv_gfit } and | &&
                               |upload again. Nothing was loaded| ).
        lo_log->display( ).
        RETURN.
      ENDIF.
      DATA(lo_gen) = NEW lcl_gen( lo_log ).
      lo_gen->run( it_head = lt_ghead it_row = lt_grow ).
      DATA: lv_gok   TYPE i,
            lv_gerr  TYPE i,
            lv_gskip TYPE i.
      lo_log->counts( IMPORTING ev_ok = lv_gok ev_err = lv_gerr ev_skip = lv_gskip ).
      DATA(lv_gsum) = |{ label( ) }: { lines( lt_grow ) } row(s) read, { lv_gok } processed, | &&
                      |{ lv_gerr } with errors| &&
                      COND string( WHEN lv_gskip > 0 THEN |, { lv_gskip } with nothing to change| ELSE `` ).
      MESSAGE lv_gsum TYPE 'S'.
      lo_log->display( ).
      RETURN.
    ENDIF.

    DATA(lo_eng) = NEW lcl_engine( iv_tmpl = lv_tmpl io_log = lo_log ).

    DATA lt_row  TYPE tt_row.
    DATA lt_head TYPE string_table.
    DATA gv_tab  TYPE string.
    TRY.
        NEW lcl_excel( )->read(
          EXPORTING iv_file    = CONV string( p_file )
                    iv_from_pc = p_pc
                    iv_sheet   = label( )
                    iv_skip    = p_skip
                    it_want    = lo_eng->headings( )
                    it_hint    = lcl_tmpl=>region_hints( p_regn )
          IMPORTING et_head    = lt_head
                    et_row     = lt_row
                    ev_sheet   = gv_tab ).
      CATCH lcx_dl INTO DATA(lx_up).
        " The reason goes in the list, where it stays on screen. A message
        " here would be overwritten by whatever the end of the run says.
        lo_log->add( iv_row = 0 iv_type = 'E' iv_text = lx_up->get_text( ) ).
        lo_log->display( ).
        RETURN.
    ENDTRY.

    IF lt_row IS INITIAL.
      lo_log->add( iv_row = 0 iv_type = 'E'
                   iv_text = |Tab "{ gv_tab }" holds no data below its heading row| ).
      lo_log->display( ).
      RETURN.
    ENDIF.

    " The block / unblock file uploaded with "Customer extension" chosen
    " (CRS, November 2026): five headings matched, the other columns were
    " read by position, and the company code posting block "X" was taken
    " for the account group - "Account group X does not exist". A file
    " that is plainly another template's is not read at all.
    DATA(lv_fit) = other_fit( it_head = lt_head iv_tmpl = lv_tmpl ).
    IF lv_fit IS NOT INITIAL.
      lo_log->add( iv_row = 0 iv_type = 'E'
                   iv_text = |This file has the columns of the { lv_fit } template, not of the | &&
                             |{ label( ) } template chosen on the screen - choose { lv_fit } and | &&
                             |upload again. Nothing was loaded| ).
      lo_log->display( ).
      RETURN.
    ENDIF.

    lo_eng->bind_columns( lt_head ).
    lo_eng->run( lt_row ).

    DATA lv_ok   TYPE i.
    DATA lv_err  TYPE i.
    DATA lv_skip TYPE i.
    lo_log->counts( IMPORTING ev_ok = lv_ok ev_err = lv_err ev_skip = lv_skip ).
    " MESSAGE takes a data object, not an expression.
    DATA(lv_sum) = |{ label( ) }: { lines( lt_row ) } row(s) read, { lv_ok } processed, | &&
                   |{ lv_err } with errors| &&
                   COND string( WHEN lv_skip > 0 THEN |, { lv_skip } skipped| ELSE `` ).
    MESSAGE lv_sum TYPE 'S'.
    lo_log->display( ).
  ENDMETHOD.

  METHOD download.
    DATA(lv_tmpl) = chosen( ).
    IF lv_tmpl IS INITIAL.
      MESSAGE |No customer template exists for { lcl_tmpl=>region_text( p_regn ) } | &&
              |with account group { p_ktokd }| TYPE 'E'.
      RETURN.
    ENDIF.

    " The credit limit template is not a customer master layout.
    IF lv_tmpl = gc_tmpl_cred.
      DATA lt_crow TYPE tt_row.
      DATA lt_cmsg TYPE tt_msg.
      IF p_empty = abap_false.
        lcl_credit=>download( EXPORTING it_key = lcl_src=>keys( it_bp = s_bp[] it_kunnr = s_kunnr[] )
                              IMPORTING et_row = lt_crow et_msg = lt_cmsg ).
      ENDIF.
      DATA(lt_chead) = lcl_credit=>head( ).
      TRY.
          DATA(lv_cx) = lcl_xlsx=>build( iv_sheet = label( ) it_head = lt_chead it_row = lt_crow ).
          write( lv_cx ).
        CATCH lcx_dl INTO DATA(lx_c).
          DATA(lv_ct) = lx_c->get_text( ).
          MESSAGE lv_ct TYPE 'E'.
      ENDTRY.
      MESSAGE |{ label( ) }: { lines( lt_crow ) } data row(s) written to { p_file }| TYPE 'S'.
      show( lt_cmsg ).
      RETURN.
    ENDIF.

    " Nor is the general data change: its 28 columns are LCL_GEN's.
    IF lv_tmpl = gc_tmpl_gen.
      DATA lt_grow TYPE tt_row.
      DATA lt_gmsg TYPE tt_msg.
      IF p_empty = abap_false.
        lcl_gen=>download( EXPORTING it_key = lcl_src=>keys( it_bp = s_bp[] it_kunnr = s_kunnr[] )
                           IMPORTING et_row = lt_grow et_msg = lt_gmsg ).
      ENDIF.
      DATA(lt_ghead) = lcl_gen=>head( ).
      TRY.
          DATA(lv_gx) = lcl_xlsx=>build( iv_sheet = label( ) it_head = lt_ghead it_row = lt_grow ).
          write( lv_gx ).
        CATCH lcx_dl INTO DATA(lx_g).
          DATA(lv_gt) = lx_g->get_text( ).
          MESSAGE lv_gt TYPE 'E'.
      ENDTRY.
      MESSAGE |{ label( ) }: { lines( lt_ghead ) } column(s), { lines( lt_grow ) } data row(s) written to { p_file }|
              TYPE 'S'.
      show( lt_gmsg ).
      RETURN.
    ENDIF.

    DATA(lo_eng) = NEW lcl_eng( lv_tmpl ).

    DATA lt_row TYPE tt_row.
    IF p_empty = abap_false.
      lo_eng->run( ).
      lt_row = lo_eng->rows( ).
    ENDIF.

    DATA(lt_head) = lo_eng->head( ).

    TRY.
        DATA(lv_x) = lcl_xlsx=>build( iv_sheet = label( )
                                      it_head  = lt_head
                                      it_row   = lt_row ).
        write( lv_x ).
      CATCH lcx_dl INTO DATA(lx).
        DATA(lv_t) = lx->get_text( ).
        MESSAGE lv_t TYPE 'E'.
    ENDTRY.

    MESSAGE |{ label( ) }: { lines( lt_head ) } column(s), | &&
            |{ lines( lt_row ) } data row(s) written to { p_file }| TYPE 'S'.
    show( lo_eng->log( ) ).
  ENDMETHOD.

ENDCLASS.

*----------------------------------------------------------------------*
* Selection-screen events
*----------------------------------------------------------------------*
INITIALIZATION.
  " A listbox is filled before the screen is shown, not while it is on it.
  lcl_main=>fill_regions( ).
  lcl_main=>propose_file( ).

AT SELECTION-SCREEN OUTPUT.
  " The region and the account group only apply to the customer create
  " template; the extension and the block / unblock templates are the same
  " everywhere.
  LOOP AT SCREEN.
    IF screen-name = 'P_REGN' OR screen-name = 'P_KTOKD'.
      IF p_crt = abap_true.
        screen-input = 1.
      ELSE.
        screen-input = 0.
      ENDIF.
      MODIFY SCREEN.
    ENDIF.
    " Which customers to put in the file is a download question; how to
    " post what is read is an upload one. Each block is closed while the
    " other direction is chosen, so nobody fills in options that do nothing.
    CASE screen-name.
      WHEN 'S_BP-LOW' OR 'S_KUNNR-LOW' OR 'P_MAX' OR 'P_EMPTY'
        OR '%_S_BP_%_APP_%-VALU_PUSH' OR '%_S_KUNNR_%_APP_%-VALU_PUSH'.
        screen-input = COND #( WHEN p_down = abap_true THEN 1 ELSE 0 ).
        MODIFY SCREEN.
      WHEN 'P_TEST' OR 'P_STOP' OR 'P_BPGRP' OR 'P_SKIP'.
        screen-input = COND #( WHEN p_up = abap_true THEN 1 ELSE 0 ).
        MODIFY SCREEN.
    ENDCASE.
  ENDLOOP.
  " Show the file name that belongs to the template now selected. The
  " radio button group carries USER-COMMAND, so a click comes back here.
  lcl_main=>propose_file( ).

AT SELECTION-SCREEN ON VALUE-REQUEST FOR p_ktokd.
  lcl_main=>f4_ktokd( ).

AT SELECTION-SCREEN ON VALUE-REQUEST FOR p_file.
  DATA: lv_path TYPE string,
        lv_name TYPE string,
        lv_full TYPE string.
  " An upload reads a file that is already there, so it is picked, not
  " named. The mode is read off the screen: the radio button carries a
  " USER-COMMAND, so the program already holds the current choice.
  IF p_up = abap_true.
    DATA lt_ft TYPE filetable.
    DATA lv_rc TYPE i.
    DATA lv_ua TYPE i.
    cl_gui_frontend_services=>file_open_dialog(
      EXPORTING window_title = 'Select the filled template'
                file_filter  = |Excel workbook (*.xlsx)\|*.xlsx\||
      CHANGING  file_table   = lt_ft
                rc           = lv_rc
                user_action  = lv_ua
      EXCEPTIONS OTHERS      = 1 ).
    IF sy-subrc = 0 AND lv_ua = cl_gui_frontend_services=>action_ok AND lv_rc >= 1.
      DATA(lv_pick) = lt_ft[ 1 ]-filename.
      IF strlen( lv_pick ) > 255.
        MESSAGE 'That path is longer than 255 characters - move the file to a shorter path'
                TYPE 'S' DISPLAY LIKE 'E'.
      ELSE.
        p_file = lv_pick.
      ENDIF.
    ENDIF.
    RETURN.
  ENDIF.
  cl_gui_frontend_services=>file_save_dialog(
    EXPORTING window_title      = 'Save the template'
              default_extension = 'xlsx'
              default_file_name = |{ lcl_main=>label_screen( ) }.xlsx|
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
  " Runs before START-OF-SELECTION as well, so the file name is right even
  " when the user picks a template and presses F8 without a refresh.
  lcl_main=>propose_file( ).

  " A radio button click is only that refresh - the user has not asked for
  " anything yet, so there is nothing to complain about.
  CHECK sscrfields-ucomm <> 'RB' AND sscrfields-ucomm <> 'MD' AND sscrfields-ucomm <> 'RG'.
  lcl_main=>validate( ).

*----------------------------------------------------------------------*
* Main
*----------------------------------------------------------------------*
START-OF-SELECTION.
  lcl_main=>run( ).
