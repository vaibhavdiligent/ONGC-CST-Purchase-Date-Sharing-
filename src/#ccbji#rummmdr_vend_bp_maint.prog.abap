*&---------------------------------------------------------------------*
*& Report  /CCBJI/RUMMMDR_VEND_BP_MAINT
*&---------------------------------------------------------------------*
*& Title       : Supplier Master - Dynamic Download / Upload
*& Module      : MM                       Transaction : /CCBJI/RUMMMD_VENBP
*&
*& What it does
*&   One program for every change to, and every creation of, a
*&   supplier - in place of the LSMW objects that did this one layout at a
*&   time. The user chooses the fields, the program writes a file with
*&   exactly those fields, and reads the same file back:
*&
*&   Download  Row 1 holds the field names (TABLE-FIELD, e.g. KNVV-KDGRP),
*&             row 2 onwards the data. With no numbers given the file has
*&             the headings only; with numbers, one row per record holding
*&             what SAP has today. The fields the system needs are added
*&             to the user's choice automatically.
*&   Upload    Change: each row is compared with SAP and only the fields
*&             that differ are sent. Create: a business partner is created
*&             with the supplier role and the data in its rows.
*&
*&   What a file needs is added by the program: the number and the keys of
*&   every part chosen, ACTION for a repeating part and, for a creation,
*&   the fields a new supplier cannot be saved without. A creation file
*&   can be downloaded without choosing anything - it then holds exactly
*&   that minimum. A file of the user's own making is told every column it
*&   lacks and every heading the program does not know, in one list.
*&   A file in the layout of an old LSMW object - row 1 holding the LSMW
*&   field names - is read with the meaning that object gave each name
*&   (generated from the LSMW field catalogue); what cannot be read is
*&   refused with its reason.
*&
*&   Fields of the business partner that the supplier tables do not have
*&   are part of the same file: its general data (BUT000 - legal form,
*&   partner type, authorization group, the data of a person ...), its
*&   identification numbers (BUT0ID) and its roles (BUT100). They are read
*&   for the partner the supplier is linked to and written through the
*&   same API call.
*&
*&   New contact persons (09.12.2026): a file with the last name of a
*&   contact person (NAME1_01 or KNVK-NAME1; with it NAMEV_01, ABTNR_01,
*&   PAFKT_01) and no contact number creates each as a business partner
*&   of its own (person) and links it to the supplier's partner by the
*&   relationship "has contact person" (BUR001); SAP writes the contact
*&   person from that. A name the record has already is not created again.
*&
*&   Every value is checked before anything is posted: type, length,
*&   check table and fixed values from the ABAP Dictionary. Everything is
*&   written through the Business Partner API (CL_MD_BP_MAINTAIN) - no
*&   table is updated directly. A test run shows what would change.
*&
*& Safeguards - what go-lives of the same kind of upload taught (11.2026)
*&   - Bank details, a new record's telephone / e-mail and tax numbers go
*&     on the business partner; sent on the supplier alone SAP drops them.
*&   - The industry key follows the partner's standard industry (CVI
*&     "Assign Industries"); the program switches that, not only the key.
*&   - Validation leftovers and failed records are discarded through
*&     BAPI_TRANSACTION_ROLLBACK, and SAP's partner, customer and supplier
*&     buffers are emptied after every record - nothing of one record
*&     reaches the next.
*&   - After every save the record is read again: a value or an entry SAP
*&     did not take is shown in yellow instead of "Changed" (postprocessing
*&     desk MDS_PPO2, CVI dropping or deriving a field).
*&   - A new bank account is checked against the bank master first.
*&   - Codes and keys Excel shortened (8 for 0008, 1 for 01) are read as
*&     the system has them; an existing bank account that differs only by
*&     leading zeros is recognised.
*&   - Warnings of the API are shown, known messages with their cure.
*&   - A table that cannot be read is said with SAP's reason and stops the
*&     run; it is never taken for "the record does not exist". The numbers
*&     go to the database as a selection table of the number's own type
*&     (09.12.2026: an existing customer was reported as not existing,
*&     and the download left every field of the general, company code and
*&     purchasing data empty).
*&   - Nothing fails without a word: whatever could not be read, checked
*&     or reset (a check table, the number range of the BP grouping, the
*&     industry assignment, the buffers between two records) is shown once
*&     in the result list.
*&   - An amount stands in the file as the screen shows it, in its own
*&     currency: 10,000 JPY is 10000 in the file and 100.00 in the table
*&     and in SAP's interface. The currency is the one the field refers
*&     to (LFM1-WAERS, the company code's); its decimal places come from
*&     TCURX. An amount with more decimal places than its currency has is
*&     refused.
*&   - Download with a repeating part (withholding tax, dunning, partner
*&     functions): a company code / sales area / purchasing organisation
*&     without such an entry gets a row of its own, so its fields are in
*&     the file.
*&   - A person's telephone, fax and e-mail are read on the partner's own
*&     standard address - the address a change is sent to.
*&   - Template for new records (Create, no numbers given): the fields of
*&     several repeating parts may be chosen together - one bank account,
*&     one partner function, one contact person ... per row - next to
*&     company code and sales / purchasing data. Such a file has no ACTION
*&     column. A download of existing records keeps one repeating part
*&     per file (10.12.2026).
*&   - A code written without its leading zeros (1 for 01) is filled up
*&     also where the dictionary names no check table for the field: the
*&     value table of its domain is read (LFA1-DTAWS, the instruction
*&     key - T015W), and a check table with a second key the record does
*&     not give is read under any. Taken only when SAP does not have the
*&     value as written and has exactly one filled-up value. The country,
*&     region and language of the address are handed to the checks of
*&     the general data (10.12.2026, test T11: "Instruction key 1 does
*&     not exist").
*&   - Incoterms location: a file that gives INCO2 (the field of ECC and
*&     of the LSMW files) and nothing for INCO2_L sends the value as
*&     "Incoterms location 1" too - S/4HANA reads only that field ("Enter
*&     incoterm location 1", V2 860). The messages V2 860 and CVI_API 003
*&     (required entry field) come with what to do (10.12.2026).
*&   - An address field the business partner's address has no place for
*&     (ADRC-EXTENSION1 / -EXTENSION2) is not offered: SAP takes the
*&     address of a customer / supplier from its partner and dropped the
*&     value. A file that has such a column is told so before anything
*&     is posted. The address number (ADRNR) is not offered either - SAP
*&     assigns it. "Address is provided from the business partner"
*&     [CVI_EI 012], which came with every record, is no longer listed
*&     (11.12.2026).
*&   - ADRC-EXTENSION1 / -EXTENSION2 ("data line", "telebox") are offered
*&     again: the LSMW object BIG_XK01_VENGEN filled them. The business
*&     partner interface (BAPIBUS1006_ADDRESS) has no field for them, so
*&     they are the one thing not posted through CL_MD_BP_MAINTAIN: after
*&     the record is saved they are written to its address with SAP's
*&     address services (ADDR_GET / ADDR_UPDATE / ADDR_MEMORY_SAVE), which
*&     the address screen itself uses - no direct table update. The read
*&     after the save says when a value did not arrive (11.12.2026).
*&   - A sample for new records (Create, with numbers) may hold fields of
*&     several repeating parts too: it is written with the first entry of
*&     each part, one row per company code / organisation, and says so.
*&     Until 11.12.2026 it was refused with "Fields of one repeating part
*&     per file only", although the same choice without a number was
*&     written (Q4R, variant TEST1_CREAT_DO).
*&   - A download of existing records (Change) may hold fields of several
*&     repeating parts as well: it is written with one row per entry
*&     (bank account, partner function ...), the cells of the other parts
*&     empty in that row, and says so. The upload reads it as it is; such
*&     a file has no ACTION column when it has more than one repeating
*&     part - entries are changed or added, a deletion takes a file of
*&     that one part. Until 16.12.2026 it was refused with "Fields of one
*&     repeating part per file only" (M4R: all fields; bank details with
*&     partner functions).
*&   - The "data line" fields are taken out on CCBJI's decision of
*&     16.12.2026: ADRC-EXTENSION1 / -EXTENSION2, LFA1 / KNA1-DATLT and
*&     -TELTX. They are discontinued in S/4HANA - no field on the BP
*&     screens, no place in the business partner interface. Not offered;
*&     a saved choice loses them; a file with a value in such a column is
*&     refused with the reason (LCL_CAT=>RETIRED).
*&   - The selection screen shows the program version (GC_VERSION,
*&     17.12.2026): a screenshot then says which version of the program
*&     a system runs. CCBJI reported twice from M4R what the version of
*&     16.12.2026 no longer does - the system still ran the one before.
*&   - A supplier is given a further sales area / purchasing
*&     organisation by a change file that names the new one in its key
*&     columns and, in column COPY_FROM, the one to copy from (0801/Z1/Z0)
*&     - 22.12.2026. Its fields and its partner functions are taken from
*&     that one, as XD01 / XK01 "with reference" do; what the row gives
*&     itself stays; texts are not copied. The change download writes
*&     the column itself, as the last one, with the row's own sales area
*&     in it: the user overwrites the key columns with the new sales area
*&     and uploads the file. Sales office, sales group and delivering
*&     plant hang on organisational units (TVKBZ, TVBVK, TVKWZ): the
*&     download adds their three columns to such a file, and a copied one
*&     that is not assigned to the new sales area is said on the row with
*&     the column to give the new value in and what is assigned there
*&     (23.12.2026; M4R: "Office 2140 is not defined for sales area 0803
*&     Z1 Z0" [F2 712]). A copied partner function whose partner SAP
*&     does not take for the new sales area - a customer that is not
*&     created there [F2 672], a personnel number without master record
*&     [F2 653] - is left out with a line that names it, and the rest of
*&     the copy is posted (24.12.2026; M4R: customer 500000185, sales
*&     area 0803/Z1/Z0, refused as a whole for five ship-to customers and
*&     a personnel number of sales area 0801). A message longer than the
*&     128 characters an ALV grid cell shows goes on in the next line(s)
*&     of the result list instead of losing its end (24.12.2026, version
*&     24.12.2026/2). The download of such a file also writes the two
*&     columns of a partner function (function, partner number), empty,
*&     before COPY_FROM - for a partner the new sales area needs and the
*&     copy cannot bring. For a customer these are one pair of columns per
*&     mandatory partner function of its partner determination procedure
*&     (PARVW_nn the function, GPARN_nn the partner; TKUPA, TPAER), filled
*&     with what the sales area of the row has; a row that names partner
*&     functions for the new sales area decides them - none is copied then
*&     (version 24.12.2026/3: "an option in the template to add all the
*&     partners which are mandatory, SP SH PY BP and ZR"). CCBJI uploaded a file of
*&     customer and sales area only, to extend three customers, and was
*&     told "The file has key columns only" - that message now says how a
*&     sales area is added, and a new one a row gives no data for is
*&     refused with the same advice instead of being sent empty.
*&   - A required field the file gives no value for is said as the column
*&     of the file (22.12.2026): "Required field KNVV-KALKS (...) is not
*&     in the file - add the column and fill it", or "... is empty", and
*&     that the sales area / company code / purchasing organisation new
*&     for the record cannot be added without it. Which fields are
*&     required is SAP's answer (CVI_API 003, FSBP_GENERIC 008 - the field
*&     status of the account group), in a test run as in a posting.
*&     A new sales area or purchasing organisation the file gives no
*&     data for (and no COPY_FROM), or a new company code without its
*&     reconciliation account, is not posted - but SAP's check is asked
*&     (VALIDATE_SINGLE only) and the list names each field to add to the
*&     file (LCL_UL=>PROBE).
*&   - Customer: the driver's transportation planning point of SAP
*&     Direct Store Delivery (/DSD/RP_DRVTPLST-TPLST; LSMW object
*&     XD02_CCEJ_TPPT, column TPLST_01) is offered (14.12.2026). It is no
*&     part of the business partner interface: written after the save
*&     with DSD's own function /DSD/RP_CUST_SAVE_DEBI_DATA, as transaction
*&     XD02 saves it, and read again. The cell is the driver's planning
*&     point: a new value replaces the driver's planning points, #CLEAR
*&     removes them. Offered only where the system has the table.
*&   - Customer: the risk class of SAP Credit Management
*&     (UKMBP_CMS-RISK_CLASS; LSMW object UPD_RSK_CLS, column RISK_CLASS)
*&     is offered (14.12.2026). Not in the customer interface either:
*&     written after the save through the credit management classes
*&     (CL_UKM_FACADE / CL_UKM_BUSINESS_PARTNER, as transaction UKM_BP)
*&     and read again. Only for a partner that has credit management data
*&     already (role UKM000); a manual risk class is kept by SAP until it
*&     is changed again.
*&     The file of UPD_RSK_CLS names its records by business partner
*&     (column BP): read as the partner's customer where the file has no
*&     customer number; a partner without a customer, or with several,
*&     stops the file.
*&   - Japanese (15.12.2026; M4R, logged on in JA: "translation not
*&     maintained for the output fields and messages"). Until now only
*&     the selection screen and the headings of the list were Japanese
*&     (text elements). Now the part names, the row labels ("new (row
*&     2)") and every message of the list have a Japanese text, shown
*&     when the logon language is Japanese; every other language reads
*&     English as before. The texts are in tools/ccej/texts_ja.json and
*&     are put into the program when it is generated: a text stands as
*&     COND string( WHEN lcl_t=>ja ... THEN <Japanese> ELSE <English> ),
*&     the Japanese itself in class LCL_T as UTF-8 in hexadecimal - the
*&     source stays plain ASCII. The texts of SAP ("SAP: ...") come from
*&     SAP in the logon language. Japan: a bank account number is filled
*&     up to seven digits also where T005 gives a maximum length only.
*&   - Leading zeros (15.12.2026; M4R: "Bank key 1001 does not exist for
*&     country JP" for bank 0001001, account 0202108). Excel drops them
*&     from a cell that is not text. Now, for every field:
*&     . the workbook is written with every cell and column in the text
*&       format - what is typed into it keeps its zeros;
*&     . a code with a check table or fixed values is filled up from it
*&       (as before);
*&     . a new bank account: the bank key from the bank master (it has no
*&       check table in the dictionary), the account number to the exact
*&       length the country demands; a new postal code to the country's
*&       exact length; the bank control key of Japan to two digits;
*&     . in a change, a value that is SAP's value without its leading
*&       zeros is no change - it overwrote SAP's value before (postal
*&       code, telephone number, any field without a check table) - and
*&       an entry of the record whose key differs from the row's only by
*&       leading zeros is that entry, in every repeating part;
*&     . what was restored or read as SAP's is said in the list.
*&     A new value of a free field without any rule in SAP (telephone
*&     number, PO box, own fields) is taken as the file has it: only the
*&     text format of the file keeps its zeros.
*&   - Customer: the invoice summary data of Japan (IS-JP, table
*&     ISJPHIERARCHY: IS role, payer, recipient, number ranges, virtual
*&     account ... - BP, role FI Customer, company code, tab "Customer:
*&     Ctry-Spec. Enh."; LSMW objects UPD_BIL, UPD_INV_SUM_BIL,
*&     ASG_VIR_ACC) is offered with the company code data (14.12.2026).
*&     It is a table of its own, not in the customer structures: it goes
*&     through the route SAP's BP interface has for such tables
*&     (CL_MD_BP_MAINTAIN=>MAINTAIN_NON_CORE_VALUE, handed over in
*&     CVIS_EI_EXTERN-EXT_APPL_DATA - SAP Help "Central API (Inbound)",
*&     scenario A; signature read from the class in Q4R), in a call of
*&     its own after the record is saved, and is read again. SAP's own
*&     checks of the BP tab apply. The fields are named by table and
*&     field (ISJPHIERARCHY-INVSUMROLE); the LSMW names INVSUMROLE,
*&     INVSUMPAYER, MINRNR and VIRTACCTNR are read as them.
*&   - Customer and supplier: the last and first name of an existing
*&     contact person (KNVK-NAME1 / KNVK-NAMEV) are offered (14.12.2026).
*&     In S/4HANA they are the names of the contact's own business partner
*&     (a person, linked by CVI_CUST_CT_LINK / CVI_VEND_CT_LINK): written
*&     to that partner after the save, from which SAP writes KNVK. A row
*&     with a contact number changes that contact; rows without one create
*&     new contact persons as before - not both in one file.
*&   - Every column of the LSMW objects was traced again through the
*&     LSMW exports (11.12.2026). Two were not handled as the LSMW did:
*&     KUNNR of the supplier object BIG_XK01_VENGEN is LFA1-KUNNR
*&     ("Customer") - it was listed as a key and ignored; KTONR1 / KTONR2
*&     of the customer objects UPD_KNVP / UPD_KNVP_3 replace the partner
*&     of a partner function (old -> new) - they were refused as "several
*&     entries in one row". KTONR1 names the entry, KTONR2 is its new
*&     partner; a partner the record does not have is reported, never
*&     another entry overwritten.
*&   - A change of address, telephone, fax or e-mail goes to the business
*&     partner's standard address, keyed by its GUID (BUT020): SAP takes
*&     the address of a customer / supplier from its partner.
*&   - A value whose conversion exit cannot be called is refused with the
*&     reason, a number longer than its field as well; neither goes on
*&     changed without a word.
*&   - The selection screen refuses "Records at most" below 1 and a company
*&     code / organization without numbers; a selection that finds nothing
*&     and partners without a supplier are said.
*&
*& Clean core positioning (SAP S/4HANA 2025 / ABAP_CLOUD_READINESS)
*&   Classic ABAP, deliberately: CL_MD_BP_MAINTAIN is not released for
*&   ABAP Cloud and no released API maintains the customer and supplier
*&   parts of a business partner from a GUI mass upload. Reads of the
*&   master tables, the ABAP Dictionary (DDIF_TABL_GET, DD07L) and the text IDs
*&   (TTXID) are confined to LCL_CAT, LCL_CHK, LCL_CFG and LCL_DB.
*&
*& Generated - do not edit. Source: tools/ccej/bp_maint/*.abap,
*& generator tools/ccej/gen_bp_maint.py.
*&---------------------------------------------------------------------*
REPORT /ccbji/rummmdr_vend_bp_maint.

" C = customer program, V = supplier program. The two programs are one
" source; this constant is what tells them apart at runtime.
CONSTANTS gc_side TYPE c LENGTH 1 VALUE 'V'.

TABLES sscrfields.

" 255 is the widest a screen field goes; the file dialog returns a STRING
" and a shorter field would cut a long path short.
TYPES ty_path  TYPE c LENGTH 255.
" A field name in the file: TABLE-FIELD, e.g. KNVV-/CCEJ/KNVV_ZKZBLCREKBN.
TYPES ty_fname TYPE c LENGTH 60.
TYPES ty_dec   TYPE p LENGTH 15 DECIMALS 2.
TYPES ty_grp   TYPE c LENGTH 4.
TYPES ty_msgty TYPE c LENGTH 1.

TYPES: tt_cell TYPE string_table.
TYPES: BEGIN OF ty_row,
         row   TYPE i,
         cells TYPE tt_cell,
       END OF ty_row,
       tt_row TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY.

" One field the program can download and upload.
TYPES: BEGIN OF ty_fld,
         name     TYPE string,     " heading in the file: TABLE-FIELD
         grp      TYPE ty_grp,     " which part of the master record
         tab      TYPE tabname,    " table the current value is read from
         fld      TYPE fieldname,  " field in that table
         api      TYPE fieldname,  " component in the API structure
         key      TYPE abap_bool,  " key of its group
         must     TYPE abap_bool,  " always in the file (key / required)
         text     TYPE string,     " description
         rollname TYPE rollname,
         convexit TYPE convexit,
         inttype  TYPE inttype,
         leng     TYPE i,
         decimals TYPE i,
         lower    TYPE abap_bool,
         checktab TYPE tabname,
         domname  TYPE domname,
         valexi   TYPE abap_bool,
         bas      TYPE abap_bool,  " an address field the business partner
                                   " interface has no place for: written
                                   " through Business Address Services
                                   " after the save (ADRC-EXTENSION1)
         dsd      TYPE abap_bool,  " SAP Direct Store Delivery data of a
                                   " driver (/DSD/RP_DRVTPLST-TPLST): no part
                                   " of the business partner interface -
                                   " written after the save with DSD's own
                                   " save function (LCL_UL=>DSD_DIRECT)
         ukm      TYPE abap_bool,  " SAP Credit Management data of the
                                   " partner (UKMBP_CMS-RISK_CLASS): written
                                   " after the save through the credit
                                   " management classes (LCL_UL=>UKM_DIRECT)
         isj      TYPE abap_bool,  " Japan invoice summary data of a company
                                   " code (ISJPHIERARCHY): a table of its
                                   " own on the BP tab "Ctry-Spec. Enh." -
                                   " written after the save through the BP
                                   " interface's route for such tables
                                   " (LCL_UL=>ISJ_DIRECT)
         cpn      TYPE abap_bool,  " name of an existing contact person
                                   " (KNVK-NAME1 / NAMEV): the name of the
                                   " contact's own business partner, written
                                   " after the save (LCL_UL=>CPN_DIRECT)
         curtab   TYPE tabname,    " an amount only: the table and field of
         curfld   TYPE fieldname,  " the currency it is kept in (LFM1-WAERS)
         tdobj    TYPE tdobject,   " texts only
         tdid     TYPE tdid,       " texts only
         sub      TYPE fieldname,  " business partner general data only: the
                                   " part of the API's central data the field
                                   " sits in (BP_PERSON, BP_ORGANIZATION ...)
         qual     TYPE abap_bool,  " named by TABLE-FIELD only - its field name
                                   " alone means another field (ADR2-COUNTRY)
       END OF ty_fld,
       tt_fld TYPE STANDARD TABLE OF ty_fld WITH EMPTY KEY.

" One part of the master record: the general data, a company code, a sales
" area, the partner functions of a sales area and so on.
"   REP     the part repeats - one row in the file per entry, with ACTION
"   PARENT  the part it hangs under (a partner function under a sales area)
"   KEYS    its own key fields, blank-separated
"   API     the ABAP Dictionary structure the API takes its data in
TYPES: BEGIN OF ty_gdef,
         grp    TYPE ty_grp,
         tab    TYPE tabname,
         text   TYPE string,
         rep    TYPE abap_bool,
         parent TYPE ty_grp,
         keys   TYPE string,
         api    TYPE string,
         numfld TYPE fieldname,
       END OF ty_gdef,
       tt_gdef TYPE STANDARD TABLE OF ty_gdef WITH EMPTY KEY.

" One line of the result list.
TYPES: BEGIN OF ty_log,
         status TYPE icon_d,
         row    TYPE i,
         obj    TYPE string,
         part   TYPE string,
         field  TYPE string,
         old    TYPE string,
         new    TYPE string,
         type   TYPE ty_msgty,
         msg    TYPE string,
       END OF ty_log,
       tt_log TYPE STANDARD TABLE OF ty_log WITH EMPTY KEY.

" The version shown on the selection screen: the date of the last change
" to the program (see the notes in the header), with /2, /3 ... for a
" further change on that day. tools/ccej/audit_bp_lessons.py holds it to
" the newest date of those notes.
CONSTANTS gc_version TYPE string VALUE '24.12.2026/3'.

CONSTANTS:
  " An empty cell leaves the field as it is - in every file. A cell
  " holding GC_WIPE empties the field. GC_KEEP, the mark for "leave as it
  " is" of the versions before 08.12.2026 (when an empty cell cleared), is
  " still read as that.
  gc_keep   TYPE string VALUE '#',
  gc_wipe   TYPE string VALUE '#CLEAR',
  " Used by the reused helpers for "nothing in the cell".
  gc_clear  TYPE string VALUE '#BLANK#',
  " Column that says what to do with a repeating entry: I, U or D.
  gc_action TYPE string VALUE 'ACTION',
  " Column of a change file that names the sales area (VKORG/VTWEG/SPART)
  " or purchasing organisation the row's new one is copied from.
  gc_copy   TYPE string VALUE 'COPY_FROM',
  " In an entry's key: the row does not say which entry of the record it
  " means (see LCL_UL=>ROW_KEY, partner functions without their counter).
  gc_which  TYPE string VALUE '<?>',
  " The key of "no entry" - what LCL_DL=>FIRST_ENTRY hands back for a
  " repeating part the record has no entry of: no record has this key, so
  " the cells stay empty.
  gc_noentry TYPE string VALUE '<->',
  " SAP Direct Store Delivery: the transportation planning points a driver
  " (a customer) may be planned for - XD02, tab of DSD route planning.
  gc_dsdtab TYPE tabname VALUE '/DSD/RP_DRVTPLST',
  " IS-JP: the invoice summary data of a customer in a company code (BP,
  " role FI Customer, tab "Customer: Ctry-Spec. Enh.").
  gc_isjtab TYPE tabname VALUE 'ISJPHIERARCHY',
  " SAP Credit Management: the credit data of a business partner.
  gc_ukmtab TYPE tabname VALUE 'UKMBP_CMS',
  " In an entry's key: the row names a partner to be replaced (column
  " KTONR1 of the LSMW objects UPD_KNVP / UPD_KNVP_3) that the record does
  " not have in that partner function (see LCL_UL=>PART_ENTRY).
  gc_nopar  TYPE string VALUE '<!>',
  " The LSMW column of the partner to be replaced, and of the new one.
  gc_oldpar TYPE string VALUE 'KTONR1',
  gc_newpar TYPE string VALUE 'KTONR2',
  " The API's tasks.
  gc_ins    TYPE c LENGTH 1 VALUE 'I',
  gc_upd    TYPE c LENGTH 1 VALUE 'U',
  gc_del    TYPE c LENGTH 1 VALUE 'D',
  " A mobile number is a telephone entry with R_3_USER 3. It is not a flag:
  " anything but space, 1, 2 or 3 ends the transaction with a type X message.
  gc_mobile TYPE c LENGTH 1 VALUE '3',
  " Business partner category: organisation.
  gc_org    TYPE bu_type VALUE '2',
  " The operation that names the partner's standard address in a change.
  gc_stdadr TYPE c LENGTH 6 VALUE 'XXDFLT',
  " A contact person: a business partner of category person in the role
  " "contact person", linked by the relationship "has contact person"
  " without an end.
  gc_person  TYPE bu_type VALUE '1',
  gc_cprole  TYPE c LENGTH 6 VALUE 'BUP001',
  gc_cprel   TYPE c LENGTH 6 VALUE 'BUR001',
  gc_forever TYPE d VALUE '99991231'.

" Data objects the SELECT-OPTIONS are built over.
DATA: gv_num   TYPE lifnr,
      gv_bp    TYPE bu_partner,
      gv_bukrs TYPE bukrs,
      gv_org   TYPE ekorg,
      gv_fname TYPE ty_fname,
      gv_const TYPE ty_fname.

*----------------------------------------------------------------------*
* Selection screen
*----------------------------------------------------------------------*
SELECTION-SCREEN BEGIN OF BLOCK b0 WITH FRAME TITLE TEXT-001.
PARAMETERS: p_crt RADIOBUTTON GROUP g0 USER-COMMAND md,
            p_chg RADIOBUTTON GROUP g0 DEFAULT 'X'.
SELECTION-SCREEN END OF BLOCK b0.

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE TEXT-002.
PARAMETERS: p_down RADIOBUTTON GROUP g1 USER-COMMAND ac DEFAULT 'X',
            p_up   RADIOBUTTON GROUP g1.
SELECTION-SCREEN END OF BLOCK b1.

" The account group decides the number range and which fields a new record
" needs. Only creation asks for it.
SELECTION-SCREEN BEGIN OF BLOCK b2 WITH FRAME TITLE TEXT-003.
" Typed as table fields, not data elements: only a table field brings the
" value help (F4) of its check table along - typed with the data element the
" two fields had no F4 (CCBJI test, 01.12.2026).
PARAMETERS: p_ktogr TYPE lfa1-ktokk,
            p_bpgrp TYPE but000-bu_group.
SELECTION-SCREEN END OF BLOCK b2.

" The fields the user picked. S_FLD is not on the screen but it is part of
" it, so a variant saved with Goto > Variants keeps the choice and brings it
" back.
SELECTION-SCREEN BEGIN OF BLOCK b3 WITH FRAME TITLE TEXT-004.
SELECTION-SCREEN PUSHBUTTON /1(24) bt_fld USER-COMMAND fld.
SELECTION-SCREEN COMMENT 27(56) cm_fld.
SELECT-OPTIONS s_fld FOR gv_fname NO-DISPLAY.
PARAMETERS p_tlang TYPE spras DEFAULT sy-langu.
SELECTION-SCREEN END OF BLOCK b3.

" Which records a download fills the file with. Left empty, the file has
" the headings only.
SELECTION-SCREEN BEGIN OF BLOCK b4 WITH FRAME TITLE TEXT-005.
SELECT-OPTIONS: s_num   FOR gv_num,
                s_bp    FOR gv_bp,
                s_bukrs FOR gv_bukrs,
                s_org   FOR gv_org.
PARAMETERS:     p_max   TYPE i DEFAULT 1000.
SELECTION-SCREEN END OF BLOCK b4.

SELECTION-SCREEN BEGIN OF BLOCK b5 WITH FRAME TITLE TEXT-006.
PARAMETERS p_test AS CHECKBOX DEFAULT 'X'.
" One rule for every file, a downloaded one and one in the layout of an
" old LSMW object alike - no switch (CCBJI, 08.12.2026):
"   - an empty cell leaves the field as it is; #CLEAR empties it;
"   - a column with no value in any row is ignored;
"   - fields of several parts may stand in one row (bank details next to
"     company code data, as the XK01 / XD01 LSMW objects have them).
" What the LSMW recording held as a constant and the file therefore does
" not carry - the distribution channel, the division, the company code:
" one FIELD=VALUE per line (KNVV-VTWEG=10). Every row gets it as a column.
SELECT-OPTIONS s_const FOR gv_const NO INTERVALS LOWER CASE.
SELECTION-SCREEN END OF BLOCK b5.

" Not OBLIGATORY: a required field left empty stops every radio button click
" with "Fill in all required entry fields". It is checked on execution.
SELECTION-SCREEN BEGIN OF BLOCK b6 WITH FRAME TITLE TEXT-007.
PARAMETERS: p_file TYPE ty_path LOWER CASE,
            p_xlsx RADIOBUTTON GROUP g2 USER-COMMAND ft DEFAULT 'X',
            p_txt  RADIOBUTTON GROUP g2.
SELECTION-SCREEN END OF BLOCK b6.

" Which version of the program this is (LCL_APP=>INIT fills it).
SELECTION-SCREEN COMMENT /1(60) cm_ver.

*----------------------------------------------------------------------*
* LCL_T - the Japanese texts of the list, the part names and the messages
*   Generated from tools/ccej/texts_ja.json (gen_bp_maint.py). A text of
*   the program stands in the source in English; where it has a Japanese
*   text the source says COND string( WHEN lcl_t=>ja ... THEN <Japanese>
*   ELSE <English> ). The Japanese texts are kept here as UTF-8 in
*   hexadecimal, so the source is plain ASCII and can be copied by hand;
*   they are decoded once, and only when the logon language is Japanese.
*   A text that cannot be decoded switches the whole list to English -
*   never half and half.
*----------------------------------------------------------------------*
CLASS lcl_t DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-DATA ja TYPE abap_bool READ-ONLY.
    CLASS-METHODS class_constructor.
    "! The Japanese text number I.
    CLASS-METHODS j
      IMPORTING i         TYPE i
      RETURNING VALUE(rv) TYPE string.
  PRIVATE SECTION.
    CLASS-DATA mt TYPE string_table.
    CLASS-METHODS a
      IMPORTING h TYPE string.
    CLASS-METHODS load1.
    CLASS-METHODS load2.
    CLASS-METHODS load3.
    CLASS-METHODS load4.
    CLASS-METHODS load5.
ENDCLASS.

CLASS lcl_t IMPLEMENTATION.

  METHOD class_constructor.
    CLEAR mt.
    ja = xsdbool( sy-langu = 'J' ).
    IF ja = abap_false.
      RETURN.
    ENDIF.
    load1( ).
    load2( ).
    load3( ).
    load4( ).
    load5( ).
    IF lines( mt ) <> 674.
      ja = abap_false.
    ENDIF.
  ENDMETHOD.

  METHOD j.
    READ TABLE mt INTO rv INDEX i.
    IF sy-subrc <> 0.
      CLEAR rv.
    ENDIF.
  ENDMETHOD.

  METHOD a.
    DATA lv_x TYPE xstring.
    CLEAR lv_x.
    TRY.
        lv_x = h.
        APPEND cl_abap_conv_codepage=>create_in( codepage = `UTF-8` )->convert( lv_x ) TO mt.
      CATCH cx_root.
        " One text short: CLASS_CONSTRUCTOR counts them and stays with English.
        RETURN.
    ENDTRY.
  ENDMETHOD.

  METHOD load1.
    a( `E383AFE383BCE382AFE38396E38383E382AFE38292E382A8E383B3E382B3E383BCE38389E381A7E3818DE381BEE3819BE382933A20` ).
    a( `504320E3818BE3828920` ).
    a( `20E38292E8AAADE381BFE8BEBCE38281E381BEE3819BE38293` ).
    a( `20E38292E5A489E68F9BE381A7E3818DE381BEE3819BE38293` ).
    a( `E382B5E383BCE38390E4B88AE381AE20` ).
    a( `20E38292E9968BE38191E381BEE3819BE382933A20` ).
    a( `20E381AFE7A9BAE381A7E38199` ).
    a( `E382B7E383BCE383882022` ).
    a( `2220E38292E5A489E68F9BE381A7E3818DE381BEE3819BE38293` ).
    a( `E383AFE383BCE382AFE38396E38383E382AFE38292E8A7A3E69E90E381A7E3818DE381BEE3819BE382933A20` ).
    a( `20E381ABE383AFE383BCE382AFE382B7E383BCE38388E3818CE38182E3828AE381BEE3819BE38293` ).
    a( `E38193E381AEE383AFE383BCE382AFE38396E38383E382AFE381ABE381AF2022` ).
    a( `2220E381AEE58897E38292E68C81E381A4E382B7E383BCE38388E3818CE38182E3828AE381BEE3819BE38293E38082` ).
    a( `E8A68BE381A4E3818BE381A3E3819FE382B7E383BCE383883A20` ).
    a( `E4B880E888ACE38387E383BCE382BF` ).
    a( `E5908DE7A7B0E3818AE38288E381B3E4BD8FE68980` ).
    a( `E99BBBE8A9B1E383BB464158E383BBE99BBBE5AD90E383A1E383BCE383AB` ).
    a( `E38386E382ADE382B9E38388202D20E4B880E888AC` ).
    a( `E4BC9AE7A4BEE382B3E383BCE38389` ).
    a( `E38386E382ADE382B9E38388202D20E4BC9AE7A4BEE382B3E383BCE38389` ).
    a( `E8B2A9E5A3B2E382A8E383AAE382A2` ).
    a( `E38386E382ADE382B9E38388202D20E8B2A9E5A3B2E382A8E383AAE382A2` ).
    a( `E7A88EE58886E9A19E` ).
    a( `E58F96E5BC95E58588E6A99FE883BD` ).
    a( `E88DB7E6B8A1E3839DE382A4E383B3E38388` ).
    a( `E98A80E8A18CE8A9B3E7B4B0` ).
    a( `E58F96E5BC95E58588E68B85E5BD93E88085` ).
    a( `E79DA3E4BF83E38387E383BCE382BF` ).
    a( `E6BA90E6B389E5BEB4E58F8EE7A88E` ).
    a( `425020E4B880E888ACE38387E383BCE382BF` ).
    a( `425020E8AD98E588A5E795AAE58FB7` ).
    a( `425020E383ADE383BCE383AB` ).
    a( `E8B3BCE8B2B7E7B584E7B994` ).
    a( `E38386E382ADE382B9E38388202D20E8B3BCE8B2B7E7B584E7B994` ).
    a( `20E381AFE38193E381AEE38397E383ADE382B0E383A9E383A0E381A7E381AFE69BB4E696B0E5AFBEE8B1A1E5A496E381ABE381AAE3828AE381BEE38197E3819FE38082` ).
    a( `E697A7E4BD8FE68980E794BBE99DA2E381AEE3808CE38387E383BCE382BFE59B9EE7B79AE3808DE9A085E79BAEE381AF20532F3448414E4120E381A7E5BB83E6ADA2E38195E3828CE381A6E38184E381BEE38199202832303236` &&
       `2F31322F313620E381ABE5AFBEE8B1A1E5A49629E38082` ).
    a( `E58897E38292E5898AE999A4E38199E3828BE3818BE38081E7A9BAE381AEE381BEE381BEE381ABE38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AF2053415020E3818CE68EA1E795AAE38199E3828BE4BD8FE68980E795AAE58FB7E381A7E38199202D20E38395E382A1E382A4E383ABE3818BE38289E381AFE8A8ADE5AE9AE381A7E3818DE381BEE3819BE38293E38082` ).
    a( `E58897E38292E5898AE999A4E38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AFE38386E383BCE38396E383AB20` ).
    a( `20E381ABE38182E3828AE381BEE38199E3818CE3808141504920E6A78BE980A020` ).
    a( `20E381ABE381AFE38182E3828AE381BEE3819BE38293202D2053415020E381AFE38393E382B8E3838DE382B9E38391E383BCE38388E3838A20` ).
    a( `41504920E7B58CE794B1E381A7E38193E381AEE9A085E79BAEE38292E69BB4E696B0E381A7E3818DE381BEE3819BE38293E38082E382ABE382B9E382BFE383A0E9A085E79BAEE381AEE5A0B4E59088E381AFE38081E38193E381` &&
       `AEE6A78BE980A0E381A8` ).
    a( `E5A489E69BB4E38395E383A9E382B0E6A78BE980A0202844415441582920E381AEE4B8A1E696B9E381ABE8BFBDE58AA0E38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AF2041504920E6A78BE980A0E381ABE38182E3828AE381BEE38199E3818CE38081E5A489E69BB4E38395E383A9E382B0E3818C20` ).
    a( `5820E381ABE38182E3828AE381BEE3819BE38293202D2053415020E381AFE580A4E38292E784A1E8A696E38197E381BEE38199E38082` ).
    a( `E5A489E69BB4E38395E383A9E382B0E6A78BE980A0E381ABE38282E9A085E79BAEE38292E8BFBDE58AA0E38197E381A6E3818FE381A0E38195E381842028E38387E383BCE382BFE59E8B204241504955504441544529` ).
    a( `E58F96E5BC95E58588E795AAE58FB72028E5BE97E6848FE58588E38081E4BB95E585A5E58588E38081E5BE93E6A5ADE593A1E381BEE3819FE381AFE68B85E5BD93E8808529` ).
    a( `E58F96E5BC95E58588E795AAE58FB72028E4BB95E585A5E58588E38081E5BE93E6A5ADE593A1E381BEE3819FE381AFE68B85E5BD93E8808529` ).
    a( `E38389E383A9E382A4E38390E383BCE381AEE8BCB8E98081E8A888E794BBE3839DE382A4E383B3E3838820285341502044534429` ).
    a( `E7B7A0E38281E8AB8BE6B1822028E697A5E69CAC293A20` ).
    a( `E383AAE382B9E382AFE382AFE383A9E382B9202853415020E4B88EE4BFA1E7AEA1E7908629` ).
    a( `414452432D` ).
    a( `20E381AFE69BB4E696B0E381A7E3818DE381BEE3819BE382933A20E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AEE4BD8FE68980E381ABE381AFE38193E381AEE9A085E79BAEE3818C` ).
    a( `E381AAE3818FE38081532F3448414E4120E381A7E381AFE5BE97E6848FE58588202F20E4BB95E585A5E58588E381AEE4BD8FE68980E381AF` ).
    a( `E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE3818BE38289E58F96E5BE97E38195E3828CE381BEE38199E38082E58897E38292E5898AE999A4E38197E381A6E3818FE381A0E38195E38184` ).
    a( `E4BD8FE68980E383A1E383A22028E383ADE382B0E382AAE383B3E8A880E8AA9E29` ).
    a( `E690BAE5B8AFE99BBBE8A9B1E795AAE58FB7` ).
    a( `E99BBBE8A9B1E795AAE58FB7` ).
    a( `46415820E795AAE58FB7` ).
    a( `E99BBBE5AD90E383A1E383BCE383ABE382A2E38389E383ACE382B9` ).
    a( `E381AEE383A1E383A22028E383ADE382B0E382AAE383B3E8A880E8AA9E29` ).
    a( `E38386E382ADE382B9E3838820` ).
    a( `3A20` ).
    a( `E588972022` ).
    a( `2220E381AF204C534D5720E38395E382A1E382A4E383ABE381AE204F52544543204C454F20E9A085E79BAEE381A7E38199202D204C454F20E381AFE78FBEE59CA8E4BDBFE794A8E38195E3828CE381A6E3818AE38289E3819AE3` &&
       `8081` ).
    a( `E38193E381AEE38397E383ADE382B0E383A9E383A0E381A7E381AFE69BB4E696B0E38197E381BEE3819BE38293E38082E58897E38292E5898AE999A4E38197E381A6E3818FE381A0E38195E38184` ).
    a( `2220E381AF204C534D5720E38395E382A1E382A4E383ABE381AE2049532D4A5020E7B7A0E38281E8AB8BE6B182E38387E383BCE382BFE381A7E38199202D2053415020E381AE` ).
    a( `E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE382A4E383B3E382BFE38395E382A7E383BCE382B9E381ABE381AFE590ABE381BEE3828CE381BEE3819BE38293E38082E38193E381AEE38397E383ADE382B0E383A9` &&
       `E383A0E381A7E381AFE3819DE381AE204C534D5720E382AAE38396E382B8E382A7E382AFE38388E381AEE587A6E79086E381AFE381A7E3818DE381BEE3819BE382933A20E3819DE381AE` ).
    a( `E38395E382A1E382A4E383ABE381AFE38193E38193E381A7E382A2E38383E38397E383ADE383BCE38389E38197E381AAE38184E381A7E3818FE381A0E38195E38184` ).
    a( `2220E381AF204C534D5720E38395E382A1E382A4E383ABE381AEE383ADE383B3E382B0E38386E382ADE382B9E38388E381A7E38199E3818CE380814C534D5720E8A898E98CB2E381A7E381AFE38386E382ADE382B9E383882049` &&
       `4420E3818C` ).
    a( `E58886E3818BE3828AE381BEE3819BE38293202D20E58897E5908DE3829220544558542D3CE38386E383BCE38396E383AB3E2D3CE38386E382ADE382B9E383882049443E2028E4BE8B3A20544558542D4B4E56562D5A30303129` &&
       `20E381A8E38197E381A6E3818FE381A0E38195E38184E3808222E9A085E79BAEE981B8E68A9E2220E381ABE38386E382ADE382B9E38388E381AEE4B880E8A6A7E3818CE38182E3828AE381BEE38199` ).
    a( `2220E381AF204C534D5720E38395E382A1E382A4E383ABE381AEE8A487E695B0E381AE20` ).
    a( `20E58897E381AE203120E381A4E381A7E3819920283120E8A18CE381ABE8A487E695B0E382A8E383B3E38388E383AA29E38082` ).
    a( `E38193E381AEE38397E383ADE382B0E383A9E383A0E381AF203120E8A18CE381AB203120E382A8E383B3E38388E383AAE38292E587A6E79086E38197E381BEE381993A20E59084E382A8E383B3E38388E383AAE38292E588A5E3` &&
       `81AEE8A18CE381ABE58886E38191E38081414354494F4E20E38292E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `E38193E3828CE38289E381AEE9A085E79BAEE38292E981B8E68A9EE38197E381A6E38395E382A1E382A4E383ABE38292E38380E382A6E383B3E383ADE383BCE38389E38199E3828BE381A8E383ACE382A4E382A2E382A6E38388` &&
       `E38292E7A2BAE8AA8DE381A7E3818DE381BEE38199` ).
    a( `E4BB95E585A5E58588` ).
    a( `E5BE97E6848FE58588` ).
    a( `2220E381AF` ).
    a( `E381AEE382ADE383BCE381A7E3819920` ).
    a( `2D20E38193E381AE204C534D5720E382AAE38396E382B8E382A7E382AFE38388E381AF203120E381A4E381AEE38395E382A1E382A4E383ABE381A7E4B8A1E696B9E381AEE383ACE382B3E383BCE38389E38292E5A489E69BB4E3` &&
       `8197E381A6E38184E381BEE38197E3819FE38082` ).
    a( `E381AEE9A085E79BAEE381A7E381AFE381AAE38184E3819FE38281E38081E38193E38193E381A7E381AFE784A1E8A696E38195E3828CE381BEE38199E38082` ).
    a( `E38387E383BCE382BFE381AFE38081E38395E382A1E382A4E383ABE38292` ).
    a( `E38397E383ADE382B0E383A9E383A0E381A7E382A2E38383E38397E383ADE383BCE38389E38197E381A6E3818FE381A0E38195E38184` ).
    a( `2220E381AF204C534D5720E382AAE38396E382B8E382A7E382AFE38388E381ABE38288E3828A20` ).
    a( `20E38292E6848FE591B3E38197E381BEE38199202D20` ).
    a( `E8A9B2E5BD93E38199E3828BE9A085E79BAEE5908DE38292E58897E5908DE381ABE38197E381A6E3818FE381A0E38195E38184` ).
    a( `2220E381AF204C534D5720E38395E382A1E382A4E383ABE381A7E381AF20` ).
    a( `20E381A7E38199E3818CE38081E38193E381AEE38397E383ADE382B0E383A9E383A0E381A7E381AFE69BB4E696B0E38197E381BEE3819BE38293` ).
    a( `2220284C534D5720E38395E382A1E382A4E383AB2920E381ABE5AFBEE5BF9CE38199E3828B2053415020E9A085E79BAEE3818CE4B88DE6988EE381A7E381992028E8A898E98CB2E381AAE3819729202D20E58897E38292E5898A` &&
       `E999A4E38199E3828BE3818BE38081` ).
    a( `E9A085E79BAEE5908DE38292205441424C452D4649454C4420E5BDA2E5BC8FE381A7E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184` ).
    a( `4255543030302D` ).
    a( `20E381AF2041504920E381AEE382BBE383B3E38388E383A9E383ABE38387E383BCE382BFE381ABE38182E3828AE381BEE38199E3818CE38081E5A489E69BB4E38395E383A9E382B0E3818C` ).
    a( `2028504152544E45522D43454E5452414C5F444154412D434F4D4D4F4E2D44415441582920E381ABE38182E3828AE381BEE3819BE38293202D2053415020E381AFE580A4E38292E784A1E8A696E38197E381BEE38199E38082` ).
    a( `4255543030302D494E445F534543544F5220E381AFE38391E383BCE38388E3838AE381AEE6A899E6BA96E794A3E6A5ADE3818BE382892053415020E3818CE5B08EE587BAE38197E381BEE38199202D20` ).
    a( `E794A3E6A5ADE382B3E383BCE38389E381AEE588972028` ).
    a( `2D42525343482920E38292E4BDBFE794A8E38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `E38193E3828CE381ABE38288E3828AE38391E383BCE38388E3838AE381AEE6A899E6BA96E794A3E6A5ADE3818CE58887E3828AE69BBFE3828FE3828AE381BEE38199` ).
    a( `20E381AF2053415020E381AEE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE382A4E383B3E382BFE38395E382A7E383BCE382B9E381A7E69BB4E696B0E381A7E3818DE3828BE9A085E79BAEE381A7E381AFE38182` &&
       `E3828AE381BEE3819BE3829320` ).
    a( `28434C5F4D445F42505F4D41494E5441494E20E381AEE382BBE383B3E38388E383A9E383ABE38387E383BCE382BF29202D2053415020E3818CE887AAE58B95E8A8ADE5AE9AE38199E3828BE3818BE38081` ).
    a( `E38388E383A9E383B3E382B6E382AFE382B7E383A7E383B320425020E381A7E381AEE381BFE69BB4E696B0E38197E381BEE38199` ).
    a( `2220E381AF204C534D5720E38395E382A1E382A4E383ABE381A7E381AFE38387E383BCE382BFE38292E68C81E381A1E381BEE3819BE38293E381A7E38197E3819F2028E794BBE99DA2E588B6E5BEA129E38082E38193E38193E3` &&
       `81A7E381AF20` ).
    a( `2028` ).
    a( `2920E381A8E38197E381A6E689B1E3828FE3828CE38081E580A4E381AF2053415020E381A8E6AF94E8BC83E381AEE38186E38188E8BBA2E8A898E38195E3828CE381BEE38199202D20` ).
    a( `E6848FE59BB3E38197E381AAE38184E5A0B4E59088E381AFE58897E38292E5898AE999A4E38197E381A6E3818FE381A0E38195E38184` ).
    a( `2220E381AF20` ).
    a( `2920E381A8E38197E381A6E8AAADE381BFE8BEBCE381BEE3828CE381BEE38199202D204C534D5720E38395E382A1E382A4E383ABE381A7E381AEE6848FE591B3` ).
    a( `2220E381AFE8A487E695B0E381AEE38386E383BCE38396E383ABE381ABE38182E3828AE381BEE38199202D20E6ACA1E381AEE38184E3819AE3828CE3818BE381AEE5908DE5898DE381ABE38197E381A6E3818FE381A0E38195E3` &&
       `81843A20` ).
    a( `2220E381AFE38193E381AEE38397E383ADE382B0E383A9E383A0E3818CE8AA8DE8AD98E381A7E3818DE3828BE9A085E79BAEE381A7E381AFE38182E3828AE381BEE3819BE38293202D20E58897E5908DE38292205441424C452D` &&
       `4649454C4420E5BDA2E5BC8FE381ABE38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `22E38395E382A1E382A4E383ABE381AEE38380E382A6E383B3E383ADE383BCE383892220E381A7E587BAE58A9BE38197E3819FE38395E382A1E382A4E383ABE381A8E5908CE38198E5BDA2E5BC8FE381A7E381992028E4BE8B3A` &&
       `20` ).
    a( `29` ).
    a( `22` ).
    a( `2220E381AFE697A5E4BB98E381A7E381AFE38182E3828AE381BEE3819BE38293202D20595959592F4D4D2F444420E5BDA2E5BC8FE381A7E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184` ).
    a( `2220E381AFE69982E588BBE381A7E381AFE38182E3828AE381BEE3819BE38293202D2048483A4D4D20E5BDA2E5BC8FE381A7E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184` ).
    a( `2220E381AFE695B0E580A4E381A7E381AFE38182E3828AE381BEE3819BE38293` ).
    a( `2220E381ABE381AFE695B0E5AD97E381AEE381BFE585A5E58A9BE381A7E3818DE381BEE38199` ).
    a( `20E6A181E38292E8B685E38188E381A6E38184E381BEE38199` ).
    a( `20E381AEE6A181E695B02028` ).
    a( `20E69687E5AD972920E38292E8B685E38188E381A6E38184E381BEE38199` ).
    a( `20E381AEE69C89E58AB9E381AAE580A4E381A7E381AFE38182E3828AE381BEE3819BE38293` ).
    a( `2220E3829220` ).
    a( `20E794A8E381ABE5A489E68F9BE381A7E3818DE381BEE3819BE382932028E5A489E68F9B204578697420` ).
    a( `20E381ABE585A5E3828AE381BEE3819BE38293` ).
    a( `E38386E383BCE38396E383AB20` ).
    a( `20E38292E8AAADE381BFE8BEBCE38281E381BEE3819BE382932028` ).
    a( `29202D20` ).
    a( `20E381AEE382B3E383BCE38389E3818C` ).
    a( `E58588E9A0ADE381AEE382BCE383ADE381AAE38197E381A7E585A5E58A9BE38195E3828CE381A6E38184E381A6E38282E8A39CE5AE8CE38195E3828CE381BEE3819BE38293E38082E580A4E381AF` ).
    a( `E383ACE382B3E383BCE38389E381AEE8BBA2E8A898E69982E381AB2053415020E3818CE38381E382A7E38383E382AFE38197E381BEE38199` ).
    a( `20E381AEE38381E382A7E38383E382AFE38386E383BCE38396E383ABE38292E8AAADE381BFE8BEBCE38281E381BEE3819BE382932028444449465F5441424C5F474554E38081E383AAE382BFE383BCE383B3E382B3E383BCE383` &&
       `8920` ).
    a( `E580A4E381AFE383ACE382B3E383BCE38389E381AEE8BBA2E8A898E69982E381AB2053415020E3818CE38381E382A7E38383E382AFE38197E381BEE38199` ).
    a( `20E381AEE38381E382A7E38383E382AFE38386E383BCE38396E383ABE38292E8AAADE381BFE8BEBCE38281E381BEE3819BE382932028` ).
    a( `29202D20E580A4E381AF` ).
    a( `20E381ABE585A5E58A9BE381A7E3818DE381BEE3819BE38293202D20E585A5E58A9BE58FAFE883BDE381AAE580A43A20` ).
    a( `E38381E382A7E38383E382AFE38386E383BCE38396E383AB20` ).
    a( `20E381AEE580A4E381AFE8BBA2E8A898E5898DE381ABE38381E382A7E38383E382AFE38195E3828CE381BEE3819BE38293E38082E383ACE382B3E383BCE38389E381AEE8BBA2E8A898E69982E381AB2053415020E3818CE38381` &&
       `E382A7E38383E382AFE38197E381BEE38199` ).
    a( `20E381ABE585A5E58A9BE381A7E3818DE381BEE3819BE38293202D20` ).
    a( `20E381ABE5AD98E59CA8E38197E381BEE3819BE38293` ).
    a( `425020E382B0E383ABE383BCE38394E383B3E382B020` ).
    a( `20E381AEE795AAE58FB7E7AF84E59BB2E3829220544230303120E3818BE38289E8AAADE381BFE8BEBCE38281E381BEE3819BE3829320` ).
    a( `28` ).
    a( `29202D20E38395E382A1E382A4E383ABE381AEE795AAE58FB7E381AFE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AB` ).
    a( `E5BC95E3818DE7B699E3818CE3828CE381BEE3819BE38293E3808253415020E3818CE68EA1E795AAE38199E3828BE3818BE38081E795AAE58FB7E38292E8A681E6B182E38197E381BEE38199` ).
    a( `E794A3E6A5ADE382B3E383BCE38389E381A8E794A3E6A5ADE381AEE589B2E5BD932028` ).
    a( `2920E38292E8AAADE381BFE8BEBCE38281E381BEE3819BE3829320` ).
    a( `29202D20E38395E382A1E382A4E383ABE381AEE794A3E6A5ADE382B3E383BCE38389E381AFE38081E38391E383BCE38388E3838AE381AEE794A3E6A5ADE38292E8A8ADE5AE9AE3819BE3819AE381AB` ).
    a( `E3819DE381AEE381BEE381BEE98081E4BFA1E38195E3828CE381BEE38199` ).
    a( `2920E38292E8AAADE381BFE8BEBCE38281E381BEE3819BE382933A20` ).
    a( `2028E38389E383A9E382A4E38390E383BCE381AEE8A888E794BBE3839DE382A4E383B3E383882920E38292E8AAADE381BFE8BEBCE38281E381BEE3819BE382933A20` ).
    a( `2028E7B7A0E38281E8AB8BE6B182E38387E383BCE382BFE38081E697A5E69CAC2920E38292E8AAADE381BFE8BEBCE38281E381BEE3819BE382933A20` ).
  ENDMETHOD.

  METHOD load2.
    a( `E38386E382ADE382B9E383882028E382BFE38396E58CBAE58887E3828A2920282A2E747874297C2A2E7478747C` ).
    a( `457863656C20E38396E38383E382AF20282A2E786C7378297C2A2E786C73787C` ).
    a( `E38395E382A1E382A4E383ABE381AEE4BF9DE5AD98` ).
    a( `E38395E382A1E382A4E383AB20` ).
    a( `20E381ABE69BB8E3818DE8BEBCE38281E381BEE3819BE38293202D20457863656C20E381A7E9968BE38184E381A6E38184E381BEE3819BE38293E3818B3F` ).
    a( `E38395E382A1E382A4E383ABE3829220` ).
    a( `20E381A8E38197E381A6E8AAADE381BFE8BEBCE38281E381BEE3819BE382933A20` ).
    a( `E38395E382A1E382A4E383ABE381AEE69687E5AD97E382B3E383BCE38389E38292E8AA8DE8AD98E381A7E3818DE381BEE3819BE38293202D20` ).
    a( `22556E69636F646520E38386E382ADE382B9E383882220E381BEE3819FE381AF205554462D3820E381A7E4BF9DE5AD98E38197E381A6E3818FE381A0E38195E381842028` ).
    a( `E38386E382ADE382B9E38388E38395E382A1E382A4E383ABE38292E382A8E383B3E382B3E383BCE38389E381A7E3818DE381BEE3819BE382933A20` ).
    a( `28E382ADE383BC2920` ).
    a( `202D20E3818AE38288E381B320` ).
    a( `3120E38395E382A1E382A4E383ABE381ABE590ABE38281E38289E3828CE3828BE7B9B0E8BF94E38197E58CBAE58886E381AF203120E381A4E381A0E38191E381A7E38199202D20E38193E381AEE981B8E68A9EE381ABE381AF20` ).
    a( `20E3818CE590ABE381BEE3828CE381A6E38184E381BEE38199` ).
    a( `20E381AFE4B880E888ACE38387E383BCE382BF` ).
    a( `E3818AE38288E381B320` ).
    a( `20E381A8E381AEE381BFE7B584E381BFE59088E3828FE3819BE381A7E3818DE381BEE38199202D20` ).
    a( `20E38292E5898AE999A4E38197E381A6E3818FE381A0E38195E38184` ).
    a( `E981B8E68A9EE38195E3828CE3819F20` ).
    a( `20E9A085E79BAEE3818CE4B88DE6988EE381A7E381992028E69C80E5889D3A20` ).
    a( `E9A085E79BAEE38292E981B8E68A9EE38197E79BB4E38197E381A6E3818FE381A0E38195E38184E38082E38395E382A1E382A4E383ABE381AFE587BAE58A9BE38195E3828CE381A6E38184E381BEE3819BE38293` ).
    a( `E38395E382A1E382A4E383ABE381AFE587BAE58A9BE38195E3828CE381A6E38184E381BEE3819BE38293E38082` ).
    a( `20E3818AE38288E381B3E696B0E8A68FE383ACE382B3E383BCE38389E381ABE5BF85E8A681E381AAE9A085E79BAE` ).
    a( `20E9A085E79BAEE38292E887AAE58B95E8BFBDE58AA03A20E382ADE383BCE9A085E79BAE` ).
    a( `202D20E981B8E68A9EE38195E3828CE3819F20` ).
    a( `20E4BBB6E381AEE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381ABE381AF` ).
    a( `E3818CE381AAE3818FE38081` ).
    a( `E38395E382A1E382A4E383ABE381ABE590ABE381BEE3828CE381A6E38184E381BEE3819BE38293` ).
    a( `E981B8E68A9EE69DA1E4BBB6E381ABE8A9B2E5BD93E38199E3828B` ).
    a( `E3818CE38182E3828AE381BEE3819BE38293202D20` ).
    a( `20E381ABE587BAE58A9BE38197E3819FE38395E382A1E382A4E383ABE381AF` ).
    a( `E8A68BE587BAE38197E381AEE381BFE381A7E38199` ).
    a( `20E58897` ).
    a( `E381AEE38386E383B3E38397E383ACE383BCE38388E3829220` ).
    a( `20E381ABE587BAE58A9BE38197E381BEE38197E3819F` ).
    a( `20E8A18CE38081` ).
    a( `E38292E587BAE58A9BE38197E381BEE38197E3819F3A20` ).
    a( `202D20E382B5E383B3E38397E383AB3A20E59084E7B9B0E8BF94E38197E58CBAE58886E381AEE69C80E5889DE381AEE382A8E383B3E38388E383AA` ).
    a( `202D20E382A8E383B3E38388E383AAE38194E381A8E381AB203120E8A18C2028E98A80E8A18CE58FA3E5BAA7E38081E58F96E5BC95E58588E6A99FE883BD202E2E2E29E38082E3819DE381AEE8A18CE381A7E381AFE4BB96E381` &&
       `AEE58CBAE58886E381AEE382BBE383ABE381AFE7A9BAE381A7E38199` ).
    a( `E588972042502028` ).
    a( `2920E381AFE8AAADE381BFE8BEBCE381BFE381BEE3819BE382933A20E38395E382A1E382A4E383ABE381AF` ).
    a( `E795AAE58FB72028E5889720` ).
    a( `2920E381A7E383ACE382B3E383BCE38389E38292E68C87E5AE9AE38197E381A6E38184E381BEE38199` ).
    a( `E38193E381AEE8A18CE381ABE381AFE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE3818CE38182E3828AE381BEE3819BE382932028E5889720` ).
    a( `E383ACE382B3E383BCE38389E38292E789B9E5AE9AE381A7E3818DE381BEE3819BE38293` ).
    a( `2220E381AFE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE795AAE58FB7E381A7E381AFE38182E3828AE381BEE3819BE382932028313020E69687E5AD97E38292E8B685E38188E381A6E38184E381BEE3819929` ).
    a( `E38393E382B8E3838DE382B9E38391E383BCE38388E3838A20` ).
    a( `20E3818CE5AD98E59CA8E38197E381AAE38184E3818BE38081` ).
    a( `E3818CE38182E3828AE381BEE3819BE38293` ).
    a( `20E381ABE381AF` ).
    a( `E3818C20` ).
    a( `20E4BBB6E38182E3828AE381BEE38199202D20` ).
    a( `E4BBA3E3828FE3828AE381ABE5889720` ).
    a( `20E381A7` ).
    a( `E38292E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184` ).
    a( `2920E381AFE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE38292E68C87E5AE9AE38197E381A6E38184E381BEE381993A20E3819DE3828CE3819EE3828C` ).
    a( `E5AFBEE5BF9CE38199E3828B` ).
    a( `2920E381A8E38197E381A6E8AAADE381BFE8BEBCE381BFE381BEE38197E3819F` ).
    a( `E588972054584C494E455F303120E381A82054584C494E455F303220284C534D5720E382AAE38396E382B8E382A7E382AFE3838820584430325F4343454A5F5344382920E381AF203120E381A4E381AEE38386E382ADE382B9E3` &&
       `8388E381AE203120E8A18CE79BAEE381A8203220E8A18CE79BAEE381A7E381993A20` ).
    a( `E381BEE381A8E38281E381A6E9858DE8BB8AE68C87E7A4BA2028544558542D4B4E56562D5A3931302920E381A8E38197E381A6E8AAADE381BFE8BEBCE381BFE381BEE38197E3819F` ).
    a( `E38193E381AEE8A18CE381AFE68B85E5BD93E88085E795AAE58FB7E381AAE38197E381A7E58F96E5BC95E58588E68B85E5BD93E880852028` ).
    a( `2920E38292E68C87E5AE9AE38197E381A6E38184E381BEE38199E3818CE38081E38193E381AEE38395E382A1E382A4E383ABE381AF` ).
    a( `E58F96E5BC95E58588E68B85E5BD93E88085E38292E795AAE58FB72028E5889720` ).
    a( `2920E381A7E68C87E5AE9AE38197E381A6E38184E381BEE3819920` ).
    a( `2D20E696B0E8A68FE381AEE58F96E5BC95E58588E68B85E5BD93E88085E381ABE381AFE381BEE381A0E795AAE58FB7E3818CE38182E3828AE381BEE3819BE382933A20E696B0E8A68FE381AEE58F96E5BC95E58588E68B85E5BD` &&
       `93E88085E381AF` ).
    a( `E588A5E381AEE38395E382A1E382A4E383ABE381ABE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E38193E381AEE8A18CE381ABE381AFE58F96E5BC95E58588E68B85E5BD93E88085E381AEE38387E383BCE382BFE3818CE38182E3828AE381BEE38199E3818CE38081E5A793E3818CE38182E3828AE381BEE3819BE382932028E5` &&
       `889720` ).
    a( `29202D20E58F96E5BC95E58588E68B85E5BD93E88085E381AFE78BACE7AB8BE38197E3819FE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381A7E38182E3828AE38081` ).
    a( `E5A793E3818CE5BF85E8A681E381A7E38199` ).
    a( `E38395E382A1E382A4E383ABE381ABE696B0E8A68FE381AEE58F96E5BC95E58588E68B85E5BD93E88085E3818C20` ).
    a( `20E4BBB6E38182E3828AE381BEE381993A20E3819DE3828CE3819EE3828CE38393E382B8E3838DE382B9` ).
    a( `E38391E383BCE38388E3838A2028E5808BE4BABA2920E381A8E38197E381A6E799BBE98CB2E38195E3828CE38081E58F96E5BC95E58588E68B85E5BD93E88085E381A8E38197E381A6` ).
    a( `E381ABE383AAE383B3E382AFE38195E3828CE381BEE381992028E383ACE382B3E383BCE38389E69CACE4BD93E381AE` ).
    a( `E4BF9DE5AD98E5BE8C29` ).
    a( `E58F96E5BC95E58588E68B85E5BD93E8808520` ).
    a( `20E381AFE697A2E381ABE5AD98E59CA8E38197E381BEE381992028E68B85E5BD93E8808520` ).
    a( `E5868DE799BBE98CB2E38197E381BEE3819BE38293` ).
    a( `20E381AFE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381A8E38197E381A6E799BBE98CB2E38195E3828CE38081E383AAE383B3E382AFE38195E3828CE381BEE3819920` ).
    a( `28E38386E382B9E38388E5AE9FE8A18C29` ).
    a( `20E381AFE799BBE98CB2E38195E3828CE381BEE3819BE38293E381A7E38197E3819F202D20E383ACE382B3E383BCE38389E381ABE383AAE383B3E382AFE58588E381AE` ).
    a( `E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE3818CE38182E3828AE381BEE3819BE38293` ).
    a( `20E381AFE799BBE98CB2E38195E3828CE381BEE3819BE38293E381A7E38197E3819F202D204755494420E38292E7949FE68890E381A7E3818DE381BEE3819BE38293` ).
    a( `20E381AFE799BBE98CB2E38195E3828CE381BEE3819BE38293E381A7E38197E3819F202D2053415020E3818CE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE38292E68B92E590A6E38197E381BEE38197E3819FE3` &&
       `8082` ).
    a( `E79086E794B1E381AFE4B88AE8A898E38292E58F82E785A7E38197E381A6E3818FE381A0E38195E381842028225341503A2220E381A7E5A78BE381BEE3828BE8A18C29` ).
    a( `20E381AFE799BBE98CB2E38195E3828CE381BEE3819BE38293E381A7E38197E3819F202D20E4BF9DE5AD98E5BE8CE3808153415020E381ABE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE3818C` ).
    a( `E5AD98E59CA8E38197E381BEE3819BE38293` ).
    a( `2920E381AFE799BBE98CB2E38195E3828CE381BEE38197E3819FE3818CE3808153415020E381AE` ).
    a( `E382A4E383B3E382BFE38395E382A7E383BCE382B9E381A7E381AFE38193E38193E381A7E996A2E4BF82E38292E8A8ADE5AE9AE381A7E3818DE381BEE3819BE38293202D20425020E381A7E383AAE383B3E382AFE38197E381A6` &&
       `E3818FE381A0E38195E381842028E996A2E4BF8220` ).
    a( `22E58F96E5BC95E58588E68B85E5BD93E88085E38182E3828A2229` ).
    a( `20E381AE20` ).
    a( `20` ).
    a( `20E381AFE8A8ADE5AE9AE38195E3828CE381BEE3819BE38293E381A7E38197E3819F202D2053415020E381AE` ).
    a( `E382A4E383B3E382BFE38395E382A7E383BCE382B9E381A7E381AFE38193E38193E381A7E8A8ADE5AE9AE381A7E3818DE381BEE3819BE38293` ).
    a( `2920E381AFE799BBE98CB2E38195E3828CE381BEE38197E3819FE3818CE38081E58F96E5BC95E58588E68B85E5BD93E88085E381A8E38197E381A6` ).
    a( `E383AAE383B3E382AFE381A7E3818DE381BEE3819BE38293E381A7E38197E3819F202D20E79086E794B1E381AFE4B88AE8A898E38292E58F82E785A7E38082425020E381A7E383AAE383B3E382AFE38199E3828BE3818B2028E9` &&
       `96A2E4BF8220` ).
    a( `22E58F96E5BC95E58588E68B85E5BD93E88085E38182E3828A2229E38081E5898AE999A4E38197E381A6E3818FE381A0E38195E38184` ).
    a( `2920E381AFE799BBE98CB2E383BBE383AAE383B3E382AFE38195E3828CE381BEE38197E3819FE3818CE38081` ).
    a( `E381ABE3819DE381AEE5908DE5898DE381AEE58F96E5BC95E58588E68B85E5BD93E88085E3818CE38182E3828AE381BEE3819BE38293202D20425020E381AEE996A2E4BF82E381A8` ).
    a( `4D44535F50504F3220E38292E7A2BAE8AA8DE38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E38292E799BBE98CB2E38197E381BEE38197E3819F3A20E38393E382B8E3838DE382B9E38391E383BCE38388E3838A20` ).
    a( `E38081` ).
    a( `E68B85E5BD93E8808520` ).
    a( `20E381AEE799BBE98CB2E4B8ADE381ABE4BA88E69C9FE38197E381AAE38184E382A8E383A9E383BCE3818CE799BAE7949FE38197E381BEE38197E3819F3A20` ).
    a( `2D20E3819DE381AEE5908DE5898DE381AEE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE3818CE4BF9DE5AD98E38195E3828CE381A6E38184E381AAE38184E3818B20425020E381A7E7A2BAE8AA8DE38197E381A6` &&
       `E3818FE381A0E38195E38184` ).
    a( `E38395E382A1E382A4E383ABE381AFE58F96E5BC95E58588E38292E795AAE58FB7E4BB98E3818DE381AEE588972028475041524E5F3031202E2E2E2920E381A8E5889720` ).
    a( `2022` ).
    a( `2220E381AEE4B8A1E696B9E381A7E68C87E5AE9AE38197E381A6E38184E381BEE38199202D20E381A9E381A1E38289E3818BE4B880E696B9E381AEE383ACE382A4E382A2E382A6E38388E381ABE38197E381A6E3818FE381A0E3` &&
       `8195E38184` ).
    a( `E58F96E5BC95E5858820` ).
    a( `20E381ABE58F96E5BC95E58588E6A99FE883BDE3818CE38182E3828AE381BEE3819BE382933A20E588972050415256575F` ).
    a( `20E38292E585A5E58A9BE38199E3828BE3818BE38081` ).
    a( `E981B8E68A9EE794BBE99DA2E381A7E59BBAE5AE9AE580A4E381A8E38197E381A6E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184202850415256575F` ).
    a( `3D3CE6A99FE883BD3E2920` ).
    a( `2D204C534D5720E8A898E98CB2E381A7E381AFE6A99FE883BDE3818CE5AE9AE695B0E381A7E38197E3819F` ).
    a( `E795AAE58FB7E4BB98E3818DE381AEE588972028475041524E5F3031202E2E2E2920E381AEE58F96E5BC95E585883A20` ).
    a( `20E4BBB6E38292E8AAADE381BFE8BEBCE381BFE38081E3819DE3828CE3819EE3828C` ).
    a( `E5808BE588A5E381AEE382A8E383B3E38388E383AA2028` ).
    a( `2920E381A8E38197E381BEE38197E3819F` ).
    a( `E59BBAE5AE9AE580A42022` ).
    a( `2220E3818C204649454C443D56414C554520E5BDA2E5BC8FE381A7E381AFE38182E3828AE381BEE3819BE38293202D20E6ACA1E381AEE38288E38186E381ABE585A5E58A9BE38197E381A6E3818FE381A0E38195E381843A20` ).
    a( `20E381AFE38193E381AEE38397E383ADE382B0E383A9E383A0E3818CE8AA8DE8AD98E381A7E3818DE3828BE9A085E79BAEE381A7E381AFE38182E3828AE381BEE3819BE38293` ).
    a( `223A20` ).
    a( `202D20E9A085E79BAEE5908DE38292205441424C452D4649454C4420E5BDA2E5BC8FE381A7E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184` ).
    a( `223A20E38395E382A1E382A4E383ABE381ABE381AF20` ).
    a( `20E381AEE588972022` ).
    a( `2220E3818C` ).
    a( `E697A2E381ABE38182E3828AE381BEE38199202D20E59BBAE5AE9AE580A4E381BEE3819FE381AFE58897E38292E5898AE999A4E38197E381A6E3818FE381A0E38195E38184` ).
    a( `E981B8E68A9EE794BBE99DA2E381AEE59BBAE5AE9AE580A43A20E38199E381B9E381A6E381AEE8A18CE3829220` ).
    a( `203D20` ).
    a( `20E381A8E38197E381A6E8AAADE381BFE8BEBCE381BFE381BEE38199` ).
    a( `E5889720` ).
    a( `20E381ABE38387E383BCE382BFE3818CE38182E3828AE381BEE38199E3818CE380813120E8A18CE79BAEE381ABE9A085E79BAEE5908DE3818CE38182E3828AE381BEE3819BE38293` ).
    a( `2220E381AFE381A9E381AEE8A18CE381ABE38282E580A4E3818CE38182E3828AE381BEE3819BE38293202D20E784A1E8A696E38195E3828CE381BEE38199` ).
    a( `2220E381AFE7BDAEE68F9BE5AFBEE8B1A1E381AEE58F96E5BC95E58588E381A8E38197E381A6` ).
    a( `E8AAADE381BFE8BEBCE381BEE3828CE381BEE381993A20E38193E381AEE58F96E5BC95E58588E38292E68C81E381A4E58F96E5BC95E58588E6A99FE883BDE381AEE382A8E383B3E38388E383AAE381ABE38081` ).
    a( `2920E381AEE58F96E5BC95E58588E3818CE8A8ADE5AE9AE38195E3828CE381BEE38199202D204C534D5720E382AAE38396E382B8E382A7E382AFE38388E381A8E5908CE38198E58B95E4BD9CE381A7E38199` ).
    a( `2220E381AF204C534D5720E8A898E98CB2E381AEE794BBE99DA2E588B6E5BEA1E58897E381A7E38081` ).
    a( `53415020E381ABE38387E383BCE382BFE38292E6B8A1E38197E381A6E38184E381BEE3819BE38293E381A7E38197E3819F202D20E784A1E8A696E38195E3828CE381BEE38199` ).
    a( `20E3818CE38395E382A1E382A4E383ABE381AB203220E59B9EE38182E3828AE381BEE38199202D20E5889720` ).
    a( `E381A820` ).
    a( `2920E381A8E38197E381A6E8AAADE381BFE8BEBCE381BEE3828CE381BEE38199202D20` ).
    a( `20E381AEE38186E381A1E38081` ).
    a( `4C534D5720E38395E382A1E382A4E383ABE3818CE6848FE591B3E38197E381A6E38184E3819FE9A085E79BAEE381A7E38199` ).
    a( `E38193E381AEE38395E382A1E382A4E383ABE381AEE382ADE383BCE58897E381A8E4BB96E381AEE9A085E79BAEE381ABE59088E38186E9A085E79BAEE381A7E38199` ).
    a( `E38082E588A5E381AEE9A085E79BAEE381AEE5A0B4E59088E381AFE38081` ).
    a( `E58897E5908DE38292205441424C452D4649454C4420E5BDA2E5BC8FE381A7E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E5A489E69BB4E381ABE381AFE795AAE58FB7E381AEE5889720` ).
    a( `20E3818CE5BF85E8A681E381A7E38199` ).
    a( `414354494F4E20E58897E381AFE7B9B0E8BF94E38197E58CBAE58886E3818C203120E381A4E381AEE38395E382A1E382A4E383ABE381A7E4BDBFE794A8E38197E381BEE38199202D20E38193E381AEE38395E382A1E382A4E383` &&
       `ABE381ABE381AF20` ).
    a( `20E3818CE38182E3828AE381BEE38199E38082414354494F4E20E38292E5898AE999A4E38199E3828BE3818B2028E382A8E383B3E38388E383AAE381AFE696B0E8A68FE381AAE38289E8BFBDE58AA0E38081` ).
    a( `E697A2E5AD98E381AAE38289E5A489E69BB4E38195E3828CE381BEE3819929E38081E38395E382A1E382A4E383ABE38292E58886E589B2E38197E381A6E3818FE381A0E38195E38184` ).
  ENDMETHOD.

  METHOD load3.
    a( `E381AFE381A9E381AEE8A18CE381ABE38282E580A4E3818CE38182E3828AE381BEE3819BE38293` ).
    a( `E383ACE382B3E383BCE38389E381AEE789B9E5AE9AE381ABE5BF85E8A681E381A7E38199` ).
    a( `E696B0E8A68FE383ACE382B3E383BCE38389E381ABE5BF85E8A681E381A7E38199` ).
    a( `2920` ).
    a( `202D20` ).
    a( `E696B0E8A68FE799BBE98CB2` ).
    a( `E5A489E69BB4` ).
    a( `E38193E381AEE38395E382A1E382A4E383ABE381AFE3819DE381AEE381BEE381BEE381A7E381AF` ).
    a( `E381ABE4BDBFE794A8E381A7E3818DE381BEE3819BE38293202D20` ).
    a( `20E58897E3818CE4B88DE8B6B3E38197E381A6E38184E381BEE381993A20` ).
    a( `E38082E38395E382A1E382A4E383ABE381AE203120E8A18CE79BAEE381ABE8BFBDE58AA0E38199E3828BE3818BE38081` ).
    a( `E585A8E8A18CE585B1E9809AE381AEE580A4E38292E981B8E68A9EE794BBE99DA2E381AE2022E59BBAE5AE9AE580A42220E381ABE68C87E5AE9AE38199E3828BE3818B20284649454C443D56414C5545E38081` ).
    a( `4C534D5720E8A898E98CB2E381A7E381AEE5AE9AE695B0E381A8E5908CE6A79829E3808122E38395E382A1E382A4E383ABE381AEE38380E382A6E383B3E383ADE383BCE383892220E381A7E587BAE58A9BE38197E3819FE38395` &&
       `E382A1E382A4E383ABE38292E4BDBFE794A8E38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AFE5A489E69BB4E5B082E794A8E381A7E38199202D20E38193E381AEE58897E38292E5898AE999A4E38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `E383ACE382B3E383BCE38389E381ABE697A2E381ABE38182E3828B` ).
    a( `E38292E696B0E38197E38184E38282E381AEE381B8E382B3E38394E383BCE38199E3828BE3819FE38281E381AEE58897E381A7E38199` ).
    a( `20E38292E4BDBFE38186E381ABE381AFE38081E696B0E38197E38184` ).
    a( `E381AEE382ADE383BCE5889720` ).
    a( `E38395E382A1E382A4E383ABE381ABE382ADE383BCE58897E38197E3818BE38182E3828AE381BEE3819BE38293202D20E5A489E69BB4E38199E3828BE58685E5AEB9E3818CE38182E3828AE381BEE3819BE38293E38082` ).
    a( `E5A489E69BB4E38199E3828BE9A085E79BAEE381AEE58897E38292E8BFBDE58AA0E38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `E383ACE382B3E383BCE38389E381AB` ).
    a( `E38292E8BFBDE58AA0E38199E3828BE5A0B4E590883A20E382ADE383BCE58897E381ABE696B0E38197E38184E38282E381AEE38292E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `E3819DE381AEE38186E38188E381A7E38081E382B3E38394E383BCE58583E38292E68C87E5AE9AE38199E3828BE5889720` ).
    a( `20E38292E8BFBDE58AA0E38199E3828BE3818BE38081E3819DE381AEE9A085E79BAEE381AEE58897E38292E8BFBDE58AA0E38197E381A6E3818FE381A0E38195E38184` ).
    a( `414354494F4E20E58897E381AFE7B9B0E8BF94E38197E58CBAE58886E381A7E381AEE381BFE4BDBFE794A8E38197E381BEE38199202D20E784A1E8A696E38195E3828CE381BEE38199` ).
    a( `E58588E9A0ADE381AEE382BCE383ADE38292E8A39CE5AE8C3A20E38395E382A1E382A4E383ABE381AEE98A80E8A18CE382B3E383BCE3838920` ).
    a( `202F20E58FA3E5BAA720` ).
    a( `20E38292` ).
    a( `202F20` ).
    a( `20E381A8E38197E381A6E8AAADE381BFE8BEBCE381BFE381BEE38197E3819F` ).
    a( `202D20E98A80E8A18C20` ).
    a( `20E381AF` ).
    a( `E59BBD20` ).
    a( `20E381AEE98A80E8A18CE3839EE382B9E382BFE381ABE5AD98E59CA8E38199E3828BE98A80E8A18CE381A7E38199` ).
    a( `202D20E59BBD20` ).
    a( `20E381AEE58FA3E5BAA7E795AAE58FB7E381AF20` ).
    a( `20E6A181E381A7E38199` ).
    a( `E38082E382BCE383ADE38292E4BF9DE68C81E38199E3828BE381ABE381AF20457863656C20E381A7E58897E38292E69687E5AD97E58897E5BDA2E5BC8FE381ABE38197E381A6E3818FE381A0E38195E38184` ).
    a( `202D20E38193E3828CE381AF` ).
    a( `E381AEE795AAE58FB7E381A7E381993A20` ).
    a( `E38397E383ADE382B0E383A9E383A02028` ).
    a( `2920E38292E4BDBFE794A8E38197E381A6E3818FE381A0E38195E38184` ).
    a( `202D20E38393E382B8E3838DE382B9E38391E383BCE38388E3838A20` ).
    a( `20E381AFE5AD98E59CA8E38197E381BEE38199E3818CE38081E38193E381AEE382AFE383A9E382A4E382A2E383B3E38388E381AB` ).
    a( `E3818CE38182E3828AE381BEE3819BE382933A20E58588E381AB20425020E381A7` ).
    a( `E38292` ).
    a( `E799BBE98CB2E38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AFE5AD98E59CA8E38197E38081E3819DE381AE` ).
    a( `E795AAE58FB7E381AF20` ).
    a( `20E381A7E381993A20E3819DE381AEE795AAE58FB7E38292E4BDBFE794A8E38197E381A6E3818FE381A0E38195E38184` ).
    a( `202D20E799BBE98CB2E38199E3828BE381ABE381AF2022E799BBE98CB22220E38292E981B8E68A9EE38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AEE983B5E4BEBFE795AAE58FB7E381AF20` ).
    a( `E697A5E69CACE381AEE98A80E8A18CE7AEA1E79086E382ADE383BC2028E9A090E98791E7A8AEE588A52920E381AF203220E6A181E381A7E38199` ).
    a( `E38193E381AEE8A18CE381ABE795AAE58FB7E3818CE38182E3828AE381BEE3819BE38293202D20E5A489E69BB4E381ABE381AFE795AAE58FB7E3818CE5BF85E8A681E381A7E38199` ).
    a( `E8A18C20` ).
    a( `20E381AFE5908CE38198E9A085E79BAEE381AB2022` ).
    a( `2220E38292E68C87E5AE9AE38197E381A6E38184E381BEE38199` ).
    a( `414354494F4E20E381AF20492028E8BFBDE58AA029E38081552028E69BB4E696B029E38081442028E5898AE999A42920E381BEE3819FE381AFE7A9BAE799BDE381ABE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E383ACE382B3E383BCE38389E381ABE58F96E5BC95E5858820` ).
    a( `20E3818CE38182E3828AE381BEE3819BE3829320` ).
    a( `28E58F96E5BC95E58588E6A99FE883BD20` ).
    a( `29202D20E7BDAEE68F9BE5AFBEE8B1A1E3818CE38182E3828AE381BEE3819BE38293E38082E58F96E5BC95E58588E6A99FE883BDE38081` ).
    a( `E8B2A9E5A3B2E382A8E383AAE382A2E3818AE38288E381B3E5889720` ).
    a( `20E381AEE58F96E5BC95E58588E38292E7A2BAE8AA8DE38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AFE7BDAEE68F9BE5AFBEE8B1A1E381AEE58F96E5BC95E58588E38292E68C87E5AE9AE38197E381A6E38184E381BEE38199E3818CE38081E38193E381AEE8A18CE381ABE696B0E38197E38184` ).
    a( `E58F96E5BC95E58588E3818CE38182E3828AE381BEE3819BE38293202D20E5889720` ).
    a( `2920E38292E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E38395E382A1E382A4E383ABE381ABE382ABE382A6E383B3E382BFE588972028` ).
    a( `2D5041525A412920E3818CE381AAE3818FE38081E38193E381AEE8A18CE3818CE58F96E5BC95E58588E6A99FE883BDE381AEE381A9E381AE` ).
    a( `E382A8E383B3E38388E383AAE38292E68C87E38199E3818BE58886E3818BE3828AE381BEE3819BE38293202D20E383ACE382B3E383BCE38389E381ABE8A487E695B0E38182E3828BE3818BE38081E588A5E381AEE58F96E5BC95` &&
       `E58588E381AE` ).
    a( `E382A8E383B3E38388E383AAE3818C203120E381A4E38182E3828AE381BEE38199E38082E58897E38292E8BFBDE58AA0E38199E3828BE3818BE38081414354494F4E20E381A7E68C87E5AE9AE38197E381A6E3818FE381A0E381` &&
       `95E381843A204920E381AFE382A8E383B3E38388E383AAE38292E8BFBDE58AA0E38081` ).
    a( `5520E381AFE594AFE4B880E381AEE382A8E383B3E38388E383AAE38292E5A489E69BB4E38197E381BEE38199` ).
    a( `E5898AE999A4` ).
    a( `E69BB4E696B0` ).
    a( `E382A8E383B3E38388E383AA20` ).
    a( `20E381AFE5AD98E59CA8E38197E381BEE3819BE38293202D20` ).
    a( `E381A7E3818DE381BEE3819BE38293` ).
    a( `20E381AFE697A2E381ABE5AD98E59CA8E38197E381BEE38199202D20E5A489E69BB4E38199E3828BE381ABE381AF205520E38292E4BDBFE794A8E38197E381A6E3818FE381A0E38195E38184` ).
    a( `E98A80E8A18CE382B3E383BCE3838920` ).
    a( `20E381AFE59BBD20` ).
    a( `20E381ABE5AD98E59CA8E38197E381BEE3819BE38293202D20E58588E381ABE98A80E8A18CE38292E799BBE98CB2E38199E3828BE3818B20284649303129E38081` ).
    a( `E382B3E383BCE38389E38292E4BFAEE6ADA3E38197E381A6E3818FE381A0E38195E38184E38082E58FA3E5BAA720` ).
    a( `20E381AFE8BFBDE58AA0E38195E3828CE381BEE3819BE38293E381A7E38197E3819F` ).
    a( `20E381ABE580A4E3818CE38182E3828AE381BEE38199E3818CE38081E38193E381AEE8A18CE381A7E381AFE381A9E381AE` ).
    a( `E381ABE5B19EE38199E3828BE3818BE58886E3818BE3828AE381BEE3819BE38293202D20E6ACA1E38292E585A5E58A9BE38197E381A6E3818FE381A0E38195E381843A20` ).
    a( `2220E381AEE5B08FE695B0E782B9E4BBA5E4B88BE6A181E695B0E3818CE9809AE8B2A820` ).
    a( `20E381AEE6A181E695B0E38292E8B685E38188E381A6E38184E381BEE38199` ).
    a( `20E381AF20` ).
    a( `20E381A7E38199E3818CE38081E38193E381AEE8A18CE381ABE696B0E38197E38184` ).
    a( `E3818CE68C87E5AE9AE38195E3828CE381A6E38184E381BEE3819BE38293E38082` ).
    a( `20E38292E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E381A8E38197E381A6E8AAADE381BFE58F96E3828CE381BEE3819BE38293E38082` ).
    a( `E382ADE383BCE3829220` ).
    a( `20E381AEE5BDA2E5BC8FE381A7E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E3818CE38193E381AEE8A18CE887AAE8BAABE381AE` ).
    a( `2920E38292E68C87E38197E381A6E38184E381BEE38199E38082` ).
    a( `E382B3E38394E383BCE58583E38292E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E38292E38193E381AEE8A18C2028` ).
    a( `2920E381A8E381AFE588A5E381AE` ).
    a( `E3818BE38289E382B3E38394E383BCE38197E381A6E38184E381BEE38199` ).
    a( `E383ACE382B3E383BCE38389E381ABE381AFE697A2E381AB` ).
    a( `20E3818CE38182E3828AE381BEE38199202D20` ).
    a( `20E3818BE38289E381AFE4BD95E38282E382B3E38394E383BCE38197E381BEE3819BE38293` ).
    a( `E383ACE382B3E383BCE38389E381ABE382B3E38394E383BCE58583E381AE` ).
    a( `20E3818CE38182E3828AE381BEE3819BE38293202D20` ).
    a( `20E381AFE799BBE98CB2E38195E3828CE381BEE3819BE38293E38082` ).
    a( `E383ACE382B3E383BCE38389E381ABE38182E3828BE38282E381AE3A20` ).
    a( `20E381AFE38193E381AEE383ACE382B3E383BCE38389E381ABE381A8E381A3E381A6E696B0E8A68FE381A7E381993A20` ).
    a( `20E381AEE382B3E38394E383BCE381A8E38197E381A6E799BBE98CB2E38197E381BEE38199E38082` ).
    a( `E382B3E38394E383BC3A20` ).
    a( `20E9A085E79BAEE38082E38386E382ADE382B9E38388E381AFE382B3E38394E383BCE38197E381BEE3819BE38293E38082` ).
    a( `20E381AEE58F96E5BC95E58588E6A99FE883BDE381AFE38395E382A1E382A4E383ABE381AEE68C87E5AE9AE381A9E3818AE3828AE381A7E381993A20E382B3E38394E383BCE381AFE38197E381BEE3819BE38293E38082` ).
    a( `20E9A085E79BAEE38081E58F96E5BC95E58588E6A99FE883BD20` ).
    a( `20E4BBB6E38082E38386E382ADE382B9E38388E381AFE382B3E38394E383BCE38197E381BEE3819BE38293E38082` ).
    a( `E696B0E38197E38184` ).
    a( `E381ABE59088E3828FE381AAE38184E580A4E381AFE4B88BE381ABE8A1A8E7A4BAE38195E3828CE381BEE38199E38082` ).
    a( `E6ADA3E38197E38184E580A4E38292E3819DE381AEE9A085E79BAEE381AEE58897E381A7E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184` ).
    a( `202E2E2E2028E585A820` ).
    a( `20E4BBB629` ).
    a( `20E3818BE38289E382B3E38394E383BCE38197E3819F2022` ).
    a( `20E381ABE59088E38184E381BEE3819BE382933A20E3819DE38193E381ABE589B2E3828AE5BD93E381A6E38289E3828CE381A6E38184E381BEE3819BE382932028E38386E383BCE38396E383AB20` ).
    a( `29E38082` ).
    a( `E696B0E38197E38184E596B6E6A5ADE68980E381AEE596B6E6A5ADE382B0E383ABE383BCE38397E38292E5889720` ).
    a( `20E381A7E68C87E5AE9AE38199E3828BE3818BE38081E7A9BAE381AEE381BEE381BEE381ABE38199E3828BE5A0B4E59088E381AF20` ).
    a( `20E794A8E381AEE580A4E38292E5889720` ).
    a( `20E38292E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184202D20E381BEE381A0E4BD95E38282E589B2E3828AE5BD93E381A6E38289E3828CE381A6E38184E381BEE3819BE38293` ).
    a( `20E381A7E68C87E5AE9AE38199E3828BE3818B2028E589B2E5BD93E6B8883A20` ).
    a( `29E38081E7A9BAE381AEE381BEE381BEE381ABE38199E3828BE5A0B4E59088E381AF20` ).
    a( `E58588E9A0ADE381AEE382BCE383ADE38292E8A39CE5AE8C3A20E38395E382A1E382A4E383ABE381AE2022` ).
    a( `2220E382922022` ).
    a( `2220E381A8E38197E381A6E8AAADE381BFE8BEBCE381BFE381BEE38197E3819F202D20` ).
    a( `E5808BE4BABA` ).
    a( `E7B584E7B994` ).
    a( `E382B0E383ABE383BCE38397` ).
    a( `E381AEE9A085E79BAEE381A7E38199E3818CE38081E38193E381AEE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AF` ).
    a( `E381A7E38199202D20E382BBE383ABE38292E7A9BAE381ABE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E5858DE999A4E69C9FE99693E381AEE7B582E4BA86E697A5E3818CE9968BE5A78BE697A5E38288E3828AE5898DE381A7E381992028` ).
    a( `20EFBD9E20` ).
    a( `29202D2053415020E381AFE38193E381AEE383ACE382B3E383BCE38389E38292E68B92E590A6E38197E381BEE38199` ).
    a( `20E3818CE7A9BAE381A7E38199202D20E696B0E8A68FE381AE` ).
    a( `E381ABE381AFE5BF85E8A681E381A7E38199` ).
    a( `E38395E382A1E382A4E383ABE381AEE58B98E5AE9AE382B0E383ABE383BCE38397E381AF20` ).
    a( `E38081E981B8E68A9EE794BBE99DA2E381AF20` ).
    a( `20E381A7E38199202D20E696B0E8A68FE381AE` ).
    a( `E381AFE981B8E68A9EE794BBE99DA2E381AEE58B98E5AE9AE382B0E383ABE383BCE38397E381A7E799BBE98CB2E38195E3828CE381BEE38199E38082E5908CE38198E580A4E381ABE38199E3828BE3818BE38081` ).
    a( `E4BC9AE7A4BEE382B3E383BCE3838920` ).
    a( `20E381AFE38193E381AE` ).
    a( `E381ABE381A8E381A3E381A6E696B0E8A68FE381A7E38199202D20E8BFBDE58AA0E38199E3828BE381ABE381AFE38081E38193E381AEE8A18CE381AB` ).
    a( `E7B5B1E588B6E58B98E5AE9A2028` ).
    a( `2920E3818CE5BF85E8A681E381A7E38199E38082E4BC9AE7A4BEE382B3E383BCE38389E3818CE585A5E58A9BE3839FE382B9E381AEE5A0B4E59088E381AFE4BFAEE6ADA3E38197E381A6E3818FE381A0E38195E38184` ).
  ENDMETHOD.

  METHOD load4.
    a( `E381AEE4BC9AE7A4BEE382B3E383BCE3838920` ).
    a( `E7B5B1E588B6E58B98E5AE9AE3818CE5BF85E8A681E381A7E38199` ).
    a( `E38193E381AE` ).
    a( `E381AFE38193E381AE` ).
    a( `E381ABE381A8E381A3E381A6E696B0E8A68FE381A7E38199E3818CE38081E8A18CE381ABE3819DE381AEE38387E383BCE382BFE3818CE38182E3828AE381BEE3819BE38293E38082` ).
    a( `E8BFBDE58AA0E38199E3828BE381ABE381AF3A20E5889720` ).
    a( `20E381ABE382B3E38394E383BCE58583E381AE` ).
    a( `E38292E68C87E5AE9AE38199E3828BE3818BE38081E3819DE381AEE9A085E79BAEE381AEE58897E38292E8BFBDE58AA0E38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `E585A5E58A9BE3839FE382B9E381AEE5A0B4E59088E381AFE4BFAEE6ADA3E38197E381A6E3818FE381A0E38195E38184` ).
    a( `53415020E381AEE382A4E383B3E382BFE38395E382A7E383BCE382B9E381ABE381AFE38081E383ACE382B3E383BCE38389E381AEE38193E381AEE58CBAE58886E381AB20` ).
    a( `20E38292E8A8ADE5AE9AE38199E3828BE5A0B4E68980E3818CE38182E3828AE381BEE3819BE38293` ).
    a( `53415020E381AEE382A4E383B3E382BFE38395E382A7E383BCE382B9E381ABE381AF20` ).
    a( `20E381AEE5A489E69BB4E38395E383A9E382B0E3818CE38182E3828AE381BEE3819BE38293202D20E580A4E381AFE784A1E8A696E38195E3828CE381BEE38199` ).
    a( `E580A4E3818C2053415020E381AEE382A4E383B3E382BFE38395E382A7E383BCE382B9E381AEE9A085E79BAE20` ).
    a( `E383ACE382B3E383BCE38389E887AAE4BD93E381AEE4BD8FE68980E3818CE38182E3828AE381BEE3819BE3829320284B4E4131202F204C464131E38081E9A085E79BAE204144524E5229` ).
    a( `E5A489E69BB4E5898DE381ABE4BD8FE68980E382B5E383BCE38393E382B9E381AEE383A1E383A2E383AAE38292E5889DE69C9FE58C96E381A7E3818DE381BEE3819BE38293E381A7E38197E3819F2028414444525F4D454D4F52` &&
       `595F434C454152E38081E383AAE382BFE383BCE383B3E382B3E383BCE3838920` ).
    a( `E4BD8FE6898020` ).
    a( `20E38292E8AAADE381BFE8BEBCE38281E381BEE3819BE382932028414444525F474554E38081E383AAE382BFE383BCE383B3E382B3E383BCE3838920` ).
    a( `53415020E381AEE4BD8FE68980E382B5E383BCE38393E382B9E381ABE9A085E79BAE20` ).
    a( `20E3818CE38182E3828AE381BEE3819BE38293` ).
    a( `20E38292E5A489E69BB4E381A7E3818DE381BEE3819BE382932028414444525F555044415445E38081E383AAE382BFE383BCE383B3E382B3E383BCE3838920` ).
    a( `53415020E3818CE4BD8FE6898020` ).
    a( `20E381AEE5A489E69BB4E38292E68B92E590A6E38197E381BEE38197E3819F2028414444525F555044415445E38081E383A1E38383E382BBE383BCE382B820` ).
    a( `20E38292E4BF9DE5AD98E381A7E3818DE381BEE3819BE382932028414444525F4D454D4F52595F53415645E38081E383AAE382BFE383BCE383B3E382B3E383BCE3838920` ).
    a( `20E381AEE69BB4E696B0E3818CE5AE8CE4BA86E38197E381BEE3819BE38293E381A7E38197E3819F3A20` ).
    a( `53415020E381AEE4BD8FE68980E382B5E383BCE38393E382B9E381AFE382A8E383A9E383BCE38292E8BF94E38197E381BEE3819BE38293E381A7E38197E3819FE3818CE38081E4BD8FE6898020` ).
    a( `20E381ABE580A4E3818CE799BBE98CB2E38195E3828CE381A6E38184E381BEE3819BE382933A20` ).
    a( `28E8A9A6E8A18C20` ).
    a( `20E59B9EE38081414444525F5550444154453A20E5A489E69BB42022` ).
    a( `22E38081E383AAE382BFE383BCE383B3E382B3E383BCE383892022` ).
    a( `2229` ).
    a( `E38082E4BD8FE68980E382B5E383BCE38393E382B9E381AEE383A1E383A2E383AAE38292E5889DE69C9FE58C96E381A7E3818DE381BEE3819BE38293E381A7E38197E3819F` ).
    a( `E69BB4E696B0E38195E3828CE381A6E38184E381BEE3819BE38293202D20` ).
    a( `E3808242502028E4BD8FE689802920E381A7E580A4E38292E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E383ACE382B3E383BCE38389E887AAE4BD93E381AEE4BD8FE689802028` ).
    a( `2920E381ABE381AFE69BB4E696B0E38195E3828CE381BEE38197E3819FE38082E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AEE4BD8FE6898020` ).
    a( `2920E381AEE580A4E381AFE5A489E69BB4E38195E3828CE381BEE3819BE38293E381A7E38197E3819F3A20` ).
    a( `20E381AEE69BB4E696B0E5BE8CE381ABE4BD8FE68980E382B5E383BCE38393E382B9E381AEE383A1E383A2E383AAE38292E5889DE69C9FE58C96E381A7E3818DE381BEE3819BE38293E381A7E38197E3819F2028E383AAE382BF` &&
       `E383BCE383B3E382B3E383BCE3838920` ).
    a( `20E38288E3828AE5BE8CE381AEE383ACE382B3E383BCE38389E381AEE4BD8FE68980E9A085E79BAEE3829220425020E381A7E7A2BAE8AA8DE38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AEE69BB4E696B0E5BE8CE381ABE4BD8FE68980E382B5E383BCE38393E382B9E381AEE383A1E383A2E383AAE38292E5889DE69C9FE58C96E381A7E3818DE381BEE3819BE38293E381A7E38197E3819F2028` ).
    a( `E69CACE697A5E69C89E58AB9E381AAE8A18C2028E38386E383BCE38396E383AB204144524329` ).
    a( `20E381ABE9A085E79BAE2054504C535420E3818CE38182E3828AE381BEE3819BE38293` ).
    a( `E38389E383A9E382A4E38390E383BCE381AE2044534420E38387E383BCE382BFE38292E8AAADE381BFE8BEBCE38281E381BEE3819BE3829320282F4453442F52505F435553545F524541445F444542495F44415441E38081E383` &&
       `AAE382BFE383BCE383B3E382B3E383BCE3838920` ).
    a( `53415020E3818CE8A888E794BBE3839DE382A4E383B3E38388E38292E68B92E590A6E38197E381BEE38197E3819F20282F4453442F52505F435553545F534156455F444542495F44415441E38081E383AAE382BFE383BCE383B3` &&
       `E382B3E383BCE3838920` ).
    a( `E69BB4E696B0E3818CE5AE8CE4BA86E38197E381BEE3819BE38293E381A7E38197E3819F3A20` ).
    a( `E3808258443032202F204250202844534420E383ABE383BCE38388E8A888E794BB2920E381A7E8A888E794BBE3839DE382A4E383B3E38388E38292E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E381AAE38197202823434C45415229` ).
    a( `E38389E383A9E382A4E38390E383BCE381AEE8A888E794BBE3839DE382A4E383B3E3838820` ).
    a( `20E3829220` ).
    a( `20E381ABE7BDAEE3818DE68F9BE38188E381BEE38197E3819F` ).
    a( `E5BE97E6848FE58588E381ABE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE3818CE38182E3828AE381BEE3819BE38293` ).
    a( `20E381ABE4B88EE4BFA1E7AEA1E79086E38387E383BCE382BFE3818CE38182E3828AE381BEE3819BE38293202D20E58588E381AB20425020E381BEE3819FE381AF20554B4D5F425020E381A7E383ADE383BCE383AB20` ).
    a( `554B4D3030302028E4B88EE4BFA1E38397E383ADE38395E382A1E382A4E383AB2920E38292E8A8ADE5AE9AE38197E381A6E3818BE38289E38081E383AAE382B9E382AFE382AFE383A9E382B9E38292E5868DE5BAA6E382A2E383` &&
       `83E38397E383ADE383BCE38389E38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AEE4B88EE4BFA1E38387E383BCE382BFE38292E8AAADE381BFE8BEBCE38281E381BEE3819BE38293` ).
    a( `53415020E3818CE383AAE382B9E382AFE382AFE383A9E382B9E38292E68B92E590A6E38197E381BEE38197E3819F2028434C5F554B4D5F425550415F464143544F52592D3E534156455F414C4CE38081E383AAE382BFE383BCE3` &&
       `83B3E382B3E383BCE3838920` ).
    a( `E4B88EE4BFA1E38387E383BCE382BFE381AEE38390E38383E38395E382A1E38292E8A7A3E694BEE381A7E3818DE381BEE3819BE382933A20` ).
    a( `E4BF9DE5AD98E5BE8CE38081E38393E382B8E3838DE382B9E38391E383BCE38388E3838A20` ).
    a( `20E381ABE4B88EE4BFA1E38387E383BCE382BFE3818CE38182E3828AE381BEE3819BE38293` ).
    a( `E4BF9DE5AD98E5BE8CE3808153415020E381AEE383AAE382B9E382AFE382AFE383A9E382B9E381AF2027` ).
    a( `2720E381A7E38199` ).
    a( `E3808242502028E383ADE383BCE383AB20554B4D3030302920E381BEE3819FE381AF20554B4D5F425020E381A7E383AAE382B9E382AFE382AFE383A9E382B9E38292E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E381AEE383AAE382B9E382AFE382AFE383A9E382B9E38292E6898BE58B95E8A8ADE5AE9AE38197E381BEE38197E3819F202D20E6ACA1E381ABE5A489E69BB4E38195E3828CE3828BE381BEE381A72053415020E381AFE38193` &&
       `E381AEE580A4E38292E4BF9DE68C81E38197E38081` ).
    a( `53415020E887AAE8BAABE381AEE383AAE382B9E382AFE382AFE383A9E382B9E8A888E7AE97E381A7E381AFE4B88AE69BB8E3818DE38195E3828CE381BEE3819BE38293` ).
    a( `E38395E382A1E382A4E383ABE381ABE4BBAEE683B3E58FA3E5BAA7202856495254414343544E522920E3818CE38182E3828AE38081E98A80E8A18CE58FA3E5BAA7E795AAE58FB7E3818CE38182E3828AE381BEE3819BE382933A` &&
       `20E5889720` ).
    a( `42414E4B53202F2042414E4B4C20E381AFE4BBAEE683B3E58FA3E5BAA7E381AEE98A80E8A18C2028` ).
    a( `2D42414E4B53202F20` ).
    a( `2D42414E4B4B2920E381A8E38197E381A6E8AAADE381BFE8BEBCE381BEE3828CE381BEE381992028E98A80E8A18CE8A9B3E7B4B0E381A7E381AFE38182E3828AE381BEE3819BE3829329` ).
    a( `20E381ABE9A085E79BAE20` ).
    a( `53415020E3818CE7B7A0E38281E8AB8BE6B182E38387E383BCE382BFE38292E5BC95E3818DE7B699E3818EE381BEE3819BE38293E381A7E38197E3819F20284D41494E5441494E5F4E4F4E5F434F52455F56414C5545293A20` ).
    a( `53415020E3818CE7B7A0E38281E8AB8BE6B182E38387E383BCE382BFE38292E5BC95E3818DE7B699E3818EE381BEE3819BE38293E381A7E38197E3819F20284D41494E5441494E5F4E4F4E5F434F52455F56414C554520E381AE` &&
       `E688BBE3828AE580A4E381AAE3819729` ).
    a( `53415020E3818CE7B7A0E38281E8AB8BE6B182E38387E383BCE382BFE38292E68B92E590A6E38197E381BEE38197E3819FE38082E79086E794B1E381AFE4B88AE8A898E38292E58F82E785A7E38197E381A6E3818FE381A0E381` &&
       `95E381842028225341503A2220E381A7E5A78BE381BEE3828BE8A18C29` ).
    a( `E7B7A0E38281E8AB8BE6B182E38387E383BCE382BFE38292E5868DE8AAADE8BEBCE381A7E3818DE381BEE3819BE382933A20` ).
    a( `E4BF9DE5AD98E5BE8CE3808153415020E381AEE580A4E381AF2022` ).
    a( `2220E381A7E38199` ).
    a( `E4BF9DE5AD98E5BE8CE38081E4BC9AE7A4BEE382B3E383BCE3838920` ).
    a( `20E381ABE7B7A0E38281E8AB8BE6B182E38387E383BCE382BFE3818CE38182E3828AE381BEE3819BE38293` ).
    a( `E38082425020E381A7E585A5E58A9BE38197E381A6E3818FE381A0E38195E381842028E383ADE383BCE383AB20464920E5BE97E6848FE58588E38081E4BC9AE7A4BEE382B3E383BCE3838920` ).
    a( `E38081E59BBDE59BBAE69C89E68BA1E5BCB5E381AEE382BFE3839629` ).
    a( `E38193E381AEE8A18CE381ABE68B85E5BD93E88085E795AAE58FB7E3818CE38182E3828AE381BEE3819BE38293` ).
    a( `E58F96E5BC95E58588E68B85E5BD93E88085E381AFE78BACE7AB8BE38197E3819FE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381A7E38182E3828AE38081E5A793E3818CE5BF85E8A681E381A7E38199202D20` &&
       `E7A9BAE381ABE381AFE381A7E3818DE381BEE3819BE38293` ).
    a( `20E381ABE78BACE887AAE381AEE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE3818CE38182E3828AE381BEE3819BE382932028` ).
    a( `20E381AEE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE3818CE8A68BE381A4E3818BE3828AE381BEE3819BE38293` ).
    a( `53415020E3818CE38393E382B8E3838DE382B9E38391E383BCE38388E3838A20` ).
    a( `20E381AEE5908DE7A7B0E38292E68B92E590A6E38197E381BEE38197E3819FE38082E79086E794B1E381AF` ).
    a( `E4B88AE8A898E38292E58F82E785A7E38197E381A6E3818FE381A0E38195E381842028225341503A2220E381A7E5A78BE381BEE3828BE8A18C29` ).
    a( `E38082425020E381A7E58F96E5BC95E58588E68B85E5BD93E8808520` ).
    a( `20E381AEE5908DE7A7B0E38292E5A489E69BB4E38197E381A6E3818FE381A0E38195E38184` ).
    a( `E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AEE4BD8FE68980E381ABE381AF20` ).
    a( `20E381AEE9A085E79BAEE3818CE38182E3828AE381BEE3819BE38293202D2053415020E381AF` ).
    a( `E5BE97E6848FE58588202F20E4BB95E585A5E58588E381AEE4BD8FE68980E38292E38391E383BCE38388E3838AE3818BE38289E58F96E5BE97E38199E3828BE3819FE38281E38081E580A4E381AFE7A0B4E6A384E38195E3828C` &&
       `E381BEE38199` ).
    a( `E5BF85E9A088E9A085E79BAE20` ).
    a( `2920E3818CE38395E382A1E382A4E383ABE381ABE38182E3828AE381BEE3819BE38293202D20E58897E38292E8BFBDE58AA0E38197E381A6E580A4E38292E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `2920E3818CE7A9BAE381A7E38199202D20E580A4E38292E585A5E58A9BE38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `20E381AFE38193E381AEE383ACE382B3E383BCE38389E381ABE381A8E381A3E381A6E696B0E8A68FE381A7E38081E38193E381AEE9A085E79BAEE381AAE38197E381A7E381AFE8BFBDE58AA0E381A7E3818DE381BEE3819BE382` &&
       `93E38082` ).
    a( `E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381ABE381AFE78FBEE59CA8E38193E381AEE98A80E8A18CE58FA3E5BAA7E3818CE38182E3828AE381BEE3819BE38293202D20E5898AE999A4E5AFBEE8B1A1E3818C` &&
       `E38182E3828AE381BEE3819BE38293` ).
    a( `53415020E381AEE382A4E383B3E382BFE38395E382A7E383BCE382B9E381ABE381AFE38081E38193E38193E381A720` ).
    a( `E38193E381AEE8A18CE381AFE38081E38193E381AEE580A4E3818CE5B19EE38199E3828BE98A80E8A18CE58FA3E5BAA72028E59BBDE38081E98A80E8A18CE382B3E383BCE38389E38081E58FA3E5BAA72920E38292E68C87E5AE` &&
       `9AE38197E381A6E38184E381BEE3819BE38293` ).
    a( `E697A2E5AD98E58FA3E5BAA7E381AEE98A80E8A18CE8A9B3E7B4B020494420E381AFE5A489E69BB4E381A7E3818DE381BEE3819BE38293202D20E3819DE381AEE381BEE381BEE381ABE38197E381BEE38199` ).
    a( `20E381AF20532F3448414E4120E381A7E381AFE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AEE98A80E8A18CE8A9B3E7B4B0E381AB` ).
    a( `E590ABE381BEE3828CE381BEE3819BE38293202D20E5A489E69BB4E38197E381BEE3819BE38293` ).
    a( `E38193E381AEE8A18CE381AEE98A80E8A18CE58FA3E5BAA7E38292E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381ABE8A8ADE5AE9AE381A7E3818DE381BEE3819BE38293E381A7E38197E3819F` ).
    a( `53415020E381AEE382A4E383B3E382BFE38395E382A7E383BCE382B9E381ABE381AFE38081E38193E38193E381A7E4BD8FE68980E383A1E383A2E38292E8A8ADE5AE9AE38199E3828BE5A0B4E68980E3818CE38182E3828AE381` &&
       `BEE3819BE38293` ).
    a( `53415020E381AEE382A4E383B3E382BFE38395E382A7E383BCE382B9E381ABE381AFE38081E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AEE382BBE383B3E38388E383A9E383ABE38387E383BCE382BFE381` &&
       `AB20` ).
    a( `20E38292E8A8ADE5AE9AE38199E3828BE5A0B4E68980E381BEE3819FE381AF` ).
    a( `E5A489E69BB4E38395E383A9E382B0E3818CE38182E3828AE381BEE3819BE38293` ).
    a( `E38193E381AEE8A18CE381AFE38081E38193E381AEE580A4E3818CE381A9E381AE` ).
    a( `E381ABE5B19EE38199E3828BE3818BE68C87E5AE9AE38197E381A6E38184E381BEE3819BE38293` ).
    a( `53415020E381AEE382A4E383B3E382BFE38395E382A7E383BCE382B9E381ABE381AFE38081E38193E38193E381A7E38193E381AEE38386E382ADE382B9E38388E38292E8A8ADE5AE9AE38199E3828BE5A0B4E68980E3818CE381` &&
       `82E3828AE381BEE3819BE38293` ).
    a( `E794A3E6A5AD20` ).
    a( `2028E794A3E6A5ADE4BD93E7B3BB20` ).
    a( `2920E38292E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AE` ).
    a( `E6A899E6BA96E794A3E6A5ADE381ABE8A8ADE5AE9AE38197E381BEE38199202D2053415020E381AFE38193E38193E3818BE38289E794A3E6A5ADE382B3E383BCE38389E38292E5B08EE587BAE38197E381BEE38199` ).
    a( `20E381AFE38081E383ACE382B3E383BCE38389E381ABE381AAE3818FE38081E38193E381AEE8A18CE381A7E38282E68C87E5AE9AE38195E3828CE381A6E38184E381AAE38184E795AAE58FB7E381AB` ).
    a( `E5B19EE38197E381A6E38184E381BEE38199202D20E5908CE38198E8A18CE381ABE795AAE58FB7E38292E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184` ).
    a( `53415020E381AEE382A4E383B3E382BFE38395E382A7E383BCE382B9E381ABE381AFE38081E38193E38193E381A7E38193E381AEE795AAE58FB7E381AEE383A1E383A2E38292E8A8ADE5AE9AE38199E3828BE5A0B4E68980E381` &&
       `8CE38182E3828AE381BEE3819BE38293` ).
    a( `53415020E381AEE382A4E383B3E382BFE38395E382A7E383BCE382B9E381ABE381AFE38081E38193E381AEE795AAE58FB7E381AB20` ).
    a( `20E38292E8A8ADE5AE9AE38199E3828BE5A0B4E68980E381BEE3819FE381AFE5A489E69BB4E38395E383A9E382B0E3818CE38182E3828AE381BEE3819BE38293` ).
    a( `E696B0E8A68FE38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AE204755494420E38292E7949FE68890E381A7E3818DE381BEE3819BE382932028` ).
    a( `E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381ABE6A899E6BA96E4BD8FE6898020284255543032302920E3818CE38182E3828AE381BEE3819BE38293202D20E4BD8FE68980E38081E99BBBE8A9B1E38081` ).
    a( `E99BBBE5AD90E383A1E383BCE383ABE381AF` ).
    a( `E381ABE381AEE381BFE98081E4BFA1E38195E3828CE381BEE38199` ).
    a( `20E381ABE5BF85E8A681E381AAE9A085E79BAEE382922053415020E381ABE785A7E4BC9AE381A7E3818DE381BEE3819BE38293E381A7E38197E3819F3A20` ).
    a( `53415020E381AEE38381E382A7E38383E382AFE381A7E381AF20` ).
    a( `20E381ABE381BBE3818BE381AEE5BF85E9A088E9A085E79BAEE381AFE38182E3828AE381BEE3819BE38293` ).
    a( `E382B3E38394E383BCE38197E3819FE58F96E5BC95E58588E6A99FE883BDE3818CE69C89E58AB9E3818BE381A9E38186E3818BE382922053415020E381ABE7A2BAE8AA8DE381A7E3818DE381BEE3819BE38293E381A7E38197E3` &&
       `819F3A20` ).
    a( `E58F96E5BC95E58588E6A99FE883BD20` ).
    a( `2028E58F96E5BC95E5858820` ).
    a( `2920E381AF20` ).
    a( `20E381ABE382B3E38394E383BCE38197E381BEE3819BE382933A20` ).
    a( `53415020E3818CE3819DE381AEE58F96E5BC95E58588E38292E58F97E38191E4BB98E38191E381BEE3819BE38293E38082` ).
    a( `E38193E3828CE38292E999A4E38184E381A6E382B3E38394E383BCE38292E7B69AE8A18CE38197E381BEE38199E38082` ).
    a( `E38193E381AEE58F96E5BC95E58588E6A99FE883BDE38292E5BE8CE381A7E8BFBDE58AA0E38199E3828BE381ABE381AF3A20E58F96E5BC95E58588E3829220` ).
    a( `20E381A7E69C89E58AB9E381ABE38197E381A6E3818BE38289E38081E58D98E78BACE381AEE8A18CE381A7E382A2E38383E38397E383ADE383BCE38389E38197E381A6E3818FE381A0E38195E38184` ).
    a( `E383ACE382B3E383BCE38389E99693E381A7E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AEE383A1E383A2E383AAE38292E5889DE69C9FE58C96E381A7E3818DE381BEE3819BE38293E381A7E38197E3819F` &&
       `20284255505F4D454D4F52595F43454E5452414C5F494E49543A20` ).
    a( `29202D203220E4BBB6E79BAEE4BBA5E9998DE381AEE383ACE382B3E383BCE38389E3818CE68B92E590A6E38195E3828CE3828BE58FAFE883BDE680A7E3818CE38182E3828AE381BEE38199` ).
    a( `E383ACE382B3E383BCE38389E99693E381A7E5BE97E6848FE585882041504920E381AEE38390E38383E38395E382A1E38292E5889DE69C9FE58C96E381A7E3818DE381BEE3819BE38293E381A7E38197E3819F2028434D445F45` &&
       `495F4150493D3E494E495449414C495A453A20` ).
    a( `29202D203220E4BBB6E79BAEE4BBA5E9998DE381AEE696B0E8A68FE383ACE382B3E383BCE38389E3818CE68B92E590A6E38195E3828CE3828BE58FAFE883BDE680A7E3818CE38182E3828AE381BEE38199` ).
    a( `E383ACE382B3E383BCE38389E99693E381A7E4BB95E585A5E585882041504920E381AEE38390E38383E38395E382A1E38292E5889DE69C9FE58C96E381A7E3818DE381BEE3819BE38293E381A7E38197E3819F2028564D445F45` &&
       `495F4150493D3E494E495449414C495A453A20` ).
    a( `202D20E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AEE6A899E6BA96E794A3E6A5ADE381ABE3808143564920E381AE` ).
    a( `22E794A3E6A5ADE381AEE589B2E5BD93222028E696B9E590913A20E38393E382B8E3838DE382B9E38391E383BCE38388E3838A20E2869220E5BE97E6848FE58588202F20E4BB95E585A5E585882920E381A7E794A3E6A5ADE382` &&
       `B3E383BCE38389E3818CE589B2E3828AE5BD93E381A6E38289E3828CE381A6E38184E381BEE3819BE38293E38082534150204B42412033353831343733` ).
    a( `202D20E8ADA6E5918AE381AEE381BF3A20E795AAE59CB0E381AFE585A8E69687E3818CE4BF9DE5AD98E38195E3828CE381BEE38199E3818CE38081E4B880E983A8E381AEE5B8B3E7A5A8E381A7E381AF20333520E69687E5AD97` &&
       `E381BEE381A7E58DB0E588B7E38195E3828CE381BEE38199` ).
    a( `202D20E38193E381AEE9A085E79BAEE381AFE58B98E5AE9AE382B0E383ABE383BCE383972028E381BEE3819FE381AFE4BC9AE7A4BEE382B3E383BCE38389202F20` ).
    a( `E382A2E382AFE38386E382A3E38393E38386E382A32920E381AEE9A085E79BAEE382B9E38386E383BCE382BFE382B9E381A7E5BF85E9A088E381A7E38199E38082E5BF85E9A088E381AEE38395E383A9E382B0E9A085E79BAEE3` &&
       `81AFE38395E382A1E382A4E383ABE381A7205820E381ABE38197E381A6E3818FE381A0E38195E38184E38082E697A2E5AD98E383ACE382B3E383BCE38389E381AEE38288E38186E381AB` ).
    a( `E7A9BAE799BDE38292E8A8B1E58FAFE38199E3828BE5A0B4E59088E381AFE38081E9A085E79BAEE382B9E38386E383BCE382BFE382B9E38292E4BBBBE6848FE381ABE8A8ADE5AE9AE38199E3828BE5BF85E8A681E3818CE38182` &&
       `E3828AE381BEE38199` ).
    a( `202D20E696B0E38197E38184E8B2A9E5A3B2E382A8E383AAE382A2E381ABE381AFE5BF85E9A088E381AEE58F96E5BC95E58588E6A99FE883BDE3818CE5BF85E8A681E381A7E381993A20E38395E382A1E382A4E383ABE381ABE8` &&
       `BFBDE58AA0E38199E3828BE3818B20` ).
    a( `284B4E56502D504152565720E381A8204B4E56502D504152544E455229E38081E5889720434F50595F46524F4D20E381A7E8B2A9E5A3B2E382A8E383AAE382A2E38292E382B3E38394E383BCE38197E381A6E3818FE381A0E381` &&
       `95E38184` ).
    a( `E38082E382B3E38394E383BCE381A7E3818DE381AAE3818BE381A3E3819FE58F96E5BC95E58588E6A99FE883BDE381AFE4B88AE381AEE8A18CE381ABE8A1A8E7A4BAE38195E3828CE381BEE38199` ).
    a( `202D20E58897204B4E56562D564B42555220E381ABE38193E381AEE8B2A9E5A3B2E382A8E383AAE382A2E381ABE589B2E3828AE5BD93E381A6E38289E3828CE3819FE596B6E6A5ADE68980E38292E68C87E5AE9AE38197E381A6` &&
       `E3818FE381A0E38195E38184` ).
    a( `202D2053415020E381AFE38193E381AEE5BE93E6A5ADE593A1E795AAE58FB7E38292E58F96E5BC95E58588E381A8E38197E381A6E58F97E38191E4BB98E38191E381BEE3819BE382933A20` ).
    a( `E58F97E38191E4BB98E38191E38289E3828CE3828BE795AAE58FB7E38292E68C87E5AE9AE38197E381A6E3818FE381A0E38195E381842028425020E381AEE58F96E5BC95E58588E795AAE58FB7E381AEE6A49CE7B4A2E38398E3` &&
       `83ABE38397E381ABE8A1A8E7A4BAE38195E3828CE381BEE3819929` ).
  ENDMETHOD.

  METHOD load5.
    a( `202D20E58F96E5BC95E58588E6A99FE883BDE3818CE38193E381AEE5BE97E6848FE58588E38292E68C87E5AE9AE38197E381A6E38184E381BEE38199E3818CE38081E3819DE381AEE8B2A9E5A3B2E382A8E383AAE382A2E381AB` &&
       `E799BBE98CB2E38195E3828CE381A6E38184E381BEE3819BE382933A20` ).
    a( `E58588E381ABE3819DE381AEE8B2A9E5A3B2E382A8E383AAE382A2E381ABE799BBE98CB2E38199E3828BE3818BE38081E588A5E381AEE58F96E5BC95E58588E38292E68C87E5AE9AE38197E381A6E3818FE381A0E38195E38184` ).
    a( `202D20E382A4E383B3E382B3E382BFE383BCE383A0E382BA2028494E434F312920E38292E68C87E5AE9AE38199E3828BE5A0B4E59088E3808153415020E381A7E381AF2022E382A4E383B3E382B3E382BFE383BCE383A0E382BA` &&
       `E5A0B4E6898020312220E3818CE5BF85E8A681E381A7E381993A20E5908CE38198E8A18CE381A720494E434F325F4C2028E381BEE3819FE381AF20494E434F322920E38292` ).
    a( `E585A5E58A9BE38199E3828BE3818BE38081E382A4E383B3E382B3E382BFE383BCE383A0E382BAE38292E7A9BAE381ABE38197E381A6E3818FE381A0E38195E38184` ).
    a( `202D20E5858DE999A4E79086E794B1E38081E5858DE999A4E795AAE58FB7E381BEE3819FE381AFE5858DE999A4E78E87E381AEE38182E3828BE6BA90E6B389E5BEB4E58F8EE7A88EE8A18CE381ABE381AFE5858DE999A4` ).
    a( `E69C9FE99693202857545F4558444620EFBD9E2057545F455844542920E3818CE5BF85E8A681E381A7E38199E38082E5858DE999A4E3818CE381AAE38184E5A0B4E59088E381AFE5858DE999A4E996A2E980A3E381AEE58897E3` &&
       `8292E38199E381B9E381A6E7A9BAE381ABE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E4BF9DE5AD98E5BE8CE381ABE383ACE382B3E383BCE38389E38292E5868DE8AAADE8BEBCE381A7E3818DE381BEE3819BE38293202D20425020E381A7E7A2BAE8AA8DE38197E381A6E3818FE381A0E38195E38184E38082` ).
    a( `E696B0E8A68F2028E8A18C20` ).
    a( `E38381E382A7E38383E382AFE381ABE5A4B1E69597E38197E381BEE38197E3819F3A20` ).
    a( `E69BB4E696B0E587A6E79086E381ABE5A4B1E69597E38197E381BEE38197E3819F3A20` ).
    a( `E69BB4E696B0E3818CE5AE8CE4BA86E38197E381BEE3819BE38293E381A7E38197E3819F202D20E4BD95E38282E4BF9DE5AD98E38195E3828CE381A6E38184E381BEE3819BE382933A20` ).
    a( `2D20E69BB4E696B0E4BE9DE9A0BC2028534D31332920E38292E7A2BAE8AA8DE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E4BD95E38282E799BBE98CB2E38195E3828CE381A6E38184E381BEE3819BE38293202D20E69CAAE799BBE98CB23A20E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE38081` ).
    a( `20E381AFE4BF9DE5AD98E38195E3828CE381BEE38197E3819FE3818CE38081` ).
    a( `E3818CE383AAE383B3E382AFE38195E3828CE381A6E38184E381BEE3819BE38293202D2053415020E381AFE79086E794B1E38292204D44535F50504F3220E381ABE4BF9DE79599E38197E381BEE38197E3819F` ).
    a( `20E381AFE382B7E382B9E38386E383A020` ).
    a( `20E381AEE382AFE383A9E382A4E382A2E383B3E3838820` ).
    a( `20E381AB` ).
    a( `E381A8E38197E381A6E5AD98E59CA8E38197E381BEE3819BE3829320` ).
    a( `28E38386E383BCE38396E383AB20` ).
    a( `20E381AFE697A2E381ABE5AD98E59CA8E38197E381BEE38199202D20E5A489E69BB4E38199E3828BE381ABE381AF2022E5A489E69BB42220E38292E981B8E68A9EE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E8BBA2E8A898E38195E3828CE381A6E38184E381BEE3819BE38293202D20E38193E381AEE383ACE382B3E383BCE38389E381ABE381AFE4B88AE8A898E381AEE382A8E383A9E383BCE3818CE38182E3828AE381BEE38199E38082` &&
       `E4BD95E38282E5A489E69BB4E38195E3828CE381A6E38184E381BEE3819BE38293E38082` ).
    a( `E8A9B2E5BD93E381AEE382BBE383ABE38292E4BFAEE6ADA3E38197E38081E383ACE382B3E383BCE38389E38292E5868DE5BAA6E382A2E38383E38397E383ADE383BCE38389E38197E381A6E3818FE381A0E38195E38184` ).
    a( `E5A489E69BB4E381AAE38197202D20E38395E382A1E382A4E383ABE381AF2053415020E381A8E4B880E887B4E38197E381A6E38184E381BEE38199` ).
    a( `E8BBA2E8A898E38195E3828CE381A6E38184E381BEE3819BE38293202D20E4B88AE8A898E381AEE580A4E381AF2053415020E381ABE98081E4BFA1E381A7E3818DE381BEE3819BE38293E38082E38193E381AEE383ACE382B3E3` &&
       `83BCE38389E381AFE4BD95E38282E5A489E69BB4E38195E3828CE381A6E38184E381BEE3819BE38293` ).
    a( `E38193E381AEE383ACE382B3E383BCE38389E381A7E4BA88E69C9FE38197E381AAE38184E382A8E383A9E383BCE3818CE799BAE7949FE38197E381BEE38197E3819F3A20` ).
    a( `E38082` ).
    a( `E383ACE382B3E383BCE38389E381AFE4BF9DE5AD98E38195E3828CE381A6E38184E381BEE38199202D20425020E381A7E7A2BAE8AA8DE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E8BBA2E8A898E38195E3828CE381A6E38184E381BEE3819BE38293E38082E4BB96E381AEE383ACE382B3E383BCE38389E381ABE381AFE5BDB1E99FBFE38182E3828AE381BEE3819BE38293` ).
    a( `E4BF9DE5AD98E38195E3828CE381A6E38184E381BEE3819BE38293202D20E4B88AE8A898E381AEE382A8E383A9E383BCE38292E58F82E785A7E38197E381A6E3818FE381A0E38195E38184` ).
    a( `E58F8DE698A0E38195E3828CE381A6E38184E381BEE3819BE38293202D20E4BF9DE5AD98E5BE8CE3808153415020E381AEE580A4E381AF2022` ).
    a( `2220E381A7E38199E38082` ).
    a( `53415020E381AFE794A3E6A5ADE382B3E383BCE38389E38292E38393E382B8E3838DE382B9E38391E383BCE38388E3838AE381AE` ).
    a( `E6A899E6BA96E794A3E6A5ADE3818BE38289E5B08EE587BAE38197E381BEE3819920284356492022E794A3E6A5ADE381AEE589B2E5BD932229` ).
    a( `425020E381A7E383ACE382B3E383BCE38389E38292E38081E5BE8CE587A6E79086E38387E382B9E382AF20284D44535F50504F322920E381A7E4BF9DE79599E38292E7A2BAE8AA8DE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E5A489E69BB4E4BA88E5AE9A2028E38386E382B9E38388E5AE9FE8A18C29` ).
    a( `E382AFE383AAE382A2E6B888E381BF` ).
    a( `E5A489E69BB4E6B888E381BF` ).
    a( `E382A8E383B3E38388E383AAE381AFE5898AE999A4E38195E3828CE381A6E38184E381BEE3819BE38293202D20E4BF9DE5AD98E5BE8CE382822053415020E381ABE5AD98E59CA8E38197E381BEE38199` ).
    a( `E382A8E383B3E38388E383AAE381AFE8BFBDE58AA0E38195E3828CE381A6E38184E381BEE3819BE38293202D20E4BF9DE5AD98E5BE8CE38081` ).
    a( `E381ABE5AD98E59CA8E38197E381BEE3819BE38293E38082425020E381A8204D44535F50504F3220E381A7E383ACE382B3E383BCE38389E38292E7A2BAE8AA8DE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E382A8E383B3E38388E383AAE38292E5898AE999A4E38197E381BEE38197E3819F` ).
    a( `E382A8E383B3E38388E383AAE38292E8BFBDE58AA0E38197E381BEE38197E3819F` ).
    a( `E799BBE98CB2E38195E3828CE381A6E38184E381BEE3819BE38293202D20E4BF9DE5AD98E5BE8CE3808153415020E381ABE5AD98E59CA8E38197E381BEE3819BE38293E38082425020E381A8204D44535F50504F3220E381A7E3` &&
       `83ACE382B3E383BCE38389E38292E7A2BAE8AA8DE38197E381A6E3818FE381A0E38195E38184` ).
    a( `E8BBA2E8A898E38195E3828CE381A6E38184E381BEE3819BE38293202D2053415020E3818CE383ACE382B3E383BCE38389E38292E68B92E590A6E38197E381BEE38197E3819FE38082E79086E794B1E381AFE4B88AE8A898E382` &&
       `92E58F82E785A7E38197E381A6E3818FE381A0E38195E381842028` ).
    a( `225341503A2220E381A7E5A78BE381BEE3828BE8A18C29E38082E4BD95E38282E5A489E69BB4E38195E3828CE381A6E38184E381BEE3819BE38293` ).
    a( `E38386E382B9E38388E5AE9FE8A18C204F4B202D20E4BD95E38282E8BBA2E8A898E38195E3828CE381A6E38184E381BEE3819BE38293` ).
    a( `202D20E3819FE381A0E3819720` ).
    a( `20E4BBB6E381AEE580A4E381BEE3819FE381AFE382A8E383B3E38388E383AAE3818CE58F8DE698A0E38195E3828CE381A6E38184E381BEE3819BE38293E38082E4B88AE381AE` ).
    a( `E9BB84E889B2E381AEE8A18CE38292E58F82E785A7E38197E381A6E3818FE381A0E38195E38184` ).
    a( `20E38292E799BBE98CB2E38197E381BEE38197E3819F202D20E38393E382B8E3838DE382B9E38391E383BCE38388E3838A20` ).
    a( `E4BF9DE5AD98E38197E381BEE38197E3819F` ).
    a( `20E381AFE799BBE98CB2E38195E3828CE381BEE3819BE38293E381A7E38197E3819F202D20E383ACE382B3E383BCE38389E3818CE8BBA2E8A898E38195E3828CE381A6E38184E381BEE3819BE382932028E4B88AE381AE` ).
    a( `20E381AEE6988EE7B4B0E38292E58F82E785A729` ).
    a( `3A20E38395E382A1E382A4E383ABE381AE20` ).
    a( `20E4BBB6E381AEE580A4E381AFE3808153415020E381AEE580A4E3818BE38289E58588E9A0ADE381AEE382BCE383ADE3818C` ).
    a( `E6ACA0E38191E3819FE38282E381AEE381A7E381992028E8A18C20` ).
    a( `3A2022` ).
    a( `2220E381ABE5AFBEE38197E381A62022` ).
    a( `2229202D2053415020E381AEE580A4E381A8E38197E381A6E8AAADE381BFE8BEBCE381BFE38081` ).
    a( `E5A489E69BB4E381AFE8A18CE38184E381BEE3819BE38293E38082E382BCE383ADE38292E4BF9DE68C81E38199E3828BE381ABE381AF20457863656C20E381A7E58897E38292E69687E5AD97E58897E5BDA2E5BC8FE381ABE381` &&
       `97E381A6E3818FE381A0E38195E38184E38082E5AE9FE99A9BE381AB` ).
    a( `E382BCE383ADE38292E5898AE999A4E38199E3828BE5A0B4E59088E381AF20425020E381A7E580A4E38292E5A489E69BB4E38197E381A6E3818FE381A0E38195E38184` ).
    a( `E38386E382B9E38388E5AE9FE8A18C202D20` ).
    a( `E8BBA2E8A898E4BA88E5AE9A` ).
    a( `E8BBA2E8A898E6B888E381BF` ).
    a( `E383ACE382B3E383BCE3838920` ).
    a( `20E4BBB620` ).
    a( `2028E38186E381A120` ).
    a( `20E4BBB6E381AFE4B880E983A8E69CAAE58F8DE698A0202D20E9BB84E889B2E381AEE8A18CE38292E58F82E785A729` ).
    a( `E382A8E383A9E383BC20` ).
    a( `20E4BBB6E38081E5A489E69BB4E381AAE3819720` ).
    a( `20E4BBB6` ).
    a( `E58B98E5AE9AE382B0E383ABE383BCE3839720` ).
    a( `20E381AFE5AD98E59CA8E38197E381BEE3819BE38293` ).
  ENDMETHOD.

ENDCLASS.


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
* Reused unchanged from the Cipla programs ZSDS_CUST_TMPL_DOWNLOAD and
* ZMMS_BP_MASS_UPLOAD, where they were tested in the system:
*   LCL_UTIL   value formatting and parsing helpers
*   LCL_XLSX   writes an .xlsx (OpenXML parts zipped with CL_ABAP_ZIP)
*   LCL_EXCEL  reads an .xlsx through CL_FDT_XL_SPREADSHEET
*----------------------------------------------------------------------*
*----------------------------------------------------------------------*
* LCL_NOTE - what the program could not do, said once
*   A read, a check or a reset that fails must never pass without a word:
*   the place it fails at puts its reason here, and the run shows every
*   reason once in the result list. (CCBJI, 09.12.2026: a read that failed
*   in silence made every record "not exist" and left the download's cells
*   empty.)
*----------------------------------------------------------------------*
CLASS lcl_note DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS add IMPORTING iv_text TYPE string.
    "! The reasons not handed out yet - each is shown once.
    CLASS-METHODS take RETURNING VALUE(rt) TYPE string_table.
  PRIVATE SECTION.
    CLASS-DATA mt_all  TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    CLASS-DATA mt_open TYPE string_table.
ENDCLASS.

CLASS lcl_note IMPLEMENTATION.
  METHOD add.
    IF iv_text IS INITIAL OR line_exists( mt_all[ table_line = iv_text ] ).
      RETURN.
    ENDIF.
    INSERT iv_text INTO TABLE mt_all.
    APPEND iv_text TO mt_open.
  ENDMETHOD.

  METHOD take.
    rt = mt_open.
    CLEAR mt_open.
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

    " Accepts DD.MM.YYYY, DD/MM/YYYY, DD-MM-YYYY, YYYYMMDD and - when the
    " eight digits are no date the year-first way - DDMMYYYY. Returns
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


    CLASS-METHODS alpha
      IMPORTING iv_in     TYPE string
                iv_len    TYPE i DEFAULT 0
      RETURNING VALUE(rv) TYPE string.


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
    " ET_LOST: the filled components CS_TO has no place for. They are never
    " dropped in silence - the caller decides what that means.
    CLASS-METHODS copy_like
      IMPORTING is_from  TYPE any
                is_fromx TYPE any
      EXPORTING et_lost  TYPE string_table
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
      " Eight digits are YYYYMMDD. When that is no calendar date the day
      " may lead - 31122026 - and is taken so if it gives one. A date read
      " the wrong way round is worse than a date refused: at Cipla 20112026
      " was read as the year 2011 (CIMMRA, 28.11.2026).
      DATA: lv_asis TYPE d,
            lv_ymd  TYPE d,
            lv_dmy  TYPE d,
            lv_rt   TYPE i.
      lv_asis = lv.
      lv_rt   = lv_asis - 1.
      lv_ymd  = lv_rt + 1.
      IF lv_ymd <> lv_asis.
        lv_dmy = |{ lv+4(4) }{ lv+2(2) }{ lv(2) }|.
        lv_rt  = lv_dmy - 1.
        lv_ymd = lv_rt + 1.
        IF lv_ymd = lv_dmy AND lv_dmy(4) >= '1900'.
          rv = lv_dmy.
        ENDIF.
      ENDIF.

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
    CLEAR et_lost.
    lo_str ?= cl_abap_typedescr=>describe_by_data( is_fromx ).
    LOOP AT lo_str->components INTO DATA(ls_cmp).
      ASSIGN COMPONENT ls_cmp-name OF STRUCTURE is_fromx TO <lv_fx>.
      IF sy-subrc <> 0 OR <lv_fx> IS INITIAL.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_cmp-name OF STRUCTURE is_from TO <lv_f>.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      " A filled value the target has no place for is handed back by name.
      ASSIGN COMPONENT ls_cmp-name OF STRUCTURE cs_tox TO <lv_tx>.
      IF sy-subrc <> 0.
        APPEND CONV string( ls_cmp-name ) TO et_lost.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_cmp-name OF STRUCTURE cs_to TO <lv_t>.
      IF sy-subrc <> 0.
        APPEND CONV string( ls_cmp-name ) TO et_lost.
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
        RAISE EXCEPTION NEW lcx_dl( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 1 ) &&
|{ lx->get_text( ) }|
ELSE |The workbook could not be encoded: { lx->get_text( ) }| ) ).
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
      " s="1": the text format. A cell in the General format turns what
      " is typed into it into a number - 0001001 became 1001 the moment a
      " user changed the cell (M4R, 15.12.2026).
      rv = rv && |<c r="{ lcl_util=>col_letter( lv_col ) }{ iv_row }" s="1" t="s">| &&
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
      " Every column in the text format, the empty cells too: what a user
      " types into a template keeps its leading zeros (bank key, account
      " number, postal code, telephone number, codes like 01).
      |<cols><col min="1" max="16384" width="18" style="1" customWidth="1"/></cols>| &&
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

    " ---- styles: one font; format 0 (General) and format 1 (text, "@" =
    " built-in number format 49), which every cell and column uses -------
    DATA(lv_sty) =
      |<?xml version="1.0" encoding="UTF-8" standalone="yes"?>| &&
      |<styleSheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">| &&
      |<fonts count="1"><font><sz val="11"/><name val="Calibri"/><family val="2"/></font></fonts>| &&
      |<fills count="2"><fill><patternFill patternType="none"/></fill>| &&
      |<fill><patternFill patternType="gray125"/></fill></fills>| &&
      |<borders count="1"><border><left/><right/><top/><bottom/><diagonal/></border></borders>| &&
      |<cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs>| &&
      |<cellXfs count="2"><xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0"/>| &&
      |<xf numFmtId="49" fontId="0" fillId="0" borderId="0" xfId="0" applyNumberFormat="1"/></cellXfs>| &&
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
          EXPORTING iv_text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 2 ) &&
|{ iv_file }| &&
lcl_t=>j( 3 )
ELSE |Cannot read { iv_file } from the PC| ).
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
          EXPORTING iv_text = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ iv_file }| &&
lcl_t=>j( 4 )
ELSE |{ iv_file } could not be converted| ).
      ENDIF.
    ELSE.
      DATA lv_msg TYPE string.
      DATA lv_x   TYPE xstring.
      " MESSAGE addition is mandatory - without it a failed open dumps.
      OPEN DATASET iv_file FOR INPUT IN BINARY MODE MESSAGE lv_msg.
      IF sy-subrc <> 0.
        RAISE EXCEPTION TYPE lcx_dl
          EXPORTING iv_text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 5 ) &&
|{ iv_file }| &&
lcl_t=>j( 6 ) &&
|{ lv_msg }|
ELSE |Cannot open { iv_file } on the server: { lv_msg }| ).
      ENDIF.
      READ DATASET iv_file INTO lv_x.
      CLOSE DATASET iv_file.
      rv = lv_x.
    ENDIF.

    IF rv IS INITIAL.
      RAISE EXCEPTION TYPE lcx_dl EXPORTING iv_text = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ iv_file }| &&
lcl_t=>j( 7 )
ELSE |{ iv_file } is empty| ).
    ENDIF.
  ENDMETHOD.

  METHOD sheet_rows.
    DATA(lo_data) = io_xl->if_fdt_doc_spreadsheet~get_itab_from_worksheet(
                      worksheet_name = iv_name ).
    FIELD-SYMBOLS <lt_tab> TYPE STANDARD TABLE.
    ASSIGN lo_data->* TO <lt_tab>.
    IF <lt_tab> IS NOT ASSIGNED.
      RAISE EXCEPTION TYPE lcx_dl
        EXPORTING iv_text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 8 ) &&
|{ iv_name }| &&
lcl_t=>j( 9 )
ELSE |Tab "{ iv_name }" could not be converted| ).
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
          EXPORTING iv_text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 10 ) &&
|{ lx->get_text( ) }|
ELSE |Workbook cannot be parsed: { lx->get_text( ) }| ).
    ENDTRY.

    DATA lt_names TYPE if_fdt_doc_spreadsheet=>t_worksheet_names.
    lo_xl->if_fdt_doc_spreadsheet~get_worksheet_names( IMPORTING worksheet_names = lt_names ).
    IF lt_names IS INITIAL.
      RAISE EXCEPTION TYPE lcx_dl
        EXPORTING iv_text = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ iv_file }| &&
lcl_t=>j( 11 )
ELSE |{ iv_file } contains no worksheet| ).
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
    " does a title line above the headings. Where two tabs are equally good
    " the one named for the scenario is taken.
    CONSTANTS lc_scan TYPE i VALUE 10.
    DATA lv_hit  TYPE string.
    DATA lt_hit  TYPE tt_row.
    DATA lv_best TYPE i.
    DATA lv_hrow TYPE i.
    IF it_want IS NOT INITIAL.
      LOOP AT lt_names INTO DATA(lv_n2).
        DATA(lt_r) = sheet_rows( io_xl = lo_xl iv_name = lv_n2 ).
        DATA(lv_max) = COND i( WHEN lines( lt_r ) < lc_scan THEN lines( lt_r )
                               ELSE lc_scan ).
        DO lv_max TIMES.
          DATA(lv_r)  = sy-index.
          DATA(lv_sc) = score( it_head = lt_r[ lv_r ]-cells it_want = it_want ).
          IF lv_sc > lv_best
          OR ( lv_sc > 0 AND lv_sc = lv_best AND lv_n2 = lv_named AND lv_hit <> lv_named ).
            lv_best = lv_sc.
            lv_hit  = lv_n2.
            lt_hit  = lt_r.
            lv_hrow = lv_r.
          ENDIF.
        ENDDO.
      ENDLOOP.
    ENDIF.

    " No tab recognisable by its headings - fall back to the name, then to
    " the only tab there is, and to IV_SKIP for the heading row.
    IF lv_best = 0.
      CLEAR lt_hit.
      lv_hit  = lv_named.
      lv_hrow = iv_skip.
      " A workbook this program did not write may name its tab anything:
      " the first tab is the one read.
      IF lv_hit IS INITIAL.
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
        EXPORTING iv_text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 12 ) &&
|{ iv_sheet }| &&
lcl_t=>j( 13 )
ELSE |No tab in this workbook carries the columns of "{ iv_sheet }". | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 14 ) &&
|{ lv_have }|
ELSE |Tabs found: { lv_have }| ).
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
          CLEAR lv_hc.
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
* LCL_CAT - the fields the program knows
*   Built at runtime, not typed in: for every part of the master record
*   the fields of its database table that the API structure also carries.
*   A field added to KNA1 and to the API structure (an append for a new
*   custom field) is therefore picked up without a change here.
*----------------------------------------------------------------------*
CLASS lcl_cat DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-METHODS groups RETURNING VALUE(rt) TYPE tt_gdef.
    CLASS-METHODS grp
      IMPORTING iv_grp    TYPE ty_grp
      RETURNING VALUE(rs) TYPE ty_gdef.
    CLASS-METHODS all RETURNING VALUE(rt) TYPE tt_fld.
    CLASS-METHODS by_name
      IMPORTING iv_name   TYPE string
      RETURNING VALUE(rs) TYPE ty_fld.
    " The other TABLE-FIELD names a field is known by (LFA1-NAME1 for
    " ADRC-NAME1, LFBK-DTAWS for LFA1-DTAWS): shown where the fields are
    " chosen, so a field is found under the name the LSMW template has.
    CLASS-METHODS also
      IMPORTING iv_name   TYPE string
      RETURNING VALUE(rv) TYPE string.
    " A heading from a file: TABLE-FIELD, a field name alone where it is
    " unique, or one of the names the LSMW files used.
    "   EV_NOTE  the heading was read through its meaning in the LSMW files
    "   EV_SKIP  an LSMW screen-control column - no data, to be ignored
    "   ET_ALT   with EV_ERR: the fields a name stands for in several tables
    "            - the caller may know which one the file means
    "   EV_LSMW  with ET_ALT: the one of them the LSMW files meant by it
    CLASS-METHODS resolve
      IMPORTING iv_head TYPE string
      EXPORTING es_fld  TYPE ty_fld
                ev_err  TYPE string
                ev_note TYPE string
                ev_skip TYPE abap_bool
                et_alt  TYPE string_table
                ev_lsmw TYPE string.
    " The number column: KNA1-KUNNR or LFA1-LIFNR.
    CLASS-METHODS num_name RETURNING VALUE(rv) TYPE string.
    "! A field taken out of the program on the customer's decision: not
    "! offered, not taken from a saved choice, and refused in a file with
    "! its reason.
    CLASS-METHODS retired
      IMPORTING iv_name   TYPE clike
      RETURNING VALUE(rv) TYPE abap_bool.
    " An address field of the API (BAPIAD1VL name) that goes to the business
    " partner's own data, not to its address: name, search terms, title.
    CLASS-METHODS own_of_bp
      IMPORTING iv_api    TYPE string
      RETURNING VALUE(rv) TYPE abap_bool.
    " The heading of a partner function's partner number.
    CLASS-METHODS partner_name RETURNING VALUE(rv) TYPE string.
    "! The fields of a customer's sales area that hang on an organisational
    "! unit: the sales office is assigned to the sales area (TVKBZ), the
    "! sales group to the sales office (TVBVK), the delivering plant to
    "! sales organization and distribution channel (TVKWZ). None for a
    "! supplier.
    CLASS-METHODS org_fields RETURNING VALUE(rt) TYPE string_table.
    " The headings that identify an entry of a group: its parent's keys
    " and its own (the number column is not included).
    CLASS-METHODS key_names
      IMPORTING iv_grp    TYPE ty_grp
      RETURNING VALUE(rt) TYPE string_table.
    " A key that may be blank - the dunning area, the vendor sub-range and
    " plant of a partner function, a partner function's counter. Its column
    " need not be in the file: without it the key is the blank one.
    CLASS-METHODS key_optional
      IMPORTING iv_name   TYPE string
      RETURNING VALUE(rv) TYPE abap_bool.
    " A repeating part every key of its own may be blank for (dunning data).
    CLASS-METHODS keys_optional
      IMPORTING iv_grp    TYPE ty_grp
      RETURNING VALUE(rv) TYPE abap_bool.
    " The group a key belongs to and the groups a repeating group hangs on.
    CLASS-METHODS root_of
      IMPORTING iv_grp    TYPE ty_grp
      RETURNING VALUE(rv) TYPE ty_grp.
    " A part of the business partner itself (BUT000, BUT0ID, BUT100).
    CLASS-METHODS is_bp
      IMPORTING iv_grp    TYPE ty_grp
      RETURNING VALUE(rv) TYPE abap_bool.
  PRIVATE SECTION.
    CLASS-DATA mt_fld  TYPE tt_fld.
    CLASS-DATA mt_gdef TYPE tt_gdef.
    TYPES: BEGIN OF ty_alias,
             alias TYPE string,
             name  TYPE string,
           END OF ty_alias.
    CLASS-DATA mt_alias TYPE SORTED TABLE OF ty_alias WITH UNIQUE KEY alias.
    " Fields of a master table the program does not offer, and why - a
    " custom field appended to KNA1 but not to the API, for instance.
    TYPES: BEGIN OF ty_why,
             name TYPE string,
             text TYPE string,
           END OF ty_why.
    CLASS-DATA mt_why TYPE HASHED TABLE OF ty_why WITH UNIQUE KEY name.
    " The column names of CCEJ's LSMW objects (generated, see ADD_ALIAS):
    " the ones with a field here, the ones this program cannot take with
    " the reason, and the screen-control columns that carried no data.
    CLASS-DATA mt_lsmw TYPE SORTED TABLE OF ty_alias WITH UNIQUE KEY alias.
    TYPES: BEGIN OF ty_lnote,
             name TYPE string,
             code TYPE string,
             tgt  TYPE string,
           END OF ty_lnote,
           tt_lnote TYPE STANDARD TABLE OF ty_lnote WITH EMPTY KEY.
    CLASS-DATA mt_lnote TYPE HASHED TABLE OF ty_lnote WITH UNIQUE KEY name.
    CLASS-DATA mt_lskip TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    CLASS-METHODS lsmw_text
      IMPORTING is_n      TYPE ty_lnote
                iv_head   TYPE string
      RETURNING VALUE(rv) TYPE string.

    CLASS-METHODS build.
    CLASS-METHODS add_table IMPORTING is_g TYPE ty_gdef.
    CLASS-METHODS add_addr.
    CLASS-METHODS add_dsd.
    "! The invoice summary data of Japan (ISJPHIERARCHY) - customer only,
    "! with the company code data; written after the save
    "! (LCL_UL=>ISJ_DIRECT). Offered only where the system has the table.
    CLASS-METHODS add_isj.
    "! The risk class of SAP Credit Management (UKMBP_CMS-RISK_CLASS) -
    "! customer only, written after the save (LCL_UL=>UKM_DIRECT).
    CLASS-METHODS add_ukm.
    CLASS-METHODS add_comm.
    CLASS-METHODS add_text.
    CLASS-METHODS add_alias.
    CLASS-METHODS add_bp_gen.
    CLASS-METHODS add_bp_id.
    CLASS-METHODS add_bp_role.
    " The structure a path of CVIS_EI_EXTERN leads to (a table's line), and
    " the names of its components - IV_ELEM: the elementary ones only.
    CLASS-METHODS path_type
      IMPORTING iv_path   TYPE string
      RETURNING VALUE(ro) TYPE REF TO cl_abap_structdescr.
    CLASS-METHODS path_names
      IMPORTING iv_path   TYPE string
                iv_elem   TYPE abap_bool DEFAULT abap_false
      RETURNING VALUE(rt) TYPE string_table.
    CLASS-METHODS ddic
      IMPORTING iv_tab    TYPE clike
      RETURNING VALUE(rt) TYPE ddfields.
    CLASS-METHODS comps
      IMPORTING iv_struc  TYPE clike
      RETURNING VALUE(rt) TYPE string_table.
    CLASS-METHODS from_dfies
      IMPORTING is_d      TYPE dfies
                iv_grp    TYPE ty_grp
                iv_api    TYPE clike
      RETURNING VALUE(rs) TYPE ty_fld.
    CLASS-METHODS add
      IMPORTING is_f TYPE ty_fld.
    " The fields of a part's DATA structure, read from CVIS_EI_EXTERN itself.
    CLASS-METHODS api_path
      IMPORTING iv_grp    TYPE ty_grp
      RETURNING VALUE(rv) TYPE string.
    " IV_X: the change flags (DATAX) instead of the values (DATA).
    CLASS-METHODS path_comps
      IMPORTING iv_grp    TYPE ty_grp
                iv_x      TYPE abap_bool DEFAULT abap_false
      RETURNING VALUE(rt) TYPE string_table.
ENDCLASS.


CLASS lcl_cat IMPLEMENTATION.

  METHOD groups.
    IF mt_gdef IS INITIAL.
      IF gc_side = 'C'.
        mt_gdef = VALUE #(
          ( grp = 'CENT' tab = 'KNA1' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 15 )
ELSE 'General data' ) api = 'CMDS_EI_VMD_CENTRAL_DATA' numfld = 'KUNNR' )
          ( grp = 'ADDR' tab = 'ADRC' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 16 )
ELSE 'Name and address' ) )
          ( grp = 'COMM' tab = 'ADR2' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 17 )
ELSE 'Telephone, fax, e-mail' ) )
          ( grp = 'TXTC' tab = 'STXH' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 18 )
ELSE 'Texts - general' ) )
          ( grp = 'COMP' tab = 'KNB1' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 19 )
ELSE 'Company code' ) keys = 'BUKRS' api = 'CMDS_EI_COMPANY_DATA' numfld = 'KUNNR' )
          ( grp = 'TXTB' tab = 'STXH' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 20 )
ELSE 'Texts - company code' ) parent = 'COMP' )
          ( grp = 'SALE' tab = 'KNVV' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 21 )
ELSE 'Sales area' ) keys = 'VKORG VTWEG SPART' api = 'CMDS_EI_SALES_DATA' numfld = 'KUNNR' )
          ( grp = 'TXTS' tab = 'STXH' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 22 )
ELSE 'Texts - sales area' ) parent = 'SALE' )
          ( grp = 'TAXI' tab = 'KNVI' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 23 )
ELSE 'Tax classification' ) rep = abap_true keys = 'ALAND TATYP' api = 'CMDS_EI_TAX_IND_DATA' numfld = 'KUNNR' )
          ( grp = 'PART' tab = 'KNVP' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 24 )
ELSE 'Partner functions' ) rep = abap_true parent = 'SALE' keys = 'PARVW PARZA' api = 'CMDS_EI_FUNCTIONS_DATA' numfld = 'KUNNR' )
          ( grp = 'UNLD' tab = 'KNVA' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 25 )
ELSE 'Unloading points' ) rep = abap_true keys = 'ABLAD' api = 'CMDS_EI_LOADING_DATA' numfld = 'KUNNR' )
          ( grp = 'BANK' tab = 'KNBK' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 26 )
ELSE 'Bank details' ) rep = abap_true keys = 'BANKS BANKL BANKN' api = 'CVIS_EI_BANKDETAIL_DATA' numfld = 'KUNNR' )
          ( grp = 'CONT' tab = 'KNVK' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 27 )
ELSE 'Contact persons' ) rep = abap_true keys = 'PARNR' api = 'CMDS_EI_CONTACTS_DATA' numfld = 'KUNNR' )
          ( grp = 'DUNN' tab = 'KNB5' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 28 )
ELSE 'Dunning data' ) rep = abap_true parent = 'COMP' keys = 'MABER' api = 'CMDS_EI_DUNNING_DATA' numfld = 'KUNNR' )
          ( grp = 'WTAX' tab = 'KNBW' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 29 )
ELSE 'Withholding tax' ) rep = abap_true parent = 'COMP' keys = 'WITHT' api = 'CMDS_EI_WTAX_DATA' numfld = 'KUNNR' )
          " The business partner's own data - what the tables above do not
          " hold. Read by the partner's number (see LCL_DB=>LOAD_BP).
          ( grp = 'BPGN' tab = 'BUT000' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 30 )
ELSE 'BP general data' ) numfld = 'PARTNER' )
          ( grp = 'BPID' tab = 'BUT0ID' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 31 )
ELSE 'BP identification numbers' ) rep = abap_true keys = 'TYPE IDNUMBER' numfld = 'PARTNER' )
          ( grp = 'BPRL' tab = 'BUT100' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 32 )
ELSE 'BP roles' ) rep = abap_true keys = 'RLTYP' numfld = 'PARTNER' ) ).
      ELSE.
        mt_gdef = VALUE #(
          ( grp = 'CENT' tab = 'LFA1' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 15 )
ELSE 'General data' ) api = 'VMDS_EI_VMD_CENTRAL_DATA' numfld = 'LIFNR' )
          ( grp = 'ADDR' tab = 'ADRC' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 16 )
ELSE 'Name and address' ) )
          ( grp = 'COMM' tab = 'ADR2' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 17 )
ELSE 'Telephone, fax, e-mail' ) )
          ( grp = 'TXTC' tab = 'STXH' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 18 )
ELSE 'Texts - general' ) )
          ( grp = 'COMP' tab = 'LFB1' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 19 )
ELSE 'Company code' ) keys = 'BUKRS' api = 'VMDS_EI_COMPANY_DATA' numfld = 'LIFNR' )
          ( grp = 'TXTB' tab = 'STXH' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 20 )
ELSE 'Texts - company code' ) parent = 'COMP' )
          ( grp = 'PURC' tab = 'LFM1' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 33 )
ELSE 'Purchasing organization' ) keys = 'EKORG' api = 'VMDS_EI_PURCHASING_DATA' numfld = 'LIFNR' )
          ( grp = 'TXTS' tab = 'STXH' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 34 )
ELSE 'Texts - purchasing organization' ) parent = 'PURC' )
          ( grp = 'PART' tab = 'WYT3' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 24 )
ELSE 'Partner functions' ) rep = abap_true parent = 'PURC' keys = 'LTSNR WERKS PARVW PARZA' api = 'VMDS_EI_FUNCTIONS_DATA' numfld = 'LIFNR' )
          ( grp = 'BANK' tab = 'LFBK' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 26 )
ELSE 'Bank details' ) rep = abap_true keys = 'BANKS BANKL BANKN' api = 'CVIS_EI_BANKDETAIL_DATA' numfld = 'LIFNR' )
          ( grp = 'CONT' tab = 'KNVK' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 27 )
ELSE 'Contact persons' ) rep = abap_true keys = 'PARNR' api = 'VMDS_EI_CONTACTS_DATA' numfld = 'LIFNR' )
          ( grp = 'DUNN' tab = 'LFB5' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 28 )
ELSE 'Dunning data' ) rep = abap_true parent = 'COMP' keys = 'MABER' api = 'VMDS_EI_DUNNING_DATA' numfld = 'LIFNR' )
          ( grp = 'WTAX' tab = 'LFBW' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 29 )
ELSE 'Withholding tax' ) rep = abap_true parent = 'COMP' keys = 'WITHT' api = 'VMDS_EI_WTAX_DAT' numfld = 'LIFNR' )
          " The business partner's own data - what the tables above do not
          " hold. Read by the partner's number (see LCL_DB=>LOAD_BP).
          ( grp = 'BPGN' tab = 'BUT000' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 30 )
ELSE 'BP general data' ) numfld = 'PARTNER' )
          ( grp = 'BPID' tab = 'BUT0ID' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 31 )
ELSE 'BP identification numbers' ) rep = abap_true keys = 'TYPE IDNUMBER' numfld = 'PARTNER' )
          ( grp = 'BPRL' tab = 'BUT100' text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 32 )
ELSE 'BP roles' ) rep = abap_true keys = 'RLTYP' numfld = 'PARTNER' ) ).
      ENDIF.
    ENDIF.
    rt = mt_gdef.
  ENDMETHOD.

  METHOD grp.
    DATA(lt_g) = groups( ).
    READ TABLE lt_g INTO rs WITH KEY grp = iv_grp.
  ENDMETHOD.

  METHOD root_of.
    " The single-valued part an entry belongs to: a partner function to its
    " sales area, a dunning entry to its company code, everything without a
    " parent to the general data.
    DATA(ls_g) = grp( iv_grp ).
    rv = COND #( WHEN ls_g-parent IS NOT INITIAL THEN ls_g-parent
                 WHEN ls_g-rep = abap_true    THEN 'CENT'
                 ELSE iv_grp ).
  ENDMETHOD.

  METHOD own_of_bp.
    rv = xsdbool( iv_api = `NAME` OR iv_api = `NAME_2` OR iv_api = `NAME_3` OR iv_api = `NAME_4`
               OR iv_api = `SORT1` OR iv_api = `SORT2` OR iv_api = `TITLE` ).
  ENDMETHOD.

  METHOD num_name.
    rv = COND #( WHEN gc_side = 'C' THEN `KNA1-KUNNR` ELSE `LFA1-LIFNR` ).
  ENDMETHOD.

  METHOD org_fields.
    IF gc_side = 'C'.
      rt = VALUE #( ( `KNVV-VKBUR` ) ( `KNVV-VKGRP` ) ( `KNVV-VWERK` ) ).
    ENDIF.
  ENDMETHOD.

  METHOD partner_name.
    rv = COND #( WHEN gc_side = 'C' THEN `KNVP-PARTNER` ELSE `WYT3-PARTNER` ).
  ENDMETHOD.

  METHOD key_optional.
    rv = xsdbool( iv_name = `KNB5-MABER` OR iv_name = `LFB5-MABER`
               OR iv_name = `WYT3-LTSNR` OR iv_name = `WYT3-WERKS`
               OR iv_name = `KNVP-PARZA` OR iv_name = `WYT3-PARZA` ).
  ENDMETHOD.

  METHOD keys_optional.
    DATA(ls_g) = grp( iv_grp ).
    IF ls_g-rep = abap_false OR ls_g-keys IS INITIAL.
      RETURN.
    ENDIF.
    rv = abap_true.
    SPLIT ls_g-keys AT ` ` INTO TABLE DATA(lt_k).
    LOOP AT lt_k INTO DATA(lv_k).
      IF key_optional( |{ ls_g-tab }-{ lv_k }| ) = abap_false.
        rv = abap_false.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD key_names.
    DATA(ls_g) = grp( iv_grp ).
    IF ls_g-parent IS NOT INITIAL.
      rt = key_names( ls_g-parent ).
    ENDIF.
    IF ls_g-keys IS NOT INITIAL.
      SPLIT ls_g-keys AT ` ` INTO TABLE DATA(lt_k).
      LOOP AT lt_k INTO DATA(lv_k).
        APPEND |{ ls_g-tab }-{ lv_k }| TO rt.
      ENDLOOP.
    ENDIF.
  ENDMETHOD.

  METHOD all.
    IF mt_fld IS INITIAL.
      build( ).
    ENDIF.
    rt = mt_fld.
  ENDMETHOD.

  METHOD by_name.
    IF mt_fld IS INITIAL.
      build( ).
    ENDIF.
    READ TABLE mt_fld INTO rs WITH KEY name = iv_name.
  ENDMETHOD.

  METHOD also.
    CLEAR rv.
    IF mt_fld IS INITIAL.
      build( ).
    ENDIF.
    LOOP AT mt_alias INTO DATA(ls_a) WHERE name = iv_name.
      IF ls_a-alias NS '-'.
        CONTINUE.
      ENDIF.
      rv = COND #( WHEN rv IS INITIAL THEN ls_a-alias ELSE |{ rv }, { ls_a-alias }| ).
    ENDLOOP.
  ENDMETHOD.

  METHOD add.
    IF line_exists( mt_fld[ name = is_f-name ] ).
      RETURN.
    ENDIF.
    " A field taken out of the program is not offered, and a file that
    " still has its column is told why (see RETIRED).
    IF retired( is_f-name ) = abap_true.
      INSERT VALUE #( name = is_f-name
                      text = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ is_f-name }| &&
lcl_t=>j( 35 )
ELSE |{ is_f-name } is not maintained by this program any more. | ) &&
                             COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 36 )
ELSE |The "data line" fields of the old address screen are discontinued in S/4HANA (taken out 16.12.2026). | ) &&
                             COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 37 )
ELSE |Remove the column or leave it empty| ) ) INTO TABLE mt_why.
      RETURN.
    ENDIF.
    APPEND is_f TO mt_fld.
  ENDMETHOD.

  METHOD retired.
    " The "data line" of the ECC address screen and what stood next to it:
    " ADRC-EXTENSION1 / -EXTENSION2 (data line, telebox) and the data line /
    " teletex number of the customer / supplier itself. The BP screens of
    " S/4HANA have no such fields and the business partner interface has
    " no place for them; written past it, the value never showed where the
    " users look ("NOT taken over", CCBJI, M4R, 10. - 16.12.2026). Taken
    " out on CCBJI's decision of 16.12.2026 - for both programs.
    DATA(lv_n) = to_upper( condense( iv_name ) ).
    rv = xsdbool( lv_n = `ADRC-EXTENSION1` OR lv_n = `ADRC-EXTENSION2`
               OR lv_n = `LFA1-DATLT` OR lv_n = `LFA1-TELTX`
               OR lv_n = `KNA1-DATLT` OR lv_n = `KNA1-TELTX` ).
  ENDMETHOD.

  METHOD ddic.
    DATA lo_t TYPE REF TO cl_abap_typedescr.
    cl_abap_typedescr=>describe_by_name(
      EXPORTING  p_name         = iv_tab
      RECEIVING  p_descr_ref    = lo_t
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2 ).
    IF sy-subrc <> 0 OR lo_t->kind <> cl_abap_typedescr=>kind_struct.
      RETURN.
    ENDIF.
    DATA(lo_s) = CAST cl_abap_structdescr( lo_t ).
    lo_s->get_ddic_field_list(
      EXPORTING  p_langu      = sy-langu
      RECEIVING  p_field_list = rt
      EXCEPTIONS not_found    = 1
                 no_ddic_type = 2
                 OTHERS       = 3 ).
    IF sy-subrc <> 0.
      CLEAR rt.
    ENDIF.
  ENDMETHOD.

  METHOD comps.
    DATA lo_t TYPE REF TO cl_abap_typedescr.
    cl_abap_typedescr=>describe_by_name(
      EXPORTING  p_name         = iv_struc
      RECEIVING  p_descr_ref    = lo_t
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2 ).
    IF sy-subrc <> 0 OR lo_t->kind <> cl_abap_typedescr=>kind_struct.
      RETURN.
    ENDIF.
    " The included view: the components of an append or include structure
    " are listed as components of their own, which is how a custom field
    " added through an append shows up.
    DATA(lt_c) = CAST cl_abap_structdescr( lo_t )->get_included_view( ).
    LOOP AT lt_c INTO DATA(ls_c).
      APPEND CONV string( ls_c-name ) TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD api_path.
    " Where the upload writes a part's fields, from CVIS_EI_EXTERN down to
    " the DATA structure. LCL_UL=>LINE_OF builds the same paths.
    DATA(lv_root) = COND string( WHEN gc_side = 'C' THEN `CUSTOMER` ELSE `VENDOR` ).
    DATA(lv_area) = COND string( WHEN gc_side = 'C' THEN `SALES_DATA-SALES` ELSE `PURCHASING_DATA-PURCHASING` ).
    rv = SWITCH #( iv_grp
           WHEN 'CENT' THEN |{ lv_root }-CENTRAL_DATA-CENTRAL-DATA|
           WHEN 'COMP' THEN |{ lv_root }-COMPANY_DATA-COMPANY-DATA|
           WHEN 'SALE' OR 'PURC' THEN |{ lv_root }-{ lv_area }-DATA|
           WHEN 'TAXI' THEN |{ lv_root }-CENTRAL_DATA-TAX_IND-TAX_IND-DATA|
           WHEN 'UNLD' THEN |{ lv_root }-CENTRAL_DATA-LOADING-LOADING-DATA|
           WHEN 'BANK' THEN |{ lv_root }-CENTRAL_DATA-BANKDETAIL-BANKDETAILS-DATA|
           WHEN 'CONT' THEN |{ lv_root }-CENTRAL_DATA-CONTACT-CONTACTS-DATA|
           WHEN 'PART' THEN |{ lv_root }-{ lv_area }-FUNCTIONS-FUNCTIONS-DATA|
           WHEN 'DUNN' THEN |{ lv_root }-COMPANY_DATA-COMPANY-DUNNING-DUNNING-DATA|
           WHEN 'WTAX' THEN |{ lv_root }-COMPANY_DATA-COMPANY-WTAX_TYPE-WTAX_TYPE-DATA|
           ELSE `` ).
  ENDMETHOD.

  METHOD path_comps.
    DATA(lv_path) = api_path( iv_grp ).
    IF lv_path IS INITIAL.
      RETURN.
    ENDIF.
    IF iv_x = abap_true.
      lv_path = |{ lv_path }X|.                  " ...-DATA -> ...-DATAX
    ENDIF.
    DATA lo_t TYPE REF TO cl_abap_typedescr.
    cl_abap_typedescr=>describe_by_name(
      EXPORTING  p_name         = 'CVIS_EI_EXTERN'
      RECEIVING  p_descr_ref    = lo_t
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2 ).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    SPLIT lv_path AT `-` INTO TABLE DATA(lt_p).
    LOOP AT lt_p INTO DATA(lv_p).
      IF lo_t->kind = cl_abap_typedescr=>kind_table.
        lo_t = CAST cl_abap_tabledescr( lo_t )->get_table_line_type( ).
      ENDIF.
      IF lo_t->kind <> cl_abap_typedescr=>kind_struct.
        RETURN.
      ENDIF.
      DATA lo_d TYPE REF TO cl_abap_datadescr.
      CLEAR lo_d.
      CAST cl_abap_structdescr( lo_t )->get_component_type(
        EXPORTING  p_name                 = lv_p
        RECEIVING  p_descr_ref            = lo_d
        EXCEPTIONS component_not_found    = 1
                   unsupported_input_type = 2
                   OTHERS                 = 3 ).
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
      lo_t = lo_d.
    ENDLOOP.
    IF lo_t->kind <> cl_abap_typedescr=>kind_struct.
      RETURN.
    ENDIF.
    DATA(lt_c) = CAST cl_abap_structdescr( lo_t )->get_included_view( ).
    LOOP AT lt_c INTO DATA(ls_c).
      APPEND CONV string( ls_c-name ) TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD from_dfies.
    rs-name     = |{ is_d-tabname }-{ is_d-fieldname }|.
    rs-grp      = iv_grp.
    rs-tab      = is_d-tabname.
    rs-fld      = is_d-fieldname.
    rs-api      = iv_api.
    rs-text     = COND #( WHEN is_d-scrtext_l IS NOT INITIAL THEN is_d-scrtext_l
                          ELSE is_d-fieldtext ).
    rs-rollname = is_d-rollname.
    rs-convexit = is_d-convexit.
    rs-inttype  = is_d-inttype.
    rs-leng     = is_d-leng.
    rs-decimals = is_d-decimals.
    rs-lower    = xsdbool( is_d-lowercase IS NOT INITIAL ).
    rs-checktab = is_d-checktable.
    rs-domname  = is_d-domname.
    rs-valexi   = xsdbool( is_d-valexi IS NOT INITIAL ).
    " An amount is stored with the decimal places of its field, whatever
    " its currency has: 10,000 JPY stands in the table as 100.00. The
    " currency it belongs to is named by the field's reference.
    IF is_d-datatype = 'CURR'.
      rs-curtab = is_d-reftable.
      rs-curfld = is_d-reffield.
    ENDIF.
  ENDMETHOD.

  METHOD add_table.
    DATA(lt_db) = ddic( is_g-tab ).
    IF lt_db IS INITIAL.
      RETURN.
    ENDIF.
    DATA lt_api TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    DATA(lt_c) = comps( is_g-api ).
    IF lt_c IS INITIAL.
      " The structure name gave nothing (a name that differs in this
      " release): take the fields from the place the upload writes them
      " to, so no part is left without its fields.
      lt_c = path_comps( is_g-grp ).
    ENDIF.
    LOOP AT lt_c INTO DATA(lv_c).
      INSERT lv_c INTO TABLE lt_api.
    ENDLOOP.
    " The change flags. A value whose field has no flag is not taken by the
    " API on a change - a custom field appended to the DATA structure but
    " not to the DATAX one. Empty when the structure cannot be read: then
    " the flags are not checked.
    DATA lt_apix TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT path_comps( iv_grp = is_g-grp iv_x = abap_true ) INTO DATA(lv_cx).
      INSERT lv_cx INTO TABLE lt_apix.
    ENDLOOP.

    " ---- the general data's name and address fields (see below)
    DATA(lt_adrf) = VALUE string_table( ( `NAME1` ) ( `NAME2` ) ( `NAME3` ) ( `NAME4` ) ( `SORTL` )
                                        ( `STRAS` ) ( `ORT01` ) ( `ORT02` ) ( `PSTLZ` ) ( `PSTL2` )
                                        ( `PFACH` ) ( `REGIO` ) ( `LAND1` ) ( `SPRAS` ) ( `LZONE` )
                                        ( `TELF1` ) ( `TELFX` ) ( `ANRED` ) ).

    " ---- keys: the number on the general data, the group's own keys here
    DATA lt_key TYPE SORTED TABLE OF fieldname WITH UNIQUE KEY table_line.
    IF is_g-keys IS NOT INITIAL.
      SPLIT is_g-keys AT ` ` INTO TABLE DATA(lt_k).
      LOOP AT lt_k INTO DATA(lv_k).
        INSERT CONV fieldname( lv_k ) INTO TABLE lt_key.
      ENDLOOP.
    ENDIF.

    LOOP AT lt_db INTO DATA(ls_d) WHERE datatype <> 'CLNT'.
      DATA(ls_f) = from_dfies( is_d = ls_d iv_grp = is_g-grp iv_api = ls_d-fieldname ).
      " The address number is given by SAP when the address is created; it
      " is in the API structure, but it is nothing a file can set (CCBJI,
      " 10.12.2026: LFA1-ADRNR in a creation file).
      IF is_g-grp = 'CENT' AND ls_d-fieldname = 'ADRNR'.
        INSERT VALUE #( name = ls_f-name
                        text = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_f-name }| &&
lcl_t=>j( 38 )
ELSE |{ ls_f-name } is the address number SAP assigns - it cannot be set from a file. | ) &&
                               COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 39 )
ELSE |Remove the column| ) ) INTO TABLE mt_why.
        CONTINUE.
      ENDIF.
      IF ls_d-fieldname = is_g-numfld.
        IF is_g-grp = 'CENT'.
          ls_f-key  = abap_true.
          ls_f-must = abap_true.
          add( ls_f ).
        ENDIF.
        CONTINUE.
      ENDIF.
      IF line_exists( lt_key[ table_line = ls_d-fieldname ] ).
        ls_f-key  = abap_true.
        ls_f-must = abap_true.
        add( ls_f ).
        CONTINUE.
      ENDIF.
      IF ls_d-keyflag = abap_true.
        " A key the API does not take as data (the vendor partner
        " function's plant, for instance) stays out of the data fields.
        CONTINUE.
      ENDIF.
      " The last and first name of a contact person are not in the API's
      " contact data: in S/4HANA they are the names of the contact's own
      " business partner (a person). Offered all the same (CCBJI, missing
      " in Choose fields, 14.12.2026): a new contact person is created from
      " them (LCL_UL=>TAKE_CONTACTS), an existing one is renamed on its
      " business partner (LCL_UL=>CPN_DIRECT).
      IF is_g-grp = 'CONT' AND ( ls_d-fieldname = 'NAME1' OR ls_d-fieldname = 'NAMEV' ).
        ls_f-cpn = abap_true.
        add( ls_f ).
        CONTINUE.
      ENDIF.
      " The name and address of a customer / supplier are its business
      " partner's address in S/4HANA; CVI writes KNA1 / LFA1 from it. Two of
      " these fields (district ORT02, transport zone LZONE) are still in the
      " API's central data - offered there, a value went past the address
      " that decides. Their columns are read as the address fields (see
      " ADD_ALIAS: KNA1-ORT02 is ADRC-CITY2).
      IF is_g-grp = 'CENT' AND line_exists( lt_adrf[ table_line = CONV string( ls_d-fieldname ) ] ).
        CONTINUE.
      ENDIF.
      IF NOT line_exists( lt_api[ table_line = CONV string( ls_d-fieldname ) ] ).
        INSERT VALUE #( name = ls_f-name
                        text = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_f-name }| &&
lcl_t=>j( 40 ) &&
|{ is_g-tab }| &&
lcl_t=>j( 41 )
ELSE |{ ls_f-name } is in { is_g-tab } but not in the API structure | ) &&
                               COND string( WHEN lcl_t=>ja = abap_true
THEN |{ api_path( is_g-grp ) }| &&
lcl_t=>j( 42 )
ELSE |{ api_path( is_g-grp ) } - SAP cannot write it through the business | ) &&
                               COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 43 )
ELSE |partner API. For a custom field: append it to that structure and to | ) &&
                               COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 44 )
ELSE |its change-flag structure (DATAX) as well| ) ) INTO TABLE mt_why.
        CONTINUE.
      ENDIF.
      IF lt_apix IS NOT INITIAL AND NOT line_exists( lt_apix[ table_line = CONV string( ls_d-fieldname ) ] ).
        INSERT VALUE #( name = ls_f-name
                        text = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_f-name }| &&
lcl_t=>j( 45 )
ELSE |{ ls_f-name } is in the API structure but has no change flag in | ) &&
                               COND string( WHEN lcl_t=>ja = abap_true
THEN |{ api_path( is_g-grp ) }| &&
lcl_t=>j( 46 )
ELSE |{ api_path( is_g-grp ) }X - SAP would ignore the value. Append the | ) &&
                               COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 47 )
ELSE |field to the change-flag structure as well (type BAPIUPDATE)| ) ) INTO TABLE mt_why.
        CONTINUE.
      ENDIF.
      add( ls_f ).
    ENDLOOP.

    " The customer's partner function names its partner in KUNN2, LIFNR,
    " PERNR or PARNR depending on the function; the API takes one number.
    " The supplier's names it in LIFN2, PERNR or PARNR. Until 08.12.2026
    " only the customer program had the field: a supplier's partner function
    " could be named by its keys but not be given its partner (CCBJI:
    " "WYT3-PARVW, WYT3-PARZA are missing" - with them, the partner).
    IF is_g-grp = 'CENT'.
      add_dsd( ).
      add_ukm( ).
    ENDIF.
    IF is_g-grp = 'COMP'.
      add_isj( ).
    ENDIF.
    IF is_g-grp = 'PART'.
      DATA(ls_p) = VALUE ty_fld( name = partner_name( ) grp = 'PART' tab = is_g-tab
                                 api = 'PARTNER' rollname = 'GPANR' inttype = 'C' leng = 10
                                 text = COND #( WHEN gc_side = 'C'
                                                THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 48 )
ELSE `Partner number (customer, supplier, personnel or contact)` )
                                                ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 49 )
ELSE `Partner number (supplier, personnel or contact)` ) ) ).
      add( ls_p ).
    ENDIF.
  ENDMETHOD.

  METHOD add_dsd.
    " SAP Direct Store Delivery: the transportation planning point of a
    " driver, who is a customer (XD02, tab of DSD route planning, table
    " /DSD/RP_DRVTPLST - LSMW object XD02_CCEJ_TPPT, column TPLST_01).
    " Classed with ORTEC LEO until 14.12.2026 because it stands in the same
    " LSMW object as the LEO depot; it is SAP's own data. The business
    " partner interface has no place for it: LCL_UL=>DSD_DIRECT writes it
    " after the save. Offered only where the system has the table.
    IF gc_side <> 'C'.
      RETURN.
    ENDIF.
    DATA(lt_dd) = ddic( gc_dsdtab ).
    READ TABLE lt_dd INTO DATA(ls_dd) WITH KEY fieldname = 'TPLST'.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    DATA(ls_df) = from_dfies( is_d = ls_dd iv_grp = 'CENT' iv_api = 'TPLST' ).
    ls_df-dsd = abap_true.
    ls_df-key = abap_false.
    ls_df-text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 50 )
ELSE `Transportation planning point of the driver (SAP DSD)` ).
    add( ls_df ).
  ENDMETHOD.

  METHOD add_isj.
    " IS-JP: the invoice summary data of a customer in a company code (BP,
    " role FI Customer, company code, tab "Customer: Ctry-Spec. Enh." -
    " LSMW objects UPD_BIL, UPD_INV_SUM_BIL, ASG_VIR_ACC). A table of its
    " own, keyed by company code and customer: part of the company code
    " data here, written by LCL_UL=>ISJ_DIRECT. Its fields are named by
    " table and field only (QUAL): BANKS stays the bank details' country.
    IF gc_side <> 'C'.
      RETURN.
    ENDIF.
    DATA(lt_jd) = ddic( gc_isjtab ).
    LOOP AT lt_jd INTO DATA(ls_jd).
      IF ls_jd-fieldname = 'MANDT' OR ls_jd-fieldname = 'BUKRS' OR ls_jd-fieldname = 'KUNNR'
         OR ls_jd-fieldname(1) = '.' OR ls_jd-datatype = 'CLNT'.
        CONTINUE.
      ENDIF.
      DATA(ls_jf) = from_dfies( is_d = ls_jd iv_grp = 'COMP' iv_api = ls_jd-fieldname ).
      ls_jf-isj  = abap_true.
      ls_jf-qual = abap_true.
      ls_jf-key  = abap_false.
      ls_jf-text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 51 ) &&
|{ ls_jf-text }|
ELSE |Invoice summary (Japan): { ls_jf-text }| ).
      add( ls_jf ).
      CLEAR: ls_jd, ls_jf.
    ENDLOOP.
  ENDMETHOD.

  METHOD add_ukm.
    " SAP Credit Management: the risk class of the business partner (BP,
    " role UKM000, or UKM_BP - LSMW object UPD_RSK_CLS, column RISK_CLASS).
    " The customer interface has no place for it: LCL_UL=>UKM_DIRECT writes
    " it after the save through the credit management classes.
    IF gc_side <> 'C'.
      RETURN.
    ENDIF.
    DATA(lt_ud) = ddic( gc_ukmtab ).
    READ TABLE lt_ud INTO DATA(ls_ud) WITH KEY fieldname = 'RISK_CLASS'.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    DATA(ls_uf) = from_dfies( is_d = ls_ud iv_grp = 'CENT' iv_api = 'RISK_CLASS' ).
    ls_uf-ukm = abap_true.
    ls_uf-key = abap_false.
    ls_uf-text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 52 )
ELSE `Risk class (SAP Credit Management)` ).
    add( ls_uf ).
  ENDMETHOD.

  METHOD add_addr.
    " ADRC field -> component of the API's address structure (BAPIAD1VL).
    TYPES: BEGIN OF ty_m, adrc TYPE fieldname, api TYPE fieldname, END OF ty_m.
    DATA lt_m TYPE STANDARD TABLE OF ty_m WITH EMPTY KEY.
    lt_m = VALUE #(
      ( adrc = 'NAME1'      api = 'NAME' )       ( adrc = 'NAME2'      api = 'NAME_2' )
      ( adrc = 'NAME3'      api = 'NAME_3' )     ( adrc = 'NAME4'      api = 'NAME_4' )
      ( adrc = 'NAME_CO'    api = 'C_O_NAME' )   ( adrc = 'SORT1'      api = 'SORT1' )
      ( adrc = 'SORT2'      api = 'SORT2' )      ( adrc = 'TITLE'      api = 'TITLE' )
      ( adrc = 'STREET'     api = 'STREET' )     ( adrc = 'HOUSE_NUM1' api = 'HOUSE_NO' )
      ( adrc = 'HOUSE_NUM2' api = 'HOUSE_NO2' )  ( adrc = 'STR_SUPPL1' api = 'STR_SUPPL1' )
      ( adrc = 'STR_SUPPL2' api = 'STR_SUPPL2' ) ( adrc = 'STR_SUPPL3' api = 'STR_SUPPL3' )
      ( adrc = 'LOCATION'   api = 'LOCATION' )   ( adrc = 'BUILDING'   api = 'BUILDING' )
      ( adrc = 'FLOOR'      api = 'FLOOR' )      ( adrc = 'ROOMNUMBER' api = 'ROOM_NO' )
      ( adrc = 'CITY1'      api = 'CITY' )       ( adrc = 'CITY2'      api = 'DISTRICT' )
      ( adrc = 'POST_CODE1' api = 'POSTL_COD1' ) ( adrc = 'POST_CODE2' api = 'POSTL_COD2' )
      ( adrc = 'PO_BOX'     api = 'PO_BOX' )     ( adrc = 'COUNTRY'    api = 'COUNTRY' )
      ( adrc = 'REGION'     api = 'REGION' )     ( adrc = 'LANGU'      api = 'LANGU' )
      ( adrc = 'TRANSPZONE' api = 'TRANSPZONE' ) ( adrc = 'TIME_ZONE'  api = 'TIME_ZONE' )
      ( adrc = 'TAXJURCODE' api = 'TAXJURCODE' ) ( adrc = 'DEFLT_COMM' api = 'COMM_TYPE' )
      ( adrc = 'EXTENSION1' api = 'EXTENS_1' )   ( adrc = 'EXTENSION2' api = 'EXTENS_2' )
      " The PO box address and what else the XK01 / XD01 LSMW objects fill
      " on the address screen (CCBJI, LSMW scenarios of 2024-2026).
      ( adrc = 'PO_BOX_LOC' api = 'PO_BOX_CIT' ) ( adrc = 'PO_BOX_REG' api = 'PO_BOX_REG' )
      ( adrc = 'PO_BOX_CTY' api = 'POBOX_CTRY' ) ( adrc = 'PO_BOX_NUM' api = 'PO_W_O_NO' )
      ( adrc = 'POST_CODE3' api = 'POSTL_COD3' ) ( adrc = 'HOME_CITY'  api = 'HOME_CITY' )
      ( adrc = 'DONT_USE_S' api = 'DONT_USE_S' ) ( adrc = 'DONT_USE_P' api = 'DONT_USE_P' )
      ( adrc = 'REGIOGROUP' api = 'REGIOGROUP' ) ).
    DATA(lt_db) = ddic( 'ADRC' ).
    DATA lt_api TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    DATA(lt_c) = comps( 'BAPIAD1VL' ).
    LOOP AT lt_c INTO DATA(lv_c).
      INSERT lv_c INTO TABLE lt_api.
    ENDLOOP.
    " In S/4HANA the address of a customer / supplier is its business
    " partner's: SAP takes it from there and ignores the one sent with the
    " customer / supplier ("Address is provided from the business partner",
    " CVI_EI 012). A field the partner's address has no place for cannot be
    " written at all - ADRC-EXTENSION1 and -EXTENSION2, the "data line" and
    " "telebox" of the old address screen. Offered all the same, a value was
    " posted, dropped by SAP and only reported after the save ("NOT taken
    " over", CCBJI, 10.12.2026). The partner's address structure of this
    " system decides, so a field SAP adds to it later is offered by itself.
    DATA lt_bpa TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    DATA(lt_bc) = comps( 'BAPIBUS1006_ADDRESS' ).
    LOOP AT lt_bc INTO DATA(lv_bc).
      INSERT lv_bc INTO TABLE lt_bpa.
    ENDLOOP.
    " What Business Address Services take: the fields of ADDR1_DATA, named
    " as ADRC names them.
    DATA lt_bas TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    DATA(lt_b1) = comps( 'ADDR1_DATA' ).
    LOOP AT lt_b1 INTO DATA(lv_b1).
      INSERT lv_b1 INTO TABLE lt_bas.
    ENDLOOP.
    LOOP AT lt_m INTO DATA(ls_m).
      READ TABLE lt_db INTO DATA(ls_d) WITH KEY fieldname = ls_m-adrc.
      IF sy-subrc <> 0 OR NOT line_exists( lt_api[ table_line = CONV string( ls_m-api ) ] ).
        CONTINUE.
      ENDIF.
      " Name, search terms and title go to the partner's own data.
      DATA(ls_af) = from_dfies( is_d = ls_d iv_grp = 'ADDR' iv_api = ls_m-api ).
      IF lt_bpa IS NOT INITIAL AND own_of_bp( CONV string( ls_m-api ) ) = abap_false
         AND NOT line_exists( lt_bpa[ table_line = CONV string( ls_m-api ) ] ).
        " No place on the partner's address. The LSMW objects filled such a
        " field all the same (BIG_XK01_VENGEN: EXTENSION1, EXTENSION2), on
        " the address screen. Where Business Address Services hold the
        " field (ADDR1_DATA), it is written through them after the save -
        " see LCL_UL=>ADDR_DIRECT; otherwise it cannot be written at all.
        IF line_exists( lt_bas[ table_line = CONV string( ls_m-adrc ) ] ).
          ls_af-bas = abap_true.
        ELSE.
          INSERT VALUE #( name = |ADRC-{ ls_m-adrc }|
                          text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 53 ) &&
|{ ls_m-adrc }| &&
lcl_t=>j( 54 )
ELSE |ADRC-{ ls_m-adrc } cannot be written: the address of a business partner has no | ) &&
                                 COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 55 )
ELSE |such field, and in S/4HANA SAP takes the address of a customer / supplier | ) &&
                                 COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 56 )
ELSE |from its business partner. Remove the column| ) ) INTO TABLE mt_why.
          CONTINUE.
        ENDIF.
      ENDIF.
      add( ls_af ).
    ENDLOOP.
    " The address notes (BIG_XK01_VENGEN: REMARK). SAP keeps them beside
    " the address, one per language (ADRCT); here they are a field of the
    " address, in the logon language. Until 08.12.2026 the column was
    " refused as "not maintained".
    DATA(lt_ct) = ddic( 'ADRCT' ).
    READ TABLE lt_ct INTO DATA(ls_ctd) WITH KEY fieldname = 'REMARK'.
    IF sy-subrc = 0.
      DATA(ls_nf) = from_dfies( is_d = ls_ctd iv_grp = 'ADDR' iv_api = 'ADR_NOTES' ).
      ls_nf-name  = `ADRC-REMARK`.
      ls_nf-tab   = 'ADRC'.
      ls_nf-lower = abap_true.
      ls_nf-text  = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 57 )
ELSE `Address notes (logon language)` ).
      add( ls_nf ).
    ENDIF.
  ENDMETHOD.

  METHOD add_comm.
    " The standard telephone, mobile, fax and e-mail. API component names
    " are those of BAPIADTEL, BAPIADFAX and BAPIADSMTP.
    DATA(lt_2) = ddic( 'ADR2' ).
    DATA(lt_3) = ddic( 'ADR3' ).
    DATA(lt_6) = ddic( 'ADR6' ).
    READ TABLE lt_2 INTO DATA(ls_d) WITH KEY fieldname = 'TEL_NUMBER'.
    IF sy-subrc = 0.
      add( from_dfies( is_d = ls_d iv_grp = 'COMM' iv_api = 'TELEPHONE' ) ).
      DATA(ls_mob) = from_dfies( is_d = ls_d iv_grp = 'COMM' iv_api = 'MOBILE' ).
      ls_mob-name = `ADR2-MOB_NUMBER`.
      ls_mob-text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 58 )
ELSE `Mobile number` ).
      add( ls_mob ).
    ENDIF.
    READ TABLE lt_2 INTO ls_d WITH KEY fieldname = 'TEL_EXTENS'.
    IF sy-subrc = 0.
      add( from_dfies( is_d = ls_d iv_grp = 'COMM' iv_api = 'EXTENSION' ) ).
    ENDIF.
    READ TABLE lt_3 INTO ls_d WITH KEY fieldname = 'FAX_NUMBER'.
    IF sy-subrc = 0.
      add( from_dfies( is_d = ls_d iv_grp = 'COMM' iv_api = 'FAX' ) ).
    ENDIF.
    READ TABLE lt_3 INTO ls_d WITH KEY fieldname = 'FAX_EXTENS'.
    IF sy-subrc = 0.
      add( from_dfies( is_d = ls_d iv_grp = 'COMM' iv_api = 'EXTENSION' ) ).
    ENDIF.
    READ TABLE lt_6 INTO ls_d WITH KEY fieldname = 'SMTP_ADDR'.
    IF sy-subrc = 0.
      add( from_dfies( is_d = ls_d iv_grp = 'COMM' iv_api = 'E_MAIL' ) ).
    ENDIF.
    " What a number carries besides itself: its country, "standard number"
    " and "do not use" (XK02_ADD_COMM fills them). They are named by table
    " and field only (QUAL): a column COUNTRY stays the address's country.
    TYPES: BEGIN OF ty_ca, db TYPE fieldname, api TYPE fieldname, END OF ty_ca.
    DATA lt_ca TYPE STANDARD TABLE OF ty_ca WITH EMPTY KEY.
    lt_ca = VALUE #( ( db = 'COUNTRY' api = 'COUNTRY' ) ( db = 'FLGDEFAULT' api = 'STD_NO' )
                     ( db = 'FLG_NOUSE' api = 'FLG_NOUSE' ) ).
    DO 3 TIMES.
      DATA(lt_cd) = SWITCH ddfields( sy-index WHEN 1 THEN lt_2 WHEN 2 THEN lt_3 ELSE lt_6 ).
      LOOP AT lt_ca INTO DATA(ls_ca).
        READ TABLE lt_cd INTO ls_d WITH KEY fieldname = ls_ca-db.
        IF sy-subrc <> 0.
          CONTINUE.                              " an e-mail address has no country
        ENDIF.
        DATA(ls_cf) = from_dfies( is_d = ls_d iv_grp = 'COMM' iv_api = ls_ca-api ).
        ls_cf-qual = abap_true.
        add( ls_cf ).
      ENDLOOP.
    ENDDO.
    " The notes on a number (XK02_ADD_COMM: REMARK_01 ... REMARK_03). SAP
    " keeps them beside the number, one per language (ADRT); here they are
    " a field of the number, in the logon language. Named by table and
    " field only: REMARK alone is the address's.
    DATA(lt_rt) = ddic( 'ADRT' ).
    READ TABLE lt_rt INTO DATA(ls_rtd) WITH KEY fieldname = 'REMARK'.
    IF sy-subrc = 0.
      DATA(lt_rtab) = VALUE string_table( ( `ADR2` ) ( `ADR3` ) ( `ADR6` ) ).
      LOOP AT lt_rtab INTO DATA(lv_rtab).
        DATA(ls_rf) = from_dfies( is_d = ls_rtd iv_grp = 'COMM' iv_api = 'COMM_NOTES' ).
        ls_rf-name  = |{ lv_rtab }-REMARK|.
        ls_rf-tab   = lv_rtab.
        ls_rf-qual  = abap_true.
        ls_rf-lower = abap_true.
        ls_rf-text  = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ SWITCH string( lv_rtab WHEN `ADR2` THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 59 )
ELSE `telephone number` )
                                                          WHEN `ADR3` THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 60 )
ELSE `fax number` )
                                                          ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 61 )
ELSE `e-mail address` ) ) }| &&
lcl_t=>j( 62 )
ELSE |Notes on the { SWITCH string( lv_rtab WHEN `ADR2` THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 59 )
ELSE `telephone number` )
                                                          WHEN `ADR3` THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 60 )
ELSE `fax number` )
                                                          ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 61 )
ELSE `e-mail address` ) ) } (logon language)| ).
        add( ls_rf ).
      ENDLOOP.
    ENDIF.
  ENDMETHOD.

  METHOD add_text.
    " One column per text ID: TEXT-KNVV-Z911 and so on.
    DATA lt_obj TYPE RANGE OF tdobject.
    IF gc_side = 'C'.
      lt_obj = VALUE #( sign = 'I' option = 'EQ' ( low = 'KNA1' ) ( low = 'KNB1' ) ( low = 'KNVV' ) ).
    ELSE.
      lt_obj = VALUE #( sign = 'I' option = 'EQ' ( low = 'LFA1' ) ( low = 'LFB1' ) ( low = 'LFM1' ) ).
    ENDIF.
    SELECT tdobject, tdid FROM ttxid
      WHERE tdobject IN @lt_obj
      ORDER BY tdobject, tdid
      INTO TABLE @DATA(lt_id).
    IF lt_id IS INITIAL.
      RETURN.
    ENDIF.
    SELECT tdobject, tdid, tdspras, tdtext FROM ttxit
      FOR ALL ENTRIES IN @lt_id
      WHERE tdobject = @lt_id-tdobject AND tdid = @lt_id-tdid
      INTO TABLE @DATA(lt_tx).
    LOOP AT lt_id INTO DATA(ls_id).
      " READ TABLE rather than VALUE string( lt_tx[ ... ]-tdtext OPTIONAL ):
      " TDTEXT is a character field, and a VALUE with a table expression
      " takes only a compatible type.
      DATA lv_txt TYPE string.
      CLEAR lv_txt.
      READ TABLE lt_tx INTO DATA(ls_tx)
           WITH KEY tdobject = ls_id-tdobject tdid = ls_id-tdid tdspras = sy-langu.
      IF sy-subrc <> 0.
        READ TABLE lt_tx INTO ls_tx
             WITH KEY tdobject = ls_id-tdobject tdid = ls_id-tdid tdspras = 'E'.
      ENDIF.
      IF sy-subrc = 0.
        lv_txt = ls_tx-tdtext.
      ENDIF.
      DATA(lv_grp) = COND ty_grp( WHEN ls_id-tdobject = 'KNA1' OR ls_id-tdobject = 'LFA1' THEN 'TXTC'
                                  WHEN ls_id-tdobject = 'KNB1' OR ls_id-tdobject = 'LFB1' THEN 'TXTB'
                                  ELSE 'TXTS' ).
      add( VALUE #( name = |TEXT-{ ls_id-tdobject }-{ ls_id-tdid }| grp = lv_grp
                    tab = 'STXH' inttype = 'g' lower = abap_true leng = 0
                    text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 63 ) &&
|{ ls_id-tdid }| &&
lcl_t=>j( 64 ) &&
|{ lv_txt }|
ELSE |Text { ls_id-tdid }: { lv_txt }| )
                    tdobj = ls_id-tdobject tdid = ls_id-tdid ) ).
    ENDLOOP.
  ENDMETHOD.

  METHOD add_alias.
    " The customer's own column names - KNA1 address fields, which in
    " S/4HANA belong to the business partner's address, and the names the
    " LSMW files used.
    DATA(lv_g) = COND string( WHEN gc_side = 'C' THEN `KNA1` ELSE `LFA1` ).
    DATA(lv_b) = COND string( WHEN gc_side = 'C' THEN `KNB1` ELSE `LFB1` ).
    DATA(lv_s) = COND string( WHEN gc_side = 'C' THEN `KNVV` ELSE `LFM1` ).
    TYPES tt_alias TYPE STANDARD TABLE OF ty_alias WITH EMPTY KEY.
    DATA lt_a TYPE tt_alias.
    lt_a = VALUE #(
      ( alias = |{ lv_g }-NAME1| name = `ADRC-NAME1` ) ( alias = |{ lv_g }-NAME2| name = `ADRC-NAME2` )
      ( alias = |{ lv_g }-NAME3| name = `ADRC-NAME3` ) ( alias = |{ lv_g }-NAME4| name = `ADRC-NAME4` )
      ( alias = |{ lv_g }-SORTL| name = `ADRC-SORT1` ) ( alias = |{ lv_g }-STRAS| name = `ADRC-STREET` )
      ( alias = |{ lv_g }-ORT01| name = `ADRC-CITY1` ) ( alias = |{ lv_g }-ORT02| name = `ADRC-CITY2` )
      ( alias = |{ lv_g }-PSTLZ| name = `ADRC-POST_CODE1` ) ( alias = |{ lv_g }-PSTL2| name = `ADRC-POST_CODE2` )
      ( alias = |{ lv_g }-PFACH| name = `ADRC-PO_BOX` ) ( alias = |{ lv_g }-REGIO| name = `ADRC-REGION` )
      ( alias = |{ lv_g }-LAND1| name = `ADRC-COUNTRY` ) ( alias = |{ lv_g }-SPRAS| name = `ADRC-LANGU` )
      ( alias = |{ lv_g }-LZONE| name = `ADRC-TRANSPZONE` ) ( alias = |{ lv_g }-TELF1| name = `ADR2-TEL_NUMBER` )
      ( alias = |{ lv_g }-TELFX| name = `ADR3-FAX_NUMBER` )
      ( alias = `POST` name = `ADRC-POST_CODE1` ) ( alias = `POST_CODE` name = `ADRC-POST_CODE1` )
      ( alias = `POSTCODE2` name = `ADRC-POST_CODE2` )
      " the PO box postal code by its third screen name in BIG_XK01_VENGEN -
      " refused as "not maintained" until 08.12.2026
      ( alias = `POSTCODE2C` name = `ADRC-POST_CODE2` )
      ( alias = `SUPPL2` name = `ADRC-STR_SUPPL2` ) ( alias = `SUPPL3` name = `ADRC-STR_SUPPL3` )
      ( alias = `TEL` name = `ADR2-TEL_NUMBER` ) ( alias = `FAX` name = `ADR3-FAX_NUMBER` )
      ( alias = `MOB_NUMBER` name = `ADR2-MOB_NUMBER` )
      " district and transport zone: fields of KNA1 / LFA1 by these names
      " until 03.12.2026, the address's since (see ADD_TABLE)
      ( alias = `ORT02` name = `ADRC-CITY2` ) ( alias = `LZONE` name = `ADRC-TRANSPZONE` )
      ( alias = `ZTERM_B` name = |{ lv_b }-ZTERM| ) ( alias = `ZTERMB` name = |{ lv_b }-ZTERM| )
      ( alias = `ZTERM_V` name = |{ lv_s }-ZTERM| ) ( alias = `ZTERMV` name = |{ lv_s }-ZTERM| )
      ( alias = |{ lv_g }_LOEVM| name = |{ lv_g }-LOEVM| ) ( alias = |{ lv_b }_LOEVM| name = |{ lv_b }-LOEVM| ) ).
    IF gc_side = 'C'.
      APPEND VALUE #( alias = `KTONR` name = `KNVP-PARTNER` ) TO lt_a.
      APPEND VALUE #( alias = `KNVP-KUNN2` name = `KNVP-PARTNER` ) TO lt_a.
      " The driver's planning point by its LSMW name (XD02_CCEJ_TPPT) and
      " by the screen's.
      APPEND VALUE #( alias = `TPLST_01` name = |{ gc_dsdtab }-TPLST| ) TO lt_a.
      APPEND VALUE #( alias = `TPLST` name = |{ gc_dsdtab }-TPLST| ) TO lt_a.
      " The risk class by its LSMW name (UPD_RSK_CLS).
      APPEND VALUE #( alias = `RISK_CLASS` name = |{ gc_ukmtab }-RISK_CLASS| ) TO lt_a.
      " The new partner of the LSMW objects UPD_KNVP / UPD_KNVP_3; the one it
      " replaces (KTONR1) is no field - see LCL_UL=>MAP_COLS.
      APPEND VALUE #( alias = gc_newpar name = `KNVP-PARTNER` ) TO lt_a.
    ELSE.
      " the partner of a supplier's partner function, by the table's and
      " the LSMW recording's names
      APPEND VALUE #( alias = `WYT3-LIFN2` name = `WYT3-PARTNER` ) TO lt_a.
      APPEND VALUE #( alias = `WYT3-GPARN` name = `WYT3-PARTNER` ) TO lt_a.
      APPEND VALUE #( alias = `GPARN` name = `WYT3-PARTNER` ) TO lt_a.
    ENDIF.
    " The instruction keys for data medium exchange stand on the payment
    " transactions screen of XK01 / XD01, next to the bank details, and the
    " LSMW templates name them with the bank table (LFBK-DTAWS). They are
    " fields of the general data (LFA1 / KNA1) - read as those (CCBJI,
    " 08.12.2026).
    DATA(lv_k) = COND string( WHEN gc_side = 'C' THEN `KNBK` ELSE `LFBK` ).
    APPEND LINES OF VALUE tt_alias(
      ( alias = |{ lv_k }-DTAWS| name = |{ lv_g }-DTAWS| )
      ( alias = |{ lv_k }-DTAMS| name = |{ lv_g }-DTAMS| ) ) TO lt_a.
    " The partner's name, search terms and title under their BUT000 names:
    " the name and address columns write them to the partner too.
    APPEND LINES OF VALUE tt_alias(
      ( alias = `BUT000-NAME_ORG1` name = `ADRC-NAME1` ) ( alias = `BUT000-NAME_ORG2` name = `ADRC-NAME2` )
      ( alias = `BUT000-NAME_ORG3` name = `ADRC-NAME3` ) ( alias = `BUT000-NAME_ORG4` name = `ADRC-NAME4` )
      ( alias = `BUT000-BU_SORT1`  name = `ADRC-SORT1` ) ( alias = `BUT000-BU_SORT2`  name = `ADRC-SORT2` )
      ( alias = `BUT000-TITLE`     name = `ADRC-TITLE` ) ) TO lt_a.
    LOOP AT lt_a INTO DATA(ls_a).
      IF line_exists( mt_fld[ name = ls_a-name ] ).
        INSERT ls_a INTO TABLE mt_alias.
      ENDIF.
    ENDLOOP.

    " ---- the column names of CCEJ's LSMW objects. Generated from the LSMW
    " field catalogue (docs/ccej/CCEJ_Dynamic_Upload_Field_Catalogue.xlsx,
    " tools/ccej/gen_lsmw_names.py): every name with one meaning on this side
    " in all the LSMW objects that use it. RESOLVE takes them only for a name
    " that is no field and no unique field name of this program - a file
    " that worked before is read as before.
    DATA lt_l TYPE tt_alias.
    lt_l = VALUE #(
      ( alias = `/SCL/VENCAT` name = `LFA1-/SCL/VENCAT` )
      ( alias = `ABTNR_01` name = `KNVK-ABTNR` )
      ( alias = `ACTSS` name = `LFA1-ACTSS` )
      ( alias = `AGREL` name = `LFM1-AGREL` )
      ( alias = `AKONT` name = `LFB1-AKONT` )
      ( alias = `ALTKN` name = `LFB1-ALTKN` )
      ( alias = `BAHNS` name = `LFA1-BAHNS` )
      ( alias = `BANKK` name = `LFBK-BANKL` )
      ( alias = `BANKL` name = `LFBK-BANKL` )
      ( alias = `BANKL_01` name = `LFBK-BANKL` )
      ( alias = `BANKN` name = `LFBK-BANKN` )
      ( alias = `BANKN_01` name = `LFBK-BANKN` )
      ( alias = `BANKS` name = `LFBK-BANKS` )
      ( alias = `BANKS_01` name = `LFBK-BANKS` )
      ( alias = `BBBNR` name = `LFA1-BBBNR` )
      ( alias = `BBSNR` name = `LFA1-BBSNR` )
      ( alias = `BKONT` name = `LFBK-BKONT` )
      ( alias = `BKONT_01` name = `LFBK-BKONT` )
      ( alias = `BKREF_01` name = `LFBK-BKREF` )
      ( alias = `BLIND` name = `LFM1-BLIND` )
      ( alias = `BLNKZ` name = `LFB1-BLNKZ` )
      ( alias = `BOLRE` name = `LFM1-BOLRE` )
      ( alias = `BOPNR` name = `LFM1-BOPNR` )
      ( alias = `BRSCH` name = `LFA1-BRSCH` )
      ( alias = `BSTAE` name = `LFM1-BSTAE` )
      ( alias = `BUBKZ` name = `LFA1-BUBKZ` )
      ( alias = `BUILDING` name = `ADRC-BUILDING` )
      ( alias = `BUSAB` name = `LFB5-BUSAB` )
      ( alias = `BUSAB2` name = `LFB1-BUSAB` )
      ( alias = `BVTYP_01` name = `LFBK-BVTYP` )
      ( alias = `CERDT` name = `LFB1-CERDT` )
      ( alias = `CITY1` name = `ADRC-CITY1` )
      ( alias = `CITY2` name = `ADRC-CITY2` )
      ( alias = `COUNTRY` name = `ADRC-COUNTRY` )
      ( alias = `COUNTRY_01` name = `ADR2-COUNTRY` )
      ( alias = `COUNTRY_02` name = `ADR3-COUNTRY` )
      ( alias = `CTCHECK` name = `LFA1-/SCL/CTCHECK` )
      ( alias = `DATLZ` name = `LFB1-DATLZ` )
      ( alias = `DEFLT_COMM` name = `ADRC-DEFLT_COMM` )
      ( alias = `DLGRP` name = `LFA1-DLGRP` )
      ( alias = `DONT_USE_P` name = `ADRC-DONT_USE_P` )
      ( alias = `DONT_USE_S` name = `ADRC-DONT_USE_S` )
      ( alias = `DTAMS` name = `LFA1-DTAMS` )
      ( alias = `DTAWS` name = `LFA1-DTAWS` )
      ( alias = `EKGRP` name = `LFM1-EKGRP` )
      ( alias = `EMNFR` name = `LFA1-EMNFR` )
      ( alias = `ESRNR` name = `LFA1-ESRNR` )
      ( alias = `EXPVZ` name = `LFM1-EXPVZ` )
      ( alias = `EXTENSION1` name = `ADRC-EXTENSION1` )
      ( alias = `EXTENSION2` name = `ADRC-EXTENSION2` )
      ( alias = `FAX_EXTENS` name = `ADRC-FAX_EXTENS` )
      ( alias = `FAX_EXTENS_01` name = `ADR3-FAX_EXTENS` )
      ( alias = `FAX_NUMBER` name = `ADR3-FAX_NUMBER` )
      ( alias = `FAX_NUMBER_01` name = `ADR3-FAX_NUMBER` )
      ( alias = `FDGRV` name = `LFB1-FDGRV` )
      ( alias = `FISKU` name = `LFA1-FISKU` )
      ( alias = `FITYP` name = `LFA1-FITYP` )
      ( alias = `FLGDEFAULT_01` name = `ADR2-FLGDEFAULT` )
      ( alias = `FLGDEFAULT_02` name = `ADR3-FLGDEFAULT` )
      ( alias = `FLGDEFAULT_03` name = `ADR6-FLGDEFAULT` )
      ( alias = `FLG_NOUSE_01` name = `ADR2-FLG_NOUSE` )
      ( alias = `FLG_NOUSE_02` name = `ADR3-FLG_NOUSE` )
      ( alias = `FLG_NOUSE_03` name = `ADR6-FLG_NOUSE` )
      ( alias = `FLOOR` name = `ADRC-FLOOR` )
      ( alias = `FRGRP` name = `LFB1-FRGRP` )
      ( alias = `FSSAI_DATE` name = `LFA1-/CCC/FSSAI_DATE` )
      ( alias = `GBDAT` name = `LFA1-GBDAT` )
      ( alias = `GBORT` name = `LFA1-GBORT` )
      ( alias = `GMVDT` name = `LFB5-GMVDT` )
      ( alias = `GUZTE` name = `LFB1-GUZTE` )
      ( alias = `HBKID` name = `LFB1-HBKID` )
      ( alias = `HOME_CITY` name = `ADRC-HOME_CITY` )
      ( alias = `HOUSE_NUM1` name = `ADRC-HOUSE_NUM1` )
      ( alias = `HOUSE_NUM2` name = `ADRC-HOUSE_NUM2` )
      ( alias = `INCO1` name = `LFM1-INCO1` )
      ( alias = `INCO2` name = `LFM1-INCO2` )
      ( alias = `INTAD` name = `LFB1-INTAD` )
      ( alias = `IPISP` name = `LFA1-IPISP` )
      ( alias = `J_1KFREPRE` name = `LFA1-J_1KFREPRE` )
      ( alias = `J_1KFTBUS` name = `LFA1-J_1KFTBUS` )
      ( alias = `J_1KFTIND` name = `LFA1-J_1KFTIND` )
      ( alias = `KALSK` name = `LFM1-KALSK` )
      ( alias = `KOINH` name = `LFBK-KOINH` )
      ( alias = `KOINH_01` name = `LFBK-KOINH` )
      ( alias = `KONZS` name = `LFA1-KONZS` )
      ( alias = `KRAUS` name = `LFA1-KRAUS` )
      ( alias = `KUNNR` name = `LFA1-KUNNR` )
      ( alias = `KVERM` name = `LFB1-KVERM` )
      ( alias = `KZABS` name = `LFM1-KZABS` )
      ( alias = `KZAUT` name = `LFM1-KZAUT` )
      ( alias = `LANGU` name = `ADRC-LANGU` )
      ( alias = `LEBRE` name = `LFM1-LEBRE` )
      ( alias = `LEGAL_ENT` name = `LFB1-/CCC/LEGAL_ENT` )
      ( alias = `LFABC` name = `LFM1-LFABC` )
      ( alias = `LFRMA` name = `LFB5-LFRMA` )
      ( alias = `LIBES` name = `LFM1-LIBES` )
      ( alias = `LIPRE` name = `LFM1-LIPRE` )
      ( alias = `LISER` name = `LFM1-LISER` )
      ( alias = `LNRZA` name = `LFA1-LNRZA` )
      ( alias = `LNRZB` name = `LFB1-LNRZB` )
      ( alias = `LNRZE` name = `LFB1-LNRZE` )
      ( alias = `LOCATION` name = `ADRC-LOCATION` )
      ( alias = `LOEVM` name = `LFA1-LOEVM` )
      ( alias = `MADAT` name = `LFB5-MADAT` )
      ( alias = `MAHNA` name = `LFB5-MAHNA` )
      ( alias = `MAHNS` name = `LFB5-MAHNS` )
      ( alias = `MANSP` name = `LFB5-MANSP` )
      ( alias = `MEGRU` name = `LFM1-MEGRU` )
      ( alias = `MEPRF` name = `LFM1-MEPRF` )
      ( alias = `MGRUP` name = `LFB1-MGRUP` )
      ( alias = `MINBW` name = `LFM1-MINBW` )
      ( alias = `MINDK` name = `LFB1-MINDK` )
      ( alias = `NAME1` name = `ADRC-NAME1` )
      ( alias = `NAME1_01` name = `KNVK-NAME1` )
      ( alias = `NAME2` name = `ADRC-NAME2` )
      ( alias = `NAME3` name = `ADRC-NAME3` )
      ( alias = `NAME4` name = `ADRC-NAME4` )
      ( alias = `NAMEV_01` name = `KNVK-NAMEV` )
      ( alias = `NAME_CO` name = `ADRC-NAME_CO` )
      ( alias = `NODEL` name = `LFA1-NODEL` )
      ( alias = `NRGEW` name = `LFM1-NRGEW` )
      ( alias = `PAFKT_01` name = `KNVK-PAFKT` )
      ( alias = `PAPRF` name = `LFM1-PAPRF` )
      ( alias = `PERNR` name = `LFB1-PERNR` )
      ( alias = `PLIFZ` name = `LFM1-PLIFZ` )
      ( alias = `PODKZB` name = `LFA1-PODKZB` )
      ( alias = `POSTCODE2` name = `ADRC-POSTCODE2` )
      ( alias = `POSTCODE2C` name = `ADRC-POSTCODE2C` )
      ( alias = `POST_CODE1` name = `ADRC-POST_CODE1` )
      ( alias = `POST_CODE2` name = `ADRC-POST_CODE2` )
      ( alias = `POST_CODE3` name = `ADRC-POST_CODE3` )
      ( alias = `PO_BOX` name = `ADRC-PO_BOX` )
      ( alias = `PO_BOX_CTY` name = `ADRC-PO_BOX_CTY` )
      ( alias = `PO_BOX_LOC` name = `ADRC-PO_BOX_LOC` )
      ( alias = `PO_BOX_NUM` name = `ADRC-PO_BOX_NUM` )
      ( alias = `PO_BOX_REG` name = `ADRC-PO_BOX_REG` )
      ( alias = `PREPAY_RELEVANT` name = `LFB1-PREPAY_RELEVANT` )
      ( alias = `PRFRE` name = `LFM1-PRFRE` )
      ( alias = `PROFS` name = `LFA1-PROFS` )
      ( alias = `QSSYS` name = `LFA1-QSSYS` )
      ( alias = `QSSYSDAT` name = `LFA1-QSSYSDAT` )
      ( alias = `RDPRF` name = `LFM1-RDPRF` )
      ( alias = `REGIOGROUP` name = `ADRC-REGIOGROUP` )
      ( alias = `REGION` name = `ADRC-REGION` )
      ( alias = `REGSS` name = `LFA1-REGSS` )
      ( alias = `REMARK` name = `ADRC-REMARK` )
      ( alias = `REMARK_01` name = `ADR2-REMARK` )
      ( alias = `REMARK_02` name = `ADR3-REMARK` )
      ( alias = `REMARK_03` name = `ADR6-REMARK` )
      ( alias = `REPRF` name = `LFB1-REPRF` )
      ( alias = `REVDB` name = `LFA1-REVDB` )
      ( alias = `ROOMNUMBER` name = `ADRC-ROOMNUMBER` )
      ( alias = `SCACD` name = `LFA1-SCACD` )
      ( alias = `SEXKZ` name = `LFA1-SEXKZ` )
      ( alias = `SFRGR` name = `LFA1-SFRGR` )
      ( alias = `SKRIT` name = `LFM1-SKRIT` )
      ( alias = `SMTP_ADDR` name = `ADR6-SMTP_ADDR` )
      ( alias = `SMTP_ADDR_01` name = `ADR6-SMTP_ADDR` )
      ( alias = `SORT1` name = `ADRC-SORT1` )
      ( alias = `SORT2` name = `ADRC-SORT2` )
      ( alias = `STCD1` name = `LFA1-STCD1` )
      ( alias = `STCD2` name = `LFA1-STCD2` )
      ( alias = `STCD3` name = `LFA1-STCD3` )
      ( alias = `STCD4` name = `LFA1-STCD4` )
      ( alias = `STCDT` name = `LFA1-STCDT` )
      ( alias = `STCEG` name = `LFA1-STCEG` )
      ( alias = `STENR` name = `LFA1-STENR` )
      ( alias = `STGDL` name = `LFA1-STGDL` )
      ( alias = `STKZA` name = `LFA1-STKZA` )
      ( alias = `STKZN` name = `LFA1-STKZN` )
      ( alias = `STKZU` name = `LFA1-STKZU` )
      ( alias = `STREET` name = `ADRC-STREET` )
      ( alias = `STR_SUPPL1` name = `ADRC-STR_SUPPL1` )
      ( alias = `STR_SUPPL2` name = `ADRC-STR_SUPPL2` )
      ( alias = `STR_SUPPL3` name = `ADRC-STR_SUPPL3` )
      ( alias = `TAXBS` name = `LFA1-TAXBS` )
      ( alias = `TAXJURCODE` name = `ADRC-TAXJURCODE` )
      ( alias = `TELF1` name = `LFM1-TELF1` )
      ( alias = `TEL_EXTENS` name = `ADRC-TEL_EXTENS` )
      ( alias = `TEL_EXTENS_01` name = `ADR2-TEL_EXTENS` )
      ( alias = `TEL_NUMBER` name = `ADR2-TEL_NUMBER` )
      ( alias = `TEL_NUMBER_01` name = `ADR2-TEL_NUMBER` )
      ( alias = `TIME_ZONE` name = `ADRC-TIME_ZONE` )
      ( alias = `TITLE` name = `ADRC-TITLE` )
      ( alias = `TITLE_MEDI` name = `ADRC-TITLE` )
      ( alias = `TLFNS` name = `LFB1-TLFNS` )
      ( alias = `TLFXS` name = `LFB1-TLFXS` )
      ( alias = `TOGRR` name = `LFB1-TOGRR` )
      ( alias = `TOGRU` name = `LFB1-TOGRU` )
      ( alias = `TRANSPZONE` name = `ADRC-TRANSPZONE` )
      ( alias = `UMSAE` name = `LFM1-UMSAE` )
      ( alias = `VBUND` name = `LFA1-VBUND` )
      ( alias = `VENSL` name = `LFM1-VENSL` )
      ( alias = `VERKF` name = `LFM1-VERKF` )
      ( alias = `VSBED` name = `LFM1-VSBED` )
      ( alias = `VZSKZ` name = `LFB1-VZSKZ` )
      ( alias = `WAERS` name = `LFM1-WAERS` )
      ( alias = `WEBRE` name = `LFM1-WEBRE` )
      ( alias = `WEBTR` name = `LFB1-WEBTR` )
      ( alias = `XAUSZ` name = `LFB1-XAUSZ` )
      ( alias = `XDEZV` name = `LFB1-XDEZV` )
      ( alias = `XEDIP` name = `LFB1-XEDIP` )
      ( alias = `XERSR` name = `LFM1-XERSR` )
      ( alias = `XERSY` name = `LFM1-XERSY` )
      ( alias = `XNBWY` name = `LFM1-XNBWY` )
      ( alias = `XPORE` name = `LFB1-XPORE` )
      ( alias = `XZEMP` name = `LFA1-XZEMP` )
      ( alias = `ZAHLS` name = `LFB1-ZAHLS` )
      ( alias = `ZGRUP` name = `LFB1-ZGRUP` )
      ( alias = `ZINDT` name = `LFB1-ZINDT` )
      ( alias = `ZINRT` name = `LFB1-ZINRT` )
      ( alias = `ZKZDPSEDDAT` name = `LFA1-/CCEJ/LFA1_ZKZDPSEDDAT` )
      ( alias = `ZKZDPSTCRTR` name = `LFB1-/CCEJ/LFB1_ZKZDPSTCRTR` )
      ( alias = `ZKZDPSTIDF` name = `LFB1-/CCEJ/LFB1_ZKZDPSTIDF` )
      ( alias = `ZKZDPSTSDCT` name = `LFB1-/CCEJ/LFB1_ZKZDPSTSDCT` )
      ( alias = `ZKZDPSTTXCT` name = `LFB1-/CCEJ/LFB1_ZKZDPSTTXCT` )
      ( alias = `ZOLLA` name = `LFM1-ZOLLA` )
      ( alias = `ZSABE` name = `LFB1-ZSABE` )
      ( alias = `ZUAWA` name = `LFB1-ZUAWA` )
      ( alias = `ZWELS` name = `LFB1-ZWELS` ) ).
    LOOP AT lt_l INTO DATA(ls_l).
      IF line_exists( mt_alias[ alias = ls_l-alias ] ).
        CONTINUE.
      ENDIF.
      IF line_exists( mt_fld[ name = ls_l-name ] ).
        INSERT ls_l INTO TABLE mt_lsmw.
      ELSE.
        " A field this program does not offer: said with the reason.
        INSERT VALUE #( name = ls_l-alias code = `NOFLD` tgt = ls_l-name ) INTO TABLE mt_lnote.
      ENDIF.
    ENDLOOP.
    " The LSMW names this program cannot take, and why (codes: see LSMW_TEXT).
    DATA(lt_n) = VALUE tt_lnote(
      ( name = `BEGRU` code = `TWO` tgt = `LFA1-BEGRU / LFB1-BEGRU` )
      ( name = `EIKTO` code = `TWO` tgt = `LFB1-EIKTO / LFM1-EIKTO` )
      ( name = `GPARN_01` code = `MULTI` tgt = `WYT3-PARTNER` )
      ( name = `GPARN_02` code = `MULTI` tgt = `WYT3-PARTNER` )
      ( name = `GPARN_03` code = `MULTI` tgt = `WYT3-PARTNER` )
      ( name = `GPARN_04` code = `MULTI` tgt = `WYT3-PARTNER` )
      ( name = `VKORG` code = `OTHER` tgt = `` )
      ( name = `ZTERM` code = `TWO` tgt = `LFB1-ZTERM / LFM1-ZTERM` ) ).
    LOOP AT lt_n INTO DATA(ls_n).
      INSERT ls_n INTO TABLE mt_lnote.
    ENDLOOP.
    " Screen-control and dummy columns of the LSMW recordings.
    DATA(lt_s) = VALUE string_table(
      ( `D0120` )
      ( `KTOKK` )
      ( `KZRET` )
      ( `LTSNA` )
      ( `PARVW_01` )
      ( `PARVW_02` )
      ( `PARVW_03` )
      ( `PARVW_04` )
      ( `USE_NAV` )
      ( `WERKR` )
      ( `WERKS` )
      ( `ZAV` ) ).
    LOOP AT lt_s INTO DATA(lv_sk).
      INSERT lv_sk INTO TABLE mt_lskip.
    ENDLOOP.
  ENDMETHOD.

  METHOD lsmw_text.
    rv = SWITCH #( is_n-code
      WHEN `LEO`
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 66 )
ELSE |Column "{ iv_head }" is an ORTEC LEO field of the LSMW files - LEO is no longer in use and | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 67 )
ELSE |this program does not maintain it. Remove the column| )
      WHEN `ISJP`
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 68 )
ELSE |Column "{ iv_head }" is IS-JP invoice summary data in the LSMW files - it is not part of SAP's | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 69 )
ELSE |business partner interface. This program cannot do what that LSMW object did: do not upload its | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 70 )
ELSE |file here| )
      WHEN `TEXT`
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 71 )
ELSE |Column "{ iv_head }" is a long text in the LSMW files, whose text ID the LSMW recording does not | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 72 )
ELSE |show - name the column TEXT-<table>-<text ID> (e.g. TEXT-KNVV-Z001); "Choose fields" lists the texts| )
      WHEN `MULTI`
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 73 ) &&
|{ is_n-tgt }| &&
lcl_t=>j( 74 )
ELSE |Column "{ iv_head }" is one of several { is_n-tgt } columns of the LSMW file - several entries in | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 75 )
ELSE |one row. This program takes one entry per row: put each entry in a row of its own, with ACTION. | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 76 )
ELSE |Download a file with these fields to see the layout| )
      WHEN `OTHER`
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 79 ) &&
|{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ) }| &&
lcl_t=>j( 80 )
ELSE |Column "{ iv_head }" is a key of the { COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ) } | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 81 )
ELSE |- the LSMW object changed both records with one file. It is no field of the | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN |{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ) }| &&
lcl_t=>j( 82 )
ELSE |{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ) }: ignored here. For the | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN |{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier's` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer's` ) ) }| &&
lcl_t=>j( 83 )
ELSE |{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier's` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer's` ) ) } data upload the file in the | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN |{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ) }| &&
lcl_t=>j( 84 )
ELSE |{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ) } program| )
      WHEN `TWO`
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 85 ) &&
|{ is_n-tgt }| &&
lcl_t=>j( 86 )
ELSE |Column "{ iv_head }" means { is_n-tgt } in the LSMW files, depending on the LSMW object - name | ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 87 )
ELSE |the column as the one meant| )
      WHEN `NOFLD`
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 88 ) &&
|{ is_n-tgt }| &&
lcl_t=>j( 89 )
ELSE |Column "{ iv_head }" is { is_n-tgt } in the LSMW files, which this program does not maintain| ) &&
           |{ COND string( WHEN line_exists( mt_why[ name = is_n-tgt ] ) THEN | - { mt_why[ name = is_n-tgt ]-text }| ) }. | &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 39 )
ELSE |Remove the column| )
      ELSE
      COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 90 )
ELSE |Column "{ iv_head }" of the LSMW files has no known SAP field (no recording) - remove it, or name | ) &&
      COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 91 )
ELSE |the field as TABLE-FIELD| ) ).
  ENDMETHOD.

  METHOD is_bp.
    rv = xsdbool( iv_grp = 'BPGN' OR iv_grp = 'BPID' OR iv_grp = 'BPRL' ).
  ENDMETHOD.

  METHOD path_type.
    DATA lo_t TYPE REF TO cl_abap_typedescr.
    cl_abap_typedescr=>describe_by_name(
      EXPORTING  p_name         = 'CVIS_EI_EXTERN'
      RECEIVING  p_descr_ref    = lo_t
      EXCEPTIONS type_not_found = 1
                 OTHERS         = 2 ).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    SPLIT iv_path AT `-` INTO TABLE DATA(lt_p).
    LOOP AT lt_p INTO DATA(lv_p).
      IF lo_t->kind = cl_abap_typedescr=>kind_table.
        lo_t = CAST cl_abap_tabledescr( lo_t )->get_table_line_type( ).
      ENDIF.
      IF lo_t->kind <> cl_abap_typedescr=>kind_struct.
        RETURN.
      ENDIF.
      DATA lo_d TYPE REF TO cl_abap_datadescr.
      CLEAR lo_d.
      CAST cl_abap_structdescr( lo_t )->get_component_type(
        EXPORTING  p_name                 = lv_p
        RECEIVING  p_descr_ref            = lo_d
        EXCEPTIONS component_not_found    = 1
                   unsupported_input_type = 2
                   OTHERS                 = 3 ).
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
      lo_t = lo_d.
    ENDLOOP.
    IF lo_t->kind = cl_abap_typedescr=>kind_table.
      lo_t = CAST cl_abap_tabledescr( lo_t )->get_table_line_type( ).
    ENDIF.
    IF lo_t->kind = cl_abap_typedescr=>kind_struct.
      ro = CAST cl_abap_structdescr( lo_t ).
    ENDIF.
  ENDMETHOD.

  METHOD path_names.
    DATA(lo_s) = path_type( iv_path ).
    IF lo_s IS NOT BOUND.
      RETURN.
    ENDIF.
    LOOP AT lo_s->get_included_view( ) INTO DATA(ls_c).
      IF iv_elem = abap_true AND ls_c-type->kind <> cl_abap_typedescr=>kind_elem.
        CONTINUE.
      ENDIF.
      APPEND CONV string( ls_c-name ) TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD add_bp_gen.
    " The general data of the business partner: BUT000. The API takes it
    " in four structures - central data, organisation, person, group - whose
    " components are named differently from the table's fields (LEGALFORM
    " for LEGAL_ENTY, PARTNERTYPE for BPKIND). Both sides are typed with the
    " same data element, and that is what pairs them: a field of the API is
    " offered when exactly one field of BUT000 has its data element and the
    " API has a change flag for it. Read from the system, so a field SAP
    " adds in a later release is picked up without a change here.
    DATA(lt_db) = ddic( 'BUT000' ).
    IF lt_db IS INITIAL.
      RETURN.
    ENDIF.
    " Not offered here: the name, search terms and title are the columns
    " of "Name and address" (ADRC-NAME1 ...), which write them to the
    " partner as well; the industry is the industry key's business.
    DATA(lt_else) = VALUE string_table( ( `NAME1` ) ( `NAME2` ) ( `NAME3` ) ( `NAME4` )
                                        ( `SEARCHTERM1` ) ( `SEARCHTERM2` ) ( `TITLE_KEY` )
                                        ( `INDUSTRYSECTOR` ) ).
    DATA(lt_sub) = VALUE string_table( ( `BP_CENTRALDATA` ) ( `BP_ORGANIZATION` )
                                       ( `BP_PERSON` ) ( `BP_GROUP` ) ).
    DATA lt_used TYPE SORTED TABLE OF fieldname WITH UNIQUE KEY table_line.
    LOOP AT lt_sub INTO DATA(lv_sub).
      DATA(lo_s) = path_type( |PARTNER-CENTRAL_DATA-COMMON-DATA-{ lv_sub }| ).
      IF lo_s IS NOT BOUND.
        CONTINUE.
      ENDIF.
      DATA lt_api TYPE ddfields.
      CLEAR lt_api.
      lo_s->get_ddic_field_list(
        EXPORTING  p_langu      = sy-langu
        RECEIVING  p_field_list = lt_api
        EXCEPTIONS not_found    = 1
                   no_ddic_type = 2
                   OTHERS       = 3 ).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      DATA lt_x TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
      CLEAR lt_x.
      LOOP AT path_names( |PARTNER-CENTRAL_DATA-COMMON-DATAX-{ lv_sub }| ) INTO DATA(lv_x).
        INSERT lv_x INTO TABLE lt_x.
      ENDLOOP.
      LOOP AT lt_api INTO DATA(ls_a) WHERE rollname IS NOT INITIAL.
        IF line_exists( lt_else[ table_line = CONV string( ls_a-fieldname ) ] )
           OR NOT line_exists( lt_x[ table_line = CONV string( ls_a-fieldname ) ] ).
          CONTINUE.
        ENDIF.
        DATA lv_n   TYPE i.
        DATA ls_hit TYPE dfies.
        CLEAR: lv_n, ls_hit.
        LOOP AT lt_db INTO DATA(ls_d) WHERE rollname = ls_a-rollname AND datatype <> 'CLNT'.
          lv_n   = lv_n + 1.
          ls_hit = ls_d.
        ENDLOOP.
        IF lv_n <> 1 OR line_exists( lt_used[ table_line = ls_hit-fieldname ] ).
          CONTINUE.
        ENDIF.
        INSERT ls_hit-fieldname INTO TABLE lt_used.
        DATA(ls_f) = from_dfies( is_d = ls_hit iv_grp = 'BPGN' iv_api = ls_a-fieldname ).
        ls_f-sub = lv_sub.
        add( ls_f ).
      ENDLOOP.
    ENDLOOP.

    " ---- custom fields of the partner (CI_EEW_BUT000): one name in the
    " table and in the API's central data, where they stand on their own.
    DATA lt_cx TYPE SORTED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT path_names( iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATAX` iv_elem = abap_true ) INTO DATA(lv_cx).
      INSERT lv_cx INTO TABLE lt_cx.
    ENDLOOP.
    LOOP AT path_names( iv_path = `PARTNER-CENTRAL_DATA-COMMON-DATA` iv_elem = abap_true ) INTO DATA(lv_c).
      IF lv_c = `BP_EEW_DUMMY`.
        CONTINUE.
      ENDIF.
      READ TABLE lt_db INTO ls_d WITH KEY fieldname = lv_c.
      IF sy-subrc <> 0 OR line_exists( lt_used[ table_line = ls_d-fieldname ] ).
        CONTINUE.
      ENDIF.
      IF NOT line_exists( lt_cx[ table_line = lv_c ] ).
        INSERT VALUE #( name = |BUT000-{ lv_c }|
                        text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 92 ) &&
|{ lv_c }| &&
lcl_t=>j( 93 )
ELSE |BUT000-{ lv_c } is in the API's central data but has no change flag there | ) &&
                               COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 94 )
ELSE |(PARTNER-CENTRAL_DATA-COMMON-DATAX) - SAP would ignore the value. Append the | ) &&
                               COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 47 )
ELSE |field to the change-flag structure as well (type BAPIUPDATE)| ) ) INTO TABLE mt_why.
        CONTINUE.
      ENDIF.
      INSERT ls_d-fieldname INTO TABLE lt_used.
      add( from_dfies( is_d = ls_d iv_grp = 'BPGN' iv_api = ls_d-fieldname ) ).
    ENDLOOP.

    " ---- the rest of BUT000: said why, when a file names one
    INSERT VALUE #( name = `BUT000-IND_SECTOR`
                    text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 95 )
ELSE |BUT000-IND_SECTOR is derived by SAP from the partner's standard industry - use the | ) &&
                           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 96 ) &&
|{ COND string( WHEN gc_side = 'C' THEN `KNA1` ELSE `LFA1` ) }| &&
lcl_t=>j( 97 )
ELSE |industry key column ({ COND string( WHEN gc_side = 'C' THEN `KNA1` ELSE `LFA1` ) }-BRSCH), | ) &&
                           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 98 )
ELSE |which switches the partner's standard industry| ) ) INTO TABLE mt_why.
    LOOP AT lt_db INTO ls_d WHERE datatype <> 'CLNT'.
      IF line_exists( lt_used[ table_line = ls_d-fieldname ] ).
        CONTINUE.
      ENDIF.
      INSERT VALUE #( name = |BUT000-{ ls_d-fieldname }|
                      text = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 92 ) &&
|{ ls_d-fieldname }| &&
lcl_t=>j( 99 )
ELSE |BUT000-{ ls_d-fieldname } is not a field SAP's business partner interface takes | ) &&
                             COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 100 )
ELSE |(central data of CL_MD_BP_MAINTAIN) - it is set by SAP itself or maintained in | ) &&
                             COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 101 )
ELSE |transaction BP only| ) ) INTO TABLE mt_why.
    ENDLOOP.
  ENDMETHOD.

  METHOD add_bp_id.
    " BUT0ID field -> component of the API's identification number
    " (BUS_EI_BUPA_IDENTIFICATION): the type and the number are its key.
    TYPES: BEGIN OF ty_m, db TYPE fieldname, api TYPE fieldname, key TYPE abap_bool, END OF ty_m.
    DATA lt_m TYPE STANDARD TABLE OF ty_m WITH EMPTY KEY.
    lt_m = VALUE #(
      ( db = 'TYPE'            api = 'IDENTIFICATIONCATEGORY' key = abap_true )
      ( db = 'IDNUMBER'        api = 'IDENTIFICATIONNUMBER'   key = abap_true )
      ( db = 'INSTITUTE'       api = 'IDINSTITUTE' )
      ( db = 'ENTRY_DATE'      api = 'IDENTRYDATE' )
      ( db = 'VALID_DATE_FROM' api = 'IDVALIDFROMDATE' )
      ( db = 'VALID_DATE_TO'   api = 'IDVALIDTODATE' )
      ( db = 'COUNTRY'         api = 'COUNTRY' )
      ( db = 'REGION'          api = 'REGION' ) ).
    DATA(lt_db) = ddic( 'BUT0ID' ).
    DATA(lv_line) = `PARTNER-CENTRAL_DATA-IDENT_NUMBER-IDENT_NUMBERS`.
    DATA(lt_k) = path_names( |{ lv_line }-DATA_KEY| ).
    DATA(lt_d) = path_names( |{ lv_line }-DATA| ).
    DATA(lt_x) = path_names( |{ lv_line }-DATAX| ).
    LOOP AT lt_m INTO DATA(ls_m).
      READ TABLE lt_db INTO DATA(ls_d) WITH KEY fieldname = ls_m-db.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      DATA(ls_f) = from_dfies( is_d = ls_d iv_grp = 'BPID' iv_api = ls_m-api ).
      IF ls_m-key = abap_true.
        IF NOT line_exists( lt_k[ table_line = CONV string( ls_m-api ) ] ).
          CONTINUE.
        ENDIF.
        ls_f-key  = abap_true.
        ls_f-must = abap_true.
      ELSEIF NOT line_exists( lt_d[ table_line = CONV string( ls_m-api ) ] )
             OR NOT line_exists( lt_x[ table_line = CONV string( ls_m-api ) ] ).
        CONTINUE.
      ENDIF.
      add( ls_f ).
    ENDLOOP.
  ENDMETHOD.

  METHOD add_bp_role.
    " A role has no data of its own here: its key is the entry. The file
    " has the role column and ACTION - I adds the role, D takes it away.
    DATA(lt_db) = ddic( 'BUT100' ).
    READ TABLE lt_db INTO DATA(ls_d) WITH KEY fieldname = 'RLTYP'.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    DATA(ls_f) = from_dfies( is_d = ls_d iv_grp = 'BPRL' iv_api = 'DATA_KEY' ).
    ls_f-key  = abap_true.
    ls_f-must = abap_true.
    add( ls_f ).
  ENDMETHOD.

  METHOD build.
    CLEAR: mt_fld, mt_alias, mt_why, mt_lsmw, mt_lnote, mt_lskip.
    LOOP AT groups( ) INTO DATA(ls_g).
      CASE ls_g-grp.
        WHEN 'ADDR'.
          add_addr( ).
        WHEN 'COMM'.
          add_comm( ).
        WHEN 'TXTC' OR 'TXTB' OR 'TXTS'.
          IF ls_g-grp = 'TXTC'.
            add_text( ).
          ENDIF.
        WHEN 'BPGN'.
          add_bp_gen( ).
        WHEN 'BPID'.
          add_bp_id( ).
        WHEN 'BPRL'.
          add_bp_role( ).
        WHEN OTHERS.
          add_table( ls_g ).
      ENDCASE.
    ENDLOOP.
    add_alias( ).
  ENDMETHOD.

  METHOD resolve.
    CLEAR: es_fld, ev_err, ev_note, ev_skip, et_alt, ev_lsmw.
    IF mt_fld IS INITIAL.
      build( ).
    ENDIF.
    DATA(lv_h) = to_upper( condense( val = iv_head del = ` ` ) ).
    REPLACE ALL OCCURRENCES OF ` ` IN lv_h WITH ``.

    READ TABLE mt_fld INTO es_fld WITH KEY name = lv_h.
    IF sy-subrc = 0.
      RETURN.
    ENDIF.
    READ TABLE mt_alias INTO DATA(ls_a) WITH KEY alias = lv_h.
    IF sy-subrc = 0.
      READ TABLE mt_fld INTO es_fld WITH KEY name = ls_a-name.
      RETURN.
    ENDIF.

    " A field name on its own - only where exactly one field has it.
    IF lv_h NS '-'.
      DATA lv_n   TYPE i.
      DATA lv_alt TYPE string.
      " The customer's / supplier's own tables first: a name that was one
      " field there stays that field (COUNTRY is the address's country, not
      " the country of an identification number). The partner's tables are
      " asked only when none of them has the name.
      LOOP AT mt_fld INTO DATA(ls_f) WHERE fld = lv_h AND qual = abap_false.
        IF is_bp( ls_f-grp ) = abap_true.
          CONTINUE.
        ENDIF.
        lv_n = lv_n + 1.
        es_fld = ls_f.
        lv_alt = COND #( WHEN lv_alt IS INITIAL THEN ls_f-name ELSE |{ lv_alt }, { ls_f-name }| ).
        APPEND ls_f-name TO et_alt.
      ENDLOOP.
      IF lv_n = 0.
        LOOP AT mt_fld INTO ls_f WHERE fld = lv_h AND qual = abap_false.
          lv_n = lv_n + 1.
          es_fld = ls_f.
          lv_alt = COND #( WHEN lv_alt IS INITIAL THEN ls_f-name ELSE |{ lv_alt }, { ls_f-name }| ).
          APPEND ls_f-name TO et_alt.
        ENDLOOP.
      ENDIF.
      IF lv_n = 1.
        CLEAR et_alt.
        " A field here, a screen-control column without data in the LSMW
        " files: the difference is said, the field is what counts.
        IF line_exists( mt_lskip[ table_line = lv_h ] ) AND es_fld-key = abap_false.
          ev_note = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 102 )
ELSE |Column "{ iv_head }" carried no data in the LSMW files (screen control). Here it is | ) &&
                    COND string( WHEN lcl_t=>ja = abap_true
THEN |{ es_fld-name }| &&
lcl_t=>j( 103 ) &&
|{ es_fld-text }| &&
lcl_t=>j( 104 )
ELSE |{ es_fld-name } ({ es_fld-text }): its values are compared with SAP and posted - remove | ) &&
                    COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 105 )
ELSE |the column if that is not meant| ).
        ENDIF.
        RETURN.
      ENDIF.
      " Not one field of this program: the name's meaning in the LSMW files.
      READ TABLE mt_lsmw INTO DATA(ls_lm) WITH TABLE KEY alias = lv_h.
      DATA(lv_lhit) = xsdbool( sy-subrc = 0 ).
      IF lv_lhit = abap_true AND lv_n = 0.
        READ TABLE mt_fld INTO es_fld WITH KEY name = ls_lm-name.
        ev_note = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 106 ) &&
|{ es_fld-name }| &&
lcl_t=>j( 103 ) &&
|{ es_fld-text }| &&
lcl_t=>j( 107 )
ELSE |Column "{ iv_head }" is read as { es_fld-name } ({ es_fld-text }) - its meaning in the LSMW files| ).
        RETURN.
      ENDIF.
      IF lv_n > 1.
        " Several fields have the name (NAME1 of the address and of the
        " contact person). What the LSMW files meant is handed on with the
        " candidates: MAP_COLS decides, with the file's key columns.
        IF lv_lhit = abap_true.
          ev_lsmw = ls_lm-name.
        ENDIF.
        CLEAR es_fld.
        ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 108 ) &&
|{ lv_alt }|
ELSE |Column "{ iv_head }" is in more than one table - name it as one of: { lv_alt }| ).
        RETURN.
      ENDIF.
    ENDIF.
    " A field of a master table the program does not offer: say why.
    READ TABLE mt_why INTO DATA(ls_why) WITH TABLE KEY name = lv_h.
    IF sy-subrc = 0.
      ev_err = ls_why-text.
      RETURN.
    ENDIF.
    " A column of the LSMW files this program cannot take: say why.
    READ TABLE mt_lnote INTO DATA(ls_ln) WITH TABLE KEY name = lv_h.
    IF sy-subrc = 0.
      " A key of the other master record - the sales organisation in the
      " supplier file of UPD_VEND, which changed supplier and customer: no
      " field here, and no reason to stop the file. Ignored, and said.
      IF ls_ln-code = `OTHER`.
        ev_skip = abap_true.
        ev_note = lsmw_text( is_n = ls_ln iv_head = iv_head ).
        RETURN.
      ENDIF.
      ev_err = lsmw_text( is_n = ls_ln iv_head = iv_head ).
      RETURN.
    ENDIF.
    " A screen-control column of an LSMW recording: it carried no data.
    IF line_exists( mt_lskip[ table_line = lv_h ] ).
      ev_skip = abap_true.
      RETURN.
    ENDIF.
    ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 65 ) &&
|{ iv_head }| &&
lcl_t=>j( 109 )
ELSE |Column "{ iv_head }" is not a field this program knows - name a column TABLE-FIELD, as a file | ) &&
             COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 110 ) &&
|{ num_name( ) }| &&
lcl_t=>j( 111 )
ELSE |written by "Download a file" does (e.g. { num_name( ) })| ).
  ENDMETHOD.

ENDCLASS.


*----------------------------------------------------------------------*
* LCL_VAL - a value as the file shows it and as SAP holds it
*   File values are text. Each is converted with the field's own rules
*   from the ABAP Dictionary: its type, its length, its conversion routine
*   (leading zeros, language keys) and whether it may be lower case.
*----------------------------------------------------------------------*
CLASS lcl_val DEFINITION FINAL.
  PUBLIC SECTION.
    " A data object of the field's own type.
    CLASS-METHODS new_data
      IMPORTING is_f      TYPE ty_fld
      RETURNING VALUE(rr) TYPE REF TO data.
    " File text -> value of the field's type. EV_ERR says why it cannot be.
    CLASS-METHODS to_int
      IMPORTING is_f    TYPE ty_fld
                iv_in   TYPE string
      EXPORTING er_val  TYPE REF TO data
                ev_err  TYPE string.
    " Value of the field's type -> file text.
    CLASS-METHODS to_ext
      IMPORTING is_f      TYPE ty_fld
                iv_val    TYPE any
      RETURNING VALUE(rv) TYPE string.
    " ---- amounts. The file shows an amount as the screen does (10000 for
    " 10,000 JPY); the table and SAP's interface hold it with the decimal
    " places of the field (100.00). Written as stored, every yen amount
    " was a hundredth in the download and a hundredfold after an upload.
    " What a stored amount is multiplied by to give the amount of the
    " screen: 100 for JPY in a field with two decimal places, 1 for a
    " currency with two - and 1 when the currency is not known.
    CLASS-METHODS cur_factor
      IMPORTING is_f      TYPE ty_fld
                iv_waers  TYPE clike
      RETURNING VALUE(rv) TYPE i.
    " Stored value -> file text, an amount in its currency's own format.
    CLASS-METHODS amount_ext
      IMPORTING is_f      TYPE ty_fld
                iv_val    TYPE any
                iv_waers  TYPE clike
      RETURNING VALUE(rv) TYPE string.
    " The currency of a company code - blank when it has none.
    CLASS-METHODS cc_currency
      IMPORTING iv_bukrs  TYPE clike
      RETURNING VALUE(rv) TYPE waers.
  PRIVATE SECTION.
    TYPES: BEGIN OF ty_cdec,
             waers TYPE waers,
             dec   TYPE i,
           END OF ty_cdec.
    CLASS-DATA mt_cdec TYPE HASHED TABLE OF ty_cdec WITH UNIQUE KEY waers.
    " The decimal places of a currency: TCURX, and 2 for one not listed.
    CLASS-METHODS cur_dec
      IMPORTING iv_waers  TYPE clike
      RETURNING VALUE(rv) TYPE i.
    CLASS-METHODS to_time
      IMPORTING iv_in     TYPE string
      RETURNING VALUE(rv) TYPE string.
ENDCLASS.


CLASS lcl_val IMPLEMENTATION.

  METHOD cur_dec.
    DATA(lv_w) = CONV waers( to_upper( condense( CONV string( iv_waers ) ) ) ).
    READ TABLE mt_cdec INTO DATA(ls_cd) WITH TABLE KEY waers = lv_w.
    IF sy-subrc <> 0.
      CLEAR ls_cd.
      ls_cd-waers = lv_w.
      ls_cd-dec   = 2.
      SELECT SINGLE currdec FROM tcurx WHERE currkey = @lv_w INTO @DATA(lv_cd).
      IF sy-subrc = 0.
        ls_cd-dec = lv_cd.
      ENDIF.
      INSERT ls_cd INTO TABLE mt_cdec.
    ENDIF.
    rv = ls_cd-dec.
  ENDMETHOD.

  METHOD cur_factor.
    rv = 1.
    IF is_f-curfld IS INITIAL OR iv_waers IS INITIAL.
      RETURN.
    ENDIF.
    " Only a currency with fewer decimal places than the field is moved; one
    " with more (three) does not fit the field's own format and stays as it
    " is stored, in both directions.
    DATA(lv_dec) = cur_dec( iv_waers ).
    IF lv_dec < is_f-decimals.
      rv = ipow( base = 10 exp = is_f-decimals - lv_dec ).
    ENDIF.
  ENDMETHOD.

  METHOD amount_ext.
    DATA(lv_fac) = cur_factor( is_f = is_f iv_waers = iv_waers ).
    IF lv_fac = 1 OR iv_val IS INITIAL.
      rv = to_ext( is_f = is_f iv_val = iv_val ).
      RETURN.
    ENDIF.
    DATA lv_num TYPE decfloat34.
    lv_num = iv_val.
    lv_num = round( val = lv_num * lv_fac dec = cur_dec( iv_waers ) ).
    rv = |{ lv_num NUMBER = RAW }|.
  ENDMETHOD.

  METHOD cc_currency.
    DATA(lv_b) = CONV bukrs( to_upper( condense( CONV string( iv_bukrs ) ) ) ).
    SELECT SINGLE waers FROM t001 WHERE bukrs = @lv_b INTO @rv.
    IF sy-subrc <> 0.
      CLEAR rv.
    ENDIF.
  ENDMETHOD.

  METHOD new_data.
    TRY.
        IF is_f-inttype = 'g'.
          CREATE DATA rr TYPE string.
        ELSEIF is_f-fld IS NOT INITIAL AND is_f-tab <> 'STXH'.
          DATA(lv_t) = |{ is_f-tab }-{ is_f-fld }|.
          CREATE DATA rr TYPE (lv_t).
        ELSEIF is_f-rollname IS NOT INITIAL.
          CREATE DATA rr TYPE (is_f-rollname).
        ELSE.
          CREATE DATA rr TYPE string.
        ENDIF.
      CATCH cx_sy_create_data_error.
        CREATE DATA rr TYPE string.
    ENDTRY.
  ENDMETHOD.

  METHOD to_time.
    " 9:00, 09:00, 0900, 09:00:00, 090000 - and an Excel time, which is a
    " fraction of a day (0.375 is 09:00).
    DATA(lv) = condense( iv_in ).
    IF lv CO '0123456789.' AND lv CS '.'.
      TRY.
          DATA(lv_f) = CONV decfloat34( lv ).
          IF lv_f < 1.
            DATA(lv_s) = CONV i( round( val = lv_f * 86400 dec = 0 ) ).
            rv = |{ lv_s DIV 3600 WIDTH = 2 ALIGN = RIGHT PAD = '0' }| &&
                 |{ ( lv_s MOD 3600 ) DIV 60 WIDTH = 2 ALIGN = RIGHT PAD = '0' }| &&
                 |{ lv_s MOD 60 WIDTH = 2 ALIGN = RIGHT PAD = '0' }|.
            RETURN.
          ENDIF.
        CATCH cx_sy_conversion_error.
          RETURN.
      ENDTRY.
    ENDIF.
    IF lv CS ':'.
      SPLIT lv AT ':' INTO DATA(lv_h) DATA(lv_m) DATA(lv_x).
    ELSEIF strlen( lv ) = 4 OR strlen( lv ) = 6.
      lv_h = lv(2).
      lv_m = lv+2(2).
      lv_x = COND #( WHEN strlen( lv ) = 6 THEN lv+4(2) ).
    ELSE.
      RETURN.
    ENDIF.
    IF lv_x IS INITIAL.
      lv_x = `00`.
    ENDIF.
    IF lv_h CN '0123456789' OR lv_m CN '0123456789' OR lv_x CN '0123456789'
       OR strlen( lv_h ) > 2 OR strlen( lv_m ) <> 2 OR strlen( lv_x ) <> 2.
      RETURN.
    ENDIF.
    IF CONV i( lv_h ) > 23 OR CONV i( lv_m ) > 59 OR CONV i( lv_x ) > 59.
      RETURN.
    ENDIF.
    rv = |{ lv_h WIDTH = 2 ALIGN = RIGHT PAD = '0' }{ lv_m }{ lv_x }|.
  ENDMETHOD.

  METHOD to_int.
    CLEAR ev_err.
    er_val = new_data( is_f ).
    ASSIGN er_val->* TO FIELD-SYMBOL(<lv>).
    DATA(lv_in) = COND string( WHEN is_f-inttype = 'g' THEN iv_in ELSE condense( iv_in ) ).
    IF lv_in IS INITIAL.
      RETURN.
    ENDIF.

    TRY.
        CASE is_f-inttype.
          WHEN 'g'.
            <lv> = lv_in.

          WHEN 'D'.
            DATA(lv_d) = lcl_util=>to_date( lv_in ).
            IF lv_d IS INITIAL.
              ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 113 )
ELSE |"{ lv_in }" is not a date - write it as YYYY/MM/DD| ).
              RETURN.
            ENDIF.
            <lv> = lv_d.

          WHEN 'T'.
            DATA(lv_t) = to_time( lv_in ).
            IF lv_t IS INITIAL.
              ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 114 )
ELSE |"{ lv_in }" is not a time - write it as HH:MM| ).
              RETURN.
            ENDIF.
            <lv> = lv_t.

          WHEN 'P' OR 'I' OR 'F' OR 'b' OR 's' OR '8' OR 'a' OR 'e'.
            DATA(lv_num) = lv_in.
            REPLACE ALL OCCURRENCES OF `,` IN lv_num WITH ``.
            IF lv_num CN '0123456789.-+ E'.
              ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 115 )
ELSE |"{ lv_in }" is not a number| ).
              RETURN.
            ENDIF.
            <lv> = lv_num.

          WHEN 'N'.
            IF lv_in CN '0123456789'.
              ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 116 )
ELSE |"{ lv_in }" may only contain digits| ).
              RETURN.
            ENDIF.
            IF is_f-leng > 0 AND strlen( lv_in ) > is_f-leng.
              ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 106 ) &&
|{ is_f-leng }| &&
lcl_t=>j( 117 )
ELSE |"{ lv_in }" is longer than { is_f-leng } digits| ).
              RETURN.
            ENDIF.
            <lv> = lv_in.

          WHEN OTHERS.
            DATA(lv_c) = lv_in.
            " A word in a one character field is a flag written out in full:
            " Yes, True, X.
            IF is_f-leng = 1 AND strlen( lv_c ) > 1 AND is_f-convexit IS INITIAL.
              lv_c = lcl_util=>flag( lv_c ).
            ENDIF.
            IF is_f-lower = abap_false.
              lv_c = to_upper( lv_c ).
            ENDIF.
            IF is_f-convexit IS NOT INITIAL.
              " A number longer than its field: ALPHA cuts it off without a
              " word, and the row would name another record.
              IF is_f-convexit = 'ALPHA' AND is_f-leng > 0 AND strlen( lv_c ) > is_f-leng.
                ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 106 ) &&
|{ is_f-name }| &&
lcl_t=>j( 118 ) &&
|{ is_f-leng }| &&
lcl_t=>j( 119 )
ELSE |"{ lv_in }" is longer than the { is_f-leng } characters { is_f-name } holds| ).
                RETURN.
              ENDIF.
              DATA(lv_fm) = |CONVERSION_EXIT_{ is_f-convexit }_INPUT|.
              " The exit is called by name, so what it takes is only known
              " when it runs. One that does not take a string is asked again
              " with a character field; one that cannot be called at all is
              " said - until 09.12.2026 the value then went on unconverted
              " without a word (EN as the language key E, SP as a partner
              " function SAP does not have).
              DATA lv_cin TYPE c LENGTH 255.
              lv_cin = lv_c.
              TRY.
                  CALL FUNCTION lv_fm
                    EXPORTING  input  = lv_c
                    IMPORTING  output = <lv>
                    EXCEPTIONS OTHERS = 1.
                  IF sy-subrc <> 0.
                    ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 106 ) &&
|{ is_f-name }| &&
lcl_t=>j( 120 )
ELSE |"{ lv_in }" is not a valid value for { is_f-name }| ).
                    RETURN.
                  ENDIF.
                CATCH cx_sy_dyn_call_illegal_func.
                  " The domain names an exit the system does not have: there
                  " is nothing to convert.
                  <lv> = lv_c.
                CATCH cx_sy_dyn_call_error.
                  TRY.
                      CALL FUNCTION lv_fm
                        EXPORTING  input  = lv_cin
                        IMPORTING  output = <lv>
                        EXCEPTIONS OTHERS = 1.
                      IF sy-subrc <> 0.
                        ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 106 ) &&
|{ is_f-name }| &&
lcl_t=>j( 120 )
ELSE |"{ lv_in }" is not a valid value for { is_f-name }| ).
                        RETURN.
                      ENDIF.
                    CATCH cx_sy_dyn_call_error INTO DATA(lx_cv).
                      ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 121 ) &&
|{ is_f-name }| &&
lcl_t=>j( 122 )
ELSE |"{ lv_in }" could not be converted for { is_f-name } (conversion exit | ) &&
                               |{ is_f-convexit }): { lx_cv->get_text( ) }|.
                      RETURN.
                  ENDTRY.
              ENDTRY.
            ELSE.
              IF is_f-leng > 0 AND strlen( lv_c ) > is_f-leng.
                ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 106 ) &&
|{ is_f-name }| &&
lcl_t=>j( 118 ) &&
|{ is_f-leng }| &&
lcl_t=>j( 119 )
ELSE |"{ lv_in }" is longer than the { is_f-leng } characters { is_f-name } holds| ).
                RETURN.
              ENDIF.
              <lv> = lv_c.
            ENDIF.
        ENDCASE.
      CATCH cx_sy_conversion_error cx_sy_arithmetic_error.
        ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_in }| &&
lcl_t=>j( 106 ) &&
|{ is_f-name }| &&
lcl_t=>j( 123 )
ELSE |"{ lv_in }" does not fit { is_f-name }| ).
    ENDTRY.
  ENDMETHOD.

  METHOD to_ext.
    IF iv_val IS INITIAL.
      RETURN.
    ENDIF.
    CASE is_f-inttype.
      WHEN 'g'.
        rv = iv_val.
      WHEN 'D'.
        DATA(lv_d) = CONV d( iv_val ).
        rv = |{ lv_d(4) }/{ lv_d+4(2) }/{ lv_d+6(2) }|.
      WHEN 'T'.
        DATA(lv_t) = CONV t( iv_val ).
        rv = |{ lv_t(2) }:{ lv_t+2(2) }|.
        IF lv_t+4(2) <> '00'.
          rv = |{ rv }:{ lv_t+4(2) }|.
        ENDIF.
      WHEN 'P' OR 'I' OR 'F' OR 'b' OR 's' OR '8' OR 'a' OR 'e'.
        DATA lv_num TYPE decfloat34.
        lv_num = iv_val.
        rv = |{ lv_num NUMBER = RAW }|.
      WHEN OTHERS.
        IF is_f-convexit IS NOT INITIAL.
          DATA(lv_fm) = |CONVERSION_EXIT_{ is_f-convexit }_OUTPUT|.
          DATA lv_out TYPE c LENGTH 255.
          TRY.
              CALL FUNCTION lv_fm
                EXPORTING  input  = iv_val
                IMPORTING  output = lv_out
                EXCEPTIONS OTHERS = 1.
              IF sy-subrc = 0.
                rv = condense( lv_out ).
                RETURN.
              ENDIF.
            CATCH cx_sy_dyn_call_error.
              CLEAR lv_out.
          ENDTRY.
        ENDIF.
        rv = condense( CONV string( iv_val ) ).
    ENDCASE.
  ENDMETHOD.

ENDCLASS.


*----------------------------------------------------------------------*
* LCL_CHK - is the value allowed?
*   The field's check table, read through its foreign key in the ABAP
*   Dictionary (DD05S) so that a key with more than one field - a region
*   checked together with its country - is checked as SAP checks it; and
*   the fixed values of its domain. Answers are kept, so a value used on a
*   thousand rows is looked up once.
*----------------------------------------------------------------------*
CLASS lcl_chk DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES: BEGIN OF ty_ctx,
             fld TYPE fieldname,
             val TYPE string,
           END OF ty_ctx,
           tt_ctx TYPE HASHED TABLE OF ty_ctx WITH UNIQUE KEY fld.
    " IT_CTX holds the other fields of the same record (internal values),
    " for foreign keys with more than one field.
    CLASS-METHODS check
      IMPORTING is_f          TYPE ty_fld
                VALUE(iv_val) TYPE string
                it_ctx        TYPE tt_ctx
      RETURNING VALUE(rv) TYPE string.
    " A code Excel shortened - 8 for 0008, 1 for 01 - as the system has it.
    " Excel drops the leading zeros of a cell it takes for a number; taken
    " as it stood, the value was "not in the check table", or a key found
    " no company code / sales area and nothing was changed there (Cipla,
    " customer blocks 11.2026, industry keys 27.11.2026). Only a value that
    " is NOT in its check table or fixed values, and is when filled up with
    " leading zeros, is changed; everything else is handed back as it came.
    CLASS-METHODS norm
      IMPORTING is_f          TYPE ty_fld
                VALUE(iv_val) TYPE string
                it_ctx        TYPE tt_ctx OPTIONAL
      RETURNING VALUE(rv) TYPE string.
    "! What the checks could not do - empty when nothing went wrong. Said
    "! once in the result list, so a check left out is never left out in
    "! silence.
    CLASS-METHODS note RETURNING VALUE(rv) TYPE string.
  PRIVATE SECTION.
    TYPES: BEGIN OF ty_fk,
             checktable TYPE tabname,
             checkfield TYPE fieldname,
             fortable   TYPE tabname,
             forkey     TYPE fieldname,
           END OF ty_fk,
           tt_fk TYPE STANDARD TABLE OF ty_fk WITH EMPTY KEY.
    TYPES: BEGIN OF ty_fkc,
             tab TYPE tabname,
             fld TYPE fieldname,
             fk  TYPE tt_fk,
           END OF ty_fkc.
    CLASS-DATA mt_fkc TYPE HASHED TABLE OF ty_fkc WITH UNIQUE KEY tab fld.
    " The foreign key fields of a table, as DDIF_TABL_GET hands them back.
    TYPES: BEGIN OF ty_fkt,
             tab   TYPE tabname,
             dd05m TYPE STANDARD TABLE OF dd05m WITH EMPTY KEY,
           END OF ty_fkt.
    CLASS-DATA mt_fkt  TYPE HASHED TABLE OF ty_fkt WITH UNIQUE KEY tab.
    CLASS-DATA mv_note TYPE string.
    TYPES: BEGIN OF ty_hit,
             key TYPE string,
             ok  TYPE abap_bool,
           END OF ty_hit.
    CLASS-DATA mt_hit TYPE HASHED TABLE OF ty_hit WITH UNIQUE KEY key.
    TYPES: BEGIN OF ty_dv,
             domname TYPE domname,
             low     TYPE string,
             high    TYPE string,
           END OF ty_dv.
    CLASS-DATA mt_dv  TYPE SORTED TABLE OF ty_dv WITH NON-UNIQUE KEY domname.
    CLASS-DATA mt_dvr TYPE SORTED TABLE OF domname WITH UNIQUE KEY table_line.
    CLASS-METHODS fk
      IMPORTING iv_tab    TYPE tabname
                iv_fld    TYPE fieldname
      RETURNING VALUE(rt) TYPE tt_fk.
    " The value table of a domain and the column of it that holds the
    " domain's values (domain DTAWS: T015W-DTAWS). Empty when it has none.
    TYPES: BEGIN OF ty_vt,
             domname TYPE domname,
             tab     TYPE tabname,
             col     TYPE fieldname,
           END OF ty_vt.
    CLASS-DATA mt_vt TYPE HASHED TABLE OF ty_vt WITH UNIQUE KEY domname.
    CLASS-METHODS vt
      IMPORTING iv_dom TYPE domname
      EXPORTING ev_tab TYPE tabname
                ev_col TYPE fieldname.
    "! Whether SAP has the value at all - asked where CHECK cannot answer:
    "! the dictionary names no check table for the field (LFA1-DTAWS, the
    "! instruction key, is checked in SAP's own code - there the domain's
    "! value table is read), or the check table has a second key this
    "! record does not give (then the value is looked for under any).
    "! 'X' it has it, ' ' it has not, '?' nothing can tell.
    CLASS-METHODS known
      IMPORTING is_f          TYPE ty_fld
                VALUE(iv_val) TYPE string
                it_ctx        TYPE tt_ctx
      RETURNING VALUE(rv)     TYPE char1.
ENDCLASS.


CLASS lcl_chk IMPLEMENTATION.

  METHOD vt.
    CLEAR: ev_tab, ev_col.
    IF iv_dom IS INITIAL.
      RETURN.
    ENDIF.
    READ TABLE mt_vt INTO DATA(ls_vt) WITH TABLE KEY domname = iv_dom.
    IF sy-subrc <> 0.
      CLEAR ls_vt.
      ls_vt-domname = iv_dom.
      DATA lv_et TYPE tabname.
      CLEAR lv_et.
      SELECT SINGLE entitytab FROM dd01l
        WHERE domname = @iv_dom AND as4local = 'A' INTO @lv_et.
      IF sy-subrc = 0 AND lv_et IS NOT INITIAL.
        DATA lv_fn TYPE fieldname.
        CLEAR lv_fn.
        SELECT fieldname FROM dd03l
          WHERE tabname = @lv_et AND domname = @iv_dom AND as4local = 'A'
          ORDER BY position
          INTO @lv_fn UP TO 1 ROWS.
        ENDSELECT.
        IF sy-subrc = 0 AND lv_fn IS NOT INITIAL.
          ls_vt-tab = lv_et.
          ls_vt-col = lv_fn.
        ENDIF.
      ENDIF.
      INSERT ls_vt INTO TABLE mt_vt.
    ENDIF.
    ev_tab = ls_vt-tab.
    ev_col = ls_vt-col.
  ENDMETHOD.

  METHOD known.
    rv = '?'.
    IF iv_val IS INITIAL OR is_f-fld IS INITIAL OR is_f-tab = 'STXH' OR is_f-inttype NA 'CN'.
      RETURN.
    ENDIF.
    DATA lv_tab  TYPE tabname.
    DATA lv_cond TYPE string.
    DATA lv_own  TYPE abap_bool.
    DATA lv_q    TYPE string.
    CLEAR: lv_tab, lv_cond, lv_own, lv_q.
    lv_q = iv_val.
    REPLACE ALL OCCURRENCES OF `'` IN lv_q WITH `''`.

    DATA(lt_fk) = fk( iv_tab = is_f-tab iv_fld = is_f-fld ).
    IF lt_fk IS NOT INITIAL.
      " The check table, with the parts of its key this record gives; a part
      " it does not give is left out - the value is looked for under any.
      lv_tab = lt_fk[ 1 ]-checktable.
      LOOP AT lt_fk INTO DATA(ls_fk).
        DATA lv_cv TYPE string.
        CLEAR lv_cv.
        IF ls_fk-checkfield = 'MANDT' OR ls_fk-checkfield = 'CLIENT' OR ls_fk-forkey = 'MANDT'.
          CONTINUE.
        ELSEIF ls_fk-fortable = '*'.
          lv_cv = ls_fk-forkey.
          REPLACE ALL OCCURRENCES OF `'` IN lv_cv WITH ``.
        ELSEIF ls_fk-forkey = is_f-fld.
          lv_cv  = lv_q.
          lv_own = abap_true.
        ELSE.
          READ TABLE it_ctx INTO DATA(ls_ctx) WITH TABLE KEY fld = ls_fk-forkey.
          IF sy-subrc <> 0 OR ls_ctx-val IS INITIAL.
            CONTINUE.
          ENDIF.
          lv_cv = ls_ctx-val.
          REPLACE ALL OCCURRENCES OF `'` IN lv_cv WITH `''`.
        ENDIF.
        lv_cond = COND #( WHEN lv_cond IS INITIAL THEN |{ ls_fk-checkfield } = '{ lv_cv }'|
                          ELSE |{ lv_cond } AND { ls_fk-checkfield } = '{ lv_cv }'| ).
      ENDLOOP.
      IF lv_own = abap_false.
        RETURN.
      ENDIF.
    ELSE.
      " No check table in the dictionary: the value table of the domain.
      DATA lv_col TYPE fieldname.
      CLEAR lv_col.
      vt( EXPORTING iv_dom = is_f-domname IMPORTING ev_tab = lv_tab ev_col = lv_col ).
      IF lv_tab IS INITIAL OR lv_col IS INITIAL.
        RETURN.
      ENDIF.
      lv_cond = |{ lv_col } = '{ lv_q }'|.
    ENDIF.

    DATA(lv_hkey) = |?{ lv_tab }/{ lv_cond }|.
    READ TABLE mt_hit INTO DATA(ls_hit) WITH TABLE KEY key = lv_hkey.
    IF sy-subrc <> 0.
      CLEAR ls_hit.
      ls_hit-key = lv_hkey.
      TRY.
          SELECT SINGLE @abap_true FROM (lv_tab) WHERE (lv_cond) INTO @ls_hit-ok.
          IF sy-subrc <> 0.
            ls_hit-ok = abap_false.
          ENDIF.
        CATCH cx_root INTO DATA(lx_kn).
          " Nothing can tell: the value goes on as it stands, and it is said.
          lcl_note=>add( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 124 ) &&
|{ lv_tab }| &&
lcl_t=>j( 125 ) &&
|{ lx_kn->get_text( ) }| &&
lcl_t=>j( 126 ) &&
|{ is_f-name }| &&
lcl_t=>j( 127 )
ELSE |Table { lv_tab } could not be read ({ lx_kn->get_text( ) }) - a code of { is_f-name } | ) &&
                         COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 128 )
ELSE |written without its leading zeros is not filled up; SAP checks the value when the | ) &&
                         COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 129 )
ELSE |record is posted| ) ).
          RETURN.
      ENDTRY.
      INSERT ls_hit INTO TABLE mt_hit.
    ENDIF.
    rv = COND #( WHEN ls_hit-ok = abap_true THEN 'X' ELSE space ).
  ENDMETHOD.

  METHOD norm.
    rv = iv_val.
    IF is_f-inttype <> 'C' OR is_f-convexit IS NOT INITIAL OR is_f-leng < 2
       OR iv_val IS INITIAL OR iv_val CN '0123456789' OR strlen( iv_val ) >= is_f-leng.
      RETURN.
    ENDIF.
    " CHECK has nothing against the value when it is known as it stands -
    " and when it could not check it at all: a field with no check table
    " in the dictionary (LFA1-DTAWS: SAP checks the instruction key in its
    " own code), or a check table with a second key the record does not
    " give. Until 10.12.2026 both were taken for "known": instruction key
    " 1 went to SAP as it stood and was refused - "Instruction key 1 does
    " not exist" [F2 147] - where 01 was meant (CCBJI, test T11). KNOWN
    " asks whether SAP has the value at all.
    DATA(lv_refused) = xsdbool( check( is_f = is_f iv_val = iv_val it_ctx = it_ctx ) IS NOT INITIAL ).
    IF lv_refused = abap_false
       AND known( is_f = is_f iv_val = iv_val it_ctx = it_ctx ) <> space.
      RETURN.                         " known as it is, or nothing can tell
    ENDIF.
    " Filled up with zeros, one more at a time up to the field's length: a
    " code has the field's length (0008), a bank key often less (0001123).
    " Taken only when exactly one such value exists.
    DATA lv_w    TYPE i.
    DATA lv_hits TYPE i.
    DATA lv_hit  TYPE string.
    lv_w = strlen( iv_val ) + 1.
    WHILE lv_w <= is_f-leng.
      DATA(lv_pad) = |{ iv_val WIDTH = lv_w ALIGN = RIGHT PAD = '0' }|.
      " Refused by the check: a value the check takes. Not found anywhere:
      " a value SAP has.
      IF ( lv_refused = abap_true AND check( is_f = is_f iv_val = lv_pad it_ctx = it_ctx ) IS INITIAL )
         OR ( lv_refused = abap_false AND known( is_f = is_f iv_val = lv_pad it_ctx = it_ctx ) = 'X' ).
        lv_hits = lv_hits + 1.
        lv_hit  = lv_pad.
      ENDIF.
      lv_w = lv_w + 1.
    ENDWHILE.
    IF lv_hits = 1.
      rv = lv_hit.
    ENDIF.
  ENDMETHOD.

  METHOD fk.
    READ TABLE mt_fkc INTO DATA(ls_c) WITH TABLE KEY tab = iv_tab fld = iv_fld.
    IF sy-subrc = 0.
      rt = ls_c-fk.
      RETURN.
    ENDIF.
    " The foreign keys of the table, read once per table through the
    " dictionary's own interface DDIF_TABL_GET - not a SELECT on DD05S,
    " whose columns differ by release ("Unknown column name CHECKTABLE",
    " S/4HANA 2025). DD05M carries both sides of every key field pair
    " together with the check table.
    "
    " Until 09.12.2026 this called DDIF_FK_GET, a function module SAP does
    " not have: short dump CALL_FUNCTION_NOT_FOUND at the first value with
    " a check table (CCBJI, creation of a supplier, test run). The name of
    " a function module is not checked when a program is activated - so
    " every one is looked up and registered now (tools/sap_function_modules.json;
    " DDIF_TABL_GET: function group SDIF, importing NAME / STATE / LANGU,
    " tables DD05M_TAB, exception ILLEGAL_INPUT), and called so that a
    " module that cannot be called ends in a message, not in a dump.
    READ TABLE mt_fkt ASSIGNING FIELD-SYMBOL(<ls_t>) WITH TABLE KEY tab = iv_tab.
    IF sy-subrc <> 0.
      DATA ls_t    TYPE ty_fkt.
      DATA lv_name TYPE ddobjname.
      DATA lv_rc   TYPE sy-subrc.
      CLEAR: ls_t, lv_name, lv_rc.
      ls_t-tab = iv_tab.
      lv_name  = iv_tab.
      TRY.
          CALL FUNCTION 'DDIF_TABL_GET'
            EXPORTING
              name          = lv_name
              state         = 'A'
            TABLES
              dd05m_tab     = ls_t-dd05m
            EXCEPTIONS
              illegal_input = 1
              OTHERS        = 2.
          lv_rc = sy-subrc.
          IF lv_rc <> 0.
            CLEAR ls_t-dd05m.
            mv_note = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ iv_tab }| &&
lcl_t=>j( 130 ) &&
|{ lv_rc }| &&
lcl_t=>j( 126 )
ELSE |The check tables of { iv_tab } could not be read (DDIF_TABL_GET, return code { lv_rc }) - | ) &&
                      COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 131 )
ELSE |values are checked by SAP when the record is posted| ).
          ENDIF.
        CATCH cx_root INTO DATA(lx_fk).
          CLEAR ls_t-dd05m.
          mv_note = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ iv_tab }| &&
lcl_t=>j( 132 ) &&
|{ lx_fk->get_text( ) }| &&
lcl_t=>j( 133 )
ELSE |The check tables of { iv_tab } could not be read ({ lx_fk->get_text( ) }) - values are | ) &&
                    COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 129 )
ELSE |checked by SAP when the record is posted| ).
      ENDTRY.
      INSERT ls_t INTO TABLE mt_fkt ASSIGNING <ls_t>.
    ENDIF.
    DATA lt_05m TYPE STANDARD TABLE OF dd05m WITH EMPTY KEY.
    CLEAR lt_05m.
    LOOP AT <ls_t>-dd05m INTO DATA(ls_one) WHERE fieldname = iv_fld.
      APPEND ls_one TO lt_05m.
    ENDLOOP.
    SORT lt_05m BY primpos.
    LOOP AT lt_05m INTO DATA(ls_05m).
      APPEND VALUE #( checktable = ls_05m-checktable checkfield = ls_05m-checkfield
                      fortable   = ls_05m-fortable   forkey     = ls_05m-forkey ) TO rt.
    ENDLOOP.
    INSERT VALUE #( tab = iv_tab fld = iv_fld fk = rt ) INTO TABLE mt_fkc.
  ENDMETHOD.

  METHOD note.
    rv = mv_note.
  ENDMETHOD.

  METHOD check.
    IF iv_val IS INITIAL OR is_f-inttype = 'g'.
      RETURN.
    ENDIF.

    " ---- fixed values of the domain
    IF is_f-valexi = abap_true AND is_f-domname IS NOT INITIAL.
      IF NOT line_exists( mt_dvr[ table_line = is_f-domname ] ).
        SELECT domvalue_l, domvalue_h FROM dd07l
          WHERE domname = @is_f-domname AND as4local = 'A'
          INTO TABLE @DATA(lt_dv).
        LOOP AT lt_dv INTO DATA(ls_dv).
          INSERT VALUE #( domname = is_f-domname low = condense( CONV string( ls_dv-domvalue_l ) )
                          high = condense( CONV string( ls_dv-domvalue_h ) ) ) INTO TABLE mt_dv.
        ENDLOOP.
        INSERT is_f-domname INTO TABLE mt_dvr.
      ENDIF.
      DATA lv_found TYPE abap_bool.
      DATA lv_list  TYPE string.
      DATA(lv_v) = condense( iv_val ).
      LOOP AT mt_dv INTO DATA(ls_v) WHERE domname = is_f-domname.
        IF ( ls_v-high IS INITIAL AND lv_v = ls_v-low )
           OR ( ls_v-high IS NOT INITIAL AND lv_v >= ls_v-low AND lv_v <= ls_v-high ).
          lv_found = abap_true.
          EXIT.
        ENDIF.
        lv_list = COND #( WHEN lv_list IS INITIAL THEN ls_v-low ELSE |{ lv_list }, { ls_v-low }| ).
      ENDLOOP.
      IF lv_found = abap_false AND line_exists( mt_dv[ domname = is_f-domname ] ).
        rv = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_v }| &&
lcl_t=>j( 106 ) &&
|{ is_f-name }| &&
lcl_t=>j( 134 ) &&
|{ lv_list }|
ELSE |"{ lv_v }" is not allowed for { is_f-name } - allowed: { lv_list }| ).
        RETURN.
      ENDIF.
    ENDIF.

    " ---- check table, through the foreign key
    IF is_f-checktab IS INITIAL OR is_f-fld IS INITIAL OR is_f-tab = 'STXH'
       OR is_f-inttype NA 'CN'.
      RETURN.
    ENDIF.
    DATA(lt_fk) = fk( iv_tab = is_f-tab iv_fld = is_f-fld ).
    IF lt_fk IS INITIAL.
      RETURN.
    ENDIF.
    DATA lt_where TYPE string_table.
    DATA lv_key   TYPE string.
    LOOP AT lt_fk INTO DATA(ls_fk).
      DATA lv_cv TYPE string.
      CLEAR lv_cv.
      IF ls_fk-checkfield = 'MANDT' OR ls_fk-checkfield = 'CLIENT' OR ls_fk-forkey = 'MANDT'.
        CONTINUE.
      ELSEIF ls_fk-fortable = '*'.
        " A constant in the foreign key, written with its quotes.
        lv_cv = ls_fk-forkey.
        REPLACE ALL OCCURRENCES OF `'` IN lv_cv WITH ``.
      ELSEIF ls_fk-forkey = is_f-fld.
        lv_cv = iv_val.
      ELSE.
        READ TABLE it_ctx INTO DATA(ls_ctx) WITH TABLE KEY fld = ls_fk-forkey.
        IF sy-subrc <> 0.
          " The other half of the key is not known here - SAP checks it
          " when the record is posted.
          RETURN.
        ENDIF.
        lv_cv = ls_ctx-val.
      ENDIF.
      REPLACE ALL OCCURRENCES OF `'` IN lv_cv WITH `''`.
      APPEND |{ ls_fk-checkfield } = '{ lv_cv }'| TO lt_where.
      lv_key = |{ lv_key }/{ ls_fk-checkfield }={ lv_cv }|.
    ENDLOOP.
    IF lt_where IS INITIAL.
      RETURN.
    ENDIF.
    DATA(lv_tab) = lt_fk[ 1 ]-checktable.
    lv_key = |{ lv_tab }{ lv_key }|.
    READ TABLE mt_hit INTO DATA(ls_hit) WITH TABLE KEY key = lv_key.
    IF sy-subrc <> 0.
      DATA lv_cond TYPE string.
      CLEAR lv_cond.
      LOOP AT lt_where INTO DATA(lv_w).
        lv_cond = COND #( WHEN lv_cond IS INITIAL THEN lv_w ELSE |{ lv_cond } AND { lv_w }| ).
      ENDLOOP.
      ls_hit-key = lv_key.
      TRY.
          SELECT SINGLE @abap_true FROM (lv_tab) WHERE (lv_cond) INTO @ls_hit-ok.
        CATCH cx_root INTO DATA(lx_ct).
          " The value is not refused for a check that could not be made -
          " SAP checks it when the record is posted - but it is said.
          ls_hit-ok = abap_true.
          lcl_note=>add( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 135 ) &&
|{ lv_tab }| &&
lcl_t=>j( 125 ) &&
|{ lx_ct->get_text( ) }| &&
lcl_t=>j( 126 )
ELSE |Check table { lv_tab } could not be read ({ lx_ct->get_text( ) }) - the values of | ) &&
                         COND string( WHEN lcl_t=>ja = abap_true
THEN |{ is_f-name }| &&
lcl_t=>j( 136 )
ELSE |{ is_f-name } are not checked before posting; SAP checks them when the record is posted| ) ).
      ENDTRY.
      INSERT ls_hit INTO TABLE mt_hit.
    ENDIF.
    IF ls_hit-ok = abap_false.
      rv = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ iv_val }| &&
lcl_t=>j( 106 ) &&
|{ is_f-name }| &&
lcl_t=>j( 137 ) &&
|{ lv_tab }| &&
lcl_t=>j( 138 )
ELSE |"{ iv_val }" is not allowed for { is_f-name } - it is not in { lv_tab }| ).
    ENDIF.
  ENDMETHOD.

ENDCLASS.


*----------------------------------------------------------------------*
* LCL_CFG - what the system says about a number, a group or a role
*----------------------------------------------------------------------*
CLASS lcl_cfg DEFINITION FINAL.
  PUBLIC SECTION.
    TYPES tt_role TYPE STANDARD TABLE OF bu_role WITH EMPTY KEY.
    CLASS-METHODS guid_of
      IMPORTING VALUE(iv_num) TYPE lifnr
      RETURNING VALUE(rv)     TYPE bu_partner_guid.
    CLASS-METHODS bp_of
      IMPORTING VALUE(iv_num) TYPE lifnr
      RETURNING VALUE(rv)     TYPE bu_partner.
    " Business partners given on the screen -> their customer / supplier.
    CLASS-METHODS nums_of_bp
      IMPORTING it_bp         TYPE STANDARD TABLE
      RETURNING VALUE(rt)     TYPE string_table.
    CLASS-METHODS num_by_guid
      IMPORTING VALUE(iv_guid) TYPE bu_partner_guid
      RETURNING VALUE(rv)      TYPE string.
    CLASS-METHODS bp_by_guid
      IMPORTING VALUE(iv_guid) TYPE bu_partner_guid
      RETURNING VALUE(rv)      TYPE bu_partner.
    " The GUID of the partner's standard address (BUT020) - the key a change
    " of the address needs: the address the customer / supplier itself
    " uses, else the one with the usage XXDEFAULT. As ZFI_VEND_HONC reads
    " it (Cipla, productive since 11.2026).
    CLASS-METHODS std_addr_guid
      IMPORTING VALUE(iv_num) TYPE lifnr
      RETURNING VALUE(rv)     TYPE bu_address_guid.
    "! The record's own address (KNA1-ADRNR / LFA1-ADRNR). It need not be
    "! its business partner's: each has an address number of its own.
    CLASS-METHODS own_addr_no
      IMPORTING VALUE(iv_num) TYPE lifnr
      RETURNING VALUE(rv)     TYPE ad_addrnum.
    " The number of that address - the one STD_ADDR_GUID names by its GUID.
    CLASS-METHODS std_addr_no
      IMPORTING VALUE(iv_num) TYPE lifnr
      RETURNING VALUE(rv)     TYPE ad_addrnum.
    " The partner's standard address of today. BUT021_FS is kept by time:
    " a partner whose standard address was changed has one line per period,
    " and a read without the period may hand back the address of last year.
    CLASS-METHODS std_addr_bp
      IMPORTING iv_bp     TYPE bu_partner
      RETURNING VALUE(rv) TYPE ad_addrnum.
    CLASS-METHODS ok_ktogr
      IMPORTING iv            TYPE clike
      RETURNING VALUE(rv)     TYPE abap_bool.
    " The BP grouping of the selection screen exists (TB001).
    CLASS-METHODS ok_bpgrp
      IMPORTING iv            TYPE clike
      RETURNING VALUE(rv)     TYPE abap_bool.
    " CVI customising: the grouping and the roles an account group creates.
    CLASS-METHODS bp_group
      IMPORTING iv_ktogr      TYPE clike
      RETURNING VALUE(rv)     TYPE bu_group.
    CLASS-METHODS bp_roles
      IMPORTING iv_ktogr      TYPE clike
      RETURNING VALUE(rt)     TYPE tt_role.
    CLASS-METHODS has_role
      IMPORTING VALUE(iv_bp)   TYPE bu_partner
                VALUE(iv_role) TYPE bu_role
      RETURNING VALUE(rv)      TYPE abap_bool.
    " Partner type of a partner function: KU, LI, PE, AP.
    CLASS-METHODS nrart
      IMPORTING VALUE(iv_parvw) TYPE parvw
      RETURNING VALUE(rv)       TYPE nrart.
    "! The mandatory partner functions of a customer: those of the partner
    "! determination procedure of its account group (TKUPA, TPAER-PAPFL),
    "! in the sequence of the procedure. Empty: no procedure, none
    "! mandatory, or not a customer program.
    CLASS-METHODS mand_roles
      IMPORTING iv_num    TYPE string
      RETURNING VALUE(rt) TYPE string_table.
    " The business partner's bank details valid today (BUT0BK), and the
    " next free bank details ID - ended ones counted.
    TYPES: BEGIN OF ty_bk,
             bkvid TYPE bu_bkvid,
             banks TYPE banks,
             bankl TYPE bankk,
             bankn TYPE bankn,
           END OF ty_bk,
           tt_bk TYPE STANDARD TABLE OF ty_bk WITH EMPTY KEY.
    CLASS-METHODS bp_banks
      IMPORTING VALUE(iv_bp) TYPE bu_partner
      RETURNING VALUE(rt)    TYPE tt_bk.
    CLASS-METHODS bp_bank_next
      IMPORTING VALUE(iv_bp) TYPE bu_partner
      RETURNING VALUE(rv)    TYPE i.
    " The tax number category of a country and digit (IN3, JP1 ...) when
    " the system has it (TFKTAXNUMTYPE), and whether a partner holds one.
    " Whether a business partner is an organisation (BUT000-TYPE 2).
    CLASS-METHODS bp_is_org
      IMPORTING VALUE(iv_bp)  TYPE bu_partner
      RETURNING VALUE(rv)     TYPE abap_bool.
    " Whether a grouping's business partner numbers are given from outside.
    CLASS-METHODS bp_ext
      IMPORTING iv_group      TYPE clike
      RETURNING VALUE(rv)     TYPE abap_bool.
    CLASS-METHODS tax_cat
      IMPORTING iv_country    TYPE clike
                iv_digit      TYPE clike
      RETURNING VALUE(rv)     TYPE bptaxtype.
    CLASS-METHODS taxnum_of
      IMPORTING VALUE(iv_bp)   TYPE bu_partner
                VALUE(iv_type) TYPE bptaxtype
      EXPORTING ev_num         TYPE bptaxnum
                ev_numxl       TYPE bptaxnumxl
      RETURNING VALUE(rv)      TYPE abap_bool.
    " Whether the bank master has this bank key (BNKA).
    CLASS-METHODS bank_exists
      IMPORTING iv_banks      TYPE clike
                iv_bankl      TYPE clike
      RETURNING VALUE(rv)     TYPE abap_bool.
    " The bank key as the bank master has it, where the file's lost its
    " leading zeros (Excel: 1001 for 0001001): the key filled up with zeros
    " that exists for the country - taken only when exactly one does. The
    " dictionary has no check table on KNBK / LFBK-BANKL to read it from.
    CLASS-METHODS bank_key_full
      IMPORTING iv_banks      TYPE clike
                iv_bankl      TYPE clike
      RETURNING VALUE(rv)     TYPE string.
    " The length a bank account number of this country must have exactly
    " (T005-LNBKN with a rule "length to be kept to exactly"); 0: the country
    " gives no exact length.
    CLASS-METHODS bank_acct_len
      IMPORTING iv_banks      TYPE clike
      RETURNING VALUE(rv)     TYPE i.
    " The length a postal code of this country must have exactly
    " (T005-LNPLZ with a rule "length to be kept to exactly"); 0: the
    " country gives no exact length.
    CLASS-METHODS post_len
      IMPORTING iv_land       TYPE clike
      RETURNING VALUE(rv)     TYPE i.
    " ---- industry. In S/4HANA the industry key of a customer / supplier
    " (KNA1 / LFA1-BRSCH) is not kept on its own: at every save SAP derives
    " it from the business partner's STANDARD industry through the CVI
    " customising "Assign Industries" (SAP KBA 3581473).
    TYPES: BEGIN OF ty_ind,
             istype     TYPE bu_istype,
             ind_sector TYPE bu_indsect,
             isdef      TYPE abap_bool,
           END OF ty_ind,
           tt_ind TYPE STANDARD TABLE OF ty_ind WITH EMPTY KEY.
    " The partner's industries (BUT0IS).
    CLASS-METHODS bp_inds
      IMPORTING VALUE(iv_bp) TYPE bu_partner
      RETURNING VALUE(rt)    TYPE tt_ind.
    " The partner industries the CVI customising "Assign Industries" ties
    " to this industry key (TP038M1 and TP038M2, the two directions). ISDEF
    " marks the one assigned in both. Empty when the system has no such
    " assignment.
    CLASS-METHODS inds_for
      IMPORTING iv_brsch     TYPE clike
      RETURNING VALUE(rt)    TYPE tt_ind.
  PRIVATE SECTION.
    " Rows of a CVI industry assignment table, read by component name so
    " that a release with other field names is simply "no assignment".
    TYPES: BEGIN OF ty_map,
             brsch      TYPE string,
             istype     TYPE bu_istype,
             ind_sector TYPE bu_indsect,
           END OF ty_map,
           tt_map TYPE STANDARD TABLE OF ty_map WITH EMPTY KEY.
    CLASS-DATA: mt_m1   TYPE tt_map,
                mt_m2   TYPE tt_map,
                mv_mrd  TYPE abap_bool.
    CLASS-METHODS ind_map
      IMPORTING iv_tab    TYPE tabname
      RETURNING VALUE(rt) TYPE tt_map.
ENDCLASS.


CLASS lcl_cfg IMPLEMENTATION.

  METHOD guid_of.
    IF gc_side = 'C'.
      SELECT SINGLE partner_guid FROM cvi_cust_link WHERE customer = @iv_num INTO @rv.
    ELSE.
      SELECT SINGLE partner_guid FROM cvi_vend_link WHERE vendor = @iv_num INTO @rv.
    ENDIF.
  ENDMETHOD.

  METHOD bp_of.
    DATA(lv_g) = guid_of( iv_num ).
    IF lv_g IS NOT INITIAL.
      SELECT SINGLE partner FROM but000 WHERE partner_guid = @lv_g INTO @rv.
    ENDIF.
  ENDMETHOD.

  METHOD nums_of_bp.
    IF it_bp IS INITIAL.
      RETURN.
    ENDIF.
    DATA lt_bp TYPE STANDARD TABLE OF bu_partner WITH EMPTY KEY.
    LOOP AT it_bp ASSIGNING FIELD-SYMBOL(<lv_bp>).
      APPEND CONV bu_partner( <lv_bp> ) TO lt_bp.
    ENDLOOP.
    SELECT partner_guid FROM but000
      FOR ALL ENTRIES IN @lt_bp WHERE partner = @lt_bp-table_line
      INTO TABLE @DATA(lt_g).
    IF lt_g IS INITIAL.
      RETURN.
    ENDIF.
    IF gc_side = 'C'.
      " A typed table, not @DATA( ): one column read into an inline table
      " gives a structured line, which a string template cannot take.
      DATA lt_c TYPE STANDARD TABLE OF kunnr WITH EMPTY KEY.
      SELECT customer FROM cvi_cust_link
        FOR ALL ENTRIES IN @lt_g WHERE partner_guid = @lt_g-partner_guid
        INTO TABLE @lt_c.
      LOOP AT lt_c INTO DATA(lv_cust).
        APPEND |{ lv_cust }| TO rt.
      ENDLOOP.
    ELSE.
      DATA lt_v TYPE STANDARD TABLE OF lifnr WITH EMPTY KEY.
      SELECT vendor FROM cvi_vend_link
        FOR ALL ENTRIES IN @lt_g WHERE partner_guid = @lt_g-partner_guid
        INTO TABLE @lt_v.
      LOOP AT lt_v INTO DATA(lv_vend).
        APPEND |{ lv_vend }| TO rt.
      ENDLOOP.
    ENDIF.
  ENDMETHOD.

  METHOD num_by_guid.
    IF gc_side = 'C'.
      SELECT SINGLE customer FROM cvi_cust_link WHERE partner_guid = @iv_guid INTO @DATA(lv_c).
      rv = lv_c.
    ELSE.
      SELECT SINGLE vendor FROM cvi_vend_link WHERE partner_guid = @iv_guid INTO @DATA(lv_v).
      rv = lv_v.
    ENDIF.
  ENDMETHOD.

  METHOD bp_by_guid.
    SELECT SINGLE partner FROM but000 WHERE partner_guid = @iv_guid INTO @rv.
  ENDMETHOD.

  METHOD ok_ktogr.
    IF gc_side = 'C'.
      SELECT SINGLE @abap_true FROM t077d WHERE ktokd = @iv INTO @rv.
    ELSE.
      SELECT SINGLE @abap_true FROM t077k WHERE ktokk = @iv INTO @rv.
    ENDIF.
  ENDMETHOD.

  METHOD std_addr_bp.
    CLEAR rv.
    IF iv_bp IS INITIAL.
      RETURN.
    ENDIF.
    DATA lv_now TYPE timestamp.
    GET TIME STAMP FIELD lv_now.
    SELECT addrnumber FROM but021_fs
      WHERE partner = @iv_bp AND adr_kind = 'XXDEFAULT'
        AND valid_from <= @lv_now AND valid_to >= @lv_now
      ORDER BY valid_to DESCENDING
      INTO @rv UP TO 1 ROWS.
    ENDSELECT.
    IF sy-subrc <> 0.
      " No usage valid today: the one that was valid last.
      CLEAR rv.
      SELECT addrnumber FROM but021_fs
        WHERE partner = @iv_bp AND adr_kind = 'XXDEFAULT'
        ORDER BY valid_to DESCENDING
        INTO @rv UP TO 1 ROWS.
      ENDSELECT.
      IF sy-subrc <> 0.
        CLEAR rv.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD own_addr_no.
    CLEAR rv.
    IF gc_side = 'C'.
      SELECT SINGLE adrnr FROM kna1 WHERE kunnr = @iv_num INTO @rv.
    ELSE.
      SELECT SINGLE adrnr FROM lfa1 WHERE lifnr = @iv_num INTO @rv.
    ENDIF.
    IF sy-subrc <> 0.
      CLEAR rv.
    ENDIF.
  ENDMETHOD.

  METHOD std_addr_no.
    CLEAR rv.
    DATA(lv_bp) = bp_of( iv_num ).
    IF lv_bp IS INITIAL.
      RETURN.
    ENDIF.
    DATA lv_adrnr TYPE ad_addrnum.
    IF gc_side = 'C'.
      SELECT SINGLE adrnr FROM kna1 WHERE kunnr = @iv_num INTO @lv_adrnr.
    ELSE.
      SELECT SINGLE adrnr FROM lfa1 WHERE lifnr = @iv_num INTO @lv_adrnr.
    ENDIF.
    IF sy-subrc = 0 AND lv_adrnr IS NOT INITIAL.
      SELECT SINGLE addrnumber FROM but020
        WHERE partner = @lv_bp AND addrnumber = @lv_adrnr INTO @rv.
      IF sy-subrc <> 0.
        CLEAR rv.
      ENDIF.
    ENDIF.
    IF rv IS INITIAL.
      rv = std_addr_bp( lv_bp ).
    ENDIF.
  ENDMETHOD.

  METHOD std_addr_guid.
    DATA(lv_bp) = bp_of( iv_num ).
    IF lv_bp IS INITIAL.
      RETURN.
    ENDIF.
    DATA lv_adrnr TYPE ad_addrnum.
    IF gc_side = 'C'.
      SELECT SINGLE adrnr FROM kna1 WHERE kunnr = @iv_num INTO @lv_adrnr.
    ELSE.
      SELECT SINGLE adrnr FROM lfa1 WHERE lifnr = @iv_num INTO @lv_adrnr.
    ENDIF.
    IF sy-subrc = 0 AND lv_adrnr IS NOT INITIAL.
      SELECT SINGLE address_guid FROM but020
        WHERE partner = @lv_bp AND addrnumber = @lv_adrnr INTO @rv.
      IF sy-subrc <> 0.
        CLEAR rv.
      ENDIF.
    ENDIF.
    IF rv IS INITIAL.
      DATA(lv_std) = std_addr_bp( lv_bp ).
      IF lv_std IS NOT INITIAL.
        SELECT SINGLE address_guid FROM but020
          WHERE partner = @lv_bp AND addrnumber = @lv_std INTO @rv.
        IF sy-subrc <> 0.
          CLEAR rv.
        ENDIF.
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD ok_bpgrp.
    DATA(lv_grp) = CONV bu_group( iv ).
    SELECT SINGLE @abap_true FROM tb001 WHERE bu_group = @lv_grp INTO @rv.
  ENDMETHOD.

  METHOD bp_group.
    IF gc_side = 'C'.
      SELECT SINGLE grouping FROM cvic_cust_to_bp1 WHERE account_group = @iv_ktogr INTO @rv.
    ELSE.
      SELECT SINGLE grouping FROM cvic_vend_to_bp1 WHERE account_group = @iv_ktogr INTO @rv.
    ENDIF.
  ENDMETHOD.

  METHOD bp_roles.
    IF gc_side = 'C'.
      SELECT role FROM cvic_cust_to_bp2 WHERE account_group = @iv_ktogr INTO TABLE @rt.
    ELSE.
      SELECT role FROM cvic_vend_to_bp2 WHERE account_group = @iv_ktogr INTO TABLE @rt.
    ENDIF.
  ENDMETHOD.

  METHOD has_role.
    IF iv_bp IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE @abap_true FROM but100
      WHERE partner = @iv_bp AND rltyp = @iv_role INTO @rv.
  ENDMETHOD.

  METHOD nrart.
    SELECT SINGLE nrart FROM tpar WHERE parvw = @iv_parvw INTO @rv.
  ENDMETHOD.

  METHOD mand_roles.
    IF gc_side <> 'C' OR iv_num IS INITIAL.
      RETURN.
    ENDIF.
    DATA lv_kunnr TYPE kunnr.
    DATA lv_ktokd TYPE ktokd.
    DATA lv_pargr TYPE pargr.
    CLEAR: lv_kunnr, lv_ktokd, lv_pargr.
    lv_kunnr = lcl_util=>alpha( iv_in = iv_num iv_len = 10 ).
    SELECT SINGLE ktokd FROM kna1 WHERE kunnr = @lv_kunnr INTO @lv_ktokd.
    IF sy-subrc <> 0 OR lv_ktokd IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE pargr FROM tkupa WHERE ktokd = @lv_ktokd INTO @lv_pargr.
    IF sy-subrc <> 0 OR lv_pargr IS INITIAL.
      RETURN.
    ENDIF.
    SELECT parvw, sortf FROM tpaer
      WHERE pargr = @lv_pargr AND papfl = @abap_true
      INTO TABLE @DATA(lt_p).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    SORT lt_p BY sortf parvw.
    LOOP AT lt_p INTO DATA(ls_p).
      APPEND CONV string( ls_p-parvw ) TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD bp_banks.
    IF iv_bp IS INITIAL.
      RETURN.
    ENDIF.
    DATA lv_now TYPE timestamp.
    GET TIME STAMP FIELD lv_now.
    SELECT bkvid, banks, bankl, bankn, bk_valid_from, bk_valid_to FROM but0bk
      WHERE partner = @iv_bp ORDER BY bkvid INTO TABLE @DATA(lt_db).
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
    rv = 1.
    IF iv_bp IS INITIAL.
      RETURN.
    ENDIF.
    SELECT bkvid FROM but0bk WHERE partner = @iv_bp INTO TABLE @DATA(lt_id).
    LOOP AT lt_id INTO DATA(ls_id).
      IF ls_id-bkvid CO '0123456789' AND CONV i( ls_id-bkvid ) >= rv.
        rv = CONV i( ls_id-bkvid ) + 1.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD bp_is_org.
    SELECT SINGLE type FROM but000 WHERE partner = @iv_bp INTO @DATA(lv_type).
    rv = xsdbool( lv_type = gc_org ).
  ENDMETHOD.

  METHOD bp_ext.
    DATA lv_nr TYPE nrnr.
    DATA(lv_grp) = CONV bu_group( iv_group ).
    TRY.
        SELECT SINGLE ('NRRNG') FROM tb001 WHERE bu_group = @lv_grp INTO @lv_nr.
      CATCH cx_root INTO DATA(lx_nr).
        lcl_note=>add( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 139 ) &&
|{ lv_grp }| &&
lcl_t=>j( 140 )
ELSE |The number range of BP grouping { lv_grp } could not be read from TB001 | ) &&
                       COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 141 ) &&
|{ lx_nr->get_text( ) }| &&
lcl_t=>j( 142 )
ELSE |({ lx_nr->get_text( ) }) - the number of the file is not handed to the business | ) &&
                       COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 143 )
ELSE |partner; SAP assigns or asks for the number| ) ).
        RETURN.
    ENDTRY.
    IF lv_nr IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE externind FROM nriv
      WHERE object = 'BU_PARTNER' AND nrrangenr = @lv_nr INTO @DATA(lv_x).
    rv = xsdbool( lv_x = abap_true ).
  ENDMETHOD.

  METHOD tax_cat.
    DATA(lv_type) = CONV bptaxtype( |{ to_upper( condense( CONV string( iv_country ) ) ) }{ iv_digit }| ).
    SELECT SINGLE taxtype FROM tfktaxnumtype WHERE taxtype = @lv_type INTO @rv.
  ENDMETHOD.

  METHOD taxnum_of.
    CLEAR: ev_num, ev_numxl, rv.
    IF iv_bp IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE taxnum, taxnumxl FROM dfkkbptaxnum
      WHERE partner = @iv_bp AND taxtype = @iv_type
      INTO (@ev_num, @ev_numxl).
    rv = xsdbool( sy-subrc = 0 ).
  ENDMETHOD.

  METHOD bank_exists.
    DATA(lv_banks) = CONV banks( to_upper( condense( CONV string( iv_banks ) ) ) ).
    DATA(lv_bankl) = CONV bankk( to_upper( condense( CONV string( iv_bankl ) ) ) ).
    SELECT SINGLE @abap_true FROM bnka
      WHERE banks = @lv_banks AND bankl = @lv_bankl INTO @rv.
  ENDMETHOD.

  METHOD bank_key_full.
    rv = to_upper( condense( CONV string( iv_bankl ) ) ).
    IF rv IS INITIAL OR iv_banks IS INITIAL OR rv CN '0123456789' OR strlen( rv ) >= 15.
      RETURN.
    ENDIF.
    " Known as it stands: nothing to restore.
    IF bank_exists( iv_banks = iv_banks iv_bankl = rv ) = abap_true.
      RETURN.
    ENDIF.
    DATA: lv_w    TYPE i,
          lv_hits TYPE i,
          lv_hit  TYPE string.
    CLEAR: lv_w, lv_hits, lv_hit.
    lv_w = strlen( rv ) + 1.
    WHILE lv_w <= 15.
      DATA(lv_pad) = |{ rv WIDTH = lv_w ALIGN = RIGHT PAD = '0' }|.
      IF bank_exists( iv_banks = iv_banks iv_bankl = lv_pad ) = abap_true.
        lv_hits = lv_hits + 1.
        lv_hit  = lv_pad.
      ENDIF.
      lv_w = lv_w + 1.
    ENDWHILE.
    IF lv_hits = 1.
      rv = lv_hit.
    ENDIF.
  ENDMETHOD.

  METHOD bank_acct_len.
    DATA: lv_land TYPE t005-land1,
          lv_len  TYPE t005-lnbkn,
          lv_rule TYPE t005-prbkn.
    CLEAR: rv, lv_land, lv_len, lv_rule.
    lv_land = to_upper( condense( CONV string( iv_banks ) ) ).
    IF lv_land IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE lnbkn, prbkn FROM t005 WHERE land1 = @lv_land INTO (@lv_len, @lv_rule).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    " Rules 3, 4, 7, 8: "length to be kept to exactly" (domain PR005).
    IF lv_rule = '3' OR lv_rule = '4' OR lv_rule = '7' OR lv_rule = '8'.
      rv = lv_len.
    ENDIF.
    " Japan: an account number has seven digits, written with its leading
    " zeros (Zengin format) - also where the country's rule in T005 only
    " gives a maximum length (M4R, 15.12.2026: account 0202108 of the file
    " as 202108 stayed 202108).
    IF rv = 0 AND lv_land = 'JP'.
      rv = 7.
    ENDIF.
  ENDMETHOD.

  METHOD post_len.
    DATA: lv_pland TYPE t005-land1,
          lv_plen  TYPE t005-lnplz,
          lv_prule TYPE t005-prplz.
    CLEAR: rv, lv_pland, lv_plen, lv_prule.
    lv_pland = to_upper( condense( CONV string( iv_land ) ) ).
    IF lv_pland IS INITIAL.
      RETURN.
    ENDIF.
    SELECT SINGLE lnplz, prplz FROM t005 WHERE land1 = @lv_pland INTO (@lv_plen, @lv_prule).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.
    " Rules 3, 4, 7, 8: "length to be kept to exactly" (domain PR005).
    IF lv_prule = '3' OR lv_prule = '4' OR lv_prule = '7' OR lv_prule = '8'.
      rv = lv_plen.
    ENDIF.
  ENDMETHOD.

  METHOD bp_inds.
    IF iv_bp IS INITIAL.
      RETURN.
    ENDIF.
    SELECT istype, ind_sector, isdef FROM but0is
      WHERE partner = @iv_bp ORDER BY istype, ind_sector
      INTO CORRESPONDING FIELDS OF TABLE @rt.
  ENDMETHOD.

  METHOD ind_map.
    DATA lr_tab TYPE REF TO data.
    FIELD-SYMBOLS: <lt_any> TYPE STANDARD TABLE,
                   <ls_any> TYPE any,
                   <lv_b>   TYPE any,
                   <lv_t>   TYPE any,
                   <lv_s>   TYPE any.
    TRY.
        CREATE DATA lr_tab TYPE STANDARD TABLE OF (iv_tab).
        ASSIGN lr_tab->* TO <lt_any>.
        SELECT * FROM (iv_tab) INTO TABLE @<lt_any> UP TO 20000 ROWS.
      CATCH cx_root INTO DATA(lx_im).
        lcl_note=>add( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 144 ) &&
|{ iv_tab }| &&
lcl_t=>j( 145 )
ELSE |The assignment of industry keys to industries ({ iv_tab }) could not be read | ) &&
                       COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 141 ) &&
|{ lx_im->get_text( ) }| &&
lcl_t=>j( 146 )
ELSE |({ lx_im->get_text( ) }) - an industry key of the file is sent as it is, without | ) &&
                       COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 147 )
ELSE |the partner's industry| ) ).
        RETURN.
    ENDTRY.
    LOOP AT <lt_any> ASSIGNING <ls_any>.
      ASSIGN COMPONENT 'BRSCH'      OF STRUCTURE <ls_any> TO <lv_b>.
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
      ASSIGN COMPONENT 'ISTYPE'     OF STRUCTURE <ls_any> TO <lv_t>.
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
      ASSIGN COMPONENT 'IND_SECTOR' OF STRUCTURE <ls_any> TO <lv_s>.
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
      " An industry filed under no industry system is not one a partner
      " can have (Cipla, TB038A, BP 100154602, 20.11.2026).
      IF <lv_t> IS INITIAL OR <lv_s> IS INITIAL OR <lv_b> IS INITIAL.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( brsch = condense( CONV string( <lv_b> ) ) istype = <lv_t> ind_sector = <lv_s> ) TO rt.
    ENDLOOP.
  ENDMETHOD.

  METHOD inds_for.
    IF mv_mrd = abap_false.
      mt_m1  = ind_map( 'TP038M1' ).
      mt_m2  = ind_map( 'TP038M2' ).
      mv_mrd = abap_true.
    ENDIF.
    DATA(lv_b) = to_upper( condense( CONV string( iv_brsch ) ) ).
    LOOP AT mt_m1 INTO DATA(ls_m) WHERE brsch = lv_b.
      APPEND VALUE #( istype = ls_m-istype ind_sector = ls_m-ind_sector
                      isdef  = xsdbool( line_exists( mt_m2[ brsch = lv_b istype = ls_m-istype
                                                            ind_sector = ls_m-ind_sector ] ) ) ) TO rt.
    ENDLOOP.
    " An industry assigned to the key in the other direction only.
    LOOP AT mt_m2 INTO ls_m WHERE brsch = lv_b.
      IF NOT line_exists( rt[ istype = ls_m-istype ind_sector = ls_m-ind_sector ] ).
        APPEND VALUE #( istype = ls_m-istype ind_sector = ls_m-ind_sector ) TO rt.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

ENDCLASS.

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
    DATA lt_pack TYPE RANGE OF lifnr.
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
        APPEND VALUE #( sign = 'I' option = 'EQ' low = CONV lifnr( lv_n ) ) TO lt_pack.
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
          APPEND COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 124 ) &&
|{ is_g-tab }| &&
lcl_t=>j( 103 ) &&
|{ is_g-text }| &&
lcl_t=>j( 148 ) &&
|{ lx_sql->get_text( ) }|
ELSE |Table { is_g-tab } ({ is_g-text }) could not be read: { lx_sql->get_text( ) }| ) TO mt_err.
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
             num     TYPE lifnr,
             partner TYPE bu_partner,
           END OF ty_np.
    DATA lt_np TYPE STANDARD TABLE OF ty_np WITH EMPTY KEY.
    DATA lt_k  TYPE STANDARD TABLE OF lifnr WITH EMPTY KEY.
    LOOP AT it_num INTO DATA(lv_n).
      APPEND CONV lifnr( lv_n ) TO lt_k.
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
          APPEND COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 124 ) &&
|{ is_g-tab }| &&
lcl_t=>j( 103 ) &&
|{ is_g-text }| &&
lcl_t=>j( 148 ) &&
|{ lx_sql->get_text( ) }|
ELSE |Table { is_g-tab } ({ is_g-text }) could not be read: { lx_sql->get_text( ) }| ) TO mt_err.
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
    DATA lt_k  TYPE STANDARD TABLE OF lifnr WITH EMPTY KEY.
    LOOP AT it_num INTO DATA(lv_n).
      APPEND CONV lifnr( lv_n ) TO lt_k.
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
             num  TYPE lifnr,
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
      READ TABLE lt_pp INTO DATA(ls_pp) WITH KEY num = CONV lifnr( <ls_anp>-num ).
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
        DATA(lv_sadr) = lcl_cfg=>std_addr_no( CONV lifnr( <ls_anp>-num ) ).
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
        APPEND COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 124 ) &&
|{ gc_dsdtab }| &&
lcl_t=>j( 149 ) &&
|{ lx_dsd->get_text( ) }|
ELSE |Table { gc_dsdtab } (planning points of a driver) could not be read: { lx_dsd->get_text( ) }| ) TO mt_err.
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
        APPEND COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 124 ) &&
|{ gc_isjtab }| &&
lcl_t=>j( 150 ) &&
|{ lx_isj->get_text( ) }|
ELSE |Table { gc_isjtab } (invoice summary data, Japan) could not be read: { lx_isj->get_text( ) }| ) TO mt_err.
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
                                   THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 151 )
ELSE `Text, tab-separated (*.txt)|*.txt|` )
                                   ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 152 )
ELSE `Excel workbook (*.xlsx)|*.xlsx|` ) ).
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
    DATA(lv_def) = |VEND_BP_MAINT_{ sy-datum }.{ lv_ext }|.
    cl_gui_frontend_services=>file_save_dialog(
      EXPORTING  window_title      = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 153 )
ELSE 'Save the file' )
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
      RAISE EXCEPTION NEW lcx_dl( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 154 ) &&
|{ p_file }| &&
lcl_t=>j( 155 )
ELSE |The file { p_file } could not be written - is it open in Excel?| ) ).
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
      RAISE EXCEPTION NEW lcx_dl( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 154 ) &&
|{ p_file }| &&
lcl_t=>j( 3 )
ELSE |The file { p_file } could not be read| ) ).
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
          RAISE EXCEPTION NEW lcx_dl( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 156 ) &&
|{ lv_cp }| &&
lcl_t=>j( 157 ) &&
|{ lx1->get_text( ) }|
ELSE |The file could not be read as { lv_cp }: { lx1->get_text( ) }| ) ).
      ENDTRY.
    ENDIF.
    TRY.
        rv = cl_abap_conv_codepage=>create_in( codepage = `UTF-8` )->convert( lv_x ).
      CATCH cx_root.
        TRY.
            rv = cl_abap_conv_codepage=>create_in( codepage = `Shift_JIS` )->convert( lv_x ).
          CATCH cx_root INTO DATA(lx2).
            RAISE EXCEPTION NEW lcx_dl( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 158 )
ELSE |The file's encoding is not recognised - save it as | ) &&
                                        COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 159 ) &&
|{ lx2->get_text( ) }| &&
lcl_t=>j( 111 )
ELSE |"Unicode Text" or UTF-8 ({ lx2->get_text( ) })| ) ).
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
        RAISE EXCEPTION NEW lcx_dl( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 160 ) &&
|{ lx->get_text( ) }|
ELSE |The text file could not be encoded: { lx->get_text( ) }| ) ).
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
                                   THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 161 ) &&
|{ ls_f-text }|
ELSE |(key) { ls_f-text }| )
                                   ELSE ls_f-text ).
      IF lv_also IS NOT INITIAL.
        lv_text = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_text }| &&
lcl_t=>j( 162 ) &&
|{ lv_also }|
ELSE |{ lv_text } - also { lv_also }| ).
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
      ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 163 ) &&
|{ lv_r }| &&
lcl_t=>j( 164 )
ELSE |Fields of one repeating part per file only - this choice has { lv_r }| ).
      RETURN.
    ENDIF.
    DATA(lv_rep) = VALUE ty_grp( lt_rep[ 1 ] OPTIONAL ).
    IF lv_rep IS NOT INITIAL.
      IF iv_free = abap_false.
        DATA(lt_ok) = allowed_with( lv_rep ).
        LOOP AT lt_pick INTO ls_f.
          IF NOT line_exists( lt_ok[ table_line = CONV string( ls_f-grp ) ] ).
            ev_err = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lcl_cat=>grp( lv_rep )-text }| &&
lcl_t=>j( 165 )
ELSE |{ lcl_cat=>grp( lv_rep )-text } can only be combined with general data | ) &&
                     COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 166 ) &&
|{ lcl_cat=>grp( lcl_cat=>root_of( lv_rep ) )-text }| &&
lcl_t=>j( 167 ) &&
|{ ls_f-name }| &&
lcl_t=>j( 168 )
ELSE |and { lcl_cat=>grp( lcl_cat=>root_of( lv_rep ) )-text } - remove { ls_f-name }| ).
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
          lv_org   TYPE ekorg.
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
      DATA(lv_unk) = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 169 ) &&
|{ lines( lt_unk ) }| &&
lcl_t=>j( 170 ) &&
|{ lt_unk[ 1 ] }| &&
lcl_t=>j( 126 )
ELSE |{ lines( lt_unk ) } chosen field(s) are not known (first: { lt_unk[ 1 ] }) - choose the | ) &&
                     COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 171 )
ELSE |fields again. Nothing was written| ).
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
        DATA(lv_dberr) = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 172 ) &&
|{ lt_dberr[ 1 ] }|
ELSE |Nothing was written. { lt_dberr[ 1 ] }| ).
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
              lv_cell = COND #( WHEN p_crt = abap_false THEN lcl_val=>to_ext( is_f = ls_f iv_val = CONV lifnr( lv_n ) ) ).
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
                                  THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 103 ) &&
|{ lv_auto }| &&
lcl_t=>j( 174 ) &&
|{ COND string( WHEN p_crt = abap_true
                                         THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 173 )
ELSE ` and the fields a new record needs` ) ) }| &&
lcl_t=>j( 111 )
ELSE | ({ lv_auto } added automatically: keys{ COND string( WHEN p_crt = abap_true
                                         THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 173 )
ELSE ` and the fields a new record needs` ) ) })| ) ).
    DATA(lv_what) = COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ).
    DATA(lv_nl) = COND string( WHEN lv_nolink > 0
                               THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 175 ) &&
|{ lv_nolink }| &&
lcl_t=>j( 176 ) &&
|{ lv_what }| &&
lcl_t=>j( 177 )
ELSE | - { lv_nolink } business partner(s) of the selection have no { lv_what } | ) &&
                                    COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 178 )
ELSE |and are not in the file| ) ).
    IF lt_rows IS INITIAL AND ( s_num[] IS NOT INITIAL OR s_bp[] IS NOT INITIAL ).
      " A selection that finds nothing is not a template that was asked for.
      DATA(lv_none) = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 179 ) &&
|{ lv_what }| &&
lcl_t=>j( 180 ) &&
|{ p_file }| &&
lcl_t=>j( 181 )
ELSE |No { lv_what } found for the selection - the file written to { p_file } has the | ) &&
                      COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 182 ) &&
|{ lv_nl }|
ELSE |headings only{ lv_nl }| ).
      MESSAGE lv_none TYPE 'S' DISPLAY LIKE 'W'.
    ELSEIF lt_rows IS INITIAL.
      DATA(lv_tmpl) = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lines( lt_head ) }| &&
lcl_t=>j( 183 ) &&
|{ lv_added }| &&
lcl_t=>j( 184 ) &&
|{ p_file }| &&
lcl_t=>j( 185 )
ELSE |Template with { lines( lt_head ) } columns{ lv_added } written to { p_file }| ).
      MESSAGE lv_tmpl TYPE 'S'.
    ELSE.
      DATA(lv_done) = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lines( lt_rows ) }| &&
lcl_t=>j( 186 ) &&
|{ lines( lt_head ) }| &&
lcl_t=>j( 183 ) &&
|{ lv_added }| &&
lcl_t=>j( 187 )
ELSE |{ lines( lt_rows ) } rows, { lines( lt_head ) } columns{ lv_added } written to | ) &&
                      |{ p_file }{ lv_nl }| &&
                      |{ COND string( WHEN lv_first = abap_true
                                      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 188 )
ELSE ` - sample: the first entry of each repeating part` ) ) }| &&
                      |{ COND string( WHEN lv_stack = abap_true
                                      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 189 )
ELSE ` - one row per entry (bank account, partner function ...); the cells of the other parts are empty in that row` ) ) }|.
      IF lv_nolink > 0.
        MESSAGE lv_done TYPE 'S' DISPLAY LIKE 'W'.
      ELSE.
        MESSAGE lv_done TYPE 'S'.
      ENDIF.
    ENDIF.
  ENDMETHOD.

ENDCLASS.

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
    "! of the number: each business partner is replaced by its supplier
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
    DATA(lv_bw) = COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ).
    DATA(lv_bb) = ``.
    " The file names the record itself as well: that column decides.
    IF lv_ki > 0.
      MODIFY ct_head FROM lv_bb INDEX lv_bi.
      mo_log->add( iv_type = 'I'
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 190 ) &&
|{ lcl_util=>col_letter( lv_bi ) }| &&
lcl_t=>j( 191 )
ELSE |Column BP ({ lcl_util=>col_letter( lv_bi ) }) is not read: the file names its | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_bw }| &&
lcl_t=>j( 192 ) &&
|{ lcl_util=>col_letter( lv_ki ) }| &&
lcl_t=>j( 193 )
ELSE |records by { lv_bw } number (column { lcl_util=>col_letter( lv_ki ) })| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 194 ) &&
|{ lcl_util=>col_letter( lv_bi ) }| &&
lcl_t=>j( 126 )
ELSE |This row has no business partner (column { lcl_util=>col_letter( lv_bi ) }) - | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 195 )
ELSE |the record cannot be found| ) ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      IF strlen( lv_bv ) > 10.
        mo_log->add( iv_row = <ls_br>-row iv_field = ct_head[ lv_bi ] iv_new = lv_bv iv_type = 'E'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_bv }| &&
lcl_t=>j( 196 )
ELSE |"{ lv_bv }" is no business partner number (longer than 10 characters)| ) ).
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
                                THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 197 ) &&
|{ lv_bv }| &&
lcl_t=>j( 198 ) &&
|{ lv_bw }| &&
lcl_t=>j( 199 )
ELSE |Business partner { lv_bv } does not exist or has no { lv_bw }| )
                                ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 197 ) &&
|{ lv_bv }| &&
lcl_t=>j( 200 ) &&
|{ lv_bw }| &&
lcl_t=>j( 201 ) &&
|{ lines( lt_bn ) }| &&
lcl_t=>j( 202 )
ELSE |Business partner { lv_bv } has { lines( lt_bn ) } { lv_bw }s - name the | ) &&
                                     COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 203 ) &&
|{ ls_bg-numfld }| &&
lcl_t=>j( 204 ) &&
|{ lv_bw }| &&
lcl_t=>j( 205 )
ELSE |{ lv_bw } in a column { ls_bg-numfld } instead| ) ) ).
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
                 iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 190 ) &&
|{ lcl_util=>col_letter( lv_bi ) }| &&
lcl_t=>j( 206 )
ELSE |Column BP ({ lcl_util=>col_letter( lv_bi ) }) names business partners: each was read | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 207 ) &&
|{ lv_bw }| &&
lcl_t=>j( 103 ) &&
|{ lv_bkey }| &&
lcl_t=>j( 208 )
ELSE |as its { lv_bw } ({ lv_bkey })| ) ).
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
                 iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 209 )
ELSE |Columns TXLINE_01 and TXLINE_02 (LSMW object XD02_CCEJ_SD8) are lines 1 and 2 of one | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 210 )
ELSE |text: read together as the dispatcher instructions (TEXT-KNVV-Z910)| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 211 ) &&
|{ lv_pnm }| &&
lcl_t=>j( 212 )
ELSE |This row names a contact person ({ lv_pnm }) without a contact number, in a file | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 213 ) &&
|{ lcl_util=>col_letter( lv_pn ) }| &&
lcl_t=>j( 214 )
ELSE |that names contact persons by their number (column { lcl_util=>col_letter( lv_pn ) }) | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 215 )
ELSE |- a new contact person has no number yet: put new contact persons in a file of | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 216 )
ELSE |their own| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 217 )
ELSE |This row has data of a contact person but no last name (column | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lcl_util=>col_letter( lv_cl ) }| &&
lcl_t=>j( 218 )
ELSE |{ lcl_util=>col_letter( lv_cl ) }) - a contact person is a business partner of its | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 219 )
ELSE |own and needs one| ) ).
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
    DATA(lv_whose) = COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ).
    mo_log->add( iv_type = 'I'
                 iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 220 ) &&
|{ lines( mt_cp ) }| &&
lcl_t=>j( 221 )
ELSE |{ lines( mt_cp ) } new contact person(s) in the file: each is created as a business | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 222 ) &&
|{ lv_whose }| &&
lcl_t=>j( 223 )
ELSE |partner (person) and linked to its { lv_whose } as contact person, after the record | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 224 )
ELSE |itself is saved| ) ).
  ENDMETHOD.

  METHOD add_contacts.
    rv = abap_true.
    DATA(lv_part) = lcl_cat=>grp( 'CONT' )-text.
    DATA(lv_side) = COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ).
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
        DATA lv_n     TYPE lifnr.
        CLEAR: lv_last, lv_first, lv_have, lv_n.
        lv_last  = <ls_cp>-last.
        lv_first = <ls_cp>-first.
        lv_n     = iv_num.
        IF lv_n IS NOT INITIAL.
          SELECT SINGLE parnr FROM knvk
            WHERE lifnr = @lv_n AND name1 = @lv_last AND namev = @lv_first
            INTO @lv_have.
          IF sy-subrc = 0 AND lv_have IS NOT INITIAL.
            DATA(lv_old) = CONV string( lv_have ).
            SHIFT lv_old LEFT DELETING LEADING '0'.
            mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'I'
                         iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ lv_who }| &&
lcl_t=>j( 226 ) &&
|{ lv_old }| &&
lcl_t=>j( 126 )
ELSE |Contact person { lv_who } exists already (contact { lv_old }) - | ) &&
                                  COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 227 )
ELSE |not created again| ) ).
            CONTINUE.
          ENDIF.
        ENDIF.
        IF p_test = abap_true.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'I'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ lv_who }| &&
lcl_t=>j( 228 )
ELSE |Contact person { lv_who } would be created as a business partner and linked | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 229 )
ELSE |(test run)| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ lv_who }| &&
lcl_t=>j( 230 )
ELSE |Contact person { lv_who } was NOT created - the record has no business partner | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 231 )
ELSE |to link it to| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ lv_who }| &&
lcl_t=>j( 232 )
ELSE |Contact person { lv_who } was NOT created - no GUID could be generated| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ lv_who }| &&
lcl_t=>j( 233 )
ELSE |Contact person { lv_who } was NOT created - SAP refused its business partner for | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 234 )
ELSE |the reason(s) above (lines starting "SAP:")| ) ).
          rv = abap_false.
          CONTINUE.
        ENDIF.
        DATA(lv_pbp) = lcl_cfg=>bp_by_guid( lv_pg ).
        IF lv_pbp IS INITIAL.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ lv_who }| &&
lcl_t=>j( 235 )
ELSE |Contact person { lv_who } was NOT created - SAP shows no business partner for it | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 236 )
ELSE |after the save| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 197 ) &&
|{ lv_pbp ALPHA = OUT }| &&
lcl_t=>j( 103 ) &&
|{ lv_who }| &&
lcl_t=>j( 237 )
ELSE |Business partner { lv_pbp ALPHA = OUT } ({ lv_who }) was created, but SAP's | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 238 )
ELSE |interface has no place for the relationship here - link it in BP (relationship | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 239 )
ELSE |"has contact person")| ) ).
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
                         iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ lv_who }| &&
lcl_t=>j( 240 ) &&
|{ to_lower( lv_an ) }| &&
lcl_t=>j( 241 ) &&
|{ lv_av }| &&
lcl_t=>j( 242 )
ELSE |{ to_lower( lv_an ) } { lv_av } of contact person { lv_who } was not set - SAP's | ) &&
                                  COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 243 )
ELSE |interface has no place for it here| ) ).
            CONTINUE.
          ENDIF.
          put( ir = lr_rel iv_path = |CENTRAL_DATA-CONTACT-CENTRAL_DATA-DATA-{ lv_an }|  iv_val = lv_av ).
          put( ir = lr_rel iv_path = |CENTRAL_DATA-CONTACT-CENTRAL_DATA-DATAX-{ lv_an }| iv_val = abap_true ).
        ENDLOOP.
        IF post( is_ext = ls_x is_obj = ls_po ) = abap_false.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 197 ) &&
|{ lv_pbp ALPHA = OUT }| &&
lcl_t=>j( 103 ) &&
|{ lv_who }| &&
lcl_t=>j( 244 )
ELSE |Business partner { lv_pbp ALPHA = OUT } ({ lv_who }) was created, but could NOT be | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 245 )
ELSE |linked as contact person - see the reason(s) above; link it in BP (relationship | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 246 )
ELSE |"has contact person") or delete it| ) ).
          rv = abap_false.
          CONTINUE.
        ENDIF.
        " ---- 3. what the customer / supplier shows now
        CLEAR lv_have.
        SELECT SINGLE parnr FROM knvk
          WHERE lifnr = @lv_n AND name1 = @lv_last AND namev = @lv_first
          INTO @lv_have.
        IF sy-subrc <> 0 OR lv_have IS INITIAL.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'W'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 197 ) &&
|{ lv_pbp ALPHA = OUT }| &&
lcl_t=>j( 103 ) &&
|{ lv_who }| &&
lcl_t=>j( 247 )
ELSE |Business partner { lv_pbp ALPHA = OUT } ({ lv_who }) was created and linked, but the | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_side }| &&
lcl_t=>j( 248 )
ELSE |{ lv_side } shows no contact person of that name - check the relationship in BP | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 249 )
ELSE |and MDS_PPO2| ) ).
          rv = abap_false.
        ELSE.
          DATA(lv_cno) = CONV string( lv_have ).
          SHIFT lv_cno LEFT DELETING LEADING '0'.
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'S'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ lv_who }| &&
lcl_t=>j( 250 ) &&
|{ lv_pbp ALPHA = OUT }| &&
lcl_t=>j( 251 )
ELSE |Contact person { lv_who } created: business partner { lv_pbp ALPHA = OUT }, | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 252 ) &&
|{ lv_cno }|
ELSE |contact { lv_cno }| ) ).
        ENDIF.
        CATCH cx_root INTO DATA(lx_cp).
          discard( ).
          mo_log->add( iv_row = <ls_cp>-row iv_obj = iv_obj iv_part = lv_part iv_new = lv_who iv_type = 'E'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ lv_who }| &&
lcl_t=>j( 253 ) &&
|{ lx_cp->get_text( ) }| &&
lcl_t=>j( 241 )
ELSE |Unexpected error while contact person { lv_who } was created: { lx_cp->get_text( ) } | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 254 )
ELSE |- check in BP whether a business partner of that name was saved| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 255 )
ELSE |The file names partners in numbered columns (GPARN_01 ...) and in column | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lcl_util=>col_letter( lv_i ) }| &&
lcl_t=>j( 256 ) &&
|{ lv_h }| &&
lcl_t=>j( 257 )
ELSE |{ lcl_util=>col_letter( lv_i ) } "{ lv_h }" - use one of the two layouts| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 258 ) &&
|{ lv_par }| &&
lcl_t=>j( 259 ) &&
|{ ls_set-nn }| &&
lcl_t=>j( 260 )
ELSE |Partner { lv_par } has no partner function: fill column PARVW_{ ls_set-nn }, | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 261 ) &&
|{ ls_set-nn }| &&
lcl_t=>j( 262 )
ELSE |or give it as a fixed value on the selection screen (PARVW_{ ls_set-nn }=<function>) | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 263 )
ELSE |- the LSMW recording held the function as a constant| ) ).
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
                 iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 264 ) &&
|{ lv_cnt }| &&
lcl_t=>j( 265 )
ELSE |Partners in numbered columns (GPARN_01 ...): { lv_cnt } partner(s) read, each as an | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 266 ) &&
|{ lv_pvn }| &&
lcl_t=>j( 251 ) &&
|{ lcl_cat=>partner_name( ) }| &&
lcl_t=>j( 267 )
ELSE |entry of its own ({ lv_pvn }, { lcl_cat=>partner_name( ) })| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 268 ) &&
|{ lv_line }| &&
lcl_t=>j( 269 )
ELSE |Fixed value "{ lv_line }" is not FIELD=VALUE - write it like | ) &&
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 268 ) &&
|{ lv_line }| &&
lcl_t=>j( 271 ) &&
|{ COND string( WHEN lv_cerr IS NOT INITIAL THEN lv_cerr
                              ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_name }| &&
lcl_t=>j( 270 )
ELSE |{ lv_name } is not a field this program knows| ) ) }| &&
lcl_t=>j( 272 )
ELSE |Fixed value "{ lv_line }": { COND string( WHEN lv_cerr IS NOT INITIAL THEN lv_cerr
                              ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_name }| &&
lcl_t=>j( 270 )
ELSE |{ lv_name } is not a field this program knows| ) ) } - name the field TABLE-FIELD| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 268 ) &&
|{ lv_line }| &&
lcl_t=>j( 273 ) &&
|{ lv_fname }| &&
lcl_t=>j( 274 ) &&
|{ lv_dup }| &&
lcl_t=>j( 275 )
ELSE |Fixed value "{ lv_line }": the file has the column "{ lv_dup }" for { lv_fname } | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 276 )
ELSE |already - remove the fixed value or the column| ) ).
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
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 277 ) &&
|{ lv_fname }| &&
lcl_t=>j( 278 ) &&
|{ lv_val }| &&
lcl_t=>j( 279 )
ELSE |Fixed value of the selection screen: every row is read with { lv_fname } = { lv_val }| ) ).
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
                         iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ lcl_util=>col_letter( lv_i ) }| &&
lcl_t=>j( 281 )
ELSE |Column { lcl_util=>col_letter( lv_i ) } has data but no field name in row 1| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ lcl_util=>col_letter( lv_i ) }| &&
lcl_t=>j( 256 ) &&
|{ lv_hc }| &&
lcl_t=>j( 282 )
ELSE |Column { lcl_util=>col_letter( lv_i ) } "{ lv_hc }" has no value in any row - ignored| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ lcl_util=>col_letter( lv_i ) }| &&
lcl_t=>j( 256 ) &&
|{ lv_hc }| &&
lcl_t=>j( 283 )
ELSE |Column { lcl_util=>col_letter( lv_i ) } "{ lv_hc }" is read as the partner to be | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 284 )
ELSE |replaced: the entry of the partner function that has this partner gets the partner | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ gc_newpar }| &&
lcl_t=>j( 103 ) &&
|{ lcl_cat=>partner_name( ) }| &&
lcl_t=>j( 285 )
ELSE |of column { gc_newpar } ({ lcl_cat=>partner_name( ) }) - as the LSMW object did| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ lcl_util=>col_letter( lv_i ) }| &&
lcl_t=>j( 256 ) &&
|{ lv_hc }| &&
lcl_t=>j( 282 )
ELSE |Column { lcl_util=>col_letter( lv_i ) } "{ lv_hc }" has no value in any row - ignored| ) ).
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
                       ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ lcl_util=>col_letter( lv_i ) }| &&
lcl_t=>j( 256 ) &&
|{ lv_hc }| &&
lcl_t=>j( 286 )
ELSE |Column { lcl_util=>col_letter( lv_i ) } "{ lv_hc }" was a screen-control column of the | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 287 )
ELSE |LSMW recording and carried no data into SAP - ignored| ) ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_f-name }| &&
lcl_t=>j( 288 ) &&
|{ lcl_util=>col_letter( col_of( ls_f-name ) ) }| &&
lcl_t=>j( 241 )
ELSE |{ ls_f-name } is in the file twice - columns { lcl_util=>col_letter( col_of( ls_f-name ) ) } | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 289 ) &&
|{ lcl_util=>col_letter( lv_i ) }|
ELSE |and { lcl_util=>col_letter( lv_i ) }| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_take }| &&
lcl_t=>j( 288 ) &&
|{ lcl_util=>col_letter( col_of( lv_take ) ) }| &&
lcl_t=>j( 241 )
ELSE |{ lv_take } is in the file twice - columns { lcl_util=>col_letter( col_of( lv_take ) ) } | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 289 ) &&
|{ lcl_util=>col_letter( ls_p-idx ) }|
ELSE |and { lcl_util=>col_letter( ls_p-idx ) }| ) ).
        rv = abap_false.
        CONTINUE.
      ENDIF.
      DATA(ls_tf) = lcl_cat=>by_name( lv_take ).
      APPEND VALUE #( idx = ls_p-idx fld = ls_tf ) TO mt_col.
      mo_log->add( iv_field = ls_p-head iv_type = 'I'
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ lcl_util=>col_letter( ls_p-idx ) }| &&
lcl_t=>j( 256 ) &&
|{ ls_p-head }| &&
lcl_t=>j( 106 ) &&
|{ lv_take }| &&
lcl_t=>j( 241 )
ELSE |Column { lcl_util=>col_letter( ls_p-idx ) } "{ ls_p-head }" is read as { lv_take } | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 141 ) &&
|{ ls_tf-text }| &&
lcl_t=>j( 290 ) &&
|{ concat_lines_of( table = ls_p-alt sep = `, ` ) }| &&
lcl_t=>j( 291 )
ELSE |({ ls_tf-text }) - of { concat_lines_of( table = ls_p-alt sep = `, ` ) } the one | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN |{ COND string( WHEN lv_fit IS INITIAL THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 292 )
ELSE `the LSMW files meant` )
                                            ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 293 )
ELSE `the key columns and the other fields of this file fit` ) ) }| &&
lcl_t=>j( 294 )
ELSE |{ COND string( WHEN lv_fit IS INITIAL THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 292 )
ELSE `the LSMW files meant` )
                                            ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 293 )
ELSE `the key columns and the other fields of this file fit` ) ) }. Name the column | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 295 )
ELSE |TABLE-FIELD if another is meant| ) ).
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
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 296 ) &&
|{ lv_num }| &&
lcl_t=>j( 297 )
ELSE |A change needs the number column { lv_num }| ) ).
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
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 298 )
ELSE |The ACTION column needs a file with one repeating part - this one has | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lines( lt_reps ) }| &&
lcl_t=>j( 299 )
ELSE |{ lines( lt_reps ) }. Remove ACTION (an entry is added when it is new, changed | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 300 )
ELSE |when it exists), or split the file| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ ls_f-name }| &&
lcl_t=>j( 103 ) &&
|{ ls_f-text }| &&
lcl_t=>j( 304 ) &&
|{ COND string(
                                WHEN line_exists( mt_empty[ table_line = ls_f-name ] )
                                THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 301 )
ELSE `has no value in any row` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 199 )
ELSE `is missing` ) ) }| &&
lcl_t=>j( 305 ) &&
|{ COND string(
                                WHEN ls_f-key = abap_true
                                THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 302 )
ELSE `it identifies the record` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 303 )
ELSE `a new record needs it` ) ) }|
ELSE |Column { ls_f-name } ({ ls_f-text }) { COND string(
                                WHEN line_exists( mt_empty[ table_line = ls_f-name ] )
                                THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 301 )
ELSE `has no value in any row` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 199 )
ELSE `is missing` ) ) } - { COND string(
                                WHEN ls_f-key = abap_true
                                THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 302 )
ELSE `it identifies the record` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 303 )
ELSE `a new record needs it` ) ) }| ) ).
        APPEND ls_f-name TO lt_miss.
        rv = abap_false.
      ENDIF.
    ENDLOOP.
    " A file of the user's own making: one line that says what it lacks
    " and where a file with everything comes from.
    IF lt_miss IS NOT INITIAL.
      mo_log->add( iv_type = 'E'
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 308 ) &&
|{ COND string( WHEN p_crt = abap_true THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 306 )
ELSE `create new records` )
                            ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 307 )
ELSE `change records` ) ) }| &&
lcl_t=>j( 309 ) &&
|{ lines( lt_miss ) }| &&
lcl_t=>j( 310 )
ELSE |This file cannot be used to { COND string( WHEN p_crt = abap_true THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 306 )
ELSE `create new records` )
                            ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 307 )
ELSE `change records` ) ) } as it is - { lines( lt_miss ) } column(s) are missing: | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN |{ concat_lines_of( table = lt_miss sep = `, ` ) }| &&
lcl_t=>j( 311 )
ELSE |{ concat_lines_of( table = lt_miss sep = `, ` ) }. Add them to row 1 of the file, give | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 312 )
ELSE |a value every row shares under "Fixed values" on the selection screen (FIELD=VALUE, as | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 313 )
ELSE |the LSMW recording held it), or take a file written by "Download a file" - it has them| ) ).
    ENDIF.
    " ---- a new sales area / purchasing organisation as the copy of one
    " the record has (column COPY_FROM): a change only, and the new one
    " has to be named by its key columns.
    DATA(lv_cg) = COND ty_grp( WHEN gc_side = 'C' THEN 'SALE' ELSE 'PURC' ).
    DATA(lv_cwhat) = to_lower( lcl_cat=>grp( lv_cg )-text ).
    IF mv_copy > 0.
      IF p_crt = abap_true.
        mo_log->add( iv_field = gc_copy iv_type = 'E'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ gc_copy }| &&
lcl_t=>j( 314 )
ELSE |Column { gc_copy } is for a change only - remove the column. | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 315 ) &&
|{ lv_cwhat }| &&
lcl_t=>j( 316 )
ELSE |It copies a { lv_cwhat } the record has to a new one| ) ).
        rv = abap_false.
      ENDIF.
      LOOP AT lcl_cat=>key_names( lv_cg ) INTO DATA(lv_ck).
        IF col_of( lv_ck ) = 0.
          mo_log->add( iv_field = gc_copy iv_type = 'E'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ gc_copy }| &&
lcl_t=>j( 317 ) &&
|{ lv_cwhat }| &&
lcl_t=>j( 318 ) &&
|{ lv_ck }| &&
lcl_t=>j( 297 )
ELSE |Column { gc_copy } needs the key column { lv_ck } of the new { lv_cwhat }| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 319 )
ELSE |The file has key columns only - there is nothing to change. | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 320 )
ELSE |Add the columns of the fields to change. | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 321 ) &&
|{ lv_cwhat }| &&
lcl_t=>j( 322 )
ELSE |To add a { lv_cwhat } to a record: name the new one in the key columns. | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 323 ) &&
|{ gc_copy }| &&
lcl_t=>j( 324 )
ELSE |Then add column { gc_copy } with the one to copy from, or the columns of its fields| ) ).
        rv = abap_false.
      ENDIF.
    ENDIF.
    IF mv_rep IS INITIAL AND mv_act > 0.
      mo_log->add( iv_field = gc_action iv_type = 'W'
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 325 )
ELSE 'The ACTION column is only used with a repeating part - it is ignored' ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 326 ) &&
|{ lv_z2 }| &&
lcl_t=>j( 327 ) &&
|{ lv_z3 }| &&
lcl_t=>j( 328 )
ELSE |Leading zeros restored: the file's bank key { lv_z2 } / account { lv_z3 } is read | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 241 ) &&
|{ lv_zl }| &&
lcl_t=>j( 329 ) &&
|{ lv_zn }| &&
lcl_t=>j( 330 )
ELSE |as { lv_zl } / { lv_zn }| ) &&
                                COND string( WHEN lv_zl <> lv_z2 THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 331 ) &&
|{ lv_zl }| &&
lcl_t=>j( 332 )
ELSE | - bank { lv_zl } is the one in the bank | ) &&
                                                                      COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 333 ) &&
|{ lv_z1 }| &&
lcl_t=>j( 334 )
ELSE |master of { lv_z1 }| ) ) &&
                                COND string( WHEN lv_zn <> lv_z3 THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 335 ) &&
|{ lv_z1 }| &&
lcl_t=>j( 336 )
ELSE | - an account number of { lv_z1 } has | ) &&
                                                                      COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_zlen }| &&
lcl_t=>j( 337 )
ELSE |{ lv_zlen } digits| ) ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 338 )
ELSE |. Format the columns as text in Excel to keep the zeros| ) ).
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
    DATA(lv_me)    = COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ).
    DATA(lv_other) = COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ).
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
      rv = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 339 ) &&
|{ lv_other }| &&
lcl_t=>j( 340 ) &&
|{ lv_other }| &&
lcl_t=>j( 341 ) &&
|{ lv_oprog }| &&
lcl_t=>j( 342 )
ELSE | - it is the number of a { lv_other }: use the { lv_other } program ({ lv_oprog })| ).
      RETURN.
    ENDIF.
    " ---- a business partner of this number
    lv_bp = lv_n10.
    SELECT SINGLE partner FROM but000 WHERE partner = @lv_bp INTO @lv_bp.
    IF sy-subrc = 0.
      APPEND CONV string( lv_bp ) TO lt_bq.
      lt_own = lcl_cfg=>nums_of_bp( lt_bq ).
      IF lt_own IS INITIAL.
        rv = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 343 ) &&
|{ lv_bp }| &&
lcl_t=>j( 344 ) &&
|{ lv_me }| &&
lcl_t=>j( 345 ) &&
|{ lv_me }| &&
lcl_t=>j( 346 )
ELSE | - business partner { lv_bp } exists but has no { lv_me } in this client: create the { lv_me } | ) &&
             COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 347 )
ELSE |for it in BP first| ).
      ELSE.
        rv = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 343 ) &&
|{ lv_bp }| &&
lcl_t=>j( 348 ) &&
|{ lv_me }| &&
lcl_t=>j( 349 )
ELSE | - business partner { lv_bp } exists and its { lv_me } number is | ) &&
             COND string( WHEN lcl_t=>ja = abap_true
THEN |{ concat_lines_of( table = lt_own sep = `, ` ) }| &&
lcl_t=>j( 350 )
ELSE |{ concat_lines_of( table = lt_own sep = `, ` ) }: use that number| ).
      ENDIF.
      RETURN.
    ENDIF.
    rv = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 351 )
ELSE ` - choose Create to create it` ).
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
        ev_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 333 ) &&
|{ lv_rland }| &&
lcl_t=>j( 352 ) &&
|{ lv_rlen }| &&
lcl_t=>j( 337 )
ELSE |a postal code of { lv_rland } has { lv_rlen } digits| ).
      ENDIF.
      RETURN.
    ENDIF.
    " ---- the bank control key: no check table in the dictionary. In Japan
    " it is the account type, always two digits (01, 02, 04, 09).
    IF is_f-grp = 'BANK' AND is_f-fld = 'BKONT' AND strlen( iv_cell ) = 1.
      READ TABLE it_ctx INTO ls_rc WITH TABLE KEY fld = 'BANKS'.
      IF sy-subrc = 0 AND to_upper( ls_rc-val ) = 'JP'.
        rv     = |0{ iv_cell }|.
        ev_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 353 )
ELSE `the bank control key (account type) of JP has two digits` ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 354 )
ELSE 'No number in this row - a change needs one' ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 355 ) &&
|{ ls_old-row }| &&
lcl_t=>j( 356 ) &&
|{ ls_old-newx }| &&
lcl_t=>j( 357 )
ELSE |Row { ls_old-row } gives "{ ls_old-newx }" for the same field| ) ).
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
                       iv_type = 'E' iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 358 )
ELSE 'ACTION must be I (insert), U (update), D (delete) or empty' ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 359 ) &&
|{ condense( cell( is_row = ls_r iv_idx = mv_old ) ) }| &&
lcl_t=>j( 360 )
ELSE |The record has no partner { condense( cell( is_row = ls_r iv_idx = mv_old ) ) } | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 361 ) &&
|{ lv_k }| &&
lcl_t=>j( 362 )
ELSE |in this partner function ({ lv_k }) - nothing to replace. Check the partner | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 363 ) &&
|{ gc_oldpar }| &&
lcl_t=>j( 364 )
ELSE |function, the sales area and the partner of column { gc_oldpar }| ) ).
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
                         iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 280 ) &&
|{ gc_oldpar }| &&
lcl_t=>j( 365 )
ELSE |Column { gc_oldpar } names the partner to be replaced, but the row gives no new | ) &&
                                  COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 366 ) &&
|{ gc_newpar }| &&
lcl_t=>j( 103 ) &&
|{ lcl_cat=>partner_name( ) }| &&
lcl_t=>j( 367 )
ELSE |partner - fill column { gc_newpar } ({ lcl_cat=>partner_name( ) })| ) ).
            cs_obj-err = abap_true.
            CONTINUE.
          ENDIF.
        ENDIF.
        IF lv_k CS gc_which.
          mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_g-text iv_type = 'E'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 368 ) &&
|{ ls_g-tab }| &&
lcl_t=>j( 369 )
ELSE |The file has no counter column ({ ls_g-tab }-PARZA) and this row does not say which | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 370 )
ELSE |entry of the partner function it means - the record has several, or one with | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 371 )
ELSE |another partner. Add the column, or say it with ACTION: I adds a further entry, | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 372 )
ELSE |U changes the only one| ) ).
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
                         iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 375 ) &&
|{ lv_k }| &&
lcl_t=>j( 376 ) &&
|{ COND string( WHEN lv_task = gc_del
                                  THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 373 )
ELSE `deleted` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 374 )
ELSE `updated` ) ) }| &&
lcl_t=>j( 377 )
ELSE |Entry { lv_k } does not exist - it cannot be { COND string( WHEN lv_task = gc_del
                                  THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 373 )
ELSE `deleted` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 374 )
ELSE `updated` ) ) }| ) ).
            cs_obj-err = abap_true.
            CONTINUE.
          ENDIF.
          IF lv_task = gc_ins AND lv_have = abap_true.
            mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_g-text iv_type = 'E'
                         iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 375 ) &&
|{ lv_k }| &&
lcl_t=>j( 378 )
ELSE |Entry { lv_k } exists already - use U to change it| ) ).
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
                           iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 379 ) &&
|{ lv_kbl }| &&
lcl_t=>j( 380 ) &&
|{ lv_kbs }| &&
lcl_t=>j( 381 )
ELSE |Bank key { lv_kbl } does not exist for country { lv_kbs } - create the bank | ) &&
                                    COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 382 ) &&
|{ lv_kbn }| &&
lcl_t=>j( 383 )
ELSE |first (FI01), or correct the key; account { lv_kbn } was not added| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_f-name }| &&
lcl_t=>j( 384 )
ELSE |{ ls_f-name } has a value, but this row does not say which | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN |{ to_lower( lcl_cat=>grp( lv_kg )-text ) }| &&
lcl_t=>j( 385 )
ELSE |{ to_lower( lcl_cat=>grp( lv_kg )-text ) } it belongs to - fill | ) &&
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
                           iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 112 ) &&
|{ lv_raw }| &&
lcl_t=>j( 386 ) &&
|{ lv_waers }| &&
lcl_t=>j( 387 )
ELSE |"{ lv_raw }" has more decimal places than the currency { lv_waers } has| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ gc_copy }| &&
lcl_t=>j( 388 ) &&
|{ lv_from }| &&
lcl_t=>j( 389 ) &&
|{ lv_what }| &&
lcl_t=>j( 390 )
ELSE |{ gc_copy } says { lv_from }, but the row does not name the new { lv_what }. | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_keys }| &&
lcl_t=>j( 391 )
ELSE |Fill { lv_keys }| ) ).
        cs_obj-err = abap_true.
        CONTINUE.
      ENDIF.
      " ---- the one to copy from, read as a key cell of the file is read
      " (0801/Z1/Z0; a part Excel shortened gets its zeros back)
      SPLIT lv_from AT `/` INTO TABLE lt_part.
      IF lines( lt_part ) <> lines( lt_kn ).
        mo_log->add( iv_row = ls_r-row iv_obj = cs_obj-tag iv_part = ls_ag-text iv_field = gc_copy
                     iv_new = lv_from iv_type = 'E'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ gc_copy }| &&
lcl_t=>j( 256 ) &&
|{ lv_from }| &&
lcl_t=>j( 79 ) &&
|{ lv_what }| &&
lcl_t=>j( 392 )
ELSE |{ gc_copy } "{ lv_from }" does not name a { lv_what }. | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 393 ) &&
|{ lv_keys }| &&
lcl_t=>j( 394 )
ELSE |Give its key as { lv_keys }| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ gc_copy }| &&
lcl_t=>j( 395 ) &&
|{ lv_what }| &&
lcl_t=>j( 103 ) &&
|{ lv_refx }| &&
lcl_t=>j( 396 )
ELSE |{ gc_copy } names the { lv_what } of the row itself ({ lv_refx }). | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 397 )
ELSE |Give the one to copy from| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 355 ) &&
|{ ls_done-row }| &&
lcl_t=>j( 388 ) &&
|{ lv_newx }| &&
lcl_t=>j( 398 ) &&
|{ lv_refx }| &&
lcl_t=>j( 399 ) &&
|{ lv_what }| &&
lcl_t=>j( 400 )
ELSE |Row { ls_done-row } copies { lv_newx } from another { lv_what } than this row ({ lv_refx })| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 401 ) &&
|{ lv_what }| &&
lcl_t=>j( 241 ) &&
|{ lv_newx }| &&
lcl_t=>j( 402 ) &&
|{ lv_refx }| &&
lcl_t=>j( 403 )
ELSE |The record has { lv_what } { lv_newx } already - nothing is copied to it from { lv_refx }| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 404 ) &&
|{ lv_what }| &&
lcl_t=>j( 241 ) &&
|{ lv_refx }| &&
lcl_t=>j( 405 ) &&
|{ lv_newx }| &&
lcl_t=>j( 406 )
ELSE |The record has no { lv_what } { lv_refx } to copy from - { lv_newx } is not created. | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 407 ) &&
|{ lv_have }|
ELSE |The record has: { lv_have }| ) ).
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
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_newx }| &&
lcl_t=>j( 408 ) &&
|{ lv_refx }| &&
lcl_t=>j( 409 )
ELSE |{ lv_newx } is new for this record: it is created as a copy of { lv_refx }. | ) &&
                            COND string(
                              WHEN lv_fpart = abap_true
                              THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 410 ) &&
|{ lv_nf }| &&
lcl_t=>j( 411 )
ELSE |Copied: { lv_nf } field(s); texts are not copied. | ) &&
                                   COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_newx }| &&
lcl_t=>j( 412 )
ELSE |The partner functions of { lv_newx } are the ones the file gives: none is copied. | )
                              ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 410 ) &&
|{ lv_nf }| &&
lcl_t=>j( 413 ) &&
|{ lv_np }| &&
lcl_t=>j( 414 )
ELSE |Copied: { lv_nf } field(s) and { lv_np } partner function(s); texts are not copied. | ) ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 415 ) &&
|{ lv_what }| &&
lcl_t=>j( 416 )
ELSE |A value that does not fit the new { lv_what } is named below. | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 417 )
ELSE |Give the right one in a column of its own| ) ).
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
        lv_list = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_list }| &&
lcl_t=>j( 418 ) &&
|{ lv_n }| &&
lcl_t=>j( 419 )
ELSE |{ lv_list } ... ({ lv_n } in all)| ).
      ENDIF.
      mo_log->add( iv_row = iv_row iv_obj = cs_obj-tag iv_part = lcl_cat=>grp( 'SALE' )-text
                   iv_field = ls_c-fld-name iv_new = ls_c-newx iv_type = 'E'
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_refx }| &&
lcl_t=>j( 420 ) &&
|{ lv_val }| &&
lcl_t=>j( 106 ) &&
|{ lv_newx }| &&
lcl_t=>j( 421 ) &&
|{ lv_chk }| &&
lcl_t=>j( 422 )
ELSE |Copied from { lv_refx }, "{ lv_val }" does not fit { lv_newx }: it is not assigned there (table { lv_chk }). | ) &&
                            COND string(
                              WHEN ls_c-fld-fld = 'VKGRP' AND ( lv_offok = abap_false OR lv_off IS INITIAL )
                              THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 423 ) &&
|{ ls_c-fld-name }| &&
lcl_t=>j( 424 ) &&
|{ gc_wipe }| &&
lcl_t=>j( 391 )
ELSE |Give the sales group of the new sales office in column { ls_c-fld-name }, or { gc_wipe } to leave it empty| )
                              WHEN lv_list IS INITIAL
                              THEN COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_newx }| &&
lcl_t=>j( 425 ) &&
|{ ls_c-fld-name }| &&
lcl_t=>j( 424 ) &&
|{ gc_wipe }| &&
lcl_t=>j( 426 )
ELSE |Give the value for { lv_newx } in column { ls_c-fld-name }, or { gc_wipe } to leave it empty - nothing is assigned yet| )
                              ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_newx }| &&
lcl_t=>j( 425 ) &&
|{ ls_c-fld-name }| &&
lcl_t=>j( 427 ) &&
|{ lv_list }| &&
lcl_t=>j( 428 ) &&
|{ gc_wipe }| &&
lcl_t=>j( 391 )
ELSE |Give the value for { lv_newx } in column { ls_c-fld-name } (assigned: { lv_list }), or { gc_wipe } to leave it empty| ) ) ).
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
                         iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 429 ) &&
|{ lv_val }| &&
lcl_t=>j( 430 ) &&
|{ lv_zr }| &&
lcl_t=>j( 431 )
ELSE |Leading zeros restored: "{ lv_val }" of the file is read as "{ lv_zr }" - | ) &&
                                  COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_zwhy }| &&
lcl_t=>j( 338 )
ELSE |{ lv_zwhy }. Format the column as text in Excel to keep the zeros| ) ).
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
        DATA(lv_bneedt) = SWITCH string( lv_bneed WHEN '1' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 432 )
ELSE `a person` ) WHEN '2' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 433 )
ELSE `an organisation` )
                                                  ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 434 )
ELSE `a group` ) ).
        DATA(lv_bist)   = SWITCH string( lv_bis   WHEN '1' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 432 )
ELSE `a person` ) WHEN '2' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 433 )
ELSE `an organisation` )
                                                  ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 434 )
ELSE `a group` ) ).
        mo_log->add( iv_row = ls_bg-row iv_obj = cs_obj-tag iv_part = lcl_cat=>grp( 'BPGN' )-text
                     iv_field = ls_bg-fld-name iv_new = ls_bg-newx iv_type = 'E'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_bg-fld-name }| &&
lcl_t=>j( 332 ) &&
|{ lv_bneedt }| &&
lcl_t=>j( 435 )
ELSE |{ ls_bg-fld-name } is a field of { lv_bneedt }, but this business partner is | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_bist }| &&
lcl_t=>j( 436 )
ELSE |{ lv_bist } - leave the cell empty for it| ) ).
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
        mo_log->add( iv_row = ls_we-row iv_obj = cs_obj-tag iv_part = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 29 )
ELSE `Withholding tax` ) iv_field = ls_we-key
                     iv_type = 'E'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 437 ) &&
|{ lv_wfrom DATE = ISO }| &&
lcl_t=>j( 438 )
ELSE |The exemption period ends before it starts ({ lv_wfrom DATE = ISO } to | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_wto DATE = ISO }| &&
lcl_t=>j( 439 )
ELSE |{ lv_wto DATE = ISO }) - SAP refuses the record for it| ) ).
        cs_obj-err = abap_true.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD need_values.
    DATA(lv_what) = COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_gen }| &&
lcl_t=>j( 440 ) &&
|{ lv_what }| &&
lcl_t=>j( 441 )
ELSE |{ lv_gen } is empty - a new { lv_what } needs it| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 442 ) &&
|{ ls_kt-newx }| &&
lcl_t=>j( 443 ) &&
|{ p_ktogr }| &&
lcl_t=>j( 444 )
ELSE |The file says account group { ls_kt-newx }, the selection screen { p_ktogr } - a new | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_what }| &&
lcl_t=>j( 445 )
ELSE |{ lv_what } is created with the one on the screen. Make them the same, or remove | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 39 )
ELSE |the column| ) ).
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
                     THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 446 ) &&
|{ ls_e-key }| &&
lcl_t=>j( 447 ) &&
|{ lv_what }| &&
lcl_t=>j( 448 )
ELSE |Company code { ls_e-key } is new for this { lv_what } - to add it the row needs its | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 449 ) &&
|{ lv_ak }| &&
lcl_t=>j( 450 )
ELSE |reconciliation account ({ lv_ak }). If the company code is a typing error, correct it| )
                     ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_ak }| &&
lcl_t=>j( 440 ) &&
|{ lv_what }| &&
lcl_t=>j( 451 ) &&
|{ ls_e-key }| &&
lcl_t=>j( 200 )
ELSE |{ lv_ak } is empty - company code { ls_e-key } of a new { lv_what } needs its | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 452 )
ELSE |reconciliation account| ) ) ).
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
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 453 ) &&
|{ lv_awhat }| &&
lcl_t=>j( 454 ) &&
|{ lv_what }| &&
lcl_t=>j( 455 )
ELSE |This { lv_awhat } is new for this { lv_what } and the row gives no data for it. | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 456 ) &&
|{ gc_copy }| &&
lcl_t=>j( 457 ) &&
|{ lv_awhat }| &&
lcl_t=>j( 458 )
ELSE |To add it: name the { lv_awhat } to copy from in column { gc_copy }, or add the columns of its fields. | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 459 )
ELSE |If it is a typing error, correct it| ) ).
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
            iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 460 ) &&
|{ is_chg-fld-api }| &&
lcl_t=>j( 461 )
ELSE |SAP's interface has no place for { is_chg-fld-api } in this part of the record| ) ).
      RETURN.
    ENDIF.
    DATA(lr_x) = sub( ir = ir_line iv_path = |DATAX-{ is_chg-fld-api }| ).
    IF lr_x IS NOT BOUND.
      skip( is_chg = is_chg
            iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 462 ) &&
|{ is_chg-fld-api }| &&
lcl_t=>j( 463 )
ELSE |SAP's interface has no change flag for { is_chg-fld-api } - it would ignore the value| ) ).
      RETURN.
    ENDIF.
    ASSIGN lr_d->* TO FIELD-SYMBOL(<lv_d>).
    ASSIGN is_chg-new->* TO FIELD-SYMBOL(<lv_v>).
    TRY.
        <lv_d> = <lv_v>.
      CATCH cx_sy_conversion_error.
        skip( is_chg = is_chg iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 464 ) &&
|{ is_chg-fld-api }| &&
lcl_t=>j( 123 )
ELSE |The value does not fit the field { is_chg-fld-api } of SAP's interface| ) ).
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
    DATA(lv_own) = lcl_cfg=>own_addr_no( CONV lifnr( iv_num ) ).
    DATA(lv_bpa) = lcl_cfg=>std_addr_no( CONV lifnr( iv_num ) ).
    IF lv_own IS NOT INITIAL.
      APPEND lv_own TO lt_adr.
    ENDIF.
    IF lv_bpa IS NOT INITIAL AND lv_bpa <> lv_own.
      APPEND lv_bpa TO lt_adr.
    ENDIF.
    IF lv_own IS INITIAL.
      lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 465 )
ELSE `the record has no address of its own (KNA1 / LFA1, field ADRNR)` ).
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
              lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 466 ) &&
|{ sy-subrc }| &&
lcl_t=>j( 111 )
ELSE |the memory of the address services could not be emptied before the change (ADDR_MEMORY_CLEAR, return code { sy-subrc })| ).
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
                lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 467 ) &&
|{ lv_adr }| &&
lcl_t=>j( 468 ) &&
|{ sy-subrc }| &&
lcl_t=>j( 111 )
ELSE |address { lv_adr } could not be read (ADDR_GET, return code { sy-subrc })| ).
              ELSE.
                MOVE-CORRESPONDING ls_val TO ls_dat.
                LOOP AT lt_bas INTO ls_bc.
                  ASSIGN COMPONENT ls_bc-fld-fld OF STRUCTURE ls_dat TO FIELD-SYMBOL(<lv_bd>).
                  IF sy-subrc <> 0.
                    lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 469 ) &&
|{ ls_bc-fld-fld }| &&
lcl_t=>j( 470 )
ELSE |SAP's address services have no field { ls_bc-fld-fld }| ).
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
                lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 467 ) &&
|{ lv_adr }| &&
lcl_t=>j( 471 ) &&
|{ sy-subrc }| &&
lcl_t=>j( 111 )
ELSE |address { lv_adr } could not be changed (ADDR_UPDATE, return code { sy-subrc })| ).
              ELSEIF lv_rc = 'E'.
                lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 472 ) &&
|{ lv_adr }| &&
lcl_t=>j( 473 ) &&
|{ lines( lt_err ) }| &&
lcl_t=>j( 419 )
ELSE |SAP refused the change of address { lv_adr } (ADDR_UPDATE, { lines( lt_err ) } message(s))| ).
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
                lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 467 ) &&
|{ lv_adr }| &&
lcl_t=>j( 474 ) &&
|{ sy-subrc }| &&
lcl_t=>j( 111 )
ELSE |address { lv_adr } could not be saved (ADDR_MEMORY_SAVE, return code { sy-subrc })| ).
              ELSE.
                DATA ls_cr TYPE bapiret2.
                CLEAR ls_cr.
                CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
                  EXPORTING
                    wait   = abap_true
                  IMPORTING
                    return = ls_cr.
                IF ls_cr-type CA 'EAX'.
                  lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 467 ) &&
|{ lv_adr }| &&
lcl_t=>j( 475 ) &&
|{ ls_cr-message }|
ELSE |the update of address { lv_adr } did not go through: { ls_cr-message }| ).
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
        lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 476 ) &&
|{ lv_adr }| &&
lcl_t=>j( 477 ) &&
|{ lv_miss }| &&
lcl_t=>j( 241 )
ELSE |SAP's address services reported no error, but address { lv_adr } does not hold the value: { lv_miss } | ) &&
                 COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 478 ) &&
|{ lv_try }| &&
lcl_t=>j( 479 ) &&
|{ lv_chg }| &&
lcl_t=>j( 480 ) &&
|{ lv_rc }| &&
lcl_t=>j( 481 )
ELSE |({ lv_try } attempt(s), ADDR_UPDATE: changed "{ lv_chg }", return code "{ lv_rc }")| ).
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
            lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_why }| &&
lcl_t=>j( 482 )
ELSE |{ lv_why }; the memory of the address services could not be emptied| ).
          ENDIF.
        CATCH cx_sy_dyn_call_illegal_func INTO DATA(lx_mc).
          lv_why = |{ lv_why }; { lx_mc->get_text( ) }|.
      ENDTRY.
      " The record's own address is written and read again by then when
      " it is the partner's address that failed: said as that. "NOT
      " written" is for the address of the record itself.
      DATA(lv_only_bp) = xsdbool( lv_own IS NOT INITIAL AND lv_adr IS NOT INITIAL AND lv_adr <> lv_own ).
      DATA(lv_say) = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 483 ) &&
|{ lv_why }| &&
lcl_t=>j( 484 )
ELSE |NOT written - { lv_why }. Enter the value in BP (address)| ).
      IF lv_only_bp = abap_true.
        lv_say = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 485 ) &&
|{ lv_own }| &&
lcl_t=>j( 486 )
ELSE |Written to the address of the record ({ lv_own }). On the address of its business partner | ) &&
                 COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 141 ) &&
|{ lv_adr }| &&
lcl_t=>j( 487 ) &&
|{ lv_why }|
ELSE |({ lv_adr }) the value was not changed: { lv_why }| ).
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
            lcl_note=>add( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 467 ) &&
|{ lv_adr }| &&
lcl_t=>j( 488 ) &&
|{ sy-subrc }| &&
lcl_t=>j( 422 )
ELSE |The memory of the address services could not be emptied after address { lv_adr } was written (return code { sy-subrc }). | ) &&
                           COND string( WHEN lcl_t=>ja = abap_true
THEN |{ iv_obj }| &&
lcl_t=>j( 489 )
ELSE |Check the address fields of the records after { iv_obj } in BP| ) ).
          ENDIF.
        CATCH cx_sy_dyn_call_illegal_func INTO DATA(lx_mc2).
          lcl_note=>add( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 467 ) &&
|{ lv_adr }| &&
lcl_t=>j( 490 ) &&
|{ lx_mc2->get_text( ) }| &&
lcl_t=>j( 422 )
ELSE |The memory of the address services could not be emptied after address { lv_adr } was written ({ lx_mc2->get_text( ) }). | ) &&
                         COND string( WHEN lcl_t=>ja = abap_true
THEN |{ iv_obj }| &&
lcl_t=>j( 489 )
ELSE |Check the address fields of the records after { iv_obj } in BP| ) ).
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
      rv = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 491 )
ELSE `a row valid today (table ADRC)` ).
      RETURN.
    ENDIF.
    SORT lt_now BY date_from DESCENDING.
    READ TABLE lt_now INTO DATA(ls_now) INDEX 1.
    IF sy-subrc <> 0.
      rv = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 491 )
ELSE `a row valid today (table ADRC)` ).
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
            lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 124 ) &&
|{ gc_dsdtab }| &&
lcl_t=>j( 492 )
ELSE |table { gc_dsdtab } has no field TPLST| ).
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
            lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 493 ) &&
|{ sy-subrc }| &&
lcl_t=>j( 111 )
ELSE |the driver's DSD data could not be read (/DSD/RP_CUST_READ_DEBI_DATA, return code { sy-subrc })| ).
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
            lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 494 ) &&
|{ sy-subrc }|
ELSE |SAP refused the planning point (/DSD/RP_CUST_SAVE_DEBI_DATA, return code { sy-subrc }| ) &&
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
              lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 495 ) &&
|{ ls_dcr-message }|
ELSE |the update did not go through: { ls_dcr-message }| ).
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
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 483 ) &&
|{ lv_why }| &&
lcl_t=>j( 496 )
ELSE |NOT written - { lv_why }. Enter the planning point in XD02 / BP (DSD route planning)| ) ).
      RETURN.
    ENDIF.
    IF lv_dgone IS NOT INITIAL.
      mo_log->add( iv_row = ls_dc-row iv_obj = iv_obj iv_part = lv_dpart iv_field = ls_dc-fld-name
                   iv_old = ls_dc-oldx iv_new = ls_dc-newx iv_type = 'I'
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 498 ) &&
|{ lv_dgone }| &&
lcl_t=>j( 499 ) &&
|{ COND string(
                              WHEN lv_tplst IS INITIAL THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 497 )
ELSE `none (#CLEAR)` ) ELSE CONV string( lv_tplst ) ) }| &&
lcl_t=>j( 500 )
ELSE |Planning point(s) { lv_dgone } of the driver replaced by { COND string(
                              WHEN lv_tplst IS INITIAL THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 497 )
ELSE `none (#CLEAR)` ) ELSE CONV string( lv_tplst ) ) }| ) ).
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
    lv_bp = lcl_cfg=>bp_of( CONV lifnr( iv_num ) ).
    IF lv_bp IS INITIAL.
      lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 501 )
ELSE `the customer has no business partner` ).
    ELSE.
      SELECT SINGLE * FROM ukmbp_cms WHERE partner = @lv_bp INTO @ls_cms0.
      IF sy-subrc <> 0.
        CLEAR ls_cms0.
        lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 197 ) &&
|{ lv_bp ALPHA = OUT }| &&
lcl_t=>j( 502 )
ELSE |business partner { lv_bp ALPHA = OUT } has no credit management data - give it the role | ) &&
                 COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 503 )
ELSE |UKM000 (credit profile) in BP or UKM_BP first, then upload the risk class again| ).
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
            lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 197 ) &&
|{ lv_bp ALPHA = OUT }| &&
lcl_t=>j( 504 )
ELSE |the credit data of business partner { lv_bp ALPHA = OUT } could not be read| ).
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
              lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 505 ) &&
|{ lv_usub }| &&
lcl_t=>j( 111 )
ELSE |SAP refused the risk class (CL_UKM_BUPA_FACTORY->SAVE_ALL, return code { lv_usub })| ) &&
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
                lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 495 ) &&
|{ ls_ucr-message }|
ELSE |the update did not go through: { ls_ucr-message }| ).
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
            lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 506 ) &&
|{ lx_ufree->get_text( ) }|
ELSE |the credit data buffer could not be released: { lx_ufree->get_text( ) }| ).
          ENDIF.
      ENDTRY.
    ENDIF.

    " What SAP holds now.
    IF lv_why IS INITIAL.
      SELECT SINGLE risk_class FROM ukmbp_cms WHERE partner = @lv_bp INTO @lv_rnow.
      IF sy-subrc <> 0.
        lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 507 ) &&
|{ lv_bp ALPHA = OUT }| &&
lcl_t=>j( 508 )
ELSE |business partner { lv_bp ALPHA = OUT } has no credit data after the save| ).
      ELSEIF lv_rnow <> lv_rc.
        lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 509 ) &&
|{ lv_rnow }| &&
lcl_t=>j( 510 )
ELSE |SAP shows risk class '{ lv_rnow }' after the save| ).
      ENDIF.
    ENDIF.

    IF lv_why IS NOT INITIAL.
      discard( ).
      mo_log->add( iv_row = ls_uc-row iv_obj = iv_obj iv_part = lv_upart iv_field = ls_uc-fld-name
                   iv_old = ls_uc-oldx iv_new = ls_uc-newx iv_type = 'W'
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 483 ) &&
|{ lv_why }| &&
lcl_t=>j( 511 )
ELSE |NOT written - { lv_why }. Enter the risk class in BP (role UKM000) or UKM_BP| ) ).
      RETURN.
    ENDIF.
    mo_log->add( iv_row = ls_uc-row iv_obj = iv_obj iv_part = lv_upart iv_field = ls_uc-fld-name
                 iv_old = ls_uc-oldx iv_new = ls_uc-newx iv_type = 'I'
                 iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 197 ) &&
|{ lv_bp ALPHA = OUT }| &&
lcl_t=>j( 512 )
ELSE |Risk class of business partner { lv_bp ALPHA = OUT } set by hand - SAP keeps it | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 513 )
ELSE |until it is changed again, its own risk class calculation no longer replaces it| ) ).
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
                 iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 514 )
ELSE |The file has the virtual account (VIRTACCTNR) and no bank account number: its columns | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 515 ) &&
|{ gc_isjtab }| &&
lcl_t=>j( 516 )
ELSE |BANKS / BANKL are read as the bank of the virtual account ({ gc_isjtab }-BANKS / | ) &&
                          COND string( WHEN lcl_t=>ja = abap_true
THEN |{ gc_isjtab }| &&
lcl_t=>j( 517 )
ELSE |{ gc_isjtab }-BANKK), not as bank details| ) ).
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
      lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 501 )
ELSE `the customer has no business partner` ).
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
              lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 124 ) &&
|{ gc_isjtab }| &&
lcl_t=>j( 518 ) &&
|{ ls_j2-fld-fld }| &&
lcl_t=>j( 470 )
ELSE |table { gc_isjtab } has no field { ls_j2-fld-fld }| ).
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
              lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 519 ) &&
|{ ls_jm-message }|
ELSE |SAP did not take the invoice summary data over (MAINTAIN_NON_CORE_VALUE): { ls_jm-message }| ).
              EXIT.
            ENDLOOP.
            IF lv_why IS INITIAL AND lt_jext IS INITIAL.
              lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 520 )
ELSE `SAP did not take the invoice summary data over (MAINTAIN_NON_CORE_VALUE gave nothing back)` ).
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
              lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 521 )
ELSE `SAP refused the invoice summary data for the reason(s) above (lines starting "SAP:")` ).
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
          lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 522 ) &&
|{ lx_isjr->get_text( ) }|
ELSE |the invoice summary data could not be read again: { lx_isjr->get_text( ) }| ).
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
            lv_jbad = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 124 ) &&
|{ gc_isjtab }| &&
lcl_t=>j( 518 ) &&
|{ ls_j3-fld-fld }| &&
lcl_t=>j( 470 )
ELSE |table { gc_isjtab } has no field { ls_j3-fld-fld }| ).
          ELSEIF ls_j3-new IS BOUND AND ls_j3-clear = abap_false.
            ASSIGN ls_j3-new->* TO FIELD-SYMBOL(<lv_jwant>).
            IF sy-subrc = 0 AND <lv_jnf> <> <lv_jwant>.
              lv_jbad = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 523 ) &&
|{ <lv_jnf> }| &&
lcl_t=>j( 524 )
ELSE |SAP shows "{ <lv_jnf> }" after the save| ).
            ENDIF.
          ELSEIF <lv_jnf> IS NOT INITIAL.
            lv_jbad = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 523 ) &&
|{ <lv_jnf> }| &&
lcl_t=>j( 524 )
ELSE |SAP shows "{ <lv_jnf> }" after the save| ).
          ENDIF.
          EXIT.
        ENDLOOP.
        " No row at all: right only where the file emptied the field.
        IF lv_jhit = abap_false AND ls_j3-clear = abap_false.
          lv_jbad = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 525 ) &&
|{ ls_j3-key }| &&
lcl_t=>j( 526 )
ELSE |company code { ls_j3-key } has no invoice summary data after the save| ).
        ENDIF.
      ENDIF.
      IF lv_jbad IS NOT INITIAL.
        mo_log->add( iv_row = ls_j3-row iv_obj = iv_obj iv_part = lv_jpart iv_field = ls_j3-fld-name
                     iv_old = ls_j3-oldx iv_new = ls_j3-newx iv_type = 'W'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 483 ) &&
|{ lv_jbad }| &&
lcl_t=>j( 527 )
ELSE |NOT written - { lv_jbad }. Enter it in BP (role FI Customer, company code | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_j3-key }| &&
lcl_t=>j( 528 )
ELSE |{ ls_j3-key }, tab "Customer: Ctry-Spec. Enh.")| ) ).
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
            lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 529 )
ELSE `the row has no contact number` ).
          ELSEIF lv_hl = abap_true AND lv_last IS INITIAL.
            lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 530 )
ELSE `a contact person is a business partner of its own and needs a last name - it cannot be emptied` ).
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
              lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 252 ) &&
|{ lv_parnr ALPHA = OUT }| &&
lcl_t=>j( 531 )
ELSE |contact { lv_parnr ALPHA = OUT } has no business partner of its own (| ) &&
                       |{ COND string( WHEN gc_side = 'C' THEN `CVI_CUST_CT_LINK` ELSE `CVI_VEND_CT_LINK` ) })|.
            ELSE.
              lv_pbp = lcl_cfg=>bp_by_guid( lv_pg ).
              IF lv_pbp IS INITIAL.
                lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 252 ) &&
|{ lv_parnr ALPHA = OUT }| &&
lcl_t=>j( 532 )
ELSE |the business partner of contact { lv_parnr ALPHA = OUT } was not found| ).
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
              lv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 533 ) &&
|{ lv_pbp ALPHA = OUT }| &&
lcl_t=>j( 534 )
ELSE |SAP refused the name of business partner { lv_pbp ALPHA = OUT } for the reason(s) | ) &&
                       COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 535 )
ELSE |above (lines starting "SAP:")| ).
            ENDIF.
          ENDIF.
        CATCH cx_root INTO DATA(lx_cpn).
          discard( ).
          lv_why = lx_cpn->get_text( ).
      ENDTRY.
      IF lv_why IS NOT INITIAL.
        mo_log->add( iv_row = ls_nrow-row iv_obj = iv_obj iv_part = lv_npart iv_field = ls_nrow-fld-name
                     iv_old = ls_nrow-oldx iv_new = ls_nrow-newx iv_type = 'W'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 483 ) &&
|{ lv_why }| &&
lcl_t=>j( 536 ) &&
|{ lv_nkey }| &&
lcl_t=>j( 537 )
ELSE |NOT written - { lv_why }. Change the name of contact person { lv_nkey } in BP| ) ).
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
                iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 538 ) &&
|{ ls_lc-fld-name }| &&
lcl_t=>j( 539 )
ELSE |The address of a business partner has no field for { ls_lc-fld-name } - SAP takes | ) &&
                         COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 540 )
ELSE |the address of a customer / supplier from its partner and would drop the value| ) ).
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
                              THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 541 ) &&
|{ ls_req-name }| &&
lcl_t=>j( 103 ) &&
|{ ls_req-text }| &&
lcl_t=>j( 542 )
ELSE |Required field { ls_req-name } ({ ls_req-text }) is not in the file - add the column and fill it. | )
                              ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 541 ) &&
|{ ls_req-name }| &&
lcl_t=>j( 103 ) &&
|{ ls_req-text }| &&
lcl_t=>j( 543 )
ELSE |Required field { ls_req-name } ({ ls_req-text }) is empty - fill it. | ) ) &&
                            COND string(
                              WHEN lv_rnew IS NOT INITIAL AND is_obj-exists = abap_true
                              THEN COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lcl_cat=>grp( lv_rg )-text }| &&
lcl_t=>j( 241 ) &&
|{ lv_rnew }| &&
lcl_t=>j( 544 )
ELSE |{ lcl_cat=>grp( lv_rg )-text } { lv_rnew } is new for this record and cannot be added without it. | ) ) &&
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
        mo_log->add( iv_row = is_ent-row iv_type = 'W' iv_part = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 26 )
ELSE `Bank details` ) iv_field = is_ent-key
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 545 )
ELSE 'The business partner does not have this bank account today - nothing to delete' ) ).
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
                                    THEN lcl_cfg=>bp_of( CONV lifnr( is_obj-num ) ) ).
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
                            msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 546 ) &&
|{ to_lower( lcl_cat=>grp( ls_e-grp )-text ) }| &&
lcl_t=>j( 461 )
ELSE |SAP's interface has no place for { to_lower( lcl_cat=>grp( ls_e-grp )-text ) } here| ) )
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
            skip( is_chg = ls_c iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 547 )
ELSE 'The row names no bank account (country, bank key, account) this value belongs to' ) ).
            CONTINUE.
          ENDIF.
          IF ls_c-fld-api = 'BVTYP'.
            " The bank details ID: taken for a new account (above); the ID
            " of an existing account is its key and cannot be changed.
            IF ls_bke-task <> gc_ins.
              mo_log->add( iv_row = ls_c-row iv_obj = is_obj-num iv_type = 'W' iv_part = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 26 )
ELSE `Bank details` )
                           iv_field = ls_c-fld-name
                           iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 548 )
ELSE 'The bank details ID of an existing account cannot be changed - left as it is' ) ).
            ENDIF.
            CONTINUE.
          ENDIF.
          DATA(lv_bcomp) = bank_comp( ls_c-fld-api ).
          IF lv_bcomp IS INITIAL.
            mo_log->add( iv_row = ls_c-row iv_obj = is_obj-num iv_type = 'W' iv_part = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 26 )
ELSE `Bank details` )
                         iv_field = ls_c-fld-name
                         iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_c-fld-name }| &&
lcl_t=>j( 549 )
ELSE |{ ls_c-fld-name } is not part of the business partner's bank details | ) &&
                                  COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 550 )
ELSE |in S/4HANA - not changed| ) ).
            CONTINUE.
          ENDIF.
          DATA(lr_bkl) = bank_line( ir_ext = lr_ext is_ent = ls_bke ).
          IF lr_bkl IS BOUND.
            ASSIGN ls_c-new->* TO FIELD-SYMBOL(<lv_bkv>).
            put( ir = lr_bkl iv_path = |DATA-{ lv_bcomp }|  iv_val = <lv_bkv> ).
            put( ir = lr_bkl iv_path = |DATAX-{ lv_bcomp }| iv_val = abap_true ).
          ELSEIF ls_bke-task <> gc_del.
            skip( is_chg = ls_c iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 551 )
ELSE 'The bank account of this row could not be placed on the business partner' ) ).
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
              skip( is_chg = ls_c iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 552 )
ELSE `SAP's interface has no place for the address notes here` ) ).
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
                  iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 553 ) &&
|{ ls_c-fld-api }| &&
lcl_t=>j( 554 )
ELSE |SAP's interface has no place or no change flag for { ls_c-fld-api } in the | ) &&
                           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 555 )
ELSE |business partner's central data| ) ).
            CONTINUE.
          ENDIF.
          ASSIGN lr_gd->* TO FIELD-SYMBOL(<lv_gd>).
          ASSIGN lr_gx->* TO FIELD-SYMBOL(<lv_gx>).
          TRY.
              <lv_gd> = <lv_new>.
            CATCH cx_sy_conversion_error.
              skip( is_chg = ls_c iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 464 ) &&
|{ ls_c-fld-api }| &&
lcl_t=>j( 123 )
ELSE |The value does not fit the field { ls_c-fld-api } of SAP's interface| ) ).
              CONTINUE.
          ENDTRY.
          <lv_gx> = abap_true.

        WHEN 'BPID' OR 'BPRL'.
          " A field of an identification number: in the number's own line.
          READ TABLE is_obj-ent INTO DATA(ls_pe) WITH KEY grp = ls_c-fld-grp key = ls_c-key.
          IF sy-subrc <> 0.
            skip( is_chg = ls_c
                  iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 556 ) &&
|{ to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) }| &&
lcl_t=>j( 557 )
ELSE |The row does not say which { to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) } this value belongs to| ) ).
            CONTINUE.
          ENDIF.
          DATA(lr_pel) = bp_line( ir_ext = lr_ext is_ent = ls_pe ).
          IF lr_pel IS NOT BOUND.
            skip( is_chg = ls_c
                  iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 546 ) &&
|{ to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) }| &&
lcl_t=>j( 461 )
ELSE |SAP's interface has no place for { to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) } here| ) ).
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
            skip( is_chg = ls_c iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 558 )
ELSE 'SAP''s interface has no place for this text here' ) ).
          ENDIF.

        WHEN OTHERS.
          " A company code, a sales area or a repeating entry.
          READ TABLE is_obj-ent INTO DATA(ls_en) WITH KEY grp = ls_c-fld-grp key = ls_c-key.
          IF sy-subrc <> 0.
            skip( is_chg = ls_c
                  iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 556 ) &&
|{ to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) }| &&
lcl_t=>j( 557 )
ELSE |The row does not say which { to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) } this value belongs to| ) ).
            CONTINUE.
          ENDIF.
          DATA(lr_el) = line_of( ir_obj = lr_obj is_ent = ls_en ).
          IF lr_el IS NOT BOUND.
            skip( is_chg = ls_c
                  iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 546 ) &&
|{ to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) }| &&
lcl_t=>j( 461 )
ELSE |SAP's interface has no place for { to_lower( lcl_cat=>grp( ls_c-fld-grp )-text ) } here| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 559 ) &&
|{ ls_itgt-ind_sector }| &&
lcl_t=>j( 560 ) &&
|{ ls_itgt-istype }| &&
lcl_t=>j( 561 )
ELSE |Industry { ls_itgt-ind_sector } (industry system { ls_itgt-istype }) is made the | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 562 )
ELSE |business partner's standard industry - SAP derives the industry key from it| ) ).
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
                iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_at0-chg-fld-name }| &&
lcl_t=>j( 563 )
ELSE |{ ls_at0-chg-fld-name } belongs to a number the record does not have and this | ) &&
                         COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 564 )
ELSE |row does not give - give the number in the same row| ) ).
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
            skip( is_chg = ls_at-chg iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 565 )
ELSE `SAP's interface has no place for the notes on this number` ) ).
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
                iv_why = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 566 ) &&
|{ ls_at-api }| &&
lcl_t=>j( 567 )
ELSE |SAP's interface has no place or no change flag for { ls_at-api } on this number| ) ).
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
                          msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 568 ) &&
|{ lx_uu->get_text( ) }| &&
lcl_t=>j( 111 )
ELSE |No GUID could be generated for the new business partner ({ lx_uu->get_text( ) })| ) )
                 TO mt_skip.
      ENDTRY.
    ELSE.
      ev_guid = lcl_cfg=>guid_of( CONV lifnr( is_obj-num ) ).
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
        lv_aguid = lcl_cfg=>std_addr_guid( CONV lifnr( is_obj-num ) ).
        IF lv_aguid IS INITIAL.
          " Nothing to key the change by: it stays on the customer /
          " supplier, and the check after the save says what SAP took.
          DATA(lv_onlyon) = COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ).
          mo_log->add( iv_row = is_obj-row iv_obj = is_obj-num iv_part = lcl_cat=>grp( 'ADDR' )-text iv_type = 'W'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 569 )
ELSE |The business partner has no standard address (BUT020) - address, telephone | ) &&
                                COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 570 ) &&
|{ lv_onlyon }| &&
lcl_t=>j( 571 )
ELSE |and e-mail are sent on the { lv_onlyon } only| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_what }| &&
lcl_t=>j( 572 ) &&
|{ lx->get_text( ) }|
ELSE |SAP could not be asked which fields { lv_what } needs: { lx->get_text( ) }| ) ).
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
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 573 ) &&
|{ lv_what }| &&
lcl_t=>j( 574 )
ELSE |SAP's check names no further required field for { lv_what }| ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 575 ) &&
|{ lx->get_text( ) }|
ELSE |SAP could not be asked whether the copied partner functions fit: { lx->get_text( ) }| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 576 ) &&
|{ lv_fn }| &&
lcl_t=>j( 577 ) &&
|{ ls_c-newx }| &&
lcl_t=>j( 578 ) &&
|{ lv_area }| &&
lcl_t=>j( 579 )
ELSE |Partner function { lv_fn } with partner { ls_c-newx } is NOT copied to { lv_area }: | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 580 )
ELSE |SAP does not take the partner there. | ) &&
                              |SAP: { ls_why-message } [{ ls_why-id } { ls_why-number }]. | &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 581 )
ELSE |The copy goes on without it. | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 582 ) &&
|{ lv_area }| &&
lcl_t=>j( 583 )
ELSE |To add this partner function later: make the partner valid for { lv_area }, then upload it in a row of its own| ) ).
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
        lcl_note=>add( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 584 )
ELSE |The business partner's memory could not be reset between records (BUP_MEMORY_CENTRAL_INIT: | ) &&
                       COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lx_r1->get_text( ) }| &&
lcl_t=>j( 585 )
ELSE |{ lx_r1->get_text( ) }) - a record after the first may be refused for it| ) ).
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
        lcl_note=>add( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 586 )
ELSE |The customer API's buffer could not be reset between records (CMD_EI_API=>INITIALIZE: | ) &&
                       COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lx_r2->get_text( ) }| &&
lcl_t=>j( 587 )
ELSE |{ lx_r2->get_text( ) }) - a new record after the first may be refused for it| ) ).
    ENDTRY.
    TRY.
        CALL METHOD ('VMD_EI_API')=>('INITIALIZE').
      CATCH cx_sy_dyn_call_error INTO DATA(lx_r3).
        lcl_note=>add( COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 588 )
ELSE |The supplier API's buffer could not be reset between records (VMD_EI_API=>INITIALIZE: | ) &&
                       COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lx_r3->get_text( ) }| &&
lcl_t=>j( 587 )
ELSE |{ lx_r3->get_text( ) }) - a new record after the first may be refused for it| ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD hint.
    rv = COND #(
      WHEN is_ret-id = 'CVI_MAPPING' AND is_ret-number = '002'
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 589 )
ELSE ` - the business partner's standard industry has no industry key assigned in CVI ` ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 590 )
ELSE `"Assign Industries" (direction business partner to customer / supplier), SAP KBA 3581473` )
      WHEN is_ret-id = 'AM' AND is_ret-number = '228'
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 591 )
ELSE ` - a warning only: the street is saved in full, some forms print 35 characters of it` )
      " A required indicator: XK01 / BP let a required checkbox stay empty,
      " the business partner interface does not (CCBJI, 10.12.2026: LFM1-WEBRE
      " and LFB1-REPRF, empty on the existing suppliers).
      WHEN is_ret-id = 'CVI_API' AND is_ret-number = '003'
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 592 )
ELSE ` - the field is a required entry in the field status of the account group (or of the company ` ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 593 )
ELSE `code / the activity). A required indicator must be X in the file; if it may stay empty, as on ` ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 594 )
ELSE `existing records, the field status has to be set to optional` )
      " A new sales area sent without its partner functions: the interface
      " does not add the mandatory ones itself, as the BP screen does.
      WHEN is_ret-id = 'CMD_API' AND is_ret-number = '100'
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 595 )
ELSE ` - a new sales area needs its mandatory partner functions: add them to the file ` ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 596 )
ELSE `(KNVP-PARVW with KNVP-PARTNER), or copy the sales area with column COPY_FROM` ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 597 )
ELSE `. A partner function that could not be copied is named in a line above` )
      " A sales office that is not assigned to the sales area, a sales
      " group that is not assigned to the sales office (CCBJI, M4R,
      " 23.12.2026 - a sales area copied to another sales organization).
      WHEN is_ret-id = 'F2' AND is_ret-number = '712'
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 598 )
ELSE ` - give a sales office that is assigned to this sales area in column KNVV-VKBUR` )
      " "...: Plausibility check failed" [CVI_API 007] gets no advice: it
      " follows every refusal of a customer's / supplier's field, whatever
      " the field. Until 24.12.2026 it said "the sales group has to belong
      " to the sales office" - below refused partner functions and a
      " personnel number as well (CCBJI, M4R).
      " A personnel number that exists in HR and is refused all the same
      " (CCBJI, M4R, 24.12.2026: 2000001, active in PA20, not in the search
      " help of the partner number; another number of that help was taken).
      WHEN is_ret-id = 'F2' AND is_ret-number = '653'
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 599 )
ELSE ` - SAP does not accept this personnel number as a partner: ` ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 600 )
ELSE `give one it accepts (the search help of the partner number in BP lists them)` )
      WHEN is_ret-id = 'F2' AND is_ret-number = '672'
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 601 )
ELSE ` - a partner function names this customer, but it is not created in that sales area: ` ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 602 )
ELSE `create it there first, or name another partner` )
      WHEN is_ret-id = 'V2' AND is_ret-number = '860'
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 603 )
ELSE ` - with Incoterms (INCO1) SAP needs "Incoterms location 1": fill INCO2_L (or INCO2) in the ` ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 604 )
ELSE `same row, or leave the Incoterms empty` )
      WHEN is_ret-message CS 'EXEMPT'
      THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 605 )
ELSE ` - a withholding tax line with an exemption reason, number or rate needs its exemption ` ) &&
           COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 606 )
ELSE `period (WT_EXDF to WT_EXDT); leave all exemption columns empty where there is none` )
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 607 ) &&
|{ lv_vderr }|
ELSE |The record could not be read again after the save - check it in BP. { lv_vderr }| ) ).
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
    DATA(lv_obj) = COND string( WHEN is_obj-num IS NOT INITIAL THEN is_obj-num ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 608 ) &&
|{ is_obj-row }| &&
lcl_t=>j( 111 )
ELSE |new (row { is_obj-row })| ) ).

    DATA lt_map TYPE mdg_bs_bp_msgmap_t.
    TRY.
        cl_md_bp_maintain=>validate_single( EXPORTING i_data        = is_ext
                                            IMPORTING et_return_map = lt_map ).
      CATCH cx_root INTO DATA(lx1).
        discard( ).
        mo_log->add( iv_row = is_obj-row iv_obj = lv_obj iv_type = 'E'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 609 ) &&
|{ lx1->get_text( ) }|
ELSE |Validation failed: { lx1->get_text( ) }| ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 610 ) &&
|{ lx2->get_text( ) }|
ELSE |Maintain failed: { lx2->get_text( ) }| ) ).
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
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 611 ) &&
|{ ls_cret-message }| &&
lcl_t=>j( 241 )
ELSE |The update did not go through - nothing was saved: { ls_cret-message } | ) &&
                            |{ COND string( WHEN ls_cret-id IS NOT INITIAL THEN |[{ ls_cret-id } { ls_cret-number }] | ) }| &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 612 )
ELSE |- see the update requests (SM13)| ) ).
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
                       THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 613 )
ELSE `Nothing was created - no business partner and no ` ) &&
                            COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) )
                       ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 197 ) &&
|{ lv_nbp ALPHA = OUT }| &&
lcl_t=>j( 614 )
ELSE |Business partner { lv_nbp ALPHA = OUT } was saved, but no | ) &&
                            |{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ) } | &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 615 )
ELSE |is linked to it - SAP parked the reason in MDS_PPO2| ) ) ).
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
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ <ls_o>-num }| &&
lcl_t=>j( 616 ) &&
|{ sy-sysid }| &&
lcl_t=>j( 617 ) &&
|{ sy-mandt }| &&
lcl_t=>j( 618 ) &&
|{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` )
                                ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ) }| &&
lcl_t=>j( 619 )
ELSE |{ <ls_o>-num } does not exist as { COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` )
                                ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ) } in client { sy-mandt } of system { sy-sysid } | ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 620 ) &&
|{ lcl_cat=>grp( 'CENT' )-tab }| &&
lcl_t=>j( 111 )
ELSE |(table { lcl_cat=>grp( 'CENT' )-tab })| ) && why_missing( <ls_o>-num ) ).
        <ls_o>-err = abap_true.
        CONTINUE.
      ENDIF.
      IF p_crt = abap_true AND <ls_o>-exists = abap_true.
        mo_log->add( iv_row = <ls_o>-row iv_obj = <ls_o>-tag iv_type = 'E'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ <ls_o>-num }| &&
lcl_t=>j( 621 )
ELSE |{ <ls_o>-num } exists already - choose Change to change it| ) ).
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
      DATA(lv_obj) = COND string( WHEN ls_o-num IS NOT INITIAL THEN ls_o-num ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 608 ) &&
|{ ls_o-row }| &&
lcl_t=>j( 111 )
ELSE |new (row { ls_o-row })| ) ).
      " A new company code, sales area or purchasing organisation that
      " lacks what it needs: which fields, from SAP's own check. Nothing
      " is posted - the record has its error and is passed over below.
      IF ls_o-err = abap_true AND ls_o-probe = abap_true.
        probe( is_obj = ls_o iv_obj = lv_obj ).
      ENDIF.
      IF ls_o-err = abap_true.
        " One line that says what the errors above mean for the record.
        mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'E'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 622 )
ELSE 'NOT POSTED - this record has the errors listed above. Nothing of it was changed; ' ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 623 )
ELSE 'correct the cells named and upload the record again' ) ).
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
        mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'I' iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 624 )
ELSE 'No change - the file matches SAP' ) ).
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
                         iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 625 )
ELSE 'NOT POSTED - the value(s) above cannot be sent to SAP. Nothing of this record was changed' ) ).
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
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 626 ) &&
|{ lx_rec->get_text( ) }| &&
lcl_t=>j( 627 )
ELSE |Unexpected error in this record: { lx_rec->get_text( ) }. | ) &&
                                COND string( WHEN lv_posted = abap_true AND p_test = abap_false
                                             THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 628 )
ELSE `The record WAS saved - check it in BP` )
                                             ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 629 )
ELSE `It was not posted; the other records are not affected` ) ) ).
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
                       WHEN lv_posted = abap_false THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 630 )
ELSE `Not saved - see the error above` )
                       WHEN lv_nottaken = abap_true
                       THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 631 ) &&
|{ ls_bad-now }| &&
lcl_t=>j( 632 )
ELSE |NOT taken over - SAP shows "{ ls_bad-now }" after the save. | ) &&
                            COND string( WHEN ls_ch-fld-api = 'BRSCH'
                                         THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 633 )
ELSE `SAP derives the industry key from the business partner's ` ) &&
                                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 634 )
ELSE `standard industry (CVI "Assign Industries")` )
                                         ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 635 )
ELSE `Check the record in BP and the postprocessing desk (MDS_PPO2)` ) )
                       WHEN p_test = abap_true    THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 636 )
ELSE `Would change (test run)` )
                       WHEN ls_ch-clear = abap_true THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 637 )
ELSE `Cleared` )
                       ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 638 )
ELSE `Changed` ) ) ).
      ENDLOOP.
      LOOP AT ls_o-ent INTO DATA(ls_en) WHERE task = gc_del OR ( task = gc_ins AND grp <> 'COMP' AND grp <> 'SALE' AND grp <> 'PURC' ).
        DATA(lv_entbad) = xsdbool( line_exists( lt_bad[ grp = ls_en-grp key = ls_en-key name = `` ] ) ).
        mo_log->add( iv_row = ls_en-row iv_obj = lv_obj iv_part = lcl_cat=>grp( ls_en-grp )-text
                     iv_field = ls_en-key
                     iv_type = COND #( WHEN lv_posted = abap_true AND lv_entbad = abap_false THEN 'I' ELSE 'W' )
                     iv_msg = COND string(
                       WHEN lv_entbad = abap_true AND ls_en-task = gc_del
                       THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 639 )
ELSE `Entry NOT deleted - SAP still shows it after the save` )
                       WHEN lv_entbad = abap_true
                       THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 640 ) &&
|{ COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` )
                             ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ) }| &&
lcl_t=>j( 641 )
ELSE |Entry NOT added - it is not on the { COND string( WHEN gc_side = 'C' THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 78 )
ELSE `customer` )
                             ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 77 )
ELSE `supplier` ) ) } after the save. Check the record in BP and MDS_PPO2| )
                       WHEN ls_en-task = gc_del THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 642 )
ELSE `Entry deleted` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 643 )
ELSE `Entry added` ) ) ).
      ENDLOOP.
      " A company code, sales area or purchasing organisation that did not arrive.
      LOOP AT ls_o-ent INTO ls_en WHERE task = gc_ins AND ( grp = 'COMP' OR grp = 'SALE' OR grp = 'PURC' ).
        IF line_exists( lt_bad[ grp = ls_en-grp key = ls_en-key name = `` ] ).
          mo_log->add( iv_row = ls_en-row iv_obj = lv_obj iv_part = lcl_cat=>grp( ls_en-grp )-text
                       iv_field = ls_en-key iv_type = 'W'
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 644 )
ELSE `NOT created - SAP does not show it after the save. Check the record in BP and MDS_PPO2` ) ).
        ENDIF.
      ENDLOOP.

      IF lv_posted = abap_false.
        mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'E'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 645 )
ELSE 'NOT POSTED - SAP refused the record for the reason(s) above (lines starting ' ) &&
                              COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 646 )
ELSE '"SAP:"). Nothing of it was changed' ) ).
        lv_bad = lv_bad + 1.
        CONTINUE.
      ENDIF.
      lv_ok = lv_ok + 1.
      IF p_test = abap_true.
        mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = 'S'
                     iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 647 )
ELSE 'Test run OK - nothing was posted' ) ).
      ELSE.
        " "Saved" only for what SAP shows; the rest is said, with its count.
        DATA(lv_nb) = lines( lt_bad ).
        IF lv_nb > 0.
          lv_part = lv_part + 1.
        ENDIF.
        DATA(lv_rest) = COND string( WHEN lv_nb > 0
                                     THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 648 ) &&
|{ lv_nb }| &&
lcl_t=>j( 649 )
ELSE | - but { lv_nb } value(s) or entr(ies) were NOT taken over, see the | ) &&
                                          COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 650 )
ELSE |yellow lines above| ) ).
        IF ls_o-exists = abap_false.
          mo_log->add( iv_row = ls_o-row iv_obj = lv_saved iv_type = COND #( WHEN lv_nb > 0 THEN 'W' ELSE 'S' )
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ lv_saved }| &&
lcl_t=>j( 651 ) &&
|{ lcl_cfg=>bp_by_guid( lv_guid ) }| &&
|{ lv_rest }|
ELSE |Created { lv_saved } - business partner { lcl_cfg=>bp_by_guid( lv_guid ) }{ lv_rest }| ) ).
        ELSE.
          mo_log->add( iv_row = ls_o-row iv_obj = lv_obj iv_type = COND #( WHEN lv_nb > 0 THEN 'W' ELSE 'S' )
                       iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 652 ) &&
|{ lv_rest }|
ELSE |Saved{ lv_rest }| ) ).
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
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 225 ) &&
|{ ls_left-last }| &&
lcl_t=>j( 653 )
ELSE |Contact person { ls_left-last } was not created - its record was not posted (see the | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 355 ) &&
|{ ls_left-row }| &&
lcl_t=>j( 654 )
ELSE |lines of row { ls_left-row } above)| ) ).
    ENDLOOP.

    " Values that were SAP's but for their leading zeros: read as SAP's.
    LOOP AT mt_zsame INTO DATA(ls_zs).
      mo_log->add( iv_row = ls_zs-row iv_field = ls_zs-name iv_old = ls_zs-sap iv_new = ls_zs-file iv_type = 'I'
                   iv_msg = COND string( WHEN lcl_t=>ja = abap_true
THEN |{ ls_zs-name }| &&
lcl_t=>j( 655 ) &&
|{ ls_zs-cnt }| &&
lcl_t=>j( 656 )
ELSE |{ ls_zs-name }: { ls_zs-cnt } value(s) of the file are SAP's value without its leading | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 657 ) &&
|{ ls_zs-row }| &&
lcl_t=>j( 658 ) &&
|{ ls_zs-sap }| &&
lcl_t=>j( 659 ) &&
|{ ls_zs-file }| &&
lcl_t=>j( 660 )
ELSE |zeros (row { ls_zs-row }: "{ ls_zs-file }" for "{ ls_zs-sap }") - read as SAP's value, | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 661 )
ELSE |nothing changed. Format the column as text in Excel to keep the zeros; to really | ) &&
                            COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 662 )
ELSE |remove them, change the value in BP| ) ).
      CLEAR ls_zs.
    ENDLOOP.

    " What could not be read, checked or reset while the records were posted.
    LOOP AT lcl_note=>take( ) INTO DATA(lv_note2).
      mo_log->add( iv_type = 'W' iv_msg = lv_note2 ).
    ENDLOOP.

    mo_log->show( |{ COND string( WHEN p_test = abap_true THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 663 )
ELSE `TEST RUN - ` ) ) }| &&
                  COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 666 ) &&
|{ lv_ok }| &&
lcl_t=>j( 667 ) &&
|{ COND string( WHEN p_test = abap_true THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 664 )
ELSE `would be posted` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 665 )
ELSE `posted` ) ) }|
ELSE |{ lv_ok } record(s) { COND string( WHEN p_test = abap_true THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 664 )
ELSE `would be posted` ) ELSE COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 665 )
ELSE `posted` ) ) }| ) &&
                  |{ COND string( WHEN lv_part > 0 THEN COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 668 ) &&
|{ lv_part }| &&
lcl_t=>j( 669 )
ELSE | ({ lv_part } of them not completely - see the yellow lines)| ) ) }, | &&
                  COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 670 ) &&
|{ lv_bad }| &&
lcl_t=>j( 671 ) &&
|{ lv_none }| &&
lcl_t=>j( 672 )
ELSE |{ lv_bad } with errors, { lv_none } unchanged| ) ).
  ENDMETHOD.

ENDCLASS.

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
        DATA(lv_nokto) = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 673 ) &&
|{ p_ktogr }| &&
lcl_t=>j( 674 )
ELSE |Account group { p_ktogr } does not exist| ).
        MESSAGE lv_nokto TYPE 'E'.
      ENDIF.
      " The BP grouping is mandatory for a creation (CCBJI, 09.12.2026): it
      " decides the number range of the new partner, and is no longer left
      " to what CVI customising assigns to the account group.
      IF p_bpgrp IS INITIAL.
        MESSAGE 'Creation needs a BP grouping'(031) TYPE 'E'.
      ENDIF.
      IF lcl_cfg=>ok_bpgrp( p_bpgrp ) = abap_false.
        DATA(lv_nogrp) = COND string( WHEN lcl_t=>ja = abap_true
THEN lcl_t=>j( 139 ) &&
|{ p_bpgrp }| &&
lcl_t=>j( 674 )
ELSE |BP grouping { p_bpgrp } does not exist| ).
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
