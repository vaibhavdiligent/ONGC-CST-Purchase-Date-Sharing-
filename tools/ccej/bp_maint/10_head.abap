*&---------------------------------------------------------------------*
*& Report  @@PROGU@@
*&---------------------------------------------------------------------*
*& Title       : @@TITLE@@
*& Module      : @@MODULE@@                       Transaction : @@TCODE@@
*&
*& What it does
*&   One program for every change to, and every creation of, a
*&   @@WHAT1@@ - in place of the LSMW objects that did this one layout at a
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
*&             with the @@WHAT1@@ role and the data in its rows.
*&
*&   What a file needs is added by the program: the number and the keys of
*&   every part chosen, ACTION for a repeating part and, for a creation,
*&   the fields a new @@WHAT1@@ cannot be saved without. A creation file
*&   can be downloaded without choosing anything - it then holds exactly
*&   that minimum. A file of the user's own making is told every column it
*&   lacks and every heading the program does not know, in one list.
*&   A file in the layout of an old LSMW object - row 1 holding the LSMW
*&   field names - is read with the meaning that object gave each name
*&   (generated from the LSMW field catalogue); what cannot be read is
*&   refused with its reason.
*&
*&   Fields of the business partner that the @@WHAT1@@ tables do not have
*&   are part of the same file: its general data (BUT000 - legal form,
*&   partner type, authorization group, the data of a person ...), its
*&   identification numbers (BUT0ID) and its roles (BUT100). They are read
*&   for the partner the @@WHAT1@@ is linked to and written through the
*&   same API call.
*&
*&   New contact persons (09.12.2026): a file with the last name of a
*&   contact person (NAME1_01 or KNVK-NAME1; with it NAMEV_01, ABTNR_01,
*&   PAFKT_01) and no contact number creates each as a business partner
*&   of its own (person) and links it to the @@WHAT1@@'s partner by the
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
*&     on the business partner; sent on the @@WHAT1@@ alone SAP drops them.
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
*&   - A @@WHAT1@@ is given a further sales area / purchasing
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
*&     and partners without a @@WHAT1@@ are said.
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
REPORT @@PROG@@.

" C = customer program, V = supplier program. The two programs are one
" source; this constant is what tells them apart at runtime.
CONSTANTS gc_side TYPE c LENGTH 1 VALUE '@@SIDE@@'.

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
DATA: gv_num   TYPE @@NUMTYPE@@,
      gv_bp    TYPE bu_partner,
      gv_bukrs TYPE bukrs,
      gv_org   TYPE @@ORGTYPE@@,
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
PARAMETERS: p_ktogr TYPE @@KTOFLD@@,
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

