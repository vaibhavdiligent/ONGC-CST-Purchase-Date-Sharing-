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
          ( grp = 'CENT' tab = 'KNA1' text = 'General data' api = 'CMDS_EI_VMD_CENTRAL_DATA' numfld = 'KUNNR' )
          ( grp = 'ADDR' tab = 'ADRC' text = 'Name and address' )
          ( grp = 'COMM' tab = 'ADR2' text = 'Telephone, fax, e-mail' )
          ( grp = 'TXTC' tab = 'STXH' text = 'Texts - general' )
          ( grp = 'COMP' tab = 'KNB1' text = 'Company code' keys = 'BUKRS' api = 'CMDS_EI_COMPANY_DATA' numfld = 'KUNNR' )
          ( grp = 'TXTB' tab = 'STXH' text = 'Texts - company code' parent = 'COMP' )
          ( grp = 'SALE' tab = 'KNVV' text = 'Sales area' keys = 'VKORG VTWEG SPART' api = 'CMDS_EI_SALES_DATA' numfld = 'KUNNR' )
          ( grp = 'TXTS' tab = 'STXH' text = 'Texts - sales area' parent = 'SALE' )
          ( grp = 'TAXI' tab = 'KNVI' text = 'Tax classification' rep = abap_true keys = 'ALAND TATYP' api = 'CMDS_EI_TAX_IND_DATA' numfld = 'KUNNR' )
          ( grp = 'PART' tab = 'KNVP' text = 'Partner functions' rep = abap_true parent = 'SALE' keys = 'PARVW PARZA' api = 'CMDS_EI_FUNCTIONS_DATA' numfld = 'KUNNR' )
          ( grp = 'UNLD' tab = 'KNVA' text = 'Unloading points' rep = abap_true keys = 'ABLAD' api = 'CMDS_EI_LOADING_DATA' numfld = 'KUNNR' )
          ( grp = 'BANK' tab = 'KNBK' text = 'Bank details' rep = abap_true keys = 'BANKS BANKL BANKN' api = 'CVIS_EI_BANKDETAIL_DATA' numfld = 'KUNNR' )
          ( grp = 'CONT' tab = 'KNVK' text = 'Contact persons' rep = abap_true keys = 'PARNR' api = 'CMDS_EI_CONTACTS_DATA' numfld = 'KUNNR' )
          ( grp = 'DUNN' tab = 'KNB5' text = 'Dunning data' rep = abap_true parent = 'COMP' keys = 'MABER' api = 'CMDS_EI_DUNNING_DATA' numfld = 'KUNNR' )
          ( grp = 'WTAX' tab = 'KNBW' text = 'Withholding tax' rep = abap_true parent = 'COMP' keys = 'WITHT' api = 'CMDS_EI_WTAX_DATA' numfld = 'KUNNR' )
          " The business partner's own data - what the tables above do not
          " hold. Read by the partner's number (see LCL_DB=>LOAD_BP).
          ( grp = 'BPGN' tab = 'BUT000' text = 'BP general data' numfld = 'PARTNER' )
          ( grp = 'BPID' tab = 'BUT0ID' text = 'BP identification numbers' rep = abap_true keys = 'TYPE IDNUMBER' numfld = 'PARTNER' )
          ( grp = 'BPRL' tab = 'BUT100' text = 'BP roles' rep = abap_true keys = 'RLTYP' numfld = 'PARTNER' ) ).
      ELSE.
        mt_gdef = VALUE #(
          ( grp = 'CENT' tab = 'LFA1' text = 'General data' api = 'VMDS_EI_VMD_CENTRAL_DATA' numfld = 'LIFNR' )
          ( grp = 'ADDR' tab = 'ADRC' text = 'Name and address' )
          ( grp = 'COMM' tab = 'ADR2' text = 'Telephone, fax, e-mail' )
          ( grp = 'TXTC' tab = 'STXH' text = 'Texts - general' )
          ( grp = 'COMP' tab = 'LFB1' text = 'Company code' keys = 'BUKRS' api = 'VMDS_EI_COMPANY_DATA' numfld = 'LIFNR' )
          ( grp = 'TXTB' tab = 'STXH' text = 'Texts - company code' parent = 'COMP' )
          ( grp = 'PURC' tab = 'LFM1' text = 'Purchasing organization' keys = 'EKORG' api = 'VMDS_EI_PURCHASING_DATA' numfld = 'LIFNR' )
          ( grp = 'TXTS' tab = 'STXH' text = 'Texts - purchasing organization' parent = 'PURC' )
          ( grp = 'PART' tab = 'WYT3' text = 'Partner functions' rep = abap_true parent = 'PURC' keys = 'LTSNR WERKS PARVW PARZA' api = 'VMDS_EI_FUNCTIONS_DATA' numfld = 'LIFNR' )
          ( grp = 'BANK' tab = 'LFBK' text = 'Bank details' rep = abap_true keys = 'BANKS BANKL BANKN' api = 'CVIS_EI_BANKDETAIL_DATA' numfld = 'LIFNR' )
          ( grp = 'CONT' tab = 'KNVK' text = 'Contact persons' rep = abap_true keys = 'PARNR' api = 'VMDS_EI_CONTACTS_DATA' numfld = 'LIFNR' )
          ( grp = 'DUNN' tab = 'LFB5' text = 'Dunning data' rep = abap_true parent = 'COMP' keys = 'MABER' api = 'VMDS_EI_DUNNING_DATA' numfld = 'LIFNR' )
          ( grp = 'WTAX' tab = 'LFBW' text = 'Withholding tax' rep = abap_true parent = 'COMP' keys = 'WITHT' api = 'VMDS_EI_WTAX_DAT' numfld = 'LIFNR' )
          " The business partner's own data - what the tables above do not
          " hold. Read by the partner's number (see LCL_DB=>LOAD_BP).
          ( grp = 'BPGN' tab = 'BUT000' text = 'BP general data' numfld = 'PARTNER' )
          ( grp = 'BPID' tab = 'BUT0ID' text = 'BP identification numbers' rep = abap_true keys = 'TYPE IDNUMBER' numfld = 'PARTNER' )
          ( grp = 'BPRL' tab = 'BUT100' text = 'BP roles' rep = abap_true keys = 'RLTYP' numfld = 'PARTNER' ) ).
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
                      text = |{ is_f-name } is not maintained by this program any more. | &&
                             |The "data line" fields of the old address screen are discontinued in S/4HANA (taken out 16.12.2026). | &&
                             |Remove the column or leave it empty| ) INTO TABLE mt_why.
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
                        text = |{ ls_f-name } is the address number SAP assigns - it cannot be set from a file. | &&
                               |Remove the column| ) INTO TABLE mt_why.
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
                        text = |{ ls_f-name } is in { is_g-tab } but not in the API structure | &&
                               |{ api_path( is_g-grp ) } - SAP cannot write it through the business | &&
                               |partner API. For a custom field: append it to that structure and to | &&
                               |its change-flag structure (DATAX) as well| ) INTO TABLE mt_why.
        CONTINUE.
      ENDIF.
      IF lt_apix IS NOT INITIAL AND NOT line_exists( lt_apix[ table_line = CONV string( ls_d-fieldname ) ] ).
        INSERT VALUE #( name = ls_f-name
                        text = |{ ls_f-name } is in the API structure but has no change flag in | &&
                               |{ api_path( is_g-grp ) }X - SAP would ignore the value. Append the | &&
                               |field to the change-flag structure as well (type BAPIUPDATE)| ) INTO TABLE mt_why.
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
                                                THEN `Partner number (customer, supplier, personnel or contact)`
                                                ELSE `Partner number (supplier, personnel or contact)` ) ).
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
    ls_df-text = `Transportation planning point of the driver (SAP DSD)`.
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
      ls_jf-text = |Invoice summary (Japan): { ls_jf-text }|.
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
    ls_uf-text = `Risk class (SAP Credit Management)`.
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
                          text = |ADRC-{ ls_m-adrc } cannot be written: the address of a business partner has no | &&
                                 |such field, and in S/4HANA SAP takes the address of a customer / supplier | &&
                                 |from its business partner. Remove the column| ) INTO TABLE mt_why.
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
      ls_nf-text  = `Address notes (logon language)`.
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
      ls_mob-text = `Mobile number`.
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
        ls_rf-text  = |Notes on the { SWITCH string( lv_rtab WHEN `ADR2` THEN `telephone number`
                                                          WHEN `ADR3` THEN `fax number`
                                                          ELSE `e-mail address` ) } (logon language)|.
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
                    text = |Text { ls_id-tdid }: { lv_txt }|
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
@@LSMWALIAS@@ ).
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
@@LSMWNOTE@@ ).
    LOOP AT lt_n INTO DATA(ls_n).
      INSERT ls_n INTO TABLE mt_lnote.
    ENDLOOP.
    " Screen-control and dummy columns of the LSMW recordings.
    DATA(lt_s) = VALUE string_table(
@@LSMWSKIP@@ ).
    LOOP AT lt_s INTO DATA(lv_sk).
      INSERT lv_sk INTO TABLE mt_lskip.
    ENDLOOP.
  ENDMETHOD.

  METHOD lsmw_text.
    rv = SWITCH #( is_n-code
      WHEN `LEO`
      THEN |Column "{ iv_head }" is an ORTEC LEO field of the LSMW files - LEO is no longer in use and | &&
           |this program does not maintain it. Remove the column|
      WHEN `ISJP`
      THEN |Column "{ iv_head }" is IS-JP invoice summary data in the LSMW files - it is not part of SAP's | &&
           |business partner interface. This program cannot do what that LSMW object did: do not upload its | &&
           |file here|
      WHEN `TEXT`
      THEN |Column "{ iv_head }" is a long text in the LSMW files, whose text ID the LSMW recording does not | &&
           |show - name the column TEXT-<table>-<text ID> (e.g. TEXT-KNVV-Z001); "Choose fields" lists the texts|
      WHEN `MULTI`
      THEN |Column "{ iv_head }" is one of several { is_n-tgt } columns of the LSMW file - several entries in | &&
           |one row. This program takes one entry per row: put each entry in a row of its own, with ACTION. | &&
           |Download a file with these fields to see the layout|
      WHEN `OTHER`
      THEN |Column "{ iv_head }" is a key of the { COND string( WHEN gc_side = 'C' THEN `supplier` ELSE `customer` ) } | &&
           |- the LSMW object changed both records with one file. It is no field of the | &&
           |{ COND string( WHEN gc_side = 'C' THEN `customer` ELSE `supplier` ) }: ignored here. For the | &&
           |{ COND string( WHEN gc_side = 'C' THEN `supplier's` ELSE `customer's` ) } data upload the file in the | &&
           |{ COND string( WHEN gc_side = 'C' THEN `supplier` ELSE `customer` ) } program|
      WHEN `TWO`
      THEN |Column "{ iv_head }" means { is_n-tgt } in the LSMW files, depending on the LSMW object - name | &&
           |the column as the one meant|
      WHEN `NOFLD`
      THEN |Column "{ iv_head }" is { is_n-tgt } in the LSMW files, which this program does not maintain| &&
           |{ COND string( WHEN line_exists( mt_why[ name = is_n-tgt ] ) THEN | - { mt_why[ name = is_n-tgt ]-text }| ) }. | &&
           |Remove the column|
      ELSE
      |Column "{ iv_head }" of the LSMW files has no known SAP field (no recording) - remove it, or name | &&
      |the field as TABLE-FIELD| ).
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
                        text = |BUT000-{ lv_c } is in the API's central data but has no change flag there | &&
                               |(PARTNER-CENTRAL_DATA-COMMON-DATAX) - SAP would ignore the value. Append the | &&
                               |field to the change-flag structure as well (type BAPIUPDATE)| ) INTO TABLE mt_why.
        CONTINUE.
      ENDIF.
      INSERT ls_d-fieldname INTO TABLE lt_used.
      add( from_dfies( is_d = ls_d iv_grp = 'BPGN' iv_api = ls_d-fieldname ) ).
    ENDLOOP.

    " ---- the rest of BUT000: said why, when a file names one
    INSERT VALUE #( name = `BUT000-IND_SECTOR`
                    text = |BUT000-IND_SECTOR is derived by SAP from the partner's standard industry - use the | &&
                           |industry key column ({ COND string( WHEN gc_side = 'C' THEN `KNA1` ELSE `LFA1` ) }-BRSCH), | &&
                           |which switches the partner's standard industry| ) INTO TABLE mt_why.
    LOOP AT lt_db INTO ls_d WHERE datatype <> 'CLNT'.
      IF line_exists( lt_used[ table_line = ls_d-fieldname ] ).
        CONTINUE.
      ENDIF.
      INSERT VALUE #( name = |BUT000-{ ls_d-fieldname }|
                      text = |BUT000-{ ls_d-fieldname } is not a field SAP's business partner interface takes | &&
                             |(central data of CL_MD_BP_MAINTAIN) - it is set by SAP itself or maintained in | &&
                             |transaction BP only| ) INTO TABLE mt_why.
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
          ev_note = |Column "{ iv_head }" carried no data in the LSMW files (screen control). Here it is | &&
                    |{ es_fld-name } ({ es_fld-text }): its values are compared with SAP and posted - remove | &&
                    |the column if that is not meant|.
        ENDIF.
        RETURN.
      ENDIF.
      " Not one field of this program: the name's meaning in the LSMW files.
      READ TABLE mt_lsmw INTO DATA(ls_lm) WITH TABLE KEY alias = lv_h.
      DATA(lv_lhit) = xsdbool( sy-subrc = 0 ).
      IF lv_lhit = abap_true AND lv_n = 0.
        READ TABLE mt_fld INTO es_fld WITH KEY name = ls_lm-name.
        ev_note = |Column "{ iv_head }" is read as { es_fld-name } ({ es_fld-text }) - its meaning in the LSMW files|.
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
        ev_err = |Column "{ iv_head }" is in more than one table - name it as one of: { lv_alt }|.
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
    ev_err = |Column "{ iv_head }" is not a field this program knows - name a column TABLE-FIELD, as a file | &&
             |written by "Download a file" does (e.g. { num_name( ) })|.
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
              ev_err = |"{ lv_in }" is not a date - write it as YYYY/MM/DD|.
              RETURN.
            ENDIF.
            <lv> = lv_d.

          WHEN 'T'.
            DATA(lv_t) = to_time( lv_in ).
            IF lv_t IS INITIAL.
              ev_err = |"{ lv_in }" is not a time - write it as HH:MM|.
              RETURN.
            ENDIF.
            <lv> = lv_t.

          WHEN 'P' OR 'I' OR 'F' OR 'b' OR 's' OR '8' OR 'a' OR 'e'.
            DATA(lv_num) = lv_in.
            REPLACE ALL OCCURRENCES OF `,` IN lv_num WITH ``.
            IF lv_num CN '0123456789.-+ E'.
              ev_err = |"{ lv_in }" is not a number|.
              RETURN.
            ENDIF.
            <lv> = lv_num.

          WHEN 'N'.
            IF lv_in CN '0123456789'.
              ev_err = |"{ lv_in }" may only contain digits|.
              RETURN.
            ENDIF.
            IF is_f-leng > 0 AND strlen( lv_in ) > is_f-leng.
              ev_err = |"{ lv_in }" is longer than { is_f-leng } digits|.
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
                ev_err = |"{ lv_in }" is longer than the { is_f-leng } characters { is_f-name } holds|.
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
                    ev_err = |"{ lv_in }" is not a valid value for { is_f-name }|.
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
                        ev_err = |"{ lv_in }" is not a valid value for { is_f-name }|.
                        RETURN.
                      ENDIF.
                    CATCH cx_sy_dyn_call_error INTO DATA(lx_cv).
                      ev_err = |"{ lv_in }" could not be converted for { is_f-name } (conversion exit | &&
                               |{ is_f-convexit }): { lx_cv->get_text( ) }|.
                      RETURN.
                  ENDTRY.
              ENDTRY.
            ELSE.
              IF is_f-leng > 0 AND strlen( lv_c ) > is_f-leng.
                ev_err = |"{ lv_in }" is longer than the { is_f-leng } characters { is_f-name } holds|.
                RETURN.
              ENDIF.
              <lv> = lv_c.
            ENDIF.
        ENDCASE.
      CATCH cx_sy_conversion_error cx_sy_arithmetic_error.
        ev_err = |"{ lv_in }" does not fit { is_f-name }|.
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
          lcl_note=>add( |Table { lv_tab } could not be read ({ lx_kn->get_text( ) }) - a code of { is_f-name } | &&
                         |written without its leading zeros is not filled up; SAP checks the value when the | &&
                         |record is posted| ).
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
            mv_note = |The check tables of { iv_tab } could not be read (DDIF_TABL_GET, return code { lv_rc }) - | &&
                      |values are checked by SAP when the record is posted|.
          ENDIF.
        CATCH cx_root INTO DATA(lx_fk).
          CLEAR ls_t-dd05m.
          mv_note = |The check tables of { iv_tab } could not be read ({ lx_fk->get_text( ) }) - values are | &&
                    |checked by SAP when the record is posted|.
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
        rv = |"{ lv_v }" is not allowed for { is_f-name } - allowed: { lv_list }|.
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
          lcl_note=>add( |Check table { lv_tab } could not be read ({ lx_ct->get_text( ) }) - the values of | &&
                         |{ is_f-name } are not checked before posting; SAP checks them when the record is posted| ).
      ENDTRY.
      INSERT ls_hit INTO TABLE mt_hit.
    ENDIF.
    IF ls_hit-ok = abap_false.
      rv = |"{ iv_val }" is not allowed for { is_f-name } - it is not in { lv_tab }|.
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
      IMPORTING VALUE(iv_num) TYPE @@NUMTYPE@@
      RETURNING VALUE(rv)     TYPE bu_partner_guid.
    CLASS-METHODS bp_of
      IMPORTING VALUE(iv_num) TYPE @@NUMTYPE@@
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
      IMPORTING VALUE(iv_num) TYPE @@NUMTYPE@@
      RETURNING VALUE(rv)     TYPE bu_address_guid.
    "! The record's own address (KNA1-ADRNR / LFA1-ADRNR). It need not be
    "! its business partner's: each has an address number of its own.
    CLASS-METHODS own_addr_no
      IMPORTING VALUE(iv_num) TYPE @@NUMTYPE@@
      RETURNING VALUE(rv)     TYPE ad_addrnum.
    " The number of that address - the one STD_ADDR_GUID names by its GUID.
    CLASS-METHODS std_addr_no
      IMPORTING VALUE(iv_num) TYPE @@NUMTYPE@@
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
        lcl_note=>add( |The number range of BP grouping { lv_grp } could not be read from TB001 | &&
                       |({ lx_nr->get_text( ) }) - the number of the file is not handed to the business | &&
                       |partner; SAP assigns or asks for the number| ).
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
        lcl_note=>add( |The assignment of industry keys to industries ({ iv_tab }) could not be read | &&
                       |({ lx_im->get_text( ) }) - an industry key of the file is sent as it is, without | &&
                       |the partner's industry| ).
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

