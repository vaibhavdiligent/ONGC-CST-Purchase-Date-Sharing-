*&---------------------------------------------------------------------*
*& Report  zsd_doc_shp_to_create
*&
*&---------------------------------------------------------------------*
* title             : zsd_doc_shp_to_create
* author            : prashant shetty
* program type      : executable
* creation date     : 08.01.2020
* transaction       : zsd_mms_shp_crt
* functional design : amit dabholkar
* technical design  : prashant shetty
* change request    : 8000005658
* transport request : crdk966852
* description       : ship to party creation for doctor process
*&---------------------------------------------------------------------*
*----------------------------------------------------------------------*
* Modification Information
* Date            : 06.12.2026
* Description     : S/4HANA - "Internal error: External no.assignment
*                   for reference customer/customer" for every ship-to
*                   (customer groups MD and MF, Production and QA).
*   - BAPI_CUSTOMER_CREATEFROMDATA creates a customer only with internal
*     customer numbers; in S/4HANA the customer takes the number of its
*     business partner (customer number range external), and the BAPI
*     refuses. The ship-to is now created with its business partner in
*     one call of CL_MD_BP_MAINTAIN (LCL_SHP_BP): BP grouping and roles
*     from CVI for the account group, the screen's name, address,
*     telephone, e-mail and search term, and - as the BAPI did - the
*     reference customer's general, company code and sales area data and
*     tax classifications, with the screen's customer group and plant.
*   - The address was then changed with ADDR_UPDATE / ADDR_MEMORY_SAVE and
*     the sales area with CUSTOMER_UPDATE_SALES_AREA, past the business
*     partner. Both are part of the one call now.
*   - The e-mail was read from the screen as ADR6-SMTP_ADDR but taken as
*     ADRC-SMTP_ADDR: it never reached the customer.
*   - The BP grouping is the one TBD001 assigns to the account group (the
*     direction BP -> customer that a creation through the BP uses).
*   - SAVE again on the unchanged screen of the ship-to just created made a
*     second, identical ship-to; it is refused now. The screen values are
*     cleared before every SAVE.
*----------------------------------------------------------------------*
REPORT zsd_doc_shp_to_create.

TABLES : adrc,t005u,t005t,knvv,t151t.

TYPES : BEGIN OF gty_fields,
          name1      TYPE adrc-name1,
          street     TYPE adrc-street,
          str_suppl1 TYPE adrc-str_suppl1,
          str_suppl2 TYPE adrc-str_suppl2,
          location   TYPE adrc-location,
          post_code1 TYPE adrc-post_code1,
          city1      TYPE adrc-city1,
          region     TYPE adrc-region,
          country    TYPE adrc-country,
          tel_number TYPE adrc-tel_number,
          smtp_addr  TYPE adr6-smtp_addr,
          kdgrp      TYPE knvv-kdgrp,
          werks      TYPE kna1-werks,
          sort1      TYPE addr1_data-sort1,
        END OF gty_fields.

DATA : gwa_field  TYPE gty_fields,
       gv_kdgrp   TYPE knvv-kdgrp,
       gv_ktokd   TYPE kna1-ktokd,
       gv_region  TYPE adrc-region,
       gv_country TYPE adrc-country,
       gv_bezei   TYPE t005u-bezei,
       gv_landx   TYPE t005t-landx,
       gv_ktext   TYPE t151t-ktext,
       " The ship-to created last on the address screen, with what it was
       " created from: SAVE again on the unchanged screen does not make a
       " second, identical ship-to.
       gwa_done   TYPE gty_fields,
       gv_done    TYPE kunnr,
       gv_donekey TYPE string.

CONSTANTS : lc_s TYPE flag VALUE 'S',
            lc_e TYPE flag VALUE 'E',
            lc_i TYPE flag VALUE 'I'.

*&---------------------------------------------------------------------*
*&  Selection screen declaration
*&---------------------------------------------------------------------*
SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME TITLE TEXT-t01.
  PARAMETERS : p_agrp TYPE rf02d-ktokd OBLIGATORY DEFAULT 'ZSHM',
               p_comp TYPE rf02d-bukrs OBLIGATORY,
               p_sorg TYPE rf02d-vkorg OBLIGATORY,
               p_dchl TYPE rf02d-vtweg OBLIGATORY,
               p_div  TYPE rf02d-spart OBLIGATORY.
SELECTION-SCREEN END OF BLOCK b1.

SELECTION-SCREEN BEGIN OF BLOCK b2 WITH FRAME TITLE TEXT-t02.
  PARAMETERS : p_rcust TYPE kna1-kunnr OBLIGATORY.
SELECTION-SCREEN END OF BLOCK b2.


*----------------------------------------------------------------------*
* LCL_SHP_BP - the ship-to with its business partner, in one API call
*----------------------------------------------------------------------*
CLASS lcl_shp_bp DEFINITION FINAL.
  PUBLIC SECTION.
    "! Creates the ship-to. EV_KUNNR: its number; empty with EV_TEXT.
    CLASS-METHODS create
      IMPORTING is_fld   TYPE gty_fields
      EXPORTING ev_kunnr TYPE kunnr
                ev_text  TYPE string.
  PRIVATE SECTION.
    CONSTANTS: c_ins TYPE c LENGTH 1 VALUE 'I',
               c_org TYPE bu_type    VALUE '2'.
    TYPES tt_role TYPE STANDARD TABLE OF bu_role WITH EMPTY KEY.
    "! The reference's value of every field the API's DATA structure has
    "! and the reference has filled, with its change flag - except IT_SKIP.
    CLASS-METHODS copy
      IMPORTING is_from  TYPE any
                it_skip  TYPE string_table
      CHANGING  cs_data  TYPE any
                cs_datax TYPE any.
    CLASS-METHODS save
      IMPORTING is_data   TYPE cvis_ei_extern
      EXPORTING ev_text   TYPE string
      RETURNING VALUE(rv) TYPE abap_bool.
    CLASS-METHODS discard.
    CLASS-METHODS reset_bp.
ENDCLASS.

CLASS lcl_shp_bp IMPLEMENTATION.

  METHOD copy.
    DATA(lo_x) = CAST cl_abap_structdescr( cl_abap_typedescr=>describe_by_data( cs_datax ) ).
    LOOP AT lo_x->get_included_view( ) INTO DATA(ls_c).
      IF line_exists( it_skip[ table_line = CONV string( ls_c-name ) ] ).
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_c-name OF STRUCTURE is_from TO FIELD-SYMBOL(<lv_from>).
      IF sy-subrc <> 0 OR <lv_from> IS INITIAL.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_c-name OF STRUCTURE cs_data  TO FIELD-SYMBOL(<lv_to>).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_c-name OF STRUCTURE cs_datax TO FIELD-SYMBOL(<lv_tox>).
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      TRY.
          <lv_to>  = <lv_from>.
          <lv_tox> = abap_true.
        CATCH cx_sy_conversion_error.
          CLEAR <lv_to>.
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.

  METHOD create.
    CLEAR: ev_kunnr, ev_text.
    DATA: ls_data TYPE cvis_ei_extern,
          lv_guid TYPE bu_partner_guid.

    IF is_fld-name1 IS INITIAL.
      ev_text = 'Enter the name of the ship-to party'.
      RETURN.
    ENDIF.

    " ---- the reference customer: what the BAPI copied ------------------
    SELECT SINGLE * FROM kna1 WHERE kunnr = @p_rcust INTO @DATA(ls_kna1).
    SELECT SINGLE * FROM knvv
      WHERE kunnr = @p_rcust AND vkorg = @p_sorg AND vtweg = @p_dchl AND spart = @p_div
      INTO @DATA(ls_knvv).
    IF sy-subrc <> 0.
      ev_text = |Reference customer { p_rcust ALPHA = OUT } has no sales area { p_sorg }/{ p_dchl }/{ p_div }|.
      RETURN.
    ENDIF.
    SELECT SINGLE * FROM knb1 WHERE kunnr = @p_rcust AND bukrs = @p_comp INTO @DATA(ls_knb1).
    DATA(lv_comp) = xsdbool( sy-subrc = 0 ).
    SELECT aland, tatyp, taxkd FROM knvi WHERE kunnr = @p_rcust
      ORDER BY aland, tatyp INTO TABLE @DATA(lt_knvi).

    " ---- the business partner ----------------------------------------------
    TRY.
        lv_guid = cl_system_uuid=>if_system_uuid_static~create_uuid_x16( ).
      CATCH cx_uuid_error.
        ev_text = 'No GUID could be generated for the new business partner'.
        RETURN.
    ENDTRY.
    ls_data-partner-header-object_task                  = c_ins.
    ls_data-partner-header-object_instance-bpartnerguid = lv_guid.
    ls_data-partner-central_data-common-data-bp_control-category = c_org.
    " The grouping whose customers SAP creates in the account group: TBD001
    " (number assignment BP -> customer) decides the account group of a
    " customer created from a business partner. The grouping of
    " CVIC_CUST_TO_BP1 (customer -> BP) is taken where TBD001 agrees or has
    " none for the account group.
    DATA lv_grp TYPE bu_group.
    SELECT SINGLE grouping FROM cvic_cust_to_bp1 WHERE account_group = @p_agrp INTO @lv_grp.
    SELECT bu_group FROM tbd001 WHERE ktokd = @p_agrp ORDER BY bu_group INTO TABLE @DATA(lt_grp).
    IF lt_grp IS NOT INITIAL AND NOT line_exists( lt_grp[ bu_group = lv_grp ] ).
      lv_grp = lt_grp[ 1 ]-bu_group.
    ENDIF.
    IF lv_grp IS INITIAL.
      ev_text = |Account group { p_agrp } has no BP grouping in CVI customising | &&
                |(SM30 views V_TBD001 and CVIV_CUST_TO_BP1)|.
      RETURN.
    ENDIF.
    ls_data-partner-central_data-common-data-bp_control-grouping = lv_grp.
    ls_data-partner-central_data-common-data-bp_organization-name1  = is_fld-name1.
    ls_data-partner-central_data-common-datax-bp_organization-name1 = abap_true.
    IF is_fld-sort1 IS NOT INITIAL.
      ls_data-partner-central_data-common-data-bp_centraldata-searchterm1  = is_fld-sort1.
      ls_data-partner-central_data-common-datax-bp_centraldata-searchterm1 = abap_true.
    ENDIF.
    ls_data-partner-central_data-common-data-bp_centraldata-partnerlanguage  = sy-langu.
    ls_data-partner-central_data-common-datax-bp_centraldata-partnerlanguage = abap_true.

    " Roles: those CVI gives the account group, the customer's in any case.
    DATA lt_role TYPE tt_role.
    SELECT role FROM cvic_cust_to_bp2 WHERE account_group = @p_agrp INTO TABLE @lt_role.
    IF NOT line_exists( lt_role[ table_line = 'FLCU01' ] ).
      APPEND 'FLCU01' TO lt_role.
    ENDIF.
    IF lv_comp = abap_true AND NOT line_exists( lt_role[ table_line = 'FLCU00' ] ).
      APPEND 'FLCU00' TO lt_role.
    ENDIF.
    LOOP AT lt_role INTO DATA(lv_role).
      APPEND VALUE bus_ei_bupa_roles( task = c_ins data_key = lv_role )
        TO ls_data-partner-central_data-role-roles.
    ENDLOOP.

    " The address - the customer takes it from the business partner.
    DATA ls_adr TYPE bus_ei_bupa_address.
    ls_adr-task = c_ins.
    DEFINE _bpa.
      IF &2 IS NOT INITIAL.
        ls_adr-data-postal-data-&1  = &2.
        ls_adr-data-postal-datax-&1 = abap_true.
      ENDIF.
    END-OF-DEFINITION.
    _bpa street     is_fld-street.
    _bpa str_suppl1 is_fld-str_suppl1.
    _bpa str_suppl2 is_fld-str_suppl2.
    _bpa location   is_fld-location.
    _bpa postl_cod1 is_fld-post_code1.
    _bpa city       is_fld-city1.
    _bpa country    is_fld-country.
    _bpa region     is_fld-region.
    _bpa langu      sy-langu.
    IF is_fld-tel_number IS NOT INITIAL.
      DATA ls_tel TYPE bus_ei_bupa_telephone.
      ls_tel-contact-task           = c_ins.
      ls_tel-contact-data-telephone = is_fld-tel_number.
      ls_tel-contact-data-std_no    = abap_true.
      APPEND ls_tel TO ls_adr-data-communication-phone-phone.
    ENDIF.
    IF is_fld-smtp_addr IS NOT INITIAL.
      DATA ls_sm TYPE bus_ei_bupa_smtp.
      ls_sm-contact-task        = c_ins.
      ls_sm-contact-data-e_mail = is_fld-smtp_addr.
      ls_sm-contact-data-std_no = abap_true.
      APPEND ls_sm TO ls_adr-data-communication-smtp-smtp.
    ENDIF.
    APPEND ls_adr TO ls_data-partner-central_data-address-addresses.

    " ---- the customer ---------------------------------------------------------
    " Its number comes from the business partner (no number sent). No
    " partner functions are sent: with internal numbering SAP proposes them,
    " and a creation that sends them fails (SAP KBA on CL_MD_BP_MAINTAIN).
    ls_data-customer-header-object_task = c_ins.
    ls_data-ensure_create-create_customer = abap_true.

    " General data: the reference's, without what is the reference's own -
    " number, address, blocks and deletion flags, tax numbers, its vendor,
    " plant and DUNS number, the natural-person flag (the new partner is an
    " organisation) - and with the account group of the selection screen.
    " The industry follows the partner's standard industry in S/4HANA.
    copy( EXPORTING is_from  = ls_kna1
                    it_skip  = VALUE #( ( `KUNNR` ) ( `ADRNR` ) ( `KTOKD` ) ( `ERDAT` ) ( `ERNAM` )
                                        ( `LOEVM` ) ( `SPERR` ) ( `AUFSD` ) ( `LIFSD` ) ( `FAKSD` )
                                        ( `CASSD` ) ( `NODEL` ) ( `SPERZ` ) ( `CVP_XBLCK` )
                                        ( `STCD1` ) ( `STCD2` ) ( `STCD3` ) ( `STCD4` ) ( `STCD5` )
                                        ( `STCD6` ) ( `STCEG` ) ( `J_1IPANNO` ) ( `J_1IPANREF` )
                                        ( `J_1ICSTNO` ) ( `J_1ILSTNO` ) ( `J_1ISERN` ) ( `BRSCH` )
                                        ( `ORT02` ) ( `LZONE` ) ( `LIFNR` ) ( `WERKS` ) ( `STKZN` )
                                        ( `DUNS` ) ( `DUNS4` ) )
          CHANGING  cs_data  = ls_data-customer-central_data-central-data
                    cs_datax = ls_data-customer-central_data-central-datax ).
    ls_data-customer-central_data-central-data-ktokd  = p_agrp.
    ls_data-customer-central_data-central-datax-ktokd = abap_true.

    " Company code: the reference's, where it has the company code - not its
    " personnel number, its last interest run or its blocks.
    IF lv_comp = abap_true.
      DATA ls_cc TYPE cmds_ei_company.
      ls_cc-task           = c_ins.
      ls_cc-data_key-bukrs = p_comp.
      copy( EXPORTING is_from  = ls_knb1
                      it_skip  = VALUE #( ( `KUNNR` ) ( `BUKRS` ) ( `ERDAT` ) ( `ERNAM` ) ( `LOEVM` )
                                          ( `SPERR` ) ( `NODEL` ) ( `ALTKN` ) ( `CVP_XBLCK_B` )
                                          ( `PERNR` ) ( `DATLZ` ) ( `ZINDT` ) )
            CHANGING  cs_data  = ls_cc-data
                      cs_datax = ls_cc-datax ).
      APPEND ls_cc TO ls_data-customer-company_data-company.
    ENDIF.

    " Sales area: the reference's, with the screen's customer group and
    " delivering plant (the program set both on the new KNVV after the BAPI).
    DATA ls_sa TYPE cmds_ei_sales.
    ls_sa-task           = c_ins.
    ls_sa-data_key-vkorg = p_sorg.
    ls_sa-data_key-vtweg = p_dchl.
    ls_sa-data_key-spart = p_div.
    copy( EXPORTING is_from  = ls_knvv
                    it_skip  = VALUE #( ( `KUNNR` ) ( `VKORG` ) ( `VTWEG` ) ( `SPART` ) ( `ERDAT` )
                                        ( `ERNAM` ) ( `LOEVM` ) ( `AUFSD` ) ( `LIFSD` ) ( `FAKSD` )
                                        ( `CASSD` ) ( `CVP_XBLCK_V` ) ( `STATUS_OBJ_GUID` ) )
          CHANGING  cs_data  = ls_sa-data
                    cs_datax = ls_sa-datax ).
    IF is_fld-kdgrp IS NOT INITIAL.
      ls_sa-data-kdgrp  = is_fld-kdgrp.
      ls_sa-datax-kdgrp = abap_true.
    ENDIF.
    IF is_fld-werks IS NOT INITIAL.
      ls_sa-data-vwerk  = is_fld-werks.
      ls_sa-datax-vwerk = abap_true.
    ENDIF.
    APPEND ls_sa TO ls_data-customer-sales_data-sales.

    " Tax classifications: the reference's, one line per country and category.
    LOOP AT lt_knvi INTO DATA(ls_knvi).
      DATA ls_ti TYPE cmds_ei_tax_ind.
      CLEAR ls_ti.
      ls_ti-task           = c_ins.
      ls_ti-data_key-aland = ls_knvi-aland.
      ls_ti-data_key-tatyp = ls_knvi-tatyp.
      ls_ti-data-taxkd     = ls_knvi-taxkd.
      ls_ti-datax-taxkd    = abap_true.
      APPEND ls_ti TO ls_data-customer-central_data-tax_ind-tax_ind.
    ENDLOOP.

    " ---- save, and the customer SAP created ----------------------------------
    IF save( EXPORTING is_data = ls_data IMPORTING ev_text = ev_text ) = abap_false.
      RETURN.
    ENDIF.
    SELECT SINGLE customer FROM cvi_cust_link WHERE partner_guid = @lv_guid INTO @ev_kunnr.
    IF ev_kunnr IS INITIAL.
      SELECT SINGLE partner FROM but000 WHERE partner_guid = @lv_guid INTO @DATA(lv_bp).
      ev_text = COND #( WHEN lv_bp IS INITIAL THEN `Nothing was created - no business partner, no customer`
                        ELSE |Business partner { lv_bp ALPHA = OUT } was saved, but no customer is linked | &&
                             |to it - see the postprocessing desk (MDS_PPO2)| ).
    ENDIF.
  ENDMETHOD.

  METHOD save.
    rv = abap_false.
    CLEAR ev_text.
    DATA lt_map TYPE mdg_bs_bp_msgmap_t.
    TRY.
        cl_md_bp_maintain=>validate_single( EXPORTING i_data        = is_data
                                            IMPORTING et_return_map = lt_map ).
      CATCH cx_root INTO DATA(lx1).
        discard( ).
        ev_text = |Validation failed: { lx1->get_text( ) }|.
        RETURN.
    ENDTRY.
    " What the validation left in the buffers goes before the real posting.
    discard( ).
    LOOP AT lt_map INTO DATA(ls_map) WHERE type CA 'EAX'.
      ev_text = |{ ls_map-message } [{ ls_map-id } { ls_map-number }]|.
      RETURN.
    ENDLOOP.

    DATA: lt_in  TYPE cvis_ei_extern_t,
          lt_ret TYPE bapiretm.
    APPEND is_data TO lt_in.
    TRY.
        cl_md_bp_maintain=>maintain( EXPORTING i_data   = lt_in
                                     IMPORTING e_return = lt_ret ).
      CATCH cx_root INTO DATA(lx2).
        discard( ).
        ev_text = |Maintain failed: { lx2->get_text( ) }|.
        RETURN.
    ENDTRY.
    FIELD-SYMBOLS <lt_sub> TYPE ANY TABLE.
    LOOP AT lt_ret ASSIGNING FIELD-SYMBOL(<ls_ret>).
      ASSIGN COMPONENT 'OBJECT_MSG' OF STRUCTURE <ls_ret> TO <lt_sub>.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      LOOP AT <lt_sub> ASSIGNING FIELD-SYMBOL(<ls_sub>).
        DATA ls_r2 TYPE bapiret2.
        CLEAR ls_r2.
        MOVE-CORRESPONDING <ls_sub> TO ls_r2.
        IF ls_r2-type CA 'EAX' AND ev_text IS INITIAL.
          ev_text = |{ ls_r2-message } [{ ls_r2-id } { ls_r2-number }]|.
        ENDIF.
      ENDLOOP.
    ENDLOOP.
    IF ev_text IS NOT INITIAL.
      discard( ).
      RETURN.
    ENDIF.

    " BAPI_TRANSACTION_COMMIT, not a bare COMMIT WORK: its RETURN is what
    " says whether the update ran.
    DATA ls_cret TYPE bapiret2.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING wait   = abap_true
      IMPORTING return = ls_cret.
    reset_bp( ).
    IF ls_cret-type CA 'EAX'.
      ev_text = |The update did not go through - nothing was saved: { ls_cret-message }|.
      RETURN.
    ENDIF.
    rv = abap_true.
  ENDMETHOD.

  METHOD discard.
    " BAPI_TRANSACTION_ROLLBACK refreshes the buffers the business partner
    " functions registered; a bare ROLLBACK WORK does not.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
    reset_bp( ).
  ENDMETHOD.

  METHOD reset_bp.
    " Nothing of this ship-to may meet the next one created in the same
    " session (SAVE again on the same screen).
    TRY.
        CALL FUNCTION 'BUP_MEMORY_CENTRAL_INIT'.
      CATCH cx_sy_dyn_call_illegal_func ##NO_HANDLER.
    ENDTRY.
    TRY.
        CALL METHOD ('CMD_EI_API')=>('INITIALIZE').
      CATCH cx_sy_dyn_call_error ##NO_HANDLER.
    ENDTRY.
    TRY.
        CALL METHOD ('VMD_EI_API')=>('INITIALIZE').
      CATCH cx_sy_dyn_call_error ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.

*&---------------------------------------------------------------------*
*&  At selection screen output
*&---------------------------------------------------------------------*
AT SELECTION-SCREEN OUTPUT.

  LOOP AT SCREEN.
    IF screen-name = 'P_AGRP'.
      screen-input = '0'.
      MODIFY SCREEN.
    ENDIF.
  ENDLOOP.

*&---------------------------------------------------------------------*
*&  Start of selection
*&---------------------------------------------------------------------*
START-OF-SELECTION.

  "Reference customer should be of account grp zshm
  CLEAR : gv_ktokd.
  SELECT SINGLE ktokd
                FROM kna1
                INTO gv_ktokd
                WHERE kunnr = p_rcust
                  AND ktokd = 'ZSHM'.
  IF sy-subrc <> 0.
    IF sy-batch IS INITIAL.
      MESSAGE TEXT-e02 TYPE lc_s DISPLAY LIKE lc_e.
      LEAVE LIST-PROCESSING.
    ELSE.
      MESSAGE TEXT-e02 TYPE lc_s DISPLAY LIKE lc_i.
      LEAVE LIST-PROCESSING.
    ENDIF.
  ENDIF.

  "Reference customer must belong to md or mf customer grp
  SELECT SINGLE kdgrp
                FROM knvv
                INTO gv_kdgrp
                WHERE kunnr = p_rcust
                  AND vkorg = p_sorg
                  AND vtweg = p_dchl
                  AND spart = p_div
                  AND kdgrp IN ('MD','MF').

  IF sy-subrc <> 0.
    IF sy-batch IS INITIAL.
      MESSAGE TEXT-e01 TYPE lc_s DISPLAY LIKE lc_e.
      LEAVE LIST-PROCESSING.
    ELSE.
      MESSAGE TEXT-e01 TYPE lc_s DISPLAY LIKE lc_i.
      LEAVE LIST-PROCESSING.
    ENDIF.
  ENDIF.

  "Call screen to update detials
  CALL SCREEN 0110.

*&---------------------------------------------------------------------*
*&      Module  status_0110  output
*&---------------------------------------------------------------------*
*       status
*----------------------------------------------------------------------*
MODULE status_0110 OUTPUT.

  SET PF-STATUS 'ZSD_DOC_STATUS'.
  SET TITLEBAR 'ZSD_DOC_TITLE'.

  PERFORM get_screen_field_details.

  IF gv_region IS NOT INITIAL.
    t005u-bezei = gv_bezei.
  ENDIF.

  IF gv_country IS NOT INITIAL.
    t005t-landx = gv_landx.
  ENDIF.

  IF gv_kdgrp IS NOT INITIAL.
    t151t-ktext = gv_ktext.
  ENDIF.

ENDMODULE.

*&---------------------------------------------------------------------*
*&      Module  user_command_0110  input
*&---------------------------------------------------------------------*
*       user command
*----------------------------------------------------------------------*
MODULE user_command_0110 INPUT.

  CONSTANTS : lc_f03   TYPE string VALUE '&F03',
              lc_f12   TYPE string VALUE '&F12',
              lc_f15   TYPE string VALUE '&F15',
              lc_save  TYPE string VALUE '&SAV',
              lc_dynnr TYPE sy-dynnr VALUE '0110'.

  "----------------------------------------------------
  CASE sy-ucomm.

    WHEN lc_f03 OR lc_f15 OR lc_f12.
      LEAVE TO SCREEN 0.

    WHEN lc_save.
      PERFORM save_customer.

    WHEN OTHERS.

      CALL SCREEN 0110.

  ENDCASE.

ENDMODULE.

*&---------------------------------------------------------------------*
*&      Form  save_customer
*&---------------------------------------------------------------------*
*       customer create
*----------------------------------------------------------------------*
FORM save_customer .

  DATA : lv_customer   TYPE kunnr,
         lta_dynfld    TYPE STANDARD TABLE OF dynpread,
         lwa_dynfld    TYPE dynpread,
         lv_msg        TYPE string.

  CONSTANTS : lc_dynnr TYPE sy-dynnr VALUE '0110',
              lc_s     TYPE flag     VALUE 'S',
              lc_e     TYPE flag     VALUE 'E',
              lc_i     TYPE flag     VALUE 'I'.

  CLEAR : lta_dynfld[],lwa_dynfld.

  "Read screen values
  lwa_dynfld-fieldname = 'ADRC-NAME1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADDR1_DATA-STREET'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-STR_SUPPL1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-STR_SUPPL2'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-LOCATION'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-POST_CODE1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADDR1_DATA-CITY1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-REGION'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-COUNTRY'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADRC-TEL_NUMBER'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADR6-SMTP_ADDR'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'KNVV-KDGRP'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'KNA1-WERKS'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  lwa_dynfld-fieldname = 'ADDR1_DATA-SORT1'.
  APPEND lwa_dynfld TO lta_dynfld.
  CLEAR : lwa_dynfld.

  "Fm to read screen values
  CALL FUNCTION 'DYNP_VALUES_READ'
    EXPORTING
      dyname               = sy-repid
      dynumb               = lc_dynnr
    TABLES
      dynpfields           = lta_dynfld
    EXCEPTIONS
      invalid_abapworkarea = 1
      invalid_dynprofield  = 2
      invalid_dynproname   = 3
      invalid_dynpronummer = 4
      invalid_request      = 5
      no_fielddescription  = 6
      invalid_parameter    = 7
      undefind_error       = 8
      double_conversion    = 9
      stepl_not_found      = 10
      OTHERS               = 11.
  IF sy-subrc <> 0.
* Implement suitable error handling here
  ENDIF.

  " Nothing of the previous SAVE on this screen may stay in the work area.
  CLEAR gwa_field.
  LOOP AT lta_dynfld INTO lwa_dynfld.

    CASE lwa_dynfld-fieldname.

      WHEN 'ADRC-NAME1'.
        gwa_field-name1 = lwa_dynfld-fieldvalue.

      WHEN 'ADDR1_DATA-STREET'.
        gwa_field-street = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-STR_SUPPL1'.
        gwa_field-str_suppl1 = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-STR_SUPPL2'.
        gwa_field-str_suppl2 = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-LOCATION'.
        gwa_field-location = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-POST_CODE1'.
        gwa_field-post_code1 = lwa_dynfld-fieldvalue.

      WHEN 'ADDR1_DATA-CITY1'.
        gwa_field-city1 = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-REGION'.
        gwa_field-region = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-COUNTRY'.
        gwa_field-country = lwa_dynfld-fieldvalue.

      WHEN 'ADRC-TEL_NUMBER'.
        gwa_field-tel_number = lwa_dynfld-fieldvalue.

      " Read as ADR6-SMTP_ADDR above: asked for as ADRC-SMTP_ADDR the
      " e-mail never reached the customer.
      WHEN 'ADR6-SMTP_ADDR'.
        gwa_field-smtp_addr = lwa_dynfld-fieldvalue.

      WHEN 'KNVV-KDGRP'.
        gwa_field-kdgrp = lwa_dynfld-fieldvalue.

      WHEN 'KNA1-WERKS'.
        gwa_field-werks = lwa_dynfld-fieldvalue.

      WHEN 'ADDR1_DATA-SORT1'.
        gwa_field-sort1 = lwa_dynfld-fieldvalue.

      WHEN OTHERS.
        "Do nothing
    ENDCASE.

    CLEAR : lwa_dynfld.
  ENDLOOP.

  " SAVE again on the screen of the ship-to just created: nothing new to
  " create - a second SAVE made a second, identical ship-to.
  DATA(lv_key) = |{ p_rcust }/{ p_comp }/{ p_sorg }/{ p_dchl }/{ p_div }|.
  IF gv_done IS NOT INITIAL AND gwa_field = gwa_done AND lv_key = gv_donekey.
    lv_msg = |Ship-to { gv_done ALPHA = OUT } was created with these details - change them to create another|.
    IF sy-batch IS INITIAL.
      MESSAGE lv_msg TYPE lc_s DISPLAY LIKE lc_e.
    ELSE.
      MESSAGE lv_msg TYPE lc_s DISPLAY LIKE lc_i.
    ENDIF.
    RETURN.
  ENDIF.

  " The ship-to and its business partner in one call (LCL_SHP_BP).
  " BAPI_CUSTOMER_CREATEFROMDATA, ADDR_UPDATE and CUSTOMER_UPDATE_SALES_AREA
  " of the ECC version: see the modification information above.
  CLEAR : lv_msg,lv_customer.
  lcl_shp_bp=>create( EXPORTING is_fld   = gwa_field
                      IMPORTING ev_kunnr = lv_customer
                                ev_text  = lv_msg ).

  IF lv_customer IS NOT INITIAL .

    gwa_done   = gwa_field.
    gv_done    = lv_customer.
    gv_donekey = lv_key.

    CONCATENATE TEXT-t04
                lv_customer
                TEXT-t05
                p_comp
                TEXT-t06
                p_sorg
                p_dchl
                p_div
                INTO lv_msg
                SEPARATED BY ''.

    MESSAGE lv_msg TYPE lc_s.

  ELSE.

    IF sy-batch IS INITIAL.
      MESSAGE lv_msg TYPE lc_i DISPLAY LIKE lc_e.
      CALL SCREEN 0110.
    ELSE.
      MESSAGE lv_msg TYPE lc_s DISPLAY LIKE lc_i.
    ENDIF.

  ENDIF.


ENDFORM.

*&---------------------------------------------------------------------*
*&      Module  user_exit  input
*&---------------------------------------------------------------------*
*       user exit
*----------------------------------------------------------------------*
MODULE user_exit INPUT.

  CASE sy-ucomm.

    WHEN lc_f03 OR lc_f15 OR lc_f12.
      LEAVE TO SCREEN 0.

    WHEN lc_save.
      PERFORM save_customer.

    WHEN OTHERS.
      CALL SCREEN 0110.

  ENDCASE.

ENDMODULE.

*&---------------------------------------------------------------------*
*&      FORM  GET_SCREEN_FIELD_DETAILS
*&---------------------------------------------------------------------*
*       screen fields details
*----------------------------------------------------------------------*
FORM get_screen_field_details.

  DATA : lv_bezei   TYPE t005u-bezei,
         lta_dynfld TYPE STANDARD TABLE OF dynpread,
         lwa_dynfld TYPE dynpread.

  CLEAR : gv_region,gv_country,gv_kdgrp.
  gv_region  = adrc-region.
  gv_country = adrc-country.
  gv_kdgrp   = knvv-kdgrp.

  CLEAR : gv_bezei,gv_landx,gv_ktext.

  IF gv_region IS NOT INITIAL AND gv_country IS NOT INITIAL.
    SELECT SINGLE bezei
                  FROM t005u
                  INTO gv_bezei
                  WHERE spras = sy-langu
                    AND land1 = gv_country
                    AND bland = gv_region.
    IF sy-subrc = 0.
      "do Nothing
    ENDIF.
  ENDIF.

  IF gv_country IS NOT INITIAL.
    SELECT SINGLE landx
                  FROM t005t
                  INTO gv_landx
                  WHERE spras = sy-langu
                    AND land1 = gv_country.
    IF sy-subrc = 0.
      "do Nothing
    ENDIF.
  ENDIF.

  IF gv_kdgrp IS NOT INITIAL.
    SELECT SINGLE ktext
                  FROM t151t
                  INTO gv_ktext
                  WHERE spras = sy-langu
                    AND kdgrp = gv_kdgrp.
    IF sy-subrc = 0.
      "do Nothing
    ENDIF.
  ENDIF.


ENDFORM.