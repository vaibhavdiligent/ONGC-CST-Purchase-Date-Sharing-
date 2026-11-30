*&---------------------------------------------------------------------*
*& Class  ZCL_OVL_MIX_INVINI_DPC      Package ZOVL_MIX
*&---------------------------------------------------------------------*
*& Data Provider - code based (no SEGW)        Service ZOVL_MIX_INVINI_SRV
*& M1xchange API : Invoice Initiation (createAndAuthorizeFactor, PDF sec.5)
*&
*& Flow:  CPI  GET  InvoiceInitSet            (one row per invoice)
*&        CPI  groups rows by FU_Group -> one JSON per Factoring Unit
*&        CPI  POST M1xchange createAndAuthorizeFactor
*&        CPI  POST $batch FactoringUnitStatSet - the FU result once per
*&             invoice in that FU (Company_Code + Internal_Reference_Number
*&             taken from the request row)
*&
*& Source (standard): BSIK open vendor items of company code OVL
*&                    (credit, no special G/L, currency INR, due date in
*&                    the future) for vendors that already have a
*&                    Seller_Id in ZOVL_MIX_SELLER; EKPO (commodity),
*&                    EKBE (GRN/SES); vendor data as in Onboarding.
*& Target (Z)       : ZOVL_MIX_FU (FU result per FI document)
*&                    + ZOVL_MIX_LOG (every record).
*&
*& Internal_Reference_Number = BELNR(10) + GJAHR(4)  e.g. 43001288702025
*& FU_Group = Vendor_Id + '_' + due date: invoices of the same vendor and
*& due date go into one Factoring Unit.
*& Documents already sent successfully (or rejected as duplicate M1_0003)
*& are not returned again.
*& $filter supported: Vendor_Id, Company_Code, Invoice_Number. $top/$skip OK.
*&---------------------------------------------------------------------*
CLASS zcl_ovl_mix_invini_dpc DEFINITION
  PUBLIC
  INHERITING FROM /iwbep/cl_mgw_push_abs_data
  CREATE PUBLIC.

  PUBLIC SECTION.
    METHODS /iwbep/if_mgw_appl_srv_runtime~get_entityset   REDEFINITION.
    METHODS /iwbep/if_mgw_appl_srv_runtime~create_entity   REDEFINITION.
    METHODS /iwbep/if_mgw_appl_srv_runtime~changeset_begin REDEFINITION.
    METHODS /iwbep/if_mgw_appl_srv_runtime~changeset_end   REDEFINITION.

  PROTECTED SECTION.
    METHODS check_subscription_authority REDEFINITION.

  PRIVATE SECTION.
    TYPES: BEGIN OF ty_doc,
             bukrs TYPE bukrs,
             belnr TYPE belnr_d,
             gjahr TYPE gjahr,
             lifnr TYPE lifnr,
             xblnr TYPE xblnr1,
             bldat TYPE bldat,
             wrbtr TYPE wrbtr,
             zfbdt TYPE dzfbdt,
             zbd1t TYPE dzbd1t,
             zbd2t TYPE dzbd2t,
             zbd3t TYPE dzbd3t,
             ebeln TYPE ebeln,
             ebelp TYPE ebelp,
           END OF ty_doc,
           tt_doc TYPE SORTED TABLE OF ty_doc WITH UNIQUE KEY bukrs belnr gjahr.

    METHODS get_invoices
      IMPORTING io_req        TYPE REF TO /iwbep/if_mgw_req_entityset
      RETURNING VALUE(rt_out) TYPE zcl_ovl_mix_invini_mpc=>tt_inv_init.
ENDCLASS.



CLASS zcl_ovl_mix_invini_dpc IMPLEMENTATION.

  METHOD /iwbep/if_mgw_appl_srv_runtime~get_entityset.
    CASE iv_entity_set_name.
      WHEN 'InvoiceInitSet'.
        DATA(lt_out) = get_invoices( io_tech_request_context ).
        zcl_ovl_mix_util=>apply_paging( EXPORTING is_paging = is_paging CHANGING ct_data = lt_out ).
        copy_data_to_ref( EXPORTING is_data = lt_out CHANGING cr_data = er_entityset ).
      WHEN OTHERS.
        zcl_ovl_mix_util=>raise_error( |Read not supported for { iv_entity_set_name }| ).
    ENDCASE.
  ENDMETHOD.


  METHOD get_invoices.
    DATA lt_doc   TYPE tt_doc.
    DATA lt_lifnr TYPE zcl_ovl_mix_util=>ty_t_lifnr.
    DATA lr_bukrs TYPE RANGE OF bukrs.
    DATA lr_xblnr TYPE RANGE OF xblnr1.

    "--- $filter
    DATA(lr_lifnr) = zcl_ovl_mix_util=>lifnr_range( io_req = io_req iv_property = 'VENDOR_ID' ).
    lr_bukrs = CORRESPONDING #( zcl_ovl_mix_util=>sel( io_req = io_req iv_property = 'COMPANY_CODE' ) ).
    IF lr_bukrs IS INITIAL.
      lr_bukrs = VALUE #( ( sign = 'I' option = 'EQ' low = zcl_ovl_mix_util=>gc_bukrs ) ).
    ENDIF.
    lr_xblnr = CORRESPONDING #( zcl_ovl_mix_util=>sel( io_req = io_req iv_property = 'INVOICE_NUMBER' ) ).

    "--- 1. Only vendors already onboarded on M1xchange
    SELECT lifnr, seller_id
      FROM zovl_mix_seller
      WHERE seller_id <> @space
        AND lifnr     IN @lr_lifnr
      INTO TABLE @DATA(lt_seller).
    IF lt_seller IS INITIAL.
      RETURN.
    ENDIF.
    SORT lt_seller BY lifnr.

    "--- 2. Open vendor invoices (standard BSIK)
    SELECT bukrs, belnr, gjahr, buzei, lifnr, xblnr, bldat, wrbtr,
           zfbdt, zbd1t, zbd2t, zbd3t, ebeln, ebelp
      FROM bsik
      FOR ALL ENTRIES IN @lt_seller
      WHERE lifnr = @lt_seller-lifnr
        AND bukrs IN @lr_bukrs
        AND xblnr IN @lr_xblnr
        AND shkzg = 'H'
        AND umskz = @space
        AND waers = @zcl_ovl_mix_util=>gc_currency
      INTO TABLE @DATA(lt_bsik).

    " One invoice per FI document (sum split vendor lines)
    LOOP AT lt_bsik INTO DATA(ls_bsik).
      READ TABLE lt_doc ASSIGNING FIELD-SYMBOL(<ls_doc>)
           WITH TABLE KEY bukrs = ls_bsik-bukrs belnr = ls_bsik-belnr gjahr = ls_bsik-gjahr.
      IF sy-subrc = 0.
        <ls_doc>-wrbtr = <ls_doc>-wrbtr + ls_bsik-wrbtr.
      ELSE.
        INSERT CORRESPONDING ty_doc( ls_bsik ) INTO TABLE lt_doc.
      ENDIF.
    ENDLOOP.
    IF lt_doc IS INITIAL.
      RETURN.
    ENDIF.

    "--- 3. Skip documents already on M1xchange (success / duplicate)
    SELECT bukrs, belnr, gjahr, success, error_code
      FROM zovl_mix_fu
      FOR ALL ENTRIES IN @lt_doc
      WHERE bukrs = @lt_doc-bukrs
        AND belnr = @lt_doc-belnr
        AND gjahr = @lt_doc-gjahr
      INTO TABLE @DATA(lt_fu).
    LOOP AT lt_fu INTO DATA(ls_fu) WHERE success = 'true' OR error_code = 'M1_0003'.
      DELETE TABLE lt_doc WITH TABLE KEY bukrs = ls_fu-bukrs belnr = ls_fu-belnr gjahr = ls_fu-gjahr.
    ENDLOOP.

    "--- 4. PO item (commodity) + latest GRN / service entry
    DATA(lt_po) = lt_doc.
    DELETE lt_po WHERE ebeln IS INITIAL.
    IF lt_po IS NOT INITIAL.
      SELECT ebeln, ebelp, pstyp, txz01
        FROM ekpo
        FOR ALL ENTRIES IN @lt_po
        WHERE ebeln = @lt_po-ebeln
          AND ebelp = @lt_po-ebelp
        INTO TABLE @DATA(lt_ekpo).
      SORT lt_ekpo BY ebeln ebelp.

      SELECT ebeln, ebelp, gjahr, belnr, budat
        FROM ekbe
        FOR ALL ENTRIES IN @lt_po
        WHERE ebeln = @lt_po-ebeln
          AND ebelp = @lt_po-ebelp
          AND vgabe IN ('1','9')
        INTO TABLE @DATA(lt_ekbe).
      SORT lt_ekbe BY ebeln ebelp ASCENDING budat DESCENDING.
    ENDIF.

    "--- 5. Vendor master (same source as Onboarding)
    LOOP AT lt_doc INTO DATA(ls_d).
      INSERT ls_d-lifnr INTO TABLE lt_lifnr.
    ENDLOOP.
    DATA(lt_vendors) = zcl_ovl_mix_util=>get_vendors( lt_lifnr ).

    "--- 6. Build one row per invoice
    LOOP AT lt_doc INTO ls_d.
      DATA(lv_due) = zcl_ovl_mix_util=>net_due_date( iv_zfbdt = ls_d-zfbdt iv_zbd1t = ls_d-zbd1t
                                                     iv_zbd2t = ls_d-zbd2t iv_zbd3t = ls_d-zbd3t ).
      IF lv_due <= sy-datum.            " M1_0009: due date must be in future
        CONTINUE.
      ENDIF.

      READ TABLE lt_vendors INTO DATA(ls_v) WITH TABLE KEY lifnr = ls_d-lifnr.
      READ TABLE lt_seller INTO DATA(ls_seller) WITH KEY lifnr = ls_d-lifnr BINARY SEARCH.

      DATA(lv_ctype)    = `Service`.          " no PO -> service invoice
      DATA(lv_comm)     = `Service`.
      DATA(lv_grn)      = ``.
      DATA(lv_grn_date) = ``.
      IF ls_d-ebeln IS NOT INITIAL.
        READ TABLE lt_ekpo INTO DATA(ls_ekpo) WITH KEY ebeln = ls_d-ebeln ebelp = ls_d-ebelp BINARY SEARCH.
        IF sy-subrc = 0.
          lv_ctype = COND #( WHEN ls_ekpo-pstyp = '9' THEN `Service` ELSE `Product` ).
          lv_comm  = COND #( WHEN ls_ekpo-txz01 IS NOT INITIAL THEN CONV string( ls_ekpo-txz01 ) ELSE lv_ctype ).
        ENDIF.
        READ TABLE lt_ekbe INTO DATA(ls_ekbe) WITH KEY ebeln = ls_d-ebeln ebelp = ls_d-ebelp BINARY SEARCH.
        IF sy-subrc = 0.
          lv_grn      = ls_ekbe-belnr.
          lv_grn_date = zcl_ovl_mix_util=>date_out( ls_ekbe-budat ).
        ENDIF.
      ENDIF.

      DATA(lv_vendor_id) = |{ ls_d-lifnr ALPHA = OUT }|.
      APPEND VALUE #(
          company_code               = ls_d-bukrs
          internal_reference_number  = |{ ls_d-belnr }{ ls_d-gjahr }|
          fu_group                   = |{ lv_vendor_id }_{ lv_due }|
          vendor_id                  = lv_vendor_id
          seller_id                  = ls_seller-seller_id
          product_type               = zcl_ovl_mix_util=>gc_product_type
          due_date                   = zcl_ovl_mix_util=>date_out( lv_due )
          commodity_type             = lv_ctype
          commodity                  = lv_comm
          vendor_pan                 = ls_v-pan
          vendor_gstn                = ls_v-gstn
          vendor_contact_name        = ls_v-contact_name
          vendor_contact_email       = ls_v-email
          vendor_contact_phone       = ls_v-phone
          vendor_contact_designation = ls_v-designation
          vendor_bank_account_no     = ls_v-bank_account
          vendor_ifsc                = ls_v-ifsc
          payment_method             = zcl_ovl_mix_util=>gc_payment_method
          invoice_number             = ls_d-xblnr
          invoice_amount             = |{ ls_d-wrbtr }|
          invoice_date               = zcl_ovl_mix_util=>date_out( ls_d-bldat )
          approved_amount            = |{ ls_d-wrbtr }|      " full invoice amount approved
          po_pi_number               = ls_d-ebeln
          grn_srn_number             = lv_grn
          grn_srn_date               = lv_grn_date )
        TO rt_out.

      CLEAR: ls_v, ls_seller, ls_ekpo, ls_ekbe.
    ENDLOOP.

    SORT rt_out BY fu_group internal_reference_number.
  ENDMETHOD.


  METHOD /iwbep/if_mgw_appl_srv_runtime~create_entity.
    CASE iv_entity_set_name.

      WHEN 'FactoringUnitStatSet'.
        DATA ls_in TYPE zcl_ovl_mix_invini_mpc=>ts_fu_stat.
        DATA ls_fu TYPE zovl_mix_fu.
        io_data_provider->read_entry_data( IMPORTING es_data = ls_in ).

        IF strlen( ls_in-internal_reference_number ) <> 14
           OR ls_in-internal_reference_number CN '0123456789'.
          zcl_ovl_mix_util=>raise_error(
            |Internal_Reference_Number { ls_in-internal_reference_number } must be BELNR(10)+GJAHR(4)| ).
        ENDIF.

        DATA(lv_bukrs) = COND bukrs( WHEN ls_in-company_code IS INITIAL
                                     THEN zcl_ovl_mix_util=>gc_bukrs
                                     ELSE ls_in-company_code ).
        DATA lv_belnr TYPE belnr_d.
        lv_belnr = ls_in-internal_reference_number(10).
        DATA(lv_gjahr) = CONV gjahr( ls_in-internal_reference_number+10(4) ).

        " Keep LAST_STATUS* (maintained by Invoice Status service)
        SELECT SINGLE * FROM zovl_mix_fu
          WHERE bukrs = @lv_bukrs AND belnr = @lv_belnr AND gjahr = @lv_gjahr
          INTO @ls_fu.

        MOVE-CORRESPONDING ls_in TO ls_fu.
        ls_fu-bukrs = lv_bukrs.
        ls_fu-belnr = lv_belnr.
        ls_fu-gjahr = lv_gjahr.
        ls_fu-lifnr = |{ ls_in-vendor_id ALPHA = IN }|.
        TRANSLATE ls_fu-success TO LOWER CASE.
        ls_fu-ernam = sy-uname.
        ls_fu-erdat = sy-datum.
        ls_fu-erzet = sy-uzeit.
        MODIFY zovl_mix_fu FROM @ls_fu.

        zcl_ovl_mix_util=>log( iv_interface  = zcl_ovl_mix_util=>gc_if-invini
                               iv_entity_set = iv_entity_set_name
                               iv_obj_key    = |{ lv_bukrs }/{ lv_belnr }/{ lv_gjahr }|
                               iv_status     = COND string( WHEN ls_fu-success = 'true' THEN `Success` ELSE `Failed` )
                               iv_err_code   = ls_in-error_code
                               iv_message    = COND string( WHEN ls_in-error_description IS NOT INITIAL
                                                            THEN ls_in-error_description
                                                            ELSE ls_in-factor_name )
                               is_data       = ls_in ).
        copy_data_to_ref( EXPORTING is_data = ls_in CHANGING cr_data = er_entity ).

      WHEN OTHERS.
        zcl_ovl_mix_util=>raise_error( |Create not supported for { iv_entity_set_name }| ).
    ENDCASE.
  ENDMETHOD.


  METHOD /iwbep/if_mgw_appl_srv_runtime~changeset_begin.
    cv_defer_mode = abap_false.
  ENDMETHOD.


  METHOD /iwbep/if_mgw_appl_srv_runtime~changeset_end.
    COMMIT WORK.
  ENDMETHOD.

  METHOD check_subscription_authority.
    " Abstract in /IWBEP/CL_MGW_ABS_DATA - SEGW generates this; no subscriptions used
    RAISE EXCEPTION TYPE /iwbep/cx_mgw_not_impl_exc
      EXPORTING
        textid = /iwbep/cx_mgw_not_impl_exc=>method_not_implemented
        method = 'CHECK_SUBSCRIPTION_AUTHORITY'.
  ENDMETHOD.

ENDCLASS.
