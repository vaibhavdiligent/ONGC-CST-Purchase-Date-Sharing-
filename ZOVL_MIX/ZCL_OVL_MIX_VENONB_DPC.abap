*&---------------------------------------------------------------------*
*& Class  ZCL_OVL_MIX_VENONB_DPC      Package ZOVL_MIX
*&---------------------------------------------------------------------*
*& Data Provider - code based (no SEGW)        Service ZOVL_MIX_VENONB_SRV
*& M1xchange API : Vendor Onboarding / Bank Mapping (onboardVendor, PDF sec.4)
*&
*& Flow:  CPI  GET  VendorOnboardSet?$filter=Data_Check eq 'OK'
*&             -> JSON array of the 13 request fields (drop Data_Check)
*&        CPI  POST M1xchange onboardVendor
*&        CPI  POST $batch VendorOnboardStatSet (1 per response array entry)
*&
*& Source (standard): LFA1 (PAN J_1IPANNO, GSTIN STCD3), ADR6 (e-mail),
*&                    ADR2 (phone), KNVK/TPFKT (contact, designation),
*&                    LFBK (account BANKN+BKREF, IFSC = BANKL), LFB1 (OVL).
*& Target (Z)       : ZOVL_MIX_SELLER (Vendor -> M1xchange Seller_Id)
*&                    + ZOVL_MIX_LOG (every record).
*&
*& Default selection (no Vendor_Id filter): vendors of company code OVL
*& with a PAN that do not yet have a Seller_Id in ZOVL_MIX_SELLER.
*& With $filter=Vendor_Id eq '...' the vendor is returned regardless
*& (re-onboarding / bank change).
*& Data_Check = 'OK' or 'Missing: <fields>' (PDF mandatory fields).
*&---------------------------------------------------------------------*
CLASS zcl_ovl_mix_venonb_dpc DEFINITION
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
    METHODS get_onboard_requests
      IMPORTING io_req        TYPE REF TO /iwbep/if_mgw_req_entityset
      RETURNING VALUE(rt_out) TYPE zcl_ovl_mix_venonb_mpc=>tt_onboard.
ENDCLASS.



CLASS zcl_ovl_mix_venonb_dpc IMPLEMENTATION.

  METHOD /iwbep/if_mgw_appl_srv_runtime~get_entityset.
    CASE iv_entity_set_name.
      WHEN 'VendorOnboardSet'.
        DATA(lt_out) = get_onboard_requests( io_tech_request_context ).
        zcl_ovl_mix_util=>apply_paging( EXPORTING is_paging = is_paging CHANGING ct_data = lt_out ).
        copy_data_to_ref( EXPORTING is_data = lt_out CHANGING cr_data = er_entityset ).
      WHEN OTHERS.
        zcl_ovl_mix_util=>raise_error( |Read not supported for { iv_entity_set_name }| ).
    ENDCASE.
  ENDMETHOD.


  METHOD get_onboard_requests.
    DATA lt_lifnr TYPE zcl_ovl_mix_util=>ty_t_lifnr.
    DATA lr_check TYPE RANGE OF zcl_ovl_mix_venonb_mpc=>ts_onboard-data_check.

    DATA(lr_lifnr) = zcl_ovl_mix_util=>lifnr_range( io_req = io_req iv_property = 'VENDOR_ID' ).
    lr_check = CORRESPONDING #( zcl_ovl_mix_util=>sel( io_req = io_req iv_property = 'DATA_CHECK' ) ).

    "--- Candidate vendors: company code OVL, PAN maintained, not deleted
    SELECT DISTINCT l~lifnr
      FROM lfa1 AS l
      INNER JOIN lfb1 AS b ON b~lifnr = l~lifnr
      WHERE b~bukrs     =  @zcl_ovl_mix_util=>gc_bukrs
        AND l~lifnr     IN @lr_lifnr
        AND l~j_1ipanno <> @space
        AND l~loevm     =  @space
        AND b~loevm     =  @space
      INTO TABLE @lt_lifnr.

    "--- Without explicit vendor filter: skip vendors already onboarded
    IF lr_lifnr IS INITIAL AND lt_lifnr IS NOT INITIAL.
      SELECT lifnr FROM zovl_mix_seller
        WHERE seller_id <> @space
        INTO TABLE @DATA(lt_done).
      LOOP AT lt_done INTO DATA(lv_done).
        DELETE TABLE lt_lifnr WITH TABLE KEY table_line = lv_done-lifnr.
      ENDLOOP.
    ENDIF.

    DATA(lt_vendors) = zcl_ovl_mix_util=>get_vendors( lt_lifnr ).

    LOOP AT lt_vendors INTO DATA(ls_v).
      DATA(lv_missing) = zcl_ovl_mix_util=>missing_fields( ls_v ).
      APPEND VALUE #( vendor_id                  = |{ ls_v-lifnr ALPHA = OUT }|
                      vendor_pan                 = ls_v-pan
                      vendor_gstn                = ls_v-gstn
                      vendor_contact_name        = ls_v-contact_name
                      vendor_contact_email       = ls_v-email
                      vendor_contact_phone       = ls_v-phone
                      vendor_contact_designation = ls_v-designation
                      vendor_bank_account_no     = ls_v-bank_account
                      vendor_ifsc                = ls_v-ifsc
                      data_mismatch_consent      = ``
                      buyer_pan                  = ``
                      buyer_gstn                 = ``
                      payment_method             = ``
                      data_check = COND #( WHEN lv_missing IS INITIAL THEN `OK`
                                           ELSE |Missing: { lv_missing }| ) )
        TO rt_out.
    ENDLOOP.

    "--- $filter=Data_Check eq 'OK'
    IF lr_check IS NOT INITIAL.
      DELETE rt_out WHERE data_check NOT IN lr_check.
    ENDIF.
  ENDMETHOD.


  METHOD /iwbep/if_mgw_appl_srv_runtime~create_entity.
    CASE iv_entity_set_name.

      WHEN 'VendorOnboardStatSet'.
        DATA ls_in     TYPE zcl_ovl_mix_venonb_mpc=>ts_onboard_stat.
        DATA ls_seller TYPE zovl_mix_seller.
        io_data_provider->read_entry_data( IMPORTING es_data = ls_in ).
        IF ls_in-vendor_id IS INITIAL.
          zcl_ovl_mix_util=>raise_error( 'Vendor_Id is mandatory' ).
        ENDIF.

        DATA(lv_lifnr) = CONV lifnr( |{ ls_in-vendor_id ALPHA = IN }| ).

        " Keep an earlier Seller_Id if this response did not return one
        SELECT SINGLE * FROM zovl_mix_seller WHERE lifnr = @lv_lifnr INTO @ls_seller.
        DATA(lv_old_seller) = ls_seller-seller_id.

        MOVE-CORRESPONDING ls_in TO ls_seller.
        ls_seller-lifnr = lv_lifnr.
        IF ls_seller-seller_id IS INITIAL.
          ls_seller-seller_id = lv_old_seller.
        ENDIF.
        ls_seller-ernam = sy-uname.
        ls_seller-erdat = sy-datum.
        ls_seller-erzet = sy-uzeit.
        MODIFY zovl_mix_seller FROM @ls_seller.

        zcl_ovl_mix_util=>log( iv_interface  = zcl_ovl_mix_util=>gc_if-venonb
                               iv_entity_set = iv_entity_set_name
                               iv_obj_key    = lv_lifnr
                               iv_status     = ls_in-status
                               iv_err_code   = ls_in-error_code
                               iv_message    = ls_in-message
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
