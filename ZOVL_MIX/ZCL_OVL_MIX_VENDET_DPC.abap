*&---------------------------------------------------------------------*
*& Class  ZCL_OVL_MIX_VENDET_DPC      Package ZOVL_MIX
*&---------------------------------------------------------------------*
*& Data Provider - code based (no SEGW)        Service ZOVL_MIX_VENDET_SRV
*& M1xchange API : Vendor Details Pull  (getVendorDetailsByPan, PDF sec.3)
*&
*& Flow:  CPI  GET  VendorPanSet          -> builds {"PAN_LIST":[...]}
*&        CPI  POST M1xchange getVendorDetailsByPan
*&        CPI  POST $batch back to SAP:
*&               VendorDetailSet (1 per PAN_DATA_LIST[] entry, NIC_DETAILS flattened)
*&               VendorClassSet  (1 per CLASSIFICATION_DETAILS[] entry + parent PAN)
*&               VendorBankSet   (1 per BANK_DETAILS[] entry + parent PAN)
*&
*& Source (standard): LFA1-J_1IPANNO for vendors of company code OVL.
*& Target (Z)       : ZOVL_MIX_VDET / ZOVL_MIX_VCLS / ZOVL_MIX_VBNK
*&                    (latest data per PAN) + ZOVL_MIX_LOG (every record).
*&
*& $filter supported on VendorPanSet: PAN, VENDOR_ID.  $top/$skip OK.
*&---------------------------------------------------------------------*
CLASS zcl_ovl_mix_vendet_dpc DEFINITION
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
    METHODS get_vendor_pans
      IMPORTING io_req        TYPE REF TO /iwbep/if_mgw_req_entityset
      RETURNING VALUE(rt_pan) TYPE zcl_ovl_mix_vendet_mpc=>tt_vendor_pan.
ENDCLASS.



CLASS zcl_ovl_mix_vendet_dpc IMPLEMENTATION.

  METHOD /iwbep/if_mgw_appl_srv_runtime~get_entityset.
    CASE iv_entity_set_name.
      WHEN 'VendorPanSet'.
        DATA(lt_pan) = get_vendor_pans( io_tech_request_context ).
        zcl_ovl_mix_util=>apply_paging( EXPORTING is_paging = is_paging CHANGING ct_data = lt_pan ).
        copy_data_to_ref( EXPORTING is_data = lt_pan CHANGING cr_data = er_entityset ).
      WHEN OTHERS.
        zcl_ovl_mix_util=>raise_error( |Read not supported for { iv_entity_set_name }| ).
    ENDCASE.
  ENDMETHOD.


  METHOD get_vendor_pans.
    DATA lr_pan TYPE RANGE OF lfa1-j_1ipanno.

    DATA(lr_lifnr) = zcl_ovl_mix_util=>lifnr_range( io_req = io_req iv_property = 'VENDOR_ID' ).
    lr_pan = CORRESPONDING #( zcl_ovl_mix_util=>sel( io_req = io_req iv_property = 'PAN' ) ).

    SELECT DISTINCT l~j_1ipanno AS pan, l~lifnr AS vendor_id
      FROM lfa1 AS l
      INNER JOIN lfb1 AS b ON b~lifnr = l~lifnr
      WHERE b~bukrs     =  @zcl_ovl_mix_util=>gc_bukrs
        AND l~lifnr     IN @lr_lifnr
        AND l~j_1ipanno IN @lr_pan
        AND l~j_1ipanno <> @space
        AND l~loevm     =  @space
        AND b~loevm     =  @space
      INTO CORRESPONDING FIELDS OF TABLE @rt_pan.

    " One row per PAN (several vendor codes can share a PAN)
    SORT rt_pan BY pan vendor_id.
    DELETE ADJACENT DUPLICATES FROM rt_pan COMPARING pan.
    LOOP AT rt_pan ASSIGNING FIELD-SYMBOL(<ls_pan>).
      <ls_pan>-vendor_id = |{ <ls_pan>-vendor_id ALPHA = OUT }|.
    ENDLOOP.
  ENDMETHOD.


  METHOD /iwbep/if_mgw_appl_srv_runtime~create_entity.
    CASE iv_entity_set_name.

      WHEN 'VendorDetailSet'.
        DATA ls_det TYPE zcl_ovl_mix_vendet_mpc=>ts_vendor_detail.
        DATA ls_vdet TYPE zovl_mix_vdet.
        io_data_provider->read_entry_data( IMPORTING es_data = ls_det ).
        IF ls_det-pan IS INITIAL.
          zcl_ovl_mix_util=>raise_error( 'PAN is mandatory' ).
        ENDIF.
        TRANSLATE ls_det-pan TO UPPER CASE.

        MOVE-CORRESPONDING ls_det TO ls_vdet.
        SELECT SINGLE lifnr FROM lfa1 WHERE j_1ipanno = @ls_det-pan INTO @ls_vdet-lifnr.
        ls_vdet-ernam = sy-uname.
        ls_vdet-erdat = sy-datum.
        ls_vdet-erzet = sy-uzeit.
        MODIFY zovl_mix_vdet FROM @ls_vdet.

        zcl_ovl_mix_util=>log( iv_interface  = zcl_ovl_mix_util=>gc_if-vendet
                               iv_entity_set = iv_entity_set_name
                               iv_obj_key    = ls_det-pan
                               iv_status     = COND string( WHEN ls_det-error_code IS INITIAL THEN `Success` ELSE `Failed` )
                               iv_err_code   = ls_det-error_code
                               iv_message    = ls_det-error_description
                               is_data       = ls_det ).
        copy_data_to_ref( EXPORTING is_data = ls_det CHANGING cr_data = er_entity ).

      WHEN 'VendorClassSet'.
        DATA ls_cls TYPE zcl_ovl_mix_vendet_mpc=>ts_vendor_class.
        DATA ls_vcls TYPE zovl_mix_vcls.
        io_data_provider->read_entry_data( IMPORTING es_data = ls_cls ).
        IF ls_cls-pan IS INITIAL OR ls_cls-classification_year IS INITIAL.
          zcl_ovl_mix_util=>raise_error( 'PAN and CLASSIFICATION_YEAR are mandatory' ).
        ENDIF.
        TRANSLATE ls_cls-pan TO UPPER CASE.

        MOVE-CORRESPONDING ls_cls TO ls_vcls.
        ls_vcls-class_year = ls_cls-classification_year.
        ls_vcls-erdat = sy-datum.
        ls_vcls-erzet = sy-uzeit.
        MODIFY zovl_mix_vcls FROM @ls_vcls.

        zcl_ovl_mix_util=>log( iv_interface  = zcl_ovl_mix_util=>gc_if-vendet
                               iv_entity_set = iv_entity_set_name
                               iv_obj_key    = |{ ls_cls-pan }/{ ls_cls-classification_year }|
                               iv_status     = `Success`
                               is_data       = ls_cls ).
        copy_data_to_ref( EXPORTING is_data = ls_cls CHANGING cr_data = er_entity ).

      WHEN 'VendorBankSet'.
        DATA ls_bnk TYPE zcl_ovl_mix_vendet_mpc=>ts_vendor_bank.
        DATA ls_vbnk TYPE zovl_mix_vbnk.
        io_data_provider->read_entry_data( IMPORTING es_data = ls_bnk ).
        IF ls_bnk-pan IS INITIAL.
          zcl_ovl_mix_util=>raise_error( 'PAN is mandatory' ).
        ENDIF.
        TRANSLATE ls_bnk-pan TO UPPER CASE.

        " M1xchange returns an empty bank entry when nothing is on record
        IF ls_bnk-ifsc_code IS NOT INITIAL OR ls_bnk-account_number IS NOT INITIAL.
          MOVE-CORRESPONDING ls_bnk TO ls_vbnk.
          ls_vbnk-erdat = sy-datum.
          ls_vbnk-erzet = sy-uzeit.
          MODIFY zovl_mix_vbnk FROM @ls_vbnk.
        ENDIF.

        zcl_ovl_mix_util=>log( iv_interface  = zcl_ovl_mix_util=>gc_if-vendet
                               iv_entity_set = iv_entity_set_name
                               iv_obj_key    = |{ ls_bnk-pan }/{ ls_bnk-ifsc_code }|
                               iv_status     = `Success`
                               is_data       = ls_bnk ).
        copy_data_to_ref( EXPORTING is_data = ls_bnk CHANGING cr_data = er_entity ).

      WHEN OTHERS.
        zcl_ovl_mix_util=>raise_error( |Create not supported for { iv_entity_set_name }| ).
    ENDCASE.
  ENDMETHOD.


  METHOD /iwbep/if_mgw_appl_srv_runtime~changeset_begin.
    " Allow many operations in one $batch changeset (mass write-back from CPI)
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
