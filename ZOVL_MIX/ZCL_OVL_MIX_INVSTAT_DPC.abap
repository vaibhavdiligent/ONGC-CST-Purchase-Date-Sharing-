*&---------------------------------------------------------------------*
*& Class  ZCL_OVL_MIX_INVSTAT_DPC     Package ZOVL_MIX
*&---------------------------------------------------------------------*
*& Data Provider - code based (no SEGW)        Service ZOVL_MIX_INVSTAT_SRV
*& M1xchange API : Invoice Status Query (getTransactionDetails, PDF sec.6)
*&
*& Flow:  CPI  GET  InvStatusQuerySet       -> list of open Factoring Units
*&        CPI  POST M1xchange getTransactionDetails (Flag_Search = FU)
*&        CPI  POST $batch InvStatusResultSet - one row per invoice of each
*&             returned FU (FU-level fields repeated on every row).
*&             "No Records Found" (M1_0019): one row with Factor_Name,
*&             blank Invoice_Number, Error_Code/Error_Description.
*&
*& Source  : ZOVL_MIX_FU (FUs created by Invoice Initiation, success = true)
*&           whose last status is not final (PDF sec.8).
*&           With $filter=Factor_Name eq '...' any FU is returned.
*& Target  : ZOVL_MIX_FUST (latest status per FU + invoice),
*&           ZOVL_MIX_FU-LAST_STATUS / LAST_STATUS_CODE,
*&           ZOVL_MIX_LOG (every record).
*&---------------------------------------------------------------------*
CLASS zcl_ovl_mix_invstat_dpc DEFINITION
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
    METHODS get_open_fus
      IMPORTING io_req        TYPE REF TO /iwbep/if_mgw_req_entityset
      RETURNING VALUE(rt_out) TYPE zcl_ovl_mix_invstat_mpc=>tt_status_query.
ENDCLASS.



CLASS zcl_ovl_mix_invstat_dpc IMPLEMENTATION.

  METHOD /iwbep/if_mgw_appl_srv_runtime~get_entityset.
    CASE iv_entity_set_name.
      WHEN 'InvStatusQuerySet'.
        DATA(lt_out) = get_open_fus( io_tech_request_context ).
        zcl_ovl_mix_util=>apply_paging( EXPORTING is_paging = is_paging CHANGING ct_data = lt_out ).
        copy_data_to_ref( EXPORTING is_data = lt_out CHANGING cr_data = er_entityset ).
      WHEN OTHERS.
        zcl_ovl_mix_util=>raise_error( |Read not supported for { iv_entity_set_name }| ).
    ENDCASE.
  ENDMETHOD.


  METHOD get_open_fus.
    DATA lr_fu TYPE RANGE OF zovl_mix_fu-factor_name.

    lr_fu = CORRESPONDING #( zcl_ovl_mix_util=>sel( io_req = io_req iv_property = 'FACTOR_NAME' ) ).
    DATA(lr_lifnr) = zcl_ovl_mix_util=>lifnr_range( io_req = io_req iv_property = 'VENDOR_ID' ).

    SELECT factor_name, lifnr, last_status, last_status_code
      FROM zovl_mix_fu
      WHERE success     =  'true'
        AND factor_name <> @space
        AND factor_name IN @lr_fu
        AND lifnr       IN @lr_lifnr
      INTO TABLE @DATA(lt_fu).
    SORT lt_fu BY factor_name.
    DELETE ADJACENT DUPLICATES FROM lt_fu COMPARING factor_name.

    LOOP AT lt_fu INTO DATA(ls_fu).
      " Finished FUs are not polled again unless asked for explicitly
      IF lr_fu IS INITIAL AND
         zcl_ovl_mix_util=>is_final_status( iv_status = ls_fu-last_status
                                            iv_code   = ls_fu-last_status_code ) = abap_true.
        CONTINUE.
      ENDIF.
      APPEND VALUE #( factor_name = ls_fu-factor_name
                      flag_search = 'FU'
                      vendor_id   = |{ ls_fu-lifnr ALPHA = OUT }|
                      last_status = ls_fu-last_status ) TO rt_out.
    ENDLOOP.
  ENDMETHOD.


  METHOD /iwbep/if_mgw_appl_srv_runtime~create_entity.
    CASE iv_entity_set_name.

      WHEN 'InvStatusResultSet'.
        DATA ls_in   TYPE zcl_ovl_mix_invstat_mpc=>ts_status_result.
        DATA ls_fust TYPE zovl_mix_fust.
        io_data_provider->read_entry_data( IMPORTING es_data = ls_in ).
        IF ls_in-factor_name IS INITIAL.
          zcl_ovl_mix_util=>raise_error( 'Factor_Name is mandatory' ).
        ENDIF.

        IF ls_in-error_code IS INITIAL.
          MOVE-CORRESPONDING ls_in TO ls_fust.
          ls_fust-ernam = sy-uname.
          ls_fust-erdat = sy-datum.
          ls_fust-erzet = sy-uzeit.
          MODIFY zovl_mix_fust FROM @ls_fust.

          " Latest FU status on the initiation record (all invoices of the FU)
          UPDATE zovl_mix_fu
             SET last_status      = @ls_in-status,
                 last_status_code = @ls_in-statuscode
           WHERE factor_name = @ls_in-factor_name.
        ENDIF.

        zcl_ovl_mix_util=>log( iv_interface  = zcl_ovl_mix_util=>gc_if-invstat
                               iv_entity_set = iv_entity_set_name
                               iv_obj_key    = |{ ls_in-factor_name }/{ ls_in-invoice_number }|
                               iv_status     = COND string( WHEN ls_in-error_code IS INITIAL
                                                            THEN ls_in-statuscode ELSE `Failed` )
                               iv_err_code   = ls_in-error_code
                               iv_message    = COND string( WHEN ls_in-error_description IS NOT INITIAL
                                                            THEN ls_in-error_description
                                                            ELSE ls_in-status )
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
