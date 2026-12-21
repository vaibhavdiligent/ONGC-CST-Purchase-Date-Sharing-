*----------------------------------------------------------------------*
* Include          : /CCBJI/RUFIGLI_SUPPFEE_TOP                            *
* Description      : Types, global data and constants                  *
* RICEF ID         : GAP-1000002273                                    *
*----------------------------------------------------------------------*

* Reference fields for the select-options
DATA: gv_blart   TYPE blart,
      gv_racct   TYPE racct,
      gv_kostl   TYPE kostl,
      gv_channel TYPE /ccej/mdm_rppchnl,
      gv_rppcat  TYPE /ccej/mdm_rppcat,
      gv_bac     TYPE /ccej/mdm_botacct.

CONSTANTS:
  " TVARVC: document types in scope (selection option)
  gc_tv_doc_type TYPE rvari_vnam VALUE '/CCBJI/RTR_DOC_TYPE',
  " TVARVC: document types with profit center = cost center (BW record types 4-9)
  gc_tv_cc_blart TYPE rvari_vnam VALUE '/CCBJI/RTR_CC_BLART',
  gc_tv_select   TYPE rsscr_kind VALUE 'S',
  " Fallback when /CCBJI/RTR_CC_BLART is not maintained (TSD 8)
  gc_cc_blart_default TYPE string VALUE 'GA GB GC GD GP GR GS GH',
  gc_source_copa TYPE c LENGTH 10 VALUE 'COPA',
  gc_auth_object TYPE xuobject VALUE 'F_BKPF_BUK',
  gc_actvt_disp  TYPE activ_auth VALUE '03',
  gc_period_max  TYPE poper VALUE '012',
  gc_channel_dom TYPE domname VALUE '/CCEJ/MDM_RPPCHNL',
  gc_ktopl_def   TYPE ktopl VALUE 'JP00',
  gc_kokrs_def   TYPE kokrs VALUE 'JP00',
  gc_curr_jpy    TYPE waers VALUE 'JPY',
  gc_row_num     TYPE c LENGTH 6 VALUE '1',
  gc_tcode_fb03  TYPE sytcode VALUE 'FB03'.
