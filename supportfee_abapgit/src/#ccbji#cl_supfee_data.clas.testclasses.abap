"! Unit tests for the Support Fee % lookup and fee rounding (CALC_RATES).
"! CALC_RATES works only on its input tables, so the tests need no database data.
CLASS ltc_calc_rates DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    CONSTANTS:
      c_gl2  TYPE c LENGTH 10 VALUE '0405999999',
      c_copa TYPE c LENGTH 10 VALUE 'COPA',
      c_fi   TYPE c LENGTH 10 VALUE 'FI'.

    DATA mt_rate TYPE /ccbji/cl_supfee_data=>tt_rate.

    METHODS setup.
    METHODS copa_rpp_category   FOR TESTING RAISING cx_static_check.
    METHODS copa_gl_cc          FOR TESTING RAISING cx_static_check.
    METHODS copa_bac_channel    FOR TESTING RAISING cx_static_check.
    METHODS copa_channel_any_source FOR TESTING RAISING cx_static_check.
    METHODS copa_gl             FOR TESTING RAISING cx_static_check.
    METHODS fi_gl_cc_and_fi_gl  FOR TESTING RAISING cx_static_check.
    METHODS no_rate_kept        FOR TESTING RAISING cx_static_check.
    METHODS zero_rate_stops     FOR TESTING RAISING cx_static_check.
    METHODS rounding            FOR TESTING RAISING cx_static_check.
    METHODS negative_rate       FOR TESTING RAISING cx_static_check.

    METHODS row
      IMPORTING iv_id         TYPE csequence
                iv_source     TYPE csequence DEFAULT 'COPA'
                iv_gl         TYPE csequence DEFAULT '0405101222'
                iv_rppcat     TYPE csequence OPTIONAL
                iv_prctr      TYPE csequence OPTIONAL
                iv_bac        TYPE csequence OPTIONAL
                iv_channel    TYPE csequence OPTIONAL
                iv_cost       TYPE /ccbji/rtr_tot DEFAULT 10000
      RETURNING VALUE(rs_row) TYPE /ccbji/cl_supfee_data=>ty_row.

    METHODS rate
      IMPORTING iv_source      TYPE csequence
                iv_gl          TYPE csequence DEFAULT '0405101222'
                iv_bac         TYPE csequence OPTIONAL
                iv_rppcat      TYPE csequence OPTIONAL
                iv_channel     TYPE csequence OPTIONAL
                iv_kostl       TYPE csequence OPTIONAL
                iv_pct         TYPE /ccbji/rtr_inc_percent
      RETURNING VALUE(rs_rate) TYPE /ccbji/cl_supfee_data=>ty_rate.

    METHODS run
      IMPORTING it_detail     TYPE /ccbji/cl_supfee_data=>tt_row
                it_rate       TYPE /ccbji/cl_supfee_data=>tt_rate
      RETURNING VALUE(rt_row) TYPE /ccbji/cl_supfee_data=>tt_row
      RAISING   cx_static_check.

    METHODS check
      IMPORTING it_row  TYPE /ccbji/cl_supfee_data=>tt_row
                iv_id   TYPE csequence
                iv_rule TYPE csequence
                iv_pct  TYPE /ccbji/rtr_inc_percent
                iv_fee  TYPE /ccbji/rtr_tot.
ENDCLASS.


CLASS ltc_calc_rates IMPLEMENTATION.

  METHOD setup.
    " Full cascade for account c_gl: one rate per step
    mt_rate = VALUE #(
      ( rate( iv_source = c_copa iv_rppcat = 'A01' iv_pct = '10.00' ) )
      ( rate( iv_source = c_copa iv_kostl = 'P000000001' iv_pct = '20.00' ) )
      ( rate( iv_source = c_copa iv_bac = 'B000001' iv_channel = '100' iv_pct = '30.00' ) )
      ( rate( iv_source = c_copa iv_channel = '100' iv_pct = '40.00' ) )
      ( rate( iv_source = c_copa iv_pct = '50.00' ) )
      ( rate( iv_source = c_fi iv_kostl = 'P000000001' iv_pct = '7.50' ) )
      ( rate( iv_source = c_fi iv_pct = '2.00' ) ) ).
  ENDMETHOD.

  METHOD row.
    rs_row = VALUE #( fi_docnr   = iv_id
                      source     = iv_source
                      expense_gl = iv_gl
                      rppcat     = iv_rppcat
                      prctr      = iv_prctr
                      bac        = iv_bac
                      channel    = iv_channel
                      line_cnt   = 1 ).
    IF iv_source = c_copa.
      rs_row-copa_cost = iv_cost.
    ELSE.
      rs_row-cost = iv_cost.
    ENDIF.
  ENDMETHOD.

  METHOD rate.
    rs_rate = VALUE #( source        = iv_source
                       racct         = iv_gl
                       bac           = iv_bac
                       rppcat        = iv_rppcat
                       channel       = iv_channel
                       kostl         = iv_kostl
                       incidence_per = iv_pct ).
  ENDMETHOD.

  METHOD run.
    /ccbji/cl_supfee_data=>calc_rates(
      EXPORTING it_detail = it_detail
                it_rate   = it_rate
      IMPORTING et_detail = rt_row ).
    cl_abap_unit_assert=>assert_equals( act = lines( rt_row )
                                        exp = lines( it_detail )
                                        msg = 'Every detail row must be returned exactly once' ).
  ENDMETHOD.

  METHOD check.
    READ TABLE it_row INTO DATA(ls_row) WITH KEY fi_docnr = iv_id.
    cl_abap_unit_assert=>assert_subrc( exp = 0 msg = |Row { iv_id } missing| ).
    cl_abap_unit_assert=>assert_equals( act = ls_row-cal_rule     exp = iv_rule msg = |Rule of row { iv_id }| ).
    cl_abap_unit_assert=>assert_equals( act = ls_row-incident_per exp = iv_pct  msg = |Rate of row { iv_id }| ).
    cl_abap_unit_assert=>assert_equals( act = ls_row-support_fee  exp = iv_fee  msg = |Fee of row { iv_id }| ).
  ENDMETHOD.

  METHOD copa_rpp_category.
    DATA(lt_row) = run( it_detail = VALUE #( ( row( iv_id = '1' iv_rppcat = 'A01' iv_prctr = 'P000000001'
                                                    iv_bac = 'B000001' iv_channel = '100' ) ) )
                        it_rate   = mt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '027' iv_pct = '10.00' iv_fee = 1000 ).
  ENDMETHOD.

  METHOD copa_gl_cc.
    " no RPP category -> step 2 (profit center matched against the cost-center key)
    DATA(lt_row) = run( it_detail = VALUE #( ( row( iv_id = '1' iv_prctr = 'P000000001'
                                                    iv_bac = 'B000001' iv_channel = '100' ) ) )
                        it_rate   = mt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '049' iv_pct = '20.00' iv_fee = 2000 ).
  ENDMETHOD.

  METHOD copa_bac_channel.
    DATA(lt_row) = run( it_detail = VALUE #( ( row( iv_id = '1' iv_bac = 'B000001' iv_channel = '100' ) )
                                             ( row( iv_id = '2' iv_prctr = 'P000000009'
                                                    iv_bac = 'B000001' iv_channel = '100' ) ) )
                        it_rate   = mt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '028' iv_pct = '30.00' iv_fee = 3000 ).
    " profit center without rate falls through to step 3
    check( it_row = lt_row iv_id = '2' iv_rule = '028' iv_pct = '30.00' iv_fee = 3000 ).
  ENDMETHOD.

  METHOD copa_channel_any_source.
    " step 4 ignores the source: a channel rate stored with source FI is used for a COPA row
    DATA(lt_rate) = VALUE /ccbji/cl_supfee_data=>tt_rate(
      ( rate( iv_source = c_fi iv_gl = c_gl2 iv_channel = '200' iv_pct = '40.00' ) )
      ( rate( iv_source = c_copa iv_gl = c_gl2 iv_pct = '50.00' ) ) ).
    DATA(lt_row) = run( it_detail = VALUE #( ( row( iv_id = '1' iv_gl = c_gl2 iv_bac = 'B000001' iv_channel = '200' ) )
                                             ( row( iv_id = '2' iv_gl = c_gl2 iv_bac = 'B000001' ) ) )
                        it_rate   = lt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '029' iv_pct = '40.00' iv_fee = 4000 ).
    " BAC without channel: steps 3 and 4 not possible
    check( it_row = lt_row iv_id = '2' iv_rule = '030' iv_pct = '50.00' iv_fee = 5000 ).
  ENDMETHOD.

  METHOD copa_gl.
    DATA(lt_row) = run( it_detail = VALUE #( ( row( iv_id = '1' ) ) )
                        it_rate   = mt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '030' iv_pct = '50.00' iv_fee = 5000 ).
  ENDMETHOD.

  METHOD fi_gl_cc_and_fi_gl.
    DATA(lt_row) = run( it_detail = VALUE #( ( row( iv_id = '1' iv_source = c_fi iv_prctr = 'P000000001' ) )
                                             ( row( iv_id = '2' iv_source = c_fi iv_prctr = 'P000000002' ) )
                                             " FI rows never use the COPA steps
                                             ( row( iv_id = '3' iv_source = c_fi iv_rppcat = 'A01' iv_channel = '100' ) ) )
                        it_rate   = mt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '048' iv_pct = '7.50' iv_fee = 750 ).
    check( it_row = lt_row iv_id = '2' iv_rule = '026' iv_pct = '2.00' iv_fee = 200 ).
    check( it_row = lt_row iv_id = '3' iv_rule = '026' iv_pct = '2.00' iv_fee = 200 ).
  ENDMETHOD.

  METHOD no_rate_kept.
    DATA(lt_row) = run( it_detail = VALUE #( ( row( iv_id = '1' iv_gl = c_gl2 ) )
                                             ( row( iv_id = '2' iv_gl = c_gl2 iv_source = c_fi ) ) )
                        it_rate   = mt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '' iv_pct = 0 iv_fee = 0 ).
    check( it_row = lt_row iv_id = '2' iv_rule = '' iv_pct = 0 iv_fee = 0 ).
  ENDMETHOD.

  METHOD zero_rate_stops.
    DATA(lt_rate) = VALUE /ccbji/cl_supfee_data=>tt_rate(
      ( rate( iv_source = c_copa iv_gl = c_gl2 iv_rppcat = 'A01' iv_pct = 0 ) )
      ( rate( iv_source = c_copa iv_gl = c_gl2 iv_pct = '50.00' ) ) ).
    DATA(lt_row) = run( it_detail = VALUE #( ( row( iv_id = '1' iv_gl = c_gl2 iv_rppcat = 'A01' ) ) )
                        it_rate   = lt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '027' iv_pct = 0 iv_fee = 0 ).
  ENDMETHOD.

  METHOD rounding.
    " fee = cost x % / 100, half away from zero, per row
    DATA(lt_rate) = VALUE /ccbji/cl_supfee_data=>tt_rate(
      ( rate( iv_source = c_copa iv_gl = c_gl2 iv_rppcat = 'H50' iv_pct = '50.00' ) )
      ( rate( iv_source = c_copa iv_gl = c_gl2 iv_rppcat = 'A49' iv_pct = '49.99' ) )
      ( rate( iv_source = c_copa iv_gl = c_gl2 iv_rppcat = 'S05' iv_pct = '0.05' ) )
      ( rate( iv_source = c_copa iv_gl = c_gl2 iv_rppcat = 'T10' iv_pct = '10.00' ) ) ).
    DATA(lt_row) = run(
      it_detail = VALUE #( ( row( iv_id = '1' iv_gl = c_gl2 iv_rppcat = 'H50' iv_cost = 5 ) )
                           ( row( iv_id = '2' iv_gl = c_gl2 iv_rppcat = 'H50' iv_cost = -5 ) )
                           ( row( iv_id = '3' iv_gl = c_gl2 iv_rppcat = 'H50' iv_cost = 3 ) )
                           ( row( iv_id = '4' iv_gl = c_gl2 iv_rppcat = 'A49' iv_cost = 1 ) )
                           ( row( iv_id = '5' iv_gl = c_gl2 iv_rppcat = 'S05' iv_cost = 10001 ) )
                           ( row( iv_id = '6' iv_gl = c_gl2 iv_rppcat = 'T10' iv_cost = -15 ) )
                           ( row( iv_id = '7' iv_gl = c_gl2 iv_rppcat = 'T10' iv_cost = -14 ) ) )
      it_rate   = lt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '027' iv_pct = '50.00' iv_fee = 3 ).   "  2.5    ->  3
    check( it_row = lt_row iv_id = '2' iv_rule = '027' iv_pct = '50.00' iv_fee = -3 ).  " -2.5    -> -3
    check( it_row = lt_row iv_id = '3' iv_rule = '027' iv_pct = '50.00' iv_fee = 2 ).   "  1.5    ->  2
    check( it_row = lt_row iv_id = '4' iv_rule = '027' iv_pct = '49.99' iv_fee = 0 ).   "  0.4999 ->  0
    check( it_row = lt_row iv_id = '5' iv_rule = '027' iv_pct = '0.05' iv_fee = 5 ).    "  5.0005 ->  5
    check( it_row = lt_row iv_id = '6' iv_rule = '027' iv_pct = '10.00' iv_fee = -2 ).  " -1.5    -> -2
    check( it_row = lt_row iv_id = '7' iv_rule = '027' iv_pct = '10.00' iv_fee = -1 ).  " -1.4    -> -1
  ENDMETHOD.

  METHOD negative_rate.
    DATA(lt_rate) = VALUE /ccbji/cl_supfee_data=>tt_rate(
      ( rate( iv_source = c_copa iv_gl = c_gl2 iv_pct = '-10.00' ) ) ).
    DATA(lt_row) = run( it_detail = VALUE #( ( row( iv_id = '1' iv_gl = c_gl2 iv_cost = 1000 ) ) )
                        it_rate   = lt_rate ).
    check( it_row = lt_row iv_id = '1' iv_rule = '030' iv_pct = '-10.00' iv_fee = -100 ).
  ENDMETHOD.

ENDCLASS.
