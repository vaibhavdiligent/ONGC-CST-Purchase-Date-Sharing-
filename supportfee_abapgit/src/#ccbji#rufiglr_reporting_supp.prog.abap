*----------------------------------------------------------------------*
* Program Name     : /CCBJI/RUFIGLR_REPORTING_SUPP                     *
* Program Title    : Accounts PL support fee calculation - reports     *
* Program Type     : Executable program                                *
* Description      : Support fee calculation on the universal journal  *
*                    (ACDOCA) in S/4HANA. Replaces BW program          *
*                    ZBW_RUFIGLR_REPORTING_SUPP (reporting part).       *
*                    Modes: Summary, Detail, Monthly, JC audit.        *
*                    Calculation runs in HANA (/CCBJI/CL_SUPFEE_DATA). *
* Run Frequency    : Month end activity                                *
* Transaction      : /CCBJI/RURGL_REPSUPP                              *
* RICEF ID         : GAP-1000002273                                    *
* Design           : TSD_CCBJI_SupportFee_S4HANA.md v1.6               *
*----------------------------------------------------------------------*
*         =========== MODIFICATION LOG ===========                     *
*----------------------------------------------------------------------*
* Date       Author                 Description                        *
* 2026-12-21 Diligent Consulting    Initial version (Lift: reporting)  *
*----------------------------------------------------------------------*
REPORT /ccbji/rufiglr_reporting_supp MESSAGE-ID /ccbji/mc_supfee.

INCLUDE /ccbji/rufigli_rep_top.   " Types, data, constants
INCLUDE /ccbji/rufigli_rep_sel.   " Selection screen
INCLUDE /ccbji/rufigli_rep_form.  " Local classes

*----------------------------------------------------------------------*
AT SELECTION-SCREEN.
*----------------------------------------------------------------------*
  lcl_app=>validate( ).

*----------------------------------------------------------------------*
AT SELECTION-SCREEN ON VALUE-REQUEST FOR s_blart-low.
*----------------------------------------------------------------------*
  lcl_app=>f4_blart( ).

*----------------------------------------------------------------------*
START-OF-SELECTION.
*----------------------------------------------------------------------*
  NEW lcl_app( )->run( ).
