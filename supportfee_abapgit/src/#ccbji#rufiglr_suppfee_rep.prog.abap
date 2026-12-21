*----------------------------------------------------------------------*
* Program Name     : /CCBJI/RUFIGLR_SUPPFEE_REP                     *
* Program Title    : Accounts PL support fee calculation - reports     *
* Program Type     : Executable program                                *
* Description      : Support fee calculation on the universal journal  *
*                    (ACDOCA) in S/4HANA. Replaces BW program          *
*                    ZBW_RUFIGLR_REPORTING_SUPP (reporting part).       *
*                    Modes: Summary, Detail, Monthly, JC audit.        *
*                    Calculation runs in HANA (/CCBJI/CL_SUPFEE_DATA). *
* Run Frequency    : Month end activity                                *
* Transaction      : /CCBJI/SUPPFEE_REP                              *
* RICEF ID         : GAP-1000002273                                    *
* Design           : TSD_CCBJI_SupportFee_S4HANA.md v1.6               *
*----------------------------------------------------------------------*
*         =========== MODIFICATION LOG ===========                     *
*----------------------------------------------------------------------*
* Date       Author                 Description                        *
* 2026-12-21 Diligent Consulting    Initial version (Lift: reporting)  *
*----------------------------------------------------------------------*
REPORT /ccbji/rufiglr_suppfee_rep MESSAGE-ID /ccbji/mc_supfee.

INCLUDE /ccbji/rufigli_suppfee_top.   " Types, data, constants
INCLUDE /ccbji/rufigli_suppfee_sel.   " Selection screen
INCLUDE /ccbji/rufigli_suppfee_form.  " Local classes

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
