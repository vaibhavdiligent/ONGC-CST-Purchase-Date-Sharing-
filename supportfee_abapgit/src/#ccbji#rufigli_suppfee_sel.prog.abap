*----------------------------------------------------------------------*
* Include          : /CCBJI/RUFIGLI_SUPPFEE_SEL                            *
* Description      : Selection screen                                  *
* RICEF ID         : GAP-1000002273                                    *
*----------------------------------------------------------------------*

SELECTION-SCREEN BEGIN OF BLOCK b1 WITH FRAME.
PARAMETERS: p_ryear TYPE gjahr OBLIGATORY DEFAULT sy-datlo+0(4), " Fiscal year
            p_poper TYPE poper OBLIGATORY DEFAULT sy-datlo+4(2), " Period
            p_bukrs TYPE bukrs OBLIGATORY.                       " Company code
SELECT-OPTIONS: s_blart  FOR gv_blart NO INTERVALS,   " Document type
                s_racct  FOR gv_racct,                " G/L account
                s_kostl  FOR gv_kostl,                " Cost center
                s_channl FOR gv_channel,              " RPP channel
                s_rppcat FOR gv_rppcat,               " RPP category
                s_bac    FOR gv_bac.                  " Bottler account
SELECTION-SCREEN END OF BLOCK b1.

SELECTION-SCREEN BEGIN OF BLOCK b2 WITH FRAME TITLE TEXT-001.
PARAMETERS: rb_summ RADIOBUTTON GROUP sel DEFAULT 'X', " Summary
            rb_det  RADIOBUTTON GROUP sel,             " Detail
            rb_mon  RADIOBUTTON GROUP sel,             " Monthly report
            rb_aud  RADIOBUTTON GROUP sel.             " JC audit report
SELECTION-SCREEN END OF BLOCK b2.

SELECTION-SCREEN BEGIN OF BLOCK b3 WITH FRAME TITLE TEXT-t01.
PARAMETERS: p_maxrec TYPE i DEFAULT 20000,             " Maximum records (Detail)
            p_log    AS CHECKBOX DEFAULT 'X'.          " Show run log
SELECTION-SCREEN END OF BLOCK b3.
