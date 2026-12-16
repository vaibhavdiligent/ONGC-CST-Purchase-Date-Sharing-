*&---------------------------------------------------------------------*
*& REPORT  YRVS005_CREDIT_NOTE                                         *
*&                                                                     *
*&---------------------------------------------------------------------*
*&                                                                     *
*&                                                                     *
*&---------------------------------------------------------------------*

REPORT  YRVS005_CREDIT_NOTE                     .

*&--------------------------------------------------------------------*
*&      FORM  YRVS_CREDIT_NOTE_PRINT
*&--------------------------------------------------------------------*
*       TEXT
*---------------------------------------------------------------------*
*      -->ENT_RETCO  TEXT
*      -->ENT_SCREEN TEXT
*---------------------------------------------------------------------*
FORM YRVS_CREDIT_NOTE_PRINT
  USING ENT_RETCO
        ENT_SCREEN.

  TABLES: NAST.

  DATA : W_BILL        LIKE VBRK-VBELN,
         W_FMNAME      TYPE TDSFNAME,
         X_YRVA_REBATE TYPE YRVS_REBATE,
         W_AUBEL       TYPE VBELN_VA,
         W_FKDAT       TYPE FKDAT,
         W_KUNNR       LIKE VBPA-KUNNR,
         W_ADRNR       LIKE KNA1-ADRNR,
         X_ADRC        LIKE ADRC,
         W_NETWR       LIKE VBRK-NETWR,
         W_FKIMG       LIKE VBRP-FKIMG,
         W_FKIMG_IT    LIKE VBRP-FKIMG,
         W_BEZEI       TYPE BEZEI,
         W_TEXT        TYPE CHAR200,
         W_BSTKD       LIKE VBKD-BSTKD,
         W_FROM_DATE   TYPE D,
         W_TO_DATE     TYPE D,
         W_VKBUR       TYPE VKBUR.


  W_BILL = NAST-OBJKY(10) .
  IF NOT W_BILL IS INITIAL.

*GETTING SALES ORDER CORRESPONDING BILL
*Begin of changes by of VIPUL on 20241030  for ATC
* GST credit note Phase 1 (plant split, 16.12.2026): a credit note of a
* customer who opted for the GST credit note has one item per plant -
* the quantity is the SUM of all items (before: first item only).
* Sales order and sales office are the same on every item.
CLEAR W_FKIMG.
SELECT AUBEL FKIMG VKBUR INTO (W_AUBEL,W_FKIMG_IT,W_VKBUR) FROM VBRP
WHERE vbeln = w_bill ORDER BY PRIMARY KEY .
  W_FKIMG = W_FKIMG + W_FKIMG_IT.
ENDSELECT.
* *End of changes by of VIPUL on 20241030  for ATC

*NET VALUE AND BILL DATE
    SELECT SINGLE NETWR FKDAT INTO (W_NETWR,W_FKDAT) FROM VBRK
                      WHERE VBELN = W_BILL.

*Begin of changes by of VIPUL on 20241030  for ATC
SELECT BSTKD BSTDK BSTDK_E INTO (W_BSTKD,W_FROM_DATE,W_TO_DATE) FROM VBKD
UP TO 1 ROWS
WHERE vbeln = w_aubel ORDER BY PRIMARY KEY .
ENDSELECT.
* *End of changes by of VIPUL on 20241030  for ATC

*FROM TABLE YRVA_REBATE
*Begin of changes by of VIPUL on 20241030  for ATC
SELECT * INTO CORRESPONDING FIELDS OF X_YRVA_REBATE FROM YRVA_REBATE
UP TO 1 ROWS
WHERE vbeln = w_aubel ORDER BY PRIMARY KEY .
ENDSELECT.
* *End of changes by of VIPUL on 20241030  for ATC
    IF SY-SUBRC NE 0 .
      X_YRVA_REBATE-YY_PER_START = W_FROM_DATE .
      X_YRVA_REBATE-YY_PER_END = W_TO_DATE .
      X_YRVA_REBATE-VKBUR = W_VKBUR .
    ENDIF.
* SOC BY SHIVANI/PRIYANKA FOR CHARM: 4000004072 ON 31/08/2021 FOR SD:RESIDUE QUANTITY TCODE FOR CIS
    DATA: LWA_VBKD    TYPE VBKD,
          LV_DATE     TYPE VBKD-FKDAT,
          LV_YEAR(4)  TYPE C,
          LV_MONTH(3) TYPE C.

    CONSTANTS: LC_01(2) TYPE C VALUE '01',
               LC_02(2) TYPE C VALUE '02',
               LC_03(2) TYPE C VALUE '03',
               LC_04(2) TYPE C VALUE '04',
               LC_05(2) TYPE C VALUE '05',
               LC_06(2) TYPE C VALUE '06',
               LC_07(2) TYPE C VALUE '07',
               LC_08(2) TYPE C VALUE '08',
               LC_09(2) TYPE C VALUE '09',
               LC_10(2) TYPE C VALUE '10',
               LC_11(2) TYPE C VALUE '11',
               LC_12(2) TYPE C VALUE '12',
               lc_jan(3) TYPE c VALUE 'Jan',
               lc_feb(3) TYPE c VALUE 'Feb',
               lc_mar(3) TYPE c VALUE 'Mar',
               lc_apr(3) TYPE c VALUE 'Apr',
               lc_may(3) TYPE c VALUE 'May',
               lc_jun(3) TYPE c VALUE 'Jun',
               lc_jul(3) TYPE c VALUE 'Jul',
               lc_aug(3) TYPE c VALUE 'Aug',
               lc_sep(3) TYPE c VALUE 'Sep',
               lc_oct(3) TYPE c VALUE 'Oct',
               lc_nov(3) TYPE c VALUE 'Nov',
               lc_dec(3) TYPE c VALUE 'Dec'.

*Begin of changes by of VIPUL on 20241030  for ATC
SELECT *
INTO lwa_vbkd
FROM vbkd
UP TO 1 ROWS
WHERE vbeln = w_aubel ORDER BY PRIMARY KEY .
ENDSELECT.
* *End of changes by of VIPUL on 20241030  for ATC
    IF SY-SUBRC = 0.
      IF lwa_vbkd-bstkd CA 'Month Resd. Disc.'.   "'2021 Discount'.
        LV_DATE  = LWA_VBKD-FKDAT.
*        LV_YEAR  = LV_DATE+0(4).
*        IF LV_DATE+4(2) = LC_01.
*          LV_MONTH = LC_JAN.
*        ELSEIF LV_DATE+4(2) = LC_02.
*          LV_MONTH = LC_FEB.
*        ELSEIF LV_DATE+4(2) = LC_03.
*          LV_MONTH = LC_MAR.
*        ELSEIF LV_DATE+4(2) = LC_04.
*          LV_MONTH = LC_APR.
*        ELSEIF LV_DATE+4(2) = LC_05.
*          LV_MONTH = LC_MAY.
*        ELSEIF LV_DATE+4(2) = LC_06.
*          LV_MONTH = LC_JUN.
*        ELSEIF LV_DATE+4(2) = LC_07.
*          LV_MONTH = LC_JUL.
*        ELSEIF LV_DATE+4(2) = LC_08.
*          LV_MONTH = LC_AUG.
*        ELSEIF LV_DATE+4(2) = LC_09.
*          LV_MONTH = LC_SEP.
*        ELSEIF LV_DATE+4(2) = LC_10.
*          LV_MONTH = LC_OCT.
*        ELSEIF LV_DATE+4(2) = LC_11.
*          LV_MONTH = LC_NOV.
*        ELSEIF LV_DATE+4(2) = LC_12.
*          LV_MONTH = LC_DEC.
*        ENDIF.
*
*        CONCATENATE LV_YEAR LV_MONTH INTO LV_DATE SEPARATED BY SPACE.
*        x_yrva_rebate-yy_per_end = lwa_vbkd-fkdat.

*        CLEAR: x_yrva_rebate-yy_per_start, lv_date, lv_month, lv_year, lwa_vbkd.
****SOC by Vaishnavi  for charm: 4000009111.
        CLEAR: lv_date, lv_month, lv_year, lwa_vbkd.
****EOC by Vaishnavi  for charm: 4000009111.
      ENDIF.
    ENDIF.
* EOC BY SHIVANI/PRIYANKA FOR CHARM: 4000004072 ON 31/08/2021 FOR SD:RESIDUE QUANTITY TCODE FOR CIS

*SALES OFFICE DESCRIPTION
    SELECT SINGLE BEZEI INTO W_BEZEI FROM TVKBT
                      WHERE SPRAS = 'EN' AND
                            VKBUR = X_YRVA_REBATE-VKBUR.

*Begin of changes by of VIPUL on 20241030  for ATC
SELECT KUNNR INTO W_KUNNR FROM VBPA
UP TO 1 ROWS
WHERE vbeln = w_aubel AND
parvw = 'WE' ORDER BY PRIMARY KEY .
ENDSELECT.
* *End of changes by of VIPUL on 20241030  for ATC
    IF NOT W_KUNNR IS INITIAL.

*SOLD-TO-PARTY ADDRESS
      SELECT SINGLE ADRNR INTO W_ADRNR FROM KNA1 WHERE KUNNR = W_KUNNR.
*Begin of changes by of VIPUL on 20241030  for ATC
SELECT * INTO X_ADRC
FROM adrc
UP TO 1 ROWS
WHERE addrnumber = w_adrnr ORDER BY PRIMARY KEY .
ENDSELECT.
* *End of changes by of VIPUL on 20241030  for ATC
    ENDIF.
  ENDIF.

*Condition Type Texts
  IF x_yrva_rebate-reb_cond = 'ZMQD'.
    w_text = 'Monthly Quantity Discount - HDPE'(001).
  ELSEIF x_yrva_rebate-reb_cond = 'ZTQD'.
    w_text = 'Trader Monthly Quantity Discount - HDPE'(002).
  ELSEIF x_yrva_rebate-reb_cond = 'ZTLD'.
    w_text = 'Trader Monthly Quantity Discount - LLDPE'(003).
  ELSEIF x_yrva_rebate-reb_cond = 'ZAQD'.
    w_text = 'Additional Monthly Quantity Discount for Raffia Grades'(004).
  ELSEIF x_yrva_rebate-reb_cond = 'ZSQD'.
    w_text = 'Special Monthly Quantity Discount for Sheath'(005).
  ELSEIF x_yrva_rebate-reb_cond = 'ZPQD'.
    w_text = 'Special Monthly Quantity Discount for Pipe'(006).
  ELSEIF x_yrva_rebate-reb_cond = 'ZIQD'.
    w_text = 'Special Monthly Quantity Discount for IM_Low'(007).
  ELSEIF x_yrva_rebate-reb_cond = 'ZEQD'.
    w_text = 'Trade Discount for E52U Grade'(008).
  ELSEIF x_yrva_rebate-reb_cond = 'ZBQD'.
    w_text = 'Special Mnthly Qty Disc for BM Customers Raffia Grades'(009).
  ELSEIF x_yrva_rebate-reb_cond = 'ZQTR'.
    w_text = 'Quarterly Quantity Discount for Raffia Grades'(010).
  ELSEIF x_yrva_rebate-reb_cond = 'ZLQD'.
    w_text = 'Monthly Quantity Discount - LLDPE'(011).
  ELSEIF x_yrva_rebate-reb_cond = 'ZHHD'.
    w_text = 'Monthly Quantity Discount - HDPE'(001).
  ELSEIF x_yrva_rebate-reb_cond = 'ZHLD'.
    w_text = 'Monthly Quantity Discount - LLDPE'(011).
  ELSEIF x_yrva_rebate-reb_cond = 'ZPRT'.
    w_text = 'Price Protection'(012).
**************    BOC by Priya for call id ***************
  ELSEIF x_yrva_rebate-reb_cond = 'ZRQD'.
    w_text = 'SMQD RM'(013).
  ELSEIF x_yrva_rebate-reb_cond = 'ZCQD'.
    w_text = 'STD Raffia/MF Prime'(014).
  ELSEIF x_yrva_rebate-reb_cond = 'ZAD3'.
    w_text = 'STD Raffia/MF OG'(015).
  ELSEIF x_yrva_rebate-reb_cond = 'ZPP3'.
    w_text = 'KNP E20AN PP Disc'(016).
  ELSEIF x_yrva_rebate-reb_cond = 'ZPP5'.
    w_text = 'KNP E45 PP Disc'(017).
  ELSEIF x_yrva_rebate-reb_cond = 'ZP11'.
    w_text = 'MQD-HD-AU'(018).
  ELSEIF x_yrva_rebate-reb_cond = 'ZPP1'.
    w_text = 'TD HM BM'(019).
**************************************************************
  ENDIF.

  CALL FUNCTION 'SSF_FUNCTION_MODULE_NAME'
    EXPORTING
      FORMNAME           = 'YRV_CREDIT_NOTE'
*     VARIANT            = ' '
*     DIRECT_CALL        = ' '
    IMPORTING
      FM_NAME            = W_FMNAME
    EXCEPTIONS
      NO_FORM            = 1
      NO_FUNCTION_MODULE = 2
      OTHERS             = 3.
  IF SY-SUBRC <> 0.
    MESSAGE ID SY-MSGID TYPE SY-MSGTY NUMBER SY-MSGNO
            WITH SY-MSGV1 SY-MSGV2 SY-MSGV3 SY-MSGV4.
  ENDIF.

  CALL FUNCTION W_FMNAME
    EXPORTING
*     ARCHIVE_INDEX    =
*     ARCHIVE_INDEX_TAB          =
*     ARCHIVE_PARAMETERS         =
*     CONTROL_PARAMETERS         =
*     MAIL_APPL_OBJ    =
*     MAIL_RECIPIENT   =
*     MAIL_SENDER      =
*     OUTPUT_OPTIONS   =
*     USER_SETTINGS    = 'X'
      X_YRVA_REBATE    = X_YRVA_REBATE
      W_VBELN          = W_BILL
      W_FKDAT          = W_FKDAT
      X_ADRC           = X_ADRC
      W_NETWR          = W_NETWR
      W_FKIMG          = W_FKIMG
      W_BEZEI          = W_BEZEI
      W_TEXT           = W_TEXT
      W_BSTKD          = W_BSTKD
* IMPORTING
*     DOCUMENT_OUTPUT_INFO       =
*     JOB_OUTPUT_INFO  =
*     JOB_OUTPUT_OPTIONS         =
    EXCEPTIONS
      FORMATTING_ERROR = 1
      INTERNAL_ERROR   = 2
      SEND_ERROR       = 3
      USER_CANCELED    = 4
      OTHERS           = 5.
  IF SY-SUBRC <> 0.
    MESSAGE ID SY-MSGID TYPE SY-MSGTY NUMBER SY-MSGNO
            WITH SY-MSGV1 SY-MSGV2 SY-MSGV3 SY-MSGV4.
  ENDIF.

ENDFORM.                    "YRVS_CREDIT_NOTE_PRINT
