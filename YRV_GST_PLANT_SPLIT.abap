*&---------------------------------------------------------------------*
*& Include  YRV_GST_PLANT_SPLIT
*&---------------------------------------------------------------------*
*& GST credit note (Phase 1B) - plant split of the rebate order (ZP09).
*&
*& For a customer who opted for the GST credit note (KNA1-KATR10 = 'X',
*& set by YRVR_GST_CONSENT) the approved discount of one YCIS_APPRVL line
*& is split over the plants that supplied the customer in the period:
*&
*&   plant qty  = invoice qty - returns, per VBRP-WERKS (invoice prevails
*&                over S922 - GAIL 15.12.2026), billing types from the
*&                SM30 table YRVA_GST_BILTYP (sign + / -), cancelled
*&                invoices (VBRK-FKSTO) left out, same grades (KONDM) as
*&                the discounted grades of YCIS_APPRVL_GRD;
*&   share qty  = ELIG_QTY   x plant qty / total plant qty
*&   amount     = REBATE_VAL x plant qty / total plant qty
*&   rounding   : the remainder goes to the plant with the largest qty,
*&                so the totals equal the approved figures exactly.
*&
*& One ZP09 item per plant (item plant = supplying plant). No invoice
*& found / not opted -> no split (one item, as today).
*& After the order is created the split is stored in YRVA_GST_PLSPLIT
*& together with the item net values SAP calculated (check of ZCMU).
*&
*& ZCMU on a multi-item order (GC_GST_CND_MODE):
*&   'I' = item ZCMU per plant (BAPIITEMIN COND_TYPE / COND_VALUE, filled
*&         with ASSIGN COMPONENT so the include activates either way).
*&         Delivered value: each item carries its own amount, nothing is
*&         left to SAP's distribution of a header condition.
*&   'H' = header ZCMU as today (CD_TYPE1/CD_VALUE1). ZCMU is a fixed
*&         amount - unless it is a group condition SAP copies the full
*&         amount to EVERY item, so use 'H' only after the QAR test.
*& Safety net in both modes: FORM gst_order_check (called at L6 before
*& billing) refuses to post when the order value of a split order is not
*& the approved discount.
*&
*& Before the order is created every split plant is checked (FORM
*& gst_plant_check): the rebate material must exist in the plant (MARC,
*& not flagged for deletion), the plant must be allowed for the order's
*& sales organisation / distribution channel (TVKWZ) and it must have a
*& business place (T001W-J_1BBRANCH). If not, no order is created and
*& the line stays at L3 with a clear message.
*&
*& L6 (YCIS_DISBURSE): billing ZP09 -> G2 splits by business place
*& (VBRK-BUPLA, one GSTIN per document), so one split order can give
*& several credit notes. Each G2 number is stored on its plant rows in
*& YRVA_GST_PLSPLIT-CN_DOC (FORM gst_cn_save) and read back by
*& FORM gst_cn_read.
*&
*& One rebate order per distribution channel (GAIL 21.12.2026: C&F
*& plants are allowed only for channel 20, the rebate order is on
*& channel 10). Each plant gets a channel in FORM gst_plant_split: the
*& channel of the approval line if the plant is allowed for it (TVKWZ),
*& else the channel of the plant's invoices. L3 creates one ZP09 per
*& channel. The order of the approval's channel (or, if there is none,
*& the last one) is the MAIN order and is the one stored on YCIS_APPRVL;
*& the others carry it in YRVA_GST_PLSPLIT-MAIN_VBELN. A row with a
*& blank MAIN_VBELN belongs to a run that did not finish - the next
*& Execute takes that order instead of creating a second one. L6 bills
*& all orders of the line together (FORM gst_orders_get).
*&
*& Used by YCIS_EXECUTE (L3, FORM create_order) and YCIS_DISBURSE (L6).
*& Needs tables
*& YRVA_GST_BILTYP and YRVA_GST_PLSPLIT (GAIL_GST_CN_PHASE1_TECHNICAL_
*& DESIGN.md, section 1B).
*&---------------------------------------------------------------------*

CONSTANTS:
* 'I' item ZCMU per plant (delivered) / 'H' header ZCMU distributed by SAP
  gc_gst_cnd_mode TYPE c LENGTH 1 VALUE 'I',
  gc_gst_opted    TYPE c LENGTH 1 VALUE 'X',
  gc_gst_vkorg    TYPE vkorg      VALUE '5000'.

TYPES: BEGIN OF ty_gst_split,
         werks      TYPE werks_d,
         inv_qty    TYPE p LENGTH 13 DECIMALS 3,   " invoices (TO)
         ret_qty    TYPE p LENGTH 13 DECIMALS 3,   " returns  (TO)
         net_qty    TYPE p LENGTH 13 DECIMALS 3,   " invoices - returns
         share_qty  TYPE p LENGTH 13 DECIMALS 3,   " part of ELIG_QTY
         amount     TYPE p LENGTH 15 DECIMALS 2,   " part of REBATE_VAL
         target_qty TYPE p LENGTH 15 DECIMALS 3,   " part of TARGET_QTY
         cd_value   TYPE p LENGTH 15 DECIMALS 3,   " part of CD_VALUE
         posnr      TYPE posnr_va,
         vtweg      TYPE vtweg,                    " channel of the order
       END OF ty_gst_split.
TYPES: BEGIN OF ty_gst_order,
         vtweg TYPE vtweg,
         vbeln TYPE vbeln_va,
       END OF ty_gst_order.
TYPES: ty_t_gst_split TYPE STANDARD TABLE OF ty_gst_split WITH DEFAULT KEY,
       ty_t_gst_items TYPE STANDARD TABLE OF bapiitemin WITH DEFAULT KEY,
       ty_t_gst_cndoc TYPE STANDARD TABLE OF vbeln_vf WITH DEFAULT KEY,
       ty_t_gst_order TYPE STANDARD TABLE OF ty_gst_order WITH DEFAULT KEY,
       ty_t_gst_vbeln TYPE STANDARD TABLE OF vbeln_va WITH DEFAULT KEY,
       ty_t_gst_vtweg TYPE STANDARD TABLE OF vtweg WITH DEFAULT KEY.

* Note for the Remarks of the YCIS_APPRVL line (set per order)
DATA gv_gst_note TYPE string.

*&---------------------------------------------------------------------*
*&      Form  gst_plant_split
*&---------------------------------------------------------------------*
*  Returns the plant lines for one approved line, or an empty table
*  (= no split: customer not opted, no invoice, only one line wanted).
*----------------------------------------------------------------------*
FORM gst_plant_split USING    ps_appr  TYPE ycis_apprvl
                     CHANGING pt_split TYPE ty_t_gst_split
                              pv_note  TYPE string.
  TYPES: BEGIN OF lty_bt,
           fkart TYPE fkart,
           vtweg TYPE vtweg,
           sign  TYPE c LENGTH 1,
         END OF lty_bt.
  DATA: lt_bt     TYPE STANDARD TABLE OF lty_bt,
        ls_bt     TYPE lty_bt,
        lr_fkart  TYPE RANGE OF fkart,
        ls_fkart  LIKE LINE OF lr_fkart,
        lr_kondm  TYPE RANGE OF kondm,
        ls_kondm  LIKE LINE OF lr_kondm,
        lt_kondm  TYPE STANDARD TABLE OF kondm,
        lv_kondm  TYPE kondm,
        lv_katr10 TYPE kna1-katr10,
        lv_lift   TYPE p LENGTH 13 DECIMALS 3,
        lv_qty    TYPE p LENGTH 13 DECIMALS 3,
        lv_totq   TYPE p LENGTH 13 DECIMALS 3,
        lv_qdiff  TYPE p LENGTH 13 DECIMALS 3,
        lv_sumq   TYPE p LENGTH 13 DECIMALS 3,
        lv_suma   TYPE p LENGTH 15 DECIMALS 2,
        lv_sumt   TYPE p LENGTH 15 DECIMALS 3,
        lv_sumc   TYPE p LENGTH 15 DECIMALS 3,
        lv_big    TYPE sy-tabix,
        lv_bigq   TYPE p LENGTH 13 DECIMALS 3,
        ls_split  TYPE ty_gst_split,
        lv_cnt    TYPE i,
        lv_pos    TYPE i,
        lv_nchan  TYPE i,
        lv_werks  TYPE werks_d,
        lv_vtweg  TYPE vtweg.
  TYPES: BEGIN OF lty_wv,
           werks TYPE werks_d,
           vtweg TYPE vtweg,
           qty   TYPE p LENGTH 13 DECIMALS 3,
         END OF lty_wv.
  DATA: lt_wv TYPE STANDARD TABLE OF lty_wv,
        ls_wv TYPE lty_wv.
  FIELD-SYMBOLS <ls_split> TYPE ty_gst_split.

  CLEAR: pt_split, pv_note.

* 1. Only customers who opted for the GST credit note
  SELECT SINGLE katr10 FROM kna1 WHERE kunnr = @ps_appr-kunnr
    INTO @lv_katr10.
  IF lv_katr10 <> gc_gst_opted.
    RETURN.
  ENDIF.
  IF ps_appr-elig_qty <= 0 OR ps_appr-rebate_val IS INITIAL.
    RETURN.
  ENDIF.

* 2. Billing types that count (SM30 YRVA_GST_BILTYP)
  SELECT fkart, vtweg, sign FROM yrva_gst_biltyp
    WHERE active = 'X'
    INTO TABLE @lt_bt.
  IF lt_bt IS INITIAL.
    pv_note = 'Plant split: no billing type in YRVA_GST_BILTYP - one item'.
    RETURN.
  ENDIF.
  ls_fkart-sign = 'I'. ls_fkart-option = 'EQ'.
  LOOP AT lt_bt INTO ls_bt.
    ls_fkart-low = ls_bt-fkart.
    COLLECT ls_fkart INTO lr_fkart.
  ENDLOOP.

* 3. Grades: the discounted grades staged at L1 (YCIS_APPRVL_GRD);
*    if none were staged, all CIS grades (YRVA_GRADE_CISD)
  SELECT kondm FROM ycis_apprvl_grd
    WHERE qais_no     = @ps_appr-qais_no
      AND scheme_type = @ps_appr-scheme_type
      AND period_from = @ps_appr-period_from
      AND period_to   = @ps_appr-period_to
      AND kunnr       = @ps_appr-kunnr
      AND kvgr2       = @ps_appr-kvgr2
      AND rebate_val  <> 0
    INTO TABLE @lt_kondm.
  IF lt_kondm IS INITIAL.
    SELECT yy_grade FROM yrva_grade_cisd INTO TABLE @lt_kondm.
  ENDIF.
  SORT lt_kondm.
  DELETE ADJACENT DUPLICATES FROM lt_kondm.
  ls_kondm-sign = 'I'. ls_kondm-option = 'EQ'.
  LOOP AT lt_kondm INTO lv_kondm.
    ls_kondm-low = lv_kondm.
    APPEND ls_kondm TO lr_kondm.
  ENDLOOP.

* 4. Invoice / return items of the customer in the period
  SELECT k~vbeln, k~fkart, k~vtweg, p~werks, p~fkimg, p~vrkme, p~kondm
    FROM vbrk AS k
    INNER JOIN vbrp AS p ON p~vbeln = k~vbeln
    WHERE k~kunag = @ps_appr-kunnr
      AND k~vkorg = @gc_gst_vkorg
      AND k~fkdat BETWEEN @ps_appr-period_from AND @ps_appr-period_to
      AND k~fkart IN @lr_fkart
      AND k~fksto = @space
      AND k~draft = @space
      AND p~kondm IN @lr_kondm
    INTO TABLE @DATA(lt_item).

  LOOP AT lt_item INTO DATA(ls_item).
    READ TABLE lt_bt INTO ls_bt
      WITH KEY fkart = ls_item-fkart vtweg = ls_item-vtweg.
    IF sy-subrc <> 0.
      CONTINUE.                      " billing type not for this channel
    ENDIF.
*   quantity in TO (the PC invoices are billed in TO; KG converted)
    CASE ls_item-vrkme.
      WHEN 'TO'.
        lv_qty = ls_item-fkimg.
      WHEN 'KG'.
        lv_qty = ls_item-fkimg / 1000.
      WHEN OTHERS.
        pv_note = |Plant split: unit { ls_item-vrkme } on invoice | &&
                  |{ ls_item-vbeln } - one item|.
        CLEAR pt_split.
        RETURN.
    ENDCASE.
    CLEAR ls_split.
    ls_split-werks = ls_item-werks.
    IF ls_bt-sign = '-'.
      ls_split-ret_qty = lv_qty.
      ls_split-net_qty = - lv_qty.
    ELSE.
      ls_split-inv_qty = lv_qty.
      ls_split-net_qty = lv_qty.
*     channel on which the plant sold (for the channel of its order)
      CLEAR ls_wv.
      ls_wv-werks = ls_item-werks.
      ls_wv-vtweg = ls_item-vtweg.
      ls_wv-qty   = lv_qty.
      COLLECT ls_wv INTO lt_wv.
    ENDIF.
    COLLECT ls_split INTO pt_split.
  ENDLOOP.

* plants with nothing left after returns take no share
  DELETE pt_split WHERE net_qty <= 0.
  CLEAR lv_totq.
  LOOP AT pt_split INTO ls_split.
    lv_totq = lv_totq + ls_split-net_qty.
  ENDLOOP.
  IF lv_totq <= 0.
    CLEAR pt_split.
    pv_note = 'Plant split: no invoice found in the period - one item'.
    RETURN.
  ENDIF.

* 5. Shares; the remainder goes to the plant with the largest quantity
  SORT pt_split BY werks.
  CLEAR: lv_sumq, lv_suma, lv_sumt, lv_sumc, lv_big, lv_bigq.
  LOOP AT pt_split ASSIGNING <ls_split>.
    <ls_split>-share_qty  = ps_appr-elig_qty   * <ls_split>-net_qty / lv_totq.
    <ls_split>-amount     = ps_appr-rebate_val * <ls_split>-net_qty / lv_totq.
    <ls_split>-target_qty = ps_appr-target_qty * <ls_split>-net_qty / lv_totq.
    <ls_split>-cd_value   = ps_appr-cd_value   * <ls_split>-net_qty / lv_totq.
    lv_sumq = lv_sumq + <ls_split>-share_qty.
    lv_suma = lv_suma + <ls_split>-amount.
    lv_sumt = lv_sumt + <ls_split>-target_qty.
    lv_sumc = lv_sumc + <ls_split>-cd_value.
    IF <ls_split>-net_qty > lv_bigq.
      lv_bigq = <ls_split>-net_qty.
      lv_big  = sy-tabix.
    ENDIF.
  ENDLOOP.
  READ TABLE pt_split ASSIGNING <ls_split> INDEX lv_big.
  IF sy-subrc = 0.
    <ls_split>-share_qty  = <ls_split>-share_qty  + ps_appr-elig_qty   - lv_sumq.
    <ls_split>-amount     = <ls_split>-amount     + ps_appr-rebate_val - lv_suma.
    <ls_split>-target_qty = <ls_split>-target_qty + ps_appr-target_qty - lv_sumt.
    <ls_split>-cd_value   = <ls_split>-cd_value   + ps_appr-cd_value   - lv_sumc.
  ENDIF.

* 6. Distribution channel of each plant's rebate order: the channel of
*    the approval line if the plant is allowed for it (TVKWZ), else the
*    channel of the plant's invoices (largest quantity first). Nothing
*    allowed: the approval's channel stays and FORM gst_plant_check
*    names the plant.
  SORT lt_wv BY werks ASCENDING qty DESCENDING.
  LOOP AT pt_split ASSIGNING <ls_split>.
    <ls_split>-vtweg = ps_appr-distr_chan.
    CLEAR lv_werks.
    SELECT SINGLE werks FROM tvkwz
      WHERE vkorg = @ps_appr-sales_org
        AND vtweg = @ps_appr-distr_chan
        AND werks = @<ls_split>-werks
      INTO @lv_werks.
    IF sy-subrc = 0.
      CONTINUE.
    ENDIF.
    LOOP AT lt_wv INTO ls_wv WHERE werks = <ls_split>-werks.
      CLEAR lv_werks.
      SELECT SINGLE werks FROM tvkwz
        WHERE vkorg = @ps_appr-sales_org
          AND vtweg = @ls_wv-vtweg
          AND werks = @ls_wv-werks
        INTO @lv_werks.
      IF sy-subrc = 0.
        <ls_split>-vtweg = ls_wv-vtweg.
        EXIT.
      ENDIF.
    ENDLOOP.
  ENDLOOP.

* item numbers 10, 20, ... within each channel (= within each order)
  SORT pt_split BY vtweg werks.
  CLEAR: lv_vtweg, lv_pos, lv_cnt, lv_nchan.
  LOOP AT pt_split ASSIGNING <ls_split>.
    IF lv_nchan = 0 OR <ls_split>-vtweg <> lv_vtweg.
      lv_vtweg = <ls_split>-vtweg.
      lv_nchan = lv_nchan + 1.
      CLEAR lv_pos.
    ENDIF.
    lv_cnt = lv_cnt + 1.
    lv_pos = lv_pos + 1.
    <ls_split>-posnr = lv_pos * 10.
  ENDLOOP.
  pv_note = |Plant split: { lv_cnt } plant(s)|.
  IF lv_nchan > 1.
    pv_note = |{ pv_note }, { lv_nchan } rebate orders (one per | &&
              |distribution channel)|.
  ENDIF.
* invoices should reconcile with the scheme lifting (S922). A difference
* usually means sales through a billing type / channel that is not in
* YRVA_GST_BILTYP - say so on the line. Compared like with like: the
* lifting of the SAME (discounted) grades of this customer, staged at L1
* in YCIS_APPRVL_GRD. No grade rows: LFT_QTY of the line, individual
* lines only (on a group line LFT_QTY is the lifting of the whole group).
  CLEAR lv_lift.
  SELECT SUM( lft_qty ) FROM ycis_apprvl_grd
    WHERE qais_no     = @ps_appr-qais_no
      AND scheme_type = @ps_appr-scheme_type
      AND period_from = @ps_appr-period_from
      AND period_to   = @ps_appr-period_to
      AND kunnr       = @ps_appr-kunnr
      AND kvgr2       = @ps_appr-kvgr2
      AND rebate_val  <> 0
    INTO @lv_lift.
  IF lv_lift IS INITIAL AND ps_appr-kvgr2 IS INITIAL.
    lv_lift = ps_appr-lft_qty.
  ENDIF.
  lv_qdiff = abs( lv_totq - lv_lift ).
  IF lv_lift > 0 AND lv_qdiff > '0.001'.
    pv_note = |{ pv_note }; invoice qty { lv_totq } differs from lifted | &&
              |qty { lv_lift } - check YRVA_GST_BILTYP|.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  gst_plant_check   (before the order is created)
*&---------------------------------------------------------------------*
*  A split item names its plant, so SAP refuses the whole order if the
*  rebate material is not set up in that plant or the plant is not
*  allowed for the sales area. Checked here first, so the user gets one
*  clear message naming every plant to fix. PV_MSG empty = all plants OK.
*----------------------------------------------------------------------*
FORM gst_plant_check USING    ps_appr  TYPE ycis_apprvl
                              pt_split TYPE ty_t_gst_split
                     CHANGING pv_msg   TYPE bapi_msg.
  DATA: ls_split TYPE ty_gst_split,
        lv_matnr TYPE matnr,
        lv_lvorm TYPE marc-lvorm,
        lv_werks TYPE werks_d,
        lv_bupla TYPE t001w-j_1bbranch,
        lv_err   TYPE string.

  CLEAR pv_msg.
  lv_matnr = ps_appr-material.
  LOOP AT pt_split INTO ls_split.
*   1. rebate material set up in the plant
    CLEAR lv_lvorm.
    SELECT SINGLE lvorm FROM marc
      WHERE matnr = @lv_matnr AND werks = @ls_split-werks
      INTO @lv_lvorm.
    IF sy-subrc <> 0.
      lv_err = |{ lv_err }Plant { ls_split-werks }: material | &&
               |{ lv_matnr ALPHA = OUT } not set up in plant (MM01); |.
    ELSEIF lv_lvorm IS NOT INITIAL.
      lv_err = |{ lv_err }Plant { ls_split-werks }: material | &&
               |{ lv_matnr ALPHA = OUT } flagged for deletion in plant; |.
    ENDIF.
*   2. plant allowed for the sales organisation / distribution channel
    CLEAR lv_werks.
    SELECT SINGLE werks FROM tvkwz
      WHERE vkorg = @ps_appr-sales_org
        AND vtweg = @ls_split-vtweg
        AND werks = @ls_split-werks
      INTO @lv_werks.
    IF sy-subrc <> 0.
      lv_err = |{ lv_err }Plant { ls_split-werks }: not allowed for | &&
               |{ ps_appr-sales_org }/{ ls_split-vtweg } (TVKWZ); |.
    ENDIF.
*   3. plant has a business place (needed by billing for the GSTIN)
    CLEAR lv_bupla.
    SELECT SINGLE j_1bbranch FROM t001w
      WHERE werks = @ls_split-werks
      INTO @lv_bupla.
    IF lv_bupla IS INITIAL.
      lv_err = |{ lv_err }Plant { ls_split-werks }: no business place | &&
               |(T001W); |.
    ENDIF.
  ENDLOOP.
  IF lv_err IS NOT INITIAL.
    pv_msg = |GST plant split: { lv_err }maintain and run again|.
  ENDIF.
ENDFORM.                    "gst_plant_check

*&---------------------------------------------------------------------*
*&      Form  gst_fill_items   (one BAPI item per plant)
*&---------------------------------------------------------------------*
*  The header ZCMU (CD_TYPE1 / CD_VALUE1) is cleared by the caller when
*  GC_GST_CND_MODE = 'I' (PV_HDR_CLEAR = 'X' on return).
*----------------------------------------------------------------------*
FORM gst_fill_items USING    ps_appr      TYPE ycis_apprvl
                             pt_split     TYPE ty_t_gst_split
                             pv_vtweg     TYPE vtweg
                    CHANGING pt_items     TYPE ty_t_gst_items
                             pv_hdr_clear TYPE c
                             pv_note      TYPE string.
  DATA: ls_item  TYPE bapiitemin,
        ls_split TYPE ty_gst_split,
        lv_ok    TYPE c LENGTH 1.
  FIELD-SYMBOLS: <lv_ctype> TYPE any,
                 <lv_cval>  TYPE any.

  CLEAR: pt_items, pv_hdr_clear.
  lv_ok = 'X'.
  LOOP AT pt_split INTO ls_split WHERE vtweg = pv_vtweg.
    CLEAR ls_item.
    ls_item-itm_number = ls_split-posnr.
    ls_item-material   = ps_appr-material.
    ls_item-plant      = ls_split-werks.
    ls_item-target_qty = ls_split-target_qty.
    IF gc_gst_cnd_mode = 'I'.
      ASSIGN COMPONENT 'COND_TYPE' OF STRUCTURE ls_item TO <lv_ctype>.
      IF sy-subrc = 0.
        ASSIGN COMPONENT 'COND_VALUE' OF STRUCTURE ls_item TO <lv_cval>.
      ENDIF.
      IF sy-subrc = 0.
        <lv_ctype> = ps_appr-cd_type.
        <lv_cval>  = ls_split-cd_value.
      ELSE.
        CLEAR lv_ok.
      ENDIF.
    ENDIF.
    APPEND ls_item TO pt_items.
  ENDLOOP.

  IF gc_gst_cnd_mode = 'I'.
    IF lv_ok = 'X'.
      pv_hdr_clear = 'X'.
    ELSE.
*     BAPIITEMIN has no item condition fields - keep the header ZCMU
      LOOP AT pt_items INTO ls_item.
        ASSIGN COMPONENT 'COND_TYPE' OF STRUCTURE ls_item TO <lv_ctype>.
        IF sy-subrc = 0.
          CLEAR <lv_ctype>.
          MODIFY pt_items FROM ls_item.
        ENDIF.
      ENDLOOP.
      IF pv_note NS 'item ZCMU not possible'.
        pv_note = |{ pv_note }; item ZCMU not possible - header ZCMU used|.
      ENDIF.
    ENDIF.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  gst_split_save   (after the order exists; no commit here)
*&---------------------------------------------------------------------*
*  Stores the split in YRVA_GST_PLSPLIT with the item net value SAP
*  calculated, and notes in PV_NOTE if the ZCMU distribution differs
*  from the split by more than Rs. 1 on any item.
*----------------------------------------------------------------------*
FORM gst_split_save USING    ps_appr  TYPE ycis_apprvl
                             pv_vbeln TYPE vbeln
                             pt_split TYPE ty_t_gst_split
                             pv_vtweg TYPE vtweg
                    CHANGING pv_note  TYPE string.
  DATA: ls_row   TYPE yrva_gst_plsplit,
        ls_split TYPE ty_gst_split,
        lv_netwr TYPE vbap-netwr,
        lv_diff  TYPE p LENGTH 15 DECIMALS 2,
        lv_bad   TYPE c LENGTH 1.

  LOOP AT pt_split INTO ls_split WHERE vtweg = pv_vtweg.
    CLEAR: ls_row, lv_netwr.
    SELECT SINGLE netwr FROM vbap
      WHERE vbeln = @pv_vbeln AND posnr = @ls_split-posnr
      INTO @lv_netwr.
    ls_row-mandt       = sy-mandt.
    ls_row-vbeln       = pv_vbeln.
    ls_row-werks       = ls_split-werks.
    ls_row-posnr       = ls_split-posnr.
    ls_row-kunnr       = ps_appr-kunnr.
    ls_row-qais_no     = ps_appr-qais_no.
    ls_row-scheme_type = ps_appr-scheme_type.
    ls_row-period_from = ps_appr-period_from.
    ls_row-period_to   = ps_appr-period_to.
    ls_row-inv_qty     = ls_split-inv_qty.
    ls_row-ret_qty     = ls_split-ret_qty.
    ls_row-net_qty     = ls_split-net_qty.
    ls_row-share_qty   = ls_split-share_qty.
    ls_row-amount      = ls_split-amount.
    ls_row-ord_netwr   = lv_netwr.
    ls_row-ernam       = sy-uname.
    ls_row-erdat       = sy-datum.
    ls_row-vtweg       = pv_vtweg.
    ls_row-kvgr2       = ps_appr-kvgr2.
    CLEAR ls_row-main_vbeln.          " set by gst_split_link at the end
    MODIFY yrva_gst_plsplit FROM ls_row.

    lv_diff = abs( lv_netwr ) - ls_split-amount.
    IF abs( lv_diff ) > 1.
      lv_bad = 'X'.
    ENDIF.
  ENDLOOP.
  IF lv_bad = 'X'.
    IF pv_note NS 'CHECK: item values differ'.
      pv_note = |{ pv_note }; CHECK: item values differ from plant split | &&
                |(see YRVA_GST_PLSPLIT) - L6 will not post this order|.
    ENDIF.
  ENDIF.
ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  gst_group_values   (figures of one channel = one order)
*&---------------------------------------------------------------------*
*  Returns a copy of the approval line that carries only the share of
*  the plants of channel PV_VTWEG (quantities, amount, ZCMU value) and
*  that channel as distribution channel. Used for the order header and
*  for the rebate log of that order.
*----------------------------------------------------------------------*
FORM gst_group_values USING    ps_appr  TYPE ycis_apprvl
                               pt_split TYPE ty_t_gst_split
                               pv_vtweg TYPE vtweg
                      CHANGING ps_part  TYPE ycis_apprvl.
  DATA: ls_split TYPE ty_gst_split,
        lv_netq  TYPE p LENGTH 13 DECIMALS 3,
        lv_shrq  TYPE p LENGTH 13 DECIMALS 3,
        lv_amt   TYPE p LENGTH 15 DECIMALS 2,
        lv_tgt   TYPE p LENGTH 15 DECIMALS 3,
        lv_cdv   TYPE p LENGTH 15 DECIMALS 3.

  ps_part = ps_appr.
  LOOP AT pt_split INTO ls_split WHERE vtweg = pv_vtweg.
    lv_netq = lv_netq + ls_split-net_qty.
    lv_shrq = lv_shrq + ls_split-share_qty.
    lv_amt  = lv_amt  + ls_split-amount.
    lv_tgt  = lv_tgt  + ls_split-target_qty.
    lv_cdv  = lv_cdv  + ls_split-cd_value.
  ENDLOOP.
  ps_part-distr_chan = pv_vtweg.
  ps_part-lft_qty    = lv_netq.
  ps_part-elig_qty   = lv_shrq.
  ps_part-rebate_val = lv_amt.
  ps_part-target_qty = lv_tgt.
  ps_part-cd_value   = lv_cdv.
ENDFORM.                    "gst_group_values

*&---------------------------------------------------------------------*
*&      Form  gst_channels   (channels of a split, main channel last)
*&---------------------------------------------------------------------*
FORM gst_channels USING    ps_appr  TYPE ycis_apprvl
                           pt_split TYPE ty_t_gst_split
                  CHANGING pt_vtweg TYPE ty_t_gst_vtweg.
  DATA: ls_split TYPE ty_gst_split,
        lv_main  TYPE c LENGTH 1.

  CLEAR pt_vtweg.
  LOOP AT pt_split INTO ls_split.
    IF ls_split-vtweg = ps_appr-distr_chan.
      lv_main = 'X'.
      CONTINUE.
    ENDIF.
    READ TABLE pt_vtweg WITH KEY table_line = ls_split-vtweg
         TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      APPEND ls_split-vtweg TO pt_vtweg.
    ENDIF.
  ENDLOOP.
  SORT pt_vtweg.
  IF lv_main = 'X'.
    APPEND ps_appr-distr_chan TO pt_vtweg.
  ENDIF.
ENDFORM.                    "gst_channels

*&---------------------------------------------------------------------*
*&      Form  gst_orders_pending   (orders of a run that did not finish)
*&---------------------------------------------------------------------*
*  Orders already created for this approval line by an Execute that
*  stopped before all channels were done (MAIN_VBELN still blank). They
*  are used again, so no channel gets a second order.
*----------------------------------------------------------------------*
FORM gst_orders_pending USING    ps_appr  TYPE ycis_apprvl
                        CHANGING pt_order TYPE ty_t_gst_order.
  DATA: lt_ps    TYPE STANDARD TABLE OF yrva_gst_plsplit,
        ls_ps    TYPE yrva_gst_plsplit,
        ls_order TYPE ty_gst_order,
        lv_vbeln TYPE vbeln_va.

  CLEAR pt_order.
  SELECT * FROM yrva_gst_plsplit INTO TABLE lt_ps
    WHERE qais_no     = ps_appr-qais_no
      AND scheme_type = ps_appr-scheme_type
      AND period_from = ps_appr-period_from
      AND period_to   = ps_appr-period_to
      AND kunnr       = ps_appr-kunnr
      AND kvgr2       = ps_appr-kvgr2
      AND main_vbeln  = space.
  LOOP AT lt_ps INTO ls_ps.
    READ TABLE pt_order WITH KEY vtweg = ls_ps-vtweg
         TRANSPORTING NO FIELDS.
    CHECK sy-subrc <> 0.
    CLEAR lv_vbeln.
    SELECT SINGLE vbeln FROM vbak INTO lv_vbeln
      WHERE vbeln = ls_ps-vbeln.
    CHECK sy-subrc = 0.
    ls_order-vtweg = ls_ps-vtweg.
    ls_order-vbeln = ls_ps-vbeln.
    APPEND ls_order TO pt_order.
  ENDLOOP.
ENDFORM.                    "gst_orders_pending

*&---------------------------------------------------------------------*
*&      Form  gst_split_link   (all orders of the line -> main order)
*&---------------------------------------------------------------------*
*  Called when every channel has its order. The caller commits.
*----------------------------------------------------------------------*
FORM gst_split_link USING ps_appr TYPE ycis_apprvl
                          pv_main TYPE vbeln.
  DATA lv_main TYPE vbeln_va.

  lv_main = pv_main.
  UPDATE yrva_gst_plsplit SET main_vbeln = lv_main
    WHERE qais_no     = ps_appr-qais_no
      AND scheme_type = ps_appr-scheme_type
      AND period_from = ps_appr-period_from
      AND period_to   = ps_appr-period_to
      AND kunnr       = ps_appr-kunnr
      AND kvgr2       = ps_appr-kvgr2
      AND main_vbeln  = space.
ENDFORM.                    "gst_split_link

*&---------------------------------------------------------------------*
*&      Form  gst_orders_get   (L6 - all rebate orders of one line)
*&---------------------------------------------------------------------*
*  PV_ORDER is the order on YCIS_APPRVL (main order). Returns it first,
*  then the orders of the other channels. Not a split order: only
*  PV_ORDER.
*----------------------------------------------------------------------*
FORM gst_orders_get USING    pv_order TYPE ycis_apprvl-order_no
                    CHANGING pt_vbeln TYPE ty_t_gst_vbeln.
  DATA: lt_more  TYPE ty_t_gst_vbeln,
        lv_main  TYPE vbeln_va,
        lv_vbeln TYPE vbeln_va.

  CLEAR pt_vbeln.
  lv_main = pv_order.
  APPEND lv_main TO pt_vbeln.
  SELECT DISTINCT vbeln FROM yrva_gst_plsplit INTO TABLE lt_more
    WHERE main_vbeln = lv_main.
  SORT lt_more.
  LOOP AT lt_more INTO lv_vbeln WHERE table_line <> lv_main.
    APPEND lv_vbeln TO pt_vbeln.
  ENDLOOP.
ENDFORM.                    "gst_orders_get

*&---------------------------------------------------------------------*
*&      Form  gst_cn_save   (L6 - credit note per plant)
*&---------------------------------------------------------------------*
*  Writes each G2 credit note number on the plant rows of the split
*  table (plant of the G2 = VBRP-WERKS). Field CN_DOC is new in
*  YRVA_GST_PLSPLIT, so it is filled with ASSIGN COMPONENT. No split rows
*  for the order (customer not opted) -> nothing to do. The caller
*  commits.
*----------------------------------------------------------------------*
FORM gst_cn_save USING pv_order TYPE ycis_apprvl-order_no
                       pt_cndoc TYPE ty_t_gst_cndoc.
  DATA: lt_ps    TYPE STANDARD TABLE OF yrva_gst_plsplit,
        lt_werks TYPE STANDARD TABLE OF werks_d,
        lv_vbeln TYPE vbeln_va,
        lv_cndoc TYPE vbeln_vf,
        lv_chg   TYPE flag.
  FIELD-SYMBOLS: <ls_ps> TYPE yrva_gst_plsplit,
                 <lv_cn> TYPE any.

  CHECK pt_cndoc IS NOT INITIAL.
  lv_vbeln = pv_order.
  SELECT * FROM yrva_gst_plsplit INTO TABLE lt_ps WHERE vbeln = lv_vbeln.
  CHECK sy-subrc = 0.

  LOOP AT pt_cndoc INTO lv_cndoc.
    CLEAR lt_werks.
    SELECT werks FROM vbrp INTO TABLE lt_werks
      WHERE vbeln = lv_cndoc AND aubel = lv_vbeln.
    LOOP AT lt_ps ASSIGNING <ls_ps>.
      READ TABLE lt_werks WITH KEY table_line = <ls_ps>-werks
           TRANSPORTING NO FIELDS.
      CHECK sy-subrc = 0.
      ASSIGN COMPONENT 'CN_DOC' OF STRUCTURE <ls_ps> TO <lv_cn>.
      IF sy-subrc = 0.
        <lv_cn> = lv_cndoc.
        lv_chg  = 'X'.
      ENDIF.
    ENDLOOP.
  ENDLOOP.
  IF lv_chg = 'X'.
    MODIFY yrva_gst_plsplit FROM TABLE lt_ps.
  ENDIF.
ENDFORM.                    "gst_cn_save

*&---------------------------------------------------------------------*
*&      Form  gst_cn_read   (L6 - all credit notes of one order)
*&---------------------------------------------------------------------*
*  Adds the G2 numbers stored in YRVA_GST_PLSPLIT-CN_DOC for the order to
*  pt_cndoc (no duplicates). Used when L6 is run again for a line whose
*  credit note(s) already exist.
*----------------------------------------------------------------------*
FORM gst_cn_read USING    pv_order TYPE ycis_apprvl-order_no
                 CHANGING pt_cndoc TYPE ty_t_gst_cndoc.
  DATA: lt_ps    TYPE STANDARD TABLE OF yrva_gst_plsplit,
        lv_vbeln TYPE vbeln_va,
        lv_cndoc TYPE vbeln_vf.
  FIELD-SYMBOLS: <ls_ps> TYPE yrva_gst_plsplit,
                 <lv_cn> TYPE any.

  lv_vbeln = pv_order.
  SELECT * FROM yrva_gst_plsplit INTO TABLE lt_ps WHERE vbeln = lv_vbeln.
  LOOP AT lt_ps ASSIGNING <ls_ps>.
    ASSIGN COMPONENT 'CN_DOC' OF STRUCTURE <ls_ps> TO <lv_cn>.
    CHECK sy-subrc = 0.
    lv_cndoc = <lv_cn>.
    CHECK lv_cndoc IS NOT INITIAL.
    READ TABLE pt_cndoc WITH KEY table_line = lv_cndoc
         TRANSPORTING NO FIELDS.
    IF sy-subrc <> 0.
      APPEND lv_cndoc TO pt_cndoc.
    ENDIF.
  ENDLOOP.
ENDFORM.                    "gst_cn_read

*&---------------------------------------------------------------------*
*&      Form  gst_order_check   (L6 - before the credit note is created)
*&---------------------------------------------------------------------*
*  Safety net for a split order: the net value of the rebate order(s) -
*  one per distribution channel, FORM gst_orders_get - must
*  be the approved discount (YCIS_APPRVL-REBATE_VAL). If SAP priced the
*  items differently (e.g. a header ZCMU copied to every item) the credit
*  note must not be posted. PV_MSG empty = order is fine, or it is not a
*  split order (no rows in YRVA_GST_PLSPLIT -> behaviour as before).
*----------------------------------------------------------------------*
FORM gst_order_check USING    ps_appr TYPE ycis_apprvl
                     CHANGING pv_msg  TYPE bapi_msg.
  DATA: lt_vbeln TYPE ty_t_gst_vbeln,
        lv_vbeln TYPE vbeln_va,
        lv_list  TYPE string,
        lv_cnt   TYPE i,
        lv_netwr TYPE vbak-netwr,
        lv_ord   TYPE p LENGTH 15 DECIMALS 2,
        lv_appr  TYPE p LENGTH 15 DECIMALS 2,
        lv_diff  TYPE p LENGTH 15 DECIMALS 2.

  CLEAR pv_msg.
  lv_vbeln = ps_appr-order_no.
  SELECT COUNT(*) FROM yrva_gst_plsplit WHERE vbeln = @lv_vbeln
    INTO @lv_cnt.
  CHECK lv_cnt > 0.

* all orders of the line (one per distribution channel)
  PERFORM gst_orders_get USING ps_appr-order_no CHANGING lt_vbeln.
  LOOP AT lt_vbeln INTO lv_vbeln.
    CLEAR lv_netwr.
    SELECT SUM( netwr ) FROM vbap WHERE vbeln = @lv_vbeln
      INTO @lv_netwr.
    lv_ord = lv_ord + abs( lv_netwr ).
    IF lv_list IS INITIAL.
      lv_list = |{ lv_vbeln ALPHA = OUT }|.
    ELSE.
      lv_list = |{ lv_list }, { lv_vbeln ALPHA = OUT }|.
    ENDIF.
  ENDLOOP.
  lv_appr = abs( ps_appr-rebate_val ).
  lv_diff = lv_ord - lv_appr.
  IF abs( lv_diff ) > 1.
    pv_msg = |Rebate order { lv_list }: value { lv_ord } is not | &&
             |the approved discount { lv_appr } (plant split) - | &&
             |Credit Note not created; reject the line and create the order again|.
  ENDIF.
ENDFORM.                    "gst_order_check
