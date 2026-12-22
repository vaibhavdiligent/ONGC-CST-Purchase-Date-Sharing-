"! <p class="shorttext synchronized">Support fee: database procedures (AMDP)</p>
"! RICEF GAP-1000002273 - Accounts PL Support Fee calculation, S/4HANA re-implementation.
"! All heavy work of the support fee reports runs inside SAP HANA (TSD v1.6, sections 5 - 7):
"! reading ACDOCA, GH linking, FI/COPA routing, characteristics, derivations,
"! Support Fee % lookup, fee per detail row and aggregation to the requested report level.
"! Only the (small) result travels to the application server.
CLASS /ccbji/cl_supfee_data DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES if_amdp_marker_hdb .

    TYPES:
      "! Document type
      BEGIN OF ty_blart,
        blart TYPE c LENGTH 2,
      END OF ty_blart,
      tt_blart TYPE STANDARD TABLE OF ty_blart WITH EMPTY KEY,

      "! Result row; detail row or aggregated row depending on the level
      BEGIN OF ty_row,
        blart        TYPE c LENGTH 2,
        source       TYPE c LENGTH 10,
        expense_gl   TYPE c LENGTH 10,
        fi_docnr     TYPE c LENGTH 10,
        gjahr        TYPE c LENGTH 4,
        rbeln        TYPE c LENGTH 10,
        prctr        TYPE c LENGTH 10,
        kostl        TYPE c LENGTH 10,
        rppcat       TYPE c LENGTH 3,
        bac          TYPE c LENGTH 7,
        channel      TYPE c LENGTH 3,
        dealer       TYPE c LENGTH 10,
        customer     TYPE c LENGTH 10,
        sku          TYPE c LENGTH 40,
        werks        TYPE c LENGTH 4,
        vkorg        TYPE c LENGTH 4,
        vtweg        TYPE c LENGTH 2,
        spart        TYPE c LENGTH 2,
        ww233        TYPE c LENGTH 3,
        ww237        TYPE c LENGTH 3,
        postxt       TYPE c LENGTH 50,
        debit_gl     TYPE c LENGTH 10,
        credit_gl    TYPE c LENGTH 10,
        value_field  TYPE c LENGTH 30,
        tax_code     TYPE c LENGTH 2,
        "! Number of the BW text symbol of the calculation rule (026 ... 049); blank = no rate
        cal_rule     TYPE c LENGTH 3,
        incident_per TYPE /ccbji/rtr_inc_percent,
        "! FI flow cost in whole currency units
        cost         TYPE /ccbji/rtr_tot,
        "! COPA flow cost in whole currency units
        copa_cost    TYPE /ccbji/rtr_tot,
        "! Support fee, rounded per detail row
        support_fee  TYPE /ccbji/rtr_tot,
        "! Number of journal lines in the row
        line_cnt     TYPE i,
      END OF ty_row,
      tt_row TYPE STANDARD TABLE OF ty_row WITH EMPTY KEY,

      "! Support Fee % rate (/CCBJI/T_SUP_FEE, one upload period)
      BEGIN OF ty_rate,
        source        TYPE c LENGTH 10,
        racct         TYPE c LENGTH 10,
        bac           TYPE c LENGTH 7,
        rppcat        TYPE c LENGTH 3,
        channel       TYPE c LENGTH 3,
        kostl         TYPE c LENGTH 10,
        incidence_per TYPE /ccbji/rtr_inc_percent,
      END OF ty_rate,
      tt_rate TYPE STANDARD TABLE OF ty_rate WITH EMPTY KEY,

      "! Run log entry
      "! GH    = GH document without valid original document (KEY1 document, KEY2 year)
      "! SEG   = profitability segment whose CE4JP00 rows differ in the characteristics used (KEY1 segment)
      "! MAP   = more than one mapping row for account and source (KEY1 account, KEY2 source)
      "! NOMAP = journal lines dropped, no mapping row for account and source
      "! NOSRC = journal lines dropped, no flow: account not assigned to FI and line without segment for COPA
      BEGIN OF ty_log,
        kind TYPE c LENGTH 5,
        key1 TYPE c LENGTH 20,
        key2 TYPE c LENGTH 20,
        cnt  TYPE i,
      END OF ty_log,
      tt_log TYPE STANDARD TABLE OF ty_log WITH EMPTY KEY,

      "! Factor from the amount in ACDOCA (internal format) to whole currency units
      ty_factor TYPE p LENGTH 8 DECIMALS 3.

    CONSTANTS:
      BEGIN OF gc_level,
        detail  TYPE c LENGTH 1 VALUE 'D',
        summary TYPE c LENGTH 1 VALUE 'S',
        monthly TYPE c LENGTH 1 VALUE 'M',
        audit   TYPE c LENGTH 1 VALUE 'A',
      END OF gc_level.

    "! Read, calculate and aggregate the support fee for one company code and period
    "! @parameter iv_mandt        | Client
    "! @parameter iv_bukrs        | Company code
    "! @parameter iv_ryear        | Fiscal year
    "! @parameter iv_poper        | Posting period
    "! @parameter iv_factor       | Factor ACDOCA amount -&gt; whole currency units (100 for JPY)
    "! @parameter iv_level        | D = Detail, S = Summary, M = Monthly, A = Audit
    "! @parameter iv_maxrec       | Maximum rows returned for level D
    "! @parameter it_blart        | Document types read (TVARVC /CCBJI/RTR_DOC_TYPE)
    "! @parameter it_sel_blart    | Document types reported (it_blart within S_BLART)
    "! @parameter it_cc_blart     | Document types with profit center = cost center (COPA flow)
    "! @parameter iv_line_filter  | Filter on EXPENSE_GL and KOSTL (CL_SHDB_SELTAB)
    "! @parameter iv_row_filter   | Filter on CHANNEL, RPPCAT and BAC (CL_SHDB_SELTAB)
    "! @parameter et_row          | Result rows
    "! @parameter et_log          | Run log
    "! @parameter ev_total        | Number of result rows before the level D cap
    CLASS-METHODS get_data
      IMPORTING
        VALUE(iv_mandt)        TYPE mandt
        VALUE(iv_bukrs)        TYPE bukrs
        VALUE(iv_ryear)        TYPE gjahr
        VALUE(iv_poper)        TYPE poper
        VALUE(iv_factor)       TYPE ty_factor
        VALUE(iv_level)        TYPE char1
        VALUE(iv_maxrec)       TYPE i
        VALUE(it_blart)        TYPE tt_blart
        VALUE(it_sel_blart)    TYPE tt_blart
        VALUE(it_cc_blart)     TYPE tt_blart
        VALUE(iv_line_filter)  TYPE string
        VALUE(iv_row_filter)   TYPE string
      EXPORTING
        VALUE(et_row)          TYPE tt_row
        VALUE(et_log)          TYPE tt_log
        VALUE(ev_total)        TYPE i
      RAISING
        cx_amdp_error.

    "! Support Fee % lookup and fee per detail row (legacy BW cascade, TSD section 6.2)
    "! COPA rows: 027 RPP Category-GL, 049 COPA-GL-CC, 028 BAC &amp; Channel, 029 Channel, 030 COPA-GL
    "! FI rows:   048 FI-GL-CC, 026 FI-GL
    "! The first step that finds a rate wins (a rate of 0 stops the search).
    "! Fee = cost x % / 100, rounded half away from zero to whole currency units.
    "! @parameter it_detail | Detail rows (CAL_RULE, INCIDENT_PER and SUPPORT_FEE are recalculated)
    "! @parameter it_rate   | Rates of the valid upload period
    "! @parameter et_detail | Detail rows with rule, rate and fee
    CLASS-METHODS calc_rates
      IMPORTING
        VALUE(it_detail) TYPE tt_row
        VALUE(it_rate)   TYPE tt_rate
      EXPORTING
        VALUE(et_detail) TYPE tt_row
      RAISING
        cx_amdp_error.

  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.



CLASS /ccbji/cl_supfee_data IMPLEMENTATION.


  METHOD get_data BY DATABASE PROCEDURE FOR HDB LANGUAGE SQLSCRIPT
                  OPTIONS READ-ONLY
                  USING acdoca bkpf ce4jp00 kna1 mara
                        /ccbji/t_doc_typ /ccbji/t_map_gl /ccbji/t_sup_fee
                        /ccbji/cl_supfee_data=>calc_rates.

    DECLARE lv_perio    NVARCHAR(7) := :iv_ryear || :iv_poper;
    DECLARE lv_maxperio NVARCHAR(7);

    /* ------------------------------------------------------------------
       1. Journal lines of the period: ledger 0L, listed document types,
          accounts of the mapping table (TSD 5.1)
       ------------------------------------------------------------------ */
    lt_line0 =
      SELECT a.belnr, a.gjahr, a.blart, a.awref,
             a.racct AS expense_gl,
             a.rcntr AS kostl,
             a.prctr, a.accasty, a.paobjnr, a.sgtxt,
             CASE WHEN a.matnr_copa <> '' THEN a.matnr_copa ELSE a.matnr END AS matnr,
             a.werks, a.kunnr, a.kunwe, a.vkorg, a.vtweg, a.spart,
             a.ww207_pa AS ww207, a.ww214_pa AS ww214, a.ww220_pa AS ww220,
             a.ww223_pa AS ww223, a.ww233_pa AS ww233, a.ww237_pa AS ww237,
             a.hsl
        FROM acdoca AS a
       WHERE a.rclnt  = :iv_mandt
         AND a.rldnr  = '0L'
         AND a.rbukrs = :iv_bukrs
         AND a.gjahr  = :iv_ryear    -- = RYEAR in ledger 0L; key field, allows partition pruning
         AND a.ryear  = :iv_ryear
         AND a.poper  = :iv_poper
         AND a.blart IN ( SELECT blart FROM :it_blart )
         -- selected document types; GH lines are kept and checked on the original type below
         AND ( a.blart = 'GH'
            OR a.blart IN ( SELECT blart FROM :it_sel_blart ) )
         AND a.racct IN ( SELECT ref_gl_account
                            FROM "/CCBJI/T_MAP_GL"
                           WHERE mandt = :iv_mandt );

    IF LENGTH( :iv_line_filter ) > 0 THEN
      lt_line0 = APPLY_FILTER( :lt_line0, :iv_line_filter );
    END IF;

    /* ------------------------------------------------------------------
       2. GH documents: report under the original GB/GC/GD/GP document
          (BKPF-XREF2_HD = document(10) + company code(4) + year(4),
           or document number only) (TSD 5.3)
       ------------------------------------------------------------------ */
    lt_gh =
      SELECT DISTINCT belnr, gjahr
        FROM :lt_line0
       WHERE blart = 'GH';

    lt_ghref =
      SELECT g.belnr AS gh_belnr,
             g.gjahr AS gh_gjahr,
             LEFT( h.xref2_hd, 10 ) AS orig_belnr,
             CASE WHEN LENGTH( RTRIM( h.xref2_hd ) ) = 18
                  THEN SUBSTRING( h.xref2_hd, 11, 4 ) ELSE :iv_bukrs END AS orig_bukrs,
             CASE WHEN LENGTH( RTRIM( h.xref2_hd ) ) = 18
                  THEN SUBSTRING( h.xref2_hd, 15, 4 ) ELSE g.gjahr END AS orig_gjahr
        FROM :lt_gh AS g
       INNER JOIN bkpf AS h
               ON h.mandt = :iv_mandt
              AND h.bukrs = :iv_bukrs
              AND h.belnr = g.belnr
              AND h.gjahr = g.gjahr;

    lt_ghmap =
      SELECT r.gh_belnr, r.gh_gjahr,
             o.belnr AS orig_belnr,
             o.gjahr AS orig_gjahr,
             o.blart AS orig_blart
        FROM :lt_ghref AS r
       INNER JOIN bkpf AS o
               ON o.mandt = :iv_mandt
              AND o.bukrs = r.orig_bukrs
              AND o.belnr = r.orig_belnr
              AND o.gjahr = r.orig_gjahr
       WHERE r.orig_bukrs  = :iv_bukrs
         AND r.orig_belnr <> ''
         AND o.blart      <> 'GH'
         AND o.blart IN ( SELECT blart FROM :it_blart );

    lt_line =
      SELECT COALESCE( m.orig_blart, l.blart ) AS blart,
             COALESCE( m.orig_belnr, l.belnr ) AS belnr,
             COALESCE( m.orig_gjahr, l.gjahr ) AS gjahr,
             l.awref, l.expense_gl, l.kostl, l.prctr, l.accasty, l.paobjnr,
             l.sgtxt, l.matnr, l.werks, l.kunnr, l.kunwe, l.vkorg, l.vtweg,
             l.spart, l.ww207, l.ww214, l.ww220, l.ww223, l.ww233, l.ww237,
             l.hsl,
             CASE WHEN m.orig_belnr IS NOT NULL THEN 'X' ELSE '' END AS gh_flag
        FROM :lt_line0 AS l
        LEFT OUTER JOIN :lt_ghmap AS m
                     ON l.blart    = 'GH'
                    AND m.gh_belnr = l.belnr
                    AND m.gh_gjahr = l.gjahr;

    /* ------------------------------------------------------------------
       3. Flow of a line (TSD 5.2): line with profitability segment
          (EO account-based, AO costing-based) -> COPA if the account is
          assigned to COPA; otherwise FI if assigned to FI.
          /CCBJI/T_DOC_TYP: by account, or by document type when BLART
          is filled (two alternative paths, as in the BW views).
       ------------------------------------------------------------------ */
    lt_dt_acct =
      SELECT hkont,
             MAX( CASE WHEN source = 'COPA' THEN 1 ELSE 0 END ) AS copa_ok,
             MAX( CASE WHEN source = 'FI'   THEN 1 ELSE 0 END ) AS fi_ok
        FROM "/CCBJI/T_DOC_TYP"
       WHERE mandt  = :iv_mandt
         AND hkont <> ''
       GROUP BY hkont;

    lt_dt_blart =
      SELECT blart,
             MAX( CASE WHEN source = 'COPA' THEN 1 ELSE 0 END ) AS copa_ok,
             MAX( CASE WHEN source = 'FI'   THEN 1 ELSE 0 END ) AS fi_ok
        FROM "/CCBJI/T_DOC_TYP"
       WHERE mandt  = :iv_mandt
         AND blart <> ''
       GROUP BY blart;

    lt_flow =
      SELECT l.blart, l.belnr, l.gjahr, l.awref, l.expense_gl, l.kostl, l.prctr,
             l.accasty, l.paobjnr, l.sgtxt, l.matnr, l.werks, l.kunnr, l.kunwe,
             l.vkorg, l.vtweg, l.spart, l.ww207, l.ww214, l.ww220, l.ww223,
             l.ww233, l.ww237, l.hsl, l.gh_flag,
             CASE WHEN l.accasty IN ( 'EO', 'AO' )
                   AND ( COALESCE( fa.copa_ok, 0 ) = 1 OR COALESCE( fb.copa_ok, 0 ) = 1 )
                  THEN 'COPA'
                  WHEN COALESCE( fa.fi_ok, 0 ) = 1 OR COALESCE( fb.fi_ok, 0 ) = 1
                  THEN 'FI'
                  ELSE ''
             END AS source
        FROM :lt_line AS l
        LEFT OUTER JOIN :lt_dt_acct  AS fa ON fa.hkont = l.expense_gl
        LEFT OUTER JOIN :lt_dt_blart AS fb ON fb.blart = l.blart;

    /* ------------------------------------------------------------------
       4. Mapping table: one row per account and source
       ------------------------------------------------------------------ */
    lt_map_all =
      SELECT ref_gl_account, source, accural_gl_acc, posting_gl_acc, value_field, tax_code,
             ROW_NUMBER() OVER ( PARTITION BY ref_gl_account, source
                                 ORDER BY debit_posting_key, accural_gl_acc,
                                          credit_posting_key, posting_gl_acc ) AS rn,
             COUNT(*) OVER ( PARTITION BY ref_gl_account, source ) AS cnt
        FROM "/CCBJI/T_MAP_GL"
       WHERE mandt = :iv_mandt;

    lt_map =
      SELECT ref_gl_account, source, accural_gl_acc, posting_gl_acc, value_field, tax_code
        FROM :lt_map_all
       WHERE rn = 1;

    /* ------------------------------------------------------------------
       5. Costing-based segments for AO lines (TSD 5.4): one row per
          segment - active row first, highest sub-number
       ------------------------------------------------------------------ */
    lt_seg_all =
      SELECT c.paobjnr, c.kndnr, c.artnr, c.werks, c.vkorg, c.vtweg, c.spart,
             c.prctr, c.kunwe, c.ww207, c.ww214, c.ww220, c.ww223, c.ww233, c.ww237,
             ROW_NUMBER() OVER ( PARTITION BY c.paobjnr
                                 ORDER BY c.aktbo DESC, c.pasubnr DESC ) AS rn
        FROM ce4jp00 AS c
       WHERE c.mandt = :iv_mandt
         AND c.paobjnr IN ( SELECT DISTINCT paobjnr
                              FROM :lt_flow
                             WHERE source  = 'COPA'
                               AND accasty = 'AO' );

    lt_seg =
      SELECT paobjnr, kndnr, artnr, werks, vkorg, vtweg, spart, prctr, kunwe,
             ww207, ww214, ww220, ww223, ww233, ww237
        FROM :lt_seg_all
       WHERE rn = 1;

    /* Segments with several rows that differ in the characteristics used (run log) */
    lt_seg_chk =
      SELECT paobjnr, COUNT(*) AS cnt
        FROM :lt_seg_all
       GROUP BY paobjnr
      HAVING COUNT( DISTINCT ww214 ) > 1
          OR COUNT( DISTINCT ww220 ) > 1
          OR COUNT( DISTINCT ww223 ) > 1
          OR COUNT( DISTINCT kunwe ) > 1
          OR COUNT( DISTINCT artnr ) > 1;

    /* ------------------------------------------------------------------
       6. Characteristics: EO from the journal line, AO from the segment,
          FI flow without COPA characteristics (as the BW FI rows)
       ------------------------------------------------------------------ */
    /* GH lines of the FI flow take the item text of the original line with the
       same account and cost center, so that they offset it in the same detail row */
    lt_orig_txt =
      SELECT belnr, gjahr, expense_gl, kostl, MIN( sgtxt ) AS sgtxt
        FROM :lt_flow
       WHERE gh_flag = ''
         AND source  = 'FI'
       GROUP BY belnr, gjahr, expense_gl, kostl;

    lt_char =
      SELECT f.blart, f.source, f.expense_gl, f.belnr, f.gjahr, f.kostl, f.hsl,
             CASE WHEN t.belnr IS NOT NULL THEN t.sgtxt ELSE f.sgtxt END AS sgtxt,
             CASE WHEN f.source = 'COPA' THEN f.awref ELSE '' END AS rbeln,
             CASE WHEN f.source = 'COPA' AND f.accasty = 'AO' AND COALESCE( s.prctr, '' ) <> ''
                  THEN s.prctr ELSE f.prctr END AS prctr,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.artnr, '' ) ELSE f.matnr END AS matnr,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.kndnr, '' ) ELSE f.kunnr END AS customer,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.kunwe, '' ) ELSE f.kunwe END AS kunwe,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.werks, '' ) ELSE f.werks END AS werks,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.vkorg, '' ) ELSE f.vkorg END AS vkorg,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.vtweg, '' ) ELSE f.vtweg END AS vtweg,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.spart, '' ) ELSE f.spart END AS spart,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.ww207, '' ) ELSE f.ww207 END AS ww207,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.ww214, '' ) ELSE f.ww214 END AS ww214,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.ww220, '' ) ELSE f.ww220 END AS ww220,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.ww223, '' ) ELSE f.ww223 END AS ww223,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.ww233, '' ) ELSE f.ww233 END AS ww233,
             CASE WHEN f.source <> 'COPA' THEN ''
                  WHEN f.accasty = 'AO'   THEN COALESCE( s.ww237, '' ) ELSE f.ww237 END AS ww237
        FROM :lt_flow AS f
        LEFT OUTER JOIN :lt_seg AS s
                     ON f.accasty = 'AO'
                    AND s.paobjnr = f.paobjnr
        LEFT OUTER JOIN :lt_orig_txt AS t
                     ON f.gh_flag    = 'X'
                    AND f.source     = 'FI'
                    AND t.belnr      = f.belnr
                    AND t.gjahr      = f.gjahr
                    AND t.expense_gl = f.expense_gl
                    AND t.kostl      = f.kostl
       WHERE f.source <> '';

    /* ------------------------------------------------------------------
       7. Derivations (TSD 7, from the BW views):
          profit center = cost center for listed document types (COPA flow)
          RPP category  = MARA /CCEJ/MARA_FIXED_VAL01 when a material exists, else WW223
          channel       = KNA1 /CCEJ/KNA1_FIXED_VALUE1 of the ship-to, else WW220
          brand         = WW237, else WW233
       ------------------------------------------------------------------ */
    lt_cc =
      SELECT DISTINCT blart FROM :it_cc_blart;

    lt_der =
      SELECT c.blart, c.source, c.expense_gl, c.belnr, c.gjahr, c.rbeln, c.kostl,
             c.sgtxt, c.hsl, c.customer, c.matnr, c.werks, c.vkorg, c.vtweg, c.spart,
             c.ww207, c.ww214, c.ww233,
             CASE WHEN c.source = 'COPA' AND cc.blart IS NOT NULL AND c.kostl <> ''
                  THEN c.kostl ELSE c.prctr END AS prctr,
             CASE WHEN c.matnr <> ''
                  THEN COALESCE( m."/CCEJ/MARA_FIXED_VAL01", '' ) ELSE c.ww223 END AS rppcat,
             CASE WHEN COALESCE( k."/CCEJ/KNA1_FIXED_VALUE1", '' ) <> ''
                  THEN k."/CCEJ/KNA1_FIXED_VALUE1" ELSE c.ww220 END AS channel,
             CASE WHEN c.ww237 <> '' THEN c.ww237 ELSE c.ww233 END AS ww237
        FROM :lt_char AS c
        LEFT OUTER JOIN :lt_cc AS cc
                     ON cc.blart = c.blart
        LEFT OUTER JOIN mara AS m
                     ON m.mandt = :iv_mandt
                    AND m.matnr = c.matnr
                    AND c.matnr <> ''
        LEFT OUTER JOIN kna1 AS k
                     ON k.mandt = :iv_mandt
                    AND k.kunnr = c.kunwe
                    AND c.kunwe <> '';

    /* ------------------------------------------------------------------
       8. Detail rows (TSD 5.5): sum per detail key, mapping as inner
          join, amounts in whole currency units, zero rows dropped
       ------------------------------------------------------------------ */
    lt_det0 =
      SELECT d.blart, d.source, d.expense_gl, d.belnr AS fi_docnr, d.gjahr, d.rbeln,
             d.prctr, d.kostl, d.rppcat, d.ww214 AS bac, d.channel, d.ww207 AS dealer,
             d.customer, d.matnr AS sku, d.werks, d.vkorg, d.vtweg, d.spart,
             d.ww233, d.ww237, d.sgtxt AS postxt,
             p.accural_gl_acc AS debit_gl, p.posting_gl_acc AS credit_gl,
             p.value_field, p.tax_code,
             SUM( CASE WHEN d.source = 'FI'   THEN d.hsl * :iv_factor ELSE 0 END ) AS cost,
             SUM( CASE WHEN d.source = 'COPA' THEN d.hsl * :iv_factor ELSE 0 END ) AS copa_cost,
             COUNT(*) AS line_cnt
        FROM :lt_der AS d
       INNER JOIN :lt_map AS p
               ON p.ref_gl_account = d.expense_gl
              AND p.source         = d.source
       -- selected document types (GH lines: type of the original document)
       WHERE d.blart IN ( SELECT blart FROM :it_sel_blart )
       GROUP BY d.blart, d.source, d.expense_gl, d.belnr, d.gjahr, d.rbeln, d.prctr,
                d.kostl, d.rppcat, d.ww214, d.channel, d.ww207, d.customer, d.matnr,
                d.werks, d.vkorg, d.vtweg, d.spart, d.ww233, d.ww237, d.sgtxt,
                p.accural_gl_acc, p.posting_gl_acc, p.value_field, p.tax_code;

    IF LENGTH( :iv_row_filter ) > 0 THEN
      lt_det0 = APPLY_FILTER( :lt_det0, :iv_row_filter );
    END IF;

    lt_detail =
      SELECT CAST( blart       AS NVARCHAR(2) )  AS blart,
             CAST( source      AS NVARCHAR(10) ) AS source,
             CAST( expense_gl  AS NVARCHAR(10) ) AS expense_gl,
             CAST( fi_docnr    AS NVARCHAR(10) ) AS fi_docnr,
             CAST( gjahr       AS NVARCHAR(4) )  AS gjahr,
             CAST( rbeln       AS NVARCHAR(10) ) AS rbeln,
             CAST( prctr       AS NVARCHAR(10) ) AS prctr,
             CAST( kostl       AS NVARCHAR(10) ) AS kostl,
             CAST( rppcat      AS NVARCHAR(3) )  AS rppcat,
             CAST( bac         AS NVARCHAR(7) )  AS bac,
             CAST( channel     AS NVARCHAR(3) )  AS channel,
             CAST( dealer      AS NVARCHAR(10) ) AS dealer,
             CAST( customer    AS NVARCHAR(10) ) AS customer,
             CAST( sku         AS NVARCHAR(40) ) AS sku,
             CAST( werks       AS NVARCHAR(4) )  AS werks,
             CAST( vkorg       AS NVARCHAR(4) )  AS vkorg,
             CAST( vtweg       AS NVARCHAR(2) )  AS vtweg,
             CAST( spart       AS NVARCHAR(2) )  AS spart,
             CAST( ww233       AS NVARCHAR(3) )  AS ww233,
             CAST( ww237       AS NVARCHAR(3) )  AS ww237,
             CAST( postxt      AS NVARCHAR(50) ) AS postxt,
             CAST( debit_gl    AS NVARCHAR(10) ) AS debit_gl,
             CAST( credit_gl   AS NVARCHAR(10) ) AS credit_gl,
             CAST( value_field AS NVARCHAR(30) ) AS value_field,
             CAST( tax_code    AS NVARCHAR(2) )  AS tax_code,
             CAST( ''          AS NVARCHAR(3) )  AS cal_rule,
             CAST( 0           AS DECIMAL(8,2) ) AS incident_per,
             CAST( cost        AS DECIMAL(15,0) ) AS cost,
             CAST( copa_cost   AS DECIMAL(15,0) ) AS copa_cost,
             CAST( 0           AS DECIMAL(15,0) ) AS support_fee,
             CAST( line_cnt    AS INTEGER )       AS line_cnt
        FROM :lt_det0
       WHERE ( source = 'FI'   AND cost      <> 0 )
          OR ( source = 'COPA' AND copa_cost <> 0 );

    /* ------------------------------------------------------------------
       9. Valid rates (TSD 6.1): single newest upload period <= run period,
          over all mapped accounts - independent of the account selection
       ------------------------------------------------------------------ */
    SELECT MAX( perio ) INTO lv_maxperio
      FROM "/CCBJI/T_SUP_FEE"
     WHERE mandt  = :iv_mandt
       AND perio <= :lv_perio
       AND racct IN ( SELECT ref_gl_account
                        FROM "/CCBJI/T_MAP_GL"
                       WHERE mandt = :iv_mandt );

    lt_rate =
      SELECT CAST( source  AS NVARCHAR(10) ) AS source,
             CAST( racct   AS NVARCHAR(10) ) AS racct,
             CAST( bac     AS NVARCHAR(7) )  AS bac,
             CAST( rppcat  AS NVARCHAR(3) )  AS rppcat,
             CAST( channel AS NVARCHAR(3) )  AS channel,
             CAST( kostl   AS NVARCHAR(10) ) AS kostl,
             incidence_per
        FROM "/CCBJI/T_SUP_FEE"
       WHERE mandt = :iv_mandt
         AND perio = :lv_maxperio;

    /* ------------------------------------------------------------------
       10. Rate lookup and fee per detail row
       ------------------------------------------------------------------ */
    CALL "/CCBJI/CL_SUPFEE_DATA=>CALC_RATES"(
           it_detail => :lt_detail,
           it_rate   => :lt_rate,
           et_detail => lt_calc );

    /* ------------------------------------------------------------------
       11. Aggregation to the requested level (TSD 5.7)
           S: document type, source, account, RPP category, channel, rule, %, credit account
           M: account, RPP category, bottler account, channel, rule, %, credit account
           A: document type, document, item text, account, RPP category, channel, rule, %, credit account
           D: detail rows
       ------------------------------------------------------------------ */
    IF :iv_level = 'D' THEN
      /* Detail: the rows of LT_CALC are already unique per detail key, so no
         further grouping; only the first rows in key order go to ABAP (top-k) */
      SELECT COUNT(*) INTO ev_total FROM :lt_calc;
      et_row =
        SELECT CAST( blart        AS NVARCHAR(2) )  AS blart,
               CAST( source       AS NVARCHAR(10) ) AS source,
               CAST( expense_gl   AS NVARCHAR(10) ) AS expense_gl,
               CAST( fi_docnr     AS NVARCHAR(10) ) AS fi_docnr,
               CAST( gjahr        AS NVARCHAR(4) )  AS gjahr,
               CAST( rbeln        AS NVARCHAR(10) ) AS rbeln,
               CAST( prctr        AS NVARCHAR(10) ) AS prctr,
               CAST( kostl        AS NVARCHAR(10) ) AS kostl,
               CAST( rppcat       AS NVARCHAR(3) )  AS rppcat,
               CAST( bac          AS NVARCHAR(7) )  AS bac,
               CAST( channel      AS NVARCHAR(3) )  AS channel,
               CAST( dealer       AS NVARCHAR(10) ) AS dealer,
               CAST( customer     AS NVARCHAR(10) ) AS customer,
               CAST( sku          AS NVARCHAR(40) ) AS sku,
               CAST( werks        AS NVARCHAR(4) )  AS werks,
               CAST( vkorg        AS NVARCHAR(4) )  AS vkorg,
               CAST( vtweg        AS NVARCHAR(2) )  AS vtweg,
               CAST( spart        AS NVARCHAR(2) )  AS spart,
               CAST( ww233        AS NVARCHAR(3) )  AS ww233,
               CAST( ww237        AS NVARCHAR(3) )  AS ww237,
               CAST( postxt       AS NVARCHAR(50) ) AS postxt,
               CAST( debit_gl     AS NVARCHAR(10) ) AS debit_gl,
               CAST( credit_gl    AS NVARCHAR(10) ) AS credit_gl,
               CAST( value_field  AS NVARCHAR(30) ) AS value_field,
               CAST( tax_code     AS NVARCHAR(2) )  AS tax_code,
               CAST( cal_rule     AS NVARCHAR(3) )  AS cal_rule,
               CAST( incident_per AS DECIMAL(8,2) ) AS incident_per,
               CAST( cost         AS DECIMAL(15,0) ) AS cost,
               CAST( copa_cost    AS DECIMAL(15,0) ) AS copa_cost,
               CAST( support_fee  AS DECIMAL(15,0) ) AS support_fee,
               CAST( line_cnt     AS INTEGER )      AS line_cnt
          FROM :lt_calc
         ORDER BY blart, source, expense_gl, fi_docnr, gjahr, rbeln, prctr, kostl, rppcat,
                  bac, channel, dealer, customer, sku, werks, vkorg, vtweg, spart, ww233,
                  ww237, postxt, debit_gl, credit_gl, value_field, tax_code, cal_rule,
                  incident_per
         LIMIT :iv_maxrec;
    ELSE
      lt_lvl =
        SELECT CASE WHEN :iv_level = 'M' THEN '' ELSE blart END AS blart,
               CASE WHEN :iv_level IN ( 'M', 'A' ) THEN '' ELSE source END AS source,
               expense_gl,
               CASE WHEN :iv_level IN ( 'D', 'A' ) THEN fi_docnr ELSE '' END AS fi_docnr,
               CASE WHEN :iv_level IN ( 'D', 'A' ) THEN gjahr ELSE '' END AS gjahr,
               CASE WHEN :iv_level = 'D' THEN rbeln ELSE '' END AS rbeln,
               CASE WHEN :iv_level = 'D' THEN prctr ELSE '' END AS prctr,
               CASE WHEN :iv_level = 'D' THEN kostl ELSE '' END AS kostl,
               rppcat,
               CASE WHEN :iv_level IN ( 'D', 'M' ) THEN bac ELSE '' END AS bac,
               channel,
               CASE WHEN :iv_level = 'D' THEN dealer ELSE '' END AS dealer,
               CASE WHEN :iv_level = 'D' THEN customer ELSE '' END AS customer,
               CASE WHEN :iv_level = 'D' THEN sku ELSE '' END AS sku,
               CASE WHEN :iv_level = 'D' THEN werks ELSE '' END AS werks,
               CASE WHEN :iv_level = 'D' THEN vkorg ELSE '' END AS vkorg,
               CASE WHEN :iv_level = 'D' THEN vtweg ELSE '' END AS vtweg,
               CASE WHEN :iv_level = 'D' THEN spart ELSE '' END AS spart,
               CASE WHEN :iv_level = 'D' THEN ww233 ELSE '' END AS ww233,
               CASE WHEN :iv_level = 'D' THEN ww237 ELSE '' END AS ww237,
               CASE WHEN :iv_level IN ( 'D', 'A' ) THEN postxt ELSE '' END AS postxt,
               CASE WHEN :iv_level = 'D' THEN debit_gl ELSE '' END AS debit_gl,
               credit_gl,
               CASE WHEN :iv_level = 'D' THEN value_field ELSE '' END AS value_field,
               CASE WHEN :iv_level = 'D' THEN tax_code ELSE '' END AS tax_code,
               cal_rule, incident_per, cost, copa_cost, support_fee, line_cnt
          FROM :lt_calc;

      lt_out =
        SELECT blart, source, expense_gl, fi_docnr, gjahr, rbeln, prctr, kostl, rppcat,
               bac, channel, dealer, customer, sku, werks, vkorg, vtweg, spart, ww233,
               ww237, postxt, debit_gl, credit_gl, value_field, tax_code, cal_rule,
               incident_per,
               SUM( cost )        AS cost,
               SUM( copa_cost )   AS copa_cost,
               SUM( support_fee ) AS support_fee,
               SUM( line_cnt )    AS line_cnt
          FROM :lt_lvl
         GROUP BY blart, source, expense_gl, fi_docnr, gjahr, rbeln, prctr, kostl, rppcat,
                  bac, channel, dealer, customer, sku, werks, vkorg, vtweg, spart, ww233,
                  ww237, postxt, debit_gl, credit_gl, value_field, tax_code, cal_rule,
                  incident_per;
      SELECT COUNT(*) INTO ev_total FROM :lt_out;

      et_row =
        SELECT CAST( blart        AS NVARCHAR(2) )  AS blart,
               CAST( source       AS NVARCHAR(10) ) AS source,
               CAST( expense_gl   AS NVARCHAR(10) ) AS expense_gl,
               CAST( fi_docnr     AS NVARCHAR(10) ) AS fi_docnr,
               CAST( gjahr        AS NVARCHAR(4) )  AS gjahr,
               CAST( rbeln        AS NVARCHAR(10) ) AS rbeln,
               CAST( prctr        AS NVARCHAR(10) ) AS prctr,
               CAST( kostl        AS NVARCHAR(10) ) AS kostl,
               CAST( rppcat       AS NVARCHAR(3) )  AS rppcat,
               CAST( bac          AS NVARCHAR(7) )  AS bac,
               CAST( channel      AS NVARCHAR(3) )  AS channel,
               CAST( dealer       AS NVARCHAR(10) ) AS dealer,
               CAST( customer     AS NVARCHAR(10) ) AS customer,
               CAST( sku          AS NVARCHAR(40) ) AS sku,
               CAST( werks        AS NVARCHAR(4) )  AS werks,
               CAST( vkorg        AS NVARCHAR(4) )  AS vkorg,
               CAST( vtweg        AS NVARCHAR(2) )  AS vtweg,
               CAST( spart        AS NVARCHAR(2) )  AS spart,
               CAST( ww233        AS NVARCHAR(3) )  AS ww233,
               CAST( ww237        AS NVARCHAR(3) )  AS ww237,
               CAST( postxt       AS NVARCHAR(50) ) AS postxt,
               CAST( debit_gl     AS NVARCHAR(10) ) AS debit_gl,
               CAST( credit_gl    AS NVARCHAR(10) ) AS credit_gl,
               CAST( value_field  AS NVARCHAR(30) ) AS value_field,
               CAST( tax_code     AS NVARCHAR(2) )  AS tax_code,
               CAST( cal_rule     AS NVARCHAR(3) )  AS cal_rule,
               CAST( incident_per AS DECIMAL(8,2) ) AS incident_per,
               CAST( cost         AS DECIMAL(15,0) ) AS cost,
               CAST( copa_cost    AS DECIMAL(15,0) ) AS copa_cost,
               CAST( support_fee  AS DECIMAL(15,0) ) AS support_fee,
               CAST( line_cnt     AS INTEGER )      AS line_cnt
          FROM :lt_out;
    END IF;

    /* ------------------------------------------------------------------
       12. Run log
       ------------------------------------------------------------------ */
    et_log =
      SELECT CAST( 'GH' AS NVARCHAR(5) )  AS kind,
             CAST( g.belnr AS NVARCHAR(20) ) AS key1,
             CAST( g.gjahr AS NVARCHAR(20) ) AS key2,
             CAST( 1 AS INTEGER )            AS cnt
        FROM :lt_gh AS g
       WHERE NOT EXISTS ( SELECT 1 FROM :lt_ghmap AS m
                           WHERE m.gh_belnr = g.belnr
                             AND m.gh_gjahr = g.gjahr )
      UNION ALL
      SELECT CAST( 'SEG' AS NVARCHAR(5) ),
             CAST( paobjnr AS NVARCHAR(20) ),
             CAST( '' AS NVARCHAR(20) ),
             CAST( cnt AS INTEGER )
        FROM :lt_seg_chk
      UNION ALL
      SELECT CAST( 'MAP' AS NVARCHAR(5) ),
             CAST( ref_gl_account AS NVARCHAR(20) ),
             CAST( source AS NVARCHAR(20) ),
             CAST( cnt AS INTEGER )
        FROM :lt_map_all
       WHERE rn = 1
         AND cnt > 1
         AND ref_gl_account IN ( SELECT DISTINCT expense_gl FROM :lt_flow )
      UNION ALL
      SELECT CAST( 'NOMAP' AS NVARCHAR(5) ),
             CAST( f.expense_gl AS NVARCHAR(20) ),
             CAST( f.source AS NVARCHAR(20) ),
             CAST( COUNT(*) AS INTEGER )
        FROM :lt_flow AS f
       WHERE f.source <> ''
         AND NOT EXISTS ( SELECT 1 FROM :lt_map AS p
                           WHERE p.ref_gl_account = f.expense_gl
                             AND p.source         = f.source )
       GROUP BY f.expense_gl, f.source
      UNION ALL
      SELECT CAST( 'NOSRC' AS NVARCHAR(5) ),
             CAST( expense_gl AS NVARCHAR(20) ),
             CAST( '' AS NVARCHAR(20) ),
             CAST( COUNT(*) AS INTEGER )
        FROM :lt_flow
       WHERE source = ''
       GROUP BY expense_gl;

  ENDMETHOD.


  METHOD calc_rates BY DATABASE PROCEDURE FOR HDB LANGUAGE SQLSCRIPT
                    OPTIONS READ-ONLY.

    /* Rate subsets, each unique on its lookup key (a join never multiplies rows) */

    -- Step 1: source + account + RPP category
    lt_s1 =
      SELECT source, racct, rppcat, MAX( incidence_per ) AS pct
        FROM :it_rate
       WHERE bac = '' AND channel = '' AND kostl = '' AND rppcat <> ''
       GROUP BY source, racct, rppcat;

    -- Step 2 / FI step 1: source + account + cost-center key (= profit center)
    lt_s2 =
      SELECT source, racct, kostl, MAX( incidence_per ) AS pct
        FROM :it_rate
       WHERE bac = '' AND channel = '' AND rppcat = '' AND kostl <> ''
       GROUP BY source, racct, kostl;

    -- Step 3: source + account + bottler account + channel
    lt_s3 =
      SELECT source, racct, bac, channel, MAX( incidence_per ) AS pct
        FROM :it_rate
       WHERE rppcat = '' AND kostl = '' AND bac <> '' AND channel <> ''
       GROUP BY source, racct, bac, channel;

    -- Step 4: account + channel, source not part of the key (as the BW program)
    lt_s4 =
      SELECT racct, channel, pct
        FROM ( SELECT racct, channel, incidence_per AS pct,
                      ROW_NUMBER() OVER ( PARTITION BY racct, channel
                                          ORDER BY CASE WHEN source = 'COPA' THEN 0 ELSE 1 END,
                                                   source ) AS rn
                 FROM :it_rate
                WHERE bac = '' AND rppcat = '' AND kostl = '' AND channel <> '' ) AS t
       WHERE rn = 1;

    -- Step 5 / FI step 2: source + account
    lt_s5 =
      SELECT source, racct, MAX( incidence_per ) AS pct
        FROM :it_rate
       WHERE bac = '' AND channel = '' AND rppcat = '' AND kostl = ''
       GROUP BY source, racct;

    lt_hit =
      SELECT d.blart, d.source, d.expense_gl, d.fi_docnr, d.gjahr, d.rbeln, d.prctr,
             d.kostl, d.rppcat, d.bac, d.channel, d.dealer, d.customer, d.sku, d.werks,
             d.vkorg, d.vtweg, d.spart, d.ww233, d.ww237, d.postxt, d.debit_gl,
             d.credit_gl, d.value_field, d.tax_code, d.cost, d.copa_cost, d.line_cnt,
             CASE WHEN d.source = 'COPA' THEN
                    CASE WHEN r1.racct IS NOT NULL THEN '027'
                         WHEN r2.racct IS NOT NULL THEN '049'
                         WHEN r3.racct IS NOT NULL THEN '028'
                         WHEN r4.racct IS NOT NULL THEN '029'
                         WHEN r5.racct IS NOT NULL THEN '030'
                         ELSE '' END
                  ELSE
                    CASE WHEN r2.racct IS NOT NULL THEN '048'
                         WHEN r5.racct IS NOT NULL THEN '026'
                         ELSE '' END
             END AS cal_rule,
             CASE WHEN d.source = 'COPA' THEN
                    CASE WHEN r1.racct IS NOT NULL THEN r1.pct
                         WHEN r2.racct IS NOT NULL THEN r2.pct
                         WHEN r3.racct IS NOT NULL THEN r3.pct
                         WHEN r4.racct IS NOT NULL THEN r4.pct
                         WHEN r5.racct IS NOT NULL THEN r5.pct
                         ELSE 0 END
                  ELSE
                    CASE WHEN r2.racct IS NOT NULL THEN r2.pct
                         WHEN r5.racct IS NOT NULL THEN r5.pct
                         ELSE 0 END
             END AS pct
        FROM :it_detail AS d
        LEFT OUTER JOIN :lt_s1 AS r1
                     ON d.source   = 'COPA'
                    AND r1.source  = d.source
                    AND r1.racct   = d.expense_gl
                    AND r1.rppcat  = d.rppcat
                    AND d.rppcat  <> ''
        LEFT OUTER JOIN :lt_s2 AS r2
                     ON r2.source  = d.source
                    AND r2.racct   = d.expense_gl
                    AND r2.kostl   = d.prctr
                    AND d.prctr   <> ''
        LEFT OUTER JOIN :lt_s3 AS r3
                     ON d.source   = 'COPA'
                    AND r3.source  = d.source
                    AND r3.racct   = d.expense_gl
                    AND r3.bac     = d.bac
                    AND r3.channel = d.channel
                    AND d.bac     <> ''
                    AND d.channel <> ''
        LEFT OUTER JOIN :lt_s4 AS r4
                     ON d.source   = 'COPA'
                    AND r4.racct   = d.expense_gl
                    AND r4.channel = d.channel
                    AND d.channel <> ''
        LEFT OUTER JOIN :lt_s5 AS r5
                     ON r5.source  = d.source
                    AND r5.racct   = d.expense_gl;

    /* fee x 100 is exact with 2 decimals; round half away from zero */
    lt_fee =
      SELECT h.*,
             CAST( CASE WHEN h.source = 'COPA' THEN h.copa_cost ELSE h.cost END * h.pct
                   AS DECIMAL(31,2) ) AS fee100
        FROM :lt_hit AS h;

    et_detail =
      SELECT blart, source, expense_gl, fi_docnr, gjahr, rbeln, prctr, kostl, rppcat,
             bac, channel, dealer, customer, sku, werks, vkorg, vtweg, spart, ww233,
             ww237, postxt, debit_gl, credit_gl, value_field, tax_code,
             CAST( cal_rule AS NVARCHAR(3) )  AS cal_rule,
             CAST( pct      AS DECIMAL(8,2) ) AS incident_per,
             cost,
             copa_cost,
             CAST( SIGN( fee100 )
                   * FLOOR( CAST( ABS( fee100 ) + 50 AS DECIMAL(31,2) )
                            / CAST( 100 AS DECIMAL(31,2) ) )
                   AS DECIMAL(15,0) ) AS support_fee,
             line_cnt
        FROM :lt_fee;

  ENDMETHOD.
ENDCLASS.
