# GAIL – GST Credit Note (Phase 1) – Technical Design

Requirement: *Issuance of GST Credit note for the sales under GAIL GSTN* (PC / polymer customers).
Inputs used: meeting 11.12.2026, GAIL BIS replies 1–3 (14–15.12.2026), PLANT.xlsx, system data
`GAIL_Consent_PlantSplit_Data.zip` and `GAIL_PlantSplit_Round2 (1).zip` (PDR client 300, 15.12.2026).

| Part | Content | Status |
|---|---|---|
| 1A | Consent screen: ZO uploads the customer's consent PDF to DMS and sets the BP flag | **Design final – program 1 built** |
| 1B | Plant split: opted-in customers get one ZP09 item per supplying plant | **Built – include YRV_GST_PLANT_SPLIT + YCIS_EXECUTE** |
| 1C | Credit-note print (YRVS005 / YRV_CREDIT_NOTE): sum of items + new layout | Design ready |
| 2 | GST credit note per GSTIN (IRN) | Later phase – not in this document |

---

## 0. APIs used and how each was confirmed

Every function module / class / table used by the new code is listed here. "GAIL code" = the
object is already called by a GAIL program in this repository, so it exists in PDR.

| Object | Used for | Confirmed by |
|---|---|---|
| `BAPI_DOCUMENT_CREATE2` (+ `BAPI_DOC_DRAW2`, `BAPI_DOC_FILES2`, `BAPI_DOC_DRAD`) | Create QAI document, attach PDF, link to customer | GAIL code `YRVR098_BG_DMS_UPLOAD`; OBJECTLINKS/`BAPI_DOC_DRAD` (OBJECTTYPE, OBJECTKEY) – SAP Community; object link KNA1 for QAI exists in DC10 (round 1, 1b) |
| `BAPI_TRANSACTION_COMMIT` / `_ROLLBACK` | One LUW for DMS + BP + log | GAIL code (YCIS_EXECUTE, YCIS_DISBURSE) |
| `CL_MD_BP_MAINTAIN=>MAINTAIN` (`CVIS_EI_EXTERN_T`, `BAPIRETM`) | Set KNA1-KATR10 through the Business Partner | Standard S/4HANA API (SAP Community / SAP notes); used in our other S/4 project code. **Check SE24 in PDR before activation (item V1).** |
| `CMD_EI_API=>INITIALIZE` | Reset customer API buffer between two customers | Called **dynamically** (`CALL METHOD ('CMD_EI_API')=>('INITIALIZE')`, CATCH) – activates even if absent |
| Field `KATR10` in customer central data of `CVIS_EI_EXTERN` | Consent flag | Not confirmed online → accessed with `ASSIGN COMPONENT 'KATR10'`, program activates either way; runtime error text if missing. **Check SE11 (item V2).** |
| `CVI_CUST_LINK`, `BUT000` | Customer → BP number / GUID | GAIL code (YCIS_VET, YCIS_MASTER_CHECK, N1) |
| `ENQUEUE_EXKNA1` / `DEQUEUE_EXKNA1` | Lock the customer during an action | Standard lock object EXKNA1 (se80.co.uk, SAP help) |
| `CL_GUI_FRONTEND_SERVICES` (`FILE_OPEN_DIALOG`, `GUI_UPLOAD`) | Pick and read the PDF | Class in GAIL code (YRVR169); methods standard |
| `REUSE_ALV_GRID_DISPLAY`, `GET_GLOBALS_FROM_SLVC_FULLSCR`, `POPUP_TO_CONFIRM`, `POPUP_GET_VALUES`, `F4IF_INT_TABLE_VALUE_REQUEST` | ALV, pop-ups, F4 | GAIL code (YCIS_*, YRVU001_*) |
| `YRVA_ZO_EMAIL`, `TVKBT`, `KNVV`, `KNA1` | Users / zones / customers | SE11 screenshots (round 1, item 4) and GAIL code |
| Parameter IDs `CV1`–`CV4` (DOKNR/DOKAR/DOKVR/DOKTL) for CV03N | Display the PDF | Not confirmed online. Harmless if wrong (CV03N opens on its first screen). **Check SE11 data element DOKNR (item V3).** |

**Deliberately not used:** `BAPI_DOCUMENT_DELETE` (signature could not be confirmed). Replace /
Delete therefore do **not** touch the old DMS document – it stays as audit trail; the log table
records that it is superseded / deleted. If GAIL wants the DMS deletion flag, CPC sets it in CV02N.

### Items to verify in PDR before activation
| # | Check | Where |
|---|---|---|
| V1 | Class `CL_MD_BP_MAINTAIN`, method `MAINTAIN` (I_DATA, I_TEST_RUN, E_RETURN) | SE24 |
| V2 | `CVIS_EI_EXTERN` → CUSTOMER → CENTRAL_DATA → CENTRAL → DATA / DATAX contain `KATR10` | SE11 |
| V3 | Data elements DOKNR/DOKAR/DOKVR/DOKTL_D: parameter IDs CV1/CV2/CV3/CV4 | SE11 → Further characteristics |
| V4 | TVK0 has value **X** for KATR10 (text "Opted for GST credit note") – config, GAIL BIS | SPRO / SM30 V_TVK0 |

---

## 1A. Consent screen – program `YRVR_GST_CONSENT`

### 1A.1 Business rules (GAIL replies 1 & 2)
- Input **Zone** = sales office (VKBUR). Only zones where the user is in `YRVA_ZO_EMAIL`
  with `YY_PURPOSE = 'PG'` and `YY_USNAM = SY-UNAME` (GAIL: "restrict users to their sales office").
- Customers of the zone: KNVV VKORG 5000, (VTWEG, SPART) = (10,20) or (20,20), VKBUR = zone,
  not flagged for deletion; KNA1-KTOKD in Z002 / Z007 (round 2: Z002 = 94 % of 1300). GAIL UAT 28.12.2026: Z003 (CS) left out; customers with an order block (KNA1-AUFSD, or KNVV-AUFSD on every sales area of the zone) left out unless already opted. Upload checks first that TVK0 has value X.
  All customers are shown, blocked ones included (order-block column for information).
- Status: KNA1-KATR10 = `X` → "Opted for GST credit note", else "Not Opted for GST credit note".
- One customer at a time; one PDF, max 150 KB (QAI limit 153,600 bytes), PDF only.
- Actions: **Upload** (opt in), **Replace PDF**, **Withdraw** (opt out), **Delete** (uploaded in
  error), **Display PDF**, **History**. Same ZO users for all actions. No validity date.
- Document number = DMS document number (QAI, internal numbering) = consent reference.

### 1A.2 Objects
| Object | Type | Detail |
|---|---|---|
| `YRVR_GST_CONSENT` | Report | Source: `YRVR_GST_CONSENT.abap` |
| `YRV_GSTCONS` | T-code | Report transaction → YRVR_GST_CONSENT, start screen 1000 |
| GUI status `STANDARD` | SE41 | see 1A.5 |
| `YRVA_GST_CONSENT` | Table | consent log (1A.3) |
| Data elements | SE11 | see 1A.3 |
| TVK0 value X | Config | V4 |

Names are proposals (YRV* as GAIL asked) – rename freely; tell me and I align the code.

### 1A.3 Table `YRVA_GST_CONSENT` (transparent, delivery class A, data class APPL1)
One row per action; the newest row (highest LOGNR) per customer is the current state.

| Field | Key | Data element | Type | Description |
|---|---|---|---|---|
| MANDT | ✔ | MANDT | CLNT 3 | Client |
| KUNNR | ✔ | KUNNR | CHAR 10 | Customer |
| LOGNR | ✔ | `YCIS_GST_LOGNR` | NUMC 4 | Log number per customer |
| VKBUR |   | VKBUR | CHAR 4 | Zone (sales office) |
| ACTION |   | `YCIS_GST_ACTION` | CHAR 1 | U Upload / R Replace / W Withdraw / D Delete (fixed values in domain) |
| CONSENT |   | `YCIS_GST_CONS` | CHAR 1 | Status after action: X = opted, blank = not opted |
| DOKAR |   | DOKAR | CHAR 3 | Document type (QAI) |
| DOKNR |   | DOKNR | CHAR 25 | Document number = consent reference |
| DOKVR |   | DOKVR | CHAR 2 | Version |
| DOKTL |   | DOKTL_D | CHAR 3 | Part |
| FILENAME |   | `YCIS_GST_FNAME` | CHAR 128 | Uploaded file name |
| FILESIZE |   | INT4 | INT4 | Bytes |
| REMARKS |   | `YCIS_GST_REMARK` | CHAR 100 | Reason (mandatory for W / D) |
| ERNAM |   | ERNAM | CHAR 12 | User |
| ERDAT |   | ERDAT | DATS | Date |
| ERZET |   | ERZET | TIMS | Time |

Domains: `YCIS_GST_ACTION` CHAR1 fixed values U/R/W/D; `YCIS_GST_CONS` CHAR1 values X/space;
`YCIS_GST_LOGNR` NUMC4; `YCIS_GST_FNAME` CHAR128 (lower case); `YCIS_GST_REMARK` CHAR100 (lower case).
No SM30 needed (written only by the program).

### 1A.4 Selection screen
| Field | Text | Notes |
|---|---|---|
| P_VKBUR | Zone (Sales Office) | obligatory; F4 = user's zones from YRVA_ZO_EMAIL + TVKBT text; default when the user has only one |
| S_KUNNR | Customer | optional |
| P_ALL / P_OPT / P_NOT | All / Opted / Not opted | radio buttons |

Text symbols: B01 "Selection", B02 "Consent status".

### 1A.5 GUI status `STANDARD` (SE41, copy of standard ALV status `STANDARD_FULLSCREEN` of SAPLKKBL)
Add application toolbar function codes:

| Fcode | Text | Icon |
|---|---|---|
| UPLD | Upload consent | ICON_IMPORT |
| REPL | Replace PDF | ICON_CHANGE |
| WDRW | Withdraw consent | ICON_REJECT |
| DELE | Delete consent | ICON_DELETE |
| DISP | Display PDF | ICON_DISPLAY |
| HIST | History | ICON_HISTORY |
| REFR | Refresh | ICON_REFRESH |

### 1A.6 Processing (each action = one LUW, customer locked with ENQUEUE_EXKNA1)
| Action | Allowed when | Steps |
|---|---|---|
| Upload | not opted | choose PDF → check extension / size / `%PDF` header → confirm → `BAPI_DOCUMENT_CREATE2` (QAI, auth. group = zone, storage Y_SD, appl. PDF, link KNA1) → `CL_MD_BP_MAINTAIN` KATR10 = X → insert log U → COMMIT |
| Replace | opted | as Upload but new QAI document; KATR10 unchanged; log R (old document stays, superseded) |
| Withdraw | opted | reason (pop-up) → KATR10 = blank → log W → COMMIT; document kept |
| Delete | opted | reason → KATR10 = blank → log D (consent uploaded in error) → COMMIT |
| Display | a document exists | CV03N with the latest DOKAR/DOKNR/DOKVR/DOKTL |
| History | always | pop-up list of all log rows of the customer |

Any error → `BAPI_TRANSACTION_ROLLBACK`, message, nothing saved. Before every action the
current KATR10 is read again from KNA1 (another user may have changed it).

---

## 1B. Plant split – built (include `YRV_GST_PLANT_SPLIT` + `YCIS_EXECUTE`)

### 1B.1 Rules (GAIL + system data)
- Only customers with KNA1-KATR10 = X. Others: ZP09 unchanged (one item).
- Built for the CIS workflow L3 (`YCIS_EXECUTE`: schemes M / Q / A / C / T / N).
  PSD (`YCIS_REB_EXECUTE`, scheme U) reuses the same include in a next step.
- L1–L6 screens unchanged – plant lines appear only in the ZP09 / G2.
- Plant quantity from **invoices** (invoice prevails over S922); plant = VBRP-WERKS
  (5011 is a profit centre, not a plant).
- Invoices: VBRK-KUNAG = customer, sales org 5000, FKDAT in the line's period,
  VBRK-FKSTO blank (cancelled invoices out), VBRP-KONDM in the line's **discounted grades**
  (YCIS_APPRVL_GRD rows with REBATE_VAL ≠ 0; none staged → all YRVA_GRADE_CISD grades).
  Quantity in TO (KG ÷ 1000; any other unit → no split, note on the line).
- Draft billing documents are left out (VBRK-DRAFT blank, as in N1).
- Billing types from SM30 table `YRVA_GST_BILTYP` (sign + / –).
- Reconciliation note: if the invoice total differs from the lifting of the same discounted
  grades (Σ YCIS_APPRVL_GRD-LFT_QTY with REBATE_VAL ≠ 0; no grade rows → YCIS_APPRVL-LFT_QTY,
  individual lines only) the Remarks say "invoice qty … differs from lifted qty … – check
  YRVA_GST_BILTYP". Typical cause: a billing type or channel missing from YRVA_GST_BILTYP.

**Deviations from GAIL's mail answers (to confirm):**
- Billing types (GAIL 16.12.2026, corrects the 14.12 list): **ZP01** sale from Pata, **ZP06** sale
  from CS warehouse, **ZFST** sale from GAIL-owned warehouse; returns **RE**. **Not ZP02** (stock
  transfer). ZFST has no documents in PDR yet – its channel is assumed 10; add ZFST/20 in SM30 if
  QAR shows channel 20.
- DMS customer link: GAIL answered "No"; the document is linked to KNA1 because QAI is customised
  with that object link only. Remove if GAIL insists.
- Radio button: the list uses a checkbox column with "exactly one row" enforced.
- PSD rebate is in GAIL's scope list; parked for now – PSD orders stay single-item.
- Phase boundary: Phase 1 = rebate order split by plant (+ L6 able to handle several G2s).
  GST tax / IRN, CS lines as commercial credit and the new print formats are Phase 2.

### 1B.2 Calculation
```
net_qty(p)    = Σ invoice qty (+) − Σ return qty (−) per plant; plants ≤ 0 dropped
share_qty(p)  = ELIG_QTY   × net_qty(p) / Σ net_qty
amount(p)     = REBATE_VAL × net_qty(p) / Σ net_qty
target_qty(p) = TARGET_QTY × net_qty(p) / Σ net_qty      (BAPI quantity, same scale as today)
cd_value(p)   = CD_VALUE   × net_qty(p) / Σ net_qty      (BAPI value,    same scale as today)
rounding      : remainder of all four goes to the plant with the largest net_qty,
                so the totals equal the approved line exactly
no invoices   : one item as today + note in Remarks
```
Example (GAIL requirement): lifted 200 MT = 125 MT plant A + 75 MT plant B, eligible 180 MT
→ A 180 × 125/200 = 112.5 MT, B 180 × 75/200 = 67.5 MT; the amount in the same proportion.

### 1B.3 Objects
| Object | Type | Detail |
|---|---|---|
| `YRV_GST_PLANT_SPLIT` | Include (SE38, type I) | FORMs `gst_plant_split`, `gst_fill_items`, `gst_split_save` (L3); `gst_cn_save`, `gst_cn_read` (L6) |
| `YCIS_EXECUTE` | Changed (base: branch `claude/yrvg004-23-sync-status-t2y07m`, commit 18970df) | `INCLUDE yrv_gst_plant_split`; `create_order` builds one item per plant; after the order: `gst_split_save`; Remarks show "Plant split: n plant(s)" |
| `YCIS_DISBURSE` | Changed (base: same branch, commit 18970df) | `INCLUDE yrv_gst_plant_split`; all G2s of the order taken (see 1B.7) |
| `YRVA_GST_BILTYP` | Table + SM30 | billing types that count |
| `YRVA_GST_PLSPLIT` | Table | plant lines per rebate order |

**Table `YRVA_GST_BILTYP`** (delivery class C, SM30 maintenance view / generator, auth group &NC&)

| Field | Key | Type | Description |
|---|---|---|---|
| MANDT | ✔ | MANDT | Client |
| FKART | ✔ | FKART | Billing type |
| VTWEG | ✔ | VTWEG | Distribution channel |
| SIGN |   | CHAR 1 (`YCIS_GST_SIGN`, values + / −) | + invoice, − return |
| ACTIVE |   | FLAG | X = used |

Initial entries (GAIL 16.12.2026): `ZP01 10 + X`, `ZP06 20 + X`, `ZFST 20 + X` (GAIL 21.12.2026), `RE 10 − X`, `RE 20 − X`.
**Not** ZP02/40 (stock transfer to CS). Further types/channels: SM30 only, no code change.
ZP06 invoices carry the CS plant (51xx/52xx) – those plants must be allowed for 5000/10 (TVKWZ),
else the L3 pre-check stops the order.

**N1 (L1) column "GST CN Consent"** (GAIL 16.12.2026: wanted): `YRVG004_QAIS_EXECUTE_N1`, field
`GST_CONS` (CHAR 3, 'Yes') added at the end of the five list tables, one field-catalogue entry,
FORM `fill_gst_consent` (one KNA1 read for all listed customers, KATR10 = X). Base: branch
`claude/yrvg004-23-sync-status-t2y07m`, commit 18970df.

**Table `YRVA_GST_PLSPLIT`** (delivery class A)

| Field | Key | Type | Description |
|---|---|---|---|
| MANDT | ✔ | MANDT | Client |
| VBELN | ✔ | VBELN_VA | Rebate order (ZP09) |
| WERKS | ✔ | WERKS_D | Plant |
| POSNR |   | POSNR_VA | ZP09 item |
| KUNNR |   | KUNNR | Customer |
| QAIS_NO |   | as YCIS_APPRVL-QAIS_NO | CIS number |
| SCHEME_TYPE |   | as YCIS_APPRVL-SCHEME_TYPE | Scheme |
| PERIOD_FROM / PERIOD_TO |   | DATS | Period |
| INV_QTY / RET_QTY / NET_QTY / SHARE_QTY |   | `YCIS_GST_QTY` DEC 15,3 | MT |
| AMOUNT |   | `YCIS_GST_AMT` DEC 15,2 | Split amount (Rs.) |
| ORD_NETWR |   | `YCIS_GST_AMT` DEC 15,2 | Item net value SAP calculated |
| ERNAM / ERDAT |   | ERNAM / ERDAT | Created by / on |
| CN_DOC |   | VBELN_VF | G2 credit note of this plant (filled at L6) |
| VTWEG |   | VTWEG | Distribution channel of this rebate order |
| KVGR2 |   | KVGR2 | Customer group of the approval line (completes its key) |
| MAIN_VBELN |   | VBELN_VA | Order stored on YCIS_APPRVL for the line; blank = Execute did not finish |

### 1B.4 ZCMU on a multi-item order – switch `GC_GST_CND_MODE` in the include
| Value | Behaviour |
|---|---|
| `I` (delivered) | Header ZCMU cleared; each item gets ZCMU = its `cd_value` through BAPIITEMIN COND_TYPE / COND_VALUE (filled with ASSIGN COMPONENT – if the fields do not exist the program falls back to `H` and says so). Nothing is left to SAP's distribution. |
| `H` | Header ZCMU as today. ZCMU is a fixed amount (test order 29484833: 37,500 for 25 TO); unless it is a group condition SAP copies the **full** amount to every item. Use only after the QAR test proves the distribution. |

**Safety net (both modes):** `gst_order_check`, called in `YCIS_DISBURSE` before billing – for an
order with rows in YRVA_GST_PLSPLIT, Σ VBAP-NETWR must equal YCIS_APPRVL-REBATE_VAL (± Rs. 1).
If not, no credit note is created, the line stays Pending L6 with the two values in Remarks; L6
rejects it and the order is created again. Open in QAR: whether item COND_VALUE needs the same
÷ 10 scaling as header CD_VALUE1 (the split shares CD_VALUE, so it is passed scaled).

**Pre-check (`gst_plant_check`, before the BAPI):** for each split plant the material must exist in
MARC (not flagged for deletion), the plant must be in TVKWZ for the order's sales org /
channel (ZP09 is 5000/10 – CS plants sell on channel 20, so GAIL must assign them to 5000/10),
and the plant must have a business place (T001W-J_1BBRANCH; blank today for 5090, 5138–5140,
5600–5603). Any failure → no order, the line stays Pending L3 with Remarks "Order creation failed:
GST plant split: Plant 5195: material … not set up in plant (MM01); … maintain and run again".

After every split order `gst_split_save` compares each item's VBAP-NETWR with the split amount;
a difference > Rs. 1 is written to Remarks ("CHECK: item values differ …") and is visible in
YRVA_GST_PLSPLIT-ORD_NETWR. **The QAR test decides H or I.**

### 1B.5 Before testing in QAR
| # | Check | Where |
|---|---|---|
| V5 | Material `REBATE(POLYMER)` exists in the plants that will appear (5010, GAIL depots, CS plants 51xx/52xx) – otherwise the order fails with "material not maintained in plant" | MARC / MM03 |
| V8 | Every plant that can appear is allowed for sales org 5000 / the ZP09 distribution channel | TVKWZ (SPRO: assign sales org – distribution channel – plant) |
| V6 | BAPIITEMIN has fields ITM_NUMBER, PLANT, TARGET_QTY (and COND_TYPE / COND_VALUE for mode I) | SE11 |
| V7 | Item category G2N / ZCMU: how a header ZCMU is distributed on several items | V/06 ZCMU, test order |

### 1B.6 QAR test cases
1. Opted customer, invoices from one plant → one item, plant filled, value = approved.
2. Opted customer, invoices from 2 plants (e.g. 5010 + a CS plant) → 2 items, quantities/values
   in proportion; check G2 at L6 has 2 items and the same total.
3. Opted customer with an RE return in the period → the plant quantity is reduced.
4. Not-opted customer → one item, exactly as before.
5. Opted customer, no invoice in the period (group member) → one item + note.
6. Mode H vs mode I on case 2 → compare YRVA_GST_PLSPLIT-AMOUNT with ORD_NETWR.

### 1B.7 L6 – one credit note per GSTIN (`YCIS_DISBURSE`)
The business place (VBRK-BUPLA) is a billing header field taken from the plant, and GST needs one
document per GSTIN. A split ZP09 with plants in different GSTINs (e.g. 5010 UP + 5190 Karnataka) is
therefore billed into **several G2s** by `BAPI_BILLINGDOC_CREATEMULTIPLE` (unchanged: only the
order number is passed, so all items are billed).
- `post_disbursement` takes every distinct BILL_DOC from the SUCCESS table (before: only row 1).
  The first stays in YCIS_APPRVL-CN_DOC; each one is written on its plant rows in
  YRVA_GST_PLSPLIT-CN_DOC (`gst_cn_save`, plant = VBRP-WERKS of the G2). The accounting document
  is read for each; any not posted are named in Remarks.
- Run again on a line that already has CN_DOC → the other G2s are read back (`gst_cn_read`).
- Every G2 gets the G/L text (`set_gl_text`) and its own customer e-mail (`send_cn_mail`).
- Remarks: "Posted - n Credit Notes created (one per GSTIN) …" when n > 1.
- `send_cn_mail`: PDF quantity = **sum** of FKIMG of all items of the G2 (before: item 1 only).
- CN_DOC is a new field, so it is filled with ASSIGN COMPONENT: the program activates even before
  the field is added (the G2 numbers are then not stored per plant).

QAR test 7: opted customer with invoices from 5010 and 5190 → L6 gives 2 G2s (UP / KAR GSTIN),
both posted, both e-mailed, CN_DOC filled on both plant rows, each PDF shows its own quantity.
If PDR puts both plants in one business place, one G2 with 2 items is created – also correct.

## 1C. Credit-note print `YRVS005_CREDIT_NOTE` / `YRV_CREDIT_NOTE`
- Quantity: **sum** of all VBRP items (today only the first item is read). **Done 16.12.2026** in `YRVS005_CREDIT_NOTE.abap` (two-line change, see `GAIL_GST_CN_PHASE1_COPY_TO_SYSTEM.md`). The points below (layout, scheme text) are Phase 2.
- New layout per GAIL draft: Group/lifted Qty | Total Eligible Qty | Qty for credit Note | Discount Rate.
- Scheme description: new text table instead of the hard-coded REB_COND list (PE08, ZMIS, ZQIS,
  ZAMS, PE07, PE09, ZSTR … print empty today).
- Plant lines are **not** printed (GAIL: not shown) – total only.

### 1B.8 One rebate order per distribution channel (GAIL 21.12.2026)
GAIL: C&F plants are allowed for sale only on channel 20; ZFST is channel 20. The rebate order of
the CIS line is on channel 10, so a C&F plant cannot be an item of it. Decision: split by channel.

- `gst_plant_split` gives each plant a channel: the channel of the approval line if TVKWZ allows the
  plant for it, else the channel of the plant's invoices (largest quantity first). Item numbers
  restart at 10 in each channel.
- L3 (`create_order`): one ZP09 per channel (`gst_channels`, approval channel last). Header channel
  and, in mode H, header ZCMU = share of that channel (`gst_group_values`). Each order gets its own
  VBKD period and YRVA_REBATE row (share figures) and is committed at once.
- Main order = order of the approval's channel, else the last one. Only the main order is on
  YCIS_APPRVL / YCIS_APPRVL_GRD / CIS master; the others point to it through
  YRVA_GST_PLSPLIT-MAIN_VBELN (`gst_split_link`, set when all channels are done). Remarks list all.
- A later channel fails: the line stays at L3 with "Channel nn: <SAP message>"; the orders already
  created keep MAIN_VBELN blank and are taken again by the next Execute (`gst_orders_pending`) if
  their value still equals the channel share; otherwise they are set aside and named in Remarks.
- L6: `gst_orders_get` returns main + other orders; all are checked (exists, no billing block),
  the value check adds them up, one BAPI_BILLINGDOC_CREATEMULTIPLE call bills all, CN_DOC is
  written per order.
- L2, L4, L5 and YRVG052 show the main order only (unchanged programs).
- Not verified in the system: ZP09 for sales area 5000/20 (TVAKZ), customer and REBATE(POLYMER)
  for 5000/20. If missing, SAP's message appears with "Channel 20:".
