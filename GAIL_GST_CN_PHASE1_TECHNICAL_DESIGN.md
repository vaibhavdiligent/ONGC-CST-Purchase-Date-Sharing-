# GAIL – GST Credit Note (Phase 1) – Technical Design

Requirement: *Issuance of GST Credit note for the sales under GAIL GSTN* (PC / polymer customers).
Inputs used: meeting 11.12.2026, GAIL BIS replies 1–3 (14–15.12.2026), PLANT.xlsx, system data
`GAIL_Consent_PlantSplit_Data.zip` and `GAIL_PlantSplit_Round2 (1).zip` (PDR client 300, 15.12.2026).

| Part | Content | Status |
|---|---|---|
| 1A | Consent screen: ZO uploads the customer's consent PDF to DMS and sets the BP flag | **Design final – program 1 built** |
| 1B | Plant split: opted-in customers get one ZP09 item per supplying plant | Design ready, build next |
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
  not flagged for deletion; KNA1-KTOKD in Z002 / Z003 / Z007 (round 2: Z002 = 94 % of 1300).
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
| LOGNR | ✔ | `YYGST_LOGNR` | NUMC 4 | Log number per customer |
| VKBUR |   | VKBUR | CHAR 4 | Zone (sales office) |
| ACTION |   | `YYGST_ACTION` | CHAR 1 | U Upload / R Replace / W Withdraw / D Delete (fixed values in domain) |
| CONSENT |   | `YYGST_CONSENT` | CHAR 1 | Status after action: X = opted, blank = not opted |
| DOKAR |   | DOKAR | CHAR 3 | Document type (QAI) |
| DOKNR |   | DOKNR | CHAR 25 | Document number = consent reference |
| DOKVR |   | DOKVR | CHAR 2 | Version |
| DOKTL |   | DOKTL_D | CHAR 3 | Part |
| FILENAME |   | `YYGST_FNAME` | CHAR 128 | Uploaded file name |
| FILESIZE |   | INT4 | INT4 | Bytes |
| REMARKS |   | `YYGST_REMARK` | CHAR 100 | Reason (mandatory for W / D) |
| ERNAM |   | ERNAM | CHAR 12 | User |
| ERDAT |   | ERDAT | DATS | Date |
| ERZET |   | ERZET | TIMS | Time |

Domains: `YYGST_ACTION` CHAR1 fixed values U/R/W/D; `YYGST_CONSENT` CHAR1 values X/space;
`YYGST_LOGNR` NUMC4; `YYGST_FNAME` CHAR128 (lower case); `YYGST_REMARK` CHAR100 (lower case).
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

## 1B. Plant split – design (to build after 1A)

### 1B.1 Rules (GAIL + system data)
- Only customers with KNA1-KATR10 = X. Others: ZP09 unchanged (one item).
- Applies to all schemes that create ZP09 (CIS M/Q/A, SMD T, Addl CIS N; PSD U after check).
- L1–L6 unchanged – plant lines appear only in the ZP09 and the credit note.
- Plant quantity from **invoices** (GAIL: invoice prevails over S922); plant = VBRP-WERKS
  (5011 is a profit centre, not a plant).
- Invoice billing types kept in a new config table (GAIL to confirm ZP06):

  **`YRVA_GST_BILTYP`** (SM30): MANDT, FKART (key), VTWEG (key), SIGN (+/–), ACTIVE.
  Initial rows: ZP01/10 +, RE/10 –, RE/20 –. **ZP02/40 excluded** (stock transfer to CS).
  ZP06/20 to be added once GAIL confirms. Cancelled invoices (VBRK-FKSTO = X) and S1 are excluded.
- Same customer, same period (PERIOD_FROM–TO of YCIS_APPRVL), sales org 5000, division 20,
  the scheme's grades (same KONDM set the scheme used), sold-to = the customer.

### 1B.2 Calculation
```
plant_qty(p)  = Σ invoice qty (+) − Σ returns (−) per VBRP-WERKS
share_qty(p)  = ELIG_QTY × plant_qty(p) / Σ plant_qty      (3 decimals)
amount(p)     = share_qty(p) × rate,  rate = REBATE_VAL / ELIG_QTY
rounding      : the remainder of qty and amount goes to the largest plant, so the
                totals equal the approved ELIG_QTY / REBATE_VAL exactly
no invoices   : one item on the current plant (as today) + warning in Remarks
```

### 1B.3 Changes
| Object | Change |
|---|---|
| New FM / class `YRV_GST_PLANT_SPLIT` | input customer, period, elig qty, value, grades → plant lines |
| New table `YRVA_GST_PLSPLIT` | ZP09 VBELN, POSNR, WERKS, KUNNR, period, INV_QTY, SHARE_QTY, AMOUNT (audit, print, Phase 2) |
| YCIS_EXECUTE `create_order` (L3) and YCIS_REB_EXECUTE | opted customer → one item per plant (ITEM-PLANT, TARGET_QTY, item condition) instead of one item |
| YCIS_DISBURSE (L6) | no change – billing copies all items into the G2 |

**Open technical check (B1):** the ZP09 today carries ZCMU as a *header* condition. With several
items I need either item-level ZCMU (check `BAPIITEMIN` cond fields) or header ZCMU distributed by
quantity (check V/06 ZCMU). Test in QAR with one 2-plant order before building.

## 1C. Credit-note print `YRVS005_CREDIT_NOTE` / `YRV_CREDIT_NOTE`
- Quantity: **sum** of all VBRP items (today only the first item is read).
- New layout per GAIL draft: Group/lifted Qty | Total Eligible Qty | Qty for credit Note | Discount Rate.
- Scheme description: new text table instead of the hard-coded REB_COND list (PE08, ZMIS, ZQIS,
  ZAMS, PE07, PE09, ZSTR … print empty today).
- Plant lines are **not** printed (GAIL: not shown) – total only.
