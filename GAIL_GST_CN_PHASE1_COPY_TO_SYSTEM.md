# GAIL – GST Credit Note Phase 1 (CIS) – What to Copy / Create in SAP

Checklist to move the CIS part of Phase 1 into the system and send it for testing.
Do the steps **in order** – the programs will not activate until the tables exist.
Field-level detail is in `GAIL_GST_CN_PHASE1_TECHNICAL_DESIGN.md` (sections named below).
All source files are on branch `claude/nice-einstein-o8ig5u`.

Not in this delivery: PSD rebate (`YCIS_REB_*`, parked) and the Phase 2 credit note
(GST amounts, IRN, new print layout).

---

## STEP 1 – Data elements / domains (SE11)

| Data element | Type | Used in |
|---|---|---|
| `YCIS_GST_LOGNR` | NUMC 4 | YRVA_GST_CONSENT |
| `YCIS_GST_ACTION` | CHAR 1, fixed values U / R / W / D | YRVA_GST_CONSENT |
| `YCIS_GST_CONS` | CHAR 1, values X / blank | YRVA_GST_CONSENT |
| `YCIS_GST_FNAME` | CHAR 128, lower case | YRVA_GST_CONSENT |
| `YCIS_GST_REMARK` | CHAR 100, lower case | YRVA_GST_CONSENT |
| `YCIS_GST_SIGN` | CHAR 1, fixed values + / − | YRVA_GST_BILTYP |
| `YCIS_GST_QTY` | DEC 15,3 | YRVA_GST_PLSPLIT |
| `YCIS_GST_AMT` | DEC 15,2 | YRVA_GST_PLSPLIT |

## STEP 2 – Tables (SE11)

| # | Table | Delivery class | Fields | SM30 |
|---|---|---|---|---|
| 1 | `YRVA_GST_CONSENT` | A | design doc 1A.3 | no |
| 2 | `YRVA_GST_BILTYP` | C | design doc 1B.3 | **yes** – generate maintenance (auth group &NC&) |
| 3 | `YRVA_GST_PLSPLIT` | A | design doc 1B.3, **including fields `CN_DOC` (VBELN_VF), `VTWEG`, `KVGR2`, `MAIN_VBELN` (VBELN_VA) at the end** | no |

## STEP 3 – Settings

| # | Where | Entry |
|---|---|---|
| 1 | SM30 `YRVA_GST_BILTYP` | `ZP01 / 10 / + / X` – sale from Pata |
| 2 | SM30 `YRVA_GST_BILTYP` | `ZP06 / 20 / + / X` – sale from C&F warehouse |
| 3 | SM30 `YRVA_GST_BILTYP` | `ZFST / 20 / + / X` – sale from GAIL-owned warehouse (GAIL 21.12.2026: channel 20) |
| 4 | SM30 `YRVA_GST_BILTYP` | `RE / 10 / − / X` – return |
| 5 | SM30 `YRVA_GST_BILTYP` | `RE / 20 / − / X` – return |
| 6 | Customer attribute 10 (table TVK0 / TVK0T) | value `X`, text "Opted for GST credit note" |

Do **not** enter ZP02 (stock transfer).

## STEP 4 – Programs (SE38) – activate in this order

| # | Object | Type | Action | Source file |
|---|---|---|---|---|
| 1 | `YRV_GST_PLANT_SPLIT` | Include (type I) | Create, paste | `YRV_GST_PLANT_SPLIT.abap` |
| 2 | `YCIS_EXECUTE` | Report (exists) | Replace source | `YCIS_EXECUTE.abap` |
| 3 | `YCIS_DISBURSE` | Report (exists) | Replace source | `YCIS_DISBURSE.abap` |
| 4 | `YRVG004_QAIS_EXECUTE_N1` | Report (exists) | Replace source | `YRVG004_QAIS_EXECUTE_N1.abap` |
| 5 | `YRVR_GST_CONSENT` | Report (new) | Create, paste | `YRVR_GST_CONSENT.abap` |
| 6 | `YRVS005_CREDIT_NOTE` | Print program (exists) | Apply the one change below | `YRVS005_CREDIT_NOTE.abap` |

Before replacing 2–4: compare the system version with the repository base (CIS branch
`claude/yrvg004-23-sync-status-t2y07m`, commit 18970df). If the system has later changes,
tell me and I merge them – do not overwrite.

**Change in `YRVS005_CREDIT_NOTE`** (apply by hand; the repository file was built from an
export and should not be pasted over the system version without comparing):
1. In the DATA list add `W_FKIMG_IT LIKE VBRP-FKIMG,` after `W_FKIMG`.
2. Replace the VBRP select (`... UP TO 1 ROWS ...`) by:
   ```abap
   CLEAR W_FKIMG.
   SELECT AUBEL FKIMG VKBUR INTO (W_AUBEL,W_FKIMG_IT,W_VKBUR) FROM VBRP
   WHERE vbeln = w_bill ORDER BY PRIMARY KEY .
     W_FKIMG = W_FKIMG + W_FKIMG_IT.
   ENDSELECT.
   ```
Effect: the printed quantity is the total of all items of the credit note. A credit
note with one item prints exactly as before.

## STEP 5 – GUI status and T-code for the consent screen

| # | Object | Action |
|---|---|---|
| 1 | GUI status `STANDARD` in `YRVR_GST_CONSENT` (SE41) | Copy status `STANDARD_FULLSCREEN` of program `SAPLKKBL`, add function codes `UPLD REPL WDRW DELE DISP HIST REFR` (design doc 1A.5) |
| 2 | T-code `YRV_GSTCONS` (SE93) | Report transaction → `YRVR_GST_CONSENT` |

The other programs keep their existing GUI status and T-codes.

## STEP 6 – Checks in the system before testing

| # | Check | Where |
|---|---|---|
| V1 | Class `CL_MD_BP_MAINTAIN` exists | SE24 |
| V2 | Field KATR10 is in the customer central data of `CVIS_EI_EXTERN` | SE11 |
| V3 | Parameter IDs CV1–CV4 open the document in CV03N | test "Display" on the consent screen |
| V5 | Material `REBATE(POLYMER)` exists in every plant that can supply | MARC / MM03 |
| V6 | `BAPIITEMIN` has `ITM_NUMBER`, `PLANT`, `TARGET_QTY`, `COND_TYPE`, `COND_VALUE` | SE11 |
| V7 | Condition ZCMU: calculation type, group condition, header / item | V/06 |
| V8 | Every supplying plant is allowed for 5000 / channel 10 **or** its own sales channel (C&F plants: 20) and has a business place | TVKWZ, T001W |
| V9 | For channel 20 orders: order type ZP09 allowed for sales area 5000/20; customer and material REBATE(POLYMER) set up for 5000/20 | TVAKZ, KNVV, MVKE |

## STEP 7 – Tests in QAR

| # | Case | Expected |
|---|---|---|
| 1 | Consent screen: upload, replace, withdraw, display, history | KATR10 set / cleared; PDF opens; history complete |
| 2 | YRVG004 with a consented and a non-consented customer | Column "GST CN Consent" = Yes only for the consented one |
| 3 | Consented customer, one plant, through L1–L6 | One item with plant; order value = approved; one credit note |
| 4 | Consented customer, Pata + C&F plant (e.g. 30475) | Two rebate orders: channel 10 (Pata) and channel 20 (C&F); Remarks name both; total of both = approved; YRVA_GST_PLSPLIT filled, MAIN_VBELN = order on the CIS line. L6 posts a credit note for each |
| 4a | Consented customer, C&F only (e.g. 28767) | One rebate order on channel 20 |
| 5 | Consented customer, plants in two states | Credit note per business place; each posted, e-mailed, CN_DOC filled |
| 6 | Consented customer with an RE return | Returning plant's share reduced |
| 7 | Non-consented customer | Exactly as today |
| 8 | Plant without material / not allowed for 5000/10 | No order; Remarks name the plant |
| 9 | Item amount: compare YRVA_GST_PLSPLIT-AMOUNT with ORD_NETWR on case 4 | Equal. If 10× off → tell me (scaling of the item amount) |
| 10 | Print ZPCR for a credit note with two items | Quantity = total of both items |

If case 9 fails, L6 refuses to post the order ("value … is not the approved discount"),
so no wrong credit note can be created.
