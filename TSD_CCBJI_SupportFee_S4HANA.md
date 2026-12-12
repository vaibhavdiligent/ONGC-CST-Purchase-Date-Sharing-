# Technical Specification Document
## Accounts PL Support Fee Calculation & Posting — S/4HANA Re-implementation

| | |
|---|---|
| Program | `/CCBJI/RUFIGLR_REPORTING_SUPP` |
| Transaction | `/CCBJI/RURGL_REPSUPP` (new) |
| RICEF | GAP-1000002273 |
| Company Code | 7827 (BJI); TVARVC also holds 7830 |
| Package | `/CCBJI/SUPPFEE` — every object in the `/CCBJI/` namespace, no Z or Y |
| Based on | FS_SupportFee_S4HANA_v1.4.docx, answered functional questionnaire, mails of 24.11.2026, legacy BW program `ZBW_RUFIGLR_REPORTING_SUPP`, the 8 BW HANA procedures, the complete BW views `ZJ_SUPPORT_FEE_CF_001` / `_CF_TYPE_F_001` / `_CF_PRCTR_02`, ECC posting program `/CCBJI/RUFIGLR_SUPPFI_POST`, S/4 data checks of 02.12.2026 |
| Status | **v1.4 — design reviewed against real data and re-cut for heavy load. No code written yet.** |
| Author | Claude (Diligent Consulting) — reviewed by Vaibhav Maheshwari |

**What changed in v1.4** (v1.3 is superseded in these points):

* Data layer: one database pass over ACDOCA; the six BW branches and the FI/COPA de-duplication collapse into a line-type rule (§5.2).
* The % lookup and the fee rounding now run **inside the database**, not in ABAP (§6).
* Rate validity = the BW rule (single newest upload period), not per combination (§6.1).
* Profit center, brand and RPP category rules corrected from the complete BW views (§7).
* KAM step, KAM table and CDS views dropped (§2, §14).
* Posting is restartable and protected by a posting worklist, a run lock and an atomic status update (§10).
* COPA result table `/CCBJI/T_SF_COPA` is in scope (§3.1).
* Amount scale for JPY defined (§6.3).

---

## 1. Architecture summary

BW today: HANA calculation views → staging procedure → BW ABAP → text file → ECC posting job.
S/4: **one report, one database procedure, one posting module.**

```
Selection screen
      |
      v
AMDP /CCBJI/CL_SUPFEE_DATA            (all heavy work, inside HANA)
  1. read ACDOCA for company / year / period / in-scope accounts / doc types
  2. route each line to FI or COPA flow
  3. derive brand, RPP category, profit center
  4. find the Support Fee % (5 COPA steps, 2 FI steps)
  5. fee per detail row, rounded to whole yen
  6. aggregate to what the chosen mode needs
      |
      v
ABAP report (small data only)
  Summary / Detail / Monthly / Audit  -> ALV
  Simulation / Posting                -> posting worklist -> parallel tasks -> BAPI
```

Design rule for load: **detail rows never travel to the application server in bulk.**
The report receives totals (hundreds to a few thousand rows), or a capped detail list.

## 1.1 Measured facts the design is built on (S/4 test system, 02.12.2026)

| Fact | Value | Consequence |
|---|---|---|
| In-scope ACDOCA lines per period, 2024–2025 | 0.65–1.05 million | One database statement handles a month |
| In-scope lines, test period 2026/009 | 2.23 million (one document with 200,000 lines) | Volume test period |
| Costing-based table CE1JP00, 2025/010, company 7827 | 98.0 million lines | This is the "1–3 billion records" of the FS; the new program does **not** read it |
| Billing documents with in-scope lines, 2025/010 | 188,916; every one posts to exactly one in-scope account | Cost per account line = cost per document (BW) |
| Billing value fields vs G/L accounts, 2025/010 | VV574 = 0894252201, VV579 = 0894451205, VV578 = 0894451202 + 0897106201, VV608 = 0893205237 (all exact) | Billing cost can be read from ACDOCA |
| Usage `Y38` | posts to account 0810109001, not in the mapping table | No special `Y38` code needed |
| Line type after account-based COPA is active (2026/009) | `EO` lines carry BAC / channel / RPP category; `KS` lines carry none | FI/COPA routing rule (§5.2) |
| Line type before (2025/010) | `AO`, characteristics empty on all 889,344 lines | Periods without account-based COPA cannot be processed from ACDOCA (O-17) |
| Sender cost center `SCNTR` | empty on every line | Cost center of the line is used instead (§7.3) |
| Latest rate upload (2023/002) | 193,370 rows; no ambiguous match in any lookup step | Lookup can be done with joins |

## 2. Object list

All objects can be delivered in one abapGit ZIP unless marked manual.

| # | Object | Type | Purpose |
|---|---|---|---|
| 1 | `/CCBJI/RUFIGLR_REPORTING_SUPP` | Report | Main program |
| 2–4 | `/CCBJI/RUFIGLI_REP_TOP`, `_SEL`, `_FORM` | Includes | Data, selection screen, logic |
| 5 | `/CCBJI/RURGL_REPSUPP` | Transaction | Starts the report |
| 6 | `/CCBJI/CL_SUPFEE_DATA` | AMDP class | Database-side extraction, % lookup, fee, aggregation, COPA result write |
| 7 | `/CCBJI/SUPFEE` | Function group | `/CCBJI/SUPFEE_POST_PACKAGE` (remote-enabled, one posting package) and `/CCBJI/SUPFEE_LOG_UPDATE` (update module) |
| 8–12 | `/CCBJI/S_SUPFEE_RESULT`, `_MONTH`, `_AUDIT`, `_POSTLINE`, `_POSTRES` | Structures | Report lines, posting line, posting result |
| 13 | `/CCBJI/T_SF_COPA` | Table | COPA result; replaces HANA table `CCEJ_VIRTUAL.ZJ_SUPP_COPA` |
| 14 | `/CCBJI/T_SF_DOC` | Table | Posting worklist header: one row per FI document to post, with status |
| 15 | `/CCBJI/T_SF_ITM` | Table | Posting worklist lines |
| 16 | `/CCBJI/E_SFRUN` | Lock object | One posting run per company code and period at a time |
| 17–18 | `/CCBJI/RTR_TOT` | Domain + data element | Amount |
| 19 | `/CCBJI/MC_SUPFEE` | Message class | All messages |
| 20 | `/CCBJI/SFE` | Number range object (interval manual) | Document reference, interval Z1 1000000001–1999999999 |
| 21–22 | `/CCBJI/IM_ACCDOC_SF` + `/CCBJI/CL_IM_ACCDOC_SF` | BAdI implementation | Header reference XREF1_HD — **only if no existing implementation does it** (O-22) |

Dropped since v1.3: CDS views `/CCBJI/I_SUPFEE_FI` and `_COPA` (D-23), KAM table, KAM upload program and transaction, SM30 dialog, G/L-type and RPP-category-type tables, structures `_GLDATA` and `_COPA`.

Existing tables reused unchanged: `/CCBJI/T_MAP_GL`, `/CCBJI/T_DOC_TYP`, `/CCBJI/T_SUP_FEE`, `/CCBJI/T_SUP_COS`.

## 3. New tables

### 3.1 `/CCBJI/T_SF_COPA` — COPA result
Same 33 columns and key as the HANA table it replaces:
MANDT, PALEDGER, VRGAR, PERIO, BELNR, POSNR (key) · GJAHR, BUDAT, KNDNR, ARTNR, BUKRS, KOKRS, WERKS, VKORG, VTWEG, SPART, PRCTR, WW207, WW214, WW220, WW223, VV557, VV582, VV529, BLART, EXPENSE_GL, WW233, WW237, KSTAR, POST_GL, CRDATE, CRTIME, CRNAME.

* Amounts are CURR fields with a currency key field added (WAERS), stored in SAP internal format.
* Written only in Posting mode, by one `DELETE` (company + period) and one `INSERT … SELECT` inside the database. No rows pass through ABAP.
* POSNR is CHAR 6: the document number changes after 999,999 items, so the item counter can never overflow.

### 3.2 `/CCBJI/T_SF_DOC` — posting worklist header

| Field | Key | Notes |
|---|---|---|
| MANDT, RUN_ID (RAW 16), PKG_NO (NUMC 6) | X | One row = one FI document to be posted |
| BUKRS, RYEAR, POPER, BLART_SRC, SOURCE | | Posting unit: company, year, period, source document type, flow (FI / COPA) |
| XREF1_HD, HEADER_TXT, LINES, GROSS_AMT, WAERS | | Document header data and control totals |
| STATUS | | `N` new, `P` posted, `E` error |
| BELNR, GJAHR | | FI document posted |
| MSG | | Last message |
| ERNAM, ERDAT, ERZET, AENAM, AEDAT, AEZET | | Audit |

Secondary index: BUKRS, RYEAR, POPER, BLART_SRC, SOURCE.

### 3.3 `/CCBJI/T_SF_ITM` — posting worklist lines

| Field | Key | Notes |
|---|---|---|
| MANDT, RUN_ID, PKG_NO, LINE_NO (NUMC 6) | X | |
| CREDIT_GL, PRCTR, KOSTL, CHANNEL, TAX_CODE, FEE_AMT, WAERS, ITEM_TXT | | One credit line of the document |

Expected size: a few thousand to some tens of thousands of rows per month.

## 4. Selection screen

Block 1 — data: P_RYEAR, P_POPER, P_BUKRS (obligatory); S_BLART (F4 from TVARVC `/CCBJI/RTR_DOC_TYPE`), S_RACCT, S_CHANNL, S_RPPCAT, S_BAC, S_KOSTL. P_SOURCE is dropped.

Block 2 — mode: Summary (default) / Detail / Monthly / Audit / Simulation / Posting / **Posting log** (new: shows the worklist status of earlier runs, needed when posting runs in background).

Block 3 — technical:
* P_MAXREC — maximum rows shown in Detail (default 20,000). The cap is applied in the database; totals are never cut.
* P_PTASK — number of parallel sessions for Simulation and Posting, default 4, maximum 20.

Checks: period 001–012; company code in T001; `F_BKPF_BUK` activity 03 (display modes) and 01 (Posting); S_RACCT values exist in `/CCBJI/T_MAP_GL`.
**In Posting mode only company, year, period and document type may be restricted.** Any other restriction is rejected, so a posting unit can never be posted in parts (D-27).

## 5. Data retrieval — database side

### 5.1 One statement, one pass
`/CCBJI/CL_SUPFEE_DATA` reads ACDOCA once:

* `RCLNT` = client, `RLDNR = '0L'`, `RBUKRS`, `RYEAR`, `POPER` from the screen.
* `RACCT` restricted by an inner join to `/CCBJI/T_MAP_GL` and `/CCBJI/T_DOC_TYP` (no long value lists sent from ABAP).
* `BLART` restricted to TVARVC `/CCBJI/RTR_DOC_TYPE`, intersected with S_BLART.
* Select-options are passed as one filter string (`CL_SHDB_SELTAB`) and applied with `APPLY_FILTER` on the ACDOCA projection (document type, account, cost center) and again on the derived row (channel, RPP category, bottler account).
* The client is passed explicitly; every table in the procedure is filtered on it.

The six branches of the BW staging procedure (normal / BA / billing × FI / COPA) existed because BW joined FI line items with separate COPA line items. In ACDOCA the G/L line **is** the COPA line, so one scan replaces all six. Document types RJ and AB are covered by the document type list.

### 5.2 Routing a line to the FI or the COPA flow

| Line | Account assigned to COPA in `/CCBJI/T_DOC_TYP` | Account assigned to FI | Flow |
|---|---|---|---|
| Object type `EO` (profitability segment) | yes | any | **COPA** |
| Object type `EO` | no | yes | FI |
| Any other object type (`KS`, …) | any | yes | **FI** |
| Any other object type | yes | no | not selected |

This replaces all three BW de-duplication mechanisms (flagged billing accounts, cost comparison, first row per document). A line is read once and belongs to exactly one flow, so the same cost cannot be charged twice. Confirmation pending (O-16).

### 5.3 Detail row
ACDOCA lines are summed to: document, account, flow, cost center, profit center, and for the COPA flow dealer, bottler account, channel, RPP category, brand, material, sales data. Rows whose cost sums to zero are dropped, as in BW.

### 5.4 What comes back to ABAP

| Mode | Returned by the database | Typical size |
|---|---|---|
| Summary | Totals by document type, flow, account, RPP category, channel, rule, %, credit account | hundreds of rows |
| Monthly, Audit | Totals at the grouping fields of the legacy reports | thousands of rows |
| Detail | First P_MAXREC detail rows in a fixed sort order, plus the total row count | ≤ P_MAXREC |
| Simulation, Posting | Posting lines (§10.2) | thousands of rows |
| COPA result | nothing — written inside the database | — |

Texts (account, cost center, channel) are read in ABAP for the returned rows only.

## 6. Calculation — database side

Initial lift = existing BW logic. The new FS v2.0 classification rules (G/L type, RPP category type, HORECA) stay in phase 2.

### 6.1 Valid rates
Only rows of the **single newest PERIO ≤ run period** in `/CCBJI/T_SUP_FEE` are used (BW rule). The per-combination rule of v1.3 is withdrawn: it would change the result for 27,928 combinations that exist only in older uploads.

### 6.2 Lookup order

COPA flow:

| Step | Key | Condition | Rule text |
|---|---|---|---|
| 1 | source + account + RPP category | RPP category filled; other key fields blank in the rate row | RPP Category-GL |
| 2 | source + account + cost-center key = profit center | profit center filled | COPA-GL-CC |
| 3 | source + account + bottler account + channel | both filled | BAC & Channel |
| 4 | account + channel (source not in key) | channel filled | Channel |
| 5 | source + account only | | COPA-GL |

FI flow: F1 source + account + cost-center key = profit center (FI-GL-CC); F2 source + account (FI-GL).

Implementation rules that prevent wrong results under load:

* Each step is one hash join against a rate subset that has been made **unique on its join key** first. A join can therefore never multiply rows.
* The first step that **finds a row** wins, tested with a found-flag. A found rate of 0% stops the search; it does not fall through.
* Negative rates are valid (7,003 rows today).
* A row with no rate in any step is kept with fee 0.

### 6.3 Fee and amount scale
ACDOCA stores yen in SAP internal format (value ÷ 100 for JPY). The procedure receives the scale factor of the company code currency (from TCURX; 100 for JPY).

* cost in yen = `HSL × factor`
* fee in yen = cost × % ÷ 100, rounded to whole yen, half away from zero — **per detail row**, as BW did
* totals are sums of the rounded row fees
* the posting BAPI receives yen; CURR fields of the result tables receive yen ÷ factor

The rounding behaviour of the database function for negative halves is fixed by a unit test before any other test.

### 6.4 Sign
COPA value fields in BW had the opposite sign to ACDOCA. The sign of cost and fee per flow, and the × −1 of the reports, will be fixed against the BW output of the comparison period (O-21).

## 7. Derivations (from the complete BW views)

1. **Brand**: material attribute of the line's material; if empty, COPA field WW233.
2. **RPP category**: if the line has a material, MARA field `/CCEJ/MARA_FIXED_VAL01`; otherwise COPA field WW223.
3. **Profit center** used for the lookup and the posting: for the document types that replace BW record types 4–9 (TVARVC `/CCBJI/RTR_CC_BLART`), the **cost center of the line**; for all other lines the profit center of the line. BW used the sender cost center here; in S/4 it is empty on every line and the cost center of the line is filled (O-18). The KAM tables and the profit-center hierarchy of the BW view feed fields that are never output, so they are not rebuilt.
4. **KAM rep** and **sales office**: taken from the ACDOCA line (`WW235_PA`, `KMVKBU_PA`). BW fell back to `/CCEJ/TEJACC` and `/CCEJ/TZKTSD0004`; neither field takes part in the lookup (O-23).
5. **Packaging**: `WW226_PA`.

## 8. TVARVC entries

| Name | Content | Status |
|---|---|---|
| `/CCBJI/RTR_DOC_TYPE` | 31 document types: FS GA GB GC GD GP GR GS AB DR SA SB KR UQ 7M FZ RP KA WE SK WA WL RW RV RE FX 7K 7L BA RJ Z9 | new; GH, SC, SD, KG to be decided (O-19) |
| `/CCBJI/RTR_CC_BLART` | document types whose profit center = cost center (§7.3) | new, content from O-18 |
| `/CCBJI/RTR_DEBITGL` | 0115103238 | from ECC |
| `/CCBJI/RTR_KOSTL` | 7827 → 7827019901; 7830 → 7830010162 (profit center of the debit line) | from ECC |
| `/CCBJI/RTR/RECTYPE` | 4, 6, 7, 8, 9, B | kept for reference only; record types do not exist in ACDOCA |

## 9. Heavy-load design

### 9.1 Where the load is and how each part is handled

| Load | Size | Handling |
|---|---|---|
| Reading and summing ACDOCA | 1–2.2 million lines per month | One column-store statement; HANA runs it in parallel internally. No ABAP loop, no package fetch |
| % lookup | detail rows × 193,370 rates | Seven hash joins in the same statement |
| Fee rounding and totals | per detail row | Same statement |
| Data sent to ABAP | — | Totals or a capped list only (§5.4) |
| COPA result write | up to the number of COPA detail rows | `INSERT … SELECT` in the database |
| FI posting | tens to a few hundred documents of 400 lines | Parallel sessions (§9.2) |
| Display | Detail mode | Capped by P_MAXREC in the database |

Parallel ABAP sessions are **not** used for the calculation. Splitting one database statement into several ABAP tasks would only multiply memory and add merge logic; the database already uses all its cores for a single statement.

### 9.2 Parallel posting
* The main program builds the worklist, then starts one task per document:
  `CALL FUNCTION '/CCBJI/SUPFEE_POST_PACKAGE' STARTING NEW TASK … DESTINATION IN GROUP DEFAULT PERFORMING … ON END OF TASK`.
  `DEFAULT` needs no server group setup.
* At most P_PTASK tasks run at once; the program waits for a free slot (`WAIT UNTIL`).
* Each task receives one document (header + ≤ 400 lines), builds the tax lines, calls `BAPI_ACC_DOCUMENT_CHECK` (Simulation) or `BAPI_ACC_DOCUMENT_POST` + commit (Posting), and returns status, document number and messages.
* Document reference numbers are drawn in the main program, never inside a task.
* Parallel FI postings do not block each other in S/4 (no totals tables).

### 9.3 Failure handling

| Event | Behaviour |
|---|---|
| No free work process (`RESOURCE_FAILURE`) | Wait and retry; after repeated failure continue with fewer sessions |
| Task or connection breaks (`SYSTEM_FAILURE`, `COMMUNICATION_FAILURE`) | Document stays in status `N`; reported; picked up by the next run |
| BAPI returns an error | Rollback for that document, status `E` with message; other documents continue |
| Job cancelled half way | Posted documents are status `P`; the next run posts only the rest |
| Update termination | FI document and status change are in the same update unit, so neither is saved |
| Two users start Posting for the same company and period | Second one is stopped by the lock `/CCBJI/E_SFRUN` |
| Dialog time-out on a large period | Posting and large Detail runs are meant for background; the Posting log mode shows the result afterwards |

### 9.4 Targets (to be proven in the volume test, §15 phase 6)

| Step | Target on 2.2 million in-scope lines |
|---|---|
| Summary / Monthly / Audit | under 1 minute |
| Simulation with 4 sessions | under 5 minutes |
| Posting with 4 sessions | under 10 minutes |
| Application-server memory of the main program | under 500 MB |

Evidence: SQL trace and PlanViz of the procedure, runtime with P_PTASK = 1 / 4 / 8, restart test, two-user test.

## 10. Posting and Simulation

### 10.1 Document layout (unchanged from the ECC program)
* Document type `YE`; posting date = last day of the period; document date = today; currency JPY.
* One aggregated **debit line** per document: account from `/CCBJI/RTR_DEBITGL`, profit center from `/CCBJI/RTR_KOSTL`.
* One **credit line** per posting line: credit account, profit center, tax code, text + channel; cost center only when the credit account is a cost element and the cost center exists.
* **Tax lines** explicit: `CALCULATE_TAX_FROM_NET_AMOUNT`, each condition rounded, `ACCOUNTTAX` row per condition.
* At most 400 G/L lines per document.
* Header text carries period and "document n of N"; header reference XREF1_HD as in ECC (O-22).

### 10.2 Posting lines
Detail rows are summed in the database to:

* FI flow: source document type, debit account, credit account, profit center, channel, cost center, **tax code**
* COPA flow: source document type, debit account, credit account, profit center, channel, **tax code**

Lines with fee 0 are dropped. Tax code is new in the key: ECC took the tax code of the last row of a group, while W1 and U1 are mixed under the same credit account (O-20).

### 10.3 Posting unit and re-run protection
A posting unit = company, year, period, source document type, flow.

1. Lock company + period.
2. Read the worklist for the units in the selection.
   * Unit has documents in status `P` that are **not reversed** (checked in BKPF) and none open → unit is skipped with a message.
   * Unit has open documents (`N` / `E`) from an earlier run → **only those are posted, from the stored worklist**. Nothing is recalculated, so a restart can never post different numbers than the first attempt.
   * All earlier documents of the unit are reversed → the unit is calculated and posted again.
3. New units: calculate, cut into documents of ≤ 400 lines, save worklist (`N`), commit.
4. Dispatch to parallel tasks. In each task the status change to `P` with the FI document number is registered `IN UPDATE TASK` before the BAPI commit, so document and status are saved together or not at all.
5. COPA result table is rewritten for the period when a COPA unit was posted.
6. Result list; the same list is available later in Posting log mode.

Simulation performs steps 3 and 4 in memory with the check BAPI and writes nothing.

### 10.4 COPA posting
A profitability-segment posting of the fee stays **on hold** (functional decision). The COPA result is stored in `/CCBJI/T_SF_COPA`.

## 11. ALV output
Summary, Detail, Monthly and Audit keep the legacy content (`/CCBJI/S_SUPFEE_*`), shown with `CL_SALV_TABLE`. Detail shows "n of m rows" when capped. Simulation and Posting show one row per document with status, document number and message.

## 12. Messages
Message class `/CCBJI/MC_SUPFEE`: validation, nothing selected, unit already posted, unit resumed, restriction not allowed in Posting mode, run locked by another user, parallel task failed, account without mapping (config gaps such as 0405701001 and 0893309310 are listed, not silently skipped).

## 13. Open items

| # | Item | Owner | Needed before |
|---|---|---|---|
| O-16 | Confirm routing rule: `EO` line → COPA flow, other lines → FI flow | Functional (Kundan) | Phase 2 |
| O-17 | First period the program will run for in production. Periods without account-based COPA have no characteristics in ACDOCA and would need CE1JP00 (different, much heavier data layer) | Functional (Kundan) | Phase 2 |
| O-18 | Document types that replace record types 4–9 (profit center = cost center of the line) | Functional (Kundan) | Phase 2 |
| O-19 | Document types GH, SC, SD, KG appear on in-scope accounts but are not in the list of 31 | Functional (Kundan) | Phase 2 |
| O-20 | One posting group per tax code (W1 / U1 mixed under one credit account) | Functional (Kundan) | Phase 4 |
| O-21 | BW output (Summary + Detail) for one 2025 period: fixes the sign rule and is the comparison baseline | Functional (Kundan) | Phase 2 (sign), Phase 6 (comparison) |
| O-22 | SE18 `ACC_DOCUMENT`: is there an active implementation that fills XREF1_HD? If yes it is reused and objects 21–22 are dropped. SAP notes 3358277 and 3621590 concern this field | Vaibhav | Phase 4 |
| O-23 | KAM rep and sales office from the ACDOCA line instead of the BW fallback tables | Functional (Kundan) | Phase 3 |
| O-24 | Accounts 0710301351, 0885101336, 0835201346 carry billing amounts of VV578 / VV608 but are not in the mapping table (175,907 yen in 2025/010) | Functional (Kundan) | Phase 6 |
| O-25 | Owner for the Account P/L reporting objects that read the old HANA table (`ZJAPL_HA_SUPP_COPA_AT`, BW object `ZHAASF`, class `ZJRTR_CL_UPD_CE1JP00`) | Functional (Kundan) | Go-live |
| O-26 | Test data: no period in the test system has real business documents with account-based COPA (2026/009 is test loads). Logic is proven by feeding BW staging rows; extraction by the reconciliations in §1.1 | Vaibhav / Functional | Phase 6 |

Closed since v1.3: KAM step (dropped), rate validity rule (BW rule), COPA result table (in scope), profit-center rule (confirmed from BW view), billing value fields (reconciled), result size (measured).

## 14. Decisions

D-01 to D-20 of v1.3 stay on record; D-01 to D-05, D-07 and D-16 are superseded by the entries below.

* D-21 Rate validity = single newest PERIO ≤ run period (BW rule).
* D-22 % lookup, fee rounding and all aggregation run in the database; ABAP receives totals or a capped list.
* D-23 No CDS views. The procedure reads the tables directly with an explicit client; a view layer adds no speed here and one more place for errors.
* D-24 FI / COPA routing by ACDOCA object type and `/CCBJI/T_DOC_TYP` assignment; the three BW de-duplication mechanisms are not rebuilt.
* D-25 Profit center: cost center of the line for the record-type 4–9 equivalents, else profit center of the line. No KAM tables.
* D-26 Parallel sessions for posting and simulation only; calculation is one database statement.
* D-27 Posting worklist tables, run lock, atomic status update, resume from the stored worklist, re-post only after reversal; no force flag. Posting mode accepts only company, year, period, document type.
* D-28 Tax code is part of the posting-line key (subject to O-20).
* D-29 Amounts: yen inside the calculation and the BAPI; SAP internal format in CURR fields; scale factor from TCURX.
* D-30 COPA result table written set-based inside the database, replace per company and period.

## 15. Delivery plan

Counted in working days from the go-ahead; the dates of v1.3 no longer apply.

| Phase | Content | Days | Example if started 07.12.2026 |
|---|---|---|---|
| 1 | Package, dictionary objects, tables, lock object, message class, number range, TVARVC | 2 | 08.12.2026 |
| 2 | Database procedure: extraction, routing, derivations, % lookup, fee, aggregation levels | 7 | 17.12.2026 |
| 3 | Report, selection screen, four ALV reports — **demo** | 5 | 24.12.2026 |
| 4 | Posting worklist, parallel posting, Simulation, restart, posting log | 7 | 11.01.2027 |
| 5 | COPA result table write | 2 | 13.01.2027 |
| 6 | Unit tests, volume test (2026/009), restart and two-user tests, comparison with BW | 6 | 21.01.2027 |

Total 29 working days (Japan year-end 29.12–04.01 excluded). Phase 2 needs O-16 to O-19 and the sign rule from O-21.
