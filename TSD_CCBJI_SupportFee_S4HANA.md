# Technical Specification Document
## Accounts PL Support Fee Calculation — S/4HANA Re-implementation (Lift phase: reporting)

| | |
|---|---|
| Program | `/CCBJI/RUFIGLR_REPORTING_SUPP` |
| Transaction | `/CCBJI/RURGL_REPSUPP` (new) |
| RICEF | GAP-1000002273 |
| Company code | 7827 (BJI) |
| Package | `/CCBJI/SUPPFEE` (created manually in DEV) — every object in the `/CCBJI/` namespace, no Z or Y |
| Delivery | abapGit offline ZIP, imported with `ZABAPGIT_STANDALONE` |
| Based on | FS_SupportFee_S4HANA_v1.4, answered functional questionnaire, mails of 24.11, 30.11, 17.12, 18.12 (go-ahead) and 21.12.2026, legacy BW program `ZBW_RUFIGLR_REPORTING_SUPP`, the 8 BW HANA procedures, the complete BW views `ZJ_SUPPORT_FEE_CF_001` / `_CF_TYPE_F_001` / `_CF_PRCTR_02`, ECC program `/CCBJI/RUFIGLR_SUPPFI_POST`, Q4R data checks of 02.12–21.12.2026 |
| Status | **v1.5 — design final for the reporting build. No code written yet.** |
| Author | Claude (Diligent Consulting) — reviewed by Vaibhav Maheshwari |

**What changed in v1.5** (v1.4 is superseded in these points):

* **Scope = reporting only** for the Lift phase (Kundan 21.12.2026; Arun Kumar 18.12.2026: "please go ahead, FSD looks fine for reporting and calculation logic"). Simulation, FI posting, the posting log, parallel posting and the COPA result table move to a later posting phase (§15).
* **GH documents** are reported under their original GB/GC/GD/GP document through `BKPF-XREF2_HD` (§5.3) — approved by Kundan.
* **Costing-based-only journal lines (`AO`)** go to the COPA flow; their characteristics come from the costing-based segment table `CE4JP00` (§5.4). This makes January 2026 and 2025 calculable.
* **Sign rule** fixed from S/4 data, no BW output needed (§6.4).
* **Brand rule corrected**: WW237, else WW233 — not a material attribute (§7).
* **Document type list** derived from the data: 34 types (§8).
* Table structures confirmed from DD03L (§3).

---

## 1. Architecture

BW today: HANA calculation views → staging procedure → BW ABAP report → (posting: text file → ECC).
S/4 Lift phase: **one report and one database procedure.**

```
Selection screen (company, year, period, filters, mode)
      |
      v
AMDP /CCBJI/CL_SUPFEE_DATA                       (inside HANA)
  1. read ACDOCA: mapped accounts, listed document types, one period
  2. GH lines -> original document (XREF2_HD)
  3. route each line: COPA flow (EO / AO) or FI flow
  4. characteristics: EO from ACDOCA, AO from CE4JP00
  5. derivations: brand, RPP category, profit center
  6. Support Fee %: BW rate rule, 5 COPA steps / 2 FI steps
  7. fee per detail row, rounded to whole yen; sign rule
  8. aggregate to the requested report level
      |
      v
ABAP report (small result only)
  Summary / Detail / Monthly / Audit -> ALV, run log
```

Design rule for load: **detail rows never travel to the application server in bulk.** The report receives totals, or a Detail list capped in the database.

## 1.1 Facts the design is built on (Q4R)

| Fact | Value | Used for |
|---|---|---|
| In-scope journal lines per period, 2024–2025 | 0.65–1.05 million | Single-statement design |
| In-scope journal lines, 2026/009 (test loads) | 2.23 million | Volume test |
| Costing-based COPA lines, 2025/010 (CE1JP00) | 98.0 million | Not read by the new program |
| Billing documents with in-scope lines, 2025/010 | 188,916; each posts to exactly one in-scope account | Cost per line = cost per document |
| Billing value fields vs accounts, 2025/010 | VV574 = 0894252201, VV579 = 0894451205, VV578 = 0894451202 + 0897106201, VV608 = 0893205237 (exact) | Billing cost from ACDOCA |
| Usage Y38 | posts to 0810109001 (not mapped) | No Y38 code |
| Costing-based value vs journal, record type B, 2025/010 | same amount and **same sign** on 41 of 46 accounts | Sign rule |
| Billing value fields vs journal | same amount, **opposite sign** | Sign rule |
| G* postings in costing-based COPA (2026/009) | record type B, positive like the journal | Sign rule |
| Line types 2026/001 | GH/GR/GA lines `EO` with characteristics; RW 210,147 / RV 767 / UQ 1,758 / BA 87 lines `AO` without | Two characteristic sources |
| AO lines 2026/001 found in CE4JP00 | 100%; RW: bottler account 94%, channel 100%, RPP category 99.9%, material 100% | §5.4 |
| GH documents | XREF2_HD = document(10) + company code(4) + year(4), or document only; 60 of 79 link to GB/GC/GD/GP in the same period; the rest are early test postings (Kundan) | §5.3 |
| GH content | credit line on the cost center + debit line with profitability segment, same account | §5.3 |
| Sender cost center `SCNTR` | empty everywhere; `RCNTR` filled on G* lines | §7 |
| Latest rate upload in Q4R | 2023/002, 193,370 rows (also 2020/011, 2022/003) | §6.1 |
| `/CCBJI/T_MAP_GL` | one row per account and source (688 COPA, 670 FI) | §5.6 |

## 2. Objects (reporting build)

All objects come in one abapGit ZIP.

| # | Object | Type | Purpose |
|---|---|---|---|
| 1 | `/CCBJI/RUFIGLR_REPORTING_SUPP` | Report | Main program, with local ABAP Unit test class |
| 2 | `/CCBJI/RUFIGLI_REP_TOP` | Include | Types, data, constants |
| 3 | `/CCBJI/RUFIGLI_REP_SEL` | Include | Selection screen, checks |
| 4 | `/CCBJI/RUFIGLI_REP_FORM` | Include | Logic, ALV, run log |
| 5 | `/CCBJI/RURGL_REPSUPP` | Transaction | Starts the report |
| 6 | `/CCBJI/CL_SUPFEE_DATA` | AMDP class | Database procedure (§5–§7); test include with unit tests |
| 7 | `/CCBJI/S_SUPFEE_RESULT` | Structure | Summary / Detail line; fields of BW `ZSRTR_RESULT` |
| 8 | `/CCBJI/S_SUPFEE_MONTH` | Structure | Monthly line; fields of BW `ZSRTR_MONTHRES` |
| 9 | `/CCBJI/S_SUPFEE_AUDIT` | Structure | Audit line; fields of BW `ZSRTR_AUDITRES` |
| 10–11 | `/CCBJI/RTR_TOT` | Domain + data element | Amount; replaces BW `Z_RTR_TOT` |
| 12 | `/CCBJI/MC_SUPFEE` | Message class | All messages |

Table types for the procedure parameters are declared in the public section of the class (no extra dictionary objects).

Manual in DEV: package `/CCBJI/SUPPFEE`, transport request, TVARVC `/CCBJI/RTR_DOC_TYPE` and `/CCBJI/RTR_CC_BLART` (§8).

Deferred to the posting phase (§15): Simulation / Posting / Posting log modes, parallel sessions field, posting function group, posting worklist tables, lock object, number range `/CCBJI/SFE`, header-reference BAdI implementation, COPA result table `/CCBJI/T_SF_COPA`.

## 3. Tables read

| Table | Fields used | Notes |
|---|---|---|
| `ACDOCA` | RCLNT, RLDNR (`0L`), RBUKRS, RYEAR, POPER, BELNR, GJAHR, BLART, AWTYP, RACCT, HSL, RCNTR, PRCTR, ACCASTY, PAOBJNR, MATNR, WW207_PA, WW214_PA, WW220_PA, WW223_PA, WW226_PA, WW233_PA, WW235_PA, WW237_PA, KMVKBU_PA and the sales fields | WW fields confirmed in DD03L |
| `CE4JP00` | MANDT, AKTBO, PAOBJNR (CHAR 10), PASUBNR, KNDNR, ARTNR, BUKRS, WERKS, VKORG, VTWEG, SPART, PRCTR, KUNWE, KMVKBU, WW207, WW214, WW220, WW223, WW226, WW233, WW235, WW237 | Only for `AO` lines (§5.4) |
| `BKPF` | BUKRS, BELNR, GJAHR, MONAT, BLART, XREF2_HD | Only for GH documents of the period (§5.3) |
| `/CCBJI/T_DOC_TYP` | key SOURCE (CHAR 10), BLART, HKONT | BLART is blank in all rows today = any document type |
| `/CCBJI/T_MAP_GL` | key REF_GL_ACCOUNT, DEBIT_POSTING_KEY, ACCURAL_GL_ACC, CREDIT_POSTING_KEY, POSTING_GL_ACC; SOURCE, TAX_CODE, VALUE_FIELD | Scope of accounts; credit account for the reports |
| `/CCBJI/T_SUP_FEE` | key SOURCE, BAC (7), RPPCAT (3), RACCT, PERIO (NUMC 7), CHANNEL (3), KOSTL (10); INCIDENCE_PER DEC 8,2 | Rates |
| `MARA` | MATNR, `/CCEJ/MARA_FIXED_VAL01` (RPP category) | §7 |
| `TCURX`, `T001` | currency decimals, company code currency | §6.3 |
| `TVARVC` | §8 | |
| Texts | SKAT, CSKT, CEPCT, RPP channel / category texts | Read in ABAP for the returned rows only |

## 4. Selection screen

Block 1 — data:
* P_RYEAR, P_POPER, P_BUKRS (obligatory).
* S_BLART (F4 from TVARVC `/CCBJI/RTR_DOC_TYPE`), S_RACCT, S_CHANNL, S_RPPCAT, S_BAC, S_KOSTL.
* P_SOURCE of BW is dropped (BW memory work-around).

Block 2 — mode: Summary (default) / Detail / Monthly / Audit.

Block 3 — technical: P_MAXREC, maximum rows in Detail (default 20,000). The cap is applied in the database; totals are never cut.

Checks: period 001–012; company code in T001; `AUTHORITY-CHECK F_BKPF_BUK` BUKRS = P_BUKRS, ACTVT 03; S_RACCT values exist in `/CCBJI/T_MAP_GL`; TVARVC `/CCBJI/RTR_DOC_TYPE` maintained (error if empty).

## 5. Data retrieval — database procedure

### 5.1 One pass
`/CCBJI/CL_SUPFEE_DATA` reads ACDOCA once per run:
* client passed explicitly and applied to every table;
* `RLDNR = '0L'`, `RBUKRS`, `RYEAR`, `POPER`;
* `RACCT` in the distinct accounts of `/CCBJI/T_MAP_GL` (join, no value list from ABAP);
* `BLART` in TVARVC `/CCBJI/RTR_DOC_TYPE` ∩ S_BLART (checked on the original document type after §5.3);
* the other select-options applied with `APPLY_FILTER` (filter string from `CL_SHDB_SELTAB`): account and cost center on the journal line; channel, RPP category and bottler account on the derived row.

The six BW branches (normal / BA / billing × FI / COPA), the RJ and AB additions and the three BW de-duplication mechanisms are replaced by §5.2–§5.3: each journal line is read once and belongs to exactly one flow.

### 5.2 Flow of a line

| Line | Account in `/CCBJI/T_DOC_TYP` for COPA | Account for FI | Flow |
|---|---|---|---|
| `ACCASTY = 'EO'` (account-based segment) or `'AO'` (costing-based segment) | yes | any | **COPA** |
| `EO` or `AO` | no | yes | FI |
| Any other line (`KS`, blank, …) | any | yes | **FI** |
| Any other line | yes | no | not selected |

A `/CCBJI/T_DOC_TYP` row matches when HKONT = account and (BLART is blank or BLART = document type).
Confirmed by Kundan (no double counting; "if COPA data is available, it should be considered").

### 5.3 GH documents
GH documents move cost of an original GB/GC/GD/GP document from the cost center to COPA on the same account (credit cost-center line, debit segment line).

1. Read BKPF for GH documents of the company code, year and period.
2. Original document from `XREF2_HD`:
   * 18 characters: document = 1–10, company code = 11–14, year = 15–18;
   * 10 characters: document = 1–10, company code and year of the GH document.
3. The original must exist in BKPF and its document type must be in `/CCBJI/RTR_DOC_TYPE`.
4. **All lines of the GH document are taken under the original document number, year and document type.** The segment line goes to the COPA flow; the cost-center line goes to the FI flow, where it offsets the original FI line of the same account and cost center. FI rows are summed per document (§5.5), so a fully moved cost totals zero and is dropped — the same result as BW's suppression; partial moves and later-period GH postings are handled correctly.
5. GH without a valid original (empty reference, not found, other document type): lines are kept under the GH document itself and listed in the run log. Kundan: such cases came only from early testing.

### 5.4 Characteristics
* `EO` line: from the ACDOCA `*_PA` fields of the line.
* `AO` line: from `CE4JP00` through `PAOBJNR`. One row per segment is used: `AKTBO = 'X'`, highest `PASUBNR`. Segments with conflicting rows are listed in the run log (to be verified at build, O-32).
* The segment read is limited to the segments of the period's AO lines (about 210,000 lines in 2026/001); it is a key read.

### 5.5 Detail row
Lines are summed to the detail row key:
* FI flow: document type, flow, account, document number, cost center, profit center.
* COPA flow: document type, flow, account, document number, dealer (WW207), customer, material, bottler account, channel, RPP category, brand, KAM rep, sales office, sales organisation / channel / division, plant, ship-to, profit center, cost center.

Rows whose cost sums to zero are dropped (as BW).

### 5.6 Credit account
From `/CCBJI/T_MAP_GL` by account and source (`POSTING_GL_ACC`, `TAX_CODE`). A second row for the same account and source is logged; the first row in key order is used.

### 5.7 Result returned to ABAP

| Mode | Returned | Size |
|---|---|---|
| Summary | Totals by document type, source, account, RPP category, channel, rule text, %, credit account | hundreds of rows |
| Monthly, Audit | Totals at the grouping fields of the legacy reports | thousands of rows |
| Detail | First P_MAXREC rows in a fixed sort order + total row count | ≤ P_MAXREC |
| Run log | GH without original, conflicting segments, duplicate mapping rows | small |

## 6. Calculation

### 6.1 Valid rates
Only rows of the **single newest PERIO ≤ run period** of `/CCBJI/T_SUP_FEE` are used, as in BW (Kundan: same result as today). Today this is 2023/002 for every run from 2023/002 on.

### 6.2 Lookup order

COPA flow:

| Step | Key | Condition | Rule text |
|---|---|---|---|
| 1 | source + account + RPP category | RPP category filled; BAC, channel, cost-center key blank in the rate row | RPP Category-GL |
| 2 | source + account + cost-center key = profit center | profit center filled | COPA-GL-CC |
| 3 | source + account + bottler account + channel | both filled | BAC & Channel |
| 4 | account + channel (source not in key) | channel filled | Channel |
| 5 | source + account | | COPA-GL |

FI flow: F1 source + account + cost-center key = profit center (FI-GL-CC); F2 source + account (FI-GL).

Rules:
* Each step joins a rate subset made unique on its key first, so a join never multiplies rows.
* The first step that **finds a row** wins (found flag); a rate of 0% stops the search.
* Negative rates are valid.
* A row without any rate is kept with fee 0.

### 6.3 Amount scale
ACDOCA stores yen in SAP internal format (JPY: value ÷ 100). The procedure receives the scale factor (10^(2 − TCURX-CURRDEC); 100 for JPY).
* fee in yen = cost in yen × % ÷ 100, rounded to whole yen, half away from zero, **per detail row**;
* totals are sums of rounded row fees;
* returned amounts are in internal format for the CURR fields of the result structures.

### 6.4 Sign
To reproduce what BW read:
* FI flow: cost = journal amount (BW: DEB_CRE_LC).
* COPA flow, billing documents (`AWTYP = 'VBRK'`): cost = journal amount × −1.
* COPA flow, all other documents: cost = journal amount.

Reports apply the legacy × −1 to cost and fee where the BW report did (§10).

## 7. Derivations (from the complete BW views)

1. **Brand** = WW237 of the line (`WW237_PA`, or CE4JP00-WW237); if empty, WW233.
2. **RPP category** = MARA `/CCEJ/MARA_FIXED_VAL01` when the line has a material; otherwise WW223.
3. **Profit center** (lookup key and report): for document types in TVARVC `/CCBJI/RTR_CC_BLART` (GA, GB, GC, GD, GP, GR, GS, GH — the BW record types 4–9) = cost center of the line (`RCNTR`); if empty, profit center of the line. All other lines: profit center of the line (`PRCTR`, or CE4JP00-PRCTR for AO lines). Confirmed by Kundan (RCNTR is filled).
4. **KAM rep** = WW235; **sales office** = KMVKBU — from the line / segment. BW's fallback tables are not used; neither field takes part in the lookup.
5. **Packaging** = WW226.

## 8. TVARVC entries

| Name | Content | Status |
|---|---|---|
| `/CCBJI/RTR_DOC_TYPE` | 34 types: FS GA GB GC GD GP GR GS AB DR SA SB KR UQ 7M FZ RP KA WE SK WA WL RW RV RE FX 7K 7L BA RJ Z9 + GH SC SD; KG excluded; GG pending (O-27) | new, manual |
| `/CCBJI/RTR_CC_BLART` | GA GB GC GD GP GR GS GH | new, manual |
| `/CCBJI/RTR/RECTYPE` | 4,6,7,8,9,B | exists; not used (no record types in ACDOCA) |
| `/CCBJI/RTR_DEBITGL`, `/CCBJI/RTR_KOSTL`, `/CCBJI/RTR/POSTING_GL` | | exist; posting phase only |

Document types used on in-scope accounts in 2025–2026 (Q4R): all of the list except 7K and 7L, plus GH, SC, SD, KG and GG.

## 9. Heavy load

| Load | Size | Handling |
|---|---|---|
| Reading and summing ACDOCA | 1–2.2 million lines per period | One column-store statement; HANA parallelises it internally |
| GH linking | tens of documents | Small BKPF read |
| Segment characteristics | AO lines of the period (≈ 210,000) | Key read on CE4JP00 inside the same procedure |
| % lookup | detail rows × 193,370 rates | Seven hash joins in the same statement |
| Rounding and totals | per detail row | Same statement |
| Data to ABAP | | Totals or capped Detail only |

ABAP parallel sessions are not used for reporting: the work is one database statement. They come with posting (§15).

Targets (volume test on 2026/009): Summary / Monthly / Audit under 1 minute; Detail with 20,000 rows under 2 minutes; application-server memory under 500 MB.

## 10. Reports and run log

Summary, Detail, Monthly and Audit keep the legacy content and the legacy sign handling (BW `F_PROCESS_DATA`, `F_MONREP`, `F_JCREP`; fee and cost × −1 where BW did), shown with `CL_SALV_TABLE`. Detail shows "n of m rows" when capped; FB03 hotspot on the document number. Rule texts = BW text symbols TEXT-026 … TEXT-049. Run log as a second ALV when entries exist.

## 11. Messages
`/CCBJI/MC_SUPFEE`: period invalid, company code invalid, no authorization, document type list missing, account not mapped, nothing selected, detail capped, GH without original, conflicting segment rows, duplicate mapping row.

## 12. Testing

1. **Unit tests** (ABAP Unit, test data in the test include): rounding of positive / negative halves, lookup order and 0% stop, BW rate rule, sign rule, GH linking (both reference formats), routing table.
2. **Q4R 2026/001** (Kundan): run all modes; reconcile cost per account with ACDOCA; COPA characteristics with CE4JP00; review with Kundan.
3. **Volume** on 2026/009 (2.2 million lines): runtimes of §9, SQL trace / PlanViz.
4. **Optional early comparison** for 2025/010 if Q4R's 2025 data is a production copy (O-29): ECC production YE postings and BW `ZJ_SUPP_COPA` totals. Known limit: costing-only postings of record types 4–9 have no journal line in 2025.
5. **Final comparison with BW** in R4R once the BW connection is available (Kundan).

## 13. Open items

| # | Item | Owner | Needed before |
|---|---|---|---|
| O-27 | Document type GG (DME Cleansing, 802 lines in 07–09/2025): include? | Kundan | Go-live (settings only) |
| O-28 | BW connection in R4R for the final comparison | Kundan / Basis | Final test |
| O-29 | Is Q4R 2025 data a production copy (optional early comparison)? | Basis / Kundan | Optional |
| O-30 | Posting phase: FI posting (YE), COPA result table, HANA table write-back, owner of Account P/L reporting objects | Kundan | Posting phase |
| O-31 | Material on EO lines: ACDOCA `MATNR` vs `MATNR_COPA` — check at build | Dev | Phase 2 |
| O-32 | CE4JP00 rows per segment (AKTBO / PASUBNR) — check at build | Dev | Phase 2 |

Closed since v1.4: O-16 routing (confirmed), O-17 first test period (Q4R 2026/001; production period validated in R4R), O-18 G* types and cost center, O-19 GH / SC / SD added, KG excluded, O-20 tax code (existing logic kept; posting phase), O-21 sign (from S/4 data), O-22 BAdI (posting phase), O-23 KAM rep / sales office from the line, O-24 three billing accounts (not added), O-25 Account P/L owner (posting phase), O-26 test data (Q4R 2026/001).

## 14. Decisions

D-21 to D-30 of v1.4 stay valid except where replaced below.

* D-31 Lift phase = reporting only; posting topics deferred (Kundan 21.12.2026, Arun Kumar 18.12.2026).
* D-32 GH lines reported under the original document via XREF2_HD; offsetting instead of suppression (Kundan approved).
* D-33 AO lines → COPA flow with characteristics from CE4JP00.
* D-34 Sign: COPA billing = journal × −1; other COPA and FI = journal.
* D-35 Brand = WW237, else WW233 (corrects v1.4 §7).
* D-36 Document type list from data: 34 types; KG excluded; GG pending.
* D-37 Profit center = cost center for TVARVC `/CCBJI/RTR_CC_BLART` types.
* D-38 Tax code and the three unmapped billing accounts: existing logic unchanged.
* D-39 No parallel ABAP sessions for reporting; they are part of the posting phase.

## 15. Posting phase (deferred) — design kept

Kept from v1.4 for the later phase, subject to Kundan's posting decisions:
* Modes Simulation, Posting, Posting log; P_PTASK parallel sessions (STARTING NEW TASK, group DEFAULT).
* Document layout of ECC `/CCBJI/RUFIGLR_SUPPFI_POST`: type YE; one aggregated debit line (`/CCBJI/RTR_DEBITGL`, profit center `/CCBJI/RTR_KOSTL`); one credit line per posting line; explicit tax lines; ≤ 400 lines per document; XREF1_HD via EXTENSION1 + `ACC_DOCUMENT` BAdI (reuse an existing implementation if present).
* Posting lines grouped as legacy (FI: debit/credit account, profit center, channel, cost center; COPA: debit/credit account, profit center, channel); tax code as legacy unless changed later.
* Worklist tables `/CCBJI/T_SF_DOC` / `_ITM`, lock object `/CCBJI/E_SFRUN`, atomic status update, restart from the worklist, re-post only after reversal.
* COPA result table `/CCBJI/T_SF_COPA` (33 fields of `ZJ_SUPP_COPA`), written set-based in the database.

## 16. Delivery plan (reporting)

| Phase | Content | Days | Example, start 22.12.2026 |
|---|---|---|---|
| 1 | Structures, domain / data element, message class | 1 | 22.12.2026 |
| 2 | Database procedure: reading, GH linking, routing, CE4JP00, derivations, rates, fee, sign, aggregation, unit tests | 8 | 08.01.2027 |
| 3 | Report, selection screen, four ALV reports, run log | 5 | 15.01.2027 |
| 4 | Test in Q4R 2026/001, volume test 2026/009, fixes | 3 | 20.01.2027 |

Total 17 working days (Japan year-end 29.12–04.01 excluded). Manual steps before import: package, transport request, TVARVC entries (§8).
