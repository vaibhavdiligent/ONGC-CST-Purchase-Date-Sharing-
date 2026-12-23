# Technical Specification Document
## Accounts PL Support Fee Calculation — S/4HANA Re-implementation (Lift phase: reporting)

| | |
|---|---|
| Program | `/CCBJI/RUFIGLR_SUPPFEE_REP` |
| Transaction | `/CCBJI/SUPPFEE_REP` (new) |
| RICEF | GAP-1000002273 |
| Company code | 7827 (BJI) |
| Package | `/CCBJI/SUPPFEE` (created manually in DEV) — every object in the `/CCBJI/` namespace, no Z or Y |
| Delivery | abapGit offline ZIP, imported with `ZABAPGIT_STANDALONE` |
| Based on | FS_SupportFee_S4HANA_v1.4, answered functional questionnaire, mails of 24.11, 30.11, 17.12, 18.12 (go-ahead) and 21.12.2026, legacy BW program `ZBW_RUFIGLR_REPORTING_SUPP`, the 8 BW HANA procedures, the complete BW views `ZJ_SUPPORT_FEE_CF_001` / `_CF_TYPE_F_001` / `_CF_PRCTR_02`, ECC program `/CCBJI/RUFIGLR_SUPPFI_POST`, Q4R data checks of 02.12–21.12.2026 |
| Status | **v1.6 — design final for the reporting build, re-verified against the complete BW data views. No code written yet.** |
| Author | Claude (Diligent Consulting) — reviewed by Vaibhav Maheshwari |

**What changed in v1.6** (re-verification on 21.12.2026 against the complete BW views `ZJ_SUPPORT_FEE_DATA_001` and `_DATA_F_001`):

* **Sign rule corrected**: BW multiplies the billing COPA amount by −100, so the BW cost has the journal sign in every case. No reversal in S/4 (§6.4). v1.5 was wrong here.
* **Channel rule added**: channel = customer master field `/CCEJ/KNA1_FIXED_VALUE1` of the ship-to party, else WW220 (§7). v1.5 used WW220 only.
* **Source assignment** follows the BW view: document type table by account, mapping table as inner join on account and source (§5.2, §5.6).
* **Report fields**: source of every text and code field fixed from the view and DD03L (§10.1).
* **FI detail row** includes the item text, as in BW (§5.5).

**What changed in v1.5** (v1.4 is superseded in these points):

* **Scope = reporting only** for the Lift phase (Kundan 21.12.2026; Arun Kumar 18.12.2026: "please go ahead, FSD looks fine for reporting and calculation logic"). Simulation, FI posting, the posting log, parallel posting and the COPA result table move to a later posting phase (§15).
* **GH documents** are reported under their original GB/GC/GD/GP document through `BKPF-XREF2_HD` (§5.3) — approved by Kundan.
* **Costing-based-only journal lines (`AO`)** go to the COPA flow; their characteristics come from the costing-based segment table `CE4JP00` (§5.4). This makes January 2026 and 2025 calculable.
* **Sign rule** fixed from S/4 data (corrected again in v1.6, §6.4).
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
| 1 | `/CCBJI/RUFIGLR_SUPPFEE_REP` | Report | Main program, no includes: types, data, selection screen, checks, logic, ALV, run log |
| 2 | `/CCBJI/SUPPFEE_REP` | Transaction | Starts the report |
| 3 | `/CCBJI/CL_SUPFEE_DATA` | AMDP class | Database procedure (§5–§7); test include with unit tests |
| 4 | `/CCBJI/S_SUPFEE_RESULT` | Structure | Summary / Detail line; fields of BW `ZSRTR_RESULT` |
| 5 | `/CCBJI/S_SUPFEE_MONTH` | Structure | Monthly line; fields of BW `ZSRTR_MONTHRES` |
| 6 | `/CCBJI/S_SUPFEE_AUDIT` | Structure | Audit line; fields of BW `ZSRTR_AUDITRES` |
| 7–8 | `/CCBJI/RTR_TOT` | Domain + data element | Amount; replaces BW `Z_RTR_TOT` |
| 9 | `/CCBJI/MC_SUPFEE` | Message class | All messages |

Table types for the procedure parameters are declared in the public section of the class (no extra dictionary objects).

Manual in DEV: package `/CCBJI/SUPPFEE`, transport request, TVARVC `/CCBJI/RTR_DOC_TYPE` and `/CCBJI/RTR_CC_BLART` (§8).

Deferred to the posting phase (§15): Simulation / Posting / Posting log modes, parallel sessions field, posting function group, posting worklist tables, lock object, number range `/CCBJI/SFE`, header-reference BAdI implementation, COPA result table `/CCBJI/T_SF_COPA`.

## 3. Tables read

| Table | Fields used | Notes |
|---|---|---|
| `ACDOCA` | RCLNT, RLDNR (`0L`), RBUKRS, RYEAR, POPER, BELNR, GJAHR, BLART, AWTYP, RACCT, HSL, RCNTR, PRCTR, ACCASTY, PAOBJNR, MATNR, KUNNR, KUNWE, SGTXT, AWREF, VKORG, VTWEG, SPART, WERKS, WW207_PA, WW214_PA, WW220_PA, WW223_PA, WW226_PA, WW233_PA, WW235_PA, WW237_PA, KMVKBU_PA | WW fields confirmed in DD03L |
| `CE4JP00` | MANDT, AKTBO, PAOBJNR (CHAR 10), PASUBNR, KNDNR, ARTNR, BUKRS, WERKS, VKORG, VTWEG, SPART, PRCTR, KUNWE, KMVKBU, WW207, WW214, WW220, WW223, WW226, WW233, WW235, WW237 | Only for `AO` lines (§5.4) |
| `BKPF` | BUKRS, BELNR, GJAHR, MONAT, BLART, XREF2_HD | Only for GH documents of the period (§5.3) |
| `/CCBJI/T_DOC_TYP` | key SOURCE (CHAR 10), BLART, HKONT | BLART is blank in all rows today = any document type |
| `/CCBJI/T_MAP_GL` | key REF_GL_ACCOUNT, DEBIT_POSTING_KEY, ACCURAL_GL_ACC, CREDIT_POSTING_KEY, POSTING_GL_ACC; SOURCE, TAX_CODE, VALUE_FIELD | Scope of accounts; credit account for the reports |
| `/CCBJI/T_SUP_FEE` | key SOURCE, BAC (7), RPPCAT (3), RACCT, PERIO (NUMC 7), CHANNEL (3), KOSTL (10); INCIDENCE_PER DEC 8,2 | Rates |
| `MARA` | MATNR, `/CCEJ/MARA_FIXED_VAL01` (RPP category) | §7 |
| `TCURX`, `T001` | currency decimals, company code currency | §6.3 |
| `TVARVC` | §8 | |
| `KNA1` | KUNNR, `/CCEJ/KNA1_FIXED_VALUE1` (RPP channel, CHAR 3) | Channel rule (§7) |
| `/CCBJI/T_CCJCACC` | key HKONT; ACC_GRP_CODE, ACC_GRP_CODE_DESC, CCJC_ACC, CCJCACC_DESC | JC account columns |
| Texts | `SKAT` (chart JP00), `CEPCT` (JP00), `/CCEJ/TRPPCATE` (`/CCEJ/RPPCAT`, `/CCEJ/RPPCAT_DES`), `/CCEJ/TZKTSD0023` (`ZKZBOTACCT`, `ZKZBOTATXT`), `DD07T` domain `/CCEJ/MDM_RPPCHNL` | Read in ABAP for the returned rows only |

## 4. Selection screen

Block 1 — data:
* P_RYEAR, P_POPER, P_BUKRS (obligatory).
* S_BLART (F4 from TVARVC `/CCBJI/RTR_DOC_TYPE`), S_RACCT, S_CHANNL, S_RPPCAT, S_BAC, S_KOSTL.
* P_SOURCE of BW is dropped (BW memory work-around).

Block 2 — mode: Summary (default) / Detail / Monthly / Audit.

Block 3 — technical: P_LOG, show the run log (default on). P_MAXREC was removed on 23.12.2026 (D-53): Detail always shows all rows.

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

An account is assigned to a flow when `/CCBJI/T_DOC_TYP` has a row with that SOURCE and HKONT = account. As in the BW view, a row with BLART filled assigns the flow to every line of that document type instead (alternative path, not a combined key); today BLART is blank in all rows. A line is kept only if `/CCBJI/T_MAP_GL` has a row for its account and flow (inner join, as in BW).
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
* FI flow: document type, flow, account, document number, cost center, profit center, item text (`SGTXT`), reference document (`AWREF`).
* COPA flow: document type, flow, account, document number, dealer (WW207), customer, material, bottler account, channel, RPP category, brand, KAM rep, sales office, sales organisation / channel / division, plant, ship-to, profit center, cost center, item text, reference document.

Rows whose cost sums to zero are dropped (as BW).

### 5.6 Credit account
From `/CCBJI/T_MAP_GL` by account and source: debit account (`ACCURAL_GL_ACC`), credit account (`POSTING_GL_ACC`), `VALUE_FIELD`, `TAX_CODE`. Lines without a mapping row are not selected and the account is listed in the run log. A second row for the same account and source is logged; the first row in key order is used.

### 5.7 Result returned to ABAP

| Mode | Returned | Size |
|---|---|---|
| Summary | Totals by document type, source, account, RPP category, channel, rule text, %, credit account | hundreds of rows |
| Monthly, Audit | Totals at the grouping fields of the legacy reports | thousands of rows |
| Detail | All detail rows (no limit since D-53); sorted in ABAP by document | all (about 900,000 for a large month) |
| Run log | GH without original, conflicting segments, duplicate mapping rows | small |

## 6. Calculation

### 6.1 Valid rates
Only rows of the **single newest PERIO ≤ run period** of `/CCBJI/T_SUP_FEE` (over all mapped accounts, independent of the account selection) are used, as in a full BW run (Kundan: same result as today). Today this is 2023/002 for every run from 2023/002 on.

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
BW scaling in the views: FI amount × 100; COPA amount × 100 in `DATA_001` and × −100 in `DATA_F_001` (billing). Costing-based billing values are negative, other costing-based values have the journal sign (Q4R 2025/010 and 2026/009). The BW cost therefore has the journal sign in every case:

* **cost = journal amount (`HSL`) × scale factor, for both flows and all document types. No reversal.**

Reports apply the legacy × −1 to the ALV cost and fee columns where the BW report did (§10).

## 7. Derivations (from the complete BW views)

0. **Channel** (lookup key in steps 3 and 4) = KNA1 `/CCEJ/KNA1_FIXED_VALUE1` of the **ship-to party** (`KUNWE` of the line, or CE4JP00-KUNWE); if the ship-to is empty, not in KNA1 or the field is empty: WW220. The BW views join KNA1 on KUNWE; the FS names the dealer (WW207), which is not what BW does. FI-flow rows have no ship-to and no WW220: channel stays blank.
1. **Brand** = WW237 of the line (`WW237_PA`, or CE4JP00-WW237); if empty, WW233.
2. **RPP category** = MARA `/CCEJ/MARA_FIXED_VAL01` when the line has a material; otherwise WW223.
3. **Profit center** (lookup key and report): **COPA flow only** (as BW, where the rule belonged to the COPA record types; FI rows keep the profit center of the line): for document types in TVARVC `/CCBJI/RTR_CC_BLART` (GA, GB, GC, GD, GP, GR, GS, GH — the BW record types 4–9) = cost center of the line (`RCNTR`); if empty, profit center of the line. All other lines: profit center of the line (`PRCTR`, or CE4JP00-PRCTR for AO lines). Confirmed by Kundan (RCNTR is filled).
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

Measured in Q4R (22.12.2026, Detail with 20,000 rows): 36 s in total, 31.6 s of it in the database procedure, 0.5 s result transfer, about 3 s ALV display. Tuning: D-48.

After tuning (V3, 22.12.2026, 2025/012 with 886,568 detail rows): database procedure 25.1–25.4 s for Detail, 23.6 s for Summary, 23.0 s for Monthly (D-49, D-51).

Targets (volume test on 2026/009): Summary / Monthly / Audit under 1 minute; Detail with 20,000 rows under 2 minutes; application-server memory under 500 MB.

## 10. Reports and run log

Summary, Detail, Monthly and Audit keep the legacy content and the legacy sign handling (BW `F_PROCESS_DATA`, `F_MONREP`, `F_JCREP`; fee and cost × −1 where BW did), shown with `CL_SALV_TABLE`. Detail shows "n of m rows" when capped; FB03 hotspot on the document number. Rule texts = BW text symbols 026 `FI-GL`, 027 `RPP Category-GL`, 028 `BAC & Channel`, 029 `Channel`, 030 `COPA-GL`, 048 `FI-GL-CC`, 049 `COPA-GL-CC`. Run log as a second ALV when entries exist; with no entries the status bar shows message 016. Columns that are hidden by default get the structure field description as heading, so they have a name when a user shows them through the layout.

### 10.1 Source of the report fields

| Field | Source |
|---|---|
| BLART, EXPENSE_GL, FI_DOCNR, RYEAR, PERIOD, BUKRS | Journal line (original document for GH, §5.3) |
| SOURCE | `FI` or `COPA` (§5.2) |
| COST | FI flow: journal amount. COPA flow: 0 (BW zeroes the FI amount when it equals the COPA amount) |
| COPA_COST | COPA flow: journal amount |
| SUPPORT_FEE, COPA_SUPPFEE, INCIDENT_PER, CAL_RULES | §6 |
| FISUPPFEE_ALV, COPASUPPFEE_ALV | Fee × −1 (shown in Detail, as BW) |
| FICOST_ALV, COPACOST_ALV | Not filled; BW shows COST and COPA_COST unsigned in Detail |
| DEBIT_GL, CREDIT_GL, VALUE_FIELD, TAX_CODE | `/CCBJI/T_MAP_GL` |
| EXPGL_TXT, DEBIT_GL_TXT, CREDITGL_TXT | `SKAT`, chart of accounts JP00, logon language |
| RPPCAT / RPPCAT_DESC | §7 / `/CCEJ/TRPPCATE` |
| CHANNEL / CHANNEL_DESC | §7 / fixed values of domain `/CCEJ/MDM_RPPCHNL`, English (as BW) |
| BAC / BAC_DESC | WW214 / `/CCEJ/TZKTSD0023-ZKZBOTATXT` |
| PRCTR / PRCTR_TXT | §7 / `CEPCT`, controlling area of the company code, logon language, row with the latest validity (BW: valid-to 31.12.9999) |
| ACC_CODE, ACCCODE_TXT, CCJCACC, CCJCACC_TXT | `/CCBJI/T_CCJCACC` by account |
| KOSTL | Cost center of the line |
| RBELN | `AWREF` for COPA rows; blank for FI rows (as BW) |
| COPA_DOCNR | Blank (no separate COPA document in S/4); column not shown in Detail |
| DEALER, CUSTOMER, SKU, WERKS, VKORG, VTWEG, SPART, WW233, WW237 | Line or segment: WW207, KUNNR / KNDNR, material, plant, sales data |
| POSTXT | Item text `SGTXT` |
| REF_ITEMNO, ROW_NUM | Blank / `1` |

SKU is CHAR 40 in S/4 (BW: CHAR 18).

## 11. Messages
`/CCBJI/MC_SUPFEE`: period invalid, company code invalid, no authorization, document type list missing, account not mapped, nothing selected, detail capped, GH without original, conflicting segment rows, duplicate mapping row, run log empty (016).

Languages: English (original) and Japanese. Japanese texts for the program, messages, transaction, data element, domain and structure descriptions are delivered in the ZIP; list for review in `SUPPORTFEE_JAPANESE_TEXTS.md`. RPP channel texts (domain fixed values) are read in the logon language, falling back to English.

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
| O-33 | Known difference to BW: the BW program uses only the first row per (FI document, reference document, COPA document), and the BW view join multiplies FI lines with COPA rows. S/4 counts each journal line once. Same result when a COPA document has one line per account; to be measured in the comparison | Dev / Kundan | Comparison test |
| O-34 | ~~Text symbols of the BW program~~ **CLOSED 21.12.2026**: complete list 001–051, E01, E02 received and stored in `bw_sources/TEXT_SYMBOLS_ZBW_RUFIGLR_REPORTING_SUPP.txt`; ALV headings are taken from it | — | Closed |
| O-35 | ~~Rounding detail~~ **CLOSED 21.12.2026**: test program in the system showed `1 * ( 49.99 / 100 )` → text field `0.4999` → fee `0`. ABAP keeps the full precision in the text field, so BW rounds once. The build (one rounding, half away from zero) matches | — | Closed |
| O-36 | Review of the Japanese texts (`SUPPORTFEE_JAPANESE_TEXTS.md`) | CCBJI key user | Go-live |
| O-37 | Account 0405904030 has only an FI row in `/CCBJI/T_DOC_TYP` and `/CCBJI/T_MAP_GL`, so GH moves to COPA (e.g. GH 0100763230 → GP 0100763229, 9,192) stay in the FI flow. Intended, or should COPA rows be added (settings only)? | Kundan | Go-live |
| O-38 | Run log 2025/012: lines on mapped accounts 0830101000 (7), 0885101206 (4), 0885101271 (48), 0885101272 (1) are not assigned to FI and have no segment, so they are not selected; 4 segments with differing CE4JP00 rows; GH 0136947931/2025 without valid original. Compare with BW in R4R | Dev / Kundan | Comparison test |
| O-41 | Rate table: newest upload is 2023/002, used for all 2025 and 2026 runs (as BW). Some rates are negative (e.g. channel 400, −162.75 %), which turns the fee sign (2025/012: 87 Monthly rows). Is a new upload planned, and are the negative rates intended? | Kundan | BW comparison |
| O-42 | Master data gaps: RPP channel 999 has no domain text; 33 RPP categories (e.g. 634, 673, 686) have no name in `/CCEJ/TRPPCATE`; document type GH has no Japanese text (T003T) | Kundan / MDM | Go-live |
| O-39 | **On hold until posting is approved (22.12.2026).** Posting monitor and analysis app (§15.1): scope approval as a change request together with the posting phase; users (finance team / management); history choice (from go-live, back-fill from 2026/001, or BW load) | Kundan / Arun | Posting phase |
| O-40 | Fiori Launchpad set-up: embedded S/4 Launchpad (no licence) or SAP Build Work Zone on BTP (entitlement); OData V4 publishing available; abapGit standalone version supports DDLS / DCLS / SRVD / SRVB / SAJC / SAJT | Basis | Before the app build |

Closed since v1.4: O-16 routing (confirmed), O-17 first test period (Q4R 2026/001; production period validated in R4R), O-18 G* types and cost center, O-19 GH / SC / SD added, KG excluded, O-20 tax code (existing logic kept; posting phase), O-21 sign (from S/4 data), O-22 BAdI (posting phase), O-23 KAM rep / sales office from the line, O-24 three billing accounts (not added), O-25 Account P/L owner (posting phase), O-26 test data (Q4R 2026/001).

## 14. Decisions

D-21 to D-30 of v1.4 stay valid except where replaced below.

* D-31 Lift phase = reporting only; posting topics deferred (Kundan 21.12.2026, Arun Kumar 18.12.2026).
* D-32 GH lines reported under the original document via XREF2_HD; offsetting instead of suppression (Kundan approved).
* D-33 AO lines → COPA flow with characteristics from CE4JP00.
* D-34 Sign: cost = journal amount in every case (v1.6; the v1.5 rule "billing × −1" is withdrawn — BW itself reverses the billing sign).
* D-35 Brand = WW237, else WW233 (corrects v1.4 §7).
* D-36 Document type list from data: 34 types; KG excluded; GG pending.
* D-37 Profit center = cost center for TVARVC `/CCBJI/RTR_CC_BLART` types.
* D-38 Tax code and the three unmapped billing accounts: existing logic unchanged.
* D-39 No parallel ABAP sessions for reporting; they are part of the posting phase.
* D-40 Channel = ship-to customer master field `/CCEJ/KNA1_FIXED_VALUE1`, else WW220 (BW views).
* D-41 Source assignment and mapping as in the BW views: document type table by account, mapping table as inner join.
* D-42 Channel and bottler account texts in English, other texts in logon language (as BW).
* D-44 GH lines of the FI flow take the item text of the original line (same document, account, cost center), so that the offset lands in the same detail row; RBELN of a GH line shows the GH document number.
* D-45 Program, includes and transaction renamed (21.12.2026): the names first planned (`/CCBJI/RUFIGLR_REPORTING_SUPP`, `/CCBJI/RUFIGLI_REP_*`, transaction `/CCBJI/RURGL_REPSUPP`) already exist in the system for another CCBJI program. New names: program `/CCBJI/RUFIGLR_SUPPFEE_REP`, transaction `/CCBJI/SUPPFEE_REP`. The include names `/CCBJI/RUFIGLI_SUPPFEE_TOP` / `_SEL` / `_FORM` also already existed in the system, so the program has no includes: all code is in the one main program.
* D-46 Q4R test 2026/012 (22.12.2026): GP account 0405801030 showed the same cost (18,182) in the COPA and FI flows. The check of the documents showed no double count. COPA = GP 0100763207 + 0100763212, both moved by GH documents in period 12. FI = GP 0100763195 + 0100763216 + reversal 0100757290. The GH document of 0100763195 (0100763196) is posted in period 1/2026, so the move counts in period 1, as designed (§5.3). Changes from the test: message 016 when the run log is empty; headings for hidden columns.
* D-47 Japanese texts added (22.12.2026, user request). Translated by the developer from the English/BW terms. To be reviewed by a Japanese key user (O-36).
* D-48 Performance (22.12.2026, ST05 trace in Q4R: run 36 s, of which 31.6 s in the database procedure, within the §9 targets). Changes: ACDOCA also read with GJAHR = fiscal year (key field, partition pruning; check that GJAHR = RYEAR in ledger 0L); selected document types applied in the journal read (GH lines kept and checked on the original type); Detail cap with ORDER BY … LIMIT instead of ROW_NUMBER over all rows, no sort for the other levels; CE4JP00 conflict check with COUNT(DISTINCT) instead of string comparisons. Results unchanged. Measurement steps in `supportfee_test_evidence/SUPPORTFEE_PERF_CHECK.md`.
* D-49 Q4R test of 22.12.2026 (2025/012, 886,568 detail rows): results correct in all modes, but GET_DATA 34.3–35.0 s against 31.6 s before. The journal read became faster (11.8 → 4.1 s), but other steps became slower. ACDOCA has 17.3 billion rows in 18 even partitions (probably hash), so the GJAHR filter hardly prunes. Round 2: the document type filter is back in the detail step (LT_FLOW had doubled after the move); Detail skips the level grouping (rows are already unique per detail key); Monthly/Audit show the rate in the user's number format; the report lists size each column to at least its heading; hidden amount columns with the same heading get the column name added.
* D-50 Posting monitor and analysis app designed (§15.1, 22.12.2026): Fiori Launchpad, embedded analytics, no new licence. Design only; development on request after approval.
* D-51 Q4R re-test V3 (22.12.2026): all tests passed; results unchanged (2026/012 total fee 20,372-; 2025/012 still 886,568 detail rows and the same run log). GET_DATA on 2025/012: Detail 25.1–25.4 s (V1 31.6 s, V2 34–35 s), Summary 23.6 s, Monthly 23.0 s, all within the §9 targets. Further tuning has small returns and is stopped. Follow-up: text columns are sized by their values, not by their field length (V3 lists were about 4 screens wide), and duplicate hidden headings start with the column name. FICOST_ALV / COPACOST_ALV stay empty, as in BW (§10.1).
* D-52 Q4R full check V5 (23.12.2026, Japanese logon): 24 steps passed, 2 failed (B1/B2: new display version not yet imported), 2 info. All 7 rate rules verified: 20,000 of 20,000 Detail rows and 35,209 of 35,209 Monthly rows have the right rule, rate and fee. Derivations (KNA1 channel, MARA category, CE4JP00 segment, profit center = cost center) verified. Cost per account equals a direct ACDOCA total for 2025/012 and 2026/012. Reference totals 2025/012 for the BW comparison: 1,436 Summary rows, cost 8,694,668,399, support fee 2,557,014,663- (COPA 1,239,511,361-, FI 1,317,503,302-). Changes: channel / category / bottler account filters without master data give a notice (017–019) instead of an error (channel 999 is posted but not a domain value; 33 RPP categories have no name); amount columns 18 wide for the totals row.
* D-53 Maximum records removed (23.12.2026, Vaibhav: the customer always needs all data). Detail returns all rows; no sort or limit in the database; the raw result is freed after the Summary / Detail list is built. Estimate for 2025/012 (886,568 rows): about 1.6 GB while the list is open, about 2 GB peak while it is built. To be measured in Q4R; if a dialog run is stopped for memory or time, run Detail in background or raise the dialog memory limit for these users. Messages 007 and 015 are no longer used.
* D-54 Q4R test V6 (23.12.2026): all checks passed; full Detail 2025/012 = 886,568 rows, totals equal to the reference, no dump, about 1 minute, about 1.6 GB per user. Follow-up build: the 10 text columns of `/CCBJI/S_SUPFEE_RESULT` (account, credit / debit account, profit center, RPP category, channel, bottler account, account group, CCJC account names and the rule text) are STRING, so each text is stored once and shared by all rows (expected about 0.7 GB instead of 1.6 GB for the same list); text columns up to 100 wide so long and Japanese item texts fit; Japanese descriptions for all structure fields (headings of hidden columns). New reference for 2026/012: 25,358- (three GA documents posted on 23.12.2026).
* D-43 Build details (21.12.2026): profit-center-from-cost-center rule applies to the COPA flow only; `/CCBJI/RTR_CC_BLART` falls back to GA GB GC GD GP GR GS GH when not maintained (message 014); `CE4JP00` row per segment = active row first, then highest sub-number; Summary drops rows with cost 0 (as BW), Monthly and Audit keep them (as BW).

## 15. Posting phase (deferred) — design kept

Kept from v1.4 for the later phase, subject to Kundan's posting decisions:
* Modes Simulation, Posting, Posting log; P_PTASK parallel sessions (STARTING NEW TASK, group DEFAULT).
* Document layout of ECC `/CCBJI/RUFIGLR_SUPPFI_POST`: type YE; one aggregated debit line (`/CCBJI/RTR_DEBITGL`, profit center `/CCBJI/RTR_KOSTL`); one credit line per posting line; explicit tax lines; ≤ 400 lines per document; XREF1_HD via EXTENSION1 + `ACC_DOCUMENT` BAdI (reuse an existing implementation if present).
* Posting lines grouped as legacy (FI: debit/credit account, profit center, channel, cost center; COPA: debit/credit account, profit center, channel); tax code as legacy unless changed later.
* Worklist tables `/CCBJI/T_SF_DOC` / `_ITM`, lock object `/CCBJI/E_SFRUN`, atomic status update, restart from the worklist, re-post only after reversal.
* COPA result table `/CCBJI/T_SF_COPA` (33 fields of `ZJ_SUPP_COPA`), written set-based in the database.

### 15.1 Posting monitor and analysis app (Fiori Launchpad) — design only

**Status: design only, on hold. The app is not raised with CCBJI until the posting phase is approved (22.12.2026). Development starts only on request (Vaibhav), after both are approved (O-39).**

Goal: while the background posting job runs, users and management see its status, progress and values in the Fiori Launchpad. A refresh shows newly posted documents. The same app shows the current month, earlier months and year-on-year analysis.

Platform: S/4HANA embedded analytics and Fiori elements, served from the S/4 Fiori Launchpad. No SAC, no BTP and no new licence. If CCBJI's Launchpad runs in SAP Build Work Zone on BTP, that needs a BTP entitlement (O-40).

**How the job makes progress visible**
1. The job calculates (`/CCBJI/CL_SUPFEE_DATA`) and first writes the complete worklist, every document to be posted with its amounts, with status *Planned*, and commits. The planned total is visible at once.
2. It posts document by document (in parallel tasks for volume). After each document it writes *Posted* with the FI document number, or *Error* with the message, and commits. Each refresh in the app shows the new state.
3. A run header row per run holds the status (Running / Finished / Finished with errors / Cancelled), start and end time, documents total / posted / failed, and planned / posted amount. The header is updated with each commit.
4. Restart: a new run for the same period posts only open and failed documents. A period is posted again only after reversal.
5. Optional daily simulation run during the month: stores a preview with run type *Simulation*, without posting.

**Tables** (in addition to the §15 worklist; names to be confirmed at build)

| Table | Content |
|---|---|
| `/CCBJI/T_SF_RUN` | Run header: run ID, company code, fiscal year, period, run type (simulation / posting), status, user, start / end, counters, planned and posted amount |
| `/CCBJI/T_SF_DOC` / `_ITM` | Worklist documents and lines (§15) plus run ID, status, FI document number, message |
| `/CCBJI/T_SF_SUM` | Monthly result at summary level per run: account, flow (FI / COPA), channel, RPP category, bottler account, profit center, rule, rate, cost, fee. A few thousand rows per month, so years of history stay small |
| `/CCBJI/T_SF_LOG` | Run log entries per run (today a popup only) |

The full detail (about 886,000 rows per month) stays in the report and is not stored for the app.

**CDS and service**
* Interface views on the four tables, with an access control (DCL) on company code, matching `F_BKPF_BUK`.
* An analytical cube on `/CCBJI/T_SF_SUM` (dimensions fiscal year, period, account, flow, channel, RPP category, bottler account, profit center, rule; measures cost, fee). An analytical query on top, with restricted measures for current month, previous month, same month last year and year-to-date.
* Consumption views with UI annotations for the monitor (runs, documents, errors).
* An OData V4 service definition and binding.

**What the user sees**

| Part | Content |
|---|---|
| KPI tiles (standard app *Manage KPIs and Reports*, configuration only) | Status of the last run; progress (documents posted / total); planned and posted amount; errors; fee this month against last month. Tiles refresh automatically every few minutes |
| Monitor (Fiori elements list report / object page) | Runs per period → documents with a status icon (posted / planned / error), amount, and the FI document number linked to the journal entry; error messages. Refresh shows the latest state |
| Analysis (Fiori elements analytical list page) | Chart and table: month trend (12 / 24 months), month on month, year on year, year-to-date; drill-down year → month → account → channel → RPP category → bottler account; Excel export |
| Job | Standard app *Application Jobs* with an application job template for the posting program: schedule, watch and read the job log |

Default filter: the current period. Changing the period shows earlier months.

The app reads only these small tables, never ACDOCA, so a refresh takes about a second even while the job posts.

**History (decision O-39)**
* From go-live: year-on-year comparison works after 12 months.
* Back-fill with the new program (simulation, stored, not posted): possible from 2026/001. Earlier journal lines carry no bottler account, channel or RPP category.
* One-time load of the BW results (`ZJ_SUPP_COPA`): full year-on-year from day one; needs an extract and a load program.

**Delivery with `ZABAPGIT_STANDALONE`**

| Object | abapGit type | In the ZIP |
|---|---|---|
| Tables, data elements, domains, structures | TABL, DTEL, DOMA | Yes |
| Lock object, number range object | ENQU, NROB | Yes |
| Classes, programs, function group (parallel posting), transaction, message class | CLAS, PROG, FUGR, TRAN, MSAG | Yes |
| CDS views, access controls, metadata extensions | DDLS, DCLS, DDLX | Yes, with a recent abapGit version |
| Service definition / binding | SRVD, SRVB | Yes, with a recent abapGit version. Publishing the service is manual (`/IWFND/V4_ADMIN`, or *Publish* in the binding) |
| Application job catalog entry / template | SAJC, SAJT | Yes, with a recent abapGit version |
| Fiori UI app (generated Fiori elements app) | WAPA (BSP) | Possible, but the standard program `/UI5/UI5_REPOSITORY_LOAD` (upload of the app ZIP) is the safer route. Then run `/UI5/APP_INDEX_CALCULATE` |
| Launchpad catalog, space, page, tiles | — | Manual (Launchpad designer / *Manage Launchpad Spaces*) or transport |
| KPI tiles (*Manage KPIs and Reports*) | — | Manual in the app, transported with its own request |
| PFCG roles, job schedule, TVARVC entries | — | Manual |

Before the build: check the abapGit standalone version in the CCBJI system. CDS, service, job and Fiori objects need a recent version.

**Rough effort** (estimate, on top of the posting build): tables, run status and commits in the job 2–3 days; CDS, service and authorization 2–3 days; monitor and analysis app 3–4 days; KPI tiles, Launchpad content and job template 1–2 days. Total about 8–12 days, plus testing.

## 16. Delivery plan (reporting)

| Phase | Content | Days | Example, start 22.12.2026 |
|---|---|---|---|
| 1 | Structures, domain / data element, message class | 1 | 22.12.2026 |
| 2 | Database procedure: reading, GH linking, routing, CE4JP00, derivations, rates, fee, sign, aggregation, unit tests | 8 | 08.01.2027 |
| 3 | Report, selection screen, four ALV reports, run log | 5 | 15.01.2027 |
| 4 | Test in Q4R 2026/001, volume test 2026/009, fixes | 3 | 20.01.2027 |

Total 17 working days (Japan year-end 29.12–04.01 excluded). Manual steps before import: package, transport request, TVARVC entries (§8).
