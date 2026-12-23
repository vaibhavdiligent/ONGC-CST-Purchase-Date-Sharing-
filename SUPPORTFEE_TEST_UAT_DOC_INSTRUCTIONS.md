# Instructions: create the Support Fee test document and UAT script

You are asked to create **two Word documents (.docx)** for the CCBJI Support Fee development (RICEF GAP-1000002273). Use your Word / docx skill. Work only from the input files listed below. **Never invent a test result, value or date.**

## 1. Background (short)

* **Customer:** CCBJI (Coca-Cola Bottlers Japan), company code **7827**. The developer is Diligent Consulting; the customer's functional contact is Kundan (Accenture).
* **What was built:** an S/4HANA report that replaces the BW report `ZBW_RUFIGLR_REPORTING_SUPP`. It calculates the Accounts PL support fee from the universal journal (ACDOCA) and shows four lists: Summary, Detail, Monthly report and JC audit report.
* **Scope:** the Lift phase covers **reporting only**. Posting (FI document type YE), simulation, the COPA result table and the dashboard are **deferred** to a later phase. Do not test or describe them as delivered.
* **Objects:**
  * Program `/CCBJI/RUFIGLR_SUPPFEE_REP`, transaction `/CCBJI/SUPPFEE_REP`;
  * Database procedure class `/CCBJI/CL_SUPFEE_DATA` (AMDP, with 10 ABAP Unit tests);
  * Structures `/CCBJI/S_SUPFEE_RESULT`, `/CCBJI/S_SUPFEE_MONTH` and `/CCBJI/S_SUPFEE_AUDIT`;
  * Message class `/CCBJI/MC_SUPFEE`, domain and data element `/CCBJI/RTR_TOT`;
  * Package `/CCBJI/SUPPFEE`.
* **Settings:** TVARVC `/CCBJI/RTR_DOC_TYPE` (34 document types) and `/CCBJI/RTR_CC_BLART`.
* **Test system:** Q4R client 100. Tests ran on 22–23.12.2026, in English and Japanese logons.
* **Languages:** English and Japanese.

## 2. Input files

All are in the repository. If any file is missing, stop and ask the user.

| File | Use |
|---|---|
| `TSD_CCBJI_SupportFee_S4HANA.md` | Design: logic (§5–§7), reports (§10), messages (§11), test plan (§12), open items (§13, O-xx), decisions (§14, D-xx), performance (§9) |
| `SUPPORTFEE_abapGit_IMPORT_GUIDE.md` | Prerequisites, TVARVC entries, transport and import steps |
| `SUPPORTFEE_JAPANESE_TEXTS.md` | Japanese screen and field names (use them in the UAT script) |
| `supportfee_test_evidence/SUPPORTFEE_Q4R_TEST_V*.md` | The test instructions (what was tested) |
| `supportfee_test_evidence/SUPPORTFEE_Q4R_TEST_RESULT_V2.md`, `_V3.md`, `_V5.md`, `_V6.md` | The **actual results** |
| `supportfee_test_evidence/SUPPORTFEE_Q4R_RESULT_GP_0405801030.md` | Analysis of the GH / GP case (no double count) |
| `supportfee_test_evidence/SUPPORTFEE_Q4R_TEST_RESULT_V7.md` | Results of the last build (memory tuning, Japanese column names). **May not exist yet.** If it is missing, mark the V7 items as *Pending* |
| Screenshots `SUPPORTFEE_V5_*.png`, `SUPPORTFEE_V6_*.png`, `SUPPORTFEE_V7_*.png` | Evidence. The user attaches them if available. Insert a screenshot where its file name matches a test; otherwise write *Evidence: <file name>* |

**Newest result wins.** V6 replaces V5 where they overlap, and V7 replaces V6.

## 3. Rules

* **Use recorded values only.** Copy numbers exactly. SAP format in the results: `8.694.668.399` = 8,694,668,399, `27,53` = 27.53 %, and a trailing `-` means negative. In the documents, use the English format `8,694,668,399` and `-2,557,014,663`.
* **Keep obsolete tests visible.** Some earlier tests no longer apply:
  * *Maximum records* (V5 F6, G7) was removed on 23.12.2026;
  * channel, category and bottler account checks are now notices, not errors (V6 Z4/Z5).

  Show them as *Superseded*, with the reason. Don't present them as failed.
* **No personal data.** Do not copy SAP user IDs, names of people other than the roles above, or passwords. Write "tester" or "posting user".
* **Mark pending items as Pending.** Never mark something Passed that was not run. Today these are pending:
  * unit tests (they cannot run in the Q4R client; they must run in DEV);
  * the BW comparison (planned in R4R);
  * V7, if its result file is missing.
* **Language:** English. In the UAT script, give each screen field and button in English with the Japanese label in brackets, taken from `SUPPORTFEE_JAPANESE_TEXTS.md`, because CCBJI users log on in Japanese.
* **Layout:** A4 landscape for the test tables, portrait for the cover page. Tables with a shaded header row and repeated header rows on page breaks. Page numbers, and a header line with the document title.

## 4. Document 1 – `CCBJI_SupportFee_Test_Document.docx`

Purpose: proof of the developer and system tests done in Q4R. This document is already executed.

### Sections

1. **Cover:** title *Accounts PL Support Fee – Test Document (S/4HANA, Lift phase: reporting)*, RICEF ID, version 1.0, date, prepared by *Diligent Consulting*. Then a version table.
2. **Scope and objects:** the objects from section 1, what is out of scope, and the test system.
3. **Test approach:**
   * tests ran in rounds V1–V7, each after a build;
   * a round table: version, date, main change, result. Take it from the result files and from TSD decisions D-45 to D-54.
4. **Test cases:** one table with these columns:
   * ID
   * Area
   * Description
   * Test data (period, selection)
   * Expected result
   * Actual result
   * Status (Passed / Failed / Superseded / Pending)
   * Version
   * Evidence

   Use at least the test cases in section 6, with the values from the result files.
5. **Reconciliation:**
   * the 2025/012 reference totals (C1 in V5): by Data Source and by Calculation rule;
   * the top 10 accounts (C3);
   * the extra check: cost per account equals a direct ACDOCA total for 2025/012 and 2026/012;
   * the new 2026/012 reference of -25,358 after the postings of 23.12.2026 (V6).
6. **Performance:** GET_DATA times per version (V1 31.6 s, V2 34–35 s, V3 25.1–25.4 s, V6 28.0 s for full Detail), full Detail of 886,568 rows (time, memory 1.6 GB in V6; V7 value if available), and the TSD §9 targets.
7. **Defects and changes during testing:** one row per issue found and fixed. Columns: issue, found in, fix, version, retest result. Take them from the "Problems" sections of each result file and from TSD D-45 to D-54. Examples:
   * object names already in use, so renamed and merged into one program;
   * run log gave no message when empty;
   * hidden column headings blank, then duplicated;
   * rate shown as 27.53 in Monthly and Audit;
   * headings cut off, then lists too wide;
   * channel 999 refused;
   * JC audit total cut off;
   * Maximum records removed;
   * memory 1.6 GB;
   * item texts cut off;
   * hidden column names in English in a Japanese logon.
8. **Known differences and open items:** take these from TSD §13, as one row each with owner and "needed before":
   * O-33 (BW row multiplication), O-37 (account 0405904030 FI only), O-38 (run log entries), O-41 (rates from 2023/002, negative rates), O-42 (master data gaps), O-27 (document type GG);
   * the posting phase.
9. **Conclusion:** one short paragraph. State what is proven (calculation, rules, derivations, reconciliation to ACDOCA, all four lists, filters, messages, Japanese, performance) and what is still open (unit tests in DEV, BW comparison in R4R, V7 if pending).

## 5. Document 2 – `CCBJI_SupportFee_UAT_Script.docx`

Purpose: a script for CCBJI business users to execute and sign off. Leave the *Actual result*, *Status*, *Tester* and *Date* columns **empty** for the users to fill in.

### Sections

1. **Cover:** title *Accounts PL Support Fee – User Acceptance Test Script*, version, date, system (to be filled in: Q4R or R4R), test period (to be filled in; Kundan proposed January 2026 for the first test, with the comparison in R4R).
2. **Prerequisites:**
   * user authorization `F_BKPF_BUK` (display) for 7827;
   * transaction `/CCBJI/SUPPFEE_REP`;
   * TVARVC entries maintained;
   * the BW report output for the same period, for the comparison;
   * a Japanese or English logon.
3. **How to run the report:** step by step, with each screen field in English (Japanese):
   * Fiscal Year (会計年度), Posting Period (転記期間), Company Code (会社コード), Document Type, G/L Account, Cost Center, RPP Channel, RPP Category, Bottler Account Code;
   * the four list options;
   * *Show run log*;
   * what the run log means. Use the TSD §10 and the import guide.
4. **UAT scenarios.** Columns:
   * UAT ID
   * Scenario
   * Steps
   * Expected result
   * Actual result (empty)
   * Status (empty)
   * Tester / date (empty)
   * Comment (empty)

   Include at least:
   * UAT-01 Summary for the test period: totals agree with the BW report (per account and in total). The FS / BW comparison is the acceptance criterion.
   * UAT-02 Detail: document-level rows. Spot-check 5 documents against FB03 (click the document number).
   * UAT-03 Monthly report: totals equal the Summary; compare with BW Monthly.
   * UAT-04 JC audit report: totals equal the Summary; compare with BW JC audit.
   * UAT-05 Rates: for one row of each calculation rule (FI-GL, FI-GL-CC, COPA-GL, COPA-GL-CC, RPP Category-GL, BAC & Channel, Channel), the % matches the rate master `/CCBJI/T_SUP_FEE` of the newest upload period.
   * UAT-06 GH documents: a cost moved to COPA by a GH document appears in COPA under the original document and is not also counted in FI.
   * UAT-07 Reversal: a reversal reduces the support fee in its own period.
   * UAT-08 Filters: G/L account, cost center, RPP channel (including 999), RPP category, bottler account; the totals of filtered runs add up.
   * UAT-09 Run log: entries are understood. Unmapped accounts and GH documents without an original are followed up.
   * UAT-10 Excel export of each list.
   * UAT-11 Japanese logon: screens, headings and messages in Japanese.
   * UAT-12 Large month: full Detail list opens within an acceptable time.
   * UAT-13 Authorization: a user without `F_BKPF_BUK` display for 7827 is refused.
5. **Expected differences to BW** (explain them so users do not log them as defects):
   * rounding per detail row (±1 yen per row possible);
   * O-33, rows multiplied in BW's view join;
   * value fields outside BW's COPA sum (accepted by Kundan);
   * periods before account-based COPA.

   Use TSD §6 and §13.
6. **Defect log:** an empty table with columns No., UAT ID, description, severity, raised by, date, status, resolution.
7. **Sign-off:** a table with role, name, signature and date, for:
   * CCBJI business owner (Account P/L);
   * CCBJI key user;
   * Kundan Kumar (Accenture, functional);
   * Diligent Consulting (developer).

   Add the statement *"The Support Fee report (Lift phase: reporting) is accepted for transport to production"*, followed by a list of open items accepted at sign-off.

## 6. Test cases for Document 1 (minimum)

| ID | Area | What | Source |
|---|---|---|---|
| T-01 | Install | All objects of `/CCBJI/SUPPFEE` active; transaction starts | V5 A1, A2; V6 Z0 |
| T-02 | Unit tests | 10 ABAP Unit tests of `/CCBJI/CL_SUPFEE_DATA` | **Pending** (not allowed in the Q4R client; run in DEV) |
| T-03 | Calculation | Summary 2026/012: every fee = cost × rate, rounded half away from zero | V3 R2, V5 B1, V6 Z1 |
| T-04 | GH / GP | GP account 0405801030: COPA and FI rows come from different documents, no double count; GH in period 1 counts in period 1 | `RESULT_GP_0405801030`, V2 T4 |
| T-05 | Lists | Summary, Detail, Monthly and JC audit give the same total (2026/012 and 2025/012) | V2 T7, V5 C2, V6 Z1 |
| T-06 | Rate rules | One row per rule verified against `/CCBJI/T_SUP_FEE` (period 2023002); 20,000 Detail rows and 35,209 Monthly rows checked | V5 D1, D2 |
| T-07 | Derivations | Channel from KNA1, category from MARA, segment from CE4JP00, profit center = cost center for G-type documents | V5 E1–E3 |
| T-08 | Reconciliation | Cost per account = ACDOCA (2025/012 and 2026/012) | V5 extra check |
| T-09 | Filters | Document type, G/L account, cost center, channel, category, bottler account; channel 999 | V5 F1–F4, V6 Z4 |
| T-10 | Run log | Popup with entries; message when empty; message when unticked | V2 T3, V3 R5, V5 F5 |
| T-11 | Messages | Period, company code, unmapped account (errors); unknown channel / category / bottler account (notices) | V5 G1–G3, V6 Z5 |
| T-12 | Navigation | F4 help on document type; FB03 from the document number | V5 F7, F8 |
| T-13 | Display | Headings readable; rate format 27.53; hidden column names; list widths; JC audit total readable | V3 R3, V6 Z1–Z3, V7 (if available) |
| T-14 | Japanese | Selection screen, headings, messages and run log in Japanese; hidden column names | V5 H, V7 Y4 (if available) |
| T-15 | Performance | Large period 2025/012: times per version; full Detail 886,568 rows, time and memory | V2 T9, V3 R4, V6 Z6, V7 Y2 |
| T-16 | Superseded | Maximum records (V5 F6, G7): field removed on 23.12.2026 | V5, TSD D-53 |
| T-17 | BW comparison | Totals per account against the BW report for the same period | **Pending** (R4R) |

## 7. Output

1. Save both files in the repository root:
   * `CCBJI_SupportFee_Test_Document.docx`
   * `CCBJI_SupportFee_UAT_Script.docx`
2. Open each file again and check:
   * no table cell is empty except the UAT columns meant to be filled in;
   * every Passed status points to a result file;
   * no user IDs appear.
3. Tell the user:
   * the file paths;
   * the number of test cases and how many are Passed, Superseded and Pending;
   * any input that was missing.
