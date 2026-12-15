# CIS 2026-27 – Session Handover (GAIL, SAP S/4HANA, SD/ABAP)

Handover for a new working session. Read this file first, then `CIS_2026_27_6LEVEL_IMPORT_GUIDE.md` (the running change log of every UAT / PDR change, newest at the bottom).

Status as of 15.12.2026. Last commit on the branch: `18970df`.

---

## 1. Working rules (keep these)

| Rule | Detail |
|---|---|
| Git branch | Work and push **only** on `claude/yrvg004-23-sync-status-t2y07m`. Push with `git push -u origin <branch>`. |
| Pull requests | **Do not create a PR** unless the user explicitly asks. |
| Commit trailer | End every commit message with:<br>`Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`<br>`Claude-Session: https://claude.ai/code/session_01A3BJ7ydDq6e8VDbD1uvXUk` |
| No model names | Never put a model identifier in code, comments, commits or documents. |
| Ask before fixing | When the user only asks to *check* an issue, explain first. The user has said "dont fix it" before; a fix was then reverted (see §8). |
| Mails / inputs | GAIL mails come as `.msg` uploads (or on GitHub `main`). Content is often in screenshots inside the mail. |
| Customer-facing text | Write messages to GAIL in the **first person singular** ("I checked…", not "we"). |
| Deliverables | Give the user a zip (abapGit) and/or the full `.abap` file for SE38. Send the file directly; GitHub cannot preview N1 (~750 KB). |

### ABAP constraints learned the hard way
- **SAP S/4HANA:** `KONH-VAKEY` does **not** exist (SAP KBA 2706489). Use only S/4HANA fields: VBAK-FAKSK, VBRK-RFBSK, USR21/ADR6, INDX, A350, KONM are fine. No VBUK/VBUP/KONV.
- **SE38 line limit 255 characters.** Longer lines break on paste ("Invalid line break in string template"). Split long string templates with `&&`.
- Avoid offset/length inside string templates (`{ var+2(2) }`). Move the value to a variable first.
- Language key is 1 character: `'E'`, not `'EN'`.
- New DDIC fields: read with `ASSIGN COMPONENT` so the program activates before the field exists.
- Number display in ALV: packed fields plus field catalog `inttype P / datatype DEC / decimals_out` (FORM `num_format`).

### Reading a `.msg` mail
`olefile` (`python3 -m pip install olefile`; run scripts with `python3 -I`). Body = stream `__substg1.0_1000001F`. Attachments in `__attach*/__substg1.0_37010102`. Arrows / boxes drawn on screenshots live in the compressed RTF body (`__substg1.0_10090102`; `pip install compressed_rtf`). Their positions are in the `v:shape` styles.

---

## 2. Business process

GAIL Commitment Incentive Scheme (CIS) 2026-27: post-sale discounts for polymer (PE) customers, processed through a **6-level SAP workflow**. Live in PDR since Oct-2026 discounts.

| Level | Who | T-code | Program | WF_STATUS in → out |
|---|---|---|---|---|
| L1 | Zonal PC executive (maker) | **YRVG004** | YRVG004_QAIS_EXECUTE_N1 | calculates → 20 |
| L2 | Zonal PC head | YRVG004_A | YCIS_APPROVE | 20 → 30 |
| L3 | CPC Marketing (creates rebate order ZP09) | YRVG004_E | YCIS_EXECUTE | 30 → 40 |
| L4 | CPC Finance – vetting | YRVG004_V | YCIS_VET | 40 → 50 |
| L5 | CPC Head – final approval | YRVG004_F | YCIS_APPRV5 | 50 → 60 |
| L6 | CPC Finance – posting (G2 credit note + FI + customer mail) | YRVG004_P | YCIS_DISBURSE | 60 → 70 |

- **Statuses:** 10 = with L1 (new or returned), 70 = completed. Any reject returns to L1 (status 10, `REJ_LEVEL` = the level that rejected it). Zero-value group lines are closed at L3 as `GROUP OK`.
- **Approvers:** table `YCIS_WF_APPR`. L1/L2 per sales office; L3–L6 central under office `0001`. Mail recipients for L3–L6 are found under any office; a blank e-mail falls back to SU01.
- **Approval record:** `YCIS_APPROVAL` (`YCIS_APPRVL`); grade-wise lines in `YCIS_APPRVL_GRD`; rebate log `YRVA_REBATE`.

### Scheme types (YCIS_APPRVL-SCHEME_TYPE) and options

| Code | Option | Rebate condition | Status |
|---|---|---|---|
| M | Monthly CIS | ZMIS | live |
| A / C | Annual / Annual Consistency | ZAIS / ZACD | live |
| T | Strategic Monthly Discount May'26 / June'26 (SMD) | ZSTR | **active** (`GC_SMD_ACTIVE = 'X'`) |
| N | **Additional CIS Linked Discount for Nov'26** | **PE09** | **new, built 02–03.12.2026, not yet confirmed loaded/tested** |
| U | Rebate (PSD) workflow (separate programs YCIS_REB_*) | – | live |

---

## 3. Programs in this repository (current versions)

| Program | T-code | Lines | Load method | Purpose / notes |
|---|---|---|---|---|
| **YRVG004_QAIS_EXECUTE_N1** | YRVG004 | 16,093 | **SE38 copy-paste only** (text pool would be overwritten by abapGit) | L1 calculation for all schemes, staging to L2. Contains SMD (`additional_mj_discount`), PE09 (`cis_linked_discount`), grade detail (`stage_grade_detail`), hide / duplicate logic. |
| YRVG004_QAIS_EXECUTE_N1_old | (old 3-level L1) | 15,101 | SE38 copy-paste | Old PDR 3-level L1; kept in sync only for safety fixes. |
| YCIS_APPROVE | YRVG004_A | 913 | abapGit | L2 |
| YCIS_EXECUTE | YRVG004_E | 1,595 | abapGit | L3: creates ZP09 rebate orders. More than 20 ticked lines → up to 5 parallel background jobs `YCIS_L3_REBATE_ORDERS` (INDX areas YC/YD, line locks ENQUEUE_E_TABLE). Needs S_BTCH_JOB RELE. |
| YCIS_VET | YRVG004_V | 1,113 | abapGit | L4 |
| YCIS_APPRV5 | YRVG004_F | 887 | abapGit | L5; message says whether the L6 mail was sent |
| YCIS_DISBURSE | YRVG004_P | 1,569 | abapGit | L6: BAPI_BILLINGDOC_CREATEMULTIPLE (G2), FI doc, G/L text, credit-note PDF (Smart Form YRV_CREDIT_NOTE) mail **only to the customer's own e-mail IDs** (KNA1-ADRNR → ADR6). SAP error reason kept in Remarks + result list. |
| YCIS_REBATE_REPORT | YRVG052 | 988 | abapGit | Rebate order report + Approval Note (Adobe form ZCIS_PSD_APPR_NOTE, AMT_WORDS). Shows only CIS grades (YRVA_GRADE_CISD). |
| YCIS_REB_APPROVE / _EXECUTE / _VET / _APPRV5 / _DISBURSE | rebate (PSD) L2–L6 | 391–668 | abapGit | Rebate workflow, scheme U |
| YRVU001_REB_CALC_M2_N1 | YRVU015 | 2,968 | – | Rebate calculation (new 6-level version) |
| YRVU004_REB_CALC_COND_VARIANTM | **YRVU016** | 337 | – | Variant run; since 25.08.2026 calls YRVU001_REB_CALC_M2_N1 and lists variants of **M2_N1** only (see §8) |
| YCIS_REMINDER | job | 322 | – | Daily L1/L2 reminder (YCIS_DISC_REL) |
| YCIS_SHORTFALL_MC | YGCIS_SHORTFALL / YCIS_SHORTFALL | 390 | – | Maker/checker for YCIS_SHORTFALL |
| YCIS_MASTER_CHECK | – | 561 | – | Master-data checker per customer + period |

The repository also contains other GAIL/ONGC objects (ZGEM_*, ZATC_*, DME/COPA, YRGG015…). They are **not** part of CIS; ignore them unless asked.

### On/off switches (constants)
- `GC_SMD_ACTIVE = 'X'` in N1 + the 5 L2–L6 programs. In N1 the SMD radio `r_addmj` is a normal radio button; to hide it again use `PARAMETERS r_addmj NO-DISPLAY`.
- `GC_CISL_ACTIVE = 'X'` in N1 + the 5 L2–L6 programs (PE09 option: N1 `r_cisl`, L2–L6 `p_cisl`).

---

## 4. Packages (zips) – which to use

| Zip | Use |
|---|---|
| **`CIS_2026_27_CIS_LINKED_PE09_02DEC.zip`** | **Current.** abapGit: YCIS_APPROVE, YCIS_EXECUTE, YCIS_VET, YCIS_APPRV5, YCIS_DISBURSE, YCIS_REBATE_REPORT. `COPY_PASTE_SE38/YRVG004_QAIS_EXECUTE_N1.abap` (16,093 lines). Contains **all** fixes up to 03.12.2026. |
| `CIS_2026_27_PDR_GO_LIVE_package.zip` | Full set (above + YCIS_REB_* + N1_old). Kept in sync with the latest code. |
| Older: `_PDR_FIX_24NOV`, `_PP_GRADE_FIX_25NOV`, `_CN_MAIL_FIX_26NOV`, `_SMD_ACTIVATE_30NOV`, `_SMD_QAR_16NOV`, `_UAT_11-13NOV`, `_ALL_CHANGES_10-16NOV` | **Superseded**, do not use. |

**abapGit zip layout:** flat. `.abapgit.xml` (FOLDER_LOGIC FULL, STARTING_FOLDER /src/, IGNORE `/README.txt` and `/COPY_PASTE_SE38/*`), `src/<prog>.prog.abap` + `.prog.xml` (TPOOL with title and selection texts), `README.txt`, `COPY_PASTE_SE38/`. Build with `zip -qX -D -r` (**no folder entries**; nested / folder-entry zips showed no objects in abapGit standalone). The source `.prog.xml` files are in `CIS_2026_27_PDR_GO_LIVE_package.zip` → `src/`.

**After loading, check:** each of the 7 programs contains `gc_cisl_active` (YCIS_REBATE_REPORT: `WHEN 'N'`). N1 contains `r_cisl`, `r_addmj RADIOBUTTON` and `cis_linked_discount`.

---

## 5. Latest feature – Additional CIS Linked Discount for Nov'26 (PE09)

Source: PMG circular GAIL/PMG/PSD/2026-27/X,Y/Nov-2026/PE/Amend (25.11.2026); GAIL BIS answers 01.12 and 03.12.2026. Client document: `CIS_2026_27_Additional_CIS_Linked_Discount_PE09.docx`.

- **Slabs (VK11 condition PE09):** sales org 5000, A350 key; fallback KONH by kappl / kschl / validity (no VAKEY). Scale on % of MCQ: **≥75 → X, ≥90 → Y, ≥100 → Z** (Rs./TO, maintained negative; DVR dummy 500 / 1000 / 1500).
- **Calculation (N1 FORM `cis_linked_discount`):**
  1. The run sets `gv_cisl`, temporarily sets `r_month = 'X'` and runs the normal **monthly CIS** logic (lifting, group lifting / group MCQ, MCQ %, waivers).
  2. Then:
     - "S/F Waiver" → rate X (whatever the %).
     - "<Mon> Waiver" (customer waiver) → no line.
     - Otherwise the highest PE09 scale reached (unrounded %); below 75 % → no line.
  3. Quantity = the customer's own A/B/OG lifting = `ind_lift_qty` − S922 qty of `r_nodisc` grades (YCIS_NODISC_GRD) − channel 60.
  4. Amount = qty × rate.
- **Exclusions / workflow:**
  - Customers with an existing PE09 rebate are excluded (where-clause uses `CO_PE09`).
  - Staged as scheme **N** / condition **PE09**.
  - Rows show **VERIFIED** after Execute, like SMD.
- **Texts (GAIL 03.12):**
  - Radio / option text: "Additional CIS Linked Discount for Nov'26".
  - L1 output title and Remarks: "Additional CIS Linked Discount for <Mon>'<YY>".
  - Order reference (BSTKD, max 35 characters): "Addl CIS Linked Discount for Nov'26".
  - YRVG052: "Additional CIS Linked Discount".
- **Output:** "MCQ" heading only; Seasonal Indicator / Waiver Month 1 / Waiver Month 2 not shown (L1 and L2–L6); new columns Slab (% of MCQ), A/B/OG Qty (Discount), Slab Rate (Rs./MT), Total Amount (Rs.).
- **Data GAIL maintains:**
  - PE09 final rates in QAR / PDR.
  - YCIS_NODISC_GRD = PS / GS / Powder / Polyfines MPGs.
  - YCIS_SHORTFALL for the month (PMG says no shortfall grade for Nov'26).
  - YRVA_QAIS_DATA: MCQ M8 = Nov, waiver months.
- **Open:** final rates; UAT test customers with expected amounts. User has not yet confirmed a successful load / test.

## 6. Strategic Monthly Discount (SMD, scheme T) – how it works

- **Program:** N1 FORM `additional_mj_discount`.
- **Period:** May / June 2026 only, one month per run. June is blocked for an office while May SMD of that office is pending L1–L6.
- **Eligible customers:** CIS entry (earliest MoU begin of records with MOU_ENDDA ≥ 01.06.2026) in **June / July 2026**; current (latest YYTIMESTAMP) record active and MOU_ENDDA ≥ 30.09.2026; not a module record.
- **Lifting:** S922. Applicable MPGs = YRVA_HDPE_GRADES ∪ YRVA_LLDPE_GRADE ∪ YRVA_OTHER_GRADE ∪ YRVA_OTHER_GRAD1, plus A/B/NA/OG/NOG variants of the same material family (MVKE, FORM `mat_family`), plus Raffia MPGs.
- **Rates:** Raffia MPGs **hard-coded** Y3, Y4, 07, D0, 66, G1, 22, A8, J6, J7 → Rs. 4000/MT; other grades Rs. 3000/MT.
- **MCQ:** run-month MCQ (COMMITED_QTY_Mn, M1 = April); fallback = MCQ of the entry month. **Lines with MCQ 0 are deleted.**
- **Output:** L2–L6 show CIS Entry Date, Raffia / Other qty and rate.

---

## 7. Key tables (data, not code)

| Table | Content |
|---|---|
| YRVA_QAIS_DATA | CIS master: customer, QAIS_NO, MOU_BEGDA/ENDDA, INACTIVE, YYTIMESTAMP (versions), COMMITED_QTY_M1..M12, WAIVER_1/2/3, KVGR2, VKBUR, MODULE_IDENTITY |
| S922 | LIS rebate statistics (lifting per customer / day / MPG). **The CIS programs read lifting only from here.** |
| YRVA_GRADE_CISD | CIS grades (YY_GRADE = MPG, YY_MATNR) – no PP |
| YRVA_HDPE_GRADES / YRVA_LLDPE_GRADE / YRVA_OTHER_GRADE / YRVA_OTHER_GRAD1 | Grade lists from earlier sector discounts (PE07 / PE08 / PE32 / PE31). Used **together** as "all PE grades" for SMD. |
| YCIS_NODISC_GRD | Non-discount MPGs (PS / GS / Powder / Polyfines): count for %, no discount |
| YCIS_SHORTFALL | Shortfall grades per period (maker/checker) |
| YCIS_WAIVER_RULE | Waiver rules |
| YCIS_WF_APPR | Approvers + e-mail |
| YCIS_DISC_REL | PMG discount release dates (reminder job) |
| YCIS_APPRVL / YCIS_APPRVL_GRD / YRVA_REBATE | Workflow records / grade lines / rebate log |
| A350 + KONM | Condition records (ZMIS, PE09, …) with scales |

---

## 8. Open / pending items

1. **SMD – MCQ 0 after upward revision (customers 35428, probably 33300).**
   - **Cause:** the current record of a revised CIS has MCQ 0 for the months before the revision. The entry-month MCQ fallback then finds 0 → line deleted.
   - **Fix written in commit `528076c`, then reverted in `bd91a33`** on the user's instruction "dont fix it".
   - The fix: take the entry-month MCQ from the newest **earlier version** that has it (`lt_ver` copy of `lt_all` before de-duplication); else the first month with an MCQ in the current version.
   - **Re-apply only when the user says so** ("apply the SMD MCQ fix"). Alternative: GAIL corrects the MCQ in the revised record.
2. **SMD data in PDR:** compare the MPGs in S922 May–June 2026 with the grade tables. Check the 10 Raffia materials' MPGs in PDR MVKE (QAR vs PDR MPG differences reported).
3. **YRVU016 variant not shown (QD discount, Nov).** The variant F4 lists only variants of `YRVU001_REB_CALC_M2_N1` with VARID-EDAT ≥ period-from and the variant period inside the period. Users create variants in YRVU015, which probably still runs the old `YRVU001_REB_CALC_M2` → empty list. Options given:
   - A: create the variant on M2_N1;
   - B: point YRVU015 to M2_N1 (SE93);
   - C: code change to list both programs;
   - D: revert YRVU016 to M2.
   **Awaiting GAIL's VARID check.**
4. **Nov'26 monthly CIS – I24A200U A (1 MT, invoice 5011156962, customer 23102) not counted.**
   - Not a program bug: the invoice item is **missing in S922** (LIS not updated).
   - GAIL to check: MVKE material statistics group (VERSG) and MPG of I24A200U A; VBRP-KONDM; YRVA_GRADE_CISD; then statistical setup OLI9 + LBW2.
   - Offered: a check report listing VBRP items of CIS customers missing in S922.
5. **PE09:** final rates and UAT pending (§5).
6. **Not done / offered earlier:**
   - auto-reject of old orders (needs ABGRU);
   - YRVR167 credit-note change;
   - adding N1 to abapGit (needs its text elements).

## 9. Fix history (short, newest first)

| Date | Change |
|---|---|
| 03.12 | PE09: name "for Nov'26", MCQ heading, no Seasonal / Waiver Month columns; Word doc |
| 02.12 | PE09 new option (N1 + L2–L6 + YRVG052); KONH-VAKEY removed (S/4HANA) |
| 01.12 | SMD MCQ-revision fix → **reverted** (user) |
| 30.11 | SMD activated (`GC_SMD_ACTIVE = 'X'`, N1 radio visible) |
| 26.11 | L6 credit-note mail only to the customer's own e-mail IDs (not all KNVP partners) |
| 25.11 | YRVG052 / N1: grade lines only for CIS grades (PP IHP120 OG showed a discount; the order total was correct) |
| 24.11 | L5→L6 mail recipients / sender; L6 SAP error reason + result list; L3 parallel background jobs; SE38 255-character fix |
| 17–18.11 | PDR go-live package; SMD hidden for go-live |
| 10–16.11 | SMD QAR fixes (eligibility, VERIFIED, L2–L6 option + columns, number format, amount in words) |
