# Support Fee (GAP-1000002273) — abapGit ZIP Import Guide

Import file: **`SUPPORTFEE_abapGit.zip`** (upload with `ZABAPGIT_STANDALONE` → *Import ZIP*).
Source folder in the repository: `supportfee_abapgit/` (`.abapgit.xml` + `src/`).
Design: `TSD_CCBJI_SupportFee_S4HANA.md` v1.6. Scope: **reporting only** (Lift phase).

---

## What's inside (12 objects, all in the `/CCBJI/` namespace)

| Object | Type | Purpose |
|---|---|---|
| `/CCBJI/RTR_TOT` | Domain | Amount DEC 15,0 (whole yen), as BW `Z_RTR_TOT` |
| `/CCBJI/RTR_TOT` | Data element | Amount |
| `/CCBJI/S_SUPFEE_RESULT` | Structure | Summary / Detail line (51 fields, as BW `ZSRTR_RESULT`) |
| `/CCBJI/S_SUPFEE_MONTH` | Structure | Monthly report line (as BW `ZSRTR_MONTHRES`) |
| `/CCBJI/S_SUPFEE_AUDIT` | Structure | JC audit report line (as BW `ZSRTR_AUDITRES`) |
| `/CCBJI/MC_SUPFEE` | Message class | Messages 000–019 |
| `/CCBJI/CL_SUPFEE_DATA` | Class (AMDP) | Database procedures `GET_DATA` and `CALC_RATES`, with ABAP Unit tests |
| `/CCBJI/RUFIGLR_SUPPFEE_REP` | Program | Main report (one program, no includes): selection screen, local class `LCL_APP` (logic, texts, ALV), text symbols and selection texts |
| `/CCBJI/SUPPFEE_REP` | Transaction | Starts the report |

Existing objects used (not in the ZIP): data element `/CCBJI/RTR_INC_PERCENT`, tables
`/CCBJI/T_MAP_GL`, `/CCBJI/T_DOC_TYP`, `/CCBJI/T_SUP_FEE`, `/CCBJI/T_CCJCACC`,
`/CCEJ/TRPPCATE`, `/CCEJ/TZKTSD0023`, data elements `/CCEJ/MDM_RPPCHNL`,
`/CCEJ/MDM_RPPCAT`, `/CCEJ/MDM_BOTACCT`, and the SAP tables ACDOCA, BKPF, CE4JP00,
MARA, KNA1, T001, TKA02, TCURX, T003, TVARVC, SKAT, CEPCT, DD07T.

---

## Before the import (DEV)

1. Package **`/CCBJI/SUPPFEE`** exists (created manually).
2. A **workbench transport request** exists for GAP-1000002273.
3. `/CCBJI/` namespace is modifiable (SE06) and `ZABAPGIT_STANDALONE` is available.

## Import

4. `ZABAPGIT_STANDALONE` → *New Offline* → package `/CCBJI/SUPPFEE` → *Import ZIP* → choose `SUPPORTFEE_abapGit.zip` → *Pull*; select the transport request when asked.
5. Activate everything (abapGit mass activation). If something stays inactive, activate in this order in SE80:
   domain → data element → structures → message class → class → program → transaction.
6. If the transaction is not created by the import: SE93 → `/CCBJI/SUPPFEE_REP` → *Program and selection screen (report transaction)* → program `/CCBJI/RUFIGLR_SUPPFEE_REP`, screen `1000`, GUI support for SAP GUI for HTML / Java / Windows.

## Settings after the import (STVARV, customizing request)

7. **`/CCBJI/RTR_DOC_TYPE`** — *Selection option*, single values (I / EQ):
   `FS GA GB GC GD GP GR GS AB DR SA SB KR UQ 7M FZ RP KA WE SK WA WL RW RV RE FX 7K 7L BA RJ Z9 GH SC SD`
   (34 types; KG not included; add GG only if Kundan confirms). **Mandatory** — without it the report stops with message 004.
8. **`/CCBJI/RTR_CC_BLART`** — *Selection option*, single values: `GA GB GC GD GP GR GS GH`.
   Optional: if it is missing the program uses exactly this list and shows message 014.

## Checks after the import

9. **Selection texts**: SE38 → program → *Goto → Text elements → Selection texts*. If a text looks cut off or empty, enter it there (Fiscal Year, Posting Period, Company Code, Document Type, G/L Account, Cost Center, RPP Channel, RPP Category, Bottler Account Code, Summary, Detail, Monthly report, JC audit report, Show run log).
10. **Unit tests**: SE24 → `/CCBJI/CL_SUPFEE_DATA` → *Class → Run → Unit Tests* (Ctrl+Shift+F10). All 10 tests must be green. They check the % lookup order, the 0 % stop, negative rates, rows without rate and the rounding (half away from zero, per row).
11. **First run** in Q4R: company code 7827, year 2026, period 001, Summary. Then Detail, Monthly and Audit.

## Japanese texts

The ZIP contains Japanese translations (language J) for:
* the program title, text symbols (ALV headings, run log) and selection texts;
* messages 000–019;
* the transaction text;
* the data element, the domain and the three structure descriptions.

The full list, with English next to Japanese, is in `SUPPORTFEE_JAPANESE_TEXTS.md`.

12. **Check after import:** log on in Japanese (language JA) and start `/CCBJI/SUPPFEE_REP`. The selection screen and the ALV headings must be in Japanese.
    If they are still in English, the abapGit version did not import the translations. Enter them with SE63, using the object types listed in `SUPPORTFEE_JAPANESE_TEXTS.md`.
13. **Review:** a Japanese key user reviews the wording before go-live. Corrections go directly into SE63, or back to the developer for the ZIP.

The calculation rule values (FI-GL, COPA-GL, …) stay the same in every language, as in BW. Master data texts (G/L account, profit center, RPP category, bottler account, RPP channel) come from the system in the logon language.

## If activation reports errors

Send the error list (SE80 → *Inactive objects* → activate → *Display log*, or a screenshot) and they will be fixed.
The SQLScript in `/CCBJI/CL_SUPFEE_DATA` is checked by the system only at activation; error messages there name the line of the procedure.

---

## Program behaviour (short)

* **Modes**: Summary (default), Detail, Monthly, JC audit — same columns and headings as the BW report.
* **Calculation** runs in HANA in one statement per run (`/CCBJI/CL_SUPFEE_DATA=>GET_DATA`); only the result is sent to the program.
* **Detail** always shows all rows (no limit). A full month can have about 900,000 rows (2025/012: 886,568; about 1.6 GB measured before the text tuning, about 0.7 GB expected after it); if a dialog run stops for memory or time, run it in background (F9) or ask Basis to raise the dialog memory limit.
* **Run log** (checkbox, default on): popup with GH documents without original, segments with several CE4JP00 rows, accounts without mapping row or without flow assignment. The popup appears only when there are entries; otherwise the status bar shows message 016 *Run log has no entries*.
* **Filters on RPP channel, RPP category, bottler account**: a value without master data (for example channel 999) gives notice 017 / 018 / 019, and the filter is still applied. Only a G/L account outside the mapping table is refused (005).
* **Languages**: English and Japanese. Program texts, selection texts, ALV headings, messages and the transaction text follow the logon language (see below).
* **FI document**: click on the document number (Detail, Audit) opens FB03.
* **Authorization**: `F_BKPF_BUK`, activity 03, for the company code.
* Not in this build: Simulation, Posting, COPA result table (posting phase).
