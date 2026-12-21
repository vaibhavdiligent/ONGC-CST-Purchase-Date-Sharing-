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
| `/CCBJI/MC_SUPFEE` | Message class | Messages 000–015 |
| `/CCBJI/CL_SUPFEE_DATA` | Class (AMDP) | Database procedures `GET_DATA` and `CALC_RATES`, with ABAP Unit tests |
| `/CCBJI/RUFIGLR_SUPPFEE_REP` | Program | Main report, with text symbols and selection texts |
| `/CCBJI/RUFIGLI_SUPPFEE_TOP` | Include | Data and constants |
| `/CCBJI/RUFIGLI_SUPPFEE_SEL` | Include | Selection screen |
| `/CCBJI/RUFIGLI_SUPPFEE_FORM` | Include | Local class `LCL_APP` (logic, texts, ALV) |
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
   domain → data element → structures → message class → class → includes → program → transaction.
6. If the transaction is not created by the import: SE93 → `/CCBJI/SUPPFEE_REP` → *Program and selection screen (report transaction)* → program `/CCBJI/RUFIGLR_SUPPFEE_REP`, screen `1000`, GUI support for SAP GUI for HTML / Java / Windows.

## Settings after the import (STVARV, customizing request)

7. **`/CCBJI/RTR_DOC_TYPE`** — *Selection option*, single values (I / EQ):
   `FS GA GB GC GD GP GR GS AB DR SA SB KR UQ 7M FZ RP KA WE SK WA WL RW RV RE FX 7K 7L BA RJ Z9 GH SC SD`
   (34 types; KG not included; add GG only if Kundan confirms). **Mandatory** — without it the report stops with message 004.
8. **`/CCBJI/RTR_CC_BLART`** — *Selection option*, single values: `GA GB GC GD GP GR GS GH`.
   Optional: if it is missing the program uses exactly this list and shows message 014.

## Checks after the import

9. **Selection texts**: SE38 → program → *Goto → Text elements → Selection texts*. If a text looks cut off or empty, enter it there (Fiscal Year, Posting Period, Company Code, Document Type, G/L Account, Cost Center, RPP Channel, RPP Category, Bottler Account Code, Summary, Detail, Monthly report, JC audit report, Maximum records (Detail), Show run log).
10. **Unit tests**: SE24 → `/CCBJI/CL_SUPFEE_DATA` → *Class → Run → Unit Tests* (Ctrl+Shift+F10). All 10 tests must be green. They check the % lookup order, the 0 % stop, negative rates, rows without rate and the rounding (half away from zero, per row).
11. **First run** in Q4R: company code 7827, year 2026, period 001, Summary. Then Detail, Monthly and Audit.

## If activation reports errors

Send the error list (SE80 → *Inactive objects* → activate → *Display log*, or a screenshot) and they will be fixed.
The SQLScript in `/CCBJI/CL_SUPFEE_DATA` is checked by the system only at activation; error messages there name the line of the procedure.

---

## Program behaviour (short)

* **Modes**: Summary (default), Detail, Monthly, JC audit — same columns and headings as the BW report.
* **Calculation** runs in HANA in one statement per run (`/CCBJI/CL_SUPFEE_DATA=>GET_DATA`); only the result is sent to the program.
* **Detail** is limited by *Maximum records* (default 20,000); totals are never cut. Message 007 shows "n of m rows".
* **Run log** (checkbox, default on): popup with GH documents without original, segments with several CE4JP00 rows, accounts without mapping row or without flow assignment.
* **FI document**: click on the document number (Detail, Audit) opens FB03.
* **Authorization**: `F_BKPF_BUK`, activity 03, for the company code.
* Not in this build: Simulation, Posting, COPA result table (posting phase).
