# Support Fee – Q4R check: GP account 0405801030 (possible double count)

Instructions for Claude Desktop (computer use in SAP GUI). The user is already logged on to **Q4R**.

## Rules

* **Display only.** Do not change, save, post, delete or reverse anything.
* Do not use SE16N edit mode (`&SAP_EDIT`), do not save variants or layouts, and do not run any transaction other than the ones listed below.
* Do not type passwords. If a logon screen or an authorization error appears, stop and tell the user.
* SAP number format on this system: `18.182` = 18,182 and `27,53` = 27.53. A trailing `-` means negative.

## Background

The new report `/CCBJI/RUFIGLR_SUPPFEE_REP` (transaction `/CCBJI/SUPPFEE_REP`) calculates the support fee from the journal (ACDOCA).

* Lines with a profitability segment (ACDOCA `ACCASTY` = `EO` or `AO`) go to the **COPA** flow. All other lines go to the **FI** flow.
* **GH documents** move cost from a cost center to COPA on the same G/L account. They do this with a credit line on the cost center and a debit line on the segment. Their header field `BKPF-XREF2_HD` holds the original document: 10 characters for the document number, then optionally 4 for the company code and 4 for the year.
* The report puts all GH lines under the original document (number, year and document type). The GH credit line on the cost center should therefore cancel the original FI line, so a fully moved cost disappears from the FI flow.

Summary result for 2026 / period 012 / company code 7827:

| Doc type | Flow | Cost | Account | Rule | Rate | Credit G/L | Fee |
|---|---|---|---|---|---|---|---|
| GP | COPA | 18.182 | 0405801030 | COPA-GL | 27,53 | 0893309312 | 5.006- |
| GP | FI | 18.182 | 0405801030 | FI-GL | 27,53 | 0893309311 | 5.005- |

The same cost appears in **both** flows, so it may be counted twice. The FI fee (5.005) differs by 1 from the COPA fee (5.006). That means the FI amount is made up of more than one detail row.

**Goal:** find out which journal lines make up these two rows, and why the FI line was not cancelled.

## Steps

### 1. Detail run of the report

Run transaction `/CCBJI/SUPPFEE_REP` with:

| Field | Value |
|---|---|
| Fiscal Year | 2026 |
| Posting Period | 12 |
| Company Code | 7827 |
| Document Type | GP |
| G/L Account | 0405801030 |
| Condition | **Detail** |
| Maximum records | 20.000 |
| Show run log | ticked |

* Record the run log popup: every row, all columns. Then close it.
* Record every row of the Detail list. Scroll right to see all columns. The key columns are:
  * Slip type, Data Source, FI document number, Fiscal year, Reference document
  * Profit center, Cost center, RPP Category, RPP Channel, Bottler account
  * Cost, COPA cost, Calculation rule, Application %, Support G/L
  * Support fee
* Collect the list of **document numbers**.

### 2. Header of each GP document

SE16N → table `BKPF`, with:
* `BUKRS` = 7827
* `GJAHR` = 2026
* `BELNR` = the document numbers from step 1

Output fields: `BELNR, BLART, MONAT, BUDAT, XREF2_HD, BKTXT, USNAM, CPUDT, STBLG`.

### 3. GH documents of 2026

SE16N → table `BKPF`, with:
* `BUKRS` = 7827
* `GJAHR` = 2026
* `BLART` = GH

Output fields: `BELNR, MONAT, BUDAT, XREF2_HD, BKTXT, STBLG`.

Mark each GH document whose `XREF2_HD` starts with one of the GP document numbers from step 1.

### 4. Journal lines of the GP documents and the linked GH documents

SE16N → table `ACDOCA`, with:
* `RLDNR` = 0L
* `RBUKRS` = 7827
* `GJAHR` = 2026
* `BELNR` = the GP documents from step 1 **and** the linked GH documents from step 3

Output fields: `BELNR, DOCLN, BLART, POPER, RACCT, HSL, RCNTR, PRCTR, ACCASTY, PAOBJNR, AWTYP, SGTXT, WW220_PA, WW223_PA, WW214_PA`.

If the selection screen does not offer a field, use SE16N → *Settings / technical names* or the field list button.

### 5. Settings for the account(s)

* SE16N → `/CCBJI/T_DOC_TYP`, with `HKONT` = 0405801030 → all fields.
* SE16N → `/CCBJI/T_MAP_GL`, with `REF_GL_ACCOUNT` = 0405801030 → all fields.
* If the GH credit line in step 4 is on a **different** G/L account, run both tables again for that account.

## Return to the user

Save everything in the user's **Downloads** folder (on Windows `C:\Users\<user>\Downloads`, on a Mac `~/Downloads`).

Write a markdown file named `SUPPORTFEE_Q4R_RESULT_GP_0405801030.md` in that folder, with these sections:

1. The run log rows (step 1).
2. The Detail rows (step 1).
3. The BKPF rows of the GP documents (step 2).
4. The GH documents of 2026, with the linked ones marked (step 3).
5. The ACDOCA lines (step 4).
6. The `/CCBJI/T_DOC_TYP` and `/CCBJI/T_MAP_GL` rows (step 5).
7. A short note answering these questions:
   * Is there a GH document for the GP document(s)?
   * Is it posted in period 012?
   * Is its `XREF2_HD` 10 or 18 characters long?
   * Is its cost-center credit line on the same account and the same cost center as the original GP line?

Also save screenshots of the Detail list and the run log popup in the same Downloads folder:
* `SUPPORTFEE_Q4R_DETAIL_GP_0405801030.png`
* `SUPPORTFEE_Q4R_RUNLOG_GP_0405801030.png`

When finished, tell the user the full paths of the saved files.

Write values exactly as shown in SAP. Do not round them or convert their format. If a step is not possible, write down why and continue with the next step.
