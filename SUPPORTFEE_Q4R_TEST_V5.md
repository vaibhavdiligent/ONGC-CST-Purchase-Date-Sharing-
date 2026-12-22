# Support Fee – Q4R full check, version 5

Instructions for Claude Desktop (computer use in SAP GUI). The user is logged on to **Q4R, client 100**, and has imported the newest ZIP (column widths by value).

**This sheet replaces V4.** It covers V4 plus the rate rules, the derivations, all selections and options, the error checks and the reference totals for the BW comparison.

## Rules

* **Display only.** Do not change, save, post, delete or reverse anything. Do not save ALV layouts, filters or variants. ALV filters, subtotals and layout changes are allowed only for the current display.
* Use only `/CCBJI/SUPPFEE_REP`, SE80, SE16N (display), FB03 (display) and DBACOCKPIT → SQL Editor (`SELECT` only).
* Do not type passwords. If a logon or authorization error appears, stop and tell the user.
* SAP number format: `18.182` = 18,182 and `27,53` = 27.53. A trailing `-` means negative.
* If a step is not possible, write down why and go on.

**Output.** Save everything in the user's **Downloads** folder:
* Result file: `SUPPORTFEE_Q4R_TEST_RESULT_V5.md`
* Screenshots: `SUPPORTFEE_V5_<step>.png`

Tell the user the full paths at the end. For each step write **Passed**, **Failed**, **Not done** or **Info**, and record what you saw. Copy values exactly as SAP shows them.

**Fee rule used in the checks.** In the lists, *Support fee* = −(Cost × Application % / 100) and *COPA support fee* = −(COPA cost × Application % / 100). Rounding is to whole yen, half away from zero. A positive cost gives a negative fee.

---

## Part A – Basics

### A1 – Objects active
SE80 → package `/CCBJI/SUPPFEE`. All objects are active, with no inactive versions.

### A2 – Start through the transaction
Command field `/n/CCBJI/SUPPFEE_REP`. The selection screen opens with the title *Accounts PL support fee calculation*.

---

## Part B – Display (from V4)

### B1 – List width and headings, 2026 / 012 / 7827
Run **Summary**, **Detail**, **Monthly** and **JC audit**, and take one screenshot each.

**Passed** when:
* each list is about 1–2 screens wide, not 4;
* no heading is cut off;
* no value is cut off, including names and Japanese texts such as the MIRAI medium names;
* all four totals are support fee **20.372-**.

### B2 – Hidden amount columns
Detail → *Change layout* (Ctrl+F8) → column set. The hidden amount columns start with their column name (*FICOST_ALV: …*, *COPACOST_ALV: …*, *COPA_SUPPFEE: …*, *SUPPORT_FEE: …*). Cancel without saving.

---

## Part C – Reference totals 2025 / 012 (for the BW comparison)

### C1 – Summary 2025 / 012 / 7827
Run Summary (*Show run log* ticked; close the popup).

Record:
* the number of rows, the total Cost and the total Support fee;
* the totals per **Data Source** (FI / COPA): ALV → sort by Data Source → subtotal on Cost and Support fee;
* the totals per **Calculation rules**: ALV → sort by Calculation rules → subtotal.

Record the time from pressing Execute to the list appearing (stopwatch).

### C2 – Monthly and JC audit 2025 / 012 / 7827
Run **Monthly report**, then **JC audit report**. Record the row count, total Cost and total Support fee, and the time for each. **Passed** when both totals equal the C1 totals.

### C3 – Totals per account
In the C1 Summary, sort by Account code and subtotal per account. Record the **10 accounts with the largest absolute Support fee**: account, cost and support fee.

---

## Part D – Rate rules (one Detail row per rule, 2025 / 012)

### D1 – Rate period used
DBACOCKPIT → SQL Editor:

```sql
SELECT MAX( PERIO ) AS MAX_PERIO FROM "/CCBJI/T_SUP_FEE"
 WHERE MANDT = '100' AND PERIO <= '2025012'
```

Record `MAX_PERIO`. It is used in D2. The value expected from earlier checks is 2023002.

### D2 – One row per rule
Run **Detail** 2025 / 012 / 7827 with Maximum records 20.000.

For each rule below, set an ALV filter on *Calculation rules* (not saved) and take the **first row**:

| Rule shown | Flow |
|---|---|
| FI-GL | FI |
| FI-GL-CC | FI |
| COPA-GL | COPA |
| COPA-GL-CC | COPA |
| RPP Category-GL | COPA |
| BAC & Channel | COPA |
| Channel | COPA |

If a rule has no row in the first 20.000, repeat with G/L Account or Document Type filters on the selection screen, or mark **Not done (no row)**.

For each row, record:
* Slip type, Data Source, FI document, Account code, Profit center, RPP Category, Bottler Account, RPP Channel;
* Cost, COPA cost, Calculation rules, Application %, Support fee, COPA support fee.

Then read the rates of that account:

```sql
SELECT SOURCE, RACCT, RPPCAT, KOSTL, BAC, CHANNEL, INCIDENCE_PER
  FROM "/CCBJI/T_SUP_FEE"
 WHERE MANDT = '100' AND PERIO = '<MAX_PERIO from D1>' AND RACCT = '<account>'
 ORDER BY SOURCE, RPPCAT, KOSTL, BAC, CHANNEL
```

Check the rule. The program takes the **first** of these steps for which a rate row exists. "Other fields blank" means the other key fields of the rate row (RPPCAT, KOSTL, BAC, CHANNEL) are empty.

**COPA flow:**
1. **RPP Category-GL:** SOURCE = COPA, RPPCAT = row's RPP Category, other fields blank.
2. **COPA-GL-CC:** SOURCE = COPA, KOSTL = row's **Profit center**, other fields blank.
3. **BAC & Channel:** SOURCE = COPA, BAC = row's Bottler Account and CHANNEL = row's RPP Channel, RPPCAT and KOSTL blank.
4. **Channel:** any SOURCE (COPA first), CHANNEL = row's RPP Channel, other fields blank.
5. **COPA-GL:** SOURCE = COPA, all other fields blank.

**FI flow:**
1. **FI-GL-CC:** SOURCE = FI, KOSTL = row's Profit center, other fields blank.
2. **FI-GL:** SOURCE = FI, all other fields blank.

**Passed** for a row when all three hold:
* the rule shown is the first step that has a rate row;
* Application % equals that row's INCIDENCE_PER (the highest one, if there are several);
* the fee follows the fee rule at the top of this sheet.

---

## Part E – Derivations (2025 / 012)

### E1 – An account-based COPA row (EO)
1. From the D2 COPA rows, take one with Slip type **not** GA, GB, GC, GD, GP, GR, GS or GH, and with RPP Channel or RPP Category filled.
2. Read its journal lines:

   ```sql
   SELECT DOCLN, RACCT, HSL, ACCASTY, PAOBJNR, KUNWE, MATNR, MATNR_COPA,
          WW214_PA, WW220_PA, WW223_PA, RCNTR, PRCTR
     FROM ACDOCA
    WHERE RCLNT = '100' AND RLDNR = '0L' AND RBUKRS = '7827'
      AND GJAHR = '2025' AND BELNR = '<FI document>' AND RACCT = '<account>'
   ```

3. Read the master data of the ship-to and the material:

   ```sql
   SELECT KUNNR, "/CCEJ/KNA1_FIXED_VALUE1" FROM KNA1
    WHERE MANDT = '100' AND KUNNR = '<KUNWE>'
   SELECT MATNR, "/CCEJ/MARA_FIXED_VAL01" FROM MARA
    WHERE MANDT = '100' AND MATNR = '<MATNR_COPA, or MATNR if empty>'
   ```

**Passed** when all three hold:
* **RPP Channel** = the KNA1 value if it is filled, otherwise WW220_PA;
* **RPP Category** = the MARA value if a material exists, otherwise WW223_PA;
* **Bottler Account** = WW214_PA.

If ACCASTY is `AO` rather than `EO`, use E2 instead.

### E2 – A costing-based COPA row (AO)
Find a COPA row whose document's journal line has ACCASTY = `AO` (for example Slip type RW). Use the ACDOCA query of E1, then:

```sql
SELECT PAOBJNR, PASUBNR, AKTBO, KNDNR, ARTNR, KUNWE, WW214, WW220, WW223
  FROM CE4JP00 WHERE MANDT = '100' AND PAOBJNR = '<PAOBJNR>'
```

The program uses the row with AKTBO = `X`, or else the highest PASUBNR. **Passed** when all three hold:
* Bottler Account = WW214;
* RPP Channel = the KNA1 value of the ship-to KUNWE if filled, otherwise WW220;
* RPP Category = the MARA value of ARTNR if filled, otherwise WW223.

### E3 – Profit center = cost center for G-type documents (COPA flow)
Take a COPA row with Slip type GA, GB, GC, GD, GP, GR, GS or GH. If 2025 / 012 has none, use 2026 / 012, where GP 0100763207 is a COPA row. Read its ACDOCA line as in E1.

**Passed** when the Profit center in the list equals RCNTR of the line (the cost center).

---

## Part F – Selections and options

### F1 – Document types (2026 / 012, Detail)
Document Type = `GB` and `GD` (multiple selection). **Passed** when only the 4 GB and GD rows of the 12 appear, with unchanged values.

### F2 – G/L account (2025 / 012, Summary)
G/L Account = the top account from C3. **Passed** when:
* only rows of this account appear;
* the total equals that account's subtotal in C3;
* the Application % values are the same as in C1 (the rate period does not depend on the account selection).

### F3 – Cost center (2026 / 012, Detail)
Cost Center = `7827000112`. Show the hidden *Cost center* column through *Change layout* (do not save). **Passed** when every row has cost center 7827000112. Record how many of the 12 rows remain.

### F4 – RPP channel, RPP category, bottler account (2025 / 012)
1. In the C1 Summary, note one RPP Channel value and one RPP Category value that are filled.
2. Run Summary with **RPP Channel** = that value. **Passed** when only that channel appears, and the total equals the sum of those rows in C1.
3. Run the same with **RPP Category**.
4. Run **Monthly report** (which shows the bottler account) without a filter. Note one Bottler Account Code, then run Monthly with **Bottler Account Code** = that value. **Passed** when only that code appears.

### F5 – Run log unticked (2025 / 012, Summary)
Untick *Show run log*. **Passed** when no popup appears and the status bar shows *Run log has 9 entries (see run log list)*.

### F6 – Maximum records (2025 / 012, Detail)
Maximum records = 100. **Passed** when exactly 100 rows appear and the status bar shows *Detail list shows 100 of 886.568 rows …*.

### F7 – F4 help on Document type
On the selection screen, press F4 on Document Type. **Passed** when it lists the 34 TVARVC document types with their texts. Close it without selecting.

### F8 – FB03 jump (2026 / 012, Detail)
Click FI document `0100763214`. **Passed** when FB03 shows document 0100763214, company code 7827, year 2026. Go back without changing anything.

---

## Part G – Error checks (selection screen)

Enter each case and press Execute. Record the message. Each case is **Passed** when the expected message appears and no list is shown.

| Case | Entry (other fields: 2025 / 012 / 7827) | Expected message |
|---|---|---|
| G1 | Posting Period = 13 | Invalid period |
| G2 | Company Code = 9999 | Company code 9999 does not exist |
| G3 | G/L Account = 0000000001 | G/L account 0000000001 is not in the support fee mapping table |
| G4 | RPP Channel = ZZZ | Invalid Channel ZZZ |
| G5 | RPP Category = ZZZ | Invalid RPP Category ZZZ |
| G6 | Bottler Account Code = ZZZZZZZ | Invalid Bottler Account Code ZZZZZZZ |
| G7 | Maximum records = 0 | Maximum records must be greater than zero |

---

## Part H – Japanese (only if the user has a JA session)

Do not log on yourself. If the user has a session logged on in **JA**, check there:
* the selection screen texts are in Japanese (会計年度, 転記期間 …);
* the Summary headings for 2026 / 012 are in Japanese (伝票タイプ, データソース …);
* the Calculation rules values stay FI-GL, COPA-GL and so on;
* an error message (G1) appears in Japanese (無効な期間です).

Otherwise mark **Not done**.

---

## Result file layout

1. A table with columns Step | Result | Note, for A1–H.
2. The recorded values per step, including the C1–C3 reference totals.
3. Problems found: step, expected, seen.

Unit tests are **not** part of this sheet. They cannot run in this Q4R client. The user runs them in DEV.
