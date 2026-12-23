# Support Fee – Q4R re-test, version 3 (performance round 2)

Instructions for Claude Desktop (computer use in SAP GUI). The user is already logged on to **Q4R, client 100**, and has imported the new ZIP.

## Rules

Same as the previous test:
* **Display only.** No changes, no saved layouts or variants.
* Use only `/CCBJI/SUPPFEE_REP`, SE80, ST05 (SQL trace for your own user only) and DBACOCKPIT SQL Editor (`SELECT` only).
* Do not type passwords.
* SAP number format: `18.182` = 18,182 and `27,53` = 27.53.

Save in the user's **Downloads** folder:
* Result file: `SUPPORTFEE_Q4R_TEST_RESULT_V3.md`
* Screenshots: `SUPPORTFEE_V3_<test>.png`

Tell the user the full paths at the end.

## What changed

* Detail skips a grouping step that changed nothing.
* The document type filter is back in its old place.
* The rate shows as 27,53 in Monthly and JC audit.
* Column headings are no longer cut off.
* Hidden amount columns have distinct headings.

Results must be **unchanged**.

---

## R1 – Objects active

SE80 → package `/CCBJI/SUPPFEE`. All objects active, nothing inactive. **Passed / Failed.**

## R2 – Regression on 2026 / 012 (small period)

Run 2026 / 012 / 7827 in **Summary**, **Detail**, **Monthly** and **JC audit**.

Compare with the previous result:
* Summary: 6 rows, total support fee **20.372-**.
* Detail: 12 rows; the 7 rows of GP / 0405801030 are as before.
* Monthly: 6 rows. JC audit: 12 rows. Both totals are 20.372-.

**Passed** when all totals and rows are equal.

## R3 – Display

* **Monthly and JC audit:** the Application % column shows `27,53`, with a comma, as in Summary.
* **All four lists:** no heading is cut off. For example, *Support fee*, *Support fee Cost*, *Calculation rules*, *Application Incidence%* and *Bottler Account C* must be readable in full. Take one screenshot per list.
* **Detail → Change layout (Ctrl+F8), column set:** the hidden amount columns no longer all read *Support fee amount*. They show the column name in brackets, for example *Support fee amount (FICOST_ALV)*. Do not save the layout.

**Passed** when all three points are met.

## R4 – Performance on the large period 2025 / 012

For each of the four runs below:
1. ST05 → activate the SQL trace (own user).
2. Start the run and wait for the list.
3. Deactivate the trace and display it.
4. Record the total duration, the duration of `CALL "/CCBJI/CL_SUPFEE_DATA=>GET_DATA…"` and the number of records.

| Run | Selection |
|---|---|
| a | Detail, 2025 / 012 / 7827, Maximum records 20.000 |
| b | Detail, same, a second time |
| c | **Summary**, 2025 / 012 / 7827 |
| d | **Monthly report**, 2025 / 012 / 7827 |

Previous values for Detail: 31,6 s for the first version and 34,3–35,0 s for version 2.

Then, in DBACOCKPIT → SQL Editor:

```sql
SELECT TOP 20
       ROUND( TOTAL_EXECUTION_TIME / 1000 ) AS TOTAL_MS,
       ROUND( MAX_EXECUTION_TIME / 1000 )   AS MAX_MS,
       EXECUTION_COUNT                      AS EXECS,
       SUBSTRING( STATEMENT_STRING, 1, 300 ) AS STATEMENT
  FROM M_SQL_PLAN_CACHE
 WHERE STATEMENT_STRING LIKE '%CL_SUPFEE_DATA%'
 ORDER BY TOTAL_EXECUTION_TIME DESC
```

Record each row with MAX_MS, the step name (`variable: LT_…`) and the version (`stb2#…` timestamp). Mark the rows of the newest version.

**Information only.** Report GET_DATA for a–d and the steps of the newest version against version 2:

| Step | Version 2 (ms) |
|---|---|
| LT_LINE0 | 4.104 |
| LT_FLOW | 4.950 |
| LT_SEG_ALL | 7.792 |
| LT_DET0 | 6.226 |
| LT_OUT | 10.322 |
| ET_ROW | 3.675 |

## R5 – Run log on 2025 / 012

In run a, the run log popup should show the same 9 entries as before: 1 GH, 4 NOSRC, 4 SEG. **Passed / Failed.**

---

## Result file layout

1. A table with columns Test | Result | Short note, for R1–R5.
2. Recorded values per test.
3. Problems found: what was expected and what was seen.
