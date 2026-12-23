# Support Fee – Q4R test of the new version (22.12.2026)

Instructions for Claude Desktop (computer use in SAP GUI). The user is already logged on to **Q4R, client 100**. The new ZIP is already imported.

## Rules

* **Display only.** Do not change, save, post, delete or reverse anything. Do not save ALV layouts or variants.
* Use only these transactions: `/CCBJI/SUPPFEE_REP`, SE24, SE80, SE16N (display), ST05 and DBACOCKPIT (SQL Editor, `SELECT` statements only).
* ST05: switching the SQL trace on and off for **your own user** is allowed. Nothing else in ST05.
* Do not type passwords. If a logon screen or an authorization error appears, stop and tell the user.
* SAP number format on this system: `18.182` = 18,182 and `27,53` = 27.53. A trailing `-` means negative.
* If a step is not possible, write down why and continue with the next step.

## Output

Save everything in the user's **Downloads** folder:
* Result file: `SUPPORTFEE_Q4R_TEST_RESULT_V2.md`
* Screenshots: `SUPPORTFEE_V2_<step>.png`, for example `SUPPORTFEE_V2_T3.png`

At the end, tell the user the full paths of the saved files.

For every test, write **Passed**, **Failed** or **Not done**, and record what you saw. Copy values exactly as SAP shows them.

---

## T1 – Objects are active

SE80 → package `/CCBJI/SUPPFEE`.
* Check that every object is active: no *inactive* marker, and nothing listed under *Inactive objects* for the user.
* Expected objects:
  * `/CCBJI/RUFIGLR_SUPPFEE_REP`, `/CCBJI/SUPPFEE_REP`, `/CCBJI/CL_SUPFEE_DATA`, `/CCBJI/MC_SUPFEE`
  * `/CCBJI/S_SUPFEE_RESULT`, `/CCBJI/S_SUPFEE_MONTH`, `/CCBJI/S_SUPFEE_AUDIT`
  * `/CCBJI/RTR_TOT` (domain and data element)

**Passed** when all objects are active.

## T2 – Unit tests

SE24 → `/CCBJI/CL_SUPFEE_DATA` → *Class → Run → Unit Tests* (Ctrl+Shift+F10).

**Passed** when all 10 tests are green. Otherwise, record the failing test names and their messages, and take a screenshot.

## T3 – Summary 2026 / 012

`/CCBJI/SUPPFEE_REP` with:

| Field | Value |
|---|---|
| Fiscal Year | 2026 |
| Posting Period | 12 |
| Company Code | 7827 |
| Condition | Summary |
| Show run log | ticked |

All other fields stay empty.

Record:
* the status bar message;
* whether a run log popup appeared (if it did, record its rows and take a screenshot);
* every Summary row.

Check each row: `Support fee` = −(`Cost` × `Application %` / 100), rounded half away from zero. A row with a positive cost has a negative fee. Rounding differences of ±1 per row can occur when a row combines several detail rows.

**Passed** when every row meets the rule, and the status bar shows either message 016 (*Run log has no entries*) or the run log popup appears.

## T4 – Detail, GP account 0405801030 (regression)

Same selection as T3, plus Document Type = `GP`, G/L Account = `0405801030`, Condition = **Detail**.

Expected, as found earlier today (new postings since then may add rows):

| FI document | Data Source | Cost | COPA cost | Fee | COPA fee |
|---|---|---|---|---|---|
| 0100763207 | COPA | 0 | 9.091 | 0 | 2.503- |
| 0100763212 | COPA | 0 | 9.091 | 0 | 2.503- |
| 0100757290 | FI | 9.091- | 0 | 2.503 | 0 |
| 0100763195 | FI | 16.364 | 0 | 4.505- | 0 |
| 0100763216 | FI | 10.909 | 0 | 3.003- | 0 |
| 0100763232 | FI | 9.091 | 0 | 2.503- | 0 |
| 0100763233 | FI | 5.727 | 0 | 1.577- | 0 |

**Passed** when these 7 rows are present with these values. In particular, the two COPA rows must still appear, because they come from GH documents and the document type filter now works earlier. Record any extra rows.

## T5 – Document type filter gives the same result as no filter

1. Run Detail **without** Document Type and **without** G/L Account (2026 / 012 / 7827, Maximum records 20.000). Use the ALV filter (not a saved layout) to show only Slip type = GP and Account code = 0405801030. Record the rows.
2. Compare them with the rows of T4.

**Passed** when both lists are identical: same documents and same amounts.

## T6 – Detail limit

Detail for 2026 / 012 / 7827 with **Maximum records = 5**.
* Record the status bar message. Expected message 007: *Detail list shows 5 of N rows …*.
* Record the 5 rows.
* Then run **Summary** for the same period and compare its total Support fee with the T3 total.

**Passed** when exactly 5 rows are shown, message 007 shows N greater than 5, and the Summary total equals T3. The limit must not change the totals.

## T7 – Monthly report and JC audit report

Run 2026 / 012 / 7827 with **Monthly report**, then again with **JC audit report**. Record the row count, the total Cost and the total Support fee of each.

**Passed** when both lists display without error. Check that:
* the Monthly total Support fee equals the T3 Summary total;
* the JC audit total Support fee equals the T3 Summary total.

## T8 – Headings of hidden columns

In the T4 Detail list, open *Change layout* (Ctrl+F8). Move 3 hidden columns to the displayed side: the debit G/L account, the tax code and the item text. Press *Continue*, but **do not save** the layout.

**Passed** when these columns have a heading (for example *Support fee debit G/L account*). Earlier they were blank. Take a screenshot.

## T9 – Performance (ST05)

1. ST05 → *Activate trace* (SQL trace, own user).
2. Run Detail 2026 / 012 / 7827 with Maximum records 20.000. Wait until the list appears.
3. ST05 → *Deactivate trace* → *Display trace*.
4. Record:
   * the total duration;
   * the duration of the line `CALL "/CCBJI/CL_SUPFEE_DATA=>GET_DATA…"`;
   * the number of records.
5. Repeat steps 1–4 with **Summary**.

The earlier result for Detail was 36.1 s in total, with 31.6 s for `GET_DATA`.

**Passed** when Detail is under 2 minutes in total. Report the change against 31.6 s.

## T10 – Database checks (DBACOCKPIT → Diagnostics → SQL Editor)

Run each statement and record the result.

**a) GJAHR equals RYEAR.** The result must be 0:

```sql
SELECT COUNT(*) FROM ACDOCA
 WHERE RCLNT = '100' AND RLDNR = '0L' AND RBUKRS = '7827'
   AND RYEAR = '2026' AND GJAHR <> RYEAR
```

**b) Time per step inside the procedure.** Run this right after T9:

```sql
SELECT TOP 15
       ROUND( TOTAL_EXECUTION_TIME / 1000 )  AS TOTAL_MS,
       EXECUTION_COUNT,
       TOTAL_RESULT_RECORD_COUNT             AS ROWS_OUT,
       SUBSTRING( STATEMENT_STRING, 1, 400 ) AS STATEMENT
  FROM M_SQL_PLAN_CACHE
 WHERE STATEMENT_STRING LIKE '%CL_SUPFEE_DATA%'
 ORDER BY TOTAL_EXECUTION_TIME DESC
```

Record all 15 rows. Keep the comment text in STATEMENT, such as `variable: LT_LINE0`, because it names the step.

**c) ACDOCA partitions:**

```sql
SELECT PART_ID, RECORD_COUNT
  FROM M_CS_TABLES
 WHERE TABLE_NAME = 'ACDOCA'
 ORDER BY PART_ID
```

**Passed** for a) when the count is 0. b) and c) are information only.

## T11 – Japanese texts (only if the user can log on in Japanese)

Do **not** log on yourself. Ask the user whether they have a second session logged on in language **JA**. If not, mark this test **Not done**.

If they do, in the JA session:
1. Start `/CCBJI/SUPPFEE_REP`. The selection texts should be in Japanese (会計年度, 転記期間, 会社コード …).
2. Run Summary 2026 / 012 / 7827. The ALV headings should be in Japanese (伝票タイプ, データソース, 費用 …).
3. The Calculation rules values stay FI-GL, COPA-GL and so on.

**Passed** when the selection screen and the headings are in Japanese. Take a screenshot of both.

---

## Result file layout

`SUPPORTFEE_Q4R_TEST_RESULT_V2.md`:

1. A table with columns Test | Result (Passed / Failed / Not done) | Short note, one row for each of T1–T11.
2. One section per test with the recorded values.
3. A list of problems found, each with the test number, what was expected and what was seen.
