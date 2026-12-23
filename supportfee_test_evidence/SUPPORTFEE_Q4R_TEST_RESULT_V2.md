# Support Fee – Q4R test result, new version

Tested on 22.12.2026, 15:41–16:03 IST, in Q4R client 100. Display only: nothing was changed, posted, deleted or saved in SAP. The SQL trace was switched on only for user EJX9007359 and is off again.

## 1. Overview

| Test | Result | Short note |
|---|---|---|
| T1 | **Passed** | All expected objects exist and are active; no inactive versions for any user |
| T2 | **Not done** | Blocked by the client setting: "The system settings prevent the use of unit tests in this client" |
| T3 | **Passed** | 6 rows, every fee follows the rule; message "Run log has no entries" |
| T4 | **Passed** | All 7 expected rows, same values, no extra rows; both COPA rows are there |
| T5 | **Passed** | Same 7 rows without the document type and G/L filter |
| T6 | **Passed** | "Detail list shows 5 of 12 rows"; Summary total unchanged |
| T7 | **Passed** | Monthly and JC audit totals both equal the Summary total |
| T8 | **Passed** | All hidden columns now have a heading |
| T9 | **Passed** | Detail 2,07 s, well under 2 minutes. **But no gain on the large period:** GET_DATA 34,3–35,0 s against 31,6 s before |
| T10 | **Passed** | a) count is 0; b) and c) recorded |
| T11 | **Not done** | No JA session was found; the two open Q4R sessions are in English |

## 2. Details

### T1 – Objects are active

SE80, package `/CCBJI/SUPPFEE`: `/CCBJI/RUFIGLR_SUPPFEE_REP`, `/CCBJI/SUPPFEE_REP`, `/CCBJI/CL_SUPFEE_DATA`, `/CCBJI/MC_SUPFEE`, `/CCBJI/S_SUPFEE_RESULT`, `/CCBJI/S_SUPFEE_MONTH`, `/CCBJI/S_SUPFEE_AUDIT`, `/CCBJI/RTR_TOT` (domain and data element). No inactive markers.

* Inactive objects of user EJX9007359: none.
* Table DWINACTIV for `/CCBJI/*SUP*FEE*`, all users: "No values found". This pattern does not cover `/CCBJI/RTR_TOT`; that object has no inactive marker in SE80.
* SE24 shows the class as *Implemented / Active*.

### T2 – Unit tests

Ctrl+Shift+F10 in SE24 returned: *The system settings prevent the use of unit tests in this client*. No test ran, so there is no pass or fail for the 10 tests. They need a client that allows unit tests, for example the development system.

### T3 – Summary 2026 / 012 / 7827

Status bar: *Run log has no entries*. No popup, as expected.

| Slip type | Data Source | Cost | Account | Rule | Application % | Support G/L | Support fee | Fee recalculated | Check |
|---|---|---|---|---|---|---|---|---|---|
| GB | FI | 10.910 | 0893201560 | FI-GL | 27,53 | 0893201521 | 3.004- | 3.004- | OK |
| GB | FI | 3.636 | 0893201561 | FI-GL | 27,53 | 0893201521 | 1.001- | 1.001- | OK |
| GD | FI | 926- | 0405801010 | FI-GL | 27,53 | 0893309311 | 255 | 255 | OK |
| GP | COPA | 18.182 | 0405801030 | COPA-GL | 27,53 | 0893309312 | 5.006- | 5.006- | OK |
| GP | FI | 33.000 | 0405801030 | FI-GL | 27,53 | 0893309311 | 9.085- | 9.085- | OK |
| GP | FI | 9.192 | 0405904030 | FI-GL | 27,53 | 0893309311 | 2.531- | 2.531- | OK |

Total cost 73.994, total support fee **20.372-**.

The status bar message and costs come from the first run. The fee column was read in a repeat run with the same selection.

### T4 – Detail, GP, 0405801030

Exactly the 7 expected rows, all values equal. Status bar: *Run log has no entries*. See the GP / 0405801030 rows in T5.

### T5 – Detail without document type and G/L account

The full list has only 12 rows, so the rows were compared directly and the ALV filter was not needed.

| Slip type | Data Source | FI document | Cost | COPA cost | Account | Rule | Support fee | COPA support fee |
|---|---|---|---|---|---|---|---|---|
| GB | FI | 0100763214 | 5.455 | 0 | 0893201560 | FI-GL | 1.502- | 0 |
| GB | FI | 0100763215 | 5.455 | 0 | 0893201560 | FI-GL | 1.502- | 0 |
| GB | FI | 0100763214 | 3.636 | 0 | 0893201561 | FI-GL | 1.001- | 0 |
| GD | FI | 0100759814 | 926- | 0 | 0405801010 | FI-GL | 255 | 0 |
| GP | COPA | 0100763207 | 0 | 9.091 | 0405801030 | COPA-GL | 0 | 2.503- |
| GP | COPA | 0100763212 | 0 | 9.091 | 0405801030 | COPA-GL | 0 | 2.503- |
| GP | FI | 0100757290 | 9.091- | 0 | 0405801030 | FI-GL | 2.503 | 0 |
| GP | FI | 0100763195 | 16.364 | 0 | 0405801030 | FI-GL | 4.505- | 0 |
| GP | FI | 0100763216 | 10.909 | 0 | 0405801030 | FI-GL | 3.003- | 0 |
| GP | FI | 0100763232 | 9.091 | 0 | 0405801030 | FI-GL | 2.503- | 0 |
| GP | FI | 0100763233 | 5.727 | 0 | 0405801030 | FI-GL | 1.577- | 0 |
| GP | FI | 0100763229 | 9.192 | 0 | 0405904030 | FI-GL | 2.531- | 0 |

The 7 rows for GP / 0405801030 are identical to T4.

### T6 – Detail limit

Maximum records = 5. Status bar: *Detail list shows 5 of 12 rows (increase Maximum records to see more)*. The rows shown are the first 5 of the T5 list. Summary with the same limit: 6 rows, total support fee 20.372-, equal to T3.

### T7 – Monthly report and JC audit report

| Report | Rows | Total cost | Total support fee | Equal to T3 |
|---|---|---|---|---|
| Monthly | 6 | 73.994 | 20.372- | Yes |
| JC audit | 12 | 73.994 | 20.372- | Yes |

Monthly:

| Account | Support fee Cost | Rule | Application % | Support G/L | Support fee |
|---|---|---|---|---|---|
| 0405801010 | 926- | FI-GL | 27.53 | 0893309311 | 255 |
| 0405801030 | 33.000 | FI-GL | 27.53 | 0893309311 | 9.085- |
| 0405801030 | 18.182 | COPA-GL | 27.53 | 0893309312 | 5.006- |
| 0405904030 | 9.192 | FI-GL | 27.53 | 0893309311 | 2.531- |
| 0893201560 | 10.910 | FI-GL | 27.53 | 0893201521 | 3.004- |
| 0893201561 | 3.636 | FI-GL | 27.53 | 0893201521 | 1.001- |

JC audit:

| Slip type | FI document | Support fee Cost | Account | Rule | Support fee |
|---|---|---|---|---|---|
| GB | 0100763214 | 5.455 | 0893201560 | FI-GL | 1.502- |
| GB | 0100763214 | 3.636 | 0893201561 | FI-GL | 1.001- |
| GB | 0100763215 | 5.455 | 0893201560 | FI-GL | 1.502- |
| GD | 0100759814 | 926- | 0405801010 | FI-GL | 255 |
| GP | 0100757290 | 9.091- | 0405801030 | FI-GL | 2.503 |
| GP | 0100763195 | 16.364 | 0405801030 | FI-GL | 4.505- |
| GP | 0100763207 | 9.091 | 0405801030 | COPA-GL | 2.503- |
| GP | 0100763212 | 9.091 | 0405801030 | COPA-GL | 2.503- |
| GP | 0100763216 | 10.909 | 0405801030 | FI-GL | 3.003- |
| GP | 0100763229 | 9.192 | 0405904030 | FI-GL | 2.531- |
| GP | 0100763232 | 9.091 | 0405801030 | FI-GL | 2.503- |
| GP | 0100763233 | 5.727 | 0405801030 | FI-GL | 1.577- |

### T8 – Headings of hidden columns

*Support fee debit G/L account* (0115103238), *Tax code* (W1) and *Item text* (DME件名 / Test) were shown with headings. The layout was not saved.

All hidden columns have a heading: Support fee debit G/L account, Debit G/L account text, COPA document number, Support fee amount (4 times), Fiscal year, Cost center, Reference document, Sales organization, Distribution channel, Division, Dealer, Plant, Material (SKU), Value field, Reference item, Customer, Tax code, Item text, Posting period, Company code, Row number, DDIS brand code, DDIS brand code ACPL.

### T9 – Performance (ST05, SQL trace, own user)

Durations in microseconds, as shown in ST05.

| Run | Period | Rows in list | Total duration | GET_DATA | Records |
|---|---|---|---|---|---|
| Detail, new version | 2026 / 012 | 12 | 2.065.124 | 1.973.767 | 1.705 |
| Summary, new version | 2026 / 012 | 6 | 1.865.893 | 1.810.116 | 1.683 |
| Detail, earlier trace (old version) | 2025 / 012 (*) | 886.568 (*) | 36.082.705 | 31.617.385 | 28.892 |
| Detail, new version, run 1 (extra) | 2025 / 012 | 886.568 | 35.663.547 | 35.009.431 | 23.460 |
| Detail, new version, run 2 (extra) | 2025 / 012 | 886.568 | 34.914.839 | 34.261.164 | 23.455 |

**The 31,6 s baseline is not from period 2026 / 012.** The earlier trace ends with message 007, so it listed more than 20.000 rows, while 2026 / 012 has only 12. (*) The period is taken from the Detail list that was open in the user's second session (2025 / 012, 886.568 rows); the trace itself does not show the parameters.

On that large period the new version is **8 to 11 % slower** in GET_DATA (34,3–35,0 s against 31,6 s). Its peak memory is about half (7.100.086 against 14.400.787 in the Memory column). The earlier trace also included other trace types, so the total durations are less comparable than the GET_DATA values.

### T10 – Database checks

**a)** Count = **0**.

**b)** Right after T9 (2026 / 012 runs), 15 rows:

| TOTAL_MS | EXECUTION_COUNT | ROWS_OUT | STATEMENT (step named in the comment) |
|---|---|---|---|
| 70.421 | 6 | 0 | CALL "/CCBJI/CL_SUPFEE_DATA=>GET_DATA#stb2#20261221165543" (old) |
| 23.903 | 6 | 0 | variable: LT_LINE0 line: 29 |
| 19.952 | 10 | 0 | CALL "/CCBJI/CL_SUPFEE_DATA=>GET_DATA#stb2#20261222100114" (new) |
| 14.560 | 6 | 0 | variable: LT_DET0 line: 291 |
| 12.104 | 10 | 0 | variable: LT_DET0 line: 302 |
| 11.799 | 6 | 0 | variable: LT_OUT line: 419 |
| 10.555 | 6 | 0 (*) | variable: LT_SEG_ALL line: 172 |
| 4.140 | 6 | 0 | variable: LT_FLOW line: 135 |
| 3.495 | 10 | 0 | variable: LT_OUT line: 429 |
| 2.195 | 10 | 0 | variable: LT_LINE0 line: 29 |
| 1.993 | 8 | 21.523 | GET_DATA#stb2#20261221165543 line: 37 |
| 455 | 6 | 18 | GET_DATA#stb2#20261221165543 line: 39 |
| 159 | 16 | 16 | SELECT MAX( perio ) FROM "/CCBJI/CL_SUPFEE_DATA=>/CCBJI/T_SUP_FEE#covw" … |
| 108 | 10 | 0 | variable: LT_FLOW line: 141 |
| 84 | 10 | 0 | variable: LT_GHMAP line: 83 |

(*) Covered by a tooltip on the screen; value taken from the second query below. SAP cut the statement texts off on the screen, so only the step names are recorded.

Second query, after the two 2025 / 012 runs, with the maximum time per step (20 rows):

| TOTAL_MS | MAX_MS | EXECS | ROWS_OUT | Step |
|---|---|---|---|---|
| 89.214 | 35.006 | 12 | 0 | CALL (new, 20261222100114) |
| 70.421 | 31.595 | 6 | 0 | CALL (old, 20261221165543) |
| 24.471 | 6.226 | 12 | 0 | LT_DET0 line 302 |
| 23.903 | 11.840 | 6 | 0 | LT_LINE0 line 29 |
| 21.751 | 10.322 | 12 | 0 | LT_OUT line 429 |
| 14.909 | 7.792 | 12 | 0 | LT_SEG_ALL line 178 |
| 14.560 | 5.471 | 6 | 0 | LT_DET0 line 291 |
| 11.799 | 6.208 | 6 | 0 | LT_OUT line 419 |
| 10.555 | 5.600 | 6 | 0 | LT_SEG_ALL line 172 |
| 9.078 | 4.104 | 12 | 0 | LT_LINE0 line 29 |
| 8.858 | 4.950 | 12 | 0 | LT_FLOW line 141 |
| 6.022 | 3.675 | 6 | 0 | ET_ROW line 449 |
| 4.140 | 2.330 | 6 | 0 | LT_FLOW line 135 |
| 1.993 | 1.873 | 8 | 21.523 | old, line 37 |
| 963 | 466 | 12 | 18 | new, line 39 |
| 455 | 227 | 6 | 18 | old, line 39 |
| 181 | 14 | 18 | 18 | (no step name) |
| 102 | 11 | 12 | 0 | LT_GHMAP line 83 |
| 63 | 15 | 6 | 0 | LT_GHMAP line 79 |
| 46 | 20 | 13 | 40.078 | new, line 37 |

**Old against new, longest single execution in ms:**

| Step | Old | New | Change |
|---|---|---|---|
| CALL GET_DATA (whole procedure) | 31.595 | 35.006 | +3.411 |
| LT_LINE0 | 11.840 | 4.104 | 7.736- |
| LT_OUT | 6.208 | 10.322 | +4.114 |
| LT_SEG_ALL | 5.600 | 7.792 | +2.192 |
| LT_DET0 | 5.471 | 6.226 | +755 |
| LT_FLOW | 2.330 | 4.950 | +2.620 |
| ET_ROW (line 449) | – | 3.675 | new |

The steps are assigned to old or new by their execution count (6 = old, 12 = new). ET_ROW has 6 executions, which equals the number of Detail runs with the new version, so it is assigned to the new one.

**c)** ACDOCA partitions, total 17.295.274.156 records:

| PART_ID | RECORD_COUNT |
|---|---|
| 1 | 468.053.974 |
| 2 | 1.216.322.461 |
| 3 | 1.137.466.968 |
| 4 | 670.372.400 |
| 5 | 992.065.926 |
| 6 | 943.984.026 |
| 7 | 805.617.972 |
| 8 | 878.458.272 |
| 9 | 903.282.445 |
| 10 | 945.403.330 |
| 11 | 980.683.619 |
| 12 | 1.107.141.541 |
| 13 | 1.049.162.547 |
| 14 | 1.036.113.356 |
| 15 | 1.007.739.627 |
| 16 | 918.354.667 |
| 17 | 977.569.341 |
| 18 | 1.257.481.684 |
| 19 | 0 |

### T11 – Japanese texts

Not done. It needs a session logged on in JA.

### Extra – run log popup, 2025 / 012

The popup works when there are entries:

| Type | Log entry | Key 1 | Key 2 | Count |
|---|---|---|---|---|
| GH | GH document without valid original document | 0136947931 | 2025 | 1 |
| NOSRC | Lines not selected: not assigned to FI, no segment for COPA | 0830101000 |  | 7 |
| NOSRC | Lines not selected: not assigned to FI, no segment for COPA | 0885101206 |  | 4 |
| NOSRC | Lines not selected: not assigned to FI, no segment for COPA | 0885101271 |  | 48 |
| NOSRC | Lines not selected: not assigned to FI, no segment for COPA | 0885101272 |  | 1 |
| SEG | Profitability segment with differing CE4JP00 rows | 6844374119 |  | 2 |
| SEG | Profitability segment with differing CE4JP00 rows | 6844374331 |  | 2 |
| SEG | Profitability segment with differing CE4JP00 rows | 6844374598 |  | 2 |
| SEG | Profitability segment with differing CE4JP00 rows | 6844374636 |  | 2 |

## 3. Problems and points to check

| No. | Test | Expected | Seen |
|---|---|---|---|
| 1 | T9 / T10 | New version faster than 31,6 s | 34,3–35,0 s on the same large period. LT_LINE0 is much faster (11,8 → 4,1 s), but LT_OUT, LT_FLOW, LT_SEG_ALL and LT_DET0 are slower and ET_ROW is new |
| 2 | T2 | 10 green unit tests | Not possible in this client |
| 3 | T5 | GH document 0100763230 moves 0100763229 (9.192, account 0405904030, period 12) to COPA | The report keeps 9.192 in FI and shows no COPA row. T_DOC_TYP and T_MAP_GL have only an FI entry for this account, so this looks intended. Please confirm |
| 4 | T7 | Application % shown the same way everywhere | 27,53 in Summary and Detail, but 27.53 in Monthly and JC audit |
| 5 | T7 / T8 | Clear headings | Headings are cut off in the list: "Support fe" stands for both *Support fee Cost* and *Support fee*. Four hidden columns share the name *Support fee amount* |
| 6 | T11 | Japanese texts checked | Open |
