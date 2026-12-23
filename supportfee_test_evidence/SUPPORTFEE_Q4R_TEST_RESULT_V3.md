# Support Fee – Q4R re-test result, version 3

Tested on 22.12.2026, 18:13–18:27 IST, in Q4R client 100. Display only: nothing was changed or saved in SAP. The SQL trace ran only for user EJX9007359 and is off again.

## 1. Overview

| Test | Result | Short note |
|---|---|---|
| R1 Objects active | **Passed** | All objects active, 0 inactive versions for any user |
| R2 Regression 2026 / 012 | **Passed** | All rows and totals equal to version 2; total support fee 20.372- in all four lists |
| R3 Display | **Passed** | Rate 27,53 everywhere, no heading cut off, hidden amount columns have distinct names |
| R4 Performance 2025 / 012 | Information | Detail GET_DATA 25,1–25,4 s: about 27 % faster than version 2 and 20 % faster than version 1 |
| R5 Run log 2025 / 012 | **Passed** | Same 9 entries: 1 GH, 4 NOSRC, 4 SEG |

## 2. Recorded values

### R1 – Objects active

SE80, package `/CCBJI/SUPPFEE`: S_SUPFEE_AUDIT, S_SUPFEE_MONTH, S_SUPFEE_RESULT, RTR_TOT (data element and domain), CL_SUPFEE_DATA, RUFIGLR_SUPPFEE_REP, SUPPFEE_REP, MC_SUPFEE. No inactive markers. A `SELECT COUNT(*)` on DWINACTIV for these names returns 0.

### R2 – Regression 2026 / 012 / 7827

Status bar in all four runs: *Run log has no entries*.

| List | Rows | Total cost | Total support fee | Equal to version 2 |
|---|---|---|---|---|
| Summary | 6 | 73.994 | 20.372- | Yes |
| Detail | 12 | 73.994 | 20.372- | Yes |
| Monthly | 6 | 73.994 | 20.372- | Yes |
| JC audit | 12 | 73.994 | 20.372- | Yes |

Summary:

| Slip type | Data Source | Cost | Account | Rule | Application % | Support G/L | Support fee |
|---|---|---|---|---|---|---|---|
| GB | FI | 10.910 | 0893201560 | FI-GL | 27,53 | 0893201521 | 3.004- |
| GB | FI | 3.636 | 0893201561 | FI-GL | 27,53 | 0893201521 | 1.001- |
| GD | FI | 926- | 0405801010 | FI-GL | 27,53 | 0893309311 | 255 |
| GP | COPA | 18.182 | 0405801030 | COPA-GL | 27,53 | 0893309312 | 5.006- |
| GP | FI | 33.000 | 0405801030 | FI-GL | 27,53 | 0893309311 | 9.085- |
| GP | FI | 9.192 | 0405904030 | FI-GL | 27,53 | 0893309311 | 2.531- |

Detail:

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

Monthly:

| Account | Support fee Cost | Rule | Application % | Support G/L | Support fee |
|---|---|---|---|---|---|
| 0405801010 | 926- | FI-GL | 27,53 | 0893309311 | 255 |
| 0405801030 | 33.000 | FI-GL | 27,53 | 0893309311 | 9.085- |
| 0405801030 | 18.182 | COPA-GL | 27,53 | 0893309312 | 5.006- |
| 0405904030 | 9.192 | FI-GL | 27,53 | 0893309311 | 2.531- |
| 0893201560 | 10.910 | FI-GL | 27,53 | 0893201521 | 3.004- |
| 0893201561 | 3.636 | FI-GL | 27,53 | 0893201521 | 1.001- |

JC audit:

| Slip type | FI document | Support fee Cost | Account | Rule | Application % | Support fee |
|---|---|---|---|---|---|---|
| GB | 0100763214 | 5.455 | 0893201560 | FI-GL | 27,53 | 1.502- |
| GB | 0100763214 | 3.636 | 0893201561 | FI-GL | 27,53 | 1.001- |
| GB | 0100763215 | 5.455 | 0893201560 | FI-GL | 27,53 | 1.502- |
| GD | 0100759814 | 926- | 0405801010 | FI-GL | 27,53 | 255 |
| GP | 0100757290 | 9.091- | 0405801030 | FI-GL | 27,53 | 2.503 |
| GP | 0100763195 | 16.364 | 0405801030 | FI-GL | 27,53 | 4.505- |
| GP | 0100763207 | 9.091 | 0405801030 | COPA-GL | 27,53 | 2.503- |
| GP | 0100763212 | 9.091 | 0405801030 | COPA-GL | 27,53 | 2.503- |
| GP | 0100763216 | 10.909 | 0405801030 | FI-GL | 27,53 | 3.003- |
| GP | 0100763229 | 9.192 | 0405904030 | FI-GL | 27,53 | 2.531- |
| GP | 0100763232 | 9.091 | 0405801030 | FI-GL | 27,53 | 2.503- |
| GP | 0100763233 | 5.727 | 0405801030 | FI-GL | 27,53 | 1.577- |

### R3 – Display

* **Rate:** `27,53` in Summary, Detail, Monthly and JC audit.
* **Headings:** *Support fee*, *Support fee Cost*, *Calculation rules*, *Application Incidence%*, *Bottler Account C* and all others are readable in full.
* **Hidden amount columns:** the column set shows *Support fee amount (…)* with the column name in brackets. The dialog itself is too narrow for the full text. Shown in the list, the four headings are `FICOST_ALV`, `COPACOST_ALV`, `COPA_SUPPFEE` and `SUPPORT_FEE`. The layout was not saved.

### R4 – Performance 2025 / 012 / 7827

Durations in microseconds, as shown in ST05.

| Run | Selection | Total duration | GET_DATA | Records | Memory |
|---|---|---|---|---|---|
| a | Detail | 25.958.361 | 25.393.888 | 23.475 | 7.136.829 |
| b | Detail, second time | 25.599.712 | 25.132.319 | 23.458 | 7.181.367 |
| c | Summary | 24.178.609 | 23.594.694 | 3.567 | 7.149.142 |
| d | Monthly report | 23.689.470 | 23.040.288 | 42.862 | 7.154.714 |

Detail over the three versions:

| Version | GET_DATA |
|---|---|
| 1 | 31,6 s |
| 2 | 34,3–35,0 s |
| 3 | 25,1–25,4 s |

Detail still reports 20.000 of 886.568 rows, as in version 2. There is no earlier large-period value for Summary or Monthly.

**Steps, longest single execution in ms:**

| Step | Version 2 | Version 3 | Change |
|---|---|---|---|
| LT_LINE0 | 4.104 | 4.193 | +89 |
| LT_FLOW | 4.950 | 4.238 | 712- |
| LT_SEG_ALL | 7.792 | 5.813 | 1.979- |
| LT_DET0 | 6.226 | 5.815 | 411- |
| LT_OUT | 10.322 | 1.623 | 8.699- |
| ET_DETAIL (CALC_RATES) | – | 5.511 | now a separate step |
| ET_ROW | 3.675 | 2.742 | 933- |
| CALL GET_DATA (whole procedure) | 35.006 | 25.391 | 9.615- |

In version 3 the rate calculation (ET_DETAIL in CALC_RATES) shows up as its own statement, and LT_OUT no longer runs for Detail. So compare LT_OUT in version 2 (10.322) with ET_DETAIL plus LT_OUT in version 3 (5.511 + 1.623). The maxima can come from different runs and do not have to add up to the total.

**Plan cache, the 20 rows of the query.** The newest version is marked in bold. Rows without a `stb2#` timestamp in the text were assigned by their preparation time.

| TOTAL_MS | MAX_MS | EXECS | Step | Version |
|---|---|---|---|---|
| 106.718 | 25.391 | 8 | CALL | **V3** stb2#20261222122032 |
| 89.214 | 35.006 | 12 | CALL | V2 stb2#20261222100114 |
| 70.421 | 31.595 | 6 | CALL | V1 stb2#20261221165543 |
| 25.093 | 5.815 | 8 | LT_DET0 line 300 | **V3** |
| 24.471 | 6.226 | 12 | LT_DET0 line 302 | V2 |
| 23.903 | 11.840 | 6 | LT_LINE0 line 29 | V1 |
| 22.344 | 5.511 | 8 | ET_DETAIL line 116 (CALC_RATES) | **V3** |
| 21.751 | 10.322 | 12 | LT_OUT line 429 | V2 |
| 20.770 | 5.813 | 8 | LT_SEG_ALL line 176 | **V3** |
| 15.255 | 4.193 | 8 | LT_LINE0 line 29 | **V3** |
| 14.909 | 7.792 | 12 | LT_SEG_ALL line 178 | V2 |
| 14.560 | 5.471 | 6 | LT_DET0 line 291 | V1 |
| 11.799 | 6.208 | 6 | LT_OUT line 419 | V1 |
| 10.576 | 4.238 | 8 | LT_FLOW line 139 | **V3** |
| 10.555 | 5.600 | 6 | LT_SEG_ALL line 172 | V1 |
| 9.078 | 4.104 | 12 | LT_LINE0 line 29 | V2 |
| 8.858 | 4.950 | 12 | LT_FLOW line 141 | V2 |
| 6.022 | 3.675 | 6 | ET_ROW line 449 | V2 |
| 4.546 | 2.742 | 3 | ET_ROW line 404 | **V3** |
| 4.140 | 2.330 | 6 | LT_FLOW line 135 | V1 |

Further version 3 rows from a second query:

| TOTAL_MS | MAX_MS | EXECS | Step | Version |
|---|---|---|---|---|
| 2.768 | 1.623 | 5 | LT_OUT line 472 | **V3** |
| 1.894 | 486 | 8 | procedure wrapper, line 39 | **V3** |
| 73 | 13 | 8 | LT_GHMAP line 83 | **V3** |
| 72 | 27 | 9 | procedure wrapper, line 37 | **V3** |
| 31 | 6 | 8 | LT_MAP_ALL line 158 | **V3** |
| 18 | 5 | 8 | LT_GH line 63 | **V3** |
| 18 | 14 | 5 | ET_ROW line 488 | **V3** |
| 7 | 1 | 8 | LT_MAP line 167 | **V3** |

### R5 – Run log, run a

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

The same popup appeared in runs b, c and d.

## 3. Problems found

No test failed. Points to note:

| No. | Test | Expected | Seen |
|---|---|---|---|
| 1 | R3 | Easy to read lists | The lists are now about 4 screens wide (before: a little over 1), because name columns use their full width even when empty. The support fee is at the far right |
| 2 | R3 | Hidden amount columns easy to tell apart | In the Change Layout dialog two of them both read *Support fee amount (COPA…*. They can only be told apart once shown in the list |
| 3 | R3 | Amounts in hidden columns | FICOST_ALV and COPACOST_ALV are 0 in all 12 rows of 2026 / 012. Check whether they are still needed |
| 4 | R4 | Results unchanged on the large period | Row count (886.568) and run log are unchanged. The amounts of 2025 / 012 were not compared, because no earlier totals were recorded |
