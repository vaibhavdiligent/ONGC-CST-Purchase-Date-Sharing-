# Support fee report: test result V5

- System Q4R, client 100, 23.12.2026, logon language Japanese
- Transaction /CCBJI/SUPPFEE_REP, company code 7827
- 24 steps passed, 2 failed, 2 info
- Number format as in SAP: 18.182 = 18,182; 27,53 = 27.53; trailing - = negative
- Display only. Nothing was changed, posted or saved in SAP

**Result:** the values are correct in all four lists. B1 and B2 failed only because the new version has not been imported into Q4R.

## 1. Steps

| Step | Result | Note |
|---|---|---|
| A1 | Passed | All objects of the package active, no inactive objects. Program date in Q4R: 22.12.2026 12:20 (see problem 1) |
| A2 | Passed | Transaction opens in Japanese. The window title shows only /CCBJI/SUPPFEE_REP; FB03 also shows only its code there, so this is the SAP GUI display. The list header carries the title アカウントPL サポートフィー計算 |
| B1 | Failed | Totals correct in all four lists (20.372-). Width still about 2,6 screens (Summary, Monthly, JC audit) and 3,6 screens (Detail). The new version is not in Q4R |
| B2 | Failed | Hidden amount columns still named サポートフィー金額 (COPA_SUP…). Same reason as B1 |
| C1 | Info | 1.436 rows, cost 8.694.668.399, fee 2.557.014.663-, about 27 s |
| C2 | Passed | Monthly and JC audit: same cost and fee as C1. JC audit row count not recorded (the list does not show it) |
| C3 | Info | Top account 0405801303. List in section 2 |
| D1 | Passed | 2023002 |
| D2 | Passed | All 7 rules found and correct. In addition all 20.000 listed Detail rows and all 35.209 Monthly rows checked |
| E1 | Passed | No EO row on a COPA account exists in 2025/012, so tested in 2026/011. RV document 9696548943: line has channel 500, customer master 400, list shows 400 |
| E2 | Passed | BA document 0134706507: 30 of 30 lines agree. This document has no ship-to and no material, so the values come from the segment |
| E3 | Passed | GC 0136947930 and GR 0136947886. Cost center and profit center are equal in all documents found, so the data cannot show the difference between the two |
| F1 | Passed | Only the 4 GB/GD rows, unchanged |
| F2 | Passed | Only 0405801303; 804.167.219 / 230.976.571-; same % values |
| F3 | Passed | 11 rows, all with cost center 7827000112 |
| F4 | Passed | Channel 100, category 505 and bottler account 4076328 agree with C1/C2. Channel 999 is refused (see problem 2) |
| F5 | Passed | No popup. Status bar: 実行ログに 9 件のエントリがあります(実行ログ一覧を参照) |
| F6 | Passed | 100 rows, identical to the first 100 of the full list. Status bar: 明細リストは 886.568 行中 100 行を表示しています… |
| F7 | Passed | 34 types, 7K to Z9. GH has no Japanese text |
| F8 | Passed | FB03 opened 100763214, 7827, 2026. Back to the list works |
| G1 | Passed | 無効な期間です |
| G2 | Passed | 会社コード 9999 は存在しません |
| G3 | Passed | G/L勘定 1 はサポートフィーのマッピングテーブルにありません (leading zeros not shown) |
| G4 | Passed | 無効なチャネル ZZZ |
| G5 | Passed | 無効なRPPカテゴリ ZZZ |
| G6 | Passed | 無効なボトラーアカウントコード ZZZZZZZ |
| G7 | Passed | 最大件数には0より大きい値を指定してください |
| H | Passed | Selection texts, visible headings, run log and messages in Japanese; rule values stay FI-GL and so on. Hidden columns are still in English (see problem 5) |

## 2. Recorded values

### B1: 2026 / 012

| List | Rows | Cost | Support fee | Width |
|---|---|---|---|---|
| Summary | 6 | 73.994 | 20.372- | about 2,6 screens |
| Detail | 12 | 73.994 | 20.372- | about 3,6 screens |
| Monthly | 6 | 73.994 | 20.372- | about 2,6 screens |
| JC audit | 12 | 73.994 | 20.372- | about 2,6 screens |

For Detail, cost and fee are the FI and COPA columns together.

### C1: Summary 2025 / 012

| Data Source | Rows | Cost | Support fee |
|---|---|---|---|
| COPA | 855 | 4.568.022.838 | 1.239.511.361- |
| FI | 581 | 4.126.645.561 | 1.317.503.302- |
| **Total** | 1.436 | 8.694.668.399 | 2.557.014.663- |

| Calculation rules | Rows | Cost | Support fee |
|---|---|---|---|
| BAC & Channel | 187 | 392.626.451 | 56.349.747- |
| COPA-GL | 310 | 428.364.597 | 128.565.275- |
| COPA-GL-CC | 15 | 5.396.541 | 2.698.274- |
| Channel | 254 | 3.737.589.441 | 1.049.875.089- |
| FI-GL | 501 | 3.923.028.025 | 1.215.694.502- |
| FI-GL-CC | 80 | 203.617.536 | 101.808.800- |
| RPP Category-GL | 89 | 4.045.808 | 2.022.976- |
| **Total** | 1.436 | 8.694.668.399 | 2.557.014.663- |

### C2: same totals in the other lists

| List | Rows | Cost | Support fee | Time until result |
|---|---|---|---|---|
| Summary | 1.436 | 8.694.668.399 | 2.557.014.663- | about 27 s |
| Monthly | 35.209 | 8.694.668.399 | 2.557.014.663- | about 23 s |
| JC audit | not recorded | 8.694.668.399 | 2.557.014.663- | 26 to 30 s |

### C3: top 10 accounts by support fee

| No. | Account | Cost | Support fee |
|---|---|---|---|
| 1 | 0405801303 | 804.167.219 | 230.976.571- |
| 2 | 0405801012 | 686.165.244 | 189.074.605- |
| 3 | 0405801013 | 448.613.564 | 135.354.603- |
| 4 | 0893201394 | 475.514.938 | 134.980.007- |
| 5 | 0893309216 | 471.631.792 | 129.840.229- |
| 6 | 0405904016 | 431.817.466 | 122.463.432- |
| 7 | 0405801045 | 381.459.376 | 122.210.860- |
| 8 | 0893205200 | 215.433.996 | 107.717.038- |
| 9 | 0405801016 | 345.543.182 | 103.646.754- |
| 10 | 0405801022 | 346.550.954 | 95.405.486- |

### Extra check: report against the journal

The cost per account was calculated directly from ACDOCA with a separate SELECT and compared with the Summary.

- 2025/012: total 8.694.668.399 in both. No difference on any account.
- 2026/012: total 73.994 in both. No difference.
- Not in the report, as the run log says (no FI assignment, no COPA segment): 0830101000 (286.114), 0885101206 (0), 0885101271 (14.972.501), 0885101272 (272.727). Together 15.531.342.

### D2: one row per rule, 2025 / 012

| Rule | Type | Source | FI document | Account | Profit center | Category | Bottler | Channel | Cost | COPA cost | % | Fee | COPA fee | Result |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| FI-GL | 7M | FI | 0136935509 | 0893201206 | 7827669915 |  |  |  | 76.000 | 0 | 27,53 | 20.923- | 0 | Passed |
| FI-GL-CC | AB | FI | 0203647002 | 0893205200 | 7827009918 |  |  |  | 31.397- | 0 | 50,00 | 15.699 | 0 | Passed |
| COPA-GL | AB | COPA | 0203647363 | 0894252205 | 7827019901 |  |  |  | 0 | 58.126.987 | 50,00 | 0 | 29.063.494- | Passed |
| COPA-GL-CC | BA | COPA | 0134052758 | 0405801016 | 7827039918 |  | 4103327 | 999 | 0 | 560.979- | 50,00 | 0 | 280.490 | Passed |
| RPP Category-GL | BA | COPA | 0136937516 | 0405801301 | 7827759922 | 998 | 4003557 | 400 | 0 | 507 | 50,00 | 0 | 254- | Passed |
| BAC & Channel | BA | COPA | 0134054394 | 0405801016 | 7827799922 |  | 4059976 | 400 | 0 | 1.296.296- | 162,75- | 0 | 2.109.722- | Passed |
| Channel | BA | COPA | 0133778498 | 0405801016 | 7827049913 |  | 4092780 | 100 | 0 | 691.084- | 28,56 | 0 | 197.374 | Passed |

For each row, the rule shown is the first one with a rate, and the % is the rate in the table (period 2023002).

- Detail: 20.000 of 20.000 listed rows have the right rule, % and fee.
- Monthly: 35.209 of 35.209 rows have the right rule and %. For the two CC rules, Monthly has no profit center; there I checked that the % exists for the account.

### E: derived values

| Step | Document | Table value | List value |
|---|---|---|---|
| E1 | RV 9696548943, account 0894451202 | Channel: segment 500, KNA1 400. Category: MARA 501. Bottler blank | 400 / 501 / blank |
| E1 | RW 9696548990, account 0894252201 | KNA1 300; MARA 507, 503, 505; bottler 4058045 | 300 / 507, 503, 505 / 4058045 |
| E2 | BA 0134706507, account 0405801301 | CE4JP00: bottler 4000578 and 4000382, channel 400, categories 501, 503, 504, 505, 506, 999 and blank | same, 30 lines |
| E3 | GC 0136947930, account 0893201350 | RCNTR 7827169902 (posted by GH 0136947932) | 7827169902 |
| E3 | GR 0136947886, account 0405801020 | RCNTR 7827819922 | 7827819922 |

### F2 and F4: totals with filters, 2025 / 012

| Filter | List | Cost | Support fee | Reference from C1 / C2 |
|---|---|---|---|---|
| G/L 0405801303 | Summary | 804.167.219 | 230.976.571- | same |
| RPP Channel 100 | Summary | 1.007.266.120 | 291.170.908- | same |
| RPP Category 505 | Summary | 131.265.357 | 25.509.365- | same |
| Bottler 4076328 | Monthly | 10.000.757 | 2.893.178- | same |

## 3. Problems found

| No. | Step | Expected | Seen |
|---|---|---|---|
| 1 | B1, B2 | Lists 1 to 2 screens wide; hidden amount columns start with the column name | Old layout and old names. Report and class were last changed on 22.12.2026 12:20. The new version is not in Q4R. After the import only B1 and B2 need a new test |
| 2 | F4 | A channel shown in the list can be used as a filter | Channel 999 gives 無効なチャネル 999, but Summary 2025/012 has 17 rows with channel 999 (cost 22.169.419, fee 8.364.674-). The check uses the values of domain /CCEJ/MDM_RPPCHNL (100, 200, 300, 400, 500, 900, 995); 999 is missing. It also has no channel name in the list |
| 3 | C / D (for the business) | Rates between 0 and 100 % | The rate table has negative rates for some bottler accounts with channel 400, for example 115,66- and 162,75-. The report uses them as they are, so the fee changes its sign. In 2025/012: 87 Monthly rows, cost 874.164, fee 400.632 (net positive). Example: BA 0134054394, bottler 4059976, COPA cost 1.296.296-, 162,75- %, fee 2.109.722- |
| 4 | D1 (for the business) | Current rates | The newest rate period is 2023002. Runs for 2025 and 2026 use rates from February 2023 |
| 5 | H | Japanese texts | Hidden columns are in English: Cost center, Fiscal year, Support fee debit G/L account and others. Document type GH has no Japanese text in the F4 help. The run log popup has no window title |
| 6 | C2 | Totals readable | JC audit: the fee total 2.557.014.663- is wider than its column and is cut off until the column is widened |
| 7 | C1 (master data) | Category name | 33 RPP categories, for example 634, 673 and 686, show the code instead of a name |

## 4. Screenshots

- SUPPORTFEE_V5_A1.png
- SUPPORTFEE_V5_A2_H.png
- SUPPORTFEE_V5_B1.png
- SUPPORTFEE_V5_B2.png
- SUPPORTFEE_V5_C1.png
- SUPPORTFEE_V5_C2.png
- SUPPORTFEE_V5_D2_RATES.png
- SUPPORTFEE_V5_E1.png
- SUPPORTFEE_V5_E2.png
- SUPPORTFEE_V5_E3.png
- SUPPORTFEE_V5_F1.png
- SUPPORTFEE_V5_F2.png
- SUPPORTFEE_V5_F3.png
- SUPPORTFEE_V5_F4.png
- SUPPORTFEE_V5_F4_CHANNEL_999.png
- SUPPORTFEE_V5_F5.png
- SUPPORTFEE_V5_F6.png
- SUPPORTFEE_V5_F7.png
- SUPPORTFEE_V5_F8.png
- SUPPORTFEE_V5_G.png
