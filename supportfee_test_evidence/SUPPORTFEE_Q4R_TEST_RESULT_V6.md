# Support fee report: test result V6

- System Q4R, client 100, 23.12.2026, 14:33 to 15:01 IST, logon language Japanese
- Transaction /CCBJI/SUPPFEE_REP, company code 7827
- Number format as in SAP: 18.182 = 18,182; 27,53 = 27.53; trailing - = negative
- Display only. Nothing was changed, posted or saved in SAP

**Result:** all steps passed except one part of Z1: the Detail list is still a little too wide (2,3 screens). The full Detail list with 886.568 rows works, without a dump.

## 1. Steps

| Step | Result | Note |
|---|---|---|
| Z0 | Passed | Modification log has 2026-12-23 Maximum records removed. val2 = 18 is in fit_columns. Maximum records is no longer on the selection screen |
| Z1 Summary | Passed | 1,6 screens wide. Total differs from the sheet because of new postings, see section 2 |
| Z1 Detail | Failed | 2,3 screens wide (V5: 3,6). Nothing cut off. Same total as the other lists |
| Z1 Monthly | Passed | 1,5 screens wide. Same total |
| Z1 JC audit | Passed | 1,6 screens wide. Same total |
| Z2 | Passed | FICOST_ALV: …, COPACOST_ALV: …, COPA_SUPPFEE: …, SUPPORT_FEE: …. Cancelled without saving |
| Z3 | Passed | 2.557.014.663- is readable in full without widening the column |
| Z4 | Passed | Not refused. Notice shown. 17 rows, cost 22.169.419, fee 8.364.674- |
| Z5 | Passed | Notice and then 選択条件に該当するデータがありません for all three values, no list. G/L account 0000000001 is refused |
| Z6 | Passed | 886.568 rows, total 2.557.014.663-, no dump |

The status bar shows only the message texts, not the numbers 005 and 017 to 019. The texts agree with the sheet.

## 2. Recorded values

### Z1: 2026 / 012

| List | Rows | Support fee | Width now | Width in V5 |
|---|---|---|---|---|
| Summary | 7 | 25.358- | 1,6 screens | 2,6 |
| Detail | 15 | 25.358- | 2,3 screens | 3,6 |
| Monthly | 7 | 25.358- | 1,5 screens | 2,6 |
| JC audit | 15 | 25.358- | 1,6 screens | 2,6 |

The total is 25.358- and not 20.372-, because three documents were posted after the V5 test:

| Document | Type | Account | COPA cost | Rule | % | COPA fee | Posted (SAP system time) | User | Transaction |
|---|---|---|---|---|---|---|---|---|---|
| 0100763240 | GA | 0405801034 | 6.364 | Channel | 26,12 | 1.662- | 23.12.2026 08:43:30 | EJ10117546 | /CCBJI/RURAP_ACC_DME |
| 0100763242 | GA | 0405801034 | 6.364 | Channel | 26,12 | 1.662- | 23.12.2026 08:51:57 | EJ10117546 | /CCBJI/RURAP_ACC_DME |
| 0100763244 | GA | 0405801034 | 6.364 | Channel | 26,12 | 1.662- | 23.12.2026 08:57:24 | EJ10117546 | /CCBJI/RURAP_ACC_DME |

- Without these three documents the total is 20.372-, and all rows from V5 are unchanged.
- The new rows are right: channel 400, category 507 and bottler account 4080358 agree with ACDOCA, and 26,12 is the rate in the table for channel 400.
- The reference value for later tests of 2026/012 is therefore 25.358-, until something else is posted.

### Z4 and Z5: messages

| Input | Message |
|---|---|
| RPP Channel 999 | RPPチャネル 999 はマスタデータにありません(フィルタは適用されます) |
| RPP Channel ZZZ | RPPチャネル ZZZ はマスタデータにありません(フィルタは適用されます) |
| RPP Category ZZZ | RPPカテゴリ ZZZ はマスタデータにありません(フィルタは適用されます) |
| Bottler ZZZZZZZ | ボトラーアカウントコード ZZZZZZZ はマスタデータにありません(フィルタは適用されます) |
| G/L 0000000001 | G/L勘定 1 はサポートフィーのマッピングテーブルにありません (error) |

### Z6: full Detail 2025 / 012

| Item | Value |
|---|---|
| Time until the list appeared | between 48 and 60 s (run log display switched off) |
| GET_DATA in the SQL trace | 28.013.627 microseconds = 28,0 s |
| All SQL in the trace | 30.481.353 microseconds = 30,5 s (includes a few small statements of ST05 and SM04) |
| Rows | 886.568 (trace: 886.577 records = 886.568 rows + 9 run log entries) |
| Cost: FI + COPA | 4.126.645.561 + 4.568.022.838 = 8.694.668.399 |
| Fee: FI + COPA | 1.317.503.302- + 1.239.511.361- = 2.557.014.663- |
| Memory in SM04 with the list open | 1.698.843 KB for the user (3 sessions) |
| Memory in SM04 after closing the list | 29.672 KB for the user (2 sessions) |
| Memory of the list | about 1,6 GB |
| Memory of GET_DATA in HANA | 7.118.247 KB, about 6,8 GB |
| Total of one column | 10 to 18 s |
| Sort by support fee | 10 to 20 s |
| Filter on document type GR | under 10 s |
| Scroll | no wait |

## 3. Points to look at

| No. | Step | Point |
|---|---|---|
| 1 | Z1 | Detail is 2,3 screens wide. The sheet asks for 1 to 2 |
| 2 | Z6 | One user with the full Detail list needs about 1,6 GB on the application server. Several users at the same time can become a problem. Ask Basis about the memory limit per user in production |
| 3 | Z3 | JC audit 2025/012: long item texts are cut off with …, because fit_columns limits a column to 60 characters. Amounts are not affected |
| 4 | Z2 | In Japanese, the other hidden columns still have English names, for example Cost center and Fiscal year (same as V5) |

## 4. Screenshots

- SUPPORTFEE_V6_Z0.png
- SUPPORTFEE_V6_Z1_SUMMARY.png
- SUPPORTFEE_V6_Z1_DETAIL.png
- SUPPORTFEE_V6_Z1_MONTHLY.png
- SUPPORTFEE_V6_Z1_JCAUDIT.png
- SUPPORTFEE_V6_Z1_NEW_DOCUMENTS.png
- SUPPORTFEE_V6_Z2.png
- SUPPORTFEE_V6_Z3.png
- SUPPORTFEE_V6_Z4.png
- SUPPORTFEE_V6_Z5.png
- SUPPORTFEE_V6_Z6_LIST.png
- SUPPORTFEE_V6_Z6_TRACE.png
- SUPPORTFEE_V6_Z6_MEMORY.png
- SUPPORTFEE_V6_Z6_SORT_FILTER.png
