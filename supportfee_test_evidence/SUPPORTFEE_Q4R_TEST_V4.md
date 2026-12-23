# Support Fee – Q4R short check, version 4 (column widths)

Instructions for Claude Desktop (computer use in SAP GUI). The user is logged on to **Q4R, client 100**, and has imported the new ZIP.

Rules are the same as before: display only, no saved layouts, no passwords. Save `SUPPORTFEE_Q4R_TEST_RESULT_V4.md` and the screenshots `SUPPORTFEE_V4_<test>.png` in the user's **Downloads** folder, and tell the user the paths at the end.

## What changed

Only the display:
* Text columns are now as wide as their longest value or their heading, whichever is wider (at most 50). Empty text columns stay narrow.
* Hidden amount columns that share a heading now start with the column name, for example *FICOST_ALV: Support fee amount*.

The calculation did not change.

## S1 – Objects active

SE80 → package `/CCBJI/SUPPFEE`. All objects are active. **Passed / Failed.**

## S2 – List width and headings, 2026 / 012 / 7827

Run **Summary**, **Detail**, **Monthly** and **JC audit**, and take a screenshot of each.

**Passed** when, for each list:
* it is clearly narrower than in version 3 (about 1–2 screens wide, not 4);
* no heading is cut off;
* no value is cut off, including names and Japanese texts such as the MIRAI medium names;
* the totals are unchanged: support fee **20.372-** in all four lists.

## S3 – Hidden amount columns

Detail → *Change layout* (Ctrl+F8) → column set. The hidden amount columns read *FICOST_ALV: …*, *COPACOST_ALV: …*, *COPA_SUPPFEE: …* and *SUPPORT_FEE: …*, so all four can be told apart in the dialog. Do not save. **Passed / Failed.**

## S4 – Baseline totals for 2025 / 012

Run **Summary** for 2025 / 012 / 7827 and record:
* the number of rows;
* the total Cost;
* the total Support fee;
* the totals per Data Source (FI / COPA).

These become the reference for any later change.

Also record the time from pressing Execute to the list appearing (stopwatch, no ST05). The last measured value was about 24 s.

## Result file

A table with columns Test | Result | Note for S1–S4, followed by the recorded values.
