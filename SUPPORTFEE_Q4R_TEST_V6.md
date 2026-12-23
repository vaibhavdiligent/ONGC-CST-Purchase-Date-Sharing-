# Support Fee – Q4R short retest, version 6

Instructions for Claude Desktop (computer use in SAP GUI). The user is logged on to **Q4R, client 100**, and has imported the newest ZIP.

Rules are the same as for V5:
* Display only. Nothing is changed or saved, including ALV layouts.
* No passwords.
* Number format: `18.182` = 18,182 and `27,53` = 27.53.

Save `SUPPORTFEE_Q4R_TEST_RESULT_V6.md` and the screenshots `SUPPORTFEE_V6_<step>.png` in the user's **Downloads** folder, and tell the user the paths at the end. For each step write **Passed**, **Failed** or **Not done**.

## Z0 – New version is in the system

SE38 → `/CCBJI/RUFIGLR_SUPPFEE_REP` → display. Check the modification log at the top: it must have the line *2026-12-23 … Maximum records removed*. The selection screen must no longer show *Maximum records*. Also check that the method `fit_columns` contains `val2 = 18`: use *Find* (Ctrl+F) for `val2 = 18`.

If this is not the case, the new ZIP has not been imported. Stop and tell the user.

## Z1 – List width (2026 / 012 / 7827)

Run **Summary**, **Detail**, **Monthly** and **JC audit**, and take a screenshot of each.

**Passed** when, for each list:
* it is about 1–2 screens wide, not 2,6–3,6 as in V5;
* no heading and no value is cut off;
* the support fee total is **20.372-**.

## Z2 – Hidden amount columns

Detail → *Change layout* (Ctrl+F8) → column set. The hidden amount columns start with their column name (*FICOST_ALV: …*, *COPACOST_ALV: …*, *COPA_SUPPFEE: …*, *SUPPORT_FEE: …*). Cancel without saving.

## Z3 – Total row of the JC audit report (2025 / 012 / 7827)

Run **JC audit report**. **Passed** when the support fee total **2.557.014.663-** is readable in full, without widening the column.

## Z4 – Channel 999 as a filter (2025 / 012 / 7827, Summary)

Run Summary with **RPP Channel = 999**.

**Passed** when:
* the run is **not** refused;
* the status bar shows the notice *RPP channel 999 has no master data entry - filter is still applied* (in Japanese: *RPPチャネル 999 はマスタデータにありません（フィルタは適用されます）*);
* the list shows the 17 rows with channel 999: cost **22.169.419**, fee **8.364.674-**.

## Z5 – Unknown values (notice, not error)

Run Summary 2025 / 012 / 7827 three times, with:
* **RPP Channel** = ZZZ;
* **RPP Category** = ZZZ;
* **Bottler Account Code** = ZZZZZZZ.

**Passed** when each run shows its notice (017 / 018 / 019) and then the message *No data found for the selection* (or 選択条件に該当するデータがありません), with no list.

G/L Account = 0000000001 must still be **refused** with message 005.

## Z6 – Full Detail for a large month (2025 / 012 / 7827)

Detail now always shows all rows. This is the main check of this version.

1. ST05 → activate the SQL trace (own user).
2. Run **Detail** 2025 / 012 / 7827 and start a stopwatch. Wait until the list appears.
3. While the list is shown, open a **second session** → **SM04** → select your own user → *Memory* (or *Goto → Memory*). Record the memory of the session.
4. Deactivate the trace and display it. Record the total duration and the duration of `CALL "/CCBJI/CL_SUPFEE_DATA=>GET_DATA…"`.

Record:
* the time until the list appeared;
* the number of rows (the list title or *Settings → Display variant*, or scroll to the end);
* the session memory;
* whether the support fee total equals the C1 reference: **2.557.014.663-** (FI and COPA fee columns together);
* whether the list can be scrolled, sorted and filtered without long waits.

**Passed** when all **886.568** rows appear, the total equals the reference, and there is no dump. If the run stops with a dump (for example TSV_TNEW_PAGE_ALLOC_FAILED or TIME_OUT), record the dump name from ST22 (display only) and continue.

## Result file

A table with columns Step | Result | Note for Z0–Z5, followed by the recorded values.
