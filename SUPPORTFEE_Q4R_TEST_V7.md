# Support Fee – Q4R short retest, version 7 (memory tuning, item texts, Japanese column names)

Instructions for Claude Desktop (computer use in SAP GUI). The user is logged on to **Q4R, client 100**, and has imported the newest ZIP.

Rules are the same as for V6:
* Display only. Nothing is changed or saved, including ALV layouts.
* No passwords.
* Number format: `18.182` = 18,182 and `27,53` = 27.53.

Save `SUPPORTFEE_Q4R_TEST_RESULT_V7.md` and the screenshots `SUPPORTFEE_V7_<step>.png` in the user's **Downloads** folder, and tell the user the paths at the end.

## Y0 – New version is in the system

SE38 → `/CCBJI/RUFIGLR_SUPPFEE_REP`: the modification log has the line *2026-12-23 … Memory: shared texts (STRING)*. SE11 → structure `/CCBJI/S_SUPFEE_RESULT`: the field EXPGL_TXT has type STRING.

If not, stop and tell the user.

## Y1 – Results unchanged

| Selection | Expected support fee |
|---|---|
| Summary 2026 / 012 / 7827 | **25.358-** (7 rows), unless something new was posted |
| Summary 2025 / 012 / 7827 | **2.557.014.663-** (1.436 rows) |

## Y2 – Full Detail 2025 / 012 / 7827: time and memory

Repeat the V6 Z6 measurement:
1. Run Detail with the ST05 SQL trace on.
2. While the list is open, read the session memory in **SM04** from a second session.
3. Close the list and read SM04 again.

Record:
* the time until the list appears;
* GET_DATA in the trace;
* the SM04 memory with the list open;
* the time for one column total and for one sort.

V6 values for comparison: about 1 minute, GET_DATA 28,0 s, about **1,6 GB** with the list open, column total 10–18 s, sort 10–20 s.

**Passed** when all **886.568** rows appear, the total equals 2.557.014.663-, and the memory is clearly lower than in V6.

## Y3 – Long item texts (JC audit 2025 / 012)

**Passed** when item texts are no longer cut off with "…", including Japanese texts.

## Y4 – Japanese names of hidden columns (JA logon)

Detail 2026 / 012 → *Change layout* (Ctrl+F8) → column set. **Passed** when hidden columns have Japanese names, for example 原価センタ (Cost center), 会計年度 (Fiscal year) and サポートフィー借方G/L勘定 (Support fee debit G/L account). Do not save.

If they are still in English, abapGit did not import the field translations. Mark it **Failed (SE63 needed)**. The texts are listed in `SUPPORTFEE_JAPANESE_TEXTS.md`.

## Y5 – Display unchanged

Summary, Monthly and JC audit for 2026 / 012 look as in V6: about 1,5–1,6 screens wide, with no heading or value cut off.

## Result file

A table with columns Step | Result | Note for Y0–Y5, followed by the recorded values.
