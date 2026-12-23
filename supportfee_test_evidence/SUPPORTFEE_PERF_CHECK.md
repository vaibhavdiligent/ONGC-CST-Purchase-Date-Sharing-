# Support Fee – performance check in Q4R

## What the trace of 22.12.2026 showed

| Part | Time |
|---|---|
| Whole run (ST05) | 36.1 s |
| Database procedure `/CCBJI/CL_SUPFEE_DATA=>GET_DATA` | **31.6 s** (113 s of CPU across the HANA threads) |
| Result fetch (20,009 rows) | 0.5 s |
| Text reads (CEPCT, /CCEJ/TZKTSD0023, /CCBJI/T_CCJCACC) | < 0.1 s |
| ALV display on the GUI | about 3 s |

The time is spent inside HANA, so the changes are in the procedure. The run is already within the TSD target of 2 minutes for Detail.

## Changes in this ZIP

1. **Year filter on ACDOCA:** the journal is also read with `GJAHR` = fiscal year. GJAHR is a key field of ACDOCA, and HANA can skip the partitions of other years.
2. **Document types applied early:** the document types selected on the screen are applied when the journal is read, not after all the joins. (GH lines are still read, and checked on the type of their original document.)
3. **Detail rows:** Detail takes its first *Maximum records* rows with a sorted `LIMIT` (top-k sort) instead of numbering every row. Summary, Monthly and Audit skip that sort completely.
4. **Segment check:** the CE4JP00 check for the run log counts different values directly, instead of building and comparing text strings for every row.

The results are unchanged: the same rows, rates and fees.

## Checks after import

### 1. Same run, new trace

Run the same selection as before, with ST05 on. Compare the line `CALL "/CCBJI/CL_SUPFEE_DATA=>GET_DATA…"` with the old 31.6 s.

### 2. Is GJAHR always equal to RYEAR in ledger 0L?

The year filter assumes it is. Run this in DBACOCKPIT → Diagnostics → SQL Editor. The result must be **0**:

```sql
SELECT COUNT(*) FROM ACDOCA
 WHERE RCLNT = '100' AND RLDNR = '0L' AND RBUKRS = '7827'
   AND RYEAR = '2026' AND GJAHR <> RYEAR
```

If it is not 0, tell the developer. The filter will then be removed again.

### 3. Which step inside the procedure takes the time

Run this right after the report, in the same SQL Editor:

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

The statements of the procedure carry a comment such as `/* procedure: …GET_DATA… variable: LT_LINE0, line: … */`, which names the step. Send the result as a screenshot or text export.

### 4. Is ACDOCA partitioned? (optional)

```sql
SELECT PART_ID, RECORD_COUNT
  FROM M_CS_TABLES
 WHERE TABLE_NAME = 'ACDOCA'
 ORDER BY PART_ID
```

If there is only one row, the table is not partitioned. Change 1 then gains little, and steps 2 and 3 matter more.
