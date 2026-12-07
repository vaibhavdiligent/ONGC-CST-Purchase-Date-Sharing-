# Rules for ABAP changes in this repository

These rules were set by the repository owner. They hold for every session.

## Before a program is sent for copy-back

- `python3 tools/regress_past_errors.py` must end with "clean". It runs every
  audit under `tools/` and puts each past error back into the source to prove
  the audits still catch it.
- A defect of a new kind gets an audit check and a regression case in the same
  change, so it cannot come back unnoticed.

## Record loops: nothing may carry over from one record to the next

Defects of 07.12.2026 (ZFI_CIMMRA_VENDOR_CREATE, ZFI_CIMMRA_EMPVEND_UPD,
ZFI_VEND_HONC_FD): a table or work area filled for one record was not emptied
before the next, so the second record of a file was posted with the first
record's data. A file with one record never shows it.

- Everything a record fills - tables, work areas, variables handed to a
  posting call, to APPEND or to the database - is cleared at the start and at
  the end of each loop pass.
- The result of READ TABLE / SELECT SINGLE is used only under
  `IF sy-subrc = 0`, or the miss leaves the record (CONTINUE / RETURN).
- When a program is converted or changed, its existing loops are checked too,
  not only the changed lines: these defects were in the original code.
- `python3 tools/audit_row_refresh.py` checks this; it is part of the
  regression suite. It cannot follow global variables through PERFORM without
  parameters - read those loops by hand.
- Test every upload program with a file of at least two records that differ
  (one with, one without each optional block).

## Standing constraints

- Master data is written through the BP API (CL_MD_BP_MAINTAIN) only; no
  INSERT / UPDATE / MODIFY on standard tables.
- The CCBJI programs under `src/#ccbji#*` are generated: edit
  `tools/ccej/bp_maint/*.abap` and run `python3 tools/ccej/gen_bp_maint.py`.
- abaplint does not know SAP's class hierarchy or DDIC: a clean abaplint run is
  not an activated program. Say what was and was not tested in SAP.
