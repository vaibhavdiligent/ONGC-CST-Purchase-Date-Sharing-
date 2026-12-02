# BW Source Extracts — Support Fee (GAP-1000002273)

Extracted from BW system DJB, schema CCEJ_VIRTUAL / package ZJ_AccountPL.SupportFee.
These are the reference sources for the S/4HANA rebuild (see TSD_CCBJI_SupportFee_S4HANA.md).

## Contents

* `PROC_*.sql` — all 8 HANA procedures (complete).
* `VIEW_ZJAPL_SU_FEE_FAGLFLEXA_from_char15001.xml` — chars 15,001–61,058 of the
  view XML (chunks 2–5). Chunk 1 (chars 1–15,000: header, data sources,
  nodes PN_FAGLFLEXA / Projection_3 / PN_MAP_GL / Aggregation_1 / Join_2 /
  Aggregation_2 / Join_1 / start of Projection_4) was delivered via chat and is
  summarized below.

## Key logic findings (validated against TSD)

### Source routing (PROC_SUPPORT_FEE_STATGING_CALCULATION — the master)
Staging table ZJ_SUPPORT_FEE_PER is truncated and filled per run:

| Flow | View | BLART set |
|---|---|---|
| FI | DATA_001 | NOT IN (BA, RV, RW) |
| FI | DATA_BA_001 | = BA |
| FI | DATA_F_001 | IN (RV, RW, RJ)  ← RJ added 19.05.2023 Defect 9000021581 |
| COPA | DATA_001 | NOT IN (RV, RW, BA) |
| COPA | DATA_BA_001 | = BA |
| COPA | DATA_F_001 | IN (RV, RW, RJ, AB) ← AB added 25.05.2023 GAP-1000003176 |

RJ and AB are NOT in FS v2.0 nor in the 2022 BW ABAP — S/4 build must include them.

### De-duplication (three mechanisms)
1. FI flow excludes EXPENSE_GL and AC_DOC_NR values found in DATA_F_001 with
   ZJ_FLAG='X' (staging tables ZJAPL_STAGING_EXPENSEGL / _ACDOCNR).
2. Amounts: SUM(DEB_CRE_LC) = FI cost vs SUM(CA_COPA_VF_SUM) = COPA cost per doc.
3. COPA insert keeps only ROW_NUM='1' per (AC_DOC_NR, RBELN, BELNR) partition
   (origin of `row_num EQ '1'` in the BW ABAP).

### FI↔COPA match key (VIEW ZJAPL_SU_FEE_FAGLFLEXA, Join_4 leftOuter)
AC_DOC_NR + GL_ACCOUNT + COMP_CODE + FISCYEAR (consistent with the FS Excel
matrix for the DATA_001 view).

### Formulas (from the view XML)
* CA_COPA_VF_SUM = VV518+VV520+VV572+VV529+VV573+VV575+VV576+VV577+VV578+VV583+VV584+VV608+VV622
* CA_Incidence_per = INCIDENCE_PER; sentinel **999** when FI-side keys incomplete
* CA_AMT_Support_Fee = DEB_CRE_LC × CA_Incidence_per / 100
* CA_AMT_COPA = CA_COPA_VF_SUM × CA_Incidence_per / 100
* Incidence join (Join_2): /BIC/AZJDMAPGL2 ⋈ /BIC/AZJDSUPFEE2 INNER ON
  REF_GL_ACCOUNT = RACCT AND SOURCE = SOURCE

### COPA staging write-back (PROC_ZJ_SUPPORTFEE_RES_UPDATE)
Delete-per-period+company (VRGAR='N') then UPSERT into ZJ_SUPP_COPA with
VV557/100, VV582/100, VV529/100 (×100 storage scaling removed at boundary).
Precedent for S/4 re-run handling: COPA side was replace-per-period.

## Views completed on 02.12.2026

* `VIEW_ZJ_SUPPORT_FEE_CF_001_reassembled.xml` and
  `VIEW_ZJ_SUPPORT_FEE_CF_TYPE_F_001_reassembled.xml` — complete view XML,
  reassembled from 100-character row exports (whitespace normalised, line breaks
  lost; content complete, both end with `</Calculation:scenario>`).

### CF_001 (record types 4,6,7,8,9,B via /BIC/PZJSFVRGAR)
* CA_COPA_VF_SUM = VV518+VV520+VV572+VV529+VV573+VV575+VV576+VV577+VV578+VV583+VV584+VV608+VV622; rows with sum 0 excluded.
* Output PRCTR = PRCTR_New_Final = if VRGAR in (4,5,6,7,8,9) then SKOST else original PRCTR.
  PRCTR_New / PRCTR_New_Pre (KAM tables, /CCC/T_PROFCTRPH, CF_PRCTR_02) are calculated but never output.
* WW237 = MARA ZJ_WW237 if filled, else WW233. WW223 = MARA /CCEJ/MARA_FIXED_VAL01 when ARTNR filled, else WW223.
* WW235 = WW235 if filled, else /CCEJ/TEJACC by WW214. KMVKBU = /CCEJ/TZKTSD0004-ZKZSMWERKS by WW207.

### CF_TYPE_F_001 (billing)
* Filter VRGAR = 'F', GJAHR, PERDE.
* CA_COPA_VF_SUM = VV574 + (VV578 when VKAUS <> 'Y38') + VV579 + VV580 + VV608; rows with sum 0 excluded.
* Same derivations and same PRCTR output as CF_001.

### Reconciliation S/4 2025/010, company 7827 (billing)
VV574 = GL 0894252201; VV579 = 0894451205; VV578 = 0894451202 + 0897106201 (+ 0710301351 not in map);
VV578 with Y38 = 0810109001 (not in map); VV608 = 0893205237 (+ 0885101336, 0835201346 not in map).
All 188,916 billing documents post to exactly one in-scope account.

## Not extracted (not needed)
DATA_001 / DATA_BA_001 / DATA_F_001 view XMLs beyond the first chunks. Their FI-to-COPA
joins are replaced in S/4 by the ACDOCA line-type rule (TSD section 5.2).
