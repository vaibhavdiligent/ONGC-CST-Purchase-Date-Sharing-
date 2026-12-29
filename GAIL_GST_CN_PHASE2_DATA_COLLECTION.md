# GAIL – GST Credit Note Phase 2 – Data collection from SAP (read only)

You are helping an SAP consultant collect information from an SAP system through SAP GUI on
this computer. The consultant has already logged in. Your job is to open the display
transactions listed below, capture what is on screen, and write down what you found.
Nothing in the system is to be changed.

## Rules

1. **Display only.** Use only the transactions listed here. Never press Save, Change, Create,
   Delete, Post, Release or Execute-with-update. If a pop-up asks to save or to confirm a
   change, choose No / Cancel and note it in the summary.
2. In SE16 only display: enter the selection, press Execute (F8), read, go back. Do not use
   "Create entries" or "Change".
3. Do not open any link, mail or document outside SAP GUI.
4. If a transaction is not authorised, a table does not exist, or no data is found, do not try
   another way. Write "not authorised" / "does not exist" / "no data" for that item and go on.
5. If you are unsure whether an action changes data, do not do it. Ask the consultant.
6. First ask the consultant which system and client is open (QAR or PDR) and write it at the
   top of the summary.
7. Customer names, GSTINs and amounts are needed in the output. Keep the files on this computer
   only; do not send them anywhere.

## Output

Create a folder `GAIL_GST_Phase2_Data` on the Desktop with:

- one sub-folder per item below, named with the item number and title
  (e.g. `01_ZP01_Invoice_Conditions`), holding the screenshots for that item;
- `00_Findings_Summary.txt` in the main folder: for every item the values read from the screen
  as plain text (document numbers, condition types with rates and amounts, table field values).
  Text is more important than screenshots – type the values, do not only attach pictures.
  Put anything unexpected under a heading `OPEN QUESTIONS` at the top.

When all items are done, compress the folder to `GAIL_GST_Phase2_Data.zip` on the Desktop and
tell the consultant it is ready.

## Background (so you know what to look for)

GAIL sells polymers (sales organisation 5000). Today a post-sale discount is paid by a
commercial credit note: rebate order type ZP09 → billing type G2, pricing procedure ZPETCR,
condition ZCMU, material `REBATE(POLYMER)`. The next step is a GST credit note with tax and IRN.
I need to see how GST is calculated on a normal invoice, how the IRN is obtained, and the tax
and plant master data involved.

## Items to collect

### 01 – ZP01 invoice with GST
1. SE16, table `VBRK`: VKORG = 5000, FKART = ZP01, VTWEG = 10, FKDAT = last 30 days,
   maximum 20 hits. Note three document numbers with RFBSK = C (posted).
2. VF03 for the first one. Capture:
   - Header: billing type, payer, billing date, pricing procedure (Header → Header → Detail or
     the Conditions tab → Analysis shows the procedure name), business place, region.
   - Item → Conditions tab: **every** line – condition type, name, rate, per, condition value,
     including all GST conditions (CGST / SGST / IGST / UTGST), with their rates.
   - Item detail: plant, material, tax classification, HSN / control code if shown.
3. Repeat step 2 for one invoice where plant region and customer region are the **same state**
   and one where they are **different**, if the three documents allow it.

### 02 – Pricing procedure of the invoice
V/08, open the procedure found in item 01, Control data. Capture all steps: step, counter,
condition type, description, from, to, manual, required, statistical, subtotal, requirement,
calculation type, base type, account key, accruals.

### 03 – Pricing procedure of the rebate order
V/08, procedure `ZPETCR`, Control data. Capture all steps the same way.
Then V/06, condition type `ZCMU`: calculation type, condition category, condition class,
plus/minus, group condition, header condition, item condition, manual entries.

### 04 – IRN of the invoice
1. SE16, table `J_1IG_INVREFNUM`: DOCNO = the invoice numbers of item 01. Capture the full rows
   (all fields; the IRN can be shortened to its first and last 6 characters).
2. If the table is empty for them, try table `EDOCUMENT` with SOURCE_KEY containing the invoice
   number, and note the result.
3. SM37: jobs of the last 3 days, job name `*IRN*`, then `*EINV*`, then `*EDOC*`, user `*`.
   Note job names and the program in each job step (Step button). Do not release or change
   anything.
4. SE93: display T-codes `J1IGIRN` / `J_1IG_EINV` (if they exist) and any T-code the consultant
   names for e-invoice. Note the program names.

### 05 – Existing GST credit note, if any
1. SE16, table `TVFK`: VBTYP = O (credit memo). List FKART, text (table `TVFKT`, SPRAS = EN),
   number range (NUMKI), posting block.
2. SE16, `VBRK`: VKORG = 5000, VBTYP = O, FKDAT = last 90 days, maximum 200 hits. Count the
   documents per FKART.
3. For each credit memo type other than G2: one document in VF03 → Conditions tab (all lines),
   and its row in `J_1IG_INVREFNUM`.
4. One recent G2 created from a ZP09 order: VF03 conditions (to confirm there is no tax today).

### 06 – Rebate material and product HSN
1. MM03, material `REBATE(POLYMER)`, plant 5010, sales organisation 5000, distribution
   channel 10. Views: Sales: Sales Org. Data 1 (tax data – all tax categories and
   classifications), Sales: Sales Org. Data 2 (material pricing group, account assignment
   group), Foreign Trade: Export Data (control code / HSN), Basic Data 1 (material group,
   material type, base unit).
2. Same material: which plants and sales areas it exists in – SE16 `MARC` (MATNR = the material,
   list WERKS and STEUC) and `MVKE` (MATNR, VKORG, VTWEG).
   The material number may be stored differently from the text shown; find it with MM03 F4 or
   SE16 `MAKT` (MAKTX = `REBATE*`).
3. Take two materials from the invoices of item 01, and if possible one polyethylene grade and
   one polypropylene grade: SE16 `MARC`, plant 5010 → STEUC (HSN) for each; MM03 Sales Org. Data 1
   → tax classifications.

### 07 – Plants, business places, GSTIN
1. SE16 `T001W`: WERKS = 5010, 5020, 5180, 5181, 5190, 5195, 5199, 5204, 5212, 5213, and
   5101 to 5255. Fields WERKS, NAME1, REGIO, J_1BBRANCH, KUNNR.
2. SE16 `J_1BBRANCH`: BUKRS = 5000, all rows. Fields BRANCH, NAME, GSTIN.
3. From the two lists: is there any business place whose GSTIN is **not** a GAIL GSTIN (a
   consignment stockist's own GSTIN)? List which plants point to it. If all business places
   carry GAIL GSTINs, say so.

### 08 – Document numbering
1. SE16 `TVFK`: FKART = ZP01, ZP06, ZFST, G2, RE. Field NUMKI.
2. SE16 `J_1IG_DOCTYP` (or SM30 view `J_1IG_V_DOCTYP`), if it exists: all rows for 5000.
3. SE16 `J_1IEXCDEFN` is not needed. If GAIL uses official document numbering per business
   place (table `J_1IG_ODN` / `J_1IG_OFNUM`), list the rows for 5000; if these tables do not
   exist, write so.

### 09 – Rebate order and credit note today
1. SE16 `TVAK`: AUART = ZP09. Fields VBTYP, KALVG (document pricing procedure), FKARA
   (order-related billing type), NUMKI.
2. SE16 `TVAKZ`: AUART = ZP09 – list all sales areas (VKORG, VTWEG, SPART) where it is allowed.
3. SE16 `TVKWZ`: VKORG = 5000, VTWEG = 10 and 20 – list of plants allowed per channel.
4. SE16 `TVCPF` (copy control billing): FKARN = G2, AUARV = ZP09 – the rows.

### 10 – CIS approval lines of a group
1. SE16 `YCIS_APPRVL`: PERIOD_FROM = first day of a closed month (ask the consultant which
   month), KVGR2 not blank, maximum 200 hits. Pick one KVGR2 with several rows.
2. List all rows of that group for the month: QAIS_NO, SCHEME_TYPE, KUNNR, KVGR2, LFT_QTY,
   ELIG_QTY, REBATE_VAL, CD_VALUE, TARGET_QTY, ORDER_NO, CN_DOC, WF_STATUS, REMARKS.
3. SE16 `YCIS_APPRVL_GRD` for the same key: all rows (KUNNR, KONDM, LFT_QTY, ELIG_QTY,
   REBATE_VAL).

### 11 – Renunciation to CS
Ask the consultant for the T-code of the "discount renunciation to CS" process. If known:
SE93 → program name; SE38 display of that program → note its name, title, selection screen
fields and the tables it updates (search for `UPDATE`, `MODIFY`, `BAPI_ACC`, `CALL TRANSACTION`).
If the consultant does not know the T-code, write "T-code not known" and skip.

### 12 – Output and print of the credit note
NACE → application V3 → Output types: `ZPCR` – processing routines (program, form routine,
Smart Form) for every medium. Also the output types assigned to billing type ZP01 (output
determination procedure in `TVFK`-KALSM, then V/42 or NACE → Procedures) and the print program /
form of the main invoice output, to see how the IRN and QR code are printed today.

## When finished

Tell the consultant:
- which items were collected completely;
- which could not be collected and why;
- anything that looked unusual.

Then the consultant uploads `GAIL_GST_Phase2_Data.zip` to the project.
