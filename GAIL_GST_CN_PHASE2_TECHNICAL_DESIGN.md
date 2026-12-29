# GAIL – GST Credit Note (Phase 2) – Technical Design (proposal)

Requirement: *Issuance of GST Credit note for the sales under GAIL GSTIN* (approved 07.12.2026).
Status: **proposal, 29.12.2026 – nothing built yet.** Phase 1 (consent screen, plant split, one
rebate order per channel, one credit note per GSTIN) is described in
`GAIL_GST_CN_PHASE1_TECHNICAL_DESIGN.md`.

Phase 2 = the credit note for eligible sales becomes a **GST** credit note (tax, IRN, new print),
while sales under a CS GSTIN keep the commercial (non-GST) credit note.

---

## 1. What the requirement asks (section 2, points 2–3 and notes)

| Case | Sales | Credit note |
|---|---|---|
| 1 | Ex-works (Pata) | GST credit note on GAIL Pata GSTIN |
| 1 | Stock point under **CS GSTIN** (today) | Non-GST commercial credit (as today) |
| 2 i | Stock point under **GAIL GSTIN**, customer in UP | One GST credit note: Pata + UP stock points (Pata GSTIN, additional place of business) |
| 2 ii | Stock point under GAIL GSTIN, other states | GST credit note on Pata GSTIN for ex-works + one GST credit note per local GAIL GSTIN |

Notes of the requirement: (i) interface with the GST portal (IRN); (ii) several stock points with
separate local GSTINs → one GST credit note each; (iii) posting in the customer ledger;
(iv) renunciation to CS as today, the amount transferred to the CS ledger **including GST**.

## 2. What Phase 1 already gives

- Consent per customer (KNA1-KATR10 = X).
- Discount split by supplying plant, in proportion to invoiced quantity less returns.
- One rebate order per distribution channel; all orders of a line linked (YRVA_GST_PLSPLIT-MAIN_VBELN).
- L6 bills all orders; SAP splits by business place → one credit note per GSTIN.
- Not there: no tax on the credit note, no IRN, no distinction GAIL GSTIN / CS GSTIN, old print.

## 3. Proposed solution

### 3.1 Which plant is "GAIL GSTIN" – new SM30 table `YRVA_GST_PLANT`
Every plant has a business place, so the system cannot tell a CS-GSTIN stock point from a
GAIL-GSTIN one. GAIL is moving stock points to its own GSTIN one by one, so the rule needs a date.

| Field | Key | Meaning |
|---|---|---|
| WERKS | ✔ | Plant |
| DATAB | ✔ | Valid from |
| GST_CN |   | X = sale under GAIL GSTIN → GST credit note; blank = CS GSTIN → commercial |

The split reads it with the **invoice date**: sales of a stock point before its change-over stay
commercial, later sales get the GST credit note. Plant not in the table = commercial (safe default).

### 3.2 Two kinds of rebate order
GST and non-GST amounts cannot be on one credit note (different tax, different numbering, IRN
only for one). Proposal:

| Part | Order type | Billing type | Pricing |
|---|---|---|---|
| Non-GST (CS GSTIN plants, customers without consent) | ZP09 (as today) | G2 (as today) | ZPETCR (as today) |
| GST (GAIL GSTIN plants, customer with consent) | **new**, e.g. ZP10 | **new** GST credit note type | **new** procedure = ZPETCR + GST conditions |

Order type / billing type names come from a settings table (`YRVA_GST_SETUP`: one row with
AUART and FKART for the GST part) – no names hard-coded. The program part reuses the Phase 1
mechanism: the split key becomes *channel + GST flag*, each group gets its own order, all linked
by MAIN_VBELN, L6 bills all of them.

### 3.3 Tax
- Tax amounts are calculated by SAP pricing in the new procedure (CGST/SGST/IGST conditions as on
  the ZP01 invoices), from plant region, customer region, HSN and tax classifications.
  **Configuration by GAIL** – the program does not calculate tax.
- **HSN:** the GST credit note must carry the HSN and rate of the goods sold. Today every rebate
  line uses the one material `REBATE(POLYMER)`. If the discounted grades fall under more than one
  HSN (PE / PP), the GST order needs one item per plant **and HSN**, with a rebate material per
  HSN. The split then also collects the HSN of the invoice items. To be confirmed with GAIL tax.
- **Is the approved discount the taxable value or the gross amount?** Decision needed (section 6).
  Taxable value: item ZCMU = share, GST on top, customer ledger credited with share + GST.
  Gross: item ZCMU = share ÷ (1 + rate).

### 3.4 Invoices behind each credit note – new table `YRVA_GST_PLINV`
For the customer's ITC reversal and for GSTR-1 the credit note should name the invoices it
relates to. The split already reads them; Phase 2 stores them: order, item, invoice number, date,
quantity, share of amount. Used by the print (annexure) and available for the e-invoice payload.

### 3.5 L6 posting and IRN
1. Billing creates the GST credit note(s) and the commercial one(s); FI posts as today.
2. The GST credit note goes to GAIL's e-invoice process to get IRN + QR, **the same way a ZP01
   invoice gets it today** (mechanism not known to me yet – section 5).
3. The mail with PDF goes out only when the IRN is there. If the IRN comes later, a new button
   on YRVG004_P ("Send GST credit note") or a job sends the pending ones. Commercial credit notes
   are mailed at once, as today.
4. YCIS_APPRVL line is completed when all credit notes are posted (as today); IRN status per
   credit note is kept in YRVA_GST_PLSPLIT (new fields IRN_STATUS, MAIL_SENT).

### 3.6 Print
New Smart Form for the GST credit note (the commercial one keeps YRV_CREDIT_NOTE): GAIL GSTIN and
address of the business place, customer GSTIN, place of supply, HSN, quantity, taxable value,
CGST / SGST / IGST, total, IRN, acknowledgement number, QR code, scheme and period, consent
reference, annexure of invoices. Layout from GAIL.

### 3.7 Renunciation to CS
Existing process moves the amount from the customer ledger to the CS ledger. It must take the
total of the GST credit note including tax. I need the name of that program to see the change.

### 3.8 Group / MLE lines
Requirement: split "including MLE / Group". The Phase 1 split reads invoices of the customer on
the approval line. For a group line I have to confirm how the value sits on YCIS_APPRVL (one line
per member, or one line for the group) and whose consent counts. To be checked on a real group.

### 3.9 Other screens
YRVG004 (L1), L2, L4, L5: no change. YRVG052 report: add GST amount and credit note type columns
(optional). PSD rebate (YCIS_REB_*): same change later, still parked.

## 4. Who does what

**Configuration – GAIL functional / FI / Basis**
1. New order type and billing type for the GST credit note, copy control, number range
   (per GSTIN if GAIL numbers documents that way).
2. Pricing procedure with GST conditions, condition records, account keys / G/L for GST reversal.
3. HSN and tax classification on the rebate material(s); extension to plants and sales areas.
4. e-invoice: credit note document type mapped for IRN.
5. Output type for the new print.

**Programs – mine**

| Object | Change |
|---|---|
| `YRVA_GST_PLANT`, `YRVA_GST_SETUP`, `YRVA_GST_PLINV` | New tables (first two with SM30) |
| `YRVA_GST_PLSPLIT` | New fields: GST flag, HSN, tax amount, IRN status, mail sent |
| `YRV_GST_PLANT_SPLIT` | Split key + GST flag (+ HSN); invoice list stored; order type by group |
| `YCIS_EXECUTE` (L3) | Order type per group; value check on taxable value |
| `YCIS_DISBURSE` (L6) | Two billing types; IRN wait; deferred mail; value check incl. tax |
| New print program + Smart Form | GST credit note |
| Renunciation program | Amount including GST |
| `YCIS_REBATE_REPORT` | GST columns (optional) |

## 5. What I need from the system (screenshots / exports, QAR or PDR)

1. One ZP01 invoice of a PC customer: VF03 item conditions (all GST conditions with rates),
   header tax data, and the pricing procedure name; V/08 of that procedure.
2. How that invoice got its IRN: table J_1IG_INVREFNUM row for it, and which transaction / program
   / job GAIL uses for e-invoice (standard eDocument cockpit, or a custom / GSP program – name).
3. An existing GST credit note in GAIL SD, if any (any business line): billing type, VF03
   conditions, IRN row, print.
4. Material REBATE(POLYMER): MM03 Sales Org 1 (tax classification), Foreign Trade (HSN / control
   code), and the HSN of typical PE and PP grades (two or three materials).
5. T001W / J_1BBRANCH for plants 5010, one GAIL-owned warehouse, one CS stock point: business
   place, GSTIN of the business place, and whether any CS stock point is already on GAIL GSTIN.
6. Number ranges / official document numbering used for ZP01 and G2 (per business place or not).
7. The renunciation-to-CS program: T-code and program name.
8. YCIS_APPRVL rows of one group (MLE) for a closed month: all lines of the group.
9. GAIL's layout for the GST credit note print.

## 6. Decisions needed from GAIL

1. Approved discount = taxable value (GST added on top) or gross (GST inside)?
2. New order type + billing type for the GST credit note (my proposal), or the existing ZP09 / G2?
3. Stock points on GAIL GSTIN: list and dates (content of YRVA_GST_PLANT); none yet = only Pata
   sales get the GST credit note at go-live.
4. One HSN for all discounted grades, or several?
5. Should the mail wait for the IRN (my proposal)?
6. Returns: a return in the period reduces the plant's share (Phase 1 rule) – same for GST?
7. Does the credit note need the invoice list printed (annexure) or only stored?
8. Time limit: GST credit notes for a financial year can be issued only up to 30 November of the
   next year (GST rule) – should the program block older periods?

## 7. Order of work

1. Inputs of section 5 and decisions of section 6.
2. GAIL configuration (section 4) in the development system – I can only test against it.
3. Tables and split change; L3; L6 without IRN; test of tax and posting.
4. IRN step and deferred mail; print; renunciation; report.
5. PSD rebate.
