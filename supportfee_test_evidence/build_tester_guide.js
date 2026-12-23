// Builds CCBJI_SupportFee_Tester_Guide.docx
const fs = require('fs');
const {
  Document, Packer, Paragraph, TextRun, Table, TableRow, TableCell, WidthType, ShadingType,
  HeadingLevel, AlignmentType, PageOrientation, LevelFormat, Header, Footer, PageNumber,
  PageBreak, BorderStyle,
} = require('docx');

const OUT = process.argv[2];
const FONT = { ascii: 'Arial', hAnsi: 'Arial', cs: 'Arial', eastAsia: 'Yu Gothic' };
const PORTRAIT_W = 11906 - 2 * 1080;   // A4, 0.75" margins
const LANDSCAPE_W = 16838 - 2 * 1080;
const HEAD_FILL = 'D9E2F3';
const NOTE_FILL = 'FFF4E5';

const r = (text, o = {}) => new TextRun({ text, font: FONT, ...o });
function runs(text) {
  // **bold** and `code` inline markup
  const out = [];
  const re = /(\*\*[^*]+\*\*|\*[^*\s][^*]*\*|`[^`]+`)/g;
  let last = 0, m;
  while ((m = re.exec(text))) {
    if (m.index > last) out.push(r(text.slice(last, m.index)));
    const t = m[0];
    if (t.startsWith('**')) out.push(r(t.slice(2, -2), { bold: true }));
    else if (t.startsWith('*')) out.push(r(t.slice(1, -1), { italics: true }));
    else out.push(new TextRun({ text: t.slice(1, -1), font: { ascii: 'Consolas', hAnsi: 'Consolas', eastAsia: 'Yu Gothic' }, size: 19 }));
    last = m.index + t.length;
  }
  if (last < text.length) out.push(r(text.slice(last)));
  return out;
}
const P = (text, o = {}) => new Paragraph({ children: runs(text), spacing: { after: 100 }, ...o });
const H1 = (t) => new Paragraph({ heading: HeadingLevel.HEADING_1, children: [r(t)] });
const H2 = (t) => new Paragraph({ heading: HeadingLevel.HEADING_2, children: [r(t)] });
const H3 = (t) => new Paragraph({ heading: HeadingLevel.HEADING_3, children: [r(t)] });
const B = (t, level = 0) => new Paragraph({ children: runs(t), numbering: { reference: 'bullets', level }, spacing: { after: 60 } });
const N = (t, ref = 'steps') => new Paragraph({ children: runs(t), numbering: { reference: ref, level: 0 }, spacing: { after: 60 } });

function cell(text, width, o = {}) {
  const paras = String(text).split('\n').map((line) => new Paragraph({ children: runs(line), spacing: { after: 40 } }));
  return new TableCell({
    width: { size: width, type: WidthType.DXA },
    margins: { top: 60, bottom: 60, left: 100, right: 100 },
    shading: o.fill ? { type: ShadingType.CLEAR, color: 'auto', fill: o.fill } : undefined,
    children: paras.map((p) => o.bold ? new Paragraph({ children: [r(String(p.root ? '' : ''))] }) && p : p),
  });
}
function table(headers, rows, ratios, total = PORTRAIT_W) {
  const sum = ratios.reduce((a, b) => a + b, 0);
  const widths = ratios.map((x) => Math.floor((x / sum) * total));
  widths[widths.length - 1] += total - widths.reduce((a, b) => a + b, 0);
  const head = new TableRow({
    tableHeader: true,
    children: headers.map((h, i) => new TableCell({
      width: { size: widths[i], type: WidthType.DXA },
      margins: { top: 60, bottom: 60, left: 100, right: 100 },
      shading: { type: ShadingType.CLEAR, color: 'auto', fill: HEAD_FILL },
      children: [new Paragraph({ children: [r(h, { bold: true })], spacing: { after: 40 } })],
    })),
  });
  const body = rows.map((row) => new TableRow({ cantSplit: true, children: row.map((c, i) => cell(c, widths[i])) }));
  return new Table({ width: { size: total, type: WidthType.DXA }, columnWidths: widths, rows: [head, ...body] });
}
function note(text, total = PORTRAIT_W) {
  return new Table({
    width: { size: total, type: WidthType.DXA }, columnWidths: [total],
    rows: [new TableRow({ children: [new TableCell({
      width: { size: total, type: WidthType.DXA },
      margins: { top: 100, bottom: 100, left: 160, right: 160 },
      shading: { type: ShadingType.CLEAR, color: 'auto', fill: NOTE_FILL },
      children: String(text).split('\n').map((l) => new Paragraph({ children: runs(l), spacing: { after: 40 } })),
    })] })],
  });
}
const gap = () => new Paragraph({ children: [], spacing: { after: 60 } });

// ---------------------------------------------------------------- content
const cover = [
  new Paragraph({ spacing: { before: 2400, after: 200 }, children: [r('Accounts PL Support Fee', { size: 48, bold: true, color: '1F3864' })] }),
  new Paragraph({ spacing: { after: 600 }, children: [r('Tester Guide: tables, settings, running and testing the report (S/4HANA)', { size: 28, color: '2F5496' })] }),
  table(['Item', 'Detail'], [
    ['Customer', 'CCBJI (Coca-Cola Bottlers Japan), company code 7827'],
    ['RICEF ID', 'GAP-1000002273'],
    ['Program / transaction', '`/CCBJI/RUFIGLR_SUPPFEE_REP` / `/CCBJI/SUPPFEE_REP`'],
    ['Package', '`/CCBJI/SUPPFEE`'],
    ['Replaces', 'BW report `ZBW_RUFIGLR_REPORTING_SUPP` (reporting part)'],
    ['Scope', 'Lift phase: reporting only (Summary, Detail, Monthly report, JC audit report). Posting is a later phase.'],
    ['Test system', 'Q4R client 100 (tested 22–23.12.2026)'],
    ['Version / date', '1.0 / 23.12.2026'],
    ['Prepared by', 'Diligent Consulting'],
  ], [1, 3]),
  new Paragraph({ children: [new PageBreak()] }),
  new Paragraph({ children: [r('Contents', { bold: true, size: 28 })], spacing: { after: 120 } }),
  ...['1. Purpose of this guide', '2. How the report works (overview)', '3. Tables used and why',
       '4. What to maintain before testing', '5. How to run the program', '6. How the support fee is calculated',
       '7. How to test (test cases, reference values, known differences)', '8. Troubleshooting', '9. Related documents']
     .map((t) => new Paragraph({ children: [r(t, { size: 22 })], spacing: { after: 100 } })),
];

const s1 = [
  H1('1. Purpose of this guide'),
  P('This guide is for the person who sets up and tests the Support Fee report. It explains:'),
  B('which tables the report reads, and why;'),
  B('what must be maintained before a test, and where;'),
  B('how to run the report and read its output;'),
  B('how the support fee is calculated;'),
  B('how to test it, with test cases and reference values from the Q4R tests.'),
  P('The report calculates the Accounts PL support fee for one company code and one posting period directly from the S/4HANA universal journal (ACDOCA). It gives the same four lists as the BW report: **Summary**, **Detail**, **Monthly report** and **JC audit report**. The calculation runs inside the HANA database; only the result is sent to the screen.'),
  note('**Not in this phase:** simulation, FI posting (document type YE), posting log and storing the COPA result in a table. These follow in a later posting phase.'),
];

const s2 = [
  H1('2. How the report works (overview)'),
  N('**Read the journal.** All lines of ledger 0L for the company code, year and period, for the document types in TVARVC `/CCBJI/RTR_DOC_TYPE` and the G/L accounts in the mapping table `/CCBJI/T_MAP_GL`.', 'flow'),
  N('**Link GH documents.** A GH document moves a cost from a cost center to COPA. Its lines are reported under the original document (from `BKPF-XREF2_HD`), so a moved cost is not counted twice.', 'flow'),
  N('**Decide the flow.** A line with a profitability segment goes to the **COPA** flow if its account is assigned to COPA in `/CCBJI/T_DOC_TYP`; otherwise to the **FI** flow if the account is assigned to FI. Lines with neither are not selected and appear in the run log.', 'flow'),
  N('**Derive the characteristics** (COPA flow): RPP channel, RPP category, bottler account and profit center, from the line, the customer (KNA1), the material (MARA) or the costing-based segment (CE4JP00).', 'flow'),
  N('**Find the rate** in `/CCBJI/T_SUP_FEE` (newest upload period up to the run period) with a fixed lookup order, and calculate the fee per detail row: cost × rate ÷ 100, rounded to whole yen.', 'flow'),
  N('**Show the list** chosen on the selection screen, with texts, and the run log if it has entries.', 'flow'),
];

const s3 = [
  H1('3. Tables used and why'),
  H2('3.1 Settings and master data the result depends on'),
  P('These tables decide **which** lines are read and **which rate** is used. If they are wrong or empty, the result is wrong or empty.'),
  table(['Table / setting', 'Owner', 'What the report uses it for'], [
    ['TVARVC `/CCBJI/RTR_DOC_TYPE`', 'CCBJI (new)', 'Document types that are read. **Mandatory**: without it the report stops (message 004). Also the F4 help on *Document type*.'],
    ['TVARVC `/CCBJI/RTR_CC_BLART`', 'CCBJI (new, optional)', 'Document types for which profit center = cost center of the line in the COPA flow (GA GB GC GD GP GR GS GH). If missing, this default list is used (message 014).'],
    ['`/CCBJI/T_MAP_GL`', 'CCBJI (existing)', 'Scope of accounts: only accounts in this table are read. Per account and source (FI / COPA): debit account, credit account (*Support G/L*), value field, tax code.'],
    ['`/CCBJI/T_DOC_TYP`', 'CCBJI (existing)', 'Assigns an account (HKONT) to the COPA flow and/or the FI flow. A row with document type (BLART) filled assigns the flow by document type instead.'],
    ['`/CCBJI/T_SUP_FEE`', 'CCBJI (existing)', 'Support fee rates (%), by source, account, RPP category, cost-center key (= profit center), bottler account, channel and upload period (PERIO). The newest PERIO up to the run period is used for all accounts.'],
    ['`/CCBJI/T_CCJCACC`', 'CCBJI (existing)', 'Account group and CCJC account (with texts) per expense account; shown in the Monthly and JC audit reports.'],
    ['KNA1 field `/CCEJ/KNA1_FIXED_VALUE1`', 'MDM', 'RPP channel of the ship-to customer (first choice for the channel).'],
    ['MARA field `/CCEJ/MARA_FIXED_VAL01`', 'MDM', 'RPP category of the material (first choice for the category).'],
    ['`/CCEJ/TRPPCATE`', 'MDM', 'RPP category names.'],
    ['`/CCEJ/TZKTSD0023`', 'MDM', 'Bottler account names.'],
    ['Domain `/CCEJ/MDM_RPPCHNL`', 'MDM', 'RPP channel names (fixed values).'],
  ], [2.2, 1.2, 4.6]),
  gap(),
  H2('3.2 Transaction data (read only, nothing to maintain)'),
  table(['Table', 'What the report uses it for'], [
    ['ACDOCA', 'Journal lines of the period (ledger 0L): document, account, amount, cost center, profit center, profitability segment and its characteristics (WW fields), customer, material, item text.'],
    ['BKPF', 'For GH documents only: the original document in *Reference key 2* (XREF2_HD), its type and year.'],
    ['CE4JP00', 'Characteristics of costing-based profitability segments (lines with object type AO), such as RW billing lines.'],
  ], [1.4, 6.6]),
  gap(),
  H2('3.3 Standard settings and texts'),
  table(['Table', 'What the report uses it for'], [
    ['T001', 'Company code check, currency, chart of accounts.'],
    ['TKA02', 'Controlling area (for profit center texts).'],
    ['TCURX', 'Currency decimals (JPY has none; amounts are shown in whole yen).'],
    ['T003 / T003T', 'Document types and their texts (F4 help).'],
    ['SKAT, CEPCT, DD07T', 'Texts of G/L accounts, profit centers and channels, in the logon language.'],
  ], [1.4, 6.6]),
];

const s4 = [
  H1('4. What to maintain before testing'),
  P('Check every point before the first run in a client. Use SE16N (display) to check tables, and STVARV for the TVARVC entries.'),
  table(['#', 'What', 'How / transaction', 'Check'], [
    ['1', 'TVARVC `/CCBJI/RTR_DOC_TYPE`: selection option, sign I, option EQ, 34 values:\nFS GA GB GC GD GP GR GS AB DR SA SB KR UQ 7M FZ RP KA WE SK WA WL RW RV RE FX 7K 7L BA RJ Z9 GH SC SD', 'STVARV → *Selection options* → create, enter the values with *Multiple selection*. Customizing transport.', 'F4 on *Document type* in the report shows the 34 types. KG is excluded on purpose; GG only if CCBJI confirms.'],
    ['2', 'TVARVC `/CCBJI/RTR_CC_BLART` (optional): GA GB GC GD GP GR GS GH', 'STVARV, as above.', 'Without it the report uses this list and shows message 014.'],
    ['3', '`/CCBJI/T_MAP_GL` has a row for every account in scope, per source (FI / COPA)', 'Existing CCBJI maintenance; display with SE16N.', 'An account without a row is not read. Entering it as *G/L Account* on the screen gives message 005.'],
    ['4', '`/CCBJI/T_DOC_TYP` assigns each account to COPA and/or FI', 'Existing CCBJI maintenance; SE16N.', 'Lines that are neither FI-assigned nor carry a segment appear in the run log as NOSRC.'],
    ['5', '`/CCBJI/T_SUP_FEE` has rates for an upload period up to the test period', 'Existing CCBJI rate upload; SE16N with PERIO.', 'In Q4R the newest period is 2023002 (February 2023): every 2025 and 2026 run uses these rates.'],
    ['6', 'Authorization `F_BKPF_BUK`, activity 03 (display), for company code 7827', 'Role of the test user (PFCG / SU53 if refused).', 'Without it the report stops with message 003.'],
    ['7', 'Data in the test period', 'SE16N on ACDOCA (ledger 0L, 7827, year, period) or a quick Summary run.', 'Q4R 2026/012 is small (about 15 rows); 2025/012 is large (886,568 detail rows).'],
  ], [0.35, 2.8, 2.3, 2.6]),
  gap(),
  note('The report itself writes nothing. It only reads. No transport of data, no number ranges and no background job are needed for reporting.'),
];

const s5 = [
  H1('5. How to run the program'),
  H2('5.1 Start'),
  P('Transaction `/CCBJI/SUPPFEE_REP` (or SE38 → `/CCBJI/RUFIGLR_SUPPFEE_REP` → Execute). The screens, headings and messages are in English or Japanese, depending on the logon language.'),
  H2('5.2 Selection screen'),
  table(['Field (English)', 'Japanese', 'Required', 'Meaning'], [
    ['Fiscal Year', '会計年度', 'Yes', 'Year of the journal lines.'],
    ['Posting Period', '転記期間', 'Yes', '001–012.'],
    ['Company Code', '会社コード', 'Yes', '7827.'],
    ['Document Type', '伝票タイプ', 'No', 'Limit to some document types (single values). F4 shows the TVARVC list. GH lines count under the type of their original document.'],
    ['G/L Account', 'G/L勘定', 'No', 'Expense accounts. Must exist in `/CCBJI/T_MAP_GL`.'],
    ['Cost Center', '原価センタ', 'No', 'Cost center of the journal line.'],
    ['RPP Channel', 'RPPチャネル', 'No', 'Derived channel. A value without master data (e.g. 999) gives a notice; the filter still works.'],
    ['RPP Category', 'RPPカテゴリ', 'No', 'Derived RPP category (notice as for the channel).'],
    ['Bottler Account Code', 'ボトラーアカウントコード', 'No', 'Bottler account (WW214) (notice as for the channel).'],
    ['Summary / Detail / Monthly report / JC audit report', 'サマリ / 明細 / 月次レポート / JC監査レポート', 'One', 'The list to show (section 5.3).'],
    ['Show run log', '実行ログを表示', 'No (default on)', 'Shows the run log popup when it has entries.'],
  ], [1.9, 1.9, 1.2, 3.0]),
  gap(),
  H2('5.3 The four lists'),
  table(['List', 'One row per', 'Use'], [
    ['Summary (default)', 'Document type, flow (FI / COPA), account, RPP category, channel, rule, rate, credit account', 'Overview of the month; compare with the BW Summary.'],
    ['Detail', 'Document and detail key (account, profit center, cost center, characteristics, item text)', 'All rows (no limit). Click the FI document number to open FB03. A large month can have about 900,000 rows; run it in background (F9) if the dialog is too slow.'],
    ['Monthly report', 'Account, RPP category, bottler account, channel, rule, rate, credit account, account group, CCJC account', 'Monthly view as in BW.'],
    ['JC audit report', 'Document type, document, item text, account, RPP category, channel, rule, rate, credit account', 'Audit view as in BW; FB03 from the document number.'],
  ], [1.6, 3.4, 3.0]),
  gap(),
  P('**Signs:** as in BW, a positive cost gives a **negative** support fee in the lists (for example cost 10,910 → support fee −3,004). Summary, Monthly and JC audit add FI and COPA cost into one *Cost* column; Detail shows *Cost* (FI) and *COPA cost* separately, with *Support fee* and *COPA support fee*.'),
  H2('5.4 Run log'),
  table(['Type', 'Meaning', 'Action'], [
    ['GH', 'GH document without a valid original document (empty or wrong *Reference key 2*).', 'Check the GH document; it is reported under its own number.'],
    ['NOSRC', 'Lines on a mapped account that is not FI-assigned and has no profitability segment: not selected.', 'Check `/CCBJI/T_DOC_TYP` for the account.'],
    ['NOMAP', 'Lines whose account and flow have no row in `/CCBJI/T_MAP_GL`: not selected.', 'Check the mapping table.'],
    ['MAP', 'Several mapping rows for one account and source; the first is used.', 'Clean up the mapping table.'],
    ['SEG', 'Costing-based segment with differing CE4JP00 rows; the active row is used.', 'Information only.'],
  ], [0.9, 4.4, 2.7]),
  gap(),
  H2('5.5 Messages'),
  table(['No.', 'Text', 'Type'], [
    ['001', 'Invalid period', 'Error'],
    ['002', 'Company code &1 does not exist', 'Error'],
    ['003', 'No authorization for company code &1', 'Error'],
    ['004', 'TVARVC variable &1 is not maintained', 'Error'],
    ['005', 'G/L account &1 is not in the support fee mapping table', 'Error'],
    ['006', 'No data found for the selection', 'Information'],
    ['013', 'Run log has &1 entries (see run log list)', 'Information (run log unticked)'],
    ['014', 'TVARVC &1 not maintained - default document types used', 'Information'],
    ['016', 'Run log has no entries', 'Information'],
    ['017 / 018 / 019', 'RPP channel / RPP category / bottler account code &1 has no master data entry - filter is still applied', 'Notice (run continues)'],
    ['008, 012', 'ALV or database procedure error', 'Error (technical; send to the developer)'],
  ], [1.1, 5.0, 1.9]),
];

const s6 = [
  H1('6. How the support fee is calculated'),
  H2('6.1 Rate lookup'),
  P('Rates come from `/CCBJI/T_SUP_FEE`, upload period = the newest PERIO up to the run period (one period for all accounts, as in BW). For each detail row the steps below are tried in order; **the first step that finds a rate row wins**. A rate of 0 % stops the search; negative rates are used as they are; a row without any rate keeps fee 0.'),
  table(['Flow', 'Step', 'Rate row key (other key fields blank)', 'Rule shown'], [
    ['COPA', '1', 'Source COPA + account + RPP category', 'RPP Category-GL'],
    ['COPA', '2', 'Source COPA + account + cost-center key = profit center', 'COPA-GL-CC'],
    ['COPA', '3', 'Source COPA + account + bottler account + channel', 'BAC & Channel'],
    ['COPA', '4', 'Account + channel (any source, COPA first)', 'Channel'],
    ['COPA', '5', 'Source COPA + account', 'COPA-GL'],
    ['FI', '1', 'Source FI + account + cost-center key = profit center', 'FI-GL-CC'],
    ['FI', '2', 'Source FI + account', 'FI-GL'],
  ], [0.8, 0.6, 4.4, 2.2]),
  gap(),
  H2('6.2 Fee'),
  B('Fee per detail row = cost × rate ÷ 100, rounded to whole yen, half away from zero. Totals are sums of the rounded row fees (as BW).'),
  B('Example from Q4R: cost 10,910 × 27.53 % = 3,003.52 → 3,004, shown as −3,004.'),
  B('Because each row is rounded, a Summary row that combines several detail rows can differ by 1 yen from rounding the Summary amount directly.'),
  H2('6.3 Characteristics (COPA flow)'),
  table(['Value', 'Rule'], [
    ['RPP channel', 'Channel of the ship-to customer (KNA1 `/CCEJ/KNA1_FIXED_VALUE1`) if filled, otherwise the channel of the line or segment (WW220).'],
    ['RPP category', 'Category of the material (MARA `/CCEJ/MARA_FIXED_VAL01`) if a material exists, otherwise WW223.'],
    ['Bottler account', 'WW214 of the line or segment.'],
    ['Profit center', 'For the document types of `/CCBJI/RTR_CC_BLART`: the cost center of the line; otherwise the profit center of the line (or of the segment).'],
    ['Segment (AO lines)', 'Characteristics come from CE4JP00: the active row, otherwise the highest sub-number.'],
  ], [1.6, 6.4]),
];

const TC = [
  ['TC-01', 'Start and screen', 'Start `/CCBJI/SUPPFEE_REP`. Check fields and F4 on Document type.', 'Selection screen as in 5.2; F4 lists the 34 TVARVC types.', ''],
  ['TC-02', 'Summary of a period', 'Run Summary for the test period.', 'List appears. For 3–5 rows: support fee = −(cost × % ÷ 100), rounded.', ''],
  ['TC-03', 'Same total in all lists', 'Run Detail, Monthly and JC audit for the same period.', 'Support fee total equal in all four lists (Detail: Support fee + COPA support fee).', ''],
  ['TC-04', 'Rate rules', 'In Detail, filter *Calculation rules* on each rule; take one row; read `/CCBJI/T_SUP_FEE` (SE16N: newest PERIO ≤ period, RACCT = account).', 'The rule shown is the first step of 6.1 that has a rate row; % = INCIDENCE_PER; fee as in 6.2.', ''],
  ['TC-05', 'Characteristics', 'For one COPA row: read the ACDOCA line (SE16N), KNA1 of the ship-to and MARA of the material.', 'Channel, category, bottler account and profit center follow 6.3.', ''],
  ['TC-06', 'GH documents', 'Pick a GH document of the period (BKPF, type GH) and its original (XREF2_HD). Run Detail for the original document type.', 'The moved amount is in COPA under the original document; the FI line of the original is reduced by the same amount (no double count).', ''],
  ['TC-07', 'Reversal', 'Pick a reversed document; run Detail for the reversal period.', 'The reversal reduces the support fee in its own period.', ''],
  ['TC-08', 'Filters', 'Run Summary with G/L account, cost center, RPP channel, RPP category and (Monthly) bottler account, one at a time.', 'Only matching rows; totals equal the matching rows of the unfiltered run; rates unchanged.', ''],
  ['TC-09', 'Run log', 'Run a large period with *Show run log* on, then off.', 'On: popup with entries (or message 016 if none). Off: message 013 with the number of entries.', ''],
  ['TC-10', 'Messages', 'Period 13; company code 9999; G/L account not in the mapping table; channel ZZZ.', 'Errors 001, 002, 005; notice 017 and then message 006.', ''],
  ['TC-11', 'FB03 and Excel', 'In Detail or JC audit, click a document number; export a list to Excel.', 'FB03 opens the document; the export contains all rows.', ''],
  ['TC-12', 'Japanese', 'Log on in JA and run Summary.', 'Screen, headings and messages in Japanese; rule values stay FI-GL, COPA-GL, …', ''],
  ['TC-13', 'Large month', 'Run Detail for a full large month (e.g. 2025/012).', 'All rows appear without a dump; note the time (Q4R: about 1 minute).', ''],
  ['TC-14', 'Authorization', 'Run with a user without `F_BKPF_BUK` display for 7827.', 'Message 003; no list.', ''],
  ['TC-15', 'BW comparison', 'Run Summary for a period that also has a BW result; compare per account.', 'Totals per account equal BW, apart from the known differences in 7.4.', ''],
];

const s7 = [
  H1('7. How to test'),
  H2('7.1 Preparation'),
  B('Complete the checklist of section 4.'),
  B('Choose the test periods: a small period to check rows by hand, and a large period for volume. Kundan proposed **January 2026** for the first test in Q4R; the comparison with BW is planned in R4R.'),
  B('Have the BW report output of the same period ready for test case TC-15.'),
  B('Note: Summary of a large period takes about 25 seconds; full Detail about 1 minute.'),
  H2('7.2 Test cases'),
  P('Fill in *Result* (Passed / Failed) and keep screenshots as evidence.'),
];

const s7b = [
  H2('7.3 Reference values from the Q4R tests'),
  P('Use these to check that a run in Q4R gives the same result (as long as nothing new was posted in the period).'),
  table(['Period / list', 'Rows', 'Cost', 'Support fee'], [
    ['2026/012 Summary (after the postings of 23.12.2026)', '7', '—', '−25,358'],
    ['2025/012 Summary, total', '1,436', '8,694,668,399', '−2,557,014,663'],
    ['2025/012, COPA flow', '855', '4,568,022,838', '−1,239,511,361'],
    ['2025/012, FI flow', '581', '4,126,645,561', '−1,317,503,302'],
    ['2025/012 Detail', '886,568', '8,694,668,399', '−2,557,014,663'],
    ['2025/012 Monthly report', '35,209', '8,694,668,399', '−2,557,014,663'],
  ], [3.4, 1.0, 1.8, 1.8]),
  gap(),
  P('2025/012 by calculation rule:'),
  table(['Rule', 'Rows', 'Cost', 'Support fee'], [
    ['BAC & Channel', '187', '392,626,451', '−56,349,747'],
    ['COPA-GL', '310', '428,364,597', '−128,565,275'],
    ['COPA-GL-CC', '15', '5,396,541', '−2,698,274'],
    ['Channel', '254', '3,737,589,441', '−1,049,875,089'],
    ['FI-GL', '501', '3,923,028,025', '−1,215,694,502'],
    ['FI-GL-CC', '80', '203,617,536', '−101,808,800'],
    ['RPP Category-GL', '89', '4,045,808', '−2,022,976'],
  ], [2.6, 1.0, 2.2, 2.2]),
  gap(),
  P('One verified Detail row per rule (2025/012, rate period 2023002):'),
  table(['Rule', 'Type', 'Document', 'Account', 'Cost', '%', 'Fee'], [
    ['FI-GL', '7M', '0136935509', '0893201206', '76,000', '27.53', '−20,923'],
    ['FI-GL-CC', 'AB', '0203647002', '0893205200', '−31,397', '50.00', '15,699'],
    ['COPA-GL', 'AB', '0203647363', '0894252205', '58,126,987', '50.00', '−29,063,494'],
    ['COPA-GL-CC', 'BA', '0134052758', '0405801016', '−560,979', '50.00', '280,490'],
    ['RPP Category-GL', 'BA', '0136937516', '0405801301', '507', '50.00', '−254'],
    ['BAC & Channel', 'BA', '0134054394', '0405801016', '−1,296,296', '−162.75', '−2,109,722'],
    ['Channel', 'BA', '0133778498', '0405801016', '−691,084', '28.56', '197,374'],
  ], [1.6, 0.6, 1.3, 1.3, 1.3, 1.0, 1.4]),
  gap(),
  H2('7.4 Known differences to BW (not defects)'),
  B('**Rounding** is per detail row; a Summary row can differ by ±1 yen per combined row.'),
  B('**BW view join:** the BW program could count some FI lines more than once (row multiplication in its views); S/4 counts each journal line once (TSD O-33).'),
  B('**Value fields outside the BW COPA sum** are COPA cost in S/4 (accepted by CCBJI).'),
  B('**Periods before account-based COPA** (2025 and earlier) lack some characteristics on the journal lines.'),
  H2('7.5 Points for the business (from the Q4R tests)'),
  B('The newest rates are from 2023/002; some rates are negative (e.g. −162.75 % for channel 400), which turns the sign of the fee (TSD O-41).'),
  B('Channel 999 has no name; 33 RPP categories have no name; document type GH has no Japanese text (TSD O-42).'),
  B('Account 0405904030 has only an FI row in the settings, so GH moves to COPA stay in FI (TSD O-37).'),
  B('Lines on accounts 0830101000, 0885101206, 0885101271 and 0885101272 are not selected in 2025/012 (run log NOSRC) (TSD O-38).'),
];

const s8 = [
  H1('8. Troubleshooting'),
  table(['Symptom', 'Likely cause', 'What to do'], [
    ['Message 004 at start', 'TVARVC `/CCBJI/RTR_DOC_TYPE` missing', 'Maintain it (section 4, point 1).'],
    ['Message 006, no list', 'No lines for the selection, or all filtered out', 'Check period, filters and that the accounts are in `/CCBJI/T_MAP_GL`.'],
    ['An account is missing in the list', 'Account not in `/CCBJI/T_MAP_GL`, not assigned in `/CCBJI/T_DOC_TYP`, or its document type not in TVARVC', 'Check the run log (NOSRC / NOMAP) and the three settings.'],
    ['Rate 0 / fee 0 on a row', 'No rate row for the account in the rate period', 'Check `/CCBJI/T_SUP_FEE` for the newest PERIO up to the run period.'],
    ['Name columns empty', 'Text missing in master data (e.g. channel 999, some RPP categories)', 'Maintain the master data texts.'],
    ['Detail of a large month is slow or stops', 'About 900,000 rows in one dialog session', 'Use filters, or run in background (F9), or ask Basis about the dialog memory limit.'],
    ['Message 008 or 012', 'Technical error in the list or the database procedure', 'Take a screenshot (and ST22 if there is a dump) and send it to the developer.'],
  ], [2.2, 2.9, 2.9]),
];

const s9 = [
  H1('9. Related documents'),
  B('`TSD_CCBJI_SupportFee_S4HANA.md`: technical design (logic, decisions, open items).'),
  B('`SUPPORTFEE_abapGit_IMPORT_GUIDE.md`: installation with abapGit and TVARVC entries.'),
  B('`SUPPORTFEE_JAPANESE_TEXTS.md`: English and Japanese texts.'),
  B('`supportfee_test_evidence/`: Q4R test instructions and results (V2–V7).'),
];

// ---------------------------------------------------------------- document
const headerFooter = {
  headers: { default: new Header({ children: [new Paragraph({ alignment: AlignmentType.RIGHT, children: [r('Accounts PL Support Fee – Tester Guide', { size: 16, color: '808080' })] })] }) },
  footers: { default: new Footer({ children: [new Paragraph({ alignment: AlignmentType.CENTER, children: [r('Page ', { size: 16, color: '808080' }), new TextRun({ children: [PageNumber.CURRENT], size: 16, color: '808080', font: FONT })] })] }) },
};
const portrait = { page: { size: { width: 11906, height: 16838 }, margin: { top: 1080, bottom: 1080, left: 1080, right: 1080 } } };
const landscape = { page: { size: { width: 11906, height: 16838, orientation: PageOrientation.LANDSCAPE }, margin: { top: 1080, bottom: 1080, left: 1080, right: 1080 } } };

const doc = new Document({
  creator: 'Diligent Consulting',
  title: 'Accounts PL Support Fee – Tester Guide',
  features: { updateFields: true },
  styles: {
    default: { document: { run: { font: FONT, size: 21 } } },
    paragraphStyles: [
      { id: 'Heading1', name: 'Heading 1', basedOn: 'Normal', next: 'Normal', quickFormat: true,
        run: { font: FONT, size: 30, bold: true, color: '1F3864' }, paragraph: { spacing: { before: 320, after: 140 }, keepNext: true, outlineLevel: 0 } },
      { id: 'Heading2', name: 'Heading 2', basedOn: 'Normal', next: 'Normal', quickFormat: true,
        run: { font: FONT, size: 25, bold: true, color: '2F5496' }, paragraph: { spacing: { before: 240, after: 100 }, keepNext: true, outlineLevel: 1 } },
      { id: 'Heading3', name: 'Heading 3', basedOn: 'Normal', next: 'Normal', quickFormat: true,
        run: { font: FONT, size: 22, bold: true }, paragraph: { spacing: { before: 160, after: 80 }, keepNext: true, outlineLevel: 2 } },
    ],
  },
  numbering: {
    config: [
      { reference: 'bullets', levels: [{ level: 0, format: LevelFormat.BULLET, text: '•', alignment: AlignmentType.LEFT, style: { paragraph: { indent: { left: 540, hanging: 270 } } } },
                                       { level: 1, format: LevelFormat.BULLET, text: '–', alignment: AlignmentType.LEFT, style: { paragraph: { indent: { left: 1000, hanging: 270 } } } }] },
      { reference: 'flow', levels: [{ level: 0, format: LevelFormat.DECIMAL, text: '%1.', alignment: AlignmentType.LEFT, style: { paragraph: { indent: { left: 540, hanging: 360 } } } }] },
      { reference: 'steps', levels: [{ level: 0, format: LevelFormat.DECIMAL, text: '%1.', alignment: AlignmentType.LEFT, style: { paragraph: { indent: { left: 540, hanging: 360 } } } }] },
    ],
  },
  sections: [
    { properties: portrait, ...headerFooter, children: [...cover, ...s1, ...s2, ...s3, ...s4, ...s5, ...s6] },
    { properties: landscape, ...headerFooter, children: [...s7,
        table(['ID', 'Area', 'Steps', 'Expected result', 'Result / remarks'], TC, [0.7, 1.4, 4.0, 4.0, 1.9], LANDSCAPE_W)] },
    { properties: portrait, ...headerFooter, children: [...s7b, ...s8, ...s9] },
  ],
});

Packer.toBuffer(doc).then((buf) => { fs.writeFileSync(OUT, buf); console.log('written', OUT); });
