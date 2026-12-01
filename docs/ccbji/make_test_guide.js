const fs = require('fs');
const {
  Document, Packer, Paragraph, TextRun, Table, TableRow, TableCell, WidthType, ShadingType,
  HeadingLevel, AlignmentType, LevelFormat, BorderStyle, Footer, PageNumber, TableOfContents, PageBreak,
} = require('docx');

const FONT = 'Arial';
const W = 9638; // A4 text width with 2 cm margins (DXA)
const ACCENT = '1F4E79';
const HEAD_BG = 'D9E2F3';
const NOTE_BG = 'FFF4CE';
const OK_BG = 'E2EFDA';

const t = (text, o = {}) => new TextRun({ text, font: FONT, size: 21, ...o });
const b = (text, o = {}) => t(text, { bold: true, ...o });
const code = (text) => new TextRun({ text, font: 'Consolas', size: 19, color: '1F3864' });

function runs(spec) {
  // spec: string or array of string | [text, 'b'|'c'|'i']
  if (typeof spec === 'string') return [t(spec)];
  return spec.map((s) => {
    if (typeof s === 'string') return t(s);
    const [x, k] = s;
    if (k === 'b') return b(x);
    if (k === 'c') return code(x);
    if (k === 'i') return t(x, { italics: true });
    return t(x);
  });
}
const P = (spec, o = {}) => new Paragraph({ children: runs(spec), spacing: { after: 120, line: 276 }, ...o });
const H1 = (x) => new Paragraph({ heading: HeadingLevel.HEADING_1, children: [new TextRun({ text: x })] });
const H2 = (x) => new Paragraph({ heading: HeadingLevel.HEADING_2, children: [new TextRun({ text: x })] });
const H3 = (x) => new Paragraph({ heading: HeadingLevel.HEADING_3, children: [new TextRun({ text: x })] });
const BUL = (spec, lvl = 0) => new Paragraph({ numbering: { reference: 'bul', level: lvl }, children: runs(spec), spacing: { after: 60, line: 264 } });
let numInst = 0;
function steps(list) {
  numInst += 1;
  const ref = 'num';
  return list.map((s) => new Paragraph({ numbering: { reference: ref, level: 0, instance: numInst }, children: runs(s), spacing: { after: 60, line: 264 } }));
}

const border = { style: BorderStyle.SINGLE, size: 4, color: 'A6A6A6' };
const borders = { top: border, bottom: border, left: border, right: border };

function cell(spec, w, o = {}) {
  const paras = Array.isArray(spec) && spec.length && spec[0] instanceof Paragraph ? spec
    : [new Paragraph({ children: runs(spec), spacing: { after: 40 } })];
  return new TableCell({
    borders, width: { size: w, type: WidthType.DXA },
    margins: { top: 60, bottom: 60, left: 100, right: 100 },
    shading: o.fill ? { fill: o.fill, type: ShadingType.CLEAR, color: 'auto' } : undefined,
    children: paras,
  });
}
function table(widths, header, rows, o = {}) {
  const sum = widths.reduce((a, c) => a + c, 0);
  const trs = [];
  if (header) trs.push(new TableRow({ tableHeader: true, cantSplit: true, children: header.map((h, i) => cell([[h, 'b']], widths[i], { fill: HEAD_BG })) }));
  rows.forEach((r) => trs.push(new TableRow({ cantSplit: true, children: r.map((c, i) => cell(c, widths[i], o.fill ? { fill: o.fill } : {})) })));
  return new Table({ width: { size: sum, type: WidthType.DXA }, columnWidths: widths, rows: trs });
}
function box(title, lines, fill = NOTE_BG) {
  const paras = [new Paragraph({ children: [b(title)], spacing: { after: 60 } })]
    .concat(lines.map((l) => new Paragraph({ children: runs(l), spacing: { after: 60 } })));
  return new Table({ width: { size: W, type: WidthType.DXA }, columnWidths: [W],
    rows: [new TableRow({ cantSplit: true, children: [cell(paras, W, { fill })] })] });
}
// a small "Excel sheet" picture: first row headings in code font
function sheet(head, rows) {
  const n = head.length;
  const w = Math.floor(W / n);
  const widths = Array(n).fill(w);
  widths[n - 1] = W - w * (n - 1);
  const small = (x, o = {}) => [new Paragraph({ spacing: { after: 20 }, children: [new TextRun({ text: x, size: 16, ...o })] })];
  const trs = [new TableRow({ cantSplit: true, children: head.map((h, i) => cell(small(h, { font: 'Consolas', color: '1F3864' }), widths[i], { fill: 'EDEDED' })) })];
  rows.forEach((r) => trs.push(new TableRow({ cantSplit: true, children: r.map((c, i) => cell(small(c, { font: FONT }), widths[i])) })));
  return new Table({ width: { size: W, type: WidthType.DXA }, columnWidths: widths, rows: trs });
}
const gap = () => new Paragraph({ children: [], spacing: { after: 60 } });

const body = [];

// ---------------- title page
body.push(new Paragraph({ spacing: { before: 2400, after: 200 }, alignment: AlignmentType.LEFT,
  children: [new TextRun({ text: 'Customer & Supplier Master', font: FONT, size: 48, bold: true, color: ACCENT })] }));
body.push(new Paragraph({ spacing: { after: 400 },
  children: [new TextRun({ text: 'Dynamic Download / Upload (CCBJI) - Functional Test Guide', font: FONT, size: 32, color: ACCENT })] }));
body.push(table([3000, W - 3000], null, [
  [[['Programs', 'b']], [['/CCBJI/RUSDMDR_CUST_BP_MAINT', 'c'], '  (customer)']],
  ['', [['/CCBJI/RUMMMDR_VEND_BP_MAINT', 'c'], '  (supplier / vendor)']],
  [[['Transactions', 'b']], [['/CCBJI/RUSDMD_CUSBP', 'c'], ' and ', ['/CCBJI/RUMMMD_VENBP', 'c'], ' (if created in the system)']],
  [[['System', 'b']], 'SAP S/4HANA - Business Partner with customer / supplier roles (CVI)'],
  [[['Audience', 'b']], 'Functional consultant / key user testing the programs'],
  [[['Date', 'b']], '01.12.2026'],
]));
body.push(new Paragraph({ children: [new PageBreak()] }));

body.push(new Paragraph({ children: [b('Contents', { size: 28, color: ACCENT })], spacing: { after: 120 } }));
body.push(new TableOfContents('Contents', { hyperlink: true, headingStyleRange: '1-2' }));
body.push(P([['Right-click the table of contents and choose "Update Field" if the page numbers are empty.', 'i']]));
body.push(new Paragraph({ children: [new PageBreak()] }));

// ---------------- 1
body.push(H1('1. What the programs do'));
body.push(P('One program for the customer master and one for the supplier master. Both work the same way and replace the separate LSMW objects that each did one fixed layout:'));
body.push(...steps([
  [['Download', 'b'], ' - you choose the fields you want, and the program writes an Excel file with exactly those columns. With customer / supplier numbers given, it fills one row per record with what SAP has today; without numbers it writes an empty template.'],
  [['Edit', 'b'], ' - you change the values in Excel (or fill new rows for new records).'],
  [['Upload', 'b'], ' - the program reads the file back. For a change it compares every cell with SAP and sends only what is different. For a creation it creates the business partner with the customer / supplier role and all the data in the row.'],
]));
body.push(P('Everything is posted through SAP\'s standard Business Partner API (CL_MD_BP_MAINTAIN), the same way the BP transaction does it. No table is updated directly. The business partner and the customer / supplier are always kept in step: name, address, telephone, e-mail, bank details, tax numbers and industry go to the business partner, and the customer / supplier data (company code, sales area, purchasing organisation, partner functions ...) goes to the customer / supplier.'));
body.push(box('Key points for testing', [
  [['Test run', 'b'], ' is ticked by default. It checks everything with SAP and posts nothing. Always run a test run first.'],
  [['Every value is checked', 'b'], ' before posting: type, length, check table and allowed values. A wrong value is reported with its Excel row and column.'],
  [['One bad record stops nobody else.', 'b'], ' Each customer / supplier is posted on its own.'],
  [['After every save the program reads the record again', 'b'], ' and shows in yellow any value SAP did not take over.'],
]));

// ---------------- 2
body.push(H1('2. The selection screen'));
body.push(P('The screen is the same for both programs; only the texts "Customer / Sales organization" and "Supplier / Purchasing organization" differ.'));
body.push(H2('2.1 Create or change'));
body.push(table([2600, W - 2600], ['Radio button', 'What it does'], [
  [[['Create new records', 'b']], 'The file holds NEW customers / suppliers. Each row (or group of rows with the same number) becomes a new business partner with the customer / supplier role. The Account group field becomes ready for input and is required.'],
  [[['Change existing records', 'b']], 'The file holds EXISTING customers / suppliers. The number column (KNA1-KUNNR / LFA1-LIFNR) is required; only the cells that differ from SAP are changed.'],
]));
body.push(H2('2.2 Download or upload'));
body.push(table([2600, W - 2600], ['Radio button', 'What it does'], [
  [[['Download a file', 'b']], 'Writes the file to your PC. Uses "Choose fields" and the "Which customers / suppliers" block. Nothing in SAP is changed.'],
  [[['Upload a filled file', 'b']], 'Reads the file from your PC and posts it (or only checks it, with Test run). The columns are taken from row 1 of the file - "Choose fields" and the record selection are not used and are greyed out.'],
]));
body.push(H2('2.3 New records (create only)'));
body.push(table([2600, W - 2600], ['Field', 'Meaning'], [
  [[['Account group', 'b']], ['Account group of the new customers (KNA1-KTOKD) / suppliers (LFA1-KTOKK). F4 shows the account groups of the system. It decides the number range and, through the CVI customising, the BP grouping and the roles the new business partner gets. Only open when "Create new records" is chosen.']],
  [[['BP grouping (optional)', 'b']], 'Only if the business partner should get a different grouping than the one assigned to the account group in CVI customising. Leave empty normally. F4 available.'],
]));
body.push(H2('2.4 Fields in the file'));
body.push(table([2600, W - 2600], ['Field', 'Meaning'], [
  [[['Choose fields (button)', 'b']], 'Opens a list of every field the program can maintain, grouped by part (General data, Name and address, Telephone/fax/e-mail, Company code, Sales area / Purchasing organization, Partner functions, Bank details, Withholding tax, Texts, Tax classification, Contact persons, Dunning ...). Tick the fields you want and confirm. The text next to the button shows how many are chosen. The keys (number, company code, sales area ...) and, for creation, the required fields are added automatically.'],
  [[['Language of texts', 'b']], 'Language of the long texts (general, company code, sales area texts) that are downloaded and uploaded.'],
]));
body.push(P([['Tip: ', 'b'], 'save the selection screen as a variant (Goto > Variants > Save as variant). The chosen fields are saved with it, so a regular change - for example payment terms - can be repeated without choosing the fields again.']));
body.push(H2('2.5 Which customers / suppliers (download)'));
body.push(table([2600, W - 2600], ['Field', 'Meaning'], [
  [[['Customer / Supplier', 'b']], 'Numbers to download.'],
  [[['Business partner', 'b']], 'Alternatively, business partner numbers - the program finds their customer / supplier.'],
  [[['Company code', 'b']], 'Restricts the company code rows of the file to these company codes.'],
  [[['Sales / Purchasing organization', 'b']], 'Restricts the sales area / purchasing organisation rows to these organisations.'],
  [[['Records at most', 'b']], 'Upper limit of records in one download (default 1,000).'],
]));
body.push(P('Leave all of them empty to get an empty template with the headings only (used for creation).'));
body.push(H2('2.6 Upload and File'));
body.push(table([2600, W - 2600], ['Field', 'Meaning'], [
  [[['Test run (nothing is posted)', 'b']], 'Only for upload. Ticked: every check of the program and of SAP runs and the result list shows what WOULD change - nothing is saved. Untick to post.'],
  [[['File', 'b']], 'Path and name of the file on your PC. F4 opens the file dialog. For a download the file is created, for an upload it is read.'],
  [[['Excel (.xlsx)', 'b']], 'The file is an Excel workbook; the data sheet is called "Data". Recommended.'],
  [[['Text, tab-separated (.txt)', 'b']], 'The file is a tab-separated text file (for example "Unicode Text" saved from Excel). The name must end in .txt.'],
]));

// ---------------- 3
body.push(H1('3. The file'));
body.push(H2('3.1 Layout'));
body.push(BUL([['Row 1', 'b'], ' holds the field names as TABLE-FIELD, for example ', ['KNVV-KDGRP', 'c'], ' or ', ['ADRC-STREET', 'c'], '. Do not change them. The order of the columns does not matter.']));
body.push(BUL([['Row 2 onwards', 'b'], ' hold the data, one row per record (or per company code / sales area / entry of a record).']));
body.push(BUL([['The number column', 'b'], ' ', ['KNA1-KUNNR', 'c'], ' / ', ['LFA1-LIFNR', 'c'], ' identifies the record. Rows with the same number belong to the same customer / supplier.']));
body.push(BUL([['Key columns', 'b'], ' say which part a value belongs to: ', ['KNB1-BUKRS', 'c'], ' (company code), ', ['KNVV-VKORG / VTWEG / SPART', 'c'], ' (sales area), ', ['LFM1-EKORG', 'c'], ' (purchasing organisation), ', ['KNBK-BANKS / BANKL / BANKN', 'c'], ' (bank account) and so on. They are added by the program.']));
body.push(BUL([['Old LSMW column names', 'b'], ' such as ', ['KNA1-NAME1', 'c'], ', ', ['KNA1-STRAS', 'c'], ', ', ['KNA1-ORT01', 'c'], ', ', ['KNA1-TELF1', 'c'], ' are understood as well.']));
body.push(H2('3.2 Special cell values'));
body.push(table([2000, W - 2000], ['In the cell', 'Means'], [
  [[['a value', 'b']], 'Change: the field is set to this value (only if it differs from SAP). Create: the field gets this value.'],
  [[['empty', 'b']], 'Change: the field is CLEARED in SAP if it has a value today. Before posting, one popup shows how many fields would be cleared and asks for confirmation. Create: the field stays empty.'],
  [[['#', 'b']], 'Change: leave this field as it is in SAP. Use # wherever a cell must not clear a field.'],
]));
body.push(H2('3.3 Repeating entries and the ACTION column'));
body.push(P('Bank details, partner functions, withholding tax types, contact persons, tax classifications, unloading points and dunning data can have several entries per record. When fields of such a part are chosen, the file gets one row per entry and an extra column ACTION:'));
body.push(table([1400, W - 1400], ['ACTION', 'Meaning'], [
  [[['I', 'b']], 'Insert - add this entry. Error if it exists already.'],
  [[['U', 'b']], 'Update - change this existing entry.'],
  [[['D', 'b']], 'Delete - remove this entry.'],
  [[['empty', 'b']], 'Update if the entry exists, insert if it does not.'],
]));
body.push(P([['Rule: ', 'b'], 'one repeating part per file. For example bank details and partner functions are uploaded in two separate files. The program says so if the choice mixes them.']));
body.push(H2('3.4 Values Excel changes'));
body.push(BUL('Excel drops leading zeros (0008 becomes 8, sales organisation 0100 becomes 100, distribution channel 01 becomes 1). The program reads such a value as SAP has it, as long as exactly one value in SAP matches. To be safe, format key columns as Text in Excel.'));
body.push(BUL('Dates can be written as DD.MM.YYYY, DD/MM/YYYY, YYYY-MM-DD or YYYYMMDD; a real Excel date cell works too.'));
body.push(BUL('Long texts can have several lines in one cell (Alt+Enter).'));

// ---------------- 4
body.push(H1('4. Example - change 3 to 4 fields of existing customers'));
body.push(P([['Task: ', 'b'], 'for customers 1000045 and 1000046 change the search term, the e-mail address, the payment terms of company code 1000 and the customer group of sales area 1000/10/00.']));
body.push(H3('Step 1 - download the current data'));
body.push(...steps([
  ['Start the customer program. Choose ', ['Change existing records', 'b'], ' and ', ['Download a file', 'b'], '.'],
  ['Press ', ['Choose fields', 'b'], ' and tick ', ['ADRC-SORT1', 'c'], ' (search term), ', ['ADR6-SMTP_ADDR', 'c'], ' (e-mail), ', ['KNB1-ZTERM', 'c'], ' (payment terms, company code) and ', ['KNVV-KDGRP', 'c'], ' (customer group, sales area). Confirm - "4 field(s) chosen" is shown.'],
  ['In "Which customers" enter Customer 1000045 to 1000046, Company code 1000, Sales organization 1000.'],
  ['File: F4 and choose a name, e.g. C:\\temp\\cust_change.xlsx. Execute (F8).'],
]));
body.push(P('The file has the number, the keys and the 4 fields, filled with what SAP has today:'));
body.push(sheet(['KNA1-KUNNR', 'KNB1-BUKRS', 'KNVV-VKORG', 'KNVV-VTWEG', 'KNVV-SPART', 'ADRC-SORT1', 'ADR6-SMTP_ADDR', 'KNB1-ZTERM', 'KNVV-KDGRP'], [
  ['1000045', '1000', '1000', '10', '00', 'ABC STORE', 'old@abc.jp', 'Z030', '01'],
  ['1000046', '1000', '1000', '10', '00', 'XYZ MART', 'info@xyz.jp', 'Z030', '02'],
]));
body.push(H3('Step 2 - change the values in Excel'));
body.push(P('Overwrite only what should change. Put # in a cell to leave a field untouched; an empty cell would clear the field.'));
body.push(sheet(['KNA1-KUNNR', 'KNB1-BUKRS', 'KNVV-VKORG', 'KNVV-VTWEG', 'KNVV-SPART', 'ADRC-SORT1', 'ADR6-SMTP_ADDR', 'KNB1-ZTERM', 'KNVV-KDGRP'], [
  ['1000045', '1000', '1000', '10', '00', 'ABC STORE TOKYO', 'sales@abc.jp', 'Z060', '#'],
  ['1000046', '1000', '1000', '10', '00', '#', '#', 'Z060', '05'],
]));
body.push(H3('Step 3 - test run, then post'));
body.push(...steps([
  ['Choose ', ['Upload a filled file', 'b'], ', keep ', ['Test run', 'b'], ' ticked, same file name, execute.'],
  ['The result list shows for every changed field the value in SAP and the value in the file, with "Would change (test run)". Fields with # or with the same value as SAP do not appear.'],
  ['If there are red lines, correct the cells named (row and column are shown) and repeat the test run.'],
  ['Untick ', ['Test run', 'b'], ' and execute again. Each field now shows "Changed" (green) and each record "Saved".'],
  ['Check in BP (role FLCU00 / FLCU01) or XD03 that the 4 fields have the new values.'],
]));

// ---------------- 5
body.push(H1('5. Example - create new customers'));
body.push(P([['Task: ', 'b'], 'create two new customers with address, e-mail, company code 1000 and sales area 1000/10/00.']));
body.push(H3('Step 1 - download an empty template'));
body.push(...steps([
  ['Choose ', ['Create new records', 'b'], ' and ', ['Download a file', 'b'], '.'],
  ['Account group: F4 and choose the group of the new customers (for example the sold-to group).'],
  ['Choose fields: tick the fields to fill, e.g. ', ['ADRC-NAME2', 'c'], ', ', ['ADRC-STREET', 'c'], ', ', ['ADRC-CITY1', 'c'], ', ', ['ADRC-POST_CODE1', 'c'], ', ', ['ADRC-REGION', 'c'], ', ', ['ADR2-TEL_NUMBER', 'c'], ', ', ['ADR6-SMTP_ADDR', 'c'], ', ', ['KNB1-ZTERM', 'c'], ', ', ['KNVV-KDGRP', 'c'], ', ', ['KNVV-ZTERM', 'c'], '.'],
  ['Leave "Which customers" empty. File: e.g. C:\\temp\\cust_create.xlsx. Execute.'],
]));
body.push(P('The template has the chosen fields plus what a new customer needs, added automatically:'));
body.push(BUL([['ADRC-NAME1', 'c'], ' (name), ', ['ADRC-SORT1', 'c'], ' (search term), ', ['ADRC-COUNTRY', 'c'], ', ', ['ADRC-LANGU', 'c'], ' - always.']));
body.push(BUL([['KNB1-BUKRS', 'c'], ' and ', ['KNB1-AKONT', 'c'], ' (reconciliation account) - because a company code field was chosen.']));
body.push(BUL([['KNVV-VKORG / VTWEG / SPART', 'c'], ' and ', ['KNVV-WAERS', 'c'], ' (currency) - because a sales area field was chosen.']));
body.push(H3('Step 2 - fill one row per new customer'));
body.push(P([['Leave the number column KNA1-KUNNR empty', 'b'], ' when the account group draws numbers internally - SAP gives the number. Fill it only when the account group uses external numbering; the business partner then gets the same number.']));
body.push(P([['General columns:', 'b']]));
body.push(sheet(['KNA1-KUNNR', 'ADRC-NAME1', 'ADRC-SORT1', 'ADRC-COUNTRY', 'ADRC-LANGU', 'ADRC-CITY1', 'ADR6-SMTP_ADDR'], [
  ['(empty)', 'New Shop One', 'NEWSHOP1', 'JP', 'JA', 'Tokyo', 'a@shop1.jp'],
  ['(empty)', 'New Shop Two', 'NEWSHOP2', 'JP', 'JA', 'Osaka', 'b@shop2.jp'],
]));
body.push(P([['... and further right in the same rows, the company code and sales area columns:', 'b']], { spacing: { before: 120, after: 120 } }));
body.push(sheet(['KNB1-BUKRS', 'KNB1-AKONT', 'KNB1-ZTERM', 'KNVV-VKORG', 'KNVV-VTWEG', 'KNVV-SPART', 'KNVV-WAERS', 'KNVV-KDGRP'], [
  ['1000', '1311000', 'Z030', '1000', '10', '00', 'JPY', '01'],
  ['1000', '1311000', 'Z030', '1000', '10', '00', 'JPY', '02'],
]));
body.push(P([['Note: ', 'i'], ['the example shows only some of the columns; values are examples - use the codes of the CCBJI system.', 'i']]));
body.push(H3('Step 3 - test run, then post'));
body.push(...steps([
  ['Choose ', ['Upload a filled file', 'b'], ', the same Account group, Test run ticked, execute.'],
  ['Each row shows "Test run OK - nothing was posted" or red lines with the reason.'],
  ['Untick Test run and execute. Each new record shows "Created <number> - business partner <BP number>".'],
  ['Check in BP: the business partner has the roles (FLCU00 / FLCU01), the address, e-mail and telephone on the BP address, the company code and the sales area.'],
]));
body.push(box('More than one company code or sales area for a new customer', [
  'Write one row per company code / sales area with the same values in the general columns. For a new customer without a number, rows are only grouped when they carry the same number - so for internal numbering create the customer with one company code / sales area first, then add the others with "Change existing records".',
]));

// ---------------- 6
body.push(H1('6. Supplier (vendor) - the same, with these differences'));
body.push(table([3000, W - 3000], ['Customer program', 'Supplier program'], [
  [['Number ', ['KNA1-KUNNR', 'c']], ['Number ', ['LFA1-LIFNR', 'c']]],
  [['Company code ', ['KNB1-...', 'c'], ' e.g. ', ['KNB1-ZTERM', 'c']], ['Company code ', ['LFB1-...', 'c'], ' e.g. ', ['LFB1-ZTERM', 'c'], ', ', ['LFB1-ZWELS', 'c'], ' (payment methods)']],
  [['Sales area ', ['KNVV-VKORG/VTWEG/SPART', 'c']], ['Purchasing organisation ', ['LFM1-EKORG', 'c'], ', e.g. ', ['LFM1-ZTERM', 'c'], ', ', ['LFM1-WAERS', 'c'], ', ', ['LFM1-WEBRE', 'c']]],
  ['Roles FLCU00 / FLCU01', 'Roles FLVN00 / FLVN01'],
  [['Partner functions ', ['KNVP', 'c']], ['Partner functions ', ['WYT3', 'c']]],
  [['Bank details ', ['KNBK-...', 'c']], ['Bank details ', ['LFBK-...', 'c']]],
]));
body.push(H3('Example - change 3 fields of a supplier'));
body.push(P(['Change existing records > Download; Choose fields ', ['LFB1-ZTERM', 'c'], ', ', ['LFM1-ZTERM', 'c'], ', ', ['ADR2-TEL_NUMBER', 'c'], '; Supplier 2000010, Company code 1000, Purchasing organization 1000. Change the cells, upload with Test run, then without.']));
body.push(sheet(['LFA1-LIFNR', 'LFB1-BUKRS', 'LFM1-EKORG', 'LFB1-ZTERM', 'LFM1-ZTERM', 'ADR2-TEL_NUMBER'], [
  ['2000010', '1000', '1000', 'Z045', 'Z045', '03-1234-5678'],
]));
body.push(H3('Example - create a supplier'));
body.push(P(['Create new records > Download with the supplier account group; choose fields such as ', ['ADRC-STREET', 'c'], ', ', ['ADRC-CITY1', 'c'], ', ', ['ADR6-SMTP_ADDR', 'c'], ', ', ['LFB1-ZTERM', 'c'], ', ', ['LFB1-ZWELS', 'c'], ', ', ['LFM1-ZTERM', 'c'], '. The template adds name, search term, country, language, ', ['LFB1-AKONT', 'c'], ' and ', ['LFM1-WAERS', 'c'], '. Fill one row per supplier, upload with Test run, then without.']));

// ---------------- 7
body.push(H1('7. Example - bank details and other repeating entries'));
body.push(P([['Task: ', 'b'], 'add a new bank account to supplier 2000010 and delete its old one.']));
body.push(...steps([
  ['Change existing records > Download; Choose fields: ', ['LFBK-KOINH', 'c'], ' (account holder). The bank key columns and ACTION are added. Supplier 2000010.'],
  ['The file shows the existing account. Put D in ACTION of the old account and add a row with I and the new account:'],
]));
body.push(sheet(['LFA1-LIFNR', 'LFBK-BANKS', 'LFBK-BANKL', 'LFBK-BANKN', 'ACTION', 'LFBK-KOINH'], [
  ['2000010', 'JP', '0001123', '1234567', 'D', 'Old Holder'],
  ['2000010', 'JP', '0005456', '7654321', 'I', 'New Holder'],
]));
body.push(...steps([
  'Upload with Test run, then without. The result list shows "Entry added" and "Entry deleted".',
  'Check in BP > Payment Transactions and in the supplier (LFBK).',
]));
body.push(box('Bank details are kept on the business partner', [
  'In S/4HANA the bank details belong to the business partner (BP > Payment Transactions); SAP copies them to the customer / supplier. The program writes them there. A new bank account is checked against the bank master first: if the bank key does not exist the row is refused with "Bank key ... does not exist for country ... - create the bank first (FI01)".',
]));
body.push(P('Partner functions, withholding tax types, contact persons and tax classifications work the same way: choose their fields, use ACTION I / U / D.'));

// ---------------- 8
body.push(H1('8. Reading the result list'));
body.push(table([1800, W - 1800], ['Column', 'Content'], [
  ['Status', 'Red = error, yellow = warning / not taken over, green = done, blue = information.'],
  ['Row', 'Excel row the line is about.'],
  ['Number', 'Customer / supplier number (for a new one: "new (row n)", then the new number).'],
  ['Part', 'Which part of the record: General data, Company code, Sales area, Bank details ...'],
  ['Field', 'The column of the file (TABLE-FIELD).'],
  ['Value in SAP / Value in file', 'Old and new value of a change.'],
  ['Message', 'What happened or what is wrong.'],
]));
body.push(gap());
body.push(table([3300, W - 3300], ['Message', 'Meaning / what to do'], [
  ['Changed / Created ... / Saved', 'Done and confirmed: the program read the record again after the save and SAP shows the value.'],
  ['Would change (test run) / Test run OK', 'Test run only - nothing was saved.'],
  ['No change - the file matches SAP', 'Nothing to do for this record.'],
  ['NOT taken over - SAP shows "..." after the save', 'SAP saved the record but did not keep this value (for example a field SAP derives itself, or data parked in the postprocessing desk). Check the record in BP and transaction MDS_PPO2.'],
  ['NOT POSTED - this record has the errors listed above', 'The program found errors before posting (red lines above, with row and column). Nothing of the record was changed. Correct the cells and upload again.'],
  ['NOT POSTED - SAP refused the record ... (lines starting "SAP:")', 'SAP itself refused the record. The SAP message is shown with its message number, e.g. [CVI_MAPPING 002], under the column it concerns where SAP names the field.'],
  ['"..." is not allowed for ... - it is not in ...', 'Value not in its check table (e.g. a payment term that does not exist). Use F4 in SAP to find the valid value.'],
  ['... has a value, but this row does not say which company code / sales area it belongs to', 'Fill the key columns (company code, sales area ...) in that row.'],
  ['Industry ... is made the business partner\'s standard industry', 'Information: the industry key (BRSCH) is derived by SAP from the business partner\'s standard industry; the program sets that.'],
]));

// ---------------- 9
body.push(H1('9. Test scenarios'));
body.push(P('Run each scenario first with Test run, then without. Use one customer program and one supplier program run per scenario where it applies.'));
const S = [
  ['T01', 'Screen: F4 on Account group and BP grouping', 'Create new records; press F4 in both fields.', 'List of account groups / BP groupings is shown.'],
  ['T02', 'Screen: radio buttons', 'Switch Create/Change and Download/Upload.', 'Account group only open for Create; Choose fields and record selection only for Download; Test run only for Upload.'],
  ['T03', 'Empty template', 'Download with fields chosen, no numbers.', 'File with headings only; for Create the required columns are added.'],
  ['T04', 'Download data', 'Download 5 existing records with general, company code and sales area fields.', 'One row per record and company code / sales area, values as in SAP.'],
  ['T05', 'Change 3-4 fields', 'Section 4.', 'Only the changed fields listed; after posting "Changed" and "Saved"; values visible in BP / XD03 / XK03.'],
  ['T06', '# keeps a field', 'Put # in one changed column.', 'That field not listed and not changed.'],
  ['T07', 'Empty cell clears', 'Empty a filled cell, upload.', 'Popup "n field(s) are empty in the file but filled in SAP"; Clear them = cleared; Cancel = nothing posted.'],
  ['T08', 'Create customer / supplier', 'Section 5 / 6.', '"Created <no> - business partner <BP>"; BP has roles, address, telephone, e-mail, company code, sales area / purchasing org.'],
  ['T09', 'Several new records in one file', 'Create 3 or more records in one upload.', 'All created; no warning "Supplier ##1 does not match interval of number range" or "Account group: Plausibility check failed".'],
  ['T10', 'Wrong value', 'Enter a payment term that does not exist.', 'Red line with row and column; "NOT POSTED"; other records in the file are posted.'],
  ['T11', 'Leading zeros lost by Excel', 'Enter sales org / channel / industry as 1 instead of 01 / 0001.', 'Accepted as the SAP value; no "not in check table" error.'],
  ['T12', 'Bank details add / delete', 'Section 7.', 'Entry added / deleted on BP and customer / supplier.'],
  ['T13', 'Bank key not in bank master', 'Add an account with a bank key that does not exist.', 'Red line "Bank key ... does not exist ... (FI01)"; record not posted.'],
  ['T14', 'Industry key', ['Change ', ['KNA1-BRSCH', 'c'], ' / ', ['LFA1-BRSCH', 'c'], '.'], 'Information line about the standard industry; after posting the key is shown in XD03 / XK03. If SAP refuses with CVI_MAPPING 002, the industry has no assignment in CVI customising (Assign Industries).'],
  ['T15', 'Partner functions', 'Add (I) and delete (D) a partner function.', 'Entry added / deleted.'],
  ['T16', 'Long text', 'Change a general text, several lines in one cell.', 'Text visible in BP / XD03 with all lines.'],
  ['T17', 'Tax number', ['Change ', ['KNA1-STCD1', 'c'], ' (or another tax number column).'], 'Tax number shown in BP > Identification > Tax numbers.'],
  ['T18', 'Two repeating parts in one file', 'Choose bank and partner function fields together.', 'Message: one repeating part per file.'],
  ['T19', 'Mixed file, good and bad records', '10 records, 2 with errors.', '8 posted, 2 "NOT POSTED" with reasons; summary line in the title of the list.'],
  ['T20', 'Text file', 'Save the Excel as Unicode text (.txt), choose Text, upload.', 'Same result as with .xlsx.'],
];
body.push(table([700, 2100, 3300, W - 6100], ['ID', 'Scenario', 'Steps', 'Expected result'], S));

// ---------------- 10
body.push(H1('10. Before testing - prerequisites'));
body.push(BUL('CVI customising: each account group must have a BP grouping and roles assigned (Customer/Vendor Integration > Business Partner Settings), otherwise creation stops with a message naming the account group.'));
body.push(BUL('Bank keys used in the file must exist in the bank master (FI01 / FI03).'));
body.push(BUL('Industry keys: the CVI "Assign Industries" customising must assign a business partner industry to each industry key used.'));
body.push(BUL('Authorisation for BP maintenance (customer / supplier roles) in the company codes and organisations used.'));
body.push(BUL('The user\'s SAP GUI must be allowed to read / write files on the PC (security popup: Allow).'));

const doc = new Document({
  creator: 'Diligent Consulting',
  title: 'CCBJI Customer and Supplier Master - Functional Test Guide',
  styles: {
    default: { document: { run: { font: FONT, size: 21 } } },
    paragraphStyles: [
      { id: 'Heading1', name: 'Heading 1', basedOn: 'Normal', next: 'Normal', quickFormat: true,
        run: { font: FONT, size: 30, bold: true, color: ACCENT },
        paragraph: { spacing: { before: 360, after: 160 }, keepNext: true, outlineLevel: 0 } },
      { id: 'Heading2', name: 'Heading 2', basedOn: 'Normal', next: 'Normal', quickFormat: true,
        run: { font: FONT, size: 25, bold: true, color: ACCENT },
        paragraph: { spacing: { before: 240, after: 100 }, keepNext: true, outlineLevel: 1 } },
      { id: 'Heading3', name: 'Heading 3', basedOn: 'Normal', next: 'Normal', quickFormat: true,
        run: { font: FONT, size: 22, bold: true, color: '404040' },
        paragraph: { spacing: { before: 200, after: 80 }, keepNext: true, outlineLevel: 2 } },
    ],
  },
  numbering: { config: [
    { reference: 'bul', levels: [
      { level: 0, format: LevelFormat.BULLET, text: '\u2022', alignment: AlignmentType.LEFT, style: { paragraph: { indent: { left: 540, hanging: 270 } } } },
      { level: 1, format: LevelFormat.BULLET, text: '\u2013', alignment: AlignmentType.LEFT, style: { paragraph: { indent: { left: 1000, hanging: 270 } } } } ] },
    { reference: 'num', levels: [
      { level: 0, format: LevelFormat.DECIMAL, text: '%1.', alignment: AlignmentType.LEFT, style: { paragraph: { indent: { left: 540, hanging: 340 } } } } ] },
  ] },
  sections: [{
    properties: { page: { size: { width: 11906, height: 16838 }, margin: { top: 1134, bottom: 1134, left: 1134, right: 1134 } } },
    footers: { default: new Footer({ children: [new Paragraph({ alignment: AlignmentType.RIGHT,
      children: [t('CCBJI Customer & Supplier Master - Test Guide   |   Page ', { size: 16, color: '808080' }),
        new TextRun({ children: [PageNumber.CURRENT], font: FONT, size: 16, color: '808080' })] })] }) },
    children: body,
  }],
});

Packer.toBuffer(doc).then((buf) => {
  fs.writeFileSync(process.argv[2], buf);
  console.log('written', process.argv[2]);
});
