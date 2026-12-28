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
  // the heading row stays on the page of the first data row
  const smallH = (x, o = {}) => [new Paragraph({ spacing: { after: 20 }, keepNext: true, children: [new TextRun({ text: x, size: 16, ...o })] })];
  const trs = [new TableRow({ cantSplit: true, children: head.map((h, i) => cell(smallH(h, { font: 'Consolas', color: '1F3864' }), widths[i], { fill: 'EDEDED' })) })];
  rows.forEach((r) => trs.push(new TableRow({ cantSplit: true, children: r.map((c, i) => cell(small(c, { font: FONT }), widths[i])) })));
  return new Table({ width: { size: W, type: WidthType.DXA }, columnWidths: widths, rows: trs });
}
const gap = () => new Paragraph({ children: [], spacing: { after: 60 } });

const { ImageRun } = require('docx');
const IMG = __dirname + '/img/';
function img(file, wpx) {
  const buf = fs.readFileSync(IMG + file);
  const w = buf.readUInt32BE(16), h = buf.readUInt32BE(20);
  const width = wpx || 600;
  return new Paragraph({ spacing: { before: 60, after: 120 }, keepNext: true,
    children: [new ImageRun({ type: 'png', data: buf, transformation: { width, height: Math.round(h * width / w) } })] });
}
const cap = (x) => new Paragraph({ spacing: { after: 160 }, children: [t(x, { italics: true, size: 18, color: '595959' })] });

const SIDES = {
  C: {
    file: 'CCBJI_Customer_Master_Test_Guide.docx', pre: 'cust',
    who: 'Customer', whos: 'customers', whol: 'customer', prog: '/CCBJI/RUSDMDR_CUST_BP_MAINT', tcode: '/CCBJI/RUSDMD_CUSBP',
    num: 'KNA1-KUNNR', gen: 'KNA1', cc: 'KNB1', org: 'Sales organization', area: 'sales area', areaTab: 'KNVV',
    areaKeys: 'KNVV-VKORG / KNVV-VTWEG / KNVV-SPART', areaKeyCols: ['KNVV-VKORG', 'KNVV-VTWEG', 'KNVV-SPART'], areaVals: ['1000', '10', '00'],
    roles: 'FLCU00 (FI customer, company code) and FLCU01 (customer, sales area)', disp: 'BP or XD03', bank: 'KNBK',
    parts: 'General data, Name and address, Telephone/fax/e-mail, Texts (general, company code, sales area), Company code (KNB1), Sales area (KNVV), Tax classification (KNVI), Partner functions (KNVP), Unloading points (KNVA), Bank details (KNBK), Contact persons (KNVK), Dunning data (KNB5), Withholding tax (KNBW), and of the business partner itself: BP general data (BUT000), BP identification numbers (BUT0ID), BP roles (BUT100)',
    rep: 'partner functions, tax classifications, unloading points, bank details, contact persons, dunning data, withholding tax types, and the business partner\'s identification numbers and roles',
    numText: 'Customer', ktoText: 'account group of the new customers (KNA1-KTOKD, e.g. sold-to, ship-to)',
    curr: 'KNVV-WAERS',
  },
  V: {
    file: 'CCBJI_Supplier_Master_Test_Guide.docx', pre: 'vend',
    who: 'Supplier', whos: 'suppliers', whol: 'supplier', prog: '/CCBJI/RUMMMDR_VEND_BP_MAINT', tcode: '/CCBJI/RUMMMD_VENBP',
    num: 'LFA1-LIFNR', gen: 'LFA1', cc: 'LFB1', org: 'Purchasing organization', area: 'purchasing organisation', areaTab: 'LFM1',
    areaKeys: 'LFM1-EKORG', areaKeyCols: ['LFM1-EKORG'], areaVals: ['1000'],
    roles: 'FLVN00 (FI supplier, company code) and FLVN01 (supplier, purchasing organisation)', disp: 'BP or XK03 / MK03', bank: 'LFBK',
    parts: 'General data, Name and address, Telephone/fax/e-mail, Texts (general, company code, purchasing organisation), Company code (LFB1), Purchasing organisation (LFM1), Partner functions (WYT3), Bank details (LFBK), Contact persons, Dunning data (LFB5), Withholding tax (LFBW), and of the business partner itself: BP general data (BUT000), BP identification numbers (BUT0ID), BP roles (BUT100)',
    rep: 'partner functions, bank details, contact persons, dunning data, withholding tax types, and the business partner\'s identification numbers and roles',
    numText: 'Supplier', ktoText: 'account group of the new suppliers (LFA1-KTOKK, e.g. domestic, foreign, one-time)',
    curr: 'LFM1-WAERS',
  },
};

function build(side) {
  const c = SIDES[side];
  const body = [];
  const blk = (n) => img(`${c.pre}_b${n}.png`);

  // ---- title
  body.push(new Paragraph({ spacing: { before: 2400, after: 200 },
    children: [new TextRun({ text: `${c.who} Master`, font: FONT, size: 48, bold: true, color: ACCENT })] }));
  body.push(new Paragraph({ spacing: { after: 400 },
    children: [new TextRun({ text: 'Dynamic Download / Upload (CCBJI) - Functional Test Guide', font: FONT, size: 32, color: ACCENT })] }));
  body.push(table([3000, W - 3000], null, [
    [[['Program', 'b']], [[c.prog, 'c']]],
    [[['Transaction', 'b']], [[c.tcode, 'c'], ' (if created in the system)']],
    [[['What it maintains', 'b']], `The ${c.whol} master in SAP S/4HANA: the business partner with the ${c.whol} roles ${c.roles}.`],
    [[['Audience', 'b']], 'Functional consultant / key user testing the program'],
    [[['Date', 'b']], '24.12.2026 (first issued 01.12.2026)'],
    [[['Program version', 'b']], [['24.12.2026/3', 'c'], ' - shown at the bottom of the selection screen']],
  ]));
  body.push(new Paragraph({ children: [new PageBreak()] }));
  body.push(new Paragraph({ children: [b('Contents', { size: 28, color: ACCENT })], spacing: { after: 120 } }));
  body.push(new TableOfContents('Contents', { hyperlink: true, headingStyleRange: '1-2' }));
  body.push(P([['If the page numbers are empty: right-click the table of contents and choose "Update Field".', 'i']]));
  body.push(new Paragraph({ children: [new PageBreak()] }));

  // ---- what is new
  body.push(H1('What is new since the guide of 07.12.2026'));
  body.push(P('The way of working is the same: choose fields, download, edit, upload. The points below were added or changed after tests at CCBJI. Each names the test scenario of section 10 that covers it.'));
  body.push(box('Check first', [
    [['The selection screen shows ', ''], ['Program version 24.12.2026/3', 'c'], [' below the File block.', '']],
    'If the line is missing or shows an older date, the system still runs an earlier version: have the current one imported before testing (T50).',
  ]));
  const NEW = [
    [side === 'C' ? 'Change: a further sales area for a customer (COPY_FROM)' : 'Change: a further purchasing organisation for a supplier (COPY_FROM)',
      [`A change file that names the new ${c.area} in its key columns and, in column `, ['COPY_FROM', 'c'], `, the ${c.area} to copy from creates the new one with the data and partner functions of the other. See section 5.1.`], 'T51'],
    [side === 'C' ? 'Partner functions of a new sales area' : 'Partner functions of a new purchasing organisation',
      side === 'C'
        ? ['The download of such a file brings one pair of columns per mandatory partner function of the customer (', ['PARVW_01', 'c'], ' / ', ['GPARN_01', 'c'], ' ...), filled with the partners of the sales area shown. A row that gives partner functions decides them - none is copied then. A row that gives none gets them copied; a copied partner SAP does not take for the new sales area is left out with a yellow line. See section 5.1.']
        : ['The download of such a file brings the two columns of a partner function (', ['WYT3-PARVW', 'c'], ', ', ['WYT3-PARTNER', 'c'], '), empty, for a partner the copy cannot bring. A row that gives a partner function decides them - none is copied then. A copied partner SAP does not take for the new purchasing organisation is left out with a yellow line. See section 5.1.'],
      'T53, T54'],
    ['Long messages in the result list', 'SAP shows 128 characters of a cell in the list. A longer message now goes on in the next line(s) of the list, each beginning with "... ". Read them together.', 'T55'],
    ['Required field that the file does not give', `A required field of the account group that is missing is named as its column: "Required field ... is not in the file - add the column and fill it" - also for a new company code or ${c.area}.`, 'T52'],
    ['Program version on the selection screen', 'A screenshot now shows which version a system runs.', 'T50'],
    ['Change: download with several repeating parts', 'Bank details, partner functions, contact persons ... may be chosen together, also all fields. The file has one row per entry. Before, the download was refused with "Fields of one repeating part per file only".', 'T49'],
    ['Create: several repeating parts in one file', 'A template or sample for new records may hold every field - one entry of each part per row.', 'T18'],
    ['"Data line" fields taken out', [['ADRC-EXTENSION1', 'c'], ', ', ['ADRC-EXTENSION2', 'c'], ' and DATLT / TELTX are no longer offered: they are discontinued in S/4HANA.'], 'T48'],
    ['Leading zeros', 'Bank key, account number, postal code, telephone number and codes that lost their zeros in Excel are read as SAP has them, for Create and Change. Downloaded files have these columns as text.', 'T11, T43 - T46'],
    ['List in Japanese', 'Logged on in Japanese, the screen texts, part names, row labels and every message of the list are Japanese.', 'T47'],
    ['New contact persons and their names', 'Contact persons can be created from the file; names of existing ones can be changed.', 'T41'],
    ['Communication details', 'Country and "do not use" flag of telephone, fax and e-mail; notes on address and numbers.', 'T36'],
    ['Old LSMW files', 'A file in the layout of an LSMW object is read as it is, without a switch; fixed values for key columns the file lacks.', 'T31 - T35'],
    ['Minimum file and missing columns', 'Create > Download without a choice writes the columns a new record needs; a file of your own is told every missing column and unknown heading in one list.', 'T26 - T28, T37'],
    ...(side === 'C' ? [
      ['Driver planning point (SAP DSD)', [['/DSD/RP_DRVTPLST-TPLST', 'c'], ' can be maintained.'], 'T39'],
      ['Risk class (SAP Credit Management)', [['UKMBP_CMS-RISK_CLASS', 'c'], ' can be maintained; the file of UPD_RSK_CLS is read as it is.'], 'T40'],
      ['Invoice summary (Japan, IS-JP)', 'The invoice summary fields can be downloaded and changed.', 'T42'],
    ] : []),
    ['Messages', '"does not exist" says where the program looked; nothing fails without a line in the list; the short dump of 09.12.2026 (function module not found) is corrected.', 'T10, T19'],
  ];
  body.push(gap());
  body.push(table([2600, W - 3900, 1300], ['Change', 'What it means for the tester', 'Scenario'], NEW));
  body.push(new Paragraph({ children: [new PageBreak()] }));

  // ---- 1
  body.push(H1('1. What the program does'));
  body.push(P(`The program maintains the ${c.whol} master through an Excel file and replaces the separate LSMW objects, which each did one fixed layout. It works in three steps:`));
  body.push(...steps([
    [['Download', 'b'], ` - you choose the fields you want and the program writes an Excel file with exactly those columns. With ${c.whos} given it fills one row per ${c.whol} with what SAP has today; without, it writes an empty template.`],
    [['Edit', 'b'], ` - you change values in Excel, or fill rows for new ${c.whos}.`],
    [['Upload', 'b'], ` - the program reads the file back. For a change it compares every cell with SAP and sends only what is different. For a creation it creates the business partner with the ${c.whol} roles and all the data of the row.`],
  ]));
  body.push(P(`Everything is posted through SAP's standard Business Partner API (CL_MD_BP_MAINTAIN), the same way transaction BP does it - no table is updated directly. Name, address, telephone, e-mail, bank details, tax numbers and the industry go to the business partner; the ${c.whol} data (company code, ${c.area}, partner functions ...) goes to the ${c.whol}. Both stay in step.`));
  body.push(box('Key points for testing', [
    [['Test run', 'b'], ' is ticked by default: every check runs, nothing is posted. Always do a test run first.'],
    [['Every value is checked', 'b'], ' before posting (type, length, check table, allowed values). Errors are shown with the Excel row and column.'],
    [['One bad record stops nobody else', 'b'], `: each ${c.whol} is posted on its own.`],
    [['After every save the program reads the record again', 'b'], ' and shows in yellow any value SAP did not take over.'],
  ]));

  // ---- 2 screen
  body.push(new Paragraph({ children: [new PageBreak()] }));
  body.push(H1('2. The selection screen'));
  body.push(P('The screen has seven blocks. Each is explained below with its own picture.'));
  body.push(P([['Below the last block the screen shows the version of the program, for example ', ''], ['Program version 24.12.2026/3', 'c'], ['. It is the date of the last change. Include this line in every screenshot you send with a question.', '']]));
  body.push(img(`${c.pre}_annot.png`));
  body.push(cap(`Selection screen of ${c.prog} - the numbers refer to the sections 2.1 to 2.7.`));
  body.push(table([700, 2600, W - 3300], ['No.', 'Block', 'Used for'], [
    ['1', 'Create or change', `New ${c.whos} or existing ones`],
    ['2', 'Download or upload', 'Write the file, or read it back and post it'],
    ['3', 'New records (create only)', 'Account group and BP grouping of new records'],
    ['4', 'Fields in the file', 'Which fields the file has; language of long texts'],
    ['5', `Which ${c.whos} (download)`, 'Which records a download fills the file with'],
    ['6', 'Upload', 'Test run'],
    ['7', 'File', 'File name and type'],
  ]));

  body.push(H2('2.1 Create or change (block 1)'));
  body.push(blk(1));
  body.push(table([2600, W - 2600], ['Radio button', 'What it does'], [
    [[['Create new records', 'b']], `The file holds NEW ${c.whos}. Each row becomes a new business partner with the ${c.whol} roles. Block 3 (Account group) becomes ready for input and the account group is required.`],
    [[['Change existing records', 'b']], [`The file holds EXISTING ${c.whos}. The number column `, [c.num, 'c'], ' is required; only the cells that differ from SAP are changed. Block 3 is greyed out.']],
  ]));

  body.push(H2('2.2 Download or upload (block 2)'));
  body.push(blk(2));
  body.push(table([2600, W - 2600], ['Radio button', 'What it does'], [
    [[['Download a file', 'b']], 'Writes the file to your PC. Uses "Choose fields" (block 4) and the record selection (block 5). Nothing in SAP is changed.'],
    [[['Upload a filled file', 'b']], 'Reads the file and posts it - or only checks it when "Test run" (block 6) is ticked. The columns come from row 1 of the file, so "Choose fields" and block 5 are greyed out.'],
  ]));

  body.push(H2('2.3 New records - create only (block 3)'));
  body.push(blk(3));
  body.push(table([2600, W - 2600], ['Field', 'Meaning'], [
    [[['Account group', 'b']], `The ${c.ktoText}. F4 shows the account groups of the system. It decides the number range and, through the CVI customising, the BP grouping and the roles of the new business partner. Required for creation.`],
    [[['BP grouping (optional)', 'b']], 'Only when the business partner needs another grouping than the one assigned to the account group in CVI customising. Normally left empty. F4 available.'],
  ]));

  body.push(H2('2.4 Fields in the file (block 4)'));
  body.push(blk(4));
  body.push(table([2600, W - 2600], ['Field', 'Meaning'], [
    [[['Choose fields', 'b']], `Opens the list of every field the program can maintain, grouped by part: ${c.parts}. Tick the fields you want and confirm with Enter. The text next to the button shows how many are chosen. The key columns (number, company code, ${c.area} ...) and, for creation, the required fields are added automatically.`],
    [[['Language of texts', 'b']], 'Language of the long texts that are downloaded and uploaded.'],
  ]));
  body.push(P([['Tip: ', 'b'], 'save the screen as a variant (Goto > Variants > Save as Variant). The chosen fields are saved with it, so a regular change can be repeated without choosing the fields again.']));

  body.push(H2(`2.5 Which ${c.whos} - download (block 5)`));
  body.push(blk(5));
  body.push(table([2600, W - 2600], ['Field', 'Meaning'], [
    [[[c.numText, 'b']], `${c.numText} numbers to download.`],
    [[['Business partner', 'b']], `Alternatively business partner numbers - the program finds their ${c.whol}.`],
    [[['Company code', 'b']], 'Only these company codes go into the file.'],
    [[[c.org, 'b']], `Only these ${c.area}s go into the file.`],
    [[['Records at most', 'b']], 'Upper limit of records in one download (default 1,000).'],
  ]));
  body.push(P(`Leave all fields empty to get an empty template with the headings only - used to create new ${c.whos}.`));

  body.push(H2('2.6 Upload (block 6)'));
  body.push(blk(6));
  body.push(table([2600, W - 2600], ['Field', 'Meaning'], [
    [[['Test run (nothing is posted)', 'b']], 'Only for upload (greyed out for download). Ticked: all checks of the program and of SAP run and the result list shows what WOULD change - nothing is saved. Untick it to post.'],
    // (the switch "File in LSMW layout" was removed on 08.12.2026 - one rule for every file, see 3.2)
    [[['Fixed values (FIELD=VALUE)', 'b']], `Values every row gets for a column the file does not have - what the LSMW recording held as a constant. One per line, for example ${c.cc === 'KNB1' ? 'KNVV-VTWEG=10 and KNVV-SPART=00' : 'LFM1-EKORG=1000 or LFBK-BANKS=JP'}. The result list shows each fixed value as an information line. A fixed value for a column the file already has is refused.`],
  ]));

  body.push(H2('2.7 File (block 7)'));
  body.push(blk(7));
  body.push(table([2600, W - 2600], ['Field', 'Meaning'], [
    [[['File', 'b']], 'Path and name of the file on your PC. F4 opens the file dialog. Download creates the file, upload reads it.'],
    [[['Excel (.xlsx)', 'b']], 'Excel workbook - the data is on the sheet "Data". Recommended.'],
    [[['Text, tab-separated (.txt)', 'b']], 'Tab-separated text file (in Excel: Save As > Unicode Text). The name must end in .txt.'],
  ]));
  body.push(P('If SAP GUI asks whether the program may read or write the file, choose Allow.'));

  // ---- 3 file
  body.push(H1('3. The file'));
  body.push(H2('3.1 Layout'));
  body.push(BUL([['Row 1', 'b'], ' holds the field names as TABLE-FIELD, e.g. ', [`${c.cc}-ZTERM`, 'c'], ' or ', ['ADRC-STREET', 'c'], '. Do not change them; the column order does not matter.']));
  body.push(BUL([['Row 2 onwards', 'b'], ` hold the data - one row per ${c.whol}, or per company code / ${c.area} / entry of a ${c.whol}.`]));
  body.push(BUL([['Number column ', 'b'], [c.num, 'c'], `: rows with the same number belong to the same ${c.whol}.`]));
  body.push(BUL([['Key columns', 'b'], ' tell which part a value belongs to: ', [`${c.cc}-BUKRS`, 'c'], ' (company code), ', [c.areaKeys, 'c'], ` (${c.area}), `, [`${c.bank}-BANKS / BANKL / BANKN`, 'c'], ' (bank account) ... They are added by the program.']));
  body.push(BUL([['Old LSMW names', 'b'], ' such as ', [`${c.gen}-NAME1`, 'c'], ', ', [`${c.gen}-STRAS`, 'c'], ', ', [`${c.gen}-ORT01`, 'c'], ', ', [`${c.gen}-TELF1`, 'c'], ' are understood too.']));
  body.push(BUL([['Long texts', 'b'], ' have headings like ', [`TEXT-${c.gen}-0001`, 'c'], ' (text object and text ID); several lines in one cell (Alt+Enter) are kept.']));
  body.push(H2('3.2 What a cell means'));
  body.push(table([1800, W - 1800], ['In the cell', 'Meaning'], [
    [[['a value', 'b']], 'Change: the field gets this value (only sent if it differs from SAP). Create: the field gets this value.'],
    [[['empty', 'b']], 'The field is left as it is in SAP - in every file, a downloaded one and an old LSMW file alike. A column that is empty in every row is ignored (the result list says so). Create: the field stays empty.'],
    [[['#CLEAR', 'b']], 'Change: the field is emptied in SAP. The result list shows it as "Cleared".'],
    [[['#', 'b']], 'Same as an empty cell: leave the field as it is (kept from the earlier version, where an empty cell cleared).'],
  ]));
  body.push(H2('3.3 Repeating entries - the ACTION column'));
  body.push(P(`Some parts have several entries per ${c.whol}: ${c.rep}. When fields of such a part are chosen, the file has one row per entry and an extra column ACTION:`));
  body.push(table([1400, W - 1400], ['ACTION', 'Meaning'], [
    [[['I', 'b']], 'Insert - add the entry (error if it exists).'],
    [[['U', 'b']], 'Update - change the existing entry.'],
    [[['D', 'b']], 'Delete - remove the entry.'],
    [[['empty', 'b']], 'Update if the entry exists, otherwise insert.'],
  ]));
  body.push(P([['Change: several repeating parts may be in one file', 'b'], ' (since 16.12.2026) - for example bank details and partner functions of existing records. The download then writes one row per entry: a row with a bank account has the partner function cells empty, and the other way round. Such a file has no ACTION column: entries are changed or added. To delete an entry, download that one part alone - that file has the ACTION column.']));
  body.push(P([[`Create: several repeating parts may be in one file`, 'b'], ` (since 10.12.2026) - one bank account, one partner function, one contact person ... per row, next to company code and ${side === 'C' ? 'sales' : 'purchasing'} data. Such a file has no ACTION column. Downloaded without numbers it is an empty template; with a number (since 11.12.2026) it is a sample that shows the first entry of each repeating part of that record, and the message after the download says so.`]));
  body.push(H2('3.4 What Excel does to values'));
  body.push(BUL(`Excel drops leading zeros (0008 becomes 8, 01 becomes 1). The program reads such a value as SAP has it when exactly one SAP value matches. To be safe, format key columns as Text in Excel.`));
  body.push(BUL('Dates: DD.MM.YYYY, DD/MM/YYYY, YYYY-MM-DD, YYYYMMDD or a real Excel date.'));

  // ---- 4 change example
  const ccF = side === 'C' ? [`${c.cc}-ZTERM`, 'KNVV-KDGRP'] : [`${c.cc}-ZTERM`, 'LFM1-WEBRE'];
  const ccT = side === 'C' ? ['payment terms of the company code', 'customer group of the sales area'] : ['payment terms of the company code', 'GR-based invoice verification of the purchasing organisation'];
  const n1 = side === 'C' ? '1000045' : '2000010', n2 = side === 'C' ? '1000046' : '2000011';
  body.push(H1(`4. Example - change 4 fields of existing ${c.whos}`));
  body.push(P([['Task: ', 'b'], `for ${c.whos} ${n1} and ${n2} change the search term, the e-mail address, the ${ccT[0]} and the ${ccT[1]}.`]));
  body.push(H3('Step 1 - download the current data'));
  body.push(...steps([
    ['Block 1: ', ['Change existing records', 'b'], '. Block 2: ', ['Download a file', 'b'], '.'],
    ['Block 4: ', ['Choose fields', 'b'], ', tick ', ['ADRC-SORT1', 'c'], ' (search term), ', ['ADR6-SMTP_ADDR', 'c'], ' (e-mail), ', [ccF[0], 'c'], ' and ', [ccF[1], 'c'], '; confirm. "4 field(s) chosen" is shown.'],
    [`Block 5: ${c.numText} ${n1} to ${n2}, Company code 1000, ${c.org} 1000.`],
    ['Block 7: File - F4, e.g. C:\\temp\\change.xlsx. Execute (F8).'],
  ]));
  const headC = [c.num, `${c.cc}-BUKRS`, ...c.areaKeyCols, 'ADRC-SORT1', 'ADR6-SMTP_ADDR', ...ccF];
  const keysV = ['1000', ...c.areaVals];
  const last = side === 'C' ? ['01', '02'] : ['', 'X'];
  body.push(P('The file holds the number, the keys and the 4 fields, as SAP has them today:'));
  body.push(sheet(headC, [
    [n1, ...keysV, 'ABC TRADING', 'old@abc.jp', 'Z030', last[0]],
    [n2, ...keysV, 'XYZ LTD', 'info@xyz.jp', 'Z030', last[1]],
  ]));
  body.push(H3('Step 2 - change the cells in Excel'));
  body.push(P('Overwrite only what changes. A cell you leave empty, or as it was, changes nothing. To empty a field in SAP, type #CLEAR in its cell.'));
  const newLast = side === 'C' ? ['', '05'] : ['X', ''];
  body.push(sheet(headC, [
    [n1, ...keysV, 'ABC TRADING TOKYO', 'sales@abc.jp', 'Z060', newLast[0]],
    [n2, ...keysV, '', '#CLEAR', 'Z060', newLast[1]],
  ]));
  body.push(H3('Step 3 - test run, then post'));
  body.push(...steps([
    ['Block 2: ', ['Upload a filled file', 'b'], '. Block 6: ', ['Test run', 'b'], ' ticked. Block 7: same file. Execute.'],
    'The result list shows each field to change with its value in SAP and in the file: "Would change (test run)". Empty cells and cells with the same value as SAP do not appear; a cell with #CLEAR shows as "Cleared".',
    'Red lines: correct the cell named (row and field are shown) and repeat the test run.',
    ['Untick ', ['Test run', 'b'], ' and execute again. Each field shows "Changed" (green), each record "Saved".'],
    `Check the values in ${c.disp}.`,
  ]));

  // ---- 5 create
  body.push(H1(`5. Example - create new ${c.whos}`));
  body.push(P([['Task: ', 'b'], `create two new ${c.whos} with address, e-mail, company code 1000 and ${c.area} ${keysV.slice(1).join('/')}.`]));
  body.push(H3('Step 1 - download an empty template'));
  const crF = side === 'C'
    ? ['ADRC-STREET', 'ADRC-CITY1', 'ADRC-POST_CODE1', 'ADRC-REGION', 'ADR2-TEL_NUMBER', 'ADR6-SMTP_ADDR', 'KNB1-ZTERM', 'KNVV-KDGRP', 'KNVV-ZTERM']
    : ['ADRC-STREET', 'ADRC-CITY1', 'ADRC-POST_CODE1', 'ADRC-REGION', 'ADR2-TEL_NUMBER', 'ADR6-SMTP_ADDR', 'LFB1-ZTERM', 'LFB1-ZWELS', 'LFM1-ZTERM', 'LFM1-WEBRE'];
  const crRuns = ['Block 4: ', ['Choose fields', 'b'], ', tick e.g. '];
  crF.forEach((f, i) => { crRuns.push([f, 'c']); if (i < crF.length - 1) crRuns.push(', '); });
  crRuns.push('.');
  body.push(...steps([
    ['Block 1: ', ['Create new records', 'b'], '. Block 2: ', ['Download a file', 'b'], '.'],
    ['Block 3: Account group - F4 and choose the group of the new ', c.whos, '.'],
    crRuns,
    'Block 5: leave empty. Block 7: File, e.g. C:\\temp\\create.xlsx. Execute.',
  ]));
  body.push(P(`The template has the chosen fields plus what a new ${c.whol} needs, added automatically:`));
  body.push(BUL([['ADRC-NAME1', 'c'], ' (name), ', ['ADRC-SORT1', 'c'], ' (search term), ', ['ADRC-COUNTRY', 'c'], ', ', ['ADRC-LANGU', 'c'], ' - always.']));
  body.push(BUL([[`${c.cc}-BUKRS`, 'c'], ' and ', [`${c.cc}-AKONT`, 'c'], ' (reconciliation account) - because a company code field was chosen.']));
  body.push(BUL([[c.areaKeys, 'c'], ' and ', [c.curr, 'c'], ` (currency) - because a ${c.area} field was chosen.`]));
  body.push(box('The minimum file - without choosing any field', [
    [`With "Create new records" the program does not insist on a choice. Leave "Choose fields" untouched and execute the download: the file then holds exactly what a new ${c.whol} needs - `, [c.num, 'c'], ', ', ['ADRC-NAME1', 'c'], ', ', ['ADRC-SORT1', 'c'], ', ', ['ADRC-COUNTRY', 'c'], ', ', ['ADRC-LANGU', 'c'], ', ', [`${c.cc}-BUKRS`, 'c'], ', ', [`${c.cc}-AKONT`, 'c'], ', ', [c.areaKeys, 'c'], ' and ', [c.curr, 'c'], '.'],
    `A part left empty in a row is not created: a row without company code creates the ${c.whol} without company code data. The message after the download says how many columns the program added.`,
    'Further fields SAP requires depend on the customising of the account group. The test run shows them: SAP\'s message is listed under the column concerned.',
  ], OK_BG));
  body.push(box('A file of your own (not downloaded from the program)', [
    'Row 1 must hold the field names as TABLE-FIELD. On upload the program lists, in one go, every column it does not know and every column the file lacks, each with its description, and one line that sums them up: "This file cannot be used to create new records as it is - n column(s) are missing: ...". Add those columns, or copy your data into a downloaded file.',
    [`An empty cell in a required column is named with its row: "`, ['ADRC-NAME1', 'c'], ` is empty - a new ${c.whol} needs it", "`, [`${c.cc}-AKONT`, 'c'], ' is empty - company code ... needs its reconciliation account".'],
  ]));
  body.push(box('Files in the layout of the old LSMW objects', [
    `A file whose row 1 holds the LSMW field names (${side === 'C' ? 'KUNNR, NAME1, ORT01, ZTERM_B' : 'LIFNR, NAME1, ZTERM, BANKL_01'} ...) is read with the meaning the LSMW object gave each name. The result list says so for every column read that way ("is read as ... - its meaning in the LSMW files").`,
    'A name two tables have (ZTERM, EIKTO, BEGRU) is decided by the key columns of the file: with a company code and no ' + (side === 'C' ? 'sales area' : 'purchasing organisation') + ' it is the company code\'s field. Where two fit, the program asks for TABLE-FIELD.',
    'Not read, each with its reason in the list: several entries side by side in one row (GPARN_01 ... _04, KTONR1 / KTONR2 - one row per entry with ACTION instead), long texts (name the column TEXT-<table>-<text ID>), ORTEC LEO fields and IS-JP invoice summary data. Screen-control columns of the recordings (account group, "use address management") are ignored.',
    'The workbook CCBJI_LSMW_File_Compatibility.xlsx lists every LSMW object with its verdict and the fixed values it needs. Before the first upload: save an .xls as .xlsx. Nothing else: an empty cell changes nothing, as in the LSMW, and no switch has to be set.',
  ]));
  body.push(H3(`Step 2 - one row per new ${c.whol}`));
  body.push(P([[`Leave the number column ${c.num} empty`, 'b'], ' when the account group takes its numbers from SAP (internal numbering). Fill it only for an account group with external numbering - the business partner then gets the same number.']));
  body.push(P([['General columns:', 'b']]));
  body.push(sheet([c.num, 'ADRC-NAME1', 'ADRC-SORT1', 'ADRC-COUNTRY', 'ADRC-LANGU', 'ADRC-CITY1', 'ADR6-SMTP_ADDR'], [
    ['(empty)', `New ${c.who} One`, 'NEW1', 'JP', 'JA', 'Tokyo', 'one@example.jp'],
    ['(empty)', `New ${c.who} Two`, 'NEW2', 'JP', 'JA', 'Osaka', 'two@example.jp'],
  ]));
  body.push(P([[`... and further right in the same rows, company code and ${c.area}:`, 'b']], { spacing: { before: 120, after: 120 } }));
  const crHead2 = side === 'C'
    ? ['KNB1-BUKRS', 'KNB1-AKONT', 'KNB1-ZTERM', 'KNVV-VKORG', 'KNVV-VTWEG', 'KNVV-SPART', 'KNVV-WAERS', 'KNVV-KDGRP']
    : ['LFB1-BUKRS', 'LFB1-AKONT', 'LFB1-ZTERM', 'LFB1-ZWELS', 'LFM1-EKORG', 'LFM1-WAERS', 'LFM1-ZTERM', 'LFM1-WEBRE'];
  const crRows2 = side === 'C'
    ? [['1000', '1311000', 'Z030', '1000', '10', '00', 'JPY', '01'], ['1000', '1311000', 'Z030', '1000', '10', '00', 'JPY', '02']]
    : [['1000', '2111000', 'Z030', 'T', '1000', 'JPY', 'Z030', 'X'], ['1000', '2111000', 'Z030', 'T', '1000', 'JPY', 'Z030', 'X']];
  body.push(sheet(crHead2, crRows2));
  body.push(P([['The codes are examples - use the values of the CCBJI system.', 'i']]));
  body.push(H3('Step 3 - test run, then post'));
  body.push(...steps([
    ['Block 2: ', ['Upload a filled file', 'b'], '. Block 3: the same account group. Block 6: Test run ticked. Execute.'],
    'Each row shows "Test run OK - nothing was posted", or red lines with the reason.',
    `Untick Test run and execute. Each new record shows "Created <number> - business partner <BP number>".`,
    `Check in BP: roles ${c.roles}; address, telephone and e-mail on the BP address; company code and ${c.area}.`,
  ]));
  body.push(box(`More than one company code or ${c.area} for a new ${c.whol}`, [
    `Rows are grouped by number. A new ${c.whol} without a number is one row = one ${c.whol}. With internal numbering, create the ${c.whol} with one company code / ${c.area}, then add the others with "Change existing records" (one row each, the number filled).`,
  ]));

  // ---- 5.1 a further sales area / purchasing organisation
  body.push(H2(`5.1 A further ${c.area} for an existing ${c.whol} (COPY_FROM)`));
  body.push(P(`To extend existing ${c.whol}s to another ${c.area}, the file needs three things per row: the number, the new ${c.area} in the key columns, and where its data comes from.`));
  if (side === 'C') {
    body.push(sheet(['KNA1-KUNNR', 'KNVV-VKORG', 'KNVV-VTWEG', 'KNVV-SPART', 'COPY_FROM'], [
      ['1000045', '0803', 'Z1', 'Z0', '0801/Z1/Z0'],
      ['1000046', '0803', 'Z1', 'Z0', '0801/Z1/Z0'],
    ]));
    body.push(P('The downloaded file has more columns than these - sales office, sales group, delivering plant and the partner functions, see below. The three things above are what every row needs.'));
  } else {
    body.push(sheet(['LFA1-LIFNR', 'LFM1-EKORG', 'COPY_FROM'], [
      ['2000010', '0803', '0801'],
      ['2000011', '0803', '0801'],
    ]));
  }
  body.push(...steps([
    ['Block 1: ', ['Change existing records', 'b'], `. Block 2: Download, with the ${c.whol}s to extend. In Choose fields take the key fields of the ${c.area} (${side === 'C' ? 'KNVV-VKORG, KNVV-VTWEG, KNVV-SPART' : 'LFM1-EKORG'}) - or any field of it, the keys are added.`],
    [`The file has the key columns of the ${c.area} and, as its last column, `, ['COPY_FROM', 'c'], ` - written by the program, each row with the ${c.area} it shows${side === 'C' ? ' (sales organization/distribution channel/division)' : ''}.`],
    [`Overwrite the key columns with the new ${c.area}. Leave `, ['COPY_FROM', 'c'], ` as it is: it now says where the data of the new one comes from. (In a file of your own, type the heading `, ['COPY_FROM', 'c'], ' in row 1 by hand.)'],
    ['Block 2: ', ['Upload a filled file', 'b'], '. Test run first.'],
    `The list shows one line "... is new for this record: it is created as a copy of ..." with the number of fields and partner functions copied, and a line per value. Then post without Test run and check the new ${c.area} in BP.`,
  ]));
  body.push(BUL(`Copied are the fields of the ${c.area} (not its deletion flag) and its partner functions. Texts are not copied.`));
  body.push(BUL(`A column of the file wins over the copy: to give the new ${c.area} another value, add the column (for example ${side === 'C' ? 'KNVV-VKBUR' : 'LFM1-ZTERM'}) and fill it; ${'#CLEAR'} leaves the field empty.`));
  if (side === 'C') {
    body.push(BUL([['Sales office, sales group and delivering plant', 'b'], ' belong to an organisational unit (sales office to the sales area, sales group to the sales office, delivering plant to sales organization and distribution channel). The download therefore adds the columns ', ['KNVV-VKBUR', 'c'], ', ', ['KNVV-VKGRP', 'c'], ' and ', ['KNVV-VWERK', 'c'], ' to the file: when the new sales area is in another sales organization, type its sales office, sales group and plant there.']));
    body.push(BUL('If one of the three is only copied and is not assigned to the new sales area, the row is red and nothing is posted: "Copied from 0801/Z1/Z0, "2140" does not fit 0803/Z1/Z0 ... Give the value for 0803/Z1/Z0 in column KNVV-VKBUR (assigned: ...), or #CLEAR to leave it empty". The line lists what is assigned to the new sales area.'));
  }
  body.push(BUL(`Any other copied value that does not exist for the new ${c.area} is shown in red with its field - give the right value in a column of its own.`));
  body.push(BUL(`Nothing is copied to a ${c.area} the ${c.whol} has already (yellow line), and a ${c.area} named in COPY_FROM that the ${c.whol} does not have is an error - the list then shows which ones it has.`));
  body.push(BUL(`A row uploaded as it was downloaded copies nothing: its COPY_FROM is its own ${c.area}.`));
  body.push(BUL(`Without COPY_FROM (cell empty or column removed) the new ${c.area} needs its fields as columns of the file. When they are missing, nothing is posted and the list names each required field to add - see the box below.`));
  body.push(box('Required fields', [
    `Which fields a new ${c.area} or company code needs is decided by the field status of the account group in SAP. When one is missing, the list names it: "Required field <TABLE-FIELD> (...) is not in the file - add the column and fill it", or "... is empty - fill it". The test run shows this already; nothing is posted for that record.`,
    `This also holds when the row gives nothing at all for the new ${c.area} and no COPY_FROM, or a new company code without its reconciliation account: the program then asks SAP's check only - it does not post - and lists what SAP requires.`,
    'The list is what SAP reports. If SAP names only part of the required fields in one run, add them and run the test again.',
  ]));

  body.push(H3(`Partner functions of the new ${c.area}`));
  if (side === 'C') {
    body.push(P(['A new sales area needs its mandatory partner functions (for example sold-to party, bill-to party, payer, ship-to party and, where the account group requires it, the sales representative). The partners of the sales area copied from often do not belong to the new one: another customer that is not created there, or a personnel number SAP does not accept there. The download therefore writes the partner functions into the file, just before ', ['COPY_FROM', 'c'], ':']));
    body.push(sheet(['...', 'PARVW_01', 'GPARN_01', 'PARVW_02', 'GPARN_02', 'PARVW_03', 'GPARN_03', 'COPY_FROM'], [
      ['...', 'SP', '1000045', 'BP', '1000045', 'SH', '1000311', '0801/Z1/Z0'],
    ]));
    body.push(BUL([['PARVW_nn', 'c'], ' is the partner function, ', ['GPARN_nn', 'c'], ' its partner number. There is one pair per mandatory partner function of the customer - which ones are mandatory is read from the partner determination procedure of the account group in SAP. The cells show the partners of the sales area downloaded.']));
    body.push(BUL('For the new sales area, overwrite the partner numbers that do not belong to it - for example the ship-to party with the customer itself, the sales representative with a personnel number valid there. Leave the others as they are.'));
    body.push(BUL([['A row that gives partner functions decides them', 'b'], ': the new sales area gets exactly the partner functions of the row, and none is copied from the other sales area. The list says so: "The partner functions of ... are the ones the file gives: none is copied".']));
    body.push(BUL([['A row that gives none', 'b'], ' (all partner cells empty) gets the partner functions of the other sales area copied. A copied partner SAP does not take for the new sales area is then left out: yellow line "Partner function ... with partner ... is NOT copied to ...", with SAP\'s reason, and the copy goes on without it.']));
    body.push(BUL('A partner the row gives itself is not left out: if SAP refuses it, the line is red and nothing of the record is posted - correct the partner number and upload again. "Customer ... has not been created for sales area ..." means the partner customer has to be extended to the new sales area first; "Personnel master record ... does not exist" means SAP does not accept that personnel number as a partner - give one from the search help of the partner number in BP.'));
    body.push(BUL('If a mandatory partner function ends up without a partner, SAP refuses the record ("Mandatory partner role ... is missing" or "Fill partner ID for partner role ...") and nothing is posted.'));
    body.push(BUL('The pairs are not written when you choose partner function fields (KNVP-...) for the download yourself. A file of your own can use either layout, not both in one file.'));
  } else {
    body.push(P(['The download writes the two columns of a partner function, ', ['WYT3-PARVW', 'c'], ' and ', ['WYT3-PARTNER', 'c'], ', empty, just before ', ['COPY_FROM', 'c'], '. Fill them for a partner the new purchasing organisation needs and the copy cannot bring; left empty they change nothing.']));
    body.push(BUL([['A row that gives a partner function decides them', 'b'], ': none is copied from the other purchasing organisation then. A row that gives none gets them copied.']));
    body.push(BUL('A copied partner SAP does not take for the new purchasing organisation is left out: yellow line "Partner function ... with partner ... is NOT copied to ...", with SAP\'s reason, and the copy goes on without it. A partner the row gives itself is not left out: if SAP refuses it, the line is red and nothing of the record is posted.'));
  }
  // ---- 6 repeating example
  if (side === 'C') {
    body.push(H1('6. Example - partner functions'));
    body.push(P([['Task: ', 'b'], 'give customer 1000045 a second ship-to party in sales area 1000/10/00 and remove an old payer.']));
    body.push(...steps([
      ['Change existing records > Download. Choose fields: ', ['KNVP-PARTNER', 'c'], ' (the partner number). The keys ', ['KNVV-VKORG / VTWEG / SPART', 'c'], ', ', ['KNVP-PARVW', 'c'], ' (function), ', ['KNVP-PARZA', 'c'], ' (counter) and ACTION are added. Customer 1000045, Sales organization 1000.'],
      'The file shows the existing partner functions. Add a row with I for the new ship-to and set D on the payer to remove:',
    ]));
    body.push(sheet(['KNA1-KUNNR', 'KNVV-VKORG', 'KNVV-VTWEG', 'KNVV-SPART', 'KNVP-PARVW', 'KNVP-PARZA', 'ACTION', 'KNVP-PARTNER'], [
      ['1000045', '1000', '10', '00', 'WE', '001', 'I', '1000099'],
      ['1000045', '1000', '10', '00', 'RG', '001', 'D', '1000050'],
    ]));
    body.push(P('Use the partner function codes of the system (the language-dependent ones as shown in SAP, e.g. WE/SH for ship-to, RG/PY for payer). Upload with Test run, then without; the list shows "Entry added" and "Entry deleted".'));
  } else {
    body.push(H1('6. Example - withholding tax'));
    body.push(P([['Task: ', 'b'], 'give supplier 2000010 withholding tax type W1 with code 10 in company code 1000.']));
    body.push(...steps([
      ['Change existing records > Download. Choose fields: ', ['LFBW-WT_WITHCD', 'c'], ' (code) and ', ['LFBW-WT_SUBJCT', 'c'], ' (subject to withholding tax). The keys ', ['LFB1-BUKRS', 'c'], ', ', ['LFBW-WITHT', 'c'], ' and ACTION are added. Supplier 2000010, Company code 1000.'],
      'Add a row with I:',
    ]));
    body.push(sheet(['LFA1-LIFNR', 'LFB1-BUKRS', 'LFBW-WITHT', 'ACTION', 'LFBW-WT_WITHCD', 'LFBW-WT_SUBJCT'], [
      ['2000010', '1000', 'W1', 'I', '10', 'X'],
    ]));
    body.push(box('Exemption fields - only with a real exemption', [
      ['Leave the exemption columns (', ['LFBW-WT_EXNR', 'c'], ', ', ['WT_EXRT', 'c'], ', ', ['WT_WTEXRS', 'c'], ', ', ['WT_EXDF', 'c'], ', ', ['WT_EXDT', 'c'], ') EMPTY when the supplier has no exemption. As soon as an exemption reason, number or rate is given, SAP requires the exemption period and refuses the supplier with "Enter a valid date interval in line EXEMPT". The program checks that the period does not end before it starts.'],
    ]));
  }

  // ---- 7 bank
  const bn = side === 'C' ? '1000045' : '2000010';
  body.push(H1('7. Example - bank details'));
  body.push(P([['Task: ', 'b'], `add a new bank account to ${c.whol} ${bn} and delete the old one.`]));
  body.push(...steps([
    ['Change existing records > Download. Choose fields: ', [`${c.bank}-KOINH`, 'c'], ' (account holder). The keys ', [`${c.bank}-BANKS / BANKL / BANKN`, 'c'], ` and ACTION are added. ${c.numText} ${bn}.`],
    'Set D on the old account and add a row with I for the new one:',
  ]));
  body.push(sheet([c.num, `${c.bank}-BANKS`, `${c.bank}-BANKL`, `${c.bank}-BANKN`, 'ACTION', `${c.bank}-KOINH`], [
    [bn, 'JP', '0001123', '1234567', 'D', 'Old Holder'],
    [bn, 'JP', '0005456', '7654321', 'I', 'New Holder'],
  ]));
  body.push(...steps(['Upload with Test run, then without. The list shows "Entry added" and "Entry deleted".', `Check in BP > Payment Transactions and in ${c.disp}.`]));
  body.push(box('Bank details are kept on the business partner', [
    `In S/4HANA bank details belong to the business partner; SAP copies them to the ${c.whol}. The program writes them there. A new account is first checked against the bank master: a bank key that does not exist is refused with "Bank key ... does not exist for country ... - create the bank first (FI01)".`,
  ]));

  // ---- 8 business partner fields
  body.push(H1('8. Fields of the business partner'));
  body.push(P(`Some data exists only on the business partner and not in the ${c.whol} tables (${c.gen}, ${c.cc} ...). "Choose fields" offers it as three more parts. The data is read for the business partner the ${c.whol} is linked to; the file still carries the ${c.whol} number in ${c.num}.`));
  body.push(table([2300, 1300, W - 3600], ['Part', 'Table', 'What it holds'], [
    ['BP general data', 'BUT000', 'One value per business partner: legal form (LEGAL_ENTY), partner type (BPKIND), authorization group (AUGRP), language (BU_LANGU), date founded / liquidated (FOUND_DAT, LIQUID_DAT), location numbers, central block (XBLCK), archiving flag (XDELE), external number (BPEXT) ... For a business partner that is a person: first and last name, birth date, marital status, nationality, occupation ...'],
    ['BP identification numbers', 'BUT0ID', 'One row per number. Keys: type (TYPE) and number (IDNUMBER). Fields: institute, entry date, valid from / to, country, region. ACTION I / U / D.'],
    ['BP roles', 'BUT100', 'One row per role (RLTYP). ACTION I adds the role, D removes it. A role has no other field.'],
  ]));
  body.push(H2('8.1 Change general data of the business partner'));
  body.push(P([['Task: ', 'b'], `set the legal form and the partner type of ${c.whol} ${bn}.`]));
  body.push(...steps([
    ['Change existing records > Download. Choose fields (part "BP general data"): ', ['BUT000-LEGAL_ENTY', 'c'], ' and ', ['BUT000-BPKIND', 'c'], `. ${c.numText} ${bn}.`],
    'Overwrite the two cells (the values below are examples - take the ones of your system, F4 in BP):',
  ]));
  body.push(sheet([c.num, 'BUT000-LEGAL_ENTY', 'BUT000-BPKIND'], [[bn, '02', '0001']]));
  body.push(...steps(['Upload with Test run, then without. Check in BP > Identification (legal form) and BP > Control (partner type).']));
  body.push(H2('8.2 Add an identification number'));
  body.push(...steps([
    ['Change existing records > Download. Choose fields (part "BP identification numbers"): ', ['BUT0ID-INSTITUTE', 'c'], ' and ', ['BUT0ID-VALID_DATE_FROM', 'c'], '. The keys ', ['BUT0ID-TYPE', 'c'], ', ', ['BUT0ID-IDNUMBER', 'c'], ' and ACTION are added.'],
    'The file shows the numbers the business partner has. Add a row with I:',
  ]));
  body.push(sheet([c.num, 'BUT0ID-TYPE', 'BUT0ID-IDNUMBER', 'ACTION', 'BUT0ID-INSTITUTE', 'BUT0ID-VALID_DATE_FROM'], [
    [bn, 'BUP001', '1234567890123', 'I', 'Tax office', '2026/01/01'],
  ]));
  body.push(P('The identification type must exist in customising (BP > Identification > Identification numbers, F4 on ID type). Format the number column as Text in Excel so leading zeros stay.'));
  body.push(H2('8.3 Add a role'));
  body.push(...steps([
    ['Change existing records > Download. Choose the field ', ['BUT100-RLTYP', 'c'], ' (part "BP roles"). ACTION is added.'],
    'Add a row with I and the role:',
  ]));
  body.push(sheet([c.num, 'BUT100-RLTYP', 'ACTION'], [[bn, 'UKM000', 'I']]));
  body.push(P(`The roles a ${c.whol} needs - ${c.roles} - are added by the program itself; this part is for further roles. SAP decides whether a role may be removed - a role with data behind it is refused.`));
  body.push(box('Good to know', [
    'A field of a person (first name, birth date ...) is refused for a business partner that is an organisation, and the other way round - leave the cell empty there.',
    ['The name, the search terms and the title of the business partner are the columns of "Name and address" (', ['ADRC-NAME1', 'c'], ' ...); they are written to the business partner and the address together. ', ['BUT000-NAME_ORG1', 'c'], ' in a file is read as that column.'],
    [`The industry is changed with the industry key (`, [`${c.gen}-BRSCH`, 'c'], '), not with BUT000-IND_SECTOR.'],
    'Legal form: where SAP refuses the value, the legal form is not assigned to a legal status in CVI customising.',
    'Not part of this program: credit limits and credit segments, relationships between business partners, payment cards, further addresses of the business partner. Maintain them in BP or with SAP\'s own tools.',
  ]));

  // ---- 9 result list
  body.push(H1('9. Reading the result list'));
  body.push(table([2000, W - 2000], ['Column', 'Content'], [
    ['Status', 'Red = error, yellow = warning or not taken over, green = done, blue = information.'],
    ['Row', 'Excel row.'],
    ['Number', `${c.numText} number ("new (row n)" for a record still to be created).`],
    ['Part', `General data, Company code, ${c.org === 'Sales organization' ? 'Sales area' : 'Purchasing organization'}, Bank details ...`],
    ['Field', 'Column of the file (TABLE-FIELD).'],
    ['Value in SAP / in file', 'Old and new value.'],
    ['Message', 'What happened or what is wrong.'],
  ]));
  body.push(gap());
  body.push(table([3400, W - 3400], ['Message', 'Meaning / what to do'], [
    ['Changed / Created ... / Saved', 'Done, and confirmed: after the save the program read the record again and SAP shows the value.'],
    ['Would change (test run) / Test run OK', 'Test run - nothing was saved.'],
    ['No change - the file matches SAP', 'Nothing to do for this record.'],
    ['NOT taken over - SAP shows "..." after the save', 'Saved, but SAP did not keep this value (a field SAP derives itself, or data parked in the postprocessing desk). Check in BP and transaction MDS_PPO2.'],
    ['NOT POSTED - this record has the errors listed above', 'The program found errors before posting (red lines with row and field). Nothing was changed. Correct the cells and upload again.'],
    ['NOT POSTED - SAP refused the record ... ("SAP:" lines)', 'SAP refused the record. Its message is shown with the message number, e.g. [CVI_MAPPING 002], under the column concerned where SAP names the field.'],
    ['Column ... is missing / This file cannot be used ... as it is', 'A file not written by the program lacks columns. The list names each one; add them to row 1 or use a downloaded file.'],
    ['... is empty - a new ... needs it', 'A required cell is empty in that row. Fill it and upload the record again.'],
    ['"..." is not allowed for ... - it is not in ...', 'Value not in its check table. Look up the valid value with F4 in SAP.'],
    ['... has a value, but this row does not say which ... it belongs to', `Fill the key columns (company code, ${c.area}) in that row.`],
    ['Industry ... is made the business partner\'s standard industry', `Information: SAP derives the ${c.whol}'s industry key from the business partner's standard industry; the program sets it.`],
  ]));

  // ---- 10 scenarios
  body.push(H1('10. Test scenarios'));
  body.push(P('Run each scenario with Test run first, then without.'));
  const S = [
    ['T01', 'F4 help', 'Block 1 Create; F4 on Account group and BP grouping; F4 on File.', 'Value lists / file dialog appear.'],
    ['T02', 'Radio buttons', 'Switch block 1 and block 2.', 'Block 3 only open for Create; Choose fields and block 5 only for Download; Test run only for Upload.'],
    ['T03', 'Empty template', 'Download, fields chosen, block 5 empty.', 'Headings only; for Create the required columns are added.'],
    ['T04', 'Download data', `Download 5 ${c.whos} with general, company code and ${c.area} fields.`, `One row per ${c.whol} and company code / ${c.area}, values as in SAP.`],
    ['T05', 'Change 4 fields', 'Section 4.', `Only the changed fields listed; "Changed" and "Saved"; values visible in ${c.disp}.`],
    ['T06', 'Empty cell changes nothing', 'Empty a filled cell (or put # in it).', 'Field not listed, not changed.'],
    ['T07', '#CLEAR empties a field', 'Type #CLEAR in the cell of a filled field.', 'Test run: "Would change" with the old value and an empty new one. Posted: "Cleared"; the field is empty in SAP. No popup.'],
    ['T08', `Create ${c.whos}`, 'Section 5.', '"Created <no> - business partner <BP>"; roles, address, telephone, e-mail, company code, ' + c.area + ' in BP.'],
    ['T09', 'Several new records', 'Create 3 or more in one file.', `All created; no warning "${c.who} ##1 does not match interval of number range" or "Account group: Plausibility check failed".`],
    ['T10', 'Wrong value', 'A payment term that does not exist.', 'Red line with row and field; "NOT POSTED"; the other records are posted.'],
    ['T11', 'Leading zeros', `Key or code without its zeros (1 for 01, 8 for 0008).`, 'Accepted as the SAP value.'],
    ['T12', side === 'C' ? 'Partner functions' : 'Withholding tax', 'Section 6.', 'Entry added / deleted as in the file.'],
    ['T13', 'Bank details', 'Section 7.', 'Account added / deleted on BP and ' + c.whol + '.'],
    ['T14', 'Unknown bank key', 'Add an account with a bank key not in the bank master.', 'Red line "Bank key ... does not exist ... (FI01)"; not posted.'],
    ['T15', 'Industry key', [`Change `, [`${c.gen}-BRSCH`, 'c'], '.'], `Information line about the standard industry; new key in ${c.disp}. If SAP refuses with CVI_MAPPING 002, the industry is not assigned in CVI customising (Assign Industries).`],
    ['T16', 'Tax number', [`Change `, [`${c.gen}-STCD1`, 'c'], ' (or another tax number).'], 'Shown in BP > Identification > Tax Numbers.'],
    ['T17', 'Long text', 'Change a text, several lines in one cell.', `All lines in BP / ${c.disp}.`],
    ['T18', 'Two repeating parts', 'Choose bank and partner function fields together. (a) Change > Download. (b) Create > Download without numbers. (c) Create > Download with a number.', '(a) File written with one row per entry, no ACTION column (see T49). (b) Template written, no ACTION column. (c) File written, one row per company code / organisation with the first entry of each part; message "... sample: the first entry of each repeating part".'],
    ['T19', 'Good and bad records mixed', '10 records, 2 with errors.', '8 posted, 2 "NOT POSTED" with reasons; totals in the list title.'],
    ['T20', 'Text file', 'Save as Unicode Text (.txt), choose "Text", upload.', 'Same result as .xlsx.'],
    ['T21', 'BP general data', 'Section 8.1.', 'Legal form and partner type changed in BP; "Changed" and "Saved".'],
    ['T22', 'BP identification number', 'Section 8.2, then delete the number again with D.', 'Number added / deleted in BP > Identification.'],
    ['T23', 'BP role', 'Section 8.3.', 'Role shown in BP; "Entry added".'],
    ['T24', 'Person field on an organisation', [['BUT000-NAME_FIRST', 'c'], ' filled for a company.'], 'Red line "... is a field of a person, but this business partner is an organisation"; not posted.'],
    ['T25', 'Old files still work', 'Upload a file used before this change (e.g. with a column COUNTRY or NAME1).', 'Read exactly as before.'],
    ['T26', 'Minimum file for creation', 'Create > Download without choosing a field.', `File with the columns a new ${c.whol} needs; message "... added automatically".`],
    ['T27', 'Own file, columns missing', [`Create > Upload a file with only `, ['ADRC-NAME1', 'c'], ' and an unknown heading "Remark".'], 'One list: "Remark" is not a field; ADRC-SORT1, ADRC-COUNTRY, ADRC-LANGU missing; summary line. Nothing posted.'],
    ['T28', 'Required cell empty', `Create with an empty name, and with a company code but no reconciliation account.`, 'Red lines naming row and column; "NOT POSTED"; other records posted.'],
    ['T29', 'New company code in a change', [`Change > Upload a row with a company code the ${c.whol} does not have, without `, [`${c.cc}-AKONT`, 'c'], '.'], 'Red line "Company code ... is new ... needs its reconciliation account".'],
    ['T30', 'Change without a choice', 'Change > Download without choosing a field.', 'Message "Choose the fields for the file first".'],
    ['T31', 'Old LSMW file', 'Change > Upload a file in the layout of an LSMW object (row 1 = LSMW field names), Test run. No switch is set.', 'Columns read with their LSMW meaning (information lines); empty columns listed as ignored; a column with data that cannot be read is named with the reason.'],
    ['T32', 'LSMW file: empty cells', 'Same file, one cell of a filled field emptied.', 'No change for that field; no question is asked.'],
    ['T33', 'LSMW file: fixed values', `Upload an LSMW file that lacks a key column (${c.cc === 'KNB1' ? 'only the sales organization, no channel / division' : 'no bank country, or no purchasing organization'}) - first without, then with the fixed values on the selection screen.`, 'Without: red line "column ... is missing" and the summary naming "Fixed values". With: information line per fixed value; the records are processed.'],
    ['T34', 'Several parts in a row', 'Upload a general-data LSMW file that also carries bank details and company code data.', 'Accepted; rows without bank data add no bank account. With an ACTION column in such a file: red line "ACTION needs a file with one repeating part".'],
    ['T35', 'Fixed value twice', 'Give a fixed value for a column the file has (filled).', 'Red line "the file has the column ... already - remove the fixed value or the column". Nothing posted.'],
    ['T36', 'Communication details', [`Change > Upload `, ['ADR2-TEL_NUMBER', 'c'], ', ', ['ADR2-COUNTRY', 'c'], ' and ', ['ADR2-FLG_NOUSE', 'c'], ` for a ${c.whol}; then a row with `, ['ADR3-COUNTRY', 'c'], ' only, for a record without a fax number.'], 'First: number, country and flag changed (check in BP). Second: red line "belongs to a number the record does not have", NOT POSTED.'],
    ['T37', 'Required column without values', 'Create > Upload a file whose column ADRC-NAME1 is there but empty in every row.', 'Red line "Column ADRC-NAME1 ... has no value in any row - a new record needs it". Nothing posted.'],
    // T38 (data line / telebox written) was withdrawn on 16.12.2026: the fields are taken out, see T48
    ...(side === 'C' ? [['T39', 'Driver planning point (SAP DSD)', [`Change a driver with `, ['/DSD/RP_DRVTPLST-TPLST', 'c'], ' (or the LSMW column ', ['TPLST_01', 'c'], ') = an existing planning point; then #CLEAR.'], 'Written after the save (XD02 > DSD route planning; SE16N /DSD/RP_DRVTPLST). A driver with other planning points keeps only the file\'s; the list says which were replaced. #CLEAR removes them. Since 14.12.2026.']] : []),
    ...(side === 'C' ? [['T40', 'Risk class (SAP Credit Management)', [`Change a customer that has credit data (role UKM000) with `, ['UKMBP_CMS-RISK_CLASS', 'c'], ' (or the LSMW column ', ['RISK_CLASS', 'c'], ') = an existing risk class; download first to see the present one. Then a customer without credit data. Then the old LSMW file of UPD_RSK_CLS as it is (columns BP and RISK_CLASS).'], 'Written after the save (BP, role UKM000, tab Credit Profile; SE16N UKMBP_CMS). The list says the risk class was set by hand. For the customer without credit data: "NOT written - business partner ... has no credit management data", nothing else of the record is affected. The old file: the list says column BP was read as the customer; a business partner without a customer stops the file. Since 14.12.2026.']] : []),
    ['T41', 'Contact person names', [`Download with `, ['KNVK-PARNR', 'c'], ', ', ['KNVK-NAME1', 'c'], ' and ', ['KNVK-NAMEV', 'c'], ' chosen; change the last or first name of one contact in the file and upload. Then a file with two contacts of one record, both renamed.'], 'The fields are in Choose fields and the download shows the names. The name is changed on the contact\'s own business partner (BP), and KNVK shows it (SE16N). A row with a name and no contact number in such a file is refused; new contact persons stay a file of their own. Since 14.12.2026.'],
    ...(side === 'C' ? [['T42', 'Invoice summary (Japan, IS-JP)', [`Download with `, ['KNB1-BUKRS', 'c'], ' and the invoice summary fields chosen (', ['ISJPHIERARCHY-INVSUMROLE', 'c'], ', ', ['ISJPHIERARCHY-INVSUMPAYER', 'c'], ', ', ['ISJPHIERARCHY-MINRNR', 'c'], ', ', ['ISJPHIERARCHY-VIRTACCTNR', 'c'], ' ...). Change the IS role of one customer in one company code (P, M, C) and upload; then a recipient (M) with its payer; then a value BP would refuse (role M without payer). Then the old LSMW files of UPD_INV_SUM_BIL, UPD_BIL and ASG_VIR_ACC as they are.'], 'The download shows what BP shows (role FI Customer > company code > tab "Customer: Ctry-Spec. Enh."). After the upload BP and SE16N ISJPHIERARCHY show the new values; a change document is written as BP writes it. A value BP refuses comes back as "SAP: ..." with SAP\'s message and "NOT written". If the list says "NOT written - SAP shows ... after the save" for a correct value, send the list: the hand-over to SAP\'s interface (MAINTAIN_NON_CORE_VALUE) was built from SAP\'s documentation and has to be proven in this first test. Since 14.12.2026.']] : []),
    ['T43', 'Bank key / account without leading zeros', `Create > Upload a ${c.whol} with a bank account whose bank key and account number lost their leading zeros in Excel (e.g. 1001 for 0001001, 202108 for 0202108).`, 'Blue line "Leading zeros restored: the file\'s bank key 1001 / account 202108 is read as 0001001 / 0202108"; the record is posted with the full key and number. The bank key is restored when exactly one bank of that country fits; the account number only when the country demands an exact length for account numbers (OY17 / table T005). Otherwise the value goes as the file has it - format the columns as text in Excel. Before 15.12.2026: "Bank key 1001 does not exist for country JP".'],
    ['T44', 'Leading zeros - the Excel file', 'Download a template (Create) and a file (Change). In Excel, type values with leading zeros into empty cells and change existing ones: a bank key 0001001, an account number 0202108, a postal code 01067, a telephone number 0312345678, a code 01. Save and upload.', 'Every cell and column of the downloaded file is in the text format: the values keep their zeros in Excel (a small green corner "number stored as text" is normal) and arrive in SAP as typed. Since 15.12.2026; before, a cell that was typed into lost its zeros.'],
    ['T45', 'Leading zeros - change', `Change > Upload a file in which values of an existing ${c.whol} are written without their leading zeros (not text: postal code, telephone number, a company code or sales area key, a bank account of the record).`, 'Nothing is changed for these cells. Blue line at the end per column: "... value(s) of the file are SAP\'s value without its leading zeros (row ...: "600001" for "0600001") - read as SAP\'s value, nothing changed". A key written without zeros names the entry the record has (no "does not exist", no second entry). Before 15.12.2026 the shortened value overwrote SAP\'s in fields without a check table.'],
    ['T46', 'Leading zeros - new values', `Create > Upload a ${c.whol} with a postal code without its leading zero for a country with a fixed postal code length (e.g. DE: 1067 for 01067), and codes without zeros (region 1, payment terms 1, a control key 2 for a bank account in JP).`, 'Codes with a check table are filled up as before (region 01, payment terms 0001); blue lines "Leading zeros restored: ..." for the postal code and the control key. A new telephone number, PO box or other free field without leading zeros is taken as the file has it - SAP has no rule to restore it; keep the file in the text format (T44).'],
    ['T47', 'List in Japanese', 'Log on in Japanese (JA) and run an upload in test mode with a file that has errors and changes; then the same logged on in English.', 'Logged on in Japanese the part names (column 区分), the row label of a new record (新規 (行 2)), the title line and every message of the list are Japanese; lines starting "SAP:" carry SAP\'s own text in Japanese followed by the program\'s hint in Japanese. Logged on in English everything is English as before. The Japanese wording is listed in CCBJI_List_Texts_EN_JA.xlsx for review. Since 15.12.2026; before, only the selection screen and the column headings were Japanese.'],
    ['T48', 'Data line fields taken out', `Open Choose fields and look for ADRC-EXTENSION1, ADRC-EXTENSION2 and the fields DATLT / TELTX of the ${c.whol}. Then upload a file that still has a column ADRC-EXTENSION1 - once empty in every row, once with a value.`, 'The four fields are not offered. A saved variant that had them writes its file without them. The empty column is ignored (information line); with a value the file is refused and the line says "... is not maintained by this program any more. The \"data line\" fields of the old address screen are discontinued in S/4HANA ...". Taken out on CCBJI\'s decision of 16.12.2026.'],
    ['T49', 'Change: download with several repeating parts', `Change > Download for two or three ${c.whol}s with fields of bank details and of partner functions chosen together (and once with all fields). Upload the file unchanged in test mode; then change one bank field and one partner in it and upload productively.`, 'The file is written - no message "Fields of one repeating part per file only". It has one row per entry: a row with a bank account has the partner function cells empty and the other way round; the status line ends "- one row per entry ...". It has no ACTION column. The unchanged file gives "No change - the file matches SAP" for every record; the changed cells are posted and nothing else. To delete an entry, download that one part alone (file with ACTION column). Since 16.12.2026.'],
    ['T51', `Further ${c.area} with COPY_FROM`, `Section 5.1: a change file of number, new ${c.area} and COPY_FROM for two ${c.whol}s. Test run, then post. Then: (a) the same file again; (b) COPY_FROM naming a ${c.area} the ${c.whol} does not have; (c) the file without the COPY_FROM column; (d) a downloaded file uploaded unchanged${side === 'C' ? '; (e) a new sales area in another sales organization with the columns KNVV-VKBUR / VKGRP / VWERK left as downloaded, then with the values of the new sales area' : ''}.`, `Test run and posting show "... is created as a copy of ..." and "Saved"; the new ${c.area} is in BP with the data and partner functions of the other. (a) yellow "... already - nothing is copied", nothing changes. (b) red line with the ${c.area}s the record has. (c) "The file has key columns only ..." with the way to add a ${c.area}. (d) "Nothing to change", no error.${side === 'C' ? ' (e) first red lines that name the column and list what is assigned to the new sales area; with the right values the test run is OK.' : ''}`],
    ['T52', 'Required field not in the file', `Change > Upload, test run: (a) a row that adds a new ${c.area} with some of its fields but without one the account group requires; (b) a row with a new ${c.area}, another field of the ${c.whol} and an empty COPY_FROM; (c) a row with a new company code without its reconciliation account.`, 'Red line on each missing field: "Required field <TABLE-FIELD> (...) is not in the file - add the column and fill it", followed by SAP\'s own message. Nothing is posted - also not without Test run. With the columns added and filled the row goes through.'],
    ['T53', `Partner functions of a new ${c.area} - copied`, `Section 5.1: extend a ${c.whol} whose ${c.area} to copy from has partner functions with partners that are not valid for the new ${c.area}${side === 'C' ? ' (ship-to parties that are not created there, a personnel number)' : ''}. Empty all partner cells of the row. Test run, then post.`, `"... is created as a copy of ... Copied: n field(s) and n partner function(s)". Yellow line per partner that does not fit: "Partner function ... with partner ... is NOT copied to ...: SAP does not take the partner there. SAP: ...". If no mandatory partner function is left without a partner the record is posted, and BP shows the new ${c.area} with the other partner functions. If one is, SAP refuses the record with a red line that names the partner function - then use T54.`],
    ['T54', `Partner functions of a new ${c.area} - from the file`, side === 'C'
      ? 'Section 5.1: download a change file with the sales area keys for a customer. Check the pairs PARVW_01 / GPARN_01 ... before COPY_FROM. Overwrite the sales area with a new one and give partners valid there (ship-to party = the customer itself, sales representative = a personnel number from the search help in BP). Test run, then post. Then: (a) leave a partner that is not created in the new sales area; (b) upload the downloaded file unchanged.'
      : 'Section 5.1: download a change file with the purchasing organisation for a supplier. Check the columns WYT3-PARVW and WYT3-PARTNER before COPY_FROM. Overwrite the purchasing organisation with a new one and give a partner function with its partner. Test run, then post. Then upload the downloaded file unchanged.',
      side === 'C'
      ? 'The file has one pair per mandatory partner function, filled. Test run and posting: "Copied: n field(s); texts are not copied. The partner functions of ... are the ones the file gives: none is copied", then "Saved"; BP shows exactly the partner functions of the row. (a) red line "Customer ... has not been created for sales area ..." with the advice to create it there first or to name another partner; nothing is posted. (b) "Nothing to change", no error.'
      : 'The two columns are in the file, empty. Test run and posting: "The partner functions of ... are the ones the file gives: none is copied", then "Saved"; BP shows the partner function of the row. Unchanged file: "Nothing to change", no error.'],
    ['T55', 'Long message in the result list', 'Run T53 or T54 (a) and read the yellow / red lines of the partner functions.', 'A message longer than the cell goes on in the next line(s), each beginning with "... "; status, row, number and field are repeated on those lines. No message ends in the middle of a word or number.'],
    ['T50', 'Program version', 'Start the transaction and look below the File block.', 'The line "Program version 24.12.2026/3" is shown (Japanese logon: the same line in Japanese). If it is missing or older, stop: the system runs an earlier version of the program.'],
  ];
  body.push(table([700, 2000, 3300, W - 6000], ['ID', 'Scenario', 'Steps', 'Expected result'], S));

  // ---- 10 prerequisites
  body.push(H1('11. Prerequisites'));
  body.push(BUL(`CVI customising: each ${c.whol} account group has a BP grouping and roles assigned (Customer/Vendor Integration > Business Partner Settings). Otherwise creation stops with a message naming the account group.`));
  body.push(BUL('Bank keys used in the file exist in the bank master (FI01 / FI03).'));
  body.push(BUL(`Industry keys: CVI customising "Assign Industries" assigns a business partner industry to each industry key used.`));
  body.push(BUL(`Authorisation to maintain business partners with the ${c.whol} roles in the company codes and organisations used.`));
  body.push(BUL([['The current version of the program is active in the test system: the selection screen shows ', ''], ['Program version 24.12.2026/3', 'c'], ['.', '']]));
  return body;
}

function makeDoc(side) {
  const c = SIDES[side];
  return new Document({
    creator: 'Diligent Consulting',
    title: `CCBJI ${c.who} Master - Functional Test Guide`,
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
        children: [t(`CCBJI ${c.who} Master - Test Guide   |   Page `, { size: 16, color: '808080' }),
          new TextRun({ children: [PageNumber.CURRENT], font: FONT, size: 16, color: '808080' })] })] }) },
      children: build(side),
    }],
  });
}

(async () => {
  for (const side of ['C', 'V']) {
    numInst = 0;
    const buf = await Packer.toBuffer(makeDoc(side));
    fs.writeFileSync(__dirname + '/' + SIDES[side].file, buf);
    console.log('written', SIDES[side].file);
  }
})();
