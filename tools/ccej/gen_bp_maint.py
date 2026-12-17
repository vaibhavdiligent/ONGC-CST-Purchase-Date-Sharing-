"""Generates the two CCEJ master data programs from one source.

    python3 tools/ccej/gen_bp_maint.py

The source is tools/ccej/bp_maint/*.abap, joined in name order. The
customer and the supplier program differ only in the values substituted
below; everything else is the same code, which branches on GC_SIDE where the
two masters differ. Edit the parts, never the generated programs - the
audits compare them with what this script produces.
"""
import glob, json, os, sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
PARTS = sorted(glob.glob(os.path.join(ROOT, 'tools', 'ccej', 'bp_maint', '*.abap')))

# The Japanese texts of the list, the part names and the messages (CCBJI, M4R, 15.12.2026: "translation not
# maintained for the output fields and messages"): tools/ccej/texts_ja.json, put into the programs by
# abap_texts.apply - see there.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import abap_texts                                                               # noqa: E402
JA_TEXTS = json.load(open(os.path.join(ROOT, 'tools', 'ccej', 'texts_ja.json'), encoding='utf-8'))

SIDES = {
    # CCBJI's report convention /CCBJI/R<U|D><module><submodule>R_<name>, as in
    # /CCBJI/RUSDSLSR_LSA_UPLOAD: U for a report that updates, SD or MM, MD for
    # master data. abapGit writes the namespace slashes as # in the file name.
    'C': dict(PROG='/ccbji/rusdmdr_cust_bp_maint', PROGU='/CCBJI/RUSDMDR_CUST_BP_MAINT',
              FILE='#ccbji#rusdmdr_cust_bp_maint', FILEBASE='CUST_BP_MAINT', SIDE='C',
              NUMTYPE='kunnr', ORGTYPE='vkorg', KTOTYPE='ktokd', KTOFLD='kna1-ktokd',
              TITLE='Customer Master - Dynamic Download / Upload', MODULE='SD',
              TCODE='/CCBJI/RUSDMD_CUSBP', TTEXT='Customer master download / upload',
              WHAT1='customer',
              NUMTEXT='Customer', ORGTEXT='Sales organization', WHO='Which customers (download)'),
    'V': dict(PROG='/ccbji/rummmdr_vend_bp_maint', PROGU='/CCBJI/RUMMMDR_VEND_BP_MAINT',
              FILE='#ccbji#rummmdr_vend_bp_maint', FILEBASE='VEND_BP_MAINT', SIDE='V',
              NUMTYPE='lifnr', ORGTYPE='ekorg', KTOTYPE='ktokk', KTOFLD='lfa1-ktokk',
              TITLE='Supplier Master - Dynamic Download / Upload', MODULE='MM',
              TCODE='/CCBJI/RUMMMD_VENBP', TTEXT='Supplier master download / upload',
              WHAT1='supplier',
              NUMTEXT='Supplier', ORGTEXT='Purchasing organization', WHO='Which suppliers (download)'),
}


def lsmw(side):
    """The LSMW column names of one side, as ABAP lines (tools/ccej/lsmw_names.json)."""
    d = json.load(open(os.path.join(ROOT, 'tools', 'ccej', 'lsmw_names.json'), encoding='utf-8'))[side]
    q = lambda s: '`' + s.replace('`', '``') + '`'
    ind = '      '
    alias = [f'{ind}( alias = {q(a)} name = {q(n)} )' for a, n in d['alias'].items()]
    note = []
    for n, c in d['note'].items():
        code, _, tgt = c.partition(':')
        note.append(f'{ind}( name = {q(n)} code = {q(code)} tgt = {q(tgt)} )')
    skip = [f'{ind}( {q(n)} )' for n in d['skip']]
    return dict(LSMWALIAS='\n'.join(alias), LSMWNOTE='\n'.join(note), LSMWSKIP='\n'.join(skip))


def source(side):
    v = dict(SIDES[side], **lsmw(side))
    out = '\n'.join(open(p, encoding='utf-8').read().rstrip('\n') + '\n' for p in PARTS)
    for k, val in v.items():
        out = out.replace('@@' + k + '@@', val)
    left = [l for l in out.split('\n') if '@@' in l]
    if left:
        sys.exit(f'unreplaced placeholder: {left[0]}')
    return abap_texts.apply(out, JA_TEXTS)


def source_en(side):
    """The program as the parts give it, before the Japanese texts are put in (audit_texts_ja.py)."""
    v = dict(SIDES[side], **lsmw(side))
    out = '\n'.join(open(p, encoding='utf-8').read().rstrip('\n') + '\n' for p in PARTS)
    for k, val in v.items():
        out = out.replace('@@' + k + '@@', val)
    return out


# ---- the text elements, English and Japanese ---------------------------------
# CCBJI, 09.12.2026: "logged in JA - translations are not maintained". Every
# text of the selection screen, of the field popup and of the log's headings
# is a text element with its Japanese translation; the program's source has
# the English text as a literal beside the symbol ('...'(008)), which is what
# is shown where a symbol is not maintained. The messages of the log itself
# are English text in the source and are not translated here.
JA_SIDE = {'C': dict(TITLE='得意先マスタ - 動的ダウンロード／アップロード', NUMTEXT='得意先', ORGTEXT='販売組織',
                     WHO='対象得意先（ダウンロード）', TTEXT='得意先マスタ ダウンロード／アップロード'),
           'V': dict(TITLE='仕入先マスタ - 動的ダウンロード／アップロード', NUMTEXT='仕入先', ORGTEXT='購買組織',
                     WHO='対象仕入先（ダウンロード）', TTEXT='仕入先マスタ ダウンロード／アップロード')}


def texts(side):
    """[(type, key, English, Japanese)] - type R title, I text symbol, S selection text."""
    v, j = SIDES[side], JA_SIDE[side]
    out = [('R', '', v['TITLE'], j['TITLE'])]
    out += [('I', k, e, t) for k, e, t in (
        ('001', 'Create or change', '登録または変更'),
        ('002', 'Download or upload', 'ダウンロードまたはアップロード'),
        ('003', 'New records (create only)', '新規レコード（登録時のみ）'),
        ('004', 'Fields in the file', 'ファイルの項目'),
        ('005', v['WHO'], j['WHO']),
        ('006', 'Upload', 'アップロード'),
        ('007', 'File', 'ファイル'),
        ('008', 'Choose fields', '項目選択'),
        ('009', '&1 field(s) chosen - the keys are added automatically', '&1 項目選択済み - キー項目は自動的に追加されます'),
        ('010', 'None chosen - the file gets what a new record needs', '未選択 - 新規登録に必要な項目が出力されます'),
        ('011', '&1 chosen - keys and required fields are added', '&1 項目選択済み - キー項目と必須項目が追加されます'),
        ('012', 'Choose the fields for the file', 'ファイルに出力する項目の選択'),
        ('013', 'Part', '区分'),
        ('014', 'Field', '項目'),
        ('015', 'Description', '説明'),
        ('016', 'Creation needs an account group', '登録には勘定グループが必要です'),
        ('017', 'Choose the fields for the file first', '先にファイルの項目を選択してください'),
        ('018', 'Give a file name - F4 opens the file dialog', 'ファイル名を入力してください（F4 でファイル選択）'),
        ('019', 'Excel chosen - the file name must end in .xlsx', 'Excel 選択時、ファイル名の拡張子は .xlsx にしてください'),
        ('020', 'Text chosen - the file name must end in .txt', 'テキスト選択時、ファイル名の拡張子は .txt にしてください'),
        ('021', 'Select the file to upload', 'アップロードするファイルの選択'),
        ('022', 'That path is longer than 255 characters - move the file to a shorter path',
         'パスが 255 文字を超えています - ファイルを短いパスに移動してください'),
        ('023', 'That path is longer than 255 characters - pick a shorter folder',
         'パスが 255 文字を超えています - 短いフォルダを選択してください'),
        ('024', 'Nothing to report', '表示するメッセージはありません'),
        ('025', 'The file has no data rows - row 1 holds the field names, the data starts in row 2',
         'ファイルにデータ行がありません - 1 行目は項目名、データは 2 行目からです'),
        ('026', 'The partner columns of the file cannot be read - nothing was posted',
         'ファイルの取引先機能の列を読み込めません - 転記は行われていません'),
        ('027', 'A fixed value of the selection screen cannot be used - nothing was posted',
         '選択画面の固定値を使用できません - 転記は行われていません'),
        ('028', 'The file cannot be used as it is - nothing was posted. See what is missing or unknown below',
         'このファイルはそのままでは使用できません - 転記は行われていません。不足・不明な項目は下記を参照してください'),
        ('029', 'The contact person columns of the file cannot be read - nothing was posted',
         'ファイルの取引先担当者の列を読み込めません - 転記は行われていません'),
        ('030', 'The master data could not be read - nothing was posted',
         'マスタデータを読み込めません - 転記は行われていません'),
        ('031', 'Creation needs a BP grouping', '登録には BP グルーピングが必要です'),
        ('032', 'Records at most must be 1 or more', '最大レコード数は 1 以上にしてください'),
        ('033', 'Give the numbers or business partners too - company code and organization only limit their entries',
         '番号またはビジネスパートナも指定してください - 会社コードと組織は出力する明細を絞り込むだけです'),
        ('034', 'The business partner column (BP) of the file cannot be read - nothing was posted',
         'ファイルのビジネスパートナの列 (BP) を読み込めません - 転記は行われていません'),
        ('035', 'Program version &1', 'プログラムバージョン &1'),
        ('040', 'Status', 'ステータス'),
        ('041', 'Row', '行'),
        ('042', 'Number', '番号'),
        ('043', 'Value in SAP', 'SAP の値'),
        ('044', 'Value in file', 'ファイルの値'),
        ('045', 'Type', 'タイプ'),
        ('046', 'Message', 'メッセージ'))]
    out += [('S', k, e, t) for k, e, t in (
        ('P_CRT', 'Create new records', '新規レコードを登録'),
        ('P_CHG', 'Change existing records', '既存レコードを変更'),
        ('P_DOWN', 'Download a file', 'ファイルをダウンロード'),
        ('P_UP', 'Upload a filled file', '入力済みファイルをアップロード'),
        ('P_KTOGR', 'Account group', '勘定グループ'),
        ('P_BPGRP', 'BP grouping', 'BP グルーピング'),
        ('S_FLD', 'Chosen fields', '選択済み項目'),
        ('P_TLANG', 'Language of texts', 'テキストの言語'),
        ('S_NUM', v['NUMTEXT'], j['NUMTEXT']),
        ('S_BP', 'Business partner', 'ビジネスパートナ'),
        ('S_BUKRS', 'Company code', '会社コード'),
        ('S_ORG', v['ORGTEXT'], j['ORGTEXT']),
        ('P_MAX', 'Records at most', '最大レコード数'),
        ('P_TEST', 'Test run (nothing is posted)', 'テスト実行（転記なし）'),
        ('S_CONST', 'Fixed values (FIELD=VALUE)', '固定値（項目=値）'),
        ('P_FILE', 'File', 'ファイル'),
        ('P_XLSX', 'Excel (.xlsx)', 'Excel 形式（.xlsx）'),
        ('P_TXT', 'Text, tab-separated (.txt)', 'テキスト、タブ区切り（.txt）'))]
    for typ, k, e, t in out:
        assert len(e) <= (30 if typ == 'S' else 132) and len(t) <= (30 if typ == 'S' else 132), (k, e, t)
    return out


def _pool(side, lang):
    """The text pool of one language as abapGit items. A translation may be as long as the original's
    reserved length: that length is the longer of the two texts."""
    items = []
    for typ, k, e, t in texts(side):
        txt = e if lang == 'E' else t
        ln = max(len(e), len(t))
        # A selection text: abapGit keeps the first 8 characters of the text pool entry (the
        # dictionary flag and filler) in an element SPLIT and the text itself in ENTRY; without
        # SPLIT they are blank, which is a text of the program's own. LENGTH counts them
        # (ZCL_ABAPGIT_OBJECTS_PROGRAM=>ADD_TPOOL / READ_TPOOL, read 09.12.2026). Until then
        # ENTRY was written as 'D       .<text>' - imported, the screen would have shown that.
        if typ == 'S':
            ln += 8
        key = f'     <KEY>{k}</KEY>\n' if k else ''
        txt = txt.replace('&', '&amp;').replace('<', '&lt;').replace('>', '&gt;')
        items.append(f'    <item>\n     <ID>{typ}</ID>\n{key}     <ENTRY>{txt}</ENTRY>\n     <LENGTH>{ln}</LENGTH>\n    </item>')
    return items


def xml(side):
    v = SIDES[side]
    ja = '\n'.join('  ' + l for it in _pool(side, 'J') for l in it.split('\n'))
    return ('<?xml version="1.0" encoding="utf-8"?>\n'
            '<abapGit version="v1.0.0" serializer="LCL_OBJECT_PROG" serializer_version="v1.0.0">\n'
            ' <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">\n'
            '  <asx:values>\n'
            '   <PROGDIR>\n'
            f'    <NAME>{v["PROGU"]}</NAME>\n'
            '    <STATE>A</STATE>\n    <DTEFPS>U</DTEFPS>\n    <UCCHECK>X</UCCHECK>\n'
            '    <SUBC>1</SUBC>\n    <RSTAT>K</RSTAT>\n    <FIXPT>X</FIXPT>\n'
            '   </PROGDIR>\n'
            '   <TPOOL>\n' + '\n'.join(_pool(side, 'E')) + '\n   </TPOOL>\n'
            '   <I18N_TPOOL>\n    <item>\n     <LANGUAGE>J</LANGUAGE>\n     <TEXTPOOL>\n' + ja +
            '\n     </TEXTPOOL>\n    </item>\n   </I18N_TPOOL>\n'
            '  </asx:values>\n'
            ' </asx:abap>\n'
            '</abapGit>\n')


def tran_file(side):
    return SIDES[side]['TCODE'].lower().replace('/', '#') + '.tran.xml'


def tran_xml(side):
    v = SIDES[side]
    assert len(v['TCODE']) <= 20 and len(v['PROGU']) <= 30 and len(v['TTEXT']) <= 36, v
    assert len(JA_SIDE[side]['TTEXT']) <= 36, JA_SIDE[side]
    return ('<?xml version="1.0" encoding="utf-8"?>\n'
            '<abapGit version="v1.0.0" serializer="LCL_OBJECT_TRAN" serializer_version="v1.0.0">\n'
            ' <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">\n'
            '  <asx:values>\n'
            '   <TSTC>\n'
            f'    <TCODE>{v["TCODE"]}</TCODE>\n'
            f'    <PGMNA>{v["PROGU"]}</PGMNA>\n'
            '    <DTEFPS>U</DTEFPS>\n'
            '    <CINFO>00000000000000000010000000000000</CINFO>\n'
            '   </TSTC>\n'
            '   <TSTCC>\n'
            f'    <TCODE>{v["TCODE"]}</TCODE>\n'
            '    <S_WEBGUI>1</S_WEBGUI>\n'
            '    <S_EASYWEB>0</S_EASYWEB>\n'
            '    <S_SERVICE>0</S_SERVICE>\n'
            '   </TSTCC>\n'
            '   <TSTCT>\n'
            f'    <TCODE>{v["TCODE"]}</TCODE>\n'
            f'    <TTEXT>{v["TTEXT"]}</TTEXT>\n'
            '   </TSTCT>\n'
            # the transaction text in Japanese (ZCL_ABAPGIT_OBJECT_TRAN=>DESERIALIZE_TEXTS reads
            # I18N_TPOOL as a table of TSTCT and sets the transaction code itself)
            '   <I18N_TPOOL>\n    <TSTCT>\n     <SPRSL>J</SPRSL>\n'
            f'     <TTEXT>{JA_SIDE[side]["TTEXT"]}</TTEXT>\n'
            '    </TSTCT>\n   </I18N_TPOOL>\n'
            '  </asx:values>\n'
            ' </asx:abap>\n'
            '</abapGit>\n')


def main():
    for side, v in SIDES.items():
        base = os.path.join(ROOT, 'src', v['FILE'])
        open(base + '.prog.abap', 'w', encoding='utf-8').write(source(side))
        open(base + '.prog.xml', 'w', encoding='utf-8').write(xml(side))
        tran = os.path.join(ROOT, 'src', tran_file(side))
        open(tran, 'w', encoding='utf-8').write(tran_xml(side))
        print('wrote', base + '.prog.abap', len(source(side).split('\n')), 'lines')


if __name__ == '__main__':
    main()
