# Support Fee – Japanese texts (review list)

Japanese texts delivered in `SUPPORTFEE_abapGit.zip` (language J). They are translated from the English/BW terms by the developer and **must be reviewed by a Japanese key user** before go-live. Corrections can be made directly in the system with SE63 (or sent back to the developer for the ZIP).

If the abapGit version in the system does not import translations, enter these texts with **SE63** (*Translation → ABAP Objects → Short Texts*), source language English, target language Japanese:

| Object | SE63 object type | Name |
|---|---|---|
| Program title, text symbols, selection texts | `RPT4` (text elements) | `/CCBJI/RUFIGLR_SUPPFEE_REP` |
| Messages | `MESS` | `/CCBJI/MC_SUPFEE` + number |
| Transaction | `TRAN` | `/CCBJI/SUPPFEE_REP` |
| Data element | `DTEL` | `/CCBJI/RTR_TOT` |
| Domain | `DOMA` | `/CCBJI/RTR_TOT` |
| Structures | `TABT` | `/CCBJI/S_SUPFEE_RESULT`, `_MONTH`, `_AUDIT` |

Not translated on purpose: the calculation rule values (FI-GL, FI-GL-CC, COPA-GL, COPA-GL-CC, RPP Category-GL, BAC & Channel, Channel). They appear as values in the *Calculation rules* column and stay the same in every language, as in BW. The field descriptions of the structures are translated too (below). They are the headings of the columns that are hidden by default. abapGit may not import field-level translations; if hidden columns still show English names in a JA logon, enter these texts in SE63 (object type `TABT`, or *Translation → ABAP Objects → Short Texts → Dictionary → Table field texts*).

## Program `/CCBJI/RUFIGLR_SUPPFEE_REP`

| Type | Key | English | Japanese |
|---|---|---|---|
| Title | | Accounts PL support fee calculation | アカウントPL サポートフィー計算 |
| Text symbol | 001 | Condition | 条件 |
| Text symbol | 002 | Slip type | 伝票タイプ |
| Text symbol | 003 | Data Source | データソース |
| Text symbol | 004 | FI Document Number | FI伝票番号 |
| Text symbol | 005 | COPA Document Number | COPA伝票番号 |
| Text symbol | 006 | Cost | 費用 |
| Text symbol | 007 (not used since 23.12.2026) | Account code | 勘定コード |
| Text symbol | 008 | Account code name | 勘定コード名 |
| Text symbol | 009 | Profit center | 利益センタ |
| Text symbol | 010 | Profit center name | 利益センタ名 |
| Text symbol | 011 | RPP Category | RPPカテゴリ |
| Text symbol | 012 | RPP Category name | RPPカテゴリ名 |
| Text symbol | 013 | Bottler Account C | ボトラーアカウントコード |
| Text symbol | 014 | Bottler Account name | ボトラーアカウント名 |
| Text symbol | 015 (not used since 23.12.2026) | RPP Channel | RPPチャネル |
| Text symbol | 016 | RPP Channel name | RPPチャネル名 |
| Text symbol | 017 | Calculation rules | 計算ルール |
| Text symbol | 018 | Application Incidence% | 適用率(%) |
| Text symbol | 019 | Support G/L | サポートG/L勘定 |
| Text symbol | 020 | Support G/L Text | サポートG/L勘定テキスト |
| Text symbol | 021 | MIRAI medium classification C | MIRAI中分類コード |
| Text symbol | 022 | MIRAI medium category | MIRAI中分類 |
| Text symbol | 023 | MIRAI medium classification C | MIRAI中分類コード |
| Text symbol | 024 | MIRAI medium category | MIRAI中分類 |
| Text symbol | 025 | Support fee | サポートフィー |
| Text symbol | 026 | FI-GL | FI-GL |
| Text symbol | 027 | RPP Category-GL | RPP Category-GL |
| Text symbol | 028 | BAC & Channel | BAC & Channel |
| Text symbol | 029 | Channel | Channel |
| Text symbol | 030 | COPA-GL | COPA-GL |
| Text symbol | 036 | Copa Cost | COPA費用 |
| Text symbol | 037 | COPA Support calculations | COPAサポート計算 |
| Text symbol | 043 | Support fee Cost | サポートフィー費用 |
| Text symbol | 045 | Item Text | 明細テキスト |
| Text symbol | 048 | FI-GL-CC | FI-GL-CC |
| Text symbol | 049 | COPA-GL-CC | COPA-GL-CC |
| Text symbol | L00 | Run log | 実行ログ |
| Text symbol | L01 | GH document without valid original document | 有効な元伝票のないGH伝票 |
| Text symbol | L02 | Profitability segment with differing CE4JP00 rows | CE4JP00の行が異なる収益性セグメント |
| Text symbol | L03 | Several mapping rows for account and source | 勘定とソースのマッピング行が複数 |
| Text symbol | L04 | Lines not selected: no mapping row for account and source | 未選択の明細: 勘定とソースのマッピング行なし |
| Text symbol | L05 | Lines not selected: not assigned to FI, no segment for COPA | 未選択の明細: FI未割当、COPAセグメントなし |
| Text symbol | L10 | Type | 種類 |
| Text symbol | L11 | Log entry | ログ内容 |
| Text symbol | L12 | Key 1 | キー1 |
| Text symbol | L13 | Key 2 | キー2 |
| Text symbol | L14 | Count | 件数 |
| Text symbol | T01 | Technical settings | 技術設定 |
| Selection text | P_RYEAR | Fiscal Year | 会計年度 |
| Selection text | P_POPER | Posting Period | 転記期間 |
| Selection text | P_BUKRS | Company Code | 会社コード |
| Selection text | S_BLART | Document Type | 伝票タイプ |
| Selection text | S_RACCT | G/L Account | G/L勘定 |
| Selection text | S_KOSTL | Cost Center | 原価センタ |
| Selection text | S_CHANNL | RPP Channel | RPPチャネル |
| Selection text | S_RPPCAT | RPP Category | RPPカテゴリ |
| Selection text | S_BAC | Bottler Account Code | ボトラーアカウントコード |
| Selection text | RB_SUMM | Summary | サマリ |
| Selection text | RB_DET | Detail | 明細 |
| Selection text | RB_MON | Monthly report | 月次レポート |
| Selection text | RB_AUD | JC audit report | JC監査レポート |
| Selection text | P_LOG | Show run log | 実行ログを表示 |

## Message class `/CCBJI/MC_SUPFEE`

| No. | English | Japanese |
|---|---|---|
| 000 | &1&2&3&4 | &1&2&3&4 |
| 001 | Invalid period | 無効な期間です |
| 002 | Company code &1 does not exist | 会社コード &1 は存在しません |
| 003 | No authorization for company code &1 | 会社コード &1 の権限がありません |
| 004 | TVARVC variable &1 is not maintained | TVARVC 変数 &1 が保守されていません |
| 005 | G/L account &1 is not in the support fee mapping table | G/L勘定 &1 はサポートフィーのマッピングテーブルにありません |
| 006 | No data found for the selection | 選択条件に該当するデータがありません |
| 007 | Detail list shows &1 of &2 rows (increase Maximum records to see more) | 明細リストは &2 行中 &1 行を表示しています（全件表示には最大件数を増やしてください） |
| 008 | Error in generating ALV | ALVの生成でエラーが発生しました |
| 009 | Invalid Channel &1 | 無効なチャネル &1 |
| 010 | Invalid Bottler Account Code &1 | 無効なボトラーアカウントコード &1 |
| 011 | Invalid RPP Category &1 | 無効なRPPカテゴリ &1 |
| 012 | Database procedure error: &1&2&3&4 | データベースプロシージャエラー: &1&2&3&4 |
| 013 | Run log has &1 entries (see run log list) | 実行ログに &1 件のエントリがあります（実行ログ一覧を参照） |
| 014 | TVARVC &1 not maintained - default document types used | TVARVC &1 が未保守のため、既定の伝票タイプを使用します |
| 015 | Maximum records must be greater than zero | 最大件数には0より大きい値を指定してください |
| 016 | Run log has no entries | 実行ログにエントリはありません |
| 017 | RPP channel &1 has no master data entry - filter is still applied | RPPチャネル &1 はマスタデータにありません（フィルタは適用されます） |
| 018 | RPP category &1 has no master data entry - filter is still applied | RPPカテゴリ &1 はマスタデータにありません（フィルタは適用されます） |
| 019 | Bottler account code &1 has no master data entry - filter still applied | ボトラーアカウントコード &1 はマスタデータにありません（フィルタは適用されます） |

## Dictionary and transaction

| Object | Field | English | Japanese |
|---|---|---|---|
| Transaction `/CCBJI/SUPPFEE_REP` | Text | Accounts PL support fee calculation | アカウントPL サポートフィー計算 |
| Data element `/CCBJI/RTR_TOT` | Description | Support fee total amount | サポートフィー合計金額 |
| | Heading | Amount | 金額 |
| | Short / medium label | Amount | 金額 |
| | Long label | Support fee amount | サポートフィー金額 |
| Domain `/CCBJI/RTR_TOT` | Description | Support fee total amount (whole currency units) | サポートフィー合計金額（通貨単位の整数） |
| Structure `/CCBJI/S_SUPFEE_RESULT` | Description | Support fee result line (Summary / Detail) | サポートフィー結果行（サマリ／明細） |
| Structure `/CCBJI/S_SUPFEE_MONTH` | Description | Support fee monthly report line | サポートフィー月次レポート行 |
| Structure `/CCBJI/S_SUPFEE_AUDIT` | Description | Support fee JC audit report line | サポートフィーJC監査レポート行 |

## Structure field descriptions (headings of hidden columns)

| Structure | Field | English | Japanese |
|---|---|---|---|
| `/CCBJI/S_SUPFEE_RESULT` | BLART | Document type | 伝票タイプ |
| `/CCBJI/S_SUPFEE_RESULT` | SOURCE | Data source (FI / COPA) | データソース（FI／COPA） |
| `/CCBJI/S_SUPFEE_RESULT` | EXPENSE_GL | Expense G/L account | 費用G/L勘定 |
| `/CCBJI/S_SUPFEE_RESULT` | EXPGL_TXT | Expense G/L account text | 費用G/L勘定テキスト |
| `/CCBJI/S_SUPFEE_RESULT` | RPPCAT | RPP category | RPPカテゴリ |
| `/CCBJI/S_SUPFEE_RESULT` | RPPCAT_DESC | RPP category description | RPPカテゴリ名 |
| `/CCBJI/S_SUPFEE_RESULT` | CHANNEL | RPP channel | RPPチャネル |
| `/CCBJI/S_SUPFEE_RESULT` | CHANNEL_DESC | RPP channel description | RPPチャネル名 |
| `/CCBJI/S_SUPFEE_RESULT` | CAL_RULES | Calculation rule | 計算ルール |
| `/CCBJI/S_SUPFEE_RESULT` | CREDIT_GL | Support fee credit G/L account | サポートフィー貸方G/L勘定 |
| `/CCBJI/S_SUPFEE_RESULT` | CREDITGL_TXT | Credit G/L account text | 貸方G/L勘定テキスト |
| `/CCBJI/S_SUPFEE_RESULT` | DEBIT_GL | Support fee debit G/L account | サポートフィー借方G/L勘定 |
| `/CCBJI/S_SUPFEE_RESULT` | DEBIT_GL_TXT | Debit G/L account text | 借方G/L勘定テキスト |
| `/CCBJI/S_SUPFEE_RESULT` | FI_DOCNR | FI document number | FI伝票番号 |
| `/CCBJI/S_SUPFEE_RESULT` | COPA_DOCNR | COPA document number | COPA伝票番号 |
| `/CCBJI/S_SUPFEE_RESULT` | PRCTR | Profit center | 利益センタ |
| `/CCBJI/S_SUPFEE_RESULT` | PRCTR_TXT | Profit center text | 利益センタ名 |
| `/CCBJI/S_SUPFEE_RESULT` | BAC | Bottler account code | ボトラーアカウントコード |
| `/CCBJI/S_SUPFEE_RESULT` | BAC_DESC | Bottler account name | ボトラーアカウント名 |
| `/CCBJI/S_SUPFEE_RESULT` | ACC_CODE | Account group code | 勘定グループコード |
| `/CCBJI/S_SUPFEE_RESULT` | ACCCODE_TXT | Account group code text | 勘定グループコードテキスト |
| `/CCBJI/S_SUPFEE_RESULT` | CCJCACC | CCJC account | CCJC勘定 |
| `/CCBJI/S_SUPFEE_RESULT` | CCJCACC_TXT | CCJC account text | CCJC勘定テキスト |
| `/CCBJI/S_SUPFEE_RESULT` | RYEAR | Fiscal year | 会計年度 |
| `/CCBJI/S_SUPFEE_RESULT` | KOSTL | Cost center | 原価センタ |
| `/CCBJI/S_SUPFEE_RESULT` | RBELN | Reference document | 参照伝票 |
| `/CCBJI/S_SUPFEE_RESULT` | VKORG | Sales organization | 販売組織 |
| `/CCBJI/S_SUPFEE_RESULT` | VTWEG | Distribution channel | 流通チャネル |
| `/CCBJI/S_SUPFEE_RESULT` | SPART | Division | 製品部門 |
| `/CCBJI/S_SUPFEE_RESULT` | DEALER | Dealer | ディーラー |
| `/CCBJI/S_SUPFEE_RESULT` | WERKS | Plant | プラント |
| `/CCBJI/S_SUPFEE_RESULT` | SKU | Material (SKU) | 品目（SKU） |
| `/CCBJI/S_SUPFEE_RESULT` | VALUE_FIELD | Value field | 値項目 |
| `/CCBJI/S_SUPFEE_RESULT` | REF_ITEMNO | Reference item | 参照明細 |
| `/CCBJI/S_SUPFEE_RESULT` | CUSTOMER | Customer | 得意先 |
| `/CCBJI/S_SUPFEE_RESULT` | TAX_CODE | Tax code | 税コード |
| `/CCBJI/S_SUPFEE_RESULT` | POSTXT | Item text | 明細テキスト |
| `/CCBJI/S_SUPFEE_RESULT` | PERIOD | Posting period | 転記期間 |
| `/CCBJI/S_SUPFEE_RESULT` | BUKRS | Company code | 会社コード |
| `/CCBJI/S_SUPFEE_RESULT` | ROW_NUM | Row number | 行番号 |
| `/CCBJI/S_SUPFEE_RESULT` | WW233 | DDIS brand code | DDISブランドコード |
| `/CCBJI/S_SUPFEE_RESULT` | WW237 | DDIS brand code ACPL | DDISブランドコード ACPL |
| `/CCBJI/S_SUPFEE_MONTH` | EXPENSE_GL | Expense G/L account | 費用G/L勘定 |
| `/CCBJI/S_SUPFEE_MONTH` | EXPGL_TXT | Expense G/L account text | 費用G/L勘定テキスト |
| `/CCBJI/S_SUPFEE_MONTH` | RPPCAT | RPP category | RPPカテゴリ |
| `/CCBJI/S_SUPFEE_MONTH` | RPPCAT_DESC | RPP category description | RPPカテゴリ名 |
| `/CCBJI/S_SUPFEE_MONTH` | BAC | Bottler account code | ボトラーアカウントコード |
| `/CCBJI/S_SUPFEE_MONTH` | BAC_DESC | Bottler account name | ボトラーアカウント名 |
| `/CCBJI/S_SUPFEE_MONTH` | CHANNEL | RPP channel | RPPチャネル |
| `/CCBJI/S_SUPFEE_MONTH` | CHANNEL_DESC | RPP channel description | RPPチャネル名 |
| `/CCBJI/S_SUPFEE_MONTH` | CAL_RULES | Calculation rule | 計算ルール |
| `/CCBJI/S_SUPFEE_MONTH` | INCIDENT_PER | Application incidence % | 適用率(%) |
| `/CCBJI/S_SUPFEE_MONTH` | CREDIT_GL | Support fee credit G/L account | サポートフィー貸方G/L勘定 |
| `/CCBJI/S_SUPFEE_MONTH` | CREDITGL_TXT | Credit G/L account text | 貸方G/L勘定テキスト |
| `/CCBJI/S_SUPFEE_MONTH` | ACC_CODE | Account group code | 勘定グループコード |
| `/CCBJI/S_SUPFEE_MONTH` | ACCCODE_TXT | Account group code text | 勘定グループコードテキスト |
| `/CCBJI/S_SUPFEE_MONTH` | CCJCACC | CCJC account | CCJC勘定 |
| `/CCBJI/S_SUPFEE_MONTH` | CCJCACC_TXT | CCJC account text | CCJC勘定テキスト |
| `/CCBJI/S_SUPFEE_AUDIT` | BLART | Document type | 伝票タイプ |
| `/CCBJI/S_SUPFEE_AUDIT` | FI_DOCNR | FI document number | FI伝票番号 |
| `/CCBJI/S_SUPFEE_AUDIT` | POSTXT | Item text | 明細テキスト |
| `/CCBJI/S_SUPFEE_AUDIT` | EXPENSE_GL | Expense G/L account | 費用G/L勘定 |
| `/CCBJI/S_SUPFEE_AUDIT` | EXPGL_TXT | Expense G/L account text | 費用G/L勘定テキスト |
| `/CCBJI/S_SUPFEE_AUDIT` | RPPCAT | RPP category | RPPカテゴリ |
| `/CCBJI/S_SUPFEE_AUDIT` | RPPCAT_DESC | RPP category description | RPPカテゴリ名 |
| `/CCBJI/S_SUPFEE_AUDIT` | CHANNEL | RPP channel | RPPチャネル |
| `/CCBJI/S_SUPFEE_AUDIT` | CHANNEL_DESC | RPP channel description | RPPチャネル名 |
| `/CCBJI/S_SUPFEE_AUDIT` | CAL_RULES | Calculation rule | 計算ルール |
| `/CCBJI/S_SUPFEE_AUDIT` | INCIDENT_PER | Application incidence % | 適用率(%) |
| `/CCBJI/S_SUPFEE_AUDIT` | CREDIT_GL | Support fee credit G/L account | サポートフィー貸方G/L勘定 |
| `/CCBJI/S_SUPFEE_AUDIT` | CREDITGL_TXT | Credit G/L account text | 貸方G/L勘定テキスト |
| `/CCBJI/S_SUPFEE_AUDIT` | ACC_CODE | Account group code | 勘定グループコード |
| `/CCBJI/S_SUPFEE_AUDIT` | ACCCODE_TXT | Account group code text | 勘定グループコードテキスト |
| `/CCBJI/S_SUPFEE_AUDIT` | CCJCACC | CCJC account | CCJC勘定 |
| `/CCBJI/S_SUPFEE_AUDIT` | CCJCACC_TXT | CCJC account text | CCJC勘定テキスト |
