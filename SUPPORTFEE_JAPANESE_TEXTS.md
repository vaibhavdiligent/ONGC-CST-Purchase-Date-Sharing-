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

Not translated on purpose: the calculation rule values (FI-GL, FI-GL-CC, COPA-GL, COPA-GL-CC, RPP Category-GL, BAC & Channel, Channel). They appear as values in the *Calculation rules* column and stay the same in every language, as in BW. The field descriptions of the structures are not translated either. They appear only as headings of columns that are hidden by default, and the program shows them in English when no Japanese text exists.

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
| Text symbol | 007 | Account code | 勘定コード |
| Text symbol | 008 | Account code name | 勘定コード名 |
| Text symbol | 009 | Profit center | 利益センタ |
| Text symbol | 010 | Profit center name | 利益センタ名 |
| Text symbol | 011 | RPP Category | RPPカテゴリ |
| Text symbol | 012 | RPP Category name | RPPカテゴリ名 |
| Text symbol | 013 | Bottler Account C | ボトラーアカウントコード |
| Text symbol | 014 | Bottler Account name | ボトラーアカウント名 |
| Text symbol | 015 | RPP Channel | RPPチャネル |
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
| Selection text | P_MAXREC | Maximum records (Detail) | 最大件数（明細） |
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
