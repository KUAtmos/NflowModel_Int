# グリッド別排出量のCSV出力

GMD論文用の非 `_No` のBaU・500Cと、汎用シナリオ（16ケースを含む）で同じ出力処理を使用します。
化学種・排出源別の配列をモデルから直接取り出し、政策を適用したケースも同じ形式で出力します。

PBSでの標準の実行手順は [NflowModel/coupled](../coupled/README_ja.md) を参照してください。以下にある旧 `psubjob_gmd_grid_csv.sh` は現在は配布していません。

## 出力先と対象年

- GMDの `R/Make_Result_csv.r` 経由：`output/grid_emissions/gmd_baseline/` と `gmd_500c/`
- 汎用の `scenario/run_nflow_scenarios.R` 経由：`OUTPUT_DIR/<scenario_id>/`（標準は `output/scenarios/<scenario_id>/`）

GMDの外部提供用CSVはBaUの2010・2030・2050・2100年と、500Cの2030・2050・2100年です。
2010年は両シナリオに共通の参照値として `gmd_baseline` に収録します。
既存の図のために計算する2020年は、GMDのCSVには含めません。
汎用ランナーは設定した計算対象年を出力します。

| ファイル | 内容 |
| --- | --- |
| `grid_emissions_<year>.csv` | 1行＝1グリッド・1年・1シナリオの排出量 |
| `grid_emissions_totals_<year>.csv` | 各排出量列の全球合計（確認用） |
| `grid_emissions_negative_<year>.csv` | 負の排出量を含む行の確認用一覧。同じ列構成で、該当なしの場合はヘッダーのみ |
| `grid_emissions_columns.csv` | 列の意味、計算元、単位 |

## 列構成（第2版）

識別列は `G`、`year`、`raw_scenario`、`unit` の4列です。
`longitude`、`latitude`、`scenario_id`、`scenario_label`、`negative_emission_flag` は出力しません。
政策シナリオは出力先のディレクトリ名で区別します。
`G` は元モデルの720×360グリッドの通し番号です。

排出量は次の13列です。

| 化学種 | 排出源別の列 | 合計列 |
| --- | --- | --- |
| N2 | `N2_cropland_TgN_yr`、`N2_pasture_TgN_yr` | `N2_total_TgN_yr` |
| NOx | `NOx_cropland_TgN_yr`、`NOx_pasture_TgN_yr` | `NOx_total_TgN_yr` |
| N2O | `N2O_cropland_TgN_yr`、`N2O_pasture_TgN_yr` | `N2O_total_TgN_yr` |
| NH3 | `NH3_soil_cropland_TgN_yr`、`NH3_soil_pasture_TgN_yr`、`NH3_others_TgN_yr` | `NH3_total_TgN_yr` |

NH3の `others` は、ふん尿管理システム由来のNH3と、牧草地での直接排泄に伴うNH3の合計です。
`soil_pasture` には牧草地の土壌からの排出を収録し、直接排泄に伴う別途の揮散は `others` に収録します。
それぞれの合計列は排出源別の列の和です。合計と内訳を重複して足さないでください。
従来の土壌ガス合算列やNOx/N2O合算プール列は、この外部提供用CSVには収録しません。

NOxとN2Oは、既存モデルの農地・牧草地それぞれのNOx/N2O合算プールを、既存の集計と同じ
`5/14` と `9/14` の比率で分けます。N2とNH3の土壌成分も、化学種別・土地別の元配列を使用します。
土壌ガス全体の農地比率を各化学種に一律で掛けて分配する処理は使用しません。

単位はすべて **Tg N / グリッド / 年** です。分子全体の質量や面積当たりのフラックスではありません。
kg N / グリッド / 年へ換算する場合は `10^9` 倍します。表用の丸めは行いません。

元配列に含まれるグリッドの和集合を出力するため、家畜由来のNH3だけがあるセルも含みます。
全球259,200セルを埋める形式ではありません。成分配列に該当セルの行がない場合、その成分は0です。
配列自体の不足、無効なグリッド番号、欠損・無限大、負の家畜揮散量はエラーになります。
元モデルの少数の負の土壌出力は、値と全球合計を維持するため、そのまま残します。
負値の行は確認用一覧で確認でき、主CSVにフラグ列は追加しません。

## GMDの再計算とCSV作成

```sh
cd /data/Individual/yosugi/NflowModel_Int_0/NflowModel/Shell
qsub psubjob_gmd_grid_csv.sh
```

計算ノード01でGMDの2シナリオを再計算し、対象の7組のグリッドCSVを作成します。
既存の更新対象ファイルをバックアップし、入力ファイルのチェックサム、使用コード、出力一覧、
CSVとモデル集計値の検証結果を `output/grid_emissions/runs/gmd_<日時>_<job_id>/` に保存します。
`COMPLETED.txt` はすべての出力と検証が成功した後に作成します。
既存の2020年のCSVとキャッシュは、実行記録内のバックアップに保管します。

提供用ZIPの作成は、検証済みの実行記録を指定します。

```sh
python3 NflowModel/scenario/package_gmd_grid_csv.py \
  --receipt NflowModel/output/grid_emissions/runs/gmd_<日時>_<job_id> \
  --output NflowModel/output/grid_emissions/GMD_grid_emissions_20261008.zip
```

ZIPにはグリッドCSV、列定義、全球合計、負値一覧、検証結果を含め、バイナリのRキャッシュは含めません。

## 保存済み結果から再出力

新しい計算では、汎用シナリオの `nflow_<year>.rdat` に化学種別・土地別の配列を保存します。
GMDでは `grid_emissions_source_<year>.rdat` に同じ配列と内部メタデータを保存します。
このデータが揃っていれば、NflowModel・GAMS・VISIToRNを再実行せずにCSVだけを再出力できます。

```sh
Rscript NflowModel/scenario/export_grid_emissions.R \
  --scenarios gmd_baseline,gmd_500c --years 2010,2030,2050,2100
```

標準の入力は `output/scenarios/` とGMDのCSV用キャッシュです。
出力先は `output/grid_emissions/<scenario_id>/` です。入力世代が重なる場合は、1つの結果群を指定します。

```sh
Rscript NflowModel/scenario/export_grid_emissions.R \
  --input-dir NflowModel/output/scenarios \
  --output-dir NflowModel/output/grid_emissions/native \
  --scenarios baseline,500c,nue --years 2030,2050
```

`--input-dir` は親ディレクトリ、単独のシナリオディレクトリのどちらにも対応します。
複数の結果群は、シナリオ・年が重ならない場合のみ、`--input-dir` を繰り返して指定できます。
結果ファイル・入力ファイル・既存の集計表は更新せず、出力先のCSVを更新します。
処理完了時に `export_manifest_<日時>.csv` を保存します。

第1版のGMDキャッシュや古い汎用結果には、化学種別の農地・牧草地配列が保存されていません。
この場合は推定配分せず、必要な配列の名前を示して停止します。更新後のモデルで再計算してください。

Windowsでは次のように実行できます。

```powershell
Set-Location 'Y:\data\Individual\yosugi\NflowModel_Int_0'
& 'C:\Program Files\R\R-4.5.3\bin\Rscript.exe' NflowModel/scenario/export_grid_emissions.R
```

## 検証

年・基礎シナリオで絞り、同一グリッドの地域別寄与を合算します。
土地別成分と合計、土地ごとの種別合計、家畜NH3の総量、保存済み農業部門の排出量を検証してから出力します。
GMD専用ジョブは、7組×13列＝91件の全球合計を、丸め前のモデル集計値と照合します。

```sh
Rscript NflowModel/scenario/tests/test_grid_emissions_csv.R
```

年・シナリオの選択、化学種ごとに異なる土地別配分、NOx/N2O分割、家畜だけのセル、列構成、
異常値、負値の維持、キャッシュからの再出力、GMD実行処理、全10ケースの保存・一括変換を検証します。

2026年10月8日に第2版の形式で再計算を完了しました。
7組×13列の91件のモデル集計値との照合がすべて合格し、入力ファイルも計算前後で一致しています。
旧CSVとのグリッド別比較56件もすべて合格し、従来の化学種別総量と土地別合計は維持されています。
実行記録は `output/grid_emissions/runs/gmd_20261008_170234_19747_hpc_h02/`、提供用一式は
[`GMD_grid_emissions_20261008.zip`](../output/grid_emissions/GMD_grid_emissions_20261008.zip) です。
第1版のZIPは `scenario/backups/grid_csv_species_20261008/` に保存しています。
