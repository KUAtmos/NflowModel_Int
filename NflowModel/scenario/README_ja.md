# NflowModel_Int_0 のシナリオ実行と作図

現在の標準のPBS実行は [NflowModel/coupled](../coupled/README_ja.md) を参照してください。`settings.env` 一つで NflowModel と VISIToRN を一括実行できます。以下は各段階を個別に使う場合の仕様と従来の実行例です。旧 `NflowModel/shell/psub_*.sh` は現在は配布していません。

既定では従来の肥料推計と更新済みの将来家畜密度を使い、
500C、DEMFWR、NUE、大気汚染対策をスイッチで選択します。
GMD論文で用いたシナリオ名に `_No` が付かない旧BaU・500C入力も、
独立したスイッチで選択できます。
窒素フローの計算と作図は別ジョブであり、作図時に保存済みの計算結果を
再利用できます。

GMD用を除く今回のシナリオ比較では、上流のAIM-Hub計算を `ModelInt=No` に統一します。
これはAIM-Hub計算中の外部モデルとの双方向フィードバックを無効にする設定で、
AIM-Hub結果をPLUM、Nflow、VISIToRNへ順に渡す今回の一方向連携は無効にしません。
Nflow側に別の `ModelInt` スイッチはなく、`SCENARIO_GMD_INPUTS=off` により、この
設定で作成済みの `_No` 入力群を選びます。

## 将来の耕地への合成肥料Nを推計する方法

設定ファイルの `USE_NUE2010_FERTILIZER=off`（既定、キー省略時も同じ）は従来法です。
`on` にすると、2010年の共通Baselineは一切変更せず、そこからグリッド別に推計用NUEを求めます。
政策の組み合わせやケース数は変わりません。GMDの従来結果を再現する場合は `off` のまま使います。

- 推計用NUE = （耕地の収穫N＋総残渣N）÷（合成肥料N＋還元残渣N＋耕地のふん尿N＋沈着N＋固定N）。
  収穫N・総残渣Nには両年とも**投入量による90%上限補正前**の生産由来値を使います。上限が働く場所では最終出力から計算したNUEとは異なります。
- 将来の合成肥料N = max(0,（その年の収穫N＋総残渣N）÷ 推計用NUE − ふん尿N − 沈着N − 固定N − 還元残渣N)。
  耕地の出力 `INfer` は引き続き「合成肥料N＋還元残渣N」です。放牧地の施肥は従来法のままです。
- 将来の作物生産があり、2010年のグリッドNUEを定義できない場合は、同じAIM地域で有効な2010年グリッドの「出力合計÷投入合計」を使います。地域にも基準がなければ停止します。作物生産がない将来グリッドの合成肥料は0です。
- `SCENARIO_NUE` は従来どおり**改善対策**のスイッチです。両方を `on` にすると、新方式で基礎施肥量を決め、ガス・溶脱等を計算した後に既存の対策を適用します。新方式には `SUMMARY_REFERENCE_YEAR=2010` と `INCLUDE_RESIDUE_IN_NUE=on` が必要です。
- 計算、作図、VISIToRN用の出力先は `nue2010fert/` 配下に分かれます。AP8設定の計算結果は `NflowModel/output/ap8_20261113/nue2010fert/scenarios/<ケース>/` です。
  各年の `fertilizer_estimate_<年>.csv` は**対策適用前**の推計用NUE・適用元・合成肥料・還元量・残渣込みINferを、`grid_audit_<年>.csv` は対策適用後を確認するためのものです。

## 計算するシナリオの設定

今回のCM×DFW×APには `scenario/scenario_config_ap8_20261113.env` を使います。
従来のAPを含まない計算・GMD用には `scenario/scenario_config.env` を使います。

```text
RUN_ALL_COMBINATIONS=off
SCENARIO_GMD_INPUTS=off
SCENARIO_500C=off
SCENARIO_DEMFWR=off
SCENARIO_NUE=off
SCENARIO_AIR_POLLUTION=off
```

- `RUN_ALL_COMBINATIONS=off`: 4つのスイッチで選んだ1ケースだけを計算します。
- `SCENARIO_INPUT_FAMILY=ap8_20261113`、`RUN_ALL_COMBINATIONS=on`、
  `RUN_ALL_NUE=off`: CM×DFW×APの8ケースを選びます。`RUN_ALL_NUE=on`ならNUEを加えた16ケースです。
- `SCENARIO_INPUT_FAMILY=legacy`（省略時も同じ）で全組合せを選ぶ場合は、
  APを含まないCM×DFW×NUEの8ケースです。
- `SCENARIO_GMD_INPUTS=on` かつ `RUN_ALL_COMBINATIONS=on`: GMD論文で用いた
  非`_No`のBaU・500Cの2ケースを計算します。
- `SCENARIO_GMD_INPUTS=on` かつ `RUN_ALL_COMBINATIONS=off`: `SCENARIO_500C`
  がoffなら旧BaU、onなら旧500Cだけを計算します。このモードではDEMFWR、
  NUE、大気汚染対策の各スイッチをoffにしてください。
- 新しい入力ファミリーの `SCENARIO_AIR_POLLUTION=off` はAPCLE、onはAPMTFRです。
  AIM-Hub農業入力、PLUM土地利用・家畜、GEOS-Chem沈着のすべてを同じケースに対応させます。

沈着量だけを変更する旧AP設定は削除しました。legacyでAPをonにした場合や、
非APの農業入力にAPの沈着接頭辞を手動指定した場合はエラーになります。
新しい入力は `data/ap8_20261113/` にまとめ、未作成なら旧データで代用せず停止します。
2010年の共通参照には既存Baselineを維持します。

従来入力ファミリーで生成されるAPなしの8ケースは次のとおりです。

| 出力ID | 500C | DEMFWR | NUE | 大気汚染対策 | 基礎農業入力 |
|---|---:|---:|---:|---:|---|
| `baseline` | off | off | off | off | `SSP2_BaU_NoCC_No` |
| `500c` | on | off | off | off | `SSP2_500C_2020NDC_NoCC_No` |
| `demfwr` | off | on | off | off | `SSP2_BaU_DEMFWR_No` |
| `nue` | off | off | on | off | `SSP2_BaU_NoCC_No` |
| `500c_demfwr` | on | on | off | off | `SSP2_500C_2020NDC_DEMFWR_No` |
| `500c_nue` | on | off | on | off | `SSP2_500C_2020NDC_NoCC_No` |
| `demfwr_nue` | off | on | on | off | `SSP2_BaU_DEMFWR_No` |
| `500c_demfwr_nue` | on | on | on | off | `SSP2_500C_2020NDC_DEMFWR_No` |

新ファミリーでは各ケース名末尾に `_APCLE` または `_APMTFR` が付きます。
CMは `500C_2020NDC` を使います。旧APの保存済みデータ・結果は履歴として保持しますが、
新しい計算の入力には使いません。
DEMFWR は専用の AIM-Hub、AIM-PLUM、家畜密度、家畜体重、大気沈着入力を直接
読み、地域倍率を後から重ねません。また、同じ基礎入力シナリオと年は
`RANDOM_SEED_BASE` から同じ乱数 seed を作るため、NUE スイッチ以外の
基礎値が不要に変わりません。

GMD論文用モードの出力IDは `gmd_baseline` と `gmd_500c` です。基礎入力には
それぞれ `SSP2_BaU_NoCC` と `SSP2_500C_CACN_NoCC` を使い、2010年の共通参照も
自動的に `SSP2_BaU_NoCC` へ切り替わります。ここで使う `INPUT_SET=current` は
そのままにしてください。`INPUT_SET=gmd` はファイル名末尾が `_gmd.gdx` の別の
アーカイブ入力を指し、今回の非`_No`シナリオ切替とは異なります。

## NUE

標準の目標値は `scenario/data/nue_targets.csv` にあり、2030年0.65、2050年
0.70、2100年0.75です。各グリッドで次を計算します。

```text
必要総N投入 = (作物N + 作物残渣N) / 目標NUE
INfer目標   = max(必要総N投入 - INman - INdep - INfix, 0)
```

旧版モデルでは `INfer` に合成肥料と作物残渣還元が含まれます。この実行系では
作物残渣還元量を固定し、`INfer目標` から残渣還元を引いた残りだけを合成肥料
として調整します。作物収穫量、作物残渣量、Manure、沈着、固定は NUE 対策では
変更しません。変更後の投入量からガス排出量と leaching を再計算します。

## 計算の実行

リポジトリのルートで、まず入力とシナリオ対応だけを確認できます。

```sh
cd /data/Individual/yosugi/NflowModel_Int_0
qsub -v NFLOW_MODE=--dry-run NflowModel/shell/psub_scenario_matrix.sh
```

選択されるケースの一覧だけを見る場合：

```sh
sh NflowModel/shell/run_scenario_matrix.sh \
  NflowModel/scenario/scenario_config.env --list
```

本計算は次で投入します。このジョブは計算と結果保存だけを行い、作図は行いません。

```sh
qsub NflowModel/shell/psub_scenario_matrix.sh
```

各ケースは別の R プロセスで順番に計算され、完了したケースのみ
`completion.csv` が最後に作成されます。

## 作図するシナリオの設定

計算スイッチとは独立して、同じ設定ファイルで作図対象を選びます。

```text
PLOT_SCENARIOS=baseline,500c,demfwr,nue
PLOT_YEARS=2010,2030,2050,2100
PLOT_MAPS=on
PLOT_OUTPUT_DIR=
```

- `PLOT_SCENARIOS=all`: `manifest.csv` と `completion.csv` が揃った全ての完了済みケースを読みます。
- カンマ区切りで指定した場合は、記載した順序をパネルと凡例の順序に使います。
- `PLOT_YEARS` で保存済みの対象年を選びます。指定年の出力が不足している場合は停止します。
- 2010年は `SSP2_BaU_NoCC_No` で計算したBaselineを1回だけ保存し、選択ケースの
  共通始点として使います。旧GMD版の非`_No`結果は混在させません。
- `PLOT_MAPS=off` で世界地図の作成を省略できます。
- `PLOT_OUTPUT_DIR` を空欄にすると、選択したシナリオごとのフォルダを
  `NflowModel/output/comparisons/` の下に作成します。

作図は次の別ジョブで実行します。

```sh
cd /data/Individual/yosugi/NflowModel_Int_0
qsub NflowModel/shell/psub_nflow_plots.sh
```

このジョブは `output/scenarios/<scenario_id>/` の保存済み結果だけを読みます。
`RawDataProcess.R`、GAMS、窒素フロー計算は再実行しません。

従来入力の事前確認、Nflow計算、Nflow作図、VISIToRN計算、河川比較図作成を
同じ計算ノード上で順番に実行する既存ランチャーは次です。
ファイル名の「10」は旧名称で、Nflowの選択ケースは設定から決まります。
このランチャーは `scenario_config.env` を使うため、新AP8設定用ではありません。

```sh
cd /data/Individual/yosugi/NflowModel_Int_0
sh NflowModel/shell/submit_10scenario_pipeline.sh hpc_c01
```

ノード02を使う場合は末尾を `hpc_c02` に変更します。各段階はPBS依存関係で
接続され、前段が正常終了した場合だけ次段へ進みます。

## GMD論文用の全図を再生成する場合

GMD論文で用いる非`_No`のBaU・500Cについて、窒素フロー図、VISIToRN図、
観測比較図、河川負荷図、要因分解図まで再生成する場合は、ログインノードで
次を実行します。

```sh
cd /data/Individual/yosugi/NflowModel_Int_0/NflowModel/Shell
bash submit_gmd_paper_figures.sh
```

この投入スクリプトは node 01 に次の3ジョブを依存関係付きで投入します。

1. 非`_No`のBaU・500Cによる窒素フロー再計算と論文用図の作成
2. 更新されたleachingからVISIToRN入力配列を再生成・検証
3. 採用済みMCMC2パラメータによるVISIToRN計算と4要因分解図の作成

後続ジョブは直前のジョブが正常終了した場合だけ開始します。この論文用フローは
`Make_Result_csv.r`内で非`_No`の2シナリオを明示的に選ぶため、
`scenario_config.env`の汎用シナリオスイッチとは独立して動作します。

## 保存される計算結果

各ケースの結果は次へ分けて保存されます。

```text
NflowModel/output/scenarios/<scenario_id>/
```

主な出力は次のとおりです。

- `summary.csv`: 全球の各窒素フローと NUE
- `nflow_<year>.rdat`: グリッド別フロー
- `OUTleadis<year>.rdat`: VISIToRN 用 leaching 配列
- `grid_audit_<year>.csv`: NUE、物質収支、地域、緯度経度を含む作図・監査用データ
- `grid_emissions_<year>.csv`: 化学種・排出源別のグリッド排出量と化学種別合計（グリッド番号・年・基礎シナリオ・単位付き）
- `grid_emissions_totals_<year>.csv`: 各排出量列の全球合計
- `grid_emissions_columns.csv`: 排出量CSVの列定義と計算元
- `input_manifest.csv`: 実際に読んだ入力ファイル
- `manifest.csv`: シナリオスイッチと基礎入力の対応
- `completion.csv`: 必須出力が揃った完了済みケースのマーカー

`EXPORT_VISITORN=on` の場合は、VISIToRN 用配列も
`VISIToRN/Data_pd/scenarios/<scenario_id>/` へコピーします。

GMDを含む全シナリオのCSV出力、保存済み結果からの変換、外部提供時の単位・列定義は
[グリッド別排出量CSVの説明](README_grid_emissions_ja.md)を参照してください。

## 将来のシナリオ追加

組合せは `scenario/R/scenario_registry.R` の軸定義と入力対応表から自動生成されます。
新AP8入力ファミリーにはCM×DFW×APの8入力ケースを登録済みです。
NUEとの16通りも `RUN_ALL_NUE=on` で選択できます。ただし、登録済みであることと
入力の準備完了は別です。必要なPLUM・GEOS-Chem結果の整形・検証・配置後に実行してください。
