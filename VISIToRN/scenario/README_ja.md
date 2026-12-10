# シナリオ別VISIToRN実行

現在のクラスターでGMD・16シナリオを実行する入口は
[`NflowModel/coupled/`](../../NflowModel/coupled/README_ja.md)です。
以下は旧来の分割実行の記録であり、以前の `shell/` やCACNの例は現行の16シナリオ用ではありません。

窒素フローモデルのシナリオ出力をVISIToRNへ渡し、河川ルーティングと
作図まで連続して行う実行系です。従来のBaseline/500C固定の
`Run_VISIToRN.r` は変更せず、次のmanifest駆動の入口を追加しています。

```text
VISIToRN/scenario/run_visitorn_scenarios.R
NflowModel/shell/run_visitorn_scenarios.sh
```

Nflow側の各 `manifest.csv` を読み、500C、DEMFWR、NUE、大気汚染対策の
ON/OFFを表示名と出力先へ引き継ぎます。自然由来負荷は、固定した2010年のVISIT
自然由来フラックスに、各対象年・各シナリオのAIM-PLUM自然土地面積を
掛けて作成します。農地由来負荷には同じシナリオのNflow出力を使うため、
両者を合成した配列にシナリオ別土地被覆が反映されます。
農地側の残差として負になったleachingは先に0へ丸めず、自然由来負荷と合算した
後の総入力だけを0以上に制約します。河川計算にはMCMC2で採用したパラメータ
`(940.7691253, 12.04265895, 2.959583837)`を使用します。

| Nflow設定 | 自然由来負荷に用いるAIM-PLUM土地被覆 |
|---|---|
| Baseline、NUE、Air pollution、NUE+Air pollution | `SSP2_BaU_NoCC_No` |
| 500C、500C+NUE | `SSP2_500C_CACN_NoCC_No` |
| DEMFWR、DEMFWR+NUE | `SSP2_BaU_DEMFWR_No` |
| 500C+DEMFWR、500C+DEMFWR+NUE | `SSP2_500C_CACN_DEMFWR_No` |

NUEは窒素フローモデル内部の施肥量調整であり、上流の土地被覆は変更しない
ため、対応する非NUE設定と同じ土地被覆を使います。AIM-PLUMの土地利用
パラメータ名は `VY_load` と `VYL` の両方に対応します。

## 実行

Linuxで、完了済みの全Nflowシナリオ・全対象年を実行する場合：

```sh
sh NflowModel/shell/run_visitorn_scenarios.sh all all off
```

現在の10シナリオ、3将来年、および共通の `_No` Baseline 2010をまとめて
投入する場合：

```sh
cd /data/Individual/yosugi/NflowModel_Int_0
qsub -l host=hpc_c02 -v VISITORN_REPO_ROOT="$PWD" \
  NflowModel/shell/psub_visitorn_10scenarios.sh
```

このジョブは10シナリオ分のmanifest、`OUTleadis`、`grid_audit`を検査し、
軽量テストに合格した後、最初に `_No` Baseline 2010を1回、続いて30件の
将来河川ルーティングを実行します。シナリオ比較図では、この新たに計算した
2010年を全シナリオ共通の始点として追加します。旧GMD計算の非`_No` 2010は
使用しません。Top 14流域もこの共通Baseline 2010だけで選び、x軸には
2010、2030、2050、2100年だけを表示します。

完了済みの2030・2050・2100年の河川計算を一切やり直さず、比較表と比較図だけを
更新する場合：

```sh
cd /data/Individual/yosugi/NflowModel_Int_0
qsub -v VISITORN_REPO_ROOT="$PWD" \
  NflowModel/shell/psub_visitorn_replot_comparison.sh
```

このコマンドは、最初にシナリオ別自然由来入力を必要に応じて作成し、その後
自然由来負荷と農地由来負荷を合成してVISIToRNを実行します。自然由来入力
だけを計算ノードで先に作る場合は次のジョブを投入します。

```sh
cd /data/Individual/yosugi/NflowModel_Int_0
qsub NflowModel/shell/psub_visitorn_natural_inputs.sh
```

手動で前処理のみ実行する場合：

```sh
sh NflowModel/shell/prepare_visitorn_natural_inputs.sh all all
```

Windows PowerShellで自然由来入力だけを作る場合：

```powershell
powershell -ExecutionPolicy Bypass -File NflowModel/shell/run_local_scenarios.ps1 `
  -Mode VisitornPrepare -Scenarios all -Years all
```

合成、VISIToRN実行、作図まで行う場合は `-Mode Visitorn` にします。

シナリオと年を指定する場合：

```sh
sh NflowModel/shell/run_visitorn_scenarios.sh \
  baseline,500c,demfwr,nue,air_pollution \
  2030,2050,2100 \
  off
```

第3引数を `on` にすると入力配列だけを作り、時間のかかる河川ルーティングは
行いません。

```sh
sh NflowModel/shell/run_visitorn_scenarios.sh demfwr 2030 on
```

既定ではNMIP3入力を使い、入力チェックサムが一致する完了済み河川計算を
再利用します。AIM-Hub/Nflow出力、自然入力、河道・static入力、
`VISIToRN_func.R` のいずれかが変わった場合は自動的に再計算します。
環境変数で変更できます。

```sh
VISITORN_NMIP3=off VISITORN_RESUME=off \
  sh NflowModel/shell/run_visitorn_scenarios.sh baseline 2030 off
```

主な環境変数：

- `RSCRIPT`: `Rscript` 実行ファイル
- `NFLOW_SCENARIO_ROOT`: Nflowシナリオ出力ルート
- `VISITORN_DIR`: VISIToRN本体ディレクトリ
- `VISITORN_OUTPUT_ROOT`: シナリオ別VISIToRN出力ルート
- `VISITORN_COMPARISON_ROOT`: 組合せ別比較出力ルート
- `VISITORN_NMIP3`: `on` または `off`
- `VISITORN_RESUME`:既存の河川負荷・濃度CSVを再利用する場合は `on`
- `VISITORN_PREPARE_NATURAL`: シナリオ別自然由来入力の事前作成（既定 `on`）
- `VISITORN_NATURAL_FORCE`: 自然由来入力を強制再作成する場合は `on`
- `VISITORN_NATURAL_FLUX_YEAR`: 固定するVISIT自然由来フラックス年（既定 `2010`）
- `NFLOW_DATA_DIR`: AIM-PLUM GDXと `data_prep.gdx` の配置先
- `GAMS_DIR`: GAMS/GDXライブラリのディレクトリ

## Nflowからの一括実行

設定1件について、Nflow本計算、Nflow作図、VISIToRN、河川作図を続けて
実行します。

```sh
sh NflowModel/shell/run_full_nflow_pipeline.sh \
  NflowModel/scenario/settings/500c_nue.env
```

AIM-Hub結果が配置された後に8設定をすべて計算し、最後に全シナリオ比較も
作る場合：

```sh
sh NflowModel/shell/run_all_full_nflow_pipelines.sh
```

現在のEAT-Lancet設定は将来のAIM-Hub結果を前提にしているため、その結果と
正しいシナリオ名を設定するまではEAT-Lancetを含む一括実行は停止します。

## 出力フォルダ

シナリオごとの結果：

```text
VISIToRN/output/scenarios/<SCENARIO_NAME>/
├─ manifest.csv
├─ inputs/
│  └─ VISITnl_<scenario>_<year>.rdat
├─ tables/
│  ├─ input_summary_<year>.csv
│  ├─ river_load_<year>.csv
│  ├─ river_load_all_years.csv
│  ├─ concentration_summary_<year>.csv
│  └─ routing_metadata_<year>.csv
├─ figures/
│  ├─ total_river_load.png
│  ├─ river_load_top20.png
│  └─ <year>/
│     ├─ cumulative_n_outflow.png
│     └─ concentration_threshold_ratio.png
└─ raw/<year>/routing_output.rdat
```

合成前の自然由来入力と、その作成元・土地面積・総量を記録したメタデータは
次に保存します。

```text
VISIToRN/Data_pd/natural_by_landuse/<AIM-PLUM_SCENARIO>/
├─ VISITnl_nat_<year>_NMIP3.rdat
└─ VISITnl_nat_<year>_NMIP3_metadata.csv
```

指定したシナリオの組合せごとの比較結果：

```text
VISIToRN/output/comparisons/<scenario1>__<scenario2>.../
├─ comparison_manifest.csv
├─ tables/
│  ├─ river_load_comparison.csv
│  └─ river_load_change_from_reference.csv
└─ figures/
   ├─ total_river_load_comparison.png
   └─ top14_river_load_comparison.png
```

`all` 指定の場合も、フォルダ名にシナリオ数と各シナリオ名を入れます。
名前が長すぎる場合は短縮名とチェック番号を使い、正確な構成と基準
シナリオは `comparison_manifest.csv` に保存します。比較コマンドの先頭に
指定したシナリオが差分CSVの基準になります。

`river_load_<year>.csv` と上位河川図は、既存コードと同じく河道データの
河口セル（`rpaths` が9または12）を `rivnum` ごとに集計しています。

## テスト

入力生成と河川作図の軽量テスト：

```sh
Rscript VISIToRN/scenario/tests/test_visitorn_scenario_pipeline.R
```

このテストはVISIToRN本体を回さず、合成データでシナリオ別フォルダ、
重複グリッドの合算、河川別図、比較表・比較図を確認します。
