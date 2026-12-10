# NflowModel と VISIToRN を1ジョブで実行する

Gitから取得した場合は、対象の `SUITE` に対応する外部入力をクラスターと同じ位置（`NflowModel/data/`、`VISIToRN/`、`VISIToRN/Data_pd/`）に配置する。必要な環境と実行手順は[モデルの利用ガイド](../../README.md)を参照。このPBSスクリプトのキュー・ノード指定は研究で使用したクラスター用である。

普段編集するのは、このディレクトリの **`settings.env` だけ**。投稿論文用の2ケースは `SUITE=gmd`、4つの対策の16通りは `SUITE=matrix16`。施肥推計の方式は `METHOD=off`（従来法）、`on`（2010年のNUEによる推計）、`both`（同一ジョブで両方）。`METHOD` と16ケースのNUE対策は別の設定である。

```bash
cd /path/to/prepared-workspace/NflowModel/coupled
# settings.env を編集して保存
bash run_coupled.sh check     # 確認のみ。計算・投入なし
bash run_coupled.sh submit    # 確認をやり直し、合格時に1本だけ投入
```

ノードは同じファイルに `NODE=auto` または例として `NODE=hpc_c02` と記入する。1ジョブの要求は6 CPU・96 GB。設定は**投入時点**で固定されるので、キュー待ちの間に次回用に書き換えてよい。`coupled.pbs` は内部用。以前の `qsub -v SUITE=...,METHOD=... coupled.pbs` は使わない。

実行順：NflowModel計算・作図 → この計算の農地溶脱量でVISIToRN計算・作図 → 要因分解 → 結果の検査・保存。GMDは非`_No`のBaU・500C、2010/2030/2050/2100年（NH₃比較のみBaU 2020年も使用）。16シナリオは対応するAIM-Hub・PLUM・沈着入力で将来3年を計算し、2010年は共通の基準を使う。不足した入力を別の条件で代用しない。

### 結果

```text
NflowModel/output/coupled_<gmd または matrix16>_<PBSジョブID>/
  settings.env               投入時の設定（控え）
  status.txt                 running / complete / failed
  OFF/                       指定した方式のみ
    scenario.env             実際のモデル設定の記録
    NflowModel/figures/      窒素フロー図・作図用の数値
    NflowModel/output/       ケース別の計算結果
    VISIToRN/output/         河川負荷・濃度・観測比較・要因分解の図と数値
  ON/                        同じ構成
```

見本のGMDジョブと同じく、方式別のフォルダにコード・生の入力・ルーティング用の入力配列は置かない。NflowModelの年別グリッド結果は残す。16ケースの河川結果には河口集計表、地図の基になるルーティング結果、要因分解の表を含む。GMDの追加2020年結果も保存する。結果中の設定・台帳は閲覧用で、次の実行時には編集しない。

ジョブ以外の履歴ディレクトリを自動作成しない。一時作業は計算ノードの作業領域で行い、通常の終了・検出できたエラー時に片付ける。実行中のログはジョブ内の `.running.log`、失敗時は `FAILED.log`。成功時にはログを残さない。`both` の途中でONが失敗しても、検証・保存済みのOFF結果は残る。両方式がそろったかはジョブ直下の `status.txt` が `complete` かで判定する。

### GMDのNUE・施肥量比較

各方式の `NflowModel/figures/nue_analysis/` に、以下を保存する。元の論文用の40図は変更しない。

- `nue_flow_timeseries.csv`：WorldとAIM17地域、耕作地・放牧地・合計のINfer、および耕作地のOUTcrop・OUTres（Tg N/年）。INferは化学肥料単独ではなく、従来の定義どおり還元残渣Nを含む。2010年はBaU・500C共通の基準を一度だけ収録。将来は各ケースの2030・2050・2100年。NH₃比較用に別途計算するBaU 2020年はこの比較表に含まない。
- ONの `NUE_2010_cropland_map.png`・`NUE_2010_cropland_grid.csv`：実際の施肥量推計で参照する2010年耕作地の格子別NUEの地図と作図値。分母等のため格子基準値を定義できない点は欠測のまま。新規耕地で用いる地域代替値を地図に塗らない。放牧地を含む全農地のNUEや、NUE対策の政策目標とは別。
- `METHOD=both` を選んだときのON側の `INfer_ON_minus_OFF.csv`：同一ジョブのOFF・ONをシナリオ／年／地域で対応付け、両方式の値、差（ON−OFF、Tg N/年）とOFF比（%）を並べる。OFF値が0の場合は相対変化を空欄とする。
