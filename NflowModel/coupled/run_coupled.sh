#!/usr/bin/env bash
set -euo pipefail
[[ $# == 1 ]] || { echo "Usage: bash run_coupled.sh check|submit" >&2; exit 2; }
action=$1
pkg=$(cd -- "$(dirname -- "$0")" && pwd -P)
model=$(cd -- "$pkg/../.." && pwd -P)

environment() {
  export GAMS_DIR=${GAMS_DIR:-/home/yosugi/gams39.3_linux_x64_64_sfx}
  export PATH="/home/yosugi/R-4.3.2/bin:$GAMS_DIR:$PATH"
  export NFLOW_INPUT_SET=current PYTHONDONTWRITEBYTECODE=1
  export OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 OMP_NUM_THREADS=4 RCPP_PARALLEL_NUM_THREADS=4
  export R_PROFILE_USER="$pkg/headless.R" R_ENVIRON_USER=/dev/null R_DEFAULT_DEVICE=pdf
  unset PYTHONOPTIMIZE NFLOW_DEPOSITION_PREFIX NFLOW_USE_NUE2010_FERT NFLOW_NUE2010_REFERENCE NFLOW_GMD_PRESERVE_INPUTS
  unset VISITORN_CASES VISITORN_ARRAY_ONLY VISITORN_ARRAY_OUTPUT_DIR VISITORN_REUSE_ARRAYS
}

preflight() {
  (cd "$pkg" && sha256sum --quiet -c package.sha256)
  local selected
  selected=$(Rscript --vanilla "$pkg/plan.R" settings "$settings")
  read -r suite method <<< "$selected"
  case "$suite" in gmd|matrix16) ;; *) return 2;; esac
  case "$method" in both) modes=(off on);; off|on) modes=("$method");; *) return 2;; esac
  python3 "$pkg/stage.py" --check "$model" "$suite"
  for mode in "${modes[@]}"; do Rscript --vanilla "$pkg/plan.R" check "$model" "$suite" "$mode" "$settings"; done
  Rscript --vanilla "$pkg/runtime_check.R" "$suite"
}

if [[ $action == check || $action == submit ]]; then
  environment
  # One snapshot for checking, naming, resource selection and the queued model.
  settings=$(mktemp)
  trap 'rm -f -- "$settings"' EXIT
  cp -- "$pkg/settings.env" "$settings"
  (( $(wc -c < "$settings") <= 8192 )) || { echo "settings.env exceeds 8 KiB" >&2; exit 2; }
  preflight
  node=$(Rscript --vanilla "$pkg/plan.R" pbs "$settings")
  echo "Suite=$suite method=$method node=$node"
  [[ $action == submit ]] || exit 0
  resources='select=1:ncpus=6:mem=96gb'
  [[ $node == auto ]] || resources+=":host=$node"
  name=GMD; [[ $suite != matrix16 ]] || name=S16
  encoded=$(base64 -w0 "$settings")
  # PBS's own stdout is suppressed; the runner writes within the job folder.
  qsub -q workq -N "${name}_Rivers_${method}" -l "$resources" -j oe -o /dev/null \
       -v "NFLOW_MODEL_ROOT=$model,NFLOW_JOB_SUITE=$suite,NFLOW_SETTINGS_B64=$encoded" "$pkg/coupled.pbs"
  exit 0
fi

[[ $action == batch && ${PBS_JOBID:-} =~ ^[0-9]+([.][[:alnum:]_-]+)*$ &&
   "$(hostname -s)" =~ ^hpc_c[0-9]+$ && ${NFLOW_JOB_SUITE:-} =~ ^(gmd|matrix16)$ ]] || {
  echo "Use bash run_coupled.sh check or submit; batch requires PBS." >&2; exit 2; }
dst="$model/NflowModel/output/coupled_${NFLOW_JOB_SUITE}_${PBS_JOBID}"
mkdir -- "$dst"   # Never merge with a previous job, even on a requeue.
cd "$dst"
exec >"$dst/.running.log" 2>&1
phase=initialization; scratch=''; identity=''; tmpbase=''
finish() {
  local rc=$?
  trap - EXIT; trap '' INT TERM HUP
  cd "$dst"
  if [[ -n $scratch ]]; then
    # Remove only the exclusively created, same-owner, same-inode work directory.
    if [[ -d $scratch && ! -L $scratch && $(dirname -- "$scratch") == "$tmpbase" &&
          $(basename -- "$scratch") == "nflow.$PBS_JOBID."???????? &&
          -n $identity && $(stat -c '%d:%i:%u' -- "$scratch") == "$identity" && -O $scratch ]]; then
      python3 -c 'import shutil,sys; shutil.rmtree(sys.argv[1])' "$scratch" || rc=1
    else
      echo "Scratch identity changed; cleanup refused: $scratch"; rc=1
    fi
  fi
  if [[ $rc == 0 && $phase == complete ]]; then
    rm -f -- "$dst/.running.log"
    printf 'complete\njob=%s\nfinished=%s\n' "$PBS_JOBID" "$(date -Is)" > "$dst/status.txt"
  else
    [[ $rc != 0 ]] || rc=1
    mv -- "$dst/.running.log" "$dst/FAILED.log"
    printf 'failed\nphase=%s\nexit_code=%s\nfinished=%s\n' "$phase" "$rc" "$(date -Is)" > "$dst/status.txt"
  fi
  exit "$rc"
}
trap finish EXIT
trap 'exit 129' HUP; trap 'exit 130' INT; trap 'exit 143' TERM
settings="$dst/settings.env"
printf '%s' "${NFLOW_SETTINGS_B64:?Missing queued settings}" | base64 --decode > "$settings"
unset NFLOW_SETTINGS_B64
printf 'running\njob=%s\nstarted=%s\n' "$PBS_JOBID" "$(date -Is)" > "$dst/status.txt"
set +u
source ~/.bashrc
set -u
environment
phase=output_filesystem; python3 "$pkg/publish.py" --probe "$dst"
phase=preflight; preflight
[[ $suite == "$NFLOW_JOB_SUITE" ]]
tmpbase=$(cd -- "${TMPDIR:-/tmp}" && pwd -P)
[[ $tmpbase != / && $tmpbase != "$model" && $tmpbase != "$model/"* ]] || {
  echo "Unsafe scratch parent: $tmpbase"; exit 2; }
scratch=$(mktemp -d -- "$tmpbase/nflow.$PBS_JOBID.XXXXXXXX")
identity=$(stat -c '%d:%i:%u' -- "$scratch")

for mode in "${modes[@]}"; do
  work="$scratch/${mode^^}"; mkdir -- "$work"; cd "$work"
  phase="$mode:plan"; Rscript --vanilla "$pkg/plan.R" prepare "$model" "$suite" "$mode" "$work" "$settings"
  phase="$mode:stage"; python3 "$pkg/stage.py" "$model" "$work" "$suite"
  cfg="$work/scenario.env"; scen="$work/NflowModel/scenario"; ns=""; [[ $mode != on ]] || ns="/nue2010fert"
  cases="$work/NflowModel/output$ns/scenarios"
  phase="$mode:Nflow"; Rscript --vanilla "$scen/run_nflow_scenarios.R" --config "$cfg"
  python3 "$pkg/verify_run.py" cases "$work" "$suite" "$mode"
  phase="$mode:Nflow_figures"
  if [[ $suite == gmd ]]; then
    Rscript --vanilla "$scen/run_nflow_scenarios.R" --config "$work/extra2020.env" --case gmd_baseline
    (cd "$work/render/NflowModel/R" && Rscript --vanilla "$pkg/gmd_plots/render.R" "$work" "$cases" \
      "$work/extra2020$ns/scenarios/gmd_baseline" "$mode" "$pkg/gmd_plots" "$pkg/gmd_plots/archive")
    python3 "$pkg/gmd_plots/verify_images.py" "$pkg/gmd_plots/default_figures.csv" "$work/render/NflowModel/output"
    mv -T -- "$work/render/NflowModel/output" "$work/NflowModel/figures"
    phase="$mode:NUE_analysis"; diag="$work/NflowModel/figures/nue_analysis"; mkdir -- "$diag"
    Rscript --vanilla "$pkg/nue_flow_tables.R" "$work" "$cases" "$mode" "$diag"
    if [[ $mode == on ]]; then
      Rscript --vanilla "$pkg/nue_reference_map.R" "$work" "$cases" "$mode" "$diag"
      if [[ $method == both ]]; then
        python3 "$pkg/nue_method_comparison.py" \
          "$scratch/OFF/NflowModel/figures/nue_analysis/nue_flow_timeseries.csv" \
          "$diag/nue_flow_timeseries.csv" "$diag/INfer_ON_minus_OFF.csv"
      fi
    fi
    phase="$mode:VISIToRN"; Rscript --vanilla "$pkg/gmd_river.R" "$model" "$work" "$cases" "$mode"
  else
    Rscript --vanilla "$scen/run_nflow_plots.R" --config "$cfg"
    mv -T -- "$work/NflowModel/plot_stage$ns/standard" "$work/NflowModel/figures"
    phase="$mode:VISIToRN"; Rscript --vanilla "$pkg/matrix_river.R" --workspace "$work" --nflow-root "$cases" --method "$mode"
    Rscript --vanilla "$pkg/matrix_figures.R" "$work" "$cases"
  fi
  phase="$mode:verify"; python3 "$pkg/verify_run.py" figures "$work" "$suite" "$mode"
  if [[ $method == both && $mode == on ]]; then
    phase=method_comparability; python3 "$pkg/verify_run.py" pair "$scratch" "$suite" both
  fi
  date -Is > "$work/VERIFIED"
  phase="$mode:publish"; python3 "$pkg/publish.py" "$work" "$dst/${mode^^}" "$model" "$suite" "$mode"
done
(cd "$pkg" && sha256sum --quiet -c package.sha256)
phase=complete
