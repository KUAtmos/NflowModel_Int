"""Small staging and integrity tests, no simulation, GAMS, or PBS."""
import csv
import tempfile
from pathlib import Path
import stage
import verify_run as v

def csvfile(p, data):
    p.parent.mkdir(parents=True,exist_ok=True)
    with p.open("w",newline="") as f:
        wr=csv.DictWriter(f,fieldnames=data[0]); wr.writeheader(); wr.writerows(data)

def fails(f):
    try: f()
    except (ValueError,FileNotFoundError,FileExistsError): return
    raise AssertionError("Expected a fail-closed error")

with tempfile.TemporaryDirectory() as temp:
    tmp=Path(temp); root=tmp/"model"; w=tmp/"OFF"; w.mkdir()
    names=["data_prep.gdx","global_17_IAMC_legacy.gdx","NH3_CEDS_emissions_by_country_sector_v_2025_03_18.csv","ISO17.csv"]
    stale={Path("NflowModel/R/test.R"), Path("NflowModel/scenario/old_run.R"),
           Path("VISIToRN/Data_pd/OUTleadis2010.rdat")}
    required=(stage.NFLOW | stage.MATRIX | stage.GMD | stage.RENDER | stage.RIVER_DATA |
              stage.GMD_WATER | {stage.EDGAR})
    for rel in required | stale:
        p=root/rel; p.parent.mkdir(parents=True,exist_ok=True); p.write_text("file")
    for suite, required_code in (("gmd", "NflowModel/R/Visualization_Nmodel_newstyle.r"),
                                 ("matrix16", "NflowModel/scenario/plot_nflow_scenarios.R")):
        marker=root/required_code; marker.write_text("")
        fails(lambda:stage.check(root,suite)); marker.write_text("file")
        stage.check(root,suite)
    (w/"nflow_inputs.txt").write_text("\n".join(names))
    stage.stage(root,w,"gmd")
    assert not any((w/p).exists() for p in stale | stage.MATRIX.difference(stage.GMD))
    assert not list((w/"VISIToRN/Data_pd").iterdir())
    (w/"render/NflowModel/data/ISO17.csv").write_text("private only")
    assert (root/"NflowModel/data/ISO17.csv").read_text()==(w/"NflowModel/data/ISO17.csv").read_text()=="file"
    fails(lambda:stage.stage(root,w,"gmd"))
    matrix=tmp/"matrix"; matrix.mkdir()
    (matrix/"nflow_inputs.txt").write_text("../old_results.csv")
    fails(lambda:stage.stage(root,matrix,"matrix16"))
    assert not (matrix/"staged_inputs.csv").exists()
    (matrix/"nflow_inputs.txt").write_text("data_prep.gdx")
    stage.stage(root,matrix,"matrix16")
    assert (matrix/"NflowModel/R/Deco2.R").is_file()
    assert (matrix/"VISIToRN/scenario/prepare_natural_inputs.R").is_file()
    assert not any((matrix/p).exists() for p in stale | stage.GMD.difference(stage.MATRIX))
    plan=[dict(scenario_id=x,raw_scenario=s,nue="FALSE") for x,s in
          (("gmd_baseline","SSP2_BaU_NoCC"),("gmd_500c","SSP2_500C_CACN_NoCC"))]
    csvfile(w/"planned_cases.csv",plan)
    results=w/"NflowModel/output/scenarios"
    csvfile(results/"scenario_matrix_manifest.csv",[dict(scenario_id=r["scenario_id"],status="completed",exit_code="0") for r in plan])
    for r in plan:
        n=r["scenario_id"]; yrs=("2010," if n=="gmd_baseline" else "")+"2030,2050,2100"; p=results/n
        csvfile(p/"manifest.csv",[dict(scenario_name=n,raw_scenario=r["raw_scenario"],years=yrs,
          use_nue2010_fertilizer="FALSE",scenario_nue="FALSE",scenario_gmd_inputs="TRUE")])
        csvfile(p/"completion.csv",[dict(scenario_name=n,years=yrs,status="completed")])
        csvfile(p/"input_manifest.csv",[dict(purpose="scenario",scenario=r["raw_scenario"],input="aim_plum",md5="0"*32)])
        for y in yrs.split(","):
            for f in ("nflow_"+y+".rdat","OUTleadis"+y+".rdat","grid_audit_"+y+".csv"): (p/f).write_text("ok")
    v.cases(w,"gmd","off")
    (p/"fertilizer_estimate_2050.csv").write_text("foreign estimator output")
    fails(lambda:v.cases(w,"gmd","off"))
print("PASS: private copies, stale river cache excluded, non-overwrite, case/method gates")
