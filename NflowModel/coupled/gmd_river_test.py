"""No writes. Optionally inspect two existing real GMD scenario cache roots."""
import sys
from pathlib import Path
from unittest.mock import patch
import gmd_river_stage as g


def fixture(case, raw, years, mode):
    name = "results_" + raw + ".gdx"
    manifest = dict(scenario_name=case, raw_scenario=raw, scenario_gmd_inputs="TRUE",
                    scenario_500c=("TRUE" if case == "gmd_500c" else "FALSE"),
                    scenario_air_pollution="FALSE", scenario_nue="FALSE", scenario_demfwr="FALSE",
                    use_nue2010_fertilizer=("TRUE" if mode == "on" else "FALSE"),
                    years=",".join(map(str,years)))
    done = dict(status="completed",scenario_name=case,years=manifest["years"])
    rows = [dict(scenario=raw,input=key,path="/data/" + f,purpose="scenario")
            for key,f in [("aim_plum",name),("aimhub","global_17_IAMC_legacy.gdx")]]
    return manifest,done,rows


def main():
    for case, tag, raw, years in g.GMD:
        for mode in ("on","off"):
            for wrong in (None,"mode", "duplicate land", "wrong family", "incomplete", "missing year"):
                m,c,r = fixture(case,raw,years,mode)
                if wrong == "mode":
                    m["use_nue2010_fertilizer"] = "FALSE" if mode=="on" else "TRUE"
                elif wrong == "wrong family":
                    r[0]["path"] = r[0]["path"].replace(".gdx","_No.gdx")
                elif wrong == "duplicate land":
                    r.append(r[0])
                elif wrong == "incomplete":
                    c["status"]="running"
                elif wrong == "missing year":
                    m["years"]=c["years"]="2030"
                with patch.object(g,"one",side_effect=[m,c]), patch.object(g,"rows",return_value=r):
                    try:
                        g.check_case(Path("fixture"),case,raw,years,mode)
                    except ValueError:
                        if wrong is None:
                            raise
                    else:
                        if wrong is not None:
                            raise ValueError("Invalid fixture accepted: " + wrong)
    if len(sys.argv)>1:
        if len(sys.argv)!=3:
            raise ValueError("Supply both OFF and ON case roots")
        for case,tag,raw,years in g.GMD:
            for mode,p in zip(("off","on"),sys.argv[1:]):
                row=g.check_case(Path(p)/case,case,raw,years,mode)
                print("PASS:",mode,raw,row["md5"])
    print("PASS: both methods and both scenarios, rejected five malformed fixtures each")


if __name__=="__main__":
    main()
