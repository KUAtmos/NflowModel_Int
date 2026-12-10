"""Cross-stage gates; method is orthogonal to the NUE policy axis."""
import csv
import hashlib
from pathlib import Path
import sys

def rows(p):
    with p.open(encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))

def check(value, msg):
    if not value: raise ValueError(str(msg))

def flag(s): return str(s).upper()

def cases(w,suite,method):
    plan=rows(w/"planned_cases.csv")
    base="gmd_baseline" if suite=="gmd" else "baseline"
    ns=Path("nue2010fert") if method=="on" else Path(".")
    root=w/"NflowModel/output"/ns/"scenarios"
    matrix=rows(root/"scenario_matrix_manifest.csv")
    ids={r["scenario_id"] for r in plan}
    check(len(plan)==len(ids)==(2 if suite=="gmd" else 16), "wrong scenario count")
    check(len(matrix)==len(ids) and {r["scenario_id"] for r in matrix}==ids and
          all(r["status"]=="completed" and r["exit_code"]=="0" for r in matrix), "incomplete Nflow matrix")
    sources={}
    for r in plan:
        case=r["scenario_id"]; d=root/case
        m=rows(d/"manifest.csv"); done=rows(d/"completion.csv")
        check(len(m)==len(done)==1, d); m=m[0]; done=done[0]
        years="2010,2030,2050,2100" if case==base else "2030,2050,2100"
        check(m["scenario_name"]==done["scenario_name"]==case and m["raw_scenario"]==r["raw_scenario"] and
              m["years"]==done["years"]==years and done["status"]=="completed" and
              m["use_nue2010_fertilizer"]==flag(method=="on") and
              m["scenario_nue"]==r["nue"] and m["scenario_gmd_inputs"]==flag(suite=="gmd"), d)
        inv=rows(d/"input_manifest.csv")
        for record in inv:
            k=(case,record["purpose"],record["scenario"],record["input"])
            check(k not in sources and len(record["md5"])==32,k)
            sources[k]=record["md5"]
        for y in years.split(","):
            for name in ("nflow_"+y+".rdat","OUTleadis"+y+".rdat","grid_audit_"+y+".csv"):
                check((d/name).stat().st_size>0,d/name)
            check((d/("fertilizer_estimate_"+y+".csv")).is_file()==(method=="on"),"wrong fertilizer method: "+str(d))
    return root/base, sources

def sha(p):
    h=hashlib.sha256()
    with p.open("rb") as f:
        for b in iter(lambda:f.read(2**20),b""): h.update(b)
    return h.hexdigest()

def figures(w,suite):
    n=w/"NflowModel/figures"; v=w/"VISIToRN/output"
    if suite=="gmd":
        check(len(rows(n/"figures_manifest.csv"))==40 and len(list(v.glob("*.png")))==26,"incomplete GMD figures")
        check((v/"gmd_river_products.csv").stat().st_size>0, v)
    else:
        m=rows(n/"plot_manifest.csv")
        check(len(m)==16 and len({x["scenario_name"] for x in m})==16,"incomplete Nflow figures")
        for nm in ("global_inputs","global_outputs","regional_inputs","regional_outputs","nue_comparison"):
            check((n/(nm+".png")).stat().st_size>0,nm)
        check(len(rows(v/"matrix_figures/figure_manifest.csv"))==164,"incomplete regional river products")
        c=rows(v/"matrix_route_audit/completion.csv")
        check(len(c)==1 and c[0]["routed_case_years"]=="49",c)
    with (w/"figure_index.csv").open("x",newline="") as f:
        wr=csv.writer(f); wr.writerow(["path","bytes"])
        for p in sorted(list(n.rglob("*.png"))+list(v.rglob("*.png"))):
            with p.open("rb") as h:
                check(h.read(8)==b"\x89PNG\r\n\x1a\n",p)
                h.seek(-12,2);check(h.read(12)==b"\0\0\0\0IEND\xaeB`\x82",p)
            wr.writerow([p.relative_to(w),p.stat().st_size])

def pair(w,suite):
    a,b=(cases(w/m.upper(),suite,m) for m in ("off","on"))
    check(a[1]==b[1],"Different upstream input identities across estimator methods")
    def inputs(m):
        p=w/m; return {str(Path(r["private_copy"]).relative_to(p)):r["sha256"] for r in rows(p/"staged_inputs.csv")}
    check(inputs("OFF")==inputs("ON"),"Staged program/static sources changed between methods")
    if suite=="gmd":
        def river_static(m):
            rr=rows(w/m/"VISIToRN/output/gmd_river_inputs.csv")
            return {(r["role"],Path(r["source"]).name):r["md5"] for r in rr
                    if r["role"] in ("river_input","grid","land_BaU","land_500C","code")}
        check(river_static("OFF")==river_static("ON"),"GMD routing or land-use sources changed across methods")
    # Byte-level identity is sufficient; if serialization differs verify the actual objects.
    left=a[0]/"OUTleadis2010.rdat"; right=b[0]/"OUTleadis2010.rdat"
    if sha(left)!=sha(right):
        import subprocess
        subprocess.check_call(["Rscript","--vanilla","-e",
            "a<-commandArgs(TRUE); f<-function(p){e<-new.env(); stopifnot(identical(load(p,e),'OUTleadis')); e$OUTleadis}; stopifnot(identical(f(a[1]),f(a[2])))",str(left),str(right)])
    print("Verified ON/OFF case inputs, staged sources and 2010 leaching.")

if __name__=="__main__":
    act,p,s,m=sys.argv[1:]; w=Path(p).resolve()
    if act=="cases": cases(w,s,m)
    elif act=="figures": figures(w,s)
    elif act=="pair": pair(w,s)
    else: raise ValueError(act)
