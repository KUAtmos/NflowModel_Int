"""Compare the two checked GMD method tables (Tg N yr^-1); never join on row order."""
import argparse
import csv
import math
from pathlib import Path

LAND = ("cropland", "pasture", "total")
FIELDS = ["INfer_" + land + "_TgN_yr" for land in LAND]
HARVEST = ["OUTcrop_cropland_TgN_yr", "OUTres_cropland_TgN_yr"]
CASE_YEARS = {"gmd_baseline": (2010, 2030, 2050, 2100), "gmd_500c": (2030, 2050, 2100)}

def require(ok, msg):
    if not ok:
        raise ValueError(str(msg))

def load(path, mode):
    data = {}
    with Path(path).open(encoding="utf-8-sig", newline="") as file:
        rows = csv.DictReader(file)
        require(set(["method", "scenario", "year", "region"] + FIELDS + HARVEST) <= set(rows.fieldnames or []), path)
        for r in rows:
            c, y, g = r["scenario"], int(r["year"]), r["region"].strip()
            key = (c, y, g)
            require(r["method"].upper() == mode and y in CASE_YEARS.get(c, ()) and g and key not in data, key)
            vals = {v: float(r[v]) for v in FIELDS + HARVEST}
            require(all(math.isfinite(v) for v in vals.values()), key)
            require(math.isclose(vals[FIELDS[0]]+vals[FIELDS[1]], vals[FIELDS[2]], rel_tol=1e-8, abs_tol=1e-8), f"land totals: {key}")
            data[key] = vals
    regs = {g for c,y,g in data if (c,y)==("gmd_baseline",2010)}
    require(len(regs)==18 and "World" in regs, f"Need World + 17 regions: {regs}")
    require(set(data)=={(c,y,g) for c,years in CASE_YEARS.items() for y in years for g in regs}, "Incomplete case/year/region grid")
    for c,years in CASE_YEARS.items():
        for y in years:
            for field in FIELDS+HARVEST:
                total = math.fsum(data[c,y,g][field] for g in regs if g!="World")
                require(math.isclose(total, data[c,y,"World"][field], rel_tol=1e-8, abs_tol=1e-8), f"world versus regions: {mode} {c} {y} {field}")
    return data

def compare(off, on, out):
    a,b=load(off,"OFF"),load(on,"ON")
    require(a.keys()==b.keys(), "ON/OFF do not match")
    fields=["scenario","year","region"]
    for land in LAND:
        fields += [f"INfer_{land}_{suffix}" for suffix in ("OFF_TgN_yr","ON_TgN_yr","ON_minus_OFF_TgN_yr","change_pct_of_OFF")]
    records=[]
    for k in sorted(a,key=lambda k:(list(CASE_YEARS).index(k[0]),k[1],k[2]!="World",k[2])):
        c,y,g=k
        r=dict(zip(fields[:3],k))
        for land,f in zip(LAND,FIELDS):
            old,new=a[k][f],b[k][f]
            if y==2010:
                require(math.isclose(new,old,rel_tol=1e-8,abs_tol=1e-8), f"Methods differ for historical INfer: {g} {f}")
            vals=(old,new,new-old,100*(new-old)/old if old!=0 else None)
            for suffix,val in zip(("OFF_TgN_yr","ON_TgN_yr","ON_minus_OFF_TgN_yr","change_pct_of_OFF"),vals):
                r[f"INfer_{land}_{suffix}"]="" if val is None else format(val,".15g")
        records.append(r)
    with Path(out).open("x",encoding="utf-8",newline="") as file:
        w=csv.DictWriter(file,fields,lineterminator="\n");w.writeheader();w.writerows(records)
    return len(records)

if __name__=="__main__":
    ap=argparse.ArgumentParser(description=__doc__)
    for key in ("off","on","output"):ap.add_argument(key,type=Path)
    a=ap.parse_args(); print(f"Wrote {compare(a.off,a.on,a.output)} validated comparison rows: {a.output}")
