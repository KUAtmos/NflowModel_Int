"""No cluster/scheduler calls. Test diagnostics comparison and explicit result inventory."""
import csv
import importlib.util
import random
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

COUPLED = Path(__file__).resolve().parents[2] / "coupled"

def module(name):
    spec = importlib.util.spec_from_file_location(name, COUPLED / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod

cmp = module("nue_method_comparison")
pub = module("publish")
LAND_FIELDS = ["INfer_" + land + "_TgN_yr" for land in ("cropland", "pasture", "total")]
YIELD_FIELDS = ["OUTcrop_cropland_TgN_yr", "OUTres_cropland_TgN_yr"]
REGIONS = "BRA CAN CHN CIS IND JPN TUR USA XAF XER XE25 XLM XME XNF XOC XSA XSE".split()
YEARS = {"gmd_baseline": (2010, 2030, 2050, 2100), "gmd_500c": (2030, 2050, 2100)}

def write_table(path, rows):
    with path.open("w", newline="", encoding="utf-8") as f:
        wr = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
        wr.writeheader(); wr.writerows(rows)

def build_table(mode):
    rows = []
    for case, yrs in YEARS.items():
        for year in yrs:
            regional = []
            for i, region in enumerate(REGIONS):
                base = (0.0 if i == 0 else i + (year-2010)/10 + (case=="gmd_500c"))
                crop = base + ((i-5)/2.0 if mode=="ON" and year!=2010 else 0)
                pasture = base / 3
                vals = dict(zip(LAND_FIELDS + YIELD_FIELDS, (crop,pasture,crop+pasture,base*.75,base*.125)))
                regional.append(dict(method=mode,scenario=case,year=year,region=region,**vals))
            world = {key:sum(r[key] for r in regional) for key in LAND_FIELDS + YIELD_FIELDS}
            rows.extend(regional + [dict(method=mode,scenario=case,year=year,region="World",**world)])
    return rows

class Comparison(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        root = Path(self.temp.name)
        self.off,self.on,self.out=(root/n for n in ("off.csv","on.csv","diff.csv"))
        self.base, self.changed = build_table("OFF"), build_table("ON")
        write_table(self.off,self.base)

    def reject(self):
        write_table(self.on,self.changed)
        with self.assertRaises((ValueError,KeyError)): cmp.compare(self.off,self.on,self.out)
        self.assertFalse(self.out.exists(), "Must not expose an invalid partial output")

    def test_shuffled_keys_unit_arithmetic_zero_percent_and_preserve_inputs(self):
        random.Random(57).shuffle(self.changed)
        write_table(self.on,self.changed)
        original = (self.off.read_bytes(), self.on.read_bytes())
        self.assertEqual(cmp.compare(self.off,self.on,self.out),126)
        with self.out.open(encoding="utf-8",newline="") as f:
            out = list(csv.DictReader(f))
        self.assertEqual(len(out),126)
        for row in out:
            case,y,reg = row["scenario"],int(row["year"]),row["region"]
            indices = range(17) if reg == "World" else [REGIONS.index(reg)]
            delta = sum((i-5)/2 for i in indices) if y != 2010 else 0.0
            off_val = sum((0 if i==0 else i+(y-2010)/10 + int(case=="gmd_500c"))*4/3 for i in indices)
            for key,expected in (("INfer_total_OFF_TgN_yr",off_val),("INfer_total_ON_TgN_yr",off_val+delta),
                                 ("INfer_total_ON_minus_OFF_TgN_yr",delta),("INfer_pasture_ON_minus_OFF_TgN_yr",0)):
                self.assertAlmostEqual(float(row[key]),expected,places=10)
            pct=row["INfer_total_change_pct_of_OFF"]
            if off_val==0: self.assertEqual(pct,"")
            else: self.assertAlmostEqual(float(pct),100*delta/off_val,places=10)
        published=self.out.read_bytes()
        with self.assertRaises(FileExistsError): cmp.compare(self.off,self.on,self.out)
        self.assertEqual(self.out.read_bytes(),published)
        self.assertEqual((self.off.read_bytes(),self.on.read_bytes()),original)

    def test_duplicate_key(self):
        self.changed.append(self.changed[5]); self.reject()

    def test_missing_region(self):
        self.changed.pop(-3); self.reject()

    def test_missing_case_year(self):
        self.changed=[r for r in self.changed if not (r["scenario"]=="gmd_500c" and r["year"]==2050)]
        self.reject()

    def test_extra_reference_case(self):
        self.changed.append(dict(self.changed[0],scenario="gmd_500c")); self.reject()

    def test_method_label_swapped(self):
        self.changed[4]["method"]="OFF"; self.reject()

    def test_method_regions_do_not_match(self):
        for row in self.changed:
            if row["region"]=="CHN":row["region"]="UNKNOWN"
        self.reject()

    def test_nonfinite_flow(self):
        for nonfinite in ("NaN","Inf"):
            with self.subTest(nonfinite=nonfinite):
                self.changed[3][YIELD_FIELDS[0]]=nonfinite; self.reject()

    def test_wrong_global_crop_output_with_regional_sum_unchanged(self):
        self.changed[-1][YIELD_FIELDS[1]]+=2; self.reject()

    def test_land_components_do_not_close(self):
        self.changed[-3][LAND_FIELDS[2]]+=1; self.reject()

    def test_historical_difference_even_with_all_totals_balanced(self):
        for row in self.changed:
            if row["year"]==2010 and row["region"] in ("CHN","World"):
                row[LAND_FIELDS[0]]+=1; row[LAND_FIELDS[2]]+=1
        self.reject()

    def test_missing_field(self):
        for row in self.changed: del row[YIELD_FIELDS[-1]]
        self.reject()


class ExplicitResults(unittest.TestCase):
    def test_off_on_both_and_stale_sibling(self):
        diag=Path("NflowModel/figures/nue_analysis")
        common={"nue_flow_timeseries.csv"}
        on=common|{"NUE_2010_cropland_map.png","NUE_2010_cropland_grid.csv"}
        with tempfile.TemporaryDirectory() as scratch:
            s=Path(scratch)
            cfg=s/"gmd_plots/default_figures.csv"; cfg.parent.mkdir()
            write_table(cfg,[{"filename":f"contract_{n}.png"} for n in range(40)])
            for w in (s/"job/OFF",s/"job/ON",s/"wrongjob/OFF"):
                (w/diag).mkdir(parents=True)
                diffs=w/"VISIToRN/output/Differential_csv"; diffs.mkdir(parents=True)
                for name in ("long","summary"):
                    (diffs/f"Nload_differential_decomposition_4factor_{name}_20261210_100203.csv").touch()
            def requirements(mode):
                inv=pub.Inventory(s/"job"/mode,"gmd",mode).build().items
                return {out.name for path,(out,how) in inv.items() if path.parent==diag}
            with patch.object(pub,"__file__",str(s/"publish.py")):
                self.assertEqual(requirements("OFF"),common)
                (s/"wrongjob/OFF"/diag/"nue_flow_timeseries.csv").touch()
                (s/"job/ON"/diag/"stale_extra.png").touch()
                self.assertEqual(requirements("ON"),on)
                (s/"job/OFF"/diag/"nue_flow_timeseries.csv").touch()
                self.assertEqual(requirements("ON"),on|{"INfer_ON_minus_OFF.csv"})
                self.assertEqual(requirements("OFF"),common)

if __name__=="__main__": unittest.main()
