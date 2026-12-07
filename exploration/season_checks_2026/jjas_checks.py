"""Checks for the JJAS page: GPCC gauge counts over the JJAS zones; rain vs biomass cross-tab; biomass window sensitivity.

Usage: python jjas_checks.py <packed_dir> <page_data.json> <dl_dir>
"""
import json, sys
import numpy as np, pandas as pd
from shapely.geometry import shape, Point
from shapely.ops import unary_union
from shapely.prepared import prep

pk, D, dl = sys.argv[1], json.load(open(sys.argv[2])), sys.argv[3]
fw = prep(unary_union([shape(f["geometry"]) for f in D["zones"]["features"] if f["properties"]["fw"]]))
c = np.load(f"{pk}/cells.npz"); lat, lon = c["lat"], c["lon"]
idx = np.where((lat > 2) & (lat < 16) & (lon > 32) & (lon < 49))[0]
m = np.array([i for i in idx if fw.contains(Point(float(lon[i]), float(lat[i])))])
g = np.load(f"{pk}/gpcc_monitoring.npz", allow_pickle=True)
t = list(g["time"])
for ym in ["2015-06", "2015-07", "2020-06", "2020-07", "2024-06", "2024-07", "2025-06", "2025-07", "2026-06", "2026-07"]:
    if ym in t:
        ng = g["numgauge"][t.index(ym), m]
        print(ym, "gauges summed over cells:", int(np.nansum(ng)), "| cells with >=1 gauge:", int((ng > 0).sum()), "of", len(m))

# rain vs biomass cross-tab (83 framework zones)
A = D["asap"]
rows = []
for z in D["fw_zones"]:
    u = z["unit"]
    rows.append(dict(zone=z["name"], region=z["region"], rain=A["rain"].get(u, {}).get("rp"), pct=A["rain"].get(u, {}).get("v"),
                     fr=A["fpar_range"].get(u, {}).get("rp"), fc=A["fpar_crop"].get(u, {}).get("rp"), share=A["share"].get(u)))
df = pd.DataFrame(rows)
df["bio"] = np.where((df.fr >= 3) | (df.fc >= 3), "low (>=1-in-3 dry, either mask)", np.where((df.fr <= -3) | (df.fc <= -3), "high (>=1-in-3 green)", "near normal"))
df["rain5"] = df.rain >= 5
print(pd.crosstab([df.region], [df.rain5, df.bio]).to_string())
pd.set_option("display.width", 200)
print(df.sort_values(["region", "rain"], ascending=[True, False]).to_string(index=False))

# biomass window sensitivity: 21–30 Sep only vs Aug–Sep mean
def counts(path, dek):
    a = pd.read_csv(path); a["date"] = pd.to_datetime(a.date.astype(str)); a["md"] = a.date.dt.strftime("%m-%d")
    a = a[a.md.isin(dek) & (a.date.dt.year >= 2001)]
    w = a.groupby(["region_name", a.date.dt.year]).value.mean().unstack()
    n = 0
    for z in D["fw_zones"]:
        row = w.loc[z["unit"]]; v = row[2026]; h = row.loc[:2025].values; allv = np.append(h, v)
        if v <= np.median(allv) and (len(allv) + 1) / (allv <= v).sum() >= 5: n += 1
    return n
for nm, dek in [("Aug-Sep mean", [f"{mm:02d}-{d:02d}" for mm in (8, 9) for d in (1, 11, 21)]), ("21-30 Sep", ["09-21"]), ("Sep-Oct mean", [f"{mm:02d}-{d:02d}" for mm in (9, 10) for d in (1, 11, 21)])]:
    print(nm, "range>=5:", counts(f"{dl}/asap_zfpar_range.csv", dek), "crop>=5:", counts(f"{dl}/asap_zfpar_crop.csv", dek))
