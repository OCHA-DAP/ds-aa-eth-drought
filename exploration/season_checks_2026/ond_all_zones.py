"""Country-wide view: every ETH admin-2 zone — Oct–Nov 2026 rain vs normal (CHIRPS) and latest NDVI anomaly.

Usage: python ond_all_zones.py <rain.csv> <ndvi.csv> <out.csv>
"""

import sys

import numpy as np
import pandas as pd

ZONES_OND = {
    "ET0508", "ET0712", "ET0721", "ET0412", "ET0722", "ET0511", "ET0723",
    "ET0507", "ET0504", "ET0502", "ET0710", "ET0503", "ET0713", "ET0505",
    "ET0509", "ET0510", "ET0506", "ET0707", "ET0415",
}
YEAR = 2026
clim = list(range(1991, 2021))

r = pd.read_csv(sys.argv[1], parse_dates=["date"])
r = r[r.adm_level == 2].copy()
r["year"] = r.date.dt.year
r["month"] = r.date.dt.month
r["md"] = r.date.dt.strftime("%m-%d")
on_dekads = ["10-01", "10-11", "10-21", "11-01", "11-11", "11-21"]

annual = r[r.year.isin(clim)].groupby(["PCODE", "year"]).rfh.sum().groupby("PCODE").mean()
ond = r[r.year.isin(clim) & r.month.isin([10, 11, 12])].groupby(["PCODE", "year"]).rfh.sum().groupby("PCODE").mean()
on = r[r.md.isin(on_dekads)].groupby(["PCODE", "year"]).rfh.sum().unstack("year")

rows = []
for z in on.index:
    hist = on.loc[z, list(range(1981, YEAR))].values
    v = on.loc[z, YEAR]
    allv = np.append(hist, v)
    rank = (allv <= v).sum()
    rows.append(
        dict(
            pcode=z,
            ond_framework_zone=z in ZONES_OND,
            ond_share_of_annual_pct=round(100 * ond[z] / annual[z]),
            octnov_mm=round(v, 1),
            octnov_pct=round(100 * v / on.loc[z, clim].mean()),
            octnov_rp=round((len(allv) + 1) / rank, 1),
        )
    )
out = pd.DataFrame(rows)

n = pd.read_csv(sys.argv[2], parse_dates=["date"])
n = n[n.adm_level == 2]
latest = n.date.max()
recent = n[n.date >= latest - pd.Timedelta(days=30)]  # last ~3 dekads
nd = recent.groupby("PCODE").viq.mean().round().rename("ndvi_pct_of_avg_last3dek")
out = out.merge(nd, left_on="pcode", right_index=True, how="left")
out.to_csv(sys.argv[3], index=False)
print("NDVI latest dekad:", latest.date(), "| dekads averaged:", sorted(recent.date.dt.date.unique()))
print(out.sort_values("octnov_pct").to_string(index=False))
