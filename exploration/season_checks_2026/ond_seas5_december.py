"""SEAS5 November-issued December forecast over the OND framework zones, calibrated to CHIRPS by quantile mapping.

Usage: python ond_seas5_december.py <page_data.json> <out.json> [issue_month leadtime]
Reads SEAS5 ensemble-mean COGs from the prod blob (raster container), one per year 1981–2026:
seas5/monthly/processed/precip_em_i{YYYY}-{MM}-01_lt{L}.tif. Default 11 1 (issued 1 Nov, December);
12 0 = issued 1 Dec, December.
"""

import json
import sys

import numpy as np
import ocha_stratus as stratus
from rasterio.enums import Resampling
from shapely.geometry import shape
from shapely.ops import unary_union

D = json.load(open(sys.argv[1]))
IM, LT = (int(sys.argv[3]), int(sys.argv[4])) if len(sys.argv) > 4 else (11, 1)
ond = unary_union([shape(f["geometry"]) for f in D["zones"]["features"] if f["properties"]["ond"]])
minx, miny, maxx, maxy = ond.bounds

vals = {}
for y in range(1981, 2027):
    da = stratus.open_blob_cog(f"seas5/monthly/processed/precip_em_i{y}-{IM:02d}-01_lt{LT}.tif", stage="prod", container_name="raster")
    da = da.squeeze(drop=True)
    sub = da.rio.clip_box(minx - 1, miny - 1, maxx + 1, maxy + 1).load().astype("float32")
    sub = sub.rio.write_nodata(np.nan, encoded=False)
    # upsample to 0.05° (nearest) before masking, as the team's raster-stats does
    up = sub.rio.reproject(sub.rio.crs, resolution=0.05, resampling=Resampling.nearest)
    cl = up.rio.clip([ond], all_touched=False, drop=True)
    yname = "y" if "y" in cl.dims else "lat"
    w = np.cos(np.deg2rad(cl[yname])).broadcast_like(cl).where(np.isfinite(cl))
    vals[y] = float((cl * w).sum() / w.sum())
    print(y, round(vals[y], 3), flush=True)

# CHIRPS December series (WFP units, weighted) from the page data
ch = {d["year"]: d["dec"] for d in D["chirps"]["series"] if d["dec"] is not None}
on26 = [d for d in D["chirps"]["series"] if d["year"] == 2026][0]["octnov"]
hist_years = [y for y in range(1981, 2026) if y in ch]
s5_hist = np.array([vals[y] for y in hist_years])
ch_hist = np.array([ch[y] for y in hist_years])
s5_now = vals[2026]

# empirical (Weibull) non-exceedance probability of the 2026 forecast among past forecasts
p = ((s5_hist < s5_now).sum() + 0.5 * (s5_hist == s5_now).sum() + 0.5) / (len(s5_hist) + 1)
# same (n+1) plotting position on both sides of the mapping
dec_cal = float(np.quantile(ch_hist, p, method="weibull"))
# allowing for forecast error: least-squares regression of CHIRPS December on the forecast
slope, icept = np.polyfit(s5_hist, ch_hist, 1)
dec_reg = float(slope * s5_now + icept)
# forecast return period among past forecasts (dry side if below median)
allv = np.append(s5_hist, s5_now)
n = len(allv)
rp_fc = (n + 1) / (allv <= s5_now).sum() if s5_now <= np.median(allv) else -(n + 1) / (allv >= s5_now).sum()

ond_hist = np.array([d["octnov"] + d["dec"] for d in D["chirps"]["series"] if d["dec"] is not None and d["year"] < 2026])
est = on26 + dec_cal
allo = np.append(ond_hist, est)
def rp_of(e):
    a = np.append(ond_hist, e)
    return (len(a) + 1) / (a <= e).sum() if e <= np.median(a) else -(len(a) + 1) / (a >= e).sum()


rp_ond = rp_of(est)
# range of December totals that give the same Oct–Dec return period
grid = np.round(np.arange(0, 80.01, 0.1), 1)
same = [g for g in grid if rp_of(on26 + g) == rp_ond]
band = (min(same), max(same))
# skill check: correlation of SEAS5 Nov-issued December with CHIRPS December
r = float(np.corrcoef(s5_hist, ch_hist)[0, 1])

out = dict(
    issue_month=IM,
    leadtime=LT,
    seas5_by_year={str(k): round(v, 3) for k, v in vals.items()},
    s5_now=round(s5_now, 3),
    s5_pct_of_hindcast_mean=round(100 * s5_now / s5_hist.mean()),
    percentile=round(100 * p),
    rp_forecast=round(rp_fc, 1),
    dec_calibrated_mm=round(dec_cal, 2),
    dec_regression_mm=round(dec_reg, 2),
    dec_same_rp_band_mm=[float(band[0]), float(band[1])],
    dec_chirps_mean_mm=round(float(ch_hist.mean()), 1),
    ond_estimate_mm=round(est, 2),
    rp_ond_estimate=round(rp_ond, 1),
    r_seas5_chirps_dec=round(r, 2),
    n=len(hist_years),
)
json.dump(out, open(sys.argv[2], "w"))
print({k: v for k, v in out.items() if k != "seas5_by_year"})
