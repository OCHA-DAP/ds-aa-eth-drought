"""OND 2026 rainfall check for the ETH OND framework zones (CHIRPS via WFP/HDX, admin-2 dekadal).

Usage: python ond_chirps_zones.py <rain.csv> <out.csv>
"""

import sys

import numpy as np
import pandas as pd

ZONES = [
    "ET0508", "ET0712", "ET0721", "ET0412", "ET0722", "ET0511", "ET0723",
    "ET0507", "ET0504", "ET0502", "ET0710", "ET0503", "ET0713", "ET0505",
    "ET0509", "ET0510", "ET0506", "ET0707", "ET0415",
]
YEAR = 2026

r = pd.read_csv(sys.argv[1], parse_dates=["date"])
r = r[(r.adm_level == 2) & r.PCODE.isin(ZONES)].copy()
r["year"] = r.date.dt.year
r["md"] = r.date.dt.strftime("%m-%d")

on_dekads = ["10-01", "10-11", "10-21", "11-01", "11-11", "11-21"]
dec_dekads = ["12-01", "12-11", "12-21"]

on = r[r.md.isin(on_dekads)].groupby(["PCODE", "year"]).rfh.agg(["sum", "count"])
on = on[on["count"] == 6]["sum"].unstack("year")
dec = r[r.md.isin(dec_dekads)].groupby(["PCODE", "year"]).rfh.agg(["sum", "count"])
dec = dec[dec["count"] == 3]["sum"].unstack("year")

hist_years = list(range(1981, YEAR))
clim = list(range(1991, 2021))
rows = []
for z in on.index:
    on_hist = on.loc[z, hist_years]
    ond_hist = on_hist + dec.loc[z, hist_years]
    on_now = on.loc[z, YEAR]
    dec_clim = dec.loc[z, clim].mean()
    dec_share = dec_clim / (on.loc[z, clim].mean() + dec_clim)

    def rp_dry(value, hist):
        # Weibull: rank of the value among hist + value, driest = 1; RP = (n + 1) / rank
        allv = np.append(hist.values, value)
        rank = (allv <= value).sum()
        return (len(allv) + 1) / rank, rank

    rp_on, rank_on = rp_dry(on_now, on_hist)
    ond_normal_dec = on_now + dec_clim
    rp_ond_nd, _ = rp_dry(ond_normal_dec, ond_hist)
    # if December brought nothing at all — worst case
    rp_ond_zero, _ = rp_dry(on_now, ond_hist)
    rows.append(
        dict(
            pcode=z,
            octnov_mm=round(on_now, 1),
            octnov_clim_mm=round(on.loc[z, clim].mean(), 1),
            octnov_pct=round(100 * on_now / on.loc[z, clim].mean()),
            octnov_rank_driest=f"{rank_on}/{len(hist_years) + 1}",
            octnov_rp=round(rp_on, 1),
            dec_clim_mm=round(dec_clim, 1),
            dec_share_pct=round(100 * dec_share),
            ond_pct_if_dec_normal=round(100 * ond_normal_dec / ond_hist[clim].mean()),
            ond_rp_if_dec_normal=round(rp_ond_nd, 1),
            ond_rp_if_dec_zero=round(rp_ond_zero, 1),
        )
    )

out = pd.DataFrame(rows).sort_values("octnov_pct")
out.to_csv(sys.argv[2], index=False)
print(out.to_string(index=False))
# also save per-year Oct–Nov series for charting
on.T.to_csv(sys.argv[2].replace(".csv", "_octnov_by_year.csv"))
dec.T.to_csv(sys.argv[2].replace(".csv", "_dec_by_year.csv"))
