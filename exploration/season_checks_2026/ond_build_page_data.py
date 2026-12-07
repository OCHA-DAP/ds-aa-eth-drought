"""Build data.json for the ETH OND 2026 check page.

Usage: python ond_build_page_data.py <dl_dir> <out_json>
Inputs in <dl_dir>: asap_spi3_range.csv, asap_zfpar_range.csv, asap_zfpar_crop.csv (optional),
rain.csv (WFP CHIRPS), fao_asi_s1.csv, cod/eth_admin2.geojson, cod/eth_admin1.geojson
"""

import json
import sys
from pathlib import Path

import numpy as np
import pandas as pd
from shapely.geometry import mapping, shape

dl = Path(sys.argv[1])
YEAR = 2026

# ---------- return periods (Weibull, (n+1)/rank) ----------


def signed_rp(hist, v):
    """Positive = dry-side RP (rank from the driest), negative = wet-side RP."""
    hist = np.asarray([h for h in hist if np.isfinite(h)])
    allv = np.append(hist, v)
    n = len(allv)
    if v <= np.median(allv):
        return round((n + 1) / (allv <= v).sum(), 1), n
    return -round((n + 1) / (allv >= v).sum(), 1), n


def asap_table(path, dekads, start_year):
    a = pd.read_csv(path)
    a["date"] = pd.to_datetime(a.date.astype(str))
    a = a[a.date.dt.strftime("%m-%d").isin(dekads)]
    w = a.groupby(["region_name", a.date.dt.year]).value.mean().unstack()
    w = w.loc[:, start_year:YEAR]
    out = {}
    for unit, row in w.iterrows():
        if not np.isfinite(row.get(YEAR, np.nan)):
            continue
        rp, n = signed_rp(row.loc[: YEAR - 1].values, row[YEAR])
        out[unit] = dict(v=round(float(row[YEAR]), 2), rp=rp, n=n)
    return out


spi = asap_table(dl / "asap_spi3_range.csv", ["11-11"], 1989)
fpar_r = asap_table(dl / "asap_zfpar_range.csv", ["11-11"], 2001)
crop_path = dl / "asap_zfpar_crop.csv"
fpar_c = asap_table(crop_path, ["11-11"], 2001) if crop_path.exists() else {}

# ---------- ASAP unit -> COD v04 zones ----------
g = json.load(open(dl / "cod" / "eth_admin2.geojson"))
manual = {
    # COD v04 name (region) : ASAP GAUL2 unit
    ("Horo Gudru Wellega", None): "Horo Gudru W.",
    ("Kilbati /Zone 2", None): "Kilbati /Zone2",
    ("Oromo Nationality Administration", None): "Oromia",
    ("Mao-komo Special", None): "Mao Komo Special",
    ("Shager City", None): "Finfine Special",
    ("Kembata", None): "Kembata Tembaro",
    ("Tembaro Special", None): "Kembata Tembaro",
    ("Itang Special", None): "Itang Special W.",
    ("Yem", None): "Yem Special",
    ("West Omo", None): "Mirab Omo",
    ("Konta", None): "Konta Special",
    ("Alle Special", None): "Alle",
    ("Kore", None): "Amaro",
    ("Ari", None): "South Omo",
    ("East Borena", None): "Borena",
    ("East Guraghe", None): "Guraghe",
    ("Mareko Special", None): "Guraghe",
    ("Kebena Special", None): "Guraghe",
    ("Hawassa town Admin", None): "Sidama",
    ("North Gojam", None): "West Gojam",
    ("Bahir Dar town Admin", None): "West Gojam",
    # 2025 COD "Area 1-3" (region "Contested"): by centroid inside GAUL Western, North Western and Southern Tigray
    ("Area 1", None): "Western", ("Area 2", None): "North Western", ("Area 3", None): "Southern",
}
asap_units = set(spi) | set(fpar_r)
OND_NAMES = {  # framework OND zones (COD v03), by v04 name; Ari / East Borena were parts of v03 South Omo / Borena
    "Afder", "Alle Special", "Kore", "Borena", "Burji", "Daawa", "Derashe", "Doolo", "Erer",
    "Fafan", "Gamo", "Jarar", "Konso", "Korahe", "Liban", "Nogob", "Shabelle", "South Omo",
    "West Guji", "Ari", "East Borena",
}
feats = []
for f in g["features"]:
    p = f["properties"]
    name, reg = p["adm2_name"], p["adm1_name"]
    unit = manual.get((name, None))
    if unit is None and reg == "Sidama":
        unit = "Sidama"
    lower = {u.lower(): u for u in asap_units}
    if unit is None and name.lower() in lower and not (reg == "Sidama"):
        unit = lower[name.lower()]
    geom = shape(f["geometry"]).simplify(0.02, preserve_topology=True)
    feats.append(
        dict(
            type="Feature",
            geometry=mapping(geom),
            properties=dict(
                name=name,
                region=reg,
                unit=unit,
                ond=name in OND_NAMES and reg in ("Somali", "Oromia", "South Ethiopia"),
            ),
        )
    )

adm1 = json.load(open(dl / "cod" / "eth_admin1.geojson"))
adm1_feats = [
    dict(type="Feature", geometry=mapping(shape(f["geometry"]).simplify(0.02, preserve_topology=True)),
         properties=dict(name=f["properties"]["adm1_name"]))
    for f in adm1["features"]
]


def roundgeo(obj):
    if isinstance(obj, (list, tuple)):
        if len(obj) == 2 and all(isinstance(x, float) for x in obj):
            return [round(obj[0], 3), round(obj[1], 3)]
        return [roundgeo(o) for o in obj]
    if isinstance(obj, dict):
        return {k: roundgeo(v) for k, v in obj.items()}
    return obj


# ---------- CHIRPS (WFP) OND totals by year over the OND framework units ----------
ZONES = ["ET0508", "ET0712", "ET0721", "ET0412", "ET0722", "ET0507", "ET0504", "ET0502",
         "ET0710", "ET0503", "ET0713", "ET0505", "ET0509", "ET0506", "ET0707"]
r = pd.read_csv(dl / "rain.csv", parse_dates=["date"])
r = r[(r.adm_level == 2) & r.PCODE.isin(ZONES)]
r["md"] = r.date.dt.strftime("%m-%d")
r["year"] = r.date.dt.year
wts = r.groupby("PCODE").n_pixels.max()
r["w"] = r.PCODE.map(wts)


def wmean(df):
    return (df.rfh * df.w).sum() / df.w.sum()


on = r[r.md.isin(["10-01", "10-11", "10-21", "11-01", "11-11", "11-21"])]
dec = r[r.md.isin(["12-01", "12-11", "12-21"])]
on_y = on.groupby(["year", "md"]).apply(wmean).groupby("year").sum()
dec_y = dec.groupby(["year", "md"]).apply(wmean).groupby("year").sum()
clim = list(range(1991, 2021))
dec_norm = dec_y.loc[clim].mean()
years = list(range(1981, YEAR + 1))
series = []
for y in years:
    series.append(dict(year=y, octnov=round(float(on_y[y]), 1),
                       dec=round(float(dec_y[y]), 1) if y < YEAR else None))
hist_ond = (on_y + dec_y).loc[1981:YEAR - 1]
rp_dec_norm = signed_rp(hist_ond.values, on_y[YEAR] + dec_norm)[0]
rp_dec_zero = signed_rp(hist_ond.values, on_y[YEAR])[0]
rp_octnov = signed_rp(on_y.loc[1981:YEAR - 1].values, on_y[YEAR])[0]
chirps = dict(
    series=series,
    octnov_clim=round(float(on_y.loc[clim].mean()), 1),
    dec_norm=round(float(dec_norm), 1),
    octnov_pct=round(float(100 * on_y[YEAR] / on_y.loc[clim].mean())),
    rp_octnov=rp_octnov,
    rp_ond_dec_normal=rp_dec_norm,
    rp_ond_dec_zero=rp_dec_zero,
    rank_wettest_octnov=int((on_y.loc[1981:YEAR] >= on_y[YEAR]).sum()),
    n_years=len(years),
)

# ---------- FAO ASI (main-season crops, region) ----------
a = pd.read_csv(dl / "fao_asi_s1.csv", skipinitialspace=True)
a.columns = a.columns.str.strip()
a["Date"] = pd.to_datetime(a.Date)
latest = a.Date.max()
prev = a[a.Date < latest].Date.max()
x = a[a.Date.dt.strftime("%m-%d") == latest.strftime("%m-%d")].pivot_table(
    index=a.Date.dt.year, columns="Province", values="Data")
xp = a[a.Date.dt.strftime("%m-%d") == prev.strftime("%m-%d")].pivot_table(
    index=a.Date.dt.year, columns="Province", values="Data")
asi = []
for prov in ["Tigray", "Afar", "Amhara", "Oromia", "SNNPR", "Beneshangul Gumu", "Gambela"]:
    col = x[prov].dropna()
    if YEAR not in col.index:
        continue
    v = col[YEAR]
    asi.append(dict(region=prov.replace("Beneshangul Gumu", "Benishangul-Gumuz"), asi=round(float(v), 1),
                    median=round(float(col.loc[: YEAR - 1].median()), 1),
                    rank=int((col >= v).sum()), n=int(len(col)), first=int(col.index.min()),
                    prev_asi=round(float(xp[prov][YEAR]), 1), prev_rank=int((xp[prov].dropna() >= xp[prov][YEAR]).sum())))

# OND share of 1991–2020 annual rainfall per ASAP unit (ASAP dekadal rainfall, rangeland mask)
ra = pd.read_csv(dl / "asap_rain_range.csv")
ra["date"] = pd.to_datetime(ra.date.astype(str))
ra = ra[(ra.date.dt.year >= 1991) & (ra.date.dt.year <= 2020)]
ann = ra.groupby(["region_name", ra.date.dt.year]).value.sum().groupby("region_name").mean()
ondr = ra[ra.date.dt.month.isin([10, 11, 12])].groupby(["region_name", ra.date.dt.year]).value.sum().groupby("region_name").mean()
share = (100 * ondr / ann).round(1).to_dict()

# December: SEAS5 issued 1 Dec (leadtime 0) is the estimate; the 1 Nov issue (leadtime 1) is kept for comparison
outdir = Path(sys.argv[2]).parent.parent / "out"
# missing on the first run, which only provides the zone outlines for the SEAS5 step
seas5 = json.load(open(outdir / "seas5_dec_i12.json")) if (outdir / "seas5_dec_i12.json").exists() else None
seas5_nov = json.load(open(outdir / "seas5_dec.json")) if (outdir / "seas5_dec.json").exists() else None

out = dict(
    asap=dict(spi=spi, fpar_range=fpar_r, fpar_crop=fpar_c, share=share),
    seas5=seas5,
    seas5_nov=seas5_nov,
    zones=roundgeo(dict(type="FeatureCollection", features=feats)),
    regions=roundgeo(dict(type="FeatureCollection", features=adm1_feats)),
    chirps=chirps,
    asi=dict(rows=asi, date=str(latest.date()), prev_date=str(prev.date())),
)
Path(sys.argv[2]).write_text(json.dumps(out, separators=(",", ":")))
print("units spi", len(spi), "fpar_r", len(fpar_r), "fpar_c", len(fpar_c))
print("zones with no ASAP unit:", [f["properties"]["name"] for f in feats if not f["properties"]["unit"]])
print("ond zones flagged:", sorted(f["properties"]["name"] for f in feats if f["properties"]["ond"]))
print({k: v for k, v in chirps.items() if k != "series"})
print(asi)
print("size KB", round(Path(sys.argv[2]).stat().st_size / 1024))
