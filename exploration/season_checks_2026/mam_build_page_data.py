"""Build data.json for the ETH MAM 2026 check page (return-period maps only).

Usage: python mam_build_page_data.py <dl_dir> <mam_zones_csv> <out_json>
Inputs in <dl_dir>: asap_rain_range.csv, asap_zfpar_range.csv, asap_zfpar_crop.csv,
cod/eth_admin2.geojson, cod/eth_admin1.geojson
<mam_zones_csv>: framework MAM zone list (COD v03 pcodes + names), from the dev blob.
ERA5 is read from <out_json>/../../era5_units.json when it exists (mam_era5_units.py).

The return-period and trend functions are the same as in jjas_build_page_data.py.
"""

import json
import sys
from pathlib import Path

import numpy as np
import pandas as pd
from shapely.geometry import mapping, shape
from shapely.ops import unary_union

dl = Path(sys.argv[1])
YEAR = 2026
MONTHS = (3, 4, 5)
MAM_DEK = [f"{m:02d}-{d:02d}" for m in MONTHS for d in (1, 11, 21)]
BIO_DEK = [f"{m:02d}-{d:02d}" for m in (4, 5) for d in (1, 11, 21)]  # Apr–May, the season's last two months
BIO_ALT = [f"{m:02d}-{d:02d}" for m in (5, 6) for d in (1, 11, 21)]  # May–Jun, one month later (Method)
CLIM = list(range(1991, 2021))


def signed_rp(hist, v):
    """Positive = dry-side RP (rank from the driest), negative = wet-side RP."""
    hist = np.asarray([h for h in hist if np.isfinite(h)])
    allv = np.append(hist, v)
    n = len(allv)
    if v <= np.median(allv):
        return round((n + 1) / (allv <= v).sum(), 1), n
    return -round((n + 1) / (allv >= v).sum(), 1), n


def read_asap(path):
    a = pd.read_csv(path)
    a["date"] = pd.to_datetime(a.date.astype(str))
    a["md"] = a.date.dt.strftime("%m-%d")
    a["year"] = a.date.dt.year
    return a


def yearly_counts(wide, start_year, units, rp_min=5):
    """For each year, how many of `units` rank at 1-in-rp_min or rarer within the full record (2026 included),
    on the dry/low side and on the wet/high side. Ties take the larger rank, as signed_rp does."""
    w = wide.loc[list(units), start_year:YEAR]
    n = w.shape[1]
    med = w.median(axis=1)
    dry = ((n + 1) / w.rank(axis=1, method="max") >= rp_min) & w.le(med, axis=0)
    wet = ((n + 1) / w.rank(axis=1, method="max", ascending=False) >= rp_min) & w.gt(med, axis=0)
    return {"dry": {int(y): int(c) for y, c in dry.sum(axis=0).items()},
            "wet": {int(y): int(c) for y, c in wet.sum(axis=0).items()}}


def rp_table(wide, start_year, pct=False, clim=CLIM):
    """wide: index unit, columns year. Returns {unit: {v, rp, n}}; v = % of the `clim` mean if pct."""
    wide = wide.loc[:, start_year:YEAR]
    out = {}
    for unit, row in wide.iterrows():
        if not np.isfinite(row.get(YEAR, np.nan)):
            continue
        rp, n = signed_rp(row.loc[: YEAR - 1].values, row[YEAR])
        v = 100 * row[YEAR] / row.loc[clim].mean() if pct else row[YEAR]
        out[unit] = dict(v=round(float(v), 2), rp=rp, n=n)
    return out


def line_departures(years, values, year_new):
    """Straight line fitted to (years, values); departures put on one scale for ranking.
    The fitted years' departures are shrunk by the fit (variance factor 1 - h) and the new year's is an
    extrapolation (1 + h), so each is divided by the square root of its factor. Returns the scaled
    departures of the fitted years, the scaled and plain departure of the new year (given its value
    later), the line's value in year_new and the slope."""
    x = np.asarray(years, float); y = np.asarray(values, float); n = len(x)
    b, a = np.polyfit(x, y, 1)
    sxx = ((x - x.mean()) ** 2).sum()
    h = 1 / n + (x - x.mean()) ** 2 / sxx
    h_new = 1 / n + (year_new - x.mean()) ** 2 / sxx
    scaled = (y - (a + b * x)) / np.sqrt(1 - h)
    return scaled, np.sqrt(1 + h_new), a + b * year_new, b


def detrend(wide, start_year):
    """Per row, a straight line fitted to start_year..YEAR-1 (2026 left out so the target year doesn't pull the line).
    Returns departures from the line on one scale for ranking (every year, 2026 included), the plain 2026
    departure, the line's YEAR value and its slope, per row."""
    w = wide.loc[:, start_year:YEAR]
    res = w * np.nan
    plain26, fit26, slope = {}, {}, {}
    for u, row in w.iterrows():
        hist = row.loc[: YEAR - 1].dropna()
        if len(hist) < 10:
            continue
        sc, k_new, f26, b = line_departures(hist.index.values, hist.values, YEAR)
        res.loc[u, hist.index] = sc
        if np.isfinite(row.get(YEAR, np.nan)):
            plain26[u] = row[YEAR] - f26
            res.loc[u, YEAR] = plain26[u] / k_new
        fit26[u], slope[u] = f26, b
    return res, plain26, fit26, slope


def rp_table_dt(wide, start_year, pct=False):
    """As rp_table, on departures from each row's trend. v = % of the trend's YEAR value if pct, else the
    plain departure. No percentage where the line has fallen below half the 1991-2020 mean, since a
    percentage of it means little."""
    res, plain26, fit26, _ = detrend(wide, start_year)
    out = {}
    for u, row in res.iterrows():
        if u not in plain26:
            continue
        rp, n = signed_rp(row.loc[: YEAR - 1].values, row[YEAR])
        if pct:
            ok = fit26[u] > 0.5 * wide.loc[u, CLIM].mean()
            v = 100 * wide.loc[u, YEAR] / fit26[u] if ok else None
        else:
            v = plain26[u]
        out[u] = dict(v=None if v is None else round(float(v), 2), rp=rp, n=n)
    return out, res


# ---------- per-unit MAM rain (ASAP dekadal rainfall, CHIRPS) ----------
ra = read_asap(dl / "asap_rain_range.csv")
mm = ra[ra.md.isin(MAM_DEK)].groupby(["region_name", "year"]).value.agg(["sum", "count"])
mm = mm[mm["count"] == len(MAM_DEK)]["sum"].unstack("year")
rain = rp_table(mm, 1989, pct=True)
rain_dt, MM_RES = rp_table_dt(mm, 1989, pct=True)


def rain_wide(months):
    dek = [f"{m:02d}-{d:02d}" for m in months for d in (1, 11, 21)]
    w = ra[ra.md.isin(dek)].groupby(["region_name", "year"]).value.agg(["sum", "count"])
    return w[w["count"] == len(dek)]["sum"].unstack("year")


# March alone and April–May: 2026 had a very wet March and a dry April–May, which the season total hides
MAR_WIDE, AM_WIDE = rain_wide((3,)), rain_wide((4, 5))
split = dict(mar=rp_table(MAR_WIDE, 1989, pct=True), mar_dt=rp_table_dt(MAR_WIDE, 1989, pct=True)[0],
             am=rp_table(AM_WIDE, 1989, pct=True), am_dt=rp_table_dt(AM_WIDE, 1989, pct=True)[0])

# MAM share of 1991–2020 annual rain
rc = ra[ra.year.isin(CLIM)]
ann = rc.groupby(["region_name", "year"]).value.sum().groupby("region_name").mean()
mmr = rc[rc.date.dt.month.isin(MONTHS)].groupby(["region_name", "year"]).value.sum().groupby("region_name").mean()
share = (100 * mmr / ann).round(1).to_dict()


# ---------- per-unit biomass: FPAR z-score, mean over Apr–May ----------
def fpar_wide(f, dek):
    w = f[f.md.isin(dek)].groupby(["region_name", "year"]).value.agg(["mean", "count"])
    return w[w["count"] == len(dek)]["mean"].unstack("year")


FR_ALL, FC_ALL = read_asap(dl / "asap_zfpar_range.csv"), read_asap(dl / "asap_zfpar_crop.csv")
FR_WIDE, FC_WIDE = fpar_wide(FR_ALL, BIO_DEK), fpar_wide(FC_ALL, BIO_DEK)
fpar_r, fpar_c = rp_table(FR_WIDE, 2001), rp_table(FC_WIDE, 2001)
fpar_r_dt, FR_RES = rp_table_dt(FR_WIDE, 2001)
fpar_c_dt, FC_RES = rp_table_dt(FC_WIDE, 2001)

# ---------- framework MAM zones -> ASAP units ----------
zl = pd.read_csv(sys.argv[2])
units = set(ra.region_name)
lower = {u.lower(): u for u in units}
z_manual = {"Horo Gudru Wellega": "Horo Gudru W.", "Itang Special woreda": "Itang Special W."}
zones = []
for _, row in zl.iterrows():
    u = z_manual.get(row.adm2_name) or lower.get(row.adm2_name.lower())
    zones.append(dict(pcode=row.adm2_pcode, name=row.adm2_name, region=row.adm1_name, unit=u))
MAM_UNITS = {z["unit"] for z in zones if z["unit"]}
unmatched = [z["name"] for z in zones if not z["unit"]]
assert not unmatched, f"MAM zones with no ASAP unit: {unmatched}"

# biomass window check: May–Jun (one month later) against Apr–May (used), zones at 1-in-5 or rarer on each side
def n5(table):
    rps = [table[u]["rp"] for u in MAM_UNITS if u in table]
    return dict(low=int(sum(r >= 5 for r in rps)), high=int(sum(r <= -5 for r in rps)))


alt_r, alt_c = fpar_wide(FR_ALL, BIO_ALT), fpar_wide(FC_ALL, BIO_ALT)
bio_alt = dict(
    raw=dict(range=n5(rp_table(alt_r, 2001)), crop=n5(rp_table(alt_c, 2001))),
    dt=dict(range=n5(rp_table_dt(alt_r, 2001)[0]), crop=n5(rp_table_dt(alt_c, 2001)[0])),
)

# March's share of the March–May total, per framework unit: 2026 against the 1991–2020 mean (medians over units)
fu_r = sorted(MAM_UNITS)
mar_share = dict(
    y2026=round(float((100 * MAR_WIDE.loc[fu_r, YEAR] / mm.loc[fu_r, YEAR]).median()), 0),
    clim=round(float((100 * MAR_WIDE.loc[fu_r, CLIM].mean(axis=1) / mm.loc[fu_r, CLIM].mean(axis=1)).median()), 0),
)

# ---------- ERA5 March–May per unit (mam_era5_units.py; made from this script's first-run zones) ----------
e5_path = Path(sys.argv[3]).parent.parent / "era5_units.json"
E5_WIDE = E5_RES = None
era5 = era5_dt = era5_gap = {}
if e5_path.exists():
    E5_WIDE = pd.DataFrame(json.load(open(e5_path))["mam_mm"]).rename(columns=int).sort_index(axis=1)
    era5 = rp_table(E5_WIDE, 1981, pct=True)
    era5_dt, E5_RES = rp_table_dt(E5_WIDE, 1981, pct=True)
    # ERA5 minus CHIRPS, each as % of its own 1991-2020 mean, per framework unit (Method). Both are scaled to
    # 1991-2020, so the gap averages near zero there by construction; what matters is the recent run of years.
    fu = sorted(MAM_UNITS & set(E5_WIDE.index) & set(mm.index))
    gz = (100 * E5_WIDE.loc[fu].div(E5_WIDE.loc[fu, CLIM].mean(axis=1), axis=0)
          - 100 * mm.loc[fu].div(mm.loc[fu, CLIM].mean(axis=1), axis=0))
    gap = gz.mean().dropna()
    run_start = YEAR - 1  # first year of the run of negative yearly gaps that ends in YEAR-1
    while run_start - 1 in gap.index and gap[run_start - 1] < 0:
        run_start -= 1
    era5_gap = dict(
        run_start=int(run_start) if gap[YEAR - 1] < 0 else None,
        run_mean=round(float(gap.loc[run_start:YEAR - 1].mean()), 1),
        min_before=(lambda r: None if pd.isna(r) else round(float(r), 1))(gap.loc[:run_start - 1].rolling(5).mean().min()),
        y2026_median=round(float(gz[YEAR].median()), 1), y2026_neg=int((gz[YEAR] < 0).sum()), n=len(fu),
        mm_clim=dict(era5=round(float(E5_WIDE.loc[fu, CLIM].mean(axis=1).mean())), chirps=round(float(mm.loc[fu, CLIM].mean(axis=1).mean()))),
    )
else:
    print("no", e5_path, "yet: ERA5 map left empty; run mam_era5_units.py and build again")


# ---------- ASAP unit -> COD v04 zones (map geometry) ----------
g = json.load(open(dl / "cod" / "eth_admin2.geojson"))
manual = {
    "Horo Gudru Wellega": "Horo Gudru W.", "Kilbati /Zone 2": "Kilbati /Zone2",
    "Oromo Nationality Administration": "Oromia", "Mao-komo Special": "Mao Komo Special",
    "Shager City": "Finfine Special", "Kembata": "Kembata Tembaro", "Tembaro Special": "Kembata Tembaro",
    "Itang Special": "Itang Special W.", "Yem": "Yem Special", "West Omo": "Mirab Omo",
    "Konta": "Konta Special", "Alle Special": "Alle", "Kore": "Amaro", "Ari": "South Omo",
    "East Borena": "Borena", "East Guraghe": "Guraghe", "Mareko Special": "Guraghe",
    "Kebena Special": "Guraghe", "Hawassa town Admin": "Sidama", "North Gojam": "West Gojam",
    "Bahir Dar town Admin": "West Gojam",
    # 2025 COD "Area 1-3" (region "Contested"): by centroid inside GAUL Western, North Western and Southern Tigray
    "Area 1": "Western", "Area 2": "North Western", "Area 3": "Southern",
}


def cod_unit(p):
    name, reg = p["adm2_name"], p["adm1_name"]
    unit = manual.get(name)
    if unit is None and reg == "Sidama":
        unit = "Sidama"
    if unit is None and reg != "Sidama":
        unit = lower.get(name.lower())
    return unit


feats = []
for f in g["features"]:
    p = f["properties"]
    unit = cod_unit(p)
    geom = shape(f["geometry"]).simplify(0.02, preserve_topology=True)
    feats.append(dict(type="Feature", geometry=mapping(geom),
                      properties=dict(name=p["adm2_name"], region=p["adm1_name"], unit=unit, fw=unit in MAM_UNITS)))
no_unit = [(f["properties"]["name"], f["properties"]["region"]) for f in feats if not f["properties"]["unit"]]
if no_unit:
    print("2025 COD zones with no ASAP unit (drawn as no data):", no_unit)
missing_on_map = MAM_UNITS - {f["properties"]["unit"] for f in feats}
assert not missing_on_map, f"MAM units with no 2025 COD zone on the map: {missing_on_map}"

fw_outline = unary_union([shape(f["geometry"]).buffer(0) for f in g["features"] if cod_unit(f["properties"]) in MAM_UNITS])
fw_outline = fw_outline.buffer(0.01).buffer(-0.01).simplify(0.02, preserve_topology=True)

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


out = dict(
    asap=dict(rain=rain, fpar_range=fpar_r, fpar_crop=fpar_c, share=share, era5=era5,
              rain_dt=rain_dt, fpar_range_dt=fpar_r_dt, fpar_crop_dt=fpar_c_dt, era5_dt=era5_dt),
    fw_zones=zones,
    fw_outline=roundgeo(mapping(fw_outline)),
    zones=roundgeo(dict(type="FeatureCollection", features=feats)),
    regions=roundgeo(dict(type="FeatureCollection", features=adm1_feats)),
    bio_alt=bio_alt,
    era5_gap=era5_gap,
    split=split,
    mar_share=mar_share,
    counts=dict(rain=yearly_counts(mm, 1989, MAM_UNITS), rain_dt=yearly_counts(MM_RES, 1989, MAM_UNITS),
                fpar_range=yearly_counts(FR_WIDE, 2001, MAM_UNITS), fpar_range_dt=yearly_counts(FR_RES, 2001, MAM_UNITS),
                fpar_crop=yearly_counts(FC_WIDE, 2001, MAM_UNITS), fpar_crop_dt=yearly_counts(FC_RES, 2001, MAM_UNITS),
                **({"era5": yearly_counts(E5_WIDE, 1981, MAM_UNITS), "era5_dt": yearly_counts(E5_RES, 1981, MAM_UNITS)}
                   if E5_WIDE is not None else {})),
)
Path(sys.argv[3]).write_text(json.dumps(out, separators=(",", ":")))

# ---------- quick look ----------
def rec(t, u):
    r = t.get(u)
    return None if r is None else r["rp"]


fw = pd.DataFrame([dict(zone=z["name"], region=z["region"], unit=z["unit"],
                        rain=rec(rain, z["unit"]), rain_dt=rec(rain_dt, z["unit"]), pct=rain.get(z["unit"], {}).get("v"),
                        era5=rec(era5, z["unit"]), era5_dt=rec(era5_dt, z["unit"]),
                        fr=rec(fpar_r, z["unit"]), fr_dt=rec(fpar_r_dt, z["unit"]),
                        fc=rec(fpar_c, z["unit"]), fc_dt=rec(fpar_c_dt, z["unit"]),
                        share=share.get(z["unit"])) for z in zones])
pd.set_option("display.width", 220)
for c in ["rain", "rain_dt", "era5", "era5_dt", "fr", "fr_dt", "fc", "fc_dt"]:
    s = fw[c].dropna()
    print(f"{c:8s} n={len(s)}  dry>=5: {(s >= 5).sum():2d}  dry>=10: {(s >= 10).sum():2d}  wet>=5: {(s <= -5).sum():2d}  "
          f"within 3: {(s.abs() < 3).sum():2d}")
print("biomass May–Jun alternative (1-in-5 or rarer):", bio_alt)
print("ERA5 - CHIRPS gap, % of average:", era5_gap)
print("March share of MAM (median over units):", mar_share)
for k in ["mar", "mar_dt", "am", "am_dt"]:
    t = split[k]; r = [t[u]["rp"] for u in MAM_UNITS]
    rec = sum(1 for u in MAM_UNITS if abs(t[u]["rp"]) >= t[u]["n"] + 0.95)
    below = sum(1 for u in MAM_UNITS if t[u]["v"] is not None and t[u]["v"] < 100)
    print(f"{k:7s} wet>=5 {sum(x <= -5 for x in r):2d}  dry>=5 {sum(x >= 5 for x in r):2d}  records {rec:2d}  below 100%: {below}")
print("share<20:", fw[fw.share < 20][["zone", "share"]].to_string(index=False))
print(fw.sort_values("rain", ascending=False).to_string(index=False))
print("size KB", round(Path(sys.argv[3]).stat().st_size / 1024))
