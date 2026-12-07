"""Build data.json for the ETH JJAS 2026 check page.

Usage: python jjas_build_page_data.py <dl_dir> <jjas_zones_csv> <out_json>
Inputs in <dl_dir>: asap_rain_range.csv, asap_zfpar_range.csv, asap_zfpar_crop.csv,
rain.csv (WFP CHIRPS), fao_asi_s1.csv, cod/eth_admin2.geojson, cod/eth_admin1.geojson
<jjas_zones_csv>: framework JJAS zone list (COD v03 pcodes + names), from the dev blob.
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
JJAS_DEK = [f"{m:02d}-{d:02d}" for m in (6, 7, 8, 9) for d in (1, 11, 21)]
BIO_DEK = [f"{m:02d}-{d:02d}" for m in (8, 9) for d in (1, 11, 21)]  # Aug–Sep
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
    """For each year, how many of `units` rank at 1-in-rp_min dry or rarer within the full record (2026 included)."""
    w = wide.loc[list(units), start_year:YEAR]
    n = w.shape[1]
    ranks = w.rank(axis=1, method="max")  # 1 = driest; ties take the larger rank, as (allv <= v).sum() does
    dry = ((n + 1) / ranks >= rp_min) & (w.le(w.median(axis=1), axis=0))
    return {int(y): int(c) for y, c in dry.sum(axis=0).items()}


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
    """Per row, a straight line fitted to start_year..YEAR-1 (2026 left out so the dry year doesn't pull the line).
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
    plain departure. No percentage where the line has fallen below half the 1991-2020 mean (ERA5 in the
    south-east, for example), since a percentage of it means little."""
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


# ---------- per-unit JJAS rain (ASAP dekadal rainfall, CHIRPS) ----------
ra = read_asap(dl / "asap_rain_range.csv")
jj = ra[ra.md.isin(JJAS_DEK)].groupby(["region_name", "year"]).value.agg(["sum", "count"])
jj = jj[jj["count"] == 12]["sum"].unstack("year")
rain = rp_table(jj, 1989, pct=True)
JJ_WIDE = jj
rain_dt, JJ_RES = rp_table_dt(jj, 1989, pct=True)

# JJAS share of 1991–2020 annual rain
rc = ra[ra.year.isin(CLIM)]
ann = rc.groupby(["region_name", "year"]).value.sum().groupby("region_name").mean()
jjr = rc[rc.date.dt.month.isin([6, 7, 8, 9])].groupby(["region_name", "year"]).value.sum().groupby("region_name").mean()
share = (100 * jjr / ann).round(1).to_dict()


# ---------- per-unit biomass: FPAR z-score, mean over Aug–Sep ----------
def fpar(path):
    f = read_asap(path)
    w = f[f.md.isin(BIO_DEK)].groupby(["region_name", "year"]).value.agg(["mean", "count"])
    w = w[w["count"] == len(BIO_DEK)]["mean"].unstack("year")
    return rp_table(w, 2001), w


fpar_r, FR_WIDE = fpar(dl / "asap_zfpar_range.csv")
fpar_c, FC_WIDE = fpar(dl / "asap_zfpar_crop.csv")
fpar_r_dt, FR_RES = rp_table_dt(FR_WIDE, 2001)
fpar_c_dt, FC_RES = rp_table_dt(FC_WIDE, 2001)

# ---------- framework JJAS zones -> ASAP units ----------
zl = pd.read_csv(sys.argv[2])
units = set(ra.region_name)
lower = {u.lower(): u for u in units}
z_manual = {"Horo Gudru Wellega": "Horo Gudru W.", "Itang Special woreda": "Itang Special W."}
zones = []
for _, row in zl.iterrows():
    u = z_manual.get(row.adm2_name) or lower.get(row.adm2_name.lower())
    zones.append(dict(pcode=row.adm2_pcode, name=row.adm2_name, region=row.adm1_name, unit=u))
JJAS_UNITS = {z["unit"] for z in zones if z["unit"]}

# ---------- ERA5 June–September per unit (jjas_era5_units.py; made from this script's first-run zones) ----------
e5_path = Path(sys.argv[3]).parent.parent / "era5_units.json"
E5_WIDE = E5_RES = None
era5 = era5_dt = {}
if e5_path.exists():
    E5_WIDE = pd.DataFrame(json.load(open(e5_path))["jjas_mm"]).rename(columns=int).sort_index(axis=1)
    era5 = rp_table(E5_WIDE, 1981, pct=True)
    era5_dt, E5_RES = rp_table_dt(E5_WIDE, 1981, pct=True)
else:
    print("no", e5_path, "yet: ERA5 map left empty; run jjas_era5_units.py and build again")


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
ASI_REGION = {"Tigray": "Tigray", "Contested": "Tigray", "Afar": "Afar", "Amhara": "Amhara", "Oromia": "Oromia",
              "Benishangul-Gumuz": "Benishangul-Gumuz", "Gambela": "Gambela", "Central Ethiopia": "SNNPR",
              "South Ethiopia": "SNNPR", "Sidama": "SNNPR", "South West Ethiopia": "SNNPR"}
feats = []
for f in g["features"]:
    p = f["properties"]
    name, reg = p["adm2_name"], p["adm1_name"]
    unit = manual.get(name)
    if unit is None and reg == "Sidama":
        unit = "Sidama"
    if unit is None and reg != "Sidama":
        unit = lower.get(name.lower())
    geom = shape(f["geometry"]).simplify(0.02, preserve_topology=True)
    feats.append(dict(type="Feature", geometry=mapping(geom),
                      properties=dict(name=name, region=reg, unit=unit, fw=unit in JJAS_UNITS,
                                      asi_region=ASI_REGION.get(reg))))

fw_outline = unary_union([shape(f["geometry"]).buffer(0) for f in g["features"]
                          if (manual.get(f["properties"]["adm2_name"]) or ("Sidama" if f["properties"]["adm1_name"] == "Sidama" else lower.get(f["properties"]["adm2_name"].lower()))) in JJAS_UNITS])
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


# ---------- CHIRPS (WFP) JJAS totals by year over the framework zones ----------
r = pd.read_csv(dl / "rain.csv", parse_dates=["date"])
r = r[(r.adm_level == 2) & r.PCODE.isin(zl.adm2_pcode)]
r["md"] = r.date.dt.strftime("%m-%d")
r["year"] = r.date.dt.year
r["w"] = r.n_pixels  # per WFP unit: ET0307 and ET1401 each carry several units
jr = r[r.md.isin(JJAS_DEK)]
yr = jr.groupby(["year", "md"]).apply(lambda d: (d.rfh * d.w).sum() / d.w.sum()).groupby("year").agg(["sum", "count"])
yr = yr[yr["count"] == 12]["sum"]
series = [dict(year=int(y), jjas=round(float(v), 1)) for y, v in yr.items()]
chirps = dict(
    series=series,
    n_units=int(r.adm_id.nunique()),
    n_pcodes=int(r.PCODE.nunique()),
    prev_low=dict(year=int(yr.loc[: YEAR - 1].idxmin()), mm=round(float(yr.loc[: YEAR - 1].min()), 1)),
    clim=round(float(yr.loc[CLIM].mean()), 1),
    pct=round(float(100 * yr[YEAR] / yr.loc[CLIM].mean())),
    rp=signed_rp(yr.loc[: YEAR - 1].values, yr[YEAR])[0],
    rank_driest=int((yr <= yr[YEAR]).sum()),
    n_years=int(len(yr)),
    versions=sorted(r[(r.year == YEAR) & r.md.isin(JJAS_DEK)].version.unique().tolist()),
)
# trend removed: line fitted to 1981..YEAR-1, ranked on the scaled departures; the chart shows each year
# shifted to the line's 2026 level (plain departures)
hist = yr.loc[: YEAR - 1]
sc, k_new, f26, b = line_departures(hist.index.values, hist.values, YEAR)
sc = pd.Series(sc, index=hist.index)
sc[YEAR] = (yr[YEAR] - f26) / k_new
adj = yr - b * (yr.index.values - YEAR)
chirps["dt"] = dict(
    series=[dict(year=int(y), jjas=round(float(v), 1)) for y, v in adj.items()],
    rp=signed_rp(sc.loc[: YEAR - 1].values, sc[YEAR])[0],
    rank_driest=int((sc <= sc[YEAR]).sum()), n_years=int(len(sc)),
    trend26=round(float(f26), 1), pct=round(float(100 * yr[YEAR] / f26)), slope10=round(float(10 * b), 1),
    prev_low=dict(year=int(sc.loc[: YEAR - 1].idxmin()), mm=round(float(adj[int(sc.loc[: YEAR - 1].idxmin())]), 1)),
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
# Not detrended: a share of cropland that is 0 in many years; a straight line through it goes below 0,
# which would make a year with no stress rank as stressed.
asi = []
for prov in ["Tigray", "Afar", "Amhara", "Oromia", "SNNPR", "Beneshangul Gumu", "Gambela"]:
    col = x[prov].dropna()
    if YEAR not in col.index:
        continue
    v = col[YEAR]
    asi.append(dict(region=prov.replace("Beneshangul Gumu", "Benishangul-Gumuz"), asi=round(float(v), 1),
                    median=round(float(col.loc[: YEAR - 1].median()), 1),
                    rank=int((col >= v).sum()), n=int(len(col)), first=int(col.index.min()),
                    prev_asi=round(float(xp[prov][YEAR]), 1), prev_rank=int((xp[prov].dropna() >= xp[prov][YEAR]).sum()),
                    # more stress = the "dry" side, so rank the negated index
                    rp=signed_rp(-col.loc[: YEAR - 1].values, -v)[0]))

out = dict(
    asap=dict(rain=rain, fpar_range=fpar_r, fpar_crop=fpar_c, share=share, era5=era5,
              rain_dt=rain_dt, fpar_range_dt=fpar_r_dt, fpar_crop_dt=fpar_c_dt, era5_dt=era5_dt),
    fw_zones=zones,
    fw_outline=roundgeo(mapping(fw_outline)),
    products=json.load(open(Path(sys.argv[3]).parent.parent / "products.json")),
    zones=roundgeo(dict(type="FeatureCollection", features=feats)),
    regions=roundgeo(dict(type="FeatureCollection", features=adm1_feats)),
    chirps=chirps,
    asi=dict(rows=asi, date=str(latest.date()), prev_date=str(prev.date())),
    counts=dict(rain=yearly_counts(JJ_WIDE, 1989, JJAS_UNITS), fpar_range=yearly_counts(FR_WIDE, 2001, JJAS_UNITS),
                fpar_crop=yearly_counts(FC_WIDE, 2001, JJAS_UNITS),
                rain_dt=yearly_counts(JJ_RES, 1989, JJAS_UNITS), fpar_range_dt=yearly_counts(FR_RES, 2001, JJAS_UNITS),
                fpar_crop_dt=yearly_counts(FC_RES, 2001, JJAS_UNITS),
                **({"era5": yearly_counts(E5_WIDE, 1981, JJAS_UNITS), "era5_dt": yearly_counts(E5_RES, 1981, JJAS_UNITS)}
                   if E5_WIDE is not None else {})),
)
Path(sys.argv[3]).write_text(json.dumps(out, separators=(",", ":")))

# ---------- quick look ----------
print({k: v for k, v in chirps.items() if k != "series"})
fw = pd.DataFrame([dict(zone=z["name"], region=z["region"], unit=z["unit"],
                        rain_rp=rain.get(z["unit"], {}).get("rp"), rain_pct=rain.get(z["unit"], {}).get("v"),
                        fr_rp=fpar_r.get(z["unit"], {}).get("rp"), fc_rp=fpar_c.get(z["unit"], {}).get("rp"),
                        share=share.get(z["unit"])) for z in zones])
print("JJAS zones rain >=1-in-5 dry:", (fw.rain_rp >= 5).sum(), "| >=1-in-3:", (fw.rain_rp >= 3).sum(),
      "| range bio >=5:", (fw.fr_rp >= 5).sum(), "| crop bio >=5:", (fw.fc_rp >= 5).sum(),
      "| share<20:", (fw.share < 20).sum())
print(fw.sort_values("rain_rp", ascending=False).head(30).to_string(index=False))
print(asi)
print("size KB", round(Path(sys.argv[3]).stat().st_size / 1024))
