"""ERA5 June–September rainfall per ASAP unit (units dissolved from the page's 2025 COD zones), 1981–2026.

Usage: python jjas_era5_units.py jjas/page/data.json jjas/era5_units.json
Reads ERA5 monthly COGs from the prod blob (raster container): era5/monthly/processed/precip_reanalysis_v{YYYY}-{MM}-01.tif
(mm/day). Upsampled to 0.05° (nearest) before averaging, cos-latitude weighted, as for the SEAS5 step.
"""
import calendar, json, sys
import numpy as np
import ocha_stratus as stratus
from rasterio.enums import Resampling
from rasterio.features import rasterize
from shapely.geometry import shape
from shapely.ops import unary_union

D = json.load(open(sys.argv[1]))
by_unit = {}
for f in D["zones"]["features"]:
    u = f["properties"]["unit"]
    if u:
        by_unit.setdefault(u, []).append(shape(f["geometry"]).buffer(0))
units = sorted(by_unit)
geoms = {u: unary_union(g) for u, g in by_unit.items()}
minx, miny, maxx, maxy = unary_union(list(geoms.values())).bounds

ref = None
lab = None
tot = {}
for y in range(1981, 2027):
    s = None
    for m in (6, 7, 8, 9):
        da = stratus.open_blob_cog(f"era5/monthly/processed/precip_reanalysis_v{y}-{m:02d}-01.tif", stage="prod", container_name="raster").squeeze(drop=True)
        sub = da.rio.clip_box(minx - 0.5, miny - 0.5, maxx + 0.5, maxy + 0.5).load().astype("float32").rio.write_nodata(np.nan, encoded=False)
        if ref is None:
            ref = sub.rio.reproject(sub.rio.crs, resolution=0.05, resampling=Resampling.nearest)
            up = ref
            yname = "y" if "y" in ref.dims else "lat"
            lab = rasterize([(geoms[u], i + 1) for i, u in enumerate(units)], out_shape=ref.shape,
                            transform=ref.rio.transform(), fill=0, all_touched=False, dtype="int32")
            w = np.cos(np.deg2rad(ref[yname].values))[:, None] * np.ones(ref.shape)
            print("grid", ref.shape, "unit pixel counts min", np.bincount(lab.ravel(), minlength=len(units) + 1)[1:].min(), flush=True)
            print("check units: mean mm/day over units, first month:", float(np.nanmean(np.where(lab > 0, ref.values, np.nan))), flush=True)
        else:
            up = sub.rio.reproject_match(ref, resampling=Resampling.nearest)
        mm = up.values * calendar.monthrange(y, m)[1]
        s = mm if s is None else s + mm
    ok = (lab > 0) & np.isfinite(s)
    num = np.bincount(lab[ok], weights=(s * w)[ok], minlength=len(units) + 1)
    den = np.bincount(lab[ok], weights=w[ok], minlength=len(units) + 1)
    tot[y] = {u: round(float(num[i + 1] / den[i + 1]), 1) for i, u in enumerate(units) if den[i + 1] > 0}
    print(y, round(float(np.mean(list(tot[y].values()))), 0), flush=True)
json.dump(dict(units=units, jjas_mm=tot), open(sys.argv[2], "w"))
