"""Rain-product comparison over the ETH JJAS framework zones -> JSON (0.5° monthly cubes from ds-precip-intercomparison).

Usage: python jjas_products.py <packed_dir> <page_data.json> <out.json>
"""
import json, sys
import numpy as np
from shapely.geometry import shape, Point
from shapely.ops import unary_union
from shapely.prepared import prep

pk, D = sys.argv[1], json.load(open(sys.argv[2]))
fw = prep(unary_union([shape(f["geometry"]) for f in D["zones"]["features"] if f["properties"]["fw"]]))
c = np.load(f"{pk}/cells.npz"); lat, lon, area = c["lat"], c["lon"], c["area"]
idx = np.where((lat > 2) & (lat < 16) & (lon > 32) & (lon < 49))[0]
m = np.array([i for i in idx if fw.contains(Point(float(lon[i]), float(lat[i])))])
SPEC = [("CHIRPS v2", "chirps_v2", ("06", "07", "08")), ("CHIRPS v3", "chirps_v3", ("06", "07", "08")),
        ("ERA5", "era5", ("06", "07", "08")),
        # IMERG Late left out: over these zones it runs 11-42% wetter than IMERG Final since 2022 (3% before),
        # so it cannot rank 2026 against its own record
        ("GPCC Monitoring (gauges)", "gpcc_monitoring", ("06", "07"))]
rows = []
for label, prod, months in SPEC:
    z = np.load(f"{pk}/{prod}.npz", allow_pickle=True)
    t = z["time"]; p = z["precip"][:, m]; w = area[m]
    tot = {}
    for y in sorted({int(s[:4]) for s in t}):
        sel = [i for i, s in enumerate(t) if s[:4] == str(y) and s[5:7] in months]
        if len(sel) == len(months):
            v = p[sel].sum(0); ok = np.isfinite(v)
            if ok.mean() > 0.9:
                tot[y] = float((v[ok] * w[ok]).sum() / w[ok].sum())
    hist = {y: v for y, v in tot.items() if y < 2026}
    clim_years = [y for y in hist if 1991 <= y <= 2020]
    allv = np.array(list(hist.values()) + [tot[2026]])
    rank = int((allv <= tot[2026]).sum())
    rows.append(dict(product=label, months="Jun–Aug" if len(months) == 3 else "Jun–Jul",
                     mm=round(tot[2026]), pct=round(100 * tot[2026] / np.mean([hist[y] for y in clim_years])),
                     clim=f"{min(clim_years)}–{max(clim_years)}", rank=rank, n=len(allv), first=min(tot),
                     rp=round((len(allv) + 1) / rank, 1)))
gp = np.load(f"{pk}/gpcc_monitoring.npz", allow_pickle=True); gt = list(gp["time"])
gauges = {ym: int((gp["numgauge"][gt.index(ym), m] > 0).sum()) for ym in ("2026-06", "2026-07")}
json.dump(dict(rows=rows, n_cells=len(m), gpcc_cells_with_gauge=gauges), open(sys.argv[3], "w"), indent=1)
for r in rows: print(r)
print(len(m), gauges)
