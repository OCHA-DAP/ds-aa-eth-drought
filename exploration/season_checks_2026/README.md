# 2026 season checks (MAM, JJAS and OND)

Scripts that build the three season-check pages on the Pages site:

- <https://ocha-dap.github.io/ds-aa-eth-drought/mam-2026/>: March–May 2026
- <https://ocha-dap.github.io/ds-aa-eth-drought/jjas-2026/>: June–September 2026
- <https://ocha-dap.github.io/ds-aa-eth-drought/ond-2026/>: October–December 2026

Each page is one self-contained HTML file. A build script writes `data.json`, which is
inlined into the template's `__DATA__` placeholder (escape `</` as `<\/`). The result is
saved as `pages/<name>/index.html`, with the "← Ethiopia drought AA" link added as the first
element inside `<body>`.

The downloaded inputs are not committed. Run any Python that reads them with `python -I`,
for example `uv run --no-project -q --with pandas --with shapely python -I <script> ...`.

## Inputs (all in one download directory, `<dl>`)

| File | Source |
|---|---|
| `asap_rain_range.csv` | JRC ASAP export, dekadal rainfall: `https://agricultural-production-hotspots.ec.europa.eu/export/rum/export.php?gaul_level=2&country_id=61&variable_id=10&class_id=2&classesset_id=2&sensor_id=4` |
| `asap_spi3_range.csv` | same, SPI-3: `variable_id=40&class_id=2&classesset_id=2&sensor_id=4` |
| `asap_zfpar_range.csv` | same, FPAR z-score, rangeland: `variable_id=220&class_id=2&classesset_id=2&sensor_id=3` |
| `asap_zfpar_crop.csv` | same, FPAR z-score, cropland: `variable_id=220&class_id=1&classesset_id=2&sensor_id=3` |
| `rain.csv` | WFP subnational CHIRPS on HDX (`eth-rainfall-subnational`, `eth-rainfall-subnat-full.csv`) |
| `ndvi.csv` | WFP subnational NDVI on HDX (`eth-ndvi-subnational`); used only by `ond_all_zones.py` |
| `fao_asi_s1.csv` | FAO GIEWS ASIS: `https://www.fao.org/giews/earthobservation/asis/data/country/ETH/MAP_ASI/DATA/ASI_Dekad_Season1_data.csv` |
| `asap_units_gaul2.csv` | attribute table (no geometry) of the Ethiopia units in JRC ASAP's `gaul2_asap_v06.zip` (`https://agricultural-production-hotspots.ec.europa.eu/files/gaul2_asap_v06.zip`): cropland and rangeland km² per unit, the weights for the biomass time series |
| `asi_annual_s1.csv` | same folder, `ASI_AnnualSummary_Season1_data.csv`. Used only for FAO's regional weights: its national row is a fixed weighted mean of the regions (cropland shares), so the JJAS time series weights the regions the same way |
| `cod/eth_admin1.geojson`, `cod/eth_admin2.geojson` | COD-AB Ethiopia on HDX (`cod-ab-eth`, 2025 boundaries) |

The ASAP server takes 45–60 s per export. Send one request at a time.

Other inputs:

- Framework JJAS zone list: `ds-aa-eth-drought/exploration/Ethiopia JJAS zones.csv` (dev blob, `projects` container).
- SEAS5 ensemble-mean COGs: `seas5/monthly/processed/precip_em_i{YYYY}-{MM}-01_lt{L}.tif` (prod blob, `raster` container).
- ERA5 monthly COGs: `era5/monthly/processed/precip_reanalysis_v{YYYY}-{MM}-01.tif` (prod blob, `raster` container), for the JJAS ERA5 map.
- 0.5° monthly rain grids from `ds-precip-intercomparison` (`cache/packed/*.npz`) for the JJAS product comparison.
- `jjas_impact_events.json` (committed, next to the scripts): the CERF drought allocations and EM-DAT drought records the JJAS time series ties to a June–September season, and the ones it leaves out, each with a reason. Read by `jjas_build_page_data.py`. The CERF list is from the team's OneGMS mirror (`aa.cerf_allocation` and `aa.cerf_supplement`, dev DB). The EM-DAT IDs and dates are from the team's blob snapshot (`ocha_stratus.emdat.load_emdat_from_blob("ETH")`, last updated March 2025). Which season each one answered is our reading of CERF's narratives and of published accounts of each crisis (sources linked in the file), not the rain data. Only IDs, dates and our own notes are stored, not EM-DAT's record fields.

## OND page

The scripts expect this layout: `page/data.json`, `out/`.

1. `ond_build_page_data.py <dl> page/data.json` (first run: for the zone outlines; it reads `out/seas5_dec*.json`, so run step 2 and then this again).
2. `ond_seas5_december.py page/data.json out/seas5_dec_i12.json 12 0` writes the forecast issued 1 December. `ond_seas5_december.py page/data.json out/seas5_dec.json` writes the forecast issued 1 November, which is kept for comparison.
3. `ond_build_page_data.py <dl> page/data.json`, then inline into `ond_template.html`.

`ond_chirps_zones.py` and `ond_all_zones.py` are the per-zone CHIRPS and country-wide checks behind the page text.

## JJAS page

The scripts expect this layout: `jjas/page/data.json`, `jjas/products.json`, `jjas/era5_units.json`.

1. `jjas_build_page_data.py <dl> <jjas_zones.csv> jjas/page/data.json` (first run: for the zone outlines).
2. `jjas_products.py <packed_dir> jjas/page/data.json jjas/products.json`
3. `jjas_era5_units.py jjas/page/data.json jjas/era5_units.json` (reads ERA5 from the blob with `ocha-stratus`; add `--with ocha-stratus --with 'sqlalchemy<2.1' --with rioxarray --python 3.12`).
4. `jjas_build_page_data.py` again, so `products.json` and `era5_units.json` are included, then inline into `jjas_template.html`.

Below the maps, a time series has one panel per dataset (CHIRPS from WFP, ERA5, rangeland and cropland biomass, FAO crop stress) on a shared 1981–2026 axis. Each bar is one season averaged over the framework zones, coloured by how rare it is within that series' record, with the CERF and EM-DAT seasons marked underneath.

The page has one return-period map per dataset: CHIRPS (JRC ASAP), ERA5, rangeland and cropland biomass, and the FAO crop stress index. A switch shows every figure either as recorded or with each zone's straight-line trend removed (fitted to the years before 2026, so the dry year does not pull the line; distances from the line are divided by their expected spread before ranking, the standard regression correction). The crop stress index stays as recorded, because a straight line through a share of cropland that is 0% in many years goes below 0%. The page opens with the trend removed; a link ending in `#as-recorded` opens the other view. Zones where 2026 is the driest (or lowest) value in that dataset's record get their own class. The map headers lead with the count of zones at 1-in-5 or rarer, because the record counts change with the copy of the data (see the page's Method section).

`jjas_checks.py` covers GPCC gauge counts, rain against biomass by region, and the biomass window.

## MAM page

The MAM page has the return-period maps only: CHIRPS (JRC ASAP), ERA5, and rangeland and cropland
biomass, with the same trend switch, classes and record class as the JJAS page. The return-period
and trend functions in `mam_build_page_data.py` are copies of the JJAS ones. Rain is the March–May
total (nine dekads); biomass is the April–May mean FPAR z-score, and the page's Method gives the
May–June count for comparison. There is no crop stress map (FAO ASIS has no March–May reading at
region level; see the page's Method).

Framework MAM zone list: `ds-aa-eth-drought/exploration/Ethiopia MAM zones.csv` (dev blob, `projects` container).

The scripts expect this layout: `mam/page/data.json`, `mam/era5_units.json`.

1. `mam_build_page_data.py <dl> <mam_zones.csv> mam/page/data.json` (first run: for the zone outlines).
2. `mam_era5_units.py mam/page/data.json mam/era5_units.json` (as `jjas_era5_units.py`: `--with ocha-stratus --with 'sqlalchemy<2.1' --with rioxarray --with shapely --python 3.12`).
3. `mam_build_page_data.py` again, so `era5_units.json` is included, then inline into `mam_template.html`.
