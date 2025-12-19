# Methodology — OECM evaluation pipeline (Colombia)

## 1. Scope and purpose
This repository implements an automated R workflow used to support the baseline evaluation of **19 candidate OECMs** (Other Effective Area-based Conservation Measures) in Colombia.

The evaluation follows the methodology proposed in *Priorizando la Naturaleza: Evaluación preliminar de posibles OMEC en Colombia* (UNDP/PNUD, 2025). The purpose is to establish a standardized baseline to characterize environmental and conservation attributes and their contribution to internationally defined OECM criteria (IUCN, 2019).

## 2. Reference levels (comparative context)
Each candidate OECM is evaluated against **four reference levels**:

1) **Adjacent reference (dynamic buffer)**  
   Defined as: **min( √(A/π), 10 km )**, i.e., the radius of a circle with equivalent area, capped at 10 km.

2) **Close reference (0–20 km)**  
   Official Protected Areas (PAs) and recognized OECMs located within **0–20 km** of the focal OECM, or directly intersecting it.

3) **Far reference (0–50 km)**  
   PAs and recognized OECMs within **0–50 km**, capturing broader regional context.

4) **Biome reference**  
   PAs and recognized OECMs sharing the same biome as the focal OECM.

## 3. Input datasets

### 3.1 Vector layers (GeoPackage)
The workflow uses a single GeoPackage (GPKG) containing:

- **OECMs polygons**: `OECMs_indicator_data` with fields:
  `ID`, `Nombre`, `Estado`, `Area_ha`, `Departamento`, `Municipio`, `Biome_Subregion`.
- **Protected Areas polygons**: `PAs_indicators_data` with identifier `WDPAID`.
- **Biomes polygons**: `Biomas_data` with fields `Bioma_ID` and `Subregion`.

**Biome assignment rule:** each OECM and PA is assigned to a biome using **buffered centroid intersection (1 km radius)** with `Biomas_data`, with fallback to the nearest biome polygon when no intersection occurs.

**Data provenance notes**
- Protected Areas and recognized OECMs (reference datasets) are based on **Protected Planet / WDPA–WDOECM**, downloaded **October 2025**.
- Administrative boundaries (ADM2) used in preprocessing are from **GADM**.
- The biome layer (`Biomas_data`) is an internal project layer; **an official/public provenance reference is not available** at the time of publication of this repository. This is documented explicitly to avoid misattribution.

### 3.2 Raster indicators (subset implemented in this repo)
Indicator inputs are provided as GeoTIFF rasters (`.tif`). This repository implements a subset of the broader indicator catalog used in the project context.

#### 3.2.1 Human impact
- `IHEH_2015.tif`, `IHEH_2022.tif` — Spatial Human Footprint Index (IHEH).  
  Used to compute mean values and the temporal change.

- Derived indicator:
  **IHEH change (2015→2022)** computed as:  
  `IHEH_2022_mean - IHEH_2015_mean` per polygon.

#### 3.2.2 Biodiversity and ecosystems
- `paramos2021_COL.tif` — Páramos coverage (MADS, 2021).
- `bst2020_COL.tif` — Dry tropical forest coverage (MADS, 2020).
- `wetland_ramsar_COL.tif` — Wetlands and RAMSAR sites (MADS, 2023).
- `red_list_ecosystems_COL.tif` — Threatened ecosystems (Etter et al., 2017).
- `underepresented_ecosystems_COL.tif` — Ecosystem representativeness / underrepresentation (IDEAM, 2018; PNN, 2020).
- `kba_aica_global_COL.tif` — Global KBA/AICA (KBA Partnership).
- `endemic_richness2018_COL.tif` — Endemic species richness (IAvH, 2018).
- `threatened_richness2018_COL.tif` — Threatened species richness (IAvH, 2018).

#### 3.2.3 Integrity and connectivity
- `fsii_hi.tif` — High-integrity forests (FSII). Used as a threshold indicator (FSII > 14).
- `corredores2020_COL.tif` — Potential ecological corridors / structural connectivity (IAvH, 2020).
- `wild_IHEH0` — “Wild” areas derived from IHEH≈0 using a tolerance in extraction.

#### 3.2.4 Ecosystem services
- `agb_carbon_COL.tif` — Aboveground biomass carbon (Spawn et al., 2020).
- `carbono_organico_suelo_COL.tif` — Soil organic carbon (FAO, 2017; nationally provided).
- `soc_dif_hi_COL.tif` — Soil carbon sequestration potential / retention (Zomer et al., 2017).
- `se_pollination_COL.tif` — Pollination service (IAvH, 2021).
- `rendimiento_hidrico_total_ano_medio_COL.tif` — Water yield (IDEAM, 2022).
- `vocc85_rev_COL.tif` — Climate stability / climate change velocity (Noguera-Urbano, 2021).

#### 3.2.5 Traditional uses / governance context (coverage)
- `resguardos_indg_2023_COL.tif` — Indigenous areas (Agencia Nacional de Tierras, 2023).
- `peasants_zone2023_COL.tif` — Peasant reserve zones (Agencia Nacional de Tierras, 2023).
- `afro_communities2023_COL.tif` — Afro-descendant community councils (Agencia Nacional de Tierras, 2023).

## 4. Spatial processing and extraction logic (R implementation)

### 4.1 CRS and geometry operations
Vector operations are performed in a metric CRS:
- **EPSG:9377** (MAGNA-SIRGAS / Origen Nacional)

Rasters are **not resampled**. For zonal extraction, polygons are reprojected to the raster CRS for each extraction call (to preserve raster grid structure and pixel size).

### 4.2 Protected Areas association (Close/Far)
Protected Areas are associated with each focal OECM using robust intersection logic:
- geometry validation and precision handling,
- `st_intersects` as primary operator,
- fallback to `st_is_within_distance` for tolerance-based matching.

Outputs include `Close_OECM_IDs`, `Close_OECM_n`, `Far_OECM_IDs`, and `Far_OECM_n` fields in `PAs_indicators_data`.

### 4.3 Indicator calculation
The workflow uses `exactextractr` to compute zonal statistics using **coverage fractions** (`coverage_fraction`):

**Coverage indicators** (binary/threshold rasters) are computed as:  
**Σ( condition(values) × coverage_fraction ) / Σ( coverage_fraction over valid cells )**
- Binary convention: value `1` indicates presence; other values are treated as absence.
- Threshold convention: condition defined as `>` or `>=` a threshold (e.g., FSII > 14).
- “Wild IHEH0”: treated as IHEH≈0 using a small tolerance.

**Mean indicators (continuous)** are computed as:  
**weighted.mean(values, coverage_fraction, na.rm=TRUE)**

**Temporal change** is computed as the difference between extracted means (2022 minus 2015).

### 4.4 Aggregation for PA-derived reference levels
For Close, Far, and Biome reference levels, indicators are aggregated from **full PA polygons**:
- Continuous indicators: simple mean across selected PAs.
- Coverage indicators: ratio of sums: **Σ(sum) / Σ(count)** across selected PAs.

## 5. Outputs
Primary outputs include:
- `OECM_levels_stats.csv` (and optional XLSX): long-format master table:  
  `OECM_ID`, `OECM_Name`, `level`, `indicator`, `value`, with  
  `level ∈ {OMEC, Adjacent, Close_reference, Far_reference, Biome4_PAs_OECMs}`.
- Updated GeoPackage layers:
  - `OECMs_indicator_data` (OECMs with integrated indicators)
  - `OECM_adjacent_dynamic`, `OECM_close_buffer_20km`, `OECM_far_buffer_50km`
  - `PAs_indicators_data` (Close/Far fields updated; optional baseline indicators if enabled)
- Post-processing products:
  - `OECM_result_by_omec.xlsx`, `OECM_result_by_indicator.xlsx`
  - Figures under `/Graficas/`

## 6. References (APA)
Agencia Nacional de Tierras. (2023). *[Geospatial layers: Afro community councils; Indigenous areas; Peasant reserve zones]*. Colombia.

Etter, A., et al. (2017). *[Red List of Ecosystems raster product for Colombia]*.

FAO. (2017). *Soil organic carbon (nationally provided)*.

Instituto de Hidrología, Meteorología y Estudios Ambientales (IDEAM). (2018). *[Inputs supporting ecosystem representativeness]*. Colombia.

Instituto de Hidrología, Meteorología y Estudios Ambientales (IDEAM). (2022). *[Water yield / hydrology products]*. Colombia.

Instituto de Investigación de Recursos Biológicos Alexander von Humboldt (IAvH). (2018). *Threatened species richness*; *Endemic species richness* (raster products). Colombia.

Instituto de Investigación de Recursos Biológicos Alexander von Humboldt (IAvH). (2020). *Potential corridors / structural connectivity* (raster product). Colombia.

Instituto de Investigación de Recursos Biológicos Alexander von Humboldt (IAvH). (2021). *Pollination service* (raster product). Colombia.

IUCN. (2019). *Orientaciones para la aplicación de las otras medidas efectivas de conservación basadas en áreas (OMEC).* Serie de Informes de la UICN sobre Áreas Protegidas y Conservación No. 3. Gland, Suiza: UICN. https://doi.org/10.2305/IUCN.CH.2019.PATRS.3.es

Ministerio de Ambiente y Desarrollo Sostenible – MADS. (2020). *[Dry tropical forest layer / BST coverage]*. Colombia.

Ministerio de Ambiente y Desarrollo Sostenible – MADS. (2021). *[Páramos layer]*. Colombia.

Ministerio de Ambiente y Desarrollo Sostenible – MADS. (2023). *[Wetlands and RAMSAR sites layer]*. Colombia.

Ministerio de Ambiente y Desarrollo Sostenible – MADS. (2020). *Procedimiento: Reporte de otras medidas efectivas de conservación basadas en áreas – OMEC.* Sistema Integrado de Gestión MADSIG. Bogotá, Colombia.

Noguera-Urbano, E. (2021). *Análisis de biodiversidad en escenarios de cambio climático.* Instituto de Investigación de Recursos Biológicos Alexander von Humboldt.

Programa de las Naciones Unidas para el Desarrollo – PNUD. (2025). *Priorizando la Naturaleza: Evaluación preliminar de posibles OMEC en Colombia. Informe técnico.* Bogotá, Colombia.

Spawn, S. A., Sullivan, C. C., Lark, T. J., et al. (2020). Harmonized global maps of above and belowground biomass carbon density in the year 2010. *Scientific Data, 7*, 112. https://doi.org/10.1038/s41597-020-0444-4

Zomer, R. J., Bossio, D. A., Sommer, R., & Verchot, L. V. (2017). Global sequestration potential of increased organic carbon in cropland soils. *Scientific Reports, 7*, 15554. https://doi.org/10.1038/s41598-017-15794-8

KBA Partnership. (n.d.). *Key Biodiversity Areas (KBA) global dataset.*

Parques Nacionales Naturales de Colombia (PNN). (2020). *[Inputs supporting ecosystem representativeness]*. Colombia.

Protected Planet / WDPA–WDOECM. (2025, October). *Protected areas and OECM datasets (download)*. UNEP-WCMC and IUCN. (Accessed October 2025).

GADM. (n.d.). *Global Administrative Areas (GADM) database*.
