# OECM evaluation pipeline (Colombia)

R-based workflow to support the baseline assessment of **19 candidate OECMs** (Other Effective Area-based Conservation Measures) in Colombia.

This implementation follows the methodological framework developed under **Priorizando la Naturaleza** (UNDP/PNUD, 2025) and is aligned with OECM guidance (IUCN, 2019) and the global reporting context associated with **UNEP-WCMC / Protected Planet (WDPA–WDOECM)**.

## Repository structure

- `01_preprocessing/01_preprocessing.R`  
  Prepares spatial inputs and writes a GeoPackage with OECMs, protected areas, and biomes. Exports a summary table and a location map.

- `02_evaluation/02_evaluation.R`  
  Computes indicator values using `exactextractr` for OECMs and reference levels, and exports a long-format table (`OECM_levels_stats.csv`) plus updated layers in the GeoPackage.

- `03_postprocessing/03_postprocessing.R`  
  Builds Excel workbooks and figures from `OECM_levels_stats.csv`.

- `docs/`  
  Documentation (methods, notes, data dictionary). Start here: `docs/methodology.md`.

## Requirements

- R (recommended: R >= 4.3)
- Key packages (see script headers):
  `sf`, `exactextractr`, `raster`, `dplyr`, `tidyr`, `purrr`, `readr`, `openxlsx`, `ggplot2`, `stringr`

## Data inputs (not versioned)

Large GIS inputs/outputs are not stored in this repository (see `.gitignore`). To run the pipeline you need local copies of:

- GeoPackage: `OECMs_PAs_COL.gpkg`
- Raster indicators (`.tif`)
- Output tables (`.csv`, `.xlsx`) and figures (`.png`)

Update the path variables at the top of each script to point to your local data.

## How to run

Run scripts in order:

1. `01_preprocessing/01_preprocessing.R`
2. `02_evaluation/02_evaluation.R`
3. `03_postprocessing/03_postprocessing.R`

Each script prints progress messages and stops with explicit errors when required inputs are missing.

## Outputs

Typical outputs include:

- Updated GeoPackage with OECM, PA, biome layers and reference buffers
- `OECM_levels_stats.csv` (long table: OECM × indicator × reference level)
- Excel workbooks by OECM and by indicator
- Figures per OECM and per indicator

## Authors 

WCMC. World Conservation Monitoring Centre.

## Maintainers

- [Henry M. García-Diego] (https://github.com/hmg8906) (Instituto de Investigación de Recursos Biológicos Alexander von Humboldt — IAvH)
- [Elkin A. Noguera Urbano] (https://github.com/elkalexno) (Instituto de Investigación de Recursos Biológicos Alexander von Humboldt — IAvH)

## Acknowledgements

- UNDP/PNUD (2025), *Priorizando la Naturaleza* methodological framework.
- UNEP-WCMC (2020), *Manual de usuario para la base de datos mundial sobre áreas protegidas y base de datos mundial sobre otras medidas eficaces de conservación basa das en áreas*: 1.6. UNEP-WCMC.
- Protected Planet (WDPA–WDOECM) reporting context and reference datasets (accessed October 2025).
- IUCN (2019) OECM guidance.

## Licence and citation

- License: see [LICENSE](LICENSE)
- Citation metadata: see [CITATION.cff](CITATION.cff)

