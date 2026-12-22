# Chikungunya outbreaks in Marechal Deodoro, Alagoas, Brazil (2015-2025)

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25542723.svg)](https://doi.org/10.5281/zenodo.25542723)

Analysis code for the manuscript on chikungunya outbreaks in Marechal Deodoro (Alagoas, Brazil), 2015-2025, prepared for the *Brazilian Journal of Microbiology*. The study combines notified cases (SINAN), RT-qPCR results from the Central Public Health Laboratory of Alagoas (LACEN-AL, GAL system), ERA5-Land climate reanalysis and building infestation indices (LIRAa/LIA).

**No data are included in this repository.** Some inputs contain individual-level health records and cannot be shared (see *Data*).

## Repository structure

```
R/
  00_exploration/            exploratory checks of the raw inputs (print frequencies only)
  01_populacao_ibge.R        population of the 102 municipalities of Alagoas, 2015-2025 (IBGE/SIDRA)
  02a_banco_lacen_2025.R     merges the four quarterly LACEN-AL 2025 extracts (arbovirus panel) into one CHIKV file
  02b_lacen_2022_julset.R    harmonizes the July-September 2022 LACEN-AL extract
  02_prepara_bases.R         builds the analysis datasets (SINAN, GAL, climate, LIRAa/LIA)
  03_surtos_laboratorio.R    epidemic threshold, outbreak detection and description, RT-qPCR positivity
  04_clima.R                 climate anomalies and distributed lag non-linear models (municipality and state panel)
  05_liraa.R                 building infestation index (IIP) and subsequent cases
  06_figuras.R               figures (English)
  07_tabelas.R               tables and supplementary material (English)
  08_numeros_texto.R         numbers cited in the manuscript text
python/era5/
  ERA5_Land_AL_2015_2025.py  download of ERA5-Land from the Copernicus Climate Data Store and municipal aggregation
  consolida_era5.py          daily, weekly and monthly municipal summaries
```

## How to run

1. Place the inputs listed below in a project folder (the *project root*).
2. Set the environment variable `CHIKV_ROOT` to that folder, or start R in it. Every script calls `setwd(Sys.getenv("CHIKV_ROOT", getwd()))`.
3. Run the R scripts in numerical order (`01` to `08`). Outputs are written to `Manuscrito/Resultados/`, `Manuscrito/Figures/`, `Manuscrito/Tables/` and `Manuscrito/Supplementary/` under the project root (create these folders first).

`02a` and `02b` document how the raw LACEN-AL extracts were merged. The raw extracts contained personal identifiers and were deleted after harmonization, so these two scripts cannot be rerun; their outputs are the inputs of `02`.

Analyses were run in R 4.6.2 with the packages dlnm, dplyr, fixest, flextable, ggplot2, jsonlite, lubridate, mgcv, officer, patchwork, ragg, readxl, scales, sf, splines, tidyr and writexl. The ERA5 scripts need Python 3 with cdsapi, numpy, pandas, xarray, netCDF4, geopandas, geobr and exactextract, and Copernicus credentials in `~/.cdsapirc` (never stored in the code).

## Data

| Input (path under the project root) | Source | Access |
|---|---|---|
| `Dados_externos/SINAN_DATASUS/chik_AL_<year>.rds` | SINAN chikungunya files for Alagoas, 2015-2025, downloaded from DATASUS with the R package microdatasus | Public |
| `Manuscrito/Resultados/populacao_AL_2015_2025.csv` | IBGE/SIDRA tables 6579 and 9514 (built by `01`) | Public |
| `Dados_externos/ERA5_Land_AL/AL_semanal_2015_2025.xlsx` | ERA5-Land reanalysis (built by the Python scripts) | Public |
| `Dados_externos/Malha_AL/municipios_AL.rds` | IBGE 2020 municipal boundaries of Alagoas | Public |
| `dados_marechal_SINAN_2020-2025.xlsx` | Municipal SINAN extract, Marechal Deodoro | Restricted |
| `Dados_externos/GAL_2020_2024/*.rds`, `dados_CHIKV_GAL_2025_AL_completo.xlsx` | LACEN-AL/GAL RT-qPCR results | Restricted |
| `dados LIRAa-LIA AL 2020-2026.xlsx` | LIRAa/LIA, Alagoas State Health Department | Restricted |

Restricted data were provided by the health services of Alagoas and Marechal Deodoro and cannot be redistributed. Aggregated results are available in the supplementary material of the article.

## Notes

- One RT-qPCR cycle threshold (Ct) recorded as 2124 is corrected to 21.24 in `02_prepara_bases.R` (typing error confirmed by the authors).
- `03` still computes Ct summaries, but the Ct analysis was dropped from the manuscript because Ct values are not available for all years.
- Monte Carlo p values use `set.seed(2025)`.

## How to cite

do Nascimento JPM, Andrade de Araújo M, Silva Júnior A (2026) Analysis code for: Chikungunya outbreaks in Marechal Deodoro, Alagoas, Brazil (2015-2025), version v1.0.0. Zenodo. https://doi.org/10.5281/zenodo.25542724

The DOI 10.5281/zenodo.25542723 always resolves to the latest version.

## License

Code released under the MIT License (see `LICENSE`).
