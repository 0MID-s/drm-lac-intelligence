# DRM Risk Intelligence Platform — LAC Region

An independent multi-hazard disaster risk management intelligence assessment covering 27 Latin America and Caribbean countries. Produced to IDB/GFDRR deliverable standards, this platform implements the Hazard-Exposure-Vulnerability (HEV) framework with climate scenario projections under baseline, RCP4.5, and RCP8.5 pathways across 2024, 2030, and 2050 time horizons.

> **Data note:** this project shows a method. The World Bank figures in the published scores are real. The INFORM and ThinkHazard values are synthetic, and the disaster losses and mangrove areas were typed by hand, so the scores and rankings are not findings about real countries.

The platform produces:
- A parameterised Quarto intelligence report (self-contained HTML, no server required)
- A Shiny dashboard with linked choropleth → risk matrix → radar views and scenario/year controls
- A Recovery Readiness Index — an original composite indicator built from proxies for insurance penetration, fiscal space, social protection and DRM legal framework
- Protection gap estimates set to match a Swiss Re sigma regional figure (~81% for LAC)
- A Sendai Framework scorecard with estimated statuses for Targets E and G

---

## Methods & Approach

- Constructed a geometric mean multi-hazard composite index across five hazard types (tropical cyclone, riverine flood, seismic, volcanic, drought/ENSO) with percentile normalisation and sensitivity analysis (rank correlation > 0.90 across ±20% weight variation)
- Implemented exposure scoring from GDP, total population and disaster losses as a share of GDP (an infrastructure proxy)
- Built a vulnerability module using life expectancy (an HDI proxy), World Governance Indicators, and adaptive capacity — calibrated against Caribbean SIDS reliability thresholds
- Developed an EWS readiness gap scoring framework across four Sendai Target G dimensions (monitoring, warning dissemination, community preparedness, institutional coordination) with priority investment tier classification
- Screened NbS feasibility using estimated mangrove cover per km of coastline and drought proxies; flagged structural complements for highest-gap countries
- Estimated structural risk reduction investment gaps from estimated disaster losses and World Bank CDRP damage ratios
- Designed and implemented the Recovery Readiness Index — original composite of four proxies built from risk, governance and loss values
- Set the LAC regional protection gap to a Swiss Re sigma figure (~81%) and connected parametric insurance instruments (CCRIF, cat bonds) to DRM investment narrative, linking insurance risk transfer to development finance
- Produced a qualitative Sendai scorecard for Targets E and G, estimated from governance and risk scores (not UNDRR Sendai Monitor data)
- Rendered publication-quality parameterised Quarto report (embed-resources: true) with 8 ggplot2 visualisations using custom DRM theme; OJS interactive explorer embedded
- Engineered an R pipeline with a renv lockfile; all fetch scripts implement synthetic fallback paths; complete provenance schema with reliability flags per source

---

## Rendering

Requires: R ≥ 4.3, Quarto CLI ≥ 1.4, renv.

**Install dependencies (first time):**
```r
renv::restore()
```

**Render default scenario (baseline 2024):**
```bash
quarto render report/drm_intelligence_report.qmd
```

**Render specific scenario:**
```bash
quarto render report/drm_intelligence_report.qmd -P scenario:RCP4.5 -P year:2050
```

Valid scenario values: `baseline`, `RCP4.5`, `RCP8.5`
Valid year values: `2024`, `2030`, `2050`

Always render from the project root directory. Do not `cd report/` before rendering.

**Run the interactive dashboard:**
```r
shiny::runApp("dashboard")
```

**Run the test suite:**
```r
source("shared/tests/run_tests.R")
testthat::test_dir("dashboard/tests/testthat")
```

---

## Data Sources

| Source | Indicator | Coverage | Data used here |
|--------|-----------|----------|-------------|
| INFORM Risk Index (2024) | Composite humanitarian risk | 27 LAC countries | Synthetic values |
| World Bank WDI and WGI | GDP, population, life expectancy, governance | 27 LAC countries | Real values in the published scores (2024 for GDP and population, 2023 for the rest) |
| EM-DAT | Disaster losses | 27 LAC countries | Hand-typed estimates, not traced to EM-DAT |
| ThinkHazard (GFDRR) | Hazard level per country/type | 27 LAC countries | Synthetic values |
| Global Mangrove Watch | Mangrove area by country | 27 LAC countries | Hand-typed estimates; they differ from the published v3.0 table |
| Swiss Re sigma (2023) | LAC protection gap regional estimate | Regional aggregate | One cited figure (~81%) |
| UNDRR Sendai Monitor | Targets E & G status | 27 LAC countries | Not used; statuses are estimated from governance and risk scores |

---

## Project Structure

```
R/
├── 01_fetch.R           # Data ingestion (all sources with synthetic fallback)
├── 02_validate.R        # Data validation and lac_master.csv join
├── 03_score.R           # All 6 scoring modules + final assembly
└── 03_visualise.R       # 8 chart functions (ggplot2, theme_drm)

data/
├── raw/                 # One CSV per source with provenance columns
└── processed/           # lac_master.csv, country_scores.csv, scores_intermediate.csv

report/
├── drm_intelligence_report.qmd  # Parameterised Quarto report
└── styles.css                   # Custom IDB-style CSS

dashboard/
├── app.R                # Shiny app (leaflet choropleth, risk matrix, radar)
├── data/                # Self-contained data copy for shinyapps.io bundling
└── tests/               # testthat tests for data load, charts, deploy readiness

shared/
├── R/                   # Shared utilities (utils.R, viz_utils.R, hazard_utils.R, ...)
└── tests/               # testthat unit tests for all modules

renv.lock                # Reproducibility lockfile (all package versions pinned)
```

---

## Methodology Note

All composite indices use geometric mean aggregation to prevent high-hazard countries from being masked by low scores in other dimensions. Scores are normalised using percentile ranking (not min-max) to prevent outlier compression. Climate scenario projections apply scenario-specific multipliers to 2024 baseline values; multiplier assumptions are fully documented in the report's Methodology Appendix.

This is a static snapshot — not a live data pipeline. The synthetic fallback design is intentional: it lets the pipeline run offline and makes the methodology transparent.

`data/raw/wdi_lac.csv` and `data/processed/lac_master.csv` hold synthetic stand-ins for the World Bank figures. Rebuilding from them changes some results: 6 of the 27 composite scores, for example.

---

## Credits and Licence

The published scores use World Bank figures:

- World Bank, World Development Indicators and Worldwide Governance Indicators, downloaded in March 2026, licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). Losses per person, losses as a share of GDP and all scores were calculated from them.

The other inputs are synthetic or typed by hand. These sources shaped them, and their data files are not included:

- EM-DAT project (2023), CRED / UCLouvain, Brussels, Belgium. www.emdat.be
- Bunting, P. et al. (2022). Global Mangrove Extent Change 1996–2020: Global Mangrove Watch Version 3.0. *Remote Sensing* 14(15), 3657. https://doi.org/10.3390/rs14153657 (dataset licence: CC BY 4.0)
- European Commission Joint Research Centre, INFORM Risk Index 2024
- GFDRR, ThinkHazard!
- Swiss Re Institute, sigma 1/2024 (regional protection gap)

The [MIT licence](LICENSE) covers the code in this repository. It does not cover data or publications by others.
