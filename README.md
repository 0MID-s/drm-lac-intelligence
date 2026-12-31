# DRM Risk Intelligence Platform — LAC Region

A disaster risk management (DRM) comparison of 27 countries in Latin America and the Caribbean. It covers five hazards today: tropical cyclone, flood, earthquake, volcano and drought. For around 2050 under RCP4.5 and RCP8.5 it adds the published change in flood, drought, malaria and dengue. Everything else stays at today's level.

<p><img src="docs/images/cover.png" width="100%" alt="Of 27 countries, Haiti ranks first in every test. Drawing: the outlines of the 27 countries in the order of their disaster risk score, from 6.68 in Haiti to 2.42 in Barbados. The first nine are in the class High."></p>

**Haiti ranks first of 27 countries in every sensitivity test. In the main result, nine countries are in the class High today.** The scores compare countries. They do not forecast losses, and the change to 2050 does not cover cyclone wind.

All inputs are published data. They are fetched by code, stored in `data/raw/` and listed with edition, licence and checksum in [`data/raw/SOURCES.csv`](data/raw/SOURCES.csv). A gap in a source stays a gap.

**Read the report:** download [`report/drm_intelligence_report.html`](report/drm_intelligence_report.html) and open it in a browser. It is one file and works offline.

## Four indices

| Index | What it measures | Countries |
|---|---|---|
| Multi-hazard risk | Hazard and exposure × vulnerability × lack of coping capacity, with the INFORM formula and classes | 27 (26 for 2050) |
| Early-warning enablers | Two conditions only: the Sendai Framework Monitor score E-1 for the national strategy, and how many people can be reached by phone, internet and electricity | 20 |
| Recovery readiness | Non-life insurance premiums, social protection coverage and government effectiveness | 27 |
| Mangrove feasibility | Area and trend of existing mangroves, as one nature-based solution (NbS) for coasts | 24 |

Simple rules link the indices to three financing instruments: contingent credit, parametric insurance and technical assistance. The indices are linked to the Sendai Framework by theme. They are not official Sendai scores, except for the E-1 score that one of them contains.

## Main results

The main result uses the INFORM Risk Index 2025, version 0.7.0 of 31 March 2025.

| Country | Risk today | RCP4.5, 2050 | RCP8.5, 2050 | Class today |
|---|---|---|---|---|
| Haiti | 6.68 | 6.79 | 6.82 | High |
| Honduras | 5.95 | 6.04 | 6.07 | High |
| Guatemala | 5.90 | 5.99 | 5.99 | High |
| Nicaragua | 5.47 | 5.67 | 5.70 | High |
| Venezuela | 5.42 | 5.56 | 5.59 | High |

The 2050 columns change only flood, drought, malaria and dengue. Cyclone, earthquake, volcano, vulnerability, coping capacity and population stay at today's level. The year 2050 stands for an average over several decades around it.

<p>
<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/images/risk-matrix-dark.png">
  <img src="docs/images/risk-matrix.png" width="100%" alt="Haiti stands apart on vulnerability and coping combined. Chart: one dot for each country, hazard and exposure from left to right, vulnerability and lack of coping capacity upwards, with curves at the limits of the risk classes.">
</picture>
</p>

- In the main result, nine countries are in the class High; none is in the class Very High. INFORM's own 2025 index also counts conflict, epidemics and tsunami, but not volcanoes: it puts Haiti in Very High and Brazil in High, but Nicaragua, Bolivia and Peru in Medium. Four of the nine stay High or above in every sensitivity test: Haiti, Honduras, Guatemala and Venezuela.
- Haiti ranks first in every sensitivity test. If the hazard weights vary by ±20%, the rank correlation with the main result stays at 0.98 or higher.
- The projected change to 2050 from flood, drought, malaria and dengue is small next to today's differences: at most 0.30 points under RCP8.5, while the countries lie 4.25 points apart. One country moves to another class: Suriname, from Low to Medium. Without the conflict part, which the published score keeps constant, the largest rise is 0.55. Haiti then also reaches Very High.
- Seven countries have no E-1 score in INFORM 2025. Three of them (Honduras, Nicaragua and Venezuela) are in the class High. INFORM's files of December 2026 have a score for one of the seven, Brazil.

### What a newer INFORM file changes

INFORM updated its top-level scores on 7 December 2026. The files hold no combined score per hazard, so the five-hazard score cannot be rebuilt from them. They are therefore used only as a sensitivity test, and the 2025 edition stays the basis.

- With the newer vulnerability and coping capacity, the rank correlation with the main result is 0.95. Haiti stays first.
- Three countries change class: Haiti (High to Very High), Nicaragua (High to Medium) and Dominican Republic (Medium to High).
- With the newer E-1 scores, Bolivia and Brazil would lose the flag for technical assistance. Bolivia would get the one for contingent credit.

## What the scores cannot say

- They are screening scores for comparing countries. They do not forecast losses or describe places within a country.
- The change to 2050 covers flood, drought, malaria and dengue with population held constant. It does **not** cover cyclone wind, so it says nothing about stronger cyclones. It is zero for four small islands that the climate models do not resolve. Antigua and Barbuda has no projection.
- The indices overlap: INFORM's lack of coping capacity already contains the E-1 score, government effectiveness and the communication indicators.
- The five hazards, their equal weights, the scale for volcanic hazard and the limits of the financing rules are choices made in this project. The report tests the main ones.
- There are no figures for disaster losses, building standards or the insurance protection gap, because no source was found that covers these countries and allows its data to be republished.

<details>
<summary><b>Run it</b></summary>

You need R, Quarto and `renv`. Tested with R 4.5.3 and Quarto 1.8.25. Run everything from the project root.

```r
renv::restore()                                    # once
```

```bash
Rscript R/01_fetch.R                               # checks that the raw files are complete
Rscript R/02_validate.R                            # validates them and writes lac_master.csv
Rscript R/03_score.R                               # writes all scores and the sensitivity table
quarto render report/drm_intelligence_report.qmd   # writes the HTML report
```

For another scenario, add `-P scenario:rcp45_2050` or `-P scenario:rcp85_2050` to the last command. This overwrites the HTML file.

`Rscript R/01_fetch.R --refresh` downloads all sources again. It needs the package `readxl`, which is not in `renv.lock`. It stops if a download fails or if a fixed edition has changed.

```r
shiny::runApp("dashboard")                         # map, risk matrix and country profiles
source("shared/tests/run_tests.R")                 # tests of data, scores, charts and report
testthat::test_dir("dashboard/tests/testthat")     # tests of the dashboard
```

</details>

## Data sources

Retrieved on 30 December 2026, the CCRIF SPC member list on 31 December.

| Source | Used for | Licence |
|---|---|---|
| INFORM Risk Index 2025, v0.7.0 | Main result: cyclone, flood, earthquake and drought scores, vulnerability, coping capacity, E-1 score | CC BY 4.0 |
| INFORM trend and indicator files, updated 7 December 2026 | Sensitivity test only: newer vulnerability, coping capacity and E-1 score | CC BY |
| INFORM Climate Change (Marzi, 2024), European Commission Joint Research Centre | Change in flood, drought, malaria and dengue exposure around 2050 under RCP4.5 and RCP8.5 | CC BY 4.0 |
| ThinkHazard! version 2, GFDRR | Volcanic hazard class | CC BY |
| NOAA NCEI volcano databases | Volcanoes and largest eruption, where ThinkHazard! has no volcanic class | US government data |
| Global Mangrove Watch v4.1.12 | Mangrove area in 1996, 2010, 2020 and 2025 | CC BY 4.0 |
| World Bank: WDI, WGI and Global Financial Development Database | Communication, electricity, government effectiveness, insurance premiums | CC BY 4.0 |
| ILO, SDG indicator 1.3.1 | Social protection coverage | CC BY 4.0 |
| UN M49 and CCRIF SPC member list | Regions, small island states, membership | Facts only |

<details>
<summary><b>Project structure</b></summary>

```
R/
├── 01_fetch.R           # Checks the raw files; --refresh downloads them again
├── 02_validate.R        # Validates the raw files and joins them to lac_master.csv
├── 03_score.R           # Four indices, scenarios, financing rules, sensitivity
└── 03_visualise.R       # Eight charts (ggplot2)

data/
├── raw/                 # One CSV per source, and SOURCES.csv
└── processed/           # lac_master.csv, scores_intermediate.csv, country_scores.csv, sensitivity.csv

report/                  # Quarto source, references, styles and the rendered HTML
dashboard/               # Shiny app with its own copy of the scores, and its tests
shared/                  # Helper functions and tests
renv.lock                # Package versions
```

</details>

## Credits and licence

This is independent work. None of the publishers named here has reviewed or endorsed it. The scores were calculated from their data and differ from the originals. Full references are at the end of the report.

- INFORM Risk Index 2025, INFORM and European Commission, Joint Research Centre, [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)
- S. Marzi, *Projected Effects of Climate Change on Humanitarian Crisis within INFORM framework*, 2024, [doi:10.5281/zenodo.14537485](https://doi.org/10.5281/zenodo.14537485), CC BY 4.0
- ThinkHazard!, Global Facility for Disaster Reduction and Recovery, hazard levels under CC BY
- NCEI/WDS Global Significant Volcanic Eruptions Database, NOAA, [doi:10.7289/V5JW8BSH](https://doi.org/10.7289/V5JW8BSH)
- Global Mangrove Watch v4.1.12, [Zenodo record 21346457](https://zenodo.org/records/21346457), CC BY 4.0
- World Bank, World Development Indicators, Worldwide Governance Indicators and Global Financial Development Database, CC BY 4.0
- International Labour Organization, ILOSTAT, SDG indicator 1.3.1, CC BY 4.0
- Natural Earth, country borders, public domain

**Use of AI:** Claude, an AI model, helped with the code, the analysis and the texts.

The [MIT licence](LICENSE) covers the code in this repository. It does not cover data or publications by others.
