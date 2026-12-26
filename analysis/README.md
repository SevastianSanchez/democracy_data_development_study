# Analysis (new framing)

Run from the repository root, in this order:

1. `Rscript data_processing/build_analysis_panel.R` builds `data/output_datasets/analysis_panel.csv` from `merged_full_NEW.csv`.
   Sample rule (2026-12-04): every country with an SPI Pillar 2, 4 or 5 score in 2016-2023; the old SDG and SPI-composite
   coverage filters are dropped. Erosion models also require V-Dem coverage in every SPI year. Panel: 191 countries;
   EIU local projections 161-162 countries (1,113-1,128 country-years), V-Dem 170-171 (1,166-1,186),
   Callaway & Sant'Anna 126 countries with 26 onsets (33 already eroding in 2016 excluded).
2. Knit, from inside `analysis/`: `00_descriptives.Rmd`, `01_lp_eiu.Rmd`, `02_cs_erosion.Rmd`, `03_lp_vdem.Rmd`.

| File | Estimations | Test | Where in paper |
|---|---|---|---|
| 00_descriptives.Rmd | none (sample, coverage, changes, onsets) | none | Data and Measures |
| 01_lp_eiu.Rmd | 1-3: SPI P2, P4, P5 on EIU 3-year change, rises and falls, 0-3 yrs after | A | Main text |
| 02_cs_erosion.Rmd | 7-9: SPI P2, P4, P5 around erosion onset, Callaway & Sant'Anna, -3 to +3 | C | Main text |
| 03_lp_vdem.Rmd | 4-6: same as 1-3 with V-Dem Polyarchy (ert.csv) 3-year change | B | Appendix |

All choices made before seeing results (rise/fall threshold, horizons, window, treatment of countries
already eroding in 2016, bootstrap draws, seed) are in `data_processing/settings.R`.
Shared code for 01 and 03 is in `analysis/helpers.R`. Outputs: `results/tables`, `results/figures`, `results/reports`.

Packages: dplyr, readr, tidyr, ggplot2, sandwich, rmarkdown, did (run with did 2.1.2).

`04_alt_dissemination.Rmd` re-runs the dissemination models with HRV (1980-2015) and ODIN (2015-2022)
in place of SPI P2; its panel is built by `Rscript data_processing/build_alt_dissemination_panel.R`.

Time-varying controls (added 2026-12-01): log GDP per capita and armed conflict (UCDP/PRIO; population dropped 2026-12-01),
measured at t-3 in the local projections and in the year before onset in Callaway & Sant'Anna
(`lp_controls`, `cs_controls` in settings.R). Aid is not included (World Bank/OECD sites blocked from the
build machine). `05_compare_controls.R` puts the previous run (`results/previous_run_gdp_at_t_only/`) and the
current run side by side. `04_alt_dissemination.Rmd` keeps its original setup (log GDP per capita at t).

`06_spi_subindicators.Rmd` breaks dissemination (P2) and infrastructure (P5) into their SPI sub-indicators and runs
each through the same local projections and Callaway & Sant'Anna setup (interpretation aid, not one of the 9
estimations). Its panel is built by `Rscript data_processing/build_spi_subindicator_panel.R` from
`data/input_data/spi_index_2026-12-01.csv` (World Bank SPI_index.csv, downloaded 2026-12-01).

`07_national_accounts_checks.Rmd` follows up file 06 on the national accounts and CPI base-year items: rises vs falls,
democratization episodes, and election timing (V-Dem v16 national election years,
`data/input_data/vdem_national_election_years.csv`, extracted from the vdemdata GitHub package on 2026-12-01).

`08_growth_vs_price_split.Rmd` tests the gap between Pillar 5's growth items (newer UN SNA in use + national accounts
base year) and its price items (CPI base year + COICOP; and CPI base year alone, because COICOP's coding jumped in 2021),
in the same three setups (EIU and Polyarchy local projections, Callaway & Sant'Anna on erosion). Equality test of the gap
with the same bootstraps as Tests A-C; pre-trends from C&S event times -3/-2 and local projection placebo leads (outcome at t-4, t-3).
Interpretation aid, not one of the 9 estimations.

`09_growth_vs_price_robustness.Rmd` checks file 08's erosion gap: leave one eroding country out, and alternative erosion
dating (ERT episodes with a Polyarchy decline of at least 0.15; simple yearly-decline rules on Polyarchy and on EIU).
ODIN category scores (National Accounts vs Price Indexes) could not be added: the ODIN site is blocked from the build machine.

`10_appendix_figures.R` (plain R script, `Rscript analysis/10_appendix_figures.R` from the repository root) draws the six
descriptive figures for the research note's appendix (no models): A1 slope chart 2016 vs 2023, A2 spaghetti plot of
country paths around onset, A3 Sankey of EIU regime types 2016-2019-2023, A4 Sankey of national accounts and CPI base-year
scores before and after onset, A5 bars of item changes, A6 onsets by year. Same sample rule as file 02 (126 countries,
26 onsets). Style follows the Data Viz class palette. Sankeys are drawn with plain ggplot2 polygons (no ggalluvial).
Packages: dplyr, tidyr, readr, ggplot2, ggrepel, scales, stringr. Outputs: `results/figures/appendix/`,
`results/tables/10_appendix_figure_data.csv`.


`note_figures/make_note_figures.R` (`Rscript analysis/note_figures/make_note_figures.R` from the repository root) draws the
two research-note figures from the tables of files 08 and 09: growth vs price statistics around onset, and leave one
eroding country out. Outputs: `results/figures/note_fig1_growth_vs_price.png`, `results/figures/note_fig2_leave_one_out.png`.

`16_spi_missingness.R` (`Rscript 16_spi_missingness.R` from inside `analysis/`) checks whether countries drop out of the
SPI data after democratic erosion begins (SAMPLE concern, Rev A #11; paper Appendix A, Table A4). Shares of missing
pillar scores for never-eroding countries, eroding countries before onset, and from onset on (file 02's countries
before its complete-data filter); countries dropped from file 02 for missing data; and linear probability models of a
missing pillar score on "after erosion onset" and on the EIU 3-year rise and fall, with country and year fixed effects and
country-clustered standard errors. Packages: dplyr, readr, sandwich. Outputs: `results/tables/16_*.csv`.

`17_parallel_trends_checks.R` (plain R script, run from `analysis/`) checks the parallel trends assumption behind the
erosion models (file 02) and the growth-vs-price gap (file 08): a joint Wald test that the t-3 and t-2 estimates are
zero, and HonestDiD sensitivity (Rambachan & Roth 2023, relative-magnitudes restriction) with breakdown values at the
95% and 90% levels. Packages: did, HonestDiD (installed from GitHub asheshrambachan/HonestDiD; TruncatedNormal from
the CRAN mirror on GitHub). Outputs: `results/tables/17_*.csv`, `results/figures/appendix/figureL1_honestdid_sensitivity.png`
(Appendix L).

`18_anticipation_check.R` (plain R script, run from `analysis/`) re-runs the erosion models (pillars and the
growth-vs-price gap) with 1 and 2 years of anticipation (did `anticipation` argument), each compared with the main
specification on the same onset cohorts (SPI starts in 2016, so earlier cohorts drop out). Main models unchanged.
Output: `results/tables/18_anticipation_estimates.csv`.
