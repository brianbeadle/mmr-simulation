# MMR simulations and application
The repository contains the replication files for the paper "Smoothing rare-event development indicators in small isolated populations: A Bayesian GAM approach"

# Included files

Three files are included in this repository. As shown in the table below, the first file is the ```R``` script for running all simulations and the application to Greenland. The others are data files containing, respectively, the maternal mortality ratios for all countries included in the estimates, and the second data file contains the statistics for Greenland on reported deaths from pregnancy-related complications and live births per year. 

| File Name | Description | Source |
|-----------|-------------|--------|
| `01-mmr-simulations.R` | ```R``` script files for all simulations and application of B-GAM to Greenland | -- |
| `AC597B1_ALL_LATEST.csv` | Maternal mortality ratio per 100,000 live births, all countries | WHO (2025) |
| `greenland-births-deaths.csv` | Annual live births and deaths due to pregnancy-related causes, Greenland, 1983–2023 | Statistics Greenland (2015, 2025, 2026) |

Note: Deaths are drawn from two StatBank sources: an archive series (BEXLD2) covering 1983–2001 and a primary series (SUXLDA1A) covering 2002–2023, manually merged prior to analysis

# Generated files
After running the script file described above, the following files will be generated. If running the script file multiple times to make adjustments to any of the Bayesian models, the relevant `.rds` files must be deleted first, or the script will silently reuse the old fit instead of refitting on the new specification.

## Main simulation
| File Name | Description |
|-----------|-------------|
| `06-bayes-gam-200.rds` | `brms` fit file, thin-plate B-GAM, main simulation, $b=200$ births per year |
| `06-bayes-gam-400.rds` | `brms` fit file, thin-plate B-GAM, main simulation, $b=400$ births per year |
| `06-bayes-gam-600.rds` | `brms` fit file, thin-plate B-GAM, main simulation, $b=600$ births per year |
| `06-bayes-gam-800.rds` | `brms` fit file, thin-plate B-GAM, main simulation, $b=800$ births per year |
| `06-bayes-gam-1200.rds` | `brms` fit file, thin-plate B-GAM, main simulation, $b=1200$ births per year |
| `08-bayes-rw2-200.rds` | `brms` fit file, Bayesian RW2 specification, main simulation, $b=200$ births per year |
| `08-bayes-rw2-400.rds` | `brms` fit file, Bayesian RW2 specification, main simulation, $b=400$ births per year |
| `08-bayes-rw2-600.rds` | `brms` fit file, Bayesian RW2 specification, main simulation, $b=600$ births per year |
| `08-bayes-rw2-800.rds` | `brms` fit file, Bayesian RW2 specification, main simulation, $b=800$ births per year |
| `08-bayes-rw2-1200.rds` | `brms` fit file, Bayesian RW2 specification, main simulation, $b=1200$ births per year |
| `simulation_performance_all.csv` | Method performance (volatility, MAPE, MedAE, max jump, trend error) for every method, at every birth count, main simulation |

## Out-of-sample validation
Fit files follow the pattern `07-loo-dual-<country>-<b>.rds`, one per combination of target country and birth count (25 files total). Each file contains both Bayesian specifications (thin-plate B-GAM and RW2) fit with the target country excluded from the reference sample.

| Target country | Birth counts |
|-----------------|--------------|
| Japan | 200, 400, 600, 800, 1200 |
| Finland | 200, 400, 600, 800, 1200 |
| United States of America | 200, 400, 600, 800, 1200 |
| Brunei Darussalam | 200, 400, 600, 800, 1200 |
| Bahamas | 200, 400, 600, 800, 1200 |

| File Name | Description |
|-----------|-------------|
| `loo_metrics_summary.rds` | Per-simulation performance metrics, all target countries and birth counts |
| `loo_perf_summary.rds` | Metrics from above, averaged across simulations |
| `loo_appendix_tables.rds` | Formatted tables and rankings underlying the appendix out-of-sample tables |
| `loo_performance_all.csv` | Same content as `loo_perf_summary.rds`, in csv format |

## Greenland application
| File Name | Description |
|-----------|-------------|
| `reference_class_sensitivity.rds` | Fitted trajectories and prior hyperparameters under each of the four reference classes tested for Greenland |

# Reference sample countries
The 31 countries below are those classified as high income in every year of the observation window (1985–2023), per the World Bank's historical income classification, and retained for the reference sample used to build the B-GAM prior. Names are given as they appear in the WHO source file.

| Country | Country |
|---|---|
| Andorra | Kuwait |
| Australia | Luxembourg |
| Austria | Monaco |
| Bahamas | Netherlands (Kingdom of the) |
| Belgium | New Zealand |
| Brunei Darussalam | Norway |
| Canada | Qatar |
| Denmark | San Marino |
| Finland | Singapore |
| France | Spain |
| Germany | Sweden |
| Iceland | Switzerland |
| Ireland | United Arab Emirates |
| Israel | United Kingdom of Great Britain and Northern Ireland |
| Italy | United States of America |
| Japan | |

# References

Statistics Greenland (2015). *Deaths by time, district, residence, cause of death and sex* [BEELD2]. StatBank Greenland. https://bank.stat.gl/pxweb/en/Greenland/Greenland__BE__BE99/BEXLD2.px/

Statistics Greenland (2025). *Underlying causes of death (a-list) 2002–2023* [SUELDA1A]. StatBank Greenland. https://bank.stat.gl/pxweb/en/Greenland/Greenland__SU__SU01/SUXLDA1A.px/

Statistics Greenland (2026). *Live births by mothers age and cohort* [BEEFERT]. StatBank Greenland. https://bank.stat.gl/pxweb/en/Greenland/Greenland__BE__BE80__BE8020/BEXFERT.px/

World Health Organization (2025). *Maternal mortality ratio (per 100,000 live births)*. Indicator ID: AC597B1. https://data.who.int/indicators/i/C071DCB/AC597B1