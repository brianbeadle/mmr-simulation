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

After running the script file described above, the following ```.rds``` files will be generated. If running the script file multiple times to make adjustments to the B-GAM model, these files must be deleted so the models are fit on the new adjustments.

| File Name | Description |
|-----------|-------------|
| `06-bayes-gam-200.rds` | ```brms``` fit file for simulations with $b=200$ births per year |
| `06-bayes-gam-400.rds` | ```brms``` fit file for simulations with $b=400$ births per year |
| `06-bayes-gam-600.rds` | ```brms``` fit file for simulations with $b=600$ births per year |
| `06-bayes-gam-800.rds` | ```brms``` fit file for simulations with $b=800$ births per year |
| `06-bayes-gam-1200.rds` | ```brms``` fit file for simulations with $b=1200$ births per year |

# References

Statistics Greenland (2015). *Deaths by time, district, residence, cause of death and sex* [BEELD2]. StatBank Greenland. https://bank.stat.gl/pxweb/en/Greenland/Greenland__BE__BE99/BEXLD2.px/

Statistics Greenland (2025). *Underlying causes of death (a-list) 2002–2023* [SUELDA1A]. StatBank Greenland. https://bank.stat.gl/pxweb/en/Greenland/Greenland__SU__SU01/SUXLDA1A.px/

Statistics Greenland (2026). *Live births by mothers age and cohort* [BEEFERT]. StatBank Greenland. https://bank.stat.gl/pxweb/en/Greenland/Greenland__BE__BE80__BE8020/BEXFERT.px/

World Health Organization (2025). *Maternal mortality ratio (per 100,000 live births)*. Indicator ID: AC597B1. https://data.who.int/indicators/i/C071DCB/AC597B1