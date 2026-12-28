# MMR simulations and application
The repository contains the replication files for the paper "Smoothing rare-event development indicators in small isolated populations: A Bayesian GAM approach"

# Included files

Four files are included in this repository. As shown in the table below, the first file is the ```R``` script for running all simulations and the application to Greenland. The remaining three are data files containing, respectively, the maternal mortality ratios for all countries included in the estimates, the statistics for Greenland on reported deaths from pregnancy-related complications and live births per year, and the World Bank's historical income classifications used to select the reference sample.

| File Name | Description | Source |
|-----------|-------------|--------|
| `01-mmr-simulations.R` | ```R``` script files for all simulations and application of B-GAM to Greenland | -- |
| `AC597B1_ALL_LATEST.csv` | Maternal mortality ratio per 100,000 live births, all countries | WHO (2025) |
| `greenland-births-deaths.csv` | Annual live births and deaths due to pregnancy-related causes, Greenland, 1983–2023 | Statistics Greenland (2015, 2025, 2026) |
| `CLASS_hist_2025_07_01.xlsx` | Historic high-income country classifications | World Bank (2025) |

Note: Deaths are drawn from two StatBank sources: an archive series (BEELD2) covering 1983–2001 and a primary series (SUELDA1A) covering 2002–2023, manually merged prior to analysis.

# Software
All results were produced in R 4.4.2 on Windows 11 (x86_64). Bayesian models are estimated with `brms` using the `cmdstanr` backend. The packages loaded by the script, with the versions used, are listed below.

| Package | Version | Use in the script |
|---------|---------|-------------------|
| `brms` | 2.22.0 | B-GAM and B-GAM (RW2) estimation |
| `cmdstanr` | 0.9.0.9000 | Interface to CmdStan |
| CmdStan | 2.39.0 | Stan back end used by `cmdstanr` |
| `mgcv` | 1.9-1 | Classical GAM, RW2 smoother, `k.check` |
| `forecast` | 8.24.0 | Exponential smoothing (`ets`) |
| `mFilter` | 0.1-5 | Hodrick–Prescott filter |
| `zoo` | 1.8-12 | Moving averages |
| `posterior` | 1.7.0 | Effective sample size summaries |
| `readxl` | 1.4.5 | Reading the World Bank classification file |
| `tidyverse` | 2.0.0 | Data handling and plotting (`dplyr` 1.1.4, `tidyr` 1.3.1, `purrr` 1.0.2, `ggplot2` 4.0.2) |
| `ggrepel` | 0.9.6 | Figure labels |
| `patchwork` | 1.3.2 | Figure layout |
| `gridExtra` | 2.3 | Figure layout |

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
| `loo_performance_all.csv` | Mean and standard deviation of every performance metric for every method, target country, and birth count, including the birth counts not reported in the paper |

## Figures
| File Name | Description |
|-----------|-------------|
| `fig1.pdf` | Figure 1, MMR trajectories of the 31 reference countries |
| `fig2.pdf` | Figure 2, Greenland MMR estimates under all methods |
| `fig3.pdf` | Figure A-1, basis dimension and residual diagnostics |
| `fig4.pdf` | Figure A-3, trace plots and posterior densities for the Greenland B-GAM |
| `fig5.pdf` | Figure A-2, mean recovered trajectories in the out-of-sample validation |
| `fig6.pdf` | Figure A-4, Greenland estimates under alternative reference classes |

# Reference sample countries
The 31 countries below are those classified as high income in every year they were classified by the World Bank within the observation window (1985–2023), per the World Bank's historical income classification, and with at least twenty years of WHO estimates within that window. They form the reference sample used to build the B-GAM prior. Names are given as they appear in the WHO source file.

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

# Technical notes

## Observation-level standard error

The standard error $\hat{s}_t$ in the B-GAM is a fixed, known input that follows from the Poisson mechanism used in the simulation, $D_t \sim \text{Poisson}(b m_t / 100{,}000)$. $D_t$ therefore has mean and variance both equal to $b m_t/100{,}000$. The observed MMR $m^*_t = 100{,}000\, D_t/b$ is $D_t$ multiplied by the constant $100{,}000/b$, so its variance is that constant squared times the variance of $D_t$:

$$\mathrm{Var}(m^*_t \mid m_t) = \left(\frac{100{,}000}{b}\right)^2 \times \frac{b\, m_t}{100{,}000} = \frac{100{,}000\, m_t}{b}.$$

This matches $\hat{s}_t^2$ when the unobservable $m_t$ is replaced by the pooled rate $\hat{m}$ (equation 3 in the paper).

## Basis dimension and the k.check diagnostic

A `k.check` diagnostic is implemented using the `mgcv` package that compares residual patterns across the covariate to a reference distribution. This technique reports a k-index with a *p*-value, where a low k-index and low *p*-value together can indicate an insufficient basis dimension *k*. The test did return a low k-index in this scenario, and an inspection of the residual diagnostics (see Figure A-1 in the appendix of the paper) suggests that this result reflects temporal autocorrelation in the reference series rather than basis inadequacy. This result occurs because serially correlated residuals can appear as an unexplained smooth structure and inflate the test statistic, even when the basis dimension is sufficient to represent the underlying trend (Wood 2017). To confirm basis adequacy, the model was re-estimated across basis dimensions from *k* = 10 to *k* = 20, and the effective degrees of freedom remained stable across all specifications.

For the reference series at $k = 10$, `k.check` returns an EDF of 3.67 against a maximum of 9, with a k-index of 0.59 and a *p*-value of 0.003. Re-estimating across basis dimensions gives the following.

| *k* | EDF | REML score |
|-----|-----|------------|
| 10 | 3.67 | 70.3 |
| 12 | 3.73 | 70.3 |
| 14 | 3.76 | 70.3 |
| 16 | 3.78 | 70.3 |
| 18 | 3.78 | 70.3 |
| 20 | 3.78 | 70.3 |

## Choice of observation model

A natural alternative to the Gaussian likelihood is a continuous distribution that is itself constrained to be positive, such as the Gamma or log-normal, since either would rule out negative values of *m<sub>t</sub>* by construction. However, replacing the Gaussian likelihood with such an alternative is not straightforward in this application for two reasons. First, the known variance enters the Gaussian likelihood directly through the `se()` term in `brms`. This construction is only available for the Gaussian, Student-*t*, and skew-normal families, which allow a known variance component to be added to the estimated residual variance. Gamma and log-normal likelihoods do not have this property because their variance is intrinsically linked to the mean. Adopting either distribution would therefore require a different treatment of the observation-level uncertainty.

Second, Gamma and log-normal likelihoods require strictly positive observations. Since the Greenland series contains no maternal deaths in 32 of 41 years, a continuity correction would have to be applied to the observed MMR itself. This differs from the 3/8 correction in equation (3) in Section 2.1 of the paper, which is used only to estimate the pooled rate underlying the known standard error and does not alter the observed MMR values entering the likelihood. Correcting the zero observations would instead change the response being modeled, with the correction proportional to 1/*b* and therefore largest in the sparsest years.

# References

Statistics Greenland (2015). *Deaths by time, district, residence, cause of death and sex* [BEELD2]. StatBank Greenland. https://bank.stat.gl/pxweb/en/Greenland/Greenland__BE__BE99/BEXLD2.px/

Statistics Greenland (2025). *Underlying causes of death (a-list) 2002–2023* [SUELDA1A]. StatBank Greenland. https://bank.stat.gl/pxweb/en/Greenland/Greenland__SU__SU01/SUXLDA1A.px/

Statistics Greenland (2026). *Live births by mothers age and cohort* [BEEFERT]. StatBank Greenland. https://bank.stat.gl/pxweb/en/Greenland/Greenland__BE__BE80__BE8020/BEXFERT.px/

Wood, S.N. (2017). *Generalized additive models: An introduction with R* (2nd ed.). Chapman and Hall/CRC.

World Bank (2025). *Historical Classification by Income*. World Development Indicators, World Bank Data Catalog. https://datacatalogfiles.worldbank.org/ddh-published/0037712/DR0095347/CLASS\_hist\_2025\_07\_01.xlsx

World Health Organization (2025). *Maternal mortality ratio (per 100,000 live births)*. Indicator ID: AC597B1. https://data.who.int/indicators/i/C071DCB/AC597B1