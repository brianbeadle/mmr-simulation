################################################################################
# Project: Methods comparison for small-population MMR estimates
# Author: Anonymized for peer-review
# Last update: 20.12.26
################################################################################

# Clearing environment and loading packages
rm(list = ls())
library(dplyr)
library(tidyr)
library(tidyverse)
library(zoo)
library(mgcv)
library(mFilter)
library(forecast)
library(brms)
library(patchwork)
library(purrr)
library(ggrepel)
library(cmdstanr)
library(readxl)
options(brms.backend = "cmdstanr")

# Setting working drive here!!!
setwd("C:/Users/brbe/Documents/GitHub/mmr-simulation")

# Loading WHO data (UN member countries)
d <- read.csv("AC597B1_ALL_LATEST.csv") %>%
  mutate(
    year = as.numeric(DIM_TIME),
    mmr = as.numeric(RATE_PER_100000_N),
    country = GEO_NAME_SHORT
  ) %>%
  select(year, country, mmr)

# Creating an object containing names of all high-income countries
countries <- c(
  "Andorra","Antigua and Barbuda","Australia","Austria","Bahamas", "Bahrain",
  "Barbados","Belgium","Brunei Darussalam","Canada","Chile","Croatia","Cyprus",
  "Czechia","Denmark","Estonia","Finland","France","Germany","Greece","Hungary",
  "Iceland","Ireland","Israel","Italy","Japan","Republic of Korea","Kuwait",
  "Latvia","Lithuania","Luxembourg","Malta","Monaco",
  "Netherlands (Kingdom of the)","New Zealand","Norway","Oman","Poland",
  "Portugal","Puerto Rico","Qatar","Romania","San Marino","Saudi Arabia",
  "Seychelles","Singapore","Slovakia","Slovenia","Spain","Sweden","Switzerland",
  "Trinidad and Tobago","United Arab Emirates",
  "United Kingdom of Great Britain and Northern Ireland",
  "United States of America","Uruguay","Bulgaria","Costa Rica","Panama",
  "Guyana","Palau","Nauru"
)

# Retain only countries classified high income in EVERY year of the window.
wb_class <- read_excel("CLASS_hist_2025_07_01.xlsx", sheet = "list") %>%
  mutate(gni_year = year - 1)

# WHO short names differ from World Bank names for seven economies.
wb_xwalk <- c(
  "Netherlands (Kingdom of the)"                         = "Netherlands",
  "United Kingdom of Great Britain and Northern Ireland" = "United Kingdom",
  "Republic of Korea"                                    = "Korea, Rep.",
  "United States of America"                             = "United States",
  "Slovakia"                                             = "Slovak Republic",
  "Bahamas"                                              = "Bahamas, The",
  "Puerto Rico"                                          = "Puerto Rico (U.S.)"
)

hi_share <- wb_class %>%
  filter(gni_year >= 1985, gni_year <= 2023,
         !is.na(income), income != "Unclassified") %>%
  group_by(country_name) %>%
  summarise(n_classified = n(),
            hi_share     = mean(income == "High income"),
            .groups      = "drop")

country_status <- tibble(country = countries) %>%
  mutate(wb_name = ifelse(country %in% names(wb_xwalk),
                          wb_xwalk[country], country)) %>%
  left_join(hi_share, by = c("wb_name" = "country_name"))

print(country_status %>% arrange(desc(hi_share)), n = Inf)

countries_stable <- country_status %>%
  filter(hi_share == 1) %>%
  pull(country)

# Creating high-income panel mean
mmr_high_income <- d %>%
  filter(country %in% countries_stable) %>%
  group_by(year) %>%
  summarise(mean_mmr = mean(mmr, na.rm = TRUE), .groups = "drop")

# Creating list of country-level trends over time with 3 categories
mmr_country_trends <- d %>%
  filter(country %in% countries_stable, !is.na(mmr)) %>%
  arrange(country, year) %>%
  group_by(country) %>%
  filter(n() >= 20) %>%
  summarise(
    n_years     = n(),
    mean_mmr    = mean(mmr),
    sd_mmr      = sd(mmr),
    trend_coef  = coef(lm(mmr ~ year))[2],
    trend_pval  = summary(lm(mmr ~ year))$coefficients[2, 4],
    ar1_coef    = ifelse(n() > 1,
                         cor(mmr[-n()], mmr[-1], use = "complete.obs"),
                         NA_real_),
    .groups     = "drop"
  ) %>%
  mutate(
    trend_type = case_when(
      trend_coef < -0.05 & trend_pval < 0.05 ~ "Declining",
      trend_coef >  0.05 & trend_pval < 0.05 ~ "Increasing",
      TRUE ~ "Flat"
    ), high_autocorr = ar1_coef > 0.6
  )

# Generating summary results
trend_summary <- mmr_country_trends %>%
  summarise(
    total_countries = n(),
    declining       = sum(trend_type == "Declining"),
    increasing      = sum(trend_type == "Increasing"),
    flat            = sum(trend_type == "Flat"),
    high_autocorr   = sum(high_autocorr, na.rm = TRUE),
    across(c(declining, increasing, flat, high_autocorr),
           ~ round(100 * . / total_countries, 1),
           .names = "{.col}_pct")
  )

# Prior inputs
mmr_level_center <- median(mmr_country_trends$mean_mmr, na.rm = TRUE)
mmr_level_scale  <- sd(mmr_country_trends$mean_mmr, na.rm = TRUE) / sqrt(3)

mmr_within_scale <- mean(mmr_country_trends$sd_mmr, na.rm = TRUE)

# Retained for reference/reporting only; no longer used in any prior
overall_mean_mmr <- mean(mmr_country_trends$mean_mmr, na.rm = TRUE)
mean_trend       <- mean(mmr_country_trends$trend_coef, na.rm = TRUE)
sd_trend         <- sd(mmr_country_trends$trend_coef, na.rm = TRUE)
mean_ar1         <- mean(mmr_country_trends$ar1_coef, na.rm = TRUE)

# Printing summaries
print(trend_summary)
print(
  mmr_country_trends %>%
    select(country, trend_type, high_autocorr, trend_coef) %>%
    arrange(trend_type, desc(abs(trend_coef))), n = Inf
)
print(list(
  mmr_level_center = mmr_level_center,   # intercept prior location
  mmr_level_scale  = mmr_level_scale,    # intercept prior (between-country)
  mmr_within_scale = mmr_within_scale,   # sigma prior scale (within-country)
  mean_trend = mean_trend,
  sd_trend = sd_trend,
  mean_ar1 = mean_ar1
))

################################################################################
# Creating Figure 1 for paper (country trends over time)
################################################################################

label_countries <- c("Japan", "Finland", "United States of America",
                     "Brunei Darussalam", "Bahamas")

label_display <- c(
  "Japan"                     = "Japan",
  "Finland"                   = "Finland",
  "United States of America"  = "USA",
  "Brunei Darussalam"         = "Brunei",
  "Bahamas"                   = "Bahamas"
)

all_ts <- d %>%
  filter(country %in% countries_stable, !is.na(mmr)) %>%
  left_join(mmr_country_trends %>%
              select(country, trend_type), by = "country") %>%
  select(country, year, mmr, trend_type) %>%
  bind_rows(
    mmr_high_income %>%
      transmute(country = "_mean", year,
                mmr = mean_mmr,
                trend_type = "Mean")
  ) %>%
  mutate(trend_type = factor(trend_type,
                             levels = c("Declining", "Flat",
                                        "Increasing", "Mean")))

highlight_ts <- all_ts %>% filter(country %in% label_countries)

label_data <- highlight_ts %>%
  group_by(country) %>%
  filter(year == max(year)) %>%
  ungroup() %>%
  mutate(label_text = unname(label_display[country]))

trend_colors <- c(
  "Declining"  = "#0072B2",  # blue
  "Flat"       = "#009E73",  # bluish green
  "Increasing" = "#D55E00",  # vermillion
  "Mean"       = "grey50"
)

trend_linetypes <- c(
  "Declining"  = "solid",
  "Flat"       = "22",   # dashed
  "Increasing" = "42",   # dot-dash
  "Mean"       = "solid"
)

fig_country_trends <- ggplot(
  all_ts,
  aes(year, mmr, group = country, color = trend_type, linetype = trend_type)
) +
  # background: unlabeled countries only, alpha reduced further for legibility
  geom_line(
    data = all_ts %>% filter(!country %in% label_countries, country != "_mean"),
    aes(linewidth = trend_type), lineend = "round", alpha = 0.35
  ) +
  geom_line(
    data = highlight_ts, linewidth = 0.7, lineend = "round", alpha = 1
  ) +
  # mean drawn last so it sits on top of every other layer
  geom_line(
    data = all_ts %>% filter(country == "_mean"),
    linewidth = 1, lineend = "round", alpha = 1
  ) +
  geom_text_repel(
    data = label_data,
    aes(label = label_text),
    size = 3, fontface = "bold",
    nudge_x = 4, direction = "y", hjust = 0,
    segment.size = 0.3, segment.color = "grey50",
    min.segment.length = 0,
    show.legend = FALSE
  ) +
  scale_color_manual(values = trend_colors, name = NULL) +
  scale_linetype_manual(values = trend_linetypes, name = NULL) +
  scale_linewidth_manual(values = c(0.2, 0.2, 0.2, 1), guide = "none") +
  guides(color = guide_legend(nrow = 1, override.aes = list(linewidth = 0.7, 
                                                            alpha = 1)),
         linetype = guide_legend(nrow = 1, override.aes = list(linewidth = 0.7, 
                                                               alpha = 1))) +
  coord_cartesian(clip = "off") +  
  labs(x = "Year", y = "MMR (per 100,000 births)") +
  theme_minimal(base_size = 8) +   # 6-8pt lettering per DemRes spec
  theme(panel.grid.minor = element_blank(),
        legend.position = "bottom",
        plot.margin = margin(5.5, 30, 5.5, 5.5))
print(fig_country_trends)
# DemRes max figure size: width 12.46cm (4.9in), height 14.5cm (5.7in)
ggsave("fig1.pdf", fig_country_trends, width = 4.9, height = 4.4,
       units = "in", dpi = 300)

rm(countries, countries_stable, wb_class, wb_xwalk, hi_share)

################################################################################
# Leave-one-out testing
################################################################################

complete_country_panels <- d %>%
  filter(country %in% mmr_country_trends$country, !is.na(mmr)) %>%
  group_by(country) %>%
  summarise(n_obs = n(), .groups = "drop") %>%
  filter(n_obs == length(1985:2023)) %>%
  pull(country)

candidate_trends <- mmr_country_trends %>%
  filter(country %in% complete_country_panels)

print(candidate_trends %>% count(trend_type))

# Targets span trend direction (levels and slopes provided in print below)
loo_countries <- c(
  "Japan",                     # level -0.6,  slope -0.348
  "Finland",                   # level -1.8,  slope +0.021
  "United States of America",  # level +5.1,  slope +0.275
  "Brunei Darussalam",         # level +41.6, slope -0.835
  "Bahamas"                    # level +62.8, slope +0.890
)

# Selection table for the paper: the two criteria, per target.
print(
  candidate_trends %>%
    filter(country %in% loo_countries) %>%
    mutate(level_vs_prior = round(mean_mmr - median(candidate_trends$mean_mmr,
                                                    na.rm = TRUE), 1)) %>%
    select(country, mean_mmr, level_vs_prior, trend_coef, trend_pval,
           trend_type, n_years) %>%
    arrange(mean_mmr)
)

################################################################################
# Simulations
################################################################################

set.seed(44)

# Creating data objects for simulation inputs
years        <- 1985:2023                    # Observation period
n_years      <- length(years)                # Specify years as t
birth_counts <- c(200, 400, 600, 800, 1200)  # 5 simulated annual birth counts

high_income_mmr    <- mmr_high_income$mean_mmr
true_mmr_realistic <- high_income_mmr

# Using a plug-in for obs_se
simulate_mmr <- function(true_mmr, births, sim_id) {
  lambda       <- (true_mmr / 100000) * births
  deaths       <- rpois(n_years, lambda = lambda)
  observed_mmr <- (deaths / births) * 100000
  pooled_rate  <- 100000 * (sum(deaths) + 3/8) / (births * n_years)
  obs_se       <- rep(sqrt(100000 * pooled_rate / births), n_years)
  tibble(
    sim_id       = sim_id,
    year         = years,
    true_mmr     = true_mmr,
    observed_mmr = observed_mmr,
    obs_se       = obs_se,
    deaths       = deaths
  )
}

# SE construction diagnostic: year-specific vs pooled plug-in.
se_bias_demo <- crossing(true_mmr = c(7.5, 14.4, 30, 72),
                         births   = birth_counts) %>%
  rowwise() %>%
  mutate(est = list({
    reps <- 1000
    D    <- matrix(rpois(reps * n_years, (true_mmr / 100000) * births),
                   nrow = reps)
    obs  <- D / births * 100000
    w_yr <- 1 / ((100000 / births)^2 * (D + 3/8))
    tibble(
      yearwise_se = mean(rowSums(obs * w_yr) / rowSums(w_yr)),
      pooled_se   = mean(rowMeans(obs))
    )
  })) %>%
  unnest(est) %>%
  ungroup() %>%
  mutate(yearwise_ratio = round(yearwise_se / true_mmr, 3),
         pooled_ratio   = round(pooled_se   / true_mmr, 3))

print(se_bias_demo, n = Inf)

sim_data_all <- crossing(
  births = birth_counts,
  sim_id = 1:500
) %>%
  rowwise() %>%
  mutate(data = list(simulate_mmr(true_mmr_realistic,
                                  births = births,
                                  sim_id = sim_id))) %>%
  ungroup() %>%
  select(births, data) %>%   # drop outer sim_id
  unnest(data)

# Checking for appropriate number of splines (k=.)
ref_data <- tibble(
  mmr  = mmr_high_income$mean_mmr,
  year = 1985:2023
)

gam_ref3 <- gam(mmr ~ s(year, bs = "tp", k = 10),
                data = ref_data, method = "REML")

k.check(gam_ref3)

# Basis-dimension stability over k = 10..20 on the reference series.
k_stability <- map_dfr(seq(10, 20, by = 2), function(kk) {
  f <- gam(mmr ~ s(year, bs = "tp", k = kk), data = ref_data, method = "REML")
  tibble(k = kk, edf = sum(f$edf) - 1, reml = f$gcv.ubre)
})
print(k_stability)

# Visual check
pdf("fig3.pdf", width = 4.9, height = 4.9)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
gam.check(gam_ref3)
dev.off()

rm(high_income_mmr, true_mmr_realistic)

################################################################################
# Conventional smoothing methods
################################################################################

smooth_ma    <- function(x, window) rollmean(x, k = window, fill = NA,
                                             align = "center")
smooth_exp   <- function(x) fitted(ets(ts(x), model = "AAN"))
smooth_hp    <- function(x) hpfilter(x, freq = 6.25)$trend

smooth_gam   <- function(x, year) {
  data_temp <- tibble(mmr = x, year = year)
  tryCatch({
    fitted(gam(mmr ~ s(year, k = 10), data = data_temp, method = "REML"))
  }, error = function(e) rep(NA_real_, length(x)))
}

# Using same variance in classical GAM as the B-GAM
smooth_gam_weighted <- function(x, year, se) {
  data_temp <- tibble(mmr = x, year = year, w = 1 / (se^2))
  tryCatch({
    fitted(gam(mmr ~ s(year, k = 10), data = data_temp,
               weights = w, method = "REML"))
  }, error = function(e) rep(NA_real_, length(x)))
}

# Adding a RW2 smoother
smooth_rw2 <- function(x, year) {
  data_temp <- tibble(mmr = x, year = year)
  tryCatch({
    fitted(gam(mmr ~ s(year, bs = "ps", m = c(2, 2), k = length(unique(year))),
               data = data_temp, method = "REML"))
  }, error = function(e) rep(NA_real_, length(x)))
}

smooth_loess <- function(x, year) fitted(loess(x ~ year, span = 0.5))

all_results <- sim_data_all %>%
  group_by(births, sim_id) %>%
  mutate(
    mmr_raw   = observed_mmr,
    mmr_ma3   = smooth_ma(observed_mmr, 3),
    mmr_ma5   = smooth_ma(observed_mmr, 5),
    mmr_exp   = smooth_exp(observed_mmr),
    mmr_hp    = smooth_hp(observed_mmr),
    mmr_gam   = smooth_gam(observed_mmr, year),
    mmr_gamw  = smooth_gam_weighted(observed_mmr, year, obs_se),
    mmr_rw2   = smooth_rw2(observed_mmr, year),
    mmr_loess = smooth_loess(observed_mmr, year)
  ) %>%
  ungroup()

rm(sim_data_all)

################################################################################
# Bayesian model simulations 
################################################################################

brms_formula <- bf(mmr | se(obs_se, sigma = TRUE) ~ s(year, bs = "tp", k = 10))

brms_prior <- c(
  prior_string(paste0("student_t(3, ",
                      round(mmr_level_center, 1), ", ",
                      round(mmr_level_scale, 1), ")"), class = "Intercept"),
  prior(normal(0, 20), class = sds),
  prior_string(paste0("student_t(3, 0, ",
                      round(mmr_within_scale, 1), ")"), class = "sigma")
)

rm(overall_mean_mmr, mean_trend, sd_trend, mean_ar1,
   mmr_level_center, mmr_level_scale, mmr_within_scale)

# Primary B-GAM (thin-plate)
smooth_bayesian_gam <- function(x, year, se) {
  data_temp <- tibble(mmr = x, year = year, obs_se = se)
  tryCatch({
    fit <- brm(
      formula = brms_formula, data = data_temp, family = gaussian(),
      prior = brms_prior, chains = 2, cores = 2,
      iter = 2000, warmup = 1000, refresh = 0, silent = 2,
      control = list(adapt_delta = 0.99, max_treedepth = 12)
    )
    n_divergent <- sum(nuts_params(fit, pars = "divergent__")$Value)
    max_rhat    <- max(rhat(fit), na.rm = TRUE)
    draws <- posterior::summarise_draws(fit)
    fitted_vals <- fitted(fit, probs = c(0.05, 0.95)) %>%
      as_tibble() %>%
      select(mmr_bayes_gam = Estimate, lo90 = Q5, hi90 = Q95)
    fitted_vals$n_divergent  <- n_divergent
    fitted_vals$max_rhat     <- max_rhat
    fitted_vals$ess_bulk_min <- min(draws$ess_bulk, na.rm = TRUE)
    fitted_vals$ess_tail_min <- min(draws$ess_tail, na.rm = TRUE)
    fitted_vals
  }, error = function(e) {
    message("Model failed: ", e$message)
    tibble(mmr_bayes_gam = rep(NA_real_, length(x)), 
           lo90 = rep(NA_real_, length(x)),
           hi90 = rep(NA_real_, length(x)), n_divergent = NA_integer_,
           max_rhat = NA_real_, ess_bulk_min = NA_real_, 
           ess_tail_min = NA_real_)
  })
}

# Bayesian RW2 alternative model 
smooth_bayesian_rw2 <- function(x, year, se) {
  data_temp <- tibble(mmr = x, year = year, obs_se = se)
  k_rw2 <- length(unique(data_temp$year))
  formula_rw2 <- bf(as.formula(paste0(
    "mmr | se(obs_se, sigma = TRUE) ~ s(year, bs = 'ps', m = c(2, 2), k = ",
    k_rw2, ")")))
  tryCatch({
    fit <- brm(
      formula = formula_rw2, data = data_temp, family = gaussian(),
      prior = brms_prior, chains = 2, cores = 2,
      iter = 2000, warmup = 1000, refresh = 0, silent = 2,
      control = list(adapt_delta = 0.995, max_treedepth = 12)
    )
    n_divergent <- sum(nuts_params(fit, pars = "divergent__")$Value)
    max_rhat    <- max(rhat(fit), na.rm = TRUE)
    draws <- posterior::summarise_draws(fit)
    fitted_vals <- fitted(fit, probs = c(0.05, 0.95)) %>%
      as_tibble() %>%
      select(mmr_bayes_rw2 = Estimate, lo90_rw2 = Q5, hi90_rw2 = Q95)
    fitted_vals$n_divergent_rw2  <- n_divergent
    fitted_vals$max_rhat_rw2     <- max_rhat
    fitted_vals$ess_bulk_min_rw2 <- min(draws$ess_bulk, na.rm = TRUE)
    fitted_vals$ess_tail_min_rw2 <- min(draws$ess_tail, na.rm = TRUE)
    fitted_vals
  }, error = function(e) {
    message("RW2 model failed: ", e$message)
    tibble(mmr_bayes_rw2 = rep(NA_real_, length(x)), 
           lo90_rw2 = rep(NA_real_, length(x)),
           hi90_rw2 = rep(NA_real_, length(x)), n_divergent_rw2 = NA_integer_,
           max_rhat_rw2 = NA_real_, 
           ess_bulk_min_rw2 = NA_real_, ess_tail_min_rw2 = NA_real_)
  })
}

################################################################################
# Testing run time for all methods with 1 iteration of each
################################################################################

bench_dat <- all_results %>% filter(births == 800, sim_id == 1)

time_once <- function(label, expr) {
  t0 <- Sys.time()
  force(expr)
  tibble(method = label,
         seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

timings <- bind_rows(
  time_once("3-year MA",     smooth_ma(bench_dat$observed_mmr, 3)),
  time_once("Exp smoothing", smooth_exp(bench_dat$observed_mmr)),
  time_once("HP filter",     smooth_hp(bench_dat$observed_mmr)),
  time_once("LOESS",         smooth_loess(bench_dat$observed_mmr, 
                                          bench_dat$year)),
  time_once("Classical GAM", smooth_gam(bench_dat$observed_mmr, 
                                        bench_dat$year)),
  time_once("RW2",           smooth_rw2(bench_dat$observed_mmr, 
                                        bench_dat$year)),
  time_once("B-GAM",         smooth_bayesian_gam(bench_dat$observed_mmr,
                                                 bench_dat$year, 
                                                 bench_dat$obs_se)),
  time_once("B-GAM (RW2)",   smooth_bayesian_rw2(bench_dat$observed_mmr,
                                                 bench_dat$year, 
                                                 bench_dat$obs_se))
) %>%
  mutate(relative = round(seconds / min(seconds)))

print(timings)

################################################################################
# Run simulations — primary B-GAM (thin-plate)
################################################################################

birth_groups <- sort(unique(all_results$births))

for (b in birth_groups) {
  file_i <- paste0("06-bayes-gam-", b, ".rds")
  if (file.exists(file_i)) { message("Skipping births = ", b); next }
  message("Running B-GAM (thin-plate), births = ", b)
  
  data_subset <- all_results %>% filter(births == b)
  
  bayesian_results <- data_subset %>%
    group_by(births, sim_id) %>%
    nest() %>%
    mutate(bayes_gam = map(data, ~ smooth_bayesian_gam(.x$observed_mmr, 
                                                       .x$year, .x$obs_se))) %>%
    unnest(c(data, bayes_gam))
  
  result_subset <- data_subset %>%
    left_join(
      bayesian_results %>%
        select(births, sim_id, year, mmr_bayes_gam, lo90, hi90,
               n_divergent, max_rhat, ess_bulk_min, ess_tail_min),
      by = c("births", "sim_id", "year")
    )
  
  saveRDS(result_subset, file_i)
  rm(bayesian_results, result_subset)
  gc()
}

################################################################################
# Run simulations — RW2 alternative
################################################################################

for (b in birth_groups) {
  file_i <- paste0("08-bayes-rw2-", b, ".rds")
  if (file.exists(file_i)) { message("Skipping RW2 births = ", b); next }
  message("Running Bayesian RW2, births = ", b)
  
  data_subset <- all_results %>% filter(births == b)
  
  rw2_results <- data_subset %>%
    group_by(births, sim_id) %>%
    nest() %>%
    mutate(bayes_rw2 = map(data, ~ smooth_bayesian_rw2(.x$observed_mmr, 
                                                       .x$year, .x$obs_se))) %>%
    unnest(c(data, bayes_rw2))
  
  result_subset_rw2 <- data_subset %>%
    left_join(
      rw2_results %>%
        select(births, sim_id, year, mmr_bayes_rw2, lo90_rw2, hi90_rw2,
               n_divergent_rw2, max_rhat_rw2, 
               ess_bulk_min_rw2, ess_tail_min_rw2),
      by = c("births", "sim_id", "year")
    )
  
  saveRDS(result_subset_rw2, file_i)
  rm(rw2_results, result_subset_rw2)
  gc()
}

################################################################################
# Combine results
################################################################################

files_gam <- list.files(pattern = "^06-bayes-gam-.*\\.rds$")
bayes_all <- map_dfr(files_gam, readRDS)

files_rw2     <- list.files(pattern = "^08-bayes-rw2-.*\\.rds$")
bayes_rw2_all <- map_dfr(files_rw2, readRDS)

all_results <- all_results %>%
  left_join(
    bayes_all %>%
      select(births, sim_id, year, mmr_bayes_gam, lo90, hi90,
             n_divergent, max_rhat, ess_bulk_min, ess_tail_min),
    by = c("births", "sim_id", "year")
  ) %>%
  left_join(
    bayes_rw2_all %>%
      select(births, sim_id, year, mmr_bayes_rw2, lo90_rw2, hi90_rw2,
             n_divergent_rw2, max_rhat_rw2, ess_bulk_min_rw2, ess_tail_min_rw2),
    by = c("births", "sim_id", "year")
  )

rm(bayes_all, bayes_rw2_all)

################################################################################
# Diagnostic summary tables
################################################################################

make_diag_table <- function(df, ndiv_col, rhat_col, 
                            ess_bulk_col, ess_tail_col) {
  df %>%
    group_by(births, sim_id) %>%
    summarise(
      n_divergent  = first(.data[[ndiv_col]]),
      max_rhat     = first(.data[[rhat_col]]),
      ess_bulk_min = first(.data[[ess_bulk_col]]),
      ess_tail_min = first(.data[[ess_tail_col]]),
      .groups = "drop"
    ) %>%
    group_by(births) %>%
    summarise(
      sims              = n(),
      prop_divergent    = mean(n_divergent > 0, na.rm = TRUE),
      prop_bad_rhat     = mean(max_rhat > 1.01, na.rm = TRUE),
      mean_ess_bulk_min = mean(ess_bulk_min, na.rm = TRUE),
      mean_ess_tail_min = mean(ess_tail_min, na.rm = TRUE),
      min_ess_bulk_min  = min(ess_bulk_min, na.rm = TRUE),
      .groups = "drop"
    )
}

diagnostics_thinplate <- make_diag_table(all_results, "n_divergent", "max_rhat",
                                         "ess_bulk_min", "ess_tail_min")
diagnostics_rw2 <- make_diag_table(all_results, "n_divergent_rw2", 
                                   "max_rhat_rw2", "ess_bulk_min_rw2", 
                                   "ess_tail_min_rw2")

print(diagnostics_thinplate, width = Inf)
print(diagnostics_rw2, width = Inf)

################################################################################
# Exclusion bias diagnostic 
################################################################################

n_per_cell <- all_results %>%
  group_by(births) %>%
  summarise(n_sim = n_distinct(sim_id), .groups = "drop")
if (any(n_per_cell$n_sim < 500)) {
  stop("all_results holds fewer than 500 simulations per scenario (",
       paste(n_per_cell$n_sim, collapse = ", "),
       "). It has already been filtered. Re-run from set.seed(44) in the ",
       "Simulations section to rebuild it. No refitting is required.")
}

sim_flags <- all_results %>%
  group_by(births, sim_id) %>%
  summarise(
    exclude       = any(
      is.na(n_divergent) | n_divergent > 0 |
        is.na(max_rhat) | max_rhat > 1.01 |
        is.na(n_divergent_rw2) | n_divergent_rw2 > 0 |
        is.na(max_rhat_rw2) | max_rhat_rw2 > 1.01
    ),
    mean_true_mmr = mean(true_mmr),
    early_noise   = sd((observed_mmr - true_mmr)[year <= min(year) + 4],
                       na.rm = TRUE),
    .groups = "drop"
  )

exclusion_bias_summary <- sim_flags %>%
  group_by(births, exclude) %>%
  summarise(
    n                = n(),
    mean_true_mmr    = mean(mean_true_mmr, na.rm = TRUE),
    mean_early_noise = mean(early_noise, na.rm = TRUE),
    .groups = "drop"
  )

print(exclusion_bias_summary, n = Inf)

excl_rate <- mean(sim_flags$exclude)
message("Joint exclusion drops ", round(100 * excl_rate, 1),
        "% of simulations.")
if (excl_rate > 0.2) {
  warning("Joint exclusion is dropping ", round(100 * excl_rate, 1),
          "% of simulations. Check diagnostics_rw2 against ",
          "diagnostics_thinplate: if RW2 is the binding constraint, the ",
          "joint rule needs revisiting before these tables are interpreted.")
}

exclusion_bias_tests <- lapply(birth_counts, function(b) {
  sub <- sim_flags %>% filter(births == b)
  n_excl <- sum(sub$exclude)
  if (n_excl < 2) {
    return(tibble(births = b, note = "too few excluded sims for a test", 
                  n_excluded = n_excl))
  }
  tibble(
    births        = b,
    n_excluded    = n_excl,
    p_true_mmr    = tryCatch(wilcox.test(mean_true_mmr ~ exclude, 
                                         data = sub)$p.value,
                             error = function(e) NA_real_),
    p_early_noise = tryCatch(wilcox.test(early_noise ~ exclude, 
                                         data = sub)$p.value,
                             error = function(e) NA_real_)
  )
})
exclusion_bias_tests <- bind_rows(exclusion_bias_tests)
print(exclusion_bias_tests, n = Inf)

################################################################################
# Robustness: recompute the comparison retaining every simulation.
################################################################################

metrics_unfiltered <- all_results %>%
  group_by(births, sim_id) %>%
  summarise(
    across(starts_with("mmr_"),
           list(volatility = ~sd(diff(.x), na.rm = TRUE),
                mape       = ~mean(abs((.x - true_mmr) / true_mmr),
                                   na.rm = TRUE) * 100,
                mae        = ~median(abs(.x - true_mmr), na.rm = TRUE)),
           .names = "{.fn}_{.col}"),
    .groups = "drop"
  ) %>%
  select(-contains("true_mmr")) %>%
  pivot_longer(cols = -c(births, sim_id),
               names_to = c("metric", "method"),
               names_pattern = "(.+)_mmr_(.+)",
               values_to = "value") %>%
  group_by(births, metric, method) %>%
  summarise(mean = mean(value, na.rm = TRUE), .groups = "drop")

print(metrics_unfiltered %>%
        filter(births == 800) %>%
        pivot_wider(names_from = metric, values_from = mean) %>%
        arrange(volatility), n = Inf)

all_results <- all_results %>%
  left_join(sim_flags %>% select(births, sim_id, exclude),
            by = c("births", "sim_id")) %>%
  filter(!exclude)

################################################################################
# Performance metrics
################################################################################

n_sims_by_births <- all_results %>%
  group_by(births) %>%
  summarise(n_sims = n_distinct(sim_id))

print(n_sims_by_births)

calc_volatility <- function(x) sd(diff(x), na.rm = TRUE)
calc_trend <- function(mmr, year) {
  if (all(is.na(mmr))) return(NA)
  coef(lm(mmr ~ year, na.action = na.exclude))[2]
}
calc_max_jump <- function(x) {
  dd <- abs(diff(x))
  if (all(is.na(dd))) return(NA_real_)
  max(dd, na.rm = TRUE)
}

# across(starts_with("mmr_"), ...) picks up mmr_bayes_rw2 and mmr_rw2
metrics <- all_results %>%
  group_by(births, sim_id) %>%
  summarise(
    across(starts_with("mmr_"),
           list(
             volatility  = ~calc_volatility(.x),
             max_jump    = ~calc_max_jump(.x),
             mape        = ~mean(abs((.x - true_mmr) / true_mmr), 
                                 na.rm = TRUE) * 100,
             mae         = ~median(abs(.x - true_mmr), na.rm = TRUE),
             trend_error = ~abs(calc_trend(.x, year) - 
                                  calc_trend(true_mmr, year))
           ),
           .names = "{.fn}_{.col}"),
    .groups = "drop"
  ) %>%
  select(-contains("true_mmr"))

metrics_long <- metrics %>%
  pivot_longer(
    cols = -c(births, sim_id),
    names_to = c("metric", "method"),
    names_pattern = "(.+)_mmr_(.+)",
    values_to = "value"
  )

perf_summary <- metrics_long %>%
  group_by(births, metric, method) %>%
  summarise(mean = mean(value, na.rm = TRUE), sd = sd(value, na.rm = TRUE), 
            .groups = "drop")

################################################################################
# Failure-case characterization 
################################################################################

bgam_case_diagnostics <- metrics %>%
  select(births, sim_id, volatility_mmr_bayes_gam, mape_mmr_bayes_gam) %>%
  left_join(sim_flags %>% select(births, sim_id, mean_true_mmr, early_noise),
            by = c("births", "sim_id"))

worst_bgam_cases <- bgam_case_diagnostics %>%
  group_by(births) %>%
  mutate(
    volatility_pct_rank = percent_rank(volatility_mmr_bayes_gam),
    mape_pct_rank       = percent_rank(mape_mmr_bayes_gam)
  ) %>%
  ungroup() %>%
  filter(volatility_pct_rank >= 0.90 | mape_pct_rank >= 0.90)

failure_case_summary <- worst_bgam_cases %>%
  group_by(births) %>%
  summarise(
    n_worst_cases           = n(),
    mean_true_mmr_worst     = mean(mean_true_mmr, na.rm = TRUE),
    mean_early_noise_worst  = mean(early_noise, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    bgam_case_diagnostics %>%
      group_by(births) %>%
      summarise(mean_true_mmr_all = mean(mean_true_mmr, na.rm = TRUE),
                mean_early_noise_all = mean(early_noise, na.rm = TRUE),
                .groups = "drop"),
    by = "births"
  )

print(failure_case_summary, n = Inf)

rm(metrics, metrics_long)

################################################################################
# Generating summary tables
################################################################################

tables_by_births <- lapply(birth_counts, function(b) {
  perf_summary %>% filter(births == b) %>%
    select(metric, method, mean) %>%
    pivot_wider(names_from = method, values_from = mean) %>%
    arrange(metric)
})
names(tables_by_births) <- paste0("b", birth_counts)

rankings_by_births <- lapply(birth_counts, function(b) {
  perf_summary %>% filter(births == b) %>%
    mutate(mean = signif(mean, 3)) %>%   
    group_by(metric) %>%                
    mutate(rank = rank(mean, na.last = TRUE)) %>%  
    ungroup() %>%
    select(method, metric, rank) %>%
    pivot_wider(names_from = metric, values_from = rank) %>%
    mutate(overall_rank = (2*volatility + max_jump + mape + mae 
                           + trend_error) / 6) %>%
    arrange(overall_rank)
})
names(rankings_by_births) <- paste0("b", birth_counts)

for (b in birth_counts) {
  cat("\n### births =", b, "###\n")
  print(tables_by_births[[paste0("b", b)]])
  print(rankings_by_births[[paste0("b", b)]])
}

write.csv(perf_summary, "simulation_performance_all.csv", row.names = FALSE)

rm(perf_summary, tables_by_births, rankings_by_births)

################################################################################
# Robustness simulation
################################################################################

# Mirrors the revised main prior: median location, between-country sd/sqrt(3)
# scale for the intercept, within-country scale for sigma.
build_prior_from_reference <- function(ref_df) {
  list(
    level_center = median(ref_df$mean_mmr, na.rm = TRUE),
    level_scale  = sd(ref_df$mean_mmr, na.rm = TRUE) / sqrt(3),
    within_scale = mean(ref_df$sd_mmr, na.rm = TRUE)
  )
}

make_brms_prior <- function(prior_stats) {
  c(
    prior_string(paste0("student_t(3, ", 
                        round(prior_stats$level_center, 1), ", ",
                        round(prior_stats$level_scale, 1), ")"), 
                 class = "Intercept"),
    prior(normal(0, 20), class = sds),
    prior_string(paste0("student_t(3, 0, ", 
                        round(prior_stats$within_scale, 1), ")"),
                 class = "sigma")
  )
}

for (target_country in loo_countries) {
  
  message("Leave-one-out target: ", target_country)
  
  true_traj <- d %>%
    filter(country == target_country, year %in% years) %>%
    arrange(year) %>%
    pull(mmr)
  
  stopifnot(length(true_traj) == n_years)
  
  loo_ref_stats <- mmr_country_trends %>%
    filter(country != target_country) %>%
    build_prior_from_reference()
  
  loo_prior <- make_brms_prior(loo_ref_stats)
  
  for (b in birth_counts) {
    
    # Renamed prefix (07-loo-dual- instead of 07-loo-) so any cache files
    # from the earlier thin-plate-only version are not silently reused —
    # they lack the RW2 columns this version produces.
    file_i <- paste0("07-loo-dual-", gsub(" ", "_", target_country), 
                     "-", b, ".rds")
    if (file.exists(file_i)) { message("Skipping ", file_i); next }
    
    sim_data_loo <- crossing(sim_id = 1:500) %>%
      rowwise() %>%
      mutate(data = list(simulate_mmr(true_traj, births = b, 
                                      sim_id = sim_id))) %>%
      ungroup() %>%
      select(data) %>%
      unnest(data)
    
    results_loo <- sim_data_loo %>%
      group_by(sim_id) %>%
      mutate(
        mmr_raw   = observed_mmr,
        mmr_ma3   = smooth_ma(observed_mmr, 3),
        mmr_ma5   = smooth_ma(observed_mmr, 5),
        mmr_exp   = smooth_exp(observed_mmr),
        mmr_hp    = smooth_hp(observed_mmr),
        mmr_gam   = smooth_gam(observed_mmr, year),
        mmr_gamw  = smooth_gam_weighted(observed_mmr, year, obs_se),
        mmr_rw2   = smooth_rw2(observed_mmr, year),
        mmr_loess = smooth_loess(observed_mmr, year)
      ) %>%
      ungroup()
    
    bayes_loo <- results_loo %>%
      group_by(sim_id) %>%
      nest() %>%
      mutate(
        bayes_gam = map(
          data,
          ~ {
            data_temp <- tibble(mmr = .x$observed_mmr, year = .x$year, 
                                obs_se = .x$obs_se)
            tryCatch({
              fit <- brm(
                formula = brms_formula, data = data_temp, family = gaussian(),
                prior = loo_prior, chains = 2, cores = 2,
                iter = 2000, warmup = 1000, refresh = 0, silent = 2,
                control = list(adapt_delta = 0.99, max_treedepth = 12)
              )
              n_divergent <- sum(nuts_params(fit, pars = "divergent__")$Value)
              max_rhat    <- max(rhat(fit), na.rm = TRUE)
              draws <- posterior::summarise_draws(fit)
              fitted(fit, probs = c(0.05, 0.95)) %>%
                as_tibble() %>%
                select(mmr_bayes_gam = Estimate, lo90 = Q5, hi90 = Q95) %>%
                mutate(n_divergent = n_divergent, max_rhat = max_rhat,
                       ess_bulk_min = min(draws$ess_bulk, na.rm = TRUE),
                       ess_tail_min = min(draws$ess_tail, na.rm = TRUE))
            }, error = function(e) {
              message("B-GAM model failed: ", e$message)
              tibble(mmr_bayes_gam = NA_real_, lo90 = NA_real_, hi90 = NA_real_,
                     n_divergent = NA_integer_, max_rhat = NA_real_,
                     ess_bulk_min = NA_real_, ess_tail_min = NA_real_)
            })
          }
        ),
        # Bayesian RW2 alternative
        bayes_rw2 = map(
          data,
          ~ {
            data_temp <- tibble(mmr = .x$observed_mmr, year = .x$year,
                                obs_se = .x$obs_se)
            k_rw2 <- length(unique(data_temp$year))
            formula_rw2 <- bf(as.formula(paste0(
              "mmr | se(obs_se, sigma = TRUE) ~ s(year, bs = 'ps', m = c(2, 2), k = ",
              k_rw2, ")")))
            tryCatch({
              fit <- brm(
                formula = formula_rw2, data = data_temp, family = gaussian(),
                prior = loo_prior, chains = 2, cores = 2,
                iter = 2000, warmup = 1000, refresh = 0, silent = 2,
                control = list(adapt_delta = 0.995, max_treedepth = 12)
              )
              n_divergent_rw2 <- sum(nuts_params(fit, pars = "divergent__")$Value)
              max_rhat_rw2    <- max(rhat(fit), na.rm = TRUE)
              draws <- posterior::summarise_draws(fit)
              fitted(fit, probs = c(0.05, 0.95)) %>%
                as_tibble() %>%
                select(mmr_bayes_rw2 = Estimate, lo90_rw2 = Q5, hi90_rw2 = Q95) %>%
                mutate(n_divergent_rw2 = n_divergent_rw2, max_rhat_rw2 = max_rhat_rw2,
                       ess_bulk_min_rw2 = min(draws$ess_bulk, na.rm = TRUE),
                       ess_tail_min_rw2 = min(draws$ess_tail, na.rm = TRUE))
            }, error = function(e) {
              message("RW2 model failed: ", e$message)
              tibble(mmr_bayes_rw2 = NA_real_, lo90_rw2 = NA_real_, 
                     hi90_rw2 = NA_real_,
                     n_divergent_rw2 = NA_integer_, max_rhat_rw2 = NA_real_,
                     ess_bulk_min_rw2 = NA_real_, ess_tail_min_rw2 = NA_real_)
            })
          }
        )
      ) %>%
      unnest(c(data, bayes_gam, bayes_rw2))
    
    saveRDS(bayes_loo %>% mutate(target_country = target_country, births = b), 
            file_i)
    rm(sim_data_loo, results_loo, bayes_loo); gc()
  }
}

loo_files <- list.files(pattern = "^07-loo-dual-.*\\.rds$")
loo_all_raw <- map_dfr(loo_files, readRDS)

# Joint exclusion rule
loo_flags <- loo_all_raw %>%
  group_by(target_country, births, sim_id) %>%
  summarise(
    exclude = any(
      is.na(n_divergent)     | n_divergent > 0     |
        is.na(max_rhat)        | max_rhat > 1.01     |
        is.na(n_divergent_rw2) | n_divergent_rw2 > 0 |
        is.na(max_rhat_rw2)    | max_rhat_rw2 > 1.01
    ),
    .groups = "drop"
  )

loo_exclusion_summary <- loo_flags %>%
  group_by(target_country, births) %>%
  summarise(n_attempted = n(),
            n_excluded  = sum(exclude),
            pct_excluded = round(100 * mean(exclude), 1),
            .groups = "drop")

print(loo_exclusion_summary, n = Inf)

excl_rate_loo <- mean(loo_flags$exclude)
message("LOO joint exclusion drops ", round(100 * excl_rate_loo, 1),
        "% of simulations.")

loo_all <- loo_all_raw %>%
  left_join(loo_flags, by = c("target_country", "births", "sim_id")) %>%
  filter(!exclude)

# across(starts_with("mmr_")) now also picks up mmr_bayes_rw2 automatically.
loo_metrics <- loo_all %>%
  group_by(target_country, births, sim_id) %>%
  summarise(
    across(starts_with("mmr_"),
           list(
             volatility  = ~calc_volatility(.x),
             max_jump    = ~calc_max_jump(.x),
             mape        = ~mean(abs((.x - true_mmr) / true_mmr), 
                                 na.rm = TRUE) * 100,
             mae         = ~median(abs(.x - true_mmr), na.rm = TRUE),
             trend_error = ~abs(calc_trend(.x, year) - calc_trend(true_mmr, 
                                                                  year))
           ),
           .names = "{.fn}_{.col}"),
    .groups = "drop"
  ) %>%
  select(-contains("true_mmr"))

################################################################################
# Leave-one-out: appendix tables and figures
################################################################################

loo_method_labels <- c(
  raw       = "Raw",
  ma3       = "3-year MA",
  ma5       = "5-year MA",
  exp       = "Exp smoothing",
  hp        = "HP filter",
  gam       = "Classical GAM",
  gamw      = "Weighted GAM",
  rw2       = "RW2",
  loess     = "LOESS",
  bayes_gam = "B-GAM",
  bayes_rw2 = "B-GAM (RW2)"
)

loo_metrics_long <- loo_metrics %>%
  pivot_longer(
    cols          = -c(target_country, births, sim_id),
    names_to      = c("metric", "method"),
    names_pattern = "(.+)_mmr_(.+)",
    values_to     = "value"
  )

loo_perf_summary <- loo_metrics_long %>%
  group_by(target_country, births, metric, method) %>%
  summarise(mean = mean(value, na.rm = TRUE),
            sd   = sd(value, na.rm = TRUE),
            .groups = "drop")

write.csv(loo_perf_summary, "loo_performance_all.csv", row.names = FALSE)

loo_n_sims <- loo_all %>%
  group_by(target_country, births) %>%
  summarise(n_sims = n_distinct(sim_id), .groups = "drop") %>%
  left_join(loo_exclusion_summary %>%
              select(target_country, births, n_attempted, pct_excluded),
            by = c("target_country", "births"))

print(loo_n_sims, n = Inf)

loo_combos <- loo_perf_summary %>% distinct(target_country, births)

loo_tables <- loo_combos %>%
  mutate(tbl = map2(target_country, births, function(cty, b) {
    loo_perf_summary %>%
      filter(target_country == cty, births == b) %>%
      select(metric, method, mean) %>%
      pivot_wider(names_from = method, values_from = mean) %>%
      arrange(metric)
  }))

loo_rankings <- loo_combos %>%
  mutate(rank_tbl = map2(target_country, births, function(tgt, b) {
    loo_perf_summary %>% filter(target_country == tgt, births == b) %>%
      mutate(mean = signif(mean, 3)) %>%
      group_by(metric) %>%
      mutate(rank = rank(mean, na.last = TRUE)) %>%
      ungroup() %>%
      select(method, metric, rank) %>%
      pivot_wider(names_from = metric, values_from = rank) %>%
      mutate(overall_rank = (2*volatility + max_jump + mape + mae + 
                               trend_error) / 6) %>%
      arrange(overall_rank)
  }))

for (i in seq_len(nrow(loo_combos))) {
  cat("\n### ", loo_combos$target_country[i],
      " | births = ", loo_combos$births[i], " ###\n", sep = "")
  print(loo_tables$tbl[[i]])
  print(loo_rankings$rank_tbl[[i]])
}

# ---- Figure 5 data: mean estimated trajectory vs truth, primary scenario --
loo_traj <- loo_all %>%
  filter(births == 800) %>%
  group_by(target_country, year) %>%
  summarise(across(c(true_mmr, starts_with("mmr_")),
                   ~ mean(.x, na.rm = TRUE)),
            .groups = "drop")

rm(simulate_mmr, years, n_years, calc_volatility, calc_trend, calc_max_jump,
   d, complete_country_panels, candidate_trends,
   loo_ref_stats, loo_prior, target_country, loo_files, loo_all,
   loo_all_raw, loo_flags, loo_metrics, loo_metrics_long, loo_combos,
   loo_tables, loo_rankings, loo_exclusion_summary, excl_rate_loo)

################################################################################
# Figure 5: leave-one-out validation, mean recovered trajectory (b = 800)
################################################################################

loo_traj_keep <- c("B-GAM", "B-GAM (RW2)")

loo_traj_long <- loo_traj %>%
  pivot_longer(cols = starts_with("mmr_"),
               names_to = "method", values_to = "value") %>%
  mutate(method = unname(loo_method_labels[sub("^mmr_", "", method)])) %>%
  filter(method %in% loo_traj_keep) %>%
  bind_rows(
    loo_traj %>%
      transmute(target_country, year, method = "Observed", value = true_mmr)
  ) %>%
  mutate(method = factor(method, levels = c("Observed", "B-GAM", "B-GAM (RW2)")))

loo_method_colors <- c(
  "Observed"    = "grey30",
  "B-GAM"       = "#0072B2",
  "B-GAM (RW2)" = "#56B4E9"
)
loo_method_linetypes <- c(
  "Observed"    = "solid",
  "B-GAM"       = "solid",
  "B-GAM (RW2)" = "73"
)
loo_method_linewidths <- c(
  "Observed"    = 0.7,
  "B-GAM"       = 0.8,
  "B-GAM (RW2)" = 0.8
)

fig_loo_traj <- ggplot(loo_traj_long,
                       aes(year, value, color = method, linetype = method,
                           linewidth = method)) +
  geom_line() +
  facet_wrap(~ target_country, scales = "free_y", nrow = 2) +
  scale_color_manual(values = loo_method_colors, name = NULL) +
  scale_linetype_manual(values = loo_method_linetypes, name = NULL) +
  scale_linewidth_manual(values = loo_method_linewidths, guide = "none") +
  guides(color = guide_legend(ncol = 1, override.aes = list(linewidth = 0.7)),
         linetype = guide_legend(ncol = 1, override.aes = list(linewidth = 0.7))) +
  labs(x = "Year", y = "MMR (per 100,000 births)") +
  theme_minimal(base_size = 8) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "inside",
        legend.position.inside = c(0.84, 0.24),
        legend.justification = c(0.5, 0.5),
        legend.background = element_blank(),
        legend.key.width = unit(0.9, "lines"))

print(fig_loo_traj)
ggsave("fig5.pdf", fig_loo_traj, width = 4.9, height = 4.0, units = "in", dpi = 300)

rm(loo_traj, loo_traj_keep, loo_traj_long, loo_method_colors,
   loo_method_linetypes, loo_method_linewidths, fig_loo_traj)

################################################################################
# Application to Greenland
################################################################################

d_gl <- read.csv("greenland-births-deaths.csv") %>%
  mutate(mmr = (deaths / births) * 100000) %>%
  mutate(
    pooled_rate = 100000 * (sum(deaths) + 3/8) / sum(births),
    obs_se      = sqrt(100000 * pooled_rate / births)   # varies with births_t
  )

gam_gl <- gam(mmr ~ s(year, bs = "tp", k = 10), data = d_gl, method = "REML")
k.check(gam_gl)

# Apply classical smoothing methods (includes RW2 classical smoother)
d_gl_smoothed <- d_gl %>%
  mutate(
    mmr_raw   = mmr,
    mmr_ma3   = smooth_ma(mmr, 3),
    mmr_ma5   = smooth_ma(mmr, 5),
    mmr_exp   = smooth_exp(mmr),
    mmr_hp    = smooth_hp(mmr),
    mmr_gam   = smooth_gam(mmr, year),
    mmr_gamw  = smooth_gam_weighted(mmr, year, obs_se),
    mmr_rw2   = smooth_rw2(mmr, year),
    mmr_loess = smooth_loess(mmr, year)
  )

rm(smooth_ma, smooth_exp, smooth_hp, smooth_gam, smooth_gam_weighted,
   smooth_rw2, smooth_loess)

# Fit primary B-GAM (thin-plate)
fit_gl <- brm(
  formula = brms_formula, data = d_gl, family = gaussian(), prior = brms_prior,
  chains = 4, cores = 4, iter = 2000, warmup = 1000, refresh = 0, silent = 2,
  seed = 44, control = list(adapt_delta = 0.99, max_treedepth = 12)
)
summary(fit_gl)

fig4 <- plot(fit_gl, combo = c("dens_overlay", "trace"), theme = theme_minimal())
ggsave("fig4.pdf", plot = gridExtra::arrangeGrob(grobs = fig4),
       width = 4.9, height = 5.7, units = "in", dpi = 300)

gl_fitted <- fitted(fit_gl, probs = c(0.1, 0.9)) %>%
  as_tibble() %>%
  bind_cols(d_gl %>% select(year)) %>%
  rename(mmr_bayes_gam = Estimate, lo = Q10, hi = Q90)

################################################################################
# COVID-19 period check 
################################################################################

covid_years <- 2020:2022

covid_check <- mmr_high_income %>%
  filter(year %in% covid_years) %>%
  rename(reference_mean_mmr = mean_mmr) %>%
  left_join(gl_fitted %>% select(year, mmr_bayes_gam), by = "year") %>%
  rename(greenland_bgam_mmr = mmr_bayes_gam)

print(covid_check)

rm(mmr_high_income)

# Fit Bayesian RW2 alternative for Greenland 
k_rw2_gl <- length(unique(d_gl$year))
formula_rw2_gl <- bf(as.formula(paste0(
  "mmr | se(obs_se, sigma = TRUE) ~ s(year, bs = 'ps', m = c(2, 2), k = ",
  k_rw2_gl, ")")))
fit_gl_rw2 <- brm(
  formula = formula_rw2_gl, data = d_gl, family = gaussian(), 
  prior = brms_prior, chains = 4, cores = 4, iter = 2000, warmup = 1000, 
  refresh = 0, silent = 2, seed = 44,
  control = list(adapt_delta = 0.995, max_treedepth = 12)
)
summary(fit_gl_rw2)

gl_fitted_rw2 <- fitted(fit_gl_rw2, probs = c(0.1, 0.9)) %>%
  as_tibble() %>%
  bind_cols(d_gl %>% select(year)) %>%
  rename(mmr_bayes_rw2 = Estimate, lo_rw2 = Q10, hi_rw2 = Q90)

################################################################################
# Declining-only-prior sensitivity check 
################################################################################

declining_ref_stats <- mmr_country_trends %>%
  filter(trend_type == "Declining") %>%
  build_prior_from_reference()

declining_prior <- make_brms_prior(declining_ref_stats)

fit_gl_declining_prior <- brm(
  formula = brms_formula, data = d_gl, family = gaussian(), 
  prior = declining_prior, chains = 4, cores = 4, iter = 2000, warmup = 1000,
  refresh = 0, silent = 2, seed = 44,
  control = list(adapt_delta = 0.99, max_treedepth = 12)
)
summary(fit_gl_declining_prior)

gl_fitted_declining_prior <- fitted(fit_gl_declining_prior, 
                                    probs = c(0.1, 0.9)) %>%
  as_tibble() %>%
  bind_cols(d_gl %>% select(year)) %>%
  rename(mmr_bayes_gam_declining_prior = Estimate,
         lo_declining_prior = Q10, hi_declining_prior = Q90)

print(declining_ref_stats)
print(gl_fitted_declining_prior, n = 50)

################################################################################
# Reference-class sensitivity: refit Greenland under three reference classes.
################################################################################

ref_class_defs <- list(
  `Full (31)` = mmr_country_trends$country,
  `Nordic (5)` = c("Denmark", "Finland", "Iceland", "Norway", "Sweden"),
  `Non-Gulf, non-island` = setdiff(
    mmr_country_trends$country,
    c("Qatar", "Kuwait", "United Arab Emirates", "Bahrain",
      "Bahamas", "Brunei Darussalam", "Singapore")
  )
)

ref_class_fits <- imap_dfr(ref_class_defs, function(cty_set, label) {
  
  ref_sub <- mmr_country_trends %>% filter(country %in% cty_set)
  stopifnot(nrow(ref_sub) > 1)   # sd() needs at least two countries
  
  stats_i <- build_prior_from_reference(ref_sub)
  prior_i <- make_brms_prior(stats_i)
  
  fit_i <- brm(
    formula = brms_formula, data = d_gl, family = gaussian(), prior = prior_i,
    chains = 4, cores = 4, iter = 2000, warmup = 1000, refresh = 0, silent = 2,
    seed = 44, control = list(adapt_delta = 0.99, max_treedepth = 12)
  )
  
  fitted_i <- fitted(fit_i, probs = c(0.1, 0.9)) %>%
    as_tibble() %>%
    bind_cols(d_gl %>% select(year))
  
  tibble(
    ref_class    = label,
    n_countries  = nrow(ref_sub),
    level_center = stats_i$level_center,
    level_scale  = stats_i$level_scale,
    within_scale = stats_i$within_scale,
    max_rhat     = max(rhat(fit_i), na.rm = TRUE),
    n_divergent  = sum(nuts_params(fit_i, pars = "divergent__")$Value),
    mmr_1983     = fitted_i$Estimate[fitted_i$year == 1983],
    mmr_2003     = fitted_i$Estimate[fitted_i$year == 2003],
    mmr_2023     = fitted_i$Estimate[fitted_i$year == 2023],
    ci_width_2023 = fitted_i$Q90[fitted_i$year == 2023] -
      fitted_i$Q10[fitted_i$year == 2023],
    fitted       = list(fitted_i %>% mutate(ref_class = label))
  )
})

declining_countries <- mmr_country_trends %>% filter(trend_type == "Declining")
fitted_declining_i <- fitted(fit_gl_declining_prior, probs = c(0.1, 0.9)) %>%
  as_tibble() %>%
  bind_cols(d_gl %>% select(year))

declining_row <- tibble(
  ref_class     = "Declining (23)",
  n_countries   = nrow(declining_countries),
  level_center  = declining_ref_stats$level_center,
  level_scale   = declining_ref_stats$level_scale,
  within_scale  = declining_ref_stats$within_scale,
  max_rhat      = max(rhat(fit_gl_declining_prior), na.rm = TRUE),
  n_divergent   = sum(nuts_params(fit_gl_declining_prior, pars = "divergent__")$Value),
  mmr_1983      = fitted_declining_i$Estimate[fitted_declining_i$year == 1983],
  mmr_2003      = fitted_declining_i$Estimate[fitted_declining_i$year == 2003],
  mmr_2023      = fitted_declining_i$Estimate[fitted_declining_i$year == 2023],
  ci_width_2023 = fitted_declining_i$Q90[fitted_declining_i$year == 2023] -
    fitted_declining_i$Q10[fitted_declining_i$year == 2023],
  fitted        = list(fitted_declining_i %>% mutate(ref_class = "Declining (23)"))
)

ref_class_fits <- bind_rows(ref_class_fits, declining_row)

print(ref_class_fits %>% select(-fitted), width = Inf)

ref_class_fits$fitted[[which(ref_class_fits$ref_class == "Nordic (5)")]] %>%
  arrange(Estimate) %>% slice(1)

################################################################################
# Figure 6: reference-class sensitivity for Greenland
################################################################################

refclass_colors <- c("Full (31)" = "#0072B2", "Nordic (5)" = "#D55E00",
                     "Non-Gulf, non-island" = "#009E73", 
                     "Declining (23)" = "#E69F00")
refclass_linetypes <- c("Full (31)" = "solid", "Nordic (5)" = "dashed",
                        "Non-Gulf, non-island" = "42", 
                        "Declining (23)" = "dotted")

fig_ref_class <- ref_class_fits %>%
  select(fitted) %>%
  unnest(fitted) %>%
  ggplot(aes(year, Estimate, colour = ref_class, linetype = ref_class,
             fill = ref_class)) +
  geom_ribbon(aes(ymin = Q10, ymax = Q90), alpha = 0.12, colour = NA) +
  geom_line(linewidth = 0.6) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey70") +
  scale_colour_manual(values = refclass_colors, name = NULL) +
  scale_linetype_manual(values = refclass_linetypes, name = NULL) +
  scale_fill_manual(values = refclass_colors, guide = "none") +
  guides(colour   = guide_legend(nrow = 1, 
                                 override.aes = list(linewidth = 0.6)),
         linetype = guide_legend(nrow = 1, 
                                 override.aes = list(linewidth = 0.6))) +
  labs(x = "Year", y = "MMR (per 100,000 births)") +
  theme_minimal(base_size = 8) +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank())

print(fig_ref_class)
ggsave("fig6.pdf", fig_ref_class, width = 4.9, height = 4.2, 
       units = "in", dpi = 300)

rm(mmr_country_trends, build_prior_from_reference, make_brms_prior,
   declining_ref_stats, declining_prior, ref_class_defs)

################################################################################
# Diagnostics for all three Greenland Bayesian fits
################################################################################

gl_diagnostics     <- as.data.frame(rhat(fit_gl)) %>%
  summarise(max_rhat = max(.), min_ess = min(neff_ratio(fit_gl)))
gl_diagnostics_rw2 <- as.data.frame(rhat(fit_gl_rw2)) %>%
  summarise(max_rhat = max(.), min_ess = min(neff_ratio(fit_gl_rw2)))

print(gl_diagnostics)
print(gl_diagnostics_rw2)

################################################################################
# Combine all methods for plotting/table (primary + RW2)
################################################################################

d_gl_all <- d_gl_smoothed %>%
  left_join(gl_fitted, by = "year") %>%
  left_join(gl_fitted_rw2, by = "year") %>%
  pivot_longer(
    cols      = starts_with("mmr_"),
    names_to  = "method",
    values_to = "value"
  ) %>%
  mutate(
    method = recode(method,
                    mmr_raw       = "Observed",
                    mmr_ma3       = "MA-3",
                    mmr_ma5       = "MA-5",
                    mmr_exp       = "Exp smoothing",
                    mmr_hp        = "HP filter",
                    mmr_gam       = "GAM",
                    mmr_gamw      = "GAM (weighted)",
                    mmr_rw2       = "RW2",
                    mmr_loess     = "LOESS",
                    mmr_bayes_gam = "B-GAM",
                    mmr_bayes_rw2 = "B-GAM (RW2)"),
    method = factor(method, levels = c("Observed", "MA-3", "MA-5",
                                       "Exp smoothing", "HP filter", "GAM",
                                       "GAM (weighted)", "RW2", "LOESS",
                                       "B-GAM", "B-GAM (RW2)"))
  )

method_colors <- c(
  "Observed"       = "grey70",
  "MA-3"           = "grey50",
  "MA-5"           = "grey40",
  "Exp smoothing"  = "grey30",
  "HP filter"      = "grey20",
  "GAM"            = "#D55E00",  # vermillion
  "GAM (weighted)" = "#E69F00",  # orange
  "RW2"            = "#009E73",  # bluish green
  "LOESS"          = "#CC79A7",  # reddish purple
  "B-GAM"          = "#0072B2",  # blue
  "B-GAM (RW2)"    = "#56B4E9"   # sky blue
)
method_linetypes <- c(
  "Observed"       = "dotted",
  "MA-3"           = "dashed",
  "MA-5"           = "longdash",
  "Exp smoothing"  = "dotdash",
  "HP filter"      = "twodash",
  "GAM"            = "dashed",
  "GAM (weighted)" = "longdash",
  "RW2"            = "dotdash",
  "LOESS"          = "twodash",
  "B-GAM"          = "solid",
  "B-GAM (RW2)"    = "solid"
)
method_linewidths <- c(
  "Observed"       = 0.3,
  "MA-3"           = 0.35,
  "MA-5"           = 0.35,
  "Exp smoothing"  = 0.35,
  "HP filter"      = 0.35,
  "GAM"            = 0.4,
  "GAM (weighted)" = 0.4,
  "RW2"            = 0.4,
  "LOESS"          = 0.4,
  "B-GAM"          = 0.8,
  "B-GAM (RW2)"    = 0.8
)

fig_gl <- ggplot() +
  geom_ribbon(data = gl_fitted, aes(x = year, ymin = lo, ymax = hi),
              fill = "#0072B2", alpha = 0.10) +
  geom_ribbon(data = gl_fitted_rw2, aes(x = year, ymin = lo_rw2, ymax = hi_rw2),
              fill = "#56B4E9", alpha = 0.10) +
  geom_line(data = d_gl_all,
            aes(x = year, y = value, color = method, linewidth = method,
                linetype = method)) +
  geom_point(data = d_gl_all %>% filter(method == "Observed"),
             aes(x = year, y = value), color = "grey70", size = 0.6) +
  scale_color_manual(values = method_colors, name = NULL) +
  scale_linewidth_manual(values = method_linewidths, guide = "none") +
  scale_linetype_manual(values = method_linetypes, name = NULL) +
  guides(color    = guide_legend(ncol = 2, 
                                 override.aes = list(linewidth = 0.7)),
         linetype = guide_legend(ncol = 2, 
                                 override.aes = list(linewidth = 0.7))) +
  labs(x = "Year", y = "MMR (per 100,000 births)") +
  theme_minimal(base_size = 8) +
  theme(
    legend.position         = "inside",
    legend.position.inside  = c(0.02, 0.98),   # top-left corner of the panel
    legend.justification    = c(0, 1),
    legend.background       = element_blank(),
    legend.text             = element_text(size = 6.5),
    legend.key.width        = unit(0.9, "lines"),
    legend.key.spacing.y    = unit(1, "pt"),
    panel.grid.minor        = element_blank()
  )

print(fig_gl)
ggsave("fig2.pdf", fig_gl, width = 4.9, height = 4.6, units = "in", dpi = 300)

# Viewing as table
gl_full_table <- d_gl_all %>%
  select(method, year, value) %>%
  mutate(value = round(as.numeric(value), 1)) %>%
  pivot_wider(names_from = method, values_from = value) %>%
  arrange(year)

print(gl_full_table, n = 50)

sessionInfo()
cmdstanr::cmdstan_version()

################################################################################
# End
################################################################################