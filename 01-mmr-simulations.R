################################################################################
# Project: Methods comparison for small-population MMR estimates
# Author: Anonymized for peer-review
# Last update: 27.03.26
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
library(cmdstanr)
options(brms.backend = "cmdstanr")

# Setting working drive
setwd("C:/Users/beadl/Documents/Github/gii-greenland")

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
  "Andorra","Antigua and Barbuda","Australia","Austria","Bahamas",
  "Bahrain","Barbados","Belgium","Brunei Darussalam","Canada",
  "Chile","Croatia","Cyprus","Czechia","Denmark","Estonia",
  "Finland","France","Germany","Greece","Hungary","Iceland",
  "Ireland","Israel","Italy","Japan","Republic of Korea","Kuwait",
  "Latvia","Lithuania","Luxembourg","Malta","Monaco",
  "Netherlands (Kingdom of the)","New Zealand","Norway","Oman",
  "Poland","Portugal","Puerto Rico","Qatar","Romania",
  "San Marino","Saudi Arabia","Seychelles","Singapore",
  "Slovakia","Slovenia","Spain","Sweden","Switzerland",
  "Trinidad and Tobago","United Arab Emirates",
  "United Kingdom of Great Britain and Northern Ireland",
  "United States of America","Uruguay",
  "Bulgaria","Costa Rica","Panama","Guyana","Palau","Nauru"
)

# Creating high-income panel mean
mmr_high_income <- d %>%
  filter(country %in% countries) %>%
  group_by(year) %>%
  summarise(mean_mmr = mean(mmr, na.rm = TRUE), .groups = "drop")

# Creating list of country-level trends over time with 3 categories
mmr_country_trends <- d %>%
  filter(country %in% countries, !is.na(mmr)) %>%
  arrange(country, year) %>%
  group_by(country) %>%
  filter(n() >= 20) %>%
  summarise(
    n_years     = n(),
    start_mmr   = first(mmr),
    end_mmr     = last(mmr),
    mean_mmr    = mean(mmr),
    sd_mmr      = sd(mmr),
    trend_coef  = coef(lm(mmr ~ year))[2],
    trend_pval  = summary(lm(mmr ~ year))$coefficients[2, 4],
    volatility  = sd(diff(mmr)),
    max_jump    = max(abs(diff(mmr))),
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
    ),
    has_shocks    = max_jump > (2 * volatility),
    high_autocorr = ar1_coef > 0.6
  )

# Generating summary results
trend_summary <- mmr_country_trends %>%
  summarise(
    total_countries = n(),
    declining       = sum(trend_type == "Declining"),
    increasing      = sum(trend_type == "Increasing"),
    flat            = sum(trend_type == "Flat"),
    with_shocks     = sum(has_shocks, na.rm = TRUE),
    high_autocorr   = sum(high_autocorr, na.rm = TRUE),
    across(c(declining, increasing, flat, with_shocks, high_autocorr),
           ~ round(100 * . / total_countries, 1),
           .names = "{.col}_pct")
  )

# Creating objects for brms prior inputs
overall_mean_mmr <- mean(mmr_country_trends$mean_mmr, na.rm = TRUE)
sd_mmr           <- mean(mmr_country_trends$sd_mmr, na.rm = TRUE)  
mean_trend       <- mean(mmr_country_trends$trend_coef, na.rm = TRUE)
sd_trend         <- sd(mmr_country_trends$trend_coef, na.rm = TRUE)
mean_ar1         <- mean(mmr_country_trends$ar1_coef, na.rm = TRUE)

# Printing summaries
print(trend_summary)
print(
  mmr_country_trends %>%
    select(country, trend_type, has_shocks, high_autocorr, trend_coef) %>%
    arrange(trend_type, desc(abs(trend_coef))),
  n = 62
)
print(list(
  overall_mean_mmr = overall_mean_mmr,
  sd_mmr = sd_mmr,
  mean_trend = mean_trend,
  sd_trend = sd_trend,
  mean_ar1 = mean_ar1
))

# Creating Figure 1 for paper (country trends over time)
all_ts <- d %>%
  filter(country %in% countries, !is.na(mmr)) %>%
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

fig_country_trends <- ggplot(
  all_ts,
  aes(year, mmr, group = country, color = trend_type,
      linewidth = trend_type, alpha = trend_type)
) +
  geom_line(lineend = "round") +
  scale_color_manual(
    values = c(
      "Declining" = "#2166ac",
      "Flat" = "#f4a582",
      "Increasing" = "#b2182b",
      "Mean" = "black"
    ),
    name = NULL
  ) +
  scale_linewidth_manual(values = c(0.35, 0.35, 0.35, 1.4), guide = "none") +
  scale_alpha_manual(values = c(0.35, 0.35, 0.35, 1), guide = "none") +
  guides(color = guide_legend(override.aes = list(linewidth = 1.1, 
                                                  alpha = 1))) +
  labs(
    title    = "Maternal mortality trends, high-income countries (1985–2023)",
    subtitle = "Individual country trajectories; bold line = mean",
    x = "Year", y = "MMR (per 100,000 births)"
  ) +
  theme_minimal()

print(fig_country_trends)
ggsave("fig1.pdf", fig_country_trends, width = 8, height = 5.5, units = "in")

# Cleaning environment before next section
rm(d, countries, trend_summary, mmr_country_trends, all_ts, fig_country_trends)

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

simulate_mmr <- function(true_mmr, births, sim_id) {
  lambda       <- (true_mmr / 100000) * births
  deaths       <- rpois(n_years, lambda = lambda)
  observed_mmr <- (deaths / births) * 100000
  obs_se       <- 100000 * sqrt(true_mmr / (100000 * births))
  tibble(
    sim_id       = sim_id,
    year         = years,
    true_mmr     = true_mmr,
    observed_mmr = observed_mmr,
    obs_se       = obs_se,
    deaths       = deaths
  )
}

sim_data_all <- crossing(
  births = birth_counts,
  sim_id = 1:500
) %>%
  rowwise() %>%
  mutate(data = list(simulate_mmr(true_mmr_realistic,
                                  births = births,
                                  sim_id = sim_id))) %>%
  ungroup() %>%
  select(births, data) %>%
  unnest(data)

# Checking for appropriate number of splines (k=.)
ref_data <- tibble(
  mmr  = mmr_high_income$mean_mmr,
  year = 1985:2023
)

gam_ref3 <- gam(mmr ~ s(year, bs = "tp", k = 10),
                data = ref_data, method = "REML")

k.check(gam_ref3)

# Visual check
pdf("fig3.pdf", width = 7, height = 6)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
gam.check(gam_ref3)
dev.off()

rm(mmr_high_income, high_income_mmr, true_mmr_realistic,
   simulate_mmr, years, n_years)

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
    mmr_loess = smooth_loess(observed_mmr, year)
  ) %>%
  ungroup()

rm(sim_data_all)

################################################################################
# Bayesian GAM simulations (cmdstanr version)
################################################################################

brms_formula <- bf(mmr | se(obs_se, sigma = TRUE) ~ s(year, bs = "tp", k = 10))

brms_prior <- c(
  prior_string(paste0("student_t(3, ",
                      round(overall_mean_mmr, 1), ", ",
                      round(sd_mmr, 1), ")"), class = "Intercept"),
  prior(normal(0, 20), class = sds),
  prior_string(paste0("student_t(3, 0, ",
                      round(sd_mmr, 1), ")"), class = "sigma")
)

# model function
smooth_bayesian_gam <- function(x, year, se) {
  data_temp <- tibble(mmr = x, year = year, obs_se = se)
  
  tryCatch({
    fit <- brm(
      formula = brms_formula,
      data    = data_temp,
      family  = gaussian(),
      prior   = brms_prior,
      chains  = 2, cores = 2,
      iter = 2000, warmup = 1000,
      refresh = 0, silent = 2,
      control = list(adapt_delta = 0.95)
    )
    
    n_divergent <- sum(nuts_params(fit, pars = "divergent__")$Value)
    max_rhat    <- max(rhat(fit), na.rm = TRUE)
    
    draws <- posterior::summarise_draws(fit)
    ess_bulk_min <- min(draws$ess_bulk, na.rm = TRUE)
    ess_tail_min <- min(draws$ess_tail, na.rm = TRUE)
    
    fitted_vals <- fitted(fit, probs = c(0.05, 0.95)) %>%
      as_tibble() %>%
      select(mmr_bayes_gam = Estimate, lo90 = Q5, hi90 = Q95)
    
    fitted_vals$n_divergent  <- n_divergent
    fitted_vals$max_rhat     <- max_rhat
    fitted_vals$ess_bulk_min <- ess_bulk_min
    fitted_vals$ess_tail_min <- ess_tail_min
    
    fitted_vals
    
  }, error = function(e) {
    message("Model failed: ", e$message)
    tibble(
      mmr_bayes_gam = rep(NA_real_, length(x)),
      lo90 = rep(NA_real_, length(x)),
      hi90 = rep(NA_real_, length(x)),
      n_divergent = NA_integer_,
      max_rhat = NA_real_,
      ess_bulk_min = NA_real_,
      ess_tail_min = NA_real_
    )
  })
}

################################################################################
# Run simulations
################################################################################

birth_groups <- sort(unique(all_results$births))

for (b in birth_groups) {
  
  file_i <- paste0("06-bayes-gam-", b, ".rds")
  
  if (file.exists(file_i)) {
    message("Skipping births = ", b)
    next
  }
  
  message("Running births = ", b)
  
  data_subset <- all_results %>%
    filter(births == b)
  
  bayesian_results <- data_subset %>%
    group_by(births, sim_id) %>%
    nest() %>%
    mutate(
      bayes_gam = map(
        data,
        ~ smooth_bayesian_gam(
          .x$observed_mmr,
          .x$year,
          .x$obs_se
        )
      )
    ) %>%
    unnest(c(data, bayes_gam))
  
  result_subset <- data_subset %>%
    left_join(
      bayesian_results %>%
        select(births, sim_id, year,
               mmr_bayes_gam, lo90, hi90,
               n_divergent, max_rhat,
               ess_bulk_min, ess_tail_min),
      by = c("births", "sim_id", "year")
    )
  
  saveRDS(result_subset, file_i)
  
  rm(bayesian_results, result_subset)
  gc()
}

################################################################################
# Combine results
################################################################################

files <- list.files(pattern = "^06-bayes-gam-.*\\.rds$")

bayes_all <- map_dfr(files, readRDS)

all_results <- all_results %>%
  left_join(
    bayes_all %>%
      select(births, sim_id, year,
             mmr_bayes_gam, lo90, hi90,
             n_divergent, max_rhat,
             ess_bulk_min, ess_tail_min),
    by = c("births", "sim_id", "year")
  )

################################################################################
# Diagnostic summary table (NEW)
################################################################################

diagnostics_by_births <- all_results %>%
  group_by(births, sim_id) %>%
  summarise(
    n_divergent   = first(n_divergent),
    max_rhat      = first(max_rhat),
    ess_bulk_min  = first(ess_bulk_min),
    ess_tail_min  = first(ess_tail_min),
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

print(diagnostics_by_births, width = Inf)

rm(overall_mean_mmr, sd_mmr, mean_trend, sd_trend, mean_ar1)

################################################################################
# Performance metrics
################################################################################

# Filter out bad simulations
all_results <- all_results %>%
  group_by(births, sim_id) %>%
  mutate(exclude = any(n_divergent > 0 | max_rhat > 1.01, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(!exclude)

# Save simulation counts separately
n_sims_by_births <- all_results %>%
  group_by(births) %>%
  summarise(n_sims = n_distinct(sim_id))

print(n_sims_by_births)

calc_volatility <- function(x) sd(diff(x), na.rm = TRUE)
calc_trend <- function(mmr, year) {
  if(all(is.na(mmr))) return(NA)
  coef(lm(mmr ~ year, na.action = na.exclude))[2]
}
calc_max_jump <- function(x) {
  d <- abs(diff(x))
  if (all(is.na(d))) return(NA_real_)
  max(d, na.rm = TRUE)
}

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
             trend_error = ~abs(calc_trend(.x, year) - calc_trend(true_mmr, 
                                                                  year))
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
  summarise(
    mean = mean(value, na.rm = TRUE),
    sd   = sd(value, na.rm = TRUE),
    .groups = "drop"
  )

coverage <- all_results %>%
  group_by(births, sim_id) %>%
  summarise(
    coverage_90 = mean(true_mmr >= lo90 & true_mmr <= hi90, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(births) %>%
  summarise(
    mean_coverage_90 = mean(coverage_90),
    .groups = "drop"
  )

rm(all_results, metrics, metrics_long,
   calc_volatility, calc_trend, calc_max_jump)

################################################################################
# Generating summary tables
################################################################################

tables_by_births <- lapply(birth_counts, function(b) {
  perf_summary %>%
    filter(births == b) %>%
    select(metric, method, mean) %>%
    pivot_wider(names_from = method, values_from = mean) %>%
    arrange(metric)
})
names(tables_by_births) <- paste0("b", birth_counts)

rankings_by_births <- lapply(birth_counts, function(b) {
  perf_summary %>%
    filter(births == b) %>%
    group_by(metric) %>%
    mutate(rank = rank(mean, na.last = TRUE)) %>%
    ungroup() %>%
    select(method, metric, rank) %>%
    pivot_wider(names_from = metric, values_from = rank) %>%
    mutate(overall_rank = (2*volatility + max_jump + mape + mae + trend_error) / 6) %>%
    arrange(overall_rank)
})
names(rankings_by_births) <- paste0("b", birth_counts)

winners_by_births <- lapply(birth_counts, function(b) {
  perf_summary %>%
    filter(births == b) %>%
    group_by(metric) %>%
    mutate(best = mean == min(mean, na.rm = TRUE)) %>%
    ungroup() %>%
    filter(best) %>%
    count(method, metric, name = "wins") %>%
    pivot_wider(names_from = metric, values_from = wins, values_fill = 0) %>%
    mutate(total = rowSums(across(where(is.numeric)))) %>%
    arrange(desc(total))
})
names(winners_by_births) <- paste0("b", birth_counts)

for (b in birth_counts) {
  cat("\n### births =", b, "###\n")
  print(tables_by_births[[paste0("b", b)]])
  print(rankings_by_births[[paste0("b", b)]])
  print(winners_by_births[[paste0("b", b)]])
}

rm(perf_summary, tables_by_births, rankings_by_births, winners_by_births)

################################################################################
# Application to Greenland
################################################################################

d_gl <- read.csv("greenland-births-deaths.csv") %>%
  mutate(
    mmr    = (deaths / births) * 100000,
    obs_se = 100000 * sqrt(deaths + 3/8) / births
  )

gam_gl <- gam(mmr ~ s(year, bs = "tp", k = 10),
              data = d_gl, method = "REML")

k.check(gam_gl)

# Apply classical smoothing methods
d_gl_smoothed <- d_gl %>%
  mutate(
    mmr_raw   = mmr,
    mmr_ma3   = smooth_ma(mmr, 3),
    mmr_ma5   = smooth_ma(mmr, 5),
    mmr_exp   = smooth_exp(mmr),
    mmr_hp    = smooth_hp(mmr),
    mmr_gam   = smooth_gam(mmr, year),
    mmr_loess = smooth_loess(mmr, year)
  )

rm(smooth_ma, smooth_exp, smooth_hp, smooth_gam, smooth_loess)

# Fit Bayesian GAM
fit_gl <- brm(
  formula = brms_formula,
  data    = d_gl,
  family  = gaussian(),
  prior   = brms_prior,
  chains  = 4, cores   = 4,
  iter = 2000, warmup = 1000,
  refresh = 0, silent = 2,
  control = list(adapt_delta = 0.95)
)

summary(fit_gl)
fig4 <- plot(fit_gl,
             combo = c("dens_overlay", "trace"),
             theme = theme_minimal())
ggsave("fig4.pdf", plot = gridExtra::arrangeGrob(grobs = fig4), 
       width = 8, height = 6)

gl_fitted <- fitted(fit_gl, probs = c(0.1, 0.9)) %>%
  as_tibble() %>%
  bind_cols(d_gl %>% select(year)) %>%
  rename(mmr_bayes_gam = Estimate, lo = Q10, hi = Q90)

# Combine all methods
d_gl_all <- d_gl_smoothed %>%
  left_join(gl_fitted, by = "year") %>%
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
                    mmr_loess     = "LOESS",
                    mmr_bayes_gam = "B-GAM"),
    method = factor(method, levels = c("Observed", "MA-3", "MA-5",
                                       "Exp smoothing", "HP filter",
                                       "GAM", "LOESS", "B-GAM"))
  )

gl_diagnostics <- as.data.frame(rhat(fit_gl)) %>%
  summarise(max_rhat = max(.), min_ess = min(neff_ratio(fit_gl)))

gl_pp <- pp_check(fit_gl, ndraws = 50)
ggsave("fig_ppcheck.pdf", gl_pp, width = 6, height = 4)

rm(d_gl, d_gl_smoothed)

method_colors <- c(
  "Observed"      = "gray50", "MA-3"          = "tan",
  "MA-5"          = "orange", "Exp smoothing" = "coral",
  "HP filter"     = "purple", "GAM"           = "green4",
  "LOESS"         = "firebrick", "B-GAM"       = "darkblue"
)
method_widths <- c(
  "Observed" = 0.4, "MA-3" = 0.6, "MA-5" = 0.6, "Exp smoothing" = 0.6,
  "HP filter" = 0.6, "GAM" = 0.6, "LOESS" = 0.6, "B-GAM" = 1.2
)
method_linetypes <- c(
  "Observed" = "solid", "MA-3" = "dashed", "MA-5" = "dashed",
  "Exp smoothing" = "dashed", "HP filter" = "dashed", "GAM" = "dashed",
  "LOESS" = "dashed", "B-GAM" = "solid"
)

fig_gl <- ggplot() +
  geom_ribbon(
    data = gl_fitted,
    aes(x = year, ymin = lo, ymax = hi),
    fill = "darkblue", alpha = 0.12
  ) +
  geom_line(
    data = d_gl_all,
    aes(x = year, y = value, color = method,
        linewidth = method, linetype = method)
  ) +
  geom_point(
    data = d_gl_all %>% filter(method == "Observed"),
    aes(x = year, y = value),
    color = "gray50", size = 1
  ) +
  scale_color_manual(values = method_colors, name = NULL) +
  scale_linewidth_manual(values = method_widths, name = NULL) +
  scale_linetype_manual(values = method_linetypes, name = NULL) +
  guides(
    color     = guide_legend(override.aes = list(linewidth = 1, alpha = 1)),
    linewidth = "none",
    linetype  = "none"
  ) +
  labs(
    title    = "Maternal mortality in Greenland (1983–2023)",
    subtitle = "All smoothing methods | B-GAM with 80% credible interval",
    x        = "Year",
    y        = "MMR (per 100,000 births)",
    caption  = "Zero-death years shown as MMR = 0. Standard errors use a half-count correction."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title             = element_text(face = "bold", size = 12),
    plot.subtitle          = element_text(size = 9, color = "grey40"),
    plot.caption           = element_text(size = 8, color = "grey50"),
    legend.position        = "inside",
    legend.position.inside = c(0.15, 0.72),
    legend.background      = element_rect(fill = alpha("white", 0.15), 
                                          color = NA),
    legend.key.width       = unit(1.2, "cm"),
    legend.text            = element_text(size = 9),
    panel.grid.minor       = element_blank()
  )

print(fig_gl)
ggsave("fig2.pdf", fig_gl, width = 7, height = 4.5, units = "in")

# Viewing as table
gl_full_table <- d_gl_all %>%
  select(method, year, value) %>%
  mutate(value = round(as.numeric(value), 1)) %>%
  pivot_wider(names_from = method, values_from = value) %>%
  arrange(year)

print(gl_full_table, n = 50)

################################################################################
# End
################################################################################