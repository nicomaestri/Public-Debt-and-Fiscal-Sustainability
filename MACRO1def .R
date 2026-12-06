# ============================================================
# COMPOSITE PSTR - TWO-WAY FIXED EFFECTS
# Source: European Commission - AMECO Database
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# 1. IMPORT THE AMECO DATABASE
# ------------------------------------------------------------

zip_path <- "ameco0_csv.zip"

# Extract CSV files
folder <- file.path(dirname(zip_path), "AMECO")

dir.create(folder, showWarnings = FALSE)

unzip(zip_path, exdir = folder)

# Identify all CSV files
files <- list.files(
  folder,
  pattern = "\\.csv$",
  full.names = TRUE,
  ignore.case = TRUE
)

# Import and combine all 18 files
ameco <- map_dfr(
  files,
  function(f) {
    read_csv(
      f,
      locale = locale(encoding = "Windows-1252"),
      col_types = cols(.default = col_character()),
      show_col_types = FALSE
    )
  }
)

# Remove unnecessary empty column
ameco <- ameco %>%
  select(-any_of("Unnamed: 74"))

# Extract country and variable identifiers
ameco <- ameco %>%
  mutate(
    country_code = sub("\\..*$", "", CODE),
    variable_code = sub("^.*\\.", "", CODE),
    series_code = sub("^[^.]+\\.", "", CODE)
  )

# 2. AMECO PANEL AND ECONOMIC VARIABLES

if (!requireNamespace("ISOcodes", quietly = TRUE)) {
  install.packages("ISOcodes")
}

# ISO country codes: exclude geographical aggregates

countries_pstr <- intersect(
  unique(ameco$country_code),
  c(ISOcodes::ISO_3166_1$Alpha_3, "XKX")
)


variables_pstr <- c(
  
  bond_yield     = "1.1.0.0.ILN",
  short_rate     = "1.1.0.0.ISN",
  
  debt_ratio     = "1.0.319.0.UDGG",
  
  debt_national  = "1.0.0.0.UDGG",
  debt_euro      = "1.0.99.0.UDGG",
  
  nominal_gdp    = "1.0.0.0.UVGD",
  nominal_gdp_eu = "1.0.99.0.UVGD",
  
  real_gdp       = "1.1.0.0.OVGD",
  gdp_deflator   = "3.1.0.0.PVGD",
  
  net_export     = "1.0.0.0.UBGS",
  net_export_eu  = "1.0.99.0.UBGS"
)

panel_pstr <- ameco %>%
  filter(
    country_code %in% countries_pstr,
    series_code %in% variables_pstr
  ) %>%
  mutate(
    variable = names(variables_pstr)[
      match(series_code, variables_pstr)
    ]
  ) %>%
  select(
    country_code,
    variable,
    matches("^[0-9]{4}$")
  ) %>%
  pivot_longer(
    cols = matches("^[0-9]{4}$"),
    names_to = "year",
    values_to = "value"
  ) %>%
  mutate(
    year = as.integer(year),
    value = as.numeric(value)
  ) %>%
  pivot_wider(
    names_from = variable,
    values_from = value
  ) %>%
  arrange(country_code, year)

# Create missing columns if a series is entirely unavailable

for (v in names(variables_pstr)) {
  
  if (!v %in% names(panel_pstr)) {
    panel_pstr[[v]] <- NA_real_
  }
}

stopifnot(
  !anyDuplicated(
    panel_pstr[c("country_code", "year")]
  )
)

# ------------------------------------------------------------
# Economic variable construction
# ------------------------------------------------------------

panel_pstr <- panel_pstr %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    
    # Government debt-to-GDP ratio
    # Prefer the official ratio when available
    
    debt = coalesce(
      debt_ratio,
      100 * debt_national / nominal_gdp,
      100 * debt_euro / nominal_gdp_eu
    ),
    
    # Lagged debt
    
    debt_lag = lag(debt),
    
    # Annual inflation rate
    
    inflation = 100 * (
      gdp_deflator / lag(gdp_deflator) - 1
    ),
    
    # Annual real GDP growth
    
    real_growth = 100 * (
      real_gdp / lag(real_gdp) - 1
    ),
    
    # Net exports as percentage of GDP
    
    net_exports_gdp = coalesce(
      100 * net_export / nominal_gdp,
      100 * net_export_eu / nominal_gdp_eu
    )
  ) %>%
  ungroup()

dependent_var <- "bond_yield"

xvars <- c(
  "debt_lag",
  "short_rate",
  "inflation",
  "real_growth",
  "net_exports_gdp"
)

start_year <- 1999
end_year <- 2025
common_start <- start_year
common_end <- end_year
T_periods <- end_year - start_year + 1
export_figures <- FALSE

# 3. FISCAL SUSTAINABILITY GAP
# Retain the original benchmark country universe, without estimating it.
required_vars <- unique(c(dependent_var, xvars))
balanced_countries <- panel_pstr %>%
  filter(between(year, start_year, end_year),
         if_all(all_of(required_vars), is.finite)) %>%
  count(country_code) %>% filter(n == T_periods) %>% pull(country_code)

# Fiscal variables - full history before lagging
# ============================================================
# Use the unrestricted AMECO panel, NOT the earlier restricted panel.
# Primary balance: original UBLGIE code, UBLGI fallback explicitly tracked.
# Implicit rate: same AYIGD definition as the original script.

fiscal_codes <- c(pb_edp = "1.0.319.0.UBLGIE",
                  pb_esa = "1.0.319.0.UBLGI",
                  implicit_rate = "1.0.0.0.AYIGD")
fiscal_raw <- ameco %>%
  filter(country_code %in% countries_pstr, series_code %in% fiscal_codes) %>%
  mutate(variable = names(fiscal_codes)[match(series_code, fiscal_codes)]) %>%
  select(country_code, variable, matches("^[0-9]{4}$")) %>%
  pivot_longer(cols = matches("^[0-9]{4}$"), names_to = "year", values_to = "value") %>%
  mutate(year = as.integer(year), value = as.numeric(value))
stopifnot(!anyDuplicated(fiscal_raw[c("country_code", "year", "variable")]))
fiscal_raw <- fiscal_raw %>% pivot_wider(names_from = variable, values_from = value)
for (v in names(fiscal_codes)) if (!v %in% names(fiscal_raw)) fiscal_raw[[v]] <- NA_real_

panel_fiscal <- panel_pstr %>%
  left_join(fiscal_raw, by = c("country_code", "year")) %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    primary_balance = coalesce(pb_edp, pb_esa),
    primary_balance_source = case_when(is.finite(pb_edp) ~ "UBLGIE",
                                       is.finite(pb_esa) ~ "UBLGI fallback",
                                       TRUE ~ "Missing"),
    # Growth must use the same currency basis in both years.
    nominal_growth = case_when(
      year - lag(year) != 1 ~ NA_real_,
      is.finite(nominal_gdp) & is.finite(lag(nominal_gdp)) & lag(nominal_gdp) > 0 ~
        100 * (nominal_gdp / lag(nominal_gdp) - 1),
      is.finite(nominal_gdp_eu) & is.finite(lag(nominal_gdp_eu)) & lag(nominal_gdp_eu) > 0 ~
        100 * (nominal_gdp_eu / lag(nominal_gdp_eu) - 1),
      TRUE ~ NA_real_),
    stabilizing_pb = if_else(year - lag(year) == 1 & nominal_growth > -100,
                             (implicit_rate - nominal_growth) /
                               (100 + nominal_growth) * debt_lag, NA_real_),
    fiscal_gap = stabilizing_pb - primary_balance,
    fiscal_gap_ma3_current = if_else(year - lag(year, 2) == 2 &
                                       year - lag(year) == 1,
                                     (fiscal_gap + lag(fiscal_gap) + lag(fiscal_gap, 2)) / 3,
                                     NA_real_),
    fiscal_gap_ma3_lag = if_else(year - lag(year) == 1,
                                 lag(fiscal_gap_ma3_current), NA_real_),
    delta_debt_fiscal = if_else(year - lag(year) == 1, debt - debt_lag, NA_real_)
  ) %>% ungroup()

cat("\nPRIMARY BALANCE SOURCE (estimation years plus lag history)\n")
print(panel_fiscal %>% filter(country_code %in% balanced_countries,
                              year >= common_start - 3, year <= common_end) %>%
        count(primary_balance_source))


# 4. BALANCED ESTIMATION SAMPLE
common_vars <- unique(c(dependent_var, xvars, "fiscal_gap_ma3_lag"))
common_coverage <- panel_fiscal %>%
  filter(country_code %in% balanced_countries, between(year, start_year, end_year)) %>%
  mutate(complete_row = if_all(all_of(common_vars), is.finite)) %>%
  group_by(country_code) %>%
  summarise(complete_rows = sum(complete_row), .groups = "drop")
common_countries <- common_coverage %>% filter(complete_rows == T_periods) %>% pull(country_code)
excluded <- setdiff(balanced_countries, common_countries)
if (length(excluded)) stop("Fiscal coverage incomplete for original sample: ", paste(excluded, collapse = ", "))
stopifnot(length(common_countries) > 1)
df_common <- panel_fiscal %>%
  filter(country_code %in% common_countries, between(year, start_year, end_year)) %>%
  arrange(country_code, year)
stopifnot(all(is.finite(as.matrix(df_common[, common_vars]))))
cat("\nESTIMATION SAMPLE\n")
print(common_countries)
cat("Countries:", length(common_countries), " Years:", T_periods,
    " Observations:", nrow(df_common), "\n")

# ============================================================
# 5. STANDARD PSTR - TWO-WAY FIXED EFFECTS
# Transition variable: lagged three-year mean fiscal gap
# ============================================================

library(PSTR)

transition_var <- "fiscal_gap_ma3_lag"
q_mean <- mean(df_common[[transition_var]])
q_sd <- sd(df_common[[transition_var]])
stopifnot(is.finite(q_sd), q_sd > 0)

time_dummies <- model.matrix(~ factor(year), data = df_common)[, -1, drop = FALSE]
colnames(time_dummies) <- paste0("year_", sort(unique(df_common$year))[-1])
time_vars <- colnames(time_dummies)

df_check <- bind_cols(df_common, as_tibble(time_dummies)) %>%
  mutate(q_std = (.data[[transition_var]] - q_mean) / q_sd)

create_pstr <- function(m = 1) {
  NewPSTR(data = df_check, dep = dependent_var,
          indep = c(xvars, time_vars), indep_k = xvars,
          tvars = "q_std", im = m, iT = T_periods)
}

# Standard homogeneity tests (report classical AND HAC results).
# m = 3 here tests Taylor orders 1, 2 and 3; the estimated model has m = 1.
linearity_test <- tryCatch(LinTest(create_pstr(m = 3)), error = function(e) {
  warning("Linearity test unavailable: ", conditionMessage(e))
  NULL
})
if (!is.null(linearity_test)) print(linearity_test, mode = "tests")

# ============================================================
# 6. ESTIMATION - PSTR PACKAGE ONLY
# ============================================================

# 5%-95% trimming is a sensitivity to the previous 10%-90% boundary.
# Do not keep expanding bounds solely to obtain a desired threshold.
trim <- c(.05, .95)
c_bounds <- as.numeric(quantile(df_check$q_std, trim))
gamma_bounds <- c(.001, 1000)
starts <- expand.grid(gamma = c(1, 10, 100),
                      threshold = as.numeric(quantile(df_check$q_std, c(.25, .5, .75))))

fits <- lapply(seq_len(nrow(starts)), function(i) {
  g0 <- starts$gamma[i]
  c0 <- starts$threshold[i]
  tryCatch({
    model <- EstPSTR(use = create_pstr(), im = 1, iq = 1,
                     useDelta = TRUE, par = c(log(g0), c0),
                     vLower = c(log(g0 / gamma_bounds[1]), c0 - c_bounds[1]),
                     vUpper = c(log(gamma_bounds[2] / g0), c_bounds[2] - c0),
                     method = "L-BFGS-B")
    stopifnot(length(model$gamma) == 1, is.finite(model$gamma), model$gamma > 0,
              length(model$c) == 1, is.finite(model$c),
              length(model$vU) == nrow(df_check), all(is.finite(model$vU)),
              all(is.finite(model$beta)))
    stopifnot(model$c >= c_bounds[1] - 1e-6, model$c <= c_bounds[2] + 1e-6,
              model$gamma >= gamma_bounds[1] * (1 - 1e-6),
              model$gamma <= gamma_bounds[2] * (1 + 1e-6))
    model
  }, error = function(e) {
    message("Start ", i, ": ", conditionMessage(e))
    NULL
  })
})

sensitivity <- starts %>% mutate(
  SSR = vapply(fits, function(m) if (is.null(m)) Inf else sum(m$vU^2), numeric(1)),
  Gamma_hat = vapply(fits, function(m) if (is.null(m)) NA_real_ else m$gamma, numeric(1)),
  Threshold_hat = vapply(fits, function(m) if (is.null(m)) NA_real_ else m$c[1], numeric(1)))
if (!any(is.finite(sensitivity$SSR))) stop("All PSTR estimates failed.")
pstr_fit <- fits[[which.min(sensitivity$SSR)]]
print(sensitivity %>% arrange(SSR))
print(pstr_fit, mode = "estimates")

# Convert the two nonlinear parameters to original FSG units.
gamma_hat <- pstr_fit$gamma / q_sd
c_hat <- q_mean + q_sd * pstr_fit$c[1]
G_hat <- plogis(gamma_hat * (df_check[[transition_var]] - c_hat))
stopifnot(isTRUE(all.equal(as.numeric(pstr_fit$vg), G_hat, tolerance = 1e-6)))

# ============================================================
# 7. RESULTS AND FITTED VALUES
# ============================================================

beta <- pstr_fit$beta
b0 <- beta[paste0(xvars, "_0")]
b1 <- beta[paste0(xvars, "_1")]
btime <- beta[paste0(time_vars, "_0")]
stopifnot(all(is.finite(c(b0, b1, btime))))
X <- as.matrix(df_check[, xvars])
D <- as.matrix(df_check[, time_vars])

# Reconstruct fitted levels, including both fixed effects.
# This is prediction using package estimates, not a separate estimation.
df_fitted <- df_check %>%
  mutate(G = G_hat,
         partial_fit = as.numeric(X %*% b0 + D %*% btime) +
           as.numeric(X %*% b1) * G) %>%
  group_by(country_code) %>%
  mutate(country_effect = mean(bond_yield - partial_fit),
         fitted = partial_fit + country_effect,
         residual = bond_yield - fitted) %>%
  ungroup()
stopifnot(isTRUE(all.equal(sum(df_fitted$residual^2), sum(pstr_fit$vU^2), tolerance = 1e-6)))

model_results <- tibble(
  Countries = n_distinct(df_check$country_code), Observations = nrow(df_check),
  Gamma = gamma_hat, Threshold = c_hat, Width_10_90 = 2 * log(9) / gamma_hat,
  SSR = sum(df_fitted$residual^2), RMSE = sqrt(mean(df_fitted$residual^2)),
  G_min = min(G_hat), G_max = max(G_hat),
  Low = sum(G_hat < .1), Middle = sum(G_hat >= .1 & G_hat <= .9), High = sum(G_hat > .9),
  Above_midpoint = sum(G_hat > .5),
  Threshold_at_boundary = min(abs(pstr_fit$c[1] - c_bounds)) < 1e-4,
  Gamma_at_boundary = min(abs(log(pstr_fit$gamma / gamma_bounds))) < 1e-4)
print(model_results, width = Inf)
if (model_results$Threshold_at_boundary || model_results$Gamma_at_boundary)
  warning("Parameter at search boundary: do not interpret midpoint as validated threshold.")

coef_table <- tibble(Variable = xvars, Low_regime = unname(b0),
                     Difference = unname(b1), High_regime = unname(b0 + b1))
print(coef_table, width = Inf)

# ============================================================
# 8. COUNTRY POSITIONS - 2025 INFORMATION FOR 2026 REGIME
# ============================================================

country_labels <- c(AUT = "Austria", BEL = "Belgium", CYP = "Cyprus",
                    DEU = "Germany", ESP = "Spain", FIN = "Finland", FRA = "France",
                    GRC = "Greece", HUN = "Hungary", IRL = "Ireland", ITA = "Italy",
                    JPN = "Japan", LUX = "Luxembourg", NLD = "Netherlands", POL = "Poland",
                    PRT = "Portugal", SWE = "Sweden", USA = "USA")

breaking_point <- panel_fiscal %>%
  filter(year == end_year, country_code %in% common_countries) %>%
  transmute(country_code, country = recode(country_code, !!!country_labels, .default = country_code),
            Data_year = year, Model_year = year + 1, Debt_GDP = debt,
            FSG_3yr = fiscal_gap_ma3_current,
            Signed_distance = FSG_3yr - c_hat,
            G = plogis(gamma_hat * Signed_distance),
            Outside_support = FSG_3yr < min(df_check[[transition_var]]) |
              FSG_3yr > max(df_check[[transition_var]]),
            highlight = country_code %in% c("USA", "FRA", "ITA", "GRC")) %>%
  arrange(desc(G))
print(breaking_point, n = Inf, width = Inf)
if (any(!is.finite(breaking_point$G)))
  warning("Missing latest fiscal inputs: ", paste(breaking_point$country_code[!is.finite(breaking_point$G)], collapse = ", "))

# ============================================================
# 9. THREE FIGURES - ECB STYLE
# ============================================================

ecb_blue <- "#003299"
ecb_yellow <- "#FFB400"
theme_ecb <- theme_classic(base_size = 12) + theme(
  panel.background = element_rect(fill = "white", colour = NA),
  plot.background = element_rect(fill = "white", colour = NA),
  panel.grid = element_blank(),
  panel.border = element_rect(colour = "black", fill = NA, linewidth = .5),
  axis.line = element_blank(), axis.text = element_text(colour = "black"),
  plot.title = element_blank(), plot.subtitle = element_blank(), plot.caption = element_blank(),
  strip.background = element_blank(), strip.text = element_text(colour = "black"),
  legend.position = "bottom", legend.title = element_blank())

# 1. Estimated transition function, over observed FSG support.
q_grid <- seq(min(df_check[[transition_var]]), max(df_check[[transition_var]]), length.out = 2000)
p_transition <- ggplot(tibble(q = q_grid, G = plogis(gamma_hat * (q_grid - c_hat))), aes(q, G)) +
  geom_hline(yintercept = .5, colour = "grey55", linetype = "dotted") +
  geom_vline(xintercept = c_hat, colour = ecb_yellow, linetype = "dashed") +
  geom_line(colour = ecb_blue, linewidth = 1.1) +
  geom_rug(data = df_check, aes(x = .data[[transition_var]]), inherit.aes = FALSE,
           sides = "b", colour = "grey40", alpha = .22) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Lagged three-year fiscal sustainability gap (% of GDP)", y = "Transition function") + theme_ecb

# 2. Observed and fitted sovereign yields by country (one faceted figure).
p_country_series <- df_fitted %>%
  select(country_code, year, bond_yield, fitted) %>%
  pivot_longer(c(bond_yield, fitted), names_to = "Series", values_to = "Yield") %>%
  mutate(Series = factor(recode(Series, bond_yield = "Observed", fitted = "Fitted"),
                         levels = c("Observed", "Fitted"))) %>%
  ggplot(aes(year, Yield, colour = Series)) + geom_line(linewidth = .85) +
  facet_wrap(~ country_code, ncol = 3, scales = "free_y") +
  scale_colour_manual(values = c(Observed = ecb_blue, Fitted = ecb_yellow)) +
  scale_x_continuous(breaks = seq(2000, 2025, 5)) +
  labs(x = NULL, y = "Long-term sovereign bond yield (%)") + theme_ecb

# 3. Current transition weights; yellow highlights the focal countries only.
# G is not a default probability. Missing fiscal data are not plotted as zero.
rank_data <- breaking_point %>% filter(is.finite(G))
stopifnot(nrow(rank_data) > 0)
x_max <- max(rank_data$G) * 1.28
p_breaking <- ggplot(rank_data, aes(G, reorder(country, G), fill = highlight)) +
  geom_col(width = .6) +
  geom_text(aes(x = x_max * .98, label = sprintf("%.3f", G)), hjust = 1, size = 3.5) +
  scale_fill_manual(values = c("FALSE" = ecb_blue, "TRUE" = ecb_yellow)) +
  scale_x_continuous(limits = c(0, x_max), expand = expansion(mult = c(0, .01))) +
  labs(x = "Estimated transition weight", y = NULL) + theme_ecb + theme(legend.position = "none")

print(p_transition)
print(p_country_series)
print(p_breaking)

if (export_figures) {
  out_dir <- file.path(folder, "PSTR_Fiscal_Gap")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write_csv(model_results, file.path(out_dir, "model_results.csv"))
  write_csv(coef_table, file.path(out_dir, "coefficients.csv"))
  write_csv(breaking_point, file.path(out_dir, "country_positions.csv"))
  ggsave(file.path(out_dir, "transition.pdf"), p_transition, width = 7, height = 4.5, bg = "white")
  ggsave(file.path(out_dir, "observed_fitted.pdf"), p_country_series, width = 10,
         height = max(5, ceiling(n_distinct(df_check$country_code) / 3) * 2.5), bg = "white")
  ggsave(file.path(out_dir, "country_positions.pdf"), p_breaking, width = 8, height = 6.5, bg = "white")
}
# Model is exploratory until robust nonlinearity and stationarity are assessed.

# ============================================================
# 10. HISTORICAL THRESHOLD EXCEEDANCES - ECB STYLE
# ============================================================

threshold_history <- df_check %>%
  transmute(
    country_code,
    year,
    q = .data[[transition_var]],
    G = plogis(gamma_hat * (q - c_hat)),
    Above_threshold = q > c_hat,
    Label = paste0(country_code, " (", year, ")")
  )

above_threshold <- threshold_history %>%
  filter(Above_threshold) %>%
  arrange(year, desc(q))

# Historical episodes above the estimated threshold
print(above_threshold, n = Inf)

# Summary by country
threshold_summary <- above_threshold %>%
  group_by(country_code) %>%
  summarise(
    Occurrences = n(),
    Years = paste(year, collapse = ", "),
    Maximum_FSG = max(q),
    Maximum_G = max(G),
    .groups = "drop"
  ) %>%
  arrange(desc(Occurrences))

print(threshold_summary, n = Inf, width = Inf)

# Install ggrepel if necessary
if (!requireNamespace("ggrepel", quietly = TRUE)) {
  install.packages("ggrepel")
}

# ============================================================
# 11. HISTORICAL AND CURRENT FISCAL POSITIONS - ECB STYLE
# ============================================================

if (!requireNamespace("patchwork", quietly = TRUE)) {
  install.packages("patchwork")
}

library(patchwork)

# ------------------------------------------------------------
# PANEL A - Historical threshold exceedances
# ------------------------------------------------------------
p_threshold_history <- ggplot(
  threshold_history,
  aes(x = year, y = q)
) +
  geom_point(
    colour = ecb_blue,
    alpha = 0.5
  ) +
  geom_hline(
    yintercept = c_hat,
    colour = ecb_yellow,
    linetype = "dashed"
  ) +
  ggrepel::geom_text_repel(
    data = above_threshold,
    aes(label = Label),
    size = 3,
    max.overlaps = Inf
  ) +
  labs(
    x = "Year",
    y = "Lagged three-year fiscal sustainability gap (% of GDP)"
  ) +
  theme_ecb
p_A <- p_threshold_history +
  labs(
    x = "Year",
    y = "Fiscal sustainability gap (% of GDP)"
  ) +
  theme(
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    plot.margin = margin(10, 10, 10, 10)
  )

# ------------------------------------------------------------
# PANEL B - Current country positions (2026)
# ------------------------------------------------------------

p_B <- p_breaking +
  labs(
    x = "Estimated transition weight",
    y = NULL
  ) +
  theme(
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    plot.margin = margin(10, 10, 10, 10),
    legend.position = "none"
  )

# ------------------------------------------------------------
# COMBINED FIGURE - ONE ROW, TWO COLUMNS
# ------------------------------------------------------------

p_historical_current <- (p_A | p_B) +
  
  plot_layout(
    nrow = 1,
    widths = c(1.35, 1)
  ) +
  
  plot_annotation(
    tag_levels = "A",
    tag_prefix = "(",
    tag_suffix = ")",
    theme = theme(
      plot.background = element_rect(
        fill = "white",
        colour = NA
      )
    )
  ) &
  
  theme(
    plot.tag = element_text(
      face = "bold",
      size = 13,
      colour = ecb_blue
    ),
    panel.grid = element_blank(),
    panel.background = element_rect(
      fill = "white",
      colour = NA
    ),
    plot.background = element_rect(
      fill = "white",
      colour = NA
    )
  )

print(p_historical_current)

# ------------------------------------------------------------
# EXPORT FOR OVERLEAF
# ------------------------------------------------------------

ggsave(
  filename = file.path(
    folder,
    "PSTR_historical_current.pdf"
  ),
  plot = p_historical_current,
  width = 13,
  height = 6,
  units = "in",
  bg = "white"
)