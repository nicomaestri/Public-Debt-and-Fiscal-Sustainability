# Pesaran Test for unit root in panel data #
if (!exists("df_common")) {
  source("MACRO1def.R")
}

if (!requireNamespace("plm", quietly = TRUE)) {
  install.packages("plm")
}

library(plm)

vars <- c(
  "bond_yield",
  "debt_lag",
  "short_rate",
  "inflation",
  "real_growth",
  "net_exports_gdp",
  "fiscal_gap_ma3_lag"
)

panel_data <- as.data.frame(df_common)[,
                                       c("country_code", "year", vars)]

panel_data <- panel_data[
  order(panel_data$country_code, panel_data$year), ]

pdata <- pdata.frame(
  panel_data,
  index = c("country_code", "year")
)

stopifnot(is.pbalanced(pdata))
stopifnot(all(is.pconsecutive(pdata)))

print(pdim(pdata))


panel_diff <- panel_data

for (v in vars) {
  panel_diff[[v]] <- as.numeric(diff(pdata[[v]]))
}

panel_diff <- panel_diff[complete.cases(panel_diff), ]

pdata_diff <- pdata.frame(
  panel_diff,
  index = c("country_code", "year")
)

# 3. Pesaran CIPS test
# H0: All individual series contain a unit root.

run_cips <- function(data, v, transformation, deterministic) {
  
  test <- cipstest(
    data[[v]],
    lags = 1,
    type = deterministic,
    model = "cmg"
  )
  
  data.frame(
    Variable = v,
    Transformation = transformation,
    Specification = deterministic,
    CIPS = unname(test$statistic),
    P_value = test$p.value,
    Reject_H0_5pct = test$p.value < 0.05
  )
}

# 4. Tests in levels and first differences

cips_results <- do.call(rbind, lapply(vars, function(v) {
  
  rbind(
    run_cips(pdata, v, "Level", "drift"),
    run_cips(pdata, v, "Level", "trend"),
    run_cips(pdata_diff, v, "First difference", "drift")
  )
  
}))

print(cips_results, row.names = FALSE, digits = 4)

write.csv(
  cips_results,
  "CIPS_test_results.csv",
  row.names = FALSE
)