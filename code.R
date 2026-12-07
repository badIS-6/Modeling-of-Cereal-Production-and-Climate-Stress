options(stringsAsFactors = FALSE, scipen = 999)

INPUT_FILE <- "model_table.csv"
OUTPUT_DIR <- "EDA_outputs"
START_YEAR <- 2000L
END_YEAR <- 2018L
ALPHA <- 0.05

required_packages <- c("dplyr", "ggplot2", "moments")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop("Install the following packages before running this script: ", paste(missing_packages, collapse = ", "))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

if (!file.exists(INPUT_FILE)) {
  stop("Input file not found: ", INPUT_FILE, ". Put model_table.csv in the working directory or edit INPUT_FILE.")
}

dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
PLOT_DIR <- file.path(OUTPUT_DIR, "plots")
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

save_plot <- function(plot_object, filename, width = 10, height = 6) {
  ggsave(
    filename = file.path(PLOT_DIR, filename),
    plot = plot_object,
    width = width,
    height = height,
    dpi = 300,
    bg = "white"
  )
  print(plot_object)
}

normalize_governorate <- function(x) {
  x <- iconv(as.character(x), from = "", to = "ASCII//TRANSLIT")
  x <- tolower(gsub("[^a-z]", "", trimws(x)))
  x[x %in% c("kef", "lekef")] <- "lekef"
  x
}

safe_skewness <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 3 || length(unique(x)) < 2) return(NA_real_)
  tryCatch(moments::skewness(x), error = function(e) NA_real_)
}

safe_kurtosis <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 4 || length(unique(x)) < 2) return(NA_real_)
  tryCatch(moments::kurtosis(x), error = function(e) NA_real_)
}

safe_spearman <- function(x, y, label = "") {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  if (length(x) < 3 || length(unique(x)) < 2 || length(unique(y)) < 2) {
    return(data.frame(variable = label, n = length(x), rho = NA_real_, p_value = NA_real_))
  }
  result <- tryCatch(cor.test(x, y, method = "spearman", exact = FALSE), error = function(e) NULL)
  if (is.null(result)) {
    return(data.frame(variable = label, n = length(x), rho = NA_real_, p_value = NA_real_))
  }
  data.frame(
    variable = label,
    n = length(x),
    rho = unname(result$estimate),
    p_value = result$p.value
  )
}

safe_shapiro <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 3 || length(x) > 5000 || length(unique(x)) < 2) {
    return(c(W_statistic = NA_real_, p_value = NA_real_))
  }
  result <- tryCatch(shapiro.test(x), error = function(e) NULL)
  if (is.null(result)) return(c(W_statistic = NA_real_, p_value = NA_real_))
  c(W_statistic = unname(result$statistic), p_value = result$p.value)
}

safe_wilcox <- function(x, group) {
  ok <- is.finite(x) & !is.na(group)
  x <- x[ok]
  group <- droplevels(factor(group[ok]))
  if (nlevels(group) != 2 || any(table(group) == 0)) {
    return(c(W_statistic = NA_real_, p_value = NA_real_))
  }
  result <- tryCatch(wilcox.test(x ~ group, exact = FALSE), error = function(e) NULL)
  if (is.null(result)) return(c(W_statistic = NA_real_, p_value = NA_real_))
  c(W_statistic = unname(result$statistic), p_value = result$p.value)
}

write_table <- function(x, filename) {
  write.csv(x, file.path(OUTPUT_DIR, filename), row.names = FALSE, na = "")
}

cat("\n============================================================\n")
cat("TUNISIAN DURUM-WHEAT PRODUCTION AND CLIMATE: FULL EDA\n")
cat("============================================================\n")
cat("Input:", normalizePath(INPUT_FILE), "\n")
cat("Output folder:", normalizePath(OUTPUT_DIR), "\n")
cat("Study window:", START_YEAR, "-", END_YEAR, "\n")

raw_data <- read.csv(
  INPUT_FILE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

required_columns <- c(
  "governorate", "crop", "harvest_year", "production_1000_qt",
  "rain_oct_nov_mm", "rain_jan_mar_mm", "temp_dec_c",
  "sm_oct_nov", "ndvi_mean", "vci", "vhi"
)
missing_columns <- setdiff(required_columns, names(raw_data))
if (length(missing_columns) > 0) {
  stop("Missing required column(s) in model_table.csv: ", paste(missing_columns, collapse = ", "))
}

numeric_columns <- c(
  "harvest_year", "production_1000_qt", "rain_oct_nov_mm", "rain_jan_mar_mm",
  "temp_dec_c", "sm_oct_nov", "ndvi_mean", "vci", "vhi"
)
raw_data[numeric_columns] <- lapply(raw_data[numeric_columns], function(x) suppressWarnings(as.numeric(as.character(x))))
raw_data$governorate <- trimws(as.character(raw_data$governorate))
raw_data$crop <- tolower(trimws(as.character(raw_data$crop)))
raw_data$gov_key <- normalize_governorate(raw_data$governorate)

crop_data <- raw_data %>%
  filter(crop == "durum_wheat", !is.na(harvest_year),
         harvest_year >= START_YEAR, harvest_year <= END_YEAR)

if (nrow(crop_data) == 0) {
  stop("No durum_wheat observations found between ", START_YEAR, " and ", END_YEAR, ".")
}

all_governorate_keys <- c(
  "ariana", "benarous", "bizerte", "beja", "gabes", "gafsa", "jendouba",
  "kairouan", "kasserine", "kebili", "lekef", "mahdia", "manouba",
  "medenine", "monastir", "nabeul", "sfax", "sidibouzid", "siliana",
  "sousse", "tataouine", "tozeur", "tunis", "zaghouan"
)
all_governorate_labels <- c(
  "Ariana", "Ben Arous", "Bizerte", "Béja", "Gabès", "Gafsa", "Jendouba",
  "Kairouan", "Kasserine", "Kébili", "Le Kef", "Mahdia", "Manouba",
  "Medenine", "Monastir", "Nabeul", "Sfax", "Sidi Bouzid", "Siliana",
  "Sousse", "Tataouine", "Tozeur", "Tunis", "Zaghouan"
)
label_lookup_all <- setNames(all_governorate_labels, all_governorate_keys)

retained_governorate_keys <- c(
  "benarous", "bizerte", "beja", "gabes", "gafsa", "jendouba", "kairouan",
  "kasserine", "lekef", "mahdia", "manouba", "medenine", "monastir",
  "nabeul", "sfax", "sidibouzid", "siliana", "sousse", "tunis", "zaghouan"
)
retained_governorate_labels <- unname(label_lookup_all[retained_governorate_keys])

cat("\nRAW INPUT CHECKS\n")
cat("Rows in source file:", nrow(raw_data), "\n")
cat("Durum-wheat rows in study window:", nrow(crop_data), "\n")
cat("Governorates represented before final scope filter:", dplyr::n_distinct(crop_data$gov_key), "\n")
cat("Rows with recorded zero production:", sum(crop_data$production_1000_qt == 0, na.rm = TRUE), "\n")
cat("Rows with missing production:", sum(is.na(crop_data$production_1000_qt)), "\n")

unknown_governorates <- crop_data %>%
  filter(!gov_key %in% all_governorate_keys) %>%
  distinct(governorate, gov_key)
if (nrow(unknown_governorates) > 0) {
  cat("Unrecognized governorate labels detected; they are shown in the coverage inventory but not included in the 20-governorate analysis:\n")
  print(unknown_governorates)
}

# 3.1 Geographic and temporal coverage
coverage_grid <- expand.grid(
  gov_key = all_governorate_keys,
  harvest_year = seq.int(START_YEAR, END_YEAR),
  stringsAsFactors = FALSE
) %>%
  left_join(
    crop_data %>%
      filter(gov_key %in% all_governorate_keys) %>%
      distinct(gov_key, harvest_year) %>%
      mutate(has_record = TRUE),
    by = c("gov_key", "harvest_year")
  ) %>%
  mutate(
    has_record = ifelse(is.na(has_record), FALSE, has_record),
    governorate = factor(unname(label_lookup_all[gov_key]), levels = rev(all_governorate_labels))
  )

coverage_by_governorate <- coverage_grid %>%
  group_by(gov_key, governorate) %>%
  summarise(
    years_observed = sum(has_record),
    years_missing = sum(!has_record),
    coverage_pct = 100 * mean(has_record),
    .groups = "drop"
  ) %>%
  arrange(desc(coverage_pct), governorate)

coverage_by_year <- coverage_grid %>%
  group_by(harvest_year) %>%
  summarise(
    governorates_reported = sum(has_record),
    governorates_missing = sum(!has_record),
    coverage_pct = 100 * mean(has_record),
    .groups = "drop"
  )

zero_production_by_governorate <- crop_data %>%
  filter(gov_key %in% all_governorate_keys) %>%
  group_by(gov_key) %>%
  summarise(zero_production_records = sum(production_1000_qt == 0, na.rm = TRUE), .groups = "drop")
coverage_by_governorate <- coverage_by_governorate %>%
  left_join(zero_production_by_governorate, by = "gov_key") %>%
  mutate(zero_production_records = ifelse(is.na(zero_production_records), 0L, zero_production_records))

write_table(coverage_by_governorate, "coverage_by_governorate.csv")
write_table(coverage_by_year, "coverage_by_year.csv")

p_coverage <- ggplot(coverage_grid, aes(x = harvest_year, y = governorate, fill = has_record)) +
  geom_tile(color = "grey88", linewidth = 0.25) +
  scale_fill_manual(values = c(`FALSE` = "white", `TRUE` = "#526b78"),
                    labels = c(`FALSE` = "No production record", `TRUE` = "Record present"),
                    name = "Coverage") +
  scale_x_continuous(breaks = seq(START_YEAR, END_YEAR, by = 2)) +
  labs(title = "Governorate-level production coverage",
       subtitle = "A missing record is distinct from a recorded zero-production value",
       x = "Harvest year", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1))
save_plot(p_coverage, "01_geographic_temporal_coverage.png", 12, 8)

p_coverage_year <- ggplot(coverage_by_year, aes(harvest_year, coverage_pct)) +
  geom_line(linewidth = 0.9, color = "#526b78") +
  geom_point(size = 2, color = "#526b78") +
  scale_x_continuous(breaks = seq(START_YEAR, END_YEAR, by = 2)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(title = "Annual completeness of production reporting",
       x = "Harvest year", y = "Governorates with a record (%)") +
  theme_minimal(base_size = 12)
save_plot(p_coverage_year, "02_annual_coverage.png", 9, 5)

# Apply the report's retained 20-governorate scope without deleting zero values.
analysis_data <- crop_data %>%
  filter(gov_key %in% retained_governorate_keys) %>%
  mutate(governorate = factor(unname(label_lookup_all[gov_key]), levels = retained_governorate_labels)) %>%
  arrange(governorate, harvest_year)

cat("\nFINAL ANALYSIS SCOPE\n")
cat("Rows retained:", nrow(analysis_data), "\n")
cat("Governorates represented:", n_distinct(analysis_data$governorate), "of 20 in the report's scope\n")
cat("Recorded zero-production rows retained:", sum(analysis_data$production_1000_qt == 0, na.rm = TRUE), "\n")
missing_retained <- setdiff(retained_governorate_labels, as.character(unique(analysis_data$governorate)))
if (length(missing_retained) > 0) {
  cat("WARNING: No records found for these governorates in the input file: ", paste(missing_retained, collapse = ", "), "\n")
}

# The input is expected to contain one observation per governorate and harvest year.
duplicate_records <- analysis_data %>%
  group_by(governorate, harvest_year) %>%
  summarise(n_records = n(), .groups = "drop") %>%
  filter(n_records > 1)
write_table(duplicate_records, "duplicate_governorate_year_records.csv")
if (nrow(duplicate_records) > 0) {
  stop("Duplicate governorate-year rows were found. Review duplicate_governorate_year_records.csv before proceeding.")
}

# 3.2 Governorate-level production distributions
safe_var <- function(x) if (sum(is.finite(x)) >= 2) var(x, na.rm = TRUE) else NA_real_
safe_sd <- function(x) if (sum(is.finite(x)) >= 2) sd(x, na.rm = TRUE) else NA_real_

governorate_stats <- analysis_data %>%
  group_by(governorate) %>%
  summarise(
    n_years = sum(!is.na(production_1000_qt)),
    total_production = sum(production_1000_qt, na.rm = TRUE),
    mean_production = mean(production_1000_qt, na.rm = TRUE),
    median_production = median(production_1000_qt, na.rm = TRUE),
    variance = safe_var(production_1000_qt),
    sd = safe_sd(production_1000_qt),
    skewness = safe_skewness(production_1000_qt),
    kurtosis = safe_kurtosis(production_1000_qt),
    zero_production_years = sum(production_1000_qt == 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_production))

write_table(governorate_stats, "governorate_production_statistics.csv")
cat("\nGOVERNORATE PRODUCTION STATISTICS\n")
print(governorate_stats, n = Inf)

p_cumulative <- ggplot(governorate_stats,
                       aes(x = reorder(governorate, total_production), y = total_production)) +
  geom_col(fill = "#788b80", color = "grey20", width = 0.75) +
  coord_flip() +
  labs(title = "Cumulative durum-wheat production by governorate",
       subtitle = paste0(START_YEAR, "-", END_YEAR),
       x = NULL, y = "Cumulative production (1,000 quintals)") +
  theme_minimal(base_size = 11)
save_plot(p_cumulative, "03_cumulative_production_by_governorate.png", 10, 8)

p_mean_production <- ggplot(governorate_stats,
                            aes(x = reorder(governorate, mean_production), y = mean_production)) +
  geom_col(fill = "#9f7862", color = "grey20", width = 0.75) +
  coord_flip() +
  labs(title = "Average annual durum-wheat production by governorate",
       subtitle = paste0(START_YEAR, "-", END_YEAR),
       x = NULL, y = "Mean production (1,000 quintals)") +
  theme_minimal(base_size = 11)
save_plot(p_mean_production, "04_mean_production_by_governorate.png", 10, 8)

# 3.3 Béja production profile and 1.5 x IQR screening
beja <- analysis_data %>%
  filter(gov_key == "beja", !is.na(production_1000_qt), !is.na(harvest_year)) %>%
  arrange(harvest_year)

if (nrow(beja) < 3) {
  stop("Fewer than three valid Béja observations were found in the selected period.")
}
if (anyDuplicated(beja$harvest_year) > 0) {
  stop("More than one Béja observation exists for at least one harvest year.")
}

beja_production <- beja$production_1000_qt
beja_q1 <- unname(quantile(beja_production, 0.25, na.rm = TRUE))
beja_q3 <- unname(quantile(beja_production, 0.75, na.rm = TRUE))
beja_iqr <- beja_q3 - beja_q1
beja_lower_fence <- beja_q1 - 1.5 * beja_iqr
beja_upper_fence <- beja_q3 + 1.5 * beja_iqr
beja_outliers <- beja %>%
  filter(production_1000_qt < beja_lower_fence | production_1000_qt > beja_upper_fence) %>%
  select(governorate, harvest_year, production_1000_qt)

beja_total <- sum(beja_production, na.rm = TRUE)
all_total <- sum(analysis_data$production_1000_qt, na.rm = TRUE)
beja_stats <- data.frame(
  statistic = c("n", "total_production", "mean", "median", "sd", "variance", "minimum", "maximum",
                "range", "coefficient_of_variation_pct", "skewness", "kurtosis",
                "share_of_total_production_pct", "lowest_production_year", "highest_production_year"),
  value = c(
    length(beja_production), beja_total, mean(beja_production), median(beja_production),
    sd(beja_production), var(beja_production), min(beja_production), max(beja_production),
    diff(range(beja_production)), sd(beja_production) / mean(beja_production) * 100,
    safe_skewness(beja_production), safe_kurtosis(beja_production),
    ifelse(all_total > 0, 100 * beja_total / all_total, NA_real_),
    beja$harvest_year[which.min(beja_production)], beja$harvest_year[which.max(beja_production)]
  )
)
write_table(beja_stats, "beja_descriptive_statistics.csv")
write_table(beja_outliers, "beja_iqr_outliers.csv")
beja_temporal_trend <- safe_spearman(beja$harvest_year, beja$production_1000_qt,
                                     "Béja production vs harvest year")
write_table(beja_temporal_trend, "beja_temporal_spearman_trend.csv")

cat("\nBÉJA DESCRIPTIVE STATISTICS\n")
print(beja_stats, row.names = FALSE)
cat("IQR lower fence:", round(beja_lower_fence, 2), "\n")
cat("IQR upper fence:", round(beja_upper_fence, 2), "\n")
cat("Potential IQR outliers:", nrow(beja_outliers), "\n")
cat("No observations are removed automatically by this screening.\n")

p_beja_annual <- ggplot(beja, aes(harvest_year, production_1000_qt)) +
  geom_col(fill = "#626262", color = "grey15", width = 0.78) +
  scale_x_continuous(breaks = seq(START_YEAR, END_YEAR, by = 1)) +
  labs(title = "Annual durum-wheat production in Béja",
       x = "Harvest year", y = "Production (1,000 quintals)") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))
save_plot(p_beja_annual, "05_beja_annual_production.png", 12, 6)

p_beja_iqr <- ggplot(beja, aes(x = "Béja", y = production_1000_qt)) +
  geom_boxplot(width = 0.35, fill = "#8d8d8d", color = "grey15", outlier.shape = NA) +
  geom_jitter(width = 0.07, height = 0, size = 2, alpha = 0.75) +
  geom_hline(yintercept = c(beja_lower_fence, beja_upper_fence),
             linetype = "dashed", color = "firebrick") +
  labs(title = "Béja production distribution and 1.5 x IQR limits",
       x = NULL, y = "Production (1,000 quintals)") +
  theme_minimal(base_size = 12)
save_plot(p_beja_iqr, "06_beja_iqr_screening.png", 7, 6)

# 3.4 Rainfall-production associations in Béja
rainfall_variables <- c("rain_oct_nov_mm", "rain_jan_mar_mm")
rainfall_labels <- c(
  rain_oct_nov_mm = "October-November rainfall",
  rain_jan_mar_mm = "January-March rainfall"
)
beja_rainfall_results <- do.call(rbind, lapply(rainfall_variables, function(v) {
  safe_spearman(beja[[v]], beja$production_1000_qt, unname(rainfall_labels[v]))
}))
write_table(beja_rainfall_results, "beja_rainfall_spearman.csv")
cat("\nBÉJA RAINFALL SPEARMAN CORRELATIONS\n")
print(beja_rainfall_results, row.names = FALSE)

rainfall_plot_data <- bind_rows(
  beja %>% transmute(harvest_year, production_1000_qt,
                     variable = "rain_oct_nov_mm", rainfall = rain_oct_nov_mm),
  beja %>% transmute(harvest_year, production_1000_qt,
                     variable = "rain_jan_mar_mm", rainfall = rain_jan_mar_mm)
) %>%
  mutate(variable = factor(variable, levels = rainfall_variables))

p_beja_rainfall <- ggplot(rainfall_plot_data, aes(rainfall, production_1000_qt)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#555555", linewidth = 0.8) +
  facet_wrap(~variable, scales = "free_x", ncol = 2,
             labeller = as_labeller(rainfall_labels)) +
  labs(title = "Rainfall and durum-wheat production in Béja",
       x = "Rainfall (mm)", y = "Production (1,000 quintals)") +
  theme_minimal(base_size = 11)
save_plot(p_beja_rainfall, "07_beja_rainfall_associations.png", 11, 5.5)

# 3.5 Vegetation indicators: Béja comparisons and governorate-level relationships
vegetation_variables <- c("ndvi_mean", "vci", "vhi")
vegetation_labels <- c(ndvi_mean = "NDVI", vci = "VCI", vhi = "VHI")

beja_vegetation_results <- do.call(rbind, lapply(vegetation_variables, function(v) {
  safe_spearman(beja[[v]], beja$production_1000_qt, unname(vegetation_labels[v]))
}))
write_table(beja_vegetation_results, "beja_vegetation_spearman.csv")

q25_beja <- unname(quantile(beja$production_1000_qt, 0.25, na.rm = TRUE))
q75_beja <- unname(quantile(beja$production_1000_qt, 0.75, na.rm = TRUE))
beja_vegetation_groups <- beja %>%
  mutate(production_group = case_when(
    production_1000_qt < q25_beja ~ "Low production",
    production_1000_qt > q75_beja ~ "High production",
    TRUE ~ NA_character_
  ))

beja_vegetation_group_tests <- do.call(rbind, lapply(vegetation_variables, function(v) {
  test <- safe_wilcox(beja_vegetation_groups[[v]], beja_vegetation_groups$production_group)
  data.frame(
    index = unname(vegetation_labels[v]),
    n_low = sum(beja_vegetation_groups$production_group == "Low production", na.rm = TRUE),
    n_high = sum(beja_vegetation_groups$production_group == "High production", na.rm = TRUE),
    W_statistic = unname(test["W_statistic"]),
    p_value = unname(test["p_value"])
  )
}))
write_table(beja_vegetation_group_tests, "beja_vegetation_low_high_wilcoxon.csv")

vegetation_by_governorate <- do.call(rbind, lapply(split(analysis_data, droplevels(analysis_data$governorate)), function(g) {
  do.call(rbind, lapply(vegetation_variables, function(v) {
    out <- safe_spearman(g[[v]], g$production_1000_qt, unname(vegetation_labels[v]))
    data.frame(
      governorate = as.character(g$governorate[1]),
      index = out$variable,
      n = out$n,
      rho = out$rho,
      p_value = out$p_value,
      significant_05 = !is.na(out$p_value) & out$p_value < ALPHA
    )
  }))
}))
write_table(vegetation_by_governorate, "vegetation_correlations_by_governorate.csv")

p_vegetation_heatmap <- ggplot(vegetation_by_governorate,
                               aes(x = index, y = reorder(governorate, rho, FUN = function(z) mean(z, na.rm = TRUE)), fill = rho)) +
  geom_tile(color = "white", linewidth = 0.4) +
  geom_text(aes(label = ifelse(significant_05, "*", "")), size = 5) +
  scale_fill_gradient2(low = "#b34a4a", mid = "white", high = "#3f806d", midpoint = 0,
                       limits = c(-1, 1), na.value = "grey90", name = "Spearman\nrho") +
  labs(title = "Vegetation-production associations by governorate",
       subtitle = "Asterisk indicates an unadjusted p-value below 0.05",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())
save_plot(p_vegetation_heatmap, "08_vegetation_correlations_by_governorate.png", 9, 8)

# 3.6 Autumn soil moisture: annual profile and within-governorate standardized response
national_sm <- analysis_data %>%
  group_by(harvest_year) %>%
  summarise(
    mean_sm_oct_nov = mean(sm_oct_nov, na.rm = TRUE),
    sd_sm_oct_nov = sd(sm_oct_nov, na.rm = TRUE),
    n_governorates = sum(is.finite(sm_oct_nov)),
    .groups = "drop"
  )
write_table(national_sm, "annual_mean_autumn_soil_moisture.csv")

p_sm_time <- ggplot(national_sm, aes(harvest_year, mean_sm_oct_nov)) +
  geom_line(color = "#888888", linewidth = 0.8) +
  geom_point(color = "#888888", size = 2) +
  geom_hline(yintercept = mean(national_sm$mean_sm_oct_nov, na.rm = TRUE),
             linetype = "dashed", color = "grey35") +
  scale_x_continuous(breaks = seq(START_YEAR, END_YEAR, by = 2)) +
  labs(title = "Evolution of average autumn soil moisture",
       x = "Harvest year", y = "Mean October-November soil moisture") +
  theme_minimal(base_size = 12)
save_plot(p_sm_time, "09_autumn_soil_moisture_time_series.png", 9, 5)

standardized_data <- analysis_data %>%
  group_by(governorate) %>%
  mutate(
    sm_mean_local = mean(sm_oct_nov, na.rm = TRUE),
    sm_sd_local = sd(sm_oct_nov, na.rm = TRUE),
    production_mean_local = mean(production_1000_qt, na.rm = TRUE),
    production_sd_local = sd(production_1000_qt, na.rm = TRUE),
    sm_z = ifelse(is.finite(sm_sd_local) & sm_sd_local > 0,
                  (sm_oct_nov - sm_mean_local) / sm_sd_local, NA_real_),
    production_z = ifelse(is.finite(production_sd_local) & production_sd_local > 0,
                          (production_1000_qt - production_mean_local) / production_sd_local, NA_real_)
  ) %>%
  ungroup()

write_table(standardized_data %>%
              select(governorate, harvest_year, production_1000_qt, sm_oct_nov, sm_z, production_z),
            "within_governorate_standardized_production_soil_moisture.csv")

p_sm_loess <- ggplot(standardized_data, aes(sm_z, production_z)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_vline(xintercept = c(-1, 1), linetype = "dotted", color = "grey60") +
  geom_point(alpha = 0.65, size = 1.8) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.75, se = TRUE,
              color = "#303030", fill = "grey75", linewidth = 1) +
  labs(title = "Autumn soil-moisture anomaly and production anomaly",
       subtitle = "Both variables standardized within governorate",
       x = "Autumn soil-moisture z-score", y = "Production z-score") +
  theme_minimal(base_size = 12)
save_plot(p_sm_loess, "10_soil_moisture_loess_relationship.png", 8, 6)

# 3.7 December temperature trend and early/late-period comparison
yearly_temperature <- analysis_data %>%
  group_by(harvest_year) %>%
  summarise(
    mean_temp_dec_c = mean(temp_dec_c, na.rm = TRUE),
    sd_temp_dec_c = sd(temp_dec_c, na.rm = TRUE),
    n_governorates = sum(is.finite(temp_dec_c)),
    .groups = "drop"
  ) %>%
  filter(is.finite(mean_temp_dec_c))

temperature_lm <- lm(mean_temp_dec_c ~ harvest_year, data = yearly_temperature)
temperature_lm_summary <- summary(temperature_lm)
temperature_slope <- unname(coef(temperature_lm)["harvest_year"])

temperature_trend_summary <- data.frame(
  slope_c_per_year = temperature_slope,
  slope_c_per_decade = temperature_slope * 10,
  slope_p_value = temperature_lm_summary$coefficients["harvest_year", "Pr(>|t|)"],
  r_squared = temperature_lm_summary$r.squared,
  n_years = nrow(yearly_temperature)
)
write_table(yearly_temperature, "annual_mean_december_temperature.csv")
write_table(temperature_trend_summary, "december_temperature_linear_trend.csv")

p_temperature <- ggplot(yearly_temperature, aes(harvest_year, mean_temp_dec_c)) +
  geom_line(color = "#555555", linewidth = 0.9) +
  geom_point(color = "#555555", size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              color = "firebrick", linetype = "dashed", linewidth = 0.9) +
  scale_x_continuous(breaks = seq(START_YEAR, END_YEAR, by = 2)) +
  labs(title = "Evolution of December temperature in Tunisia",
       subtitle = paste0("Linear trend: ", round(temperature_slope, 3), " °C per year"),
       x = "Harvest year", y = "Mean December temperature (°C)") +
  theme_minimal(base_size = 12)
save_plot(p_temperature, "11_december_temperature_trend.png", 9, 5.5)

analysis_data <- analysis_data %>%
  mutate(decade_regime = factor(ifelse(harvest_year <= 2009, "2000-2009", "2010-2018"),
                                levels = c("2000-2009", "2010-2018")))
pooled_temperature_test <- tryCatch(
  t.test(temp_dec_c ~ decade_regime, data = analysis_data, var.equal = FALSE),
  error = function(e) NULL
)
annual_temperature_test <- tryCatch(
  t.test(mean_temp_dec_c ~ factor(ifelse(harvest_year <= 2009, "2000-2009", "2010-2018")),
         data = yearly_temperature, var.equal = FALSE),
  error = function(e) NULL
)

summarise_periods <- function(dat, value_column, period_column) {
  dat %>%
    group_by(.data[[period_column]]) %>%
    summarise(
      n = sum(is.finite(.data[[value_column]])),
      mean = mean(.data[[value_column]], na.rm = TRUE),
      sd = sd(.data[[value_column]], na.rm = TRUE),
      .groups = "drop"
    )
}

pooled_period_summary <- summarise_periods(analysis_data, "temp_dec_c", "decade_regime")
annual_period_data <- yearly_temperature %>%
  mutate(decade_regime = factor(ifelse(harvest_year <= 2009, "2000-2009", "2010-2018"),
                                levels = c("2000-2009", "2010-2018")))
annual_period_summary <- summarise_periods(annual_period_data, "mean_temp_dec_c", "decade_regime")

pooled_test_table <- data.frame(
  comparison = "Governorate-year observations (report-style pooled Welch t-test)",
  mean_difference_late_minus_early = if (nrow(pooled_period_summary) == 2) diff(pooled_period_summary$mean) else NA_real_,
  t_statistic = if (!is.null(pooled_temperature_test)) unname(pooled_temperature_test$statistic) else NA_real_,
  df = if (!is.null(pooled_temperature_test)) unname(pooled_temperature_test$parameter) else NA_real_,
  p_value = if (!is.null(pooled_temperature_test)) pooled_temperature_test$p.value else NA_real_
)
annual_test_table <- data.frame(
  comparison = "Annual national means (year-level Welch t-test sensitivity)",
  mean_difference_late_minus_early = if (nrow(annual_period_summary) == 2) diff(annual_period_summary$mean) else NA_real_,
  t_statistic = if (!is.null(annual_temperature_test)) unname(annual_temperature_test$statistic) else NA_real_,
  df = if (!is.null(annual_temperature_test)) unname(annual_temperature_test$parameter) else NA_real_,
  p_value = if (!is.null(annual_temperature_test)) annual_temperature_test$p.value else NA_real_
)
write_table(pooled_period_summary, "temperature_period_means_governorate_observations.csv")
write_table(annual_period_summary, "temperature_period_means_annual_averages.csv")
write_table(pooled_test_table, "temperature_period_welch_test_pooled.csv")
write_table(annual_test_table, "temperature_period_welch_test_year_level.csv")
cat("\nDECEMBER TEMPERATURE TREND\n")
print(temperature_trend_summary, row.names = FALSE)
cat("\nWELCH TESTS: 2000-2009 vs 2010-2018\n")
print(pooled_test_table, row.names = FALSE)
print(annual_test_table, row.names = FALSE)
cat("NOTE: The pooled test treats governorate-year rows as independent, although the same governorates recur over time. The year-level comparison is included as a sensitivity check.\n")

# 3.8 Correlation matrix and variable redundancy
correlation_variables <- c(
  "production_1000_qt", "temp_dec_c", "rain_oct_nov_mm", "sm_oct_nov",
  "rain_jan_mar_mm", "ndvi_mean", "vci", "vhi"
)
correlation_labels <- c(
  production_1000_qt = "Production", temp_dec_c = "Temp_Dec",
  rain_oct_nov_mm = "Rain_Autumn", sm_oct_nov = "Soil_Autumn",
  rain_jan_mar_mm = "Rain_Spring", ndvi_mean = "NDVI", vci = "VCI", vhi = "VHI"
)
correlation_data <- analysis_data %>% select(all_of(correlation_variables))
correlation_complete <- correlation_data[complete.cases(correlation_data), , drop = FALSE]
if (nrow(correlation_complete) < 3) {
  stop("Fewer than three complete observations are available for the correlation matrix.")
}
correlation_matrix <- cor(correlation_complete, use = "complete.obs", method = "pearson")
colnames(correlation_matrix) <- unname(correlation_labels[colnames(correlation_matrix)])
rownames(correlation_matrix) <- unname(correlation_labels[rownames(correlation_matrix)])
write.csv(correlation_matrix, file.path(OUTPUT_DIR, "pearson_correlation_matrix.csv"), row.names = TRUE)

correlation_long <- as.data.frame(as.table(correlation_matrix), stringsAsFactors = FALSE)
names(correlation_long) <- c("variable_x", "variable_y", "correlation")
correlation_long$variable_x <- factor(correlation_long$variable_x, levels = colnames(correlation_matrix))
correlation_long$variable_y <- factor(correlation_long$variable_y, levels = rev(rownames(correlation_matrix)))
p_correlation <- ggplot(correlation_long, aes(variable_x, variable_y, fill = correlation)) +
  geom_tile(color = "white", linewidth = 0.4) +
  geom_text(aes(label = sprintf("%.2f", correlation)), size = 3.2) +
  scale_fill_gradient2(low = "#3d78a0", mid = "white", high = "#b84a43", midpoint = 0,
                       limits = c(-1, 1), name = "Pearson\nr") +
  labs(title = "Correlation matrix and predictor redundancy",
       subtitle = paste0("Complete-case observations: n = ", nrow(correlation_complete)),
       x = NULL, y = NULL) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
save_plot(p_correlation, "12_correlation_matrix.png", 9, 8)

# 3.9 Normality and between-governorate production differences
shapiro_results <- analysis_data %>%
  group_by(governorate) %>%
  summarise(
    n = sum(is.finite(production_1000_qt)),
    test = list(safe_shapiro(production_1000_qt)),
    .groups = "drop"
  ) %>%
  mutate(
    W_statistic = vapply(test, function(x) unname(x["W_statistic"]), numeric(1)),
    p_value = vapply(test, function(x) unname(x["p_value"]), numeric(1)),
    reject_normality_05 = !is.na(p_value) & p_value < ALPHA
  ) %>%
  select(-test) %>%
  arrange(p_value)
write_table(shapiro_results, "shapiro_wilk_by_governorate.csv")
cat("\nSHAPIRO-WILK TEST BY GOVERNORATE\n")
print(shapiro_results, n = Inf)

all_production <- analysis_data$production_1000_qt
all_production <- all_production[is.finite(all_production)]
if (length(all_production) >= 3 && length(unique(all_production)) > 1) {
  p_histogram <- ggplot(data.frame(production_1000_qt = all_production), aes(production_1000_qt)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30,
                   fill = "#858585", color = "grey20", alpha = 0.85) +
    stat_function(fun = dnorm,
                  args = list(mean = mean(all_production), sd = sd(all_production)),
                  color = "firebrick", linewidth = 1) +
    labs(title = "Production distribution and theoretical normal curve",
         x = "Production (1,000 quintals)", y = "Density") +
    theme_minimal(base_size = 12)
  save_plot(p_histogram, "13_production_distribution_normal_curve.png", 8, 5.5)
}

kruskal_result <- tryCatch(
  kruskal.test(production_1000_qt ~ governorate, data = analysis_data),
  error = function(e) NULL
)
kruskal_table <- data.frame(
  test = "Kruskal-Wallis rank-sum test",
  statistic = if (!is.null(kruskal_result)) unname(kruskal_result$statistic) else NA_real_,
  df = if (!is.null(kruskal_result)) unname(kruskal_result$parameter) else NA_real_,
  p_value = if (!is.null(kruskal_result)) kruskal_result$p.value else NA_real_,
  n = sum(is.finite(analysis_data$production_1000_qt)),
  groups = n_distinct(analysis_data$governorate[is.finite(analysis_data$production_1000_qt)])
)
write_table(kruskal_table, "kruskal_wallis_governorate_test.csv")
cat("\nKRUSKAL-WALLIS TEST ACROSS GOVERNORATES\n")
if (!is.null(kruskal_result)) print(kruskal_result)

p_governorate_distribution <- ggplot(analysis_data,
                                     aes(x = reorder(governorate, production_1000_qt, FUN = median, na.rm = TRUE),
                                         y = production_1000_qt)) +
  geom_boxplot(fill = "#858585", color = "grey15", outlier.shape = NA, width = 0.65) +
  geom_jitter(width = 0.12, alpha = 0.45, size = 1.1) +
  coord_flip() +
  labs(title = "Durum-wheat production distribution by governorate",
       x = NULL, y = "Production (1,000 quintals)") +
  theme_minimal(base_size = 10)
save_plot(p_governorate_distribution, "14_production_distribution_by_governorate.png", 10, 9)

# Contrasting trajectories for the three leading producers highlighted in the report.
top_three_governorates <- c("Béja", "Jendouba", "Siliana")
top_three_data <- analysis_data %>%
  filter(as.character(governorate) %in% top_three_governorates)

p_top_three <- ggplot(top_three_data, aes(harvest_year, production_1000_qt)) +
  geom_line(color = "#526b78", linewidth = 0.8) +
  geom_point(color = "#283e4a", size = 1.8) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              color = "firebrick", linetype = "dashed", linewidth = 0.7) +
  facet_wrap(~governorate, ncol = 3, scales = "free_y") +
  scale_x_continuous(breaks = seq(START_YEAR, END_YEAR, by = 3)) +
  labs(title = "Contrasting production trajectories among leading governorates",
       x = "Harvest year", y = "Production (1,000 quintals)") +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(face = "bold"), panel.spacing = grid::unit(1.2, "lines"))
save_plot(p_top_three, "15_top_three_governorate_trends.png", 12, 5.5)

# Compact decision table corresponding to the report's exploratory variable-selection discussion.
variable_selection <- data.frame(
  variable = c("temp_dec_c", "sm_oct_nov", "rain_oct_nov_mm", "rain_jan_mar_mm", "ndvi_mean", "vci", "vhi"),
  exploratory_role = c(
    "December temperature; winter warming signal",
    "Autumn soil moisture; potentially non-linear response",
    "Autumn rainfall; compare with autumn soil moisture",
    "Winter-spring rainfall; Béja rainfall association",
    "Vegetation greenness",
    "Vegetation condition; compare redundancy with VHI",
    "Combined vegetation and thermal condition"
  ),
  report_design_decision = c("Retain", "Retain; standardize within governorate and inspect thresholds",
                             "Exclude from the modeling formula because of overlap with autumn soil moisture",
                             "Retain", "Retain", "Exclude from the final modeling formula because of overlap with VHI",
                             "Retain")
)
write_table(variable_selection, "exploratory_variable_selection_summary.csv")

cat("\n============================================================\n")
cat("EDA COMPLETE\n")
cat("============================================================\n")
cat("Tables saved to:", normalizePath(OUTPUT_DIR), "\n")
cat("Figures saved to:", normalizePath(PLOT_DIR), "\n")
cat("The script does not modify model_table.csv and does not delete statistical outliers or zero-production records.\n")
cat("Governorate polygon maps are not generated because model_table.csv contains tabular governorate labels, not polygon geometries.\n")
