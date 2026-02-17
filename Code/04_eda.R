# 04_eda.R
# Exploratory data analysis: PATTERNS AND CORRELATES OF DISPERSAL
#
# Analytical focus: Describe how dispersal (dispersal_mean) varies across ecology,
#   taxonomy, tag method, and conservation status. Identify confounders and data gaps.
#
# Run from project root. Prerequisites: 03_merge_data.R (outputs complete cases with CFAR)
#
# Structure: Data audit → Variable engineering → Descriptives → Tag methodology →
#            Dispersal distributions → Ecological correlates (incl. predictor correlation) →
#            Conservation lens → Clustering → Deliverables

library(tidyverse)
library(here)

# Satisfy lintr: dplyr NSE uses unquoted column names; sym from rlang (via dplyr)
utils::globalVariables(c("has_dispersal", "dispersal_mean", "n"))

# ---- Setup ----
dir.create(here("Figures"), showWarnings = FALSE)
dir_out <- here("ProcessedData", "analytical")
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

# IUCN Red List threat category colours (official)
iucn_colours <- c(
  "NA"  = "#C1B5A5",
  "NE"  = "#FFFFFF",
  "DD"  = "#D1D1C6",
  "LC"  = "#60C659",
  "NT"  = "#CCE226",
  "VU"  = "#F9E814",
  "EN"  = "#FC7F3F",
  "CR"  = "#D81E05",
  "RE"  = "#9B4F96",
  "EW"  = "#542344",
  "EX"  = "#000000"
)
fig_ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
fig_path <- function(num, name) file.path(here("Figures"), sprintf("%02d_%s_%s.png", num, name, fig_ts))
dat_raw <- read_csv(here("ProcessedData", "merged", "merged_dispersal.csv"), show_col_types = FALSE)

message("=== 1) DATA AUDIT ===")

# 1.1 Units of observation
n_row <- nrow(dat_raw)
n_unique <- n_distinct(dat_raw$ScientificName)
dup <- dat_raw %>%
  add_count(ScientificName) %>%
  filter(n > 1)
if (nrow(dup) > 0) {
  message("WARNING: ", nrow(dup), " duplicate ScientificName rows - keeping first per species")
  dat_raw <- dat_raw %>% distinct(ScientificName, .keep_all = TRUE)
}
dat_raw <- dat_raw %>% mutate(ScientificName = str_trim(ScientificName))
message("Analysing ", nrow(dat_raw), " unique species")

# 1.2 Missingness report
pct_miss <- function(x) round(100 * mean(is.na(x)), 1)
miss_report <- tibble(
  variable = names(dat_raw),
  n_missing = colSums(is.na(dat_raw)),
  pct_missing = map_dbl(dat_raw, pct_miss)
) %>% arrange(desc(pct_missing))
write_csv(miss_report, here("ProcessedData", "analytical", "01_missingness_report.csv"))
message("Missingness report saved to ProcessedData/analytical/01_missingness_report.csv")

# 1.3 Coverage map
dat_raw <- dat_raw %>%
  mutate(
    has_any_tag = !is.na(tag_type) | !is.na(Num_tags) | !is.na(MarkRecapt_tags) | !is.na(passive_tags) | !is.na(satellite_tags) |
      !is.na(MarkRecapt_mean) | !is.na(passive_mean) | !is.na(satellite_mean),
    has_dispersal = !is.na(dispersal_mean),
    has_life_history = !is.na(Length) | !is.na(LongevityWild),
    has_CFAR = !is.na(CFAR)
  )
coverage <- dat_raw %>%
  summarise(
    n_species = n(),
    with_any_tag = sum(has_any_tag, na.rm = TRUE),
    with_dispersal = sum(has_dispersal, na.rm = TRUE),
    with_CFAR = sum(has_CFAR, na.rm = TRUE),
    with_both = sum(has_dispersal & has_life_history, na.rm = TRUE),
    with_dispersal_and_CFAR = sum(has_dispersal & has_CFAR, na.rm = TRUE)
  )
write_csv(coverage, here("ProcessedData", "analytical", "02_coverage_summary.csv"))

# 1.4 Range and plausibility checks
range_checks <- list()
if ("Length" %in% names(dat_raw)) {
  range_checks$Length_ok <- sum(dat_raw$Length <= 0 | dat_raw$Length > 2000, na.rm = TRUE)
}
if ("LongevityWild" %in% names(dat_raw)) {
  range_checks$Longevity_ok <- sum(dat_raw$LongevityWild <= 0 | dat_raw$LongevityWild > 200, na.rm = TRUE)
}
if ("area" %in% names(dat_raw)) {
  range_checks$area_ok <- sum(dat_raw$area <= 0 | dat_raw$area > 1e9, na.rm = TRUE)
}
if ("CFAR" %in% names(dat_raw)) {
  range_checks$CFAR_ok <- sum(dat_raw$CFAR < 0 | dat_raw$CFAR > 10, na.rm = TRUE)
}
valid_iucn <- c("LC", "NT", "VU", "EN", "CR", "DD", "NE", "EX", "EW")
dat_raw <- dat_raw %>%
  mutate(
    code_valid = code %in% valid_iucn | is.na(code),
    iucn_threatened = code %in% c("VU", "EN", "CR"),
    iucn_dd = code == "DD"
  )

# ---- 2) VARIABLE ENGINEERING ----
message("=== 2) VARIABLE ENGINEERING ===")

dat <- dat_raw %>%
  mutate(
    PrimaryHabitat = str_trim(as.character(PrimaryHabitat)),
    PrimaryHabitat = if_else(PrimaryHabitat == "" | PrimaryHabitat == "NA", NA_character_, PrimaryHabitat),
    Habitat = str_trim(as.character(Habitat)),
    Habitat = if_else(Habitat == "" | Habitat == "NA", NA_character_, Habitat),
    Resilience = factor(Resilience,
      levels = c("Very low", "Low", "Medium", "High", "Very high"),
      ordered = TRUE, exclude = NULL
    ),
    code = factor(code, levels = c("LC", "NT", "VU", "EN", "CR", "DD", "NE"), exclude = NULL),
    # Method indicators: from tag_type (kernel) or MarkRecapt/passive/satellite columns
    has_markrecapt = coalesce(tag_type == "mark_recap", FALSE) | !is.na(MarkRecapt_tags) | !is.na(MarkRecapt_mean),
    has_passive = coalesce(tag_type == "passive", FALSE) | !is.na(passive_tags) | !is.na(passive_mean),
    has_satellite = coalesce(tag_type == "satellite", FALSE) | !is.na(satellite_tags) | !is.na(satellite_mean),
    n_methods_used = has_markrecapt + has_passive + has_satellite
  ) %>%
  mutate(
    primary_method = case_when(
      !is.na(tag_type) ~ tag_type,
      has_satellite & !has_markrecapt & !has_passive ~ "satellite",
      has_markrecapt & !has_satellite & !has_passive ~ "mark_recap",
      has_passive & !has_satellite & !has_markrecapt ~ "passive",
      has_satellite ~ "satellite",
      has_markrecapt ~ "mark_recap",
      has_passive ~ "passive",
      TRUE ~ NA_character_
    ),
    total_tags_est = coalesce(
      Num_tags,
      as.integer(rowSums(cbind(
        coalesce(MarkRecapt_tags, 0), coalesce(passive_tags, 0), coalesce(satellite_tags, 0)
      ), na.rm = TRUE))
    )
  ) %>%
  mutate(
    log_dispersal_mean = if_else(dispersal_mean > 0, log(dispersal_mean + 1), NA_real_),
    log_Length = if_else(Length > 0, log(Length), NA_real_),
    # Canonical area: area_km2 from habitat, else area_sqkm, else area
    area_km2 = coalesce(
      if ("area_km2" %in% names(.)) suppressWarnings(as.numeric(as.character(area_km2))) else NA_real_,
      if ("area_sqkm" %in% names(.)) suppressWarnings(as.numeric(as.character(area_sqkm))) else NA_real_,
      if ("area" %in% names(.)) as.numeric(area) else NA_real_
    ),
    log_area = if_else(!is.na(area_km2) & area_km2 > 0, log(area_km2 + 1), NA_real_),
    cv_dispersal = if_else(dispersal_mean > 0 & dispersal_sd >= 0,
      dispersal_sd / dispersal_mean, NA_real_
    )
  ) %>%
  mutate(
    # MaxLinearDimension_cm from habitat sheet = canonical body size; coerce to numeric
    MaxLinearDimension_cm = if ("MaxLinearDimension_cm" %in% names(.)) as.numeric(as.character(MaxLinearDimension_cm)) else NA_real_,
    log_MaxLinearDimension = if_else(!is.na(MaxLinearDimension_cm) & MaxLinearDimension_cm > 0, log(MaxLinearDimension_cm + 1), NA_real_)
  ) %>%
  mutate(
    # Parse DepthMax_m_text and DepthMin_m_text to numeric (e.g. "200-500" -> 500, "1000" -> 1000)
    DepthMax_m_num = if ("DepthMax_m_text" %in% names(.)) {
      suppressWarnings({
        nums <- stringr::str_extract_all(as.character(DepthMax_m_text), "[0-9]+")
        vapply(nums, function(x) if (length(x) > 0) max(as.numeric(x), na.rm = TRUE) else NA_real_, numeric(1))
      })
    } else NA_real_,
    DepthMin_m_num = if ("DepthMin_m_text" %in% names(.)) {
      suppressWarnings({
        nums <- stringr::str_extract_all(as.character(DepthMin_m_text), "[0-9]+")
        vapply(nums, function(x) if (length(x) > 0) min(as.numeric(x), na.rm = TRUE) else NA_real_, numeric(1))
      })
    } else NA_real_,
    # MedianDepth = DepthMax - DepthMin (from DepthMax_m_text, DepthMin_m_text)
    MedianDepth = if_else(!is.na(DepthMax_m_num) & !is.na(DepthMin_m_num), DepthMax_m_num - DepthMin_m_num, NA_real_)
  )

# ---- 3) COMPOSITION SUMMARIES ----
message("=== 3) DESCRIPTIVE SUMMARIES ===")

comp_order <- dat %>%
  count(order_name, sort = TRUE) %>%
  head(15)
comp_family <- dat %>%
  count(family_nam, sort = TRUE) %>%
  head(15)
comp_primary_hab <- dat %>% count(PrimaryHabitat, sort = TRUE)
comp_resil <- dat %>% count(Resilience, sort = TRUE)
comp_iucn <- dat %>% count(code, sort = TRUE)
write_csv(comp_order, here("ProcessedData", "analytical", "03_composition_order.csv"))
write_csv(comp_primary_hab, here("ProcessedData", "analytical", "04_composition_primary_habitat.csv"))
write_csv(comp_iucn, here("ProcessedData", "analytical", "05_composition_iucn.csv"))
# Habitat vars from 01 import (BodySizeClass, EcomorphotypeLevel1); PrimaryHabitat in 04
if ("BodySizeClass" %in% names(dat)) {
  write_csv(dat %>% count(BodySizeClass, sort = TRUE), here("ProcessedData", "analytical", "05b_composition_body_size.csv"))
}
if ("EcomorphotypeLevel1" %in% names(dat)) {
  write_csv(dat %>% count(EcomorphotypeLevel1, sort = TRUE), here("ProcessedData", "analytical", "05c_composition_ecomorphotype.csv"))
}
if ("Habitat" %in% names(dat)) {
  write_csv(dat %>% count(Habitat, sort = TRUE), here("ProcessedData", "analytical", "05d_composition_habitat.csv"))
}
if ("Endemic_lessthan149246" %in% names(dat)) {
  write_csv(dat %>% count(Endemic_lessthan149246, sort = TRUE), here("ProcessedData", "analytical", "05e_composition_endemic.csv"))
}
# Depth summary (numeric or categorical)
if ("DepthMin_m_num" %in% names(dat)) {
  if (is.numeric(dat$DepthMin_m_num)) {
    d_min <- dat %>%
      filter(!is.na(DepthMin_m_num)) %>%
      mutate(depth_min_bin = cut(DepthMin_m_num,
        breaks = c(-Inf, 50, 200, 500, 1000, Inf),
        labels = c("<50m", "50-200m", "200-500m", "500-1000m", ">1000m")
      )) %>%
      count(depth_min_bin, sort = TRUE)
    write_csv(d_min, here("ProcessedData", "analytical", "05f_composition_depth_min.csv"))
  } else {
    write_csv(dat %>% count(DepthMin_m_num, sort = TRUE), here("ProcessedData", "analytical", "05f_composition_depth_min.csv"))
  }
}
if ("DepthMax_m_num" %in% names(dat)) {
  if (is.numeric(dat$DepthMax_m_num)) {
    d_max <- dat %>%
      filter(!is.na(DepthMax_m_num)) %>%
      mutate(depth_max_bin = cut(DepthMax_m_num,
        breaks = c(-Inf, 200, 500, 1000, 2000, Inf),
        labels = c("<200m", "200-500m", "500-1000m", "1000-2000m", ">2000m")
      )) %>%
      count(depth_max_bin, sort = TRUE)
    write_csv(d_max, here("ProcessedData", "analytical", "05g_composition_depth_max.csv"))
  } else {
    write_csv(dat %>% count(DepthMax_m_num, sort = TRUE), here("ProcessedData", "analytical", "05g_composition_depth_max.csv"))
  }
}

# 3.2 Data availability bias
bias_cols <- c("Length", "LongevityWild", "PrimaryHabitat", "Habitat", "code")
if ("CFAR" %in% names(dat)) bias_cols <- c(bias_cols, "CFAR")
habitat_vars <- c(
  "PrimaryHabitat", "Habitat", "DepthMin_m_num", "DepthMax_m_num", "Endemic_lessthan149246",
  "MaxLinearDimension_cm", "BodySizeClass", "EcomorphotypeLevel1"
)
bias_cols <- c(bias_cols, intersect(habitat_vars, names(dat)))
bias_with <- dat %>%
  filter(has_dispersal) %>%
  select(any_of(bias_cols))
bias_without <- dat %>%
  filter(!has_dispersal) %>%
  select(any_of(bias_cols))
bias_summary <- bind_rows(
  bias_with %>% summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE))) %>%
    mutate(group = "with_dispersal"),
  bias_without %>% summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE))) %>%
    mutate(group = "without_dispersal")
)
write_csv(bias_summary, here("ProcessedData", "analytical", "06_data_availability_bias.csv"))

# ---- 4) TAG-METHODOLOGY EDA ----
# FOCUS: Method confounding — does tag type bias dispersal estimates?
message("=== 4) TAG-METHODOLOGY EDA ===")

method_freq <- dat %>%
  summarise(
    mark_recap = sum(has_markrecapt, na.rm = TRUE),
    passive = sum(has_passive, na.rm = TRUE),
    satellite = sum(has_satellite, na.rm = TRUE)
  ) %>%
  pivot_longer(everything(), names_to = "method", values_to = "n_species")
write_csv(method_freq, here("ProcessedData", "analytical", "07_tag_method_frequency.csv"))

# Consistency: tag_type vs method columns
dat <- dat %>% mutate(
  consistency_flag = case_when(
    is.na(primary_method) ~ NA_character_,
    primary_method == "mark_recap" & !has_markrecapt ~ "tag_type_markrecapt_but_no_data",
    primary_method == "passive" & !has_passive ~ "tag_type_passive_but_no_data",
    primary_method == "satellite" & !has_satellite ~ "tag_type_satellite_but_no_data",
    TRUE ~ "consistent"
  )
)
n_inconsistent <- sum(dat$consistency_flag != "consistent" & !is.na(dat$consistency_flag), na.rm = TRUE)
if (n_inconsistent > 0) message("WARNING: ", n_inconsistent, " species with method consistency flags")

# Fit summary
if ("fit" %in% names(dat)) {
  fit_summary <- dat %>%
    filter(has_dispersal) %>%
    count(fit, sort = TRUE)
  write_csv(fit_summary, here("ProcessedData", "analytical", "08_fit_summary.csv"))
}

# ---- 5) DISPERSAL DISTRIBUTIONS ----
# FOCUS: How does dispersal vary? Univariate + groupwise comparisons
message("=== 5) DISPERSAL DISTRIBUTIONS ===")

dat_disp <- dat %>% filter(has_dispersal)

# 5.1 Univariate (histogram + density/smoother)
p_disp_raw <- ggplot(dat_disp, aes(dispersal_mean)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "steelblue", alpha = 0.8) +
  geom_density(linewidth = 1, colour = "darkblue", alpha = 0.6) +
  scale_x_log10() +
  theme_minimal() +
  labs(title = "Distribution of dispersal_mean (km)", x = "Mean dispersal (km)")
ggsave(fig_path(1, "dispersal_histogram"), p_disp_raw, width = 8, height = 5, dpi = 150)

p_disp_log <- ggplot(dat_disp, aes(log_dispersal_mean)) +
  geom_histogram(aes(y = after_stat(density)), bins = 25, fill = "steelblue", alpha = 0.8) +
  geom_density(linewidth = 1, colour = "darkblue", alpha = 0.6) +
  theme_minimal() +
  labs(title = "Distribution of log(dispersal_mean+1)", x = "log(dispersal_mean + 1)")
ggsave(fig_path(2, "dispersal_log_histogram"), p_disp_log, width = 8, height = 5, dpi = 150)

# 5.2 Dispersal by groups
# nolint start: object_usage_linter.
group_dispersal <- function(d, grp) {
  d |>
    dplyr::filter(has_dispersal) |>
    dplyr::group_by(!!rlang::sym(grp)) |>
    dplyr::summarise(
      n = dplyr::n(),
      median = median(dispersal_mean, na.rm = TRUE),
      q25 = quantile(dispersal_mean, 0.25, na.rm = TRUE),
      q75 = quantile(dispersal_mean, 0.75, na.rm = TRUE), .groups = "drop"
    )
}
# nolint end
disp_by_primary_hab <- group_dispersal(dat, "PrimaryHabitat")
disp_by_order <- group_dispersal(dat, "order_name") %>% filter(n >= 3)
disp_by_code <- group_dispersal(dat, "code")
disp_by_method <- group_dispersal(dat, "primary_method")
write_csv(disp_by_primary_hab %>% filter(n >= 3), here("ProcessedData", "analytical", "09_dispersal_by_primary_habitat.csv"))
# Dispersal by habitat vars (from 01 import) when present
hv_files <- c(
  PrimaryHabitat = "primary_habitat", BodySizeClass = "body_size_class", EcomorphotypeLevel1 = "ecomorphotype",
  Habitat = "habitat", Endemic_lessthan149246 = "endemic", DepthMin_m_num = "depth_min", DepthMax_m_num = "depth_max"
)
for (hv in names(hv_files)) {
  if (hv %in% names(dat)) {
    dd <- group_dispersal(dat, hv) %>% filter(n >= 3)
    if (nrow(dd) > 0) {
      write_csv(dd, here("ProcessedData", "analytical", sprintf("09_dispersal_by_%s.csv", hv_files[hv])))
    }
  }
}
# CFAR: continuous - create quartiles for group comparison if available
if ("CFAR" %in% names(dat_disp) && sum(!is.na(dat_disp$CFAR)) >= 20) {
  dat_disp <- dat_disp %>% mutate(CFAR_quartile = factor(ntile(CFAR, 4), labels = c("Q1 (low)", "Q2", "Q3", "Q4 (high)")))
  disp_by_cfar <- dat_disp %>%
    filter(!is.na(CFAR_quartile)) %>%
    group_by(CFAR_quartile) %>%
    summarise(n = n(), median_disp = median(dispersal_mean), median_CFAR = median(CFAR), .groups = "drop")
  write_csv(disp_by_cfar, here("ProcessedData", "analytical", "09b_dispersal_by_cfar_quartile.csv"))
  p_cfar_q <- ggplot(
    dat_disp %>% filter(!is.na(CFAR_quartile)),
    aes(x = CFAR_quartile, y = dispersal_mean, fill = CFAR_quartile)
  ) +
    geom_boxplot(alpha = 0.7) +
    scale_y_log10() +
    theme_minimal() +
    theme(legend.position = "none") +
    labs(title = "Dispersal by CFAR quartile", x = "", y = "Mean dispersal (km)")
  ggsave(fig_path(10, "dispersal_by_cfar_quartile"), p_cfar_q, width = 8, height = 5, dpi = 150)
}
write_csv(disp_by_code, here("ProcessedData", "analytical", "10_dispersal_by_iucn.csv"))
write_csv(disp_by_method, here("ProcessedData", "analytical", "11_dispersal_by_method.csv"))

# Boxplots
p_habitat <- ggplot(
  dat_disp %>% filter(!is.na(Habitat)),
  aes(x = reorder(Habitat, dispersal_mean, median), y = dispersal_mean, fill = Habitat)
) +
  geom_boxplot(alpha = 0.7) +
  scale_y_log10() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  labs(title = "Dispersal by Habitat", x = "", y = "Mean dispersal (km)")
ggsave(fig_path(2, "dispersal_by_habitat"), p_habitat, width = 8, height = 5, dpi = 150)

p_primary_hab <- ggplot(
  dat_disp %>% filter(!is.na(PrimaryHabitat)),
  aes(x = reorder(PrimaryHabitat, dispersal_mean, median), y = dispersal_mean, fill = PrimaryHabitat)
) +
  geom_boxplot(alpha = 0.7) +
  scale_y_log10() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  labs(title = "Dispersal by PrimaryHabitat", x = "", y = "Mean dispersal (km)")
ggsave(fig_path(3, "dispersal_by_primary_habitat"), p_primary_hab, width = 8, height = 5, dpi = 150)

# Subset IUCN colours to levels present in data (avoids "No shared levels" scale warning)
code_levs <- levels(dat_disp$code)
iucn_sub <- iucn_colours[names(iucn_colours) %in% code_levs]
p_iucn <- ggplot(dat_disp, aes(x = code, y = dispersal_mean, fill = code)) +
  geom_boxplot(alpha = 0.7, colour = "grey30", linewidth = 0.4) +
  scale_y_log10() +
  theme_minimal() +
  scale_fill_manual(values = iucn_sub, na.value = "grey85", drop = FALSE) +
  theme(legend.position = "none") +
  labs(title = "Dispersal by IUCN status", x = "", y = "Mean dispersal (km)")
ggsave(fig_path(4, "dispersal_by_iucn"), p_iucn, width = 8, height = 5, dpi = 150)

p_method <- ggplot(
  dat_disp %>% filter(!is.na(primary_method)),
  aes(x = primary_method, y = dispersal_mean, fill = primary_method)
) +
  geom_boxplot(alpha = 0.7) +
  scale_y_log10() +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(title = "Dispersal by tag method", x = "", y = "Mean dispersal (km)")
ggsave(fig_path(5, "dispersal_by_method"), p_method, width = 8, height = 5, dpi = 150)

# Dispersal by Subclass (sharks vs rays)
if ("Subclass" %in% names(dat_disp) && sum(!is.na(dat_disp$Subclass)) >= 2) {
  disp_by_subclass <- dat_disp %>%
    filter(!is.na(Subclass)) %>%
    group_by(Subclass) %>%
    summarise(n = n(), median_disp = median(dispersal_mean), .groups = "drop")
  write_csv(disp_by_subclass, here("ProcessedData", "analytical", "09a_dispersal_by_subclass.csv"))
  p_subclass <- ggplot(
    dat_disp %>% filter(!is.na(Subclass)),
    aes(x = Subclass, y = dispersal_mean, fill = Subclass)
  ) +
    geom_boxplot(alpha = 0.7) +
    scale_y_log10() +
    theme_minimal() +
    theme(legend.position = "none") +
    labs(title = "Dispersal: sharks vs rays", x = "", y = "Mean dispersal (km)")
  ggsave(fig_path(5, "dispersal_by_subclass"), p_subclass, width = 8, height = 5, dpi = 150)
}

# 5.3 Bivariate plots of dispersal metrics (mean, sd, shape, scale) + correlation heatmap
disp_metrics <- c("dispersal_mean", "dispersal_sd", "shape", "scale")
disp_metrics_avail <- disp_metrics[disp_metrics %in% names(dat_disp)]
disp_metrics_numeric <- disp_metrics_avail[
  sapply(disp_metrics_avail, function(c) is.numeric(dat_disp[[c]]) && sum(!is.na(dat_disp[[c]])) >= 5)
]
if (length(disp_metrics_numeric) >= 2) {
  disp_biv <- dat_disp %>%
    select(any_of(disp_metrics_numeric)) %>%
    na.omit()
  if (nrow(disp_biv) >= 5) {
    # Pairwise scatter plots (mean vs sd, mean vs shape, mean vs scale, sd vs shape, etc.)
    pairs_list <- list()
    idx <- 0
    for (i in seq_along(disp_metrics_numeric)) {
      for (j in seq_along(disp_metrics_numeric)) {
        if (i < j) {
          idx <- idx + 1
          xvar <- disp_metrics_numeric[i]
          yvar <- disp_metrics_numeric[j]
          df_plot <- dat_disp %>% filter(.data[[xvar]] > 0, .data[[yvar]] > 0)
          p_biv <- ggplot(df_plot, aes(x = .data[[xvar]], y = .data[[yvar]])) +
            geom_point(alpha = 0.7, colour = "steelblue") +
            geom_smooth(method = "lm", se = TRUE, colour = "darkblue", linewidth = 0.8) +
            scale_x_log10() +
            scale_y_log10() +
            theme_minimal() +
            labs(title = paste(yvar, "vs", xvar), x = xvar, y = yvar)
          ggsave(fig_path(18 + idx, paste0("dispersal_biv_", xvar, "_", yvar)),
            p_biv,
            width = 7, height = 6, dpi = 150
          )
        }
      }
    }
    # Correlation heatmap of dispersal metrics
    cor_disp <- cor(disp_biv, use = "pairwise.complete.obs")
    cor_disp_long <- as.data.frame.table(cor_disp) %>%
      as_tibble() %>%
      rename(var1 = Var1, var2 = Var2, r = Freq) %>%
      mutate(r = round(r, 2))
    p_disp_cor <- ggplot(cor_disp_long, aes(var1, var2, fill = r)) +
      geom_tile() +
      geom_text(aes(label = r), size = 4) +
      scale_fill_gradient2(low = "steelblue", mid = "white", high = "coral2", midpoint = 0, limits = c(-1, 1)) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "right") +
      labs(title = "Correlation of dispersal metrics (mean, sd, shape, scale)", x = "", y = "", fill = "r")
    ggsave(fig_path(25, "dispersal_metrics_correlation"), p_disp_cor, width = 8, height = 6, dpi = 150)
    write_csv(cor_disp_long, here("ProcessedData", "analytical", "14c_dispersal_metrics_correlation.csv"))
    message("Dispersal metrics bivariate plots and correlation heatmap saved")
  }
}

# Top/bottom species
habitat_cols <- c(
  "PrimaryHabitat", "Habitat", "BodySizeClass", "EcomorphotypeLevel1", "MaxLinearDimension_cm",
  "DepthMin_m_num", "DepthMax_m_num", "Endemic_lessthan149246"
)
top_disp <- dat_disp %>%
  arrange(desc(dispersal_mean)) %>%
  head(10) %>%
  select(ScientificName, dispersal_mean, dispersal_sd, PrimaryHabitat, Habitat, code, any_of("CFAR"), any_of(habitat_cols))
bot_disp <- dat_disp %>%
  arrange(dispersal_mean) %>%
  head(10) %>%
  select(ScientificName, dispersal_mean, dispersal_sd, PrimaryHabitat, Habitat, code, any_of("CFAR"), any_of(habitat_cols))
write_csv(top_disp, here("ProcessedData", "analytical", "12_top10_dispersal.csv"))
write_csv(bot_disp, here("ProcessedData", "analytical", "13_bottom10_dispersal.csv"))

# ---- 6) ECOLOGICAL CORRELATES (BIVARIATE) ----
# FOCUS: Which variables correlate with dispersal? Size, area, CFAR
message("=== 6) ECOLOGICAL CORRELATES ===")

# 6.1 Bivariate screening — MaxLinearDimension_cm from habitat sheet = canonical body size
body_size_var <- "log_MaxLinearDimension"
body_size_label <- "log(MaxLinearDimension_cm+1)"
n_body <- sum(!is.na(dat_disp$log_MaxLinearDimension) & !is.na(dat_disp$log_dispersal_mean))
if (n_body < 3 && sum(!is.na(dat_disp$log_Length) & !is.na(dat_disp$log_dispersal_mean)) >= 3) {
  body_size_var <- "log_Length"
  body_size_label <- "log(Length)"
  n_body <- sum(!is.na(dat_disp$log_Length) & !is.na(dat_disp$log_dispersal_mean))
}
p_len <- ggplot(dat_disp, aes(x = .data[[body_size_var]], y = log_dispersal_mean, color = PrimaryHabitat)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.5) +
  theme_minimal() +
  labs(title = paste0("log(dispersal) vs ", body_size_label), x = body_size_label, y = "log(dispersal+1)")
ggsave(fig_path(6, "dispersal_vs_length"), p_len, width = 8, height = 5, dpi = 150)

if ("area_km2" %in% names(dat_disp) && sum(!is.na(dat_disp$area_km2) & dat_disp$area_km2 > 0) >= 3) {
  p_area <- ggplot(dat_disp %>% filter(!is.na(log_area)),
    aes(x = log_area, y = log_dispersal_mean, color = PrimaryHabitat)) +
    geom_point(alpha = 0.6) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.5) +
    theme_minimal() +
    labs(title = "log(dispersal) vs log(IUCN range area)", x = "log(IUCN range area)", y = "log(dispersal+1)")
  ggsave(fig_path(8, "dispersal_vs_area"), p_area, width = 8, height = 5, dpi = 150)
}

# Dispersal vs CFAR (bivariate)
if ("CFAR" %in% names(dat_disp) && sum(!is.na(dat_disp$CFAR)) >= 15) {
  p_cfar_biv <- ggplot(dat_disp, aes(x = CFAR, y = log_dispersal_mean, color = PrimaryHabitat)) +
    geom_point(alpha = 0.6) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.5) +
    theme_minimal() +
    labs(title = "log(dispersal) vs CFAR", x = "CFAR", y = "log(dispersal+1)")
  ggsave(fig_path(11, "dispersal_vs_cfar_bivariate"), p_cfar_biv, width = 8, height = 5, dpi = 150)
}

# Dispersal vs MaxLinearDimension_cm (ecological bivariate)
if ("MaxLinearDimension_cm" %in% names(dat_disp) && sum(!is.na(dat_disp$MaxLinearDimension_cm) & dat_disp$MaxLinearDimension_cm > 0) >= 3 &&
  is.numeric(dat_disp$MaxLinearDimension_cm)) {
  p_mld <- ggplot(dat_disp %>% filter(!is.na(MaxLinearDimension_cm), MaxLinearDimension_cm > 0),
    aes(x = log(MaxLinearDimension_cm + 1), y = log_dispersal_mean, color = PrimaryHabitat)) +
    geom_point(alpha = 0.6) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.5) +
    theme_minimal() +
    labs(
      title = "log(dispersal) vs log(MaxLinearDimension_cm+1)",
      x = "log(MaxLinearDimension_cm + 1)", y = "log(dispersal+1)"
    )
  ggsave(fig_path(13, "dispersal_vs_max_linear_dimension"), p_mld, width = 8, height = 5, dpi = 150)
}

# Dispersal vs depth (when numeric; DepthMax_m_num parsed from DepthMax_m_text)
if ("DepthMax_m_num" %in% names(dat_disp) && is.numeric(dat_disp$DepthMax_m_num) &&
  sum(!is.na(dat_disp$DepthMax_m_num) & dat_disp$DepthMax_m_num > 0) >= 3) {
  p_depth <- ggplot(dat_disp %>% filter(!is.na(DepthMax_m_num), DepthMax_m_num > 0),
    aes(x = log(DepthMax_m_num + 1), y = log_dispersal_mean, color = PrimaryHabitat)) +
    geom_point(alpha = 0.6) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.5) +
    theme_minimal() +
    labs(
      title = "log(dispersal) vs log(DepthMax_m+1)",
      x = "log(DepthMax_m + 1)", y = "log(dispersal+1)"
    )
  ggsave(fig_path(14, "dispersal_vs_depth_max"), p_depth, width = 8, height = 5, dpi = 150)
}

# 6.2 Cross-correlation of numeric predictors (screens multicollinearity for modelling)
# Explicitly exclude Vulnerability; include ecological vars when available
cor_vars <- c("log_Length", "log_dispersal_mean")
if ("log_area" %in% names(dat_disp) && sum(!is.na(dat_disp$log_area)) >= 3) cor_vars <- c(cor_vars, "log_area")
if ("CFAR" %in% names(dat_disp) && sum(!is.na(dat_disp$CFAR)) >= 15) cor_vars <- c(cor_vars, "CFAR")
if ("MaxLinearDimension_cm" %in% names(dat_disp) && is.numeric(dat_disp$MaxLinearDimension_cm) &&
  sum(!is.na(dat_disp$MaxLinearDimension_cm)) >= 10) {
  cor_vars <- c(cor_vars, "MaxLinearDimension_cm")
}
if ("DepthMin_m_num" %in% names(dat_disp) && sum(!is.na(dat_disp$DepthMin_m_num)) >= 10) {
  cor_vars <- c(cor_vars, "DepthMin_num")
}
if ("DepthMax_m_num" %in% names(dat_disp) && sum(!is.na(dat_disp$DepthMax_m_num)) >= 10) {
  cor_vars <- c(cor_vars, "DepthMax_num")
}
cor_vars <- setdiff(cor_vars, "Vulnerability")
# Build correlation df: coerce logical depth to numeric 0/1 when needed
cor_df <- dat_disp
if ("DepthMin_m_num" %in% names(cor_df) && "DepthMin_num" %in% cor_vars) {
  cor_df <- cor_df %>% mutate(DepthMin_num = as.numeric(DepthMin_m_num))
}
if ("DepthMax_m_num" %in% names(cor_df) && "DepthMax_num" %in% cor_vars) {
  cor_df <- cor_df %>% mutate(DepthMax_num = as.numeric(DepthMax_m_num))
}
cor_df <- cor_df %>%
  select(any_of(cor_vars)) %>%
  na.omit()
# Drop zero-variance columns (e.g. constant depth flags) to avoid NA in cor()
cor_sds <- cor_df %>% summarise(across(everything(), ~ sd(.x, na.rm = TRUE)))
cor_vars_valid <- names(cor_sds)[which(as.vector(cor_sds > 0))]
cor_vars_valid <- cor_vars_valid[!is.na(cor_vars_valid)]
cor_df <- cor_df %>% select(any_of(cor_vars_valid))
if (nrow(cor_df) >= 10 && ncol(cor_df) >= 2) {
  cor_mat <- cor(cor_df)
  levs <- colnames(cor_mat)
  cor_long <- as.data.frame.table(cor_mat) %>%
    as_tibble() %>%
    rename(var1 = Var1, var2 = Var2, r = Freq) %>%
    mutate(r = round(r, 2)) %>%
    filter(match(as.character(var2), levs) >= match(as.character(var1), levs))
  write_csv(cor_long, here("ProcessedData", "analytical", "14b_predictor_correlation.csv"))
  p_cor <- ggplot(cor_long, aes(var1, var2, fill = r)) +
    geom_tile() +
    geom_text(aes(label = r), size = 3.5) +
    scale_fill_gradient2(low = "steelblue", mid = "white", high = "coral2", midpoint = 0, limits = c(-1, 1)) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "right") +
    labs(title = "Predictor correlation matrix", x = "", y = "", fill = "r")
  ggsave(fig_path(12, "predictor_correlation"), p_cor, width = 8, height = 6, dpi = 150)
  message("Predictor correlation saved to ProcessedData/analytical/14b_predictor_correlation.csv")
}

# 6.3 Method confounding
method_eco <- dat_disp %>%
  filter(!is.na(primary_method)) %>%
  group_by(primary_method) %>%
  summarise(
    n = n(), mean_Length = mean(Length, na.rm = TRUE),
    n_primary_hab = sum(!is.na(PrimaryHabitat)),
    mean_CFAR = if ("CFAR" %in% names(dat_disp)) mean(CFAR, na.rm = TRUE) else NA_real_,
    .groups = "drop"
  )
write_csv(method_eco, here("ProcessedData", "analytical", "14_method_ecology_summary.csv"))

# ---- 7) EXPLORATORY MODELS ----
# FOCUS: Initial model of dispersal ~ ecology + method (family random effect)
message("=== 7) EXPLORATORY MODELS ===")
if (requireNamespace("lme4", quietly = TRUE)) {
  dat_mod <- dat_disp %>%
    filter(!is.na(log_dispersal_mean) & !is.na(log_Length) & !is.na(PrimaryHabitat) & !is.na(primary_method))
  if (nrow(dat_mod) >= 20) {
    m1 <- lme4::lmer(log_dispersal_mean ~ log_Length + PrimaryHabitat + primary_method +
      (1 | family_nam), data = dat_mod, REML = TRUE)
    capture.output(summary(m1), file = here("ProcessedData", "analytical", "15_exploratory_model_summary.txt"))
    message("Exploratory model saved to ProcessedData/analytical/15_exploratory_model_summary.txt")
  }
}

# ---- 8) CONSERVATION LENS ----
message("=== 8) CONSERVATION LENS ===")

# 8.1 Threatened vs non-threatened
threat_compare <- dat_disp %>%
  mutate(threatened = iucn_threatened) %>%
  group_by(threatened) %>%
  summarise(n = n(), median_disp = median(dispersal_mean), .groups = "drop")
write_csv(threat_compare, here("ProcessedData", "analytical", "16_threatened_vs_nonthreatened.csv"))

threat_fill <- c("FALSE" = unname(iucn_colours["LC"]), "TRUE" = unname(iucn_colours["CR"]))
p_threat <- ggplot(
  dat_disp %>% filter(!is.na(iucn_threatened)),
  aes(
    x = factor(iucn_threatened, labels = c("Non-threatened", "Threatened")),
    y = dispersal_mean, fill = factor(iucn_threatened, levels = c(FALSE, TRUE), labels = c("FALSE", "TRUE"))
  )
) +
  geom_boxplot(alpha = 0.7) +
  scale_y_log10() +
  theme_minimal() +
  scale_fill_manual(values = threat_fill, na.value = "grey85") +
  theme(legend.position = "none") +
  labs(title = "Dispersal: threatened vs non-threatened", x = "", y = "Mean dispersal (km)")
ggsave(fig_path(9, "dispersal_threatened_vs_nonthreatened"), p_threat, width = 7, height = 5, dpi = 150)

# 8.2 DD species profile
dd_profile <- dat %>%
  filter(iucn_dd) %>%
  summarise(n = n(), with_dispersal = sum(has_dispersal), with_tags = sum(has_any_tag))
dd_by_order <- dat %>%
  filter(iucn_dd) %>%
  count(order_name, sort = TRUE)
dd_priority <- dat %>%
  filter(iucn_dd & !has_dispersal) %>%
  filter(Length > 100 | Resilience %in% c("Very low", "Low")) %>%
  select(
    ScientificName, Length, Resilience, PrimaryHabitat, Habitat, any_of("CFAR"),
    any_of(c(
      "PrimaryHabitat", "Habitat", "BodySizeClass", "EcomorphotypeLevel1", "MaxLinearDimension_cm",
      "DepthMin_m_num", "DepthMax_m_num", "Endemic_lessthan149246"
    ))
  )
write_csv(dd_profile, here("ProcessedData", "analytical", "17_dd_species_profile.csv"))
write_csv(dd_priority, here("ProcessedData", "analytical", "18_dd_priority_species.csv"))

# ---- 9) MULTIVARIATE CLUSTERING ----
message("=== 9) MULTIVARIATE CLUSTERING ===")
if (nrow(dat_disp) >= 20) {
  clust_df <- dat_disp %>%
    select(
      ScientificName, dispersal_mean, Length, area, any_of("CFAR"), PrimaryHabitat, Habitat, code, primary_method,
      any_of(c(
        "PrimaryHabitat", "Habitat", "MaxLinearDimension_cm", "BodySizeClass", "EcomorphotypeLevel1",
        "DepthMin_m_num", "DepthMax_m_num", "Endemic_lessthan149246"
      ))
    ) %>%
    drop_na(dispersal_mean, Length)
  clust_vars <- c("dispersal_mean", "Length")
  if ("area_km2" %in% names(clust_df) && sum(!is.na(clust_df$area_km2) & clust_df$area_km2 > 0) >= 3) clust_vars <- c(clust_vars, "area_km2")
  if (sum(!is.na(clust_df$CFAR)) >= 15) clust_vars <- c(clust_vars, "CFAR")
  if ("MaxLinearDimension_cm" %in% names(clust_df) && is.numeric(clust_df$MaxLinearDimension_cm) &&
    sum(!is.na(clust_df$MaxLinearDimension_cm)) >= 10) {
    clust_vars <- c(clust_vars, "MaxLinearDimension_cm")
  }
  if ("DepthMin_m_num" %in% names(clust_df) && is.numeric(clust_df$DepthMin_m_num) &&
    sum(!is.na(clust_df$DepthMin_m_num)) >= 10) {
    clust_vars <- c(clust_vars, "DepthMin_m_num")
  }
  if ("DepthMax_m_num" %in% names(clust_df) && is.numeric(clust_df$DepthMax_m_num) &&
    sum(!is.na(clust_df$DepthMax_m_num)) >= 10) {
    clust_vars <- c(clust_vars, "DepthMax_m_num")
  }
  clust_df <- clust_df %>% drop_na(any_of(clust_vars))
  if (nrow(clust_df) >= 15) {
    clust_scaled <- clust_df %>% mutate(across(all_of(clust_vars), ~ scale(.x)[, 1]))
    clust_mat <- clust_scaled %>%
      select(all_of(clust_vars)) %>%
      as.matrix()

    # 9.1 K-means (k=3)
    km <- kmeans(clust_mat, centers = 3, nstart = 25)
    clust_out <- clust_df %>% mutate(cluster = factor(km$cluster))
    clust_summary <- clust_out %>%
      group_by(cluster) %>%
      summarise(
        n = n(), median_disp = median(dispersal_mean),
        median_length = median(Length, na.rm = TRUE),
        dominant_primary_hab = names(which.max(table(na.omit(PrimaryHabitat)))),
        .groups = "drop"
      )
    write_csv(clust_out, here("ProcessedData", "analytical", "20_cluster_membership.csv"))
    write_csv(clust_summary, here("ProcessedData", "analytical", "21_cluster_summary.csv"))

    # 9.2 Cluster ecological profile (composition of habitat vars per cluster)
    clust_profile_list <- list()
    for (hv in c("PrimaryHabitat", "Habitat", "BodySizeClass", "EcomorphotypeLevel1")) {
      if (hv %in% names(clust_out)) {
        prof <- clust_out %>%
          filter(!is.na(.data[[hv]])) %>%
          count(cluster, .data[[hv]], name = "n_species") %>%
          mutate(variable = hv) %>%
          rename(category = 2)
        clust_profile_list[[hv]] <- prof
      }
    }
    if (length(clust_profile_list) > 0) {
      clust_profile <- bind_rows(clust_profile_list)
      write_csv(clust_profile, here("ProcessedData", "analytical", "21b_cluster_ecological_profile.csv"))
    }

    # 9.3 Elbow plot (within-cluster SS vs k)
    k_range <- 2:min(8, nrow(clust_mat) %/% 5)
    wss <- sapply(k_range, function(k) kmeans(clust_mat, centers = k, nstart = 15)$tot.withinss)
    elbow_df <- tibble(k = k_range, tot_withinss = wss)
    write_csv(elbow_df, here("ProcessedData", "analytical", "21c_cluster_elbow.csv"))
    p_elbow <- ggplot(elbow_df, aes(x = k, y = tot_withinss)) +
      geom_line(linewidth = 1) +
      geom_point(size = 3) +
      theme_minimal() +
      labs(title = "Elbow plot: choose k for k-means", x = "Number of clusters (k)", y = "Within-cluster SS")
    ggsave(fig_path(15, "cluster_elbow"), p_elbow, width = 7, height = 5, dpi = 150)

    # 9.4 Hierarchical clustering dendrogram (optional: requires ggdendro)
    hc <- hclust(dist(clust_mat), method = "ward.D2")
    if (requireNamespace("ggdendro", quietly = TRUE)) {
      p_dendro <- ggdendro::ggdendrogram(hc, rotate = FALSE, theme_dendro = FALSE) +
        theme_minimal() + labs(
          title = "Hierarchical clustering (Ward.D2) dendrogram",
          subtitle = paste("Variables:", paste(clust_vars, collapse = ", "))
        )
      ggsave(fig_path(16, "cluster_dendrogram"), p_dendro, width = 10, height = 5, dpi = 150)
    } else {
      dend_path <- fig_path(16, "cluster_dendrogram")
      png(dend_path, width = 800, height = 400, res = 120)
      plot(hc, main = "Hierarchical clustering (Ward.D2)", xlab = "", sub = "")
      dev.off()
    }

    # 9.5 Dispersal by cluster boxplot
    p_clust_disp <- ggplot(clust_out, aes(x = cluster, y = dispersal_mean, fill = cluster)) +
      geom_boxplot(alpha = 0.7) +
      scale_y_log10() +
      theme_minimal() +
      theme(legend.position = "none") +
      labs(title = "Dispersal by cluster", x = "Cluster", y = "Mean dispersal (km)")
    ggsave(fig_path(17, "dispersal_by_cluster"), p_clust_disp, width = 8, height = 5, dpi = 150)

    message("Clusters saved to ProcessedData/analytical/20-21*.csv; figures 15-17 saved")
  }
}

# ---- 10) DATA DICTIONARY ----
message("=== 10) DELIVERABLES ===")
dict <- tibble(
  variable = c(
    "ScientificName", "PrimaryHabitat", "Habitat", "code", "Length", "LongevityWild",
    "Resilience", "area", "CFAR", "dispersal_mean", "dispersal_sd",
    "tag_type", "fit", "Num_tags", "has_markrecapt", "has_passive", "has_satellite",
    "primary_method", "n_methods_used", "cv_dispersal", "log_dispersal_mean",
    "iucn_threatened", "iucn_dd", "has_CFAR",
    "DepthMin_m_num", "DepthMax_m_num", "MedianDepth", "Endemic_lessthan149246",
    "MaxLinearDimension_cm", "BodySizeClass", "EcomorphotypeLevel1"
  ),
  description = c(
    "Species binomial",
    "Primary habitat (e.g. benthic, pelagic-oceanic, reef-associated)",
    "Detailed habitat category (01 import)",
    "IUCN Red List code (LC/NT/VU/EN/CR/DD)",
    "Max length (cm)",
    "Longevity in wild (years)",
    "Resilience (Very low to Very high)",
    "Range area from IUCN",
    "CFAR index from shark-CFAR-journey",
    "Fitted mean dispersal (km)",
    "Fitted SD dispersal (km)",
    "Primary tag type used",
    "Distribution fit (e.g. gamma)",
    "Total number of tags",
    "Has mark-recapture data",
    "Has passive tag data",
    "Has satellite tag data",
    "Inferred primary method",
    "Number of methods with data",
    "CV = sd/mean",
    "log(dispersal_mean+1)",
    "VU/EN/CR",
    "Data Deficient",
    "Has CFAR value",
    "Depth min (m)",
    "Depth max (m)",
    "DepthMax - DepthMin (m)",
    "Endemic flag (01 import)",
    "Max linear dimension cm (01 import)",
    "Body size class (01 import)",
    "Ecomorphotype level 1 (01 import)"
  ),
  type = c(
    "character", "character", "character", "factor", "numeric", "numeric",
    "ordered", "numeric", "numeric", "numeric", "numeric", "character", "character", "numeric",
    "logical", "logical", "logical", "character", "integer", "numeric", "numeric",
    "logical", "logical", "logical",
    "numeric", "numeric", "numeric", "character", "numeric", "character", "character"
  )
)
write_csv(dict, here("ProcessedData", "analytical", "00_data_dictionary.csv"))

# Save clean analytic dataset
write_csv(dat, here("ProcessedData", "analytical", "analytic_dataset.csv"))
message("Clean analytic dataset saved to ProcessedData/analytical/analytic_dataset.csv")

# ---- 11) LIMITATIONS ----
n_with_disp <- sum(dat$has_dispersal, na.rm = TRUE)
n_total <- nrow(dat)
pct_disp <- round(100 * n_with_disp / n_total, 0)
limitations <- sprintf("
LIMITATIONS (auto-generated from EDA run):
- Merge: complete-case CFAR only; N=%d species; of these, N=%d have dispersal estimates (~%s%%)
- Method confounding: satellite vs mark-recapture vs passive may differ systematically by ecology
- primary_method: inferred when multiple tag types present; may misclassify mixed-method species
- Missingness: LongevityWild ~89%% missing; Length ~11%%; dispersal ~89%% (shapes model sample size)
- IUCN: from habitat (GSTPRLCategory) when available
- CFAR: from shark-CFAR-journey CFARdata_240822; coverage fixed by complete-case merge
See reports/ISSUES.md for full details.
", n_total, n_with_disp, pct_disp)
writeLines(trimws(limitations), here("ProcessedData", "analytical", "19_limitations.txt"))
message("Limitations saved to ProcessedData/analytical/19_limitations.txt")

message("\n=== EDA COMPLETE ===")
message("Figures saved to Figures/ with format: NN_name_", fig_ts, ".png")
message("Outputs: ProcessedData/analytical/ (tables, analytic dataset, dictionary) + Figures/ (plots)")
