# 05_mixed_effects_model.R
# Mixed effects models: CORRELATES OF DISPERSAL
#
# Analytical focus: Quantify how log(dispersal) associates with ecology (habitat, size),
#   methodology (tag type), and conservation (CFAR). Control for
#   methodological confounding; account for taxonomic non-independence.
#
# Run from project root. Prerequisites: 04_eda.R (produces analytic_dataset.csv)
#
# =============================================================================
# L MER MODEL GUIDANCE
# =============================================================================
#
# OUTCOME: log(dispersal_mean + 1) -- right-skewed distances; log improves normality
#
# FIXED EFFECTS (include based on EDA & hypotheses):
#
#   1. log(Length)      -- STRONG: larger species disperse farther (EDC exploratory model)
#   2. PrimaryHabitat  -- habitat type from habitat sheet; pelagic-oceanic typically higher dispersal
#   3. primary_method  -- CRITICAL: tag method affects estimates (passive/satellite < mark_recap)
#                         ALWAYS random effect: (1 | primary_method); never fixed
#   4. CFAR            -- conservation/risk index from shark-CFAR-journey
#   5. code (IUCN)     -- optional; threatened vs not
#   6. area            -- optional; range size; log-transform if used
#
# RANDOM EFFECTS:
#
#   - (1 | primary_method) -- tag method as random; controls methodological confounding
#
# RECOMMENDED BASE MODEL:
#
#   log_dispersal ~ log(Length) + PrimaryHabitat + (1 | primary_method)
#
# ALTERNATIVES:
#
#   - Minimal:  log_dispersal ~ log(Length) + (1 | primary_method)
#   - + CFAR:   add scale(CFAR) — all analysis species have CFAR (complete-case merge)
#   - Full:     add code (threatened indicator) if desired
#   - If singular: drop random effect → lm() for inference on fixed effects (no method term)
#
# DIAGNOSTICS:
#
#   - Check singular fit: random effect variance = 0 means drop that term
#   - Residuals vs fitted; qqnorm; scale-location
#   - VIF: performance::check_collinearity (VIF > 5 moderate, > 10 severe)
#   - Influence: dfbeta, cooks.distance (use influence.ME or performance::check_model)
#
# =============================================================================

library(tidyverse)
library(lme4)
library(ggplot2)
library(here)

# Setup
dir.create(here("Figures"), showWarnings = FALSE)
fig_ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
fig_path <- function(num, name) file.path(here("Figures"), sprintf("%02d_%s_%s.png", num, name, fig_ts))

# Use analytic dataset (has primary_method, deduped)
dat <- read_csv(here("ProcessedData", "analytical", "analytic_dataset.csv"), show_col_types = FALSE) %>%
  filter(has_dispersal, !is.na(log_dispersal_mean), !is.na(primary_method))
# Full models require Length, PrimaryHabitat; use method-only when absent
use_full <- nrow(dat) >= 15 && sum(!is.na(dat$log_Length)) >= 10 &&
  sum(!is.na(dat$PrimaryHabitat)) >= 5
if (!use_full) message("Length/PrimaryHabitat sparse; fitting method-only models (n=", nrow(dat), ")")

# ---- Model 1: Full (ecology + random method + random family) or method-only fallback ----
if (use_full) {
  m1 <- lmer(log_dispersal_mean ~ log_Length + PrimaryHabitat +
    (1 | primary_method), data = dat, REML = TRUE)
  if (inherits(m1, "lmerMod") && isSingular(m1)) {
    message("Model 1 singular; fitting fixed-effects only (no method)")
    m1 <- lm(log_dispersal_mean ~ log_Length + PrimaryHabitat, data = dat)
  }
} else {
  m1 <- lmer(log_dispersal_mean ~ 1 + (1 | primary_method), data = dat, REML = TRUE)
  if (inherits(m1, "lmerMod") && isSingular(m1)) {
    m1 <- lm(log_dispersal_mean ~ 1, data = dat)
  }
}

# ---- Model 2: Minimal (size + random method + random family) or method-only ----
if (use_full) {
  m2 <- lmer(log_dispersal_mean ~ log_Length + (1 | primary_method),
    data = dat, REML = TRUE
  )
  if (inherits(m2, "lmerMod") && isSingular(m2)) {
    m2 <- lm(log_dispersal_mean ~ log_Length, data = dat)
  }
} else {
  m2 <- lmer(log_dispersal_mean ~ 1 + (1 | primary_method), data = dat, REML = TRUE)
  if (inherits(m2, "lmerMod") && isSingular(m2)) {
    m2 <- lm(log_dispersal_mean ~ 1, data = dat)
  }
}

# ---- Model 3: Full + CFAR (when sufficient CFAR data) ----
dat_cfar <- dat %>% filter(!is.na(CFAR))
fit_m3 <- FALSE
if (nrow(dat_cfar) >= 30) {
  if (use_full) {
    m3 <- lmer(log_dispersal_mean ~ log_Length + PrimaryHabitat + scale(CFAR) +
      (1 | primary_method), data = dat_cfar, REML = TRUE)
    if (inherits(m3, "lmerMod") && isSingular(m3)) {
      m3 <- lm(log_dispersal_mean ~ log_Length + PrimaryHabitat + scale(CFAR), data = dat_cfar)
    }
    fit_m3 <- TRUE
  } else {
    m3 <- lmer(log_dispersal_mean ~ scale(CFAR) + (1 | primary_method), data = dat_cfar, REML = TRUE)
    if (inherits(m3, "lmerMod") && isSingular(m3)) {
      m3 <- lm(log_dispersal_mean ~ scale(CFAR), data = dat_cfar)
    }
    fit_m3 <- TRUE
  }
}

# ---- Model 4: Full + habitat vars (BodySizeClass or MaxLinearDimension when available) ----
fit_m4 <- FALSE
if (use_full && "BodySizeClass" %in% names(dat)) {
  dat_bs <- dat %>% filter(!is.na(BodySizeClass))
  n_levels <- n_distinct(na.omit(dat_bs$BodySizeClass))
  if (nrow(dat_bs) >= 30 && n_levels >= 2 && n_levels <= 6) {
    m4 <- lmer(log_dispersal_mean ~ log_Length + PrimaryHabitat + BodySizeClass +
      (1 | primary_method), data = dat_bs, REML = TRUE)
    if (inherits(m4, "lmerMod") && isSingular(m4)) {
      m4 <- lm(log_dispersal_mean ~ log_Length + PrimaryHabitat + BodySizeClass, data = dat_bs)
    }
    fit_m4 <- TRUE
  }
} else if (use_full && "MaxLinearDimension_cm" %in% names(dat)) {
  dat_mld <- dat %>% filter(!is.na(MaxLinearDimension_cm), MaxLinearDimension_cm > 0)
  if (nrow(dat_mld) >= 30) {
    dat_mld <- dat_mld %>% mutate(log_MaxLinearDim = log(MaxLinearDimension_cm))
    m4 <- lmer(log_dispersal_mean ~ log_MaxLinearDim + PrimaryHabitat +
      (1 | primary_method), data = dat_mld, REML = TRUE)
    if (inherits(m4, "lmerMod") && isSingular(m4)) {
      m4 <- lm(log_dispersal_mean ~ log_MaxLinearDim + PrimaryHabitat, data = dat_mld)
    }
    fit_m4 <- TRUE
  }
}

# ---- Helper: plot and save diagnostics for a model ----
plot_model <- function(m, model_name, fig_num) {
  fitted_val <- if (inherits(m, "lmerMod")) fitted(m) else predict(m)
  resid_val <- if (inherits(m, "lmerMod")) residuals(m) else resid(m)
  dat_plot <- tibble(fitted = fitted_val, residual = resid_val)

  p1 <- ggplot(dat_plot, aes(fitted, residual)) +
    geom_point(alpha = 0.7) +
    geom_hline(yintercept = 0, linetype = 2) +
    geom_smooth(se = TRUE, linewidth = 0.5) +
    theme_minimal() +
    labs(
      title = paste(model_name, "- Residuals vs Fitted"),
      x = "Fitted values", y = "Residuals"
    )
  ggsave(fig_path(fig_num, paste0("model_", model_name, "_resid_vs_fitted")),
    p1,
    width = 8, height = 5, dpi = 150
  )

  p2 <- ggplot(dat_plot, aes(sample = residual)) +
    stat_qq() +
    stat_qq_line() +
    theme_minimal() +
    labs(title = paste(model_name, "- Q-Q Plot"), x = "Theoretical", y = "Sample")
  ggsave(fig_path(fig_num + 1, paste0("model_", model_name, "_qq")),
    p2,
    width = 8, height = 5, dpi = 150
  )

  # Actual vs predicted
  y <- if (inherits(m, "lmerMod")) lme4::getME(m, "y") else model.response(model.frame(m))
  p3 <- ggplot(tibble(actual = y, predicted = fitted_val), aes(actual, predicted)) +
    geom_point(alpha = 0.7) +
    geom_abline(slope = 1, intercept = 0, linetype = 2) +
    theme_minimal() +
    labs(
      title = paste(model_name, "- Actual vs Predicted"),
      x = "Actual log(dispersal+1)", y = "Predicted"
    )
  ggsave(fig_path(fig_num + 2, paste0("model_", model_name, "_actual_vs_pred")),
    p3,
    width = 8, height = 5, dpi = 150
  )
}

# ---- Coefficient (forest) plot ----
coef_plot <- function(m, model_name, fig_num) {
  if (inherits(m, "lmerMod") && requireNamespace("broom.mixed", quietly = TRUE)) {
    td <- broom.mixed::tidy(m, effects = "fixed") %>% filter(term != "(Intercept)")
  } else if (inherits(m, "lm")) {
    td <- broom::tidy(m) %>% filter(term != "(Intercept)")
  } else {
    co <- summary(m)$coefficients
    td <- tibble(term = rownames(co), estimate = co[, "Estimate"], std.error = co[, "Std. Error"]) %>%
      filter(term != "(Intercept)")
  }
  p <- ggplot(td, aes(x = estimate, y = reorder(term, estimate))) +
    geom_vline(xintercept = 0, linetype = 2) +
    geom_pointrange(aes(
      xmin = estimate - 1.96 * std.error,
      xmax = estimate + 1.96 * std.error
    )) +
    theme_minimal() +
    labs(
      title = paste(model_name, "- Coefficient plot"),
      x = "Estimate (95% CI)", y = ""
    )
  ggsave(fig_path(fig_num, paste0("model_", model_name, "_coefficients")),
    p,
    width = 8, height = 5, dpi = 150
  )
}

# ---- Generate plots ----
plot_model(m1, "m1_full", 10)
coef_plot(m1, "m1_full", 13)

plot_model(m2, "m2_minimal", 14)
coef_plot(m2, "m2_minimal", 17)

if (fit_m3) {
  plot_model(m3, "m3_cfar", 18)
  coef_plot(m3, "m3_cfar", 21)
}
if (fit_m4) {
  m4_fig <- if (fit_m3) 22 else 18
  plot_model(m4, "m4_habitat", m4_fig)
  coef_plot(m4, "m4_habitat", m4_fig + 3)
}

# ---- Save model fits ----
fit_summary <- function(m, name) {
  tibble(
    model = name,
    n_obs = nobs(m),
    AIC = AIC(m),
    BIC = BIC(m),
    logLik = as.numeric(logLik(m))
  )
}
fits <- bind_rows(
  fit_summary(m1, "m1_full"),
  fit_summary(m2, "m2_minimal")
)
if (fit_m3) fits <- bind_rows(fits, fit_summary(m3, "m3_cfar"))
if (fit_m4) fits <- bind_rows(fits, fit_summary(m4, "m4_habitat"))

# AIC-based model comparison: delta_AIC = AIC - min(AIC); best = lowest AIC
fits <- fits %>%
  mutate(
    delta_AIC = round(AIC - min(AIC), 2),
    best = AIC == min(AIC)
  ) %>%
  arrange(AIC)
write_csv(fits, here("ProcessedData", "analytical", "model_fits_summary.csv"))

# Report-ready table: model comparison for printing
model_descriptions <- c(
  m1_full = "log_Length + PrimaryHabitat + (1|primary_method)",
  m2_minimal = "log_Length + (1|primary_method)",
  m3_cfar = "m1 + scale(CFAR)",
  m4_habitat = "m1 + BodySizeClass or log(MaxLinearDimension_cm)"
)
model_comparison <- fits %>%
  mutate(
    formula = model_descriptions[model],
    AIC = round(AIC, 1),
    delta_AIC = round(delta_AIC, 1),
    BIC = round(BIC, 1),
    best_model = if_else(best, "yes", "")
  ) %>%
  select(model, formula, n_obs, AIC, delta_AIC, BIC, best_model)
write_csv(model_comparison, here("ProcessedData", "analytical", "model_comparison_aic.csv"))
message("Best model by AIC: ", fits$model[fits$best][1])

# Coefficients for each model
tidy_mod <- function(m) {
  if (inherits(m, "lmerMod") && requireNamespace("broom.mixed", quietly = TRUE)) {
    broom.mixed::tidy(m)
  } else {
    broom::tidy(m)
  }
}
coef1 <- tidy_mod(m1) %>% mutate(model = "m1_full")
coef2 <- tidy_mod(m2) %>% mutate(model = "m2_minimal")
all_coef <- bind_rows(coef1, coef2)
if (fit_m3) all_coef <- bind_rows(all_coef, tidy_mod(m3) %>% mutate(model = "m3_cfar"))
if (fit_m4) all_coef <- bind_rows(all_coef, tidy_mod(m4) %>% mutate(model = "m4_habitat"))
write_csv(all_coef, here("ProcessedData", "analytical", "model_coefficients_all.csv"))

# Full summaries to text
summ_lines <- c(
  "=== Model 1 (full) ===", capture.output(summary(m1)),
  "", "=== Model 2 (minimal) ===", capture.output(summary(m2))
)
if (fit_m3) summ_lines <- c(summ_lines, "", "=== Model 3 (+ CFAR) ===", capture.output(summary(m3)))
if (fit_m4) summ_lines <- c(summ_lines, "", "=== Model 4 (+ habitat: BodySizeClass or MaxLinearDimension) ===", capture.output(summary(m4)))
writeLines(summ_lines, here("ProcessedData", "analytical", "model_summaries.txt"))

# ---- VIF / collinearity checks ----
# performance::check_collinearity works with lm and lmerMod; VIF > 5 moderate, > 10 severe
if (requireNamespace("performance", quietly = TRUE)) {
  vif_one <- function(m, model_name) {
    v <- try(performance::check_collinearity(m), silent = TRUE)
    if (inherits(v, "try-error") || is.null(v)) {
      return(NULL)
    }
    vdf <- as.data.frame(v)
    vdf$model <- model_name
    vdf
  }
  vif_list <- list(
    vif_one(m1, "m1_full"),
    vif_one(m2, "m2_minimal")
  )
  if (fit_m3) vif_list[[length(vif_list) + 1]] <- vif_one(m3, "m3_cfar")
  if (fit_m4) vif_list[[length(vif_list) + 1]] <- vif_one(m4, "m4_habitat")
  vif_df <- bind_rows(Filter(Negate(is.null), vif_list))
  if (nrow(vif_df) > 0) {
    write_csv(vif_df, here("ProcessedData", "analytical", "model_vif.csv"))
    param_col <- if ("Parameter" %in% names(vif_df)) "Parameter" else names(vif_df)[1]
    p_vif <- ggplot(vif_df, aes(x = reorder(.data[[param_col]], VIF), y = VIF, fill = model)) +
      geom_col(position = "dodge") +
      geom_hline(yintercept = 5, linetype = 2, colour = "grey40") +
      geom_hline(yintercept = 10, linetype = 2, colour = "darkred") +
      coord_flip() +
      theme_minimal() +
      labs(title = "VIF by predictor and model", x = "", fill = "Model") +
      theme(legend.position = "bottom")
    vif_fig <- 22 + 4 * (fit_m4)
    ggsave(fig_path(vif_fig, "model_vif"), p_vif, width = 9, height = 6, dpi = 150)
    message("VIF saved to ProcessedData/analytical/model_vif.csv")
  }
} else {
  message("Install 'performance' for VIF checks: install.packages('performance')")
}

saveRDS(
  list(m1 = m1, m2 = m2, m3 = if (fit_m3) m3 else NULL, m4 = if (fit_m4) m4 else NULL),
  here("ProcessedData", "analytical", "model_fits.rds")
)
message("Models saved. Figures: 10-26 (residuals, Q-Q, actual vs pred, coefficients, VIF).")
message("Fits: model_fits_summary.csv, model_comparison_aic.csv, model_coefficients_all.csv, model_summaries.txt")
