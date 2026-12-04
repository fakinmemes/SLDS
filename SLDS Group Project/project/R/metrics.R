# R/metrics.R
# Evaluation helpers. Prediction tables have one row per region-day with a
# `truth` column and one score column per model (B1, B2, M1-M4).

library(tidyverse)
library(lubridate)
library(yardstick)

MODELS     <- c("B1", "B2", "M1", "M2", "M3", "M4")
ALERT_RATE <- 0.05    # an alert is a score in the top 5% of CV scores

# ---- Classification --------------------------------------------------------

has_both_classes <- function(truth) {
  any(truth == "high") && any(truth == "normal")
}

# Share of high days whose score is in the top `rate` of all scores
recall_at <- function(truth, score, rate = ALERT_RATE) {
  mean(score[truth == "high"] >= quantile(score, 1 - rate))
}

brier <- function(truth, p) mean((p - (truth == "high"))^2)

cls_metrics <- function(preds, ...) {
  preds |>
    pivot_longer(any_of(MODELS), names_to = "model", values_to = "score") |>
    group_by(model, ...) |>
    summarise(
      n_high   = sum(truth == "high"),
      n        = n(),
      roc_auc  = if (has_both_classes(truth) && !anyNA(score)) roc_auc_vec(truth, score) else NA_real_,
      pr_auc   = if (has_both_classes(truth) && !anyNA(score)) pr_auc_vec(truth, score)  else NA_real_,
      recall_5 = if (has_both_classes(truth) && !anyNA(score)) recall_at(truth, score)   else NA_real_,
      brier    = if (first(model) %in% c("M1", "M2", "M3", "M4") && !anyNA(score))
                   brier(truth, score) else NA_real_,
      .groups  = "drop")
}

# ---- Regression ------------------------------------------------------------

reg_metrics <- function(preds, ...) {
  preds |>
    pivot_longer(any_of(MODELS), names_to = "model", values_to = "pred") |>
    group_by(model, ...) |>
    summarise(n    = n(),
              MAE  = mean(abs(pred - truth)),
              RMSE = sqrt(mean((pred - truth)^2)),
              bias = mean(pred - truth),            # positive = over-prediction
              .groups = "drop")
}

# ---- Uncertainty: block bootstrap over calendar weeks ----------------------
# Consecutive days are autocorrelated, so whole weeks are resampled.

week_blocks <- function(preds) {
  preds |> mutate(blk = floor_date(date, "week"))
}

resample_blocks <- function(p, blocks) {
  tibble(blk = sample(blocks, length(blocks), replace = TRUE)) |>
    left_join(p, by = "blk", relationship = "many-to-many")
}

summarise_draws <- function(draws) {
  n_na <- sum(is.na(draws))
  if (n_na > 0) warning(n_na, " of ", length(draws), " bootstrap draws returned NA")
  tibble(lower  = quantile(draws, 0.025, na.rm = TRUE),
         median = quantile(draws, 0.5,   na.rm = TRUE),
         upper  = quantile(draws, 0.975, na.rm = TRUE),
         n_valid = sum(!is.na(draws)))
}

# PR-AUC gain (with - without). Weeks with and without high days are
# resampled separately so every draw keeps some positives.
boot_pr_gain <- function(preds, without, with, B = 1000) {
  p <- week_blocks(preds)
  has_high <- p |> group_by(blk) |> summarise(h = any(truth == "high"))
  hi <- has_high$blk[has_high$h]
  lo <- has_high$blk[!has_high$h]
  draws <- replicate(B, {
    s <- bind_rows(resample_blocks(p, hi), resample_blocks(p, lo))
    pr_auc_vec(s$truth, s[[with]]) - pr_auc_vec(s$truth, s[[without]])
  })
  summarise_draws(draws) |> mutate(comparison = paste(with, "vs", without), .before = 1)
}

# MAE gain (without - with), in ug/m3: positive = fire features reduce error.
boot_mae_gain <- function(preds, without, with, B = 1000) {
  p <- week_blocks(preds)
  blocks <- unique(p$blk)
  draws <- replicate(B, {
    s <- resample_blocks(p, blocks)
    mean(abs(s[[without]] - s$truth)) - mean(abs(s[[with]] - s$truth))
  })
  summarise_draws(draws) |> mutate(comparison = paste(with, "vs", without), .before = 1)
}

# ---- Alerts ----------------------------------------------------------------

# Alert cut-off per model: the top ALERT_RATE of its CV scores
alert_cutoffs <- function(cv_preds) {
  cv_preds |>
    pivot_longer(any_of(MODELS), names_to = "model", values_to = "score") |>
    group_by(model) |>
    summarise(cutoff    = quantile(score, 1 - ALERT_RATE, na.rm = TRUE),
              cv_recall = if (any(truth == "high")) mean(score[truth == "high"] >= cutoff)
                          else NA_real_,
              cv_n_high = sum(truth == "high"),
              .groups = "drop")
}

apply_alerts <- function(preds, cutoffs) {
  preds |>
    pivot_longer(any_of(MODELS), names_to = "model", values_to = "score") |>
    left_join(cutoffs, by = "model") |>
    mutate(alert = score >= cutoff)
}

# ---- Small utilities -------------------------------------------------------

# Compute once and save; later runs reload the file. Delete the file (or pass
# refresh = TRUE) after changing anything upstream.
cached <- function(path, expr, refresh = FALSE) {
  if (!refresh && file.exists(path)) return(readRDS(path))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  out <- expr
  saveRDS(out, path)
  out
}

theme_report <- function() {
  theme_minimal(base_size = 11) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())
}
