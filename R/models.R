# R/models.R
# Feature sets, model fitting and scoring for both outcomes:
#   classification: high_next (tomorrow's mean PM2.5 > T_HIGH)
#   regression:     pm25_next (tomorrow's mean PM2.5, ug/m3), modelled on the log scale
#
# Models:
#   B1  persistence      today's PM2.5
#   B2  climatology      training mean of pm25_next for the same week of year
#   M1  lasso            base features
#   M2  lasso            base + fire features
#   M3  random forest    base features
#   M4  random forest    base + fire features
# M2 vs M1 and M4 vs M3 measure what fire information adds.

library(tidyverse)
library(lubridate)

BASE_VARS <- c("pm25", "pm25_lag1", "pm25_roll3", "rain", "temp_mean",
               "wind_mean", "wind_max", "doy_sin", "doy_cos", "monsoon", "region")

MIN_POS <- 10   # fewest high days in training needed to fit a classifier

# Random-forest settings, fixed in advance (not tuned)
RF_TREES    <- 500
RF_MTRY     <- 5
RF_MIN_NODE <- 20

# ---- Data preparation ------------------------------------------------------

# Keep the columns every model needs and drop incomplete rows once, using the
# full feature set, so all six models are scored on identical rows.
# Fire counts and FRP are heavily skewed, so they enter on the log1p scale.
prep <- function(analysis, fire_vars) {
  analysis |>
    select(date, year, region, pm25_next, high_next,
           all_of(unique(c(BASE_VARS, fire_vars)))) |>
    mutate(across(all_of(fire_vars), log1p),
           monsoon = factor(monsoon),
           region  = factor(region)) |>
    drop_na()
}

feature_vars <- function(use_fire, fire_vars) {
  c(BASE_VARS, if (use_fire) fire_vars)
}

design_matrix <- function(d, vars) {
  model.matrix(~ . - 1, d[, vars])
}

# Tune lambda with one fold per year when every fold leaves at least two
# positives in training; otherwise fall back to random 5-fold CV.
lambda_folds <- function(d, y = NULL) {
  yr <- as.integer(factor(d$year))
  if (is.null(y)) return(yr)
  ok <- all(map_lgl(unique(yr), \(k) sum(y[yr != k]) >= 2))
  if (ok) yr else NULL
}

# ---- Classification --------------------------------------------------------

fit_lasso_cls <- function(d, vars) {
  X <- design_matrix(d, vars)
  y <- d$high_next == "high"
  folds <- lambda_folds(d, y)
  cv <- if (is.null(folds)) {
    glmnet::cv.glmnet(X, y, family = "binomial", alpha = 1, nfolds = 5)
  } else {
    glmnet::cv.glmnet(X, y, family = "binomial", alpha = 1, foldid = folds)
  }
  list(model = cv, vars = vars, year_folds = !is.null(folds))
}

fit_rf_cls <- function(d, vars) {
  m <- ranger::ranger(x = d[, vars], y = d$high_next, probability = TRUE,
                      num.trees = RF_TREES, mtry = min(RF_MTRY, length(vars)),
                      min.node.size = RF_MIN_NODE, importance = "permutation",
                      seed = 42)
  list(model = m, vars = vars)
}

predict_cls <- function(fit, d) {
  if (inherits(fit$model, "cv.glmnet")) {
    as.numeric(predict(fit$model, design_matrix(d, fit$vars),
                       s = "lambda.1se", type = "response"))
  } else {
    predict(fit$model, d[, fit$vars])$predictions[, "high"]
  }
}

# ---- Regression (log PM2.5) ------------------------------------------------

fit_lasso_reg <- function(d, vars) {
  cv <- glmnet::cv.glmnet(design_matrix(d, vars), log(d$pm25_next),
                          alpha = 1, foldid = lambda_folds(d))
  list(model = cv, vars = vars)
}

fit_rf_reg <- function(d, vars) {
  m <- ranger::ranger(x = d[, vars], y = log(d$pm25_next),
                      num.trees = RF_TREES, mtry = min(RF_MTRY, length(vars)),
                      min.node.size = RF_MIN_NODE, importance = "permutation",
                      seed = 42)
  list(model = m, vars = vars)
}

# Back-transformed to ug/m3
predict_reg <- function(fit, d) {
  p <- if (inherits(fit$model, "cv.glmnet")) {
    predict(fit$model, design_matrix(d, fit$vars), s = "lambda.1se")[, 1]
  } else {
    predict(fit$model, d[, fit$vars])$predictions
  }
  exp(p)
}

# ---- Scoring: fit on `train`, predict `test` -------------------------------

# Baselines shared by both outcomes. B2 falls back to the overall training
# mean for a week number that never appears in training.
baselines <- function(train, test) {
  clim <- train |>
    group_by(wk = week(date)) |>
    summarise(clim = mean(pm25_next), .groups = "drop")
  test |>
    mutate(wk = week(date)) |>
    left_join(clim, by = "wk") |>
    transmute(date, year, region, monsoon, high_next, pm25_next,
              B1 = pm25,
              B2 = coalesce(clim, mean(train$pm25_next)))
}

score_cls <- function(train, test, fire_vars) {
  out <- baselines(train, test) |> rename(truth = high_next)
  n_pos <- sum(train$high_next == "high")
  if (n_pos < MIN_POS) {
    message("Only ", n_pos, " high days in training: classifiers skipped (NA).")
    return(mutate(out, M1 = NA_real_, M2 = NA_real_, M3 = NA_real_, M4 = NA_real_))
  }
  base <- feature_vars(FALSE, fire_vars)
  full <- feature_vars(TRUE, fire_vars)
  mutate(out,
         M1 = predict_cls(fit_lasso_cls(train, base), test),
         M2 = predict_cls(fit_lasso_cls(train, full), test),
         M3 = predict_cls(fit_rf_cls(train, base), test),
         M4 = predict_cls(fit_rf_cls(train, full), test))
}

score_reg <- function(train, test, fire_vars) {
  base <- feature_vars(FALSE, fire_vars)
  full <- feature_vars(TRUE, fire_vars)
  baselines(train, test) |>
    rename(truth = pm25_next) |>
    mutate(M1 = predict_reg(fit_lasso_reg(train, base), test),
           M2 = predict_reg(fit_lasso_reg(train, full), test),
           M3 = predict_reg(fit_rf_reg(train, base), test),
           M4 = predict_reg(fit_rf_reg(train, full), test))
}

# Forward-chaining CV: for each validation year v, train on years before v.
forward_cv <- function(d, score_fun, fire_vars, val_years = 2020:2023) {
  map_dfr(val_years, \(v) {
    score_fun(filter(d, year < v), filter(d, year == v), fire_vars) |>
      mutate(fold = v)
  })
}
