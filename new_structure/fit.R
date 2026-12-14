# =============================================================================
# fit.R - mvgam model preparation, prediction extraction, and forecasting
#
# Sourced by evaluate.R (called inside fit_sliding_window) and pipeline.R.
# Requires utils.R.
#
# Contents:
#   - prepare_mvgam_data()        Build train/test objects for mvgam
#   - extract_crps_mvgam()        Pull CRPS scores from a fitted forecast
#   - extract_mvgam_predictions() Pull median + CI predictions into a tidy table
#   - ordinal_thresholds()        Compute per-series quantile cut-points
#   - calculate_rps_mvgam()       Ranked probability score using normal approx
#   - make_mvgam_forecasts()      Fit all requested models for one CV window
#
# Model functions (fit_mvgam_baseline, fit_mvgam_ar, etc.) live in models/
# and are sourced separately by pipeline.R. This file only calls them by name.
#
# Ordinal split:
#   Threshold calculation and RPS scoring live here because they transform
#   data before/during fitting. Metric aggregation and skill calculation
#   live in evaluate.R.
# =============================================================================

library(mvgam)
library(dplyr)
library(tidyr)
library(distributional)

source("new_structure/utils.R")

# Source model files from models/ directory.
# pipeline.R also sources these explicitly; the loop here ensures fit.R
# works standalone (e.g. in TestHarness).
for (f in list.files("models", pattern = "^mvgam_.*\\.R$", full.names = TRUE)) {
  source(f)
}

# =============================================================================
# DATA PREPARATION
# =============================================================================

#' Prepare train and test data for mvgam.
#'
#' Converts raw tibbles into the data frame format mvgam expects:
#'   - series: factor with levels from training data only
#'   - time:   integer starting at 1 for the first training year
#'
#' @param train_data  Tibble with year, species, count, (region), covariates.
#' @param test_data   Same structure as train_data for the forecast period.
#'
#' @return List: train, test (data frames), keys (character), series_map (tibble).
prepare_mvgam_data <- function(train_data, test_data) {
  train <- tibble::as_tibble(train_data)
  test  <- tibble::as_tibble(test_data)
  keys  <- evaluation_keys(train)
  
  # Validate required columns exist and have no missing keys
  for (df in list(train, test)) {
    if (!all(c(keys, "year", "count") %in% names(df))) {
      stop("Data must contain: ", paste(c(keys, "year", "count"), collapse = ", "))
    }
    if (anyNA(df[keys])) stop("Missing series key values.")
  }
  
  assert_unique_rows(train, c(keys, "year"), "Training data")
  assert_unique_rows(test,  c(keys, "year"), "Test data")
  
  # Build series labels (species or species_region)
  make_labels <- function(df) {
    if ("region" %in% keys) paste(df$species, df$region, sep = "_")
    else as.character(df$species)
  }
  
  train$series_id <- make_labels(train)
  test$series_id  <- make_labels(test)
  
  # Map between series labels and their key columns
  series_map <- dplyr::bind_rows(
    train |> dplyr::select(series_id, all_of(keys)),
    test  |> dplyr::select(series_id, all_of(keys))
  ) |> dplyr::distinct()
  
  assert_unique_rows(series_map, "series_id", "Series labels")
  
  series_levels <- unique(train$series_id)
  
  # Test must not contain series absent from training
  absent <- setdiff(test$series_id, series_levels)
  if (length(absent)) {
    stop("Test series not in training data: ", paste(absent, collapse = ", "))
  }
  
  origin <- min(train$year)
  
  convert <- function(df) {
    df$series    <- factor(df$series_id, levels = series_levels)
    df$time      <- as.integer(df$year - origin + 1L)
    df$series_id <- NULL
    
    # Per-series continuity check: each series must have no year gaps
    for (s in series_levels) {
      s_times  <- df$time[as.character(df$series) == s]
      expected <- seq.int(min(s_times), max(s_times))
      if (!setequal(s_times, expected)) {
        stop("Missing annual rows for series '", s, "'")
      }
    }
    
    as.data.frame(dplyr::arrange(df, series, time))
  }
  
  list(
    train      = convert(train),
    test       = convert(test),
    keys       = keys,
    series_map = series_map
  )
}

# =============================================================================
# CRPS EXTRACTION
# =============================================================================

#' Extract CRPS scores from a fitted mvgam forecast object.
#'
#' Wraps mvgam::score() in tryCatch. Non-finite scores are replaced with NA
#' and a warning is issued rather than propagating to downstream quantile calls.
#'
#' @param forecast_obj  An mvgam_forecast object from forecast().
#' @param model_name    Label used in warnings and the returned table.
#'
#' @return Tibble: series, score, eval_horizon, model.
extract_crps_mvgam <- function(forecast_obj, model_name) {
  raw <- tryCatch(
    mvgam::score(forecast_obj, score = "crps"),
    error = function(e) {
      warning(
        "mvgam::score() failed for '", model_name, "': ",
        conditionMessage(e),
        call. = FALSE
      )
      NULL
    }
  )
  
  if (is.null(raw)) return(tibble::tibble())
  
  raw <- raw[names(raw) != "all_series"]
  
  dplyr::bind_rows(lapply(names(raw), function(s) {
    entry  <- raw[[s]]
    if (!length(entry$score)) return(tibble::tibble())
    
    scores <- as.numeric(entry$score)
    n_bad  <- sum(!is.finite(scores))
    
    if (n_bad > 0L) {
      warning(
        sprintf(
          "model '%s', series '%s': %d non-finite CRPS value(s) set to NA",
          model_name, s, n_bad
        ),
        call. = FALSE
      )
      scores[!is.finite(scores)] <- NA_real_
    }
    
    horizon <- entry$eval_horizon %||% seq_along(scores)
    
    if (length(horizon) != length(scores)) {
      stop("CRPS horizon length mismatch for '", model_name, "', series '", s, "'")
    }
    
    tibble::tibble(
      series       = s,
      score        = scores,
      eval_horizon = horizon,
      model        = model_name
    )
  }))
}

# =============================================================================
# PREDICTION EXTRACTION
# =============================================================================

#' Extract median and CI predictions from an mvgam forecast into a tidy table.
#'
#' @param fc          An mvgam_forecast object.
#' @param model_name  Label to tag the returned rows.
#' @param prepared    Output of prepare_mvgam_data().
#'
#' @return Tibble: series, time, year, model, Estimate, Q2.5, Q97.5, [keys].
extract_mvgam_predictions <- function(fc, model_name, prepared) {
  df       <- tibble::as_tibble(summary(fc))
  required <- c("series", "time", "predQ50", "predQ2.5", "predQ97.5")
  
  if (!all(required %in% names(df))) {
    stop(
      "Unexpected mvgam summary columns. Found: ",
      paste(names(df), collapse = ", ")
    )
  }
  
  rows <- lapply(prepared$series_map$series_id, function(s) {
    part <- df |>
      dplyr::filter(as.character(series) == s) |>
      dplyr::arrange(time)
    
    expected <- prepared$test |>
      tibble::as_tibble() |>
      dplyr::filter(as.character(series) == s) |>
      dplyr::arrange(time)
    
    times <- as.integer(part$time)
    if (anyDuplicated(times)) stop("Duplicate summary times for series '", s, "'")
    
    # Match forecast rows to expected test-year positions
    if (all(expected$time %in% times)) {
      index <- match(expected$time, times)
    } else if (nrow(part) == nrow(expected) &&
               setequal(times, seq_len(nrow(expected)))) {
      index <- match(seq_len(nrow(expected)), times)
    } else {
      stop("Cannot align forecast years for series '", s, "'")
    }
    
    part <- part[index, , drop = FALSE]
    
    out <- tibble::tibble(
      series   = s,
      time     = expected$time,
      year     = expected$year,
      model    = model_name,
      Estimate = part$predQ50,
      Q2.5     = part$predQ2.5,
      Q97.5    = part$predQ97.5
    )
    
    # Carry through additional quantile columns if present (Q10, Q25, Q75, Q90)
    for (q in c("10", "25", "75", "90")) {
      col <- paste0("predQ", q)
      if (col %in% names(part)) out[[paste0("Q", q)]] <- part[[col]]
    }
    
    out
  })
  
  dplyr::bind_rows(rows) |>
    dplyr::left_join(prepared$series_map, by = c("series" = "series_id"))
}

# =============================================================================
# ORDINAL THRESHOLDS
# =============================================================================

#' Restrict training data to the most recent N years for threshold calculation.
#' Passing "All" (or NULL) returns the data unchanged.
filter_ordinal_years <- function(df, ordinal_years = "All") {
  if (is.null(ordinal_years) ||
      identical(tolower(as.character(ordinal_years)), "all")) {
    return(df)
  }
  
  n <- positive_integer(
    suppressWarnings(as.numeric(ordinal_years)), "ordinal_years"
  )
  dplyr::filter(df, year >= max(year, na.rm = TRUE) - n + 1L)
}

#' Ensure strictly increasing quantile cut-points by nudging tied values.
fix_zero_breaks <- function(quantiles_df) {
  out <- tibble::as_tibble(quantiles_df)
  
  for (i in seq_len(nrow(out))) {
    values <- as.numeric(unlist(out[i, c("low", "medium", "high")], use.names = FALSE))
    if (!all(is.finite(values))) next
    
    values <- sort(values)
    eps    <- 1e-8 * max(1, abs(values))
    
    for (j in 2:3) {
      if (values[j] <= values[j - 1L]) values[j] <- values[j - 1L] + eps
    }
    
    out$low[i]    <- values[1]
    out$medium[i] <- values[2]
    out$high[i]   <- values[3]
  }
  
  out
}

#' Compute per-series quantile cut-points from training data.
#'
#' When precomputed_breaks is supplied (fixed-break mode from pipeline.R),
#' it is returned directly after ensuring strict monotonicity.
#'
#' @param train_data         Tibble of training observations.
#' @param config             Pipeline config (reads ordinal_breaks, ordinal_years).
#' @param precomputed_breaks Optional tibble of pre-calculated thresholds.
#'
#' @return Tibble: [keys], low, medium, high.
ordinal_thresholds <- function(train_data, config, precomputed_breaks = NULL) {
  if (!is.null(precomputed_breaks)) {
    return(fix_zero_breaks(precomputed_breaks))
  }
  
  probs <- unlist(config$ordinal_breaks %||% c(0.33, 0.50, 0.67))
  
  if (length(probs) != 3L ||
      any(!is.finite(probs)) ||
      any(probs <= 0 | probs >= 1) ||
      any(diff(probs) <= 0)) {
    stop(
      "ordinal_breaks must be three strictly increasing probabilities in (0, 1)."
    )
  }
  
  q <- function(x, p) {
    x <- x[is.finite(x)]
    if (length(x)) as.numeric(stats::quantile(x, p, names = FALSE)) else NA_real_
  }
  
  train_data |>
    tibble::as_tibble() |>
    filter_ordinal_years(config$ordinal_years %||% "All") |>
    dplyr::group_by(across(all_of(evaluation_keys(train_data)))) |>
    dplyr::summarise(
      low    = q(count, probs[1]),
      medium = q(count, probs[2]),
      high   = q(count, probs[3]),
      .groups = "drop"
    ) |>
    fix_zero_breaks()
}

# =============================================================================
# RPS CALCULATION
# =============================================================================

#' Join predictions with ordinal thresholds and observed counts.
join_ordinal_data <- function(predictions, test_data, thresholds) {
  keys           <- evaluation_keys(test_data)
  threshold_keys <- intersect(keys, names(thresholds))
  
  if (!"species" %in% threshold_keys) stop("Threshold table missing species key.")
  
  assert_unique_rows(thresholds, threshold_keys, "Ordinal thresholds")
  
  obs_keys <- c(keys, "year")
  
  obs <- tibble::as_tibble(test_data) |>
    dplyr::select(all_of(c(obs_keys, "count"))) |>
    dplyr::rename(observed_count = count)
  
  assert_unique_rows(obs, obs_keys, "Ordinal observations")
  
  predictions |>
    tibble::as_tibble() |>
    dplyr::left_join(thresholds, by = threshold_keys) |>
    dplyr::left_join(obs,        by = obs_keys)
}

#' Aggregate row-level RPS values into per-series mean RPS.
#' Calls add_baseline_skill() (from utils.R) to compute skill scores.
aggregate_rps <- function(df, model_col, keys) {
  df$rps_row <-
    (df$cdf_low    - as.integer(df$observed_count <= df$low))^2    +
    (df$cdf_medium - as.integer(df$observed_count <= df$medium))^2 +
    (df$cdf_high   - as.integer(df$observed_count <= df$high))^2
  
  invalid          <- !is.finite(df$observed_count) |
    !is.finite(df$low) | !is.finite(df$medium) | !is.finite(df$high)
  df$rps_row[invalid] <- NA_real_
  
  df |>
    dplyr::group_by(across(all_of(c(model_col, keys)))) |>
    dplyr::summarise(
      rps   = finite_mean(rps_row),
      n_rps = sum(!is.na(rps_row)),
      .groups = "drop"
    ) |>
    add_baseline_skill(model_col, keys, "rps")
}

#' Ranked probability score for mvgam forecasts using a normal approximation.
#'
#' NOTE: Normal approximation is a known limitation for skewed count data.
#' The 95% CI (Q2.5, Q97.5) is used to estimate the forecast standard deviation.
#'
#' @return Tibble: [model, keys, rps, n_rps, rps_baseline, rps_skill].
calculate_rps_mvgam <- function(predictions, test_data, train_data,
                                config, precomputed_breaks = NULL) {
  thresholds <- ordinal_thresholds(train_data, config, precomputed_breaks)
  df         <- join_ordinal_data(predictions, test_data, thresholds)
  
  # Estimate forecast SD from the 95% CI; floor at 0.1 to avoid division by zero
  sd <- pmax((df$Q97.5 - df$Q2.5) / (2 * 1.96), 0.1)
  
  df$cdf_low    <- stats::pnorm(df$low,    df$Estimate, sd)
  df$cdf_medium <- stats::pnorm(df$medium, df$Estimate, sd)
  df$cdf_high   <- stats::pnorm(df$high,   df$Estimate, sd)
  
  aggregate_rps(df, "model", evaluation_keys(test_data))
}

#' Ranked probability score for fable forecasts using distributional CDFs.
calculate_rps_fable <- function(forecasts, test_data, train_data,
                                config, precomputed_breaks = NULL) {
  thresholds <- ordinal_thresholds(train_data, config, precomputed_breaks)
  df         <- join_ordinal_data(forecasts, test_data, thresholds)
  
  cdf_at <- function(distributions, thresholds) {
    vapply(seq_along(thresholds), function(i) {
      if (!is.finite(thresholds[i])) return(NA_real_)
      as.numeric(unlist(distributional::cdf(distributions[i], thresholds[i])))[1]
    }, numeric(1))
  }
  
  df$cdf_low    <- cdf_at(df$count, df$low)
  df$cdf_medium <- cdf_at(df$count, df$medium)
  df$cdf_high   <- cdf_at(df$count, df$high)
  
  aggregate_rps(df, ".model", evaluation_keys(test_data))
}

# =============================================================================
# MAIN FORECAST FUNCTION
# =============================================================================

#' Fit all requested mvgam models for one CV window and return predictions
#' and metrics. Called by fit_sliding_window() in evaluate.R.
#'
#' Expects config$.window_dir to be set by fit_sliding_window —
#' this is where raw forecast objects are saved to disk.
#'
#' @param train_data         Training observations (tibble).
#' @param test_data          Test observations (tibble).
#' @param models_to_run      Character vector of model names e.g. c("baseline", "ar").
#' @param use_ordinal        Whether to compute RPS scores.
#' @param precomputed_breaks Optional pre-calculated ordinal thresholds.
#' @param config             Pipeline config (default: get_pipeline_config()).
#'
#' @return List: predictions, metrics, model_files, errors.
make_mvgam_forecasts <- function(train_data,
                                 test_data,
                                 models_to_run,
                                 use_ordinal        = FALSE,
                                 precomputed_breaks = NULL,
                                 config             = get_pipeline_config()) {
  if (is.null(config$.window_dir)) {
    stop("make_mvgam_forecasts() must be called through fit_sliding_window().")
  }
  
  prepared <- prepare_mvgam_data(train_data, test_data)
  keys     <- prepared$keys
  groups   <- c("model", keys)
  
  prediction_parts <- list()
  crps_parts       <- list()
  model_files      <- list()
  errors           <- character()
  
  for (model_name in unique(models_to_run)) {
    fn_name <- paste0("fit_mvgam_", model_name)
    
    if (!exists(fn_name, mode = "function", inherits = TRUE)) {
      errors[model_name] <- paste("Missing function:", fn_name)
      next
    }
    
    cat("  Fitting:", model_name, "\n")
    
    fit_fn <- get(fn_name, mode = "function", inherits = TRUE)
    
    result <- tryCatch(
      fit_fn(prepared$train, prepared$test, config),
      error = function(e) {
        errors[model_name] <<- conditionMessage(e)
        NULL
      }
    )
    
    if (is.null(result) || is.null(result$fc)) {
      errors[model_name] <- errors[model_name] %||% "Model returned no forecast."
      rm(result)
      gc(verbose = FALSE)
      next
    }
    
    # Save raw forecast object to disk (atomic write via disk_save_rds)
    model_dir <- file.path(config$.window_dir, disk_safe_name(model_name))
    raw_file  <- file.path(model_dir, "forecast.rds")
    
    tryCatch(
      disk_save_rds(result$fc, raw_file),
      error = function(e) {
        # Propagate disk errors — these are fatal, not recoverable
        cond <- structure(
          list(message = conditionMessage(e), call = NULL),
          class = c("forecast_disk_error", "error", "condition")
        )
        stop(cond)
      }
    )
    
    model_files[[model_name]] <- file.path(
      config$.window_relative_dir,
      disk_safe_name(model_name),
      "forecast.rds"
    )
    
    # Extract predictions
    prediction_parts[[model_name]] <- tryCatch(
      extract_mvgam_predictions(result$fc, model_name, prepared),
      error = function(e) {
        errors[paste0(model_name, "_predictions")] <<- conditionMessage(e)
        tibble::tibble()
      }
    )
    
    # Extract CRPS (use pre-computed from result if available, else score now)
    crps_parts[[model_name]] <- tryCatch({
      scores <- result$crps
      if (is.null(scores) || !is.data.frame(scores) || !nrow(scores)) {
        scores <- extract_crps_mvgam(result$fc, model_name)
      }
      
      scores |>
        tibble::as_tibble() |>
        dplyr::mutate(series = as.character(series), model = model_name) |>
        dplyr::left_join(prepared$series_map, by = c("series" = "series_id"))
      
    }, error = function(e) {
      errors[paste0(model_name, "_crps")] <<- conditionMessage(e)
      tibble::tibble()
    })
    
    rm(result, fit_fn)
    gc(verbose = FALSE)
  }
  
  # ---------------------------------------------------------------------------
  # Assemble metrics
  # ---------------------------------------------------------------------------
  predictions <- dplyr::bind_rows(prediction_parts)
  crps_rows   <- dplyr::bind_rows(crps_parts)
  metric_parts <- list()
  
  if (nrow(crps_rows)) {
    if (anyNA(crps_rows[keys])) {
      stop("NA key values after series_map join — check series labels.")
    }
    
    metric_parts$crps <- crps_rows |>
      dplyr::group_by(across(all_of(groups))) |>
      dplyr::summarise(
        crps        = finite_mean(score),
        n_forecasts = sum(!is.na(score)),
        .groups     = "drop"
      ) |>
      add_baseline_skill("model", keys, "crps")
  }
  
  if (nrow(predictions)) {
    obs_keys <- c(keys, "year")
    
    metric_parts$rmse <- predictions |>
      dplyr::left_join(
        tibble::as_tibble(test_data) |> dplyr::select(all_of(c(obs_keys, "count"))),
        by = obs_keys
      ) |>
      dplyr::group_by(across(all_of(groups))) |>
      dplyr::summarise(
        rmse   = sqrt(finite_mean((Estimate - count)^2)),
        n_rmse = sum(!is.na(Estimate) & !is.na(count)),
        .groups = "drop"
      ) |>
      add_baseline_skill("model", keys, "rmse")
    
    if (isTRUE(use_ordinal)) {
      metric_parts$rps <- tryCatch(
        calculate_rps_mvgam(
          predictions, test_data, train_data, config, precomputed_breaks
        ),
        error = function(e) {
          warning("RPS failed: ", conditionMessage(e), call. = FALSE)
          tibble::tibble()
        }
      )
    }
  }
  
  # Drop empty metric tables before joining
  metric_parts <- Filter(function(x) is.data.frame(x) && nrow(x) > 0L, metric_parts)
  
  metrics <- if (length(metric_parts)) {
    Reduce(function(a, b) dplyr::full_join(a, b, by = groups), metric_parts)
  } else {
    tibble::tibble()
  }
  
  # Ensure all expected metric columns are present (NA if not computed)
  if (is.data.frame(metrics) && nrow(metrics)) {
    for (col in c(
      "crps", "crps_baseline", "crps_skill",
      "rmse", "rmse_baseline", "rmse_skill"
    )) {
      if (!col %in% names(metrics)) metrics[[col]] <- NA_real_
    }
  }
  
  list(
    predictions = predictions,
    metrics     = metrics,
    model_files = model_files,
    errors      = errors
  )
}

cat("fit.R loaded\n")