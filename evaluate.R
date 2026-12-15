# =============================================================================
# evaluate.R - Disk-backed sliding-window evaluation
#
# Requires utils.R and fit.R.
# Window layout:
#   windows/<location>_<test_start>/
#     train_data.rds
#     test_data.rds
#     <framework>/
#       predictions.rds
#       metrics.rds
#       metadata.rds
#       <model>/forecast.rds
# =============================================================================

library(dplyr)
library(tibble)

# -----------------------------------------------------------------------------
# BASELINE SKILL
# -----------------------------------------------------------------------------

add_baseline_skill <- function(df, model_col, keys, metric) {
  if (!nrow(df)) return(df)
  
  required <- c(model_col, keys, metric)
  missing <- setdiff(required, names(df))
  
  if (length(missing)) {
    stop("Missing metric columns: ", paste(missing, collapse = ", "))
  }
  
  baseline_col <- paste0(metric, "_baseline")
  skill_col <- paste0(metric, "_skill")
  
  df <- dplyr::select(df, -dplyr::any_of(c(baseline_col, skill_col)))
  
  if (!any(df[[model_col]] == "baseline", na.rm = TRUE)) {
    warning(
      "No baseline model for ", metric, "; skill scores will be NA.",
      call. = FALSE
    )
    df[[baseline_col]] <- NA_real_
    df[[skill_col]] <- NA_real_
    return(df)
  }
  
  baseline <- df |>
    dplyr::filter(.data[[model_col]] == "baseline") |>
    dplyr::select(dplyr::all_of(c(keys, metric)))
  
  assert_unique_rows(baseline, keys, paste(metric, "baseline"))
  
  names(baseline)[names(baseline) == metric] <- baseline_col
  
  df <- dplyr::left_join(df, baseline, by = keys)
  df[[skill_col]] <- safe_skill(df[[metric]], df[[baseline_col]])
  
  df
}

# -----------------------------------------------------------------------------
# FABLE METRICS
# -----------------------------------------------------------------------------

make_fable_evaluation <- function(raw_metrics, forecasts, test_data, train_data,
                                  config, precomputed_breaks = NULL,
                                  use_ordinal = FALSE) {
  if (is.null(raw_metrics) || !nrow(raw_metrics)) {
    return(tibble::tibble())
  }
  
  metrics <- tibble::as_tibble(raw_metrics)
  required <- c(".model", "species", "crps", "rmse")
  missing <- setdiff(required, names(metrics))
  
  if (length(missing)) {
    stop("Missing fable metric columns: ", paste(missing, collapse = ", "))
  }
  
  keys <- evaluation_keys(test_data)
  
  if (!all(keys %in% names(metrics))) {
    stop("Fable metrics are missing series keys: ",
         paste(setdiff(keys, names(metrics)), collapse = ", "))
  }
  
  baseline_keys <- c(keys, intersect(".type", names(metrics)))
  assert_unique_rows(metrics, c(".model", baseline_keys), "Fable metrics")
  
  metrics <- metrics |>
    add_baseline_skill(".model", baseline_keys, "crps") |>
    add_baseline_skill(".model", baseline_keys, "rmse")
  
  if (isTRUE(use_ordinal)) {
    rps <- tryCatch(
      calculate_rps_fable(
        forecasts, test_data, train_data, config, precomputed_breaks
      ),
      error = function(e) {
        warning("Fable RPS failed: ", conditionMessage(e), call. = FALSE)
        tibble::tibble()
      }
    )
    
    if (nrow(rps)) {
      metrics <- dplyr::left_join(metrics, rps, by = c(".model", keys))
    }
  }
  
  metrics
}

# -----------------------------------------------------------------------------
# SLIDING-WINDOW CROSS-VALIDATION
# -----------------------------------------------------------------------------

fit_sliding_window <- function(data,
                               make_forecast,
                               train_years,
                               test_years,
                               cv_windows = NULL,
                               framework = "mvgam",
                               config = get_pipeline_config(),
                               models_to_run,
                               use_ordinal = FALSE,
                               precomputed_breaks = NULL) {
  train_years <- positive_integer(train_years, "train_years")
  test_years <- positive_integer(test_years, "test_years")
  
  if (!framework %in% c("mvgam", "fable")) {
    stop("Unknown framework: ", framework)
  }
  
  data <- tibble::as_tibble(data)
  
  if (!nrow(data) || !"year" %in% names(data)) {
    stop("Data must contain observations and a year column.")
  }
  
  if (!is.numeric(data$year) ||
      anyNA(data$year) ||
      any(!is.finite(data$year)) ||
      any(data$year != floor(data$year))) {
    stop("Years must be finite, non-missing integers.")
  }
  
  keys <- evaluation_keys(data)
  assert_unique_rows(data, c(keys, "year"), "Input data")
  
  if (anyNA(data[keys])) stop("Input data has missing series keys.")
  
  years <- sort(unique(data$year))
  last_start <- max(years) - train_years - test_years + 1L
  
  if (last_start < min(years)) {
    stop("Not enough calendar years for the requested train/test lengths.")
  }
  
  starts <- seq.int(min(years), last_start)
  
  if (!is.null(cv_windows)) {
    starts <- tail(starts, positive_integer(cv_windows, "cv_windows"))
  }
  
  root <- evaluation_output_dir(config)
  
  regions <- if ("region" %in% keys) {
    unique(as.character(data$region))
  } else {
    character()
  }
  
  location <- if (length(regions) == 1L) {
    regions[[1]]
  } else if (length(regions) > 1L) {
    paste0(config$spatial$level %||% "spatial", "_joint")
  } else {
    "system"
  }
  
  forecast_parts <- vector("list", length(starts))
  metric_parts <- vector("list", length(starts))
  records <- vector("list", length(starts))
  
  check_window <- function(df, expected_years, label) {
    if (!nrow(df)) stop(label, " data is empty.")
    
    panels <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
      dplyr::summarise(
        complete = setequal(year, expected_years),
        .groups = "drop"
      )
    
    if (any(!panels$complete)) {
      stop("Incomplete annual series in ", label, " data.")
    }
  }
  
  for (i in seq_along(starts)) {
    train_start <- starts[i]
    test_start <- train_start + train_years
    test_end <- test_start + test_years - 1L
    
    relative_dir <- file.path(
      "windows",
      paste0(disk_safe_name(location), "_", test_start)
    )
    
    window_dir <- file.path(root, relative_dir)
    framework_dir <- file.path(window_dir, framework)
    disk_create_dir(framework_dir)
    
    train <- dplyr::filter(
      data, year >= train_start, year < test_start
    )
    
    test <- dplyr::filter(
      data, year >= test_start, year <= test_end
    )
    
    check_window(train, seq.int(train_start, test_start - 1L), "training")
    check_window(test, seq.int(test_start, test_end), "test")
    
    train_series <- dplyr::distinct(train, dplyr::across(dplyr::all_of(keys)))
    test_series <- dplyr::distinct(test, dplyr::across(dplyr::all_of(keys)))
    
    if (nrow(dplyr::anti_join(test_series, train_series, by = keys)) ||
        nrow(dplyr::anti_join(train_series, test_series, by = keys))) {
      stop("Training and test series differ for window ", test_start, ".")
    }
    
    disk_save_rds(train, file.path(window_dir, "train_data.rds"))
    disk_save_rds(test, file.path(window_dir, "test_data.rds"))
    
    window_config <- config
    window_config$.window_dir <- framework_dir
    window_config$.window_relative_dir <- file.path(relative_dir, framework)
    
    cat(sprintf(
      "\nWindow %d/%d | %s | train %d-%d | test %d-%d\n",
      i, length(starts), location,
      train_start, test_start - 1L, test_start, test_end
    ))
    
    window_error <- NULL
    
    result <- tryCatch(
      make_forecast(
        train,
        test,
        models_to_run = models_to_run,
        use_ordinal = use_ordinal,
        precomputed_breaks = precomputed_breaks,
        config = window_config
      ),
      error = function(e) {
        if (inherits(e, "forecast_disk_error")) stop(e)
        
        window_error <<- conditionMessage(e)
        warning(
          "Window ", test_start, " failed: ", window_error,
          call. = FALSE
        )
        
        list(
          predictions = tibble::tibble(),
          metrics = tibble::tibble(),
          model_files = list(),
          errors = character()
        )
      }
    )
    
    if (!is.list(result) || length(result) < 2L) {
      stop("Forecast function returned an unexpected result.")
    }
    
    # The original fable function returns the forecast and metrics as its
    # first two list elements. Preserve the native forecast for plotting.
    forecast_table <- result[[1]]
    metrics <- result[[2]]
    model_files <- result$model_files %||% list()
    
    if (framework == "fable" &&
        is.data.frame(forecast_table) &&
        nrow(forecast_table)) {
      raw_path <- file.path(framework_dir, "forecast.rds")
      disk_save_rds(forecast_table, raw_path)
      
      model_files <- list(
        fable = file.path(relative_dir, framework, "forecast.rds")
      )
      
      metrics <- tryCatch(
        make_fable_evaluation(
          metrics, forecast_table, test, train, window_config,
          precomputed_breaks, use_ordinal
        ),
        error = function(e) {
          warning("Fable evaluation failed: ", conditionMessage(e), call. = FALSE)
          tibble::tibble()
        }
      )
    }
    
    tag_window <- function(x) {
      if (is.null(x) || !is.data.frame(x) || !nrow(x)) {
        return(tibble::tibble())
      }
      
      x <- tibble::as_tibble(x)
      x$test_start <- test_start
      x$window <- i
      x
    }
    
    forecast_parts[[i]] <- tag_window(forecast_table)
    metric_parts[[i]] <- tag_window(metrics)
    
    record <- list(
      window = i,
      location = location,
      train_start = train_start,
      train_end = test_start - 1L,
      test_start = test_start,
      test_end = test_end,
      framework = framework,
      directory = relative_dir,
      train_file = file.path(relative_dir, "train_data.rds"),
      test_file = file.path(relative_dir, "test_data.rds"),
      model_files = model_files,
      model_names = names(model_files),
      error = window_error,
      model_errors = result$errors %||% character()
    )
    
    records[[i]] <- record
    
    disk_save_rds(forecast_parts[[i]], file.path(framework_dir, "predictions.rds"))
    disk_save_rds(metric_parts[[i]], file.path(framework_dir, "metrics.rds"))
    disk_save_rds(record, file.path(framework_dir, "metadata.rds"))
    
    rm(train, test, result, forecast_table, metrics)
    gc(verbose = FALSE)
  }
  
  names(records) <- paste0("window_", seq_along(records))
  
  list(
    forecasts = dplyr::bind_rows(forecast_parts),
    metrics = dplyr::bind_rows(metric_parts),
    cv_info = list(
      n_windows = length(starts),
      train_years = train_years,
      test_years = test_years,
      train_starts = starts,
      test_starts = starts + train_years
    ),
    window_objects = records
  )
}

# -----------------------------------------------------------------------------
# SUMMARY
# -----------------------------------------------------------------------------

print_cv_summary <- function(results) {
  metrics <- results$metrics
  
  cat("\n=== Cross-validation summary ===\n")
  
  if (is.null(metrics) || !is.data.frame(metrics) || !nrow(metrics)) {
    cat("No metrics available.\n")
    return(invisible(NULL))
  }
  
  model_col <- if ("model" %in% names(metrics)) {
    "model"
  } else if (".model" %in% names(metrics)) {
    ".model"
  } else {
    cat("No model column in metrics.\n")
    return(invisible(NULL))
  }
  
  for (col in c("crps", "rmse", "crps_skill")) {
    if (!col %in% names(metrics)) metrics[[col]] <- NA_real_
  }
  
  summary <- metrics |>
    dplyr::group_by(.data[[model_col]]) |>
    dplyr::summarise(
      mean_crps = finite_mean(crps),
      mean_rmse = finite_mean(rmse),
      mean_crps_skill = finite_mean(crps_skill),
      metric_rows = dplyr::n(),
      .groups = "drop"
    )
  
  print(summary, n = Inf)
  invisible(summary)
}

cat("evaluate.R loaded\n")