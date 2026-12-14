# =============================================================================
# pipeline.R - Forecasting pipeline orchestration
#
# Run from the project root, where config.yml and models/ are located.
# =============================================================================

library(dplyr)

source("new_structure/utils.R")
source("new_structure/data.R")
source("new_structure/fit.R")
source("new_structure/evaluate.R")
source("new_structure/report.R")

run_forecasting_pipeline <- function(profile = NULL,
                                     base_path = "results",
                                     config_path = "config.yml",
                                     scale = NULL) {
  if (!file.exists(config_path)) {
    stop("Config file not found: ", config_path)
  }
  
  profile_used <- profile %||% Sys.getenv("R_CONFIG_ACTIVE", unset = "default")
  
  # Pass the profile explicitly rather than changing the environment variable.
  cfg <- config::get(config = profile_used, file = config_path)
  
  cfg$spatial <- cfg$spatial %||% list()
  cfg$models <- cfg$models %||% list()
  cfg$cache <- cfg$cache %||% list()
  cfg$plots <- cfg$plots %||% list()
  
  if (!is.null(scale)) cfg$spatial$level <- scale
  cfg$spatial$level <- cfg$spatial$level %||% "system"
  
  if (!cfg$spatial$level %in% c("system", "subregion", "colony")) {
    stop("Spatial level must be system, subregion, or colony.")
  }
  
  cfg$models$mvgam <- unique(as.character(
    unlist(cfg$models$mvgam %||% character())
  ))
  cfg$models$fable <- unique(as.character(
    unlist(cfg$models$fable %||% character())
  ))
  
  cfg$run_mvgam <- isTRUE(
    cfg$run_mvgam %||% (length(cfg$models$mvgam) > 0L)
  )
  cfg$run_fable <- isTRUE(
    cfg$run_fable %||% (length(cfg$models$fable) > 0L)
  )
  
  if (!cfg$run_mvgam && !cfg$run_fable) {
    stop("Enable at least one framework in config.yml.")
  }
  
  for (fw in c("mvgam", "fable")) {
    if (isTRUE(cfg[[paste0("run_", fw)]]) &&
        !length(cfg$models[[fw]])) {
      stop("Framework ", fw, " is enabled but has no models.")
    }
  }
  
  cfg$train_years <- positive_integer(
    cfg$train_years %||% 20L, "train_years"
  )
  
  # Match the original main.R: forecast_horizon takes precedence.
  cfg$test_years <- positive_integer(
    cfg$forecast_horizon %||% cfg$test_years %||% 2L,
    "forecast_horizon"
  )
  cfg$forecast_horizon <- cfg$test_years
  
  if (!is.null(cfg$cv_windows)) {
    cfg$cv_windows <- positive_integer(cfg$cv_windows, "cv_windows")
  }
  
  cfg$use_ordinal <- isTRUE(cfg$use_ordinal %||% FALSE)
  
  cat("\n=== Pipeline start:", profile_used, "===\n")
  
  # Load and check selected model functions.
  if (cfg$run_mvgam) {
    for (model_name in cfg$models$mvgam) {
      model_file <- file.path("models", paste0("mvgam_", model_name, ".R"))
      
      if (!file.exists(model_file)) stop("Missing model script: ", model_file)
      
      source(model_file, local = .GlobalEnv)
      
      fn_name <- paste0("fit_mvgam_", model_name)
      if (!exists(fn_name, envir = .GlobalEnv, mode = "function",
                  inherits = FALSE)) {
        stop("Model script did not define ", fn_name)
      }
    }
  }
  
  if (cfg$run_fable) {
    model_file <- file.path("models", "fable_models.R")
    
    if (!file.exists(model_file)) stop("Missing model script: ", model_file)
    
    source(model_file, local = .GlobalEnv)
    
    if (!exists("make_fable_forecasts", envir = .GlobalEnv,
                mode = "function", inherits = FALSE)) {
      stop("models/fable_models.R did not define make_fable_forecasts().")
    }
    
    expected <- c(
      "models_to_run", "use_ordinal", "precomputed_breaks", "config"
    )
    accepted <- names(formals(get("make_fable_forecasts", envir = .GlobalEnv)))
    
    if (!"..." %in% accepted && !all(expected %in% accepted)) {
      stop(
        "Fable function signature differs from the expected interface. ",
        "Please share models/fable_models.R before running fable."
      )
    }
  }
  
  if (isTRUE(cfg$use_ordinal)) {
    for (fw in c("mvgam", "fable")) {
      if (isTRUE(cfg[[paste0("run_", fw)]]) &&
          !"baseline" %in% cfg$models[[fw]]) {
        warning(
          fw, " has no baseline model; baseline-relative skill will be NA.",
          call. = FALSE
        )
      }
    }
  }
  
  results_dir <- create_results_dir(cfg, base_path = base_path)
  cfg$output_dir <- results_dir
  cfg$.results_dir <- results_dir
  
  assign("CONFIG", cfg, envir = .GlobalEnv)
  assign("run_folder", results_dir, envir = .GlobalEnv)
  
  disk_save_rds(cfg, file.path(results_dir, "config.rds"))
  cat("Results:", results_dir, "\n")
  
  # ---------------------------------------------------------------------------
  # DATA
  # ---------------------------------------------------------------------------
  
  observations <- get_wading_bird_data(
    config = cfg,
    path = ".",
    cache = isTRUE(cfg$cache$data %||% TRUE)
  ) |>
    tibble::as_tibble()
  
  if (!nrow(observations)) stop("Data loading returned no rows.")
  
  required <- c("year", "species", "count")
  missing <- setdiff(required, names(observations))
  
  if (length(missing)) {
    stop("Data is missing columns: ", paste(missing, collapse = ", "))
  }
  
  if (cfg$spatial$level == "system") {
    observations <- dplyr::select(observations, -dplyr::any_of("region"))
  } else {
    if (!"region" %in% names(observations) || anyNA(observations$region)) {
      stop("Spatial data requires non-missing region values.")
    }
    observations$region <- as.character(observations$region)
  }
  
  disk_save_rds(observations, file.path(results_dir, "data.rds"))
  
  cat(
    "Data rows:", nrow(observations),
    "| years:", min(observations$year), "-", max(observations$year), "\n"
  )
  
  # ---------------------------------------------------------------------------
  # OPTIONAL FIXED ORDINAL BREAKS
  # ---------------------------------------------------------------------------
  
  breaks <- NULL
  
  if (cfg$use_ordinal && !isTRUE(cfg$sliding_window_breaks %||% TRUE)) {
    warning(
      "Fixed ordinal breaks use the full dataset, including held-out years. ",
      "Use sliding_window_breaks: true to avoid this leakage.",
      call. = FALSE
    )
    
    breaks <- ordinal_thresholds(observations, cfg)
    disk_save_rds(breaks, file.path(results_dir, "ordinal_breaks.rds"))
  }
  
  # ---------------------------------------------------------------------------
  # FRAMEWORK RUNNER
  # ---------------------------------------------------------------------------
  
  frameworks <- c(
    if (cfg$run_mvgam) "mvgam",
    if (cfg$run_fable) "fable"
  )
  
  run_framework <- function(input_data, framework, input_breaks) {
    forecast_fn <- switch(
      framework,
      mvgam = make_mvgam_forecasts,
      fable = get("make_fable_forecasts", envir = .GlobalEnv)
    )
    
    fit_sliding_window(
      data = input_data,
      make_forecast = forecast_fn,
      train_years = cfg$train_years,
      test_years = cfg$test_years,
      cv_windows = cfg$cv_windows,
      framework = framework,
      config = cfg,
      models_to_run = cfg$models[[framework]],
      use_ordinal = cfg$use_ordinal,
      precomputed_breaks = input_breaks
    )
  }
  
  results <- list()
  run_by_region <- isTRUE(cfg$spatial$run_by_region) &&
    cfg$spatial$level != "system"
  
  if (run_by_region) {
    regional <- list()
    
    for (region_name in sort(unique(observations$region))) {
      cat("\n--- Region:", region_name, "---\n")
      
      region_data <- dplyr::filter(
        observations, region == .env$region_name
      )
      
      region_breaks <- breaks
      if (!is.null(region_breaks) && "region" %in% names(region_breaks)) {
        region_breaks <- dplyr::filter(
          region_breaks, region == .env$region_name
        )
      }
      
      regional[[region_name]] <- list()
      
      for (fw in frameworks) {
        regional[[region_name]][[fw]] <- run_framework(
          region_data, fw, region_breaks
        )
      }
      
      disk_save_rds(
        list(by_region = regional),
        file.path(results_dir, "regional_checkpoint.rds")
      )
    }
    
    results$by_region <- regional
    
    for (fw in frameworks) {
      fw_results <- lapply(regional, function(x) x[[fw]])
      
      windows <- list()
      for (region_name in names(fw_results)) {
        for (window_name in names(fw_results[[region_name]]$window_objects)) {
          key <- paste(region_name, window_name, sep = "::")
          windows[[key]] <- fw_results[[region_name]]$window_objects[[window_name]]
        }
      }
      
      results[[fw]] <- list(
        forecasts = dplyr::bind_rows(lapply(fw_results, `[[`, "forecasts")),
        metrics = dplyr::bind_rows(lapply(fw_results, `[[`, "metrics")),
        cv_info = list(
          train_years = cfg$train_years,
          test_years = cfg$test_years,
          by_region = lapply(fw_results, `[[`, "cv_info")
        ),
        window_objects = windows
      )
    }
  } else {
    for (fw in frameworks) {
      cat("\n--- Running", fw, "---\n")
      results[[fw]] <- run_framework(observations, fw, breaks)
      
      disk_save_rds(results, file.path(results_dir, "forecast_results.rds"))
    }
  }
  
  # ---------------------------------------------------------------------------
  # SAVE RESULTS
  # ---------------------------------------------------------------------------
  
  disk_save_rds(results, file.path(results_dir, "forecast_results.rds"))
  
  metrics_only <- lapply(results[frameworks], function(x) x$metrics)
  disk_save_rds(metrics_only, file.path(results_dir, "metrics_only.rds"))
  
  assign("results", results, envir = .GlobalEnv)
  
  total_forecasts <- sum(vapply(
    results[frameworks],
    function(x) {
      if (!is.data.frame(x$forecasts)) return(0L)
      nrow(x$forecasts)
    },
    integer(1)
  ))
  
  if (total_forecasts == 0L) {
    stop(
      "No forecast rows were produced. Inspect window metadata under: ",
      results_dir
    )
  }
  
  # Current report.R expects all three skill columns when it plots.
  for (fw in frameworks) {
    metrics <- results[[fw]]$metrics
    if (is.data.frame(metrics) && nrow(metrics)) {
      for (col in c("crps_skill", "rmse_skill", "rps_skill")) {
        if (!col %in% names(metrics)) metrics[[col]] <- NA_real_
      }
      results[[fw]]$metrics <- metrics
    }
  }
  
  # Keep the saved object consistent with the one returned to the console.
  disk_save_rds(results, file.path(results_dir, "forecast_results.rds"))
  assign("results", results, envir = .GlobalEnv)
  
  # ---------------------------------------------------------------------------
  # REPORT
  # ---------------------------------------------------------------------------
  
  if (isTRUE(cfg$plots$enabled %||% TRUE)) {
    tryCatch(
      generate_plots(results, cfg, results_dir),
      error = function(e) {
        warning(
          "Report generation failed: ", conditionMessage(e),
          ". Forecasts and metrics remain saved.",
          call. = FALSE
        )
      }
    )
  }
  
  for (fw in frameworks) {
    cat("\nFramework:", fw, "\n")
    print_cv_summary(results[[fw]])
  }
  
  cat("\nResults saved to:", results_dir, "\n")
  
  invisible(list(
    results = results,
    results_dir = results_dir,
    config = cfg
  ))
}

run_single_scale <- function(scale, profile = NULL,
                             base_path = "results",
                             config_path = "config.yml") {
  run_forecasting_pipeline(
    profile = profile,
    base_path = base_path,
    config_path = config_path,
    scale = scale
  )
}

cat("pipeline.R loaded\n")