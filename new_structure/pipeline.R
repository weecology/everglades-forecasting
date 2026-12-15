# =============================================================================
# pipeline.R - Forecasting pipeline orchestration
# =============================================================================

library(dplyr)

source("new_structure/utils.R")
source("new_structure/data.R")
source("new_structure/fit.R")
source("new_structure/evaluate.R")
source("new_structure/report.R")

run_forecasting_pipeline <- function(profile     = NULL,
                                     base_path   = "results",
                                     config_path = "config.yml",
                                     scale       = NULL,
                                     config      = NULL) {
  
  profile_used <- profile %||% Sys.getenv("R_CONFIG_ACTIVE", unset = "default")
  
  if (is.null(config)) {
    if (!file.exists(config_path)) {
      stop("Config file not found: ", config_path)
    }
    cfg <- config::get(config = profile_used, file = config_path)
  } else {
    if (!is.list(config)) {
      stop("config must be a valid configuration list.")
    }
    cfg <- config
    profile_used <- paste0(profile_used, " [custom]")
  }
  
  cfg$spatial <- cfg$spatial %||% list()
  cfg$models  <- cfg$models  %||% list()
  cfg$cache   <- cfg$cache   %||% list()
  cfg$plots   <- cfg$plots   %||% list()
  
  if (!is.null(scale)) cfg$spatial$level <- scale
  cfg$spatial$level <- cfg$spatial$level %||% "system"
  
  if (!cfg$spatial$level %in% c("system", "subregion", "colony")) {
    stop("Spatial level must be system, subregion, or colony.")
  }
  
  cfg$models$mvgam <- unique(as.character(unlist(cfg$models$mvgam %||% character())))
  cfg$models$fable <- unique(as.character(unlist(cfg$models$fable %||% character())))
  
  # Respect explicit framework enablement flags
  cfg$run_mvgam <- if (!is.null(cfg$run_mvgam)) isTRUE(cfg$run_mvgam) else length(cfg$models$mvgam) > 0L
  cfg$run_fable <- if (!is.null(cfg$run_fable)) isTRUE(cfg$run_fable) else length(cfg$models$fable) > 0L
  
  if (!cfg$run_mvgam && !cfg$run_fable) {
    stop("Enable at least one framework in config.")
  }
  
  for (fw in c("mvgam", "fable")) {
    if (isTRUE(cfg[[paste0("run_", fw)]]) && !length(cfg$models[[fw]])) {
      stop("Framework ", fw, " is enabled but has no models selected.")
    }
  }
  
  cfg$train_years <- positive_integer(cfg$train_years %||% 20L, "train_years")
  cfg$test_years  <- positive_integer(cfg$forecast_horizon %||% cfg$test_years %||% 2L, "forecast_horizon")
  cfg$forecast_horizon <- cfg$test_years
  
  if (!is.null(cfg$cv_windows)) {
    cfg$cv_windows <- positive_integer(cfg$cv_windows, "cv_windows")
  }
  
  cfg$use_ordinal <- isTRUE(cfg$use_ordinal %||% FALSE)
  
  cat("\n=== Pipeline start:", profile_used, "===\n")
  
  # Load model scripts dynamically
  if (cfg$run_mvgam) {
    for (model_name in cfg$models$mvgam) {
      model_file <- file.path("models", paste0("mvgam_", model_name, ".R"))
      if (!file.exists(model_file)) stop("Missing model script: ", model_file)
      source(model_file, local = .GlobalEnv)
      fn_name <- paste0("fit_mvgam_", model_name)
      if (!exists(fn_name, envir = .GlobalEnv, mode = "function", inherits = FALSE)) {
        stop("Model script did not define ", fn_name)
      }
    }
  }
  
  if (cfg$run_fable) {
    model_file <- file.path("models", "fable_models.R")
    if (!file.exists(model_file)) stop("Missing model script: ", model_file)
    source(model_file, local = .GlobalEnv)
    if (!exists("make_fable_forecasts", envir = .GlobalEnv, mode = "function", inherits = FALSE)) {
      stop("models/fable_models.R did not define make_fable_forecasts().")
    }
  }
  
  if (isTRUE(cfg$use_ordinal)) {
    for (fw in c("mvgam", "fable")) {
      if (isTRUE(cfg[[paste0("run_", fw)]]) && !"baseline" %in% cfg$models[[fw]]) {
        warning(fw, " has no baseline model; baseline-relative skill will be NA.", call. = FALSE)
      }
    }
  }
  
  results_dir <- create_results_dir(cfg, base_path = base_path)
  cfg$output_dir   <- results_dir
  cfg$.results_dir <- results_dir
  
  assign("CONFIG", cfg, envir = .GlobalEnv)
  assign("run_folder", results_dir, envir = .GlobalEnv)
  
  disk_save_rds(cfg, file.path(results_dir, "config.rds"))
  cat("Results:", results_dir, "\n")
  
  # ------------------- DATA -------------------
  observations <- get_wading_bird_data(
    config = cfg,
    path   = ".",
    cache  = isTRUE(cfg$cache$data %||% TRUE)
  ) |> tibble::as_tibble()
  
  required <- c("year", "species", "count")
  missing <- setdiff(required, names(observations))
  if (length(missing)) stop("Data is missing columns: ", paste(missing, collapse = ", "))
  
  if (cfg$spatial$level == "system") {
    observations <- dplyr::select(observations, -dplyr::any_of("region"))
  } else {
    if (!"region" %in% names(observations) || anyNA(observations$region)) {
      stop("Spatial data requires non-missing region values.")
    }
    observations$region <- as.character(observations$region)
  }
  
  disk_save_rds(observations, file.path(results_dir, "data.rds"))
  cat("Data rows:", nrow(observations), "| years:", min(observations$year), "-", max(observations$year), "\n")
  
  # ----------- OPTIONAL FIXED ORDINAL BREAKS -----------
  breaks <- NULL
  if (cfg$use_ordinal && !isTRUE(cfg$sliding_window_breaks %||% TRUE)) {
    warning("Fixed ordinal breaks use the full dataset. Set sliding_window_breaks: true to avoid leakage.", call. = FALSE)
    breaks <- ordinal_thresholds(observations, cfg)
    disk_save_rds(breaks, file.path(results_dir, "ordinal_breaks.rds"))
  }
  
  # ---------------- FRAMEWORK RUNNER ----------------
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
      data               = input_data,
      make_forecast      = forecast_fn,
      train_years        = cfg$train_years,
      test_years         = cfg$test_years,
      cv_windows         = cfg$cv_windows,
      framework          = framework,
      config             = cfg,
      models_to_run      = cfg$models[[framework]],
      use_ordinal        = cfg$use_ordinal,
      precomputed_breaks = input_breaks
    )
  }
  
  results <- list()
  run_by_region <- isTRUE(cfg$spatial$run_by_region) && cfg$spatial$level != "system"
  
  if (run_by_region) {
    regional <- list()
    for (region_name in sort(unique(observations$region))) {
      cat("\n--- Region:", region_name, "---\n")
      region_data <- dplyr::filter(observations, region == .env$region_name)
      region_breaks <- breaks
      if (!is.null(region_breaks) && "region" %in% names(region_breaks)) {
        region_breaks <- dplyr::filter(region_breaks, region == .env$region_name)
      }
      regional[[region_name]] <- list()
      for (fw in frameworks) {
        regional[[region_name]][[fw]] <- run_framework(region_data, fw, region_breaks)
      }
      disk_save_rds(list(by_region = regional), file.path(results_dir, "regional_checkpoint.rds"))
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
        metrics   = dplyr::bind_rows(lapply(fw_results, `[[`, "metrics")),
        cv_info   = list(
          train_years = cfg$train_years,
          test_years  = cfg$test_years,
          by_region   = lapply(fw_results, `[[`, "cv_info")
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
  
  # ------------------- SAVE RESULTS -------------------
  disk_save_rds(results, file.path(results_dir, "forecast_results.rds"))
  metrics_only <- lapply(results[frameworks], function(x) x$metrics)
  disk_save_rds(metrics_only, file.path(results_dir, "metrics_only.rds"))
  assign("results", results, envir = .GlobalEnv)
  
  total_forecasts <- sum(vapply(
    results[frameworks],
    function(x) if (!is.data.frame(x$forecasts)) 0L else nrow(x$forecasts),
    integer(1)
  ))
  
  if (total_forecasts == 0L) {
    stop("No forecast rows were produced. Inspect window metadata under: ", results_dir)
  }
  
  for (fw in frameworks) {
    metrics <- results[[fw]]$metrics
    if (is.data.frame(metrics) && nrow(metrics)) {
      for (col in c("crps_skill", "rmse_skill", "rps_skill")) {
        if (!col %in% names(metrics)) metrics[[col]] <- NA_real_
      }
      results[[fw]]$metrics <- metrics
    }
  }
  
  disk_save_rds(results, file.path(results_dir, "forecast_results.rds"))
  assign("results", results, envir = .GlobalEnv)
  
  # ------------------- REPORT -------------------
  if (isTRUE(cfg$plots$enabled %||% TRUE)) {
    tryCatch(
      generate_plots(results, cfg, results_dir),
      error = function(e) {
        warning("Report generation failed: ", conditionMessage(e), call. = FALSE)
      }
    )
  }
  
  for (fw in frameworks) {
    cat("\nFramework:", fw, "\n")
    print_cv_summary(results[[fw]])
  }
  
  cat("\nResults saved to:", results_dir, "\n")
  invisible(list(results = results, results_dir = results_dir, config = cfg))
}

run_single_scale <- function(scale,
                             profile     = NULL,
                             base_path   = "results",
                             config_path = "config.yml",
                             config      = NULL) {
  run_forecasting_pipeline(
    profile     = profile,
    base_path   = base_path,
    config_path = config_path,
    scale       = scale,
    config      = config
  )
}

# =============================================================================
# MULTI-SCALE RUN
# =============================================================================

run_all_scales <- function(
    profile         = "run_all_scales_test",
    scales          = c("system", "subregion"),
    species         = "top6",
    models          = c("mvgam"),
    mvgam_models    = c("baseline", "ar"),
    fable_models    = c("baseline", "arima"),
    exclude_ordinal = FALSE,
    mvgam_family    = "nb",
    windows         = NA,
    horizon         = 2L,
    train_years     = NULL,
    exclude_regions = c("bigcypress", "coastal"),
    run_by_region   = FALSE,
    base_path       = "results",
    parent_dir_name = NULL,
    seed            = NULL
) {
  valid_scales <- c("system", "subregion", "colony")
  bad_scales   <- setdiff(scales, valid_scales)
  if (length(bad_scales)) {
    stop("Unrecognised scale(s): ", paste(bad_scales, collapse = ", "),
         ". Choose from: ", paste(valid_scales, collapse = ", "))
  }
  
  if (length(scales) < 2L) {
    stop("Supply at least two scales to compare.")
  }
  
  valid_frameworks <- c("mvgam", "fable")
  bad_frameworks   <- setdiff(models, valid_frameworks)
  if (length(bad_frameworks)) {
    stop("Unrecognised framework(s): ", paste(bad_frameworks, collapse = ", "))
  }
  
  valid_families <- c("nb", "gaussian", "poisson", "beta")
  if (!mvgam_family %in% valid_families) {
    stop("Unrecognised mvgam_family: ", mvgam_family)
  }
  
  horizon    <- positive_integer(horizon, "horizon")
  cv_windows <- if (is.na(windows) || is.null(windows)) NULL else positive_integer(windows, "windows")
  
  if ("mvgam" %in% models && !"baseline" %in% mvgam_models) {
    mvgam_models <- c("baseline", mvgam_models)
  }
  if ("fable" %in% models && !"baseline" %in% fable_models) {
    fable_models <- c("baseline", fable_models)
  }
  
  forecast_totals <- length(species) == 1L && tolower(as.character(species)) == "total"
  include_species <- if (forecast_totals) "top6" else species
  
  if (forecast_totals) {
    incompatible <- c("species_specific", "trait", "trait2")
    if (length(intersect(mvgam_models, incompatible))) {
      removed      <- intersect(mvgam_models, incompatible)
      mvgam_models <- setdiff(mvgam_models, incompatible)
      warning("Removed models incompatible with totals: ", paste(removed, collapse = ", "), call. = FALSE)
    }
  }
  
  if (!is.null(profile)) {
    Sys.setenv(R_CONFIG_ACTIVE = profile)
  }
  
  cfg <- config::get()
  
  cfg$spatial                 <- cfg$spatial %||% list()
  cfg$models                  <- cfg$models  %||% list()
  
  cfg$spatial$include_species <- include_species
  cfg$spatial$forecast_totals <- forecast_totals
  cfg$spatial$exclude_regions <- unique(c(
    unlist(cfg$spatial$exclude_regions %||% character()),
    exclude_regions
  ))
  cfg$spatial$run_by_region   <- run_by_region
  
  cfg$run_mvgam               <- "mvgam" %in% models
  cfg$run_fable               <- "fable" %in% models
  cfg$models$mvgam            <- if ("mvgam" %in% models) mvgam_models else character()
  cfg$models$fable            <- if ("fable" %in% models) fable_models else character()
  
  cfg$family                  <- mvgam_family
  cfg$test_years              <- horizon
  cfg$forecast_horizon        <- horizon
  cfg$cv_windows              <- cv_windows
  cfg$use_ordinal             <- !isTRUE(exclude_ordinal)
  
  if (!is.null(train_years)) {
    cfg$train_years <- positive_integer(train_years, "train_years")
  }
  
  assign("CONFIG", cfg, envir = .GlobalEnv)
  
  # Check preflight calendar range alignments
  cat("\n=== Preflight: checking calendar ranges ===\n")
  year_ranges <- list()
  
  for (scale in scales) {
    cfg_check               <- cfg
    cfg_check$spatial$level <- scale
    
    df <- suppressMessages(
      tibble::as_tibble(get_wading_bird_data(config = cfg_check, cache = TRUE))
    )
    
    year_ranges[[scale]] <- c(min(df$year), max(df$year))
    cat(sprintf("  %-12s: %d - %d | %d rows\n",
                scale, year_ranges[[scale]][1], year_ranges[[scale]][2], nrow(df)))
    rm(df)
    gc(verbose = FALSE)
  }
  
  if (length(unique(lapply(year_ranges, as.character))) > 1L) {
    stop("Selected scales have different calendar ranges. Align them before comparing.")
  }
  
  cat("Calendar ranges match.\n\n")
  
  # ---------------------------------------------------------------------------
  # CREATE DETAILED PARENT DIRECTORY
  # ---------------------------------------------------------------------------
  if (is.null(parent_dir_name)) {
    scales_str  <- paste(scales, collapse = "-")
    species_str <- if (forecast_totals) "total" else paste(include_species, collapse = "-")
    
    all_active_models <- unique(c(cfg$models$mvgam, cfg$models$fable))
    all_active_models <- all_active_models[all_active_models != ""]
    models_str <- if (length(all_active_models)) paste(all_active_models, collapse = "_") else "baseline"
    
    win_str  <- cv_windows %||% 0L
    horiz_str <- horizon
    stamp    <- format(Sys.time(), "%Y%m%d-%H%M%S")
    
    parent_dir_name <- sprintf(
      "scale_comparison_%s_%s_%s_%sw_%sh_%s",
      disk_safe_name(scales_str),
      disk_safe_name(species_str),
      disk_safe_name(models_str),
      win_str,
      horiz_str,
      stamp
    )
  }
  
  master_run_dir <- file.path(base_path, parent_dir_name)
  disk_create_dir(master_run_dir)
  saveRDS(cfg, file.path(master_run_dir, "master_config.rds"))
  
  cat("Master multi-scale folder created:", master_run_dir, "\n\n")
  
  # ---------------------------------------------------------------------------
  # Run scales into the parent folder
  # ---------------------------------------------------------------------------
  run_dirs        <- character(length(scales))
  names(run_dirs) <- scales
  run_records     <- list()
  
  for (scale in scales) {
    cat(sprintf("=== Running scale: %-12s ===\n", scale))
    if (!is.null(seed)) set.seed(seed)
    
    started <- Sys.time()
    failure <- NA_character_
    status  <- "failed"
    
    scale_cfg <- cfg
    scale_cfg$spatial$level <- scale
    
    completed <- tryCatch({
      result <- run_forecasting_pipeline(
        profile   = profile,
        base_path = master_run_dir,
        config    = scale_cfg
      )
      
      run_dirs[[scale]] <- result$results_dir
      status            <- "completed"
      TRUE
    }, error = function(e) {
      failure <<- conditionMessage(e)
      FALSE
    })
    
    elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    
    if (completed) {
      cat(sprintf("  Completed in %.0f seconds. Saved: %s\n\n", elapsed, run_dirs[[scale]]))
    } else {
      cat(sprintf("  FAILED: %s\n\n", failure))
      writeLines(c(paste("Scale:", scale), paste("Error:", failure)),
                 file.path(master_run_dir, paste0("FAILED_", scale, ".txt")))
    }
    
    run_records[[scale]] <- tibble::tibble(
      scale           = scale,
      status          = status,
      result_dir      = run_dirs[[scale]],
      elapsed_seconds = elapsed,
      error           = failure
    )
    
    gc(verbose = FALSE)
  }
  
  run_manifest <- dplyr::bind_rows(run_records)
  utils::write.csv(run_manifest, file.path(master_run_dir, "scale_run_manifest.csv"), row.names = FALSE)
  
  completed_dirs <- run_dirs[run_dirs != ""]
  
  if (length(completed_dirs) < 2L) {
    warning("Fewer than two scales completed; skipping comparison generation.", call. = FALSE)
    return(invisible(list(
      master_dir   = master_run_dir,
      run_dirs     = run_dirs,
      run_manifest = run_manifest,
      comparison   = NULL
    )))
  }
  
  # Comparison plots go into a dedicated subfolder inside the master directory
  comparison_dir <- file.path(master_run_dir, "comparison")
  
  cat("=== Generating scale comparison figures ===\n")
  cat("Output:", comparison_dir, "\n\n")
  
  comparison <- tryCatch(
    compare_scales(run_dirs = completed_dirs, output_dir = comparison_dir),
    error = function(e) {
      warning("Scale comparison failed: ", conditionMessage(e), call. = FALSE)
      NULL
    }
  )
  
  cat("\n=== Multi-scale run complete ===\n")
  cat("Master directory:", master_run_dir, "\n")
  for (scale in names(run_dirs)) {
    cat(sprintf("  %-12s: %s\n", scale, run_dirs[[scale]]))
  }
  cat("Comparison output:", comparison_dir, "\n")
  
  invisible(list(
    master_dir     = master_run_dir,
    run_dirs       = run_dirs,
    run_manifest   = run_manifest,
    comparison_dir = comparison_dir,
    comparison     = comparison,
    config         = cfg
  ))
}

cat("pipeline.R loaded\n")