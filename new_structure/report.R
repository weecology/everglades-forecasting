# =============================================================================
# report.R - Forecast and skill figures for disk-backed runs
#
# Run from the project root. Source utils.R before this file.
# Raw forecast .rds files are retained.
#
# Single-run entry point:
#   generate_plots(results, config, results_dir)
#
# Cross-scale entry point, after both runs finish:
#   compare_scales(
#     c(system = "results/system_run", subregion = "results/subregion_run"),
#     output_dir = "results/scale_comparison"
#   )
# =============================================================================
# Run from the project root. Source utils.R before this file.
# Raw forecast .rds files are retained.
#
# Single-run entry point:
#   generate_plots(results, config, results_dir)
#
# Cross-scale entry point, after both runs finish:
#   compare_scales(
#     c(system = "results/system_run", subregion = "results/subregion_run"),
#     output_dir = "results/scale_comparison"
#   )
# =============================================================================


library(dplyr)
library(tidyr)
library(ggplot2)

# -----------------------------------------------------------------------------
# GENERAL HELPERS
# -----------------------------------------------------------------------------

report_has_rows <- function(x) is.data.frame(x) && nrow(x) > 0L

report_valid_file <- function(path) {
  if (!file.exists(path)) return(FALSE)
  size <- file.info(path)$size
  !is.na(size) && size > 0L
}

report_attempt <- function(label, expression) {
  tryCatch(
    force(expression),
    error = function(e) {
      warning(label, ": ", conditionMessage(e), call. = FALSE)
      invisible(NULL)
    }
  )
}

report_batch_name <- function(stem, batch, total) {
  if (total == 1L) paste0(stem, ".png")
  else sprintf("%s_batch_%03d.png", stem, batch)
}

report_save_png <- function(plot, filename, width = 12, height = 7, dpi = 150) {
  disk_create_dir(dirname(filename))
  
  # The old plots used cairo. Fall back on platforms where cairo PNG
  # is unavailable, rather than dropping the figure.
  if (isTRUE(capabilities("cairo"))) {
    ggplot2::ggsave(
      filename, plot = plot, width = width, height = height,
      dpi = dpi, device = grDevices::png, type = "cairo",
      limitsize = FALSE
    )
  } else {
    ggplot2::ggsave(
      filename, plot = plot, width = width, height = height,
      dpi = dpi, limitsize = FALSE
    )
  }
  
  invisible(filename)
}

report_model_column <- function(df, framework) {
  candidate <- if (framework == "mvgam") "model" else ".model"
  if (!candidate %in% names(df)) {
    stop("Missing ", candidate, " column in ", framework, " metrics.")
  }
  candidate
}

report_windows <- function(results, framework) {
  direct <- results[[framework]]$window_objects
  if (length(direct)) return(direct)
  
  windows <- list()
  
  for (region_name in names(results$by_region %||% list())) {
    regional <- results$by_region[[region_name]][[framework]]
    
    for (window_name in names(regional$window_objects %||% list())) {
      record <- regional$window_objects[[window_name]]
      record$region <- region_name
      windows[[paste(region_name, window_name, sep = "::")]] <- record
    }
  }
  
  windows
}

report_resolve_file <- function(root, relative) {
  if (length(relative) != 1L || is.na(relative) || !nzchar(relative)) {
    stop("Missing file path in window metadata.")
  }
  
  filename <- file.path(root, relative)
  if (!file.exists(filename)) stop("Saved file not found: ", filename)
  filename
}

# -----------------------------------------------------------------------------
# RESULTS DIRECTORY
# -----------------------------------------------------------------------------

create_results_dir <- function(config, base_path = "results") {
  scale <- tolower(config$spatial$level %||% "system")
  species <- paste(
    unlist(config$spatial$include_species %||% "all"),
    collapse = "-"
  )
  
  models <- unique(c(
    unlist(config$models$mvgam %||% character()),
    unlist(config$models$fable %||% character())
  ))
  models <- models[!is.na(models) & nzchar(models)]
  
  if ("baseline" %in% models) {
    models <- c("baseline", models[models != "baseline"])
  }
  
  model_label <- if (length(models)) paste(models, collapse = "_")
  else "baseline"
  
  windows <- config$cv_windows %||% config$windows %||% 0L
  horizon <- config$test_years %||% config$forecast_horizon %||% 2L
  
  stem <- sprintf(
    "%s_%s_%s_%sw_%sh_%s",
    disk_safe_name(scale), disk_safe_name(species),
    disk_safe_name(model_label), windows, horizon,
    format(Sys.time(), "%Y%m%d-%H%M%S")
  )
  
  path <- file.path(base_path, stem)
  suffix <- 0L
  
  while (dir.exists(path)) {
    suffix <- suffix + 1L
    path <- file.path(base_path, paste0(stem, "_", suffix))
  }
  
  disk_create_dir(path)
  saveRDS(config, file.path(path, "base_config.rds"))
  cat("Results directory created:", path, "\n")
  path
}

# -----------------------------------------------------------------------------
# SKILL FIGURES: old plotting.R layout and filenames
# -----------------------------------------------------------------------------

skill_plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
}

prepare_skill_plot_data <- function(metrics, framework) {
  if (!report_has_rows(metrics)) return(tibble::tibble())
  
  model_col <- report_model_column(metrics, framework)
  required <- c("species", "test_start")
  missing <- setdiff(required, names(metrics))
  if (length(missing)) {
    stop("Missing metric columns: ", paste(missing, collapse = ", "))
  }
  
  skill_cols <- intersect(
    c("crps_skill", "rmse_skill", "rps_skill"),
    names(metrics)
  )
  if (!length(skill_cols)) return(tibble::tibble())
  
  df <- tibble::as_tibble(metrics)
  df$plot_model <- as.character(df[[model_col]])
  df$plot_series <- if ("region" %in% names(df)) {
    paste(df$species, df$region, sep = " / ")
  } else {
    as.character(df$species)
  }
  
  df |>
    dplyr::filter(plot_model != "baseline") |>
    dplyr::select(
      plot_model, plot_series, test_start, dplyr::all_of(skill_cols)
    ) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(skill_cols),
      names_to = "metric",
      values_to = "skill"
    ) |>
    dplyr::filter(is.finite(skill), !is.na(test_start))
}

save_skill_batch <- function(df, framework, results_dir, batch, total) {
  labels <- c(
    crps_skill = "CRPS Skill",
    rmse_skill = "RMSE Skill",
    rps_skill = "RPS Skill"
  )
  
  for (metric_name in unique(df$metric)) {
    part <- dplyr::filter(df, metric == .env$metric_name)
    
    p <- ggplot2::ggplot(
      part,
      ggplot2::aes(
        x = test_start, y = skill,
        colour = plot_model, group = plot_model
      )
    ) +
      ggplot2::geom_hline(
        yintercept = 0, linetype = "dashed", colour = "grey45"
      ) +
      ggplot2::geom_line(linewidth = 0.7) +
      ggplot2::geom_point(size = 1.7) +
      ggplot2::facet_wrap(~plot_series, scales = "free_y", ncol = 3) +
      ggplot2::labs(
        title = paste(labels[[metric_name]], "Over Time -", framework),
        x = "Test Start Year", y = labels[[metric_name]],
        colour = "Model"
      ) +
      skill_plot_theme()
    
    stem <- paste0(
      framework, "_",
      sub("_skill$", "", metric_name),
      "_skill_over_time"
    )
    
    report_save_png(
      p, file.path(results_dir, report_batch_name(stem, batch, total))
    )
  }
  
  df$metric_label <- unname(labels[df$metric])
  
  p_all <- ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = test_start, y = skill,
      colour = plot_model, group = plot_model
    )
  ) +
    ggplot2::geom_hline(
      yintercept = 0, linetype = "dashed", colour = "grey45"
    ) +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::geom_point(size = 1.3) +
    ggplot2::facet_wrap(
      ~metric_label + plot_series, scales = "free_y", ncol = 3
    ) +
    ggplot2::labs(
      title = paste("Baseline-relative skill -", framework),
      x = "Test Start Year", y = "Skill", colour = "Model"
    ) +
    skill_plot_theme()
  
  report_save_png(
    p_all,
    file.path(
      results_dir,
      report_batch_name(
        paste0(framework, "_all_skills_over_time"), batch, total
      )
    ),
    height = 10
  )
  
  winners <- df |>
    dplyr::group_by(plot_series, test_start, metric_label) |>
    dplyr::slice_max(skill, n = 1L, with_ties = TRUE) |>
    dplyr::ungroup() |>
    dplyr::count(plot_series, plot_model, metric_label, name = "wins")
  
  p_wins <- ggplot2::ggplot(
    winners,
    ggplot2::aes(x = plot_series, y = wins, fill = plot_model)
  ) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::facet_wrap(~metric_label, scales = "free_y") +
    ggplot2::labs(
      title = paste("Windows with highest skill -", framework),
      subtitle = "Baseline excluded; ties count for every tied model",
      x = "Series", y = "Window wins", fill = "Model"
    ) +
    skill_plot_theme() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
  
  report_save_png(
    p_wins,
    file.path(
      results_dir,
      report_batch_name(
        paste0(framework, "_best_model_counts"), batch, total
      )
    )
  )
  
  invisible(NULL)
}

plot_framework_skills <- function(
    metrics, framework, results_dir = "results", series_per_batch = 6L
) {
  series_per_batch <- positive_integer(
    series_per_batch, "series_per_batch"
  )
  
  disk_create_dir(results_dir)
  df <- prepare_skill_plot_data(metrics, framework)
  
  if (!nrow(df)) {
    message("No finite non-baseline skill scores for ", framework, ".")
    return(invisible(NULL))
  }
  
  keys <- c("plot_model", "plot_series", "test_start", "metric")
  if (anyDuplicated(as.data.frame(df[keys]))) {
    stop("Duplicate model/series/window/metric rows before plotting.")
  }
  
  series <- sort(unique(df$plot_series))
  batches <- split(
    series,
    ceiling(seq_along(series) / series_per_batch)
  )
  
  for (i in seq_along(batches)) {
    part <- dplyr::filter(
      df, plot_series %in% batches[[i]]
    )
    
    report_attempt(
      paste(framework, "skill batch", i),
      save_skill_batch(
        part, framework, results_dir, batch = i,
        total = length(batches)
      )
    )
    
    rm(part)
    gc(verbose = FALSE)
  }
  
  invisible(NULL)
}

# -----------------------------------------------------------------------------
# NATIVE PNGS: generated from saved forecast objects
# -----------------------------------------------------------------------------

report_draw_mvgam <- function(fc, index, filename) {
  grDevices::png(filename, width = 1600, height = 900, res = 150)
  device <- grDevices::dev.cur()
  
  on.exit({
    devices <- grDevices::dev.list()
    if (!is.null(devices) && device %in% devices) {
      grDevices::dev.off(which = device)
    }
  }, add = TRUE)
  
  p <- graphics::plot(fc, series = index)
  
  if (inherits(p, "ggplot") || inherits(p, "patchwork")) {
    print(p)
  }
  
  invisible(NULL)
}

report_plot_mvgam_file <- function(filename, overwrite = FALSE) {
  fc <- readRDS(filename)
  if (!inherits(fc, "mvgam_forecast")) {
    stop("Not an mvgam forecast: ", filename)
  }
  
  labels <- as.character(fc$series_names)
  if (!length(labels)) labels <- names(fc$forecasts)
  if (!length(labels)) stop("Cannot identify forecast series.")
  
  directory <- file.path(dirname(filename), "plots")
  disk_create_dir(directory)
  rows <- vector("list", length(labels))
  
  for (i in seq_along(labels)) {
    image_name <- sprintf(
      "series_%03d_%s.png", i, disk_safe_name(labels[i])
    )
    image <- file.path(directory, image_name)
    error_text <- ""
    
    status <- if (!overwrite && report_valid_file(image)) {
      "existing"
    } else {
      tryCatch({
        report_draw_mvgam(fc, i, image)
        if (!report_valid_file(image)) stop("PNG is empty.")
        "saved"
      }, error = function(e) {
        error_text <<- conditionMessage(e)
        if (file.exists(image)) unlink(image)
        "failed"
      })
    }
    
    rows[[i]] <- tibble::tibble(
      series = labels[i],
      series_index = i,
      filename = image_name,
      success = status != "failed",
      status = status,
      error = error_text
    )
  }
  
  manifest <- dplyr::bind_rows(rows)
  utils::write.csv(
    manifest, file.path(directory, "manifest.csv"), row.names = FALSE
  )
  if (all(manifest$success)) "saved" else "partial_or_failed"
}

report_plot_fable_file <- function(
    filename, record, results_dir,
    levels = c(80, 95), overwrite = FALSE
) {
  if (!requireNamespace("fabletools", quietly = TRUE) ||
      !requireNamespace("tsibble", quietly = TRUE)) {
    stop("fabletools and tsibble are required for fable plots.")
  }
  
  directory <- file.path(dirname(filename), "plots")
  disk_create_dir(directory)
  image <- file.path(directory, "forecast.png")
  
  if (!overwrite && report_valid_file(image)) return("existing")
  
  fc <- readRDS(filename)
  if (!inherits(fc, "fbl_ts")) stop("Not a native fable: ", filename)
  
  train <- readRDS(report_resolve_file(
    results_dir, record$train_file
  ))
  test <- readRDS(report_resolve_file(
    results_dir, record$test_file
  ))
  
  keys <- setdiff(tsibble::key_vars(fc), ".model")
  
  if (!all(keys %in% names(train))) {
    stop("Saved training data lacks fable series keys.")
  }
  
  history <- tsibble::as_tsibble(
    tibble::as_tibble(train),
    key = tidyselect::all_of(keys),
    index = year
  )
  
  p <- ggplot2::autoplot(fc, history, level = levels) +
    ggplot2::geom_point(
      data = tibble::as_tibble(test),
      mapping = ggplot2::aes(x = year, y = count),
      inherit.aes = FALSE, colour = "black", size = 1.8
    ) +
    ggplot2::labs(
      subtitle = paste0(
        "Training: ", record$train_start, "-", record$train_end,
        " | Forecast: ", record$test_start, "-", record$test_end
      ),
      x = "Year", y = "Count"
    ) +
    ggplot2::theme_classic(base_size = 12) +
    ggplot2::theme(legend.position = "bottom")
  
  report_save_png(p, image, width = 12, height = 8)
  "saved"
}

replot_disk_windows <- function(
    results, framework, results_dir = "results",
    levels = c(80, 95), overwrite = FALSE
) {
  windows <- report_windows(results, framework)
  
  if (!length(windows)) {
    message("No window records for ", framework, ".")
    return(invisible(tibble::tibble()))
  }
  
  rows <- list()
  
  for (window_key in names(windows)) {
    record <- windows[[window_key]]
    files <- record$model_files %||% list()
    
    for (model_name in names(files)) {
      error_text <- ""
      
      status <- tryCatch({
        filename <- report_resolve_file(
          results_dir, files[[model_name]]
        )
        
        if (framework == "mvgam") {
          report_plot_mvgam_file(filename, overwrite)
        } else {
          report_plot_fable_file(
            filename, record, results_dir,
            levels = levels, overwrite = overwrite
          )
        }
      }, error = function(e) {
        error_text <<- conditionMessage(e)
        warning(
          window_key, " / ", model_name, ": ", error_text,
          call. = FALSE
        )
        "failed"
      })
      
      rows[[length(rows) + 1L]] <- tibble::tibble(
        window_key = window_key,
        location = record$location %||% record$region %||% "joint",
        framework = framework,
        model = model_name,
        test_start = record$test_start,
        test_end = record$test_end,
        forecast_file = files[[model_name]],
        status = status,
        error = error_text
      )
      
      gc(verbose = FALSE)
    }
  }
  
  manifest <- dplyr::bind_rows(rows)
  
  if (nrow(manifest)) {
    utils::write.csv(
      manifest,
      file.path(results_dir, paste0(framework, "_replot_manifest.csv")),
      row.names = FALSE
    )
  }
  
  invisible(manifest)
}

plot_mvgam_windows <- function(
    results, results_dir = "results", overwrite = FALSE
) {
  replot_disk_windows(
    results, "mvgam", results_dir, overwrite = overwrite
  )
}

plot_fable_windows <- function(
    results, results_dir = "results",
    levels = c(80, 95), overwrite = FALSE
) {
  replot_disk_windows(
    results, "fable", results_dir,
    levels = levels, overwrite = overwrite
  )
}

# -----------------------------------------------------------------------------
# COMBINED PDF: one fragment per saved object; mvgam and fable supported
# -----------------------------------------------------------------------------

report_pdf_metadata <- function(filename, root) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  filename <- normalizePath(
    filename, winslash = "/", mustWork = TRUE
  )
  
  relative <- substring(filename, nchar(root) + 2L)
  parts <- strsplit(relative, "/", fixed = TRUE)[[1L]]
  w <- which(parts == "windows")
  
  if (length(w) != 1L || length(parts) < w + 3L) {
    stop("Unexpected forecast path: ", relative)
  }
  
  framework <- parts[w + 2L]
  
  if (!framework %in% c("mvgam", "fable")) {
    stop("Unexpected forecast framework: ", framework)
  }
  
  model <- if (length(parts) >= w + 4L) {
    parts[w + 3L]
  } else {
    framework
  }
  
  list(
    source_file = relative,
    scale = basename(root),
    window = parts[w + 1L],
    framework = framework,
    model = model,
    window_dir = file.path(
      root, paste(parts[seq_len(w + 1L)], collapse = "/")
    )
  )
}

report_pdf_title <- function(meta, model, series) {
  paste0(
    "Scale: ", meta$scale, " | Window: ", meta$window,
    "\nModel: ", model, " | Series: ", series
  )
}

report_render_pdf_object <- function(filename, fragment, root, levels) {
  meta <- report_pdf_metadata(filename, root)
  fc <- readRDS(filename)
  records <- list()
  
  grDevices::pdf(
    fragment, width = 12, height = 8, onefile = TRUE
  )
  device <- grDevices::dev.cur()
  
  on.exit({
    devices <- grDevices::dev.list()
    if (!is.null(devices) && device %in% devices) {
      grDevices::dev.off(which = device)
    }
  }, add = TRUE)
  
  add_record <- function(model, series) {
    tibble::tibble(
      source_file = meta$source_file,
      scale = meta$scale,
      window = meta$window,
      framework = meta$framework,
      model = model,
      series = series
    )
  }
  
  if (inherits(fc, "mvgam_forecast")) {
    labels <- as.character(fc$series_names)
    if (!length(labels)) labels <- names(fc$forecasts)
    if (!length(labels)) stop("Cannot identify mvgam series.")
    
    for (i in seq_along(labels)) {
      heading <- report_pdf_title(meta, meta$model, labels[i])
      p <- graphics::plot(fc, series = i)
      
      if (inherits(p, "patchwork")) {
        if (!requireNamespace("patchwork", quietly = TRUE)) {
          stop("Install patchwork to render mvgam PDFs.")
        }
        print(p + patchwork::plot_annotation(title = heading))
      } else if (inherits(p, "ggplot")) {
        print(p + ggplot2::labs(title = heading))
      } else {
        graphics::mtext(
          heading, side = 3, line = 0.5, cex = 0.65, adj = 0
        )
      }
      
      records[[length(records) + 1L]] <- add_record(
        meta$model, labels[i]
      )
    }
  } else if (inherits(fc, "fbl_ts")) {
    if (!requireNamespace("tsibble", quietly = TRUE) ||
        !requireNamespace("fabletools", quietly = TRUE)) {
      stop("fabletools and tsibble are required for fable PDFs.")
    }
    
    train <- tibble::as_tibble(readRDS(file.path(
      meta$window_dir, "train_data.rds"
    )))
    test <- tibble::as_tibble(readRDS(file.path(
      meta$window_dir, "test_data.rds"
    )))
    
    keys <- setdiff(tsibble::key_vars(fc), ".model")
    
    combinations <- tibble::as_tibble(fc) |>
      dplyr::select(dplyr::all_of(c(".model", keys))) |>
      dplyr::distinct()
    
    if (!nrow(combinations)) stop("No fable series to plot.")
    
    select_rows <- function(df, selected, columns) {
      keep <- rep(TRUE, nrow(df))
      
      for (key in columns) {
        if (!key %in% names(df)) stop("Missing key: ", key)
        keep <- keep &
          !is.na(df[[key]]) &
          as.character(df[[key]]) ==
          as.character(selected[[key]][1L])
      }
      
      which(keep)
    }
    
    for (i in seq_len(nrow(combinations))) {
      selected <- combinations[i, , drop = FALSE]
      fc_rows <- select_rows(fc, selected, c(".model", keys))
      train_rows <- select_rows(train, selected, keys)
      test_rows <- select_rows(test, selected, keys)
      
      if (!length(fc_rows) || !length(train_rows)) {
        stop("Missing fable forecast or history rows.")
      }
      
      fc_one <- fc[fc_rows, , drop = FALSE]
      
      history <- tsibble::as_tsibble(
        train[train_rows, , drop = FALSE],
        key = tidyselect::all_of(keys),
        index = year
      )
      
      observed <- test[test_rows, , drop = FALSE]
      model <- as.character(selected$.model[[1L]])
      
      series <- paste(
        vapply(
          keys,
          function(key) as.character(selected[[key]][[1L]]),
          character(1)
        ),
        collapse = " / "
      )
      
      if (!nzchar(series)) series <- "series"
      
      p <- ggplot2::autoplot(
        fc_one, history, level = levels
      ) +
        ggplot2::geom_point(
          data = observed,
          mapping = ggplot2::aes(x = year, y = count),
          inherit.aes = FALSE, colour = "black"
        ) +
        ggplot2::labs(
          title = report_pdf_title(meta, model, series),
          x = "Year", y = "Count"
        ) +
        ggplot2::theme_classic(base_size = 11)
      
      print(p)
      records[[length(records) + 1L]] <- add_record(model, series)
    }
  } else {
    stop(
      "Unsupported forecast class: ",
      paste(class(fc), collapse = ", ")
    )
  }
  
  grDevices::dev.off(which = device)
  dplyr::bind_rows(records)
}

build_combined_forecast_pdf <- function(
    root, levels = c(80, 95)
) {
  if (!requireNamespace("qpdf", quietly = TRUE) ||
      !requireNamespace("pdftools", quietly = TRUE)) {
    stop("Install qpdf and pdftools to build combined PDFs.")
  }
  
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  
  files <- sort(list.files(
    root, pattern = "^forecast\\.rds$",
    recursive = TRUE, full.names = TRUE
  ))
  
  if (!length(files)) {
    message("No forecast.rds files under: ", root)
    return(invisible(NULL))
  }
  
  fragment_dir <- file.path(root, "forecast_pdf_fragments")
  disk_create_dir(fragment_dir)
  
  fragments <- character()
  page_parts <- list()
  failures <- list()
  
  for (i in seq_along(files)) {
    fragment <- file.path(
      fragment_dir, sprintf("forecast_%05d.pdf", i)
    )
    
    result <- tryCatch({
      pages <- report_render_pdf_object(
        files[i], fragment, root, levels
      )
      
      if (!nrow(pages) ||
          pdftools::pdf_info(fragment)$pages != nrow(pages)) {
        stop("Fragment page count does not match expected series.")
      }
      
      pages
    }, error = function(e) {
      failures[[length(failures) + 1L]] <<- tibble::tibble(
        source_file = files[i],
        error = conditionMessage(e)
      )
      NULL
    })
    
    if (!is.null(result)) {
      fragments <- c(fragments, fragment)
      page_parts[[length(page_parts) + 1L]] <- result
    }
    
    gc(verbose = FALSE)
  }
  
  failure_table <- if (length(failures)) {
    dplyr::bind_rows(failures)
  } else {
    tibble::tibble(source_file = character(), error = character())
  }
  
  utils::write.csv(
    failure_table,
    file.path(root, "forecast_pdf_failures.csv"),
    row.names = FALSE
  )
  
  if (!length(fragments)) {
    warning(
      "No forecast PDFs rendered; inspect forecast_pdf_failures.csv.",
      call. = FALSE
    )
    return(invisible(NULL))
  }
  
  final <- file.path(root, "all_models_forecasts.pdf")
  
  # Preserve a pre-existing PDF instead of replacing it.
  if (file.exists(final)) {
    final <- file.path(
      root,
      paste0(
        "all_models_forecasts_",
        format(Sys.time(), "%Y%m%d-%H%M%S"), ".pdf"
      )
    )
  }
  
  temporary <- tempfile(
    pattern = "combined_", tmpdir = root, fileext = ".pdf"
  )
  
  qpdf::pdf_combine(input = fragments, output = temporary)
  
  manifest <- dplyr::bind_rows(page_parts)
  
  if (pdftools::pdf_info(temporary)$pages != nrow(manifest)) {
    stop("Combined PDF page-count verification failed: ", temporary)
  }
  
  if (!file.rename(temporary, final)) {
    stop("Could not publish combined PDF: ", temporary)
  }
  
  manifest$page <- seq_len(nrow(manifest))
  
  utils::write.csv(
    manifest,
    file.path(root, "forecast_pdf_manifest.csv"),
    row.names = FALSE
  )
  
  cat(
    "Combined PDF saved:", final,
    "| pages:", nrow(manifest),
    "| failures:", nrow(failure_table), "\n"
  )
  
  invisible(manifest)
}

# -----------------------------------------------------------------------------
# SINGLE-RUN PLOT ORCHESTRATOR
# -----------------------------------------------------------------------------

generate_plots <- function(results, config, results_dir) {
  disk_create_dir(results_dir)
  options <- config$plots %||% list()
  
  for (framework in c("mvgam", "fable")) {
    metrics <- results[[framework]]$metrics
    
    if (report_has_rows(metrics)) {
      report_attempt(
        paste(framework, "skill figures"),
        plot_framework_skills(
          metrics, framework, results_dir,
          series_per_batch = options$series_per_batch %||% 6L
        )
      )
    }
  }
  
  if (isTRUE(options$native_mvgam %||% FALSE) &&
      !is.null(results$mvgam)) {
    report_attempt(
      "Native mvgam PNGs",
      plot_mvgam_windows(
        results, results_dir,
        overwrite = isTRUE(options$overwrite)
      )
    )
  }
  
  if (isTRUE(options$native_fable %||% FALSE) &&
      !is.null(results$fable)) {
    report_attempt(
      "Native fable PNGs",
      plot_fable_windows(
        results, results_dir,
        levels = options$interval_levels %||% c(80, 95),
        overwrite = isTRUE(options$overwrite)
      )
    )
  }
  
  if (isTRUE(options$generate_forecast_pdfs %||% TRUE)) {
    report_attempt(
      "Combined forecast PDF",
      build_combined_forecast_pdf(
        results_dir,
        levels = options$interval_levels %||% c(80, 95)
      )
    )
  }
  
  cat("Plotting finished. Output:", results_dir, "\n")
  invisible(NULL)
}

# -----------------------------------------------------------------------------
# CROSS-SCALE FIGURES FROM ALREADY-SAVED RUNS
#
# Scale delta = system skill - mean subregional skill.
# This is NOT skill from an aggregated regional predictive distribution.
# -----------------------------------------------------------------------------

report_read_run <- function(path) {
  filename <- file.path(path, "forecast_results.rds")
  
  if (!file.exists(filename)) {
    stop("No forecast_results.rds in: ", path)
  }
  
  readRDS(filename)
}

compare_scales <- function(
    run_dirs,
    output_dir = "results/scale_comparison"
) {
  if (is.null(names(run_dirs)) ||
      !all(c("system", "subregion") %in% names(run_dirs))) {
    stop(
      "Supply named paths including system and subregion, ",
      "e.g. c(system = '...', subregion = '...')."
    )
  }
  
  disk_create_dir(output_dir)
  
  metric_parts <- list()
  metric_labels <- c(
    crps_skill = "CRPS Skill",
    rmse_skill = "RMSE Skill",
    rps_skill = "RPS Skill"
  )
  
  for (scale in names(run_dirs)) {
    saved <- report_read_run(run_dirs[[scale]])
    
    for (framework in c("mvgam", "fable")) {
      metrics <- saved[[framework]]$metrics
      if (!report_has_rows(metrics)) next
      
      model_col <- report_model_column(metrics, framework)
      required <- c("species", "test_start")
      if (!all(required %in% names(metrics))) {
        stop("Missing scale-comparison columns in ", run_dirs[[scale]])
      }
      
      skill_cols <- intersect(names(metric_labels), names(metrics))
      if (!length(skill_cols)) next
          
          df <- tibble::as_tibble(metrics)
          
          df$model <- as.character(df[[model_col]])
          
          part <- df |>
            dplyr::filter(model != "baseline") |>
            dplyr::select(
              model, species, test_start,
              dplyr::any_of(c("region", ".type")),
              dplyr::all_of(skill_cols)
            ) |>
            tidyr::pivot_longer(
              cols = dplyr::all_of(skill_cols),
              names_to = "metric",
              values_to = "skill_score"
            ) |>
            dplyr::mutate(
              scale = .env$scale,
              framework = .env$framework,
              model_key = paste(framework, model, sep = "_"),
              metric_label = unname(metric_labels[metric])
            )
          
          metric_parts[[length(metric_parts) + 1L]] <- part
    }
  }
  
  if (!length(metric_parts)) {
    stop("No non-baseline skill rows found in selected runs.")
  }
  
  raw <- dplyr::bind_rows(metric_parts)
  
  # Preserve non-finite values in the raw export, as in run_all_scales.R.
  utils::write.csv(
    raw, file.path(output_dir, "window_skill_all_scales.csv"),
    row.names = FALSE
  )
  
  # Filter finite rows and apply lower-tail winsorizing at -1
  finite <- dplyr::filter(
    raw, is.finite(skill_score), !is.na(test_start)
  ) |>
    dplyr::mutate(skill_score = pmax(skill_score, -1))
  
  if (!nrow(finite)) stop("No finite skill values for comparison.")
  
  group_keys <- c(
    "model_key", "framework", "species", "test_start",
    "metric", "metric_label", "scale",
    intersect(".type", names(finite))
  )
  
  scale_means <- finite |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_keys))) |>
    dplyr::summarise(
      skill_score = mean(skill_score),
      n_metric_rows = dplyr::n(),
      .groups = "drop"
    )
  
  utils::write.csv(
    scale_means,
    file.path(output_dir, "window_skill_scale_means.csv"),
    row.names = FALSE
  )
  
  summary_table <- scale_means |>
    dplyr::group_by(model_key, framework, scale, metric) |>
    dplyr::summarise(
      mean_skill = mean(skill_score),
      median_skill = stats::median(skill_score),
      n_window_rows = dplyr::n(),
      .groups = "drop"
    )
  
  utils::write.csv(
    summary_table,
    file.path(output_dir, "all_models_summary.csv"),
    row.names = FALSE
  )
  
  colours <- c(
    system = "#2166AC",
    subregion = "#B2182B",
    colony = "#1B7837"
  )
  
  for (key in unique(scale_means$model_key)) {
    part <- dplyr::filter(
      scale_means, model_key == .env$key
    )
    model_dir <- file.path(output_dir, disk_safe_name(key))
    disk_create_dir(model_dir)
    
    p <- ggplot2::ggplot(
      part,
      ggplot2::aes(
        x = test_start, y = skill_score,
        colour = scale, group = scale
      )
    ) +
      ggplot2::geom_hline(
        yintercept = 0, linetype = "dashed", colour = "grey50"
      ) +
      ggplot2::geom_line() +
      ggplot2::geom_point(size = 2) +
      ggplot2::facet_grid(
        species ~ metric_label, scales = "free_y"
      ) +
      ggplot2::scale_colour_manual(values = colours) +
      ggplot2::theme_classic(base_size = 11) +
      ggplot2::theme(legend.position = "bottom") +
      ggplot2::labs(
        title = paste(key, "— skill by spatial scale"),
        subtitle = "Spatial-scale points are means of available regional metric rows",
        x = "Forecast start year",
        y = "Skill versus baseline",
        colour = "Scale"
      )
    
    report_attempt(
      paste(key, "scale plot"),
      report_save_png(
        p, file.path(model_dir, "window_skill_by_scale.png"),
        height = max(6, dplyr::n_distinct(part$species) * 2),
        dpi = 200
      )
    )
  }
  
  delta_keys <- setdiff(group_keys, "scale")
  
  cross_delta <- scale_means |>
    dplyr::filter(scale %in% c("system", "subregion")) |>
    dplyr::select(
      dplyr::all_of(delta_keys), scale, skill_score
    ) |>
    tidyr::pivot_wider(
      id_cols = dplyr::all_of(delta_keys),
      names_from = scale,
      values_from = skill_score
    )
  
  for (scale in c("system", "subregion")) {
    if (!scale %in% names(cross_delta)) {
      cross_delta[[sc]] <- rep(NA_real_, nrow(cross_delta))
    }
  }
  
  cross_delta <- cross_delta |>
    dplyr::filter(is.finite(system), is.finite(subregion)) |>
    dplyr::mutate(delta_skill = system - subregion)
  
  utils::write.csv(
    cross_delta,
    file.path(output_dir, "all_models_window_delta.csv"),
    row.names = FALSE
  )
  
  if (!nrow(cross_delta)) {
    warning(
      "No matching finite system/subregion rows; ",
      "check models, species, metrics and test years.",
      call. = FALSE
    )
    return(invisible(list(
      raw = raw, scale_means = scale_means,
      delta = cross_delta
    )))
  }
  
  for (key in unique(cross_delta$model_key)) {
    part <- dplyr::filter(
      cross_delta, model_key == .env$key
    )
    model_dir <- file.path(output_dir, disk_safe_name(key))
    disk_create_dir(model_dir)
    
    utils::write.csv(
      part, file.path(model_dir, "window_delta_skill.csv"),
      row.names = FALSE
    )
    
    p <- ggplot2::ggplot(
      part,
      ggplot2::aes(
        x = test_start, y = delta_skill,
        colour = metric_label, group = metric_label
      )
    ) +
      ggplot2::geom_hline(
        yintercept = 0, linetype = "dashed", colour = "grey50"
      ) +
      ggplot2::geom_line() +
      ggplot2::geom_point(size = 2) +
      ggplot2::facet_wrap(~species, scales = "free_y") +
      ggplot2::theme_classic(base_size = 11) +
      ggplot2::theme(legend.position = "bottom") +
      ggplot2::labs(
        title = paste(
          key, "— system minus mean subregional skill"
        ),
        subtitle = paste(
          "Positive: system skill is higher;",
          "negative: mean subregional skill is higher"
        ),
        x = "Forecast start year",
        y = "Skill difference",
        colour = "Metric"
      )
    
    report_attempt(
      paste(key, "delta plot"),
      report_save_png(
        p, file.path(model_dir, "window_delta_skill.png"),
        width = 12, height = 8, dpi = 200
      )
    )
  }
  
  p_all <- ggplot2::ggplot(
    cross_delta,
    ggplot2::aes(
      x = test_start, y = delta_skill,
      colour = model_key, group = model_key
    )
  ) +
    ggplot2::geom_hline(
      yintercept = 0, linetype = "dashed", colour = "grey50"
    ) +
    ggplot2::geom_line() +
    ggplot2::geom_point(size = 2) +
    ggplot2::facet_grid(
      species ~ metric_label, scales = "free_y"
    ) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(legend.position = "bottom") +
    ggplot2::labs(
      title = "System minus mean subregional skill",
      subtitle = "Unclipped scores; matching forecast start years",
      x = "Forecast start year",
      y = "Skill difference",
      colour = "Model"
    )
  
  report_attempt(
    "All-model delta plot",
    report_save_png(
      p_all,
      file.path(output_dir, "all_models_window_delta.png"),
      width = 14,
      height = max(
        7, dplyr::n_distinct(cross_delta$species) * 2
      ),
      dpi = 200
    )
  )
  
  p_ecdf <- ggplot2::ggplot(
    cross_delta,
    ggplot2::aes(
      x = delta_skill, colour = model_key
    )
  ) +
    ggplot2::stat_ecdf() +
    ggplot2::geom_vline(
      xintercept = 0, linetype = "dashed", colour = "grey50"
    ) +
    ggplot2::facet_wrap(
      ~metric_label, scales = "free_x"
    ) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(legend.position = "bottom") +
    ggplot2::labs(
      title = "Distribution of scale skill differences",
      x = "System minus mean subregional skill",
      y = "Empirical cumulative probability",
      colour = "Model"
    )
  
  report_attempt(
    "Scale delta ECDF",
    report_save_png(
      p_ecdf,
      file.path(output_dir, "all_models_delta_ecdf.png"),
      width = 12, height = 8, dpi = 200
    )
  )
  
  invisible(list(
    raw = raw,
    scale_means = scale_means,
    delta = cross_delta
  ))
}

cat("report.R loaded\n")