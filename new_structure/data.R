# =============================================================================
# data.R - Wading birds, EDEN water, and PRISM temperature
#
# Requires utils.R and runs from the project root.
#
# Optional config.yml settings:
#
#   temperature:
#     enabled: true
#     start_year: 1993
#     end_year: 2024
#     path: "PrismData"
#     update: false
#
# Temperature summaries:
#   - Calendar-year PRISM tmean, tmin, tmax in degrees Celsius.
#   - Polygon means for EDEN subregions and the system-wide boundary.
#   - Colony observations inherit temperature from their subregion.
#
# Calendar-year temperature is not necessarily aligned with EDEN's water-year
# or breeding-season definitions. Annual values for forecast years can also
# leak future information if used directly as predictors.
# =============================================================================

library(dplyr)
library(tidyr)
library(tsibble)
library(readr)
library(digest)
library(edenR)
library(wader)
library(zoo)

source("new_structure/utils.R")

# =============================================================================
# WATER DATA
# =============================================================================

get_data_water <- function(
    eden_path = "WaterData",
    remote_url = NULL,
    update = FALSE
) {
  dir.create(eden_path, recursive = TRUE, showWarnings = FALSE)
  
  water_file <- file.path(eden_path, "eden_covariates.csv")
  metadata_file <- file.path(eden_path, "eden_remote_metadata.rds")
  
  remote <- NULL
  
  if (!is.null(remote_url)) {
    if (!requireNamespace("httr2", quietly = TRUE)) {
      stop("Install httr2: install.packages('httr2')")
    }
    
    remote <- tryCatch({
      response <- httr2::request(remote_url) |>
        httr2::req_method("HEAD") |>
        httr2::req_timeout(30) |>
        httr2::req_perform()
      
      modified <- httr2::resp_header(response, "last-modified")
      
      if (is.null(modified) || !nzchar(modified)) {
        stop("Remote server did not provide a Last-Modified header.")
      }
      
      list(url = remote_url, last_modified = modified)
    }, error = function(e) {
      if (!file.exists(water_file)) {
        stop("Remote check failed and no water cache exists: ",
             conditionMessage(e))
      }
      
      warning(
        "Remote water check failed; using cache: ",
        conditionMessage(e),
        call. = FALSE
      )
      
      NULL
    })
  }
  
  saved <- if (file.exists(metadata_file)) {
    tryCatch(readRDS(metadata_file), error = function(e) NULL)
  } else {
    NULL
  }
  
  remote_changed <- !is.null(remote) && (
    is.null(saved) ||
      !identical(remote$url, saved$url) ||
      !identical(remote$last_modified, saved$last_modified)
  )
  
  needs_update <- isTRUE(update) ||
    !file.exists(water_file) ||
    remote_changed
  
  if (needs_update) {
    cat("Refreshing EDEN water data...\n")
    
    edenR::update_water(eden_path)
    
    water_long <- dplyr::bind_rows(
      edenR::get_eden_covariates(
        eden_path = eden_path, level = "subregions"
      ),
      edenR::get_eden_covariates(
        eden_path = eden_path, level = "all"
      ),
      edenR::get_eden_covariates(
        eden_path = eden_path, level = "wcas"
      )
    )
    
    if (inherits(water_long, "sf")) {
      water_long <- sf::st_drop_geometry(water_long)
    }
    
    water <- water_long |>
      tibble::as_tibble() |>
      dplyr::select(year, region = Name, variable, value) |>
      tidyr::pivot_wider(
        names_from = variable,
        values_from = value
      ) |>
      dplyr::mutate(
        year = as.integer(year),
        region = as.character(region)
      ) |>
      dplyr::arrange(year, region)
    
    readr::write_csv(water, water_file)
    
    if (!is.null(remote)) {
      saveRDS(remote, metadata_file)
    } else if (file.exists(metadata_file)) {
      unlink(metadata_file)
    }
    
    cat("Water cache updated:", water_file, "\n")
  } else {
    water <- readr::read_csv(water_file, show_col_types = FALSE)
    cat("Using cached water data:", water_file, "\n")
  }
  
  water
}

# =============================================================================
# PRISM TEMPERATURE DATA
#
# Downloads daily tmean, tmin, and tmax rasters and extracts polygon means
# for EDEN subregions and the system-wide boundary.
#
# Output: one row per date and region:
#   date, region, tmean_c, tmin_c, tmax_c
#
# Results are cached in monthly chunks. Existing downloaded rasters and
# extracted caches are retained.
# =============================================================================



# TO ADD FOR FORECASTABILITY ----------------------------------------------
# might need a rebuild to incoperate this, is in python, but should still work
# https://huggingface.co/blog/huggingface/forecasting-weather-with-transformers


# -----------------------------------------------------------------------------
# EDEN BOUNDARIES
# -----------------------------------------------------------------------------

prism_eden_boundaries <- function() {
  for (package in c("edenR", "sf", "dplyr")) {
    if (!requireNamespace(package, quietly = TRUE)) {
      stop("Required package is not installed: ", package)
    }
  }
  
  subregions <- edenR::get_boundaries(level = "subregions")
  system <- edenR::get_boundaries(level = "all")
  
  if (!inherits(subregions, "sf") || !inherits(system, "sf")) {
    stop("edenR::get_boundaries() must return sf objects.")
  }
  
  if (!"Name" %in% names(subregions)) {
    stop(
      "Subregion boundaries have no Name column. Available columns: ",
      paste(names(subregions), collapse = ", ")
    )
  }
  
  if (is.na(sf::st_crs(subregions)) || is.na(sf::st_crs(system))) {
    stop("EDEN boundaries must have a defined CRS.")
  }
  
  # The EDEN polygons contain Z coordinates; extraction uses XY.
  subregions <- sf::st_zm(subregions, drop = TRUE, what = "ZM")
  system <- sf::st_zm(system, drop = TRUE, what = "ZM")
  system <- sf::st_transform(system, sf::st_crs(subregions))
  
  subregions <- subregions |>
    dplyr::mutate(region = as.character(Name)) |>
    dplyr::select(region)
  
  system <- sf::st_sf(
    region = "all",
    geometry = sf::st_union(sf::st_geometry(system))
  )
  
  boundaries <- dplyr::bind_rows(subregions, system)
  
  if (anyNA(boundaries$region) ||
      any(!nzchar(boundaries$region)) ||
      anyDuplicated(boundaries$region)) {
    stop("Boundary region names must be non-missing and unique.")
  }
  
  boundaries
}

# -----------------------------------------------------------------------------
# DAILY RASTER LOOKUP
# -----------------------------------------------------------------------------

# Find one daily raster from a pre-built file list.
#
# Example filename:
#   prism_tmean_us_25m_20200106.bil

find_prism_daily_file <- function(files, type, date) {
  if (length(type) != 1L ||
      !type %in% c("tmean", "tmin", "tmax")) {
    stop("type must be one of: tmean, tmin, tmax.")
  }
  
  date_code <- format(as.Date(date), "%Y%m%d")
  
  pattern <- paste0(
    "^prism_", type, "_.*_", date_code, "(_bil)?\\.bil$"
  )
  
  matches <- files[
    grepl(pattern, basename(files), ignore.case = TRUE)
  ]
  
  if (length(matches) != 1L) {
    stop(
      "Expected exactly one PRISM ", type, " raster for ",
      as.character(date), "; found ", length(matches),
      if (length(matches)) {
        paste0(":\n", paste(matches, collapse = "\n"))
      } else {
        ". Check the PRISM download directory."
      }
    )
  }
  
  matches[[1L]]
}

# -----------------------------------------------------------------------------
# POLYGON EXTRACTION
# -----------------------------------------------------------------------------

extract_prism_regions <- function(filename, boundaries) {
  raster <- terra::rast(filename)
  
  if (terra::nlyr(raster) != 1L) {
    stop("Expected one raster layer: ", filename)
  }
  
  raster_crs <- terra::crs(raster)
  
  if (length(raster_crs) != 1L ||
      is.na(raster_crs) ||
      !nzchar(raster_crs)) {
    stop("Raster has no CRS: ", filename)
  }
  
  projected <- sf::st_transform(boundaries, raster_crs)
  
  values <- terra::extract(
    raster,
    terra::vect(projected),
    fun = mean,
    na.rm = TRUE,
    exact = TRUE
  )
  
  if (nrow(values) != nrow(projected) || ncol(values) < 2L) {
    stop("Unexpected extraction result: ", filename)
  }
  
  tibble::tibble(
    region = as.character(projected$region),
    temperature_c = as.numeric(values[[2L]])
  )
}

# -----------------------------------------------------------------------------
# DAILY TEMPERATURE
# -----------------------------------------------------------------------------

# Download and extract daily mean, minimum, and maximum temperatures.
#
# start_date, end_date: inclusive dates, e.g. "2020-01-01"
# prism_path: directory for downloaded rasters and extracted caches
# update: recompute extracted caches; does not necessarily re-download rasters
#
# The function returns a data frame. Monthly cache files permit resuming after
# an interruption, while the returned result combines the requested months.

get_daily_temperature <- function(
    start_date,
    end_date,
    prism_path = "PrismData",
    update = FALSE
) {
  required <- c(
    "prism", "terra", "sf", "digest", "dplyr", "tidyr", "tibble"
  )
  
  missing <- required[
    !vapply(
      required,
      requireNamespace,
      quietly = TRUE,
      FUN.VALUE = logical(1)
    )
  ]
  
  if (length(missing)) {
    stop("Required packages are not installed: ", paste(missing, collapse = ", "))
  }
  
  start_date <- as.Date(start_date)
  end_date <- as.Date(end_date)
  
  if (length(start_date) != 1L ||
      length(end_date) != 1L ||
      is.na(start_date) ||
      is.na(end_date) ||
      start_date > end_date) {
    stop("Provide a valid start_date and end_date.")
  }
  
  dir.create(prism_path, recursive = TRUE, showWarnings = FALSE)
  
  if (!dir.exists(prism_path)) {
    stop("Could not create PRISM directory: ", prism_path)
  }
  
  prism::prism_set_dl_dir(
    normalizePath(prism_path, winslash = "/", mustWork = TRUE)
  )
  
  boundaries <- prism_eden_boundaries()
  types <- c("tmean", "tmin", "tmax")
  dates <- seq.Date(start_date, end_date, by = "day")
  
  # Include boundary geometry in the cache key.
  boundary_key <- digest::digest(list(
    regions = boundaries$region,
    geometry = sf::st_as_binary(sf::st_geometry(boundaries)),
    crs = sf::st_crs(boundaries)$wkt
  ))
  
  month_ids <- unique(format(dates, "%Y-%m"))
  month_results <- vector("list", length(month_ids))
  
  for (m in seq_along(month_ids)) {
    month_id <- month_ids[m]
    month_dates <- dates[format(dates, "%Y-%m") == month_id]
    
    chunk_start <- min(month_dates)
    chunk_end <- max(month_dates)
    
    cache_key <- digest::digest(list(
      version = 1L,
      start = as.character(chunk_start),
      end = as.character(chunk_end),
      types = types,
      boundaries = boundary_key
    ))
    
    cache_file <- file.path(
      prism_path,
      paste0(
        "temperature_daily_",
        format(chunk_start, "%Y%m%d"), "_",
        format(chunk_end, "%Y%m%d"), "_",
        substr(cache_key, 1L, 10L),
        ".rds"
      )
    )
    
    if (!isTRUE(update) && file.exists(cache_file)) {
      cat("Using daily temperature cache:", cache_file, "\n")
      month_results[[m]] <- readRDS(cache_file)
      next
    }
    
    cat(
      "\nProcessing ", month_id, ": ",
      as.character(chunk_start), " to ", as.character(chunk_end), "\n",
      sep = ""
    )
    
    # Download all three daily products for this date range.
    for (type in types) {
      cat("Checking PRISM downloads:", type, "\n")
      
      prism::get_prism_dailys(
        type = type,
        minDate = as.character(chunk_start),
        maxDate = as.character(chunk_end),
        keepZip = FALSE
      )
    }
    
    # Build the file list once per chunk, rather than once per raster.
    files <- list.files(
      prism_path,
      pattern = "\\.bil$",
      recursive = TRUE,
      full.names = TRUE,
      ignore.case = TRUE
    )
    
    pieces <- vector("list", length(month_dates) * length(types))
    index <- 1L
    
    for (type in types) {
      for (i in seq_along(month_dates)) {
        date <- month_dates[i]
        
        filename <- find_prism_daily_file(
          files = files,
          type = type,
          date = date
        )
        
        extracted <- extract_prism_regions(filename, boundaries)
        
        pieces[[index]] <- extracted |>
          dplyr::mutate(
            date = date,
            variable = type
          )
        
        index <- index + 1L
      }
    }
    
    daily <- dplyr::bind_rows(pieces) |>
      dplyr::select(date, region, variable, temperature_c) |>
      tidyr::pivot_wider(
        names_from = variable,
        values_from = temperature_c,
        names_glue = "{variable}_c"
      ) |>
      dplyr::select(date, region, tmean_c, tmin_c, tmax_c) |>
      dplyr::arrange(date, region)
    
    expected_rows <- length(month_dates) * nrow(boundaries)
    
    if (nrow(daily) != expected_rows ||
        anyDuplicated(daily[c("date", "region")])) {
      stop("Unexpected date/region coverage in chunk: ", month_id)
    }
    
    temp_cols <- c("tmean_c", "tmin_c", "tmax_c")
    
    if (any(!is.finite(as.matrix(daily[temp_cols])))) {
      warning(
        "Some temperatures are missing or non-finite in ",
        month_id, ". Inspect coverage before using them.",
        call. = FALSE
      )
    }
    
    saveRDS(daily, cache_file)
    cat("Saved daily temperature cache:", cache_file, "\n")
    
    month_results[[m]] <- daily
  }
  
  dplyr::bind_rows(month_results) |>
    dplyr::arrange(date, region)
}
# =============================================================================
# WADING BIRD DATA
# =============================================================================

get_wading_bird_data <- function(config, path = ".", cache = FALSE) {
  spatial <- config$spatial %||% list()
  temperature_config <- config$temperature %||% list()
  
  level <- spatial$level %||% "system"
  fill_missing <- spatial$fill_missing %||% TRUE
  fill_value <- spatial$fill_value %||% 0
  min_years <- spatial$min_years_required %||% 10
  temperature_enabled <- isTRUE(temperature_config$enabled %||% FALSE)
  
  if (!level %in% c("system", "subregion", "colony")) {
    stop("spatial.level must be system, subregion, or colony.")
  }
  
  # When temperature is enabled, regenerate prepared bird data so a prior
  # bird-data cache cannot hide changes in temperature inputs.
  use_prepared_cache <- isTRUE(cache) && !temperature_enabled
  
  cache_key <- digest::digest(list(
    version = 2L,
    path = normalizePath(path, winslash = "/", mustWork = FALSE),
    spatial = spatial,
    temperature_enabled = temperature_enabled
  ))
  
  cache_file <- file.path(
    "cache",
    paste0("data_", level, "_", substr(cache_key, 1L, 8L), ".rds")
  )
  
  if (use_prepared_cache && file.exists(cache_file)) {
    cat("Loading cached data:", cache_file, "\n")
    return(readRDS(cache_file))
  }
  
  if (isTRUE(cache) && temperature_enabled) {
    cat(
      "Temperature enabled: rebuilding prepared bird data ",
      "while retaining the PRISM temperature cache.\n",
      sep = ""
    )
  }
  
  # ---------------------------------------------------------------------------
  # Bird observations and species selection
  # ---------------------------------------------------------------------------
  
  species_pref <- spatial$include_species %||% "top6"
  include_unknowns <- spatial$include_unknowns %||% FALSE
  
  wader_level <- if (level == "system") "all" else level
  
  counts <- tibble::as_tibble(
    wader::max_counts(level = wader_level, path = path)
  )
  
  required <- c("year", "species", "count")
  missing <- setdiff(required, names(counts))
  
  if (length(missing)) {
    stop("Bird data is missing: ", paste(missing, collapse = ", "))
  }
  
  if (!nrow(counts)) stop("Bird data loader returned no rows.")
  
  generic_codes <- c("unkn", "lada", "lawh", "smda", "smhe", "smwh")
  
  if (identical(species_pref, "top6")) {
    counts <- dplyr::filter(
      counts,
      species %in% c("gbhe", "greg", "rosp", "sneg", "wost", "whib")
    )
  } else if (identical(species_pref, "all")) {
    if (!isTRUE(include_unknowns)) {
      counts <- dplyr::filter(counts, !species %in% generic_codes)
    }
  } else {
    counts <- dplyr::filter(counts, species %in% unlist(species_pref))
  }
  
  if (!nrow(counts)) stop("No observations remain after species filtering.")
  
  # ---------------------------------------------------------------------------
  # Water and optional temperature
  # ---------------------------------------------------------------------------
  
  water <- get_data_water(
    remote_url = config$water$remote_url %||% NULL
  )
  
  if (!all(c("year", "region") %in% names(water))) {
    stop("Water data must contain year and region.")
  }
  
  water <- tibble::as_tibble(water) |>
    dplyr::mutate(
      year = as.integer(year),
      region = as.character(region)
    )
  
  if (anyDuplicated(water[c("year", "region")])) {
    stop("Water data contains duplicate year/region keys.")
  }
  
  if (temperature_enabled) {
    temperature <- get_data_temperature(
      prism_path = temperature_config$path %||% "PrismData",
      start_year = temperature_config$start_year %||% 1993L,
      end_year = temperature_config$end_year %||%
        (as.integer(format(Sys.Date(), "%Y")) - 1L),
      update = isTRUE(temperature_config$update %||% FALSE)
    )
    
    if (anyDuplicated(temperature[c("year", "region")])) {
      stop("Temperature data contains duplicate year/region keys.")
    }
    
    # Keep all water rows; unmatched temperatures remain NA.
    water <- dplyr::left_join(
      water,
      temperature,
      by = c("year", "region")
    )
  }
  
  # ---------------------------------------------------------------------------
  # Construct observations at the selected scale
  # ---------------------------------------------------------------------------
  
  combined <- switch(
    level,
    
    system = {
      if (isTRUE(fill_missing)) {
        counts <- counts |>
          tidyr::complete(
            year = tidyr::full_seq(year, 1L),
            species,
            fill = list(count = fill_value)
          ) |>
          dplyr::ungroup()
      }
      
      water_all <- water |>
        dplyr::filter(region == "all") |>
        dplyr::select(-region)
      
      if (!nrow(water_all)) stop("No system-wide water rows found.")
      
      counts |>
        dplyr::filter(year >= 1993L) |>
        dplyr::left_join(water_all, by = "year") |>
        tsibble::as_tsibble(key = species, index = year)
    },
    
    subregion = {
      if (!"subregion" %in% names(counts)) {
        stop("Subregion bird data has no subregion column.")
      }
      
      if (length(spatial$exclude_regions)) {
        counts <- dplyr::filter(
          counts, !subregion %in% unlist(spatial$exclude_regions)
        )
      }
      
      if (length(spatial$include_regions)) {
        counts <- dplyr::filter(
          counts, subregion %in% unlist(spatial$include_regions)
        )
      }
      
      counts <- counts |>
        dplyr::group_by(subregion) |>
        dplyr::filter(dplyr::n_distinct(year) >= min_years) |>
        dplyr::ungroup()
      
      if (!nrow(counts)) stop("No subregions remain after filtering.")
      
      if (isTRUE(fill_missing)) {
        counts <- counts |>
          tidyr::complete(
            year = tidyr::full_seq(year, 1L),
            subregion,
            species,
            fill = list(count = fill_value)
          ) |>
          dplyr::ungroup()
      }
      
      water_sub <- dplyr::filter(
        water, region %in% unique(counts$subregion)
      )
      
      counts |>
        dplyr::filter(year >= 1993L) |>
        dplyr::left_join(
          water_sub,
          by = dplyr::join_by(year, subregion == region)
        ) |>
        dplyr::mutate(region = subregion) |>
        dplyr::select(-subregion) |>
        tsibble::as_tsibble(key = c(species, region), index = year)
    },
    
    colony = {
      if (!all(c("colony", "subregion") %in% names(counts))) {
        stop("Colony data must contain colony and subregion columns.")
      }
      
      if (length(spatial$include_colonies)) {
        counts <- dplyr::filter(
          counts, colony %in% unlist(spatial$include_colonies)
        )
      }
      
      if (length(spatial$exclude_colonies)) {
        counts <- dplyr::filter(
          counts, !colony %in% unlist(spatial$exclude_colonies)
        )
      }
      
      if (length(spatial$exclude_regions)) {
        counts <- dplyr::filter(
          counts, !subregion %in% unlist(spatial$exclude_regions)
        )
      }
      
      if (length(spatial$include_regions)) {
        counts <- dplyr::filter(
          counts, subregion %in% unlist(spatial$include_regions)
        )
      }
      
      counts <- counts |>
        dplyr::group_by(colony) |>
        dplyr::filter(dplyr::n_distinct(year) >= min_years) |>
        dplyr::ungroup()
      
      if (!nrow(counts)) stop("No colonies remain after filtering.")
      
      if (isTRUE(fill_missing)) {
        counts <- counts |>
          tidyr::complete(
            year = tidyr::full_seq(year, 1L),
            tidyr::nesting(colony, subregion),
            species,
            fill = list(count = fill_value)
          )
      }
      
      water_sub <- dplyr::filter(
        water, region %in% unique(counts$subregion)
      )
      
      counts |>
        dplyr::filter(year >= 1993L) |>
        dplyr::left_join(
          water_sub,
          by = dplyr::join_by(year, subregion == region)
        ) |>
        dplyr::mutate(region = colony) |>
        dplyr::select(-subregion, -colony) |>
        tsibble::as_tsibble(key = c(species, region), index = year)
    }
  )
  
  # ---------------------------------------------------------------------------
  # Optional total counts
  # ---------------------------------------------------------------------------
  
  if (isTRUE(spatial$forecast_totals)) {
    df <- tibble::as_tibble(combined)
    group_cols <- if ("region" %in% names(df)) {
      c("year", "region")
    } else {
      "year"
    }
    
    covariate_cols <- setdiff(
      names(df), c(group_cols, "species", "count")
    )
    
    combined <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) |>
      dplyr::summarise(
        count = sum(count, na.rm = TRUE),
        dplyr::across(dplyr::all_of(covariate_cols), dplyr::first),
        .groups = "drop"
      ) |>
      dplyr::mutate(species = "Total")
    
    combined <- if ("region" %in% names(combined)) {
      tsibble::as_tsibble(combined, key = c(species, region), index = year)
    } else {
      tsibble::as_tsibble(combined, key = species, index = year)
    }
  }
  
  # ---------------------------------------------------------------------------
  # Quality checks and cache
  # ---------------------------------------------------------------------------
  
  missing_summary <- combined |>
    tibble::as_tibble() |>
    dplyr::summarise(
      dplyr::across(where(is.numeric), ~ sum(is.na(.)))
    ) |>
    dplyr::select(where(~ . > 0L))
  
  if (ncol(missing_summary)) {
    cat("Columns with missing numeric values:\n")
    print(missing_summary)
  } else {
    cat("No missing numeric values.\n")
  }
  
  attr(combined, "spatial_level") <- level
  attr(combined, "spatial_units") <- if (level == "system") {
    "system-wide"
  } else {
    unique(combined$region)
  }
  
  if (use_prepared_cache) {
    dir.create("cache", recursive = TRUE, showWarnings = FALSE)
    saveRDS(combined, cache_file)
    cat("Prepared data cached:", cache_file, "\n")
  }
  
  cat(
    "Loaded", level, "data:", nrow(combined),
    "rows | years", min(combined$year), "-", max(combined$year), "\n"
  )
  
  combined
}

cat("data.R loaded\n")