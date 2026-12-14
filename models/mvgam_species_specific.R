# =============================================================================
# mvgam_species_specific.R
#
# Shared population-level smooths of water covariates plus species-specific
# deviations, with an AR(1) latent process.
#
# mvgam 2.0 changes applied (per developer feedback):
#   - bquote() wrapped in eval()
#   - bs = 'sz' replaced with bs = 'fs' + lv_axis() (brms cannot fit 'sz')
#   - AR(p = 1) added as a term
#
# Note on bs = 'fs' vs 'sz':
#   'sz' constrains species deviations to sum to zero (sum-to-zero penalty).
#   'fs' shrinks each species' deviation towards zero independently.
#   The practical difference is small when species effects are modest, but
#   'fs' does not enforce exact sum-to-zero across species.
# =============================================================================

fit_mvgam_species_specific <- function(train, test, config) {
  family <- switch(
    config$family %||% "nb",
    nb = mvgam::negbinomial(),
    gaussian = gaussian(),
    stop("Unsupported family: ", config$family)
  )
  
  k_depth <- max(4L, config$k_depth %||% 5L)
  k_sz    <- max(3L, config$k_sz    %||% 3L)
  
  # eval() required: bquote() alone returns a call, which mvgam 2.0 refuses.
  # lv_axis() is the mvgam 2.0 name for the species axis in trend smooths.
  # bs = 'fs' replaces bs = 'sz'; see note above.
  trend_form <- eval(bquote(~
                              s(breed_season_depth, bs = "cr", k = .(k_depth)) +
                              s(dry_days,           bs = "cr", k = .(k_depth)) +
                              s(breed_season_depth, lv_axis(),
                                bs = "fs", xt = list(bs = "cr"), k = .(k_sz)) +
                              s(dry_days, lv_axis(),
                                bs = "fs", xt = list(bs = "cr"), k = .(k_sz)) +
                              AR(p = 1)
  ))
  
  model <- mvgam::mvgam(
    formula       = count ~ series,
    trend_formula = trend_form,
    data          = train,
    newdata       = test,
    family        = family,
    chains        = config$chains        %||% 4L,
    iter          = (config$burnin       %||% 1000L) +
      (config$samples      %||% 1000L),
    warmup        = config$burnin        %||% 1000L,
    control       = list(
      adapt_delta   = config$adapt_delta   %||% 0.99,
      max_treedepth = config$max_treedepth %||% 12L
    ),
    silent        = 2
  )
  
  fc   <- mvgam::forecast(model, newdata = test)
  crps <- tryCatch(
    extract_crps_mvgam(fc, "species_specific"),
    error = function(e) {
      warning("CRPS extraction failed for species_specific: ",
              conditionMessage(e), call. = FALSE)
      tibble::tibble()
    }
  )
  
  list(fc = fc, crps = crps)
}