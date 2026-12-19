# Paired, status-quintile-stratified entity bootstrap of fixed allocations.
# Coefficients, status/quintiles, calibrated probabilities and vocabulary are
# held fixed. These intervals do NOT include model-estimation uncertainty.
endpoint_uncertainty <- function(occupation, cfg) {
  scenarios <- paste0('state_', c('start', 'observed', 'full', 'symmetric', 'distance'))
  required <- c('system', 'panel', 'entity', 'status_pc1', 'quintile',
                'scenario', 'balance', 'modeled_only')
  if (!all(required %in% names(occupation))) stop('Incomplete entity balances')
  if (cfg$mode == 'final' && cfg$reps < 1000L)
    stop('Final endpoint intervals require at least 1000 draws')
  if (anyDuplicated(occupation,
      by = c('system', 'panel', 'entity', 'scenario', 'modeled_only')))
    stop('Duplicate entity-scenario balance')
  if (!all(is.finite(occupation$balance))) stop('Nonfinite entity balance')
  groups <- unique(occupation[, .(system, panel, modeled_only)])
  setorder(groups, system, panel, modeled_only)
  draws <- points <- list()
  for (k in seq_len(nrow(groups))) {
    key <- groups[k]
    x <- occupation[key, on = .(system, panel, modeled_only)]
    wide <- dcast(x, entity + status_pc1 + quintile ~ scenario,
                  value.var = 'balance')
    if (!all(scenarios %in% names(wide)) || anyNA(wide[, ..scenarios]) ||
        anyDuplicated(wide, by = 'entity')) stop('Unpaired scenario entities')
    setorder(wide, entity)
    strata <- split(seq_len(nrow(wide)), wide$quintile)
    if (!all(c('1', '5') %in% names(strata))) stop('Missing endpoint quintile')
    summarize <- function(z) {
      gaps <- vapply(scenarios, function(s)
        mean(z[quintile == 5L][[s]]) - mean(z[quintile == 1L][[s]]), numeric(1))
      data.table(scenario = scenarios, q5_minus_q1 = gaps,
                 q5_change = gaps - gaps[1L])
    }
    points[[k]] <- cbind(key[rep(1L, length(scenarios))], summarize(wide))
    set.seed(cfg$seed + 1000L * k)
    group_draws <- vector('list', cfg$reps)
    for (draw in seq_len(cfg$reps)) {
      # A single sampled set supplies every scenario and both endpoints.
      idx <- unlist(lapply(strata, function(ids)
        ids[sample.int(length(ids), length(ids), replace = TRUE)]),
        use.names = FALSE)
      group_draws[[draw]] <- summarize(wide[idx])[, draw := draw]
    }
    draws[[k]] <- cbind(key[rep(1L, cfg$reps * length(scenarios))],
                         rbindlist(group_draws))
  }
  boot <- rbindlist(draws)
  point <- rbindlist(points)
  keys <- c('system', 'panel', 'modeled_only', 'scenario')
  interval <- boot[, .(ci_low = quantile(q5_change, .025, names = FALSE),
                       ci_high = quantile(q5_change, .975, names = FALSE),
                       gap_ci_low = quantile(q5_minus_q1, .025, names = FALSE),
                       gap_ci_high = quantile(q5_minus_q1, .975, names = FALSE)),
                   by = keys]
  comparisons <- list(
    full_minus_symmetric = c('state_full', 'state_symmetric'),
    full_minus_distance = c('state_full', 'state_distance'),
    full_minus_observed = c('state_full', 'state_observed'),
    symmetric_minus_observed = c('state_symmetric', 'state_observed'),
    distance_minus_observed = c('state_distance', 'state_observed'))
  paired <- function(tab, include_draw) {
    id <- c('system', 'panel', 'modeled_only', if (include_draw) 'draw')
    w <- dcast(tab, as.formula(paste(paste(id, collapse = '+'), '~ scenario')),
               value.var = 'q5_change')
    rbindlist(lapply(names(comparisons), function(name) {
      pair <- comparisons[[name]]
      z <- copy(w[, ..id])
      z[, `:=`(contrast = name, difference = w[[pair[1L]]] - w[[pair[2L]]])]
      z
    }))
  }
  contrast_draws <- paired(boot, TRUE)
  contrasts <- paired(point, FALSE)
  contrast_intervals <- contrast_draws[, .(
    ci_low = quantile(difference, .025, names = FALSE),
    ci_high = quantile(difference, .975, names = FALSE)),
    by = .(system, panel, modeled_only, contrast)]
  contrasts <- merge(contrasts, contrast_intervals,
                      by = c('system', 'panel', 'modeled_only', 'contrast'))
  if (cfg$mode != 'final') {
    interval[, `:=`(ci_low = NA_real_, ci_high = NA_real_,
                     gap_ci_low = NA_real_, gap_ci_high = NA_real_)]
    contrasts[, `:=`(ci_low = NA_real_, ci_high = NA_real_)]
  }
  for (tab in list(boot, interval, contrasts, contrast_draws)) {
    tab[, `:=`(mode = cfg$mode, reps = cfg$reps, seed = cfg$seed,
      interval_scope = 'entity_resampling_conditional_on_fixed_fitted_allocations')]
  }
  list(boot = boot, point = point, interval = interval,
       contrasts = contrasts, contrast_draws = contrast_draws)
}
