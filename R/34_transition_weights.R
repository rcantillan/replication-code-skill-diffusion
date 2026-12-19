#!/usr/bin/env Rscript
# Give each target-requirement transition total likelihood weight one within
# each panel's exact baseline estimation sample.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
root <- si_repo_root(); tables <- si_output_dir(root, 'tables')
coefs <- list(); audits <- list(); collinearity <- list()
warning_log <- new.env(parent = emptyenv())
warning_log$rows <- list()
capture_warnings <- function(expr, system, flow, panel, stage) {
  withCallingHandlers(expr, warning = function(w) {
    warning_log$rows[[length(warning_log$rows) + 1L]] <- data.table(
      system = system, flow = flow, panel = panel,
      stage = stage, warning = conditionMessage(w))
  })
}
for (system in si_systems()) for (flow in c('adoption', 'abandonment')) {
  z <- si_read_flow(root, system, flow); spec <- z$spec
  d <- si_prepare_model(z$data, system, spec)
  z$data<-NULL;invisible(gc())
  for (panel in c('A', 'B')) {
    fitted <- readRDS(si_input(root, sprintf(spec$model_path, panel)))
    if (length(fitted$nobs_origin) != 1L || fitted$nobs_origin != nrow(d))
      stop('Model and complete-case risk set disagree: ', system, flow, panel)
    removed <- fitted$obs_selection$obsRemoved
    if (length(removed) && any(removed >= 0L))
      stop('Unexpected fixed-effect removal indices: ', system, flow, panel)
    sample <- if (length(removed)) d[removed] else copy(d)
    if (nrow(sample) != fitted$nobs)
      stop('Could not reconstruct exact baseline model sample: ',
           system, flow, panel)
    baseline_collinear <- sort(fitted$collin.var)
    rm(fitted); invisible(gc())

    keys <- c('target', spec$skill)
    sample[, eligible_sources := .N, by = keys]
    sample[, transition_weight := 1 / eligible_sources]
    check <- sample[, .(weight_sum = sum(transition_weight),
                        outcome_values = uniqueN(get(spec$outcome)),
                        eligible_sources = .N), by = keys]
    if (any(abs(check$weight_sum - 1) > 1e-8) ||
        any(check$outcome_values != 1L) ||
        abs(sum(sample$transition_weight) - nrow(check)) > 1e-6)
      stop('Source multiplicity normalization failed: ', system, flow, panel)

    m <- capture_warnings(
      si_fit(sample, system, spec, panel, weights = 'transition_weight'),
      system, flow, panel, 'fit')
    if (nobs(m) != nrow(sample))
      stop('Weighted fit changed the fixed baseline estimation sample: ',
           system, flow, panel)
    weighted_collinear <- sort(m$collin.var)
    if (!identical(baseline_collinear, weighted_collinear))
      stop('Weighted fit changed collinear controls: ', system, flow, panel)
    key <- paste(system, flow, panel)
    coefs[[key]] <- capture_warnings(
      si_coefficients(m, system, flow, panel,
                      'inverse_eligible_sources'),
      system, flow, panel, 'coefficients')
    collinearity[[key]] <- data.table(
      system = system, flow = flow, panel = panel,
      dropped_controls = length(weighted_collinear),
      controls = paste(weighted_collinear, collapse = '; '))
    audits[[key]] <- data.table(
      system = system, flow = flow, panel = panel,
      input_rows = nrow(z$data), complete_rows = nrow(d),
      baseline_model_rows = nrow(sample),
      transitions = nrow(check),
      median_sources = median(check$eligible_sources),
      total_weight = sum(sample$transition_weight),
      weighted_model_rows = nobs(m), converged = m$convStatus)
    rm(m, sample, check); invisible(gc())
  }
  rm(d, z); invisible(gc())
}

weighted <- rbindlist(coefs)
main <- rbindlist(lapply(si_systems(), function(system)
  rbindlist(lapply(c('adoption', 'abandonment'), function(flow)
    si_read_main_coefficients(root, system, flow)))))
status_terms <- '^pc1_(dummy|up|down):domain(Cognitive|Physical)$'
main <- main[grepl(status_terms, term),
             .(system, flow, panel, term,
               baseline_estimate = estimate, baseline_se = se,
               baseline_p = p, baseline_n = n_observations)]
weighted_status <- weighted[grepl(status_terms, term),
             .(system, flow, panel, term,
               weighted_estimate = estimate, weighted_se = se,
               weighted_p = p, weighted_n = n_observations)]
comparison <- merge(main, weighted_status,
                    by = c('system', 'flow', 'panel', 'term'), all = TRUE)
if (nrow(comparison) != 24L * length(si_systems()) || anyNA(comparison) ||
    any(!is.finite(comparison$baseline_estimate)) ||
    any(!is.finite(comparison$weighted_estimate)))
  stop('Baseline and weighted status terms do not align')
comparison[, estimate_difference := weighted_estimate - baseline_estimate]
audit <- rbindlist(audits)
if (nrow(audit) != 4L * length(si_systems()) ||
    any(abs(audit$total_weight - audit$transitions) > 1e-6) ||
    any(audit$baseline_model_rows != audit$weighted_model_rows))
  stop('Weighted model audit failed')
fwrite(weighted, file.path(tables, '08_multiplicity_coefficients.csv'))
fwrite(comparison, file.path(tables, '08_status_comparison.csv'))
fwrite(audit, file.path(tables, '08_multiplicity_audit.csv'))
fwrite(rbindlist(collinearity),
       file.path(tables, '08_collinearity_audit.csv'))
warnings <- if (length(warning_log$rows)) rbindlist(warning_log$rows) else
  data.table(system = character(), flow = character(), panel = character(),
             stage = character(), warning = character())
fwrite(warnings, file.path(tables, '08_model_warnings.csv'))
print(audit)
message('Captured model warnings: ', nrow(warnings))
message('SI stage 08 complete: ', tables)
