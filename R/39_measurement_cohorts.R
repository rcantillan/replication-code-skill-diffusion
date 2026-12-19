#!/usr/bin/env Rscript
# Cohorts are identified by actual first empirical measurement years, not
# chosen O*NET releases or an imposed fixed window.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
root <- si_repo_root(); tables <- si_output_dir(root, 'tables')
parts <- list(); audit <- list()
warning_log <- new.env(parent = emptyenv()); warning_log$rows <- list()
capture_warnings <- function(expr, system, flow, cohort, panel, stage) {
  withCallingHandlers(expr, warning = function(w) {
    warning_log$rows[[length(warning_log$rows) + 1L]] <- data.table(
      system = system, flow = flow, cohort = cohort, panel = panel,
      stage = stage, warning = conditionMessage(w))
  })
}
for (system in si_systems()) for (flow in c('adoption', 'abandonment')) {
  z <- si_read_flow(root, system, flow); spec <- z$spec
  d <- si_prepare_model(z$data, system, spec)
  z$data<-NULL;invisible(gc())
  transitions <- unique(d[, c('target', spec$skill,
                                'target_year_start'), with = FALSE])
  cutoff <- as.integer(median(transitions$target_year_start))
  d[, cohort := ifelse(target_year_start <= cutoff,
                        'earlier_empirical_measurement',
                        'later_empirical_measurement')]
  if (uniqueN(d$cohort) != 2L)
    stop('Cannot identify two distinct first-measurement cohorts: ', system, flow)
  for (cohort_name in unique(d$cohort)) {
    x <- d[cohort == cohort_name]
    cohort_transitions <- uniqueN(x[, c('target', spec$skill), with = FALSE])
    if (nrow(x) < 1000L || uniqueN(x[[spec$outcome]]) < 2L)
      stop('Cohort too small or outcome constant: ',
           system, ' ', flow, ' ', cohort_name)
    categorical_controls <- c('source_year_start', 'target_year_start',
                              'n_source_skill_measurements',
                              'n_target_skill_measurements')
    constant_controls <- categorical_controls[vapply(
      x[, ..categorical_controls], uniqueN, integer(1L)) < 2L]
    if (length(constant_controls))
      message(system, ' ', flow, ' ', cohort_name,
              ': omitting constant controls ',
              paste(constant_controls, collapse = ', '))
    for (panel in c('A', 'B')) {
      m <- capture_warnings(
        si_fit(x, system, spec, panel, glm_iter = 100L,
               drop_controls = constant_controls),
        system, flow, cohort_name, panel, 'fit')
      parts[[paste(system, flow, cohort_name, panel)]] <-
        capture_warnings(
          si_coefficients(m, system, flow, panel, cohort_name),
          system, flow, cohort_name, panel, 'coefficients')
      audit[[paste(system, flow, cohort_name, panel)]] <- data.table(
        system = system, flow = flow, cohort = cohort_name,
        cutoff_year = cutoff, panel = panel, first_year = min(x$target_year_start),
        last_year = max(x$target_year_start), complete_rows = nrow(x),
        transitions = cohort_transitions,
        events = sum(x[[spec$outcome]]), event_rate = mean(x[[spec$outcome]]),
        model_rows = nobs(m), glm_iterations = m$iterations,
        constant_controls_omitted = paste(constant_controls, collapse = '; '),
        dropped_controls = paste(sort(m$collin.var), collapse = '; '),
        converged = m$convStatus)
      rm(m); invisible(gc())
    }
  }
  rm(d, z, transitions); invisible(gc())
}
coefficients <- rbindlist(parts)
audit <- rbindlist(audit)
directional <- coefficients[
  grepl('^pc1_(dummy|up|down):domain(Cognitive|Physical)$', term)]
if (nrow(audit) != 8L * length(si_systems()) || nrow(directional) != 48L * length(si_systems()) ||
    any(!audit$converged) || any(!is.finite(directional$estimate)))
  stop('Measurement-cohort models or status terms are incomplete')
fwrite(coefficients, file.path(tables, '16_cohort_coefficients.csv'))
fwrite(audit, file.path(tables, '16_cohort_audit.csv'))
warnings <- if (length(warning_log$rows)) rbindlist(warning_log$rows) else
  data.table(system = character(), flow = character(), cohort = character(),
             panel = character(), stage = character(), warning = character())
fwrite(warnings, file.path(tables, '16_model_warnings.csv'))
print(audit[, .(system, flow, cohort, cutoff_year, panel,
                complete_rows, transitions, model_rows, glm_iterations)])
message('Captured model warnings: ', nrow(warnings))
message('SI stage 16 complete: ', tables)
