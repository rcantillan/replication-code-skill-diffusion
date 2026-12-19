#!/usr/bin/env Rscript
# Timing, duration, repeat measurement and source-retention restrictions.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
root <- si_repo_root(); tables <- si_output_dir(root, 'tables')
warning_log <- new.env(parent = emptyenv())
warning_log$rows <- list()
capture_warnings <- function(expr, system, flow, variant, panel, stage) {
  withCallingHandlers(expr, warning = function(w) {
    warning_log$rows[[length(warning_log$rows) + 1L]] <- data.table(
      system = system, flow = flow, variant = variant, panel = panel,
      stage = stage, warning = conditionMessage(w))
  })
}

source_retention <- function(system) {
  if (system == 'OOH') {
    s <- fread(si_input(root, 'analysis/ooh/data/derived/ooh_longitudinal/04_endpoint_states.csv'))
    setnames(s, c('profile_id', 'canonical_label', 'present_end'),
             c('source', 'canonical_label', 'source_retains'))
    return(s[, .(source, canonical_label, source_retains)])
  }
  e <- as.data.table(readRDS(si_input(root,
    'analysis/onet/data/derived/onet_rca_endpoints.rds')))
  p <- as.data.table(readRDS(si_input(root,
    'analysis/onet/data/derived/onet_rca_panel.rds')))
  e[, soc_code := as.character(soc_code)]
  p[, soc_code := as.character(soc_code)]
  e[, year := year_end]
  s <- merge(e[, .(soc_code, skill, year)],
             p[, .(soc_code, skill, year, rca)],
             by = c('soc_code', 'skill', 'year'), all.x = TRUE)
  if (anyNA(s$rca)) stop('Missing final RCA for source retention')
  s[, source_retains := as.integer(rca > 1)]
  setnames(s, c('soc_code', 'skill'), c('source', 'skill_name'))
  s[, .(source, skill_name, source_retains)]
}

subset_variant <- function(d, variant) {
  switch(variant,
    aligned_first_year = d[source_year_start == target_year_start],
    similar_window = d[abs((source_year_end - source_year_start) -
                             (target_year_end - target_year_start)) <= 1L],
    both_remeasured_at_least_three =
      d[n_source_skill_measurements >= 3L &
          n_target_skill_measurements >= 3L],
    source_retains_requirement = d[source_retains == 1L],
    stop('Unknown measurement-sensitivity variant: ', variant))
}

coefs <- list(); audit <- list()
variants <- c('aligned_first_year', 'similar_window',
              'both_remeasured_at_least_three',
              'source_retains_requirement')
for (system in si_systems()) {
  retention <- source_retention(system)
  for (flow in c('adoption', 'abandonment')) {
    z <- si_read_flow(root, system, flow)
    spec <- z$spec
    si_assert_columns(z$data, c('source_year_end', 'target_year_end'),
                      paste(system, flow, 'years'))
    d <- si_prepare_model(z$data, system, spec,
                          extra = c('source_year_end', 'target_year_end'))
    z$data<-NULL;invisible(gc())
    d <- merge(d, retention, by = c('source', spec$skill), all.x = TRUE,
               sort = FALSE)
    if (anyNA(d$source_retains)) stop('Source retention join failed')
    for (variant in variants) {
      x <- subset_variant(d, variant)
      if (nrow(x) < 1000L || uniqueN(x[[spec$outcome]]) < 2L)
        stop('Sensitivity subset too small or constant: ', system, flow, variant)
      for (panel in c('A', 'B')) {
        m <- capture_warnings(
          si_fit(x, system, spec, panel, glm_iter = 100L),
          system, flow, variant, panel, 'fit')
        coefs[[paste(system, flow, variant, panel)]] <-
          capture_warnings(
            si_coefficients(m, system, flow, panel, variant),
            system, flow, variant, panel, 'coefficients')
        audit[[paste(system, flow, variant, panel)]] <- data.table(
          system = system, flow = flow, variant = variant, panel = panel,
          complete_rows = nrow(d), subset_rows = nrow(x), model_rows = nobs(m),
          glm_iterations = m$iterations,
          event_rate = mean(x[[spec$outcome]]), converged = m$convStatus,
          dropped_controls = paste(sort(m$collin.var), collapse = '; '))
        rm(m); invisible(gc())
      }
      rm(x); invisible(gc())
    }
    rm(d, z); invisible(gc())
  }
}
alternative <- rbindlist(coefs)
audit <- rbindlist(audit)
main <- rbindlist(lapply(si_systems(), function(system)
  rbindlist(lapply(c('adoption', 'abandonment'), function(flow)
    si_read_main_coefficients(root, system, flow)))))
status_terms <- '^pc1_(dummy|up|down):domain(Cognitive|Physical)$'
main <- main[grepl(status_terms, term),
             .(system, flow, panel, term,
               baseline_estimate = estimate, baseline_se = se,
               baseline_p = p, baseline_n = n_observations)]
variant_grid <- unique(audit[, .(system, flow, variant, panel)])
comparison <- merge(variant_grid, main,
                    by = c('system', 'flow', 'panel'), allow.cartesian = TRUE)
alternative_status <- alternative[grepl(status_terms, term),
             .(system, flow, variant, panel, term,
               variant_estimate = estimate, variant_se = se,
               variant_p = p, variant_n = n_observations)]
comparison <- merge(comparison, alternative_status,
  by = c('system', 'flow', 'variant', 'panel', 'term'), all.x = TRUE)
comparison[, `:=`(estimable = is.finite(variant_estimate),
                  estimate_difference = variant_estimate - baseline_estimate)]
if (nrow(audit) != 32L || nrow(comparison) != 192L ||
    anyNA(comparison$baseline_estimate) ||
    any(audit$converged != TRUE))
  stop('Measurement-sensitivity model or status comparison incomplete')
fwrite(alternative, file.path(tables, '11_measurement_coefficients.csv'))
fwrite(audit, file.path(tables, '11_measurement_audit.csv'))
fwrite(comparison, file.path(tables, '11_status_comparison.csv'))
warnings <- if (length(warning_log$rows)) rbindlist(warning_log$rows) else
  data.table(system = character(), flow = character(), variant = character(),
             panel = character(), stage = character(), warning = character())
fwrite(warnings, file.path(tables, '11_model_warnings.csv'))
print(audit[, .(system, flow, variant, panel, subset_rows,
                 model_rows, glm_iterations)])
message('Captured model warnings: ', nrow(warnings))
message('SI stage 11 complete: ', tables)
