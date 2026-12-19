#!/usr/bin/env Rscript
# Each role's wage and education refer to its first empirical year; Treiman
# prestige is fixed across dates. Standardize each component over reference rows.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
root <- si_repo_root(); tables <- si_output_dir(root, 'tables')
coefs <- list(); audits <- list()
warning_log <- new.env(parent = emptyenv())
warning_log$rows <- list()
capture_warnings <- function(expr, system, flow, measure, panel, stage) {
  withCallingHandlers(expr, warning = function(w) {
    warning_log$rows[[length(warning_log$rows) + 1L]] <- data.table(
      system = system, flow = flow, measure = measure, panel = panel,
      stage = stage, warning = conditionMessage(w))
  })
}
for (system in si_systems()) {
  path <- if (system == 'ONET')
    'analysis/onet/data/derived/occ_status_baseline_year.csv' else
    'analysis/ooh/data/derived/ooh_longitudinal/12_first_measurement_status.csv'
  scores <- fread(si_input(root, path),
                  colClasses = if (system == 'ONET') list(character = 'soc_code') else NULL)
  id <- if (system == 'ONET') 'soc_code' else 'profile_id'
  raw <- if (system == 'ONET') c(wage = 'log_wage_real',
                                 education = 'log_edu', prestige = 'prestige')
         else c(wage = 'log_real_pay', education = 'log_education',
                prestige = 'prestige')
  si_assert_columns(scores, c(id, 'year', unname(raw)), path)
  if (anyDuplicated(scores, by = c(id, 'year')))
    stop('Duplicate first-year status scores in ', system)
  for (measure in names(raw)) {
    value <- scores[[raw[[measure]]]]
    scale_sd <- sd(value, na.rm = TRUE)
    if (!is.finite(scale_sd) || scale_sd <= 0)
      stop('Cannot standardize ', system, ' ', measure)
    scores[, (paste0('z_', measure)) :=
             (value - mean(value, na.rm = TRUE)) / scale_sd]
  }
  lookup <- scores[, c(id, 'year', paste0('z_', names(raw))), with = FALSE]
  setnames(lookup, id, 'occupation')
  lookup[, occupation := as.character(occupation)]
  for (flow in c('adoption', 'abandonment')) {
    # SI memory policy v2: read only model columns; no wide status joins.
    message('Alternative status: reading ', system, ' / ', flow)
    spec <- si_specs(system, flow)
    z <- si_read_flow(root, system, flow,
                      columns = si_model_columns(system, spec))
    d <- si_prepare_model(z$data, system, spec)
  z$data<-NULL;invisible(gc())
    d[, `:=`(source = as.character(source), target = as.character(target))]
    before <- nrow(d)
    # Unique occupation/year lookup returns one index per ORIGINAL dyad.
    # No reordering, expansion, or full-table merge is necessary.
    source_index <- lookup[d, on = .(occupation = source,
                                     year = source_year_start), which = TRUE]
    target_index <- lookup[d, on = .(occupation = target,
                                     year = target_year_start), which = TRUE]
    stopifnot(length(source_index) == before, length(target_index) == before)
    discard <- intersect(c('status_gap_pc1', 'pc1_dummy', 'pc1_up', 'pc1_down'),
                         names(d))
    if (length(discard)) d[, (discard) := NULL]
    invisible(gc())
    for (measure in names(raw)) {
      source_value <- lookup[[paste0('z_', measure)]][source_index]
      target_value <- lookup[[paste0('z_', measure)]][target_index]
      keep <- is.finite(source_value) & is.finite(target_value)
      # Reuse d when the sample is complete, avoiding another full-table copy.
      # Missing values retain exactly the old measure-specific sample rule.
      if (all(keep)) {
        x <- d
        alt_gap <- target_value - source_value
      } else {
        x <- d[keep]
        alt_gap <- target_value[keep] - source_value[keep]
      }
      x[, `:=`(alt_dummy = as.integer(alt_gap > 0),
               alt_up = pmax(0, alt_gap), alt_down = pmin(0, alt_gap))]
      rm(source_value, target_value, keep, alt_gap); invisible(gc())
      gap <- c(dummy = 'alt_dummy', up = 'alt_up', down = 'alt_down')
      for (panel in c('A', 'B')) {
        message('Alternative status fit: ', system, ' / ', flow, ' / ',
                measure, ' / ', panel, '; input rows: ', nrow(x))
        m <- capture_warnings(
          si_fit(x, system, spec, panel, gap = gap, glm_iter = 500L),
          system, flow, measure, panel, 'fit')
        coefs[[paste(system, flow, measure, panel)]] <- capture_warnings(
          si_coefficients(m, system, flow, panel,
                          paste0('baseline_', measure)),
          system, flow, measure, panel, 'coefficients')
        audits[[paste(system, flow, measure, panel)]] <- data.table(
          system = system, flow = flow, measure = measure, panel = panel,
          main_complete_rows = before, alternative_complete_rows = nrow(x),
          model_rows = nobs(m), glm_iterations = m$iterations,
          dropped_controls = paste(sort(m$collin.var), collapse = '; '),
          converged = m$convStatus)
        rm(m); invisible(gc())
      }
      rm(x); invisible(gc())
    }
    rm(d, z, source_index, target_index); invisible(gc())
  }
}
coefs <- rbindlist(coefs)
audits <- rbindlist(audits)
status_terms <- grepl('^alt_(dummy|up|down):domain(Cognitive|Physical)$',
                      coefs$term)
if (nrow(audits) != 24L || sum(status_terms) != 144L ||
    any(!audits$converged) || any(!is.finite(coefs$estimate)))
  stop('Alternative-status models or status terms are incomplete')
fwrite(coefs, file.path(tables, '13_alternative_status_coefficients.csv'))
fwrite(audits, file.path(tables, '13_alternative_status_audit.csv'))
warnings <- if (length(warning_log$rows)) rbindlist(warning_log$rows) else
  data.table(system = character(), flow = character(), measure = character(),
             panel = character(), stage = character(), warning = character())
fwrite(warnings, file.path(tables, '13_model_warnings.csv'))
print(audits[, .(system, flow, measure, panel, alternative_complete_rows,
                 model_rows, glm_iterations)])
message('Captured model warnings: ', nrow(warnings))
message('SI stage 13 complete: ', tables)
