#!/usr/bin/env Rscript
# O*NET sensitivity: dated-matrix RCA versus frozen initial denominator.
# Uses the very same longitudinal dyads, years, controls and fixed effects.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
root <- si_repo_root(); tables <- si_output_dir(root, 'tables')
coefs <- list(); audits <- list(); transitions <- list()
transition_summaries <- list()
for (flow in c('adoption', 'abandonment')) {
  z <- si_read_flow(root, 'ONET', flow); x <- z$data; spec <- z$spec
  alt <- paste0(spec$outcome, '_fixed_denom')
  si_assert_columns(x, c(alt, 'delta_importance'), paste(flow, 'RCA sensitivity'))
  if (anyNA(x[[alt]]) || !all(x[[alt]] %in% 0:1))
    stop('Frozen-denominator endpoint outcome must be binary and complete: ', flow)
  y <- x  # Completeness was checked above; no duplicate full panel.
  transitions[[flow]] <- y[, .(
    dyads = .N, rca_events = sum(get(spec$outcome)),
    frozen_events = sum(get(alt)),
    agreement = mean(get(spec$outcome) == get(alt)),
    mean_delta_importance = mean(delta_importance, na.rm = TRUE)
  ), by = domain][, flow := flow]
  keys <- c('target', spec$skill)
  unique_transitions <- y[, .(
    rca_values = uniqueN(get(spec$outcome)),
    frozen_values = uniqueN(get(alt)),
    rca_event = first(get(spec$outcome)),
    frozen_event = first(get(alt)),
    domain = first(domain)), by = keys]
  if (unique_transitions[rca_values != 1L | frozen_values != 1L, .N])
    stop('Conflicting target-requirement event states: ', flow)
  transition_summaries[[flow]] <- unique_transitions[, .(
    transitions = .N, rca_events = sum(rca_event),
    frozen_events = sum(frozen_event),
    agreement = mean(rca_event == frozen_event)),
    by = domain][, flow := flow]
  input_rows<-nrow(x)
  d <- si_prepare_model(x, 'ONET', spec, extra = alt)
  set(d, j = 'alternative_event', value = as.integer(d[[alt]]))
  keep<-unique(c(si_model_columns('ONET',spec),'pc1_dummy','pc1_up','pc1_down','alternative_event'))
  discard<-setdiff(names(d),keep)
  if(length(discard))d[,(discard):=NULL]
  z$data<-NULL
  rm(x,y,unique_transitions);invisible(gc())
  for (panel in c('A', 'B')) {
    m <- si_fit(d, 'ONET', spec, panel, outcome = 'alternative_event')
    coefs[[paste(flow, panel)]] <- si_coefficients(
      m, 'ONET', flow, panel, 'frozen_initial_denominator')
    audits[[paste(flow, panel)]] <- data.table(
      flow = flow, panel = panel, input_rows = input_rows,
      complete_rows = nrow(d), model_rows = nobs(m),
      outcome = alt, converged = m$convStatus)
    rm(m); invisible(gc())
  }
  rm(d,z); invisible(gc())
}
alternative <- rbindlist(coefs)
main <- rbindlist(lapply(c('adoption', 'abandonment'), function(flow)
  si_read_main_coefficients(root, 'ONET', flow)))
status_terms <- '^pc1_(dummy|up|down):domain(Cognitive|Physical)$'
main <- main[grepl(status_terms, term),
             .(flow, panel, term, baseline_estimate = estimate,
               baseline_se = se, baseline_p = p,
               baseline_n = n_observations)]
alternative_status <- alternative[grepl(status_terms, term),
             .(flow, panel, term, frozen_estimate = estimate,
               frozen_se = se, frozen_p = p,
               frozen_n = n_observations)]
comparison <- merge(main, alternative_status,
                    by = c('flow', 'panel', 'term'), all = TRUE)
if (nrow(comparison) != 24L || anyNA(comparison) ||
    any(!is.finite(comparison$baseline_estimate)) ||
    any(!is.finite(comparison$frozen_estimate)))
  stop('Baseline and frozen-denominator status terms do not align')
comparison[, estimate_difference := frozen_estimate - baseline_estimate]
fwrite(rbindlist(transitions), file.path(tables, '07_rca_denominator_concordance.csv'))
fwrite(rbindlist(transition_summaries),
       file.path(tables, '07_rca_transition_concordance.csv'))
fwrite(alternative, file.path(tables, '07_rca_denominator_coefficients.csv'))
fwrite(comparison, file.path(tables, '07_rca_status_comparison.csv'))
fwrite(rbindlist(audits), file.path(tables, '07_rca_denominator_model_audit.csv'))
print(rbindlist(audits))
message('SI stage 07 complete: ', tables)
