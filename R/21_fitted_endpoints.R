#!/usr/bin/env Rscript
# Allocation-preserving system counterfactuals for the longitudinal O*NET and
# OOH endpoints. Dyadic *relative* hazards use fitted status, distance,
# calendar and measurement-count terms on each panel's exact estimation
# sample. Fixed effects are held out of the channel comparison; requirement-
# specific calibration fixes observed event totals. This is descriptive,
# not causal or an absolute-risk prediction.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
source('R/lib/endpoint_uncertainty.R')
root <- si_repo_root(); cfg <- si_simulation_config()
if (cfg$mode == 'final' && cfg$reps < 1000L)
  stop('Final endpoint intervals require at least 1000 draws')
tables <- si_simulation_dir(root, 'tables')

calibrate <- function(hazard, event_total) {
  if (!length(hazard) || any(!is.finite(hazard) | hazard <= 0))
    stop('Nonfinite or nonpositive cumulative hazards')
  if (event_total <= 0L) return(rep(0, length(hazard)))
  if (event_total >= length(hazard)) return(rep(1, length(hazard)))
  objective <- function(log_alpha)
    sum(-expm1(-exp(log_alpha) * hazard)) - event_total
  low <- -40; high <- 20
  while (objective(low) > 0 && low > -200) low <- low - 20
  while (objective(high) < 0 && high < 200) high <- high + 20
  if (objective(low) > 0 || objective(high) < 0)
    stop('Could not bracket hazard allocation calibration')
  alpha <- exp(uniroot(objective, c(low, high), tol = 1e-11)$root)
  -expm1(-alpha * hazard)
}

coef_value <- function(coefs, panel_name, domain_name, component) {
  target_terms <- c(paste0(component, ':domain', domain_name),
                    paste0('domain', domain_name, ':', component))
  found <- coefs[panel == panel_name & term %in% target_terms, estimate]
  if (length(found) != 1L || !is.finite(found))
    stop('Missing fitted term: ', panel_name, ' ', domain_name, ' ', component)
  found
}

control_index <- function(x, coefs, panel_name, system) {
  tab <- coefs[panel == panel_name]
  if (anyDuplicated(tab$term)) stop('Duplicate model coefficient term')
  values <- setNames(tab$estimate, tab$term)
  eta <- numeric(nrow(x))
  for (variable in c('source_year_start','target_year_start',
                     'n_source_skill_measurements',
                     'n_target_skill_measurements')) {
    keys <- paste0('factor(',variable,')',x[[variable]])
    contribution <- unname(values[keys])
    contribution[is.na(contribution)] <- 0
    eta <- eta+contribution
  }
  if (system == 'ONET') {
    variable <- if (panel_name == 'A')
      'n_target_occupation_measurement_years' else
      'n_source_occupation_measurement_years'
    coefficient <- unname(values[variable])
    if (length(coefficient) != 1L || !is.finite(coefficient))
      stop('Missing O*NET occupation-measurement control: ',variable)
    eta <- eta+coefficient*x[[variable]]
  }
  if (any(!is.finite(eta))) stop('Nonfinite measurement-year control index')
  eta
}

load_endpoint <- function(system) {
  if (system == 'OOH') {
    x <- fread(si_input(root,
      'analysis/ooh/data/derived/ooh_longitudinal/04_endpoint_states.csv'))
    x[, .(entity = as.character(profile_id), requirement = canonical_label,
          domain, year_start, year_end, present_start, present_end)]
  } else {
    e <- as.data.table(readRDS(si_input(root,
      'analysis/onet/data/derived/onet_rca_endpoints.rds')))
    p <- as.data.table(readRDS(si_input(root,
      'analysis/onet/data/derived/onet_rca_panel.rds')))
    e[, soc_code := as.character(soc_code)]
    p[, soc_code := as.character(soc_code)]
    a <- merge(e[, .(soc_code, skill, year = year_start)],
               p[, .(soc_code, skill, year, rca)],
               by = c('soc_code', 'skill', 'year'))
    b <- merge(e[, .(soc_code, skill, year = year_end)],
               p[, .(soc_code, skill, year, rca)],
               by = c('soc_code', 'skill', 'year'))
    if (nrow(a) != nrow(e) || nrow(b) != nrow(e))
      stop('Incomplete O*NET dated RCA endpoints')
    setnames(a, c('year', 'rca'), c('year_start', 'rca_start'))
    setnames(b, c('year', 'rca'), c('year_end', 'rca_end'))
    x <- merge(a, b, by = c('soc_code', 'skill'))
    domain_lookup <- unique(si_read_flow(root, 'ONET', 'adoption',
      c('skill_name', 'domain'))$data)
    if (anyDuplicated(domain_lookup, by = 'skill_name'))
      stop('Conflicting O*NET requirement domains')
    setnames(domain_lookup, 'skill_name', 'skill')
    x <- merge(x, domain_lookup, by = 'skill', all.x = TRUE)
    x[, .(entity = soc_code, requirement = skill, domain,
          year_start, year_end,
          present_start = as.integer(rca_start > 1),
          present_end = as.integer(rca_end > 1))]
  }
}

load_entity_status <- function(system) {
  if (system == 'OOH') {
    s <- fread(si_input(root,
      'analysis/ooh/data/derived/ooh_longitudinal/12_first_measurement_status.csv'))
    setorder(s, profile_id, year)
    s <- s[, .SD[1L], by = profile_id]
    s[, .(entity = as.character(profile_id),
          status_pc1, status_year = year)]
  } else {
    s <- fread(si_input(root,
      'analysis/onet/data/derived/occ_status_baseline_year.csv'),
      colClasses = list(character = 'soc_code'))
    setorder(s, soc_code, year)
    s <- s[, .SD[1L], by = soc_code]
    s[, .(entity = as.character(soc_code),
          status_pc1, status_year = year)]
  }
}

prepare_endpoint <- function(system) {
  x <- load_endpoint(system)
  input_pairs <- nrow(x)
  if (anyDuplicated(x, by = c('entity', 'requirement')) ||
      !all(x$present_start %in% 0:1) ||
      !all(x$present_end %in% 0:1))
    stop('Invalid endpoint panel for ', system)
  x <- merge(x, load_entity_status(system), by = 'entity', all.x = TRUE)
  x <- x[domain %in% c('Cognitive', 'Physical') & is.finite(status_pc1)]
  both <- x[, .(n_domains = uniqueN(domain)), by = entity][n_domains == 2L]
  x <- x[entity %in% both$entity]
  if (!nrow(x)) stop('No two-domain status-complete endpoints in ', system)
  s <- unique(x[, .(entity, status_pc1, status_year)])
  if (anyDuplicated(s, by = 'entity')) stop('Nonunique entity status')
  breaks <- unique(as.numeric(quantile(s$status_pc1, seq(0, 1, .2))))
  if (length(breaks) != 6L) stop('Five status quintiles unavailable: ', system)
  s[, quintile := as.integer(cut(status_pc1, breaks,
                                include.lowest = TRUE, labels = FALSE))]
  x[s, on = 'entity', quintile := i.quintile]
  x[, `:=`(flow = ifelse(present_start == 0L, 'adoption', 'abandonment'),
           event = as.integer(present_start != present_end))]
  list(endpoint = x, coverage = data.table(
    system = system, input_pairs = input_pairs,
    classified_status_pairs = nrow(x), entities = uniqueN(x$entity),
    requirements = uniqueN(x$requirement)))
}

build_cells <- function(system, flow, endpoint, panel_name) {
  spec <- si_specs(system, flow)
  columns <- si_model_columns(system, spec)
  z <- si_read_flow(root, system, flow, columns)
  d <- si_prepare_model(z$data, system, spec)
  fitted <- readRDS(si_input(root, sprintf(spec$model_path, panel_name)))
  if (length(fitted$nobs_origin) != 1L || fitted$nobs_origin != nrow(d))
    stop('Saved model and current complete-case risk set disagree: ',
         system, flow, panel_name)
  removed <- fitted$obs_selection$obsRemoved
  if (length(removed)) {
    if (any(removed >= 0L)) stop('Unexpected fixed-effect removal indices')
    d <- d[removed]
  }
  if (nrow(d) != fitted$nobs)
    stop('Could not reconstruct exact estimation sample: ',
         system, flow, panel_name)
  rm(fitted); invisible(gc())
  d <- d[as.character(target) %in% endpoint$entity]
  if (!nrow(d)) stop('No modelable dyads: ', system, flow)
  coefs <- si_read_main_coefficients(root, system, flow)
  d[, eta_controls := control_index(d,coefs,panel_name,system)]
  output <- list()
  for (domain_name in c('Cognitive', 'Physical')) {
    x <- d[domain == domain_name]
    if (!nrow(x)) next
    jump <- coef_value(coefs, panel_name, domain_name, 'pc1_dummy')
    up <- coef_value(coefs, panel_name, domain_name, 'pc1_up')
    down <- coef_value(coefs, panel_name, domain_name, 'pc1_down')
    delta <- coef_value(coefs, panel_name, domain_name, spec$distance)
    # The exact even component of f(g) = jump*I(g>0) + up*g_+ + down*g_-.
    # Averaging f(g) and f(-g) preserves radial status dependence while
    # removing directional sorting, including the discontinuity at zero.
    symmetric_jump <- jump / 2
    symmetric_slope <- (up - down) / 2
    gap <- x$status_gap_pc1
    dist <- x[[spec$distance]]
    x[, `:=`(
      h_full = exp(eta_controls+jump * as.integer(gap > 0) +
                     up * pmax(0, gap) + down * pmin(0, gap) +
                     delta * dist),
      h_symmetric = exp(eta_controls +
                        symmetric_jump * as.integer(gap != 0) +
                        symmetric_slope * abs(gap) + delta * dist),
      h_distance = exp(eta_controls+delta * dist))]
    cells <- x[, .(H_full = sum(h_full), H_symmetric = sum(h_symmetric),
                   H_distance = sum(h_distance), event = first(get(spec$outcome)),
                   outcome_values = uniqueN(get(spec$outcome)), sources = .N),
               by = c('target', spec$skill)]
    if (any(cells$outcome_values != 1L))
      stop('One target–requirement transition has conflicting outcomes')
    setnames(cells, c('target', spec$skill), c('entity', 'requirement'))
    cells[, `:=`(domain = domain_name, flow = flow,
                 panel = panel_name, system = system)]
    for (scenario in c('full', 'symmetric', 'distance')) {
      h <- paste0('H_', scenario); p <- paste0('p_', scenario)
      cells[, (p) := calibrate(get(h), sum(event)), by = requirement]
    }
    check <- cells[, .(observed = sum(event),
                       full = sum(p_full), symmetric = sum(p_symmetric),
                       distance = sum(p_distance)), by = requirement]
    error <- check[, max(abs(c(full-observed,
                               symmetric-observed,distance-observed)))]
    if (!is.finite(error) || error > 1e-6)
      stop('Requirement event allocation failed: ', system, flow, domain_name)
    cells[, outcome_values := NULL]
    output[[domain_name]] <- cells
    rm(x, cells); invisible(gc())
  }
  rm(d, z); invisible(gc())
  rbindlist(output)
}

make_states <- function(endpoint, cells, system, panel_name) {
  x <- copy(endpoint)
  before <- nrow(x)
  projection <- cells[, .(entity, requirement, domain, flow,
                          p_full, p_symmetric, p_distance, sources)]
  if (anyDuplicated(projection, by = c('entity','requirement','domain','flow')))
    stop('Duplicate modelled endpoint cell')
  x <- merge(x, projection, by = c('entity','requirement','domain','flow'),
             all.x = TRUE, sort = FALSE)
  if (nrow(x) != before) stop('Endpoint join changed row count')
  x[, modeled := !is.na(p_full)]
  x[modeled == FALSE, `:=`(p_full = event, p_symmetric = event,
                            p_distance = event, sources = 0L)]
  for (scenario in c('full','symmetric','distance')) {
    p <- paste0('p_', scenario); state <- paste0('state_', scenario)
    x[, (state) := ifelse(flow == 'adoption', get(p), 1-get(p))]
  }
  x[, `:=`(state_start = as.numeric(present_start),
           state_observed = as.numeric(present_end),
           panel = panel_name, system = system)]
  x
}

calculate_metrics <- function(states, only_modeled = FALSE) {
  x <- if (only_modeled) states[modeled == TRUE] else states
  both <- x[, .(domains = uniqueN(domain)),
            by = .(system,panel,entity)][domains == 2L]
  x <- x[both, on = .(system,panel,entity), nomatch = 0L]
  long <- melt(x, id.vars = c('system','panel','entity','domain',
                              'status_pc1','quintile'),
               measure.vars = paste0('state_',
                 c('start','observed','full','symmetric','distance')),
               variable.name = 'scenario', value.name = 'state')
  long[, scenario := as.character(scenario)]
  domain_mean <- long[, .(content = mean(state)),
                      by = .(system,panel,scenario,entity,
                             status_pc1,quintile,domain)]
  occ <- dcast(domain_mean,
    system+panel+scenario+entity+status_pc1+quintile ~ domain,
    value.var = 'content')
  if (anyNA(occ[, .(Cognitive,Physical)]))
    stop('A projected entity lacks one domain')
  if (!all(c(1L,5L) %in% occ$quintile) ||
      any(occ[, .(status_variance=var(status_pc1)),
              by=.(system,panel)]$status_variance <= 0))
    stop('Projected endpoint status distribution is degenerate')
  occ[, balance := Cognitive - Physical]
  metric <- occ[, .(
    q5_minus_q1 = mean(balance[quintile == 5L]) -
                  mean(balance[quintile == 1L]),
    status_slope = cov(status_pc1,balance)/var(status_pc1),
    entities = uniqueN(entity)), by = .(system,panel,scenario)]
  baseline <- metric[scenario == 'state_start',
                     .(system,panel,base_q5 = q5_minus_q1,
                       base_slope = status_slope)]
  metric[baseline, on = .(system,panel),
         `:=`(q5_change = q5_minus_q1-i.base_q5,
              slope_change = status_slope-i.base_slope)]
  metric[, `:=`(modeled_only = only_modeled, mode = cfg$mode)]
  list(metric = metric, occupation = occ)
}

all_states <- list(); coverages <- list(); calibrations <- list()
for (system in si_systems()) {
  prep <- prepare_endpoint(system)
  coverages[[system]] <- prep$coverage
  for (panel_name in c('A','B')) {
    message('Building endpoint allocations: ', system, ', panel ', panel_name)
    cells <- rbindlist(lapply(c('adoption','abandonment'), function(flow)
      build_cells(system, flow, prep$endpoint, panel_name)))
    states <- make_states(prep$endpoint, cells, system, panel_name)
    check <- states[, .(observed = sum(event),
      full = sum(p_full), symmetric = sum(p_symmetric),
      distance = sum(p_distance), modeled = sum(modeled)),
      by = .(system,panel,flow,requirement)]
    if (check[, max(abs(c(full-observed,
                           symmetric-observed,distance-observed)))] > 1e-6)
      stop('Full endpoint event totals changed under calibration')
    calibrations[[paste(system,panel_name)]] <- check
    all_states[[paste(system,panel_name)]] <- states
    rm(cells,states); invisible(gc())
  }
  rm(prep); invisible(gc())
}
states <- rbindlist(all_states)
fwrite(states, file.path(tables, '05b_counterfactual_cells.csv'))
fwrite(rbindlist(coverages), file.path(tables, '05b_counterfactual_coverage.csv'))
fwrite(rbindlist(calibrations), file.path(tables, '05b_counterfactual_calibration.csv'))
fwrite(states[, .(cells=.N,modeled=sum(modeled),
                  fixed_observed=sum(!modeled)),
              by=.(system,panel,flow,domain)],
       file.path(tables,'05b_counterfactual_cell_coverage.csv'))

primary <- calculate_metrics(states)
modeled_only <- calculate_metrics(states, only_modeled = TRUE)
metrics <- rbindlist(list(primary$metric,modeled_only$metric))
# These fitted point estimates precede the bootstrap and are invariant to its
# draw count. The manuscript may use them before final intervals are ready.
fwrite(metrics[, .(system,panel,scenario,q5_minus_q1,status_slope,entities,
                   q5_change,slope_change,modeled_only)],
       file.path(si_output_dir(root, 'tables'),
                 '05b_fitted_point_estimates.csv'))
fwrite(rbindlist(list(primary$occupation[, modeled_only := FALSE],
                     modeled_only$occupation[, modeled_only := TRUE])),
       file.path(tables, '05b_counterfactual_entity_balance.csv'))

# Exact change decomposition: the four flow/domain contributions sum to each
# scenario's change in cognitive-minus-physical content for every entity.
denoms <- states[, .(n_requirements = .N),
                 by = .(system,panel,entity,domain)]
decomp <- list()
for (scenario in c('observed','full','symmetric','distance')) {
  state_col <- paste0('state_',scenario)
  x <- states[, .(system,panel,entity,domain,flow,
                  status_pc1,quintile,
                  change = get(state_col)-state_start)]
  x <- x[, .(change = sum(change),
             status_pc1 = first(status_pc1),quintile = first(quintile)),
         by = .(system,panel,entity,domain,flow)]
  x[denoms,on=.(system,panel,entity,domain),
    n_requirements := i.n_requirements]
  x[, contribution := change/n_requirements *
       ifelse(domain == 'Cognitive',1,-1)]
  decomp[[scenario]] <- x[, .(alignment_change = sum(contribution),
                              status_pc1 = first(status_pc1),
                              quintile = first(quintile)),
                           by = .(system,panel,entity,flow)][,
                           scenario := scenario]
}
decomp <- rbindlist(decomp)
grid <- unique(states[, .(system,panel,entity,status_pc1,quintile)])[
  , .(scenario = rep(c('observed','full','symmetric','distance'), each=2L),
      flow = rep(c('adoption','abandonment'), times=4L)),
  by = .(system,panel,entity,status_pc1,quintile)]
decomp <- merge(grid,
  decomp[, .(system,panel,entity,scenario,flow,alignment_change)],
  by = c('system','panel','entity','scenario','flow'), all.x=TRUE)
decomp[is.na(alignment_change),alignment_change := 0]
flow_metrics <- decomp[, .(
  q5_contribution = mean(alignment_change[quintile == 5L]) -
                    mean(alignment_change[quintile == 1L]),
  slope_contribution = cov(status_pc1,alignment_change)/var(status_pc1)),
  by = .(system,panel,scenario,flow)]
check <- flow_metrics[, .(q5 = sum(q5_contribution),
                          slope = sum(slope_contribution)),
                      by = .(system,panel,scenario)]
check[primary$metric[, .(system,panel,
  scenario = sub('^state_','',scenario),q5_change,slope_change)],
  on=.(system,panel,scenario),
  `:=`(expected_q5=i.q5_change,expected_slope=i.slope_change)]
if (check[, max(abs(c(q5-expected_q5,
                       slope-expected_slope)))] > 1e-8)
  stop('Adoption/abandonment endpoint decomposition does not close')
fwrite(flow_metrics, file.path(tables, '05b_flow_decomposition.csv'))
fwrite(check, file.path(tables, '05b_flow_identity_check.csv'))

# Complete paired conditional intervals and contrasts, without refitting models.
occupation <- rbindlist(list(primary$occupation, modeled_only$occupation))
uncertainty <- endpoint_uncertainty(occupation, cfg)
point_check <- merge(metrics, uncertainty$point,
  by = c('system','panel','scenario','modeled_only'), suffixes = c('', '_check'))
if (nrow(point_check) != nrow(metrics) ||
    max(abs(point_check$q5_change - point_check$q5_change_check)) > 1e-10 ||
    max(abs(point_check$q5_minus_q1 - point_check$q5_minus_q1_check)) > 1e-10)
  stop('Bootstrap point estimates differ from endpoint accounting')
metrics[uncertainty$interval,
  on = .(system,panel,scenario,modeled_only),
  `:=`(ci_low=i.ci_low, ci_high=i.ci_high,
       gap_ci_low=i.gap_ci_low, gap_ci_high=i.gap_ci_high,
       reps=i.reps, seed=i.seed, interval_scope=i.interval_scope)]
fwrite(uncertainty$boot, file.path(tables, '05b_counterfactual_bootstrap.csv'))
fwrite(uncertainty$contrasts, file.path(tables, '05b_paired_contrasts.csv'))
fwrite(uncertainty$contrast_draws, file.path(tables, '05b_paired_contrast_draws.csv'))
# Initial gap provides the reference scale for the observed and fitted change.
context <- uncertainty$point[scenario == 'state_start',
  .(system,panel,modeled_only,initial_gap=q5_minus_q1)]
context <- merge(context, uncertainty$point[scenario != 'state_start'],
                 by=c('system','panel','modeled_only'))
context[, `:=`(initial_gap_pp=100*initial_gap,
               endpoint_gap_pp=100*q5_minus_q1, change_pp=100*q5_change,
               change_relative_to_initial=ifelse(abs(initial_gap)>1e-12,
                                                q5_change/initial_gap,NA_real_))]
fwrite(context, file.path(tables,'05b_balance_context.csv'))
fwrite(data.table(mode=cfg$mode,reps=cfg$reps,seed=cfg$seed,
  resampling='paired_entities_stratified_by_fixed_initial_status_quintile',
  coefficients_refitted=FALSE,allocation_recalibrated=FALSE,
  status_reestimated=FALSE,
  maximum_point_error=max(abs(point_check$q5_change-point_check$q5_change_check))),
  file.path(tables,'05b_uncertainty_audit.csv'))
fwrite(metrics, file.path(tables, '05b_counterfactual_metrics.csv'))

message('SI stage 05b complete: ',cfg$mode,', ',cfg$reps,' bootstrap draws')
