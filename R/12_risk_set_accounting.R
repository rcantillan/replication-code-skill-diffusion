#!/usr/bin/env Rscript
# First SI stage. Uses the current first/last empirical measurements in both
# systems and their current baseline-status risk sets. Run from any directory.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
script <- normalizePath(sub('^--file=', '', args[[1L]]), mustWork = TRUE)
source('R/lib/si_paths.R')
root <- si_repo_root()
tables <- si_output_dir(root, 'tables')

inputs <- c(
  onet_endpoints = 'analysis/onet/data/derived/onet_rca_endpoints.rds',
  onet_counts = 'analysis/onet/data/derived/status_skill_measurement_counts.csv',
  onet_adoption = 'analysis/onet/data/derived/all_events_adoption_baseline_status.rds',
  onet_abandonment = 'analysis/onet/data/derived/all_events_abandonment_baseline_status.rds',
  ooh_endpoints = 'analysis/ooh/data/derived/ooh_longitudinal/04_endpoint_states.csv',
  ooh_editorial = 'analysis/ooh/data/derived/ooh_longitudinal/01_editorial_year_audit.csv',
  ooh_adoption = 'analysis/ooh/data/derived/ooh_longitudinal/12_adoption_baseline_status.rds',
  ooh_abandonment = 'analysis/ooh/data/derived/ooh_longitudinal/12_abandonment_baseline_status.rds'
)
paths <- vapply(inputs, function(p) si_input(root, p), character(1L))

onet <- as.data.table(readRDS(paths[['onet_endpoints']]))
counts <- fread(paths[['onet_counts']], colClasses = list(character = 'soc_code'))
si_assert_columns(onet, c('soc_code', 'skill', 'year_start', 'year_end'), 'O*NET endpoints')
si_assert_columns(counts, c('soc_code', 'skill', 'n_skill_measurements'),
                  'O*NET measurement counts')
# SOC codes are identifiers. RDS and CSV readers can infer different storage
# types for the same six-digit code, so normalize both sides before joining.
onet[, soc_code := as.character(soc_code)]
counts[, soc_code := as.character(soc_code)]
if (anyDuplicated(onet, by = c('soc_code', 'skill')) ||
    anyDuplicated(counts, by = c('soc_code', 'skill')))
  stop('O*NET occupation-skill endpoints or counts are not unique')
onet <- merge(onet, counts[, .(soc_code, skill, n_measurements = n_skill_measurements)],
              by = c('soc_code', 'skill'), all.x = TRUE)
if (anyNA(onet$n_measurements)) stop('O*NET endpoint lacks a measurement count')
onet[, `:=`(system = 'O*NET', unit = 'occupation–requirement')]

ooh <- fread(paths[['ooh_endpoints']])
si_assert_columns(ooh, c('profile_id', 'canonical_label', 'year_start',
                         'year_end', 'n_measurements'), 'OOH endpoints')
if (anyDuplicated(ooh, by = c('profile_id', 'canonical_label')))
  stop('OOH profile-construct endpoints are not unique')
ooh[, `:=`(system = 'OOH', unit = 'profile–construct')]

endpoints <- rbindlist(list(
  onet[, .(system, unit, year_start, year_end, n_measurements)],
  ooh[, .(system, unit, year_start, year_end, n_measurements)]
))
if (endpoints[is.na(year_start) | is.na(year_end) |
              year_start >= year_end | n_measurements < 2L, .N])
  stop('At least one endpoint has invalid years or fewer than two measurements')
endpoints[, `:=`(window_years = year_end - year_start,
                 measurement_group = fifelse(n_measurements >= 4L, '4+',
                                     as.character(n_measurements)))]
measurement <- endpoints[, .(
  units = .N,
  first_year = min(year_start), last_year = max(year_end),
  median_window_years = as.numeric(median(window_years)),
  median_measurements = as.numeric(median(n_measurements))
), by = .(system, unit)]
measurement[system == 'O*NET', occupations_or_profiles := uniqueN(onet$soc_code)]
measurement[system == 'OOH', occupations_or_profiles := uniqueN(ooh$profile_id)]
setcolorder(measurement, c('system', 'unit', 'units',
                           'occupations_or_profiles', 'first_year', 'last_year',
                           'median_window_years', 'median_measurements'))
measurement_distribution <- endpoints[, .(units = .N),
                                       by = .(system, measurement_group)]
setorder(measurement_distribution, system, measurement_group)

editorial <- fread(paths[['ooh_editorial']])
si_assert_columns(editorial, c('profile_id', 'year', 'new_measurement',
                               'update_type'), 'OOH editorial audit')
editorial_summary <- editorial[, .(archive_pages = .N,
                                  empirical_measurements = sum(new_measurement == 1L)),
                              by = update_type][order(update_type)]

summarize_risk <- function(system, flow, path) {
  x <- as.data.table(readRDS(path))
  skill <- if (system == 'O*NET') 'skill_name' else 'canonical_label'
  outcome <- if (system == 'O*NET')
    if (flow == 'Adoption') 'diffusion' else 'abandonment' else 'event'
  expected <- c('source', 'target', skill, outcome, 'source_year_start',
                'target_year_start', 'source_year_end', 'target_year_end',
                'status_gap_pc1')
  si_assert_columns(x, expected, paste(system, flow, 'risk set'))
  if (x[source == target | source_year_start > target_year_start |
        source_year_end <= source_year_start |
        target_year_end <= target_year_start, .N])
    stop('Invalid relational timing in ', system, ' ', flow)
  if (!all(x[[outcome]] %in% c(0L, 1L)))
    stop('Outcome must be binary in ', system, ' ', flow)
  keys <- c('target', skill)
  transitions <- x[, .(event_values = uniqueN(get(outcome)),
                       event = first(get(outcome)),
                       eligible_sources = .N), by = keys]
  if (transitions[event_values != 1L, .N])
    stop('The same target–requirement transition has inconsistent outcomes in ',
         system, ' ', flow)
  audit <- data.table(
    system = system, flow = flow, relational_rows = nrow(x),
    relational_events = sum(x[[outcome]]),
    unique_target_requirement_transitions = nrow(transitions),
    unique_events = sum(transitions$event),
    sources = uniqueN(x$source), targets = uniqueN(x$target),
    requirements = uniqueN(x[[skill]]),
    complete_status_rows = sum(is.finite(x$status_gap_pc1)),
    median_eligible_sources = median(transitions$eligible_sources),
    source_first_year = min(x$source_year_start),
    source_last_year = max(x$source_year_end),
    target_first_year = min(x$target_year_start),
    target_last_year = max(x$target_year_end)
  )
  alignment <- x[, .(
    rows = .N, events = sum(get(outcome)),
    median_source_window = as.numeric(median(source_year_end - source_year_start)),
    median_target_window = as.numeric(median(target_year_end - target_year_start))
  ), by = .(source_target_start_lag = target_year_start - source_year_start)]
  alignment[, `:=`(system = system, flow = flow)]
  rm(x, transitions)
  invisible(gc())
  list(audit = audit, alignment = alignment)
}

pieces <- list(
  summarize_risk('O*NET', 'Adoption', paths[['onet_adoption']]),
  summarize_risk('O*NET', 'Abandonment', paths[['onet_abandonment']]),
  summarize_risk('OOH', 'Adoption', paths[['ooh_adoption']]),
  summarize_risk('OOH', 'Abandonment', paths[['ooh_abandonment']])
)
risk <- rbindlist(lapply(pieces, `[[`, 'audit'))
alignment <- rbindlist(lapply(pieces, `[[`, 'alignment'))
setorder(risk, system, flow)
setorder(alignment, system, flow, source_target_start_lag)

fwrite(measurement, file.path(tables, '01_measurement_overview.csv'))
fwrite(measurement_distribution,
       file.path(tables, '01_measurement_distribution.csv'))
fwrite(editorial_summary, file.path(tables, '01_ooh_editorial_updates.csv'))
fwrite(risk, file.path(tables, '01_riskset_accounting.csv'))
fwrite(alignment, file.path(tables, '01_calendar_alignment.csv'))

manifest <- data.table(input = names(paths), path = unname(inputs),
                       bytes = file.info(paths)$size,
                       modified_utc = format(file.info(paths)$mtime,
                                             tz = 'UTC', usetz = TRUE),
                       md5 = unname(tools::md5sum(paths)))
fwrite(manifest, file.path(tables, '01_input_manifest.csv'))

print(measurement)
print(risk)
message('SI stage 01 complete: ', tables)
