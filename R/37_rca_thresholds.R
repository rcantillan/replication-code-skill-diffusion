#!/usr/bin/env Rscript
# Rebuild each longitudinal opportunity set from each cell's own dated RCA
# matrices. This is a descriptive threshold check, not a frozen 2015/2024 run.
suppressPackageStartupMessages({library(data.table); library(ggplot2)})
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
root <- si_repo_root(); tables <- si_output_dir(root, 'tables')
figures <- si_output_dir(root, 'figures')
thresholds <- c(0.90, 1.00, 1.10, 1.25)
endpoints <- as.data.table(readRDS(si_input(root,
  'analysis/onet/data/derived/onet_rca_endpoints.rds')))
panel <- as.data.table(readRDS(si_input(root,
  'analysis/onet/data/derived/onet_rca_panel.rds')))
endpoints[, soc_code := as.character(soc_code)]
panel[, soc_code := as.character(soc_code)]
first <- merge(endpoints[, .(soc_code, skill, year = year_start)],
               panel[, .(soc_code, skill, year, rca)],
               by = c('soc_code', 'skill', 'year'))
last <- merge(endpoints[, .(soc_code, skill, year = year_end)],
              panel[, .(soc_code, skill, year, rca)],
              by = c('soc_code', 'skill', 'year'))
if (nrow(first) != nrow(endpoints) || nrow(last) != nrow(endpoints))
  stop('An endpoint is missing its dated RCA')
setnames(first, c('year', 'rca'), c('year_start', 'rca_start'))
setnames(last, c('year', 'rca'), c('year_end', 'rca_end'))
states <- merge(first, last, by = c('soc_code', 'skill'))
status <- fread(si_input(root,
  'analysis/onet/data/derived/occ_status_baseline_year.csv'),
  colClasses = list(character = 'soc_code'),
  select = c('soc_code', 'year', 'status_pc1'))
setnames(status, 'year', 'year_start')
if (anyDuplicated(status, by = c('soc_code', 'year_start')))
  stop('O*NET status is not unique by occupation and baseline year')
states <- merge(states, status, by = c('soc_code', 'year_start'), all.x = TRUE)
domains <- si_read_flow(root, 'ONET', 'adoption',
                        columns = c('skill_name', 'domain'))$data
domains <- unique(domains)
if (anyDuplicated(domains, by = 'skill_name'))
  stop('One O*NET requirement has multiple domains')
setnames(domains, 'skill_name', 'skill')
states <- merge(states, domains, by = 'skill', all.x = TRUE)
if (anyNA(states$domain)) stop('Missing O*NET domain in threshold check')
rm(panel, endpoints, first, last, domains); invisible(gc())

rate_parts <- list(); audit_parts <- list(); k <- 0L
breaks <- c(-Inf, seq(-5, 5, by = .5), Inf)
for (cutoff in thresholds) {
  for (skill_name in unique(states$skill)) {
    cells <- states[skill == skill_name]
    source <- cells[rca_start > cutoff,
                    .(skill, source = soc_code,
                      source_year_start = year_start,
                      source_status = status_pc1)]
    if (!nrow(source)) next
    for (flow in c('adoption', 'abandonment')) {
      target <- cells[if (flow == 'adoption') rca_start <= cutoff
                      else rca_start > cutoff,
                      .(skill, target = soc_code,
                        target_year_start = year_start,
                        target_status = status_pc1,
                        target_rca_end = rca_end,
                        domain)]
      if (!nrow(target)) next
      pairs <- merge(source, target, by = 'skill', allow.cartesian = TRUE)
      pairs <- pairs[source != target &
                       source_year_start <= target_year_start &
                       is.finite(source_status) & is.finite(target_status)]
      if (!nrow(pairs)) next
      pairs[, event := if (flow == 'adoption')
              as.integer(target_rca_end > cutoff)
            else as.integer(target_rca_end <= cutoff)]
      pairs[, gap := target_status - source_status]
      pairs[, bin := cut(gap, breaks = breaks, labels = FALSE)]
      k <- k + 1L
      rate_parts[[k]] <- pairs[, .(dyads = .N, events = sum(event),
                                   gap_sum = sum(gap)),
                               by = .(domain, bin)][,
                               `:=`(threshold = cutoff, flow = flow,
                                    skill = skill_name)]
      audit_parts[[k]] <- data.table(threshold = cutoff, flow = flow,
                                    domain = first(pairs$domain),
                                    skill = skill_name, dyads = nrow(pairs),
                                    transitions = uniqueN(pairs$target),
                                    unique_events = uniqueN(
                                      pairs[event == 1L]$target))
    }
  }
  message('Completed dated-matrix RCA threshold ', cutoff)
}
rates <- rbindlist(rate_parts)
rates <- rates[, .(dyads = sum(dyads), events = sum(events),
                   mean_gap = sum(gap_sum) / sum(dyads)),
               by = .(threshold, flow, domain, bin)]
rates[, rate := events / dyads]
reference <- fread(si_input(root, 'output/si/tables/01_riskset_accounting.csv'))
for (flow_name in c('adoption', 'abandonment')) {
  expected <- reference[system == 'O*NET' &
    tolower(flow) == flow_name, complete_status_rows]
  actual <- rates[threshold == 1 & flow == flow_name, sum(dyads)]
  if (length(expected) != 1L || actual != expected)
    stop('RCA=1 threshold risk set disagrees with stage 01 for ', flow_name,
         ': ', actual, ' versus ', expected)
}
setorder(rates, flow, threshold, domain, bin)
skill_audit <- rbindlist(audit_parts)
summary <- skill_audit[, .(dyads = sum(dyads),
                           transitions = sum(transitions),
                           unique_events = sum(unique_events)),
                       by = .(threshold, flow, domain)]
summary[, transition_event_rate := unique_events / transitions]
dyad_summary <- rates[, .(events = sum(events)),
                      by = .(threshold, flow, domain)]
summary[dyad_summary, on = .(threshold, flow, domain),
        dyad_events := i.events]
summary[, dyad_event_rate := dyad_events / dyads]
setorder(summary, flow, threshold, domain)
fwrite(rates, file.path(tables, '12_rca_threshold_rates.csv'))
fwrite(skill_audit, file.path(tables, '12_rca_threshold_skill_audit.csv'))
fwrite(summary, file.path(tables, '12_rca_threshold_summary.csv'))
palette <- c(Cognitive = '#2C5683', Physical = '#CC5545')
p <- ggplot(rates, aes(mean_gap, rate, colour = domain, group = domain)) +
  geom_vline(xintercept = 0, colour = '#AAB4C0', linewidth = .35) +
  geom_line(linewidth = .7) + geom_point(size = 1) +
  facet_grid(flow ~ threshold, scales = 'free_y') +
  scale_colour_manual(values = palette, name = NULL) +
  scale_y_continuous(labels = function(y) sprintf('%g%%', 100*y)) +
  labs(x = 'Status gap (target - source)', y = 'Observed event rate') +
  theme_minimal(base_size = 11) +
  theme(legend.position = 'bottom', panel.grid.minor = element_blank())
ggsave(file.path(figures, '12_rca_threshold_rates.pdf'), p,
       width = 11, height = 6, device = 'pdf')
print(summary)
message('SI stage 12 complete: ', tables)
