#!/usr/bin/env Rscript
# Exact observed 00/01/10/11 endpoint transitions in the active vocabulary.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
root <- si_repo_root(); tables <- si_output_dir(root, 'tables')
onet_endpoints <- as.data.table(readRDS(si_input(root,
  'analysis/onet/data/derived/onet_rca_endpoints.rds')))
rca <- as.data.table(readRDS(si_input(root,
  'analysis/onet/data/derived/onet_rca_panel.rds')))
onet_endpoints[, soc_code := as.character(soc_code)]
rca[, soc_code := as.character(soc_code)]
first <- merge(onet_endpoints[, .(soc_code, skill, year = year_start)],
               rca[, .(soc_code, skill, year, rca)],
               by = c('soc_code', 'skill', 'year'))
last <- merge(onet_endpoints[, .(soc_code, skill, year = year_end)],
              rca[, .(soc_code, skill, year, rca)],
              by = c('soc_code', 'skill', 'year'))
if (nrow(first) != nrow(onet_endpoints) ||
    nrow(last) != nrow(onet_endpoints)) stop('Incomplete O*NET endpoints')
setnames(first, c('year', 'rca'), c('year_start', 'rca_start'))
setnames(last, c('year', 'rca'), c('year_end', 'rca_end'))
onet <- merge(first, last, by = c('soc_code', 'skill'))
onet[, `:=`(present_start = as.integer(rca_start > 1),
            present_end = as.integer(rca_end > 1))]
domain <- unique(si_read_flow(root, 'ONET', 'adoption',
                              c('skill_name', 'domain'))$data)
if (anyDuplicated(domain, by = 'skill_name')) stop('Conflicting O*NET domain')
setnames(domain, 'skill_name', 'skill')
onet <- merge(onet, domain, by = 'skill', all.x = TRUE)
onet[, `:=`(system = 'ONET', entity = soc_code, requirement = skill)]
ooh <- fread(si_input(root,
  'analysis/ooh/data/derived/ooh_longitudinal/04_endpoint_states.csv'))
ooh[, `:=`(system = 'OOH', entity = profile_id,
           requirement = canonical_label)]
states <- rbindlist(list(
  onet[, .(system, entity, requirement, domain, year_start, year_end,
           present_start, present_end)],
  ooh[, .(system, entity, requirement, domain, year_start, year_end,
          present_start, present_end)]))
if (anyNA(states[, .(present_start, present_end)]) ||
    !all(states$present_start %in% 0:1) ||
    !all(states$present_end %in% 0:1) ||
    anyDuplicated(states, by = c('system', 'entity', 'requirement')))
  stop('Invalid endpoint state table')
states[is.na(domain) | !nzchar(trimws(domain)), domain := 'Unclassified']
states[, transition := paste0(present_start, present_end)]
flows <- states[, .(pairs = .N, entities = uniqueN(entity)),
                by = .(system, domain, transition)]
balance <- states[, .(requirements = .N, start_present = sum(present_start),
                      end_present = sum(present_end),
                      net_change = sum(present_end - present_start)),
                  by = .(system, entity, domain)]
check <- flows[, .(adoptions = sum(pairs[transition == '01']),
                   abandonments = sum(pairs[transition == '10'])),
               by = .(system, domain)]
check <- merge(check, balance[, .(net_change = sum(net_change)),
                               by = .(system, domain)],
               by = c('system', 'domain'))
if (any(check$adoptions - check$abandonments != check$net_change))
  stop('Endpoint flow identity failed')
risk <- fread(si_input(root, 'output/si/tables/01_riskset_accounting.csv'))
si_assert_columns(risk, c('system', 'flow', 'unique_events'),
                  'Stage 01 relational risk-set audit')
risk[, `:=`(system = fifelse(system == 'O*NET', 'ONET', system),
            flow = tolower(flow))]
endpoint_events <- rbindlist(list(
  check[, .(system, flow = 'adoption', endpoint_events = adoptions)],
  check[, .(system, flow = 'abandonment', endpoint_events = abandonments)]))[
    , .(endpoint_events = sum(endpoint_events)), by = .(system, flow)]
coverage <- merge(endpoint_events,
                  risk[, .(system, flow, relational_events = unique_events)],
                  by = c('system', 'flow'), all = TRUE)
if (nrow(coverage) != 4L || anyNA(coverage) ||
    any(coverage$relational_events > coverage$endpoint_events))
  stop('Endpoint and relational event totals are inconsistent')
coverage[, `:=`(events_without_eligible_source =
                  endpoint_events - relational_events,
                relational_coverage = relational_events / endpoint_events)]

# System-level balance by each entity's first-measurement status. This is
# exact endpoint accounting, independent of the fitted-allocation simulations.
onet_status <- fread(si_input(root,
  'analysis/onet/data/derived/occ_status_baseline_year.csv'),
  colClasses = list(character = 'soc_code'))
setorder(onet_status, soc_code, year)
onet_status <- onet_status[, .SD[1L], by = soc_code][,
  .(system = 'ONET', entity = as.character(soc_code), status_pc1)]
ooh_status <- fread(si_input(root,
  'analysis/ooh/data/derived/ooh_longitudinal/12_first_measurement_status.csv'))
setorder(ooh_status, profile_id, year)
ooh_status <- ooh_status[, .SD[1L], by = profile_id][,
  .(system = 'OOH', entity = as.character(profile_id), status_pc1)]
status <- rbindlist(list(onet_status, ooh_status))
if (anyDuplicated(status, by = c('system', 'entity')))
  stop('Nonunique initial entity status in balance accounting')
classified <- merge(states[domain %in% c('Cognitive', 'Physical')], status,
                    by = c('system', 'entity'), all.x = TRUE)
classified <- classified[is.finite(status_pc1)]
two_domains <- classified[, .(domains = uniqueN(domain)),
                          by = .(system, entity)][domains == 2L]
classified <- classified[two_domains, on = .(system, entity), nomatch = 0L]
if (!nrow(classified)) stop('No status-complete two-domain endpoints')
entities <- unique(classified[, .(system, entity, status_pc1)])
entities[, quintile := {
  breaks <- unique(as.numeric(quantile(status_pc1, seq(0, 1, .2))))
  if (length(breaks) != 6L) stop('Five status quintiles unavailable')
  as.integer(cut(status_pc1, breaks, include.lowest = TRUE,
                 labels = FALSE))
}, by = system]
classified[entities, on = .(system, entity), quintile := i.quintile]
domain_counts <- classified[, .(
  possible = .N,
  start_present = sum(present_start),
  end_present = sum(present_end),
  adoptions = sum(present_start == 0L & present_end == 1L),
  abandonments = sum(present_start == 1L & present_end == 0L)),
  by = .(system, entity, quintile, domain)]
wide <- dcast(domain_counts, system + entity + quintile ~ domain,
              value.var = c('possible', 'start_present', 'end_present',
                            'adoptions', 'abandonments'))
if (anyNA(wide) || any(wide$possible_Cognitive <= 0L) ||
    any(wide$possible_Physical <= 0L))
  stop('Incomplete entity-domain denominators')
wide[, `:=`(
  balance_start = start_present_Cognitive / possible_Cognitive -
                  start_present_Physical / possible_Physical,
  balance_end = end_present_Cognitive / possible_Cognitive -
                end_present_Physical / possible_Physical,
  cognitive_adoption = adoptions_Cognitive / possible_Cognitive,
  cognitive_abandonment = -abandonments_Cognitive / possible_Cognitive,
  physical_adoption = -adoptions_Physical / possible_Physical,
  physical_abandonment = abandonments_Physical / possible_Physical)]
parts <- c('cognitive_adoption', 'cognitive_abandonment',
           'physical_adoption', 'physical_abandonment')
if (max(abs(wide$balance_end - wide$balance_start -
            rowSums(wide[, ..parts]))) > 1e-12)
  stop('Entity balance does not equal its four exact flows')
balance_long <- melt(wide, id.vars = c('system', 'entity', 'quintile'),
                     measure.vars = c('balance_start', 'balance_end'),
                     variable.name = 'endpoint', value.name = 'balance')
balance_quintiles <- balance_long[, .(
  entities = .N, mean_balance = mean(balance),
  se_balance = sd(balance) / sqrt(.N)),
  by = .(system, quintile, endpoint)]
flow_long <- melt(wide, id.vars = c('system', 'entity', 'quintile'),
                  measure.vars = parts, variable.name = 'flow',
                  value.name = 'contribution')
flow_means <- flow_long[quintile %in% c(1L, 5L),
  .(mean_contribution = mean(contribution),
    se_contribution = sd(contribution) / sqrt(.N)),
  by = .(system, quintile, flow)]
flow_wide <- dcast(flow_means, system + flow ~ quintile,
                   value.var = c('mean_contribution', 'se_contribution'))
flow_wide[, `:=`(
  q5_minus_q1_contribution = mean_contribution_5 - mean_contribution_1,
  se_q5_minus_q1 = sqrt(se_contribution_1^2 + se_contribution_5^2))]
gap <- balance_quintiles[quintile %in% c(1L, 5L),
  .(mean_balance = mean_balance), by = .(system, quintile, endpoint)]
gap <- dcast(gap, system + endpoint ~ quintile, value.var = 'mean_balance')
setnames(gap, c('1', '5'), c('q1', 'q5'))
gap[, q5_minus_q1 := q5 - q1]
change <- dcast(gap, system ~ endpoint, value.var = 'q5_minus_q1')
change[, observed_change := balance_end - balance_start]
identity <- flow_wide[, .(flow_sum = sum(q5_minus_q1_contribution)),
                      by = system][change, on = 'system']
if (any(abs(identity$flow_sum - identity$observed_change) > 1e-12))
  stop('Q5-Q1 four-flow decomposition does not close')

fwrite(flows, file.path(tables, '05_exact_endpoint_flows.csv'))
fwrite(balance, file.path(tables, '05_entity_domain_balance.csv'))
fwrite(check, file.path(tables, '05_flow_identity_check.csv'))
fwrite(coverage, file.path(tables, '05_relational_event_coverage.csv'))
fwrite(balance_quintiles, file.path(tables, '05_balance_quintiles.csv'))
fwrite(flow_wide, file.path(tables, '05_balance_flow_contributions.csv'))
fwrite(identity, file.path(tables, '05_balance_identity.csv'))
print(check)
print(coverage)
message('SI stage 05 complete: ', tables)
