#!/usr/bin/env Rscript
# Editorial measurement and domain-label validity from the active full corpus.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
root <- si_repo_root(); tables <- si_output_dir(root, 'tables')
coding <- fread(si_input(root,
  'analysis/ooh/editorial_skills/output/32_domain_consensus.csv'))
editorial <- fread(si_input(root,
  'analysis/ooh/data/derived/ooh_longitudinal/01_editorial_year_audit.csv'))
states <- fread(si_input(root,
  'analysis/ooh/data/derived/ooh_longitudinal/04_endpoint_states.csv'))
si_assert_columns(coding, c('canonical_label', 'domain', 'n_coders',
                             'cognitive_votes', 'physical_votes', 'unanimous',
                             'requires_adjudication', 'manual_override'),
                  'OOH coding')
si_assert_columns(editorial, c('profile_id', 'year', 'update_type',
                                'new_measurement', 'measurement'),
                  'OOH editorial audit')
si_assert_columns(states, c('profile_id', 'canonical_label', 'domain'),
                  'OOH endpoint states')
if (anyDuplicated(coding, by = 'canonical_label'))
  stop('Duplicate OOH classification')
if (coding[, any(n_coders < 1L |
                 cognitive_votes + physical_votes != n_coders)])
  stop('Invalid frozen OOH vote totals')
coding[, final_label_vote_share := fifelse(
  domain == 'Cognitive', cognitive_votes / n_coders,
  physical_votes / n_coders)]
if (anyDuplicated(editorial, by = c('profile_id', 'year')))
  stop('Duplicate OOH profile-year in editorial audit')
states[, domain := fifelse(is.na(domain) | domain == '',
                           'Unclassified', domain)]
if (states[!domain %in% c('Cognitive', 'Physical', 'Unclassified'), .N])
  stop('Unknown OOH endpoint domain')
labels <- unique(states[, .(canonical_label, domain)])
if (anyDuplicated(labels, by = 'canonical_label'))
  stop('OOH construct has inconsistent endpoint domains')
labels <- merge(labels,
  coding[, .(canonical_label, classified_domain = domain)],
  by = 'canonical_label', all.x = TRUE)
labels[is.na(classified_domain) | classified_domain == '',
       classified_domain := 'Unclassified']
if (labels[domain != classified_domain, .N])
  stop('OOH endpoint domains disagree with classification provenance')
uncoded <- labels[classified_domain == 'Unclassified',
                  .(canonical_label, domain)]
coverage <- states[, .(endpoint_constructs = uniqueN(canonical_label),
                       profile_construct_pairs = .N,
                       profiles = uniqueN(profile_id)), by = domain]
agreement <- coding[, .(classified_constructs = .N,
                        mean_final_label_vote_share =
                          mean(final_label_vote_share),
                        unanimous = sum(unanimous == 1L, na.rm = TRUE),
                        manual_overrides = sum(manual_override == 1L,
                                               na.rm = TRUE),
                        adjudication_flags = sum(requires_adjudication == 1L,
                                                 na.rm = TRUE)), by = domain]
agreement <- merge(agreement, coverage, by = 'domain', all = TRUE)
agreement[is.na(classified_constructs),
          `:=`(classified_constructs = 0L, unanimous = 0L,
               manual_overrides = 0L, adjudication_flags = 0L)]
agreement[, unanimity_rate := fifelse(classified_constructs > 0L,
                                     unanimous / classified_constructs,
                                     NA_real_)]
setorder(editorial, profile_id, year)
editorial[, expected_new_measurement := as.integer(
  is.na(shift(measurement)) | measurement != shift(measurement)),
  by = profile_id]
if (editorial[new_measurement != expected_new_measurement, .N] ||
    editorial[, any(measurement[1L] != 1L ||
                    any(diff(measurement) < 0L)), by = profile_id][V1 == TRUE, .N])
  stop('OOH editorial measurement IDs disagree with change flags or order')
years <- editorial[, .(archived_pages = .N,
                       new_measurements = sum(new_measurement == 1L),
                       changed_construct_sets = sum(update_type ==
                                                       'construct_set_revision'),
                       prose_only_revisions = sum(update_type ==
                                                    'prose_only_revision')),
                   by = year][order(year)]
if (years[, sum(new_measurements)] !=
    editorial[, uniqueN(paste(profile_id, measurement, sep = '|'))])
  stop('OOH measurement tally disagrees with editorial measurement IDs')
fwrite(agreement, file.path(tables, '17_ooh_coding_agreement.csv'))
fwrite(years, file.path(tables, '17_ooh_editorial_years.csv'))
fwrite(uncoded, file.path(tables, '17_ooh_uncoded_constructs.csv'))
print(agreement)
message('Unclassified endpoint constructs: ', nrow(uncoded))
message('SI stage 17 complete: ', tables)
