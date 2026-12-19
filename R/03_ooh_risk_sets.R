#!/usr/bin/env Rscript
# Rebuild OOH from every archived Important Qualities observation (2012 onward).
# Run from analysis/ooh after editorial_skills has produced the canonical panel.
# The first/last *distinct editorial measurements* define endpoints. Repeated
# archived lists are retained in the annual audit, but do not become updates.
# A missing construct on a parsed list is an observed absence, not missing data.

suppressPackageStartupMessages(library(data.table))

fit_bicm <- function(x, tolerance = 1e-8, max_iterations = 500L) {
  row_degree <- rowSums(x)
  column_degree <- colSums(x)
  n <- nrow(x)
  k <- ncol(x)
  if (any(row_degree <= 0 | row_degree >= k) ||
      any(column_degree <= 0 | column_degree >= n))
    stop("BiCM requires nonempty, noncomplete rows and columns")
  alpha <- qlogis(row_degree / k)
  beta <- rep(0, k)
  solve_offset <- function(target, offsets)
    uniroot(function(value) sum(plogis(value + offsets)) - target,
            interval = c(-40, 40), tol = 1e-11)$root
  converged <- FALSE
  for (iteration in seq_len(max_iterations)) {
    alpha <- vapply(row_degree, solve_offset, numeric(1), offsets = beta)
    beta <- vapply(column_degree, solve_offset, numeric(1), offsets = alpha)
    shift <- mean(beta)
    alpha <- alpha + shift
    beta <- beta - shift
    probability <- plogis(outer(alpha, beta, "+"))
    error <- max(abs(rowSums(probability) - row_degree),
                 abs(colSums(probability) - column_degree))
    if (error < tolerance) {
      converged <- TRUE
      break
    }
  }
  if (!converged)
    stop("First-measurement BiCM failed to converge: ", signif(error, 5))
  list(probability = probability, iterations = iteration,
       max_degree_error = error)
}

input_dir <- "editorial_skills/output"
out_dir <- "data/derived/ooh_longitudinal"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
required <- file.path(input_dir, c("12_canonical_panel.csv",
                                  "00_page_parse_status.csv",
                                  "32_domain_consensus.csv"))
if (any(!file.exists(required)))
  stop("Missing OOH editorial input: ",
       paste(required[!file.exists(required)], collapse = ", "))

panel <- fread(required[1L])
pages <- fread(required[2L])
domains <- fread(required[3L])[, .(canonical_label, domain)]
if (anyDuplicated(domains, by = "canonical_label") ||
    !all(domains$domain %in% c("Cognitive", "Physical")))
  stop("Domain classification must assign each classified construct once")
if (anyDuplicated(panel, by = c("profile_id", "year", "canonical_label")))
  stop("Duplicate profile-year-construct in canonical panel")
if (any(panel$present != 1L))
  stop("Canonical panel must contain present constructs only")
if (anyDuplicated(pages, by = c("profile_id", "year")))
  stop("Duplicate profile-year in parse audit")

pages <- pages[parsed == 1L & !is.na(important_qualities_hash) &
                 nzchar(important_qualities_hash),
               .(profile_id, year,
                 content_hash = important_qualities_hash,
                 archive_stamp)]
observed <- unique(panel[, .(profile_id, year)])
if (nrow(fsetdiff(observed, pages[, .(profile_id, year)])))
  stop("Canonical panel includes years without a parsed editorial list")
pages <- pages[observed, on = .(profile_id, year), nomatch = 0L]
setorder(pages, profile_id, year)
# A changed editorial section is a new observation even if its harmonised
# construct list is identical. Record both changes so prose revisions cannot
# be mistaken for observed skill adoption or abandonment.
canonical_sets <- panel[, .(canonical_set = paste(sort(canonical_label),
                                              collapse = "\u001f")),
                        by = .(profile_id, year)]
pages[canonical_sets, on = .(profile_id, year),
      canonical_set := i.canonical_set]
if (pages[is.na(canonical_set), .N])
  stop("A parsed Important Qualities page has no canonical construct list")
pages[, previous_hash := shift(content_hash), by = profile_id]
pages[, previous_canonical_set := shift(canonical_set), by = profile_id]
pages[, new_measurement := as.integer(is.na(previous_hash) |
                                       content_hash != previous_hash)]
pages[, construct_set_changed := as.integer(is.na(previous_canonical_set) |
                                             canonical_set != previous_canonical_set)]
if (pages[new_measurement == 0L & construct_set_changed == 1L, .N])
  stop("Canonical constructs changed while the raw editorial section did not")
pages[, update_type := fifelse(is.na(previous_hash), "first_observation",
  fifelse(new_measurement == 0L, "unchanged_archive",
    fifelse(construct_set_changed == 1L, "construct_set_revision",
            "prose_only_revision")))]
pages[, measurement := cumsum(new_measurement), by = profile_id]
pages[, n_observed_years := .N, by = profile_id]
pages[, n_measurements := sum(new_measurement), by = profile_id]
pages[, c("previous_hash", "previous_canonical_set", "canonical_set") := NULL]
fwrite(pages, file.path(out_dir, "01_editorial_year_audit.csv"))
update_audit <- dcast(pages[, .N, by = .(year, update_type)],
                      year ~ update_type, value.var = "N", fill = 0L)
for (name in c("first_observation", "unchanged_archive",
               "construct_set_revision", "prose_only_revision"))
  if (!name %in% names(update_audit)) update_audit[, (name) := 0L]
update_audit[, `:=`(observed_profiles = first_observation + unchanged_archive +
                     construct_set_revision + prose_only_revision,
                   editorial_measurements = first_observation +
                     construct_set_revision + prose_only_revision)]
setcolorder(update_audit, c("year", "observed_profiles",
                             "editorial_measurements", "first_observation",
                             "construct_set_revision", "prose_only_revision",
                             "unchanged_archive"))
fwrite(update_audit, file.path(out_dir, "01b_editorial_update_summary.csv"))

measurement_years <- pages[new_measurement == 1L]
vocabulary <- sort(unique(panel$canonical_label))
classified <- setdiff(vocabulary, domains$canonical_label)
fwrite(data.table(canonical_label = vocabulary,
                  domain = domains$domain[match(vocabulary,
                                                domains$canonical_label)],
                  domain_available = vocabulary %in% domains$canonical_label),
       file.path(out_dir, "02_vocabulary_audit.csv"))
message("OOH profiles: ", uniqueN(pages$profile_id),
        "; observed years: ", nrow(pages),
        "; distinct editorial measurements: ", nrow(measurement_years),
        "; constructs: ", length(vocabulary),
        "; unclassified constructs: ", length(classified))

# Each newly measured list observes all constructs in the fixed OOH vocabulary.
# This long panel preserves zeros as well as ones, analogous to O*NET's full
# occupation-skill-year panel. Its size is modest (~measurement years x 128).
long <- measurement_years[, .(canonical_label = vocabulary),
                          by = .(profile_id, measurement, year,
                                 n_measurements, content_hash)]
long[panel, on = .(profile_id, year, canonical_label),
     present := i.present]
long[is.na(present), present := 0L]
long[domains, on = "canonical_label", domain := i.domain]
setcolorder(long, c("profile_id", "measurement", "year",
                    "canonical_label", "present", "domain",
                    "n_measurements", "content_hash"))
setorder(long, profile_id, canonical_label, measurement)
if (anyDuplicated(long, by = c("profile_id", "measurement",
                             "canonical_label")) ||
    !all(long$present %in% 0:1)) stop("Invalid long panel")
saveRDS(long, file.path(out_dir, "03_profile_measurement_construct_panel.rds"))
fwrite(long, file.path(out_dir, "03_profile_measurement_construct_panel.csv"))

# Keep profiles with two genuine editorial measurements. The first and last
# states apply to every construct, including observed absence at baseline.
eligible <- pages[n_measurements >= 2L & new_measurement == 1L]
endpoints <- eligible[, .(year_start = first(year),
                          year_end = last(year),
                          n_measurements = first(n_measurements),
                          n_observed_years = first(n_observed_years)),
                      by = profile_id]
if (endpoints[year_start >= year_end, .N])
  stop("An eligible profile does not have distinct endpoint years")
first_state <- long[measurement == 1L & profile_id %in% endpoints$profile_id,
                    .(profile_id, canonical_label, present_start = present)]
last_state <- long[profile_id %in% endpoints$profile_id &
                   measurement == n_measurements,
                   .(profile_id, canonical_label, present_end = present)]
states <- merge(first_state, last_state,
                by = c("profile_id", "canonical_label"))
states[endpoints, on = "profile_id", `:=`(
  year_start = i.year_start, year_end = i.year_end,
  n_measurements = i.n_measurements,
  n_observed_years = i.n_observed_years)]
states[domains, on = "canonical_label", domain := i.domain]
if (nrow(states) != nrow(endpoints) * length(vocabulary))
  stop("Endpoint matrix is not rectangular")
fwrite(states, file.path(out_dir, "04_endpoint_states.csv"))

# Structural distance uses both profiles' first measured construct portfolios.
# It is calculated once per directed pair, before applying the focal-construct
# leave-one-out correction used by the inherited OOH analysis.
initial_present <- states[present_start == 1L,
                          .(profile_id, canonical_label)]
wide <- dcast(initial_present, profile_id ~ canonical_label,
              fun.aggregate = length, value.var = "canonical_label")
for (label in setdiff(vocabulary, names(wide))) set(wide, j = label, value = 0L)
profile_ids <- wide$profile_id
matrix <- as.matrix(wide[, ..vocabulary])
rownames(matrix) <- profile_ids
shared <- tcrossprod(matrix)
sizes <- rowSums(matrix)
active_columns <- colSums(matrix) > 0L & colSums(matrix) < nrow(matrix)
bicm <- fit_bicm(matrix[, active_columns, drop = FALSE])
probability <- matrix(0, nrow(matrix), ncol(matrix))
probability[, active_columns] <- bicm$probability
expected_overlap <- tcrossprod(probability)
overlap_variance <- expected_overlap - tcrossprod(probability^2)
fwrite(data.table(profiles = nrow(matrix),
                  constructs = ncol(matrix),
                  active_constructs = sum(active_columns),
                  iterations = bicm$iterations,
                  max_degree_error = bicm$max_degree_error),
       file.path(out_dir, "04_bicm_audit.csv"))

source_states <- states[present_start == 1L,
                        .(source = profile_id, canonical_label,
                          source_year_start = year_start,
                          source_year_end = year_end,
                          n_source_skill_measurements = n_measurements,
                          n_source_occupation_measurement_years = n_measurements)]
target_states <- states[, .(target = profile_id, canonical_label,
                            target_year_start = year_start,
                            target_year_end = year_end,
                            n_target_skill_measurements = n_measurements,
                            n_target_occupation_measurement_years = n_measurements,
                            target_present_start = present_start,
                            target_present_end = present_end,
                            domain)]

build_flow <- function(kind) {
  targets <- target_states[
    target_present_start == if (kind == "adoption") 0L else 1L]
  x <- merge(source_states, targets, by = "canonical_label",
             allow.cartesian = TRUE)
  x <- x[source != target & source_year_start <= target_year_start]
  x[, event := as.integer(target_present_end ==
                          if (kind == "adoption") 1L else 0L)]
  si <- match(x$source, profile_ids)
  ti <- match(x$target, profile_ids)
  if (anyNA(si) || anyNA(ti)) stop("Risk-set profile missing initial list")
  overlap <- shared[cbind(si, ti)] - as.integer(kind == "abandonment")
  source_size <- sizes[si] - 1L
  target_size <- sizes[ti] - as.integer(kind == "abandonment")
  denom <- sqrt(source_size * target_size)
  ki <- match(x$canonical_label, vocabulary)
  focal_probability <- probability[cbind(si, ki)] *
    probability[cbind(ti, ki)]
  expected_loo <- expected_overlap[cbind(si, ti)] - focal_probability
  variance_loo <- pmax(overlap_variance[cbind(si, ti)] -
                         focal_probability * (1 - focal_probability),
                       .Machine$double.eps)
  x[, `:=`(structural_distance = fifelse(denom > 0,
                                        1 - pmax(overlap, 0) / denom, 1),
           bicm_relatedness_loo = (overlap - expected_loo) /
             sqrt(variance_loo),
           zero_overlap = as.integer(overlap <= 0),
           flow = kind)]
  x[, target_construct_id := paste(target, canonical_label, sep = "||")]
  x[, n_eligible_sources := .N, by = target_construct_id]
  x[, event_weight := 1 / n_eligible_sources]
  if (anyDuplicated(x, by = c("source", "target", "canonical_label")) ||
      x[source_year_start > target_year_start, .N] ||
      x[structural_distance < -1e-9 | structural_distance > 1 + 1e-9, .N] ||
      x[!is.finite(bicm_relatedness_loo), .N])
    stop("Invalid ", kind, " risk set")
  path <- file.path(out_dir, sprintf("05_%s_riskset.rds", kind))
  saveRDS(x, path)
  audit <- x[, .(rows = .N, events = sum(event), rate = mean(event),
                 target_construct_cells = uniqueN(target_construct_id),
                 sources = uniqueN(source), targets = uniqueN(target),
                 unclassified_rows = sum(is.na(domain)))]
  audit[, flow := kind]
  message(kind, ": ", format(nrow(x), big.mark = ","),
          " rows; event rate ", round(mean(x$event), 4))
  audit
}
audits <- rbindlist(lapply(c("adoption", "abandonment"), build_flow))
fwrite(audits, file.path(out_dir, "06_riskset_audit.csv"))
fwrite(data.table(
  variable = c("source_year_start", "source_year_end",
               "target_year_start", "target_year_end", "event",
               "n_source_skill_measurements", "n_target_skill_measurements",
               "structural_distance", "bicm_relatedness_loo"),
  label = c("Source profile's first distinct Important Qualities measurement year",
            "Source profile's last distinct Important Qualities measurement year",
            "Target profile's first distinct Important Qualities measurement year",
            "Target profile's last distinct Important Qualities measurement year",
            "Target's first-to-last adoption or abandonment indicator",
            "Distinct source profile editorial measurements, shared across constructs",
            "Distinct target profile editorial measurements, shared across constructs",
            "Cosine distance between first-measurement portfolios, excluding focal construct",
            "First-measurement BiCM overlap z-score, excluding focal construct")
), file.path(out_dir, "07_variable_dictionary.csv"))
print(audits)
