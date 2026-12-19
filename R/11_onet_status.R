# Build one comparable PCA1 scale from real wages, education and occupational
# prestige, then evaluate each occupation at its own initial measurement year.
# These outputs define the active longitudinal specification.
# Run from analysis/onet after 01a, 01b and 02_build_bls_wage_panel.R.
library(data.table)
source('../../R/lib/status_scale.R')

required_files <- c("data/derived/all_events_adoption.rds",
                    "data/derived/all_events_abandonment.rds",
                    "data/derived/bls_annual_wages.rds",
                    "data/derived/onet_measurement_panel.rds",
                    "data/derived/onet_rca_panel.rds",
                    "data/derived/onet_rca_endpoints.rds",
                    "data/derived/onet_skillscape_vocabulary.csv",
                    "data/crosswalk/2010_to_2019_Crosswalk.csv")
if (any(!file.exists(required_files)))
  stop("Missing input: ", paste(required_files[!file.exists(required_files)], collapse = ", "))

# Pull only unique occupation-year pairs and the empirical skill-domain key.
read_keys <- function(kind) {
  d <- as.data.table(readRDS(sprintf("data/derived/all_events_%s.rds", kind)))
  needed <- c("source", "target", "source_year_start", "target_year_start",
              "source_year_end", "target_year_end", "skill_name", "domain")
  if (!all(needed %in% names(d))) stop("Risk set lacks start years or domain")
  list(years = unique(rbindlist(list(
    d[, .(soc_code = source, year = source_year_start)],
    d[, .(soc_code = target, year = target_year_start)]))),
    domains = unique(d[, .(skill = skill_name, domain)]),
    last_year = max(d$source_year_end, d$target_year_end))
}
adoption_keys <- read_keys("adoption")
abandonment_keys <- read_keys("abandonment")
needed <- unique(rbindlist(list(adoption_keys$years, abandonment_keys$years)))
domains <- unique(rbindlist(list(adoption_keys$domains, abandonment_keys$domains)))
if (domains[, uniqueN(domain), by = skill][V1 > 1L, .N])
  stop("A skill has inconsistent cognitive/physical labels")
if (!all(domains$domain %in% c("Cognitive", "Physical")))
  stop("Unexpected domain labels")
min_year <- min(needed$year)
max_year <- max(needed$year)
analysis_end <- max(adoption_keys$last_year, abandonment_keys$last_year)
message(sprintf("Baseline status years: %d-%d; %d occupation-year cells",
                min_year, max_year, nrow(needed)))

# The wage is the national detailed-occupation annual median for May of the
# occupation's own initial year, converted with May CPI-U to August 2026 USD.
bls <- as.data.table(readRDS("data/derived/bls_annual_wages.rds"))
bls <- bls[match_status == "mapped" & year %between% c(min_year, max_year),
           .(soc_code = as.character(soc_code), year, wage_nominal = wage, wage_real = wage_2026_08,
             cpi_may, cpi_reference)]
if (anyDuplicated(bls, by = c("soc_code", "year"))) stop("Duplicate BLS wage")

# Cognitive content uses the existing, annually carried O*NET importance
# panel. This matches the inherited formula: normalized IM for Skills,
# Abilities and Knowledge only; Work Activities are excluded.
rca <- as.data.table(readRDS("data/derived/onet_rca_panel.rds"))
rca <- rca[year %between% c(min_year, max_year), .(soc_code, year, skill, v)]
vocabulary <- fread("data/derived/onet_skillscape_vocabulary.csv")
cognitive_skills <- unique(vocabulary[source_file %in%
  c("Skills.txt", "Abilities.txt", "Knowledge.txt"), skill])
rca <- rca[skill %in% cognitive_skills]
rca <- merge(rca, domains, by = "skill")
rca[, contribution := pmax(0, (v - 1) / 4)]
cognitive <- rca[, .(cog_numerator = sum(contribution[domain == "Cognitive"]),
                     cog_denominator = sum(contribution)),
                 by = .(soc_code, year)]
cognitive[, cog := fifelse(cog_denominator > 0,
                           cog_numerator / cog_denominator, NA_real_)]
cognitive <- cognitive[, .(soc_code, year, cog)]
if (cognitive[!is.na(cog) & (cog < 0 | cog > 1), .N])
  stop("Cognitive content is outside [0,1]")

# Read all dated O*NET Required Level of Education (RL) updates. The response
# shares the same Date logic as the skill panel: copied release rows are one
# measurement; an unchanged value can still have a new measured Date.
cw <- fread("data/crosswalk/2010_to_2019_Crosswalk.csv")
old_col <- grep("2010.*Code|Code.*2010", names(cw), value = TRUE)[1L]
new_col <- grep("2019.*Code|Code.*2019", names(cw), value = TRUE)[1L]
if (is.na(old_col) || is.na(new_col)) stop("O*NET crosswalk columns missing")
cw <- unique(cw[, .(old = as.character(get(old_col)),
                     new = as.character(get(new_col)))])
cw <- cw[!is.na(old) & !is.na(new)]
cw[, n_new := uniqueN(new), by = old]
cw[, n_old := uniqueN(old), by = new]
cw <- cw[n_new == 1L & n_old == 1L, .(occupation = old, mapped = new)]

release_dirs <- list.dirs("data/raw/onet", recursive = FALSE, full.names = TRUE)
release_dirs <- release_dirs[grepl("^db_[0-9]+_[0-9]+", basename(release_dirs))]
version <- function(path) {
  parts <- strsplit(sub("^db_", "", basename(path)), "_")[[1L]]
  as.integer(parts[1L]) * 100L + as.integer(parts[2L])
}
releases <- data.table(path = release_dirs,
                       release_order = vapply(release_dirs, version, integer(1)))
releases <- releases[release_order >= 1501L]
releases[, text_suffix := grepl("_text$", basename(path))]
setorder(releases, release_order, -text_suffix)
releases <- unique(releases, by = "release_order")
if (!nrow(releases)) stop("No O*NET Text releases from 15.1 onward")
read_rl <- function(path, order) {
  file <- file.path(path, "Education, Training, and Experience.txt")
  if (!file.exists(file)) file <- file.path(path, "Education.txt")
  if (!file.exists(file)) stop("Missing education data: ", file)
  x <- fread(file, sep = "\t", quote = "", na.strings = c("", "NA", "*"),
             showProgress = FALSE)
  x <- x[`Element Name` == "Required Level of Education" & `Scale ID` == "RL",
         .(occupation = `O*NET-SOC Code`, category = as.integer(Category),
           value = as.numeric(`Data Value`), date = Date)]
  x <- x[!is.na(value) & !is.na(category) & !is.na(date)]
  x[, `:=`(taxonomy = if (order < 2501L) "2010" else "2019",
           release_order = order)]
  x
}
education <- rbindlist(lapply(seq_len(nrow(releases)), function(i) {
  read_rl(releases$path[i], releases$release_order[i])
}))
education[, year := as.integer(sub(".*/", "", date))]
education <- education[year <= max_year]
setorder(education, release_order)
education <- unique(education, by = c("occupation", "taxonomy", "category", "date"))
old <- merge(education[taxonomy == "2010"], cw, by = "occupation")
old[, occupation := mapped][, mapped := NULL]
recent <- education[taxonomy == "2019"]
education <- rbindlist(list(old, recent), fill = TRUE)
setorder(education, release_order)
education <- education[, .(value = last(value)),
                       by = .(occupation, category, year)]
education <- education[category %between% c(1L, 12L)]
grid <- CJ(occupation = unique(education$occupation),
           category = sort(unique(education$category)),
           year = sort(unique(needed$year)))
setkey(education, occupation, category, year)
education_year <- education[grid, on = .(occupation, category, year), roll = TRUE]
education_year[, soc_code := gsub("[^0-9]", "",
                                  sub("\\.[0-9]+$", "", occupation))]
education_year <- education_year[!is.na(value) & value > 0]
education_soc <- education_year[, .(
  edu = sum(category * value) / sum(value),
  education_detailed_codes = uniqueN(occupation)),
  by = .(soc_code, year)]

# Count actual distinct dated O*NET updates, never repeated database releases.
# For each SOC-skill, restrict years to its common endpoint window from 00b.
measurements <- as.data.table(readRDS("data/derived/onet_measurement_panel.rds"))
measurements <- measurements[year <= analysis_end &
  !grepl("Transition", domain_source, ignore.case = TRUE)]
old_measurements <- merge(measurements[taxonomy == "O*NET-SOC 2010"], cw,
                          by = "occupation")
old_measurements[, occupation := mapped][, mapped := NULL]
recent_measurements <- measurements[taxonomy == "O*NET-SOC 2019"]
measurements <- rbindlist(list(old_measurements, recent_measurements), fill = TRUE)
measurements <- measurements[occupation %in%
  intersect(unique(old_measurements$occupation),
            unique(recent_measurements$occupation))]
canonical_names <- measurements[order(date), .SD[1L], by = skill_id][
  , .(skill_id, canonical_skill = skill)]
measurements <- merge(measurements, canonical_names, by = "skill_id")
measurements[, skill := canonical_skill][, canonical_skill := NULL]
occupation_endpoints <- file.exists("data/derived/onet_endpoint_design.csv")
if (!occupation_endpoints) measurements <- measurements[year >= min_year]
measurements[, soc_code := gsub("[^0-9]", "",
                                 sub("\\.[0-9]+$", "", occupation))]
occupation_counts <- measurements[, .(
  n_occupation_measurement_years = uniqueN(year)), by = soc_code]
endpoints <- as.data.table(readRDS("data/derived/onet_rca_endpoints.rds"))
measurements <- merge(measurements,
                      endpoints[, .(soc_code, skill, year_start, year_end)],
                      by = c("soc_code", "skill"))
if (occupation_endpoints) {
 measurements[, keep_profile_measurement := year <= year_end &
   (year >= year_start | year == max(c(-Inf,year[year <= year_start]))),
   by=.(soc_code,occupation,skill_id)]
 measurements<-measurements[keep_profile_measurement==TRUE]
 policy_counts<-fread("data/derived/onet_occupation_endpoint_coverage.csv", colClasses=list(character="soc_code"))
 occupation_counts<-policy_counts[,.(soc_code,n_occupation_measurement_years=n_observation_years)]
} else measurements <- measurements[year >= year_start & year <= year_end]
skill_counts <- measurements[, .(
  n_skill_measurements = max(1L, uniqueN(year)),
  n_detailed_components = uniqueN(occupation)),
  by = .(soc_code, skill)]
occupation_endpoints <- file.exists("data/derived/onet_endpoint_design.csv")
if (!occupation_endpoints && skill_counts[n_skill_measurements < 2L, .N])
  stop("An eligible SOC-skill has fewer than two dated measurement years")
fwrite(skill_counts, "data/derived/status_skill_measurement_counts.csv")
fwrite(occupation_counts, "data/derived/status_occupation_measurement_counts.csv")

status <- merge(needed, bls, by = c("soc_code", "year"), all.x = TRUE)
status <- merge(status, education_soc, by = c("soc_code", "year"), all.x = TRUE)
status <- merge(status, cognitive, by = c("soc_code", "year"), all.x = TRUE)
prestige <- fread('../../data/reference/siops/onet_prestige.csv',
                  colClasses=list(character='soc_code'))
stopifnot(!anyDuplicated(prestige$soc_code),
          all(prestige$prestige_measure=='SIOPS08_Treiman'))
status <- merge(status,prestige[,.(soc_code,prestige)],by='soc_code',all.x=TRUE)
status[, prestige_measure := 'SIOPS08_Treiman']
status[, log_wage_real := log(wage_real)]
status[, log_edu := log(edu)]
# Keep the original reference eligibility; cognitive content is diagnostic only.
status[, complete := is.finite(log_wage_real) & is.finite(log_edu) & is.finite(cog)]
if(status[complete & !is.finite(prestige),.N]) stop('Missing SIOPS for a reference occupation')
coverage <- status[, .(occupation_years = .N,
                       wage_available = sum(!is.na(wage_real)),
                       education_available = sum(!is.na(edu)),
                       cognitive_available = sum(!is.na(cog)),
                       complete = sum(complete)), by = year]
fwrite(coverage, "data/derived/status_baseline_coverage.csv")
fwrite(status[complete == FALSE], "data/derived/status_baseline_missing.csv")
if (status[complete == TRUE, .N] < 100L)
  stop("Fewer than 100 complete occupation-year observations for PCA")

# One PCA is estimated over unique occupation-year cells, each once. The
# identical centering/scaling and loadings apply to every calendar year.
fit <- prcomp(status[complete == TRUE,
                     .(log_wage_real, log_edu, prestige)],
              center = TRUE, scale. = TRUE)
orientation <- if (fit$rotation["log_wage_real", 1L] < 0) -1 else 1
status[complete == TRUE, status_pc1 :=
         orientation * predict(fit, .SD)[, 1L],
       .SDcols = c("log_wage_real", "log_edu", "prestige")]
status[complete == FALSE, status_pc1 := NA_real_]
status[, status_pc1_raw := status_pc1]
pc1_scale <- pc1_scale_parameters(status$status_pc1_raw)
status_units <- Sys.getenv('STATUS_INTERNAL_UNITS', '0_100')
if (!status_units %in% c('native','0_100')) stop('Invalid STATUS_INTERNAL_UNITS')
if (status_units == '0_100')
  status[, status_pc1 := pc1_to_0_100(status_pc1_raw,pc1_scale)]
fwrite(as.data.table(pc1_scale),'data/derived/status_pc1_0_100_scale.csv')
if (fit$rotation["log_edu", 1L] * orientation <= 0 ||
    fit$rotation["prestige", 1L] * orientation <= 0)
  warning("PCA1 does not load positively on every status component")
setorder(status, soc_code, year)
saveRDS(status, "data/derived/occ_status_baseline_year.rds")
fwrite(status, "data/derived/occ_status_baseline_year.csv")
loadings <- data.table(variable = rownames(fit$rotation),
                       loading_pc1 = orientation * fit$rotation[, 1L],
                       center = fit$center, scale = fit$scale,
                       variance_explained_pc1 = fit$sdev[1L]^2 /
                         sum(fit$sdev^2))
fwrite(loadings, "data/derived/status_baseline_pca_loadings.csv")
print(coverage)
message("PCA1 variance explained: ", round(100 * loadings$variance_explained_pc1[1L], 1), "%")

# Write the fully labelled primary risk sets; archived fixed-window files remain
# available until downstream models are deliberately migrated to this index.
dictionary <- data.table(
  variable = c("source_year_start", "target_year_start",
               "source_wage_nominal", "target_wage_nominal",
               "source_wage_real_2026_08", "target_wage_real_2026_08",
               "source_edu", "target_edu", "source_cog", "target_cog",
               "status_source_pc1", "status_target_pc1", "status_gap_pc1",
               "status_year_gap", "n_source_skill_measurements",
               "n_target_skill_measurements",
               "n_source_occupation_measurement_years",
               "n_target_occupation_measurement_years",
               "log_real_wage_gap", "log_edu_gap_baseline",
               "cog_gap_baseline"),
  label = c(
    "Year of source occupation's initial O*NET skill measurement",
    "Year of target occupation's initial O*NET skill measurement",
    "Source annual median OEWS wage in nominal dollars at source initial year",
    "Target annual median OEWS wage in nominal dollars at target initial year",
    "Source wage at source initial year, August 2026 dollars using May CPI-U",
    "Target wage at target initial year, August 2026 dollars using May CPI-U",
    "Source expected RL education category as of source initial year",
    "Target expected RL education category as of target initial year",
    "Source cognitive IM fraction as of source initial year",
    "Target cognitive IM fraction as of target initial year",
    "Source PC1 status evaluated at source initial year",
    "Target PC1 status evaluated at target initial year",
    "Target minus source PC1 status, each at its own initial year",
    "Target initial year minus source initial year",
    "Distinct source SOC-skill update years inside its common endpoint window",
    "Distinct target SOC-skill update years inside its common endpoint window",
    "Distinct source SOC update years across skills in the analysis window",
    "Distinct target SOC update years across skills in the analysis window",
    "Log real target wage minus log real source wage at respective initial years",
    "Log target education minus log source education at respective initial years",
    "Target minus source cognitive fraction at respective initial years"
  )
)
fwrite(dictionary, "data/derived/baseline_status_dictionary.csv")
lookup <- status[, .(soc_code, year, wage_nominal, wage_real, edu, cog, prestige,
                     status_pc1,status_pc1_raw)]
for (kind in c("adoption", "abandonment")) {
  path <- sprintf("data/derived/all_events_%s.rds", kind)
  d <- as.data.table(readRDS(path))
  before <- nrow(d)
  s <- copy(lookup)
  setnames(s, c("soc_code", "year", "wage_nominal", "wage_real", "edu", "cog", "status_pc1"),
           c("source", "source_year_start", "source_wage_nominal", "source_wage_real_2026_08",
             "source_edu", "source_cog", "status_source_pc1"))
  t <- copy(lookup)
  setnames(t, c("soc_code", "year", "wage_nominal", "wage_real", "edu", "cog", "status_pc1"),
           c("target", "target_year_start", "target_wage_nominal", "target_wage_real_2026_08",
             "target_edu", "target_cog", "status_target_pc1"))
  setnames(s,'prestige','source_prestige')
  setnames(t,'prestige','target_prestige')
  setnames(s,'status_pc1_raw','status_source_pc1_raw')
  setnames(t,'status_pc1_raw','status_target_pc1_raw')
  d <- merge(d, s, by = c("source", "source_year_start"), all.x = TRUE, sort = FALSE)
  d <- merge(d, t, by = c("target", "target_year_start"), all.x = TRUE, sort = FALSE)
  source_counts <- skill_counts[, .(source = soc_code, skill_name = skill,
                                    n_source_skill_measurements = n_skill_measurements)]
  target_counts <- skill_counts[, .(target = soc_code, skill_name = skill,
                                    n_target_skill_measurements = n_skill_measurements)]
  d <- merge(d, source_counts, by = c("source", "skill_name"), all.x = TRUE,
             sort = FALSE)
  d <- merge(d, target_counts, by = c("target", "skill_name"), all.x = TRUE,
             sort = FALSE)
  source_occupation_counts <- occupation_counts[,
    .(source = soc_code,
      n_source_occupation_measurement_years = n_occupation_measurement_years)]
  target_occupation_counts <- occupation_counts[,
    .(target = soc_code,
      n_target_occupation_measurement_years = n_occupation_measurement_years)]
  d <- merge(d, source_occupation_counts, by = "source", all.x = TRUE,
             sort = FALSE)
  d <- merge(d, target_occupation_counts, by = "target", all.x = TRUE,
             sort = FALSE)
  if (nrow(d) != before) stop("Status merge changed row count for ", kind)
  if (d[is.na(n_source_skill_measurements) |
        is.na(n_target_skill_measurements), .N])
    stop("A risk-set occupation-skill lacks a measurement count: ", kind)
  d[, `:=`(
    status_gap_pc1 = status_target_pc1 - status_source_pc1,
    status_gap_pc1_raw = status_target_pc1_raw - status_source_pc1_raw,
    status_year_gap = target_year_start - source_year_start,
    log_real_wage_gap = log(target_wage_real_2026_08) -
      log(source_wage_real_2026_08),
    log_edu_gap_baseline = log(target_edu) - log(source_edu),
    cog_gap_baseline = target_cog - source_cog
  )]
  for (i in seq_len(nrow(dictionary))) {
    if (dictionary$variable[i] %in% names(d))
      setattr(d[[dictionary$variable[i]]], "label", dictionary$label[i])
  }
  out <- sprintf("data/derived/all_events_%s_baseline_status.rds", kind)
  saveRDS(d, out)
  message(kind, ": ", format(nrow(d), big.mark = ","),
          " rows; complete status gaps ", round(100 * mean(!is.na(d$status_gap_pc1)), 1),
          "% -> ", out)
  rm(d)
  invisible(gc())
}
