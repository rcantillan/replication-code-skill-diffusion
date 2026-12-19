#!/usr/bin/env Rscript
# OOH-native status at each profile's first distinct Important Qualities
# measurement. Requires the longitudinal OOH corpus (Summary and Pay tables)
# for every required year. A 2015-only corpus is deliberately rejected.
# Run from analysis/ooh after 30_build_ooh_measurement_risksets.R. Pass
# --corpus-dir=/path/to/ooh_full_corpus for an existing all-year extraction.

suppressPackageStartupMessages(library(data.table))
source('../../R/lib/status_scale.R')

data_dir <- "data/derived/ooh_longitudinal"
corpus_dir <- "output/tables/ooh_full_corpus"
cpi_path <- "../onet/data/reference/bls_cpi_u_monthly_2026-08.csv"
for (arg in commandArgs(trailingOnly = TRUE)) {
  if (startsWith(arg, "--corpus-dir="))
    corpus_dir <- sub("^--corpus-dir=", "", arg)
}
corpus_dir <- normalizePath(corpus_dir, winslash = "/", mustWork = TRUE)
required <- c(file.path(data_dir, "04_endpoint_states.csv"),
              file.path(data_dir, "05_adoption_riskset.rds"),
              file.path(data_dir, "05_abandonment_riskset.rds"),
              file.path(corpus_dir, "07_table_cells.csv"),
              file.path(corpus_dir, "04_tabs.csv"), cpi_path)
if (any(!file.exists(required)))
  stop("Missing status input: ", paste(required[!file.exists(required)],
                                       collapse = ", "))

normalise_profile_id <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}
extract_first_dollar <- function(x) {
  x[is.na(x)] <- ""
  hit <- regmatches(x, regexpr("\\$[0-9,]+(?:\\.[0-9]+)?", x,
                                perl = TRUE))
  value <- suppressWarnings(as.numeric(gsub("[$,]", "", hit)))
  value[!nzchar(hit)] <- NA_real_
  value
}
extract_pay_year <- function(x) {
  x[is.na(x)] <- ""
  hit <- regmatches(x, regexpr("\\bMay[[:space:]]+20[0-9]{2}\\b", x,
                                perl = TRUE, ignore.case = TRUE))
  out <- suppressWarnings(as.integer(sub(".*(20[0-9]{2}).*", "\\1", hit)))
  out[!nzchar(hit)] <- NA_integer_
  out
}
education_levels_from_text <- function(x) {
  x <- tolower(x)
  values <- numeric()
  add <- function(test, value) if (isTRUE(test)) values <<- c(values, value)
  add(grepl("less than (a )?high school|no formal education|no specific education", x), 10)
  add(grepl("high school diploma|high school education|diploma or equivalent", x), 12)
  add(grepl("some college|postsecondary classes", x), 13)
  add(grepl("postsecondary (certificate|non.?degree)|vocational (school|program|training)|trade school", x), 13)
  add(grepl("associate.?s degree|associate degree", x), 14)
  add(grepl("bachelor.?s degree|bachelor degree", x), 16)
  add(grepl("master.?s degree|master degree", x), 18)
  add(grepl("doctoral degree|doctorate|ph\\.?d\\.?|professional degree", x), 20)
  if (!length(values)) return(NA_real_)
  mean(unique(values))
}

states <- fread(required[1L])
needed <- unique(states[, .(profile_id, year = year_start)])
if (anyDuplicated(needed, by = c("profile_id", "year")))
  stop("Duplicate profile-year needed for status")
long <- as.data.table(readRDS(file.path(data_dir,
  "03_profile_measurement_construct_panel.rds")))
first_lists <- long[measurement == 1L & !is.na(domain), .(
  n_present_classified = sum(present),
  n_cognitive = sum(present[domain == "Cognitive"])
), by = profile_id]
first_lists[, cog_ooh := fifelse(n_present_classified > 0L,
                                n_cognitive / n_present_classified, NA_real_)]

cells <- fread(file.path(corpus_dir, "07_table_cells.csv"),
               select = c("profile_id", "target_year", "table_id",
                          "row_index", "col_index", "cell_text"))
cells <- cells[grepl("^tab-1_table_", table_id) &
                 row_index %in% 1:4 & col_index == 1L]
cells[, profile_id := normalise_profile_id(profile_id)]
pay_tables <- cells[row_index == 1L & grepl("\\$[0-9]", cell_text),
                    .(table_id = first(table_id)),
                  by = .(profile_id, target_year)]
cells <- cells[pay_tables, on = .(profile_id, target_year, table_id),
               nomatch = 0L]
if (anyDuplicated(cells, by = c("profile_id", "target_year", "row_index")))
  stop("Multiple Summary-table cells for the same profile/year/row")
summary <- dcast(cells[, .(profile_id, year = target_year,
                           row_index, cell_text)],
                 profile_id + year ~ row_index, value.var = "cell_text")
for (j in as.character(1:4)) if (!j %in% names(summary))
  set(summary, j = j, value = NA_character_)
setnames(summary, as.character(1:4),
         c("pay_text", "education_text", "experience_text", "training_text"))
summary[, annual_pay_nominal := extract_first_dollar(pay_text)]
summary[grepl("per hour", pay_text, ignore.case = TRUE) &
          !grepl("per year", pay_text, ignore.case = TRUE),
        annual_pay_nominal := annual_pay_nominal * 2080]
summary[, education_years := fcase(
  grepl("less than high school", education_text, ignore.case = TRUE), 10,
  grepl("high school diploma", education_text, ignore.case = TRUE), 12,
  grepl("some college", education_text, ignore.case = TRUE), 13,
  grepl("postsecondary non.?degree", education_text, ignore.case = TRUE), 13,
  grepl("associate", education_text, ignore.case = TRUE), 14,
  grepl("bachelor", education_text, ignore.case = TRUE), 16,
  grepl("master", education_text, ignore.case = TRUE), 18,
  grepl("doctoral|professional degree", education_text, ignore.case = TRUE), 20,
  default = NA_real_
)]

tabs <- fread(file.path(corpus_dir, "04_tabs.csv"),
              select = c("profile_id", "target_year", "tab_label", "tab_text"))
tabs[, `:=`(profile_id = normalise_profile_id(profile_id),
           year = target_year)]
pay_tabs <- tabs[grepl("^Pay$", tab_label, ignore.case = TRUE),
                 .(pay_reference_year = extract_pay_year(
                   paste(tab_text, collapse = " "))),
               by = .(profile_id, year)]
how_to <- tabs[grepl("how to become", tab_label, ignore.case = TRUE),
               .(education_years_text = education_levels_from_text(
                 paste(tab_text, collapse = " "))),
             by = .(profile_id, year)]
summary[pay_tabs, on = .(profile_id, year),
        pay_reference_year := i.pay_reference_year]
summary[how_to, on = .(profile_id, year),
        education_years_text := i.education_years_text]
summary[is.na(education_years), education_years := education_years_text]

cpi <- fread(cpi_path)
cpi_ref <- cpi[year == 2026L & month == 8L, cpi_u]
if (length(cpi_ref) != 1L) stop("Missing August 2026 CPI reference")
cpi_may <- cpi[month == 5L, .(pay_reference_year = year, cpi_may = cpi_u)]
summary[cpi_may, on = "pay_reference_year", cpi_may := i.cpi_may]
summary[, annual_pay_real_2026_08 :=
          annual_pay_nominal * cpi_ref / cpi_may]

status <- merge(needed, summary, by = c("profile_id", "year"), all.x = TRUE)
status[first_lists, on = "profile_id", `:=`(
  n_present_classified = i.n_present_classified,
  n_cognitive = i.n_cognitive, cog_ooh = i.cog_ooh)]
status[, `:=`(log_real_pay = log(annual_pay_real_2026_08),
             log_education = log(education_years),
             pay_reference_lag = year - pay_reference_year)]
if (status[!is.na(pay_reference_lag) & pay_reference_lag < 0L, .N])
  stop("An OOH Pay tab cites a wage year after its archived profile year")
fwrite(status[, .(profile_id, year, pay_text, annual_pay_nominal,
                  pay_reference_year, pay_reference_lag, cpi_may,
                  annual_pay_real_2026_08)],
       file.path(data_dir, "10_ooh_pay_provenance.csv"))
prestige <- fread('../../data/reference/siops/ooh_prestige.csv')
stopifnot(!anyDuplicated(prestige,by=c('profile_id','year')),
          all(prestige$prestige_measure=='SIOPS08_Treiman'))
status <- merge(status,prestige[,.(profile_id,year,prestige)],
                by=c('profile_id','year'),all.x=TRUE)
status[, prestige_measure := 'SIOPS08_Treiman']
status[, complete := is.finite(log_real_pay) &
         is.finite(log_education) & is.finite(cog_ooh)]
if(status[complete & !is.finite(prestige),.N]) stop('Missing SIOPS for a reference OOH profile')
coverage <- status[, .(needed_profiles = .N,
                       summary_available = sum(!is.na(pay_text)),
                       pay_reference_year_available =
                         sum(!is.na(pay_reference_year)),
                       pay_available = sum(is.finite(log_real_pay)),
                       education_available = sum(is.finite(log_education)),
                       cognitive_available = sum(is.finite(cog_ooh)),
                       complete = sum(complete)), by = year][order(year)]
fwrite(coverage, file.path(data_dir, "08_status_coverage.csv"))
fwrite(status[complete == FALSE], file.path(data_dir,
                                           "09_status_missing.csv"))
print(coverage)

# OOH's locally cached full-corpus tables currently contain only 2015. A PCA
# on that subset would silently substitute the old cross-section for the new
# first-measurement design. Fail before fitting or exporting enriched risk sets.
if (status[complete == TRUE, .N] < 100L ||
    status[, mean(complete)] < 0.75 ||
    status[complete == TRUE, uniqueN(year)] < 2L) {
  stop("Insufficient first-measurement OOH status coverage in ", corpus_dir,
       ". Supply the all-year OOH extraction with --corpus-dir=, ",
       "or download/parse 2012–2026. ",
       "See data/derived/ooh_longitudinal/08_status_coverage.csv")
}

fit <- prcomp(status[complete == TRUE,
                     .(log_real_pay, log_education, prestige)],
              center = TRUE, scale. = TRUE)
orientation <- if (fit$rotation["log_real_pay", 1L] < 0) -1 else 1
status[complete == TRUE, status_pc1 :=
         orientation * predict(fit, .SD)[, 1L],
       .SDcols = c("log_real_pay", "log_education", "prestige")]
if (any(orientation * fit$rotation[, 1L] <= 0))
  warning("OOH status PC1 does not load positively on every component")
status[, status_pc1_raw := status_pc1]
pc1_scale <- pc1_scale_parameters(status$status_pc1_raw)
status_units <- Sys.getenv('STATUS_INTERNAL_UNITS', '0_100')
if (!status_units %in% c('native','0_100')) stop('Invalid STATUS_INTERNAL_UNITS')
if (status_units == '0_100')
  status[, status_pc1 := pc1_to_0_100(status_pc1_raw,pc1_scale)]
fwrite(as.data.table(pc1_scale),file.path(data_dir,'status_pc1_0_100_scale.csv'))
fwrite(data.table(variable = rownames(fit$rotation),
                  loading_pc1 = orientation * fit$rotation[, 1L],
                  center = fit$center, scale = fit$scale,
                  variance_explained_pc1 =
                    fit$sdev[1L]^2 / sum(fit$sdev^2)),
       file.path(data_dir, "11_status_pca_loadings.csv"))
fwrite(status, file.path(data_dir, "12_first_measurement_status.csv"))

lookup <- status[, .(profile_id, year, status_pc1, annual_pay_nominal,
                     annual_pay_real_2026_08, pay_reference_year,
                     education_years, cog_ooh,prestige,status_pc1_raw)]
for (kind in c("adoption", "abandonment")) {
  x <- as.data.table(readRDS(file.path(data_dir,
                                    sprintf("05_%s_riskset.rds", kind))))
  n_before <- nrow(x)
  s <- copy(lookup)
  setnames(s, c("profile_id", "year", "status_pc1"),
           c("source", "source_year_start", "status_source_pc1"))
  setnames(s, setdiff(names(s), c("source", "source_year_start",
                                  "status_source_pc1")),
           paste0("source_", setdiff(names(s), c("source",
                                               "source_year_start",
                                               "status_source_pc1"))))
  t <- copy(lookup)
  setnames(t, c("profile_id", "year", "status_pc1"),
           c("target", "target_year_start", "status_target_pc1"))
  setnames(t, setdiff(names(t), c("target", "target_year_start",
                                  "status_target_pc1")),
           paste0("target_", setdiff(names(t), c("target",
                                               "target_year_start",
                                               "status_target_pc1"))))
  setnames(s,'source_status_pc1_raw','status_source_pc1_raw')
  setnames(t,'target_status_pc1_raw','status_target_pc1_raw')
  x <- merge(x, s, by = c("source", "source_year_start"), all.x = TRUE)
  x <- merge(x, t, by = c("target", "target_year_start"), all.x = TRUE)
  if (nrow(x) != n_before) stop("Status join changed risk-set row count")
  x[, `:=`(status_gap_pc1 = status_target_pc1 - status_source_pc1,
           status_gap_pc1_raw = status_target_pc1_raw - status_source_pc1_raw,
           status_year_gap = target_year_start - source_year_start)]
  saveRDS(x, file.path(data_dir,
                       sprintf("12_%s_baseline_status.rds", kind)))
  message(kind, ": ", sum(is.finite(x$status_gap_pc1)), "/", nrow(x),
          " dyads with complete first-measurement status")
}
