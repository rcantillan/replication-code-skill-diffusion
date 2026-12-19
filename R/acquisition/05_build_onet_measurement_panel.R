#!/usr/bin/env Rscript
# Rebuild dated O*NET Importance measurements from the verified release tables.
suppressPackageStartupMessages(library(data.table))
setDTthreads(2L)

args <- commandArgs(TRUE)
if ("--help" %in% args) {
  cat("Usage: Rscript --vanilla R/acquisition/05_build_onet_measurement_panel.R",
      "[--release-dir=PATH] [--output-dir=PATH]\n")
  quit(status=0)
}
if (any(!grepl("^--(release-dir|output-dir)=.+$", args))) stop("Unknown argument")
get_path <- function(name, default) {
  selected <- args[startsWith(args, paste0(name, "="))]
  if (length(selected) > 1L) stop("Repeated option: ", name)
  if (length(selected)) sub("^[^=]+=", "", selected) else default
}
input <- get_path("--release-dir", "output/source_audit/onet/releases")
output <- get_path("--output-dir", "output/source_audit/onet/measurements")
release_dirs <- list.dirs(input, recursive=FALSE, full.names=TRUE)
release_dirs <- release_dirs[grepl("^db_[0-9]+_[0-9]+", basename(release_dirs))]
release_dirs <- unique(normalizePath(release_dirs, mustWork = TRUE))
if (!length(release_dirs)) stop("No O*NET releases found in ", input)
release_number <- function(path) {
  bits <- strsplit(sub("^db_", "", basename(path)), "_")[[1L]]
  as.integer(bits[1L]) * 100L + as.integer(bits[2L])
}
setorderv <- data.table(folder = release_dirs, version = vapply(release_dirs, release_number, integer(1)))
setorderv[, text_suffix := grepl("_text$", basename(folder))]
setorder(setorderv, version, -text_suffix)
setorderv <- unique(setorderv, by = "version")
setorderv[, text_suffix := NULL]
older <- setorderv[version < 1501L]
if (nrow(older)) {
  message("Panel excludes ", nrow(older), " releases before O*NET 15.1: ",
          "they use an earlier occupational taxonomy.")
  setorderv <- setorderv[version >= 1501L]
}
if (!nrow(setorderv)) stop("No releases from O*NET 15.1 onward were found")
baseline_files <- c("Skills.txt", "Abilities.txt", "Knowledge.txt", "Work Activities.txt")
files_for_release <- function(version) {
  skill_files <- if (version >= 3003L)
    c("Essential Skills.txt", "Transferable Skills.txt") else "Skills.txt"
  c(skill_files, "Abilities.txt", "Knowledge.txt", "Work Activities.txt")
}

read_release_file <- function(folder, filename, version) {
  path <- file.path(folder, filename)
  if (!file.exists(path)) stop("Missing ", path)
  x <- fread(path, sep = "\t", quote = "", na.strings = c("NA", "n/a", "", "*"), showProgress = FALSE)
  required <- c("O*NET-SOC Code", "Element ID", "Element Name", "Scale ID", "Data Value", "Date", "Domain Source")
  if (!all(required %in% names(x))) stop("Unexpected columns in ", path)
  x <- x[`Scale ID` == "IM" & !is.na(`Data Value`) & !is.na(Date)]
  x[, .(occupation = `O*NET-SOC Code`, skill_id = `Element ID`,
        skill = `Element Name`, value = as.numeric(`Data Value`),
        date = Date, domain_source = `Domain Source`,
        taxonomy = if (version < 2501L) "O*NET-SOC 2010" else "O*NET-SOC 2019",
        source_file = filename, release = basename(folder), release_order = version)]
}

baseline_folder <- setorderv[version == 1501L, folder][1L]
if (is.na(baseline_folder)) {
  stop("O*NET 15.1 is required to fix the 161-element Skillscape vocabulary")
}
vocabulary <- unique(rbindlist(lapply(baseline_files, function(f) {
  read_release_file(baseline_folder, f, 1501L)[, .(skill_id, skill, source_file)]
})))
if (nrow(vocabulary) != 161L || uniqueN(vocabulary$skill_id) != 161L) {
  stop("O*NET 15.1 must contain exactly 161 distinct Element IDs across the four files")
}
message("Fixed Skillscape vocabulary: 161 Element IDs, ",
        uniqueN(vocabulary$skill), " distinct labels")

parts <- lapply(seq_len(nrow(setorderv)), function(i) {
  message("Reading ", basename(setorderv$folder[i]))
  files <- files_for_release(setorderv$version[i])
  release_rows <- rbindlist(lapply(files, function(f) {
    read_release_file(setorderv$folder[i], f, setorderv$version[i])
  }))
  if (setorderv$version[i] >= 3003L) {
    old_skill_ids <- vocabulary[source_file == "Skills.txt", skill_id]
    new_skill_ids <- unique(release_rows[
      source_file %in% c("Essential Skills.txt", "Transferable Skills.txt"), skill_id])
    if (!setequal(old_skill_ids, new_skill_ids))
      stop("The post-30.3 Skills split does not preserve the 35 historical Element IDs")
  }
  release_rows
})
panel <- rbindlist(parts)
extra_ids <- setdiff(unique(panel$skill_id), vocabulary$skill_id)
if (length(extra_ids)) message("Excluding ", length(extra_ids),
                               " later O*NET elements outside the fixed vocabulary")
panel <- panel[skill_id %in% vocabulary$skill_id]
panel[, date := as.IDate(paste0("01/", date), format = "%d/%m/%Y")]
if (anyNA(panel$date)) stop("Unparseable O*NET Date values")
panel[, year := as.integer(format(date, "%Y"))]

# A release carries earlier ratings forward. A correction under the same Date
# is recorded as a revision of that update, not counted as a new measurement.
key <- c("occupation", "taxonomy", "skill_id", "date")
setorder(panel, release_order)
panel <- panel[, .(skill = first(skill), value = first(value), year = first(year),
                   domain_source = first(domain_source), source_file = first(source_file),
                   first_release = first(release), last_release = last(release),
                   published_value_versions = uniqueN(value)), by = key]
setorder(panel, occupation, date, skill_id)
panel[, measurement := rleid(date), by = .(occupation, taxonomy)]
setcolorder(panel, c("occupation", "measurement", "date", "year", "skill_id",
                     "skill", "value", "taxonomy", "domain_source", "source_file",
                     "first_release", "last_release", "published_value_versions"))
stopifnot(!anyDuplicated(panel, by = key))
dir.create(output, recursive = TRUE, showWarnings = FALSE)
fwrite(vocabulary, file.path(output, "onet_skillscape_vocabulary.csv"))
saveRDS(panel, file.path(output, "onet_measurement_panel.rds"))
fwrite(panel, file.path(output, "onet_measurement_panel.csv"))
coverage <- panel[, .(n_measurements = uniqueN(date),
                      first_year = min(year), last_year = max(year)),
                  by = .(occupation, taxonomy, skill_id)]
fwrite(coverage, file.path(output, "onet_measurement_counts.csv"))
message("Saved ", format(nrow(panel), big.mark = ","), " distinct updates from ",
        nrow(setorderv), " O*NET releases")
message("Number of measurements per occupation-skill (within taxonomy):")
print(coverage[, .(occupation_skill_pairs = .N), by = n_measurements][order(n_measurements)])
message("Updates with later value revisions under the same Date: ",
        panel[published_value_versions > 1L, .N])
