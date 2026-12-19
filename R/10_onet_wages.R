# Normalize every locally downloaded national OEWS/OES workbook. The analysis
# uses 2010 onward; 2003-2009 remain in the source audit because their older
# SOC taxonomy has no safe crosswalk in this project.
# Run from analysis/onet: Rscript ../../R/10_onet_wages.R
library(data.table)
library(readxl)

bls_dir <- "data/raw/bls"
paths <- list.files(bls_dir, "^national_M[0-9]{4}_dl\\.xlsx$", full.names = TRUE)
years <- as.integer(sub(".*national_M([0-9]{4})_dl\\.xlsx$", "\\1", paths))
if (anyDuplicated(years)) stop("Duplicate BLS workbooks for a year")
setorder(files <- data.table(year = years, path = paths), year)
frozen_path <- "data/reference/bls_annual_wages_normalized_2003_2024.csv"
# Akamai currently blocks unattended retrieval of several historical BLS ZIPs.
# A clean clone therefore falls back to the versioned normalized public-data
# snapshot. When all workbooks are present, the full cleaning path below is
# used and reproduces that snapshot from the original files.
required_raw_years <- 2010:2024
use_frozen <- !all(required_raw_years %in% files$year)
if (use_frozen && !file.exists(frozen_path))
  stop("Incomplete BLS workbook series and missing frozen normalized input: ",
       frozen_path)

if (use_frozen) {
  message("Historical BLS workbooks incomplete; using versioned normalized input")
  panel <- fread(frozen_path)
  required_columns <- c("year", "source_soc", "wage", "soc_code",
                        "soc_regime", "match_status", "cpi_may",
                        "cpi_reference", "wage_2026_08")
  if (length(setdiff(required_columns, names(panel))) ||
      !all(required_raw_years %in% panel$year))
    stop("Invalid frozen BLS normalized input")
} else {
selected <- Sys.getenv("BLS_YEARS", "")
if (nzchar(selected)) {
  requested <- as.integer(strsplit(selected, ",", fixed = TRUE)[[1L]])
  if (anyNA(requested) || any(!requested %in% files$year))
    stop("BLS_YEARS must list downloaded years, separated by commas")
  files <- files[year %in% requested]
}

clean_soc <- function(x) gsub("[^0-9]", "", as.character(x))
read_bls <- function(path, year) {
  # BLS's older binary .xls files were distributed locally with an .xlsx name.
  # read_excel() dispatches by extension, so retry with the explicit xls reader.
  x <- tryCatch(read_excel(path, col_types = "text"),
                error = function(e) read_xls(path, col_types = "text"))
  x <- as.data.table(x)
  setnames(x, names(x), toupper(gsub("[ .]+", "_", names(x))))
  group_col <- intersect(c("OCC_GROUP", "O_GROUP", "GROUP"), names(x))[1L]
  if (!all(c("OCC_CODE", "A_MEDIAN") %in% names(x)))
    stop("Missing occupation or annual median wage: ", path)
  if ("AREA" %in% names(x)) x <- x[AREA %in% c("99", "US", "U.S.")]
  if ("NAICS" %in% names(x))
    x <- x[gsub("[^0-9]", "", NAICS) %in% c("0", "0000", "00000", "000000")]
  if (!is.na(group_col)) {
    group <- tolower(trimws(x[[group_col]]))
    x <- x[group %in% c("detail", "detailed") | is.na(group)]
  }
  x[, source_soc := clean_soc(OCC_CODE)]
  x <- x[nchar(source_soc) == 6L]
  x[, wage := suppressWarnings(as.numeric(gsub(",", "", A_MEDIAN)))]
  x <- x[!is.na(wage) & wage > 0]
  x <- unique(x[, .(year, source_soc, wage)])
  conflicting <- x[, .(n_values = uniqueN(wage)), by = source_soc][n_values > 1L]
  if (nrow(conflicting))
    stop("Conflicting national wages for ", year, ": ",
         paste(head(conflicting$source_soc, 8L), collapse = ", "))
  unique(x, by = "source_soc")
}
raw <- rbindlist(lapply(seq_len(nrow(files)), function(i) {
  message("Reading BLS ", files$year[i], ": ", basename(files$path[i]))
  read_bls(files$path[i], files$year[i])
}))

# Conservative 2010 to 2018 SOC correspondence. Hybrid 2010/2011 and
# 2019/2020 records enter only when their six-digit code is unchanged across
# both taxonomies; 2003-2009 have no validated bridge in this repository.
cw <- as.data.table(read_excel("data/crosswalk/soc_2010_to_2018_crosswalk.xlsx",
                               skip = 8, col_types = "text"))
cw <- unique(cw[, .(old = clean_soc(`2010 SOC Code`),
                     new = clean_soc(`2018 SOC Code`))])
cw <- cw[nchar(old) == 6L & nchar(new) == 6L]
cw[, n_new := uniqueN(new), by = old]
cw[, n_old := uniqueN(old), by = new]
cw <- cw[n_new == 1L & n_old == 1L, .(source_soc = old, soc_code = new)]
stable <- cw[source_soc == soc_code, source_soc]

old <- merge(raw[year >= 2012L & year <= 2018L], cw,
             by = "source_soc", all.x = TRUE)
hybrid <- copy(raw[year %in% c(2010L, 2011L, 2019L, 2020L)])
hybrid[, soc_code := fifelse(source_soc %in% stable, source_soc, NA_character_)]
recent <- copy(raw[year >= 2021L])
recent[, soc_code := source_soc]
early <- copy(raw[year < 2010L])
early[, soc_code := NA_character_]
panel <- rbindlist(list(early, old, hybrid, recent), fill = TRUE)
panel[, soc_regime := fcase(
  year < 2010L, "pre-2010-unmapped",
  year <= 2011L, "2010-2011-hybrid-identity-only",
  year <= 2018L, "2010-to-2018-one-to-one",
  year <= 2020L, "2019-2020-hybrid-identity-only",
  default = "2018-direct")]
panel[, match_status := fifelse(is.na(soc_code), "unmapped", "mapped")]
if (anyDuplicated(panel[match_status == "mapped"], by = c("year", "soc_code")))
  stop("Multiple BLS occupations map to the same SOC/year")
cpi_path <- "data/reference/bls_cpi_u_monthly_2026-08.csv"
if (!file.exists(cpi_path)) stop("Missing frozen CPI-U table: ", cpi_path,
                                 "; restore the deposited CPI-U input")
cpi <- fread(cpi_path)
if (any(cpi$series_id != "CUUR0000SA0") ||
    anyDuplicated(cpi, by = c("year", "month")))
  stop("Unexpected CPI-U reference series")
reference <- cpi[year == 2026L & month == 8L, cpi_u]
if (length(reference) != 1L || !is.finite(reference))
  stop("Missing August 2026 CPI-U reference value")
may_cpi <- cpi[month == 5L, .(year, cpi_may = cpi_u)]
panel <- merge(panel, may_cpi, by = "year", all.x = TRUE, sort = FALSE)
if (anyNA(panel$cpi_may)) stop("Missing May CPI-U for a downloaded OEWS year")
panel[, `:=`(cpi_reference = reference,
             wage_2026_08 = wage * reference / cpi_may)]
}
setorder(panel, year, source_soc)
summary <- panel[, .(source_occupations = .N,
                     mapped_occupations = sum(match_status == "mapped"),
                     median_wage = median(wage)), by = .(year, soc_regime)]
dir.create("data/derived", recursive = TRUE, showWarnings = FALSE)
saveRDS(panel, "data/derived/bls_annual_wages.rds")
fwrite(panel, "data/derived/bls_annual_wages.csv")
fwrite(summary, "data/derived/bls_annual_wage_coverage.csv")
print(summary)
message("Saved annual BLS wages and mapping audit in data/derived/")
