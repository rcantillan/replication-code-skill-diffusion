# Compare observed O*NET rating dates with the official longitudinal update
# register. This checks update timing without using changes in Importance.
# Run from analysis/onet after 00_build_measurement_panel.R.
library(data.table)
library(readxl)

panel_path <- "data/derived/onet_measurement_panel.rds"
reference_path <- "data/reference/Longitudinal_Data_Updates_2026-08.xlsx"
crosswalk_path <- "data/crosswalk/2010_to_2019_Crosswalk.csv"
for (path in c(panel_path, reference_path, crosswalk_path)) {
  if (!file.exists(path)) stop("Missing audit input: ", path)
}

categories <- c("Skills", "Abilities", "Knowledge", "Generalized Work Activities")
read_updates <- function(category) {
  sheet <- as.data.table(read_excel(reference_path, sheet = category,
                                    col_types = "text"))
  required <- c("O*NET-SOC Code", "Current Date", "Current Database",
                "O*NET-SOC Code used in Current Database")
  if (!all(required %in% names(sheet))) stop("Unexpected official sheet: ", category)
  parts <- lapply(0:4, function(i) {
    date_col <- if (i == 0L) "Current Date" else paste("Previous Date", i)
    db_col <- if (i == 0L) "Current Database" else paste("Previous Database", i)
    code_col <- if (i == 0L) "O*NET-SOC Code used in Current Database" else
      paste("O*NET-SOC Code used in Previous Database", i)
    if (!all(c(date_col, db_col, code_col) %in% names(sheet)))
      stop("Missing update columns in official sheet: ", category)
    sheet[, .(category = category, current_code = `O*NET-SOC Code`,
              historical_code = get(code_col), date = get(date_col),
              official_database = get(db_col), update_order = i)]
  })
  result <- rbindlist(parts)[!is.na(date) & nzchar(date)]
  if (anyNA(as.IDate(paste0("01/", result$date), format = "%d/%m/%Y")))
    stop("Unparseable official update date in ", category)
  result
}
official <- rbindlist(lapply(categories, read_updates))
if (anyDuplicated(official, by = c("category", "current_code", "date")))
  stop("Duplicate occupation/category/date in official update register")

# Mirror the one-to-one crosswalk and occupational intersection in 00b.
cw <- fread(crosswalk_path)
old_col <- grep("2010.*Code|Code.*2010", names(cw), value = TRUE)[1L]
new_col <- grep("2019.*Code|Code.*2019", names(cw), value = TRUE)[1L]
if (is.na(old_col) || is.na(new_col)) stop("Crosswalk code columns not found")
cw <- unique(cw[, .(old = as.character(get(old_col)),
                     new = as.character(get(new_col)))])
cw <- cw[!is.na(old) & !is.na(new)]
cw[, n_new := uniqueN(new), by = old]
cw[, n_old := uniqueN(old), by = new]
cw <- cw[n_new == 1L & n_old == 1L, .(occupation = old, current_code = new)]

panel <- as.data.table(readRDS(panel_path))
required_panel <- c("occupation", "taxonomy", "source_file", "date",
                    "skill_id", "value", "first_release")
if (!all(required_panel %in% names(panel)))
  stop("Measurement panel lacks required audit columns")
panel <- panel[!grepl("Transition", domain_source, ignore.case = TRUE)]
panel[, category := fcase(
  source_file %in% c("Skills.txt", "Essential Skills.txt",
                     "Transferable Skills.txt"), "Skills",
  source_file == "Abilities.txt", "Abilities",
  source_file == "Knowledge.txt", "Knowledge",
  source_file == "Work Activities.txt", "Generalized Work Activities",
  default = NA_character_)]
if (anyNA(panel$category)) stop("Unmapped O*NET source_file in measurement panel")
old <- merge(panel[taxonomy == "O*NET-SOC 2010"], cw, by = "occupation")
recent <- copy(panel[taxonomy == "O*NET-SOC 2019"])
recent[, current_code := occupation]
panel <- rbindlist(list(old, recent), fill = TRUE)
panel <- panel[current_code %in% intersect(unique(old$current_code),
                                           unique(recent$current_code))]
if (!nrow(panel)) stop("No one-to-one occupations spanning both taxonomies")
panel[, date := format(as.IDate(date), "%m/%Y")]
observed <- panel[, .(n_skill_elements = uniqueN(skill_id),
                      n_rating_rows = .N,
                      first_seen_release = first(first_release)),
                  by = .(category, current_code, date)]

audit <- merge(observed, official,
               by = c("category", "current_code", "date"), all.x = TRUE,
               sort = FALSE)
if (nrow(audit) != nrow(observed)) stop("Official join expanded audit rows")
audit[, year := as.integer(sub(".*/", "", date))]
audit[, status := fifelse(is.na(official_database),
                          "not_listed_in_official_register", "confirmed")]
setcolorder(audit, c("category", "current_code", "date", "year", "status",
                     "n_skill_elements", "n_rating_rows", "first_seen_release",
                     "historical_code", "official_database", "update_order"))
setorder(audit, category, current_code, year, date)
summary <- audit[, .(occupation_category_updates = .N,
                     occupation_codes = uniqueN(current_code)),
                 by = .(category, year, status)]
setorder(summary, category, year, status)

dir.create("data/derived", recursive = TRUE, showWarnings = FALSE)
fwrite(audit, "data/derived/onet_official_update_audit.csv")
fwrite(summary, "data/derived/onet_official_update_summary.csv")
fwrite(official, "data/derived/onet_official_update_reference.csv")
message(sprintf("Officially confirmed occupation/category/date updates: %s / %s (%.2f%%)",
                format(audit[status == "confirmed", .N], big.mark = ","),
                format(nrow(audit), big.mark = ","),
                100 * audit[status == "confirmed", .N] / nrow(audit)))
message("Unlisted observations by category and year:")
print(summary[status != "confirmed"])
message("Detailed audit: data/derived/onet_official_update_audit.csv")
if (audit[year >= 2012L & status != "confirmed", .N]) {
  stop("Recent measured updates missing from the pinned official register; inspect audit CSV")
}
