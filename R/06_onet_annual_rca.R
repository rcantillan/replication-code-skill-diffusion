# Build the O*NET RCA panel: one row per (six-digit SOC, skill, year) with
# RCA computed on the full cross-section available that year -- independent
# of which occupation-skill cells later qualify for the risk set.
#
# Also identifies each occupation-skill's actual first/last measured year
# (the SOC-level common window across the detailed codes that aggregate
# into it) -- the years 01a/01b will pull RCA at, for source and target
# alike. This is a separate, inspectable step, run once; 01a and 01b no
# longer rebuild any of it themselves.
#
# Run from analysis/onet:
#   Rscript R/06_onet_annual_rca.R
#
# Input:  data/derived/onet_measurement_panel.rds (from 00_build_measurement_panel.R)
#         data/crosswalk/2010_to_2019_Crosswalk.csv
# Output: data/derived/onet_rca_panel.rds      (soc_code, skill, year, v, a_js, b_s, rca)
#         data/derived/onet_rca_endpoints.rds  (soc_code, skill, year_start, year_end)
library(data.table)

panel_path     <- "data/derived/onet_measurement_panel.rds"
crosswalk_path <- "data/crosswalk/2010_to_2019_Crosswalk.csv"
max_year       <- as.integer(Sys.getenv("ONET_END_YEAR", "2024"))
min_year       <- as.integer(Sys.getenv("ONET_MIN_YEAR", "2010"))

if (!file.exists(panel_path)) stop("Build the measurement panel first: ", panel_path)
if (is.na(max_year)) stop("ONET_END_YEAR must be a four-digit year")
if (is.na(min_year) || min_year >= max_year)
  stop("ONET_MIN_YEAR must be a four-digit year before ONET_END_YEAR")
if (!file.exists(crosswalk_path)) stop("Missing O*NET crosswalk: ", crosswalk_path)

p <- as.data.table(readRDS(panel_path))
needed <- c("occupation", "skill_id", "skill", "date", "year", "value",
            "taxonomy", "domain_source")
if (!all(needed %in% names(p))) stop("Measurement panel has missing columns")
p <- p[year <= max_year]
p <- p[!grepl("Transition", domain_source, ignore.case = TRUE)]

# ==============================================================================
# Keep only exact one-to-one O*NET-SOC correspondences across taxonomies.
# ==============================================================================
message(">>> Harmonizing occupation codes across O*NET-SOC 2010/2019...")

cw <- fread(crosswalk_path)
old_col <- grep("2010.*Code|Code.*2010", names(cw), value = TRUE)[1L]
new_col <- grep("2019.*Code|Code.*2019", names(cw), value = TRUE)[1L]
if (is.na(old_col) || is.na(new_col)) stop("Crosswalk code columns not found")
cw <- unique(cw[, .(old = as.character(get(old_col)), new = as.character(get(new_col)))])
cw <- cw[!is.na(old) & !is.na(new)]
old_counts <- cw[, .(n_new = uniqueN(new)), by = old]
new_counts <- cw[, .(n_old = uniqueN(old)), by = new]
cw <- merge(merge(cw, old_counts, by = "old"), new_counts, by = "new")
cw <- cw[n_new == 1L & n_old == 1L, .(occupation = old, mapped_occupation = new)]
setnames(cw, "occupation", "old_occupation")
old <- merge(p[taxonomy == "O*NET-SOC 2010"], cw,
             by.x = "occupation", by.y = "old_occupation")
old[, occupation := mapped_occupation][, mapped_occupation := NULL]
recent <- p[taxonomy == "O*NET-SOC 2019"]
p <- rbindlist(list(old, recent), fill = TRUE)
p <- p[occupation %in% intersect(unique(old$occupation), unique(recent$occupation))]
if (!nrow(p)) stop("No occupations have a one-to-one cross-taxonomy match")
message(sprintf("    %s occupation-skill rows after harmonization", format(nrow(p), big.mark = ",")))

# One canonical label per Element ID, from its earliest appearance.
labels <- p[order(date), .SD[1L], by = skill_id][, .(skill_id, canonical_skill = skill)]
p <- merge(p, labels, by = "skill_id")
p[, skill := canonical_skill][, canonical_skill := NULL]

# ==============================================================================
# Annual grain: when a cell was updated more than once within the same
# year, keep the value in force at that year's end.
# ==============================================================================
message(">>> Collapsing to annual grain...")

setorder(p, occupation, skill_id, date)
p_year <- p[, .(value = last(value)), by = .(occupation, skill_id, skill, year)]
setorder(p_year, occupation, skill_id, year)

# Keep the complete history for as-of RCA values, but select risk-set endpoints
# only among updates inside the stated analysis window. Pre-2010 dates copied
# into release 15.1 do not form a complete historical RCA cross-section.
cell_first_years <- p_year[, .(first_year = first(year)),
                           by = .(occupation, skill_id)]
cell_years <- p_year[year >= min_year,
                     .(skill = first(skill), first_year = first(year),
                       last_year = last(year)),
                     by = .(occupation, skill_id)]
if (!nrow(cell_years)) stop("No measured updates in the analysis window")

# ==============================================================================
# Dense occupation-skill-year panel via last-observation-carried-forward,
# from each cell's own first appearance through max_year. Built from EVERY
# cell, whether or not it later has a genuine second update -- this is the
# full population RCA gets computed over.
# ==============================================================================
message(">>> Filling panel via last-observation-carried-forward...")

grid <- cell_first_years[, .(year = seq.int(max(first_year, min_year), max_year)),
                         by = .(occupation, skill_id)]
setkey(p_year, occupation, skill_id, year)
setkey(grid, occupation, skill_id, year)
dense <- p_year[grid, roll = TRUE, on = .(occupation, skill_id, year)]
if (anyNA(dense$value)) stop("LOCF left unfilled cells: check panel ordering")

# ==============================================================================
# Six-digit SOC aggregation, per year. Every detailed sub-code's value at a
# given year is now well-defined (LOCF), so the mean genuinely describes
# that year.
# ==============================================================================
dense[, soc_code := gsub("[^0-9]", "", sub("\\.[0-9]+$", "", occupation))]
soc_year <- dense[, .(v = mean(value)), by = .(soc_code, skill, year)]

# ==============================================================================
# RCA on the full cross-section available each year: every soc_code x skill
# cell measured that year enters total_occ / total_skill / total -- not
# only cells that will later turn out to have a valid start/end pair, and
# not pooled across cells that in fact belong to different years.
# ==============================================================================
message(">>> Computing RCA per year over the full cross-section...")

sums_occ   <- soc_year[, .(total_occ   = sum(v)), by = .(year, soc_code)]
sums_skill <- soc_year[, .(total_skill = sum(v)), by = .(year, skill)]
totals     <- soc_year[, .(total = sum(v)), by = year]
rca_panel  <- merge(soc_year,  sums_occ,   by = c("year", "soc_code"))
rca_panel  <- merge(rca_panel, sums_skill, by = c("year", "skill"))
rca_panel  <- merge(rca_panel, totals,     by = "year")
rca_panel[, `:=`(a_js = v / total_occ, b_s = total_skill / total)]
rca_panel[, rca := a_js / b_s]
rca_panel[, c("total_occ", "total_skill", "total") := NULL]
setkey(rca_panel, soc_code, skill, year)

message(sprintf(
  "    RCA panel: %s soc_code-skill-year cells, %d years (%d-%d), %d SOC codes, %d skills",
  format(nrow(rca_panel), big.mark = ","), uniqueN(rca_panel$year),
  min(rca_panel$year), max(rca_panel$year),
  uniqueN(rca_panel$soc_code), uniqueN(rca_panel$skill)))
if (uniqueN(rca_panel[year == min_year]$skill) != 160L)
  stop("The first RCA year lacks the complete 160-label vocabulary; raise ONET_MIN_YEAR")
message(sprintf("    Analysis window: %d-%d; occupations in first RCA year: %d of %d",
                min_year, max_year, uniqueN(rca_panel[year == min_year]$soc_code),
                uniqueN(rca_panel$soc_code)))
message(sprintf("    Occupations at baseline year (%d): %d",
                min(rca_panel$year), uniqueN(rca_panel[year == min(rca_panel$year)]$soc_code)))
message(sprintf("    Occupations at final year (%d):    %d",
                max(rca_panel$year), uniqueN(rca_panel[year == max(rca_panel$year)]$soc_code)))

# ==============================================================================
# Cells with a genuine second measurement in the analysis window can supply
# a start/end pair. Other detailed codes still contribute their carried
# values to the SOC average; audit their count rather than silently treating
# every component as remeasured.
# ==============================================================================
p_year[, soc_code := gsub("[^0-9]", "", sub("\\.[0-9]+$", "", occupation))]
component_updates <- p_year[, .(n_updates_in_window = uniqueN(year[year >= min_year])),
                            by = .(soc_code, occupation, skill)]
component_coverage <- component_updates[, .(
  detailed_codes = uniqueN(occupation),
  detailed_codes_with_two_updates = sum(n_updates_in_window >= 2L)
), by = .(soc_code, skill)]
cell_endpoints <- cell_years[last_year > first_year]
cell_endpoints[, soc_code := gsub("[^0-9]", "", sub("\\.[0-9]+$", "", occupation))]
soc_endpoints <- cell_endpoints[, .(year_start = max(first_year),
                                    year_end   = min(last_year)),
                                by = .(soc_code, skill)]
soc_endpoints <- soc_endpoints[year_end > year_start]
if (!nrow(soc_endpoints)) stop("No occupation-skill cell has a valid start/end window")
component_coverage <- merge(component_coverage, soc_endpoints[, .(soc_code, skill)],
                            by = c("soc_code", "skill"))
message(sprintf("    Eligible SOC-skill cells with a component lacking two updates: %d",
                component_coverage[detailed_codes_with_two_updates < detailed_codes, .N]))
message(sprintf("    Start/end pairs: %s soc_code-skill cells",
                format(nrow(soc_endpoints), big.mark = ",")))
message(sprintf("    Gap between first measurements (years), source vs. target audit:"))
print(summary(soc_endpoints$year_start))

dir.create("data/derived", recursive = TRUE, showWarnings = FALSE)
saveRDS(rca_panel,     "data/derived/onet_rca_panel.rds")
saveRDS(soc_endpoints, "data/derived/onet_rca_endpoints.rds")
fwrite(component_coverage, "data/derived/onet_soc_component_coverage.csv")
message("\nSaved: data/derived/onet_rca_panel.rds")
message("Saved: data/derived/onet_rca_endpoints.rds")
message("\n>>> 00b_build_rca_panel.R complete.")
