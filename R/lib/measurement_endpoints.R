# Load the RCA panel and start/end years already built by
# R/00b_build_rca_panel.R, and return the RCA at each occupation-skill's
# actual first and last measured year.
#
# This function does not build the RCA panel itself -- RCA construction is
# a separate, independent, inspectable step (run R/00b_build_rca_panel.R
# first; see analysis/onet/README.md), run once, rather than redone from
# scratch inside both 01a and 01b.
#
# Input:  data/derived/onet_rca_panel.rds     (soc_code, skill, year, v, a_js, b_s, rca)
#         data/derived/onet_rca_endpoints.rds (soc_code, skill, year_start, year_end)
# Output: list(start, end, coverage) -- start/end each have columns:
#         soc_code, skill, v, a_js, b_s, rca, year.
library(data.table)

load_measurement_endpoints <- function(
    panel_path     = "data/derived/onet_rca_panel.rds",
    endpoints_path = "data/derived/onet_rca_endpoints.rds") {
  if (!file.exists(panel_path))
    stop("Missing ", panel_path, " -- run R/00b_build_rca_panel.R first")
  if (!file.exists(endpoints_path))
    stop("Missing ", endpoints_path, " -- run R/00b_build_rca_panel.R first")

  rca_panel     <- as.data.table(readRDS(panel_path))
  soc_endpoints <- as.data.table(readRDS(endpoints_path))
  setkey(rca_panel, soc_code, skill, year)

  # Pull the already-computed RCA row at exactly year_start / year_end -- no
  # recomputation, no separate restricted denominator.
  start <- merge(soc_endpoints[, .(soc_code, skill, year = year_start)],
                rca_panel, by = c("soc_code", "skill", "year"))
  end   <- merge(soc_endpoints[, .(soc_code, skill, year = year_end)],
                rca_panel, by = c("soc_code", "skill", "year"))

  if (nrow(start) != nrow(soc_endpoints) || nrow(end) != nrow(soc_endpoints))
    stop("An endpoint year is missing from the annual RCA panel")

  if (anyDuplicated(start, by = c("soc_code", "skill")) ||
      anyDuplicated(end,   by = c("soc_code", "skill"))) stop("Duplicate endpoint cells")

  list(start = start[, .(soc_code, skill, v, a_js, b_s, rca, year)],
       end   = end[,   .(soc_code, skill, v, a_js, b_s, rca, year)],
       coverage = list(occupations = uniqueN(soc_endpoints$soc_code),
                       skills      = uniqueN(soc_endpoints$skill)))
}
