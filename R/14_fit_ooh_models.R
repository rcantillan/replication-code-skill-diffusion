#!/usr/bin/env Rscript
# OOH analogue of analysis/onet/R/05_baseline_status_models.R.
# Run from analysis/ooh after 31_build_ooh_first_measurement_status.R.

suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})

data_dir <- "data/derived/ooh_longitudinal"
model_dir <- "output/models/baseline_status"
table_dir <- "output/tables/baseline_status"
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)

audits <- list()
for (kind in c("adoption", "abandonment")) {
  path <- file.path(data_dir,
                    sprintf("12_%s_baseline_status.rds", kind))
  if (!file.exists(path))
    stop("Missing OOH baseline-status risk set: ", path,
         ". Run R/31_build_ooh_first_measurement_status.R first.")
  x <- as.data.table(readRDS(path))
  required <- c("event", "source", "target", "canonical_label", "domain",
                "bicm_relatedness_loo", "status_gap_pc1",
                "source_year_start", "target_year_start",
                "n_source_skill_measurements",
                "n_target_skill_measurements")
  if (length(setdiff(required, names(x))))
    stop("Missing model variables: ",
         paste(setdiff(required, names(x)), collapse = ", "))
  before <- nrow(x)
  unclassified <- x[is.na(domain), .N]
  x <- x[complete.cases(x[, ..required])]
  if (!nrow(x) || x[source_year_start > target_year_start, .N])
    stop("No complete valid observations for ", kind)
  x[, domain := factor(domain, levels = c("Cognitive", "Physical"))]
  x[, `:=`(pc1_dummy = as.integer(status_gap_pc1 > 0),
           pc1_up = pmax(0, status_gap_pc1),
           pc1_down = pmin(0, status_gap_pc1))]
  # OOH measures every construct when the Important Qualities list is updated.
  # Thus a profile's skill and occupation measurement counts are identical;
  # adding both copies to the same formula would be redundant.
  formula_m <- event ~
    (pc1_dummy + pc1_up + pc1_down + bicm_relatedness_loo):domain +
    factor(source_year_start) + factor(target_year_start) +
    factor(n_source_skill_measurements) +
    factor(n_target_skill_measurements)
  tabs <- list()
  for (panel in c("A", "B")) {
    fe <- if (panel == "A") c("source", "canonical_label") else
      c("target", "canonical_label")
    message(kind, " panel ", panel, ": ", format(nrow(x), big.mark = ","),
            " complete rows; FE ", paste(fe, collapse = " + "))
    model <- feglm(formula_m, data = x, family = binomial("cloglog"),
                   fixef = fe, cluster = c("source", "target",
                                           "canonical_label"),
                   mem.clean = TRUE, nthreads = 2, lean = FALSE,
                   glm.iter = 500)
    if (!isTRUE(model$convStatus))
      stop("OOH ", kind, " panel ", panel, " failed to converge")
    saveRDS(model, file.path(model_dir,
                             sprintf("model_%s_panel%s.rds", kind, panel)))
    tab <- as.data.table(model$coeftable, keep.rownames = "term")
    tab[, `:=`(event = kind, panel = panel,
               fixed_effects = paste(fe, collapse = "+"),
               n_observations = nobs(model))]
    tabs[[panel]] <- tab
    audits[[paste(kind, panel)]] <- data.table(
      event = kind, panel = panel, input_rows = before,
      unclassified_rows = unclassified, complete_rows = nrow(x),
      model_rows = nobs(model), converged = model$convStatus,
      iterations = model$iterations,
      vcov_min_eigenvalue = min(eigen(vcov(model), symmetric = TRUE,
                                      only.values = TRUE)$values))
    rm(model)
    invisible(gc())
  }
  fwrite(rbindlist(tabs), file.path(table_dir,
                                   sprintf("coefs_%s.csv", kind)))
  rm(x)
  invisible(gc())
}
fwrite(rbindlist(audits), file.path(table_dir, "model_audit.csv"))
message("OOH first-measurement models complete")
