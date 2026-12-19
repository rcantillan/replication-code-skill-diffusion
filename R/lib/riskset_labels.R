# Attach readable labels to the RDS columns and export a plain-text data
# dictionary alongside each risk set. Call this immediately before saveRDS.
library(data.table)

label_riskset <- function(dt, flow, output_dir) {
  common <- c(
    source = "Source occupation (six-digit SOC code)",
    target = "Target occupation (six-digit SOC code)",
    source_year_start = "Source SOC-skill start year: latest first in-window update among eligible detailed codes",
    source_year_end = "Source SOC-skill end year: earliest last in-window update among eligible detailed codes",
    target_year_start = "Target SOC-skill start year: latest first in-window update among eligible detailed codes",
    target_year_end = "Target SOC-skill end year: earliest last in-window update among eligible detailed codes",
    delta_importance = "Target's final minus initial O*NET importance score",
    skill_name = "Canonical O*NET requirement name",
    domain = "Empirically inferred functional skill domain",
    structural_distance = "Cosine distance between initial RCA-specialization profiles",
    structural_relatedness = "Cosine similarity between initial RCA-specialization profiles (one minus structural_distance)",
    zero_overlap = "One if source and target share no initial RCA-specialized skills"
  )
  outcomes <- switch(flow,
    adoption = c(
      diffusion = "One if target's final RCA exceeds one, given initial RCA at or below one",
      diffusion_fixed_denom = "Adoption indicator using target's initial skill denominator at the final measurement"
    ),
    abandonment = c(
      abandonment = "One if target's final RCA is at or below one, given initial RCA above one for source and target",
      abandonment_fixed_denom = "Abandonment indicator using target's initial skill denominator at the final measurement"
    ),
    stop("Unknown risk-set flow: ", flow)
  )
  labels <- c(common, outcomes)
  missing <- setdiff(names(dt), names(labels))
  if (length(missing)) stop("Missing variable labels: ", paste(missing, collapse = ", "))
  for (name in names(dt)) setattr(dt[[name]], "label", unname(labels[[name]]))
  dictionary <- data.table(variable = names(dt), label = unname(labels[names(dt)]))
  fwrite(dictionary, file.path(output_dir, paste0(flow, "_riskset_dictionary.csv")))
  invisible(dt)
}
