# Shared paths and guards for the active longitudinal Supplementary Materials.
# Source from SI scripts; do not run this file as a standalone analysis.
suppressPackageStartupMessages(library(data.table))

si_systems <- function() {
  requested <- trimws(strsplit(Sys.getenv('SI_SYSTEMS', 'ONET,OOH'), ',', fixed=TRUE)[[1L]])
  if (!length(requested) || any(!requested %in% c('ONET','OOH')))
    stop('SI_SYSTEMS must contain ONET, OOH, or ONET,OOH')
  intersect(c('ONET','OOH'), requested)
}

si_output_root <- function(root) {
  selected <- Sys.getenv('SI_OUTPUT_ROOT', '')
  if (!nzchar(selected)) return(file.path(root,'output','si'))
  if (grepl('^/',selected)) selected else file.path(root,selected)
}

si_repo_root <- function() {
  script_arg <- grep('^--file=', commandArgs(FALSE), value = TRUE)
  if (length(script_arg) != 1L) stop('Run an SI script with Rscript --vanilla.')
  script <- normalizePath(sub('^--file=', '', script_arg), mustWork = TRUE)
  normalizePath(file.path(dirname(script), '..'), mustWork = TRUE)
}

si_input <- function(root, path) {
  full <- file.path(root, path)
  if (startsWith(path, 'output/si/')) {
    candidate <- file.path(si_output_root(root), substring(path, nchar('output/si/')+1L))
    if (file.exists(candidate)) full <- candidate
  }
  if (!file.exists(full)) stop('Missing longitudinal input: ', full)
  if(grepl('^(analysis/(onet|ooh)/output/models/baseline_status/model_|output/status_0_100/models/)',path) &&
     exists('si_compact_model_path',mode='function'))
    full<-si_compact_model_path(full)
  full
}

si_output_dir <- function(root, kind = c('tables', 'figures')) {
  kind <- match.arg(kind)
  full <- file.path(si_output_root(root), kind)
  dir.create(full, showWarnings = FALSE, recursive = TRUE)
  full
}

# Simulation scripts keep pilot and final outputs apart. A small pilot run is
# the default; the final replication must explicitly request SI_MODE=final.
si_simulation_config <- function() {
  mode <- Sys.getenv('SI_MODE', 'pilot')
  if (!mode %in% c('pilot', 'final'))
    stop('SI_MODE must be pilot or final')
  default_reps <- if (mode == 'pilot') 5L else 1000L
  reps <- as.integer(Sys.getenv('SI_REPS', as.character(default_reps)))
  if (is.na(reps) || reps < 1L) stop('SI_REPS must be a positive integer')
  seed <- as.integer(Sys.getenv('SI_SEED', '20260924'))
  if (is.na(seed)) stop('SI_SEED must be an integer')
  list(mode = mode, reps = reps,
       seed = seed)
}

si_simulation_dir <- function(root, kind = c('tables', 'figures')) {
  kind <- match.arg(kind)
  mode <- si_simulation_config()$mode
  full <- file.path(si_output_root(root), mode, kind)
  dir.create(full, showWarnings = FALSE, recursive = TRUE)
  full
}

si_assert_columns <- function(x, expected, name) {
  missing <- setdiff(expected, names(x))
  if (length(missing)) stop(name, ' lacks: ', paste(missing, collapse = ', '))
  invisible(TRUE)
}
