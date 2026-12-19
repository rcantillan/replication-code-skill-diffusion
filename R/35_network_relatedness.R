#!/usr/bin/env Rscript
# Two-step skill-network propagation from first empirical specialization
# states. Focal requirement removed from both profiles before similarity.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value = TRUE)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
root <- si_repo_root(); tables <- si_output_dir(root, 'tables')
warning_log <- new.env(parent = emptyenv())
warning_log$rows <- list()
capture_warnings <- function(expr, flow, panel, stage) {
  withCallingHandlers(expr, warning = function(w) {
    warning_log$rows[[length(warning_log$rows) + 1L]] <- data.table(
      flow = flow, panel = panel, stage = stage,
      warning = conditionMessage(w))
  })
}
endpoints <- as.data.table(readRDS(si_input(root,
  'analysis/onet/data/derived/onet_rca_endpoints.rds')))
rca <- as.data.table(readRDS(si_input(root,
  'analysis/onet/data/derived/onet_rca_panel.rds')))
endpoints[, soc_code := as.character(soc_code)]
rca[, soc_code := as.character(soc_code)]
start <- merge(endpoints[, .(soc_code, skill, year = year_start)],
               rca[, .(soc_code, skill, year, rca)],
               by = c('soc_code', 'skill', 'year'))
if (nrow(start) != nrow(endpoints)) stop('Incomplete initial RCA states')
occupations <- sort(unique(start$soc_code))
skills <- sort(unique(start$skill))
M <- matrix(0, length(occupations), length(skills),
            dimnames = list(occupations, skills))
M[cbind(match(start$soc_code, occupations),
        match(start$skill, skills))] <- as.integer(start$rca > 1)
C <- crossprod(M)
prevalence <- diag(C)
denominator <- sqrt(outer(prevalence, prevalence))
P <- ifelse(denominator > 0, C / denominator, 0)
diag(P) <- 0
V <- M %*% P
dotV <- tcrossprod(V)
PV <- V %*% t(P)
normV <- rowSums(V^2)
normP <- rowSums(P^2)
rm(endpoints, rca, start, C, denominator); invisible(gc())

distance_for_chunk <- function(x) {
  i <- match(as.character(x$source), occupations)
  j <- match(as.character(x$target), occupations)
  s <- match(x$skill_name, skills)
  if (anyNA(i) || anyNA(j) || anyNA(s)) stop('Unmatched initial profile')
  a <- M[cbind(i, s)]; b <- M[cbind(j, s)]
  cross <- dotV[cbind(i, j)] - a * PV[cbind(j, s)] -
           b * PV[cbind(i, s)] + a*b*normP[s]
  norm_i <- normV[i] - 2*a*PV[cbind(i, s)] + a*normP[s]
  norm_j <- normV[j] - 2*b*PV[cbind(j, s)] + b*normP[s]
  # Zero-norm projected profiles have undefined cosine similarity. Treat
  # them as orthogonal (distance 1) and report their frequency below.
  distance <- rep(1, length(i))
  valid <- norm_i > 1e-12 & norm_j > 1e-12
  distance[valid] <- 1 - cross[valid] /
    sqrt(norm_i[valid] * norm_j[valid])
  clipped <- sum(distance < -1e-8 | distance > 2 + 1e-8)
  list(distance = pmin(2, pmax(0, distance)),
       degenerate = sum(!valid), clipped = clipped)
}

parts <- list(); audits <- list()
for (flow in c('adoption', 'abandonment')) {
  z <- si_read_flow(root, 'ONET', flow); spec <- z$spec
  d <- si_prepare_model(z$data, 'ONET', spec)
  z$data<-NULL;invisible(gc())
  d[, propagated_distance := NA_real_]
  chunk_size <- 250000L
  degenerate_dyads <- 0L; clipped_dyads <- 0L
  for (from in seq.int(1L, nrow(d), by = chunk_size)) {
    to <- min(nrow(d), from + chunk_size - 1L)
    chunk <- distance_for_chunk(d[from:to])
    set(d, i = from:to, j = 'propagated_distance',
        value = chunk$distance)
    degenerate_dyads <- degenerate_dyads + chunk$degenerate
    clipped_dyads <- clipped_dyads + chunk$clipped
  }
  if (any(!is.finite(d$propagated_distance)))
    stop('Nonfinite propagated profile distance')
  if (clipped_dyads > 0L)
    stop('Propagated cosine distance exceeded [0, 2] beyond rounding error')
  d[, propagated_relatedness := 1 - propagated_distance]
  baseline <- si_read_main_coefficients(root, 'ONET', flow)
  for (panel in c('A', 'B')) {
    panel_name <- panel
    m <- capture_warnings(
      si_fit(d, 'ONET', spec, panel, distance = 'propagated_relatedness',
             glm_iter = 100L),
      flow, panel, 'fit')
    baseline_n <- baseline[panel == panel_name, unique(n_observations)]
    if (length(baseline_n) != 1L || nobs(m) != baseline_n)
      stop('Alternative distance changed the model sample: ', flow, panel)
    parts[[paste(flow, panel)]] <- capture_warnings(
      si_coefficients(m, 'ONET', flow, panel,
                      'focal_out_two_step_network_distance'),
      flow, panel, 'coefficients')
    audits[[paste(flow, panel)]] <- data.table(
      flow = flow, panel = panel, complete_rows = nrow(d),
      model_rows = nobs(m),
      glm_iterations = m$iterations,
      glm_iteration_limit = 100L,
      degenerate_dyads = degenerate_dyads,
      clipped_dyads = clipped_dyads,
      distance_min = min(d$propagated_distance),
      distance_max = max(d$propagated_distance),
      dropped_controls = paste(sort(m$collin.var), collapse = '; '),
      correlation_with_main_distance =
        cor(d$propagated_distance, d$structural_distance),
      converged = m$convStatus)
    rm(m); invisible(gc())
  }
  rm(d, z); invisible(gc())
}
alternative <- rbindlist(parts)
main <- rbindlist(lapply(c('adoption', 'abandonment'), function(flow)
  si_read_main_coefficients(root, 'ONET', flow)))
status_terms <- '^pc1_(dummy|up|down):domain(Cognitive|Physical)$'
main <- main[grepl(status_terms, term),
             .(flow, panel, term, baseline_estimate = estimate,
               baseline_se = se, baseline_p = p,
               baseline_n = n_observations)]
alternative_status <- alternative[grepl(status_terms, term),
             .(flow, panel, term, network_estimate = estimate,
               network_se = se, network_p = p,
               network_n = n_observations)]
comparison <- merge(main, alternative_status,
                    by = c('flow', 'panel', 'term'), all = TRUE)
if (nrow(comparison) != 24L || anyNA(comparison) ||
    any(!is.finite(comparison$network_estimate)))
  stop('Baseline and network-distance status terms do not align')
comparison[, estimate_difference := network_estimate - baseline_estimate]
fwrite(alternative, file.path(tables, '09_network_distance_coefficients.csv'))
fwrite(comparison, file.path(tables, '09_status_comparison.csv'))
fwrite(rbindlist(audits), file.path(tables, '09_network_distance_audit.csv'))
warnings <- if (length(warning_log$rows)) rbindlist(warning_log$rows) else
  data.table(flow = character(), panel = character(), stage = character(),
             warning = character())
fwrite(warnings, file.path(tables, '09_model_warnings.csv'))
print(rbindlist(audits))
message('Captured model warnings: ', nrow(warnings))
message('SI stage 09 complete: ', tables)
