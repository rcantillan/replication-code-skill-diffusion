# Build the dyadic ADOPTION risk set from the start and end of each SOC-skill's
# common measured window. Years refer to the ratings' Date
# field, not to the publication year of the database release.
# Input:  data/derived/onet_rca_panel.rds and onet_rca_endpoints.rds
# Output: data/derived/all_events_adoption.rds
# Downstream scripts 02a/02b retain their existing input schema; this script
# adds target_year_start/target_year_end for the target and
# source_year_start/source_year_end for the source. Each pair comes from that
# occupation-skill's first and last measured updates, respectively.

library(data.table)
library(Matrix)
library(progress)
library(igraph)
library(lsa)

output_data_dir <- "data/derived"
dir.create(output_data_dir, showWarnings = FALSE, recursive = TRUE)

# ==============================================================================
# RCA at each occupation-skill's actual first and last measured year -- from
# the panel already built by R/00b_build_rca_panel.R (run that first).
# ==============================================================================
source("../../R/lib/measurement_endpoints.R")
endpoint_data <- load_measurement_endpoints()
rca_start <- endpoint_data$start
rca_end <- endpoint_data$end
message(sprintf("Endpoint panel: %d occupations, %d skills",
                endpoint_data$coverage$occupations,
                endpoint_data$coverage$skills))
rm(endpoint_data)

# ==============================================================================
# Keep occupations represented at both endpoints
# ==============================================================================
message("\n>>> Occupations present at both endpoints...")

in_both <- intersect(unique(rca_start$soc_code), unique(rca_end$soc_code))
message(sprintf("  Start: %d | End: %d | Intersection: %d",
                uniqueN(rca_start$soc_code), uniqueN(rca_end$soc_code),
                length(in_both)))

rca_start <- rca_start[soc_code %in% in_both]
rca_end <- rca_end[soc_code %in% in_both]
message("  [OK] RCA restricted to the common occupation set")

# ==============================================================================
# Fix 4 — Fixed-denominator RCA placebo
#
# b_s (the economy-wide term) is recomputed from the full 2024 matrix, so an
# occupation can cross RCA>1 purely because OTHER occupations raised their
# reliance on skill s, with zero change in its own behavior. This freezes
# b_s at its initial value while letting a_js (the occupation's own behavior)
# update normally from end-point data — isolating whether threshold crossings
# survive when the bar itself doesn't move.
# ==============================================================================
message("\n>>> Fix 4: Fixed-denominator RCA placebo...")

# b_s is now a (skill, year) quantity -- RCA is computed per year over the
# full cross-section, so different soc_code-skill cells can have different
# year_start. Freeze the denominator at THIS cell's own year_start (already
# carried in rca_start), not a value pooled across cells from other years.
b_s_start <- rca_start[, .(soc_code, skill, b_s_start = b_s)]

rca_end_fixed <- merge(
  rca_end[, .(soc_code, skill, a_js_end = a_js)],
  b_s_start,
  by = c("soc_code", "skill")
)
rca_end_fixed[, rca_fixed_denom := a_js_end / b_s_start]

n_skills_24    <- uniqueN(rca_end$skill)
n_skills_fixed <- uniqueN(rca_end_fixed$skill)
if (n_skills_fixed < n_skills_24) {
  warning(sprintf(
    "  [!!] %d skills present at end lack a baseline denominator and were dropped from the placebo",
    n_skills_24 - n_skills_fixed))
} else {
  message(sprintf("  [OK] Frozen-denominator RCA built for all %d skills",
                  n_skills_fixed))
}

# Quick diagnostic: how much does freezing the denominator change things?
rca_compare <- merge(
  rca_end[, .(soc_code, skill, rca_standard = rca)],
  rca_end_fixed[, .(soc_code, skill, rca_fixed = rca_fixed_denom)],
  by = c("soc_code", "skill")
)
message(sprintf("  Correlation, standard vs. fixed-denominator RCA (end): %.4f",
                cor(rca_compare$rca_standard, rca_compare$rca_fixed)))
message(sprintf("  Threshold agreement (both sides of RCA=1): %.4f",
                mean((rca_compare$rca_standard > 1) == (rca_compare$rca_fixed > 1))))
rm(rca_compare); gc()

# ==============================================================================
# Fix 3 — Cosine distance over binary RCA>1
# ==============================================================================
message("\n>>> Fix 3: Binary cosine distance...")

active       <- rca_start[rca > 1, .(soc_code, skill)]
occ_ids      <- sort(unique(active$soc_code))
skill_ids    <- sort(unique(active$skill))
n_occ        <- length(occ_ids)
n_pairs_dir  <- as.integer(n_occ) * (n_occ - 1L)
n_pairs_uniq <- n_pairs_dir / 2L

message(sprintf("  Occupations with RCA>1: %d", n_occ))
message(sprintf("  Expected directed pairs: %s",
                format(n_pairs_dir, big.mark = ",")))

M_bin <- sparseMatrix(
  i    = match(active$soc_code, occ_ids),
  j    = match(active$skill,    skill_ids),
  x    = 1L,
  dims = c(n_occ, length(skill_ids)),
  dimnames = list(occ_ids, skill_ids)
)
sizes        <- as.integer(Matrix::rowSums(M_bin))
names(sizes) <- occ_ids

cooc    <- tcrossprod(M_bin)
cooc_s  <- summary(cooc)
cooc_dt <- data.table(
  i = cooc_s$i, j = cooc_s$j, inter = as.integer(cooc_s$x)
)[i < j]

cooc_dt[, `:=`(
  size_i      = sizes[occ_ids[i]],
  size_j      = sizes[occ_ids[j]]
)]
cooc_dt[, cosine_dist := 1 - inter / (sqrt(size_i) * sqrt(size_j))]
cooc_dt[!is.finite(cosine_dist), cosine_dist := 1]
cooc_dt[, `:=`(soc_i = occ_ids[i], soc_j = occ_ids[j])]

message(sprintf("  Cosine dist: median=%.3f | max=%.3f",
                median(cooc_dt$cosine_dist),
                max(cooc_dt$cosine_dist)))

# Directed symmetric lookup
dist_lookup <- rbind(
  cooc_dt[, .(source = soc_i, target = soc_j,
              structural_distance = cosine_dist, zero_overlap = 0L)],
  cooc_dt[, .(source = soc_j, target = soc_i,
              structural_distance = cosine_dist, zero_overlap = 0L)]
)

# Zero-overlap pairs
n_zero <- n_pairs_uniq - nrow(cooc_dt)
if (n_zero > 0) {
  all_pairs <- CJ(source = occ_ids, target = occ_ids)[source != target]
  setkey(all_pairs, source, target)
  setkey(dist_lookup, source, target)
  missing   <- all_pairs[!dist_lookup]
  missing[, `:=`(structural_distance = 1.0, zero_overlap = 1L)]
  dist_lookup <- rbind(dist_lookup, missing)
  rm(all_pairs, missing)
  message(sprintf("  Zero-overlap pairs added: %d", n_zero * 2L))
}

setkey(dist_lookup, source, target)
stopifnot(nrow(dist_lookup) == n_pairs_dir)
stopifnot(sum(is.na(dist_lookup$structural_distance)) == 0)
message("  [OK] dist_lookup complete")

rm(M_bin, cooc, cooc_s, cooc_dt, active); gc()

# ==============================================================================
# Step 3 — Domain labels (Louvain over skill similarity network)
# ==============================================================================
message("\n>>> Step 3: Domain labels...")

# Reuse the exact published partition rather than stochastic community numbers.
# The independent temporal/algorithm audit remains in onet_partition_stability.R.
reference_path <- '../../data/reference/onet_domain_labels_frozen.csv'
if (!file.exists(reference_path)) stop('Missing frozen domain reference')
skill_classes <- fread(reference_path)
stopifnot(!anyDuplicated(skill_classes$skill), nrow(skill_classes)==160L,
          all(skill_classes$domain %in% c('Cognitive','Physical')),
          setequal(skill_classes$skill,unique(rca_start$skill)))
message(paste('Frozen domains:',paste(skill_classes[, .N, by=domain]$N,collapse='/')))

# ==============================================================================
# Step 4 — Panel and ADOPTION dyad construction
# ==============================================================================
message("\n>>> Step 4: Adoption risk set...")

panel <- merge(
  rca_start[, .(soc_code, skill, rca_t0 = rca, v_t0 = v, year_t0 = year)],
  rca_end[, .(soc_code, skill, rca_t1 = rca, v_t1 = v, year_t1 = year)],
  by  = c("soc_code", "skill"),
  all = TRUE
)
panel <- merge(
  panel,
  rca_end_fixed[, .(soc_code, skill, rca_t1_fixed = rca_fixed_denom)],
  by  = c("soc_code", "skill"),
  all.x = TRUE
)
panel[is.na(rca_t0),       rca_t0       := 0]
panel[is.na(rca_t1),       rca_t1       := 0]
panel[is.na(v_t0),         v_t0         := 0]
panel[is.na(v_t1),         v_t1         := 0]
panel[is.na(rca_t1_fixed), rca_t1_fixed := 0]

# With Fix 5 applied, this count should now be ~0 (vs. nontrivial before):
# rows where one side of (soc_code, skill) has no counterpart at all are
# occupations genuinely entering/leaving the SOC taxonomy, not renamed skills.
n_full_orphan_rows <- panel[v_t0 == 0 & v_t1 == 0, .N]
message(sprintf("  Rows with zero importance both years (sanity check): %d", n_full_orphan_rows))

# Sources: RCA>1 at t0 (have the skill)
sources_t0 <- panel[rca_t0 > 1, .(source = soc_code, skill,
                                    source_year_start = year_t0,
                                    source_year_end = year_t1)]

# Targets: RCA<=1 at t0 (can adopt)
targets_risk <- panel[rca_t0 <= 1, .(
  target           = soc_code,
  skill,
  v_t0, v_t1,
  target_year_start = year_t0, target_year_end = year_t1,
  rca_t1_tgt       = rca_t1,
  rca_t1_fixed_tgt = rca_t1_fixed
)]
targets_risk[, diffusion             := fifelse(rca_t1_tgt > 1, 1L, 0L)]
targets_risk[, diffusion_fixed_denom := fifelse(rca_t1_fixed_tgt > 1, 1L, 0L)]
targets_risk[, delta_importance      := v_t1 - v_t0]

rm(panel, rca_start, rca_end, rca_end_fixed, b_s_start); gc()

n_est <- targets_risk[, .(n_tgt = .N), by = skill]
n_est <- merge(n_est,
               sources_t0[, .(n_src = .N), by = skill],
               by = "skill")
n_est[, n_pairs := as.numeric(n_src) * n_tgt]
message(sprintf("  Estimated risk set: ~%s triads",
                format(sum(n_est$n_pairs), big.mark = ",")))
message(sprintf("  Expected diffusion rate (standard RCA):       %.4f",
                targets_risk[, mean(diffusion)]))
message(sprintf("  Expected diffusion rate (fixed denominator):  %.4f",
                targets_risk[, mean(diffusion_fixed_denom)]))
message(sprintf("  Mean raw importance delta among at-risk dyads: %.4f",
                targets_risk[, mean(delta_importance)]))

# ==============================================================================
# Chunked loop — by skill
# ==============================================================================
FLUSH_EVERY <- 20L
chunk_dir   <- file.path(output_data_dir, "_adopt_chunks")
dir.create(chunk_dir, showWarnings = FALSE, recursive = TRUE)

skills_vec  <- unique(sources_t0$skill)
buffer      <- vector("list", FLUSH_EVERY)
buf_i       <- 0L
chunk_files <- character(0)
chunk_n     <- 0L
excluded_late_sources <- 0L

flush_buffer <- function(buf, n) {
  chunk_n <<- chunk_n + 1L
  f <- file.path(chunk_dir, sprintf("chunk_%04d.rds", chunk_n))
  saveRDS(rbindlist(buf[seq_len(n)]), f, compress = "gzip")
  chunk_files <<- c(chunk_files, f)
  if (chunk_n %% 10 == 0)
    message(sprintf("    Chunk %d saved", chunk_n))
}

pb <- progress::progress_bar$new(
  format = "  [:bar] :percent eta: :eta | skill :current/:total",
  total  = length(skills_vec), clear = FALSE
)

for (sk in skills_vec) {
  pb$tick()
  src_sk <- sources_t0[skill == sk]
  tgt_sk <- targets_risk[skill == sk]
  if (nrow(src_sk) == 0 || nrow(tgt_sk) == 0) next

  pairs <- as.data.table(expand.grid(
    source = src_sk$source,
    target = tgt_sk$target,
    stringsAsFactors = FALSE
  ))
  pairs <- pairs[source != target]
  pairs <- merge(
    pairs,
    tgt_sk[, .(target, diffusion, diffusion_fixed_denom, delta_importance,
                 target_year_start, target_year_end)],
    by = "target"
  )
  pairs <- merge(pairs, src_sk[, .(source, source_year_start, source_year_end)],
                 by = "source")
  # Source must already have its baseline skill measurement by the year in
  # which the target's baseline absence is measured. The final years need not
  # coincide because updates are occupation-specific.
  excluded_late_sources <- excluded_late_sources +
    pairs[source_year_start > target_year_start, .N]
  pairs <- pairs[!is.na(source_year_start) & !is.na(target_year_start) &
                 source_year_start <= target_year_start]
  if (!nrow(pairs)) next
  pairs[, skill_name := sk]

  buf_i <- buf_i + 1L
  buffer[[buf_i]] <- pairs
  if (buf_i == FLUSH_EVERY) {
    flush_buffer(buffer, buf_i)
    buffer <- vector("list", FLUSH_EVERY)
    buf_i  <- 0L
    gc()
  }
}
if (buf_i > 0L) flush_buffer(buffer, buf_i)
rm(buffer, sources_t0, targets_risk); gc()

message(sprintf("\n  Binding %d chunks...", length(chunk_files)))
all_events <- rbindlist(lapply(chunk_files, readRDS))
unlink(chunk_dir, recursive = TRUE)
gc()

message(sprintf("  Total adoption dyads: %s",
                format(nrow(all_events), big.mark = ",")))
message(sprintf("  Excluded dyads with source measured after target baseline: %s",
                format(excluded_late_sources, big.mark = ",")))
stopifnot(!anyNA(all_events[, .(target_year_start, target_year_end,
                                source_year_start, source_year_end)]),
          all(all_events$source_year_start <= all_events$target_year_start))
message(sprintf("  Diffusion rate (standard):       %.4f",
                mean(all_events$diffusion)))
message(sprintf("  Diffusion rate (fixed denom.):    %.4f",
                mean(all_events$diffusion_fixed_denom)))

# ==============================================================================
# Step 5 — Domain + structural distance
# ==============================================================================
message("\n>>> Step 5: Domain + structural distance...")

setkey(skill_classes, skill)
all_events[skill_classes, on = .(skill_name = skill), domain := i.domain]
all_events <- all_events[!is.na(domain)]
message(sprintf("  No domain match (removed): %d",
                nrow(all_events[is.na(domain)])))

setkey(all_events, source, target)
all_events[dist_lookup, on = .(source, target),
           `:=`(structural_distance = i.structural_distance,
                zero_overlap        = i.zero_overlap)]

stopifnot(sum(is.na(all_events$structural_distance)) == 0)

# Clamp to [0,1]
all_events[structural_distance < 0, structural_distance := 0]
all_events[structural_distance > 1, structural_distance := 1]
all_events[, structural_relatedness := 1 - structural_distance]
message("  [OK] Structural distance complete")

rm(dist_lookup, skill_classes); gc()

# ==============================================================================
# Step 6 — Save and report
# ==============================================================================
message("\n>>> Step 6: Saving...")

message(sprintf("  Final dyads:            %s",
                format(nrow(all_events), big.mark = ",")))
message(sprintf("  Unique source occ:      %d",
                uniqueN(all_events$source)))
message(sprintf("  Unique target occ:      %d",
                uniqueN(all_events$target)))
message(sprintf("  Unique skills:          %d",
                uniqueN(all_events$skill_name)))
message(sprintf("  Diffusion rate (standard, RCA threshold):  %.4f",
                mean(all_events$diffusion)))
message(sprintf("  Diffusion rate (fixed-denominator placebo): %.4f",
                mean(all_events$diffusion_fixed_denom)))
message(sprintf("  Correlation, standard vs. fixed-denom outcome: %.4f",
                cor(all_events$diffusion, all_events$diffusion_fixed_denom)))
message(sprintf("  Mean raw importance delta:                  %.4f",
                mean(all_events$delta_importance)))

message("\n  --- By domain ---")
print(all_events[, .(
  rate_standard   = mean(diffusion),
  rate_fixed      = mean(diffusion_fixed_denom),
  mean_raw_delta  = mean(delta_importance),
  n               = .N
), by = domain])

out_path <- file.path(output_data_dir, "all_events_adoption.rds")
source("../../R/lib/riskset_labels.R")
label_riskset(all_events, "adoption", output_data_dir)
saveRDS(all_events, out_path)
message(sprintf("\n  Saved: %s", out_path))
message(sprintf("  Size:  %.1f MB", file.size(out_path) / 1e6))

message("\n  NOTE: 'diffusion' (standard RCA) remains the primary outcome for")
message("  the main models. 'diffusion_fixed_denom' and 'delta_importance' are")
message("  carried forward for the SI robustness check (RCA denominator-drift)")
message("  and must be propagated through 02a_enrich_adoption.R and the gravity")
message("  model script as alternative dependent variables.")

rm(all_events); gc()
message("\n>>> 01a_risk_set_adoption.R complete.")
