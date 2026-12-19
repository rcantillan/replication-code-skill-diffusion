#!/usr/bin/env Rscript
# Audit saved O*NET data. Does not rebuild risk sets, fit event models or edit Overleaf.
suppressPackageStartupMessages({
  library(data.table)
  library(igraph)
})

parse_options <- function(args) {
  cfg <- list(years = c(2010L, 2017L, 2024L), seeds = 50L,
              seed = 20261013L, threshold = .1,
              output = "output/onet_partition_stability", check_inputs = FALSE)
  i <- 1L
  while (i <= length(args)) {
    key <- args[i]
    if (key == "--check-inputs") {
      cfg$check_inputs <- TRUE
      i <- i + 1L
      next
    }
    if (key %in% c("--help", "-h")) {
      cat("Usage: Rscript R/41_temporal_partitions.R",
          "--years 2010,2017,2024 --seeds 50 --seed 20261013\n",
          "Optional: --threshold 0.1 --output output/onet_partition_stability\n",
          "--check-inputs validates inputs without fitting partitions or writing outputs.\n")
      quit(status = 0)
    }
    if (!key %in% c("--years", "--seeds", "--seed", "--threshold", "--output"))
      stop("Unknown option: ", key)
    if (i == length(args)) stop("Missing value for ", key)
    value <- args[i + 1L]
    if (key == "--years") cfg$years <- sort(unique(as.integer(strsplit(value, ",", fixed=TRUE)[[1L]])))
    if (key == "--seeds") cfg$seeds <- as.integer(value)
    if (key == "--seed") cfg$seed <- as.integer(value)
    if (key == "--threshold") cfg$threshold <- as.numeric(value)
    if (key == "--output") cfg$output <- value
    i <- i + 2L
  }
  if (length(cfg$years) < 2L || anyNA(cfg$years)) stop("Select at least two valid years")
  if (is.na(cfg$seeds) || cfg$seeds < 2L) stop("--seeds must be at least 2")
  if (is.na(cfg$seed) || cfg$seed < 0L || cfg$seed + cfg$seeds >= .Machine$integer.max)
    stop("Invalid seed range")
  if (!is.finite(cfg$threshold) || cfg$threshold <= 0 || cfg$threshold > 1)
    stop("Threshold must be in (0,1]")
  cfg
}

make_matrix <- function(cells, occupations, skills, allow_missing = FALSE) {
  cells <- cells[soc_code %in% occupations & skill %in% skills]
  if (anyDuplicated(cells, by=c("soc_code", "skill"))) stop("Duplicate matrix cells")
  if (!allow_missing && nrow(cells) != length(occupations) * length(skills)) stop("Incomplete matrix")
  m <- matrix(0, length(skills), length(occupations), dimnames=list(skills, occupations))
  m[cbind(match(cells$skill, skills), match(cells$soc_code, occupations))] <- as.integer(cells$rca > 1)
  attr(m,"observed_cells") <- nrow(cells)
  m
}

make_graph <- function(m, threshold) {
  overlap <- tcrossprod(m)
  norms <- sqrt(diag(overlap))
  sim <- overlap / outer(norms, norms)
  sim[!is.finite(sim)] <- 0
  diag(sim) <- 0
  sim[sim < threshold] <- 0
  # Include all frozen requirements, including any isolated nodes.
  graph_from_adjacency_matrix(sim, mode="undirected", weighted=TRUE, diag=FALSE)
}

fit_partition <- function(g, algorithm, seed) {
  set.seed(seed)
  if (!ecount(g)) stop("Network has no edges at the selected threshold")
  if (algorithm == "Louvain") return(cluster_louvain(g, weights=E(g)$weight))
  # Explicitly use modularity, not Leiden's default CPM objective.
  z <- list(graph=g, objective_function="modularity", weights=E(g)$weight,
            n_iterations=10L)
  formal_names <- names(formals(igraph::cluster_leiden))
  resolution_name <- if ("resolution" %in% formal_names) "resolution" else "resolution_parameter"
  z[[resolution_name]] <- 1
  do.call(igraph::cluster_leiden, z)
}

align_domains <- function(membership, skills, reference) {
  cognitive <- reference == "Cognitive"
  ids <- sort(unique(membership))
  scores <- vapply(ids, function(k) {
    selected <- membership == k
    sum(selected & cognitive) / sum(selected | cognitive)
  }, numeric(1))
  tied <- ids[abs(scores - max(scores)) < 1e-12]
  # A semantic name is not inferred from a numbered community. Alignment is
  # deliberately reference-based and is not independent semantic validation.
  ordering <- vapply(tied, function(k) sort(skills[membership == k])[1L], character(1))
  chosen <- tied[order(ordering)][1L]
  list(domain=ifelse(membership == chosen, "Cognitive", "Physical"),
       community=chosen, jaccard=max(scores), ties=length(tied))
}

main <- function() {
  cfg <- parse_options(commandArgs(TRUE))
  script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value=TRUE)))
  root <- dirname(dirname(script))
  setwd(root)
  paths <- c(panel="analysis/onet/data/derived/onet_rca_panel.rds",
             endpoints="analysis/onet/data/derived/onet_rca_endpoints.rds",
             reference="data/reference/onet_domain_labels_frozen.csv",
             adoption="analysis/onet/data/derived/all_events_adoption.rds",
             abandonment="analysis/onet/data/derived/all_events_abandonment.rds")
  if (any(!file.exists(paths))) stop("Missing input: ", paste(paths[!file.exists(paths)], collapse=", "))
  reference <- fread(paths[["reference"]])
  if (!all(c("skill", "domain") %in% names(reference)) || anyDuplicated(reference$skill) ||
      any(!reference$domain %in% c("Cognitive", "Physical"))) stop("Invalid frozen domain map")
  setorder(reference, skill)
  skills <- reference$skill
  # Ensure the exported map is actually the map in both current risk sets.
  for (flow in c("adoption", "abandonment")) {
    risk <- as.data.table(readRDS(paths[[flow]]))
    # Current risk sets call the requirement skill_name; the RCA panel uses skill.
    skill_column <- if ("skill_name" %in% names(risk)) "skill_name" else "skill"
    if (!all(c(skill_column, "domain") %in% names(risk)))
      stop("Risk-set schema lacks a requirement column and domain: ", flow)
    actual <- unique(risk[, .(skill=as.character(get(skill_column)), domain=as.character(domain))])
    rm(risk); gc(verbose=FALSE)
    if (anyDuplicated(actual$skill)) stop("Risk set has inconsistent labels: ", flow)
    check <- merge(actual, reference, by="skill", suffixes=c("_risk", "_frozen"), all=TRUE)
    if (anyNA(check) || any(check$domain_risk != check$domain_frozen))
      stop("Frozen map differs from current ", flow, " risk set; inspect before continuing")
  }
  panel <- as.data.table(readRDS(paths[["panel"]]))
  endpoints <- as.data.table(readRDS(paths[["endpoints"]]))
  if (!all(c("soc_code", "skill", "year", "rca") %in% names(panel)) ||
      !all(c("soc_code", "skill", "year_start", "year_end") %in% names(endpoints)))
    stop("RCA input schema mismatch")
  if (any(!cfg$years %in% panel$year)) stop("Requested year absent from saved panel")
  base <- merge(endpoints[, .(soc_code, skill, year=year_start)],
                panel[, .(soc_code, skill, year, rca)], by=c("soc_code", "skill", "year"))
  if (nrow(base) != nrow(endpoints) || any(!is.finite(base$rca))) stop("Invalid endpoint baseline")
  baseline_coverage <- base[skill %in% skills, .(n=uniqueN(skill)), by=soc_code]
  full_occupations <- sort(unique(base$soc_code))
  complete_baseline <- baseline_coverage[n == length(skills), soc_code]
  annual <- panel[year %in% cfg$years & soc_code %in% full_occupations & skill %in% skills,
                  .(soc_code, skill, year, rca)]
  if (anyDuplicated(annual, by=c("soc_code", "skill", "year")) || any(!is.finite(annual$rca)))
    stop("Invalid annual cells")
  coverage <- annual[, .(n=uniqueN(skill)), by=.(year, soc_code)]
  eligible <- coverage[n == length(skills), .(n_years=uniqueN(year)), by=soc_code]
  common <- sort(intersect(eligible[n_years == length(cfg$years), soc_code],complete_baseline))
  if (length(common) < 10L) stop("Too few complete common occupations: ", length(common),
                               ". Choose later years; do not fill missing historical cells with zeros.")
  if (cfg$check_inputs) {
    make_matrix(base, full_occupations, skills, allow_missing=TRUE)
    make_matrix(base, common, skills)
    for (selected_year in cfg$years)
      make_matrix(annual[year == selected_year], common, skills)
    message("Input checks passed: ", length(skills), " requirements; ",
            length(full_occupations), " baseline occupations; ", length(common),
            " occupations common to ", paste(cfg$years, collapse=", "),
            ". No partition fitting or output writes.")
    return(invisible(NULL))
  }
  out <- normalizePath(cfg$output, mustWork=FALSE)
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  tables <- file.path(out, "tables"); figures <- file.path(out, "figures")
  dir.create(tables, showWarnings=FALSE); dir.create(figures, showWarnings=FALSE)
  fwrite(reference, file.path(tables, "frozen_reference.csv"))
  fwrite(data.table(soc_code=common), file.path(tables, "common_occupations.csv"))
  fwrite(coverage, file.path(tables, "annual_coverage.csv"))
  matrices <- list(baseline_full=make_matrix(base, full_occupations, skills, allow_missing=TRUE),
                   baseline_common=make_matrix(base, common, skills))
  for (selected_year in cfg$years)
    matrices[[paste0("year_",selected_year)]] <- make_matrix(annual[year == selected_year], common, skills)
  run_rows <- list(); labels <- list(); memberships <- list(); audits <- list()
  for (network in names(matrices)) {
    m <- matrices[[network]]; g <- make_graph(m, cfg$threshold)
    audits[[network]] <- data.table(network=network, occupations=ncol(m), requirements=nrow(m),
      observed_cells=attr(m,"observed_cells"), unavailable_cells=length(m)-attr(m,"observed_cells"),
      binary_presence=sum(m), density=mean(m), edges=ecount(g), isolated=sum(degree(g)==0),
      zero_presence_requirements=sum(rowSums(m)==0), threshold=cfg$threshold,
      baseline_year_min=if (network %in% c("baseline_full","baseline_common")) min(base$year) else NA_integer_,
      baseline_year_max=if (network %in% c("baseline_full","baseline_common")) max(base$year) else NA_integer_)
    active <- rowSums(m)>0
    for (algorithm in c("Louvain", "Leiden")) {
      for (rep in seq_len(cfg$seeds)) {
        seed <- cfg$seed + rep - 1L
        part <- fit_partition(g, algorithm, seed)
        member <- as.integer(membership(part))
        alignment <- align_domains(member, skills, reference$domain)
        domains <- alignment$domain
        key <- paste(network, algorithm, rep, sep="|")
        memberships[[key]] <- member
        run_rows[[key]] <- data.table(network=network, algorithm=algorithm, rep=rep, seed=seed,
          communities=length(unique(member)), modularity=modularity(g, member, weights=E(g)$weight),
          aligned_agreement=mean(domains==reference$domain),
          aligned_agreement_active=mean(domains[active]==reference$domain[active]),
          cognitive_jaccard=alignment$jaccard, alignment_ties=alignment$ties,
          binary_ari=compare(as.integer(factor(domains)), as.integer(factor(reference$domain)), method="adjusted.rand"),
          raw_partition_ari_vs_binary=compare(member, as.integer(factor(reference$domain)), method="adjusted.rand"),
          n_cognitive=sum(domains=="Cognitive"), n_changed=sum(domains!=reference$domain))
        labels[[key]] <- data.table(network=network, algorithm=algorithm, rep=rep, seed=seed,
          skill=skills, raw_community=member, aligned_domain=domains, reference_domain=reference$domain,
          matches_reference=domains==reference$domain, observed_presence=rowSums(m), isolated=degree(g)==0)
      }
      message(network, " / ", algorithm, ": ", cfg$seeds, " seeds completed")
    }
  }
  runs <- rbindlist(run_rows); items <- rbindlist(labels)
  summary <- runs[, .(runs=.N, agreement_mean=mean(aligned_agreement),
    agreement_min=min(aligned_agreement), agreement_max=max(aligned_agreement),
    active_agreement_mean=mean(aligned_agreement_active),
    binary_ari_mean=mean(binary_ari), binary_ari_min=min(binary_ari),
    raw_partition_ari_mean=mean(raw_partition_ari_vs_binary),
    communities_min=min(communities), communities_max=max(communities),
    changed_mean=mean(n_changed), changed_max=max(n_changed)), by=.(network,algorithm)]
  comparisons <- list(); index <- 0L
  add_comparison <- function(type, n1, a1, r1, n2, a2, r2) {
    index <<- index+1L
    m1 <- memberships[[paste(n1,a1,r1,sep="|")]];m2 <- memberships[[paste(n2,a2,r2,sep="|")]]
    comparisons[[index]] <<- data.table(type=type, network_1=n1, algorithm_1=a1, rep_1=r1,
      network_2=n2, algorithm_2=a2, rep_2=r2, raw_partition_ari=compare(m1,m2,method="adjusted.rand"))
  }
  for (network in names(matrices)) {
    for (algorithm in c("Louvain","Leiden")) {
      pairs <- combn(seq_len(cfg$seeds),2)
      for (k in seq_len(ncol(pairs))) add_comparison("seed",network,algorithm,pairs[1,k],network,algorithm,pairs[2,k])
    }
    for (rep in seq_len(cfg$seeds)) add_comparison("algorithm",network,"Louvain",rep,network,"Leiden",rep)
  }
  comparable <- setdiff(names(matrices),"baseline_full")
  pairs <- combn(comparable,2)
  for (k in seq_len(ncol(pairs))) for (algorithm in c("Louvain","Leiden")) for (rep in seq_len(cfg$seeds))
    add_comparison("time_or_baseline",pairs[1,k],algorithm,rep,pairs[2,k],algorithm,rep)
  for (algorithm in c("Louvain","Leiden")) for (rep in seq_len(cfg$seeds))
    add_comparison("sample", "baseline_full",algorithm,rep,"baseline_common",algorithm,rep)
  pairs <- rbindlist(comparisons)
  pair_summary <- pairs[, .(comparisons=.N, ari_mean=mean(raw_partition_ari),
      ari_min=min(raw_partition_ari), ari_max=max(raw_partition_ari)),
      by=.(type,network_1,algorithm_1,network_2,algorithm_2)]
  changes <- items[, .(runs=.N, change_share=mean(!matches_reference),
    cognitive_share=mean(aligned_domain=="Cognitive"), presence=observed_presence[1L],
    isolated=isolated[1L]), by=.(network,algorithm,skill,reference_domain)]
  setorder(changes,-change_share,network,algorithm,skill)
  outputs <- list(network_audit=rbindlist(audits),runs=runs,summary=summary,
                  memberships=items,item_stability=changes,pairwise_comparisons=pairs,pairwise_summary=pair_summary)
  for (name in names(outputs)) fwrite(outputs[[name]],file.path(tables,paste0(name,".csv")))
  hashes <- tools::md5sum(c(paths,script))
  fwrite(data.table(path=names(hashes),md5=unname(hashes)),file.path(tables,"input_fingerprints.csv"))
  capture.output(sessionInfo(),file=file.path(out,"sessionInfo.txt"))
  saveRDS(cfg,file.path(out,"configuration.rds"))
  writeLines(c(
    "O*NET partition stability audit; no primary inputs or estimates changed.",
    "baseline_full reconstructs the paper's mixed first-measurement matrix.",
    "In baseline_full, unavailable pairs make no binary network contribution, as in the original presence-only construction; they are counted in network_audit, not interpreted as observed absences.",
    "baseline_common uses the fixed annual-comparison occupation sample.",
    "year_* uses saved annual as-of RCA (carried-forward values are not new measurements).",
    "RCA denominators retain the original full-year reference population; they are not recalculated on the common sample.",
    "All graphs use binary RCA>1, requirement cosine, threshold as specified, and modularity resolution 1.",
    "Leiden uses 10 iterations. Both algorithms retain isolated vertices.",
    "The cognitive community is aligned by maximum Jaccard to the frozen cognitive set; other communities are physical.",
    "Aligned agreement is reference-based, not independent semantic validation; inspect raw partition ARI and item changes too.",
    "No adoption/abandonment regressions, gap bootstrap or OOH sensitivity is run by this script."
  ),file.path(out,"README.txt"))
  pdf(file.path(figures,"partition_stability.pdf"),width=9,height=5)
  par(mar=c(8,4,3,1))
  runs[,group:=paste(network,algorithm,sep=" / ")]
  boxplot(100*aligned_agreement~group,data=runs,las=2,col="#56B4E9",ylim=c(0,100),
          ylab="Agreement with frozen domains (%)",xlab="",main="Reference-aligned partition stability")
  dev.off()
  print(summary)
  message("Finished. Tables: ",tables,"\nFigure: ",file.path(figures,"partition_stability.pdf"))
}

main()
