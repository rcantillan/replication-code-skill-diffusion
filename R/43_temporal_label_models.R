#!/usr/bin/env Rscript
# Isolated sensitivity checks on saved primary data. User runs this script.
# Temporal labels: O*NET event-model refits and observed domain-gap accounting.
# Wage/education PC1: observed domain-gap accounting in O*NET and OOH.
# No primary files are overwritten and no fitted allocations are recalibrated.
suppressPackageStartupMessages(library(data.table))

options_read <- function(args) {
  cfg <- list(draws=1000L,seed=20261013L,threads=2L,glm_iter=500L,
              output="output/remaining_measurement_checks",check_inputs=FALSE)
  i <- 1L
  while (i <= length(args)) {
    key <- args[i]
    if (key %in% c("--help","-h")) {
      cat("Usage: Rscript R/43_temporal_label_models.R",
          "--draws 1000 --seed 20261013 --threads 2 --glm-iter 500\n",
          "Options: --output PATH; --check-inputs (no estimation or output writes).\n")
      quit(status=0)
    }
    if (key=="--check-inputs") {cfg$check_inputs<-TRUE;i<-i+1L;next}
    if (!key %in% c("--draws","--seed","--threads","--glm-iter","--output") || i==length(args))
      stop("Invalid option or missing value: ",key)
    field <- switch(key,"--draws"="draws","--seed"="seed","--threads"="threads",
                    "--glm-iter"="glm_iter","--output"="output")
    cfg[[field]] <- if (field=="output") args[i+1L] else as.integer(args[i+1L])
    i <- i+2L
  }
  for (key in c("draws","threads","glm_iter"))
    if (is.na(cfg[[key]]) || cfg[[key]]<1L) stop("Invalid ",key)
  if (cfg$draws<100L) stop("Use at least 100 bootstrap draws")
  if (is.na(cfg$seed) || cfg$seed<0L || cfg$seed>.Machine$integer.max-10000L) stop("Invalid seed")
  cfg
}

read_partition_maps <- function(path,reference) {
  x <- fread(path)
  required <- c("network","algorithm","rep","skill","aligned_domain","reference_domain")
  if (!all(required %in% names(x))) stop("Incomplete partition audit")
  maps <- list(primary=copy(reference))
  for (network in c("year_2010","year_2024")) {
    selected_network <- network
    z <- x[network==selected_network]
    if (!nrow(z)) stop("Missing partition: ",network)
    z<-z[algorithm=="Louvain" & rep==1L]
    if(nrow(z)!=nrow(reference))stop("Missing first prespecified Louvain partition")
    labels<-unique(z[,.(skill,domain=aligned_domain)])
    compare <- merge(reference,labels,by="skill",suffixes=c("_primary","_alternative"),all=TRUE)
    if (anyNA(compare) || nrow(compare)!=nrow(reference)) stop("Incompatible partition vocabulary")
    maps[[network]]<-labels
  }
  if (!all(c("year_2010","year_2024") %in% names(maps)))
    stop("Expected changed partitions for 2010 and 2024; inspect the saved audit")
  maps
}

wage_education_status <- function(scores,system) {
  id <- if (system=="ONET") "soc_code" else "profile_id"
  vars <- if (system=="ONET") c("log_wage_real","log_edu") else c("log_real_pay","log_education")
  if (anyDuplicated(scores,by=c(id,"year"))) stop("Duplicate status reference rows: ",system)
  eligible <- is.finite(scores[[vars[1L]]]) & is.finite(scores[[vars[2L]]])
  if (sum(eligible)<10L) stop("Too few wage/education reference rows")
  fit <- prcomp(as.matrix(scores[eligible,..vars]),center=TRUE,scale.=TRUE)
  sign <- if (fit$rotation[1L,1L]<0) -1 else 1
  pc1 <- sign*fit$x[,1L]
  if (fit$rotation[2L,1L]*sign<0) stop("Wage and education have opposite PC1 loadings")
  low <- min(pc1);high <- max(pc1)
  if (!is.finite(high-low) || high<=low) stop("Invalid wage/education PCA range")
  lookup <- scores[eligible,.(entity=as.character(get(id)),status_year=as.integer(year))]
  lookup[,`:=`(status_we_raw=pc1,status_we_0_100=100*(pc1-low)/(high-low))]
  loadings <- data.table(system=system,variable=vars,loading=sign*fit$rotation[,1L],
    center=fit$center,scale=fit$scale,pc1_variance_explained=fit$sdev[1L]^2/sum(fit$sdev^2),
    reference_rows=sum(eligible),raw_min=low,raw_max=high)
  list(lookup=lookup,loadings=loadings)
}

make_quintiles <- function(values) {
  cuts <- unique(as.numeric(quantile(values,seq(0,1,.2))))
  if (length(cuts)!=6L) stop("Cannot form five wage/education quintiles")
  as.integer(cut(values,cuts,include.lowest=TRUE,labels=FALSE))
}

domain_arrays <- function(cells) {
  x <- cells[,.(denominator=.N,p0=sum(present_start),p1=sum(present_end),
    adoption=sum(present_start==0L & present_end==1L),
    abandonment=sum(present_start==1L & present_end==0L)),by=.(entity,domain,quintile)]
  entities <- sort(unique(x$entity))
  domains <- c("Cognitive","Physical")
  q <- integer(length(entities));states<-array(NA_real_,c(length(entities),2L,2L))
  flows<-array(NA_real_,c(length(entities),2L,2L))
  for (j in seq_along(entities)) for (g in 1:2) {
    r <- x[entity==entities[j] & domain==domains[g]]
    if (nrow(r)!=1L || r$denominator<=0L) stop("Invalid entity-domain denominator")
    q[j]<-r$quintile
    states[j,g,]<-c(r$p0,r$p1)/r$denominator
    flows[j,g,]<-c(r$adoption,-r$abandonment)/r$denominator
  }
  if (max(abs(states[,,2L]-states[,,1L]-apply(flows,c(1,2),sum)))>1e-12)
    stop("Entity flow identity failed")
  list(entities=entities,q=q,states=states,flows=flows)
}

accounting <- function(cells,system,variant,draws,seed) {
  a <- domain_arrays(cells)
  ids <- lapply(1:5,function(k) which(a$q==k))
  if (any(lengths(ids)==0)) stop("Empty quintile: ",system," ",variant)
  means <- array(NA_real_,c(5L,2L,2L))
  for (k in 1:5) means[k,,]<-apply(a$states[ids[[k]],,,drop=FALSE],c(2,3),mean)
  orientation <- c(1,-1)
  gaps <- (means[5,,]-means[1,,])*orientation
  change <- gaps[,2]-gaps[,1]
  contributions <- (apply(a$flows[ids[[5]],,,drop=FALSE],c(2,3),mean)-
                    apply(a$flows[ids[[1]],,,drop=FALSE],c(2,3),mean))*orientation
  if (max(abs(rowSums(contributions)-change))>1e-12) stop("Gap flow identity failed")
  boot <- array(NA_real_,c(draws,2L,3L))
  set.seed(seed)
  for (b in seq_len(draws)) {
    # Paired entities supply both domains, both endpoints and both flows.
    # Strata stay fixed within each variant; status variants change strata.
    sampled <- lapply(ids,function(z) z[sample.int(length(z),length(z),replace=TRUE)])
    boot_parts <- (apply(a$flows[sampled[[5]],,,drop=FALSE],c(2,3),mean)-
                   apply(a$flows[sampled[[1]],,,drop=FALSE],c(2,3),mean))*orientation
    boot[b,,1:2]<-boot_parts
    boot[b,,3]<-rowSums(boot_parts)
  }
  rows <- list();prev<-list()
  for (g in 1:2) {
    for (f in 1:3) {
      ci<-quantile(boot[,g,f],c(.025,.975))
      rows[[paste(g,f)]]<-data.table(system=system,variant=variant,domain=c("Cognitive","Physical")[g],
        flow=c("adoption","abandonment","net")[f],entities=length(a$entities),
        contribution=if (f<3) contributions[g,f] else change[g],ci_low=ci[1],ci_high=ci[2],
        initial_gap=gaps[g,1],final_gap=gaps[g,2],draws=draws)
    }
    for (k in 1:5) for (endpoint in 1:2)
      prev[[paste(g,k,endpoint)]]<-data.table(system=system,variant=variant,
        domain=c("Cognitive","Physical")[g],quintile=k,endpoint=c("start","observed")[endpoint],
        entities=length(ids[[k]]),prevalence=means[k,g,endpoint])
  }
  list(contributions=rbindlist(rows),prevalence=rbindlist(prev),
       error=max(abs(rowSums(contributions)-change)))
}

main <- function() {
  cfg<-options_read(commandArgs(TRUE))
  script<-normalizePath(sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE)))
  root<-dirname(dirname(script));setwd(root)
  source("R/lib/status_scale.R")
  source("R/lib/si_paths.R")
  source("R/lib/si_models.R")
  setDTthreads(cfg$threads)
  paths<-c(partitions="output/onet_partition_stability/tables/memberships.csv",
    reference="data/reference/onet_domain_labels_frozen.csv",
    cells="output/si/final/tables/05b_counterfactual_cells.csv",
    onet_status="analysis/onet/data/derived/occ_status_baseline_year.csv",
    ooh_status="analysis/ooh/data/derived/ooh_longitudinal/12_first_measurement_status.csv",
    primary_observed="output/domain_decomposition/tables/observed_contributions.csv",
    primary_coefficients="output/status_0_100/tables/coefficients.csv")
  for (flow in c("adoption","abandonment")) {
    paths[paste0("risk_",flow)]<-si_specs("ONET",flow)$path
    for (panel in c("A","B")) paths[paste(flow,panel,sep="_")]<-
      paste0("output/status_0_100/models/onet_",flow,"_panel",panel,".rds")
  }
  if (any(!file.exists(paths))) stop("Missing input: ",paste(paths[!file.exists(paths)],collapse=", "))
  reference<-fread(paths[["reference"]]);setorder(reference,skill)
  maps<-read_partition_maps(paths[["partitions"]],reference)
  cells<-fread(paths[["cells"]],colClasses=list(character="entity"))[panel=="A"]
  required<-c("system","entity","requirement","domain","present_start","present_end","status_year","quintile")
  if (!all(required %in% names(cells)) || anyDuplicated(cells,by=c("system","entity","requirement")))
    stop("Invalid saved endpoint cells")
  if (anyNA(cells[,..required]) || any(!cells$present_start %in% 0:1) ||
      any(!cells$present_end %in% 0:1)) stop("Missing or invalid endpoint states")
  primary_map<-unique(cells[system=="ONET",.(skill=requirement,domain)])
  check<-merge(primary_map,reference,by="skill",suffixes=c("_cells","_reference"),all=TRUE)
  if (anyNA(check) || any(check$domain_cells!=check$domain_reference)) stop("Endpoint labels differ from reference")
  status<-list(ONET=fread(paths[["onet_status"]],colClasses=list(character="soc_code")),
               OOH=fread(paths[["ooh_status"]],colClasses=list(character="profile_id")))
  if (cfg$check_inputs) {
    for (system in names(status)) {
      vars<-if(system=="ONET") c("soc_code","year","log_wage_real","log_edu") else
        c("profile_id","year","log_real_pay","log_education")
      if (!all(vars %in% names(status[[system]]))) stop("Status schema mismatch: ",system)
    }
    for (flow in c("adoption","abandonment")) {
      d<-as.data.table(readRDS(paths[[paste0("risk_",flow)]]));spec<-si_specs("ONET",flow)
      cols<-unique(c(si_model_columns("ONET",spec),"status_source_pc1","status_target_pc1"))
      if (!all(cols %in% names(d))) stop("Risk schema mismatch: ",flow)
      z<-unique(d[,.(skill=skill_name,domain=as.character(domain))]);rm(d);gc(verbose=FALSE)
      check<-merge(z,reference,by="skill",suffixes=c("_risk","_reference"),all=TRUE)
      if (anyNA(check) || any(check$domain_risk!=check$domain_reference)) stop("Risk labels differ: ",flow)
    }
    message("Input checks passed. No PCA, models, bootstrap or output writes.")
    return(invisible(NULL))
  }
  out<-file.path(root,cfg$output)
  if (grepl("^/",cfg$output)) out<-cfg$output
  tables<-file.path(out,"tables");checkpoints<-file.path(out,"checkpoints")
  dir.create(tables,recursive=TRUE,showWarnings=FALSE)
  dir.create(checkpoints,recursive=TRUE,showWarnings=FALSE)
  signature<-paste(unname(tools::md5sum(c(paths,script))),cfg$glm_iter,cfg$threads,collapse="|")
  writeLines(c("Temporal-label sensitivity holds the original status index, risk sets and measurement controls fixed.",
    "2017 labels are identical and require no additional fit; identical algorithms/seeds are not duplicated.",
    "Wage/education PC1 uses standardized log wage and log education only, fit on unique reference occupation-year cells.",
    "Each system has its own PCA and fixed 0-100 affine map. Domains stay at their original labels in this check.",
    "Observed accounting uses the saved primary endpoint entity sample; status availability losses are audited.",
    "Primary quintiles stay fixed; wage/education quintiles are constructed on the same retained entities.",
    "Intervals resample entities within each variant's fixed quintiles. They exclude classification and PCA-estimation uncertainty.",
    "Intervals across status variants are not paired intervals for their difference: their strata differ.",
    "No fitted allocation is refit/recalibrated; these checks concern event coefficients and observed gap accounting.",
    "Covariance repairs, removed terms, convergence and estimation sample sizes are audited."
  ),file.path(out,"README.txt"))
  coefficients<-list();model_audit<-list();warnings<-list()
  baseline_coefs<-fread(paths[["primary_coefficients"]])[system=="ONET"]
  raw<-if("status_pc1_raw" %in% names(status$ONET)) status$ONET$status_pc1_raw else status$ONET$status_pc1
  scale<-pc1_scale_parameters(raw)
  for (flow in c("adoption","abandonment")) {
    spec<-si_specs("ONET",flow)
    d<-as.data.table(readRDS(paths[[paste0("risk_",flow)]]))
    source_raw<-if("status_source_pc1_raw" %in% names(d)) d$status_source_pc1_raw else d$status_source_pc1
    target_raw<-if("status_target_pc1_raw" %in% names(d)) d$status_target_pc1_raw else d$status_target_pc1
    d[,status_gap_pc1:=(target_raw-source_raw)*scale$multiplier]
    rm(source_raw,target_raw)
    d<-si_prepare_model(d,"ONET",spec)
    needed<-unique(c(si_model_columns("ONET",spec),"pc1_dummy","pc1_up","pc1_down"))
    d<-d[,..needed]
    original_domains<-as.character(d$domain)
    for (panel in c("A","B")) {
      current_flow<-flow;current_panel<-panel
      selected<-baseline_coefs[flow==current_flow & panel==current_panel]
      if (!nrow(selected) || uniqueN(selected$n_observations)!=1L ||
          any(!selected$converged) || any(!is.finite(selected$estimate)))
        stop("Invalid saved primary coefficient table")
      baseline_n<-unique(selected$n_observations)
      coefficients[[paste(flow,panel,"primary")]]<-copy(selected)[,variant:="primary"]
      model_audit[[paste(flow,panel,"primary")]]<-data.table(system="ONET",flow=flow,panel=panel,
        variant="primary",input_rows=nrow(d),model_rows=baseline_n,baseline_rows=baseline_n,
        iterations=unique(selected$iterations),converged=TRUE,restored=TRUE)
      for (variant in setdiff(names(maps),"primary")) {
        key<-paste(flow,panel,variant,sep="_");cp<-file.path(checkpoints,paste0(key,".rds"))
        prior<-if(file.exists(cp)) readRDS(cp) else NULL
        if (!is.null(prior) && identical(prior$signature,signature)) {
          coefficients[[key]]<-prior$coefficients;model_audit[[key]]<-prior$audit
          model_audit[[key]][,restored:=TRUE]
          warnings[[key]]<-prior$warnings
          message(key," restored")
        } else {
          map<-maps[[variant]]
          labels<-map$domain[match(d$skill_name,map$skill)]
          if (anyNA(labels)) stop("Unmapped risk-set requirement")
          d[,domain:=factor(labels,levels=c("Cognitive","Physical"))]
          captured<-character()
          message("Fitting ONET ",flow," panel ",panel," / ",variant)
          model<-withCallingHandlers(fixest::feglm(
            fml=si_formula("ONET",spec,panel),data=d,family=binomial("cloglog"),
            fixef=c(if(panel=="A") "source" else "target",spec$skill),
            cluster=c("source","target",spec$skill),mem.clean=TRUE,lean=TRUE,
            nthreads=cfg$threads,glm.iter=cfg$glm_iter),
            warning=function(w) {captured<<-c(captured,conditionMessage(w))})
          if (!isTRUE(model$convStatus)) stop("Temporal-label model did not converge: ",key)
          tab<-withCallingHandlers(si_coefficients(model,"ONET",flow,panel,variant),
            warning=function(w) {captured<<-c(captured,conditionMessage(w))})
          status_terms<-grep("^pc1_(dummy|up|down):domain(Cognitive|Physical)$",tab$term,value=TRUE)
          if (length(status_terms)!=6L || any(!is.finite(tab$estimate)) || any(!is.finite(tab$se)))
            stop("Incomplete or nonfinite temporal-label coefficients: ",key)
          a<-data.table(system="ONET",flow=flow,panel=panel,variant=variant,input_rows=nrow(d),
            model_rows=nobs(model),baseline_rows=baseline_n,iterations=model$iterations,
            converged=isTRUE(model$convStatus),restored=FALSE,
            changed_requirements=sum(map$domain[match(reference$skill,map$skill)]!=reference$domain),
            removed_terms=paste(model$collin.var,collapse="; "))
          warn<-data.table(system=rep("ONET",length(captured)),flow=rep(flow,length(captured)),
            panel=rep(panel,length(captured)),variant=rep(variant,length(captured)),warning=captured)
          saveRDS(list(signature=signature,coefficients=tab,audit=a,warnings=warn),cp)
          coefficients[[key]]<-tab;model_audit[[key]]<-a;warnings[[key]]<-warn
          rm(model);gc(verbose=FALSE)
        }
        d[,domain:=factor(original_domains,levels=c("Cognitive","Physical"))]
        fwrite(rbindlist(coefficients,fill=TRUE),file.path(tables,"model_coefficients.csv"))
        fwrite(rbindlist(model_audit,fill=TRUE),file.path(tables,"model_audit.csv"))
        fwrite(rbindlist(warnings,fill=TRUE),file.path(tables,"model_warnings.csv"))
      }
    }
    rm(d);gc(verbose=FALSE)
  }
  coef_tab<-rbindlist(coefficients,fill=TRUE)
  coef_tab[,`:=`(ci_low=estimate-1.96*se,ci_high=estimate+1.96*se)]
  fwrite(coef_tab,file.path(tables,"model_coefficients.csv"))
  status_coef<-coef_tab[grepl("^pc1_(dummy|up|down):domain",term)]
  baseline<-status_coef[variant=="primary",.(flow,panel,term,baseline_estimate=estimate,baseline_se=se)]
  comparison<-merge(status_coef,baseline,by=c("flow","panel","term"),all.x=TRUE)
  comparison[,`:=`(coefficient_change=estimate-baseline_estimate,
                   sign_preserved=sign(estimate)==sign(baseline_estimate))]
  fwrite(comparison,file.path(tables,"directional_coefficient_comparison.csv"))
  contribution_rows<-prevalence_rows<-identity_rows<-coverage_rows<-loadings<-list()
  for (system in si_systems()) {
    selected_system<-system
    initial<-cells[system==selected_system]
    status_we<-wage_education_status(status[[system]],system)
    loadings[[system]]<-status_we$loadings
    keys<-unique(initial[,.(entity,status_year,quintile)])
    if (anyDuplicated(keys$entity)) stop("Entity has multiple baseline statuses")
    joined<-merge(keys,status_we$lookup,by=c("entity","status_year"),all.x=TRUE,sort=FALSE)
    joined<-joined[order(entity)]
    matched<-joined[is.finite(status_we_0_100)]
    if (nrow(matched)<10L) stop("Too few matched endpoint entities")
    matched[,quintile_we:=make_quintiles(status_we_0_100)]
    matched[,system:=system]
    fwrite(matched,file.path(tables,paste0(tolower(system),"_wage_education_entity_status.csv")))
    fwrite(status_we$lookup,file.path(tables,paste0(tolower(system),"_wage_education_reference.csv")))
    migration<-matched[,.N,by=.(system,quintile,quintile_we)]
    fwrite(migration,file.path(tables,paste0(tolower(system),"_quintile_migration.csv")))
    coverage_rows[[system]]<-data.table(system=system,primary_entities=nrow(keys),
      matched_entities=nrow(matched),excluded_entities=nrow(keys)-nrow(matched),
      fraction_same_quintile=mean(matched$quintile==matched$quintile_we),
      status_year_min=min(matched$status_year),status_year_max=max(matched$status_year))
    variants<-list(primary_full=copy(initial),primary_matched=initial[entity %in% matched$entity])
    if (system=="ONET") for (variant in setdiff(names(maps),"primary")) {
      x<-copy(initial);map<-maps[[variant]]
      x[,domain:=map$domain[match(requirement,map$skill)]]
      if (anyNA(x$domain)) stop("Unmapped endpoint requirement")
      variants[[variant]]<-x
    }
    x<-copy(variants$primary_matched)
    x[,quintile:=matched$quintile_we[match(entity,matched$entity)]]
    variants[["wage_education_pc1"]]<-x
    for (variant in names(variants)) {
      message("Observed gap accounting: ",system," / ",variant)
      answer<-accounting(variants[[variant]],system,variant,cfg$draws,
                         cfg$seed+if(system=="ONET") 1000L else 2000L)
      contribution_rows[[paste(system,variant)]]<-answer$contributions
      prevalence_rows[[paste(system,variant)]]<-answer$prevalence
      identity_rows[[paste(system,variant)]]<-data.table(system=system,variant=variant,error=answer$error)
    }
  }
  contributions<-rbindlist(contribution_rows)
  old<-fread(paths[["primary_observed"]])
  check<-merge(contributions[variant=="primary_full"],old,by=c("system","domain","flow"),suffixes=c("_new","_old"))
  if (nrow(check)!=12L || max(abs(check$contribution_new-check$contribution_old))>1e-10)
    stop("Primary observed accounting does not reproduce published points")
  fwrite(contributions,file.path(tables,"observed_gap_contributions.csv"))
  fwrite(rbindlist(prevalence_rows),file.path(tables,"prevalence_by_quintile.csv"))
  fwrite(rbindlist(identity_rows),file.path(tables,"identity_audit.csv"))
  fwrite(rbindlist(coverage_rows),file.path(tables,"status_sample_audit.csv"))
  fwrite(rbindlist(loadings),file.path(tables,"wage_education_pca_loadings.csv"))
  hashes<-tools::md5sum(c(paths,script))
  fwrite(data.table(path=names(hashes),md5=unname(hashes)),file.path(tables,"input_fingerprints.csv"))
  saveRDS(cfg,file.path(out,"configuration.rds"))
  capture.output(sessionInfo(),file=file.path(out,"sessionInfo.txt"))
  print(contributions[flow=="net",.(system,variant,domain,
        change_pp=100*contribution,ci_low_pp=100*ci_low,ci_high_pp=100*ci_high)])
  message("Finished. Tables: ",tables)
}

main()
