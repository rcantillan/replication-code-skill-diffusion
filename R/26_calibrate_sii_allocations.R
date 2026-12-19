#!/usr/bin/env Rscript
# Reconstruct source credits, keeping the existing allocation convention:
# relative hazards exclude FE intercepts. Current endpoint probabilities are
# calibrated once, then held fixed during the Python bootstrap.
suppressPackageStartupMessages({library(data.table); library(fixest)})

import_sii_helpers <- function(path, names, envir) {
  found <- character()
  for (e in parse(path)) {
    if (is.call(e) && identical(e[[1L]], as.name('<-')) &&
        is.symbol(e[[2L]]) && as.character(e[[2L]]) %in% names &&
        is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name('function'))) {
      eval(e, envir); found <- c(found, as.character(e[[2L]]))
    }
  }
  if (!setequal(found, names)) stop('Missing shared functions in ', path)
}

main <- function() {
  args <- commandArgs(TRUE)
  cfg <- list(output='output/sii_decomposition', panels='A', systems=c('ONET','OOH'),
              threads=2L, check=FALSE, links=TRUE, pdf=FALSE, input_project=NULL)
  i <- 1L
  while (i <= length(args)) {
    key <- args[i]
    if (key == '--check-inputs') {cfg$check <- TRUE; i <- i+1L; next}
    if (key == '--without-links') {cfg$links <- FALSE; i <- i+1L; next}
    if (key == '--pdf-protocol') {cfg$pdf <- TRUE; i <- i+1L; next}
    if (!key %in% c('--output','--panels','--systems','--threads','--input-project') || i == length(args))
      stop('Invalid argument: ', key)
    value <- args[i+1L]
    if (key == '--output') cfg$output <- value
    if (key == '--panels') cfg$panels <- strsplit(value, ',', fixed=TRUE)[[1L]]
    if (key == '--systems') cfg$systems <- strsplit(value, ',', fixed=TRUE)[[1L]]
    if (key == '--threads') cfg$threads <- as.integer(value)
    if (key == '--input-project') cfg$input_project <- value
    i <- i+2L
  }
  if (any(!cfg$panels %in% c('A','B')) || any(!cfg$systems %in% c('ONET','OOH')) ||
      is.na(cfg$threads) || cfg$threads < 1L) stop('Invalid panel, system or thread count')
  script <- normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value=TRUE)))
  code_root <- dirname(dirname(script))
  root <- if (is.null(cfg$input_project)) code_root else normalizePath(cfg$input_project,mustWork=TRUE)
  setwd(root)
  source('R/lib/si_paths.R')
  source('R/lib/si_models.R')
  import_sii_helpers('R/21_fitted_endpoints.R',
                     c('coef_value','control_index','calibrate','load_endpoint',
                       'load_entity_status','prepare_endpoint','make_states'), environment())
  setDTthreads(cfg$threads)
  out <- normalizePath(if (grepl('^/',cfg$output)) cfg$output else file.path(code_root,cfg$output), mustWork=FALSE)
  allowed <- file.path(code_root,'output/sii_decomposition')
  if (out != allowed && !startsWith(out,paste0(allowed,'/'))) stop('Use dedicated SII output directory')
  all_states <- list()
  diagnostic_rows <- control_rows <- geometry_rows <- list()
  reference_paths <- character()
  for (s in cfg$systems) {
    endpoint_paths <- if (s=='ONET') c('analysis/onet/data/derived/onet_rca_endpoints.rds',
                                      'analysis/onet/data/derived/onet_rca_panel.rds') else
      'analysis/ooh/data/derived/ooh_longitudinal/04_endpoint_states.csv'
    if (any(!file.exists(endpoint_paths))) stop('Missing current endpoint inputs')
  }
  for (system_name in cfg$systems) {
    refpath <- if (system_name == 'ONET') 'analysis/onet/data/derived/occ_status_baseline_year.csv' else
      'analysis/ooh/data/derived/ooh_longitudinal/12_first_measurement_status.csv'
    id <- if (system_name == 'ONET') 'soc_code' else 'profile_id'
    reference <- fread(refpath, colClasses=list(character=id))
    reference_paths <- c(reference_paths,refpath)
    span <- diff(range(reference$status_pc1[is.finite(reference$status_pc1)]))
    if (!is.finite(span) || span <= 0) stop('Invalid status reference span')
    setorderv(reference,c(id,'year'))
    # Some occupations have an incomplete early reference row but a valid later
    # source measurement used by the fitted model. Use their earliest OBSERVED
    # status for source-map coordinates; do not substitute values or drop dyads.
    first <- reference[is.finite(status_pc1), .SD[1L], by=id]
    source_scores <- setNames(first$status_pc1, first[[id]])
    if (!cfg$check || cfg$pdf) {
      endpoint <- prepare_endpoint(system_name)$endpoint
      entities <- unique(endpoint[,.(entity,status_pc1)])
      if (anyDuplicated(entities$entity)) stop('Inconsistent initial status')
      rank_reference <- sort(entities$status_pc1)
      message('Current endpoints: ',system_name,' / ',nrow(entities),' entities / ',nrow(endpoint),' cells')
      if (cfg$pdf && system_name=='ONET' && uniqueN(endpoint[, .N,by=entity]$N)!=1L)
        stop('PDF protocol requires the same complete O*NET inventory for every occupation')
    }
    allocations <- list()
    reference_decile <- function(value) {
      # Empirical midpoint rank against the endpoint population; ties share rank.
      less <- findInterval(value,rank_reference,left.open=TRUE)
      leq <- findInterval(value,rank_reference)
      pmin(10L,pmax(1L,as.integer(floor((less+leq)/2/length(rank_reference)*10)+1L)))
    }
    # Each flow is loaded once; one system/flow at a time limits memory.
    for (flow_name in c('adoption','abandonment')) {
      spec <- si_specs(system_name,flow_name)
      modelpaths <- vapply(cfg$panels,function(p) sprintf(spec$model_path,p),character(1))
      coefs <- si_read_main_coefficients(root,system_name,flow_name)
      required <- c(spec$path,modelpaths)
      if (any(!file.exists(required))) stop('Missing input: ',paste(required[!file.exists(required)],collapse=', '))
      if (cfg$check) {
        check_data <- si_prepare_model(si_read_flow(root,system_name,flow_name,
                                    si_model_columns(system_name,spec))$data,system_name,spec)
        ids <- unique(as.character(check_data$source))
        absent <- ids[!is.finite(unname(source_scores[ids]))]
        if (length(absent)) stop('No observed status reference for modeled sources: ',paste(absent,collapse=', '))
        message('Link inputs and source-status coverage OK: ',system_name,' / ',flow_name)
        rm(check_data); gc(verbose=FALSE)
        next
      }
      message('Reading exact model input: ',system_name,' / ',flow_name)
      data <- si_prepare_model(si_read_flow(root,system_name,flow_name,
                                 si_model_columns(system_name,spec))$data,system_name,spec)
      for (panel_name in cfg$panels) {
        baseline <- endpoint[flow==flow_name]
        fit <- readRDS(sprintf(spec$model_path,panel_name))
        if (length(fit$nobs_origin)!=1L || fit$nobs_origin!=nrow(data)) stop('Model origin sample mismatch')
        removed <- fit$obs_selection$obsRemoved
        if (length(removed) && any(removed>=0L)) stop('Unexpected removed-row convention')
        x <- if (length(removed)) copy(data[removed]) else copy(data)
        if (nrow(x)!=fit$nobs) stop('Exact estimation sample mismatch')
        rm(fit); gc(verbose=FALSE)
        if (cfg$pdf) {
          # Average the fitted CONTROL INDEX, equivalently each numeric/dummy
          # design column at its exact-estimation-sample mean. Do not average
          # category codes or invent fractional factor levels.
          control_mean <- mean(control_index(x,coefs,panel_name,system_name))
          control_rows[[paste(system_name,flow_name,panel_name)]] <- data.table(
            system=system_name,flow=flow_name,panel=panel_name,mean_control_index=control_mean,
            exact_estimation_rows=nrow(x),input_project=root)
        }
        x <- x[as.character(target) %in% entities$entity]
        x[, eta_controls := control_index(x,coefs,panel_name,system_name)]
        if (cfg$pdf) x[,eta_controls:=control_mean]
        source_score <- unname(source_scores[as.character(x$source)])
        if (any(!is.finite(source_score)))
          stop('No observed status reference for modeled sources: ',
               paste(unique(as.character(x$source[!is.finite(source_score)])),collapse=', '))
        x[, source_decile := reference_decile(source_score)]
        gap100 <- 100*x$status_gap_pc1/span
        x[, gap_bin := as.integer(cut(gap100,c(-Inf,-50,-20,-5,5,20,50,Inf),
                                      labels=FALSE,right=FALSE))]
        chunks <- audits <- list()
        for (domain_name in c('Cognitive','Physical')) {
          z <- x[domain==domain_name]
          if (!nrow(z)) next
          jump <- coef_value(coefs,panel_name,domain_name,'pc1_dummy')
          up <- coef_value(coefs,panel_name,domain_name,'pc1_up')
          down <- coef_value(coefs,panel_name,domain_name,'pc1_down')
          delta <- coef_value(coefs,panel_name,domain_name,spec$distance)
          gap <- z$status_gap_pc1
          z[, h_full := exp(eta_controls + delta*get(spec$distance) + jump*(gap>0) +
                             up*pmax(0,gap) + down*pmin(0,gap))]
          z[, h_symmetric := exp(eta_controls + delta*get(spec$distance) +
                                  jump/2*(gap!=0) + (up-down)/2*abs(gap))]
          z[, h_distance := exp(eta_controls + delta*get(spec$distance))]
          if (any(!is.finite(z$h_full)|z$h_full<=0|!is.finite(z$h_symmetric)|z$h_symmetric<=0|
                  !is.finite(z$h_distance)|z$h_distance<=0))
            stop('Invalid relative hazards')
          setnames(z,c('target',spec$skill),c('entity','requirement'))
          z[, entity:=as.character(entity)]
          # Model files may contain target/requirement pairs outside the
          # retained endpoint inventory. They are not part of this estimand.
          z <- z[baseline[domain==domain_name,.(entity,requirement)],
                 on=.(entity,requirement),nomatch=0L]
          totals <- z[,.(H_full=sum(h_full),H_symmetric=sum(h_symmetric),H_distance=sum(h_distance),
                         sources=.N,event=first(get(spec$outcome)),outcomes=uniqueN(get(spec$outcome))),
                       by=.(entity,requirement)]
          p <- merge(totals,baseline[domain==domain_name,.(entity,requirement,endpoint_event=event)],
                     by=c('entity','requirement'),all.x=TRUE)
          if (anyNA(p) || any(p$outcomes!=1L) || any(p$event!=p$endpoint_event))
            stop('Model outcomes do not match current endpoint events')
          for (scenario in c('full','symmetric','distance')) {
            h <- paste0('H_',scenario); probability <- paste0('p_',scenario)
            p[,(probability):=calibrate(get(h),sum(event)),by=requirement]
            check <- p[,.(error=sum(get(probability))-sum(event)),by=requirement]
            if (max(abs(check$error))>1e-6) stop('Event calibration failed')
          }
          if (cfg$pdf) {
            # Coalitions: relatedness=1, even status=2, odd status=4.
            # All eight coalitions share the exact same eligible dyads.
            # gap above was formed before the endpoint semi-join; recompute
            # from retained rows so vector lengths/order cannot diverge.
            gg <- z$status_gap_pc1
            z[,even_log:=jump/2*(gg!=0)+(up-down)/2*abs(gg)]
            z[,odd_log:=jump*(gg>0)+up*pmax(0,gg)+down*pmin(0,gg)-even_log]
            for (mask in 0:7) {
              z[,h_coalition:=exp(eta_controls + if(bitwAnd(mask,1L)>0L) delta*get(spec$distance) else 0)]
              if (bitwAnd(mask,2L)>0L) z[,h_coalition:=h_coalition*exp(even_log)]
              if (bitwAnd(mask,4L)>0L) z[,h_coalition:=h_coalition*exp(odd_log)]
              hc <- z[,.(H=sum(h_coalition)),by=.(entity,requirement)]
              p[hc,on=.(entity,requirement),H_coalition:=i.H]
              col <- paste0('p_m',mask)
              p[,(col):=calibrate(H_coalition,sum(event)),by=requirement]
            }
            stopifnot(max(abs(p$p_m1-p$p_distance))<1e-8,
                      max(abs(p$p_m3-p$p_symmetric))<1e-8,
                      max(abs(p$p_m7-p$p_full))<1e-8)
          }
          allocations[[paste(flow_name,panel_name,domain_name)]] <-
            p[,.(entity,requirement,p_full,p_symmetric,p_distance,sources)][,`:=`(domain=domain_name,flow=flow_name)]
          if (cfg$pdf) {
            columns <- paste0('p_m',0:7)
            akey <- paste(flow_name,panel_name,domain_name)
            allocations[[akey]] <- merge(allocations[[akey]],p[,c('entity','requirement',columns),with=FALSE],
                                          by=c('entity','requirement'))
          }
          if (!cfg$links) {rm(z,p,totals,check); gc(verbose=FALSE); next}
          z <- merge(z,p[,.(entity,requirement,H_full,H_symmetric,p_full,p_symmetric)],
                     by=c('entity','requirement'),all.x=TRUE,sort=FALSE)
          z[, `:=`(credit_full=p_full*h_full/H_full,
                    credit_symmetric=p_symmetric*h_symmetric/H_symmetric)]
          if (cfg$pdf) {
            # Event mass under null, relatedness-only and full allocations,
            # attributed to sources without interpreting sources as transmitters.
            z <- merge(z,p[,.(entity,requirement,p_m0,p_m1,H_distance,sources)],
                       by=c('entity','requirement'),all.x=TRUE,sort=FALSE)
            z[,`:=`(credit_null=p_m0/sources,
                     credit_relatedness=p_m1*h_distance/H_distance)]
            target_rank <- (frank(entities$status_pc1,ties.method='average')-.5)/nrow(entities)
            z[,target_rank:=target_rank[match(entity,entities$entity)]]
            zgap <- 100*z$status_gap_pc1/span
            diagnostics <- list()
            for (scenario in c('null','relatedness','full')) {
              mass <- z[[paste0('credit_',scenario)]]
              for (threshold in c(5,10,20)) diagnostics[[paste(scenario,threshold)]] <- data.table(
                scenario=scenario,diagnostic='near_parity',threshold=threshold,
                numerator=sum(mass[abs(zgap)<threshold]),denominator=sum(mass))
              large <- abs(zgap)>=20
              middle <- z$target_rank>=.4 & z$target_rank<.6
              diagnostics[[paste(scenario,'middle_large')]] <- data.table(scenario=scenario,
                diagnostic='middle_targets_among_large_gaps',threshold=20,
                numerator=sum(mass[large & middle]),denominator=sum(mass[large]))
              diagnostics[[paste(scenario,'middle_all')]] <- data.table(scenario=scenario,
                diagnostic='middle_targets_all_events',threshold=20,
                numerator=sum(mass[middle]),denominator=sum(mass))
            }
            diagnostic_rows[[paste(system_name,panel_name,flow_name,domain_name)]] <-
              rbindlist(diagnostics)[,`:=`(system=system_name,panel=panel_name,flow=flow_name,domain=domain_name)]
            geometry_rows[[paste(system_name,panel_name,flow_name,domain_name)]] <- z[,
              .(eligible_source_requirement_links=.N,
                share_initial_holder_links_above_target=mean(status_gap_pc1<0),
                share_initial_holder_links_below_target=mean(status_gap_pc1>0),
                mean_abs_odd_log_hazard=mean(abs(odd_log))),by=entity][,
              `:=`(system=system_name,panel=panel_name,flow=flow_name,domain=domain_name)]
          }
          check <- z[,.(full=sum(credit_full),symmetric=sum(credit_symmetric)),by=.(entity,requirement)]
          check <- merge(check,p,by=c('entity','requirement'))
          error <- max(abs(c(check$full-check$p_full,check$symmetric-check$p_symmetric)))
          if (!is.finite(error)||error>1e-9) stop('Source credits do not sum to cell probabilities')
          chunks[[domain_name]] <- z[,.(credit_full=sum(credit_full),credit_symmetric=sum(credit_symmetric)),
                          by=.(entity,source_decile,gap_bin)][,`:=`(domain=domain_name,flow=flow_name)]
          audits[[domain_name]] <- data.table(system=system_name,panel=panel_name,flow=flow_name,
                            domain=domain_name,dyads=nrow(z),cells=nrow(p),credit_max_error=error)
          rm(z,p,totals,check); gc(verbose=FALSE)
        }
        if (cfg$links) {
          dir.create(file.path(out,'links'),recursive=TRUE,showWarnings=FALSE)
          prefix <- file.path(out,'links',paste(system_name,panel_name,flow_name,sep='_'))
          fwrite(rbindlist(chunks),paste0(prefix,'_credits.csv'))
          fwrite(rbindlist(audits),paste0(prefix,'_audit.csv'))
          message('Source credits passed: ',system_name,' / ',panel_name,' / ',flow_name)
        }
        rm(x); gc(verbose=FALSE)
      }
      rm(data); gc(verbose=FALSE)
    }
    if (!cfg$check) for (panel_name in cfg$panels) {
      allocated <- rbindlist(allocations[grepl(paste0(' ',panel_name,' '),names(allocations),fixed=TRUE)])
      state <- make_states(endpoint,allocated,system_name,panel_name)
      if (cfg$pdf) {
        columns <- paste0('p_m',0:7)
        state <- merge(state,allocated[,c('entity','requirement',columns),with=FALSE],
                       by=c('entity','requirement'),all.x=TRUE)
        for (mask in 0:7) {
          col <- paste0('p_m',mask); statecol <- paste0('state_m',mask)
          state[is.na(get(col)),(col):=event]
          state[,(statecol):=ifelse(flow=='adoption',get(col),1-get(col))]
        }
      }
      all_states[[paste(system_name,panel_name)]] <- state
      if (cfg$links) {
        pieces <- lapply(c('adoption','abandonment'),function(flow_name)
          fread(file.path(out,'links',paste0(system_name,'_',panel_name,'_',flow_name,'_credits.csv')),
                colClasses=list(character='entity')))
        fwrite(rbindlist(pieces),file.path(out,'links',paste0(system_name,'_',panel_name,'_credits.csv')))
      }
    }
  }
  if (!cfg$check) {
    dir.create(file.path(out,'links'),recursive=TRUE,showWarnings=FALSE)
    fwrite(rbindlist(all_states),file.path(out,'endpoint_cells.csv'))
    if (cfg$pdf) {
      fwrite(rbindlist(control_rows),file.path(out,'controls_at_means.csv'))
      if (length(diagnostic_rows)) fwrite(rbindlist(diagnostic_rows),file.path(out,'source_diagnostics.csv'))
      if (length(geometry_rows)) fwrite(rbindlist(geometry_rows),file.path(out,'target_source_geometry.csv'))
    }
    dependencies <- c(script,reference_paths,'analysis/onet/data/derived/onet_rca_endpoints.rds',
                      'analysis/onet/data/derived/onet_rca_panel.rds',
                      'analysis/ooh/data/derived/ooh_longitudinal/04_endpoint_states.csv',
                      'R/lib/si_models.R',
                      'R/21_fitted_endpoints.R')
    for (s in cfg$systems) for (f in c('adoption','abandonment')) {
      spec <- si_specs(s,f)
      coefpath <- if (s=='ONET') sprintf('analysis/onet/output/tables/baseline_status/coefs_%s.csv',f) else
        sprintf('analysis/ooh/output/tables/baseline_status/coefs_%s.csv',f)
      dependencies <- c(dependencies,spec$path,coefpath,
                         vapply(cfg$panels,function(p) sprintf(spec$model_path,p),character(1)))
    }
    dependencies <- unique(dependencies)
    dependencies <- ifelse(grepl('^/',dependencies),dependencies,file.path(root,dependencies))
    hashes <- tools::md5sum(dependencies[file.exists(dependencies)])
    fwrite(data.table(path=names(hashes),md5=unname(hashes)),file.path(out,'links/input_fingerprints.csv'))
    capture.output(sessionInfo(),file=file.path(out,'links/sessionInfo.txt'))
  }
}
main()
