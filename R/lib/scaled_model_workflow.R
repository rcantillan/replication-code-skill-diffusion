if (!phase %in% c('descriptive','models')) stop('Use descriptive or models')
script <- normalizePath(sub('^--file=','',grep('^--file=',commandArgs(FALSE),value=TRUE)))
root <- normalizePath(file.path(dirname(script),'..'));setwd(root)
source('R/lib/status_scale.R')
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
setDTthreads(2L)
dest <- file.path(root,'output/status_0_100')
for (folder in c('tables','models','logs')) dir.create(file.path(dest,folder),recursive=TRUE,showWarnings=FALSE)
audits <- bins <- coefficients <- comparisons <- list()
merge_saved <- function(fresh,path) {
 if(file.exists(path)) {
  previous<-fread(path)
  if('system' %in% names(previous)) fresh<-rbindlist(list(previous[!system %in% si_systems()],fresh),fill=TRUE)
 }
 fwrite(fresh,path)
}
for (system in si_systems()) {
 status_path <- if (system=='ONET') 'analysis/onet/data/derived/occ_status_baseline_year.csv' else
   'analysis/ooh/data/derived/ooh_longitudinal/12_first_measurement_status.csv'
 status <- fread(status_path)
 raw <- if ('status_pc1_raw' %in% names(status)) status$status_pc1_raw else status$status_pc1
 parameters <- pc1_scale_parameters(raw)
 status[, `:=`(status_pc1_raw=raw,status_pc1=pc1_to_0_100(raw,parameters))]
 fwrite(status,file.path(dest,'tables',paste0(tolower(system),'_status.csv')))
 fwrite(as.data.table(parameters),file.path(dest,'tables',paste0(tolower(system),'_scale.csv')))
 for (flow in c('adoption','abandonment')) {
  message(phase,': ',system,' ',flow)
  spec<-si_specs(system,flow)
  columns<-if(phase=='models') unique(c(si_model_columns(system,spec),
    'status_source_pc1','status_target_pc1','status_source_pc1_raw','status_target_pc1_raw')) else NULL
  z <- si_read_flow(root,system,flow,columns);d <- z$data;rm(z);invisible(gc())
  raw_source <- if ('status_source_pc1_raw' %in% names(d)) d$status_source_pc1_raw else d$status_source_pc1
  raw_target <- if ('status_target_pc1_raw' %in% names(d)) d$status_target_pc1_raw else d$status_target_pc1
  original_gap <- raw_target-raw_source
  d[, `:=`(status_source_pc1=pc1_to_0_100(raw_source,parameters),
            status_target_pc1=pc1_to_0_100(raw_target,parameters))]
  d[, status_gap_pc1 := status_target_pc1-status_source_pc1]
  error <- max(abs(d$status_gap_pc1-parameters$multiplier*original_gap),na.rm=TRUE)
  sign_changes <- sum(sign(d$status_gap_pc1)!=sign(original_gap),na.rm=TRUE)
  stopifnot(error<1e-10,sign_changes==0L)
  audits[[paste(system,flow)]] <- data.table(system,flow,rows=nrow(d),
    pc1_min=parameters$min,pc1_max=parameters$max,multiplier=parameters$multiplier,
    max_transformation_error=error,sign_changes=sign_changes)
  if (phase=='descriptive') {
   x <- d[is.finite(status_gap_pc1) & domain %in% c('Cognitive','Physical'),
          .(gap=status_gap_pc1,event=get(spec$outcome),domain)]
   edges <- unique(as.numeric(quantile(x$gap,seq(0,1,length.out=26L))))
   x[, bin := cut(gap,edges,include.lowest=TRUE,labels=FALSE)]
   tab <- x[,.(gap=mean(gap),opportunities=.N,events=sum(event),rate=mean(event)),by=.(bin,domain)]
   tab[, `:=`(system=system,flow=flow)]
   minimum_cell <- if (system=='ONET') 4000L else 100L
   tab[, displayed := opportunities>=minimum_cell]
   bins[[paste(system,flow)]] <- tab
   rm(x)
  } else {
   keep<-si_model_columns(system,spec)
   discard<-setdiff(names(d),keep)
   if(length(discard)) d[,(discard):=NULL]
   rm(raw_source,raw_target,original_gap);invisible(gc())
   d <- si_prepare_model(d,system,spec)
   native_table<-si_read_main_coefficients(root,system,flow)
   for (panel in c('A','B')) {
    message('Fitting ',system,' ',flow,' panel ',panel)
    panel_name<-panel
    reference<-native_table[panel==panel_name]
    b<-setNames(reference$estimate,reference$term)
    slope<-grepl('^pc1_(up|down):',names(b))
    b[slope]<-b[slope]/parameters$multiplier
    reference_n<-unique(reference$n_observations)
    if(length(reference_n)!=1L)stop('Inconsistent reference sample size')
    model_path<-file.path(dest,'models',paste0(tolower(system),'_',flow,'_panel',panel,'.rds'))
    m<-NULL
    if(file.exists(model_path)) {
      cached<-tryCatch(readRDS(model_path),error=function(e)NULL)
      if(!is.null(cached)) {
        units<-attr(cached,'status_scale')
        valid<-isTRUE(cached$convStatus) && identical(as.integer(cached$nobs_origin),as.integer(nrow(d))) &&
          cached$nobs==reference_n && setequal(names(coef(cached)),names(b)) &&
          !is.null(units) && isTRUE(all.equal(as.numeric(units$multiplier),as.numeric(parameters$multiplier)))
        if(valid) {
          core<-grepl('^(pc1_(up|down|dummy)|structural_relatedness):',names(b))
          valid<-max(abs(coef(cached)[names(b)][core]-b[core]))<1e-6 &&
            max(abs(coef(cached)[names(b)]-b)/(1+abs(b)))<1e-3
        }
        if(valid){m<-cached;message('Reusing validated completed model: ',flow,' ',panel)}
        rm(cached);invisible(gc())
      }
    }
    if(is.null(m))m <- si_fit(d,system,spec,panel,glm_iter=500L)
    attr(m,'status_scale') <- c(parameters,list(units='PC1 points on 0-100 scale'))
    saveRDS(m,file.path(dest,'models',paste0(tolower(system),'_',flow,'_panel',panel,'.rds')))
    tab <- si_coefficients(m,system,flow,panel,'pc1_0_100')
    tab[, `:=`(iterations=m$iterations,converged=m$convStatus)]
    key <- paste(system,flow,panel)
    coefficients[[key]] <- tab
    merge_saved(rbindlist(coefficients,fill=TRUE),file.path(dest,'tables/coefficients.csv'))
    matched <- intersect(names(b),names(coef(m)))
    comparisons[[key]] <- data.table(system,flow,panel,
       observations_old=reference_n,observations_new=nobs(m),converged=m$convStatus,
       iterations=m$iterations,max_coefficient_error=max(abs(coef(m)[matched]-b[matched])),
       identical_coefficient_terms=setequal(names(b),names(coef(m))))
    merge_saved(rbindlist(comparisons),file.path(dest,'tables/refit_equivalence.csv'))
    rm(m);invisible(gc())
   }
  }
  rm(list=intersect(c('d','raw_source','raw_target','original_gap'),ls()));invisible(gc())
 }
}
merge_saved(rbindlist(audits),file.path(dest,'tables/scale_audit.csv'))
if (phase=='descriptive') merge_saved(rbindlist(bins),file.path(dest,'tables/descriptive_bins.csv'))
message('Completed ',phase,': ',dest)
