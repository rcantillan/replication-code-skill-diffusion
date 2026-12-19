#!/usr/bin/env Rscript
# Quantify three-way covariance repair without changing the inference policy.
suppressPackageStartupMessages({library(data.table);library(fixest)})
script<-normalizePath(sub('^--file=','',grep('^--file=',commandArgs(FALSE),value=TRUE)))
root<-normalizePath(file.path(dirname(script),'..'));setwd(root)
source('R/lib/si_paths.R');source('R/lib/si_models.R')
source('R/lib/status_scale.R')
args<-commandArgs(TRUE);check_only<-identical(args,'--check')
if(!check_only && (length(args)!=1L||!nzchar(args[1L])))stop('Use --check OR NEW_OUTPUT_DIRECTORY')
setDTthreads(2L)
# Same spectral flooring used by the installed fixest version, checked against its API.
repair<-function(V) {
 e<-eigen(V,symmetric=TRUE)
 if(all(e$values>0))return(V)
 z<-tcrossprod(e$vectors%*%diag(pmax(e$values,1e-16),nrow(V)),e$vectors)
 dimnames(z)<-dimnames(V);z
}
# Exercise the explicit cluster-vector API, including observations removed by FE.
set.seed(20261108)
toy<-data.table(source=sample(1:30,1200,TRUE),target=sample(1:33,1200,TRUE),skill=sample(1:14,1200,TRUE),x=rnorm(1200),z=rnorm(1200))
toy[,y:=rbinom(.N,1,1-exp(-exp(-1+.25*x-.2*z)))];toy[source==1,y:=0L]
tm<-suppressMessages(feglm(y~x+z,data=toy,family=binomial('cloglog'),fixef=c('source','skill'),cluster=c('source','target','skill'),lean=FALSE,notes=FALSE,nthreads=2))
tr<-suppressWarnings(vcov_cluster(tm,cluster=as.list(toy[,.(source,target,skill)]),vcov_fix=FALSE))
tf<-suppressWarnings(vcov_cluster(tm,cluster=as.list(toy[,.(source,target,skill)]),vcov_fix=TRUE))
stopifnot(max(abs(tf-vcov(tm)))<1e-10,max(abs(repair(tr)-tf))<1e-10)
rm(toy,tm,tr,tf)
needed<-character()
for(system in si_systems()) {
 needed<-c(needed,sprintf('output/status_0_100/tables/%s_scale.csv',tolower(system)))
 for(flow in c('adoption','abandonment'))needed<-c(needed,si_specs(system,flow)$path,
 sprintf('output/status_0_100/models/%s_%s_panel%s.rds',tolower(system),flow,c('A','B')))
}
if(any(!file.exists(needed)))stop('Missing inputs: ',paste(needed[!file.exists(needed)],collapse=', '))
message('Preflight OK: raw/repaired covariance API tested, including FE row removal; all inputs present.')
if(check_only)quit(save='no',status=0L)
dest<-args[1L];if(file.exists(dest)||dir.exists(dest))stop('Choose a NEW output directory')
dir.create(dest,recursive=TRUE,showWarnings=FALSE);if(!dir.exists(dest))stop('Cannot create output directory')
for(folder in c('matrices','tables'))dir.create(file.path(dest,folder))
writeLines(capture.output(sessionInfo()),file.path(dest,'sessionInfo.txt'))
fwrite(data.table(path=needed,bytes=file.info(needed)$size,modified=as.character(file.info(needed)$mtime)),file.path(dest,'input_manifest.csv'))
writeLines(c(paste('Script MD5:',unname(tools::md5sum(script))),
 'Re-estimates the eight unchanged primary published-unit models with lean=FALSE to obtain scores.',
 'Uses original risk sets and primary distances, not the new LOO/common-sample sensitivity fits.',
 'Computes unrepaired and repaired source/target/requirement clustered covariance.',
 'Also transforms the SAME unrepaired covariance to native PC1 units, repairs it there, and maps back.',
 'Native repair is a coordinate-sensitivity diagnostic, not an independently re-estimated covariance.',
 'Invalid negative raw variances receive NA standard errors, not invented confidence intervals.',
 'Raw covariance is a diagnostic; this script does not recommend it as a replacement estimator.',
 'Only small matrices, coefficient/contrast diagnostics and logs are saved; full score matrices are discarded.',
 'Original models, manuscript and figures are unchanged.'),file.path(dest,'README.txt'))
summary_rows<-term_rows<-contrast_rows<-list()
for(system in si_systems())for(flow in c('adoption','abandonment')) {
 message('Reading ',system,' ',flow)
 spec<-si_specs(system,flow)
 # Use the primary model's transform-before-subtraction convention.
 status_path <- if (system == 'ONET')
   'analysis/onet/data/derived/occ_status_baseline_year.csv' else
   'analysis/ooh/data/derived/ooh_longitudinal/12_first_measurement_status.csv'
 reference <- fread(status_path)
 raw_status <- if ('status_pc1_raw' %in% names(reference))
   reference$status_pc1_raw else reference$status_pc1
 sc <- pc1_scale_parameters(raw_status)
 saved_scale <- fread(sprintf('output/status_0_100/tables/%s_scale.csv', tolower(system)))
 stopifnot(nrow(saved_scale) == 1L, isTRUE(all.equal(saved_scale$multiplier, sc$multiplier)))
 keep <- si_model_columns(system, spec)
 role_columns <- c('status_source_pc1', 'status_target_pc1',
                   'status_source_pc1_raw', 'status_target_pc1_raw')
 d <- si_read_flow(root, system, flow, unique(c(keep, role_columns)))$data
 d[, status_gap_pc1 := pc1_to_0_100(status_target_pc1_raw, sc) -
                       pc1_to_0_100(status_source_pc1_raw, sc)]
 d[, (role_columns) := NULL]
 d <- si_prepare_model(d, system, spec)
 invisible(gc())
 panels <- if (system == 'ONET' && flow == 'adoption') c('B', 'A') else c('A', 'B')
 for (panel in panels) {
   message('Refitting for covariance scores: ',system,' ',flow,' ',panel,' (higher memory use than lean fits)')
   m<-feglm(fml=si_formula(system,spec,panel),data=d,family=binomial('cloglog'),
     fixef=c(if(panel=='A')'source'else'target',spec$skill),cluster=c('source','target',spec$skill),
     mem.clean=TRUE,nthreads=2L,lean=FALSE,glm.iter=500L)
   if(!isTRUE(m$convStatus))stop('Refit failed to converge')
   base<-si_read_compact_model(sprintf('output/status_0_100/models/%s_%s_panel%s.rds',tolower(system),flow,panel))
   stopifnot(identical(names(coef(m)),names(coef(base))),nobs(m)==nobs(base),
    identical(m$obs_selection$obsRemoved,base$obs_selection$obsRemoved))
   difference <- coef(m) - coef(base)
   coef_error <- max(abs(difference))
   if (coef_error > 1e-6) {
     details <- data.table(term=names(difference), reference=unname(coef(base)),
                           refit=unname(coef(m)), difference=unname(difference))
     fwrite(details, file.path(dest, 'tables', paste0('coefficient_mismatch_',
                     tolower(system), '_', flow, '_panel', panel, '.csv')))
     term <- names(difference)[which.max(abs(difference))]
     stop('Refit differs from baseline in ', system, '/', flow, '/', panel,
          ': ', term, ', absolute difference ', format(coef_error, digits=12))
   }
   cluster_data<-as.list(d[,c('source','target',spec$skill),with=FALSE])
   raw<-vcov_cluster(m,cluster=cluster_data,vcov_fix=FALSE)
   fixed<-vcov_cluster(m,cluster=cluster_data,vcov_fix=TRUE)
   stopifnot(max(abs(repair(raw)-fixed))<1e-9)
   b<-coef(m);T<-rep(1,length(b));T[grepl('^pc1_(up|down):',names(b))]<-sc$multiplier
   raw_native<-raw*outer(T,T)
   fixed_native_back<-repair(raw_native)/outer(T,T)
   covs<-list(raw=raw,repaired_published=fixed,repaired_native_back=fixed_native_back)
   ev<-eigen(raw,symmetric=TRUE,only.values=TRUE)$values
   neg<-ev[ev<0];positive<-sum(ev[ev>0])
   keep_idx<-if(length(m$obs_selection$obsRemoved))seq_len(nrow(d))[m$obs_selection$obsRemoved]else seq_len(nrow(d))
   summary_rows[[length(summary_rows)+1L]]<-data.table(system,flow,panel,n=nobs(m),terms=length(b),
     source_clusters=uniqueN(d$source[keep_idx]),target_clusters=uniqueN(d$target[keep_idx]),
     requirement_clusters=uniqueN(d[[spec$skill]][keep_idx]),
     min_eigenvalue=min(ev),max_eigenvalue=max(ev),negative_eigenvalues=length(neg),
     negative_spectral_mass_fraction=if(positive>0)sum(abs(neg))/positive else NA_real_,
     relative_frobenius_repair=sqrt(sum((fixed-raw)^2))/sqrt(sum(raw^2)),
     max_refit_coefficient_error=coef_error,max_saved_covariance_error=max(abs(fixed-vcov(base))),
     max_coordinate_repair_difference=max(abs(fixed-fixed_native_back)))
   saveRDS(list(coefficients=b,matrices=covs,status_multiplier=sc$multiplier,
     covariance_attributes=attributes(raw)[setdiff(names(attributes(raw)),c('dim','dimnames'))]),
     file.path(dest,'matrices',paste0(tolower(system),'_',flow,'_panel',panel,'.rds')))
   for(term in names(b)[grepl('^pc1_',names(b))]) {
     for(variant in names(covs)) {
       variance<-covs[[variant]][term,term];se<-if(is.finite(variance)&&variance>=0)sqrt(variance)else NA_real_
       term_rows[[length(term_rows)+1L]]<-data.table(system,flow,panel,term,variant,
          estimate=b[term],variance,se,ci_low=b[term]-1.96*se,ci_high=b[term]+1.96*se)
     }
   }
   for(dom in c('Cognitive','Physical')) {
     gvec<-d[as.character(domain)==dom,status_gap_pc1]
     if(length(m$obs_selection$obsRemoved)) {
       kept<-seq_len(nrow(d))[m$obs_selection$obsRemoved]
       gvec<-d[kept][as.character(domain)==dom,status_gap_pc1]
     }
     gaps<-unique(as.numeric(quantile(gvec,c(.1,.25,.5,.75,.9))))
     magnitudes<-unique(as.numeric(quantile(abs(gvec),c(.25,.5,.75))))
     definitions<-rbind(data.table(kind='own_gap_h',gap=gaps),data.table(kind='opposite_gap_h_plus_minus',gap=magnitudes))
     terms<-paste0(c('pc1_dummy','pc1_up','pc1_down'),':domain',dom)
     if(!all(terms%in%names(b)))stop('Missing status terms')
     for(j in seq_len(nrow(definitions))) {
       g<-definitions$gap[j];kind<-definitions$kind[j]
       x<-setNames(rep(0,length(b)),names(b))
       x[terms]<-if(kind=='own_gap_h')c(as.numeric(g>0),max(g,0),min(g,0))else c(1,g,g)
       estimate<-sum(x*b)
       for(variant in names(covs)) {
         variance<-as.numeric(t(x)%*%covs[[variant]]%*%x)
         se<-if(is.finite(variance)&&variance>=0)sqrt(variance)else NA_real_
         contrast_rows[[length(contrast_rows)+1L]]<-data.table(system,flow,panel,domain=dom,
           kind,gap=g,variant,estimate,variance,se,ci_low=estimate-1.96*se,ci_high=estimate+1.96*se)
       }
     }
   }
   fwrite(rbindlist(summary_rows),file.path(dest,'tables/covariance_summary.csv'))
   fwrite(rbindlist(term_rows),file.path(dest,'tables/status_term_uncertainty.csv'))
   fwrite(rbindlist(contrast_rows),file.path(dest,'tables/status_contrast_uncertainty.csv'))
   rm(m,base,cluster_data,raw,fixed,raw_native,fixed_native_back,covs,gvec);invisible(gc())
 }
 rm(d);invisible(gc())
}
writeLines('Completed eight covariance diagnostics. No primary assets or inference policy changed.',file.path(dest,'COMPLETED.txt'))
message('DONE: ',file.path(dest,'tables/covariance_summary.csv'))
