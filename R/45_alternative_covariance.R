#!/usr/bin/env Rscript
# Leading score-component variance sensitivities, positive by construction.
# Not a replacement of the primary estimator and not a coverage certification.
suppressPackageStartupMessages({library(data.table);library(fixest)})
script<-normalizePath(sub('^--file=','',grep('^--file=',commandArgs(FALSE),value=TRUE)))
root<-normalizePath(file.path(dirname(script),'..'));setwd(root)
source('R/lib/si_paths.R');source('R/lib/si_models.R')
source('R/lib/status_scale.R')
a<-commandArgs(TRUE);check<-identical(a,'--check')
if(!check&&length(a)!=1L)stop('Use --check OR NEW_OUTPUT_DIRECTORY')
setDTthreads(2L)
aggregate_scores<-function(scores,group)rowsum(scores,as.character(group),reorder=TRUE)
components<-function(m,source_ids,target_ids,requirement_ids) {
 S<-m$scores;B<-m$cov.iid
 stopifnot(nrow(S)==length(source_ids),length(source_ids)==length(target_ids),length(target_ids)==length(requirement_ids))
 A<-aggregate_scores(S,source_ids);T<-aggregate_scores(S,target_ids);R<-aggregate_scores(S,requirement_ids)
 actors<-sort(unique(c(as.character(source_ids),as.character(target_ids))))
 N<-matrix(0,length(actors),ncol(S),dimnames=list(actors,colnames(S)))
 N[match(rownames(A),actors),]<-A
 N[match(rownames(T),actors),]<-N[match(rownames(T),actors),,drop=FALSE]+T
 influence<-lapply(list(source=A,target=T,requirement=R,shared_node=N),function(z)z%*%B)
 V<-lapply(influence,crossprod)
 for(i in seq_along(V))dimnames(V[[i]])<-list(names(coef(m)),names(coef(m)))
 list(variances=V,clusters=c(source=nrow(A),target=nrow(T),requirement=nrow(R),shared_node=nrow(N)),
   max_mean_score=max(abs(colMeans(S))))
}
# Numerical identity against the installed package's unadjusted one-way sandwich.
set.seed(20261109)
toy<-data.table(source=sample(1:30,1500,TRUE),target=sample(1:35,1500,TRUE),skill=sample(1:15,1500,TRUE),x=rnorm(1500),z=rnorm(1500))
toy[,y:=rbinom(.N,1,1-exp(-exp(-.7+.2*x-.15*z)))];toy[source==1,y:=0L]
m<-feglm(y~x+z,data=toy,family=binomial('cloglog'),fixef=c('source','skill'),vcov='iid',lean=FALSE,notes=FALSE,nthreads=2)
keep<-if(length(m$obs_selection$obsRemoved))seq_len(nrow(toy))[m$obs_selection$obsRemoved]else seq_len(nrow(toy))
c<-components(m,toy$source[keep],toy$target[keep],toy$skill[keep])
ref<-vcov_cluster(m,cluster=list(source=toy$source),ssc=ssc(K.adj=FALSE,G.adj=FALSE),vcov_fix=FALSE)
stopifnot(max(abs(c$variances$source-ref))<1e-10)
# Also check a shared-actor block against direct incident-score summation.
for(node in unique(c(toy$source[keep],toy$target[keep]))) {
 w<-as.integer(toy$source[keep]==node)+as.integer(toy$target[keep]==node)
 direct<-colSums(m$scores*w)
 summed<-colSums(m$scores[toy$source[keep]==node,,drop=FALSE])+colSums(m$scores[toy$target[keep]==node,,drop=FALSE])
 stopifnot(max(abs(direct-summed))<1e-10)
}
rm(toy,m,ref,c);invisible(gc())
needed<-character()
for(system in si_systems())for(flow in c('adoption','abandonment'))needed<-c(needed,
 si_specs(system,flow)$path,sprintf('output/status_0_100/models/%s_%s_panel%s.rds',tolower(system),flow,c('A','B')),
 sprintf('output/status_0_100/tables/%s_scale.csv',tolower(system)))
if(any(!file.exists(needed)))stop('Missing inputs: ',paste(needed[!file.exists(needed)],collapse=', '))
message('Preflight OK: score aggregation matches unadjusted one-way covariance; shared-actor aggregation checked; inputs present.')
if(check)quit(save='no',status=0L)
out<-a[1L];if(dir.exists(out)||file.exists(out))stop('Choose a new output directory')
dir.create(out,recursive=TRUE,showWarnings=FALSE);if(!dir.exists(out))stop('Cannot create output directory')
for(folder in c('matrices','tables'))dir.create(file.path(out,folder))
writeLines(capture.output(sessionInfo()),file.path(out,'sessionInfo.txt'))
fwrite(data.table(path=needed,bytes=file.info(needed)$size,modified=as.character(file.info(needed)$mtime)),file.path(out,'input_manifest.csv'))
writeLines(c('POSITIVE SCORE-COMPONENT SENSITIVITY; no primary assets or estimators replaced.',
 'Refit the eight unchanged primary models once to obtain FE-adjusted scores and inverse-information bread.',
 'Role-separated variance: sum of source, target and requirement score-cluster outer products.',
 'Shared-occupation variance: sum of incident-node score outer products plus requirement score outer products.',
 'For each occupation, incident scores add its appearances in both roles; this allows cross-role covariance.',
 'Both sums are PSD by construction, with no negative-eigenvalue truncation or ridge.',
 'The primary cluster-size and parameter-count correction is used as one common scalar for both sensitivities.',
 'These retain leading component terms and omit intersection subtraction. They are not the exact finite-sample union-of-dependencies sandwich.',
 'Interpretation requires exchangeability/dissociation and nondegenerate leading dependence components, plus a regular, identifiable model.',
 'Shared-node extension is an application-specific leading-component sensitivity, not a theorem validating this irregular FE-cloglog design.',
 'Do not describe either interval as automatically conservative or guaranteed to have nominal coverage.',
 'Report both alternatives, including lost precision; do not select by significance.',
 'PCA, domains, dates, distances and eligible risk sets stay fixed. This does not propagate their measurement uncertainty.',
 'Normal pointwise 95% Wald intervals are supplied, without multiplicity correction.',
 'References: Davezies et al. https://arxiv.org/abs/1807.07925 ; exchangeable/dyadic structures https://arxiv.org/abs/1906.11293 ; Aronow et al. https://arxiv.org/abs/1312.3398'),file.path(out,'METHOD_AND_LIMITS.txt'))
audits<-coef_rows<-contrast_rows<-list()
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
   message('Refitting for score components: ',system,' ',flow,' ',panel)
   m<-feglm(si_formula(system,spec,panel),data=d,family=binomial('cloglog'),
     fixef=c(if(panel=='A')'source'else'target',spec$skill),cluster=c('source','target',spec$skill),
     lean=FALSE,mem.clean=TRUE,nthreads=2L,glm.iter=500L)
   base<-si_read_compact_model(sprintf('output/status_0_100/models/%s_%s_panel%s.rds',tolower(system),flow,panel))
   stopifnot(isTRUE(m$convStatus),nobs(m)==nobs(base),identical(names(coef(m)),names(coef(base))),
     identical(m$obs_selection$obsRemoved,base$obs_selection$obsRemoved))
   difference <- coef(m) - coef(base)
   err <- max(abs(difference))
   if (err > 1e-6) {
     details <- data.table(term=names(difference), reference=unname(coef(base)),
                           refit=unname(coef(m)), difference=unname(difference))
     fwrite(details, file.path(out, 'tables', paste0('coefficient_mismatch_',
                     tolower(system), '_', flow, '_panel', panel, '.csv')))
     term <- names(difference)[which.max(abs(difference))]
     stop('Refit differs from baseline in ', system, '/', flow, '/', panel,
          ': ', term, ', absolute difference ', format(err, digits=12))
   }
   idx<-if(length(m$obs_selection$obsRemoved))seq_len(nrow(d))[m$obs_selection$obsRemoved]else seq_len(nrow(d))
   comp<-components(m,d$source[idx],d$target[idx],d[[spec$skill]][idx])
   # Check the sandwich identity on actual data before using the components.
   check_one<-vcov_cluster(m,cluster=list(source=d$source),ssc=ssc(K.adj=FALSE,G.adj=FALSE),vcov_fix=FALSE)
   sandwich_error<-max(abs(comp$variances$source-check_one))
   if(sandwich_error>1e-8*max(1,max(abs(check_one))))stop('Score-bread identity failed')
   primary<-vcov(base);K<-attr(primary,'df.K');G<-attr(primary,'min_cluster_size')
   stopifnot(length(K)==1L,length(G)==1L,G>1,nobs(m)>K)
   correction<-G/(G-1)*(nobs(m)-1)/(nobs(m)-K)
   V<-list(primary_repaired=primary,
     positive_role_components=correction*(comp$variances$source+comp$variances$target+comp$variances$requirement),
     positive_shared_occupation=correction*(comp$variances$shared_node+comp$variances$requirement))
   for(variant in names(V)[-1]) {
     ev<-eigen(V[[variant]],symmetric=TRUE,only.values=TRUE)$values
     if(min(ev)< -1e-10*max(1,max(ev)))stop('Unexpected non-PSD component sum')
   }
   b<-coef(m)
   saveRDS(list(coefficients=b,matrices=V,component_cluster_counts=comp$clusters,correction=correction),
     file.path(out,'matrices',paste0(tolower(system),'_',flow,'_panel',panel,'.rds')))
   audits[[length(audits)+1L]]<-data.table(system,flow,panel,n=nobs(m),
      source_clusters=comp$clusters['source'],target_clusters=comp$clusters['target'],
      requirement_clusters=comp$clusters['requirement'],shared_occupations=comp$clusters['shared_node'],
      max_coefficient_error=err,sandwich_identity_error=sandwich_error,max_mean_score=comp$max_mean_score)
   for(term in names(b)[grepl('^pc1_',names(b))])for(variant in names(V)) {
     variance<-V[[variant]][term,term]
     if(variance<0)stop('Negative status variance')
     se<-sqrt(variance)
     coef_rows[[length(coef_rows)+1L]]<-data.table(system,flow,panel,term,variant,
       estimate=b[term],se,ci_low=b[term]-1.96*se,ci_high=b[term]+1.96*se)
   }
   for(dom in c('Cognitive','Physical')) {
     gaps<-d$status_gap_pc1[idx][as.character(d$domain[idx])==dom]
     grid_gaps<-unique(as.numeric(quantile(gaps,c(.1,.25,.5,.75,.9))))
     grid_magnitudes<-unique(as.numeric(quantile(abs(gaps),c(.25,.5,.75))))
     grid<-rbind(data.table(kind='own_gap_h',gap=grid_gaps),data.table(kind='opposite_gap_h_plus_minus',gap=grid_magnitudes))
     terms<-paste0(c('pc1_dummy','pc1_up','pc1_down'),':domain',dom)
     for(j in seq_len(nrow(grid))) {
       g<-grid$gap[j];kind<-grid$kind[j];x<-setNames(rep(0,length(b)),names(b))
       x[terms]<-if(kind=='own_gap_h')c(as.numeric(g>0),max(g,0),min(g,0))else c(1,g,g)
       estimate<-sum(x*b)
       for(variant in names(V)) {
         variance<-as.numeric(t(x)%*%V[[variant]]%*%x)
         if(variance< -1e-12)stop('Negative contrast variance')
         se<-sqrt(max(0,variance))
         contrast_rows[[length(contrast_rows)+1L]]<-data.table(system,flow,panel,domain=dom,kind,gap=g,
           variant,estimate,se,ci_low=estimate-1.96*se,ci_high=estimate+1.96*se)
       }
     }
   }
   fwrite(rbindlist(audits),file.path(out,'tables/fit_audit.csv'))
   fwrite(rbindlist(coef_rows),file.path(out,'tables/status_coefficients.csv'))
   fwrite(rbindlist(contrast_rows),file.path(out,'tables/status_contrasts.csv'))
   rm(m,base,comp,check_one,V);invisible(gc())
 }
 rm(d);invisible(gc())
}
writeLines('Eight unchanged fits completed; inspect both positive-component sensitivities and their assumptions before manuscript integration.',file.path(out,'COMPLETED.txt'))
message('DONE: ',out)
