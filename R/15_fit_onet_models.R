
suppressPackageStartupMessages({library(data.table);library(fixest)})
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
root<-normalizePath('.')
for(flow in c('adoption','abandonment')) {
 z<-si_read_flow(root,'ONET',flow);spec<-z$spec
 d<-si_prepare_model(z$data,'ONET',spec);rm(z);gc()
 tabs<-list()
 for(panel in c('A','B')) {
  message('ONET ',flow,' panel ',panel)
  m<-si_fit(d,'ONET',spec,panel,glm_iter=500L)
  dir.create(dirname(sprintf(spec$model_path,panel)),recursive=TRUE,showWarnings=FALSE)
  saveRDS(m,sprintf(spec$model_path,panel))
  tab<-as.data.table(coeftable(m),keep.rownames='term')
  tab[,`:=`(event=flow,panel=panel,fixed_effects=paste(c(if(panel=='A')'source' else 'target',spec$skill),collapse='+'),n_observations=nobs(m))]
  tabs[[panel]]<-tab;rm(m);gc()
 }
 fwrite(rbindlist(tabs),sprintf('analysis/onet/output/tables/baseline_status/coefs_%s.csv',flow))
 rm(d);gc()
}
