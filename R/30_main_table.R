#!/usr/bin/env Rscript
suppressPackageStartupMessages(library(data.table))
root <- normalizePath(dirname(dirname(sub('^--file=', '', commandArgs(FALSE)[grep('^--file=', commandArgs(FALSE))]))), mustWork=TRUE)
tab_dir <- file.path(root, 'output', 'tables')
dir.create(tab_dir, recursive=TRUE, showWarnings=FALSE)

summarize_risk <- function(system, flow, path) {
  x <- as.data.table(readRDS(path))
  outcome <- if (system=='ONET') if(flow=='Adoption') 'diffusion' else 'abandonment' else 'event'
  skill <- if (system=='ONET') 'skill_name' else 'canonical_label'
  data.table(system=system, flow=flow, rows=nrow(x), events=sum(x[[outcome]]), rate=mean(x[[outcome]]),
             sources=uniqueN(x$source), targets=uniqueN(x$target), skills=uniqueN(x[[skill]]),
             start_min=min(x$source_year_start,x$target_year_start),
             start_max=max(x$source_year_start,x$target_year_start),
             end_max=max(x$source_year_end,x$target_year_end))
}
risk <- rbindlist(list(
  summarize_risk('ONET','Adoption',file.path(root,'analysis/onet/data/derived/all_events_adoption_baseline_status.rds')),
  summarize_risk('ONET','Abandonment',file.path(root,'analysis/onet/data/derived/all_events_abandonment_baseline_status.rds')),
  summarize_risk('OOH','Adoption',file.path(root,'analysis/ooh/data/derived/ooh_longitudinal/12_adoption_baseline_status.rds')),
  summarize_risk('OOH','Abandonment',file.path(root,'analysis/ooh/data/derived/ooh_longitudinal/12_abandonment_baseline_status.rds'))
))

coef_files <- CJ(system=c('ONET','OOH'), flow=c('Adoption','Abandonment'))
coef_files[, path := fifelse(system=='ONET',
  file.path(root,'analysis/onet/output/tables/baseline_status',paste0('coefs_',tolower(flow),'.csv')),
  file.path(root,'analysis/ooh/output/tables/baseline_status',paste0('coefs_',tolower(flow),'.csv')))]
coefs <- rbindlist(lapply(seq_len(nrow(coef_files)), function(i) {
  z <- fread(coef_files$path[i]); z[, `:=`(system=coef_files$system[i],flow=coef_files$flow[i])]; z
}))
published_path <- file.path(root,'output/status_0_100/tables/coefficients.csv')
if (file.exists(published_path)) {
  published <- fread(published_path)
  published[, flow := tools::toTitleCase(flow)]
  coefs <- published
  setnames(coefs,c('estimate','se','p'),c('Estimate','Std. Error','Pr(>|z|)'))
}
coefs <- coefs[grepl('^pc1_(up|down):domain(Cognitive|Physical)$',term)]
coefs[, branch := fifelse(grepl('pc1_up',term),'Up','Down')]
coefs[, domain := fifelse(grepl('Cognitive$',term),'Cognitive','Physical')]
setnames(coefs,c('Std. Error','Pr(>|z|)'),c('se','p'))


fwrite(risk, file.path(tab_dir, 'table_1.csv'))
fwrite(coefs[,.(system,flow,panel,domain,branch,estimate=Estimate,se,p,n_observations)],
       file.path(tab_dir,'directional_coefficients.csv'))
