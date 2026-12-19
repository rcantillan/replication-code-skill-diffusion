#!/usr/bin/env Rscript
# Consecutive empirical measurements on the same eligible endpoint universe.
suppressPackageStartupMessages(library(data.table))
args <- grep('^--file=', commandArgs(FALSE), value=TRUE)
source('R/lib/si_paths.R')
root <- si_repo_root()
dest <- si_output_dir(root, 'tables')
p <- as.data.table(readRDS(si_input(root, 'analysis/onet/data/derived/onet_measurement_panel.rds')))
p <- p[year <= 2024 & !grepl('Transition', domain_source, ignore.case=TRUE)]
cw <- fread(si_input(root, 'analysis/onet/data/crosswalk/2010_to_2019_Crosswalk.csv'))
old_col <- grep('2010.*Code|Code.*2010', names(cw), value=TRUE)[1L]
new_col <- grep('2019.*Code|Code.*2019', names(cw), value=TRUE)[1L]
cw <- unique(cw[, .(old=as.character(get(old_col)), new=as.character(get(new_col)))])
cw <- cw[!is.na(old) & !is.na(new)]
cw[, n_new := uniqueN(new), by=old]; cw[, n_old := uniqueN(old), by=new]
cw <- cw[n_new == 1L & n_old == 1L, .(occupation=old, mapped=new)]
old <- merge(p[taxonomy == 'O*NET-SOC 2010'], cw, by='occupation')
old[, occupation := mapped][, mapped := NULL]
recent <- p[taxonomy == 'O*NET-SOC 2019']
p <- rbindlist(list(old, recent), fill=TRUE)
p <- p[occupation %in% intersect(unique(old$occupation), unique(recent$occupation))]
labels <- p[order(date), .SD[1L], by=skill_id][, .(skill_id, canonical=skill)]
p <- merge(p, labels, by='skill_id'); p[, skill := canonical]
p <- p[year >= 2010]
p[, soc_code := gsub('[^0-9]', '', sub('\\.[0-9]+$', '', occupation))]
all_updates <- unique(p[, .(system='ONET', entity=soc_code, requirement=skill, year)])
end <- as.data.table(readRDS(si_input(root, 'analysis/onet/data/derived/onet_rca_endpoints.rds')))
end[,soc_code:=as.character(soc_code)]
occupation_years<-unique(end[,.(soc_code,year_start,year_end)])
updates<-merge(unique(p[,.(soc_code,year)]),occupation_years,by='soc_code')
updates<-updates[year>=year_start & year<=year_end,.(soc_code,year)]
updates<-unique(rbindlist(list(updates,occupation_years[,.(soc_code,year=year_start)])))
p<-merge(end,updates,by='soc_code',allow.cartesian=TRUE)
stopifnot(all(p$year>=p$year_start & p$year<=p$year_end),
          !anyDuplicated(p,by=c('soc_code','skill','year')))

rca <- as.data.table(readRDS(si_input(root, 'analysis/onet/data/derived/onet_rca_panel.rds')))
measured_rows <- nrow(p)
p <- merge(p, rca[, .(soc_code,skill,year,rca)], by=c('soc_code','skill','year'))
stopifnot(nrow(p)==measured_rows, !anyNA(p$rca))
domains <- unique(as.data.table(readRDS(si_input(root,
  'analysis/onet/data/derived/all_events_adoption_baseline_status.rds')))[, .(skill_name,domain)])
setnames(domains,'skill_name','skill')
stopifnot(!anyDuplicated(domains,by='skill'))
p <- merge(p,domains,by='skill',all.x=TRUE)
onet <- p[, .(system='ONET',entity=soc_code,requirement=skill,year,
               present=as.integer(rca>1),domain)]
ooh <- as.data.table(readRDS(si_input(root,
  'analysis/ooh/data/derived/ooh_longitudinal/03_profile_measurement_construct_panel.rds')))
ooh_all <- unique(ooh[, .(system='OOH',entity=profile_id,requirement=canonical_label,year)])
ooh <- ooh[n_measurements>=2L, .(system='OOH',entity=profile_id,
  requirement=canonical_label,year,present,domain)]
x <- rbindlist(list(onet,ooh))
x[is.na(domain) | !nzchar(domain),domain:='Unclassified']
setorder(x,system,entity,requirement,year)
stopifnot(!anyDuplicated(x,by=c('system','entity','requirement','year')))
x[, `:=`(measurement=seq_len(.N), n_measurements=.N,
  previous=shift(present),previous_year=shift(year)),by=.(system,entity,requirement)]
saveRDS(x,file.path(dest,'01b_empirical_measurements.rds'))
pair <- x[, .(n_measurements=.N,first_state=first(present),last_state=last(present),
  changes=sum(present!=shift(present),na.rm=TRUE),domain=first(domain)),
  by=.(system,entity,requirement)]
if (file.exists(file.path(dest,'05_exact_endpoint_flows.csv'))) {
observed <- fread(si_input(root,'output/si/tables/05_exact_endpoint_flows.csv'),
                  colClasses=list(character='transition'))
reconstructed <- pair[, .(pairs=.N),by=.(system,domain,
                       transition=paste0(first_state,last_state))]
reconcile <- merge(reconstructed,observed,by=c('system','domain','transition'),
                   all=TRUE,suffixes=c('_reconstructed','_endpoint'))
stopifnot(!anyNA(reconcile),all(reconcile$pairs_reconstructed==reconcile$pairs_endpoint))
}
fwrite(pair[, .(pairs=.N,entities=uniqueN(entity)),by=.(system,n_measurements)],
       file.path(dest,'01b_measurement_counts.csv'))
transitions <- x[!is.na(previous)]
transitions[, `:=`(transition=paste0(previous,present),interval=year-previous_year)]
fwrite(transitions[, .(pairs=.N,entities=uniqueN(entity),
  median_interval=as.numeric(median(interval))),by=.(system,domain,measurement,transition)],
  file.path(dest,'01b_consecutive_transitions.csv'))
rates <- transitions[, .(opportunities=.N,events=sum(present!=previous)),
                     by=.(system,domain,measurement,previous)]
rates[, `:=`(flow=fifelse(previous==0L,'adoption','abandonment'),rate=events/opportunities)]
fwrite(rates,file.path(dest,'01b_consecutive_rates.csv'))
reversals <- pair[, .(pairs=.N,with_intermediate=.N-sum(n_measurements==2L),
  any_change=sum(changes>0),endpoint_change=sum(first_state!=last_state),
  hidden_reversal=sum(first_state==last_state & changes>0),
  multiple_changes=sum(changes>=2L),maximum_measurements=max(n_measurements)),by=.(system,domain)]
fwrite(reversals,file.path(dest,'01b_path_summary.csv'))
all_updates <- rbindlist(list(all_updates,ooh_all))
coverage <- all_updates[, .(updated_entities=uniqueN(entity),measured_pairs=.N),by=.(system,year)]
fwrite(coverage,file.path(dest,'01b_annual_updates.csv'))
# Annual counts include every harmonized entity, including single-measurement cells.
# Consecutive states use exactly the eligible main endpoint pair universe.
audit <- pair[, .(pairs=.N,entities=uniqueN(entity),measurements=sum(n_measurements),
  consecutive_transitions=sum(n_measurements-1L),max_measurements=max(n_measurements)),by=system]
stopifnot(audit[system=='ONET',pairs]==nrow(end),
  audit[system=='OOH',pairs]==nrow(fread(si_input(root,
    'analysis/ooh/data/derived/ooh_longitudinal/04_endpoint_states.csv'))),
  sum(audit$consecutive_transitions)==nrow(transitions),all(transitions$interval>0))
fwrite(audit,file.path(dest,'01b_transition_audit.csv'))
print(audit); print(reversals)
