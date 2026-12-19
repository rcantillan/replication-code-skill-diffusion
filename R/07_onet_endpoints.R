# Complete occupation-level endpoints from the existing full annual RCA panel.
# Initial = first available COMPLETE occupational profile. Final = profile at
# the occupation's last observed update, no later than ONET_END_YEAR.
# Ratings dated before the initial profile remain valid baseline observations;
# they are not retrospectively treated as a complete national historical matrix.
suppressPackageStartupMessages(library(data.table));setDTthreads(2L)
end_year<-as.integer(Sys.getenv('ONET_END_YEAR','2024'))
r<-as.data.table(readRDS('data/derived/onet_rca_panel.rds'))
p<-as.data.table(readRDS('data/derived/onet_measurement_panel.rds'))
v<-fread('data/derived/onet_skillscape_vocabulary.csv')
vocabulary<-unique(v$skill)
stopifnot(length(vocabulary)==160L,!anyDuplicated(r,by=c('soc_code','skill','year')))
p<-p[year<=end_year & !grepl('Transition',domain_source,ignore.case=TRUE)]
cw<-fread('data/crosswalk/2010_to_2019_Crosswalk.csv')
cw<-unique(cw[,.(old=`O*NET-SOC 2010 Code`,new=`O*NET-SOC 2019 Code`)])[!is.na(old)&!is.na(new)]
cw[,n_new:=uniqueN(new),by=old];cw[,n_old:=uniqueN(old),by=new]
cw<-cw[n_new==1L & n_old==1L,.(old,new)]
a<-merge(p[taxonomy=='O*NET-SOC 2010'],cw,by.x='occupation',by.y='old')
a[,occupation:=new][,new:=NULL]
b<-p[taxonomy=='O*NET-SOC 2019']
p<-rbindlist(list(a,b),fill=TRUE)
p<-p[occupation %in% intersect(unique(a$occupation),unique(b$occupation))]
p[,soc_code:=gsub('[^0-9]','',sub('\\.[0-9]+$','',occupation))]
# No filter removing old observed ratings from initial complete profiles.
complete<-r[,.(n=uniqueN(skill)),by=.(soc_code,year)][n==160L]
first<-complete[,.(year_start=min(year)),by=soc_code]
last<-p[,.(last_actual_update=max(year)),by=soc_code]
s<-merge(first,last,by='soc_code')
s[,year_end:=last_actual_update]
# Require two occupational observation years, including the initial full profile.
updates<-merge(p[,.(soc_code,year,date)],s[,.(soc_code,year_start,year_end)],by='soc_code')
updates<-updates[year>=year_start & year<=year_end]
counts<-updates[,.(n_actual_update_dates=uniqueN(date),
                  n_observation_years=uniqueN(c(year_start,year))),by=soc_code]
s<-merge(s,counts,by='soc_code')
s<-s[year_end>year_start & n_observation_years>=2L]
s<-merge(s,complete[,.(soc_code,year_end=year)],by=c('soc_code','year_end'))
if("n" %in% names(s)) s[,n:=NULL]
if(!nrow(s))stop('No complete occupational profiles with two observation years')
e<-s[,.(skill=vocabulary),by=.(soc_code,year_start,year_end)]
start<-merge(e[,.(soc_code,skill,year=year_start)],r,by=c('soc_code','skill','year'))
finish<-merge(e[,.(soc_code,skill,year=year_end)],r,by=c('soc_code','skill','year'))
stopifnot(nrow(start)==nrow(e),nrow(finish)==nrow(e),
          !anyDuplicated(e,by=c('soc_code','skill')),
          all(e[, .N,by=soc_code]$N==160L),
          all(e[,uniqueN(year_start),by=soc_code]$V1==1L),
          all(e[,uniqueN(year_end),by=soc_code]$V1==1L))
# Preserve original individual rating dates as provenance, separate from profile years.
setorder(p,soc_code,skill,year,date)
provenance<-merge(p[,.(soc_code,occupation,skill_id,skill,date,year,value,source_file)],
                  s[,.(soc_code,year_start,year_end)],by='soc_code',allow.cartesian=TRUE)
provenance<-provenance[year<=year_end]
fwrite(provenance,'data/derived/onet_occupation_endpoint_rating_provenance.csv')
saveRDS(e,'data/derived/onet_rca_endpoints.rds')
fwrite(e,'data/derived/onet_occupation_endpoints.csv')
fwrite(s,'data/derived/onet_occupation_endpoint_coverage.csv')
fwrite(data.table(design='complete_occupation_profiles',
 initial='first_available_complete_profile',final='last_occupation_update_through_end_year',
 end_year=end_year,minimum_occupation_observation_years=2L,
 minimum_individual_requirement_updates=1L,occupations=nrow(s),requirements=160L),
 'data/derived/onet_endpoint_design.csv')
cat('PASS:',nrow(s),'occupations; 160 requirements each; one initial and one final year per occupation\n')
