library(data.table)
source('R/lib/si_paths.R')
source('R/lib/si_models.R')
setDTthreads(2)
root <- getwd()
for (system in c('ONET','OOH')) {
  p <- fread(sprintf('output/status_0_100/tables/%s_scale.csv',tolower(system)))
  for (flow in c('adoption','abandonment')) {
    z <- si_read_flow(root,system,flow); d <- z$data; spec <- z$spec; rm(z)
    source_raw <- if ('status_source_pc1_raw' %in% names(d)) d$status_source_pc1_raw else d$status_source_pc1
    target_raw <- if ('status_target_pc1_raw' %in% names(d)) d$status_target_pc1_raw else d$status_target_pc1
    d[, x := (target_raw-source_raw)*p$multiplier]
    tab <- d[is.finite(x) & domain %in% c('Cognitive','Physical'),
             .(n=.N, events=sum(get(spec$outcome))),by=.(domain,x)]
    selected_system <- system; selected_flow <- flow
    bins <- fread('output/status_0_100/tables/descriptive_bins.csv')[system==selected_system & flow==selected_flow]
    # Compare denominators and numerators with the existing descriptive data.
    expected <- bins[,.(n=sum(opportunities),events=sum(events)),by=domain]
    actual <- tab[,.(n=sum(n),events=sum(events)),by=domain]
    setorder(expected,domain);setorder(actual,domain)
    stopifnot(identical(expected$n,actual$n),identical(expected$events,actual$events))
    fwrite(tab,sprintf('output/loess_check/%s_%s_dyads.csv',tolower(system),flow))
    message(system,' ',flow,': ',sum(tab$n),' dyads, ',nrow(tab),' distinct domain/gap values')
    rm(d,source_raw,target_raw,tab);gc()
  }
}
