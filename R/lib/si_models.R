# Shared longitudinal SI estimation contract. Source after 00_si_paths.R.
suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})

si_specs <- function(system, flow) {
  stopifnot(system %in% c('ONET', 'OOH'),
            flow %in% c('adoption', 'abandonment'))
  if (system == 'ONET') {
    list(path = sprintf('analysis/onet/data/derived/all_events_%s_baseline_status.rds', flow),
         model_path = sprintf('analysis/onet/output/models/baseline_status/model_%s_panel%%s.rds', flow),
         outcome = if (flow == 'adoption') 'diffusion' else 'abandonment',
         skill = 'skill_name', distance = 'structural_relatedness')
  } else {
    list(path = sprintf('analysis/ooh/data/derived/ooh_longitudinal/12_%s_baseline_status.rds', flow),
         model_path = sprintf('analysis/ooh/output/models/baseline_status/model_%s_panel%%s.rds', flow),
         outcome = 'event', skill = 'canonical_label', distance = 'bicm_relatedness_loo')
  }
}

si_onet_relatedness <- function(d) {
  # Retain the historical distance for distance-based diagnostics, while the
  # primary covariate increases with cosine similarity in both model panels.
  if ('structural_distance' %in% names(d)) {
    x <- d$structural_distance
    if (any(is.finite(x) & (x < -1e-12 | x > 1 + 1e-12)))
      stop('O*NET cosine distance is outside [0, 1]')
    d[, structural_relatedness := 1 - structural_distance]
  }
  d
}

si_read_flow <- function(root, system, flow, columns = NULL) {
  spec <- si_specs(system, flow)
  d <- readRDS(si_input(root, spec$path))
  setDT(d)
  if (system == 'ONET') d <- si_onet_relatedness(d)
  if (is.null(columns)) {
    extra<-c('structural_distance','diffusion_fixed_denom','abandonment_fixed_denom',
             'delta_importance','source_year_end','target_year_end',
             'status_source_pc1','status_target_pc1','status_source_pc1_raw','status_target_pc1_raw')
    columns<-unique(c(si_model_columns(system,spec),intersect(extra,names(d))))
  }
  if (!is.null(columns)) {
    si_assert_columns(d, columns, paste(system, flow))
    discard<-setdiff(names(d),columns)
    if(length(discard))d[,(discard):=NULL]
    setcolorder(d,columns)
    invisible(gc())
  }
  list(data = d, spec = spec)
}

si_model_columns <- function(system, spec) {
  base <- c('source', 'target', spec$skill, spec$outcome, 'domain',
            spec$distance, 'status_gap_pc1', 'source_year_start',
            'target_year_start', 'n_source_skill_measurements',
            'n_target_skill_measurements')
  if (system == 'ONET')
    base <- c(base, 'n_source_occupation_measurement_years',
              'n_target_occupation_measurement_years')
  unique(base)
}

si_prepare_model <- function(d, system, spec, extra = character()) {
  if (system == 'ONET') d <- si_onet_relatedness(d)
  required <- unique(c(si_model_columns(system, spec), extra))
  si_assert_columns(d, required, paste(system, 'model data'))
  input_rows <- nrow(d)
  keep<-rep(TRUE,nrow(d))
  for(column in required)keep<-keep & !is.na(d[[column]])
  if(!all(keep))d<-d[keep]
  rm(keep);invisible(gc())
  if (!nrow(d)) stop('No complete observations in SI model data')
  if (d[source_year_start > target_year_start, .N])
    stop('SI model data violate source-first temporal eligibility')
  d[, domain := factor(as.character(domain), levels = c('Cognitive', 'Physical'))]
  if (anyNA(d$domain)) stop('Unexpected domain in SI model data')
  d[, `:=`(pc1_dummy = as.integer(status_gap_pc1 > 0),
           pc1_up = pmax(0, status_gap_pc1),
           pc1_down = pmin(0, status_gap_pc1))]
  setattr(d, 'si_input_rows', input_rows)
  d
}

si_formula <- function(system, spec, panel, outcome = spec$outcome,
                       distance = spec$distance,
                       gap = c(dummy = 'pc1_dummy', up = 'pc1_up', down = 'pc1_down'),
                       drop_controls = character()) {
  stopifnot(panel %in% c('A', 'B'))
  factor_controls <- c('source_year_start', 'target_year_start',
                       'n_source_skill_measurements',
                       'n_target_skill_measurements')
  if (length(setdiff(drop_controls, factor_controls)))
    stop('Only constant categorical controls may be omitted')
  terms <- c(paste0('(', paste(c(unname(gap), distance), collapse = ' + '),
                    '):domain'),
             paste0('factor(', setdiff(factor_controls, drop_controls), ')'))
  if (system == 'ONET') terms <- c(terms, if (panel == 'A')
    'n_target_occupation_measurement_years' else
    'n_source_occupation_measurement_years')
  as.formula(paste(outcome, '~', paste(terms, collapse = ' + ')))
}

si_fit <- function(d, system, spec, panel, outcome = spec$outcome,
                   distance = spec$distance, gap = c(dummy = 'pc1_dummy',
                   up = 'pc1_up', down = 'pc1_down'), weights = NULL,
                   glm_iter = 500L, drop_controls = character()) {
  # Sensitivity analyses can replace structural_distance after preparation.
  if (system == 'ONET' && identical(distance, 'structural_relatedness'))
    d <- si_onet_relatedness(d)
  if (length(glm_iter) != 1L || is.na(glm_iter) || glm_iter < 1L)
    stop('glm_iter must be a positive integer')
  candidates<-c("source_year_start","target_year_start","n_source_skill_measurements","n_target_skill_measurements")
  constant_controls<-candidates[vapply(candidates,function(v) uniqueN(d[[v]])<2L,logical(1))]
  drop_controls<-union(drop_controls,constant_controls)
  fe <- c(if (panel == 'A') 'source' else 'target', spec$skill)
  args <- list(fml = si_formula(system, spec, panel, outcome, distance, gap,
                              drop_controls),
               data = d, family = binomial('cloglog'), fixef = fe,
               cluster = c('source', 'target', spec$skill),
               mem.clean = TRUE, nthreads = as.integer(Sys.getenv('SI_FIT_THREADS','1')), lean = TRUE,
               glm.iter = as.integer(glm_iter))
  if (!is.null(weights)) args$weights <- as.formula(paste0('~', weights))
  cache<-Sys.getenv('SI_FIT_CACHE','')
  signature<-NULL;file<-NULL
  if(nzchar(cache)) {
    variables<-unique(c(all.vars(args$fml),fe,'source','target',spec$skill,
      if(!is.null(weights))weights else character()))
    fingerprints<-vapply(variables,function(v)digest::digest(d[[v]],algo='xxhash64'),character(1L))
    signature<-digest::digest(list(formula=deparse(args$fml),fe=fe,weights=weights,
      data=fingerprints,rows=nrow(d),iterations=glm_iter,threads=args$nthreads,
      fixest=as.character(packageVersion('fixest'))),algo='sha256')
    dir.create(cache,recursive=TRUE,showWarnings=FALSE)
    file<-file.path(cache,paste0(signature,'.rds'))
    if(file.exists(file)) {
      saved<-readRDS(file)
      if(identical(saved$signature,signature) && isTRUE(saved$model$convStatus)) {
        message('Restoring exact completed sensitivity fit: ',basename(file))
        return(saved$model)
      }
      stop('Invalid sensitivity-fit cache: ',file)
    }
  }
  # SI memory policy v2: symbolic call, identical fitting arguments.
  args$data <- NULL
  invisible(gc())
  if (isTRUE(getOption('si_defer_cluster_vcov')) && is.null(args$weights)) {
    # Release the dense design and the IRLS working matrices before clustering.
    fit_env <- fixest::feglm(fml = args$fml, data = d, family = args$family,
                             fixef = args$fixef, vcov = 'iid',
                             mem.clean = TRUE, nthreads = args$nthreads,
                             lean = FALSE, glm.iter = args$glm.iter,
                             only.env = TRUE)
    m <- fixest::feglm.fit(env = fit_env, mem.clean = TRUE)
    rm(fit_env)
    invisible(gc())
    if (isTRUE(m$convStatus)) {
      message('Computing three-way clustered covariance')
      m <- summary(m, cluster = args$cluster, lean = TRUE,
                   nthreads = args$nthreads)
    }
  } else if (is.null(args$weights)) {
    m <- fixest::feglm(fml = args$fml, data = d, family = args$family,
                    fixef = args$fixef, cluster = args$cluster,
                    mem.clean = args$mem.clean, nthreads = args$nthreads,
                    lean = args$lean, glm.iter = args$glm.iter)
  } else {
    m <- fixest::feglm(fml = args$fml, data = d, family = args$family,
                    fixef = args$fixef, cluster = args$cluster,
                    weights = args$weights, mem.clean = args$mem.clean,
                    nthreads = args$nthreads, lean = args$lean,
                    glm.iter = args$glm.iter)
  }
  if(!isTRUE(m$convStatus))stop('Sensitivity model did not converge; not cached')
  m<-si_slim_model_call(m)
  invisible(gc())
  if(!is.null(file)) {
    tmp<-paste0(file,'.tmp')
    saveRDS(list(signature=signature,model=m),tmp)
    if(!file.rename(tmp,file))stop('Cannot save fit checkpoint')
  }
  if (!isTRUE(m$convStatus)) stop('SI model did not converge')
  m
}

si_coefficients <- function(model, system, flow, panel, variant = 'baseline') {
  tab <- as.data.table(coeftable(model), keep.rownames = 'term')
  setnames(tab, c('Estimate', 'Std. Error', 'z value', 'Pr(>|z|)'),
           c('estimate', 'se', 'z', 'p'))
  tab[, `:=`(system = system, flow = flow, panel = panel,
             variant = variant, n_observations = nobs(model))]
  setcolorder(tab, c('system', 'flow', 'panel', 'variant', 'term',
                     'estimate', 'se', 'z', 'p', 'n_observations'))
  tab
}

si_read_main_coefficients <- function(root, system, flow) {
  rel <- if (system == 'ONET')
    sprintf('analysis/onet/output/tables/baseline_status/coefs_%s.csv', flow)
  else sprintf('analysis/ooh/output/tables/baseline_status/coefs_%s.csv', flow)
  x <- fread(si_input(root, rel))
  si_assert_columns(x, c('term', 'Estimate', 'Std. Error', 'Pr(>|z|)',
                         'panel', 'n_observations'), rel)
  setnames(x, c('Estimate', 'Std. Error', 'Pr(>|z|)'), c('estimate', 'se', 'p'))
  x[, `:=`(system = system, flow = flow, variant = 'baseline')]
  x
}

# SI memory policy v1: retain numeric fit results, not literal input tables.
si_slim_model_call <- function(model) {
  if(!is.null(model$call) && !is.null(model$call$data) &&
     !is.symbol(model$call$data) && !is.call(model$call$data))
    model$call$data <- as.name('si_model_data')
  # The formulas contain only standard R operations. Their factory frames can
  # retain an unevaluated spec promise referencing the entire fitting frame.
  # Detach that metadata AFTER estimation; the formula expressions are unchanged.
  if(!is.null(model$call) && inherits(model$call$fml,'formula')) {
    f<-model$call$fml;environment(f)<-globalenv();model$call$fml<-f
  }
  for(name in names(model$fml_all)) {
    f<-model$fml_all[[name]]
    if(inherits(f,'formula')) {
      environment(f)<-globalenv();model$fml_all[[name]]<-f
    }
  }
  model
}

si_compact_model_path <- function(path) {
  cache<-Sys.getenv('SI_BASELINE_CACHE','')
  if(!nzchar(cache))return(path)
  info<-file.info(path)
  key<-digest::digest(list(normalizePath(path),info$size,as.numeric(info$mtime)),algo='sha256')
  dir.create(cache,recursive=TRUE,showWarnings=FALSE)
  target<-file.path(cache,paste0(key,'.rds'))
  if(!file.exists(target)) {
    model<-readRDS(path)
    model<-si_slim_model_call(model)
    tmp<-paste0(target,'.tmp')
    saveRDS(model,tmp)
    if(!file.rename(tmp,target))stop('Cannot save compact baseline metadata')
    rm(model);invisible(gc())
  }
  target
}

si_read_compact_model <- function(path) readRDS(si_compact_model_path(path))
