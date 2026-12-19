# A single affine map for every source, target, year and flow within a system.
pc1_scale_parameters <- function(raw_scores) {
  bounds <- range(raw_scores[is.finite(raw_scores)])
  if (length(bounds)!=2L || !all(is.finite(bounds)) || diff(bounds)<=0)
    stop('Invalid PC1 reference range')
  list(min=bounds[1L],max=bounds[2L],multiplier=100/diff(bounds))
}
pc1_to_0_100 <- function(raw_scores, parameters) {
  (raw_scores-parameters$min)*parameters$multiplier
}
