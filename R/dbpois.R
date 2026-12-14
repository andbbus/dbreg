#' Poisson pseudo-maximum likelihood with optional fixed effects
#'
#' Fits a log conditional mean with the database IRLS solver in [dbreg()].
#' Nonnegative fractional outcomes are allowed. Use robust or clustered
#' inference when the Poisson variance assumption is not justified.
#' As in `fixest::fepois()`, data is the second argument and fixed effects
#' follow a vertical bar. No call to **fixest** is made.
#'
#' @inheritParams dbreg
#' @param vcov One of `"iid"`, `"hetero"` (alias for `"hc1"`), `"hc1"`,
#'   or a cluster formula such as `~firm + year`.
#' @param ssc Use `"nested"` (default) to exclude fixed effects nested in
#'   clusters from the parameter correction, or `"full"` to count them.
#' @param fixef.rm Recursively remove all-zero and singleton fixed-effect
#'   groups (`"perfect_fit"`), or only all-zero groups (`"infinite_coef"`).
#' @return A `dbreg` fit with `nobs_orig` retained rows, `n_perfect_fit`
#'   excluded rows due to fixed effects, `deviance`, `iterations` and
#'   `converged`. Use [stats::coef()] and [stats::vcov()] for inference.
#' @examples
#' dbpois(breaks ~ tension | wool, warpbreaks, vcov = "hetero")
#' @export
dbpois = function(
  fml, data = NULL, vcov = "iid", weights = NULL, offset = NULL,
  cluster = NULL, ssc = c("nested", "full"),
  fixef.rm = c("perfect_fit", "infinite_coef"),
  glm.iter = getOption("dbreg.glm_max_iter", 25L),
  glm.tol = getOption("dbreg.glm_tol", 1e-8),
  conn = NULL, table = NULL, path = NULL,
  verbose = getOption("dbreg.verbose", FALSE)
) {
  if (is.character(vcov) && identical(tolower(vcov), "hetero")) vcov = "hc1"
  dbreg(
    fml, data = data, conn = conn, table = table, path = path,
    family = stats::poisson(), weights = weights, offset = offset,
    vcov = vcov, cluster = cluster, ssc = match.arg(ssc),
    fixef.rm = match.arg(fixef.rm), glm.iter = glm.iter, glm.tol = glm.tol,
    verbose = verbose
  )
}
