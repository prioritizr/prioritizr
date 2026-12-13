#' @include internal.R ConservationProblem-class.R
NULL

#' Feature abundances
#'
#' Obtain the abundance of the features found in the planning units
#' of a conservation planning problem.
#'
#' @param x [problem()] object.
#'
#' @return
#' A [tibble::tibble()] object describing the feature abundances.
#' It contains the following columns.
#'
#' \describe{
#'
#' \item{problem}{
#' `character` name of problem. Note that this column
#' is only present if `x` is a [multi_problem()] object.
#' }
#'
#' \item{feature}{
#' `character` name of the feature.
#' }
#'
#' \item{summary}{
#' `character` description of the summary statistic.
#' The statistic associated with the `"overall"` value
#' in this column is calculated using all of the zones.
#' If `x` has multiple management zones, then summary statistics
#' are also provided for each zone separately
#' (indicated using zone names).
#' }
#'
#' \item{abundance}{
#' `numeric` abundance value.
#' }
#'
#' }
#'
#' @seealso
#' The [eval_feature_representation_summary()] function can be used
#' evaluate how well features are represented by a solution.
#'
#' @examplesIf asNamespace("prioritizr")$do_run_example()
#' # load data
#' sim_pu_raster <- get_sim_pu_raster()
#' sim_features <- get_sim_features()
#'
#' # create a simple conservation planning dataset so we can see exactly
#' # how the feature abundances are calculated
#' pu <- data.frame(
#'   id = seq_len(10),
#'   cost = c(0.2, NA, runif(8)),
#'   spp1 = runif(10),
#'   spp2 = c(rpois(9, 4), NA)
#' )
#'
#' # create problem
#' p1 <- problem(pu, c("spp1", "spp2"), cost_column = "cost")
#'
#' # calculate feature abundances
#' feature_abundances(p)
#'
#' @export
feature_abundances <- function(x) {
  assert_required(x)
  UseMethod("feature_abundances")
}

#' @rdname feature_abundances
#'
#' @method feature_abundances ConservationProblem
#'
#' @export
feature_abundances.ConservationProblem <- function(x, na.rm = FALSE) {
  # assert that arguments are valid
  assert(is_conservation_problem(x))
  # prepare output
  out <- tibble::tibble(
    feature = feature_names(x),
    summary = "overall",
    abundance = x$feature_overall_abundances()
  )
  # if needed, add rows for zone specific abundances
  if (number_of_zones(x) > 1L) {
    out <- tibble::as_tibble(
      rbind(
        out,
        tibble::tibble(
          feature = rep(feature_names(x), number_of_zones(x)),
          summary = rep(zone_names(x), each = number_of_features(x)),
          abundance = c(x$feature_zone_abundances())
        )
      )
    )
  }
  # return result
  out
}

#' @rdname feature_abundances
#'
#' @method feature_abundances MultiConservationProblem
#'
#' @export
feature_abundances.MultiConservationProblem <- function(x, na.rm = FALSE) {
  # assert that arguments are valid
  assert(is_multi_conservation_problem(x))
  # prepare result
  out <- do.call(
    rbind,
    lapply(seq_along(x$problems), function(i) {
      out <- feature_abundances.ConservationProblem(x$problems[[i]])
      out$problem <- x$problem_names()[[i]]
      out
    })
  )
  # return result
  out[, c("problem", "feature", "summary", "abundance"), drop = FALSE]
}
