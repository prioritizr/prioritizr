#' @include internal.R ConservationProblem-class.R MultiConservationProblem-class.R
NULL

#' Evaluate feature representation by solution
#'
#' Calculate how well features are represented by a solution
#' to a conservation planning problem.
#' These summary statistics are reported for each and every feature,
#' and each and every zone, within a conservation planning problem.
#'
#' @inheritParams eval_cost_summary
#'
#' @inheritSection eval_cost_summary Solution format
#'
#' @return
#' A [tibble::tibble()] object describing feature representation by the
#' solution.
#' Here, each row describes a specific summary statistic
#' (e.g., different management zone) for a specific feature.
#' It contains the following columns.
#'
#' \describe{
#'
#' \item{problem}{
#' `character` name of problem. Note that this column
#' is only present if `x` is a [multi_problem()] object.
#' }
#'
#' \item{summary}{
#' `character` description of the summary statistic.
#' The statistics associated with the `"overall"` value
#' in this column are calculated using all planning unit values.
#' If `x` has multiple management zones, this means
#' that all calculations are completed based on the maximum
#' possible value that could be acheived across all zones.
#' For example, let us pretend that there are two zones (1 and 2), a two
#' planning units (A and B), and a feature has
#' (i) a value of one for planning unit A in zone 1,
#' (ii) a value of two for planning unit B in zone 1,
#' (iii) a value of three for planning unit A in zone 2, and
#' (iv)  a value of one for planning unit B in zone 2.
#' Given this, `total_amount` will contain a value of five (because the maximum
#' values for planning units A and B across all zones are 3 and 2 respectively).
#' Additionally, if `x` has multiple management zones,
#' then summary statistics are also provided for each zone separately
#' (indicated using zone names).
#' }
#'
#' \item{feature}{`character` name of the feature.}
#'
#' \item{total_amount}{
#' `numeric` total amount of each feature available
#' in the entire conservation planning problem
#' (not just planning units selected within the solution).
#' It is calculated as the maximum possible value for the feature data
#' supplied when creating a [problem()] object
#' (e.g., presence/absence values), and considering which planning
#' units could be potentially allocated to each zone (per which
#' planning units have `NA` values).
#' }
#'
#' \item{absolute_held}{
#' `numeric` total amount of each feature secured within
#' the solution. It is calculated as the sum of the feature data,
#' supplied when creating a [problem()] object
#' (e.g., presence/absence values), weighted by the status of each
#' planning unit in the solution (e.g., selected or not for
#' prioritization).
#' }
#'
#' \item{relative_held}{
#' `numeric` proportion of each feature secured within the solution. It is
#' calculated by dividing values in the `"absolute_held"` column by those in the
#' `"total_amount"` column.
#' }
#'
#' }
#'
#' @name eval_feature_representation_summary
#'
#' @seealso
#' See [summaries] for an overview of all functions for summarizing solutions.
#'
#' @family summaries
#'
#' @examplesIf asNamespace("prioritizr")$do_run_example()
#' # set seed for reproducibility
#' set.seed(500)
#'
#' # load data
#' sim_pu_raster <- get_sim_pu_raster()
#' sim_pu_polygons <- get_sim_pu_polygons()
#' sim_features <- get_sim_features()
#' sim_zones_pu_raster <- get_sim_zones_pu_raster()
#' sim_zones_pu_polygons <- get_sim_zones_pu_polygons()
#' sim_zones_features <- get_sim_zones_features()
#'
#' # create a simple conservation planning dataset so we can see exactly
#' # how feature representation is calculated
#' pu <- data.frame(
#'   id = seq_len(10),
#'   cost = c(0.2, NA, runif(8)),
#'   spp1 = runif(10),
#'   spp2 = c(rpois(9, 4), NA)
#' )
#'
#' # create problem
#' p1 <-
#'   problem(pu, c("spp1", "spp2"), cost_column = "cost") %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(0.1) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(verbose = FALSE)
#'
#' # create a solution
#' # specifically, a data.frame with a single column that contains
#' # binary values indicating if each planning units was selected or not
#' s1 <- data.frame(s = c(1, NA, rep(c(1, 0), 4)))
#' print(s1)
#'
#' # calculate feature representation
#' r1 <- eval_feature_representation_summary(p1, s1)
#' print(r1)
#'
#' # let's verify that feature representation calculations are correct
#' # by manually performing the calculations and compare the results with r1
#' ## calculate total amount for each feature
#' print(
#'   setNames(
#'     c(sum(pu$spp1, na.rm = TRUE), sum(pu$spp2, na.rm = TRUE)),
#'     c("spp1", "spp2")
#'   )
#' )
#'
#' ## calculate absolute amount held for each feature
#' print(
#'   setNames(
#'     c(sum(pu$spp1 * s1$s, na.rm = TRUE), sum(pu$spp2 * s1$s, na.rm = TRUE)),
#'     c("spp1", "spp2")
#'   )
#' )
#'
#' ## calculate relative amount held for each feature
#' print(
#'   setNames(
#'     c(
#'       sum(pu$spp1 * s1$s, na.rm = TRUE) / sum(pu$spp1, na.rm = TRUE),
#'       sum(pu$spp2 * s1$s, na.rm = TRUE) / sum(pu$spp2, na.rm = TRUE)
#'     ),
#'     c("spp1", "spp2")
#'   )
#' )
#'
#' # solve problem using an exact algorithm solver
#' s1_2 <- solve(p1)
#' print(s1_2)
#'
#' # calculate feature representation in this solution
#' r1_2 <- eval_feature_representation_summary(
#'   p1, s1_2[, "solution_1", drop = FALSE]
#' )
#' print(r1_2)
#'
#' # build minimal conservation problem with raster data
#' p2 <-
#'   problem(sim_pu_raster, sim_features) %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(0.1) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(verbose = FALSE)
#'
#' # solve problem
#' s2 <- solve(p2)
#'
#' # print solution
#' print(s2)
#'
#' # calculate feature representation in the solution
#' r2 <- eval_feature_representation_summary(p2, s2)
#' print(r2)
#'
#' # plot solution
#' plot(s2, main = "solution", axes = FALSE)
#'
#' # build minimal conservation problem with polygon data
#' p3 <-
#'   problem(sim_pu_polygons, sim_features, cost_column = "cost") %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(0.1) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(verbose = FALSE)
#'
#' # solve problem
#' s3 <- solve(p3)
#'
#' # print first six rows of the attribute table
#' print(head(s3))
#'
#' # calculate feature representation in the solution
#' r3 <- eval_feature_representation_summary(p3, s3[, "solution_1"])
#' print(r3)
#'
#' # plot solution
#' plot(s3[, "solution_1"], main = "solution", axes = FALSE)
#'
#' # build multi-zone conservation problem with raster data
#' p4 <-
#'   problem(sim_zones_pu_raster, sim_zones_features) %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(matrix(runif(15, 0.1, 0.2), nrow = 5, ncol = 3)) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(verbose = FALSE)
#'
#' # solve problem
#' s4 <- solve(p4)
#'
#' # print solution
#' print(s4)
#'
#' # calculate feature representation in the solution
#' r4 <- eval_feature_representation_summary(p4, s4)
#' print(r4)
#'
#' # plot solution
#' plot(category_layer(s4), main = "solution", axes = FALSE)
#'
#' # build multi-zone conservation problem with polygon data
#' p5 <-
#'   problem(
#'     sim_zones_pu_polygons, sim_zones_features,
#'     cost_column = c("cost_1", "cost_2", "cost_3")
#'   ) %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(matrix(runif(15, 0.1, 0.2), nrow = 5, ncol = 3)) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(verbose = FALSE)
#'
#' # solve problem
#' s5 <- solve(p5)
#'
#' # print first six rows of the attribute table
#' print(head(s5))
#'
#' # calculate feature representation in the solution
#' r5 <- eval_feature_representation_summary(
#'   p5, s5[, c("solution_1_zone_1", "solution_1_zone_2", "solution_1_zone_3")]
#' )
#' print(r5)
#'
#' # create new column representing the zone id that each planning unit
#' # was allocated to in the solution
#' s5$solution <- category_vector(
#'   s5[, c("solution_1_zone_1", "solution_1_zone_2", "solution_1_zone_3")]
#' )
#' s5$solution <- factor(s5$solution)
#'
#' # plot solution
#' plot(s5[, "solution"])
#'
#' @export
eval_feature_representation_summary <- function(x, solution) {
  assert_required(x)
  assert_required(solution)
  assert(is_generic_conservation_problem(x))
  UseMethod("eval_feature_representation_summary")
}

#' @rdname eval_feature_representation_summary
#' @method eval_feature_representation_summary ConservationProblem
#' @export
eval_feature_representation_summary.ConservationProblem <- function(
  x, solution
) {
  # assert arguments are valid
  assert_required(x)
  assert_required(solution)
  assert(is_conservation_problem(x))
  # extract solution
  solution <- planning_unit_solution_status(x, solution)
  solution[is.na(solution)] <- 0
  # run calculations
  internal_eval_feature_representation_summary(x, solution)
}

#' @rdname eval_feature_representation_summary
#' @method eval_feature_representation_summary MultiConservationProblem
#' @export
eval_feature_representation_summary.MultiConservationProblem <- function(
  x, solution
) {
  # assert arguments are valid
  assert_required(x)
  assert_required(solution)
  assert(is_multi_conservation_problem(x))
  # extract solution
  solution <- planning_unit_solution_status(x, solution)
  solution[is.na(solution)] <- 0
  # calculate representation
  out <- do.call(
    rbind,
    lapply(
      seq_along(x$problems),
      function(i) {
        out <- internal_eval_feature_representation_summary(
          x$problems[[i]], solution
        )
        out$problem <- x$problem_names()[[i]]
        out
      }
    )
  )
  out <- tibble::as_tibble(out)
  # return result
  out[, c("problem", setdiff(names(out), "problem")), drop = FALSE]
}

internal_eval_feature_representation_summary <- function(x, solution) {
  # calculate amount of each feature in each planning unit
  total <- x$feature_zone_abundances()
  maxs <- x$feature_overall_abundances()
  held <- vapply(
    seq_len(x$number_of_zones()),
    FUN.VALUE = numeric(nrow(x$data$rij_matrix[[1]])),
    function(i) {
      as.numeric(
        x$data$rij_matrix[[i]] %*%
        Matrix::Matrix(
          solution[, i],
          ncol = 1,
          nrow = nrow(solution),
          sparse = TRUE
        )
      )
    }
  )
  # prepare output
  if (x$number_of_zones() == 1) {
    out <- tibble::tibble(
      summary = "overall",
      feature = x$feature_names(),
      total_amount = unname(c(total)),
      absolute_held = unname(c(held)),
      relative_held = unname(c(held / total))
    )
  } else {
    total <- c(maxs, c(total))
    held <- c(Matrix::rowSums(held), c(held))
    out <- tibble::tibble(
      summary = rep(
        c("overall", x$zone_names()), each = x$number_of_features()
      ),
      feature = rep(x$feature_names(), x$number_of_zones() + 1),
      total_amount = unname(total),
      absolute_held = unname(held),
      relative_held = unname(c(held / total))
    )
  }
  out
}
