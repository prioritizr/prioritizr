#' @include internal.R ConservationProblem-class.R OptimizationProblem-class.R problem.R
NULL

#' Evaluate solution importance using proximity-based irreplaceability
#'
#' Calculate importance scores for planning units selected in a solution
#' using proximity-based irreplaceability scores (Baisero *et al.* 2020).
#'
#' @inheritParams eval_replacement_importance
#'
#' @details
#' This method is only recommended for large-scaled conservation
#' planning exercises (i.e., more than 100,000 planning units) where
#' importance scores cannot be calculated using other methods in a feasible
#' period of time. This is because rarity weighted richness scores cannot (i)
#' account for the cost of different planning units, (ii) account for multiple
#' management zones, and (iii) identify truly irreplaceable planning units ---
#' unlike the replacement cost metric which does not suffer any of these
#' limitations. Note that this metric can only be calculated for [problem()]
#' objects that contain targets (see [targets] for more information).
#'
#' @section Mathematical formulation:
#' Proximity-based irreplaceability scores are calculated using the following
#' terms. Let \eqn{I} denote the set of planning units (indexed by
#' \eqn{i}), let \eqn{J} denote the set of conservation features (indexed by
#' \eqn{j}), let \eqn{r_{ij}}{rij} denote the amount of feature \eqn{j}
#' associated with planning unit \eqn{i}, and let \eqn{t_j}{tj} denote the
#' target for features \eqn{j}. Additionally, let \eqn{o_j}{oj} denote the
#' total abundance of features \eqn{j \in J}{j in J} (i.e., calculated as
#' \eqn{o_j = \sum_{i}^{I} r_{ij}}{oj = sum_i^I rij}).
#' Given these terms, proximity-based irreplaceability involves calculating
#' \eqn{\alpha_{ij}}{aij} scores that indicate the relative importance that
#' planning unit \eqn{i \in I}{i in I} has for feature \eqn{j}, and then using
#' these \eqn{\alpha_{ij}}{aij} scores to calculate \eqn{\beta_i}{bi} scores
#' to indicate the overall relative importance for each planning unit
#' \eqn{i \in I}{i in I}. In particular, the \eqn{\alpha_{ij}}{aij} scores are
#' calculated as follows.
#'
#' \deqn{
#' \alpha_{ij} = \left\{
#' \begin{array}{ll}
#' 0 & \mbox{if } t_j = 0, \\
#' 0 & \mbox{if } (t_i \geq o_j) \mbox{ and } (r_{ij} = 0), \\
#' 1 & \mbox{if } (t_i \geq o_j) \mbox{ and } (r_{ij} > 0), \\
#' \mathit{min}(\frac{r_{ij}}{(o_j - t_j), 1)} & \mbox{else }
#' \end{array}
#' \}
#' }{
#' aij = \{
#' 0 if tj = 0,
#' 0 if (tj >= oj) and (rij = 0),
#' 0 if (tj >= oj) and (rij > 0),
#' min(rij / (oj - tj), 1), else
#' \}
#' }
#'
#' After computing the \eqn{\alpha_{ij}}{aij} scores, the \eqn{\beta_i}{bi}
#' scores are calculated as follows.
#'
#' \deqn{
#' \beta_i = 1 - \prod_{j}^{J} (1 - \alpha_{ij})
#' }{
#' bi = 1 - prod_j^J (1 - aij)
#' }
#'
#' @inheritSection eval_cost_summary Solution format
#'
#' @inherit eval_ferrier_importance return seealso
#'
#' @family importances
#'
#' @examplesIf asNamespace("prioritizr")$do_run_example()
#' # set seed for reproducibility
#' set.seed(600)
#'
#' # load data
#' sim_pu_raster <- get_sim_pu_raster()
#' sim_pu_polygons <- get_sim_pu_polygons()
#' sim_features <- get_sim_features()
#'
#' # create minimal problem with raster planning units
#' p1 <-
#'   problem(sim_pu_raster, sim_features) %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(0.1) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(gap = 0, verbose = FALSE)
#'
#' # solve problem
#' s1 <- solve(p1)
#'
#' # print solution
#' print(s1)
#'
#' # plot solution
#' plot(s1, main = "solution", axes = FALSE)
#'
#' # calculate importance scores
#' px1 <- eval_proximity_importance(p1, s1)
#'
#' # print importance scores
#' print(prx1)
#'
#' # plot importance scores
#' plot(prx1, main = "proximity-based irreplaceability", axes = FALSE)
#'
#' # create minimal problem with polygon planning units
#' p2 <-
#'   problem(sim_pu_polygons, sim_features, cost_column = "cost") %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(0.05) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(gap = 0, verbose = FALSE)
#'
#' # solve problem
#' s2 <- solve(p2)
#'
#' # print solution
#' print(s2)
#'
#' # plot solution
#' plot(s2[, "solution_1"], main = "solution")
#'
#' # calculate importance scores
#' prx2 <- eval_proximity_importance(p2, s2[, "solution_1"])
#'
#' # plot importance scores
#' plot(prx2, main = "proximity-based irreplaceability")
#'
#' @references
#' Baisero D, Schuster R, and Plumptre AJ (2021) Redefining and mapping global
#' irreplaceability. *Conservation Biology*, 36: e13806.
#'
#' @export
eval_proximity_importance <- function(x, solution) {
  # assert valid arguments
  assert_required(x)
  assert_required(solution)
  assert(
    is_conservation_problem(x),
    is_inherits(
      solution,
      c("numeric", "data.frame", "matrix", "sf", "SpatRaster")
    )
  )
  # extract planning unit solution status
  status <- planning_unit_solution_status(x, solution)
  # calculate proximity scores
  v <- internal_eval_proximity_importance(x, status)

  print("v")
  print(v)

  print("x$planning_unit_indices()")
  print(x$planning_unit_indices())

  # return formatted values
  planning_unit_data_format(x, v, solution, prefix = colnames(v))
}

internal_eval_proximity_importance <- function(x, status,
                                               call = fn_caller_env()) {
  # assert valid arguments
  assert(
    is.numeric(status),
    is.matrix(status),
    call = call,
    .internal = TRUE
  )
  # preliminary calculations
  targets <- x$feature_targets()
  # validate data
  assert(
    all(targets$sense == ">="),
    msg = c(
      paste(
        "This function requires that all of the feature targets for {.arg x}",
        "have a {.code >=} sense."
      ),
      "i" = paste(
        "This is because the calculations only work",
        "for a limited range of problem formulations."
      ),
      "i" = "Try using {.fn eval_replacement_importance} instead."
    ),
    call = call
  )
  assert(
    all(targets$value >= 0),
    msg = c(
      "This function requires that all of the feature targets for {.arg x}",
      "are {.code >=} 0.",
      "i" = paste(
        "This is because the calculations only work",
        "for a limited range of problem formulations."
      ),
      "i" = "Try using {.fn eval_replacement_importance} instead."
    ),
    call = call
  )
  # calculate scores
  scores <- rcpp_proximity_score(
    rij_list = x$get_data("rij_matrix"),
    feature_maximums = x$feature_overall_abundances(),
    targets_list = targets,
    status = status
  )
  # ensure that beta scores have NAs in cells with missing cost values
  scores$beta <- scores$beta + (x$planning_unit_costs() * 0)
  # set column names for alpha scores
  if (
    identical(x$number_of_zones(), 1L) &&
    identical(seq_len(nrow(targets)), targets$feature)
  ) {
    colnames(scores$alpha) <- c(x$feature_names())
  } else {
    colnames(scores$alpha) <- c(paste0("target_", seq_len(ncol(targets))))
  }
  # set column names for beta scores
  colnames(scores$beta) <- paste0("prz_", x$zone_names())
  # return result in planning unit data format
  cbind(scores$alpha, scores$beta)
}
