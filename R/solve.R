#' @include internal.R ConservationProblem-class.R OptimizationProblem-class.R compile.R presolve_check.R assertions_pass_presolve_check.R
NULL

#' Solve
#'
#' Solve a conservation planning problem.
#'
#' @param a [problem()] or [multi_problem()] object.
#'
#' @param b missing.
#'
#' @param ... arguments passed to [compile()].
#'
#' @param run_checks `logical` value indicating if presolve checks
#' should be run prior solving the problem. These checks are performed using
#' the [presolve_check()] function. Defaults to `TRUE`.
#' Note that skipping these checks may reduce run time for large problems.
#'
#' @param force `logical` value indicating if an attempt to should be
#' made to solve the problem even if potential issues were detected during
#' the presolve checks. Defaults to `FALSE`.
#'
#' @param remove_duplicates `logical` value indicating if duplicated
#' solutions should be removed. Note that `remove_duplicates` only
#' has an affect if `a` has a portfolio or multi-objective optimization
#' approach that involves generating multiple solutions
#' (see [portfolios] and [approaches] for details).
#' Defaults to `FALSE`.
#'
#' @details
#' After formulating a conservation planning [problem()],
#' it can be solved using an exact algorithm solver (see [solvers]
#' for available solvers). If no solver has been explicitly specified,
#' then the best available exact algorithm solver will be used by default
#' (see [add_default_solver()]). Although these exact algorithm
#' solvers will often display a lot of information that isn't really that
#' helpful (e.g., nodes, cutting planes), they do display information
#' about the progress they are making on solving the problem (e.g., the
#' performance of the best solution found at a given point in time). If
#' potential issues were detected during the
#' presolve checks (see [presolve_check()])
#' and the problem is being forcibly solved (i.e., with `force = TRUE`),
#' then it is also worth checking for any warnings displayed by the solver
#' to see if these potential issues are actually causing issues
#' (e.g., *Gurobi* can display warnings that include
#' `"Warning: Model contains large matrix coefficient range"` and
#' `"Warning: Model contains large rhs"`).
#'
#' @section Output format:
#' This function will output solutions in a similar format to the
#' planning units associated with `a`. Note that if multiple solutions are
#' generated (e.g., see [portfolios] and (see [approaches]),
#' then each solution may be returned as an element of a `list` object.
#' Specifically, the solutions will have the following format based on
#' the types of planning units in `a`.
#'
#' \describe{
#'
#' \item{`a` has `numeric` planning units}{
#' Here the solution will be
#' returned as a `numeric` vector. In particular, each element in the vector
#' corresponds to a different planning unit.
#' Note that if a portfolio is used to generate multiple solutions,
#' then a `list` of such `numeric` vectors will be returned.
#' }
#'
#' \item{`a` has `matrix` planning units}{
#' Here the solution will be
#' returned as a `matrix` object.
#' In particular, rows correspond to different planning units,
#' and columns correspond to different  management zones.
#' Note that if a portfolio is used to generate multiple solutions,
#' then a `list` of such `matrix` objects will be returned.
#' }
#'
#' \item{`a` has [terra::rast()] planning units}{
#' Here the solution
#' will be returned as a [terra::rast()] object.
#' If `a` contains multiple zones, then the solution object
#' will have a different layer for each management zone.
#' Note that if a portfolio is used to generate multiple solutions,
#' then a `list` of [terra::rast()] objects will be returned.
#' }
#'
#' \item{`a` has [sf::sf()], or `data.frame` planning units}{
#' Here the solution will be returned in the same data format as the planning
#' units.
#' In particular, each row corresponds to a different planning unit,
#' and columns contain solutions.
#' If `a` contains a single zone, then the solution object
#' will contain columns named by solution.
#' Specifically, the column names containing the solution values
#' be will named as `"solution_XXX"` where `"XXX"` corresponds to a solution
#' identifier (e.g., `"solution_1"`).
#' If `a` contains multiple zones, then the columns
#' containing solutions will be named as `"solution_XXX_YYY"` where
#' `"XXX"` corresponds to the solution identifier and `"YYY"` is the name
#' of the management zone (e.g., `"solution_1_zone1"`).
#' }
#'
#' }
#'
#' The output solutions have attributes that describe
#' optimization process or solution (see below for examples on accessing
#' these attributes). These attributes provide the following information.
#' \describe{
#' \item{\code{objective}}{
#' \code{numeric} mathematical objective value for the solution used
#' to evaluate the prioritization during optimization.
#' }
#' \item{\code{runtime}}{
#' \code{numeric} total amount of time elapsed while during the optimization
#' process (reported in seconds). Note that this measure of time does not
#' include any data pre-processing or post-processing steps.
#' }
#' \item{\code{status}}{
#' \code{character} status of the optimization process.
#' This status typically describes
#' the reason why the optimization process terminated. For example,
#' it might indicate that the optimization process terminated because
#' an optimal solution was found, or because a pre-specified time limit
#' was reached. These status values are (mostly) obtained directly from
#' the solver software, and so we recommend consulting the solver's
#' documentation for further information on what particular status values mean.
#' Note that some solvers (e.g., Gurobi and HiGHS) will return
#' an `"OPTIMAL"` status when the solver has found a solution within the
#' pre-specified optimality gap (e.g., it has found a solution within 10% of
#' optimality), even though the solution itself may not be strictly optimal.
#' }
#' \item{\code{gap}}{
#' \code{numeric} optimality of the solution. This gap value provides an upper
#' bound of how far the solution is from optimality.
#' For example, you might specify a
#' 10% optimality gap for the optimization process (e.g., using
#' `add_highs_solver(gap = 0.1)`), and this might produce a solution that is
#' actually 5% from optimality. As such, the solution might have a gap value
#' of 0.05 (corresponding to 5%). Because this value represents an upper bound,
#' it is also possible that the solution in this example
#' -- even though it is actually 5% from optimality -- might have a gap value
#' of 7% (i.e., 0.07). Note that only some solvers are able to
#' provide this information (i.e., the *Gurobi* and *HiGHS* solvers),
#' and other solvers will have a missing (`NA`) value.
#' }
#' \item{\code{objbound}}{
#' \code{numeric} best known bound of the optimal objective.
#' Note that only some solvers are able to
#' provide this information (i.e., the *Gurobi* solvers),
#' and other solvers will have a missing (`NA`) value.
#' }
#' }
#'
#' @return
#' A `numeric`, `matrix`, `data.frame`, [sf::st_sf()], or
#' [terra::rast()], or `list` object containing the solution(s) to the problem.
#' Although solutions will generally be returned in the same format
#' as the planning units in `a`, these solutions may be returned in a `list`
#' object if multiple solutions are produced during the optimization process
#' (see Output format section for further details).
#'
#' @seealso
#' See [problem()] and [multi_problem()] to create conservation planning
#' problems. Also, see [presolve_check()] to check problems for potential
#' issues prior to solving a problem, and [category_layer()] and
#' [category_vector()] to reformat solutions that contain multiple zones.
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
#' # build minimal conservation problem with raster data
#' p1 <-
#'   problem(sim_pu_raster, sim_features) %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(0.1) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(verbose = FALSE)
#'
#' # solve the problem
#' s1 <- solve(p1)
#'
#' # print solution
#' print(s1)
#'
#' # print attributes describing the optimization process and the solution
#' print(attr(s1, "objective"))
#' print(attr(s1, "runtime"))
#' print(attr(s1, "status"))
#' print(attr(s1, "gap"))
#'
#' # calculate feature representation in the solution
#' r1 <- eval_feature_representation_summary(p1, s1)
#' print(r1)
#'
#' # plot solution
#' plot(s1, main = "solution", axes = FALSE)
#'
#' # build minimal conservation problem with polygon data
#' p2 <-
#'   problem(sim_pu_polygons, sim_features, cost_column = "cost") %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(0.1) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(verbose = FALSE)
#'
#' # solve the problem
#' s2 <- solve(p2)
#'
#' # print solution
#' print(s2)
#'
#' # calculate feature representation in the solution
#' r2 <- eval_feature_representation_summary(p2, s2[, "solution_1"])
#' print(r2)
#'
#' # plot solution
#' plot(s2[, "solution_1"], main = "solution", axes = FALSE)
#'
#' # build multi-zone conservation problem with raster data
#' p3 <-
#'   problem(sim_zones_pu_raster, sim_zones_features) %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(matrix(runif(15, 0.1, 0.2), nrow = 5, ncol = 3)) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(verbose = FALSE)
#'
#' # solve the problem
#' s3 <- solve(p3)
#'
#' # print solution
#' print(s3)
#'
#' # calculate feature representation in the solution
#' r3 <- eval_feature_representation_summary(p3, s3)
#' print(r3)
#'
#' # plot solution
#' plot(category_layer(s3), main = "solution", axes = FALSE)
#'
#' # build multi-zone conservation problem with polygon data
#' p4 <-
#'   problem(
#'     sim_zones_pu_polygons, sim_zones_features,
#'     cost_column = c("cost_1", "cost_2", "cost_3")
#'   ) %>%
#'   add_min_set_objective() %>%
#'   add_relative_targets(matrix(runif(15, 0.1, 0.2), nrow = 5, ncol = 3)) %>%
#'   add_binary_decisions() %>%
#'   add_default_solver(verbose = FALSE)
#'
#' # solve the problem
#' s4 <- solve(p4)
#'
#' # print solution
#' print(s4)
#'
#' # calculate feature representation in the solution
#' r4 <- eval_feature_representation_summary(
#'   p4, s4[, c("solution_1_zone_1", "solution_1_zone_2", "solution_1_zone_3")]
#' )
#' print(r4)
#'
#' # create new column representing the zone id that each planning unit
#' # was allocated to in the solution
#' s4$solution <- category_vector(
#'   s4[, c("solution_1_zone_1", "solution_1_zone_2", "solution_1_zone_3")]
#' )
#' s4$solution <- factor(s4$solution)
#'
#' # plot solution
#' plot(s4[, "solution"])
#'
#' @name solve
NULL

#' @rdname solve
#' @method solve ConservationProblem
#' @export solve.ConservationProblem
#' @export
solve.ConservationProblem <- function(a, b, ...,
                                      run_checks = TRUE, force = FALSE,
                                      remove_duplicates = FALSE) {
  # assert arguments are valid
  assert_required(a)
  assert(
    assertthat::is.flag(run_checks),
    assertthat::noNA(run_checks),
    assertthat::is.flag(force),
    assertthat::noNA(force),
    assertthat::is.flag(remove_duplicates),
    assertthat::noNA(remove_duplicates)
  )
  if (!rlang::is_missing(b)) {
    cli::cli_abort("{.arg b} must not be specified.") # nocov
  }
  # compile optimization problem
  opt <- internal_compile(a, ...)
  # run presolve check
  if (isTRUE(run_checks)) {
    if (isTRUE(force)) {
      verify_pass_presolve_check(
        opt,
        run_budget_checks = TRUE,
        call = NULL
      )
    } else {
      assert_pass_presolve_check(
        opt,
        run_budget_checks = TRUE,
        show_bypass_message = TRUE
      )
    }
  }
  # solve problem
  if (isTRUE(a$solver$data$verbose)) {
    cli::cli_h1("Optimization")
  }
  sol <- a$portfolio$run(opt, a$solver)
  # check that solution is valid
  assert(is_valid_raw_solution(sol, time_limit = a$solver$data$time_limit))
  # if needed, remove duplicate solutions
  if (isTRUE(remove_duplicates)) {
    sol <- distinct_raw_solutions(a, sol)
  }
  # check that desired number of solutions were found
  portfolio_number_solutions <- a$portfolio$get_data("number_solutions")
  if (
    !is.Waiver(portfolio_number_solutions) &&
    assertthat::is.number(portfolio_number_solutions) &&
    isTRUE(length(sol) != portfolio_number_solutions)
  ) {
    cli::cli_inform(
      message = c(
        "i" = paste0(
          "Found {.val {length(sol)}} out of the requested ",
          "{.val {portfolio_number_solutions}} ",
          ifelse(isTRUE(remove_duplicates), "non-duplicate ", ""),
          "solution{?s}."
        )
      )
    )
  }
  # return formatted solution(s)
  solve_solution_format(
     x = planning_unit_solution_format(
      x = a,
      status = lapply(sol, convert_raw_solution_to_solution_status, x = a),
      prefix = paste0("solution_", seq_along(sol)),
      append = TRUE
    ),
    raw_solution = sol
  )
}

#' @rdname solve
#' @method solve MultiConservationProblem
#' @export solve.MultiConservationProblem
#' @export
solve.MultiConservationProblem <- function(a, b, ...,
                                              run_checks = TRUE,
                                              force = FALSE,
                                              remove_duplicates = FALSE) {
  # assert arguments are valid
  assert_required(a)
  assert(
    assertthat::is.flag(run_checks),
    assertthat::noNA(run_checks),
    assertthat::is.flag(force),
    assertthat::noNA(force),
    assertthat::is.flag(remove_duplicates),
    assertthat::noNA(remove_duplicates)
  )
  assert(
    !is.Waiver(a$appraoch),
    msg = c(
      "{.fn multi_problem} must have an approach.",
      "i" = paste(
        "See {.topic prioritizr::approaches} for guidance on selecting",
        "a multi-objective optimization approach."
      )
    )
  )
  if (!rlang::is_missing(b)) {
    cli::cli_abort("{.arg b} must not be specified.") # nocov
  }
  # compile problems
  opt <- stats::setNames(
    lapply(a$problems, internal_compile, call = fn_current_env()),
    names(a$problems)
  )
  # check if budget is required
  run_budget_checks <- is_run_budget_checks.MultiConservationProblem(a)
  # run presolve check
  if (isTRUE(run_checks)) {
    if (isTRUE(force)) {
      verify_pass_presolve_check(
        opt,
        run_budget_checks = run_budget_checks,
        call = NULL
      )
    } else {
      assert_pass_presolve_check(
        opt,
        run_budget_checks = run_budget_checks,
        show_bypass_message = TRUE
      )
    }
  }
  # compile multi-objective optimization problem
  opt <- multi_compile(opt)
  # check for infeasibility
  assert(
    all(opt$opt$lb() <= opt$opt$ub()),
    msg = c(
      paste(
        "{.fun multi_problem} has {.fun problem} objects with conflicting",
        "locked constraints and/or cost data."
      ),
      "i" = paste(
        "For example, this can be caused by one {.fun problem} having",
        "{.fun add_locked_in_constraints} for a planning unit, and another",
        "{.fun problem} having {.fun add_locked_out_constraints} for the same",
        "planning unit.",
        "Additionally, this can also be caused by one {.fun problem}",
        "having {.fun add_manual_locked_constraints} to lock in a planning",
        "unit to a particular zone, and another {.fun problem} having",
        "a missing ({.val {NA}}) cost value for allocating that planning",
        "unit to that same zone."
      )
    )
  )
  # solve problem
  if (isTRUE(a$solver$data$verbose)) {
    cli::cli_h1("Optimization")
  }
  a$approach$calculate(opt, a)
  sol <- a$approach$run(opt, a$solver)
  sol_attr <- attributes(sol)
  # check that solution is valid
  assert(is_valid_raw_solution(sol, time_limit = a$solver$data$time_limit))
  # if needed, remove duplicate solutions
  if (isTRUE(remove_duplicates)) {
    sol <- distinct_raw_solutions(a$problems[[1]], sol)
  }
  # check that desired number of solutions were found
  approach_number_solutions <- a$approach$get_internal("number_solutions")
  if (
    !is.Waiver(approach_number_solutions) &&
    assertthat::is.number(approach_number_solutions) &&
    isTRUE(length(sol) != approach_number_solutions)
  ) {
    cli::cli_inform(
      message = c(
        "i" = paste0(
          "Found {.val {length(sol)}} out of the requested ",
          "{.val {approach_number_solutions}} ",
          ifelse(isTRUE(remove_duplicates), "non-duplicate ", ""),
          "solution{?s}."
        )
      )
    )
  }
  # generate formatted solution(s)
  out <- solve_solution_format(
     x = planning_unit_solution_format(
      x = a$problems[[1]],
      status = lapply(
        sol, convert_raw_solution_to_solution_status, x = a$problems[[1]]
      ),
      prefix = paste0("solution_", seq_along(sol)),
      append = TRUE
    ),
    raw_solution = sol
  )
  # if needed, add attributes from multi-objective approach
  if (!is.null(sol_attr)) {
    for (i in seq_along(sol_attr)) {
      attr(out, names(sol_attr)[[i]]) <- sol_attr[[i]]
    }
  }
  # return result
  out
}

#' Solve solution format
#'
#' Format a solution status so that it is consistent with the planning unit data
#' used to generate the solution. Additionally, this function will
#' add solver information to the solution too,
#'
#' @param x `list` of objects.
#'
#' @param raw_solution `list` of raw solution objects.
#'
#' @inherit solve return
#'
#' @noRd
solve_solution_format <- function(x, raw_solution) {
  # assert valid arguments
  assert(
    is.list(raw_solution),
    .internal = TRUE
  )
  # if needed, format x
  if (is.list(x) && !inherits(x, "data.frame")) {
    ## if x is a list of matrices with a single column,
    ## then convert to numeric
    if (is.matrix(x[[1]]) && ncol(x[[1]]) == 1) {
      x <- lapply(x, as.numeric)
    }
    ## if x is a list with a single element,
    ## then extract the element
    if (length(x) == 1) {
      x <- x[[1]]
    }
  }
  # add attributes with information on the solution and solver
  attr(x, "objective") <- solve_solution_attribute_format(
    raw_solution, "objective", "numeric"
  )
  attr(x, "status") <- solve_solution_attribute_format(
    raw_solution, "status", "character"
  )
  attr(x, "runtime") <- solve_solution_attribute_format(
    raw_solution, "runtime", "numeric"
  )
  attr(x, "gap") <- solve_solution_attribute_format(
    raw_solution, "gap", "numeric"
  )
  attr(x, "objbound") <-  solve_solution_attribute_format(
    raw_solution, "gap", "numeric"
  )
  # return result
  x
}

solve_solution_attribute_format <- function(raw_solution, name, mode) {
  # assert arguments are valid
  assert(
    is.list(raw_solution),
    assertthat::has_name(raw_solution[[1]], name),
    is.atomic(raw_solution[[1]][[name]]),
    .internal = TRUE
  )
  # format data
  if (length(raw_solution[[1]][[name]]) > 1L) {
    out <- t(vapply(
      raw_solution,
      `[[`, vector(mode, length(raw_solution[[1]][[name]])),
       name
    ))
    colnames(out) <- names(raw_solution[[1]][[name]])
    rownames(out) <- paste0("solution_", seq_along(raw_solution))
  } else {
    out <- stats::setNames(
      c(vapply(raw_solution, `[[`, vector(mode, 1), name)),
      paste0("solution_", seq_along(raw_solution))
    )
  }
  # return result
  out
}

#' Convert raw solution to status
#'
#' Convert a raw solution a planning unit solution status matrix.
#'
#' @param x [problem()] object.
#'
#' @param status `numeric` vector with solution. Alternatively, `status` may be
#' a `list` with an element `x` that contains the solution.
#'
#' @param indices `numeric` with planning unit indices for assigning status
#' values.
#'
#' @return A `matrix` object.
#'
#' @noRd
convert_raw_solution_to_solution_status <- function(x, status, indices = NULL) {
  # assert valid arguments
  assert(is_conservation_problem(x), .internal = TRUE)
  # if status is a list, then extract it
  ## note that if status is a list then we assume that it is the raw output
  ## from a solver and so we need to extract the values for the decision
  ## variables that correspond to planning unit status values
  if (is.list(status)) {
    status <- status$x[
      seq_len(x$number_of_planning_units() * x$number_of_zones())
    ]
  }
  # additional validation checks
  assert(is.numeric(status), .internal = TRUE)
  if (!is.null(indices)) {
    assert(
      is.integer(indices) || is_integer(indices),
      identical(length(indices), length(status)),
      .internal = TRUE
    )
  } else {
    assert(
      length(status) >= (x$number_of_planning_units() * x$number_of_zones()),
      .internal = TRUE
    )
    indices <- seq_len(x$number_of_planning_units() * x$number_of_zones())
  }
  # prepare result
  out <- matrix(
    0,
    nrow = x$number_of_planning_units(),
    ncol = x$number_of_zones()
  )
  out[indices] <- c(status)
  # ensure that planning units with NA costs are assigned NA status values
  out <- out + (x$planning_unit_costs() * 0)
  # return result
  out
}

#' Distinct raw solution
#'
#' Obtain a distinct set of raw solutions.
#'
#' @param x [problem()] object.
#'
#' @param solutions `list` object with solutions.
#'
#' @details
#' Solutions are considered distinct if they have different planning unit
#' solution statuses.
#'
#' @return A `list` object with a subset of solutions from `x`.
#'
#' @noRd
distinct_raw_solutions <- function(x, solutions) {
  # assert valid arguments
  assert(
    is_conservation_problem(x),
    is.list(solutions),
    .internal = TRUE
  )
  # calculate hashes for each solution
  idx <- seq_len(x$number_of_zones() * x$number_of_planning_units())
  hash <- vapply(
    solutions,
    function(s) cli::hash_obj_md5(s$x[idx]),
    character(1)
  )
  # return subset of solutions that are unique
  solutions[!duplicated(hash)]
}
