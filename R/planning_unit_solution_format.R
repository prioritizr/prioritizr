#' @include internal.R
NULL

#' Planning unit solution format
#'
#' Format planning unit solution status data into a planning unit dataset.
#'
#' @param x [problem()] object.
#'
#' @param status `matrix` or `list` of `matrix` objects with solution
#' status values.
#'
#' @param data planning unit data. These data may be an a
#' `numeric` vector, `matrix`, `data.frame`, `sf`,
#' or `SpatRaster` object. If `data` is missing, then planning unit data are
#' automatically extracted from `x`.
#' In most cases, `data` should not be supplied
#' so that the planning unit data can be handled automatically.
#'
#' @param prefix `character` prefix for naming different columns or layers in
#' the output.
#' Defaults to `NULL` such that no prefix is applied.
#'
#' @param append `logical` indicating if the columns in the planning unit
#' dataset should be appended to the output? Note that this only has an effect
#' if the planning units in `x` are a `sf` or `data.frame` object.
#' Defaults to `FALSE`.
#'
#' @param ... not used.
#'
#' @inheritParams assert
#'
#' @return
#' If `status` is a `matrix` vector, then an object of the same class as the
#' planning units in `x` is returned (i.e., a
#' `numeric` vector, `matrix`, `data.frame`, `sf`,
#' or `SpatRaster` object). Otherwise, if `status` is a `list`, then a
#' list of objects of the same class as the planning unit is `x` is returned.
#'
#' @name planning_unit_solution_format
#'
#' @noRd
planning_unit_solution_format <- function(x, status, data, prefix = NULL,
                                          append = FALSE,
                                          call = fn_caller_env()) {
  # assert arguments are valid
  assert_required(x, call = call, .internal = TRUE)
  assert_required(status, call = call, .internal = TRUE)
  assert(
    is_conservation_problem(x),
    is_inherits(status, c("matrix", "list")),
    call = call,
    .internal = TRUE
  )
  if (is.list(status)) {
    assert(
      all_elements_inherit(status, "matrix"),
      call = call,
      .internal = TRUE
    )
    assert(
      all(vapply(status, FUN.VALUE = integer(1), ncol) == x$number_of_zones()),
      msg = paste(
        "All elements of {.arg status} must have a column for each zone in",
        "{.arg x}."
      ),
      .internal = TRUE,
      call = call
    )
  } else {
    assert(
      identical(ncol(status), x$number_of_zones()),
      .internal = TRUE,
      call = call,
      msg = c(
        "{.arg status} must a column for each zone in {.arg x}",
        "x" = "{.arg status} has {ncol(status)} column{?s}."
      )
    )
  }
  # if prefix is NULL then,
  # set to NA so that names are set based on zone names
  if (is.null(prefix)) {
    prefix <- NULL
  }
  # format solution
  planning_unit_solution_format(
    x, status, data = x$data$cost,
    prefix = prefix, append = append, call = call
  )
}
