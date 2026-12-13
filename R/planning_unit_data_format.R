#' @include internal.R
NULL

#' Planning unit data format
#'
#' Prepare data to follow the same format as a planning unit dataset.
#'
#' @inheritParams planning_unit_solution_format
#'
#' @param values `matrix` or `list` of `matrix` objects with data values.
#'
#' @return
#' If `values` is a `matrix` vector, then an object of the same class as the
#' planning units in `x` is returned (i.e., a
#' `numeric` vector, `matrix`, `data.frame`, `sf`,
#' or `SpatRaster` object). Otherwise, if `values` is a `list`, then a
#' list of objects of the same class as the planning unit is `x` is returned.
#'
#' @name planning_unit_data_format
#'
#' @noRd
methods::setGeneric(
  "planning_unit_data_format",
  signature = methods::signature("x", "values", "data"),
  function(x, values, data, ...) {
    assert_required(x)
    assert_required(values)
    assert(
      is_conservation_problem(x),
      is_inherits(values, c("matrix", "list"))
    )
    if (is.list(values)) {
      assert(all_elements_inherit(values, "matrix"))
    }
    standardGeneric("planning_unit_data_format")
  }
)

methods::setMethod(
  "planning_unit_data_format",
  methods::signature("ConservationProblem", "matrix", "missing"),
  function(
    x, values, data, prefix = NULL, append = FALSE, call = fn_caller_env()
  ) {
    planning_unit_data_format(
      x, values, data = x$data$cost,
      prefix = prefix, append = append, call = call
    )
  }
)

methods::setMethod(
  "planning_unit_data_format",
  methods::signature("ConservationProblem", "list", "missing"),
  function(
    x, values, data, prefix = NULL, append = FALSE, call = fn_caller_env()
  ) {
    # create a prefix for each element of values
    if (is.null(prefix)) {
      prefix <- list(NULL)[rep(1, length(values))]
    }
    if (length(prefix) == 1) {
      prefix <- list(prefix)[rep(1, length(values))]
    }
    # assert prefix specified for each values
    assert(
      identical(length(prefix), length(values)),
      call = call,
      .internal = TRUE,
      msg = paste(
        "{.arg prefix} should contain a single `character` value or a",
        "value for each element of values."
      )
    )
    # process data
    if (inherits(x$data$cost, c("sf", "data.frame"))) {
      ### if sf/data.frame, then process separately in matrix format to
      ### reduce memory requirements
      out <- lapply(seq_along(values), function(i) {
        planning_unit_data_format(
          x, values[[i]], data = data.frame(1),
          prefix = prefix[[i]], append = FALSE, call = call
        )
      })
      ### cbind the columns together
      out <- do.call(cbind, out)
      ### if append, then add in additional columns from the planning unit
      ### dataset
      if (isTRUE(append)) {
        if (inherits(x$data$cost, "sf")) {
          out <- cbind(sf::st_drop_geometry(x$data$cost), out)
        } else if (inherits(x$data$cost, "data.frame")) {
          out <- cbind(x$data$cost, out)
        }
      }
      ### perform additional processing needed for sf or data.frame datasets
      if (inherits(x$data$cost, "sf")) {
        out <- tibble::as_tibble(out)
        out$geometry <- sf::st_geometry(x$data$cost)
        out <- sf::st_sf(out, crs = sf::st_crs(x$data$cost))
      } else {
        out <- tibble::as_tibble(out)
      }
    } else {
      ### otherwise, then process separately in planning unit data format
      out <- lapply(seq_along(values), function(i) {
        planning_unit_data_format(
          x, values[[i]], append = append, call = call
        )
      })
      ### set names
      names(out) <- prefix
    }
    # return result
    out
  }
)

methods::setMethod(
  "planning_unit_data_format",
  methods::signature("ConservationProblem", "matrix", "numeric"),
  function(
    x, values, data, prefix = NULL, append = FALSE, call = fn_caller_env()
  ) {
    # assert valid arguments
    assert(
      identical(nrow(values), x$number_of_planning_units()),
      call = call,
      .internal = TRUE
    )
    # if values has multiple columns, then return data in matrix format
    if (ncol(values) > 1) {
      return(
        planning_unit_data_format(
          x, values, data = matrix(1),
          prefix = prefix, append = append, call = call
        )
      )
    }
    # initialize vector
    out <- c(NA_real_, x$number_of_total_units())
    # prepare output
    out[x$planning_unit_indices()] <- values
    # return output
    out
})

methods::setMethod(
  "planning_unit_data_format",
  methods::signature("ConservationProblem", "matrix", "matrix"),
  function(
    x, values, data, prefix = NULL, append = FALSE, call = fn_caller_env()
  ) {
    # assert valid arguments
    assert(
      identical(nrow(values), x$number_of_planning_units()),
      call = call,
      .internal = TRUE
    )
    # initialize matrices
    out <- matrix(
      NA_real_,
      nrow = x$number_of_total_units(),
      ncol = ncol(values)
    )
    # assign values values
    out[x$planning_unit_indices(), ] <- values
    # assign names
    colnames(out) <- planning_unit_data_format_names(x, values, prefix)
    # return output
    out
})

methods::setMethod(
  "planning_unit_data_format",
  methods::signature("ConservationProblem", "matrix", "data.frame"),
  function(
    x, values, data, prefix = NULL, append = FALSE, call = fn_caller_env()
  ) {
    # assert valid arguments
    assert(
      identical(nrow(values), x$number_of_planning_units()),
      .internal = TRUE,
      call = call,
      msg = c(
        paste(
          "{.arg values} must have",
          x$number_of_planning_units(),
          "rows."
        ),
        "x" = "{.arg values} has {nrow(values)} row{?s}."
      )
    )
    # prepare data in matrix format
    out <- planning_unit_data_format(
      x, values, matrix(1), prefix = prefix, append = append, call = call
    )
    # if needed, append columns from the planning unit dataset
    out <- as.data.frame(out)
    if (isTRUE(append)) {
      out <- cbind(x$data$cost, out)
    }
    # return result
    tibble::as_tibble(out)
})

methods::setMethod(
  "planning_unit_data_format",
  methods::signature("ConservationProblem", "matrix", "sf"),
  function(
    x, values, data, prefix = NULL, append = FALSE, call = fn_caller_env()
  ) {
    # assert valid arguments
    assert(
      identical(nrow(values), x$number_of_planning_units()),
      .internal = TRUE,
      call = call,
      msg = c(
        paste(
          "{.arg values} must have",
          x$number_of_planning_units(),
          "rows."
        ),
        "x" = "{.arg values} has {nrow(values)} row{?s}."
      )
    )
    # prepare data in matrix format
    out <- planning_unit_data_format(
      x, values, matrix(1), prefix = prefix, append = append, call = call
    )
    # if needed, append columns from the planning unit dataset
    out <- as.data.frame(out)
    if (isTRUE(append)) {
      out <- cbind(sf::st_drop_geometry(x$data$cost), out)
    }
    # convert to sf
    out <- tibble::as_tibble(out)
    out$geometry <- sf::st_geometry(x$data$cost)
    sf::st_sf(out, crs = sf::st_crs(x$data$cost))
})

methods::setMethod(
  "planning_unit_data_format",
  methods::signature("ConservationProblem", "matrix", "SpatRaster"),
  function(
    x, values, data, prefix = NULL, append = FALSE, call = fn_caller_env()
  ) {
    # assert valid arguments
    assert(
      identical(nrow(values), x$number_of_planning_units()),
      .internal = TRUE,
      call = call,
      msg = c(
        paste(
          "{.arg values} must have",
          x$number_of_planning_units() * x$number_of_zones(),
          "elements."
        ),
        "x" = "{.arg values} has {nrow(values)} rows{?s}."
      )
    )
    # extract data
    idx <- x$planning_unit_indices()
    # prepare result
    out <- terra::rast(x$data$cost)
    for (i in seq_len(ncol(values))) {
      out[[i]][idx] <- values[, i]
    }
    # assign names
    names(out) <- planning_unit_data_format_names(x, values, prefix)
    # return result
    out
})

#' Names for planning unit data
#'
#' Generate names for columns or layers for data formatted with
#' `planning_unit_data_format()`.
#'
#' @inheritParams planning_unit_data_format
#'
#' @return A `character` vector.
#'
#' @noRd
planning_unit_data_format_names <- function(x, values, prefix) {
  if (identical(prefix, NA) && identical(ncol(values), x$number_of_zones())) {
    out <- x$zone_names()
  } else if (is.null(prefix)) {
    out <- paste0("data_", seq_len(ncol(values)))
  } else if (identical(length(prefix), ncol(values))) {
    out <- prefix
  } else {
    out <- paste0(prefix[[1]], "_", seq_len(ncol(values)))
  }
  out
}
