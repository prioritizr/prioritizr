test_that("single zone", {
  # create data
  pu <- data.frame(
    id = seq_len(4), cost = c(10, 2, NA, 3),
    spp1 = c(1, 0, 0, 1), spp2 = c(10, 5, 10, 6)
  )
  budgets <- c(2.5, 5)
  # create problem
  p <-
    problem(
      matrix(pu$cost, ncol = 1),
      data.frame(id = seq_len(2), name = c("spp1", "spp2")),
      as.matrix(t(pu[, 3:4]))
    ) %>%
    add_min_set_objective() %>%
    add_absolute_targets(c(2, 10)) %>%
    add_binary_decisions() %>%
    add_default_solver(gap = 0, verbose = FALSE)
  # create a solution
  s <- c(0, 1, NA, 1)
  # calculate scores
  r1 <- eval_proximity_importance(p, s)
  # create correct total scores
  r2 <- matrix(c(0, 1, NA_real_, 0.5), ncol = 1)
  # run tests
  # TODO
})

test_that("multipe zones", {
  # TODO
})

test_that("invalid inputs", {
  # TODO
})
