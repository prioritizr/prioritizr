test_that("x = SpatRaster, features = SpatRaster", {
  # import data
  sim_pu_raster <- get_sim_pu_raster()
  sim_features <- get_sim_features()
  # update data
  sim_pu_raster <- terra::setValues(
    sim_pu_raster, runif(terra::ncell(sim_pu_raster), -1, 1)
  )
  sim_features[[1]] <-  terra::setValues(
    sim_features[[1]], runif(terra::ncell(sim_features[[1]]), -1, 1)
  )
  # create problem
  w <- capture_warnings(
    x <- problem(sim_pu_raster, sim_features),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "features")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    matrix(
      terra::global(
        terra::mask(
          terra::clamp(sim_features, lower = 0, values = TRUE),
          sim_pu_raster
        ), "sum", na.rm = TRUE
      )[[1]]
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    x$zone_names()
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    x$feature_names()
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = SpatRaster, features = ZonesSpatRaster", {
  # import data
  sim_zones_pu_raster <- get_sim_zones_pu_raster()
  sim_zones_features <- get_sim_zones_features()
  sim_units_mask <- max(!is.na(sim_zones_pu_raster))
  # update data
  sim_zones_pu_raster[[1]] <- terra::setValues(
    sim_zones_pu_raster[[1]],
    c(terra::values(sim_zones_pu_raster[[1]])) *
      runif(terra::ncell(sim_zones_pu_raster), -1, 1)
  )
  sim_zones_features[[1]][[1]] <- terra::setValues(
    sim_zones_features[[1]][[1]],
    c(terra::values(sim_zones_features[[1]][[1]])) *
      runif(terra::ncell(sim_zones_features[[1]]), -1, 1)
  )
  # create problem
  w <- capture_warnings(
    x <- problem(sim_zones_pu_raster, sim_zones_features),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "features")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    sapply(seq_len(terra::nlyr(sim_zones_pu_raster)), function(i) {
      terra::global(
        terra::mask(
          terra::clamp(sim_zones_features[[i]], lower = 0, values = TRUE),
          sim_zones_pu_raster[[i]]
        ),
        "sum", na.rm = TRUE
      )[[1]]
    }),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    zone_names(sim_zones_features)
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    feature_names(sim_zones_features)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = sf, features = SpatRaster", {
  # import data
  sim_pu_polygons <- get_sim_pu_polygons()
  sim_features <- get_sim_features()
  # update data
  sim_pu_polygons$cost[1:5] <- NA
  sim_pu_polygons$cost <-
    sim_pu_polygons$cost * runif(nrow(sim_pu_polygons), -1, 1)
  sim_features[[1]] <- terra::setValues(
    sim_features[[1]], runif(terra::ncell(sim_features[[1]]), -1, 1)
  )
  # create problem
  w <- capture_warnings(
    x <- problem(sim_pu_polygons, sim_features, "cost"),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "features")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    matrix(
      Matrix::rowSums({
        v <- x$data$rij_matrix[[1]]
        v@x <- terra::clamp(v@x, lower = 0, values = TRUE)
        v
      }),
      ncol = 1
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    "cost"
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    names(sim_features)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = sf, features = ZonesSpatRaster", {
  # import data
  sim_zones_pu_polygons <- get_sim_zones_pu_polygons()
  sim_zones_features <- get_sim_zones_features()
  # update data
  sim_zones_pu_polygons[5, paste0("cost_", 1:3)] <- NA
  sim_zones_pu_polygons[4, "cost_1"] <- NA
  sim_zones_pu_polygons$cost_1 <-
    sim_zones_pu_polygons$cost_1 * runif(nrow(sim_zones_pu_polygons), -1, 1)
  sim_zones_features[[1]][[1]] <- terra::setValues(
    sim_zones_features[[1]][[1]],
    runif(terra::ncell(sim_zones_features[[1]][[1]]), -1, 1)
  )
  # create problem
  w <- capture_warnings(
    x <- problem(
      sim_zones_pu_polygons, sim_zones_features, paste0("cost_", 1:3)
    ),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "features")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    sapply(seq_along(x$data$rij_matrix), function(i) {
      pos1 <- x$planning_unit_indices()
      pos2 <- which(!is.na(sim_zones_pu_polygons[[paste0("cost_", i)]]))
      pos3 <- match(pos2, pos1)
      v <- x$data$rij_matrix[[i]][, pos3, drop = FALSE]
      v@x <- terra::clamp(v@x, lower = 0, values = TRUE)
      Matrix::rowSums(v)
    }),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    zone_names(sim_zones_features)
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    feature_names(sim_zones_features)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = sf, features = character", {
  # import data
  sim_pu_polygons <- get_sim_pu_polygons()
  # update data
  sim_pu_polygons$cost[2] <- NA
  sim_pu_polygons$cost <-
    sim_pu_polygons$cost * runif(nrow(sim_pu_polygons), -1, 1)
  sim_pu_polygons$spp1 <- runif(nrow(sim_pu_polygons), -1, 1)
  sim_pu_polygons$spp2 <- c(NA, rpois(nrow(sim_pu_polygons) - 1, 5) - 1)
  # create problem
  w <- capture_warnings(
    x <- problem(sim_pu_polygons, c("spp1", "spp2"), "cost"),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "features")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    Matrix::rowSums({
      v <- x$data$rij_matrix[[1]]
      v@x <- terra::clamp(v@x, lower = 0, values = TRUE)
      v
    }),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    "cost"
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    c("spp1", "spp2")
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = sf, features = ZonesCharacter", {
  # import data
  sim_zones_pu_polygons <- get_sim_zones_pu_polygons()
  # update data
  sim_zones_pu_polygons <- sim_zones_pu_polygons[1:5, ]
  sim_zones_pu_polygons$cost_1[1] <- -1
  sim_zones_pu_polygons$cost_1[2] <- NA
  sim_zones_pu_polygons$cost_1[3] <- NA
  sim_zones_pu_polygons$cost_2[3] <- NA
  sim_zones_pu_polygons$spp1_1 <- c(1, 2, 3, 5, 1)
  sim_zones_pu_polygons$spp2_1 <- c(NA, 2, 3, 9, 7)
  sim_zones_pu_polygons$spp1_2 <- c(-0.5, 4, 5, 2, 4)
  sim_zones_pu_polygons$spp2_2 <- c(0.5, 4, 5, 5, 1)
  # create problem
  w <- capture_warnings(
    x <- problem(
      sim_zones_pu_polygons,
      zones(
        c("spp1_1", "spp2_1"), c("spp1_2", "spp2_2"),
        zone_names = c("z1", "z2"),
        feature_names = c("spp1", "spp2")
      ),
      c("cost_1", "cost_2")
    ),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "features")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    matrix(
      c(
        sum(
          terra::clamp(
            sim_zones_pu_polygons$spp1_1[!is.na(sim_zones_pu_polygons$cost_1)],
            lower = 0,
            values = TRUE
          ),
          na.rm = TRUE
        ),
        sum(
          terra::clamp(
            sim_zones_pu_polygons$spp2_1[!is.na(sim_zones_pu_polygons$cost_1)],
            lower = 0,
            values = TRUE
          ),
          na.rm = TRUE
        ),
        sum(
          terra::clamp(
            sim_zones_pu_polygons$spp1_2[!is.na(sim_zones_pu_polygons$cost_2)],
            lower = 0,
            values = TRUE
          ),
          na.rm = TRUE
        ),
        sum(
          terra::clamp(
            sim_zones_pu_polygons$spp2_2[!is.na(sim_zones_pu_polygons$cost_2)],
            lower = 0,
            values = TRUE
          ),
          na.rm = TRUE
        )
      ),
      ncol = 2,
      dimnames = list(x$feature_names(), x$zone_names())
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    c("z1", "z2")
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    c("spp1", "spp2")
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = data.frame, features = character", {
  # import data
  pu <- data.frame(
    id = seq_len(10),
    cost = c(runif(1), NA, runif(8, -1, 1)),
    spp1 = runif(10, -1, 1), spp2 = c(rpois(9, 4), NA)
  )
  # create problem
  w <- capture_warnings(
    x <- problem(pu, c("spp1", "spp2"), "cost"),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "features")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    matrix(
      c(
        sum(terra::clamp(pu$spp1[-2], lower = 0, values = TRUE), na.rm = TRUE),
        sum(terra::clamp(pu$spp2[-2], lower = 0, values = TRUE), na.rm = TRUE)
      ),
      ncol = 1
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    c("spp1", "spp2")
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    c("cost")
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = data.frame, features = ZonesCharacter", {
  # create data
  pu <- data.frame(
    id = seq_len(10),
    cost_1 = c(NA, NA, c(-8, runif(7))), cost_2 = c(0.3, NA, runif(8)),
    spp1_1 = runif(10, -1, 1), spp2_1 = c(rpois(9, 4), NA),
    spp1_2 = runif(10, -1, 1), spp2_2 = runif(10, -1, 1)
  )
  # create problem
  w <- capture_warnings(
    x <- problem(
      pu,
      zones(c("spp1_1", "spp2_1"), c("spp1_2", "spp2_2")),
      c("cost_1", "cost_2")
    ),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "features")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    matrix(
      c(
        sum(
          terra::clamp(pu$spp1_1[!is.na(pu$cost_1)], lower = 0, values = TRUE),
          na.rm = TRUE
        ),
        sum(
          terra::clamp(pu$spp2_1[!is.na(pu$cost_1)], lower = 0, values = TRUE),
          na.rm = TRUE
        ),
        sum(
          terra::clamp(pu$spp1_2[!is.na(pu$cost_2)], lower = 0, values = TRUE),
          na.rm = TRUE
        ),
        sum(
          terra::clamp(pu$spp2_2[!is.na(pu$cost_2)], lower = 0, values = TRUE),
          na.rm = TRUE
        )
      ),
      ncol = 2,
      dimnames = list(x$feature_names(), x$zone_names())
    )
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    c("1", "2")
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    c("1", "2")
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = data.frame, features = data.frame (single zone)", {
  # create data
  pu <- data.frame(id = seq_len(10), cost = c(0.1, NA, runif(8, -1, 1)))
  species <- data.frame(id = seq_len(5), name = letters[1:5], targets = 0.5)
  rij <- expand.grid(pu = seq_len(9), species = seq_len(5))
  rij$amount <- runif(nrow(rij), -1, 1)
  # create problem
  w <- capture_warnings(
    x <- problem(pu, species, rij, "cost"),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "rij")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  rij2 <- rij[rij$pu != 2, ]
  expect_equal(
    x$feature_positive_zone_abundances(),
    matrix(
      Matrix::rowSums(
        Matrix::sparseMatrix(
          i = rij2[[2]],
          j = rij2[[1]],
          x = terra::clamp(rij2[[3]], lower = 0, values = TRUE)
        )
      ),
      dimnames = list(x$feature_names(), x$zone_names())
    )
  )
  expect_equal(rownames(x$feature_positive_zone_abundances()), letters[1:5])
  expect_equal(colnames(x$feature_positive_zone_abundances()), "cost")
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = data.frame, features = data.frame (multiple zones)", {
  # import data
  pu <- data.frame(
    id = seq_len(10),
    cost_1 = c(0.1, NA, runif(8, -1, 1)),
    cost_2 = c(NA, NA, runif(8, -1, 1))
  )
  species <- data.frame(id = seq_len(5), name = letters[1:5], targets = 0.5)
  rij <- expand.grid(pu = seq_len(9), species = seq_len(5), zone = 1:2)
  rij$amount <- runif(nrow(rij), -1, 1)
  z <- data.frame(id = 1:2, name = c("z1", "z2"))
  # create problem
  w <- capture_warnings(
    x <- problem(pu, species, rij, c("cost_1", "cost_2"), z),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "rij")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  rij2 <- rij
  rij2 <- rij2[!(rij2$pu %in% pu$id[is.na(pu$cost_1)] & rij2$zone == 1), ]
  rij2 <- rij2[!(rij2$pu %in% pu$id[is.na(pu$cost_2)] & rij2$zone == 2), ]
  expect_equal(
    x$feature_positive_zone_abundances(),
    matrix(
      aggregate(
        terra::clamp(rij2[[4]], lower = 0, values = TRUE),
        by = list(rij2[[2]], rij2[[3]]),
        sum
      )[[3]],
      ncol = 2
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    letters[1:5]
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    c("z1", "z2")
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = numeric, features = data.frame", {
  # import data
  pu <- data.frame(
    id = seq_len(10),
    cost = c(0.2, NA, runif(8, -1, 1)),
    spp1 = runif(10, -1, 1), spp2 = c(rpois(9, 4), NA)
  )
  # create problem
  w <- capture_warnings(
    x <- problem(
      pu$cost,
      data.frame(id = seq_len(2), name = c("spp1", "spp2")),
      as.matrix(t(pu[, 3:4]))
    )
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "rij_matrix")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    matrix(
      c(
        sum(terra::clamp(pu$spp1[-2], lower = 0, values = TRUE), na.rm = TRUE),
        sum(terra::clamp(pu$spp2[-2], lower = 0, values = TRUE), na.rm = TRUE)
      ),
      ncol = 1
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    c("spp1", "spp2")
  )
  expect_equal(
    colnames(x$feature_positive_zone_abundances()),
    c("1")
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = matrix, features = data.frame", {
  # import data
  pu <- data.frame(
    id = seq_len(10),
    cost_1 = c(NA, NA, runif(8, -1, 1)), cost_2 = c(0.3, NA, runif(8, -1, 1)),
    spp1_1 = runif(10, -1, 1), spp2_1 = c(rpois(9, 4), NA),
    spp1_2 = runif(10, -1, 1), spp2_2 = runif(10, -1, 1)
  )
  # create problem
  w <- capture_warnings(
    x <- problem(
      as.matrix(pu[, 2:3]),
      data.frame(id = seq_len(2), name = c("spp1", "spp2")),
      list(as.matrix(t(pu[, 4:5])), as.matrix(t(pu[, 6:7])))
    ),
    ignore_deprecation = TRUE
  )
  # check warnings
  expect_length(w, 2)
  expect_match(w[[1]], "x")
  expect_match(w[[1]], "negative")
  expect_match(w[[2]], "rij_matrix")
  expect_match(w[[2]], "negative")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(x)
  # test for has_negative_feature_data method
  expect_true(x$has_negative_feature_data())
  # test for feature_positive_abundances method
  expect_equal(
    x$feature_positive_zone_abundances(),
    matrix(
      c(
        sum(
          terra::clamp(pu$spp1_1[!is.na(pu$cost_1)], lower = 0, values = TRUE),
          na.rm = TRUE
        ),
        sum(
          terra::clamp(pu$spp2_1[!is.na(pu$cost_1)], lower = 0, values = TRUE),
          na.rm = TRUE
        ),
        sum(
          terra::clamp(pu$spp1_2[!is.na(pu$cost_2)], lower = 0, values = TRUE),
          na.rm = TRUE
        ),
        sum(
          terra::clamp(pu$spp2_2[!is.na(pu$cost_2)], lower = 0, values = TRUE),
          na.rm = TRUE
        )
      ),
      ncol = 2,
      dimnames = list(x$feature_names(), x$zone_names())
    )
  )
  expect_equal(
    rownames(x$feature_positive_zone_abundances()),
    c("spp1", "spp2")
  )
  expect_equal(colnames(x$feature_positive_zone_abundances()), c("1", "2"))
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})
