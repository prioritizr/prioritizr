test_that("x = SpatRaster, features = ZonesSpatRaster", {
  # import data
  sim_zones_pu_raster <- get_sim_zones_pu_raster()
  sim_zones_features <- get_sim_zones_features()
  sim_units_mask <- max(!is.na(sim_zones_pu_raster))
  # define spatial properties
  terra::crs(sim_zones_pu_raster) <- terra::crs("epsg:3857")
  sim_zones_features <- set_zones_crs(
    sim_zones_features, terra::crs("epsg:3857")
  )
  terra::crs(sim_units_mask) <- terra::crs(sim_zones_pu_raster)
  unit_factor <- prod(terra::res(sim_zones_features[[1]])) / (1000 * 1000)
  # create problem
  x <- problem(sim_zones_pu_raster, sim_zones_features)
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(summary(x))
  suppressMessages(x)
  # test for logical fields
  expect_true(x$is_ids_equivalent_to_indices())
  # tests for character fields
  expect_equal(x$planning_unit_class(), "SpatRaster")
  expect_equal(x$feature_names(), feature_names(sim_zones_features))
  expect_equal(x$zone_names(), zone_names(sim_zones_features))
  # tests for integer fields
  expect_equal(x$number_of_features(), number_of_features(sim_zones_features))
  expect_equal(x$number_of_zones(), number_of_zones(sim_zones_features))
  expect_equal(
    x$number_of_planning_units(),
    terra::global(max(!is.na(sim_zones_pu_raster)), "sum", na.rm = TRUE)[[1]]
  )
  expect_equal(
    x$planning_unit_indices(),
    terra::cells(min(is.na(sim_zones_pu_raster)), 0)[[1]]
  )
  expect_equal(x$number_of_total_units(), terra::ncell(sim_zones_pu_raster))
  expect_error(x$total_unit_ids())
  # tests for planning_unit_costs method
  expect_equal(
    x$planning_unit_costs(),
    sim_zones_pu_raster[min(is.na(sim_zones_pu_raster)) == 0],
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$planning_unit_costs()),
    zone_names(sim_zones_features)
  )
  # tests for feature_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    sapply(seq_len(terra::nlyr(sim_zones_pu_raster)), function(i) {
      terra::global(
        terra::mask(sim_zones_features[[i]], sim_zones_pu_raster[[i]]),
        "sum", na.rm = TRUE
      )[[1]]
    }),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$feature_zone_abundances()),
    zone_names(sim_zones_features)
  )
  expect_equal(
    rownames(x$feature_zone_abundances()),
    feature_names(sim_zones_features)
  )
  # tests for feature_positive_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    x$feature_positive_zone_abundances()
  )
  # tests for feature_overall_abundances method
  expect_equal(
    x$feature_overall_abundances(),
    sapply(seq_len(terra::nlyr(sim_zones_features[[1]])), function(i) {
      terra::global(
        max(
          terra::rast(
            lapply(seq_len(length(sim_zones_features)), function(j) {
              terra::mask(
                sim_zones_features[[j]][[i]],
                sim_zones_pu_raster[[j]]
              )
            })
          )
        ),
        "sum",
        na.rm = TRUE
      )[[1]]
    }),
    ignore_attr = TRUE
  )
  expect_equal(
    names(x$feature_overall_abundances()),
    feature_names(sim_zones_features)
  )
  # tests for feature_overall_abundances_km2 method
  expect_equal(
    x$feature_overall_abundances_km2(),
    x$feature_overall_abundances() * unit_factor
  )
  # tests for rij_matrix field
  expect_equal(
    x$data$rij_matrix,
    lapply(
      seq_len(terra::nlyr(sim_zones_pu_raster)), function(i) {
        l <- sim_zones_pu_raster[[i]]
        l <- terra::mask(l, sim_units_mask, maskvalues = 0)
        l[which(is.na(terra::values(l)[x$planning_unit_indices()]))] <- 0
        m <- rij_matrix(l, sim_zones_features[[i]])
        rownames(m) <- x$feature_names()
        m
      }
    ),
    ignore_attr = TRUE
  )
  expect_equal(names(x$data$rij_matrix), zone_names(sim_zones_features))
  expect_equal(
    sapply(x$data$rij_matrix, rownames),
    matrix(
      feature_names(sim_zones_features),
      ncol = number_of_zones(sim_zones_features),
      nrow = number_of_features(sim_zones_features)
    ),
    ignore_attr = TRUE
  )
  expect_false(x$has_negative_feature_data())
  # test for converting total unit ids to indices
  expect_equal(
    x$convert_total_unit_ids_to_indices(c(seq_len(3), 1e5, 4)),
    c(seq_len(3), 1e5, 4)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = sf, features = ZonesSpatRaster", {
  # import data
  sim_zones_pu_polygons <- get_sim_zones_pu_polygons()
  sim_zones_features <- get_sim_zones_features()
  # define spatial properties
  suppressWarnings(
    sf::st_crs(sim_zones_pu_polygons) <- sf::st_crs("epsg:3857")
  )
  sim_zones_features <- set_zones_crs(
    sim_zones_features, terra::crs("epsg:3857")
  )
  unit_factor <- prod(terra::res(sim_zones_features[[1]])) / (1000 * 1000)
  # update data
  sim_zones_pu_polygons[5, paste0("cost_", 1:3)] <- NA
  # create problem
  x <- problem(sim_zones_pu_polygons, sim_zones_features, paste0("cost_", 1:3))
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(summary(x))
  suppressMessages(x)
  # test for logical fields
  expect_true(x$is_ids_equivalent_to_indices())
  # tests for character fields
  expect_equal(x$planning_unit_class(), "sf")
  expect_equal(x$feature_names(), feature_names(sim_zones_features))
  expect_equal(x$zone_names(), zone_names(sim_zones_features))
  # tests for integer fields
  expect_equal(x$number_of_features(), terra::nlyr(sim_zones_features[[1]]))
  expect_equal(x$number_of_planning_units(), nrow(sim_zones_pu_polygons) - 1)
  expect_equal(
    x$planning_unit_indices(),
    c(seq_len(4), seq(6, nrow(sim_zones_pu_polygons)))
  )
  expect_equal(x$number_of_total_units(), nrow(sim_zones_pu_polygons))
  expect_error(x$total_unit_ids())
  # tests for planning_unit_costs method
  expect_equal(
    x$planning_unit_costs(),
    as.matrix(
      sf::st_drop_geometry(sim_zones_pu_polygons)[-5, paste0("cost_", 1:3)]
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$planning_unit_costs()),
    zone_names(sim_zones_features)
  )
  # tests for feature_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    sapply(seq_along(x$data$rij_matrix), function(i) {
      pos1 <- x$planning_unit_indices()
      pos2 <- which(!is.na(sim_zones_pu_polygons[[paste0("cost_", i)]]))
      pos3 <- match(pos2, pos1)
      Matrix::rowSums(x$data$rij_matrix[[i]][, pos3, drop = FALSE])
    }),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$feature_zone_abundances()),
    zone_names(sim_zones_features)
  )
  expect_equal(
    rownames(x$feature_zone_abundances()),
    feature_names(sim_zones_features)
  )
  # tests for feature_positive_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    x$feature_positive_zone_abundances()
  )
  # tests for feature_overall_abundances method
  expect_equal(
    x$feature_overall_abundances(),
    sapply(
      seq_len(terra::nlyr(sim_zones_features[[1]])),
      function(i) {
        r <- terra::rast(
          lapply(
            seq_along(sim_zones_features),
            function(j) sim_zones_features[[j]][[i]]
          )
        )
        v <- terra::extract(
          r, terra::vect(sim_zones_pu_polygons[-5, ]),
          "sum", na.rm = TRUE, ID = FALSE
        )
        v[is.na(x$planning_unit_costs())] <- 0
        sum(apply(v, 1, max))
      }
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    names(x$feature_overall_abundances()),
    feature_names(sim_zones_features)
  )
  # tests for feature_overall_abundances_km2 method
  expect_equal(
    x$feature_overall_abundances_km2(),
    x$feature_overall_abundances() * unit_factor
  )
  # tests for rij_matrix field
  expect_equal(
    x$data$rij_matrix,
    lapply(sim_zones_features, function(l) {
      m <- rij_matrix(x = sim_zones_pu_polygons[-5, ], y = l)
      rownames(m) <- x$feature_names()
      m
    }),
    ignore_attr = TRUE
  )
  expect_equal(names(x$data$rij_matrix), zone_names(sim_zones_features))
  expect_equal(
    sapply(x$data$rij_matrix, rownames),
    matrix(
      feature_names(sim_zones_features),
      ncol = number_of_zones(sim_zones_features),
      nrow = number_of_features(sim_zones_features)
    ),
    ignore_attr = TRUE
  )
  expect_false(x$has_negative_feature_data())
  # test for converting total unit ids to indices
  expect_equal(
    x$convert_total_unit_ids_to_indices(c(seq_len(3), 1e5, 4)),
    c(seq_len(3), 1e5, 4)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = sf, features = ZonesCharacter", {
  # create data
  sim_zones_pu_polygons <- get_sim_zones_pu_polygons()
  # update data
  sim_zones_pu_polygons$cost_1[2] <- NA
  sim_zones_pu_polygons[3, c("cost_1", "cost_2")] <- NA
  sim_zones_pu_polygons$spp1_1 <- runif(nrow(sim_zones_pu_polygons))
  sim_zones_pu_polygons$spp2_1 <-
    c(NA, rpois(nrow(sim_zones_pu_polygons) - 1, 5))
  sim_zones_pu_polygons$spp1_2 <- runif(nrow(sim_zones_pu_polygons))
  sim_zones_pu_polygons$spp2_2 <- runif(nrow(sim_zones_pu_polygons))
  sim_zones_pu_polygons <- sim_zones_pu_polygons[1:5, ]
  # define spatial properties
  suppressWarnings(
    sf::st_crs(sim_zones_pu_polygons) <- sf::st_crs(3875)
  )
  unit_factor <- as_km2(1, "ha")
  # create problem
  x <- problem(
    sim_zones_pu_polygons,
    zones(
      c("spp1_1", "spp2_1"), c("spp1_2", "spp2_2"),
      zone_names = c("z1", "z2"),
      feature_names = c("spp1", "spp2")),
    c("cost_1", "cost_2"),
    "ha"
  )
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(summary(x))
  suppressMessages(x)
  # test for logical fields
  expect_true(x$is_ids_equivalent_to_indices())
  # tests for character fields
  expect_equal(x$planning_unit_class(), "sf")
  expect_equal(x$feature_names(), c("spp1", "spp2"))
  expect_equal(x$zone_names(), c("z1", "z2"))
  # tests for integer fields
  expect_equal(x$number_of_features(), 2)
  expect_equal(x$number_of_zones(), 2)
  expect_equal(x$number_of_planning_units(), nrow(sim_zones_pu_polygons) - 1)
  expect_equal(
    x$planning_unit_indices(),
    c(c(1, 2), seq(4, nrow(sim_zones_pu_polygons)))
  )
  expect_equal(x$number_of_total_units(), nrow(sim_zones_pu_polygons))
  expect_error(x$total_unit_ids())
  # tests for planning_unit_costs method
  expect_equal(
    x$planning_unit_costs(),
    as.matrix(
      sf::st_drop_geometry(sim_zones_pu_polygons)[-3, c("cost_1", "cost_2")]
    ),
    ignore_attr = TRUE
  )
  expect_equal(colnames(x$planning_unit_costs()), c("z1", "z2"))
  # tests for feature_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    matrix(
      c(
        sum(
          sim_zones_pu_polygons$spp1_1[!is.na(sim_zones_pu_polygons$cost_1)],
          na.rm = TRUE
        ),
        sum(
          sim_zones_pu_polygons$spp2_1[!is.na(sim_zones_pu_polygons$cost_1)],
          na.rm = TRUE
        ),
        sum(
          sim_zones_pu_polygons$spp1_2[!is.na(sim_zones_pu_polygons$cost_2)],
          na.rm = TRUE
        ),
        sum(
          sim_zones_pu_polygons$spp2_2[!is.na(sim_zones_pu_polygons$cost_2)],
          na.rm = TRUE
        )
      ),
      ncol = 2,
      dimnames = list(x$feature_names(), x$zone_names())
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    colnames(x$feature_zone_abundances()),
    c("z1", "z2")
  )
  expect_equal(
    rownames(x$feature_zone_abundances()),
    c("spp1", "spp2")
  )
  # tests for feature_positive_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    x$feature_positive_zone_abundances()
  )
  # tests for feature_overall_abundances method
  expect_equal(
    x$feature_overall_abundances(),
    sapply(c("spp1", "spp2"), function(x) {
      v <- sapply(c("_1", "_2", "_3"), function(y) {
        v <- sim_zones_pu_polygons[[paste0(x, y)]]
        v[is.na(sim_zones_pu_polygons[[paste0("cost", y)]])] <- 0
        v
      })
      sum(apply(v, 1, max, na.rm = TRUE), na.rm = TRUE)
    })
  )
  expect_equal(
    names(x$feature_overall_abundances()),
    c("spp1", "spp2")
  )
  # tests for feature_overall_abundances_km2 method
  expect_equal(
    x$feature_overall_abundances_km2(),
    x$feature_overall_abundances() * unit_factor
  )
  # tests for rij_matrix field
  r1 <- Matrix::sparseMatrix(
    i = c(
      rep(1, nrow(sim_zones_pu_polygons) - 1),
      rep(2, nrow(sim_zones_pu_polygons) - 2)
    ),
    j = c(
      seq_len(nrow(sim_zones_pu_polygons) - 1),
      seq_len(nrow(sim_zones_pu_polygons) - 1)[-1]
    ),
    x = c(
      sim_zones_pu_polygons$spp1_1[-3],
      sim_zones_pu_polygons$spp2_1[c(-1, -3)]
    ),
    dims = c(2, nrow(sim_zones_pu_polygons) - 1)
  )
  r2 <- Matrix::sparseMatrix(
    i = c(
      rep(1, nrow(sim_zones_pu_polygons) - 1),
      rep(2, nrow(sim_zones_pu_polygons) - 1)),
    j = c(
      seq_len(nrow(sim_zones_pu_polygons) - 1),
      seq_len(nrow(sim_zones_pu_polygons) - 1)
    ),
    x = c(
      sim_zones_pu_polygons$spp1_2[-3],
      sim_zones_pu_polygons$spp2_2[-3]
    ),
    dims = c(2, nrow(sim_zones_pu_polygons) - 1)
  )
  rij <- list(r1, r2)
  expect_equal(names(x$data$rij_matrix), c("z1", "z2"))
  expect_true(all(x$data$rij_matrix[[1]] == rij[[1]]))
  expect_true(all(x$data$rij_matrix[[2]] == rij[[2]]))
  expect_false(x$has_negative_feature_data())
  # test for converting total unit ids to indices
  expect_equal(
    x$convert_total_unit_ids_to_indices(c(seq_len(3), 1e5, 4)),
    c(seq_len(3), 1e5, 4)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = data.frame, features = ZonesCharacter", {
  # create data
  pu <- data.frame(
    id = seq_len(10),
    cost_1 = c(NA, NA, runif(8)), cost_2 = c(0.3, NA, runif(8)),
    spp1_1 = runif(10), spp2_1 = c(rpois(9, 4), NA),
    spp1_2 = runif(10), spp2_2 = runif(10)
  )
  unit_factor <- as_km2(1, "ha")
  # create problem
  x <- problem(
    pu, zones(c("spp1_1", "spp2_1"), c("spp1_2", "spp2_2")),
    c("cost_1", "cost_2"), "ha"
  )
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(summary(x))
  suppressMessages(x)
  # test for logical fields
  expect_false(x$is_ids_equivalent_to_indices())
  # tests for character fields
  expect_equal(x$planning_unit_class(), "data.frame")
  expect_equal(x$feature_names(), c("1", "2"))
  expect_equal(x$zone_names(), c("1", "2"))
  # tests for integer fields
  expect_equal(x$number_of_features(), 2)
  expect_equal(x$number_of_zones(), 2)
  expect_equal(x$number_of_planning_units(), 9)
  expect_equal(x$planning_unit_indices(), c(1, seq(3, nrow(pu))))
  expect_equal(x$number_of_total_units(), 10)
  expect_equal(x$total_unit_ids(), pu$id)
  # tests for planning_unit_costs method
  expect_equal(
    x$planning_unit_costs(),
    `colnames<-`(as.matrix(pu[-2, 2:3]), x$zone_names())
  )
  expect_equal(colnames(x$planning_unit_costs()), c("1", "2"))
  # tests for feature_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    matrix(
      c(
        sum(pu$spp1_1[!is.na(pu$cost_1)], na.rm = TRUE),
        sum(pu$spp2_1[!is.na(pu$cost_1)], na.rm = TRUE),
        sum(pu$spp1_2[!is.na(pu$cost_2)], na.rm = TRUE),
        sum(pu$spp2_2[!is.na(pu$cost_2)], na.rm = TRUE)
      ),
      ncol = 2,
      dimnames = list(x$feature_names(), x$zone_names())
    )
  )
  expect_equal(
    rownames(x$feature_zone_abundances()),
    c("1", "2")
  )
  expect_equal(
    colnames(x$feature_zone_abundances()),
    c("1", "2")
  )
  # tests for feature_positive_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    x$feature_positive_zone_abundances()
  )
  # tests for feature_overall_abundances method
  expect_equal(
    x$feature_overall_abundances(),
    sapply(c("spp1", "spp2"), function(x) {
      v <- sapply(c("_1", "_2"), function(y) {
        v <- pu[[paste0(x, y)]]
        v[is.na(pu[[paste0("cost", y)]])] <- 0
        v
      })
      sum(apply(v, 1, max, na.rm = TRUE), na.rm = TRUE)
    }),
    ignore_attr = TRUE
  )
  expect_equal(
    names(x$feature_overall_abundances()),
    c("1", "2")
  )
  # tests for feature_overall_abundances_km2 method
  expect_equal(
    x$feature_overall_abundances_km2(),
    x$feature_overall_abundances() * unit_factor
  )
  # tests for rij_matrix field
  expect_equal(names(x$data$rij_matrix), c("1", "2"))
  expect_true(
    all(
      x$data$rij_matrix[[1]] ==
        Matrix::sparseMatrix(
          i = c(rep(1, 9), rep(2, 8)),
          j = c(1:9, 1:8),
          x = c(pu$spp1_1[-2], pu$spp2_1[c(-2, -10)]),
          dims = c(2, 9)
        )
    )
  )
  expect_true(
    all(
      x$data$rij_matrix[[2]] ==
        Matrix::sparseMatrix(
          i = c(rep(1, 9), rep(2, 9)),
          j = c(1:9, 1:9),
          x = c(pu$spp1_2[-2], pu$spp2_2[-2]),
          dims = c(2, 9)
        )
    )
  )
  expect_equal(names(x$data$rij_matrix), c("1", "2"))
  expect_equal(rownames(x$data$rij_matrix[[1]]), c("1", "2"))
  expect_equal(rownames(x$data$rij_matrix[[2]]), c("1", "2"))
  expect_false(x$has_negative_feature_data())
  # test for converting total unit ids to indices
  expect_equal(
    x$convert_total_unit_ids_to_indices(c(seq_len(3), 1e5, 4)),
    c(seq_len(3), NA, 4)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = data.frame, features = data.frame (multiple zones)", {
  # create data
  pu <- data.frame(
    id = seq_len(10),
    cost_1 = c(0.1, NA, runif(8)), cost_2 = c(NA, NA, runif(8))
  )
  species <- data.frame(id = seq_len(5), name = letters[1:5], targets = 0.5)
  rij <- expand.grid(pu = seq_len(9), species = seq_len(5), zone = 1:2)
  rij$amount <- runif(nrow(rij))
  z <- data.frame(id = 1:2, name = c("z1", "z2"))
  unit_factor <- as_km2(1, "ha")
  # create problem
  x <- problem(pu, species, rij, c("cost_1", "cost_2"), z, "ha")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(summary(x))
  suppressMessages(x)
  # tests for character fields
  expect_equal(x$planning_unit_class(), "data.frame")
  expect_equal(x$feature_names(), letters[1:5])
  expect_equal(x$zone_names(), c("z1", "z2"))
  # tests for integer fields
  expect_equal(x$number_of_features(), 5)
  expect_equal(x$number_of_zones(), 2)
  expect_equal(x$number_of_planning_units(), 9)
  expect_equal(x$planning_unit_indices(), c(1, seq(3, nrow(pu))))
  expect_equal(x$number_of_total_units(), 10)
  expect_equal(x$total_unit_ids(), pu$id)
  # tests for planning_unit_costs method
  expect_equal(
    x$planning_unit_costs(),
    `colnames<-`(as.matrix(pu[-2, 2:3]), x$zone_names())
  )
  expect_equal(colnames(x$planning_unit_costs()), c("z1", "z2"))
  # tests for feature_zone_abundances method
  rij2 <- rij
  rij2 <- rij2[!(rij2$pu %in% pu$id[is.na(pu$cost_1)] & rij2$zone == 1), ]
  rij2 <- rij2[!(rij2$pu %in% pu$id[is.na(pu$cost_2)] & rij2$zone == 2), ]
  expect_equal(
    x$feature_zone_abundances(),
    matrix(
      aggregate(rij2[[4]], by = list(rij2[[2]], rij2[[3]]), sum)[[3]],
      ncol = 2
    ),
    ignore_attr = TRUE
  )
  expect_equal(
    rownames(x$feature_zone_abundances()),
    letters[1:5]
  )
  expect_equal(
    colnames(x$feature_zone_abundances()),
    c("z1", "z2")
  )
  # tests for feature_positive_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    x$feature_positive_zone_abundances()
  )
  # tests for feature_overall_abundances method
  expect_equal(
    x$feature_overall_abundances(),
    sapply(species$id, function(i) {
      v <- sapply(c(1, 2), function(z) {
        r <- rij[rij$species == i & rij$zone == z, , drop = FALSE]
        v <- numeric(nrow(pu))
        v[r$pu] <- r$amount
        v[is.na(pu[[paste0("cost_", z)]])] <- 0
        v
      })
      sum(apply(v, 1, max, na.rm = TRUE), na.rm = TRUE)
    }),
    ignore_attr = TRUE
  )
  expect_equal(
    names(x$feature_overall_abundances()),
    letters[1:5]
  )
  # tests for feature_overall_abundances_km2 method
  expect_equal(
    x$feature_overall_abundances_km2(),
    x$feature_overall_abundances() * unit_factor
  )
  # tests for rij_matrix field
  rij2 <- rij[rij$pu != 2, ]
  rij2$pu <- match(rij2$pu, sort(unique(rij2$pu)))
  expect_equal(names(x$data$rij_matrix), c("z1", "z2"))
  expect_equal(
    x$data$rij_matrix[[1]],
    Matrix::sparseMatrix(
      i = rij2[[2]][rij2[[3]] == 1],
      j = rij2[[1]][rij2[[3]] == 1],
      x = rij2[[4]][rij2[[3]] == 1],
      dims = c(5, 9),
      dimnames = list(x$feature_names(), NULL)

    )
  )
  expect_equal(
    x$data$rij_matrix[[2]],
    Matrix::sparseMatrix(
      i = rij2[[2]][rij2[[3]] == 2],
      j = rij2[[1]][rij2[[3]] == 2],
      x = rij2[[4]][rij2[[3]] == 2],
      dims = c(5, 9),
      dimnames = list(x$feature_names(), NULL)
    )
  )
  expect_equal(rownames(x$data$rij_matrix[[1]]), letters[1:5])
  expect_equal(rownames(x$data$rij_matrix[[2]]), letters[1:5])
  expect_false(x$has_negative_feature_data())
  # test for converting total unit ids to indices
  expect_equal(
    x$convert_total_unit_ids_to_indices(c(seq_len(3), 1e5, 4)),
    c(seq_len(3), NA, 4)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = matrix, features = data.frame, rij_matrix = matrix", {
  # create data
  pu <- data.frame(
    id = seq_len(10),
    cost_1 = c(NA, NA, runif(8)), cost_2 = c(0.3, NA, runif(8)),
    spp1_1 = runif(10), spp2_1 = c(rpois(9, 4), NA),
    spp1_2 = runif(10), spp2_2 = runif(10)
  )
  # create problem
  x <- problem(
    as.matrix(pu[, 2:3]),
    data.frame(id = seq_len(2), name = c("spp1", "spp2")),
    list(as.matrix(t(pu[, 4:5])), as.matrix(t(pu[, 6:7]))),
    "ha"
  )
  unit_factor <- as_km2(1, "ha")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(summary(x))
  suppressMessages(x)
  # test for logical fields
  expect_true(x$is_ids_equivalent_to_indices())
  # tests for character fields
  expect_equal(x$planning_unit_class(), "matrix")
  expect_equal(x$feature_names(), c("spp1", "spp2"))
  expect_equal(x$zone_names(), c("1", "2"))
  # tests for integer fields
  expect_equal(x$number_of_features(), 2)
  expect_equal(x$number_of_zones(), 2)
  expect_equal(x$number_of_planning_units(), 9)
  expect_equal(x$planning_unit_indices(), c(1, seq(3, nrow(pu))))
  expect_equal(x$number_of_total_units(), 10)
  expect_error(x$total_unit_ids())
  # tests for planning_unit_costs method
  expect_equal(
    x$planning_unit_costs(),
    {
      m <- as.matrix(pu[-2, 2:3])
      colnames(m) <- x$zone_names()
      rownames(m) <- NULL
      m
    }
  )
  expect_equal(colnames(x$planning_unit_costs()), c("1", "2"))
  # tests for feature_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    matrix(
      c(
        sum(pu$spp1_1[!is.na(pu$cost_1)], na.rm = TRUE),
        sum(pu$spp2_1[!is.na(pu$cost_1)], na.rm = TRUE),
        sum(pu$spp1_2[!is.na(pu$cost_2)], na.rm = TRUE),
        sum(pu$spp2_2[!is.na(pu$cost_2)], na.rm = TRUE)
      ),
      ncol = 2,
      dimnames = list(x$feature_names(), x$zone_names())
    )
  )
  expect_equal(
    rownames(x$feature_zone_abundances()),
    c("spp1", "spp2")
  )
  expect_equal(colnames(x$feature_zone_abundances()), c("1", "2"))
  # tests for feature_positive_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    x$feature_positive_zone_abundances()
  )
  # tests for feature_overall_abundances method
  expect_equal(
    x$feature_overall_abundances(),
    sapply(c("spp1", "spp2"), function(x) {
      v <- sapply(c("_1", "_2"), function(y) {
        v <- pu[[paste0(x, y)]]
        v[is.na(pu[[paste0("cost", y)]])] <- 0
        v
      })
      sum(apply(v, 1, max, na.rm = TRUE), na.rm = TRUE)
    }),
    ignore_attr = TRUE
  )
  expect_equal(
    names(x$feature_overall_abundances()),
    c("spp1", "spp2")
  )
  # tests for feature_overall_abundances_km2 method
  expect_equal(
    x$feature_overall_abundances_km2(),
    x$feature_overall_abundances() * unit_factor
  )
  # tests for rij_matrix field
  expect_equal(names(x$data$rij_matrix), c("1", "2"))
  expect_equal(
    x$data$rij_matrix[[1]],
    {
      m <- as(t(pu[-2, 4:5]), "sparseMatrix")
      colnames(m) <- NULL
      rownames(m) <- x$feature_names()
      m@x[is.na(m@x)] <- 0
      Matrix::drop0(m)
    }
  )
  expect_equal(
    x$data$rij_matrix[[2]],
    {
      m <- as(t(pu[-2, 6:7]), "sparseMatrix")
      colnames(m) <- NULL
      rownames(m) <- x$feature_names()
      m@x[is.na(m@x)] <- 0
      Matrix::drop0(m)
    }
  )
  expect_equal(rownames(x$data$rij_matrix[[1]]), c("spp1", "spp2"))
  expect_equal(rownames(x$data$rij_matrix[[2]]), c("spp1", "spp2"))
  expect_false(x$has_negative_feature_data())
  # test for converting total unit ids to indices
  expect_equal(
    x$convert_total_unit_ids_to_indices(c(seq_len(3), 1e5, 4)),
    c(seq_len(3), 1e5, 4)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})

test_that("x = matrix, features = data.frame, rij_matrix = dgCMatrix", {
  # create data
  pu <- data.frame(
    id = seq_len(10),
    cost_1 = c(NA, NA, runif(8)), cost_2 = c(0.3, NA, runif(8)),
    spp1_1 = runif(10), spp2_1 = c(rpois(9, 4), NA),
    spp1_2 = runif(10), spp2_2 = runif(10)
  )
  rij <- list(as.matrix(t(pu[, 4:5])), as.matrix(t(pu[, 6:7])))
  # create problem
  x1 <- problem(
    as.matrix(pu[, 2:3]),
    data.frame(id = seq_len(2), name = c("spp1", "spp2")),
    rij_matrix = rij,
    feature_units = "ha"
  )
  x2 <- problem(
    as.matrix(pu[, 2:3]),
    data.frame(id = seq_len(2), name = c("spp1", "spp2")),
    rij_matrix = lapply(rij, as_Matrix, "dgCMatrix"),
    feature_units = "ha"
  )
  # verify that object can be printed
  suppressMessages(print(x1))
  suppressMessages(x1)
  suppressMessages(print(x2))
  suppressMessages(x2)
  # tests
  expect_equal(x1$data, x2$data)
})

test_that("x = matrix, features = data.frame, rij_matrix = matrix", {
  # create data
  pu <- data.frame(
    id = seq_len(10),
    cost_1 = c(NA, NA, runif(8)), cost_2 = c(0.3, NA, runif(8)),
    spp1_1 = runif(10), spp2_1 = c(rpois(9, 4), NA),
    spp1_2 = runif(10), spp2_2 = runif(10)
  )
  # create problem
  x <- problem(
    as.matrix(pu[, 2:3]),
    data.frame(id = seq_len(2), name = c("spp1", "spp2")),
    list(as.matrix(t(pu[, 4:5])), as.matrix(t(pu[, 6:7]))),
    "ha"
  )
  unit_factor <- as_km2(1, "ha")
  # verify that object can be printed
  suppressMessages(print(x))
  suppressMessages(summary(x))
  suppressMessages(x)
  # test for logical fields
  expect_true(x$is_ids_equivalent_to_indices())
  # tests for character fields
  expect_equal(x$planning_unit_class(), "matrix")
  expect_equal(x$feature_names(), c("spp1", "spp2"))
  expect_equal(x$zone_names(), c("1", "2"))
  # tests for integer fields
  expect_equal(x$number_of_features(), 2)
  expect_equal(x$number_of_zones(), 2)
  expect_equal(x$number_of_planning_units(), 9)
  expect_equal(x$planning_unit_indices(), c(1, seq(3, nrow(pu))))
  expect_equal(x$number_of_total_units(), 10)
  expect_error(x$total_unit_ids())
  # tests for planning_unit_costs method
  expect_equal(
    x$planning_unit_costs(),
    {
      m <- as.matrix(pu[-2, 2:3])
      colnames(m) <- x$zone_names()
      rownames(m) <- NULL
      m
    }
  )
  expect_equal(colnames(x$planning_unit_costs()), c("1", "2"))
  # tests for feature_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    matrix(
      c(
        sum(pu$spp1_1[!is.na(pu$cost_1)], na.rm = TRUE),
        sum(pu$spp2_1[!is.na(pu$cost_1)], na.rm = TRUE),
        sum(pu$spp1_2[!is.na(pu$cost_2)], na.rm = TRUE),
        sum(pu$spp2_2[!is.na(pu$cost_2)], na.rm = TRUE)
      ),
      ncol = 2,
      dimnames = list(x$feature_names(), x$zone_names())
    )
  )
  expect_equal(
    rownames(x$feature_zone_abundances()),
    c("spp1", "spp2")
  )
  expect_equal(colnames(x$feature_zone_abundances()), c("1", "2"))
  # tests for feature_positive_zone_abundances method
  expect_equal(
    x$feature_zone_abundances(),
    x$feature_positive_zone_abundances()
  )
  # tests for feature_overall_abundances method
  expect_equal(
    x$feature_overall_abundances(),
    expect_equal(
      x$feature_overall_abundances(),
      sapply(c("spp1", "spp2"), function(x) {
        v <- sapply(c("_1", "_2"), function(y) {
          v <- pu[[paste0(x, y)]]
          v[is.na(pu[[paste0("cost", y)]])] <- 0
          v
        })
        sum(apply(v, 1, max, na.rm = TRUE), na.rm = TRUE)
      }),
      ignore_attr = TRUE
    )
  )
  expect_equal(
    names(x$feature_overall_abundances()),
    c("spp1", "spp2")
  )
  # tests for feature_overall_abundances_km2 method
  expect_equal(
    x$feature_overall_abundances_km2(),
    x$feature_overall_abundances() * unit_factor
  )
  # tests for rij_matrix field
  expect_equal(names(x$data$rij_matrix), c("1", "2"))
  expect_equal(
    x$data$rij_matrix[[1]],
    {
      m <- as(t(pu[-2, 4:5]), "sparseMatrix")
      colnames(m) <- NULL
      rownames(m) <- x$feature_names()
      m@x[is.na(m@x)] <- 0
      Matrix::drop0(m)
    }
  )
  expect_equal(
    x$data$rij_matrix[[2]],
    {
      m <- as(t(pu[-2, 6:7]), "sparseMatrix")
      colnames(m) <- NULL
      rownames(m) <- x$feature_names()
      m@x[is.na(m@x)] <- 0
      Matrix::drop0(m)
    }
  )
  expect_equal(rownames(x$data$rij_matrix[[1]]), c("spp1", "spp2"))
  expect_equal(rownames(x$data$rij_matrix[[2]]), c("spp1", "spp2"))
  expect_false(x$has_negative_feature_data())
  # test for converting total unit ids to indices
  expect_equal(
    x$convert_total_unit_ids_to_indices(c(seq_len(3), 1e5, 4)),
    c(seq_len(3), 1e5, 4)
  )
  # test that calling targets before they have been initialized throws error
  expect_error(x$feature_targets())
})
