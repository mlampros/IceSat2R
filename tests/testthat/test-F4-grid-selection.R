# Offline tests of the 'select_aoi_global_grid' R6 class. shiny::runGadget() is mocked to return the drawn polygons, so
# that no browser is opened. The reference is the spatial subset of the 'sf' package: grid[aoi, ] returns each cell that
# intersects at least one geometry once.

# a closed ring in the format of the leaflet draw toolbar
drawn <- function(xmin, xmax, ymin, ymax) {
  ring <- list(c(xmin, ymin), c(xmax, ymin), c(xmax, ymax), c(xmin, ymax), c(xmin, ymin))
  list(type = "Feature", geometry = list(type = "Polygon", coordinates = list(lapply(ring, as.list))))
}

drawn_sfc <- function(polygons) {
  do.call(c, lapply(polygons, function(x) {
    sf::st_sfc(sf::st_polygon(list(do.call(rbind, lapply(x$geometry$coordinates[[1]], unlist)))), crs = 4326)
  }))
}

# the s2 setting changes the area of the cells, therefore it is the same for the result and the reference
local_s2 <- function(use_s2 = FALSE, env = parent.frame()) {
  old_s2 <- suppressMessages(sf::sf_use_s2(use_s2))
  withr::defer(suppressMessages(sf::sf_use_s2(old_s2)), envir = env)
}

# returns the object after the 'draw_edit_aoi()' method
select_cells <- function(aoi, polygons, degrees = 1, square_geoms = TRUE, use_s2 = FALSE, verbose = FALSE, env = parent.frame()) {
  local_s2(use_s2, env = env)
  testthat::local_mocked_bindings(runGadget = function(...) polygons, .package = "shiny")
  init <- suppressMessages(select_aoi_global_grid$new(area_of_interest = aoi, use_s2 = use_s2, verbose = verbose))
  init$draw_edit_aoi(degrees = degrees, square_geoms = square_geoms)
  init
}

result <- function(...) suppressMessages(select_cells(...)$selected_areas_global_grid())

wkt <- function(x) sf::st_as_text(sf::st_geometry(x))

countries <- function() {
  x <- rnaturalearth::ne_countries(scale = 110, type = "countries", returnclass = "sf")
  x[, c("sovereignt", "continent")]
}

# the cells of the grid of a country or continent that intersect both the area and the drawn polygons
reference <- function(area, polygons, degrees = 1, square_geoms = TRUE) {
  local_s2()
  bbx <- sf::st_bbox(area)
  grid <- degrees_to_global_grid(bbx[["xmin"]], bbx[["xmax"]], bbx[["ymax"]], bbx[["ymin"]], degrees = degrees, square_geoms = square_geoms)
  suppressMessages(grid[area, ][drawn_sfc(polygons), ])
}

box <- c(xmin = 0, xmax = 5, ymin = 0, ymax = 5)


testthat::test_that("the cells at the borders between the countries of a continent are returned once", {
  areas <- list(
    list(aoi = "Europe", polygons = list(drawn(10.2, 12.8, 46.2, 48.8)), square_geoms = TRUE), # Austria, Germany, Italy, Switzerland
    list(aoi = "Africa", polygons = list(drawn(12.2, 15.8, 11.2, 14.8)), square_geoms = FALSE) # Cameroon, Chad, Niger, Nigeria
  )
  for (x in areas) {
    res <- result(x$aoi, x$polygons, square_geoms = x$square_geoms)
    ref <- reference(subset(countries(), continent == x$aoi), x$polygons, square_geoms = x$square_geoms)
    testthat::expect_gt(nrow(ref), 1)
    testthat::expect_identical(anyDuplicated(wkt(res)), 0L)
    testthat::expect_setequal(wkt(res), wkt(ref))
    testthat::expect_equal(sum(res$area), sum(ref$area))
  }
})


testthat::test_that("a cell is returned once for 1, 2 and 3 drawn polygons that intersect it", {
  in_cell <- list(drawn(1.2, 1.3, 1.2, 1.3), drawn(1.6, 1.7, 1.6, 1.7), drawn(1.4, 1.5, 1.4, 1.5))
  for (n in 1:3) {
    res <- result(box, in_cell[seq_len(n)])
    testthat::expect_s3_class(res, "sf")
    testthat::expect_identical(nrow(res), 1L)
    testthat::expect_equal(as.numeric(sf::st_bbox(res)), c(1, 1, 2, 2))
  }
  # the same polygon twice, and polygons that share only some of the cells
  testthat::expect_identical(nrow(result(box, in_cell[c(1, 1)])), 1L)
  testthat::expect_identical(nrow(result(box, list(drawn(0.5, 1.5, 0.2, 0.8), drawn(1.2, 2.5, 0.2, 0.8)))), 3L)
})


testthat::test_that("the result is equal to the spatial subset of 'sf' for random polygons", {
  withr::local_seed(1)
  local_s2()
  grid <- degrees_to_global_grid(0, 5, 5, 0, degrees = 1)
  for (n in c(1, 2, 5, 20)) {
    for (i in 1:5) {
      polygons <- lapply(seq_len(n), function(j) {
        x <- sort(stats::runif(2, 0, 5))
        y <- sort(stats::runif(2, 0, 5))
        drawn(x[1], x[2], y[1], y[2])
      })
      res <- result(box, polygons)
      ref <- suppressMessages(grid[drawn_sfc(polygons), ])
      testthat::expect_identical(anyDuplicated(wkt(res)), 0L)
      testthat::expect_setequal(wkt(res), wkt(ref))
      testthat::expect_equal(sum(res$area), sum(ref$area))
    }
  }
})


testthat::test_that("the cells are returned once with the 's2' package too", {
  polygons <- list(drawn(1.2, 1.3, 1.2, 1.3), drawn(1.6, 1.7, 1.6, 1.7))
  testthat::expect_identical(nrow(result(box, polygons, use_s2 = TRUE)), 1L)
})


testthat::test_that("one country and one drawn polygon give the cells in the order of the grid", {
  polygons <- list(drawn(22.2, 24.8, 38.2, 40.8))
  res <- result("Greece", polygons)
  ref <- reference(subset(countries(), sovereignt == "Greece"), polygons)
  testthat::expect_identical(wkt(res), wkt(ref))
  testthat::expect_equal(res$area, ref$area)
})


testthat::test_that("the printed number of cells and total area count each cell once", {
  polygons <- list(drawn(1.2, 1.3, 1.2, 1.3), drawn(1.6, 1.7, 1.6, 1.7))
  local_s2()
  area <- degrees_to_global_grid(1, 2, 2, 1, degrees = 1)$area
  out <- utils::capture.output(res <- result(box, polygons, verbose = TRUE))
  testthat::expect_match(out, "Number of grid cells: 1 ", fixed = TRUE, all = FALSE)
  testthat::expect_match(out, paste0("(all grid cells): ", round(as.numeric(area), 2)), fixed = TRUE, all = FALSE)
})


testthat::test_that("an unknown country or continent opens the default map and returns the drawn polygons", {
  polygons <- list(drawn(1.2, 1.3, 1.2, 1.3), drawn(1.6, 1.7, 1.6, 1.7))
  for (aoi in list("Atlantis", "europe", "", NA_character_)) {
    suppressMessages(testthat::expect_message(init <- select_cells(aoi, polygons), "The default leaflet map will be displayed!", fixed = TRUE))
    res <- init$selected_areas_global_grid()
    testthat::expect_s3_class(res, "sfc")
    testthat::expect_identical(sf::st_as_text(res), sf::st_as_text(drawn_sfc(polygons)))
    testthat::expect_null(init$area_of_interest)
  }
  # the same result as without an area of interest
  testthat::expect_identical(sf::st_as_text(res), sf::st_as_text(result(NULL, polygons)))
})


testthat::test_that("a known area still gives grid cells, and other types of input are still an error", {
  polygons <- list(drawn(22.2, 22.8, 39.2, 39.8))
  testthat::expect_s3_class(result("Greece", polygons), "sf") # only a country
  testthat::expect_s3_class(result("Europe", polygons), "sf") # only a continent
  testthat::expect_s3_class(result("Antarctica", list(drawn(10, 11, -80, -79)), degrees = 5), "sf") # both
  testthat::expect_error(result(c("Greece", "Italy"), polygons), "must be either a character string", fixed = TRUE)
  testthat::expect_error(result(list(), polygons), "must be either a character string", fixed = TRUE)
})
