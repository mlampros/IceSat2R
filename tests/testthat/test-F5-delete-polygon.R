# Offline tests of the map events of the 'select_aoi_global_grid' R6 class. shiny::runGadget() is mocked to run the
# server function of the gadget with shiny::testServer(), so that no browser is opened. The events have the format of
# the bundled draw toolbar (inst/htmlwidgets/bindings/lfx-draw-bindings.js): a 'delete' event includes only the deleted
# features. The reference is the result of a session, where the deleted polygons were never drawn.

# one polygon in the format of the draw toolbar, with one corner at (id, id)
feature <- function(id, width = 0.5) {
  ring <- list(c(id, id), c(id + width, id), c(id + width, id + width), c(id, id + width), c(id, id))
  list(type = "Feature",
       properties = list(`_leaflet_id` = as.integer(id), feature_type = "polygon"),
       geometry = list(type = "Polygon", coordinates = list(lapply(ring, as.list))))
}

collection <- function(features) list(type = "FeatureCollection", features = features)

draw <- function(id) list(undefined_draw_new_feature = feature(id))
edit <- function(id, width) list(undefined_draw_edited_features = collection(lapply(id, feature, width = width)))
delete <- function(id) list(undefined_draw_deleted_features = collection(lapply(id, feature)))

# the output of selected_areas_global_grid() after the events and 'Done'
run_events <- function(..., aoi = NULL) {
  events <- c(list(...), list(list(done = 1L)))
  returned <- NULL
  testthat::local_mocked_bindings(
    stopApp = function(returnValue = invisible()) returned <<- returnValue,
    runGadget = function(app, server, ...) {
      shiny::testServer(server, for (x in events) do.call(session$setInputs, x))
      returned
    },
    .package = "shiny"
  )
  init <- suppressMessages(select_aoi_global_grid$new(area_of_interest = aoi))
  suppressMessages(init$draw_edit_aoi(degrees = 1.0))
  suppressMessages(init$selected_areas_global_grid())
}

wkt <- function(x) sf::st_as_text(sf::st_geometry(x))

no_geometries <- "The edited map did not return any geometries!"


testthat::test_that("deleting one of two polygons keeps the other one", {
  testthat::expect_identical(wkt(run_events(draw(1), draw(2), delete(1))), wkt(run_events(draw(2))))
  testthat::expect_identical(wkt(run_events(draw(1), draw(2), delete(2))), wkt(run_events(draw(1))))
})


testthat::test_that("the polygons that were not deleted are kept in their order, for each subset of 4 polygons", {
  ids <- 1:4
  drawn <- lapply(ids, draw)
  for (i in 0:15) {
    deleted <- ids[bitwAnd(i, 2^(ids - 1)) > 0]
    res <- do.call(run_events, c(drawn, list(delete(deleted))))
    kept <- setdiff(ids, deleted)
    if (length(kept) == 0) {
      testthat::expect_identical(res, no_geometries)
    } else {
      testthat::expect_identical(wkt(res), wkt(do.call(run_events, lapply(kept, draw))))
    }
  }
})


testthat::test_that("a 'delete' event without features, or with an unknown feature, removes nothing", {
  ref <- wkt(run_events(draw(1), draw(2)))
  testthat::expect_identical(wkt(run_events(draw(1), draw(2), delete(integer()))), ref)
  testthat::expect_identical(wkt(run_events(draw(1), draw(2), delete(3))), ref)
  testthat::expect_identical(run_events(delete(integer())), no_geometries)
})


testthat::test_that("'delete' works together with 'edit', 'draw' and a second 'delete'", {
  edited <- wkt(run_events(draw(2), edit(2, width = 0.25)))
  testthat::expect_false(identical(edited, wkt(run_events(draw(2)))))
  testthat::expect_identical(wkt(run_events(draw(1), draw(2), edit(2, width = 0.25), delete(1))), edited)
  testthat::expect_identical(wkt(run_events(draw(1), draw(2), delete(1), edit(2, width = 0.25))), edited)
  testthat::expect_identical(wkt(run_events(draw(1), draw(2), delete(1), draw(3))), wkt(run_events(draw(2), draw(3))))
  testthat::expect_identical(wkt(run_events(draw(1), draw(2), draw(3), delete(1), delete(3))), wkt(run_events(draw(2))))
  testthat::expect_identical(wkt(run_events(draw(1), delete(1), draw(2))), wkt(run_events(draw(2))))
})


testthat::test_that("the grid cells of the remaining polygons are returned", {
  box <- c(xmin = 0, xmax = 5, ymin = 0, ymax = 5)
  res <- run_events(draw(1.25), draw(3.25), delete(1.25), aoi = box)
  testthat::expect_s3_class(res, "sf")
  testthat::expect_equal(as.numeric(sf::st_bbox(res)), c(3, 3, 4, 4))
})
