
#.................................................................................................
# IceSat2R - Shinylive application
#
# Select an Area of Interest (AOI) on a 1- or 5-degree global grid and find the ICESat-2
# Reference Ground Tracks (RGTs) of Cycle 14 that cross each selected grid cell. The output is
# the 'IceSat2R' R code to download the altimeter data of a grid cell.
#
# The application runs in the web browser (webR / WebAssembly) and it is deployed to
# GitHub Pages by the '.github/workflows/deploy-shinylive.yml' GitHub Action:
#
#     https://mlampros.github.io/IceSat2R/app/
#
# To run it locally (from the root directory of the repository and with 'IceSat2R' installed) use:
#
#     shiny::runApp("shinylive")
#
# The application does NOT load the 'IceSat2R' namespace, because 'IceSat2R' imports 'lwgeom',
# whose WebAssembly binary can not be loaded in webR. It uses only the following 'IceSat2R' files:
#   - the 'leaflet' draw toolbar (inst/htmlwidgets/build/lfx-draw, lfx-draw-drag)
#   - the 'RGT_cycle_14' data (data/RGT_cycle_14.rda)
# The GitHub Action copies these files to the 'assets' folder of the exported application. When
# the 'assets' folder does not exist (local run) the files are taken from the installed 'IceSat2R'.
#
# The 'OpenAltimetry' data can not be downloaded in the browser (the download functions of
# IceSat2R use 'httr' / 'curl', which do not work in webR), therefore the generated code
# has to be run in an R session.
#.................................................................................................

library(shiny)
library(leaflet)
library(sf)

sf::sf_use_s2(FALSE)                     # planar operations on the lat, long grid (as in 'select_aoi_global_grid')

MAX_CELLS = 1000                         # upper limit of grid cells, so that the map stays responsive in the browser

PRODUCTS = list('1' = c('atl03', 'atl06', 'atl07', 'atl08', 'atl10', 'atl12', 'atl13'),
                '5' = c('atl06', 'atl07', 'atl08', 'atl10', 'atl12', 'atl13'))


#..........................................................................
# RGTs of Cycle 14 (from 'December 22, 2021' to 'March 23, 2022') as line
# segments between consecutive (1-minute) points of the same track
#..........................................................................

asset_path = function(...) {
  local_path = file.path('assets', ...)
  if (file.exists(local_path)) return(normalizePath(local_path))
  system.file(..., package = 'IceSat2R', mustWork = TRUE)
}

rgt_env = new.env()
if (file.exists(file.path('assets', 'RGT_cycle_14.rda'))) {
  load(file.path('assets', 'RGT_cycle_14.rda'), envir = rgt_env)
} else {
  utils::data('RGT_cycle_14', package = 'IceSat2R', envir = rgt_env)
}
rgt = rgt_env$RGT_cycle_14
class(rgt) = 'data.frame'                                                               # 'data.table' object, but 'data.table' is not required
rm(rgt_env)

rgt$time = as.POSIXct(rgt$Date, tz = 'UTC') + rgt$hour * 3600 + rgt$minute * 60 + rgt$second
rgt = rgt[order(rgt$RGT, rgt$time), ]

idx_from = seq_len(nrow(rgt) - 1)
idx_to = idx_from + 1
keep = (rgt$RGT[idx_from] == rgt$RGT[idx_to]) &
  (abs(rgt$longitude[idx_to] - rgt$longitude[idx_from]) < 180) &                         # skip the segments that cross the antimeridian
  (as.numeric(difftime(rgt$time[idx_to], rgt$time[idx_from], units = 'secs')) <= 120)

idx_from = idx_from[keep]
idx_to = idx_to[keep]

segments = data.frame(RGT = rgt$RGT[idx_from],
                      Date = rgt$Date[idx_from],
                      time = rgt$time[idx_from],
                      x1 = rgt$longitude[idx_from],
                      y1 = rgt$latitude[idx_from],
                      x2 = rgt$longitude[idx_to],
                      y2 = rgt$latitude[idx_to])

segments$xmin = pmin(segments$x1, segments$x2)
segments$xmax = pmax(segments$x1, segments$x2)
segments$ymin = pmin(segments$y1, segments$y2)
segments$ymax = pmax(segments$y1, segments$y2)


#............................................................
# convert the GeoJSON features of the draw toolbar to 'sfc'
#............................................................

features_to_sfc = function(feature_collection) {

  polys = lapply(feature_collection$features, function(feat) {
    if (is.null(feat$geometry) || !identical(feat$geometry$type, 'Polygon')) return(NULL)
    ring = do.call(rbind, lapply(feat$geometry$coordinates[[1]], function(pnt) as.numeric(unlist(pnt)[1:2])))
    if (!isTRUE(all.equal(ring[1, ], ring[nrow(ring), ]))) ring = rbind(ring, ring[1, ])
    sf::st_polygon(list(ring))
  })
  polys = Filter(Negate(is.null), polys)
  if (length(polys) == 0) return(NULL)

  sf::st_sfc(polys, crs = 4326)
}


#..........................................................................
# grid cells (aligned to the global n-degree grid) that intersect the AOI
#..........................................................................

aoi_grid_cells = function(aoi, degrees) {

  bbx = sf::st_bbox(aoi)
  snap_lower = function(x) floor(x / degrees) * degrees
  snap_upper = function(x) ceiling(x / degrees) * degrees

  minx = max(-180, snap_lower(bbx[['xmin']]))
  maxx = min(180, snap_upper(bbx[['xmax']]))
  miny = max(-90, snap_lower(bbx[['ymin']]))
  maxy = min(90, snap_upper(bbx[['ymax']]))
  if (maxx <= minx) maxx = minx + degrees
  if (maxy <= miny) maxy = miny + degrees

  n_cells = ((maxx - minx) / degrees) * ((maxy - miny) / degrees)
  if (n_cells > MAX_CELLS * 4) {
    return(structure(list(), n_cells = n_cells))
  }

  # same as 'IceSat2R::degrees_to_global_grid()' but without the area computation (which requires 'lwgeom')
  bbx_aoi = sf::st_bbox(c(xmin = minx, xmax = maxx, ymax = maxy, ymin = miny), crs = sf::st_crs(4326))
  grid = sf::st_make_grid(sf::st_as_sfc(bbx_aoi),
                          what = 'polygons',
                          square = TRUE,
                          cellsize = c(degrees, degrees))
  grid = sf::st_sf(geometry = grid)

  idx = unique(unlist(suppressMessages(sf::st_intersects(x = aoi, y = grid, sparse = TRUE))))
  grid = grid[sort(idx), , drop = FALSE]
  if (nrow(grid) > MAX_CELLS) {
    return(structure(list(), n_cells = nrow(grid)))
  }

  cell_bbx = do.call(rbind, lapply(sf::st_geometry(grid), function(g) as.numeric(sf::st_bbox(g))))
  grid$minx = round(cell_bbx[, 1], 6)
  grid$miny = round(cell_bbx[, 2], 6)
  grid$maxx = round(cell_bbx[, 3], 6)
  grid$maxy = round(cell_bbx[, 4], 6)
  grid$cell_id = sprintf("cell_%s", seq_len(nrow(grid)))
  grid$label = sprintf("%s  [ minx: %s, miny: %s, maxx: %s, maxy: %s ]", grid$cell_id, grid$minx, grid$miny, grid$maxx, grid$maxy)

  grid
}


#....................................................
# RGT segments (Cycle 14) that cross a grid cell
#....................................................

cell_crossings = function(cell) {

  cand = segments[segments$xmax >= cell$minx & segments$xmin <= cell$maxx &
                    segments$ymax >= cell$miny & segments$ymin <= cell$maxy, , drop = FALSE]
  if (nrow(cand) == 0) return(cand)

  lines = sf::st_sfc(lapply(seq_len(nrow(cand)), function(i) {
    sf::st_linestring(matrix(c(cand$x1[i], cand$x2[i], cand$y1[i], cand$y2[i]), ncol = 2))
  }), crs = 4326)

  inters = lengths(suppressMessages(sf::st_intersects(lines, sf::st_geometry(cell)))) > 0
  cand = cand[inters, , drop = FALSE]
  cand = cand[!duplicated(cand[, c('RGT', 'Date')]), , drop = FALSE]
  cand[order(cand$Date, cand$time), , drop = FALSE]
}


#.......................................
# R code to download the data of a cell
#.......................................

download_code = function(cell, crossing, product) {

  if (is.null(crossing) || nrow(crossing) == 0) {
    return("# There is no RGT (Cycle 14) that crosses the selected grid cell.\n# Use 'IceSat2R::vsi_time_specific_orbits_wkt()' to find RGTs of other time periods.")
  }

  if (product == 'atl03') {
    sprintf(paste("require(IceSat2R)",
                  "",
                  "dat = get_atlas_data(minx = %s,",
                  "                     miny = %s,",
                  "                     maxx = %s,",
                  "                     maxy = %s,",
                  "                     date = '%s',",
                  "                     trackId = %s,",
                  "                     beamName = NULL,              # all beams",
                  "                     product = 'atl03',",
                  "                     photonConfidence = NULL,",
                  "                     verbose = TRUE)",
                  "str(dat)", sep = "\n"),
            cell$minx, cell$miny, cell$maxx, cell$maxy, format(crossing$Date[1]), crossing$RGT[1])
  }
  else {
    sprintf(paste("require(IceSat2R)",
                  "",
                  "dat = get_atlas_data(minx = %s,",
                  "                     miny = %s,",
                  "                     maxx = %s,",
                  "                     maxy = %s,",
                  "                     date = '%s',",
                  "                     trackId = %s,",
                  "                     beamName = NULL,              # all beams",
                  "                     product = '%s',",
                  "                     verbose = TRUE)",
                  "str(dat)", sep = "\n"),
            cell$minx, cell$miny, cell$maxx, cell$maxy, format(crossing$Date[1]), crossing$RGT[1], product)
  }
}


#.................................................................................
# 'leaflet' draw toolbar (the 'leaflet.extras' code that is included in 'IceSat2R',
# see the 'R/draw_leaflet_extras.R' and 'R/drawOptions_leaflet_extras.R' files)
#.................................................................................

draw_shape_options = function(color = '#d7301f') {
  list(stroke = TRUE, color = color, weight = 2, opacity = 1, fill = FALSE,          # no fill, so that the grid cells below remain clickable
       fillColor = color, fillOpacity = 0.2, clickable = TRUE, smoothFactor = 1.0, noClip = TRUE)
}

add_draw_toolbar = function(map) {

  map$dependencies = c(map$dependencies,
                       list(htmltools::htmlDependency(name = 'lfx-draw',
                                                      version = '1.0.4',
                                                      src = asset_path('htmlwidgets', 'build', 'lfx-draw'),
                                                      script = c('lfx-draw-prod.js', 'lfx-draw-bindings.js'),
                                                      stylesheet = 'lfx-draw-prod.css',
                                                      all_files = TRUE),
                            htmltools::htmlDependency(name = 'lfx-draw-drag',
                                                      version = '0.4.8',
                                                      src = asset_path('htmlwidgets', 'build', 'lfx-draw-drag'),
                                                      script = 'lfx-draw-drag-prod.js',
                                                      all_files = TRUE)))

  options = list(position = 'topleft',
                 draw = list(polyline = FALSE,                                         # only polygons and rectangles
                             polygon = list(showArea = FALSE, metric = TRUE, shapeOptions = draw_shape_options(), repeatMode = FALSE),
                             circle = FALSE,
                             rectangle = list(showArea = FALSE, metric = TRUE, shapeOptions = draw_shape_options(), repeatMode = FALSE),
                             marker = FALSE,
                             circlemarker = FALSE,
                             singleFeature = FALSE),
                 edit = list(edit = TRUE, remove = TRUE, allowIntersection = TRUE))

  leaflet::invokeMethod(map, leaflet::getMapData(map), 'addDrawToolbar', NULL, NULL, options)
}


#..................................................................................
# Shiny UI
#..................................................................................

ui = fluidPage(
  tags$head(tags$style(HTML("pre { white-space: pre; font-size: 12px; } .shiny-notification { width: 360px; }"))),
  titlePanel("IceSat2R: select an Area of Interest from a 1- or 5-degree global grid"),
  sidebarLayout(
    sidebarPanel(
      width = 4,
      radioButtons(inputId = 'degrees',
                   label = 'Grid cell size',
                   choices = c('1 degree (atl03 and all other products)' = '1',
                               '5 degrees (atl06, atl07, atl08, atl10, atl12, atl13)' = '5'),
                   selected = '5'),
      helpText("Draw a rectangle or a polygon on the map (toolbar on the top left).",
               "The grid cells that intersect the drawn area are selected. Click a grid cell",
               "to see the Reference Ground Tracks (RGTs, Cycle 14) that cross it."),
      selectInput(inputId = 'cell', label = 'Grid cell', choices = character(0)),
      selectInput(inputId = 'product', label = 'ICESat-2 product', choices = PRODUCTS[['5']], selected = 'atl08'),
      tags$b("RGTs (Cycle 14) that cross the grid cell"),
      tableOutput('crossings'),
      tags$b("R code to download the data (run it in R)"),
      verbatimTextOutput('code'),
      helpText("The data download ('httr' / 'curl') does not work in the browser, therefore",
               "run the code in an R session. Source code:",
               tags$a(href = 'https://github.com/mlampros/IceSat2R', 'github.com/mlampros/IceSat2R'))
    ),
    mainPanel(
      width = 8,
      leafletOutput('map', height = 650),
      textOutput('info')
    )
  )
)


#..................................................................................
# Shiny server
#..................................................................................

server = function(input, output, session) {

  grid_cells = reactiveVal(NULL)

  output$map = renderLeaflet({
    lft = leaflet::leaflet() %>%
      leaflet::addTiles(group = 'OpenStreetMap') %>%                                                     # 'CartoDB' basemaps require an API key
      leaflet::addProviderTiles(provider = leaflet::providers$Esri.WorldImagery, group = 'ESRI imagery') %>%
      leaflet::addLayersControl(baseGroups = c('OpenStreetMap', 'ESRI imagery'),
                                overlayGroups = c('grid', 'RGTs'),
                                options = leaflet::layersControlOptions(collapsed = TRUE)) %>%
      leaflet::setView(lng = 0, lat = 30, zoom = 2)

    add_draw_toolbar(map = lft)
  })

  observeEvent(input$degrees, {
    choices = PRODUCTS[[input$degrees]]
    selected = if (isolate(input$product) %in% choices) isolate(input$product) else 'atl08'
    updateSelectInput(session, 'product', choices = choices, selected = selected)
  })

  observeEvent(list(input$map_draw_all_features, input$degrees), {

    aoi = if (is.null(input$map_draw_all_features)) NULL else features_to_sfc(input$map_draw_all_features)
    proxy = leaflet::leafletProxy('map') %>% leaflet::clearGroup('grid') %>% leaflet::clearGroup('RGTs')

    if (is.null(aoi)) {
      grid_cells(NULL)
      updateSelectInput(session, 'cell', choices = character(0))
      return(invisible(NULL))
    }

    grid = aoi_grid_cells(aoi = aoi, degrees = as.numeric(input$degrees))

    if (!inherits(grid, 'sf')) {
      grid_cells(NULL)
      updateSelectInput(session, 'cell', choices = character(0))
      showNotification(sprintf("The drawn area covers about %s grid cells (the limit is %s). Draw a smaller area or use the 5-degree grid.",
                               round(attr(grid, 'n_cells')), MAX_CELLS), type = 'warning', duration = 8)
      return(invisible(NULL))
    }

    grid_cells(grid)
    proxy %>% leaflet::addPolygons(data = grid,
                                   group = 'grid',
                                   layerId = ~cell_id,
                                   label = ~label,
                                   color = '#08519c',
                                   weight = 1,
                                   fillOpacity = 0.15,
                                   highlightOptions = leaflet::highlightOptions(weight = 3, fillOpacity = 0.35, bringToFront = TRUE))

    choices = stats::setNames(grid$cell_id, grid$label)
    updateSelectInput(session, 'cell', choices = choices, selected = grid$cell_id[1])
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  observeEvent(input$map_shape_click, {
    click_id = input$map_shape_click$id
    if (!is.null(click_id) && !is.null(grid_cells()) && click_id %in% grid_cells()$cell_id) {
      updateSelectInput(session, 'cell', selected = click_id)
    }
  })

  selected_cell = reactive({
    grid = grid_cells()
    req(grid, input$cell, input$cell %in% grid$cell_id)
    grid[grid$cell_id == input$cell, , drop = FALSE]
  })

  crossings = reactive({
    cell_crossings(selected_cell())
  })

  observe({
    cell = selected_cell()
    crs = crossings()
    proxy = leaflet::leafletProxy('map') %>% leaflet::clearGroup('RGTs')

    proxy %>% leaflet::addPolygons(data = cell, group = 'RGTs', color = '#e6550d', weight = 3, fill = FALSE)

    if (nrow(crs) > 0) {
      rgt_lines = sf::st_sfc(lapply(unique(crs$RGT), function(id) {
        pnts = rgt[rgt$RGT == id & rgt$Date %in% crs$Date[crs$RGT == id], c('longitude', 'latitude')]
        pnts = pnts[pnts$longitude >= cell$minx - 10 & pnts$longitude <= cell$maxx + 10 &
                      pnts$latitude >= cell$miny - 10 & pnts$latitude <= cell$maxy + 10, , drop = FALSE]
        if (nrow(pnts) < 2) return(sf::st_linestring())
        sf::st_linestring(as.matrix(pnts))
      }), crs = 4326)

      proxy %>% leaflet::addPolylines(data = rgt_lines,
                                      group = 'RGTs',
                                      color = '#31a354',
                                      weight = 2,
                                      label = sprintf("RGT %s", unique(crs$RGT)))
    }
  })

  output$crossings = renderTable({
    crs = crossings()
    if (nrow(crs) == 0) return(data.frame(message = "No RGT (Cycle 14) crosses this grid cell"))
    data.frame(RGT = crs$RGT,
               Date = format(crs$Date),
               `time (UTC)` = format(crs$time, '%H:%M'),
               check.names = FALSE)
  }, striped = TRUE, spacing = 'xs')

  output$code = renderText({
    download_code(cell = selected_cell(), crossing = crossings(), product = input$product)
  })

  output$info = renderText({
    grid = grid_cells()
    if (is.null(grid)) return("No area of interest selected yet.")
    sprintf("%s grid cell(s) of %s degree(s) selected.", nrow(grid), input$degrees)
  })
}


shinyApp(ui = ui, server = server)
