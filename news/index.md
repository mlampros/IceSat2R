# Changelog

## IceSat2R 1.1.2

- I fixed the download of *zip* files on Windows with the
  *download_method* ‘libcurl’, ‘wininet’ or ‘auto’ in
  [`get_atlas_data()`](https://mlampros.github.io/IceSat2R/reference/get_atlas_data.md),
  [`get_level3a_data()`](https://mlampros.github.io/IceSat2R/reference/get_level3a_data.md),
  [`getTracks()`](https://mlampros.github.io/IceSat2R/reference/getTracks.md)
  and
  [`download_file()`](https://mlampros.github.io/IceSat2R/reference/download_file.md).
  The files were saved in text mode, which changed the line endings and
  damaged the .zip archive, so the functions returned NULL. The files
  are now saved in binary mode. The default method ‘curl’ was not
  affected.

## IceSat2R 1.1.1

- I fixed the
  [`time_specific_orbits()`](https://mlampros.github.io/IceSat2R/reference/time_specific_orbits.md)
  and
  [`vsi_time_specific_orbits_wkt()`](https://mlampros.github.io/IceSat2R/reference/vsi_time_specific_orbits_wkt.md)
  functions (the results can change):
  - A point exactly at midnight, which has no time in the .kml files,
    removed the time of day from all rows of the *Date_time* column. It
    is now read as “00:00:00” and the other rows keep their time.
  - The *Date_time* column is now of type *POSIXct* in UTC (previously
    *POSIXlt* in the time zone of the R session), so that the dates do
    not depend on the time zone and the output can be saved with
    *sf::st_write()*. The printed date and time are the same.
  - [`vsi_time_specific_orbits_wkt()`](https://mlampros.github.io/IceSat2R/reference/vsi_time_specific_orbits_wkt.md)
    returns only the points between *date_from* and *date_to* (both
    included, in UTC). Previously it returned all points of the selected
    RGTs in the intersected RGT cycles. If there are no points between
    the two dates it returns an empty list. I adjusted the output in the
    *IceSat-2_Virtual_File_System_Orbits_HTML* vignette.
  - [`vsi_time_specific_orbits_wkt()`](https://mlampros.github.io/IceSat2R/reference/vsi_time_specific_orbits_wkt.md)
    works for the RGT cycle 1 too. The *day_of_year* and *cycle* columns
    are NA for this cycle, because its files do not include them.
  - Each .kml file is read once and not once per point, and the
    *threads* parameter of
    [`time_specific_orbits()`](https://mlampros.github.io/IceSat2R/reference/time_specific_orbits.md)
    distributes the files, therefore both functions are faster.
- The new tests require version 3.1.7 or newer of the suggested
  *testthat* package (previously 3.0.0).
- I fixed the
  [`verify_RGTs()`](https://mlampros.github.io/IceSat2R/reference/verify_RGTs.md)
  function (the results can change):
  - All input rows are returned. Previously, if the input had more than
    one RGT for the same date, only the last one was kept. Each input
    row now gives one row per OpenAltimetry RGT of its date, or a single
    row with NA in the *RGT_OpenAlt* column if there is none. An
    OpenAltimetry RGT can therefore appear more than once per date.
  - If an OpenAltimetry request fails, the *RGT_OpenAlt* column is NA
    for this date and a warning gives the dates of the failed requests.
    Previously the function stopped with an error and the results of the
    other dates were lost.
  - Each date is requested once and not once per input row, therefore
    the function is faster.
  - An input without rows gives a *data.table* without rows. Previously
    the function stopped with an error.
  - I adjusted the examples of
    [`get_atlas_data()`](https://mlampros.github.io/IceSat2R/reference/get_atlas_data.md)
    and the *IceSat-2_Atlas_products_HTML* vignette to the new output.
- I fixed the
  [`vsi_kml_from_zip()`](https://mlampros.github.io/IceSat2R/reference/vsi_kml_from_zip.md)
  function for *download_zip = FALSE*, which is also the default of
  [`vsi_nominal_orbits_wkt()`](https://mlampros.github.io/IceSat2R/reference/vsi_nominal_orbits_wkt.md)
  and
  [`vsi_time_specific_orbits_wkt()`](https://mlampros.github.io/IceSat2R/reference/vsi_time_specific_orbits_wkt.md)
  (the results do not change):
  - The time specific orbits gave an error, because recent GDAL versions
    print only the first 100 files of a .zip file. The complete list of
    files is now read from the end of the .zip file with HTTP range
    requests, without downloading the .zip file.
  - The *gdalinfo* command of the operating system is not required any
    more and its warning is not shown.
  - If the list can not be read (for example if the server does not
    support range requests), the error message gives the reason and
    suggests *download_zip = TRUE*.
- I fixed the `select_aoi_global_grid` R6 class (the results can
  change):
  - The *selected_areas_global_grid()* method returns each grid cell
    once. Previously a cell was repeated if it intersected more than one
    country of the selected area or more than one drawn polygon, and the
    printed number of cells and total area included the repeated cells.
  - If the *area_of_interest* parameter is not a valid country or
    continent, the *draw_edit_aoi()* method opens the default map, as
    its message says. Previously it gave the error “object ‘dat_bbx’ not
    found”.
  - Deleting a drawn polygon on the map of the *draw_edit_aoi()* method
    removes only this polygon. Previously all drawn polygons were
    removed from the result, although the other ones were still visible
    on the map.
- I modified the
  [`get_atlas_data()`](https://mlampros.github.io/IceSat2R/reference/get_atlas_data.md),
  [`get_level3a_data()`](https://mlampros.github.io/IceSat2R/reference/get_level3a_data.md)
  and
  [`getTracks()`](https://mlampros.github.io/IceSat2R/reference/getTracks.md)
  functions (the results do not change):
  - Each query is sent once. Previously the *csv* and *zip* output
    formats sent the same query twice, therefore the data was downloaded
    twice.
  - If the download of a *zip* file fails, the functions return NULL and
    a message gives the reason. Previously an error page could be saved
    as the .zip file. An existing file in *file_path_zip* is replaced
    only after a complete download.
  - An invalid extension of the *file_path_zip* parameter gives an error
    before the query is sent.
- If the technical specs website can not be read, the
  [`available_nominal_orbits()`](https://mlampros.github.io/IceSat2R/reference/available_nominal_orbits.md)
  and
  [`available_RGTs()`](https://mlampros.github.io/IceSat2R/reference/available_RGTs.md)
  functions, and the functions that use them such as
  [`revisit_time_RGTs()`](https://mlampros.github.io/IceSat2R/reference/revisit_time_RGTs.md),
  always give a message with the reason and the last date of the orbits
  table of the package, which is used instead. Previously the message
  was shown only with *verbose = TRUE* (the results do not change).
- I replaced the Binder (Rstudio) cloud instance with a Shinylive
  application that runs in the web browser (webR, WebAssembly) and is
  deployed to GitHub Pages ( <https://mlampros.github.io/IceSat2R/app/>
  ). The application (*shinylive/app.R*) allows the user to draw an area
  of interest, select the 1- or 5-degree grid cells, view the Reference
  Ground Tracks (RGTs, Cycle 14) that cross each grid cell and copy the
  R code to download the data. The application does not load the
  IceSat2R namespace (the WebAssembly binary of the imported *lwgeom*
  package can not be loaded in webR), it uses only the leaflet draw
  toolbar files and the *RGT_cycle_14* data of the package. The new
  *.github/workflows/deploy-shinylive.yml* GitHub Action copies these
  files next to the application, exports it with *shinylive::export()*
  and pushes it to the *app* folder of the *gh-pages* branch, so that it
  co-exists with the pkgdown website. I also added a link to the
  application in the navigation bar of the pkgdown website.
- I removed the Binder related files ( *binder/Dockerfile*,
  *Dockerfile_binder* and the repo2docker *Dockerfile* ) and I kept a
  single *Dockerfile* (previously *Dockerfile_pkg*) for the
  *mlampros/icesat2r:rstudiodev* docker image. The
  *.github/workflows/docker_image.yml* GitHub Action now consists of a
  single job, passes the build date correctly to the *BUILD_DATE*
  argument (so that the latest version of IceSat2R is always installed)
  and pushes the image only on ‘push’ events (pull requests just build
  it).
- I updated the README.md file (Shinylive badge and section instead of
  Binder).

## IceSat2R 1.1.0

CRAN release: 2026-06-12

- Modified
  [`get_URL_data()`](https://mlampros.github.io/IceSat2R/reference/get_URL_data.md)
  to fail gracefully with an informative message (and return `NULL`)
  when the OpenAltimetry API is unavailable or returns a non-200 HTTP
  status, per CRAN policy for internet resources.
- Updated `tests/testthat/test-get_Atlas_data.R` to reflect the changed
  upstream API behavior for `atl03` queries without `beamName` (the API
  no longer errors). API-dependent tests now use `skip_on_cran()` and
  `skip_if_offline()`.
- Fixed `vignettes/IceSat-2_Atlas_products_PDF.Rmd` to build on machines
  without Chrome by adding `screenshot.force = FALSE` to the setup
  chunk, preventing `knitr` from attempting to screenshot htmlwidgets
  via `webshot2`/`chromote`.

## IceSat2R 1.0.9

CRAN release: 2026-03-05

- I updated the vignettes due to CRAN errors (Error in loadNamespace():
  there is no package called ‘mapview’). In the vignettes I set
  [`requireNamespace(..., quietly = TRUE)`](https://rdrr.io/r/base/ns-load.html)
  which allows to test for the `noSuggests` type of checks. For
  `noSuggests` I had to use
  `Sys.setenv("_R_CHECK_DEPENDS_ONLY_" = "true")` before I use
  `R CMD check --as-cran`

## IceSat2R 1.0.8

CRAN release: 2026-02-20

- I copied the ‘htmlwidgets’ directory from the archived (at 2026-02-19)
  ‘leaflet.extras’ R package which includes the ‘bindings’ and ‘build’
  directories for ‘draw’ and ‘draw-drag’ which are required for the
  IceSat2R package
- I copied the following .R files from the archived ‘leaflet.extras’ R
  package to the R folder of the IceSat2R package and modified the code
  so that it doesn’t give any issues during CRAN checking:
  `draw_leaflet_extras.R`, `drawOptions_leaflet_extras.R`,
  `html_dependencies_leaflet_extras.R`, `jsFunctions_leaflet_extras.R`,
  `leafletDependencies_leaflet_extras.R`
- I removed the `SystemRequirements` from the DESCRIPTION file
- I fixed broken weblinks in the README.md file

## IceSat2R 1.0.7

CRAN release: 2025-02-15

- I fixed an error case on Windows OS related to
  [`time_specific_orbits()`](https://mlampros.github.io/IceSat2R/reference/time_specific_orbits.md)
  function (midnight time was missing, i.e. “00:00:00” from one of the
  observations)
- I updated the test that failed in the Github Action

## IceSat2R 1.0.6

CRAN release: 2024-08-17

- I updated the vignettes of the “IceSat2R” package due to errors in the
  “r-oldrel-macos” CRAN versions

## IceSat2R 1.0.5

CRAN release: 2024-07-26

- I adjusted the “IceSat-2_Virtual_File_System_Orbits_PDF.Rmd” and
  “IceSat-2_Virtual_File_System_Orbits_HTML.Rmd” vignettes to fix the
  “Error in CPL_write_ogr(obj, dsn, layer, driver,
  as.character(dataset_options),: Feature creation failed.” error
- I renamed the Dockerfiles and I added a separate Dockerfile for the
  IceSatR package because the docker image didn’t work due to similar
  naming with the binder image. I also added (in the Dockerfiles) the
  “awscli” installation which is required for the vignettes. The
  “.github/workflows/docker_image.yml” file was adjusted as well.
- I updated the documentation to account for the migration of
  OpenAltimetry to EarthData
  (<https://openaltimetry.earthdatacloud.nasa.gov/>). The new
  OpenAltimetry API Endpoints are available in the following weblink:
  <https://openaltimetry.earthdatacloud.nasa.gov/data/openapi/swagger-ui/index.html>
- I updated the *getTracks()* function
- I fixed a bug in the *vsi_time_specific_orbits_wkt()* function
- I modified the “beamName” argument in both the “get_level3a_data()”
  and “get_atlas_data()” functions to get as input either NULL (data
  will be returned for all beams) or a character vector of one or more
  beams. The previous version of the function could take either NULL or
  a single beam name.
- I updated the “photonConfidence” which now can take a character vector
  as input. The available options are ‘na’, ‘noise’, ‘buffer’, ‘low’,
  ‘medium’, ‘high’
- I added the \*download_file()” function so that the user can adjust
  the “timeout” parameter using the “options()” settings. The default is
  now 120 compared to 60 initially.

## IceSat2R 1.0.4

CRAN release: 2022-11-17

- I fixed a typo error in the documentation of the *get_level3a_data()*
  function
- I’ve included the boolean parameter *‘download_zip’* to the
  *‘vsi_time_specific_orbits_wkt()’* function. It might be useful if the
  previous default parameter ( *‘download_zip = FALSE’* ) gives a
  warning or error.
- I’ve modified an exception in the *‘vsi_kml_from_zip()’* function in
  case the *‘sf::gdal_utils(util = ’info’)’* function returns an empty
  character vector ( besides the existing one *‘(info_url == ““)’* ). I
  also converted a message to a warning.
- I’ve modified the *‘vsi_time_specific_orbits_wkt()’* function because
  it gave an error for ‘RGT_cycle_4’
- I’ve updated the documentation of the *‘vsi_time_specific_orbits_wkt’*
  function

## IceSat2R 1.0.3

CRAN release: 2022-08-08

- I fixed an error related to the *latest_orbits()* function

## IceSat2R 1.0.2

CRAN release: 2022-07-04

- I’ve added the *switch_full()* and *switch_abb()* internal functions
  which allow to process the dates of the downloaded files without
  taking into account the user’s system locale (see issue:
  <https://github.com/mlampros/IceSat2R/issues/3>)
- I’ve updated the documentation by adding more details to each exported
  function
- I’ve added more tests that can be executed using
  *testthat::test_local()* or *testthat::test_file()* (see the section
  [R package
  tests](https://github.com/mlampros/IceSat2R#r-package-tests) of the
  README.md file)
- I added the *ne_10m_glaciated_areas.rda* and *RGT_cycle_14.rda* files
  in the *data* directory and I removed the *ne_10m_glaciated_areas.RDS*
  and *RGT_cycle_14.RDS* files from the *inst* directory
- I’ve added the *verify_RGTs()* function
- I modified / updated the Vignettes, Example sections and the JOSS
  paper taking into account all previously mentioned changes
- I updated the README.md file
- I modified all files of the R package to make the ICESat-2 naming
  consistent (see issue <https://github.com/mlampros/IceSat2R/issues/8>)
- I’ve modified the “IceSat-2_Atlas_products.Rmd” Vignette files (.html
  and .pdf versions) to fix an issue related to the “vertical”
  Coordinate Reference System (CRS) of the Copernicus DEM (see issue:
  <https://github.com/mlampros/IceSat2R/issues/7>)
- I fixed a bug in the *time_specific_orbits()* function, as there was a
  case where only ‘RGT’ and ‘Date_time’ was returned, so I had to
  include the other 2 columns (‘DOY’, ‘Cycle’) by using NA’s
- I modified and added a test case for the *time_specific_orbits()*
  function to catch an error case related to [issue
  9](https://github.com/mlampros/IceSat2R/issues/9)

## IceSat2R 1.0.1

CRAN release: 2022-03-05

- I’ve added the *‘IceSat2R.R’* file with required dependencies
- I’ve added an exception in the *time_specific_orbits()* function to
  remove internally processed sub-lists that do not have a ‘description’
  (I expect that all ‘.kml’ file sublists are of type ‘POINT’)
- I’ve fixed a few minor issues in the vignettes
- I’ve added the *‘available_nominal_orbits()’*, *‘vsi_kml_from_zip()’*,
  *‘vsi_nominal_orbits_wkt()’*, *‘vsi_time_specific_orbits_wkt()’* and
  *‘latest_orbits()’* functions
- I’ve added the *‘IceSat-2_Virtual_File_System_Orbits_PDF.Rmd’* third
  vignette

## IceSat2R 1.0.0

CRAN release: 2022-02-07
