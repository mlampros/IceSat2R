utils::globalVariables(c(
  "i", # for the foreach for-loop
  "Type"
)) # for the Type column when I use the base R subset() function


#' Extraction of the url from the Technical Specification Website
#'
#' This function allows the user to view the latest 'Nominal' and 'Time Specfic' orbit metadata (Url, Reference Ground Track Names, Dates and Types)
#'
#' @param technical_specs_url a character string specifying the technical specs website
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return a 'data.table' object
#'
#' @references
#'
#' https://icesat-2.gsfc.nasa.gov/science/specs
#'
#' @importFrom rvest read_html html_elements
#' @importFrom data.table data.table
#' @importFrom lubridate ymd
#' @import magrittr
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' require(IceSat2R)
#'
#' orbs <- latest_orbits(verbose = TRUE)
#' orbs
#' }
latest_orbits <- function(technical_specs_url = "https://icesat-2.gsfc.nasa.gov/science/specs",
                          verbose = FALSE) {
  if (verbose) {
    t_start <- proc.time()
    cat("Access the data of the technical specs website ...\n")
  }

  pg <- rvest::read_html(technical_specs_url)

  if (verbose) cat("Extract the .zip files and the corresponding titles ...\n")
  url_zipfiles <- pg %>%
    rvest::html_elements("a[href$='.zip']") %>% # see: https://stackoverflow.com/a/48146333
    as.character()
  # rvest::html_text2()                               # returns only the url-titles

  if (verbose) cat("Keep the relevant data from the url's and titles ...\n")
  df_out <- lapply(seq_along(url_zipfiles), function(x) {
    item <- url_zipfiles[x]
    item <- gsub(pattern = '<a href=\"', replacement = "", x = item)
    item <- gsub(pattern = "</a>", replacement = "", x = item)

    idx_str <- which(gregexpr(pattern = "<strong>", text = item) != -1)
    if (length(idx_str) > 0) {
      item <- gsub(pattern = "<strong>", replacement = "", x = item)
      item <- gsub(pattern = "</strong>", replacement = "", x = item)
    }

    item <- strsplit(x = item, split = '[\">]')[[1]]
    item <- item[item != ""]
    item <- trimws(x = item, which = "both")
    item
  })

  df_out <- do.call(rbind, df_out)

  if (verbose) cat("Process the nominal and time specific orbits separately ...\n")
  idx_time_spec <- which(gregexpr(pattern = "^Cycle", text = df_out[, 2]) != -1)
  nominal_orbits <- df_out[-idx_time_spec, ]
  time_specific <- df_out[idx_time_spec, ]

  if (verbose) cat("Adjust the Dates of the time specific orbits ...\n")
  dates_spec <- as.vector(unlist(lapply(strsplit(x = time_specific[, 2], split = ":"), function(x) trimws(x[2], which = "both"))))
  cycles_spec <- as.vector(unlist(lapply(strsplit(x = time_specific[, 2], split = ":"), function(x) trimws(x[1], which = "both"))))
  cycles_spec <- gsub(pattern = " ", replacement = "_", x = cycles_spec)

  dates_spec <- gsub("[(),]", "", dates_spec) %>%
    strsplit(split = "-") %>%
    lapply(function(x) trimws(x, which = "both")) %>%
    lapply(function(x) {
      y <- strsplit(x, split = " ")
      y1 <- y[[1]]
      y2 <- y[[2]]
      if (length(y2) != 3) stop("The second sublist must consist of 3 items!", call. = F)
      if (length(y1) == 2) {
        y1 <- c(y1, y2[3])
      }
      y1 <- paste(c(y1[3], y1[1], y1[2]), collapse = "-")
      y2 <- paste(c(y2[3], y2[1], y2[2]), collapse = "-")
      c(as.character(lubridate::ymd(y1)), as.character(lubridate::ymd(y2)))
    })

  any_nas <- as.vector(unlist(lapply(dates_spec, function(x) any(is.na(x)))))
  if (any(any_nas)) stop("The conversion to dates returned missing values!", call. = F)

  dates_spec <- do.call(rbind, dates_spec)

  if (verbose) cat("Create the nominal orbits data.table ...\n")
  nominal_orbits <- data.table::data.table(nominal_orbits, stringsAsFactors = F)
  colnames(nominal_orbits) <- c("Url", "RGT")
  nominal_orbits$Date_from <- NA_character_
  nominal_orbits$Date_to <- NA_character_
  nominal_orbits$Type <- "Nominal"

  if (verbose) cat("Create the time specific orbits data.table ...\n")
  time_specific <- data.table::data.table(time_specific[, 1, drop = F], stringsAsFactors = F)
  colnames(time_specific) <- "Url"
  time_specific$RGT <- trimws(gsub(pattern = ".zip", "", basename(path = time_specific$Url)), which = "both")
  time_specific$Date_from <- dates_spec[, 1]
  time_specific$Date_to <- dates_spec[, 2]
  time_specific$Type <- "Time_Specific"

  if (verbose) cat("Return a single data.table ...\n")
  res_both <- rbind(nominal_orbits, time_specific)
  if (verbose) compute_elapsed_time(time_start = t_start)

  return(res_both)
}


#' Orbits of the technical specs website or, if it can not be read, of the orbits table of the package
#'
#' @param technical_specs_url a character string specifying the technical specs website
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return a 'data.table' object with the columns of the 'latest_orbits()' function. If the orbits table of the package is used, a message gives the reason and the last date of the table, independent of the 'verbose' parameter
#'
#' @importFrom glue glue
#' @importFrom data.table fread
#'
#' @keywords internal
latest_or_bundled_orbits <- function(technical_specs_url, verbose = FALSE) {
  tryCatch(latest_orbits(technical_specs_url = technical_specs_url, verbose = verbose), error = function(e) {
    orbits <- data.table::fread(file = system.file("data_files", "technical_specs_urls.csv", package = "IceSat2R"), stringsAsFactors = F, header = T)
    last_date <- max(as.Date(orbits$Date_to), na.rm = TRUE)
    message(glue::glue("The orbits could not be read from '{technical_specs_url}' ({conditionMessage(e)}). The orbits table of the IceSat2R package is used, which ends on {last_date} and might be outdated!"))
    orbits
  })
}


#' Nominal mission orbits
#'
#' This function allows the user to view the nominal orbits (all or a selection)
#'
#' @param orbit_area either NULL or a character string specifying the earth partition to use, it can be one of 'antarctic', 'arctic', 'western_hemisphere' and 'eastern_hemisphere'
#' @param technical_specs_url a character string specifying the technical specs website. If it can not be read, the orbits table of the package is used and a message gives the reason and the last date of this table
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return a list object with the available nominal orbits
#'
#' @importFrom glue glue
#'
#' @references
#'
#' https://icesat-2.gsfc.nasa.gov/science/specs
#'
#' @export
#'
#' @examples
#'
#' require(IceSat2R)
#'
#' # .............................
#' # all available nominal orbits
#' # .............................
#'
#' nomin_orb <- available_nominal_orbits(verbose = TRUE)
#' nomin_orb
#'
#' # ........................
#' # specific nominal orbits
#' # ........................
#'
#' nomin_orb <- available_nominal_orbits(
#'   orbit_area = "arctic",
#'   verbose = TRUE
#' )
#' nomin_orb
#'
available_nominal_orbits <- function(orbit_area = NULL,
                                     technical_specs_url = "https://icesat-2.gsfc.nasa.gov/science/specs",
                                     verbose = FALSE) {
  if (verbose) cat(glue::glue("The available Icesat-2 orbits will be red from '{technical_specs_url}' ..."), "\n")
  avail_urls <- latest_or_bundled_orbits(technical_specs_url = technical_specs_url, verbose = verbose)

  nom_orb <- subset(avail_urls, Type == "Nominal")

  rgts <- as.vector(unlist(lapply(strsplit(x = nom_orb$RGT, split = " "), function(x) {
    if (length(x) == 2) {
      x <- x[1]
    } else {
      x <- x[1:2]
    }
    x <- paste(x, collapse = "_")
    tolower(x)
  })))

  nom_orb$RGT <- rgts
  intern_orbits <- list()
  for (i in 1:nrow(nom_orb)) {
    intern_orbits[[nom_orb$RGT[i]]] <- nom_orb$Url[i]
  }

  if (!is.null(orbit_area)) {
    if (!all(orbit_area %in% names(intern_orbits))) stop(glue::glue("The 'orbit_area' parameter can be one of {paste(rgts, collapse = ', ')}!"), call. = F)
    intern_orbits <- intern_orbits[orbit_area]
  }

  return(intern_orbits)
}



#' Overall Mission Orbits
#'
#' This function allows the user to view information of the nominal mission orbits and beam locations: "The processed files have 7 tracks per
#' orbit: one for each of the six beams of ICESat-2, and the seventh for the Reference Ground Track (RGT). The RGT is an imaginary line
#' through the six-beam pattern that is handy for getting a sense of where the orbits fall on Earth, and which the mission uses to point the
#' observatory. However, the six tracks for the six beams are our best estimate of where the beams will actually fall on Earth's surface."
#'
#' @param orbit_area a character string specifying the nominal mission orbits and beam locations. It can be one of 'antarctic', 'arctic', 'western_hemisphere' or 'eastern_hemisphere'
#' @param download_method a character string specifying the download method. Corresponds to the 'method' parameter of the 'utils::download.file()' function. Can be one of 'internal', 'wininet' (Windows only), 'libcurl', 'wget', 'curl' or 'auto'
#' @param threads an integer that specifies the number of threads to use in parallel when processing the data
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return an 'sf' object of multiple tracks (see the 'LAYER' column of the output object)
#'
#' @references
#'
#' https://icesat-2.gsfc.nasa.gov/science/specs
#'
#' @importFrom glue glue
#' @importFrom utils download.file unzip
#' @importFrom tools file_ext
#' @importFrom doParallel registerDoParallel
#' @importFrom sf st_layers st_read st_as_sf st_zm
#' @importFrom data.table rbindlist
#' @import foreach
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' require(IceSat2R)
#'
#' res_orb <- overall_mission_orbits(
#'   orbit_area = "antarctic",
#'   download_method = "curl",
#'   threads = 1,
#'   verbose = TRUE
#' )
#' str(res_orb)
#' }
overall_mission_orbits <- function(orbit_area,
                                   download_method = "curl",
                                   threads = 1,
                                   verbose = FALSE) {
  if (verbose) {
    t_start <- t_downl <- proc.time()
  }

  orbits <- available_nominal_orbits(orbit_area = orbit_area, verbose = verbose)

  tmp_orbit_file <- tempfile(fileext = ".zip")
  if (verbose) cat(glue::glue("The orbits of '{orbit_area}' will be downloaded (temporarily) in the '{tmp_orbit_file}' file ..."), "\n")

  downl_u <- download_file(
    url = orbits[[orbit_area]],
    destfile = tmp_orbit_file,
    download_method = download_method,
    verbose = verbose
  )

  tmp_orbits_dir <- file.path(tempdir(), glue::glue("orbits_{orbit_area}")) # create a second directory inside the temporary directory to extract the .zip file
  if (!dir.exists(tmp_orbits_dir)) dir.create(tmp_orbits_dir)

  if (verbose) cat(glue::glue("The downloaded .zip file will be extracted in the '{tmp_orbits_dir}' directory ..."), "\n")
  utils::unzip(zipfile = tmp_orbit_file, exdir = tmp_orbits_dir, junkpaths = T)

  lst_kmz <- list.files(path = tmp_orbits_dir, full.names = F, pattern = ".kmz")
  LEN <- length(lst_kmz)
  if (LEN == 0) stop(glue::glue("The directory '{tmp_orbits_dir}' does not include any .kmz files!"), call. = F)
  EXT <- unique(tools::file_ext(lst_kmz))[1]

  if (verbose) {
    cat(glue::glue("Download and unzip the {LEN} '.{EXT}' files: "))
    compute_elapsed_time(time_start = t_downl)
    t_proc <- proc.time()
    cat(glue::glue("An 'sf' object will be created from the {LEN} .kmz files."), "\n")
  }

  if (threads > 1 & LEN > 1) {
    if (verbose) cat(glue::glue("Parallel processing of {LEN} '.{EXT}' files using  {threads}  threads starts ..."), "\n")

    if (.Platform$OS.type == "unix") {
      doParallel::registerDoParallel(cores = threads)
    }

    if (.Platform$OS.type == "windows") {
      cl <- parallel::makePSOCKcluster(threads)
      doParallel::registerDoParallel(cl = cl) # compared to unix, ".. if not specified, on Windows a three worker cluster is created and used .." [ see also: https://stackoverflow.com/a/45122448/8302386 ]
    }

    res_out <- foreach::foreach(i = 1:LEN) %dopar% { # parallelize the 'OUTER' loop because I have few layers
      FILE <- lst_kmz[i]
      iter_file <- file.path(tmp_orbits_dir, FILE)
      lrs <- sf::st_layers(dsn = iter_file) # fist get the layers
      NAMS <- lrs$name
      if (length(NAMS) == 0) stop(glue::glue("The file '{FILE}' does not include any layers!"), call. = F)
      nam_file <- gsub(".kmz", "", FILE)
      sf_objs <- list()

      for (LAYER in NAMS) {
        lr_dat <- sf::st_read(dsn = iter_file, layer = LAYER, quiet = T)
        nam_layer <- gsub(".kml", "", LAYER)
        lr_dat$LAYER <- rep(nam_layer, nrow = lr_dat)
        sf_objs[[glue::glue("{nam_file}_{nam_layer}")]] <- lr_dat
      }

      sf_objs
    }

    res_out <- unlist(res_out, recursive = F) # in case of nested lists return a single list object removing sublists
  } else {
    if (verbose) cat(glue::glue("A single thread will be used to process the '.{EXT}' files ..."), "\n")
    res_out <- list()

    for (FILE in lst_kmz) {
      iter_file <- file.path(tmp_orbits_dir, FILE)
      lrs <- sf::st_layers(dsn = iter_file)
      NAMS <- lrs$name
      if (length(NAMS) == 0) stop(glue::glue("The file '{FILE}' does not include any layers!"), call. = F)

      nam_file <- gsub(".kmz", "", FILE)

      for (LAYER in NAMS) {
        if (verbose) cat(glue::glue("File '{FILE}' and Layer '{LAYER}' will be processed ..."), "\n")
        lr_dat <- sf::st_read(dsn = iter_file, layer = LAYER, quiet = T)
        nam_layer <- gsub(".kml", "", LAYER)
        lr_dat$LAYER <- rep(nam_layer, nrow = lr_dat)
        res_out[[glue::glue("{nam_file}_{nam_layer}")]] <- lr_dat
      }
    }
  }

  if (verbose) {
    cat(glue::glue("Processing of the {LEN} '.{EXT}' files: "))
    compute_elapsed_time(time_start = t_proc)
  }

  if (verbose) cat("The temproary files will be removed ...\n")
  for (tmp_file in lst_kmz) { # remove the .kmz files
    pth_kmz <- file.path(tmp_orbits_dir, tmp_file)
    if (file.exists(pth_kmz)) file.remove(pth_kmz)
  }
  if (file.exists(tmp_orbit_file)) file.remove(tmp_orbit_file) # remove the .zip file

  if (verbose) cat(glue::glue("Create a single 'sf' object from the {length(res_out)} sublists and drop the Z dimension ..."), "\n")
  res_out <- sf::st_as_sf(data.table::rbindlist(res_out))
  res_out <- sf::st_zm(x = res_out, drop = T) # drop the Z dimension

  if (verbose) {
    cat("Total ")
    compute_elapsed_time(time_start = t_start)
  }
  return(res_out)
}



#' Reference Ground Tracks (RGTs)
#'
#' This function returns the url's of all Reference Ground Track (RGT) cycles. Moreover, it returns the dates that belong to each RGT cycle and the names of the RGT cycles.
#'
#' @param only_cycle_names a boolean. If TRUE then only the RGT (Reference Ground Track) cycle names will be returned. Otherwise all orbit files, dates and cycle names.
#' @param technical_specs_url a character string specifying the technical specs website. If it can not be read, the orbits table of the package is used and a message gives the reason and the last date of this table
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return a list object with the available orbit files, dates and cycle names
#'
#' @importFrom glue glue
#'
#' @references
#'
#' https://icesat-2.gsfc.nasa.gov/science/specs
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' require(IceSat2R)
#'
#' # .................................................
#' # all available orbit files, dates and cycle names
#' # .................................................
#'
#' avail_dat <- available_RGTs(
#'   only_cycle_names = FALSE,
#'   verbose = TRUE
#' )
#' avail_dat
#'
#' # .............................
#' # receive only the cycle names
#' # .............................
#'
#' avail_cycles <- available_RGTs(
#'   only_cycle_names = TRUE,
#'   verbose = TRUE
#' )
#' avail_cycles
#' }
available_RGTs <- function(only_cycle_names = FALSE,
                           technical_specs_url = "https://icesat-2.gsfc.nasa.gov/science/specs",
                           verbose = FALSE) {
  if (verbose) cat(glue::glue("The available Icesat-2 orbits will be red from '{technical_specs_url}' ..."), "\n")
  avail_urls <- latest_or_bundled_orbits(technical_specs_url = technical_specs_url, verbose = verbose)

  time_spec <- subset(avail_urls, Type == "Time_Specific")
  time_spec$Date_from <- as.Date(time_spec$Date_from)
  time_spec$Date_to <- as.Date(time_spec$Date_to)
  time_spec <- time_spec[order(time_spec$Date_from, decreasing = F), ] # sort by date to have the RGT-cycles ordered in increasing order

  orbit_files <- orbit_dates <- list()

  for (i in 1:nrow(time_spec)) {
    nam_i <- glue::glue("RGT_cycle_{i}")
    orbit_files[[nam_i]] <- time_spec$Url[i]
    orbit_dates[[nam_i]] <- seq(from = time_spec$Date_from[i], to = time_spec$Date_to[i], by = "1 day")
  }

  orb_nams <- names(orbit_files)

  if (only_cycle_names) {
    return(orb_nams)
  } else {
    return(list(
      orbit_files = orbit_files,
      orbit_dates = orbit_dates,
      names_cycles = orb_nams
    ))
  }
}



#' Revisit Time Reference Ground Tracks and Dates
#'
#' This function shows the information of the 'available_RGTs' function and additionally it returns the .zip (kmz files) of all laser
#' tracks over each 91-day repeat period (revisit time). Note that the locations and times are estimates, but should be correct to
#' within a few minutes in time and better than 100m in the predicted locations.
#'
#' @param RGT_cycle either NULL or a character string specifying a single RGT (Reference Ground Track) as determined by the output of the 'available_RGTs(only_cycle_names = TRUE)' function. If NULL then all available Data will be returned.
#' @param complete_date_sequence a boolean. If TRUE a complete sequence of Dates will be returned, otherwise only the 'minimum' and 'maximum' Dates.
#'
#' @return a list object with the available orbit files, dates and date sequence lengths
#'
#' @details
#'
#' ICESat-2 was in safe-hold from June 26 through July 9, 2019. ATLAS was off during this time, so data was not collected or pointed to the reference ground track.
#'
#' @references
#'
#' https://icesat-2.gsfc.nasa.gov/science/specs
#'
#' @importFrom glue glue
#'
#' @export
#'
#' @examples
#'
#' require(IceSat2R)
#'
#' # .......................................................
#' # receive all orbit files, dates and length of sequences
#' # .......................................................
#'
#' rev_all <- revisit_time_RGTs(RGT_cycle = NULL, complete_date_sequence = TRUE)
#' rev_all
#'
#' # ...................................................
#' # observe and choose one of the available RGT-cycles
#' # ...................................................
#'
#' avail_cycles <- available_RGTs(
#'   only_cycle_names = TRUE,
#'   verbose = TRUE
#' )
#' avail_cycles
#'
#' # .....................................
#' # receive results for a specific cycle
#' # .....................................
#'
#' rev_cycle <- revisit_time_RGTs(RGT_cycle = "RGT_cycle_1", complete_date_sequence = FALSE)
#' rev_cycle
revisit_time_RGTs <- function(RGT_cycle = NULL,
                              complete_date_sequence = FALSE) {
  avail_rgts <- available_RGTs(only_cycle_names = FALSE)
  orbit_files <- avail_rgts$orbit_files
  orbit_dates <- avail_rgts$orbit_dates
  orb_nams <- names(orbit_files)

  if (!is.null(RGT_cycle)) {
    if (!RGT_cycle %in% orb_nams) {
      quote_nams <- as.vector(sapply(orb_nams, function(x) glue::glue("'{x}'")))
      concat_nams <- paste(quote_nams, collapse = ", ")
      stop(glue::glue("Available cycles are the following: {concat_nams}"), call. = F)
    }

    orbit_files <- orbit_files[[RGT_cycle]]
    orbit_dates <- orbit_dates[[RGT_cycle]]
    LEN_seq <- length(orbit_dates)

    if (!complete_date_sequence) {
      orbit_dates <- c(min(orbit_dates), max(orbit_dates))
    }
  } else {
    LEN_seq <- lapply(orbit_dates, function(x) length(x))

    if (!complete_date_sequence) {
      orbit_dates <- lapply(orbit_dates, function(x) {
        c(min(x), max(x))
      })
    }
  }

  return(list(
    orbit_files = orbit_files,
    orbit_dates = orbit_dates,
    length_dates = LEN_seq
  ))
}



#' Read all layers of a time specific orbits .kml file
#'
#' @param kml_file a character string specifying the path (or the virtual path) of the .kml file
#' @param wkt_filter either NULL, or a Well Known Text (WKT) character string to restrict the features to an area of interest
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @return an 'sf' object with the features that have a description (the points of the track), in the order of the layers
#'
#' @keywords internal
#' @noRd

read_orbit_kml <- function(kml_file, wkt_filter = NULL, verbose = FALSE) {
  NAMS <- sf::st_layers(dsn = kml_file)$name
  if (length(NAMS) == 0) stop(glue::glue("The file '{basename(kml_file)}' does not include any layers!"), call. = F)

  # every point is a separate layer: a single query reads all of them by parsing the file once
  NAMS <- gsub("\"", "\\\"", NAMS, fixed = TRUE)
  sql_query <- paste0("SELECT * FROM \"", NAMS, "\"", collapse = " UNION ALL ")
  dat <- sf::st_read(dsn = kml_file, query = sql_query, wkt_filter = if (is.null(wkt_filter)) character(0) else wkt_filter, quiet = TRUE)
  sf::st_geometry(dat) <- "geometry" # the name that a layer has if it is read without a query

  idx_descr <- which(tolower(colnames(dat)) == "description") # "Description" on Macintosh (osx), see: https://github.com/mlampros/IceSat2R/issues/9#issuecomment-1152020607
  if (length(idx_descr) == 0) stop("The 'D(d)escription' column must exist in the data!", call. = F)
  colnames(dat)[idx_descr[1]] <- "description"

  # features without a description are not points of the track (normally a single "sfc_LINESTRING" per file)
  descr_invalid <- is.na(dat$description) | dat$description == ""
  if (verbose & any(descr_invalid)) message(glue::glue("{sum(descr_invalid)} feature(s) without a valid 'description' will be removed!"))
  dat[!descr_invalid, ]
}


#' Replace the 'description' column of the time specific orbits with the 'RGT', 'Date_time', 'day_of_year' and 'cycle' columns
#'
#' The items of a description are separated by a newline or by a space, for instance "RGT 1264 16-Dec-2020 00:01:00 DOY 351 Cycle 9". The time
#' is missing if it is exactly midnight, and the files of the RGT cycle 1 do not include the day of the year ('DOY') and the cycle.
#'
#' @param sf_obj an 'sf' object, as returned by the 'read_orbit_kml()' function
#' @return the input 'sf' object with the new columns, where 'Date_time' is of type 'POSIXct' (UTC)
#'
#' @keywords internal
#' @noRd

add_orbit_columns <- function(sf_obj) {
  descr <- as.character(sf_obj$description)
  extract_item <- function(pattern) {
    idx <- regexpr(pattern = pattern, text = descr, perl = TRUE)
    res <- rep(NA_character_, length(descr))
    res[idx != -1] <- regmatches(descr, idx)
    res
  }

  RGT <- as.integer(extract_item("RGT\\s+\\K\\d+"))
  dates <- extract_item("\\d{1,2}-[A-Za-z]{3}-\\d{4}")
  times <- extract_item("\\d{1,2}:\\d{2}:\\d{2}")
  times[!grepl(":", descr, fixed = TRUE)] <- "00:00:00" # midnight

  # the month names are always in English, therefore "%b" might not work for a specific system locale
  months <- match(tolower(gsub("[^A-Za-z]", "", dates)), tolower(month.abb))
  Date_time <- as.POSIXct(paste(sub("-.*", "", dates), months, sub(".*-", "", dates), times), format = "%d %m %Y %H:%M:%S", tz = "UTC")

  idx_na <- which(is.na(RGT) | is.na(Date_time))
  if (length(idx_na) > 0) stop(glue::glue("The RGT, the date or the time could not be read from the description '{descr[idx_na[1]]}'!"), call. = F)

  sf_obj$description <- NULL
  sf_obj$RGT <- RGT
  sf_obj$Date_time <- Date_time
  sf_obj$day_of_year <- as.integer(extract_item("DOY\\s+\\K\\d+"))
  sf_obj$cycle <- as.integer(extract_item("Cycle\\s+\\K\\d+"))
  sf_obj
}



#' Time Specific Orbits
#'
#' This function shows the reference ground track time and locations for specific date ranges. "Updated KML files have been posted to the 'tech-specs'
#' website (see the 'references' section for more details) containing individual files for each Reference Ground Track (RGT) with a date and time stamp
#' posted every 420 kilometers along-track (roughly 1 minute of flight time in between each point). The first RGT is 234; this is where the time series
#' begins. The date of each RGT is in the file name, so the user can easily ascertain where and when ICESat-2 will be on a particular day."
#'
#' @param date_from either NULL or a character string specifying the start date in the format 'yyyy-MM-dd' (such as '2020-01-01'). If this parameter is NULL then the 'RGT_cycle' parameter must be specified
#' @param date_to either NULL or a character string specifying the end date in the format 'yyyy-MM-dd' (such as '2020-01-01'). If this parameter is NULL then the 'RGT_cycle' parameter must be specified
#' @param RGT_cycle a character vector specifying the RGT (Reference Ground Track) cycle(s) (the specific revisit times of ICESAT-2). This parameter can be greater or equal to 1 with a maximum 'RGT-cycle' names as determined by the output of the 'available_RGTs(only_cycle_names = TRUE)' function. The processing of a single 'RGT-cycle' might take approximately 1 minute utilizing 4 threads (in parallel), in addition to the download of the .zip file (approximately 150 MB).
#' @param download_method a character string specifying the download method. Corresponds to the 'method' parameter of the 'utils::download.file()' function. Can be one of 'internal', 'wininet' (Windows only), 'libcurl', 'wget', 'curl' or 'auto'
#' @param threads an integer that specifies the number of threads to use in parallel when processing the data (each thread processes different files)
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return an 'sf' object that will include one or more Reference Ground Tracks  (see the 'RGT' column of the output object). The 'Date_time' column is of type 'POSIXct' (UTC). The 'day_of_year' and 'cycle' columns are NA for the RGT cycle 1, because its files do not include them
#'
#' @references
#'
#' https://icesat-2.gsfc.nasa.gov/science/specs
#'
#' @importFrom glue glue
#' @importFrom utils download.file unzip flush.console
#' @importFrom doParallel registerDoParallel
#' @importFrom sf st_layers st_read st_as_sf st_zm
#' @importFrom data.table setDT rbindlist data.table
#' @import foreach
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' require(IceSat2R)
#'
#' # ................................................
#' # RGTs (Reference Ground Tracks) for a single day
#' # ................................................
#'
#' res_rgt_one <- time_specific_orbits(
#'   date_from = "2019-06-01",
#'   date_to = "2019-06-01",
#'   download_method = "curl",
#'   threads = 1,
#'   verbose = TRUE
#' )
#' str(res_rgt_one)
#'
#' # ..........................................................
#' # RGTs (Reference Ground Tracks) for a specific time period
#' # ..........................................................
#'
#' res_rgt_many <- time_specific_orbits(
#'   date_from = "2019-06-01",
#'   date_to = "2019-06-03",
#'   download_method = "curl",
#'   threads = 1,
#'   verbose = TRUE
#' )
#' str(res_rgt_many)
#'
#'
#' # .........................................................
#' # processing more than one RGTs for a specified date range
#' # .........................................................
#'
#' res_rgt_inters <- time_specific_orbits(
#'   date_from = "2021-03-23",
#'   date_to = "2021-03-26",
#'   download_method = "curl",
#'   threads = 1,
#'   verbose = TRUE
#' )
#' str(res_rgt_inters)
#'
#' table(res_rgt_inters$cycle)
#' table(res_rgt_inters$day_of_year)
#' table(res_rgt_inters$RGT)
#'
#' # ...............................................................
#' # RGTs (Reference Ground Tracks) for a selected 'cycle'
#' # Observe the available RGT-cycles and use all available threads
#' # ...............................................................
#'
#' avail_cycles <- available_RGTs(
#'   only_cycle_names = TRUE,
#'   verbose = TRUE
#' )
#' avail_cycles
#'
#' choose_cycle <- avail_cycles[3]
#'
#' res_rgt_many <- time_specific_orbits(
#'   RGT_cycle = choose_cycle,
#'   download_method = "curl",
#'   threads = parallel::detectCores(),
#'   verbose = TRUE
#' )
#' }
time_specific_orbits <- function(date_from = NULL,
                                 date_to = NULL,
                                 RGT_cycle = NULL,
                                 download_method = "curl",
                                 threads = 1,
                                 verbose = FALSE) {
  if (verbose) t_start <- proc.time()
  if (all(c(!is.null(date_from), !is.null(date_to), !is.null(RGT_cycle)))) stop("You have to specify either an RGT cycle ('RGT_cycle' parameter) or the 'date_from' and 'date_to' parameters!", call. = F)

  avail_rgts <- available_RGTs(only_cycle_names = FALSE, verbose = verbose)
  orbit_files <- avail_rgts$orbit_files
  orbit_dates <- avail_rgts$orbit_dates
  cycle_names <- avail_rgts$names_cycles

  rgt_cycle_null <- is.null(RGT_cycle)

  if (rgt_cycle_null) {
    if (any(c(is.null(date_from), is.null(date_to)))) {
      stop("If the 'RGT_cycle' parameter is NULL then both 'date_from' and 'date_to' must be specified!", call. = F)
    } else {
      orbit_dates <- lapply(seq_along(cycle_names), function(x) {
        iter_lst <- list(date = orbit_dates[[x]])
        iter_dates <- data.table::setDT(iter_lst)
        iter_dates$cycle <- rep(cycle_names[x], nrow(iter_dates))
        iter_dates
      })

      orbit_dates <- data.table::rbindlist(orbit_dates)
      orbit_dates <- orbit_dates[order(orbit_dates$date, decreasing = F), ]

      complete_dates <- seq(from = orbit_dates$date[1], to = orbit_dates$date[length(orbit_dates$date)], by = "1 day")
      complete_dates <- data.table::setDT(list(date = complete_dates))
      orbit_dates <- merge(orbit_dates, complete_dates, by = "date", all = T)
      orbit_dates <- orbit_dates[order(orbit_dates$date, decreasing = F), ]
      if (verbose) cat(glue::glue("ICESAT-2 orbits: 'Earliest-Date' is '{orbit_dates$date[1]}'  'Latest-Date' is '{orbit_dates$date[length(orbit_dates$date)]}'"), "\n")

      if (!inherits(date_from, "Date")) date_from <- as.Date(date_from)
      if (!inherits(date_to, "Date")) date_to <- as.Date(date_to)
      if (date_from > date_to) stop("The 'date_from' parameter must not be greater than the 'date_to' parameter!", call. = F)

      idx_select <- which(orbit_dates$date >= date_from & orbit_dates$date <= date_to)
      if (length(idx_select) > 0) {
        orbit_dates <- orbit_dates[idx_select, , drop = F]

        idx_missing <- which(is.na(orbit_dates$cycle))
        if (length(idx_missing) > 0) {
          message(glue::glue("There are {length(idx_missing)} missing values (NA's) in the selected Date range from '{date_from}' to '{date_to}' and will be removed (for more information consult the 'https://icesat-2.gsfc.nasa.gov/science/specs' webpage)!"))
          orbit_dates <- orbit_dates[-idx_missing, , drop = F]
          if (nrow(orbit_dates) == 0) {
            stop("After removing the missing values an empty data.table was returned! Please consult the 'https://icesat-2.gsfc.nasa.gov/science/specs' webpage for more information!", call. = F)
          }
        }
      } else {
        stop("There are no intersected Dates between the ICESAT-2 orbit files and the input 'date_from' and 'date_to' parameters!", call. = F)
      }

      RGT_cycle <- unique(orbit_dates$cycle)
    }
  }

  all_cycles <- list()

  for (CYCLE in RGT_cycle) {
    if (verbose) {
      cat("-----------------------------------------------------\n")
      cat(glue::glue("The .zip file of '{CYCLE}' will be downloaded ..."), "\n")
      cat("-----------------------------------------------------\n")
      t_downl <- proc.time()
    }

    URL_zip <- orbit_files[[CYCLE]]

    tmp_orbit_file <- tempfile(fileext = ".zip")

    downl_u <- download_file(
      url = URL_zip,
      destfile = tmp_orbit_file,
      download_method = download_method,
      verbose = verbose
    )

    tmp_orbits_dir <- file.path(tempdir(), CYCLE) # create a second directory inside the temporary directory to extract the .zip file
    if (!dir.exists(tmp_orbits_dir)) dir.create(tmp_orbits_dir)

    if (verbose) cat(glue::glue("The downloaded .zip file will be extracted in the '{tmp_orbits_dir}' directory ..."), "\n")
    utils::unzip(zipfile = tmp_orbit_file, exdir = tmp_orbits_dir, junkpaths = T)

    if (verbose) {
      cat(glue::glue("Download and unzip the {CYCLE} .zip file: "))
      compute_elapsed_time(time_start = t_downl)
    }

    lst_kmz <- list.files(path = tmp_orbits_dir, full.names = F, pattern = ".kml") # there are 2 kind of files in the directory that begin with 'IS2_RGT_...' and '._IS2_RGT_..' [ the last type beginning with dot '.' is not a regular .kml file and won't be processed ]
    LEN <- length(lst_kmz)
    if (LEN == 0) stop(glue::glue("The directory '{tmp_orbits_dir}' does not include any .kmz files!"), call. = F)

    dtbl_files <- data.table::setDT(list(files = lst_kmz))
    vec_dates_files <- trimws(as.vector(unlist(lapply(strsplit(lst_kmz, "[_.]"), function(x) x[length(x) - 1]))), which = "both")
    # vec_dates_files = as.Date(strptime(x = vec_dates_files, format = "%d-%b-%Y"))                                                   # this command might not work for specific system locale
    vec_dates_files <- as.vector(unlist(lapply(strsplit(vec_dates_files, "-"), function(x) {
      iter_month <- switch_abb(x[2])
      as.character(glue::glue("{x[3]}-{iter_month}-{x[1]}"))
    })))
    vec_dates_files <- as.Date(vec_dates_files)
    dtbl_files$date <- vec_dates_files

    if (rgt_cycle_null) {
      merg_dat <- merge(orbit_dates, dtbl_files, by = "date")

      if (nrow(merg_dat) == 0) { # make sure that after merging I have files for processing
        print(orbit_dates)
        print("------------------")
        print(dtbl_files)
        stop("There is no intersection between the orbit file dates and the downloaded .zip file .kml files!", call. = F)
      }
    } else {
      merg_dat <- dtbl_files
    }

    LEN_subset <- nrow(merg_dat)
    if (verbose) {
      cat(glue::glue("{LEN_subset} .kml files will be processed ..."), "\n")
      t_proc <- proc.time()
    }

    if (threads > 1 & LEN_subset > 1) {
      if (verbose) cat(glue::glue("Parallel processing of {LEN_subset} .kml files using  {threads}  threads starts ..."), "\n")

      if (.Platform$OS.type == "unix") {
        doParallel::registerDoParallel(cores = threads)
      }

      if (.Platform$OS.type == "windows") {
        cl <- parallel::makePSOCKcluster(threads)
        doParallel::registerDoParallel(cl = cl) # compared to unix, ".. if not specified, on Windows a three worker cluster is created and used .." [ see also: https://stackoverflow.com/a/45122448/8302386 ]
      }
    } else {
      if (verbose) cat(glue::glue("Sequential processing of {LEN_subset} .kml files using a single thread starts ..."), "\n")
    }

    read_kml <- read_orbit_kml # a local copy, so that 'foreach' exports the function to the workers

    if (threads > 1 & LEN_subset > 1) {
      sf_objs <- foreach::foreach(i = 1:LEN_subset) %dopar% {
        read_kml(file.path(tmp_orbits_dir, merg_dat$files[i]), verbose = verbose)
      }
    } else {
      sf_objs <- lapply(1:LEN_subset, function(idx) {
        if (verbose) {
          message("FILE: ", idx, "/", LEN_subset, "\r", appendLF = FALSE)
          utils::flush.console()
        }
        read_kml(file.path(tmp_orbits_dir, merg_dat$files[idx]), verbose = verbose)
      })
    }

    sf_objs <- sf::st_as_sf(data.table::rbindlist(sf_objs))

    if (verbose) cat("The 'description' column of the output data will be processed ...\n")
    sf_objs <- add_orbit_columns(sf_objs)
    sf_objs <- sf::st_zm(x = sf_objs, drop = T) # drop the Z dimension

    all_cycles[[CYCLE]] <- sf_objs

    if (verbose) cat("The temproary files will be removed ...\n")
    for (tmp_file in lst_kmz) { # remove the .kmz files
      pth_kmz <- file.path(tmp_orbits_dir, tmp_file)
      if (file.exists(pth_kmz)) file.remove(pth_kmz)
    }
    if (file.exists(tmp_orbit_file)) file.remove(tmp_orbit_file) # remove the .zip file

    if (verbose) {
      cat(glue::glue("Processing of cycle '{CYCLE}': "))
      compute_elapsed_time(time_start = t_proc)
    }
  }

  all_cycles <- sf::st_as_sf(data.table::rbindlist(all_cycles))

  if (verbose) {
    cat("Total ")
    compute_elapsed_time(time_start = t_start)
  }

  return(all_cycles)
}



#' Read a part of a remote file with an HTTP range request
#'
#' @param url a character string specifying the URL of the file
#' @param range a character string specifying the bytes, either 'first-last' (counted from 0) or '-n' for the last n bytes
#' @param max_bytes the maximum number of bytes to accept. The transfer stops if a server ignores the range and sends a bigger file
#' @return a list with the bytes (a raw vector) and the position of the first one in the file (counted from 0)
#'
#' @importFrom httr GET add_headers config timeout status_code headers content
#'
#' @keywords internal
#' @noRd

read_url_range <- function(url, range, max_bytes) {
  response <- tryCatch(
    httr::GET(
      url = url,
      httr::add_headers(Range = paste0("bytes=", range), `Accept-Encoding` = "identity"),
      httr::config(maxfilesize = max_bytes),
      httr::timeout(max(120, getOption("timeout")))
    ),
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("file size exceeded", msg, ignore.case = TRUE)) msg <- "the server does not support HTTP range requests"
      stop(msg, call. = F)
    }
  )

  status <- httr::status_code(response)
  if (!status %in% c(200, 206)) stop(glue::glue("HTTP status {status}"), call. = F)

  first <- 0 # status 200: the server sent the whole file
  if (status == 206) {
    content_range <- httr::headers(response)[["content-range"]]
    if (is.null(content_range) || !grepl("^bytes +[0-9]+-", content_range)) stop("the server did not return the position of the requested bytes", call. = F)
    first <- as.numeric(sub("^bytes +([0-9]+)-.*$", "\\1", content_range))
  }

  list(bytes = httr::content(response, as = "raw"), first = first)
}


#' List the files of a remote .zip file without downloading it
#'
#' The names are read from the central directory, which is at the end of a .zip file (see section 4.3 of the .zip file format specification).
#'
#' @param url a character string specifying the URL of the .zip file
#' @return a character vector with the names of all files and folders, in the order of the central directory
#'
#' @references
#'
#' https://pkware.cachefly.net/webdocs/casestudies/APPNOTE.TXT
#'
#' @keywords internal
#' @noRd

list_remote_zip <- function(url) {
  little_endian <- function(bytes, pos, size) sum(as.integer(bytes[pos + seq_len(size)]) * 256^(seq_len(size) - 1)) # 'pos' is counted from 0
  has_signature <- function(bytes, pos, signature) pos + 4 <= length(bytes) && identical(bytes[pos + 1:4], as.raw(signature))

  tryCatch(
    {
      # the last record has 22 bytes and a comment of at most 65535 bytes
      tail_size <- 22 + 65535
      zip_tail <- read_url_range(url, range = paste0("-", tail_size), max_bytes = tail_size)
      bytes <- zip_tail$bytes
      LEN <- length(bytes)

      end_pos <- which(bytes == as.raw(0x50)) - 1
      end_pos <- end_pos[end_pos + 22 <= LEN]
      is_end <- vapply(end_pos, function(x) has_signature(bytes, x, c(0x50, 0x4b, 0x05, 0x06)) && x + 22 + little_endian(bytes, x + 20, 2) == LEN, logical(1))
      if (!any(is_end)) stop("it is not a valid .zip file", call. = F)
      end_pos <- max(end_pos[is_end])

      num_files <- little_endian(bytes, end_pos + 10, 2)
      dir_size <- little_endian(bytes, end_pos + 12, 4)
      dir_first <- little_endian(bytes, end_pos + 16, 4)
      if (num_files == 65535 || dir_size == 2^32 - 1 || dir_first == 2^32 - 1) stop("the ZIP64 format is not supported", call. = F)
      if (num_files == 0) stop("it does not include any files", call. = F)

      if (dir_first >= zip_tail$first) {
        pos <- dir_first - zip_tail$first
      } else {
        zip_dir <- read_url_range(url, range = sprintf("%.0f-%.0f", dir_first, dir_first + dir_size - 1), max_bytes = dir_size)
        bytes <- zip_dir$bytes
        pos <- dir_first - zip_dir$first
      }

      file_names <- character(num_files)
      for (idx in seq_len(num_files)) {
        if (pos < 0 || pos + 46 > length(bytes) || !has_signature(bytes, pos, c(0x50, 0x4b, 0x01, 0x02))) stop("the list of files is not complete", call. = F)
        LEN_name <- little_endian(bytes, pos + 28, 2)
        if (pos + 46 + LEN_name > length(bytes)) stop("the list of files is not complete", call. = F)
        file_names[idx] <- rawToChar(bytes[pos + 46 + seq_len(LEN_name)])
        pos <- pos + 46 + LEN_name + little_endian(bytes, pos + 30, 2) + little_endian(bytes, pos + 32, 2)
      }

      file_names
    },
    error = function(e) {
      stop(glue::glue("The files of '{url}' can not be listed without downloading it: {conditionMessage(e)}! Set the parameter 'download_zip' to TRUE and re-run the function."), call. = F)
    }
  )
}



#' Utilizing Virtual File Systems (vsi) to extract the .kml from the .zip file
#'
#' This function returns the '.kml' and '.kmz' files in form of virtual file paths. Moreover, the user has the option to download these files.
#'
#' @param icesat_rgt_url a character string specifying the input .zip URL
#' @param download_zip a boolean. If TRUE the .zip file will be first downloaded and then the .kml files will be returned, otherwise only the list of files at the end of the .zip file will be read using HTTP range requests, without downloading the .zip file. If the server does not support range requests then the function gives an error and this parameter has to be set to TRUE.
#' @param download_method a character string specifying the download method. Corresponds to the 'method' parameter of the 'utils::download.file()' function. Can be one of 'internal', 'wininet' (Windows only), 'libcurl', 'wget', 'curl' or 'auto'
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return an one column data.table of the output files
#'
#' @references
#'
#' https://icesat-2.gsfc.nasa.gov/science/specs
#'
#' https://gdal.org/user/virtual_file_systems.html
#'
#' @importFrom glue glue
#' @importFrom utils download.file unzip
#' @importFrom tools file_ext
#' @importFrom data.table setDT
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' require(IceSat2R)
#'
#' URL <- "https://icesat-2.gsfc.nasa.gov/sites/default/files/page_files/arcticallorbits.zip"
#'
#' # ..................................
#' # without downloading the .zip file
#' # ..................................
#'
#' res_out <- vsi_kml_from_zip(
#'   icesat_rgt_url = URL,
#'   download_zip = FALSE,
#'   download_method = "curl",
#'   verbose = TRUE
#' )
#' str(res_out)
#'
#'
#' # .............................
#' # by downloading the .zip file
#' # .............................
#'
#' res_out <- vsi_kml_from_zip(
#'   icesat_rgt_url = URL,
#'   download_zip = TRUE,
#'   download_method = "curl",
#'   verbose = TRUE
#' )
#' str(res_out)
#' }
vsi_kml_from_zip <- function(icesat_rgt_url,
                             download_zip = FALSE,
                             download_method = "curl",
                             verbose = FALSE) {
  if (verbose) t_start <- proc.time()
  EXT_url <- tools::file_ext(icesat_rgt_url)
  url_pth <- as.character(glue::glue("/vsizip/vsicurl/{icesat_rgt_url}"))

  if (download_zip) {
    tmp_url_file <- tempfile(fileext = as.character(glue::glue(".{EXT_url}")))

    if (verbose) cat(glue::glue("The '{icesat_rgt_url}' file will be downloaded (temporarily) in the '{tmp_url_file}' file ..."), "\n")

    downl_u <- download_file(
      url = icesat_rgt_url,
      destfile = tmp_url_file,
      download_method = download_method,
      verbose = verbose
    )

    info_url <- utils::unzip(zipfile = tmp_url_file, list = TRUE, junkpaths = T)
    info_url <- info_url$Name
    if (length(info_url) == 0) stop(glue::glue("The 'unzip -l' command didn't returned the required .kml url paths for the input url: {icesat_rgt_url}!"), call. = F)
  } else {
    info_url <- paste0(url_pth, "/", list_remote_zip(icesat_rgt_url))
  }

  out_files <- tools::file_ext(info_url)
  tbl_files <- data.frame(table(out_files))
  tbl_files <- tbl_files[order(tbl_files$Freq, decreasing = T), ]
  type_files <- as.character(tbl_files$out_files[1])
  if (verbose) cat(glue::glue("The internal type of the .zip file is '{type_files}'"), "\n")

  idx_kml <- which(out_files == type_files)
  if (length(idx_kml) == 0) stop("The .zip file (of the specified 'icesat_rgt_url' parameter) does not include any .kml files!", call. = F)
  info_url <- info_url[idx_kml]
  info_url <- trimws(info_url, which = "both")

  macosx_idx <- which(gregexpr(pattern = "MACOSX", text = info_url) != -1)
  LEN_mc <- length(macosx_idx)
  if (LEN_mc > 0) {
    if (verbose) message(glue::glue("{LEN_mc} files will be removed because they are hidden MACOSX files!"))
    info_url <- info_url[-macosx_idx]
  }

  LEN_url <- length(info_url)
  flag_error <- F

  if (type_files == "kml") {
    if (!LEN_url %in% c(1221, 1387)) {
      flag_error <- T
      msg <- "Except for the 'IS2_RGTs_cycle4_date_time_rev2_0.zip' file which has 1221, I expect that the remaining have 1387 ground track .kml files in every cycle (every cycle consists of approximately 91 days)!"
    }
  }

  if (type_files == "kmz") {
    if (!LEN_url %in% c(7, 56)) {
      flag_error <- T
      msg <- "I expect that the 'antarcticaallorbits' and 'arcticallorbits' consist of 7 URLs ( 6 beams + 1 RGT ), whereas the 'ICESat2groundtracksWesternHem' and 'ICESat2groundtracksEasternHem' consist of 56 URLs ( 8 repeats * [6 beams + 1 RGT] )!"
    }
  }

  if (flag_error) stop(msg, call. = F)

  if (verbose) cat(glue::glue("The '{icesat_rgt_url}'  '{EXT_url}'  file includes  {LEN_url}  '{type_files}' files."), "\n")
  if (download_zip) info_url <- glue::glue("{url_pth}/{info_url}")
  info_url <- data.table::setDT(list(file = info_url))

  if (verbose) compute_elapsed_time(time_start = t_start)

  return(info_url)
}



#' Utilizing Virtual File Systems (vsi) and Well Known Text (WKT) to access the 'nominal orbits'
#'
#' @param orbit_area a character string specifying the earth partition to use, it can be one of 'antarctic', 'arctic', 'western_hemisphere' and 'eastern_hemisphere'
#' @param track a character string specifying the orbit track. Can be one of 'GT1L','GT1R','GT2L','GT2R','GT3L','GT3R' or 'GT7'
#' @param rgt_repeat an integer specifying the orbit repeat. This parameter defaults to 1 and it is relevant if a user chooses one of the 'western_hemisphere' or 'eastern_hemisphere' where there are 8 orbit repeats, whereas for the 'antarctic' and 'arctic' there is only 1 repeat
#' @param wkt_filter either NULL, or a Well Known Text (WKT) character string to allow a user to restrict to an area of interest rather than processing all data (this parameter will be used as input to the 'sf::st_read()' function)
#' @param download_zip a boolean. If TRUE the .zip file will be first downloaded and then the .kml files will be returned, otherwise only the list of files at the end of the .zip file will be read using HTTP range requests, without downloading the .zip file. If the server does not support range requests then the function gives an error and this parameter has to be set to TRUE.
#' @param download_method a character string specifying the download method. Corresponds to the 'method' parameter of the 'utils::download.file()' function. Can be one of 'internal', 'wininet' (Windows only), 'libcurl', 'wget', 'curl' or 'auto'
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return an 'sf' object
#'
#' @references
#'
#' https://icesat-2.gsfc.nasa.gov/science/specs
#'
#' https://gdal.org/user/virtual_file_systems.html
#'
#' @importFrom glue glue
#' @importFrom sf st_layers st_read st_as_sf
#' @importFrom data.table rbindlist
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' require(IceSat2R)
#' require(magrittr)
#'
#' # ......................................
#' # processing all data of the orbit area
#' # ......................................
#'
#' dat_rgt <- vsi_nominal_orbits_wkt(
#'   orbit_area = "eastern_hemisphere",
#'   track = "GT7",
#'   rgt_repeat = 1,
#'   wkt_filter = NULL,
#'   download_method = "curl",
#'   download_zip = FALSE,
#'   verbose = TRUE
#' )
#' str(dat_rgt)
#'
#'
#' # ...........................................
#' # extracting nominal orbits only for the WKT
#' # ...........................................
#'
#' WKT <- "POLYGON ((-14.765 18.979, -11.25 18.979, -11.25 21.943, -14.765 21.943, -14.765 18.979))"
#'
#' dat_rgt <- vsi_nominal_orbits_wkt(
#'   orbit_area = "western_hemisphere",
#'   track = "GT3R",
#'   rgt_repeat = 8,
#'   wkt_filter = WKT,
#'   download_method = "curl",
#'   download_zip = FALSE,
#'   verbose = TRUE
#' )
#' str(dat_rgt)
#' dat_rgt[[1]]$RGT # Reference Ground Tracks of input WKT
#'
#' # .............................
#' # Visualize the results
#' # (first compute the centroid)
#' # .............................
#'
#' wkt_sf <- sf::st_as_sfc(WKT, crs = 4326)
#' centr_wkt <- sf::st_coordinates(sf::st_centroid(wkt_sf))
#'
#' RGTs <- mapview::mapview(dat_rgt, legend = F)
#' AOI_wkt <- mapview::mapview(wkt_sf, legend = F)
#'
#' lft <- RGTs + AOI_wkt
#' lft@map %>% leaflet::setView(
#'   lng = as.numeric(centr_wkt[, "X"]),
#'   lat = as.numeric(centr_wkt[, "Y"]),
#'   zoom = 7
#' )
#' }
vsi_nominal_orbits_wkt <- function(orbit_area,
                                   track = "GT7",
                                   rgt_repeat = 1,
                                   wkt_filter = NULL,
                                   download_method = "curl",
                                   download_zip = FALSE,
                                   verbose = FALSE) {
  if (verbose) t_start <- proc.time()
  nomin_orb <- available_nominal_orbits(orbit_area = orbit_area, verbose = verbose)
  lst <- list()

  for (url_pth in nomin_orb) {
    dat_out <- vsi_kml_from_zip(
      icesat_rgt_url = url_pth,
      download_zip = download_zip,
      download_method = download_method,
      verbose = verbose
    )
    lst[[url_pth]] <- dat_out
  }

  if (verbose) cat("Data based on repeat and track will be kept ...\n")
  dat_item <- lapply(lst, function(x) {
    idx <- which(gregexpr(pattern = as.character(glue::glue("repeat{rgt_repeat}_{track}")), text = x$file) != -1)
    if (length(idx) > 0) {
      x[idx, , drop = F]
    } else {
      NULL
    }
  })

  all_null <- all(as.vector(unlist(lapply(dat_item, function(x) is.null(x)))))
  if (all_null) stop("The specified parameter setting (track, rgt_repeat) returned only NULL objects! Be aware: for the 'western_hemisphere' or 'eastern_hemisphere' there is max. 8 repeats, whereas for the 'antarctic' and 'arctic' is only 1 repeat!", call. = F)

  dat_item <- data.table::rbindlist(dat_item)
  NROW <- nrow(dat_item)

  if (verbose) cat("Data based on repeat and track will be kept ...\n")
  sublists <- lapply(1:NROW, function(idx_row) {
    if (verbose) cat(glue::glue("The file '{basename(dat_item$file[idx_row])}' will be processed ..."), "\n")
    lrs <- sf::st_layers(dsn = dat_item$file[idx_row])

    NAMS <- lrs$name
    if (length(NAMS) == 0) stop(glue::glue("The '{dat_item$file[idx_row]}' does not include any layers!"), call. = F)
    LEN_nams <- length(NAMS)

    dat_all <- lapply(1:LEN_nams, function(x) {
      LAYER <- NAMS[x]
      wkt_inp <- character(0)
      if (!is.null(wkt_filter)) wkt_inp <- wkt_filter
      lr_dat <- sf::st_read(dsn = dat_item$file[idx_row], wkt_filter = wkt_inp, layer = LAYER, quiet = TRUE)
      lr_dat
    })

    dat_all <- data.table::rbindlist(dat_all)
    dat_all <- sf::st_as_sf(dat_all, crs = 4326)
    dat_all$orbit_area <- glue::glue("{rep(basename(dat_item$file[idx_row]), nrow(dat_all))}")
    dat_all <- dat_all[, c("Name", "orbit_area")]
    colnames(dat_all) <- c("RGT", "orbit_area", "geometry")
    dat_all
  })

  if (length(sublists) > 0) names(sublists) <- basename(dat_item$file)

  if (verbose) {
    cat("Total ")
    compute_elapsed_time(time_start = t_start)
  }

  return(sublists)
}



#' Utilizing Virtual File Systems (vsi) and Well Known Text (WKT) to access the 'time specific orbits'
#'
#' @param date_from a character string specifying the 'start' date in the format 'yyyy-MM-dd' (such as '2020-01-01')
#' @param date_to a character string specifying the 'end' date in the format 'yyyy-MM-dd' (such as '2020-01-01')
#' @param RGTs a character vector (consisting of one or more) Reference Ground Track (RGT). See the Examples section on how to come to these RGTs based on the "vsi_nominal_orbits_wkt()" function
#' @param wkt_filter either NULL, or a Well Known Text (WKT) character string to allow a user to restrict to an area of interest rather than processing all data. It is possible that the WKT won't intersect with any of the available time specific orbits due to the sparsity of the coordinates (the output in that case will be an empty list)
#' @param download_zip a boolean. If TRUE the .zip file will be first downloaded and then the .kml files will be returned, otherwise only the list of files at the end of the .zip file will be read using HTTP range requests, without downloading the .zip file. If the server does not support range requests then the function gives an error and this parameter has to be set to TRUE.
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return an 'sf' object with the points of the selected Reference Ground Tracks between 'date_from' and 'date_to' (both dates are included, in UTC), or an empty list if there are no such points. The 'Date_time' column is of type 'POSIXct' (UTC). The 'day_of_year' and 'cycle' columns are NA for the RGT cycle 1, because its files do not include them
#'
#' @details
#'
#' In case that this function does not return any results (empty list object) for a specified 'wkt_filter' parameter, then use a bigger Well Known Text (WKT) area. This is required because the 'time specific orbits' (points) are quite sparse.
#'
#' Moreover, set the parameter 'download_zip' to TRUE if the server does not support HTTP range requests (in that case the function gives an error).
#'
#' @references
#'
#' https://icesat-2.gsfc.nasa.gov/science/specs
#'
#' https://gdal.org/user/virtual_file_systems.html
#'
#' @importFrom glue glue
#' @importFrom sf st_layers st_read st_as_sf st_zm
#' @importFrom data.table rbindlist data.table
#' @importFrom utils flush.console
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' require(IceSat2R)
#' require(magrittr)
#'
#' # ...........................................
#' # extracting nominal orbits only for the WKT
#' # ...........................................
#'
#' WKT <- "POLYGON ((-14.765 18.979, -11.25 18.979, -11.25 21.943, -14.765 21.943, -14.765 18.979))"
#'
#' dat_rgt <- vsi_nominal_orbits_wkt(
#'   orbit_area = "western_hemisphere",
#'   track = "GT3R",
#'   rgt_repeat = 8,
#'   wkt_filter = WKT,
#'   download_method = "curl",
#'   download_zip = FALSE,
#'   verbose = TRUE
#' )
#' str(dat_rgt)
#'
#' out_rgt <- dat_rgt[[1]]$RGT
#'
#' # .........................................
#' # time specific RGTs (for a time interval)
#' # request using a single RGT cycle
#' # .........................................
#'
#' date_start <- "2020-01-01"
#' date_end <- "2020-02-01"
#'
#' orb_cyc_single <- vsi_time_specific_orbits_wkt(
#'   date_from = date_start,
#'   date_to = date_end,
#'   RGTs = out_rgt,
#'   wkt_filter = WKT,
#'   verbose = TRUE
#' )
#' str(orb_cyc_single)
#'
#' # .........................................
#' # time specific RGTs (for a time interval)
#' # request using more than one RGT cycles
#' # .........................................
#'
#' date_start <- "2019-11-01"
#' date_end <- "2020-01-01"
#'
#' orb_cyc_multi <- vsi_time_specific_orbits_wkt(
#'   date_from = date_start,
#'   date_to = date_end,
#'   RGTs = out_rgt,
#'   wkt_filter = WKT,
#'   verbose = TRUE
#' )
#' str(orb_cyc_multi)
#' table(orb_cyc_multi$cycle)
#'
#'
#' # .......................................................
#' # visualization of the output cycles (including the WKT)
#' # .......................................................
#'
#' orb_cyc_multi$cycle <- as.factor(orb_cyc_multi$cycle)
#' mp_orb <- mapview::mapview(orb_cyc_multi, legend = TRUE, zcol = "cycle")
#'
#' sf_aoi <- sf::st_as_sfc(WKT, crs = 4326)
#' mp_aoi <- mapview::mapview(sf_aoi, alpha.regions = 0.3, legend = F)
#'
#' mp_orb + mp_aoi
#' }
vsi_time_specific_orbits_wkt <- function(date_from,
                                         date_to,
                                         RGTs,
                                         wkt_filter = NULL,
                                         download_zip = FALSE,
                                         verbose = FALSE) {
  if (verbose) t_start <- proc.time()

  RGTs <- as.vector(sapply(RGTs, function(x) { # make sure to add the required digits
    if (nchar(x) == 1) {
      x <- glue::glue("000{x}")
    } else if (nchar(x) == 2) {
      x <- glue::glue("00{x}")
    } else if (nchar(x) == 3) {
      x <- glue::glue("0{x}")
    } else {
      x
    }

    as.character(x)
  }))

  avail_rgts <- available_RGTs(only_cycle_names = FALSE, verbose = verbose)
  orbit_files <- avail_rgts$orbit_files
  orbit_dates <- avail_rgts$orbit_dates

  seq_dates <- seq(from = as.Date(date_from), to = as.Date(date_to), by = "1 day")
  seq_dates_files <- c(seq_dates[1] - 1, seq_dates) # a track that started the day before 'date_from' can have points after midnight
  inters_dates <- as.vector(unlist(lapply(orbit_dates, function(x) length(intersect(x = x, y = seq_dates_files)))))

  res_lst <- list()
  idx_inters <- which(inters_dates > 0)
  LEN_inters <- length(idx_inters)

  if (LEN_inters > 0) {
    cycles_subs <- names(orbit_files)[idx_inters]
    zip_subs <- as.vector(unlist(orbit_files))[idx_inters]

    if (verbose) {
      cat(glue::glue("In total there are {LEN_inters} intersected dates for which data will be processed!"), "\n")
      cat(glue::glue("The RGT cycles from which data will be processed are: {paste(cycles_subs, collapse = ', ')}"), "\n")
    }

    for (item_cy in seq_along(zip_subs)) {
      iter_cycle <- cycles_subs[item_cy]
      if (verbose) {
        cat("-------------------------------------------------\n")
        cat(glue::glue("RGTs of cycle '{iter_cycle}' will be processed ..."), "\n")
        cat("-------------------------------------------------\n")
      }

      iter_url <- zip_subs[item_cy]
      zip_dat <- vsi_kml_from_zip(
        icesat_rgt_url = iter_url,
        download_zip = download_zip,
        download_method = "curl",
        verbose = verbose
      )
      if (nrow(zip_dat) > 0) {
        greg_expr <- as.character(glue::glue("IS2_RGT_{RGTs}"))
        rows_inters <- as.vector(unlist(sapply(greg_expr, function(x) which(gregexpr(pattern = x, text = zip_dat$file) != -1))))

        # keep the files that started on one of the dates (the first date of the file name, the files of cycle 1 have also the end date)
        file_dates <- strsplit(sub("^.*?_(\\d{1,2}-[A-Za-z]{3}-\\d{4}).*$", "\\1", basename(zip_dat$file), perl = TRUE), "-")
        file_dates <- as.Date(unlist(lapply(file_dates, function(x) if (length(x) == 3) paste(x[3], match(tolower(x[2]), tolower(month.abb)), x[1]) else NA_character_)), format = "%Y %m %d")
        rows_inters <- rows_inters[is.na(file_dates[rows_inters]) | file_dates[rows_inters] %in% seq_dates_files]
        if (length(rows_inters)) {
          zip_dat_subs <- zip_dat[rows_inters, , drop = F]
          NROW <- nrow(zip_dat_subs)

          sublists <- lapply(1:NROW, function(idx_row) {
            if (verbose) {
              message(glue::glue("{iter_cycle} FILE: "), idx_row, "/", NROW, "\r", appendLF = FALSE)
              utils::flush.console()
            }

            dat_all <- read_orbit_kml(zip_dat_subs$file[idx_row], wkt_filter = wkt_filter, verbose = verbose)
            if (nrow(dat_all) > 0) dat_all else NULL
          })

          nams_init <- basename(zip_dat_subs$file) # 'nams_init' will be modified if there are NULL sublists
          idx_null <- which(as.vector(unlist(lapply(sublists, is.null))))
          if (length(idx_null) > 0) {
            if (verbose) message(glue::glue("{length(idx_null)} out of {length(sublists)} sublists were empty and will be removed!"))
            sublists <- sublists[-idx_null]
            nams_init <- nams_init[-idx_null]
          }

          if (length(sublists) > 0) {
            names(sublists) <- nams_init
            res_lst[[iter_cycle]] <- sublists
          }
        }
      }
    }
  }

  LEN_lst <- length(res_lst)

  if (LEN_lst > 0) {
    nams_out <- names(res_lst)
    if (verbose) cat(glue::glue("In total {LEN_lst} RGT cycles will be included in the output 'sf' object ({paste(nams_out, collapse = ', ')})!"), "\n")

    res_lst <- lapply(1:LEN_lst, function(y) {
      x <- res_lst[[y]]

      if (verbose) cat(glue::glue("output of '{nams_out[y]}' will be re-formatted ..."), "\n")

      x <- data.table::rbindlist(x)
      x <- sf::st_as_sf(x, crs = 4326) # by default use 'EPSG:4326'

      if (verbose) cat("The 'description' column of the output data will be processed ...\n")
      x <- add_orbit_columns(x)
      x <- sf::st_zm(x = x, drop = T) # drop the Z dimension
      x
    })

    res_lst <- sf::st_as_sf(data.table::rbindlist(res_lst))

    # a track can cross midnight, therefore the rows have to be restricted to the dates too
    idx_dates <- which(as.Date(res_lst$Date_time, tz = "UTC") %in% seq_dates)
    if (length(idx_dates) > 0) {
      res_lst <- res_lst[idx_dates, ]
    } else {
      if (verbose) message(glue::glue("There are no points between '{date_from}' and '{date_to}' for the specified parameter setting. An empty list will be returned!"))
      res_lst <- list()
    }
  } else {
    if (verbose) message(glue::glue("The specified parameter setting returned an empty list for all {length(idx_inters)} processed cycles!"))
  }

  if (verbose) {
    cat("Total ")
    compute_elapsed_time(time_start = t_start)
  }

  return(res_lst)
}
