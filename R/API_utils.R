


#' Customized function to download files
#' 
#' @param url a character string specifying a valid url
#' @param destfile a character string specifying a valid path where the output file will be saved
#' @param download_method a character string specifying the download method to use. Can be one of 'internal', 'wininet' (Windows only), 'libcurl', 'wget', 'curl' or 'auto'. For more information see the documentation of the 'utils::download.file()' function
#' @param verbose a boolean. If TRUE then information will appear in the console
#' 
#' @importFrom withr with_options
#' @importFrom utils download.file
#' 
#' @export
#' 
#' @references 
#' 
#' https://github.com/mlverse/torchdatasets/blob/master/R/utils.R#L20
#' 
#' @examples
#' 
#' \dontrun{
#'
#' require(IceSat2R)
#' 
#' # the default timeout is 60 and we set it to 600
#' options(timeout = 600)
#' 
#' # we specify a URL and a temporary file
#' default_url = "https://icesat-2.gsfc.nasa.gov/sites/default/"
#' url_downl = glue::glue('{default_url}files/page_files/IS2RGTscycle12datetime.zip')
#' tmp_f = tempfile(fileext = '.zip')
#'
#' # then we download the file
#' downl_f = download_file(url = url_downl,
#'                         destfile = tmp_f, 
#'                         download_method = 'curl',
#'                         verbose = TRUE)
#' }

download_file = function(url, 
                         destfile, 
                         download_method,
                         verbose = FALSE) {
  
  withr::with_options(new = list(timeout = max(120, getOption("timeout"))), {
    
    utils::download.file(url = url,
                         destfile = destfile,
                         method = download_method,
                         quiet = !verbose,
                         mode = "wb")             # binary: on Windows the text mode changes the line endings and damages .zip files
  })
  
  return(destfile)
}



#' Get the data based on the API URL
#'
#' @param URL a character string specifying the API command
#' @param outputFormat a character string specifying the output format of the downloaded data. One of 'csv', 'json' or 'zip'
#' @param download_method a character string specifying the download method to use. Can be one of 'internal', 'wininet' (Windows only), 'libcurl', 'wget', 'curl' or 'auto'. For more information see the documentation of the 'utils::download.file()' function
#' @param file_path_zip either NULL or a character string specifying a valid path to the output .zip file. This parameter will normally be a valid path if the 'outputFormat' parameter is set to 'zip'. If it's NULL and the 'outputFormat' parameter is 'zip' then the downloaded '.zip' file will be converted and returned as a data.table object
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return if the 'file_path_zip' parameter is NULL it returns either a data.table (if outputFormat is 'csv') or a nested list (if outputFormat is 'json') else the file path where the .zip file is saved. In case that the 'outputFormat' is set to 'zip' and the 'file_path_zip' parameter to NULL then a data.table will be returned. If the request fails it returns NULL and a message gives the reason (an existing file in 'file_path_zip' is not modified).
#'
#' @details
#'
#' Each query is sent once. The 'download_method' parameter applies only to the 'zip' output format.
#'
#' @importFrom glue glue
#' @importFrom data.table fread
#' @importFrom httr content GET http_error
#' @importFrom utils download.file
#' @importFrom tools file_ext
#'
#' @keywords internal

get_URL_data = function(URL,
                        outputFormat = 'csv',
                        download_method = 'curl',
                        file_path_zip = NULL,
                        verbose = FALSE) {

  if (verbose) t_start = proc.time()

  if (!outputFormat %in% c('csv', 'json', 'zip')) stop("Available output formats are 'csv', 'json' or 'zip'!", call. = F)

  obj_out_flag = TRUE

  if (outputFormat == 'zip') {
    if (is.null(file_path_zip)) {
      message("The 'file_path_zip' parameter is NULL therefore the downloaded .zip file will be converted to a data.table object!")
    }
    else {
      obj_out_flag = FALSE
      ext_zip = tools::file_ext(file_path_zip)
      if (ext_zip != 'zip') stop("The extension of the 'file_path_zip' parameter must be '.zip'!", call. = F)
    }
  }

  # The response is saved in a temporary file, for 'file_path_zip' in the same folder so that it can be renamed
  tmp_file = tempfile(tmpdir = if (obj_out_flag) tempdir() else dirname(file_path_zip), fileext = glue::glue('.{outputFormat}'))
  on.exit(unlink(tmp_file), add = TRUE)

  if (outputFormat == 'zip') {

    failure = download_zip_file(URL = URL, destfile = tmp_file, download_method = download_method, verbose = verbose)
    if (!is.null(failure)) {
      message(glue::glue("The OpenAltimetry API request failed: {failure} (URL: {URL})"))
      return(NULL)
    }

    if (obj_out_flag) {
      data_out = data.table::fread(cmd = glue::glue('unzip -p {tmp_file} *.csv'), stringsAsFactors = F, header = T, verbose = F, showProgress = verbose)
    }
    else {
      file.rename(tmp_file, file_path_zip)
    }
  }
  else {

    # Error code mapping for informative messages (per CRAN graceful-failure policy)
    openaltimetry_error_codes = list(
      '400' = 'Bad request',
      '401' = 'Unauthorized',
      '404' = 'Not found',
      '500' = 'Internal error'
    )

    # Wrap the HTTP request in tryCatch to handle network/DNS/timeout errors gracefully
    query_response = tryCatch(
      httr::GET(url = URL, httr::write_disk(tmp_file)),
      error = function(e) {
        message(glue::glue("The OpenAltimetry API request failed: {conditionMessage(e)} (URL: {URL})"))
        return(NULL)
      }
    )

    # If a network error occurred, return NULL (no error thrown)
    if (is.null(query_response)) {
      return(NULL)
    }

    # Check HTTP status using httr::http_error() - fail gracefully per CRAN policy
    if (httr::http_error(query_response)) {
      status_code <- query_response$status_code
      url_error_code <- openaltimetry_error_codes[[as.character(status_code)]]
      if (is.null(url_error_code)) {
        msg <- glue::glue("The OpenAltimetry API request failed: HTTP {status_code} (URL: {URL})")
      } else {
        msg <- glue::glue("The OpenAltimetry API request failed: HTTP {status_code} - {url_error_code} (URL: {URL})")
      }
      message(msg)
      return(NULL)
    }

    if (outputFormat == 'csv') {
      data_out = data.table::fread(file = tmp_file, stringsAsFactors = F, header = T, verbose = F, showProgress = verbose)
    }
    else {
      data_out = httr::content(x = query_response, as = "parsed")
    }
  }

  if (verbose) {
    cat('\n')
    compute_elapsed_time(time_start = t_start)
  }

  if (obj_out_flag) {
    return(data_out)
  }
  else {
    return(file_path_zip)
  }
}


#' Download a .zip file and verify that it is complete
#'
#' @param URL a character string specifying the API command
#' @param destfile a character string specifying a valid path where the .zip file will be saved
#' @param download_method a character string specifying the download method to use
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#'
#' @return NULL if 'destfile' is a .zip archive, otherwise a character string with the reason of the failure
#'
#' @importFrom utils unzip
#'
#' @keywords internal

download_zip_file = function(URL, destfile, download_method, verbose = FALSE) {

  reason = NULL

  # a warning of the download gives the HTTP status, that the file is incomplete, or that the download method had an error,
  # except for the deprecation warning of the method 'wininet' (R >= 4.2.0), which is passed on to the user
  tryCatch(
    withCallingHandlers(
      download_file(url = URL, destfile = destfile, download_method = download_method, verbose = verbose),
      warning = function(w) {
        if (download_method == 'wininet' && grepl('wininet', conditionMessage(w), fixed = TRUE)) return()
        reason <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) if (is.null(reason)) reason <<- conditionMessage(e)
  )

  # not every method reports an error page or an incomplete file, whereas the list of files of a .zip archive is at its end
  if (is.null(reason)) {
    is_zip = tryCatch(nrow(utils::unzip(destfile, list = TRUE)) > 0, warning = function(w) FALSE, error = function(e) FALSE)
    if (!is_zip) reason = "the response is not a .zip archive"
  }

  return(reason)
}


#' Convert an abbreviated month name to a numeric value
#'
#' @param month a character string specifying one of the twelve months, i.e. ("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
#' @return a character string which will correspond to the numeric value of the input month, i.e. ("01", "02", "03", "04", "05", "06", "07", "08", "09", "10", "11", "12")
#'
#' @keywords internal

switch_abb = function(month) {

  month = tolower(month)

  switch(month,
         jan = {mnth = '01'},
         feb = {mnth = '02'},
         mar = {mnth = '03'},
         apr = {mnth = '04'},
         may = {mnth = '05'},
         jun = {mnth = '06'},
         jul = {mnth = '07'},
         aug = {mnth = '08'},
         sep = {mnth = '09'},
         oct = {mnth = '10'},
         nov = {mnth = '11'},
         dec = {mnth = '12'},
  )
  return(mnth)
}


#' Convert a full month name to a numeric value
#'
#' @param month a character string specifying one of the twelve months, i.e. ("January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December")
#' @return a character string which will correspond to the numeric value of the input month, i.e. ("01", "02", "03", "04", "05", "06", "07", "08", "09", "10", "11", "12")
#'
#' @keywords internal

switch_full = function(month) {

  month = tolower(month)

  switch(month,
         january = {mnth = '01'},
         february = {mnth = '02'},
         march = {mnth = '03'},
         april = {mnth = '04'},
         may = {mnth = '05'},
         june = {mnth = '06'},
         july = {mnth = '07'},
         august = {mnth = '08'},
         september = {mnth = '09'},
         october = {mnth = '10'},
         november = {mnth = '11'},
         december = {mnth = '12'},
  )
  return(mnth)
}


#' Verification of the Reference Ground Tracks (RGTs)
#'
#' This function allows the user to verify the NSIDC extracted RGTs with the corresponding OpenAltimetry using the same Dates
#'
#' @param nsidc_rgts a data.frame, data.table or tibble object that includes the columns 'Date_time' and 'RGT'
#' @param bbx_aoi a named numeric vector or an sf-bbox object with names 'xmin', 'ymin', 'xmax', 'ymax'
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @param ... further parameters for the getTracks function
#'
#' @return a 'data.table' object with the columns 'Date_time', 'RGT_OpenAlt' and 'RGT_NSIDC' where it is possible that the number of the OpenAltimetry RGTs is higher compared to the NSIDC RGTs. Each input row gives one row per OpenAltimetry RGT of its date (in the order of the input), or a single row with NA in the 'RGT_OpenAlt' column if there is no OpenAltimetry RGT for this date or if the request failed (a warning gives the dates of the failed requests)
#'
#' @importFrom glue glue
#' @importFrom utils flush.console
#' @importFrom data.table setDT
#'
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#' require(IceSat2R)
#'
#' rgts = data.table::setDT(list(RGT = c(1251L, 1252L, 1260L, 1267L, 1275L),
#'                               Date_time = c("2020-12-15", "2020-12-15",
#'                               "2020-12-15", "2020-12-16", "2020-12-16")))
#' bbx = c(xmin = -53.108876, ymin = 60.119614, xmax = -19.203521, ymax = 80.793117)
#'
#' dtbl = verify_RGTs(nsidc_rgts = rgts, bbx_aoi = bbx, verbose = TRUE)
#' dtbl
#'
#' # split by Date to observe RGTs by date
#'
#' split(dtbl, by = 'Date_time')
#'
#' }

verify_RGTs = function(nsidc_rgts, bbx_aoi, verbose = FALSE, ...) {

  if (verbose) t_start = proc.time()
  if (!all(names(bbx_aoi) %in% c("xmin", "ymin", "xmax", "ymax"))) stop("The input parameter 'bbx_aoi' must be a named numeric vector or an sf-bbox object with names 'xmin', 'ymin', 'xmax', 'ymax'!", call. = F)

  if (is.null(nsidc_rgts$Date_time) || is.null(nsidc_rgts$RGT)) stop("The input parameter 'nsidc_rgts' must include the columns 'Date_time' and 'RGT'!", call. = F)

  dates = nsidc_rgts$Date_time
  if (is.character(dates) || is.factor(dates)) {
    unq = unique(as.character(dates))                               # one by one, because as.Date() uses the format of the first value for all values
    dates = vapply(unq, function(x) as.character(as.Date(x)), character(1), USE.NAMES = FALSE)[match(as.character(dates), unq)]
  }
  else {
    dates = as.character(as.Date(dates))
  }

  # the request depends only on the date, therefore each date is requested once
  unq_dates = unique(dates)
  tracks = vector(mode = 'list', length = length(unq_dates))
  failed = rep(FALSE, length(unq_dates))

  for (item in seq_along(unq_dates)) {

    if (verbose) {
      message("Date: ", item, "/", length(unq_dates), "\r", appendLF = FALSE)
      utils::flush.console()
    }

    op_tra = getTracks(minx = as.numeric(bbx_aoi['xmin']),
                       miny = as.numeric(bbx_aoi['ymin']),
                       maxx = as.numeric(bbx_aoi['xmax']),
                       maxy = as.numeric(bbx_aoi['ymax']),
                       date = unq_dates[item],
                       verbose = FALSE, ...)

    failed[item] = is.null(op_tra)                                  # getTracks() returns NULL if the request fails
    tracks[[item]] = if (!failed[item] && nrow(op_tra) > 0) op_tra[[1]] else NA_integer_
  }

  if (any(failed)) {
    warning(glue::glue("The OpenAltimetry request failed for {sum(failed)} of {length(failed)} dates, for which 'RGT_OpenAlt' is NA: {toString(unq_dates[failed])}"), call. = F)
  }

  # one block per input row, with all OpenAltimetry RGTs of its date
  tracks = tracks[match(dates, unq_dates)]
  n_tracks = lengths(tracks)
  tracks_dates_RGT = data.table::setDT(list(Date_time = rep(dates, n_tracks),
                                            RGT_OpenAlt = if (length(tracks) > 0) unlist(tracks) else integer(0),      # unlist() of an empty list is NULL
                                            RGT_NSIDC = rep(nsidc_rgts$RGT, n_tracks)))
  if (verbose) compute_elapsed_time(time_start = t_start)

  return(tracks_dates_RGT)
}

