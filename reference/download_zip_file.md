# Download a .zip file and verify that it is complete

Download a .zip file and verify that it is complete

## Usage

``` r
download_zip_file(URL, destfile, download_method, verbose = FALSE)
```

## Arguments

- URL:

  a character string specifying the API command

- destfile:

  a character string specifying a valid path where the .zip file will be
  saved

- download_method:

  a character string specifying the download method to use

- verbose:

  a boolean. If TRUE then information will be printed out in the console

## Value

NULL if 'destfile' is a .zip archive, otherwise a character string with
the reason of the failure
