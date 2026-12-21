# Orbits of the technical specs website or, if it can not be read, of the orbits table of the package

Orbits of the technical specs website or, if it can not be read, of the
orbits table of the package

## Usage

``` r
latest_or_bundled_orbits(technical_specs_url, verbose = FALSE)
```

## Arguments

- technical_specs_url:

  a character string specifying the technical specs website

- verbose:

  a boolean. If TRUE then information will be printed out in the console

## Value

a 'data.table' object with the columns of the 'latest_orbits()'
function. If the orbits table of the package is used, a message gives
the reason and the last date of the table, independent of the 'verbose'
parameter
