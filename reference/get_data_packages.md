# Get packages containing datasets

Get packages containing datasets

## Usage

``` r
get_data_packages(use_cache = TRUE)
```

## Arguments

- use_cache:

  Use the result of a previous call in the same R session, since listing
  datasets of all installed packages can be slow. Use `FALSE` to search
  again (e.g. after installing a package).

## Value

a character vector of packages names

## Examples

``` r
if (interactive()) {

  get_data_packages()

}
```
