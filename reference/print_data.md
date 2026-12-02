# Print a table of ready4 model data collections

print_data() formats the output of either get_datasts_tb() or
make_datasts_tb() as HTML. The type of output can be customised to
display Dataverse data collections or Dataverse datasets. Similarly
output can be restricted to real or toy datasets.

## Usage

``` r
print_data(
  datasets_tb,
  by_dv_1L_lgl = FALSE,
  filter_cdns_ls = NULL,
  root_1L_chr = "https://dataverse.harvard.edu/dataverse/",
  scroll_height_1L_chr = character(0),
  scroll_width_1L_chr = character(0),
  toy_data_dv_1L_chr = "fakes",
  what_1L_chr = "all",
  ...
)
```

## Arguments

- datasets_tb:

  Datasets (a tibble)

- by_dv_1L_lgl:

  By dataverse (a logical vector of length one), Default: FALSE

- filter_cdns_ls:

  Filter conditions (a list), Default: NULL

- root_1L_chr:

  Root (a character vector of length one), Default:
  'https://dataverse.harvard.edu/dataverse/'

- scroll_height_1L_chr:

  Scroll height (a character vector of length one), Default:
  character(0)

- scroll_width_1L_chr:

  Scroll width (a character vector of length one), Default: character(0)

- toy_data_dv_1L_chr:

  Toy data dataverse (a character vector of length one), Default:
  'fakes'

- what_1L_chr:

  What (a character vector of length one), Default: 'all'

- ...:

  Additional arguments

## Value

Datasets (a kable)

## Examples

``` r
datasets_tb <- get_datasets_tb("ready4-dev/ready4")
#> ! Cannot access release data for repo "ready4-dev/ready4".
#> Check that you have provided a `.token` and that the repo is correctly
#> specified.
#> GitHub API error (403): API rate limit exceeded for 3.42.157.132. (But here's
#> the good news: Authenticated requests get a higher rate limit. Check out the
#> documentation for more details.)
print_data(datasets_tb, by_dv_1L_lgl = TRUE)
#> datasets_tb is NULL
#> NULL
print_data(datasets_tb, what_1L_chr = "real")
#> datasets_tb is NULL
#> NULL
print_data(datasets_tb, what_1L_chr = "fakes")
#> datasets_tb is NULL
#> NULL
```
