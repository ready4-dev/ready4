# Get datasets tibble

get_datasets_tb() is a Get function that extracts data from an object.
Specifically, this function implements an algorithm to get datasets
tibble. The function returns Datasets (a tibble).

## Usage

``` r
get_datasets_tb(
  gh_repo_1L_chr = "ready4-dev/ready4",
  gh_tag_1L_chr = "Documentation_0.0",
  rds_fl_name_1L_chr = "datasets_tb"
)
```

## Arguments

- gh_repo_1L_chr:

  Github repository (a character vector of length one), Default:
  'ready4-dev/ready4'

- gh_tag_1L_chr:

  Github tag (a character vector of length one), Default:
  'Documentation_0.0'

- rds_fl_name_1L_chr:

  Rds file name (a character vector of length one), Default:
  'datasets_tb'

## Value

Datasets (a tibble)

## Examples

``` r
get_datasets_tb("ready4-dev/ready4")
#> ! Cannot access release data for repo "ready4-dev/ready4".
#> Check that you have provided a `.token` and that the repo is correctly
#> specified.
#> GitHub API error (403): API rate limit exceeded for 3.42.157.132. (But here's
#> the good news: Authenticated requests get a higher rate limit. Check out the
#> documentation for more details.)
#> NULL
```
