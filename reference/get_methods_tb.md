# Get a table of methods associated with ready4 model modules

get_methods_tb() ingests 'methods_tb.RDS' (a table of methods associated
with ready4 model modules) from a specified GitHub repository release.

## Usage

``` r
get_methods_tb(
  gh_repo_1L_chr = "ready4-dev/ready4",
  gh_tag_1L_chr = "Documentation_0.0"
)
```

## Arguments

- gh_repo_1L_chr:

  Github repository (a character vector of length one), Default:
  'ready4-dev/ready4'

- gh_tag_1L_chr:

  Github tag (a character vector of length one), Default:
  'Documentation_0.0'

## Value

Methods (a tibble)

## Examples

``` r
get_methods_tb("ready4-dev/ready4")
#> ! Cannot access release data for repo "ready4-dev/ready4".
#> Check that you have provided a `.token` and that the repo is correctly
#> specified.
#> GitHub API error (403): API rate limit exceeded for 3.42.157.132. (But here's
#> the good news: Authenticated requests get a higher rate limit. Check out the
#> documentation for more details.)
#> NULL
```
