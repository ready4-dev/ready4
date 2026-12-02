# Print a table of ready4 model modules

print_modules() formats the output of either get_modules_tb() or
make_modules_tb() as HTML.

## Usage

``` r
print_modules(
  modules_tb,
  scroll_height_1L_chr = character(0),
  scroll_width_1L_chr = character(0),
  what_1L_chr = "All",
  ...
)
```

## Arguments

- modules_tb:

  Modules (a tibble)

- scroll_height_1L_chr:

  Scroll height (a character vector of length one), Default:
  character(0)

- scroll_width_1L_chr:

  Scroll width (a character vector of length one), Default: character(0)

- what_1L_chr:

  What (a character vector of length one), Default: 'All'

- ...:

  Additional arguments

## Value

Modules (a kable)

## Examples

``` r
modules_tb <- get_modules_tb("ready4-dev/ready4")
#> ! Cannot access release data for repo "ready4-dev/ready4".
#> Check that you have provided a `.token` and that the repo is correctly
#> specified.
#> GitHub API error (403): API rate limit exceeded for 3.42.157.132. (But here's
#> the good news: Authenticated requests get a higher rate limit. Check out the
#> documentation for more details.)
# Print sub-modules
print_modules(modules_tb, what_1L_chr = "S3")
#> modules_tb is NULL
#> NULL
# Print full-modules
print_modules(modules_tb, what_1L_chr = "S4")
#> modules_tb is NULL
#> NULL
```
