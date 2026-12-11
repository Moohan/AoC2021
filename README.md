# AoC2021

My R solutions for [Advent of Code 2021](https://adventofcode.com/2021), organised as an experimental package. The repository contains work for days 1–5; some days are unfinished.

## Example

To see the day 1 approach without a puzzle input, start with [the helper functions](R/day1.R) and [their test](tests/testthat/test-day1.R). For example, the two helpers together count two increases in the synthetic sequence below:

```r
count_increases(flag_increase(c(10, 12, 11, 14)))
#> [1] 2
```

This shows the functions once loaded. There’s no install command here: some files under `R/` still run puzzle code at load time, so building or loading the package is not an offline quick start. [R/data_read.R](R/data_read.R) handles local input files and can fetch missing inputs. Keep puzzle inputs and session cookies out of version control.

## Attribution

The input-fetching approach is based on Colin Fraser’s [tutorial on importing Advent of Code data into R](https://colin-fraser.net/post/a-quick-tutorial-on-importing-data-from-advent-of-code-into-r/) using [httr](https://httr.r-lib.org/).

The package retains its [CC BY 4.0 licence](LICENSE.md). That licence does not extend to Advent of Code puzzle material.
