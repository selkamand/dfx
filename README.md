
<!-- README.md is generated from README.Rmd. Please edit that file -->

# dfx <img src="man/figures/logo.png" align="right" height="137" alt="" />

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![](https://www.r-pkg.org/badges/version/dfx)](https://cran.r-project.org/package=dfx)
[![R-CMD-check](https://github.com/selkamand/dfx/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/selkamand/dfx/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/selkamand/dfx/graph/badge.svg)](https://app.codecov.io/gh/selkamand/dfx)
![GitHub Issues or Pull
Requests](https://img.shields.io/github/issues-closed/selkamand/dfx)
[![code
size](https://img.shields.io/github/languages/code-size/selkamand/dfx.svg)](https://github.com/selkamand/dfx)
![GitHub last
commit](https://img.shields.io/github/last-commit/selkamand/dfx)
<!-- badges: end -->

dfx is a data manipulation library with a tidy-like interface but
written in base R without non-standard evaluation, variable arguments or
build-time dependencies. Designed as a lightweight and stable dependency
for R package development.

> [!WARNING]
> Do not depend on this package until it is on CRAN. 

## Installation

You can install the development version of dfx like so:

``` r
# install.packages('remotes')
remotes::install_github("selkamand/dfx")
```

## Quick Start

Most **dfx** functions manipulate data frames:

``` r
library(dfx)
#> 
#> Attaching package: 'dfx'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag

# Prep example data
minicars <- head(mtcars)

# Select columns
select(minicars, c("mpg", "hp"))
#>                    mpg  hp
#> Mazda RX4         21.0 110
#> Mazda RX4 Wag     21.0 110
#> Datsun 710        22.8  93
#> Hornet 4 Drive    21.4 110
#> Hornet Sportabout 18.7 175
#> Valiant           18.1 105

# Rename Columns
rename(minicars, c("miles_per_gallon" = "mpg", "horsepower" = "hp"))
#>                   miles_per_gallon cyl disp horsepower drat    wt  qsec vs am
#> Mazda RX4                     21.0   6  160        110 3.90 2.620 16.46  0  1
#> Mazda RX4 Wag                 21.0   6  160        110 3.90 2.875 17.02  0  1
#> Datsun 710                    22.8   4  108         93 3.85 2.320 18.61  1  1
#> Hornet 4 Drive                21.4   6  258        110 3.08 3.215 19.44  1  0
#> Hornet Sportabout             18.7   8  360        175 3.15 3.440 17.02  0  0
#> Valiant                       18.1   6  225        105 2.76 3.460 20.22  1  0
#>                   gear carb
#> Mazda RX4            4    4
#> Mazda RX4 Wag        4    4
#> Datsun 710           4    1
#> Hornet 4 Drive       3    1
#> Hornet Sportabout    3    2
#> Valiant              3    1

# Count observations in a data frame column
count(minicars, "cyl")
#>   cyl n
#> 1   4 1
#> 2   6 4
#> 3   8 1

# Filter data frame using a function
filter(minicars, function(d) { d$mpg > 20 & d$cyl == 6 })
#>                 mpg cyl disp  hp drat    wt  qsec vs am gear carb
#> Mazda RX4      21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
#> Mazda RX4 Wag  21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
#> Hornet 4 Drive 21.4   6  258 110 3.08 3.215 19.44  1  0    3    1

# Filter data frame based on a logical vector
keep_rows(minicars, minicars$mpg > 20 & minicars$cyl == 6)
#>                 mpg cyl disp  hp drat    wt  qsec vs am gear carb
#> Mazda RX4      21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
#> Mazda RX4 Wag  21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
#> Hornet 4 Drive 21.4   6  258 110 3.08 3.215 19.44  1  0    3    1

# Keep distinct rows
# (e.g. only first car for each unique cylinder count)
distinct(minicars, "cyl", keep_all = TRUE)
#>                    mpg cyl disp  hp drat   wt  qsec vs am gear carb
#> Mazda RX4         21.0   6  160 110 3.90 2.62 16.46  0  1    4    4
#> Datsun 710        22.8   4  108  93 3.85 2.32 18.61  1  1    4    1
#> Hornet Sportabout 18.7   8  360 175 3.15 3.44 17.02  0  0    3    2

# Compute one row of summary metrics per group (
# (e.g. mean mpg & number of cars by cylinder count)
summarise(
  minicars,
  function(d) list(mean_mpg = mean(d$mpg), cars = nrow(d)),
  by = "cyl"
)
#>   cyl mean_mpg cars
#> 1   6   20.375    4
#> 2   4   22.800    1
#> 3   8   18.700    1

# Sort dataframe
# (e.g. by cylinder count, then by decreasing mpg)
arrange(minicars, c("cyl", desc("mpg")))
#>                    mpg cyl disp  hp drat    wt  qsec vs am gear carb
#> Datsun 710        22.8   4  108  93 3.85 2.320 18.61  1  1    4    1
#> Hornet 4 Drive    21.4   6  258 110 3.08 3.215 19.44  1  0    3    1
#> Mazda RX4         21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
#> Mazda RX4 Wag     21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
#> Valiant           18.1   6  225 105 2.76 3.460 20.22  1  0    3    1
#> Hornet Sportabout 18.7   8  360 175 3.15 3.440 17.02  0  0    3    2

# Move rownames into a column
cars_with_names <- rownames_to_column(minicars, "model")
cars_with_names
#>               model  mpg cyl disp  hp drat    wt  qsec vs am gear carb
#> 1         Mazda RX4 21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
#> 2     Mazda RX4 Wag 21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
#> 3        Datsun 710 22.8   4  108  93 3.85 2.320 18.61  1  1    4    1
#> 4    Hornet 4 Drive 21.4   6  258 110 3.08 3.215 19.44  1  0    3    1
#> 5 Hornet Sportabout 18.7   8  360 175 3.15 3.440 17.02  0  0    3    2
#> 6           Valiant 18.1   6  225 105 2.76 3.460 20.22  1  0    3    1

# Convert a column into rownames
column_to_rownames(cars_with_names, "model")
#>                    mpg cyl disp  hp drat    wt  qsec vs am gear carb
#> Mazda RX4         21.0   6  160 110 3.90 2.620 16.46  0  1    4    4
#> Mazda RX4 Wag     21.0   6  160 110 3.90 2.875 17.02  0  1    4    4
#> Datsun 710        22.8   4  108  93 3.85 2.320 18.61  1  1    4    1
#> Hornet 4 Drive    21.4   6  258 110 3.08 3.215 19.44  1  0    3    1
#> Hornet Sportabout 18.7   8  360 175 3.15 3.440 17.02  0  0    3    2
#> Valiant           18.1   6  225 105 2.76 3.460 20.22  1  0    3    1
```

**dfx** provides functions for working with vectors:

``` r
# Count unique observations in a vector
n_distinct(LETTERS)
#> [1] 26

# Check values are between two bounds (inclusive)
# (e.g. which cars get between 20 and 22 mpg)
between(minicars$mpg, 20, 22)
#> [1]  TRUE  TRUE FALSE  TRUE FALSE FALSE

# Lag and lead
lag(1:5)
#> [1] NA  1  2  3  4
lead(1:5)
#> [1]  2  3  4  5 NA
```

**dfx** even provides forcats-like functions for manipulating factors

``` r
cylinders <- factor(minicars$cyl)

# Simplify factor operations
# Reorder levels based on how frequently they are observed
fct_infreq(cylinders)
#> [1] 6 6 4 6 8 6
#> Levels: 6 4 8

# Reorder levels manually
# (e.g. set "6" as the first level in cylinders)
fct_relevel(cylinders, "6")
#> [1] 6 6 4 6 8 6
#> Levels: 6 4 8

# Reverse factor levels without changing values
fct_rev(cylinders)
#> [1] 6 6 4 6 8 6
#> Levels: 8 6 4

# Add a new factor level
fct_expand(cylinders, "10")
#> [1] 6 6 4 6 8 6
#> Levels: 4 6 8 10
```

## For Developers

Ensure PRs are formatted with
[air](https://posit-dev.github.io/air/formatter.html).

## Design Philosophy

Taking a dependency often feels risky. Will this package make mine
harder to install? Will it deprecate functions I use? Does it provide
enough functionality to be worth taking?

`dfx` attempts to be the safest data manipulation dependency you can
take. It is designed to have:

1.  **No dependencies aside from the R interpreter**. This includes
    build-time dependencies!! You **NEVER** need compilers to install
    `dfx`, on any platform. This is the most unique feature of `dfx`.  
    Most popular R data frame manipulation packages (dplyr / data.table
    / collapse) have a non-R build-time dependency.
2.  **No deprecation**. Updates provide bug fixes and features but NEVER
    drop support for an exported function. We solemnly swear to never
    push deprecation warnings through your package which break your
    exposed behaviour. Any code you write with dfx works forever (unless
    you depend on a bug, so please be sensible). If we ever add a
    function you should use instead of some existing one, we’ll mention
    it in the roxygen comment and leave it there. You get to decide
    whether you want to ‘upgrade’.
3.  **No non-standard evaluation**. Every variable you supply to a `dfx`
    function is exactly that, a variable, never a column name.
    Non-standard evaluation is a great feature of R and invaluable
    during interactive data exploration. But dfx is not for interactive
    data exploration. It’s for building software that lives forever,
    which IMHO is easier without non-standard eval.
4.  **Batteries included**. I love small packages that do one thing
    well. So why is dfx giant?  
    Why does it include helpers to manipulate data frames but also
    factors and other vectors? I would argue that dfx still does just
    one thing - data manipulation. How often do you really filter a data
    frame and not also have to mess about with factors? or change
    rownames to colnames? or reshape data? For me, data frame and factor
    manipulation always go together, so keeping a more complete set of
    data manipulations in the one package feels appropriate. It speeds
    up development, reuse of internal helpers, and minimises the total
    exposed interface compared to a universe approach.
5.  **No variable arguments (`...`)**. Should a function be able to say
    ‘I will accept any argument you send without complaining’? …
    definitely. Just not in dfx, which is all about strictness and
    maintainability. Turns out when you ban non-standard evaluation from
    your package there is no glaring need for variable arg support.
6.  **No `group_by`**. You never have to wonder whether `summarise` or
    `filter` are being applied groupwise. There is one way to specify
    grouping, and it’s through a `by` argument of functions that support
    it.

**A note on speed**

dfx will never be as fast as data.table or even dplyr. It will always be
pure R. We do not use any custom C, C++ or Rust to speed up operations.
This is an intentional decision. Our implementation focuses on making
`dfx` barely feel like a dependency, because you just know it will
install on every platform.

> [!NOTE]
> After some early benchmarks perhaps we should add nuance.
> At the time of writing, some dfx operations outperform dplyr (arrange/filter/select) for small datasets (1000 rows). 
> This is nothing to boast about but might be fun to examine why. My guess is the dplyr var-args or non-standard
> eval makes you burn more time checking params, but for larger datasets (1,000,000 rows) that time is inconsequential.

## Alternatives to dfx

The R dev community is awesome. Many other solutions exist with
different design philosophies.

**Performing a data analysis in a research environment:**

You’re probably under a severe time-crunch and just need to ask a bunch
of questions to your data. Who cares how large the dependency tree is,
you can just throw it in venv or create an image to ensure
reproducibility.

- The tidyverse is incredible for this. Please consider it.
- data.table is great for speed, or if you dislike the tidyverse
  grammar.
- If you like data.table also check out the rest of the `fastverse`.

**Developing a package from scratch & minimising dependencies:**

- data.table (yes, again). It is fast, stable, and when installing from
  CRAN (on Windows/Mac) all you need is R. I highly recommend it for
  package dev. It also includes C code so if you have to compile from
  source you may need additional packages.
- Want more of a drop-in replacement for dplyr? Try
  [poorman](https://github.com/nathaneastwood/poorman). Its only
  dependency is R (no C/C++) so it’s installable everywhere R is and is
  pretty much a drop-in replacement for dplyr (supports  
  the nonstandard eval that dfx will not).

**Porting a tidyverse style research analysis into an R package:**

- There’s nothing wrong with using dplyr and other tidyverse tools in
  packages. The tidyverse team is great at lifecycle management, so if
  you depend on their tools you’ll start seeing warnings and migration
  instructions long before any deprecated functions / approaches get
  removed. However, the APIs have historically been improved over time,
  changing much more than data.table, so expect to have to update your
  packages every now and then.
- Poorman is great base R drop-in replacement for dplyr.

## AI disclosure

This is not a vibe-coded project. We care deeply about the design and
correctness of dfx. However, LLMs have been (and will continue to be)
aggressively leveraged to support development in every imaginable way,
including prototyping code, drafting tests, and reviewing PRs. Agents
are not permitted to make a single autonomous commit as the final
responsiblity for every line of code in this package is mine.
