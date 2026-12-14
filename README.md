
<!-- README.md is generated from README.Rmd. Please edit that file -->

# bigrquery

<!-- badges: start -->

[![CRAN
Status](https://www.r-pkg.org/badges/version/bigrquery)](https://cran.r-project.org/package=bigrquery)
[![R-CMD-check](https://github.com/r-dbi/bigrquery/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/r-dbi/bigrquery/actions/workflows/R-CMD-check.yaml)

[![Codecov test
coverage](https://codecov.io/gh/r-dbi/bigrquery/graph/badge.svg)](https://app.codecov.io/gh/r-dbi/bigrquery)
<!-- badges: end -->

The bigrquery package makes it easy to work with data stored in [Google
BigQuery](https://docs.cloud.google.com/bigquery/docs) by allowing you
to query BigQuery tables and retrieve metadata about your projects,
datasets, tables, and jobs. The bigrquery package provides three levels
of abstraction on top of BigQuery:

- The low-level API provides thin wrappers over the underlying REST API.
  All the low-level functions start with `bq_`, and mostly have the form
  `bq_noun_verb()`. This level of abstraction is most appropriate if
  you’re familiar with the REST API and you want do something not
  supported in the higher-level APIs.

- The [DBI interface](https://r-dbi.org) wraps the low-level API and
  makes working with BigQuery like working with any other database
  system. This is most convenient layer if you want to execute SQL
  queries in BigQuery or upload smaller amounts (i.e. \<100 MB) of data.

- The [dplyr interface](https://dbplyr.tidyverse.org/) lets you treat
  BigQuery tables as if they are in-memory data frames. This is the most
  convenient layer if you don’t want to write SQL, but instead want
  dbplyr to write it for you.

## Installation

The current bigrquery release can be installed from CRAN:

``` r
install.packages("bigrquery")
```

The newest development release can be installed from GitHub:

``` r
#install.packages("pak")
pak::pak("r-dbi/bigrquery")
```

We strongly recommend also installing
[bigrquerystorage](https://github.com/meztez/bigrquerystorage), which
bigrquery will use automatically when available. It uses the BigQuery
Storage API, which gives higher fidelity data transfer and is 20-40x
faster for downloading and 10-20x faster for uploading:

``` r
install.packages("bigrquerystorage")
```

## Usage

### Low-level API

``` r
library(bigrquery)
billing <- bq_test_project() # replace this with your project ID 
sql <- "SELECT year, month, day, weight_pounds FROM `publicdata.samples.natality`"

tb <- bq_project_query(billing, sql)
bq_table_download(tb, n_max = 10)
#> Using `api = "arrow"`.
#> # A tibble: 10 × 4
#>     year month   day weight_pounds
#>    <int> <int> <int>         <dbl>
#>  1  1969     9    16          6.56
#>  2  1969     8     2          7.44
#>  3  1969     5    23          6.88
#>  4  1969    12    25          6.94
#>  5  1969    11    17          7.94
#>  6  1969    11    20          8.06
#>  7  1969    11    21          8.50
#>  8  1969     1    10          7.13
#>  9  1969     4     4          9.06
#> 10  1969     1     1          8.00
```

### DBI

``` r
library(DBI)

con <- dbConnect(
  bigrquery::bigquery(),
  project = "publicdata",
  dataset = "samples",
  billing = billing
)
con 
#> <BigQueryConnection>
#>   Dataset: publicdata.samples
#>   Billing: gargle-169921

dbListTables(con)
#> [1] "github_nested"   "github_timeline" "gsod"            "natality"       
#> [5] "shakespeare"     "trigrams"        "wikipedia"

dbGetQuery(con, sql, n = 10)
#> # A tibble: 10 × 4
#>     year month   day weight_pounds
#>    <int> <int> <int>         <dbl>
#>  1  1969     9    16          6.56
#>  2  1969     8     2          7.44
#>  3  1969     5    23          6.88
#>  4  1969    12    25          6.94
#>  5  1969    11    17          7.94
#>  6  1969    11    20          8.06
#>  7  1969    11    21          8.50
#>  8  1969     1    10          7.13
#>  9  1969     4     4          9.06
#> 10  1969     1     1          8.00
```

### dplyr

``` r
library(dplyr)

natality <- tbl(con, "natality")

natality %>%
  select(year, month, day, weight_pounds) %>% 
  head(10) %>%
  collect()
#> # A tibble: 10 × 4
#>     year month   day weight_pounds
#>    <int> <int> <int>         <dbl>
#>  1  2005     9    NA          8.60
#>  2  2005     5    NA          7.06
#>  3  2005     5    NA          6.84
#>  4  2005     8    NA          6.88
#>  5  2005    10    NA          8.19
#>  6  2005    11    NA          6.38
#>  7  2005     8    NA          7.90
#>  8  2005    11    NA          8.31
#>  9  2005     6    NA          6.42
#> 10  2005    10    NA          6.69
```

## Important details

### BigQuery account

To use bigrquery, you’ll need a BigQuery project. Fortunately, if you
just want to play around with the BigQuery API, it’s easy to start with
Google’s free [public
data](https://docs.cloud.google.com/bigquery/public-data) and the
[BigQuery sandbox](https://docs.cloud.google.com/bigquery/docs/sandbox).
This gives you some fun data to play with along with enough free compute
(1 TB of queries & 10 GB of storage per month) to learn the ropes.

To get started, open <https://console.cloud.google.com/bigquery> and
create a project. Make a note of the “Project ID” as you’ll use this as
the `billing` project whenever you work with free sample data; and as
the `project` when you work with your own data.

### Authentication and authorization

When using bigrquery interactively, you’ll be prompted to [authorize
bigrquery](https://docs.cloud.google.com/bigquery/docs/authorization) in
the browser. You’ll be asked if you want to cache tokens for reuse in
future sessions. For non-interactive usage, it is preferred to use a
service account token, if possible. More places to learn about auth:

- Help for
  [`bigrquery::bq_auth()`](https://bigrquery.r-dbi.org/reference/bq_auth.html).
- [How gargle gets
  tokens](https://gargle.r-lib.org/articles/how-gargle-gets-tokens.html).
  - bigrquery obtains a token with `gargle::token_fetch()`, which
    supports a variety of token flows. This article provides full
    details, such as how to take advantage of Application Default
    Credentials or service accounts on GCE VMs.
- [Non-interactive
  auth](https://gargle.r-lib.org/articles/non-interactive-auth.html).
  Explains how to set up a project when code must run without any user
  interaction.
- [How to get your own API
  credentials](https://gargle.r-lib.org/articles/get-api-credentials.html).
  Instructions for getting your own OAuth client or service account
  token.

Note that bigrquery requests permission to modify your data; but it will
never do so unless you explicitly request it (e.g. by calling
`bq_table_delete()` or `bq_table_upload()`). Our [Privacy
policy](https://tidyverse.org/google_privacy_policy/) provides more
info.

## Useful links

- [SQL
  reference](https://docs.cloud.google.com/bigquery/docs/reference/standard-sql/functions-and-operators)
- [API
  reference](https://docs.cloud.google.com/bigquery/docs/reference/rest)
- [Query/job console](https://console.cloud.google.com/bigquery/)
- [Billing console](https://console.cloud.google.com/)

## Policies

Please note that the ‘bigrquery’ project is released with a [Contributor
Code of Conduct](https://bigrquery.r-dbi.org/CODE_OF_CONDUCT.html). By
contributing to this project, you agree to abide by its terms.

[Privacy policy](https://tidyverse.org/google_privacy_policy/)
