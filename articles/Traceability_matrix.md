# Traceability matrix

## Setup environment

Load the necessary package and set CRAN repository.

``` r

library(risk.assessr)
options(repos = "http://cran.us.r-project.org")
```

## Run traceability matrices and risk assessment

Analyze the **stringr** package to create a traceability matrix.

There are a number of ways to do this:

Firstly, if you just want a traceability matrix with no test coverage,
you can run the following code:

``` r

stringr_tm_no_test <- risk.assessr::generate_traceability_matrix("stringr", version = "1.5.1" )
```

``` r

str(stringr_tm_no_test$tm)
```

Secondly, if you want a traceability matrix with test coverage, you can
run the following code:

``` r

stringr_tm_test <- risk.assessr::generate_traceability_matrix("stringr", version = "1.5.1", execute_coverage = TRUE)
```

``` r

str(stringr_tm_test$tm)
```

If you want a full analysis of the package containing a traceability
matrix and ither risk data, you can run the following:

``` r

stringr <- risk.assessr::assess_pkg_r_package("stringr", version = "1.5.1" )
```

This returns a structured list with traceability and function risk
information.

## Structure of traceability matrices

``` r

str(stringr$tm_list)
```

## Get coverage summary by risk level

See how functions are mapped to risk and test coverage. This shows all
the exported functions.

``` r

stringr$tm_list$tm
```

This shows functions categorized as high, medium, or low risk test
coverage.

``` r

stringr$tm_list$coverage
```

### High risk test coverage

``` r

stringr$tm_list$coverage$high_risk
```

### Medium risk test coverage

``` r

stringr$tm_list$coverage$medium_risk
```

### Low risk test coverage

``` r

low_risk <- stringr$tm_list$coverage$low_risk
low_risk
```

## View function type summary

This shows functions categorized by higher risk function types.

### Defunct Functions

``` r

stringr$tm_list$function_type
```

### Imported functions

``` r

stringr$tm_list$function_type$imported
```

### Re-exported functions

``` r

stringr$tm_list$function_type$rexported
```

### Experimental functions

``` r

stringr$tm_list$function_type$experimental
```

## Packages with multiple testing frameworks

When a package uses more than one testing framework (for example
`testthat` and `RUnit`), `test.assessr` returns one coverage result per
framework. The traceability matrix then reports `coverage_percent` as
the highest coverage any framework achieves for each script, and adds
one `coverage_percent_<framework>` column per framework. The overall
package coverage is the mean of the per-framework totals.
Single-framework packages are unaffected.
