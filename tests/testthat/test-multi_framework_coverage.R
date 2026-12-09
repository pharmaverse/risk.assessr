test_that("is_multi_framework_covr covers all branches", {
  expect_false(is_multi_framework_covr(NULL))
  expect_false(is_multi_framework_covr(list(res_cov = list())))
  expect_false(is_multi_framework_covr(list(multi_framework = FALSE, results = list(a = 1))))
  expect_false(is_multi_framework_covr(list(multi_framework = TRUE, results = list())))
  expect_false(is_multi_framework_covr(list(multi_framework = TRUE, results = "x")))
  expect_true(is_multi_framework_covr(make_multi()))
})

test_that("select_func_covr returns NULL, res_cov or whole list", {
  expect_null(select_func_covr(NULL))
  single <- list(total_cov = 0.5, res_cov = list(name = "here"))
  expect_identical(select_func_covr(single), single$res_cov)
  multi <- make_multi()
  expect_identical(select_func_covr(multi), multi)
})

test_that("get_framework_total_pct handles valid, missing and non-numeric", {
  expect_equal(get_framework_total_pct(list(coverage = list(totalcoverage = 44.9))), 44.9)
  expect_true(is.na(get_framework_total_pct(NULL)))
  expect_true(is.na(get_framework_total_pct(list(coverage = list()))))
  expect_true(is.na(get_framework_total_pct(list(coverage = list(totalcoverage = "a")))))
})

test_that("compute_total_covr handles single, mixed-scale multi, NA and none valid", {
  expect_equal(compute_total_covr(list(total_cov = 0.987, res_cov = list())), 0.987)
  expect_equal(compute_total_covr(make_multi()), 0.445)
  
  with_na <- make_multi()
  with_na$results$runit$res_cov$coverage$totalcoverage <- NA
  expect_equal(compute_total_covr(with_na), 0.449)
  
  none <- make_multi()
  none$results$testthat$res_cov$coverage$totalcoverage <- NA
  none$results$runit$res_cov$coverage$totalcoverage <- NA
  expect_equal(compute_total_covr(none), 0)
})

test_that("coverage_to_join_df handles arrays, vectors, bare names and no Var1", {
  arr <- structure(c(10, 20), dim = 2L, dimnames = list(c("/tmp/x/pls/R/a.R", "b.R")))
  out <- coverage_to_join_df(arr)
  expect_named(out, c(".join_key", "coverage_percent"))
  expect_equal(out$coverage_percent, c(10, 20))
  expect_equal(out$.join_key, normalize_code_script_key(c("R/a.R", "R/b.R")))
  
  named_vec <- coverage_to_join_df(c("R/a.R" = 5, "R/b.R" = 6))
  expect_equal(named_vec$coverage_percent, c(5, 6))
  
  unnamed_vec <- coverage_to_join_df(c(5, 6))
  expect_equal(nrow(unnamed_vec), 2L)
  
  dup <- coverage_to_join_df(structure(c(1, 2), dim = 2L, dimnames = list(c("R/a.R", "R/a.R"))))
  expect_equal(nrow(dup), 1L)
  
  mockery::stub(coverage_to_join_df, "as.data.frame.table", data.frame(x = 1))
  expect_null(coverage_to_join_df(arr))
})

test_that("combine_framework_coverage takes max per script and keeps per-framework columns", {
  out <- combine_framework_coverage(make_multi())
  expect_equal(out$fw_cols, c("coverage_percent_testthat", "coverage_percent_runit"))
  df <- out$func_coverage
  get_cov <- function(f) df$coverage_percent[df$.join_key == normalize_code_script_key(f)]
  expect_equal(get_cov("R/a.R"), 50)
  expect_equal(get_cov("R/b.R"), 0)
  expect_equal(get_cov("R/c.R"), 90)
  expect_true(is.na(df$coverage_percent_testthat[df$.join_key == normalize_code_script_key("R/c.R")]))
})

test_that("combine_framework_coverage skips placeholder, NULL and non-numeric frameworks", {
  multi <- make_multi()
  multi$results$runit$res_cov$coverage$filecoverage <-
    matrix(0, nrow = 1, dimnames = list("No functions tested"))
  out <- combine_framework_coverage(multi)
  expect_equal(out$fw_cols, "coverage_percent_testthat")
  
  multi$results$testthat$res_cov$coverage$filecoverage <- NULL
  expect_null(combine_framework_coverage(multi))
  
  multi2 <- make_multi()
  multi2$results$runit$res_cov$coverage$filecoverage <- "bad"
  expect_equal(combine_framework_coverage(multi2)$fw_cols, "coverage_percent_testthat")
})

test_that("combine_framework_coverage keeps NA when all frameworks are NA and falls back to names", {
  multi <- make_multi()
  multi$results$testthat$res_cov$coverage$filecoverage <-
    structure(NA_real_, dim = 1L, dimnames = list("R/z.R"))
  multi$results$runit$res_cov$coverage$filecoverage <-
    structure(NA_real_, dim = 1L, dimnames = list("R/z.R"))
  multi$frameworks <- NULL
  out <- combine_framework_coverage(multi)
  expect_true(is.na(out$func_coverage$coverage_percent))
})

test_that("get_first_filecoverage returns first non-NULL or NULL", {
  multi <- make_multi()
  expect_identical(
    get_first_filecoverage(multi),
    multi$results$testthat$res_cov$coverage$filecoverage
  )
  multi$results$testthat$res_cov$coverage$filecoverage <- NULL
  expect_identical(
    get_first_filecoverage(multi),
    multi$results$runit$res_cov$coverage$filecoverage
  )
  multi$results$runit$res_cov$coverage$filecoverage <- NULL
  expect_null(get_first_filecoverage(multi))
})

stub_tm <- function() {
  fn <- create_traceability_matrix
  exports <- data.frame(
    exported_function = c("fa", "fb", "fc"),
    class = NA_character_,
    function_type = "regular function",
    function_body = "{}",
    where = "pls",
    stringsAsFactors = FALSE
  )
  docs <- list(data = data.frame(
    function_name = c("fa", "fb", "fc"),
    documentation_location = c("man/a.Rd", "man/b.Rd", "man/c.Rd")
  ))
  mockery::stub(fn, "contains_r_folder", TRUE)
  mockery::stub(fn, "get_exports", exports)
  mockery::stub(fn, "assess_exported_functions_docs", docs)
  mockery::stub(fn, "build_r_script_lookup", character(0))
  mockery::stub(fn, "get_func_descriptions", list(fa = "d1", fb = "d2", fc = "d3"))
  fn
}

test_that("create_traceability_matrix uses combined coverage for multiple frameworks", {
  fn <- stub_tm()
  res <- fn("pls", "unused", func_covr = make_multi())
  tm <- res$tm
  expect_equal(tm$coverage_percent[tm$exported_function == "fa"], 50)
  expect_equal(tm$coverage_percent[tm$exported_function == "fc"], 90)
  expect_true(all(c("coverage_percent_testthat", "coverage_percent_runit") %in% names(tm)))
  expect_true("fa" %in% res$coverage$medium_risk$exported_function ||
                "fa" %in% res$coverage$high_risk$exported_function)
})

test_that("create_traceability_matrix falls back to zero coverage when no framework is usable", {
  fn <- stub_tm()
  multi <- make_multi()
  multi$results$testthat$res_cov$coverage$filecoverage <- NULL
  multi$results$runit$res_cov$coverage$filecoverage <- NULL
  res <- fn("pls", "unused", func_covr = multi)
  expect_true(all(res$tm$coverage_percent == 0))
  expect_false(any(grepl("^coverage_percent_", names(res$tm))))
})

test_that("create_traceability_matrix single-framework output has no framework columns", {
  fn <- stub_tm()
  single <- list(
    name = "pls",
    coverage = list(
      filecoverage = structure(c(100, 70, 10), dim = 3L,
                               dimnames = list(c("R/a.R", "R/b.R", "R/c.R"))),
      totalcoverage = 60
    ),
    errors = NA,
    notes = NA
  )
  res <- fn("pls", "unused", func_covr = single)
  expect_equal(res$tm$coverage_percent, c(100, 70, 10))
  expect_false(any(grepl("^coverage_percent_", names(res$tm))))
})

test_that("create_traceability_matrix returns empty tm when coverage table has no keys", {
  fn <- stub_tm()
  mockery::stub(fn, "coverage_to_join_df", NULL)
  single <- list(coverage = list(filecoverage = c("R/a.R" = 1)))
  res <- fn("pls", "unused", func_covr = single)
  expect_true(is.list(res))
})
