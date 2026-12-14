test_that("handle_null returns 'N/A' for NULL", {
  expect_equal(handle_null(NULL), "N/A")
})

test_that("handle_null returns original value for non-NULL", {
  expect_equal(handle_null(123), "123")
  expect_equal(handle_null("text"), "text")
})


testthat::test_that("handle_null returns comma-separated string for logical inputs", {
  # Mocked logical inputs
  x1 <- TRUE
  x2 <- c(TRUE, FALSE)
  x3 <- c(TRUE, NA, FALSE)
  
  out1 <- handle_null(x1)
  out2 <- handle_null(x2)
  out3 <- handle_null(x3)
  
  # Each should hit: else if (is.logical(x)) return(paste(as.character(x), collapse = ", "))
  testthat::expect_identical(out1, "TRUE")
  testthat::expect_identical(out2, "TRUE, FALSE")
  testthat::expect_identical(out3, "TRUE, NA, FALSE")
  
  # Sanity: each result is a length-1 character scalar
  testthat::expect_type(out1, "character"); testthat::expect_equal(length(out1), 1L)
  testthat::expect_type(out2, "character"); testthat::expect_equal(length(out2), 1L)
  testthat::expect_type(out3, "character"); testthat::expect_equal(length(out3), 1L)
})


test_that("convert_number_to_abbreviation handles millions", {
  expect_equal(convert_number_to_abbreviation(1500000), "1.5M")
  expect_equal(convert_number_to_abbreviation(-2500000), "-2.5M")
})

test_that("convert_number_to_abbreviation handles thousands", {
  expect_equal(convert_number_to_abbreviation(1200), "1.2K")
  expect_equal(convert_number_to_abbreviation(-9999), "-10K")
})

test_that("convert_number_to_abbreviation handles small numbers", {
  expect_equal(convert_number_to_abbreviation(999), "999")
  expect_equal(convert_number_to_abbreviation(0), "0")
})

test_that("convert_number_to_abbreviation handles NA and non-numeric", {
  expect_true(is.na(convert_number_to_abbreviation(NA)))
  expect_true(is.na(convert_number_to_abbreviation("text")))
})


testthat::test_that("collapses multi-part given names into a single string", {
  person_obj <- list(
    list(
      given  = c("Jane", "Ann"),
      family = "Doe",
      email  = "jane@example.com"
    )
  )
  
  out <- extract_maintainer_info(person_obj)
  
  # Accept both literal angle brackets and HTML-escaped ones.
  expected_plain <- "Jane Ann Doe < jane@example.com >"
  expected_html  <- "Jane Ann Doe &lt; jane@example.com &gt;"
  
  testthat::expect_true(
    out %in% c(expected_plain, expected_html),
    info = paste("Got:", out)
  )
})

testthat::test_that("single-part given name is unchanged", {
  person_obj <- list(
    list(
      given  = "Jane",
      family = "Doe",
      email  = "jane@example.com"
    )
  )
  
  out <- extract_maintainer_info(person_obj)
  
  expected_plain <- "Jane Doe < jane@example.com >"
  expected_html  <- "Jane Doe &lt; jane@example.com &gt;"
  
  testthat::expect_true(
    out %in% c(expected_plain, expected_html),
    info = paste("Got:", out)
  )
})

testthat::test_that("uses the first person in the list", {
  person_obj <- list(
    list(
      given  = c("First", "Person"),
      family = "One",
      email  = "first.one@example.com"
    ),
    list(
      given  = c("Second", "Person"),
      family = "Two",
      email  = "second.two@example.com"
    )
  )
  
  out <- extract_maintainer_info(person_obj)
  
  expected_plain_first <- "First Person One < first.one@example.com >"
  expected_html_first  <- "First Person One &lt; first.one@example.com &gt;"
  
  # Ensure the output corresponds to the FIRST entry, not the second
  testthat::expect_true(
    out %in% c(expected_plain_first, expected_html_first),
    info = paste("Got:", out)
  )
  
  # And it should not match the second entry
  unexpected_plain_second <- "Second Person Two < second.two@example.com >"
  unexpected_html_second  <- "Second Person Two &lt; second.two@example.com &gt;"
  
  testthat::expect_false(
    out %in% c(unexpected_plain_second, unexpected_html_second),
    info = paste("Unexpectedly got:", out)
  )
})


test_that("generate_rcmd_check_rmd_section works correctly", {
  result <- generate_rcmd_check_section(toy_assessment_results)
  expect_equal(result$Message, "RCMD Check score")
  expect_equal(result$Score, "100%")
  expect_equal(result$Errors, "No errors")
  expect_equal(result$Warnings, "No warnings")
  expect_equal(result$Notes, "No notes")
})

test_that("safe_value returns 'N/A' for NULL", {
  expect_equal(safe_value(NULL), "N/A")
})

test_that("safe_value abbreviates numeric values", {
  expect_equal(safe_value(1000), "1K")
  expect_equal(safe_value(1000000), "1M")
})

test_that("safe_value returns character for small numbers", {
  expect_equal(safe_value(42), "42")
})

# Define the toy assessment_results object
toy_assessment_results_1_1 <- list(
  results = list(
    pkg_name = "test.package.0001",
    pkg_version = "1.0.0",
    license_name = "MIT + file LICENSE",
    cran_link = "https://cran.r-project.org/src/contrib/stringr_1.5.1.tar.gz",
    github_link = "https://github.com/tidyverse/stringr",
    bioc_link = NULL,
    internal_link = NULL
  )
)

# Test the generate_risk_summary function
test_that("generate_risk_summary works correctly", {
  result <- generate_risk_summary(toy_assessment_results_1_1)
  
  expect_equal(result$Metric[1], "Package")
  expect_equal(result$Value[1], "test.package.0001")
  expect_equal(result$Metric[2], "Version")
  expect_equal(result$Value[2], "1.0.0")
  expect_equal(result$Metric[3], "License")
  expect_equal(result$Value[3], "MIT + file LICENSE")
  expect_equal(result$Metric[4], "CRAN link")
  expect_equal(result$Value[4], "No CRAN link found")
  expect_equal(result$Metric[5], "GitHub repository")
  expect_equal(result$Value[5], "No GitHub link found")
  expect_equal(result$Metric[6], "Bioconductor Link")
  expect_equal(result$Value[6], "No Bioconductor link found")
  expect_equal(result$Metric[7], "Internal Repository")
  expect_equal(result$Value[7], "No Internal link found")
})

# Define the toy assessment_results object
toy_assessment_results_1_2 <- list(
  results = list(
    check = 1L,
    covr = 1L,
    date_time = "2025-01-13 17:01:49",
    executor = "test.executor",
    sysname = "Linux",
    release = "5.4.0-42-generic",
    machine = "x86_64",
    check_list = list(res_check = list(rversion = "4.0.2"))
  )
)

# Define the expected output
expected_risk_details <- list(
  Metric = c(
    'R CMD Check Score', 'Test Coverage Score', 'Date Time', 'Executor', 
    'OS Name', 'OS Release', 'OS Machine', 'R version'
  ),
  Value = c(
    toy_assessment_results_1_2$results$check,
    toy_assessment_results_1_2$results$covr,
    toy_assessment_results_1_2$results$date_time,
    toy_assessment_results_1_2$results$executor,
    toy_assessment_results_1_2$results$sysname,
    toy_assessment_results_1_2$results$release,
    toy_assessment_results_1_2$results$machine,
    toy_assessment_results_1_2$results$check_list$res_check$rversion
  )
)

# Test the generate_risk_details function
test_that("generate_risk_details works correctly", {
  result <- generate_risk_details(toy_assessment_results_1_2)
  
  expect_equal(result$Metric, expected_risk_details$Metric)
})

test_that("generate_coverage_section works correctly", {
  pkg_name <- "test.package.0001"
  result <- generate_coverage_section(toy_assessment_results, pkg_name)
  expect_equal(result$Function[1], "R/myscript.R")
  expect_equal(result$Coverage[1], 50)
  expect_equal(result$Errors, "No test coverage errors")
  expect_equal(result$Notes, "No test coverage notes")
})

test_that("create_file_coverage_df works correctly with toy dataset", {
  # Toy dataset
  file_names <- c("file1.R", "file2.R")
  file_coverage <- c(85.0, 90.0)
  notes <- c("Note1", "Note2")
  errors <- list(
    message = "in callr subprocess.",
    status = 0
  )
  
  # Expected output
  expected_output <- data.frame(
    File = c("file1.R", "file2.R"),
    Coverage = c(85.0, 90.0),
    Errors = rep("in callr subprocess.; 0", 2),
    Notes = c("Note1", "Note2"),
    stringsAsFactors = FALSE
  )
  
  # Run the function
  result <- create_file_coverage_df(file_names, file_coverage, errors, notes)
  
  # Check if the result matches the expected output
  expect_equal(result, expected_output)
})


testthat::test_that("generate_coverage_section returns NA-row when file_names is NULL", {
  # Build file_coverage with NULL dimnames so attr(..., "dimnames")[[1]] == NULL
  # grepl(pattern, NULL) returns logical(0) -> any(logical(0)) == FALSE, so the
  # extract_short_path branch is never entered; no stub needed.
  file_coverage_mat <- matrix(
    numeric(0),
    nrow = 0, ncol = 0,
    dimnames = list(NULL, NULL)
  )
  
  assessment_results <- list(
    covr_list = list(
      res_cov = list(
        coverage = list(
          totalcoverage = 85.1,
          filecoverage  = file_coverage_mat
        ),
        errors = NA,
        notes  = NA
      )
    )
  )
  
  out <- generate_coverage_section(assessment_results, pkg_name = "mypkg")
  
  # Validate the NA-row data.frame
  testthat::expect_s3_class(out, "data.frame")
  testthat::expect_identical(colnames(out), c("Function", "Coverage", "Errors", "Notes"))
  testthat::expect_equal(nrow(out), 1L)
  
  # Column-wise checks match the code block: NA_character_, NA_real_, NA, NA
  testthat::expect_true(is.na(out$Function))
  testthat::expect_identical(typeof(out$Function), "character")
  
  testthat::expect_true(is.na(out$Coverage))
  testthat::expect_identical(typeof(out$Coverage), "double")  # NA_real_
  
  testthat::expect_true(is.na(out$Errors))
  testthat::expect_identical(typeof(out$Errors), "logical")   # plain NA
  
  testthat::expect_true(is.na(out$Notes))
  testthat::expect_identical(typeof(out$Notes), "logical")    # plain NA
})

testthat::test_that("generate_coverage_section shortens full Linux paths via extract_short_path", {
  # File names are absolute Linux paths; extract_short_path should reduce each
  # to its last two components, e.g. "/tmp/.../R/myscript.R" -> "R/myscript.R"
  assessment_results_full_path <- list(
    covr_list = list(
      res_cov = list(
        coverage = list(
          filecoverage = structure(
            75,
            dim    = c(1L),
            dimnames = list("/tmp/RtmpXXXXXX/test.package.0001/R/myscript.R")
          ),
          totalcoverage = 75
        ),
        errors = NA,
        notes  = NA
      )
    )
  )
  
  result <- generate_coverage_section(assessment_results_full_path, pkg_name = "test.package.0001")
  
  testthat::expect_s3_class(result, "data.frame")
  testthat::expect_equal(result$Function[1], "R/myscript.R")
  testthat::expect_equal(result$Coverage[1], 75)
  testthat::expect_equal(result$Errors[1],   "No test coverage errors")
  testthat::expect_equal(result$Notes[1],    "No test coverage notes")
})

testthat::test_that("multi_framework: returns named list with one entry per framework", {
  # Stub extract_coverage_df so the test is independent of its internals.
  # Each call returns a distinct sentinel data.frame identified by a marker column.
  df_testthat <- data.frame(fw = "testthat", stringsAsFactors = FALSE)
  df_tinytest <- data.frame(fw = "tinytest", stringsAsFactors = FALSE)
  
  call_log <- character(0)
  
  fn <- generate_coverage_section
  mockery::stub(fn, "extract_coverage_df", function(res_cov, pkg_name) {
    # Identify which framework is being processed by a field we embed in res_cov
    call_log <<- c(call_log, res_cov$.fw_id)
    if (res_cov$.fw_id == "testthat") df_testthat else df_tinytest
  })
  
  ar <- list(
    covr_list = list(
      multi_framework = TRUE,
      frameworks      = list("testthat", "tinytest"),
      results         = list(
        testthat = list(res_cov = list(.fw_id = "testthat",
                                       coverage = list(filecoverage = numeric(0),
                                                       totalcoverage = 80),
                                       errors = NA, notes = NA)),
        tinytest = list(res_cov = list(.fw_id = "tinytest",
                                       coverage = list(filecoverage = numeric(0),
                                                       totalcoverage = 90),
                                       errors = NA, notes = NA))
      )
    )
  )
  
  out <- fn(ar, pkg_name = "mypkg")
  
  # Result must be a named list, not a data.frame
  testthat::expect_true(is.list(out) && !is.data.frame(out))
  testthat::expect_identical(names(out), c("testthat", "tinytest"))
  testthat::expect_equal(length(out), 2L)
})

testthat::test_that("multi_framework: each list element is the data.frame from extract_coverage_df", {
  df_fw1 <- data.frame(Function = "R/a.R", Coverage = 80, Errors = "none", Notes = "none",
                       stringsAsFactors = FALSE)
  df_fw2 <- data.frame(Function = "R/b.R", Coverage = 90, Errors = "none", Notes = "none",
                       stringsAsFactors = FALSE)
  
  fn <- generate_coverage_section
  mockery::stub(fn, "extract_coverage_df", function(res_cov, pkg_name) {
    if (res_cov$.fw_id == "fw1") df_fw1 else df_fw2
  })
  
  ar <- list(
    covr_list = list(
      multi_framework = TRUE,
      frameworks      = list("fw1", "fw2"),
      results         = list(
        fw1 = list(res_cov = list(.fw_id = "fw1",
                                  coverage = list(filecoverage = numeric(0), totalcoverage = 80),
                                  errors = NA, notes = NA)),
        fw2 = list(res_cov = list(.fw_id = "fw2",
                                  coverage = list(filecoverage = numeric(0), totalcoverage = 90),
                                  errors = NA, notes = NA))
      )
    )
  )
  
  out <- fn(ar, pkg_name = "mypkg")
  
  # fw1 slot must be exactly df_fw1, fw2 slot exactly df_fw2
  testthat::expect_identical(out[["fw1"]], df_fw1)
  testthat::expect_identical(out[["fw2"]], df_fw2)
})

testthat::test_that("multi_framework: extract_coverage_df is called once per framework with correct res_cov", {
  received_res_covs <- list()
  
  fn <- generate_coverage_section
  mockery::stub(fn, "extract_coverage_df", function(res_cov, pkg_name) {
    received_res_covs[[length(received_res_covs) + 1]] <<- res_cov
    data.frame()
  })
  
  res_cov_a <- list(.fw_id = "alpha", coverage = list(filecoverage = numeric(0), totalcoverage = 70),
                    errors = NA, notes = NA)
  res_cov_b <- list(.fw_id = "beta",  coverage = list(filecoverage = numeric(0), totalcoverage = 30),
                    errors = NA, notes = NA)
  
  ar <- list(
    covr_list = list(
      multi_framework = TRUE,
      frameworks      = list("alpha", "beta"),
      results         = list(
        alpha = list(res_cov = res_cov_a),
        beta  = list(res_cov = res_cov_b)
      )
    )
  )
  
  fn(ar, pkg_name = "mypkg")
  
  # extract_coverage_df must have been called exactly twice
  testthat::expect_equal(length(received_res_covs), 2L)
  
  # First call received alpha's res_cov, second received beta's
  testthat::expect_identical(received_res_covs[[1]], res_cov_a)
  testthat::expect_identical(received_res_covs[[2]], res_cov_b)
})


test_that("generate_doc_metrics_section works correctly", {
  result <- generate_doc_metrics_section(toy_assessment_results)
  
  expect_true(is.data.frame(result$has_examples))
  
  # Correct columns
  expect_identical(
    names(result$has_examples),
    c("function_name", "documentation_name", "documentation_location", "example")
  )
  
  # Score attribute exists
  expect_true(!is.null(attr(result$has_examples, "score")))
  
  # Score is numeric, NA allowed
  expect_true(is.numeric(attr(result$has_examples, "score")))
  
  # use match because string truncated in your display
  
  
  expect_true(is.data.frame(result$has_docs))
  
  expect_identical(
    names(result$has_docs),
    c("function_name", "documentation_name", "documentation_location")
  )
  
  # Score attribute exists
  expect_true(!is.null(attr(result$has_docs, "score")))
  
  # Score is numeric
  expect_true(is.numeric(attr(result$has_docs, "score")))
  
  
  expect_true(is.data.frame(result$doc_metrics))
  
  expect_identical(names(result$doc_metrics), c("Metric", "Value"))
  
  # Metric must be character
  expect_true(is.character(result$doc_metrics$Metric))
  
  # Value must be character (your example shows strings)
  expect_true(is.character(result$doc_metrics$Value))
  
  # high level structure test
  expect_true(is.list(result))
  expect_named(result, c("has_examples", "has_docs", "doc_metrics"))
  
})


# ---- Helpers ---------------------------------------------------------------

# Build a minimal assessment_results with pluggable 'has_examples'
make_base_assessment_for_examples <- function(hex_obj) {
  list(
    results = list(
      author = list(
        # Structure not actually used because we'll stub extract_maintainer_info()
        maintainer = list(name = "Any", email = "any@example.com")
      ),
      # Target under test:
      has_examples = hex_obj,
      
      # Provide a simple valid has_docs to avoid interference with our focus
      has_docs = data.frame(doc = "README", present = TRUE, stringsAsFactors = FALSE),
      
      # Other metrics (simple scalars) — will be passed through handle_null (stubbed)
      has_bug_reports_url = 1,
      license             = 1,
      has_news            = 0,
      has_source_control  = 1,
      has_vignettes       = 0,
      has_website         = 1,
      news_current        = 1,
      export_help         = 0
    )
  )
}

# Create a stubbed copy of the function so external helpers don't leak into tests
make_stubbed_fun <- function() {
  fn <- generate_doc_metrics_section
  # Stub external helpers referenced by the function
  mockery::stub(fn, "extract_maintainer_info", function(x) "Mock Maintainer <mock@example.com>")
  mockery::stub(fn, "handle_null", function(x) x)  # identity to keep values as-is
  fn
}

# ---- Tests -----------------------------------------------------------------

testthat::test_that("'has_examples' as data.frame is used directly and score attr set to NA_real_", {
  # This should exercise:
  # } else if (is.data.frame(hex)) {
  #   has_examples_df <- hex
  #   attr(has_examples_df, "score") <- NA_real_
  # }
  hex_df <- data.frame(
    name    = c("f1", "f2", "f3"),
    example = c("Has example", "No Example", "no example "),
    stringsAsFactors = FALSE
  )
  
  assessment_results <- make_base_assessment_for_examples(hex_df)
  fn <- make_stubbed_fun()
  
  out <- fn(assessment_results)
  
  # Validate structure
  testthat::expect_true(is.list(out))
  testthat::expect_true("has_examples" %in% names(out))
  has_examples_df <- out$has_examples
  testthat::expect_s3_class(has_examples_df, "data.frame")
  
  # Because the function filters to rows where example == "no example" (case/space-insensitive),
  # we should only keep rows 2 and 3 from the original data.
  testthat::expect_equal(nrow(has_examples_df), 2L)
  testthat::expect_true(all(tolower(trimws(has_examples_df$example)) == "no example"))
  
  # Attribute must be NA_real_
  sc <- attr(has_examples_df, "score")
  testthat::expect_true(is.na(sc))
  testthat::expect_identical(typeof(sc), "double")
})

testthat::test_that("'has_examples' missing (NULL/other) yields empty data.frame and score NA_real_", {
  
  hex <- NULL
  
  assessment_results <- make_base_assessment_for_examples(hex)
  fn <- make_stubbed_fun()
  
  out <- fn(assessment_results)
  
  has_examples_df <- out$has_examples
  testthat::expect_s3_class(has_examples_df, "data.frame")
  testthat::expect_equal(nrow(has_examples_df), 0L)
  testthat::expect_equal(ncol(has_examples_df), 0L)
  
  sc <- attr(has_examples_df, "score")
  testthat::expect_true(is.na(sc))
  testthat::expect_identical(typeof(sc), "double")
})


test_that("generate_pop_metrics_section works correctly", {
  result <- generate_pop_metrics_section(toy_assessment_results)
  expect_equal(result$Metric[1], "Date created")
  expect_equal(result$Value[1], "2016-07-19T14:47:19Z")
  expect_equal(result$Metric[2], "Stars")
  expect_equal(result$Value[2], "422")
  expect_equal(result$Metric[3], "Forks")
  expect_equal(result$Value[3], "45")
  expect_equal(result$Metric[4], "Data Extract Date")
  expect_equal(result$Value[4], "2025-07-02")
  expect_equal(result$Metric[5], "Recent Commits")
  expect_equal(result$Value[5], "0")
  expect_equal(result$Metric[6], "Open Issues")
  expect_equal(result$Value[6], "29")
  expect_equal(result$Metric[7], "Downloads Total")
  expect_equal(result$Value[7], "11.4M")
  expect_equal(result$Metric[8], "Downloads Last Month")
  expect_equal(result$Value[8], "299.4K")
})

# Test for generate_deps_section function
# Define the expected output
expected_deps_df <- data.frame(
  Package = c("checkmate", "testthat"),
  Version = c("2.1.0", "3.2.1.1"),
  Type = c("Imports", "Suggests"),
  stringsAsFactors = FALSE
)

expected_import_count <- 1
expected_suggest_count <- 1

# Test the generate_deps_section function
test_that("generate_deps_section works correctly", {
  result <- generate_deps_section(toy_assessment_results)
  
  expect_equal(result$deps_df, expected_deps_df)
  expect_equal(result$import_count, expected_import_count)
  expect_equal(result$suggest_count, expected_suggest_count)
})

# Define the toy assessment_results object
toy_assessment_results_2 <- list(
  results = list(
    rev_deps = c("abcrf", "abjutils", "accessrmd", "accucor", "ace2fastq")
  )
)

# Define the expected output
expected_rev_deps <- c("abcrf", "abjutils", "accessrmd", "accucor", "ace2fastq")

expected_rev_deps_no <- 5

# Test the generate_rev_deps_section function
test_that("generate_rev_deps_section works correctly", {
  result <- generate_rev_deps_section(toy_assessment_results_2)
  
  expect_equal(result$rev_deps_df$Reverse_dependencies, expected_rev_deps)
  expect_equal(result$rev_deps_summary$rev_deps_no, expected_rev_deps_no)
})

# Tests for generate_vulnerabilities_section

# a results list carrying two known vulnerabilities
toy_assessment_results_vulns <- list(
  results = list(
    vulnerabilities = data.frame(
      id         = c("RSEC-2023-6", "RSEC-2023-8"),
      summary    = c("Denial of Service (DoS) vulnerability",
                     "Denial of Service (DoS) vulnerabilities"),
      details    = c("Crafted markdown tables can take O(n * n) time.",
                     "Multiple cmark-gfm vulnerabilities."),
      introduced = c("0.2", "0.2"),
      fixed      = c("1.8", "1.9.2"),
      modified   = c("2025-05-19T19:43:47.903227Z", "2025-05-19T19:43:48.265479Z"),
      published  = c("2023-10-06T05:00:00.600Z", "2023-10-06T05:00:00.600Z"),
      stringsAsFactors = FALSE
    )
  )
)

test_that("generate_vulnerabilities_section returns a table when vulnerabilities are present", {
  result <- generate_vulnerabilities_section(toy_assessment_results_vulns)
  
  expect_s3_class(result, "data.frame")
  expect_named(result, c("ID", "Summary", "Details", "Introduced",
                         "Fixed", "Modified", "Published"))
  expect_equal(nrow(result), 2)
  expect_equal(result$ID, c("RSEC-2023-6", "RSEC-2023-8"))
  expect_equal(result$Fixed, c("1.8", "1.9.2"))
})

test_that("generate_vulnerabilities_section reports a message when an empty data frame is supplied", {
  empty_results <- list(
    results = list(
      vulnerabilities = data.frame(
        id         = character(0),
        summary    = character(0),
        details    = character(0),
        introduced = character(0),
        fixed      = character(0),
        modified   = character(0),
        published  = character(0),
        stringsAsFactors = FALSE
      )
    )
  )
  
  result <- generate_vulnerabilities_section(empty_results)
  
  expect_s3_class(result, "data.frame")
  expect_named(result, "Message")
  expect_equal(result$Message, "No security vulnerabilities")
})

test_that("generate_vulnerabilities_section reports a message when vulnerabilities are absent", {
  result <- generate_vulnerabilities_section(list(results = list()))
  
  expect_s3_class(result, "data.frame")
  expect_named(result, "Message")
  expect_equal(result$Message, "No security vulnerabilities")
})

test_that("generate_trace_matrix_section works correctly with empty trace matrix", {
  # Toy dataset with empty trace matrix
  assessment_results <- list(
    covr_list = list(
      res_cov = list(
        coverage = list(
          totalcoverage = NA,
          filecoverage = NA
        )
      )
    )
  )
  
  file_coverage <- assessment_results$covr_list$res_cov$coverage$filecoverage
  total_coverage <- assessment_results$covr_list$res_cov$coverage$totalcoverage
  
  # Expected output
  expected_output <- data.frame(
    Exported_function = " ",
    Function_type = " ",
    Code_script = " ",
    Documentation = " ",
    Description = "Traceability matrix unsuccessful",
    Test_Coverage = " ",
    stringsAsFactors = FALSE
  )
  
  # Run the function
  result <- 
    generate_trace_matrix_section(total_coverage, file_coverage, assessment_results)
  
  # Check if the result matches the expected output
  expect_equal(result, expected_output)
})

test_that("generate_html_report returns message when directory does not exist", {
  # Mock the fs::dir_exists function to return FALSE
  mockery::stub(generate_html_report, "fs::dir_exists", FALSE)
  
  # Define the output directory
  output_dir <- "mock_output_dir"
  
  # Capture the message output
  expect_message(output_file <- generate_html_report(toy_assessment_results, output_dir), "The output directory does not exist.")
  
  # Check that the output file is NULL
  expect_null(output_file)
})


test_that("generate_html_report creates an HTML report", {
  skip_on_cran()
  # Create a temporary directory for output
  tmp_dir <- withr::local_tempdir()
  
  # Ensure cleanup of all files in tmp_dir
  withr::defer(unlink(tmp_dir, recursive = TRUE), envir = parent.frame())
  
  # Force rendering in CRAN/win-builder
  withr::local_envvar(NOT_CRAN = "true")
  
  # Run the function
  generate_html_report(toy_assessment_results, tmp_dir)
  
  # Find any .html file in tmp_dir
  html_files <- list.files(tmp_dir, pattern = "\\.html$", full.names = TRUE)
  
  # Check that at least one HTML file exists and is non-empty
  expect_true(length(html_files) > 0, info = "No HTML report was generated")
  expect_true(file.info(html_files[1])$size > 0, info = "HTML report is empty")
  
})


# Helper to build a minimal assessment_results with pluggable 'has_docs'
make_base_assessment <- function(has_docs_obj) {
  list(
    results = list(
      author = list(
        maintainer = list(name = "Any Name", email = "any@example.com")
      ),
      # has_examples is exercised but not the focus; we keep it minimal and valid
      has_examples = list(
        data = data.frame(
          `function` = c("f1", "f2"),
          example  = c("Has example", "No Example"),
          stringsAsFactors = FALSE
        ),
        example_score = 0.75
      ),
      # The branch under test:
      has_docs = has_docs_obj,
      
      # The remaining metrics used by the function — provide simple 0/1 values
      has_bug_reports_url = 1,
      license             = 1,
      has_news            = 0,
      has_source_control  = 1,
      has_vignettes       = 0,
      has_website         = 1,
      news_current        = 1,
      export_help         = 0
    )
  )
}

# Utility to create a stubbed copy of the function under test
make_stubbed_fun <- function() {
  # Local copy so stub works on a closure we can call in tests
  fn <- generate_doc_metrics_section
  
  # Stub external helpers referenced by the function
  mockery::stub(fn, "extract_maintainer_info", function(x) "Mock Maintainer <mock@example.com>")
  mockery::stub(fn, "handle_null", function(x) x)  # identity to keep values as-is
  
  fn
}

# ---------------------------------------------------------------------------
# Shared helpers for generate_html_report multi_framework branch tests
# ---------------------------------------------------------------------------

# Minimal assessment_results for generate_html_report that satisfies
# checkmate assertions and provides all tm_list fields accessed after the
# multi_framework if/else block.
make_mf_assessment <- function(covr_list_override) {
  list(
    results  = list(pkg_name = "mypkg", pkg_version = "1.0.0"),
    covr_list = covr_list_override,
    tm_list = list(
      tm = dplyr::tibble(),
      coverage = list(
        high_risk   = dplyr::tibble(),
        medium_risk = dplyr::tibble(),
        low_risk    = dplyr::tibble()
      ),
      function_type = list(
        defunct      = dplyr::tibble(),
        imported     = dplyr::tibble(),
        rexported    = dplyr::tibble(),
        experimental = dplyr::tibble()
      )
    ),
    check_list = list(check_score = 1)
  )
}

# Stub all heavy helpers on a copy of generate_html_report so the test only
# exercises the multi_framework if/else lines (67-74).  Returns the stubbed
# function AND a mutable `captured` environment for inspecting call args.
make_stubbed_html_report <- function() {
  dummy_df      <- data.frame()
  dummy_thresh  <- list(high_max = 0.9, medium_max = 0.7, low_max = 0.5)
  dummy_lic     <- list(high = character(0), medium = character(0), low = character(0))
  dummy_deps    <- list(deps_df = data.frame(), dep_score = 0,
                        import_count = 0L, suggest_count = 0L)
  dummy_revdeps <- list(
    rev_deps_df      = data.frame(Reverse_dependencies = character(0)),
    rev_deps_summary = list(rev_deps_no = 0L, rev_deps_score = 0)
  )
  dummy_docs <- list(
    has_examples = data.frame(),
    has_docs     = data.frame(),
    doc_metrics  = data.frame(Metric = character(0), Value = character(0))
  )
  
  captured <- new.env(parent = emptyenv())
  
  fn <- generate_html_report
  mockery::stub(fn, "generate_risk_summary",            function(...) dummy_df)
  mockery::stub(fn, "generate_risk_details",            function(...) dummy_df)
  mockery::stub(fn, "generate_rcmd_check_section",      function(...) dummy_df)
  mockery::stub(fn, "generate_coverage_section",        function(...) dummy_df)
  mockery::stub(fn, "generate_doc_metrics_section",     function(...) dummy_docs)
  mockery::stub(fn, "generate_pop_metrics_section",     function(...) dummy_df)
  mockery::stub(fn, "generate_deps_section",            function(...) dummy_deps)
  mockery::stub(fn, "generate_rev_deps_section",        function(...) dummy_revdeps)
  mockery::stub(fn, "generate_trace_matrix_section",    function(total_coverage, file_coverage, tm_df) {
    captured$total_coverage <- total_coverage
    captured$file_coverage  <- file_coverage
    dummy_df
  })
  mockery::stub(fn, "generate_fg_trace_matrix_section", function(...) dummy_df)
  mockery::stub(fn, "get_risk_definition",              function(...) list())
  mockery::stub(fn, "extract_thresholds_by_id",         function(...) list())
  mockery::stub(fn, "get_max_thresholds",               function(...) dummy_thresh)
  mockery::stub(fn, "extract_thresholds_by_key",        function(...) list())
  mockery::stub(fn, "get_license_thresholds",           function(...) dummy_lic)
  mockery::stub(fn, "dir_exists",                       function(...) TRUE)
  mockery::stub(fn, "path_abs",                         function(...) "/tmp/report.html")
  mockery::stub(fn, "system.file",                      function(...) "")
  mockery::stub(fn, "render",                           function(...) invisible(NULL))
  
  list(fn = fn, captured = captured)
}

testthat::test_that("multi_framework TRUE: total_coverage = mean of framework percentages", {
  fw1_file_cov <- structure(
    c(80, 60),
    dim      = c(2L),
    dimnames = list(c("R/foo.R", "R/bar.R"))
  )
  
  ar <- make_mf_assessment(list(
    multi_framework = TRUE,
    total_cov       = 0.75,
    frameworks      = list("testthat", "tinytest"),
    results         = list(
      testthat = list(res_cov = list(
        coverage = list(filecoverage = fw1_file_cov, totalcoverage = 75),
        errors = NA, notes = NA
      )),
      tinytest = list(res_cov = list(
        coverage = list(
          filecoverage = structure(90, dim = c(1L), dimnames = list("R/baz.R")),
          totalcoverage = 90
        ),
        errors = NA, notes = NA
      ))
    )
  ))
  
  h <- make_stubbed_html_report()
  withr::with_envvar(c(NOT_CRAN = "true"), h$fn(ar, output_dir = tempdir()))
  
  # mean(75, 90) = 82.5; upstream total_cov (0.75) is ignored
  testthat::expect_equal(h$captured$total_coverage, 82.5)
})

testthat::test_that("multi_framework TRUE: mixed-scale total_cov does not inflate total_coverage", {
  mk <- function(pct) {
    list(res_cov = list(
      coverage = list(
        filecoverage = structure(pct, dim = 1L, dimnames = list("R/a.R")),
        totalcoverage = pct
      ),
      errors = NA, notes = NA
    ))
  }
  
  ar <- make_mf_assessment(list(
    multi_framework = TRUE,
    total_cov       = 22.3,
    frameworks      = c("testthat", "runit"),
    results         = list(testthat = mk(44.9), runit = mk(44.1))
  ))
  
  h <- make_stubbed_html_report()
  withr::with_envvar(c(NOT_CRAN = "true"), h$fn(ar, output_dir = tempdir()))
  
  testthat::expect_equal(h$captured$total_coverage, 44.5)
})

testthat::test_that("multi_framework TRUE: file_coverage skips framework with NULL coverage", {
  fw2_file_cov <- structure(90, dim = 1L, dimnames = list("R/baz.R"))
  
  ar <- make_mf_assessment(list(
    multi_framework = TRUE,
    total_cov       = 0.9,
    frameworks      = c("testthat", "tinytest"),
    results         = list(
      testthat = list(res_cov = list(
        coverage = list(filecoverage = NULL, totalcoverage = NA),
        errors = NA, notes = NA
      )),
      tinytest = list(res_cov = list(
        coverage = list(filecoverage = fw2_file_cov, totalcoverage = 90),
        errors = NA, notes = NA
      ))
    )
  ))
  
  h <- make_stubbed_html_report()
  withr::with_envvar(c(NOT_CRAN = "true"), h$fn(ar, output_dir = tempdir()))
  
  testthat::expect_identical(h$captured$file_coverage, fw2_file_cov)
  testthat::expect_equal(h$captured$total_coverage, 90)
})

testthat::test_that("multi_framework TRUE: file_coverage taken from first framework, not second", {
  fw1_file_cov <- structure(
    c(80, 60),
    dim      = c(2L),
    dimnames = list(c("R/foo.R", "R/bar.R"))
  )
  fw2_file_cov <- structure(
    90,
    dim      = c(1L),
    dimnames = list("R/baz.R")
  )
  
  ar <- make_mf_assessment(list(
    multi_framework = TRUE,
    total_cov       = 0.75,
    frameworks      = list("testthat", "tinytest"),
    results         = list(
      testthat = list(res_cov = list(
        coverage = list(filecoverage = fw1_file_cov, totalcoverage = 75),
        errors = NA, notes = NA
      )),
      tinytest = list(res_cov = list(
        coverage = list(filecoverage = fw2_file_cov, totalcoverage = 90),
        errors = NA, notes = NA
      ))
    )
  ))
  
  h <- make_stubbed_html_report()
  withr::with_envvar(c(NOT_CRAN = "true"), h$fn(ar, output_dir = tempdir()))
  
  # Lines 69-70: first framework ("testthat") filecoverage, NOT "tinytest"
  testthat::expect_identical(h$captured$file_coverage, fw1_file_cov)
  testthat::expect_false(identical(h$captured$file_coverage, fw2_file_cov))
})

testthat::test_that("multi_framework FALSE: falls back to top-level res_cov fields", {
  file_cov <- structure(
    55,
    dim      = c(1L),
    dimnames = list("R/single.R")
  )
  
  ar <- make_mf_assessment(list(
    multi_framework = FALSE,
    res_cov = list(
      coverage = list(filecoverage = file_cov, totalcoverage = 55),
      errors = NA, notes = NA
    )
  ))
  
  h <- make_stubbed_html_report()
  withr::with_envvar(c(NOT_CRAN = "true"), h$fn(ar, output_dir = tempdir()))
  
  # Line 72-73: else branch
  testthat::expect_equal(h$captured$total_coverage, 55)
  testthat::expect_identical(h$captured$file_coverage, file_cov)
})

testthat::test_that("has_docs list with data + has_docs_score sets data.frame and score attr", {
  hdoc <- list(
    data = data.frame(doc = c("README", "NEWS"), present = c(TRUE, TRUE), stringsAsFactors = FALSE),
    has_docs_score = 0.9
  )
  assessment_results <- make_base_assessment(hdoc)
  fn <- make_stubbed_fun()
  
  out <- fn(assessment_results)
  
  testthat::expect_true(is.list(out))
  testthat::expect_true("has_docs" %in% names(out))
  
  has_docs_df <- out$has_docs
  testthat::expect_s3_class(has_docs_df, "data.frame")
  testthat::expect_equal(nrow(has_docs_df), 2L)
  testthat::expect_equal(attr(has_docs_df, "score"), 0.9, tolerance = 1e-12)
})

testthat::test_that("has_docs list with data + NULL has_docs_score falls back to NA_real_", {
  hdoc <- list(
    data = data.frame(doc = "README", present = TRUE, stringsAsFactors = FALSE),
    has_docs_score = NULL
  )
  assessment_results <- make_base_assessment(hdoc)
  fn <- make_stubbed_fun()
  
  out <- fn(assessment_results)
  
  has_docs_df <- out$has_docs
  testthat::expect_s3_class(has_docs_df, "data.frame")
  testthat::expect_equal(nrow(has_docs_df), 1L)
  
  sc <- attr(has_docs_df, "score")
  testthat::expect_true(is.na(sc))
  # Confirm numeric NA (NA_real_) — typeof should be "double"
  testthat::expect_identical(typeof(sc), "double")
})

testthat::test_that("has_docs data.frame path returns input data.frame and score attr NA_real_", {
  hdoc <- data.frame(
    doc = c("README", "VIGNETTE"),
    present = c(TRUE, FALSE),
    stringsAsFactors = FALSE
  )
  assessment_results <- make_base_assessment(hdoc)
  fn <- make_stubbed_fun()
  
  out <- fn(assessment_results)
  
  has_docs_df <- out$has_docs
  testthat::expect_s3_class(has_docs_df, "data.frame")
  testthat::expect_equal(nrow(has_docs_df), 2L)
  # Score attribute must be NA_real_
  sc <- attr(has_docs_df, "score")
  testthat::expect_true(is.na(sc))
  testthat::expect_identical(typeof(sc), "double")
})

testthat::test_that("has_docs fallback path (NULL/other) yields empty data.frame and score attr NA_real_", {
  hdoc <- NULL  # could also be an atomic or list without $data; either triggers the else branch
  assessment_results <- make_base_assessment(hdoc)
  fn <- make_stubbed_fun()
  
  out <- fn(assessment_results)
  
  has_docs_df <- out$has_docs
  testthat::expect_s3_class(has_docs_df, "data.frame")
  testthat::expect_equal(nrow(has_docs_df), 0L)
  testthat::expect_equal(ncol(has_docs_df), 0L)
  
  sc <- attr(has_docs_df, "score")
  testthat::expect_true(is.na(sc))
  testthat::expect_identical(typeof(sc), "double")
})

# ---------------------------------------------------------------------------
# Additional coverage for generate_html_report and its helpers.
# All tests below are fully mocked (no rendering, no network) and CRAN-safe.
# Coverage-array fixtures use the canonical `dim` / `dimnames` attribute names
# (never the deprecated `.Dim` / `.Dimnames` / `.Names` special forms).
# ---------------------------------------------------------------------------

# Minimal single-framework res_cov reused by the report-body tests below.
gh_report_test_res_cov <- function() {
  list(
    coverage = list(
      filecoverage  = structure(55, dim = 1L, dimnames = list("R/single.R")),
      totalcoverage = 55
    ),
    errors = NA,
    notes  = NA
  )
}

testthat::test_that("generate_html_report returns NULL when rmarkdown is not installed", {
  # Covers lines 22-24: the early requireNamespace() guard.
  fn <- generate_html_report
  mockery::stub(fn, "requireNamespace", function(...) FALSE)
  
  testthat::expect_message(
    res <- fn(toy_assessment_results, output_dir = tempdir()),
    "Package 'rmarkdown' is required but not installed."
  )
  testthat::expect_null(res)
})

testthat::test_that("generate_html_report defaults output_dir to the working directory", {
  # Covers lines 32-34: the is.null(output_dir) branch.
  ar <- make_mf_assessment(list(
    multi_framework = FALSE,
    res_cov         = gh_report_test_res_cov()
  ))
  
  h <- make_stubbed_html_report()
  
  withr::with_envvar(c(NOT_CRAN = "false"), {
    testthat::expect_message(
      h$fn(ar, output_dir = NULL),
      "No output directory specified"
    )
  })
})

testthat::test_that("generate_html_report wraps non-data.frame trace matrices in tibbles", {
  # Covers lines 88-89 (high risk), 125-126 (imported) and 134-135 (re-exported):
  # the `if (!is.data.frame(...)) <- dplyr::tibble(...)` guards.  The remaining
  # risk / function-type guards share the same shape and are covered too.
  ar <- make_mf_assessment(list(
    multi_framework = FALSE,
    res_cov         = gh_report_test_res_cov()
  ))
  
  # Replace every tm_list entry with a non-data.frame (a bare numeric scalar).
  ar$tm_list$coverage$high_risk         <- 0
  ar$tm_list$coverage$medium_risk       <- 0
  ar$tm_list$coverage$low_risk          <- 0
  ar$tm_list$function_type$defunct      <- 0
  ar$tm_list$function_type$imported     <- 0
  ar$tm_list$function_type$rexported    <- 0
  ar$tm_list$function_type$experimental <- 0
  
  h <- make_stubbed_html_report()
  
  res <- withr::with_envvar(
    c(NOT_CRAN = "true"),
    h$fn(ar, output_dir = tempdir())
  )
  
  # render() is stubbed to a no-op, so the stubbed path_abs() value is returned.
  testthat::expect_identical(res, "/tmp/report.html")
})

testthat::test_that("generate_html_report skips rendering on CRAN / non-interactive sessions", {
  # Covers lines 241-243: the else branch of the NOT_CRAN / interactive() check.
  # interactive() must be stubbed to FALSE so that NOT_CRAN = "false" reliably
  # triggers the else branch regardless of whether the test runner is interactive.
  ar <- make_mf_assessment(list(
    multi_framework = FALSE,
    res_cov         = gh_report_test_res_cov()
  ))
  
  h <- make_stubbed_html_report()
  mockery::stub(h$fn, "interactive", function() FALSE)
  
  withr::with_envvar(c(NOT_CRAN = "false"), {
    testthat::expect_message(
      res <- h$fn(ar, output_dir = tempdir()),
      "Rendering skipped on CRAN or non-interactive environment."
    )
    testthat::expect_null(res)
  })
})

testthat::test_that("generate_html_report returns NULL if rmarkdown disappears before rendering", {
  # Covers lines 237-240: rmarkdown passes the first guard (line 22) but is
  # unavailable at the render guard (line 226).  A stateful stub returns TRUE
  # on the first call and FALSE on the second.
  ar <- make_mf_assessment(list(
    multi_framework = FALSE,
    res_cov         = gh_report_test_res_cov()
  ))
  
  h  <- make_stubbed_html_report()
  fn <- h$fn
  call_count <- 0L
  mockery::stub(fn, "requireNamespace", function(...) {
    call_count <<- call_count + 1L
    call_count == 1L
  })
  
  withr::with_envvar(c(NOT_CRAN = "true"), {
    testthat::expect_message(
      res <- fn(ar, output_dir = tempdir()),
      "Package 'rmarkdown' is required but not installed."
    )
    testthat::expect_null(res)
  })
})

testthat::test_that("convert_number_to_percent treats values greater than 1 as already-percentages", {
  # Covers line 316: the else branch (value > 1).
  testthat::expect_equal(convert_number_to_percent(75), "75%")
  testthat::expect_equal(convert_number_to_percent(12.34), "12.3%")
})

testthat::test_that("safe_value routes non-numeric, non-NULL values through handle_null", {
  # Covers line 337: the final else branch of safe_value().
  testthat::expect_equal(safe_value("some string"), "some string")
  testthat::expect_equal(safe_value(TRUE), "TRUE")
})

testthat::test_that("generate_risk_summary uses populated host links when present", {
  # Covers lines 469 (Bioconductor), 475 (GitHub) and 481 (CRAN):
  # the else branches that read the actual host links.
  assessment_results <- list(
    results = list(
      pkg_name     = "mockpkg",
      pkg_version  = "1.0.0",
      license_name = "MIT",
      host = list(
        bioconductor_links = "https://bioconductor.org/packages/mockpkg",
        github_links       = "https://github.com/owner/mockpkg",
        cran_links         = "https://cran.r-project.org/package=mockpkg",
        internal_links     = "https://internal.example.com/mockpkg"
      )
    )
  )
  
  result <- generate_risk_summary(assessment_results)
  
  testthat::expect_equal(result$Value[result$Metric == "CRAN link"],
                         "https://cran.r-project.org/package=mockpkg")
  testthat::expect_equal(result$Value[result$Metric == "GitHub repository"],
                         "https://github.com/owner/mockpkg")
  testthat::expect_equal(result$Value[result$Metric == "Bioconductor Link"],
                         "https://bioconductor.org/packages/mockpkg")
})

testthat::test_that("create_file_coverage_df maps NULL error entries to 'N/A'", {
  # Covers line 566: the is.null(x) branch inside the sapply over a list of errors.
  result <- create_file_coverage_df(
    file_names    = "file1.R",
    file_coverage = 50,
    errors        = list(NULL),
    notes         = "note1"
  )
  
  testthat::expect_s3_class(result, "data.frame")
  testthat::expect_equal(result$Errors[1], "N/A")
})

testthat::test_that("create_file_coverage_df flattens list-valued error entries", {
  # Covers line 570: the is.list(x) branch inside the sapply over a list of errors.
  result <- create_file_coverage_df(
    file_names    = "file1.R",
    file_coverage = 50,
    errors        = list(list("first", "second")),
    notes         = "note1"
  )
  
  testthat::expect_s3_class(result, "data.frame")
  testthat::expect_equal(result$Errors[1], "first; second")
})

testthat::test_that("extract_coverage_df delegates to create_file_coverage_df for structured error objects", {
  # Covers line 630: the branch where errors is a callr-style condition list
  # carrying all the expected names.
  res_cov <- list(
    coverage = list(
      filecoverage  = structure(50, dim = 1L, dimnames = list("R/foo.R")),
      totalcoverage = 50
    ),
    errors = list(
      message      = "boom",
      srcref       = NA,
      status       = 1L,
      stdout       = "",
      stderr       = "",
      parent_trace = NA,
      call         = NA,
      procsrcref   = NA,
      parent       = NA
    ),
    notes = NA
  )
  
  result <- extract_coverage_df(res_cov, pkg_name = "mockpkg")
  
  testthat::expect_s3_class(result, "data.frame")
  testthat::expect_identical(colnames(result), c("File", "Coverage", "Errors", "Notes"))
  testthat::expect_equal(result$File[1], "R/foo.R")
  testthat::expect_true(grepl("boom", result$Errors[1]))
})

testthat::test_that("generate_doc_metrics_section maps NULL metric values to NA via map_flag", {
  # Covers line 740: the is.null(x) branch of the local map_flag() helper.
  # make_stubbed_fun() stubs handle_null() to the identity, so a NULL metric
  # value reaches map_flag() as NULL instead of being coerced to "N/A".
  assessment_results <- make_base_assessment(data.frame())
  assessment_results$results$has_bug_reports_url <- NULL  # first metric -> NULL
  
  fn <- make_stubbed_fun()
  out <- fn(assessment_results)
  
  doc_metrics <- out$doc_metrics
  bug_row <- doc_metrics$Value[doc_metrics$Metric == "Has Bug Reports URL"]
  testthat::expect_true(is.na(bug_row))
})

testthat::test_that("generate_pop_metrics_section sets NumericValue to NA when downloads are unavailable", {
  # Covers line 887: the is.character(total_download_n) && == "N/A" branch.
  assessment_results <- list(
    results = list(
      github_data = list(
        created_at           = NA,
        stars                = 0,
        forks                = 0,
        date                 = NA,
        recent_commits_count = 0,
        open_issues          = 0
      ),
      download = list(
        total_download      = NULL,
        last_month_download = 100
      )
    )
  )
  
  result <- generate_pop_metrics_section(assessment_results)
  
  dl_total <- result$NumericValue[result$Metric == "Downloads Total"]
  testthat::expect_true(is.na(dl_total))
  testthat::expect_identical(typeof(dl_total), "double")
})

