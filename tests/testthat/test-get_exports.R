test_that("get_exports works correctly with regular functions", {
  skip_on_cran()
  withr::local_options(repos = c(getOption("repos"), CRAN = "http://cran.us.r-project.org"))
  skip_if_repo_unavailable()
  local_offline_network()
  
  # Copy test package to a temp file
  dp_orig <- system.file("test-data", 
                         "test.package.0001_0.1.0.tar.gz",
                         package = "risk.assessr")
  skip_if_test_data_missing(dp_orig)
  dp <- tempfile(fileext = ".tar.gz")
  file.copy(dp_orig, dp)
  
  # Defer cleanup of copied tarball
  withr::defer(unlink(dp), envir = parent.frame())
  
  # Defer cleanup of unpacked source directory
  withr::defer(unlink(pkg_source_path, recursive = TRUE, force = TRUE),
               envir = parent.frame())
  
  # set up package
  install_list <- risk.assessr::set_up_pkg(dp)
  
  build_vignettes <- install_list$build_vignettes
  package_installed <- install_list$package_installed
  pkg_source_path <- install_list$pkg_source_path
  rcmdcheck_args <- install_list$rcmdcheck_args
  
  
  # install package locally to ensure test works
  package_installed <-
    install_package_local(pkg_source_path)
  package_installed <- TRUE
  
  if (package_installed == TRUE ) {
    
    rcmdcheck_args$path <- pkg_source_path
    
    
    # Test case: Normal scenario
    result <- get_exports(pkg_source_path)
    
    expect_equal(result$exported_function, 
                 c("myfunction"))
    expect_equal(result$class, NA_character_)
    expect_equal(result$function_type, 
                 c("regular function"))
  }
})

test_that("get_exports works correctly with no R functions", {
  skip_on_cran()
  withr::local_options(repos = c(getOption("repos"), CRAN = "http://cran.us.r-project.org"))
  skip_if_repo_unavailable()
  local_offline_network()
  
  # Copy test package to a temp file
  dp_orig <- system.file("test-data", 
                         "test.package.0005_0.1.0.tar.gz",
                         package = "risk.assessr")
  skip_if_test_data_missing(dp_orig)
  dp <- tempfile(fileext = ".tar.gz")
  file.copy(dp_orig, dp)
  
  # Defer cleanup of copied tarball
  withr::defer(unlink(dp), envir = parent.frame())
  
  # Defer cleanup of unpacked source directory
  withr::defer(unlink(pkg_source_path, recursive = TRUE, force = TRUE),
               envir = parent.frame())
  
  # set up package
  install_list <- risk.assessr::set_up_pkg(dp)
  
  build_vignettes <- install_list$build_vignettes
  package_installed <- install_list$package_installed
  pkg_source_path <- install_list$pkg_source_path
  rcmdcheck_args <- install_list$rcmdcheck_args
  
  
  # install package locally to ensure test works
  package_installed <-
    install_package_local(pkg_source_path)
  package_installed <- TRUE
  
  if (package_installed == TRUE ) {
    
    rcmdcheck_args$path <- pkg_source_path
    
    
    # Test case: Normal scenario
    result <- get_exports(pkg_source_path)
    
    # Check it's a tibble
    expect_true(tibble::is_tibble(result))
    
    # Check number of columns
    expect_equal(ncol(result), 5)
    
    # Check column names
    expect_named(result, c("exported_function", "class", "function_type", "function_body", "where"))
    
    
    # Check number of rows
    expect_equal(nrow(result), 1)
    
  }
})


test_that("get_r6_methods_details extracts and formats R6 method bodies", {
  # Create a mock R6 class with public methods
  MockClass <- R6::R6Class("MockClass",
                           public = list(
                             method_one = function(x) {
                               x + 1
                             },
                             method_two = function(y) {
                               y * 2
                             }
                           )
  )
  
  # Call the function with the mock class
  result <- get_r6_methods_details(MockClass)
  
  # Check that the result is a character string
  expect_type(result, "list")
  
  # Check that method names and bodies are included
  # Check method one
  expect_equal(result[[1]]$name, "method_one")
  expect_true(any(grepl("x \\+ 1", result[[1]]$body)))
  
  # Check method two
  expect_equal(result[[2]]$name, "method_two")
  expect_true(any(grepl("y \\* 2", result[[2]]$body)))
  
})

test_that("get_exports works correctly with nonstandard NAMESPACE", {
  skip_on_cran()
  withr::local_options(repos = c(getOption("repos"), CRAN = "http://cran.us.r-project.org"))
  skip_if_repo_unavailable()
  local_offline_network()
  
  # Copy test package to a temp file
  dp_orig <- system.file("test-data", 
                         "test.package.0012_0.1.0.tar.gz",
                         package = "risk.assessr")
  skip_if_test_data_missing(dp_orig)
  dp <- tempfile(fileext = ".tar.gz")
  file.copy(dp_orig, dp)
  
  # Defer cleanup of copied tarball
  withr::defer(unlink(dp), envir = parent.frame())
  
  # Defer cleanup of unpacked source directory
  withr::defer(unlink(pkg_source_path, recursive = TRUE, force = TRUE),
               envir = parent.frame())
  
  # set up package
  install_list <- risk.assessr::set_up_pkg(dp)
  
  build_vignettes <- install_list$build_vignettes
  package_installed <- install_list$package_installed
  pkg_source_path <- install_list$pkg_source_path
  rcmdcheck_args <- install_list$rcmdcheck_args
  
  
  # install package locally to ensure test works
  package_installed <-
    install_package_local(pkg_source_path)
  package_installed <- TRUE
  
  if (package_installed == TRUE ) {
    
    rcmdcheck_args$path <- pkg_source_path
    
    # Test case: Normal scenario
    suppressWarnings(result <- get_exports(pkg_source_path))
    
    expect_equal(result$exported_function,
                 c("fetch_ggproto", "as.list.AMap", "make_proto_method",
                   "length.AMap", "AMap", "$.ggproto", ".pt"))
    expect_equal(result$class,
                 c(NA_character_, NA_character_, NA_character_, NA_character_,  
                   NA_character_, NA_character_, NA_character_))
    expect_equal(result$function_type,
                 c("regular function", "regular function, R6 class generator",
                   "regular function", "regular function, R6 class generator",
                   "non-function or helper, R6 class", 
                   "S4 method, S4 generic", "numeric"
                 ))
    
    # Check dimensions
    expect_equal(nrow(result), 7)
    expect_equal(ncol(result), 5)
    
    # Check column names
    expect_named(result, c("exported_function", "class", "function_type", "function_body", "where"))
    
    # Check types
    expect_type(result$exported_function, "character")
    expect_type(result$class, "character")
    expect_type(result$function_type, "character")
    expect_type(result$function_body, "character")
    expect_type(result$where, "character")
    
    # Check specific values (example: first row)
    expect_equal(result$exported_function[1], "fetch_ggproto")
    expect_equal(result$function_type[1], "regular function")
    expect_equal(result$where[1], "test.package.0012")
    
    # Check for NA in class column
    expect_true(is.na(result$class[1]))
    
    # Check that function_body is not empty
    expect_true(nchar(result$function_body[1]) > 0)
    
  }
})

test_that("get_exports works correctly with S3 functions", {
  skip_on_cran()
  withr::local_options(repos = c(getOption("repos"), CRAN = "http://cran.us.r-project.org"))
  skip_if_repo_unavailable()
  local_offline_network()
  
  # Copy test package to a temp file
  dp_orig <- system.file("test-data", 
                         "test.package.0009_0.1.0.tar.gz",
                         package = "risk.assessr")
  skip_if_test_data_missing(dp_orig)
  dp <- tempfile(fileext = ".tar.gz")
  file.copy(dp_orig, dp)
  
  # Defer cleanup of copied tarball
  withr::defer(unlink(dp), envir = parent.frame())
  
  # Defer cleanup of unpacked source directory
  withr::defer(unlink(pkg_source_path, recursive = TRUE, force = TRUE),
               envir = parent.frame())
  
  # set up package
  install_list <- risk.assessr::set_up_pkg(dp)
  
  build_vignettes <- install_list$build_vignettes
  package_installed <- install_list$package_installed
  pkg_source_path <- install_list$pkg_source_path
  rcmdcheck_args <- install_list$rcmdcheck_args
  
  
  # install package locally to ensure test works
  package_installed <-
    install_package_local(pkg_source_path)
  package_installed <- TRUE
  
  if (package_installed == TRUE ) {
    
    rcmdcheck_args$path <- pkg_source_path
    
    
    # Test case: Normal scenario
    result <- get_exports(pkg_source_path)
    
    expect_equal(result$exported_function, 
                 c("filter_first_two_rows_y", "myfunction",
                   "filter_first_three_rows", "filter_first_three_rows"))
    expect_equal(result$class, 
                 c(NA, NA, "dataframe_with_y", "list"))
    expect_equal(result$function_type, 
                 c("regular function", "regular function",
                   "S3 method", "S3 method"))
  }
})

test_that("get_exports works correctly with S4 functions", {
  skip_on_cran()
  withr::local_options(repos = c(getOption("repos"), CRAN = "http://cran.us.r-project.org"))
  skip_if_repo_unavailable()
  local_offline_network()
  
  # Copy test package to a temp file
  dp_orig <- system.file("test-data", 
                         "test.package.0010_0.1.0.tar.gz",
                         package = "risk.assessr")
  skip_if_test_data_missing(dp_orig)
  dp <- tempfile(fileext = ".tar.gz")
  file.copy(dp_orig, dp)
  
  # Defer cleanup of copied tarball
  withr::defer(unlink(dp), envir = parent.frame())
  
  # Defer cleanup of unpacked source directory
  withr::defer(unlink(pkg_source_path, recursive = TRUE, force = TRUE),
               envir = parent.frame())
  
  # set up package
  install_list <- risk.assessr::set_up_pkg(dp)
  
  build_vignettes <- install_list$build_vignettes
  package_installed <- install_list$package_installed
  pkg_source_path <- install_list$pkg_source_path
  rcmdcheck_args <- install_list$rcmdcheck_args
  
  
  # install package locally to ensure test works
  package_installed <-
    install_package_local(pkg_source_path)
  package_installed <- TRUE
  
  if (package_installed == TRUE ) {
    
    rcmdcheck_args$path <- pkg_source_path
    
    
    # Test case: Normal scenario
    result <- get_exports(pkg_source_path)
    
    expect_equal(result$exported_function, 
                 c("addOne"))
    expect_equal(result$class, 
                 c(NA_character_))
    expect_equal(result$function_type, 
                 c("S4 method, S4 generic"))
  }
})

test_that("get_exports works correctly with R6 functions", {
  skip_on_cran()
  withr::local_options(repos = c(getOption("repos"), CRAN = "http://cran.us.r-project.org"))
  skip_if_repo_unavailable()
  local_offline_network()
  
  # Copy test package to a temp file
  dp_orig <- system.file("test-data", 
                         "test.package.0011_0.1.0.tar.gz",
                         package = "risk.assessr")
  skip_if_test_data_missing(dp_orig)
  dp <- tempfile(fileext = ".tar.gz")
  file.copy(dp_orig, dp)
  
  # Defer cleanup of copied tarball
  withr::defer(unlink(dp), envir = parent.frame())
  
  # Defer cleanup of unpacked source directory
  withr::defer(unlink(pkg_source_path, recursive = TRUE, force = TRUE),
               envir = parent.frame())
  
  # set up package
  install_list <- risk.assessr::set_up_pkg(dp)
  
  build_vignettes <- install_list$build_vignettes
  package_installed <- install_list$package_installed
  pkg_source_path <- install_list$pkg_source_path
  rcmdcheck_args <- install_list$rcmdcheck_args
  
  
  # install package locally to ensure test works
  package_installed <-
    install_package_local(pkg_source_path)
  package_installed <- TRUE
  
  if (package_installed == TRUE ) {
    
    rcmdcheck_args$path <- pkg_source_path
    
    # Test case: Normal scenario
    result <- get_exports(pkg_source_path)
    
    expect_equal(result$exported_function, 
                 c(".pt", "\"$\"",
                   "as.list", "length", "$"))
    expect_equal(result$class, 
                 c(NA, "ggproto", "AMap", "AMap", "ggproto"))
    expect_equal(result$function_type, 
                 c("numeric", "S3 method", "S3 generic function", 
                   "S3 method", "S4 method, S4 generic"))
  }
})

test_that("S4 generics are correctly processed from exportMethods", {
  nsInfo <- list(
    exports = character(),
    S3methods = NULL,
    exportMethods = c("foo", "bar", "baz") # S4 generics
  )
  
  func_method <- character()
  class <- character()
  function_types <- character()
  
  s4_methods_raw <- nsInfo$exportMethods
  
  if (is.character(s4_methods_raw)) {
    s4_generics <- unique(s4_methods_raw)
    func_method <- c(func_method, s4_generics)
    class <- c(class, rep(NA, length(s4_generics)))
    function_types <- c(function_types, rep("S4 generic", length(s4_generics)))
  }
  
  expect_equal(func_method, c("foo", "bar", "baz"))
  expect_equal(class, rep(NA_character_, 3))
  expect_equal(function_types, rep("S4 generic", 3))
})

test_that("S4 methods are correctly processed from exportMethods", {
  nsInfo <- list(
    exports = character(),
    S3methods = NULL,
    exportMethods = list(
      c("foo", "MyClass"),
      c("bar", "YourClass"),
      c("baz", NA), # Should be filtered out
      c("qux") # Invalid (length < 2)
    )
  )
  
  func_method <- character()
  class <- character()
  function_types <- character()
  
  s4_methods_raw <- nsInfo$exportMethods
  
  if (is.list(s4_methods_raw)) {
    valid_s4_methods <- Filter(function(x) is.character(x) && length(x) >= 2 && !is.na(x[[2]]), s4_methods_raw)
    
    if (length(valid_s4_methods) > 0) {
      s4_func_names <- sapply(valid_s4_methods, `[[`, 1)
      s4_classes <- sapply(valid_s4_methods, `[[`, 2)
      
      s4_df <- unique(data.frame(func = s4_func_names, class = s4_classes, stringsAsFactors = FALSE))
      
      func_method <- c(func_method, s4_df$func)
      class <- c(class, s4_df$class)
      function_types <- c(function_types, rep("S4 function", nrow(s4_df)))
    }
  }
  
  expect_equal(func_method, c("foo", "bar"))
  expect_equal(class, c("MyClass", "YourClass"))
  expect_equal(function_types, rep("S4 function", 2))
})



test_that("classify_function_body handles regular function", {
  # Mock input row
  row <- list(
    exported_function = "my_func",
    class = NA,
    function_type = NA,
    function_body = NA,
    where = "test.package"
  )
  package_name <- "test.package"
  
  # Stub dependencies
  mockery::stub(classify_function_body, "get", function(name, envir) {
    function(x) x + 1  # mock function
  })
  mockery::stub(classify_function_body, "methods::isGeneric", function(name) FALSE)
  mockery::stub(classify_function_body, "get_s3_method", function(generic, class, package) NULL)
  mockery::stub(classify_function_body, "check_ggproto", function(value) FALSE)
  mockery::stub(classify_function_body, "function_is_ggproto", function(value) FALSE)
  
  result <- classify_function_body(row, package_name)
  
  expect_equal(result$function_type, "regular function")
  expect_equal(result$function_body, "x + 1")
})


test_that("classify_function_body handles S3 method with R6 class generator", {
  row <- list(
    exported_function = "my_s3_func",
    class = "MyClass",
    function_type = "S3 function",
    function_body = NA,
    where = "test.package"
  )
  package_name <- "test.package"
  
  # Mock S3 method return
  mock_func <- function(x) x
  mock_s3 <- list(
    func = mock_func,
    has_r6_class = FALSE,
    has_r6_generator = TRUE
  )
  
  mockery::stub(classify_function_body, "get_s3_method", function(generic, class, package) mock_s3)
  mockery::stub(classify_function_body, "methods::isGeneric", function(name) FALSE)
  
  result <- classify_function_body(row, package_name)
  
  expect_equal(result$class, "MyClass")
  expect_equal(result$function_type, "regular function, R6 class generator")
  expect_true(grepl("function", result$function_body))
})


test_that("classify_function_body handles S7 generic with methods", {
  row <- list(
    exported_function = "my_s7_generic",
    class = NA,
    function_type = "S7 generic",
    function_body = NA,
    where = "test.package"
  )
  package_name <- "test.package"
  
  # Mock S7 generic object
  mock_s7_generic <- structure(list(), class = "S7_generic")
  
  # Mock S7 methods
  mock_method1 <- function(x) { x }
  mock_method2 <- function(x) { x * 2 }
  
  # Stub get to return the S7 generic object
  mockery::stub(classify_function_body, "get", function(name, envir) mock_s7_generic)
  
  # Stub the method extraction helper to return mock methods
  mockery::stub(classify_function_body, "get_s7_generic_methods", function(generic) list(mock_method1, mock_method2))
  
  result <- classify_function_body(row, package_name)
  
  expect_equal(result$class, NA)
  expect_equal(result$function_type, "S7 generic")
  expect_true(grepl("x \\* 2", result$function_body))
})


test_that("classify_function_body handles S7 constructor", {
  row <- list(
    exported_function = "new_s7",
    class = NA,
    function_type = NA,
    function_body = NA,
    where = "test.package"
  )
  package_name <- "test.package"
  
  mock_constructor <- function() {
    S7::new("MyClass")
  }
  
  mockery::stub(classify_function_body, "get", function(name, envir) mock_constructor)
  mockery::stub(classify_function_body, "methods::isGeneric", function(name) FALSE)
  mockery::stub(classify_function_body, "get_s3_method", function(generic, class, package) NULL)
  
  result <- classify_function_body(row, package_name)
  
  expect_equal(result$class, NA)
  expect_equal(result$function_type, "S7 constructor")
  expect_true(grepl("S7::new", result$function_body))
})


test_that("classify_function_body handles S4 generic and method", {
  row <- list(
    exported_function = "my_s4_func",
    class = NA,
    function_type = NA,
    function_body = NA,
    where = "test.package"
  )
  package_name <- "test.package"
  
  mockery::stub(classify_function_body, "methods::isGeneric", function(name) TRUE)
  mockery::stub(classify_function_body, "get_all_s4_methods", function(name) {
    list(
      is_generic = TRUE,
      has_methods = TRUE,
      bodies = c("method1_body", "method2_body")
    )
  })
  
  result <- classify_function_body(row, package_name)
  
  expect_equal(result$class, NA)
  expect_equal(result$function_type, "S4 method, S4 generic")
  expect_true(grepl("method1_body", result$function_body))
})


test_that("classify_function_body handles ggproto object", {
  row <- list(
    exported_function = "my_ggproto",
    class = NA,
    function_type = NA,
    function_body = NA,
    where = "test.package"
  )
  package_name <- "test.package"
  
  mockery::stub(classify_function_body, "get", function(name, envir) "ggproto_object")
  mockery::stub(classify_function_body, "check_ggproto", function(value) TRUE)
  mockery::stub(classify_function_body, "function_is_ggproto", function(value) TRUE)
  mockery::stub(classify_function_body, "extract_ggproto_methods", function(value) {
    quote({ print("ggproto method") })
  })
  
  result <- classify_function_body(row, package_name)
  
  expect_equal(result$class, NA)
  expect_equal(result$function_type, "ggproto")
  expect_true(grepl("ggproto method", result$function_body))
})


test_that("classify_function_body handles R6 class generator", {
  row <- list(
    exported_function = "my_r6_class",
    class = NA,
    function_type = NA,
    function_body = NA,
    where = "test.package"
  )
  package_name <- "test.package"
  
  mock_r6 <- structure(list(), class = "R6ClassGenerator")
  
  mockery::stub(classify_function_body, "get", function(name, envir) mock_r6)
  mockery::stub(classify_function_body, "check_ggproto", function(value) FALSE)
  mockery::stub(classify_function_body, "get_r6_methods_details", function(value) "R6 method details")
  
  result <- classify_function_body(row, package_name)
  
  expect_equal(result$class, NA)
  expect_equal(result$function_type, "R6 Class Generator")
  expect_equal(result$function_body, "R6 method details")
})

# Define a mock ggproto object
mock_ggproto <- list(
  method1 = function() { print("Method 1") },
  method2 = function() { print("Method 2") },
  non_function = "Not a function"
)

# Test the extract_ggproto_methods function
test_that("extract_ggproto_methods extracts methods correctly", {
  # Mock the ggproto object
  mock_obj <- mock_ggproto
  
  # Call the function with the mock object
  result <- extract_ggproto_methods(mock_obj)
  
  # Expected result
  expected_result <- paste(
    paste(deparse(body(mock_obj$method1)), collapse = "\n"),
    paste(deparse(body(mock_obj$method2)), collapse = "\n"),
    sep = "\n\n"
  )
  
  # Check if the result matches the expected result
  expect_equal(result, expected_result)
})


test_that("preprocess_func_full_name works for usual S3 functions", {
  func_full_name <- "dplyr::summarise.grouped_df"
  result <- preprocess_func_full_name(func_full_name)
  expect_equal(result$package, "dplyr")
  expect_equal(result$generic, "summarise")
  expect_equal(result$class, "grouped_df")
})


test_that("preprocess_func_full_name works for specific S3 functions with :::", {
  result <- preprocess_func_full_name("dplyr::filter_bullets.dplyr:::filter_incompatible_size")
  expect_equal(result$package, "dplyr")
  expect_equal(result$generic, "filter_bullets")
  expect_equal(result$class, "dplyr:::filter_incompatible_size")
})

test_that("preprocess_func_full_name works for specific S3 functions with multiple :::", {
  result <- preprocess_func_full_name("dplyr::mutate_bullets.dplyr:::mutate_constant_recycle_error")
  expect_equal(result$package, "dplyr")
  expect_equal(result$generic, "mutate_bullets")
  expect_equal(result$class, "dplyr:::mutate_constant_recycle_error")
})

test_that("preprocess_func_full_name works for usual S3 functions without :::", {
  result <- preprocess_func_full_name("dplyr::inner_join::data.frame")
  expect_equal(result$package, "dplyr")
  expect_equal(result$generic, "inner_join")
  expect_equal(result$class, "")
})

test_that("preprocess_func_full_name works for functions without namespace qualifier", {
  func_full_name <- "mean.default"
  result <- preprocess_func_full_name(func_full_name)
  expect_null(result$package)
  expect_null(result$generic) # Because generic is not set in this branch
  expect_equal(result$generic_clean, "") # generic is NULL, so clean should be ""
  expect_null(result$class) # class is not set in this branch
})


test_that("preprocess_func_full_name wraps infix operators in backticks if not already wrapped", {
  func_full_name <- "%/%"
  result <- preprocess_func_full_name(func_full_name)
  expect_null(result$package)
  expect_equal(result$generic, "`%/%`")
  expect_equal(result$generic_clean, "%/%")
  expect_equal(result$class, "")
})

test_that("preprocess_func_full_name keeps already backtick-wrapped infix operators unchanged", {
  func_full_name <- "`%in%`"
  result <- preprocess_func_full_name(func_full_name)
  expect_null(result$package)
  expect_equal(result$generic, "`%in%`")
  expect_equal(result$generic_clean, "%in%")
  expect_equal(result$class, "")
})


test_that("preprocess_func_full_name handles double-dot forms like ..1", {
  func_full_name <- "..1"
  result <- preprocess_func_full_name(func_full_name)
  expect_null(result$package)
  expect_equal(result$generic, "..1")
  expect_equal(result$generic_clean, "..1")
  expect_equal(result$class, "..1")
})

test_that("preprocess_func_full_name handles exactly ..", {
  func_full_name <- ".."
  result <- preprocess_func_full_name(func_full_name)
  expect_null(result$package)
  expect_equal(result$generic, "..")
  expect_equal(result$generic_clean, "..")
  expect_equal(result$class, "..")
})

test_that("generic is adjusted correctly if it contains '::'", {
  result <- preprocess_func_full_name("dplyr::filter_bullets.dplyr:::filter_incompatible_size")
  expect_equal(result$package, "dplyr")
  expect_equal(result$generic, "filter_bullets")  # Test for adjusted generic
  expect_equal(result$class, "dplyr:::filter_incompatible_size")
})


test_that("get_exports returns fallback tibble when R folder is missing", {
  # Mock package path
  pkg_source_path <- "/fake/path/to/package"
  package_name <- "testpkg"
  
  # Stub contains_r_folder to return FALSE
  mockery::stub(get_exports, "contains_r_folder", function(path) FALSE)
  
  # Stub extract_package_name to return mocked package name
  mockery::stub(get_exports, "extract_package_name", function(path) package_name)
  
  # Run the function
  result <- get_exports(pkg_source_path)
  
  # Expected package name from path
  expected_pkg_name <- basename(pkg_source_path)
  
  # Check structure and values
  expect_true(tibble::is_tibble(result))
  expect_equal(nrow(result), 1)
  expect_equal(result$exported_function, NA)
  expect_equal(result$class, NA)
  expect_equal(result$function_type, NA)
  expect_equal(result$function_body, "No R folder found in the package source path")
  
})

test_that("extract_exported_function_info builds initial result tibble with mocked namespace info", {
  pkg_source_path <- "/fake/path/testpkg"
  package_name <- "testpkg"
  
  # Mock namespace info
  nsInfo <- list(
    exports = c("fun1", "fun2"),
    S3methods = matrix(c("print", "summary", "MyClass", "MyClass"), ncol = 2),
    exportMethods = list(c("show", "MyClass"), c("plot", "MyClass"))
  )
  
  # Stub parseNamespaceFile to return mocked nsInfo
  mockery::stub(extract_exported_function_info, "parseNamespaceFile", function(pkg, lib, mustExist) nsInfo)
  
  # Stub getExportedValue to return mock objects
  mockery::stub(extract_exported_function_info, "getExportedValue", function(pkg, name) {
    if (name == "fun1") {
      structure(list(), class = "S7_generic")
    } else if (name == "fun2") {
      function(x) x  # regular function
    } else {
      NULL
    }
  })
  
  # Stub getNamespaceExports to return fallback exports (not used here)
  mockery::stub(extract_exported_function_info, "getNamespaceExports", function(pkg) character(0))
  
  result <- extract_exported_function_info(pkg_source_path, package_name)
  
  expect_true(tibble::is_tibble(result))
  expect_true(all(c("exported_function", "class", "function_type", "function_body", "where") %in% names(result)))
  expect_equal(result$where, rep(package_name, nrow(result)))
  expect_true("fun1" %in% result$exported_function)
  expect_true("fun2" %in% result$exported_function)
  expect_true("print" %in% result$exported_function)
  expect_true("show" %in% result$exported_function)
  expect_true("S7 generic" %in% result$function_type)
  expect_true("S3 method" %in% result$function_type)
  expect_true("S4 function" %in% result$function_type)
  expect_true("regular function" %in% result$function_type)
})


test_that("returns NULL when getExportedValue returns NULL", {
  pkg_source_path <- "/fake/path/testpkg"
  package_name <- "testpkg"
  
  nsInfo <- list(exports = c("fun1"))
  
  mockery::stub(extract_exported_function_info, "parseNamespaceFile", function(...) nsInfo)
  mockery::stub(extract_exported_function_info, "getExportedValue", function(...) NULL)
  mockery::stub(extract_exported_function_info, "getNamespaceExports", function(...) character(0))
  
  result <- extract_exported_function_info(pkg_source_path, package_name)
  
  expect_equal(nrow(result), 1)
})


test_that("detects S7 class", {
  pkg_source_path <- "/fake/path/testpkg"
  package_name <- "testpkg"
  
  nsInfo <- list(exports = c("fun1"))
  
  mockery::stub(extract_exported_function_info, "parseNamespaceFile", function(...) nsInfo)
  mockery::stub(extract_exported_function_info, "getExportedValue", function(...) structure(list(), class = "S7_class"))
  mockery::stub(extract_exported_function_info, "getNamespaceExports", function(...) character(0))
  
  result <- extract_exported_function_info(pkg_source_path, package_name)
  
  expect_equal(result$function_type, "S7 class")
})


test_that("detects S7 constructor from function body", {
  pkg_source_path <- "/fake/path/testpkg"
  package_name <- "testpkg"
  
  nsInfo <- list(exports = c("fun1"))
  
  mock_fun <- function(x) {
    S7::new("MyClass")
  }
  
  mockery::stub(extract_exported_function_info, "parseNamespaceFile", function(...) nsInfo)
  mockery::stub(extract_exported_function_info, "getExportedValue", function(...) mock_fun)
  mockery::stub(extract_exported_function_info, "getNamespaceExports", function(...) character(0))
  
  result <- extract_exported_function_info(pkg_source_path, package_name)
  
  expect_equal(result$function_type, "S7 constructor")
})


test_that("handles NA in class column", {
  pkg_source_path <- "/fake/path/testpkg"
  package_name <- "testpkg"
  
  nsInfo <- list(exports = c("fun1"))
  
  mockery::stub(extract_exported_function_info, "parseNamespaceFile", function(...) nsInfo)
  mockery::stub(extract_exported_function_info, "getExportedValue", function(...) structure(list(), class = "S7_generic"))
  mockery::stub(extract_exported_function_info, "getNamespaceExports", function(...) character(0))
  
  result <- extract_exported_function_info(pkg_source_path, package_name)
  
  expect_true(is.na(result$class[1]))
})


test_that("detects S4 generics from exportMethods", {
  pkg_source_path <- "/fake/path/testpkg"
  package_name <- "testpkg"
  
  nsInfo <- list(
    exports = character(0),
    exportMethods = c("show", "plot")
  )
  
  mockery::stub(extract_exported_function_info, "parseNamespaceFile", function(...) nsInfo)
  mockery::stub(extract_exported_function_info, "getNamespaceExports", function(...) character(0))
  
  result <- extract_exported_function_info(pkg_source_path, package_name)
  
  expect_equal(sort(result$function_type), c("S4 generic", "S4 generic"))
  expect_true(all(is.na(result$class)))
})


# ---------------------------------------------------------------------------
# Pure-mock unit tests for previously uncovered branches
# ---------------------------------------------------------------------------

test_that("get_r6_methods_details returns '<not a function>' for non-function members", {
  result <- get_r6_methods_details(make_r6_generator_with_non_func())
  nf <- Filter(function(x) x$name == "non_func_slot", result)
  expect_equal(nf[[1]]$body, "<not a function>")
  real <- Filter(function(x) x$name == "real_method", result)
  expect_true(any(grepl("x", real[[1]]$body)))
})

test_that("function_is_ggproto returns TRUE for ggproto objects and FALSE otherwise", {
  expect_true(risk.assessr:::function_is_ggproto(make_fake_ggproto()))
  expect_false(risk.assessr:::function_is_ggproto(function(x) x))
})

test_that("extract_exported_function_info preserves unresolved exports for helper packages", {
  mockery::stub(
    extract_exported_function_info,
    "parseNamespaceFile",
    function(...) list(exports = c(".data"))
  )
  mockery::stub(
    extract_exported_function_info,
    "getExportedValue",
    function(pkg, name) NULL
  )
  
  result <- extract_exported_function_info("/fake/path/rlang", "rlang")
  
  ue_rows <- result[result$exported_function == ".data", ]
  expect_equal(ue_rows$function_type, "unresolved or helper")
  expect_true(is.na(ue_rows$class))
})

test_that("classify_function_body handles S7 generic with non-empty methods", {
  row <- list(
    exported_function = "my_s7_gen",
    class             = NA,
    function_type     = "S7 generic",
    function_body     = NA,
    where             = "mypkg"
  )
  
  mockery::stub(classify_function_body, "methods::isGeneric", function(n) FALSE)
  mockery::stub(classify_function_body, "asNamespace",        function(x) globalenv())
  mockery::stub(classify_function_body, "get", function(name, envir, ...) {
    if (name == "my_s7_gen") make_fake_s7_generic_with_methods()
    else NULL
  })
  mockery::stub(classify_function_body, "get_s7_generic_methods", function(generic) list(function(x) x + 99L))
  
  result <- classify_function_body(row, "mypkg")
  
  expect_equal(result$function_type, "S7 generic")
  expect_true(grepl("x \\+ 99L", result$function_body))
})

test_that("classify_function_body handles S7 generic with empty methods", {
  row <- list(
    exported_function = "empty_s7_gen",
    class             = NA,
    function_type     = "S7 generic",
    function_body     = NA,
    where             = "mypkg"
  )
  
  mockery::stub(classify_function_body, "methods::isGeneric", function(n) FALSE)
  mockery::stub(classify_function_body, "asNamespace",        function(x) globalenv())
  mockery::stub(classify_function_body, "get", function(name, envir, ...) {
    if (name == "empty_s7_gen") make_fake_s7_generic_no_methods()
    else NULL
  })
  mockery::stub(classify_function_body, "get_s7_generic_methods", function(generic) list())
  
  result <- classify_function_body(row, "mypkg")
  
  expect_equal(result$function_type, "S7 generic")
  expect_true(grepl("x \\* 7L", result$function_body))
})

test_that("classify_function_body handles S7 class type", {
  row <- list(
    exported_function = "MyS7Class",
    class             = NA,
    function_type     = NA,
    function_body     = NA,
    where             = "mypkg"
  )
  
  mockery::stub(classify_function_body, "methods::isGeneric", function(n) FALSE)
  mockery::stub(classify_function_body, "asNamespace",        function(x) globalenv())
  mockery::stub(classify_function_body, "get_s3_method",      function(g, cl, p) NULL)
  mockery::stub(classify_function_body, "get",                function(name, envir, ...) make_fake_s7_class())
  
  result <- classify_function_body(row, "mypkg")
  
  expect_equal(result$function_type, "S7 class")
  expect_equal(result$function_body, "<S7 class definition>")
})

test_that("classify_function_body describes S7 class attributes and constructor", {
  row <- list(
    exported_function = "MyS7Class",
    class             = NA,
    function_type     = NA,
    function_body     = NA,
    where             = "mypkg"
  )
  described <- structure(
    function(a) S7::new_object(S7::S7_object(), a = a),
    name = "MyS7Class", parent = NULL, properties = list(a = 1), abstract = FALSE,
    class = c("S7_class", "S7_object")
  )
  
  mockery::stub(classify_function_body, "methods::isGeneric", function(n) FALSE)
  mockery::stub(classify_function_body, "asNamespace",        function(x) globalenv())
  mockery::stub(classify_function_body, "get_s3_method",      function(g, cl, p) NULL)
  mockery::stub(classify_function_body, "get",                function(name, envir, ...) described)
  
  result <- classify_function_body(row, "mypkg")
  
  expect_equal(result$function_type, "S7 class")
  expect_true(is.na(result$class))
  expect_match(result$function_body, "^S7 class MyS7Class; parent: none; properties: a; abstract: FALSE\n")
  expect_match(result$function_body, "new_object", fixed = TRUE)
})

test_that("classify_function_body handles rlang fake data pronoun", {
  row <- list(
    exported_function = ".data",
    class             = NA,
    function_type     = NA,
    function_body     = NA,
    where             = "mypkg"
  )
  
  mockery::stub(classify_function_body, "methods::isGeneric", function(n) FALSE)
  mockery::stub(classify_function_body, "asNamespace",        function(x) globalenv())
  mockery::stub(classify_function_body, "get_s3_method",      function(g, cl, p) NULL)
  mockery::stub(classify_function_body, "get",                function(name, envir, ...) make_fake_rlang_pronoun())
  
  result <- classify_function_body(row, "mypkg")
  
  expect_equal(result$function_type, "rlang tidy eval")
  expect_equal(result$function_body, "<pronoun> - refer to rlang")
})

test_that("classify_function_body warning handler is reached when body() warns", {
  row <- list(
    exported_function = "warn_func",
    class             = NA,
    function_type     = NA,
    function_body     = NA,
    where             = "mypkg"
  )
  
  call_n <- 0L
  mockery::stub(classify_function_body, "methods::isGeneric", function(n) FALSE)
  mockery::stub(classify_function_body, "asNamespace",        function(x) globalenv())
  mockery::stub(classify_function_body, "get_s3_method",      function(g, cl, p) NULL)
  mockery::stub(classify_function_body, "get",                function(name, envir, ...) function(x) x)
  mockery::stub(classify_function_body, "body", function(f) {
    call_n <<- call_n + 1L
    if (call_n == 1L) NULL
    else { warning("argument is not a function"); NULL }
  })
  
  result <- classify_function_body(row, "mypkg")
  
  expect_equal(result$function_type, "regular function")
})

test_that("classify_function_body error handler is reached when body() errors", {
  row <- list(
    exported_function = "error_func",
    class             = NA,
    function_type     = NA,
    function_body     = NA,
    where             = "mypkg"
  )
  
  call_n <- 0L
  mockery::stub(classify_function_body, "methods::isGeneric", function(n) FALSE)
  mockery::stub(classify_function_body, "asNamespace",        function(x) globalenv())
  mockery::stub(classify_function_body, "get_s3_method",      function(g, cl, p) NULL)
  mockery::stub(classify_function_body, "get",                function(name, envir, ...) function(x) x)
  mockery::stub(classify_function_body, "body", function(f) {
    call_n <<- call_n + 1L
    if (call_n == 1L) NULL
    else stop("simulated body error")
  })
  
  result <- classify_function_body(row, "mypkg")
  
  expect_equal(result$function_type, "regular function")
})

test_that("extract_exported_function_info labels S7 external kinds", {
  nsInfo <- list(exports = c("fun1"))
  mockery::stub(extract_exported_function_info, "parseNamespaceFile", function(...) nsInfo)
  mockery::stub(extract_exported_function_info, "getNamespaceExports", function(...) character(0))
  
  mockery::stub(extract_exported_function_info, "getExportedValue", function(...) make_fake_s7_sentinel())
  expect_equal(extract_exported_function_info("/fake/path/testpkg", "testpkg")$function_type, "S7 external generic")
  
  mockery::stub(extract_exported_function_info, "getExportedValue", function(...) make_fake_s7_external_class())
  expect_equal(extract_exported_function_info("/fake/path/testpkg", "testpkg")$function_type, "S7 external class")
})

test_that("extract_exported_function_info detects unqualified new_object constructor", {
  nsInfo <- list(exports = c("fun1"))
  mock_fun <- function(x) new_object(S7_object(), x = x)
  mockery::stub(extract_exported_function_info, "parseNamespaceFile", function(...) nsInfo)
  mockery::stub(extract_exported_function_info, "getExportedValue", function(...) mock_fun)
  mockery::stub(extract_exported_function_info, "getNamespaceExports", function(...) character(0))
  
  expect_equal(extract_exported_function_info("/fake/path/testpkg", "testpkg")$function_type, "S7 constructor")
})

test_that("extract_exported_function_info treats R6 new() call as regular function", {
  nsInfo <- list(exports = c("fun1"))
  mock_fun <- function() Gen$new()
  mockery::stub(extract_exported_function_info, "parseNamespaceFile", function(...) nsInfo)
  mockery::stub(extract_exported_function_info, "getExportedValue", function(...) mock_fun)
  mockery::stub(extract_exported_function_info, "getNamespaceExports", function(...) character(0))
  
  expect_equal(extract_exported_function_info("/fake/path/testpkg", "testpkg")$function_type, "regular function")
})

test_that("classify_function_body gives placeholder bodies to S7 external rows", {
  make_row <- function(type) {
    list(exported_function = "ext", class = NA, function_type = type, function_body = NA, where = "mypkg")
  }
  
  res_gen <- classify_function_body(make_row("S7 external generic"), "mypkg")
  expect_equal(res_gen$function_body, "<S7 external generic placeholder>")
  expect_equal(res_gen$function_type, "S7 external generic")
  
  res_cls <- classify_function_body(make_row("S7 external class"), "mypkg")
  expect_equal(res_cls$function_body, "<S7 external class reference>")
})

test_that("classify_function_body detects S7 external class from value", {
  row <- list(exported_function = "ExtCls", class = NA, function_type = NA, function_body = NA, where = "mypkg")
  mockery::stub(classify_function_body, "methods::isGeneric", function(n) FALSE)
  mockery::stub(classify_function_body, "asNamespace", function(x) globalenv())
  mockery::stub(classify_function_body, "get_s3_method", function(g, cl, p) NULL)
  mockery::stub(classify_function_body, "get", function(name, envir, ...) make_fake_s7_external_class())
  
  result <- classify_function_body(row, "mypkg")
  
  expect_equal(result$function_type, "S7 external class")
  expect_equal(result$function_body, "<S7 external class reference>")
})

test_that("classify_function_body detects unqualified new_object constructor", {
  row <- list(exported_function = "make", class = NA, function_type = NA, function_body = NA, where = "mypkg")
  mock_constructor <- function(x) new_object(S7_object(), x = x)
  mockery::stub(classify_function_body, "methods::isGeneric", function(n) FALSE)
  mockery::stub(classify_function_body, "asNamespace", function(x) globalenv())
  mockery::stub(classify_function_body, "get_s3_method", function(g, cl, p) NULL)
  mockery::stub(classify_function_body, "get", function(name, envir, ...) mock_constructor)
  
  result <- classify_function_body(row, "mypkg")
  
  expect_equal(result$function_type, "S7 constructor")
  expect_true(grepl("new_object", result$function_body))
})
