test_that("s7_object_kind classifies S7 kinds", {
  expect_equal(s7_object_kind(make_fake_s7_sentinel()), "S7 external generic")
  expect_equal(s7_object_kind(make_fake_s7_generic_with_methods()), "S7 generic")
  expect_equal(s7_object_kind(make_fake_s7_class()), "S7 class")
  expect_equal(s7_object_kind(make_fake_s7_external_class()), "S7 external class")
  both <- structure(list(), class = c("S7_generic", "S7_external_generic"))
  expect_equal(s7_object_kind(both), "S7 external generic")
})

test_that("s7_object_kind returns NA for non S7 objects", {
  expect_true(is.na(s7_object_kind(function(x) x)))
  expect_true(is.na(s7_object_kind(NULL)))
  expect_true(is.na(s7_object_kind(list())))
})

test_that("is_s7_constructor_body detects constructor call heads", {
  expect_true(is_s7_constructor_body(quote(new_object(S7_object(), x = x))))
  expect_true(is_s7_constructor_body(quote(S7::new_object(S7::S7_object(), x = x))))
  expect_true(is_s7_constructor_body(quote(S7::S7_object())))
  expect_true(is_s7_constructor_body(quote(S7::new("A"))))
  expect_true(is_s7_constructor_body(quote(new("A"))))
  expect_true(is_s7_constructor_body(quote({
    if (TRUE) {
      new_object(S7_object())
    }
  })))
})

test_that("is_s7_constructor_body rejects non constructor input", {
  expect_false(is_s7_constructor_body(quote(Gen$new())))
  expect_false(is_s7_constructor_body(quote(paste("new_object("))))
  expect_false(is_s7_constructor_body(NULL))
  expect_false(is_s7_constructor_body("new_object("))
  expect_false(is_s7_constructor_body(quote(x + 1)))
})

test_that("walk_calls handles calls with empty arguments", {
  heads <- walk_calls(quote(x[1, ]))
  expect_true("[" %in% heads)
})

test_that("collect_method_env gathers nested functions and ignores others", {
  result <- collect_method_env(make_nested_method_env())
  expect_length(result, 2)
  expect_true(all(vapply(result, is.function, logical(1))))
})

test_that("collect_method_env returns empty list for empty env", {
  expect_equal(collect_method_env(new.env()), list())
})

test_that("get_s7_generic_methods reports missing S7", {
  mockery::stub(get_s7_generic_methods, "requireNamespace", function(...) FALSE)
  expect_message(result <- get_s7_generic_methods(make_fake_s7_generic_with_methods()), "S7 not installed")
  expect_equal(result, list())
})

test_that("get_s7_generic_methods reads the methods environment", {
  mockery::stub(get_s7_generic_methods, "requireNamespace", function(...) TRUE)
  mockery::stub(get_s7_generic_methods, "S7::prop", function(...) make_nested_method_env())
  result <- get_s7_generic_methods(make_fake_s7_generic_with_methods())
  expect_length(result, 2)
})

test_that("get_s7_generic_methods falls back to the internal methods function", {
  mockery::stub(get_s7_generic_methods, "requireNamespace", function(...) TRUE)
  mockery::stub(get_s7_generic_methods, "S7::prop", function(...) stop("no prop"))
  mockery::stub(get_s7_generic_methods, "utils::getFromNamespace", function(...) function(g) list(function(x) x))
  expect_length(get_s7_generic_methods(make_fake_s7_generic_with_methods()), 1)
  
  mockery::stub(get_s7_generic_methods, "S7::prop", function(...) NULL)
  expect_length(get_s7_generic_methods(make_fake_s7_generic_with_methods()), 1)
})

test_that("get_s7_generic_methods returns empty list when all steps fail", {
  mockery::stub(get_s7_generic_methods, "requireNamespace", function(...) TRUE)
  mockery::stub(get_s7_generic_methods, "S7::prop", function(...) stop("no prop"))
  mockery::stub(get_s7_generic_methods, "utils::getFromNamespace", function(...) stop("no internal"))
  expect_equal(get_s7_generic_methods(make_fake_s7_generic_with_methods()), list())
  
  mockery::stub(get_s7_generic_methods, "utils::getFromNamespace", function(...) function(g) "not a list")
  expect_equal(get_s7_generic_methods(make_fake_s7_generic_with_methods()), list())
})

test_that("format_s7_method_bodies joins bodies with blank lines", {
  result <- format_s7_method_bodies(list(function(x) x + 1, function(x) x * 2))
  expect_true(grepl("x + 1", result, fixed = TRUE))
  expect_true(grepl("\n\n", result, fixed = TRUE))
  expect_true(grepl("x * 2", result, fixed = TRUE))
})

test_that("format_s7_method_bodies handles bad elements and empty input", {
  expect_equal(format_s7_method_bodies(list("not a function")), "")
  expect_equal(format_s7_method_bodies(list()), "")
  
  mockery::stub(format_s7_method_bodies, "body", function(x) stop("bad body"))
  expect_equal(format_s7_method_bodies(list(function(x) x)), "")
})

test_that("s7_placeholder_body maps kinds", {
  expect_equal(s7_placeholder_body("S7 class"), "<S7 class definition>")
  expect_equal(s7_placeholder_body("S7 external class"), "<S7 external class reference>")
  expect_equal(s7_placeholder_body("S7 external generic"), "<S7 external generic placeholder>")
  expect_equal(s7_placeholder_body("other"), "")
  expect_equal(s7_placeholder_body(NA_character_), "")
})

test_that("placeholder bodies do not match the defunct filter regex", {
  kinds <- c("S7 class", "S7 external class", "S7 external generic")
  hits <- vapply(kinds, function(k) {
    grepl("defunct|deprecated|deprec|superseded", s7_placeholder_body(k))
  }, logical(1))
  expect_false(any(hits))
})

test_that("real S7 objects are classified and methods extracted", {
  skip_if_not_installed("S7")
  
  Foo <- S7::new_class("Foo", properties = list(x = S7::class_numeric))
  gen <- S7::new_generic("gen", "x")
  S7::method(gen, Foo) <- function(x) x@x + 1
  
  expect_equal(s7_object_kind(gen), "S7 generic")
  expect_equal(s7_object_kind(Foo), "S7 class")
  
  methods_found <- get_s7_generic_methods(gen)
  expect_length(methods_found, 1)
  expect_true(grepl("x@x + 1", format_s7_method_bodies(methods_found), fixed = TRUE))
})

test_that("real S7 external class is classified on S7 1.0.0 or later", {
  skip_if_not_installed("S7")
  skip_if(utils::packageVersion("S7") < "1.0.0")
  
  ext <- S7::new_external_class("S7", "S7_object")
  expect_equal(s7_object_kind(ext), "S7 external class")
})

test_that("real S7 external generic is classified as external", {
  skip_if_not_installed("S7")
  
  ext_gen <- S7::new_external_generic("base", "print", "x")
  expect_equal(s7_object_kind(ext_gen), "S7 external generic")
})

test_that("custom S7 constructor wrapper is detected", {
  wrapper <- function(x) S7::new_object(S7::S7_object(), x = x)
  expect_true(is_s7_constructor_body(body(wrapper)))
})

make_described_class <- function(name = "Foo", parent = NULL, props = list(a = 1, b = 2), abstract = FALSE) {
  ctor <- function(a, b) S7::new_object(S7::S7_object(), a = a, b = b)
  structure(
    ctor,
    name = name, parent = parent, properties = props, abstract = abstract,
    class = c("S7_class", "S7_object")
  )
}

test_that("describe_s7_class summarises name, parent, properties and constructor", {
  parent <- structure(list(), name = "Base")
  out <- describe_s7_class(make_described_class(parent = parent))
  lines <- strsplit(out, "\n", fixed = TRUE)[[1]]
  expect_equal(lines[1], "S7 class Foo; parent: Base; properties: a, b; abstract: FALSE")
  expect_true(any(grepl("new_object", lines[-1], fixed = TRUE)))
})

test_that("describe_s7_class handles no parent, no properties and abstract", {
  out <- describe_s7_class(make_described_class(props = NULL, abstract = TRUE))
  expect_match(out, "parent: none; properties: none; abstract: TRUE", fixed = TRUE)
})

test_that("describe_s7_class falls back to the placeholder when unreadable", {
  expect_equal(describe_s7_class(make_fake_s7_class()), "<S7 class definition>")
})

test_that("describe_s7_class summary line has no namespace operator or defunct words", {
  out <- describe_s7_class(make_described_class())
  summary_line <- strsplit(out, "\n", fixed = TRUE)[[1]][1]
  expect_false(grepl("::", summary_line, fixed = TRUE))
  expect_false(grepl("defunct|deprecated|deprec|superseded", summary_line, ignore.case = TRUE))
})

test_that("describe_s7_class handles a name-only object", {
  obj <- structure(list(), name = "Only", class = c("S7_class", "S7_object"))
  expect_equal(
    describe_s7_class(obj),
    "S7 class Only; parent: none; properties: none; abstract: FALSE"
  )
})

test_that("describe_s7_class works on a real S7 class", {
  skip_if_not_installed("S7")
  Foo <- S7::new_class("Foo", properties = list(x = S7::class_numeric))
  out <- describe_s7_class(Foo)
  expect_match(out, "^S7 class Foo; parent: S7_object; properties: x; abstract: FALSE")
})
