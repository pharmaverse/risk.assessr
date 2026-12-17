#' Classify an S7 object
#'
#' Returns the S7 kind of an object using class strings only.
#'
#' @param obj - any R object
#'
#' @return Character kind ("S7 external generic", "S7 generic", "S7 class",
#'   "S7 external class") or NA.
#' @noRd
s7_object_kind <- function(obj) {
  
  kinds <- c(
    S7_external_generic = "S7 external generic",
    S7_generic = "S7 generic",
    S7_class = "S7 class",
    S7_external_class = "S7 external class"
  )
  
  hit <- names(kinds)[names(kinds) %in% class(obj)]
  kind <- if (length(hit) > 0) unname(kinds[[hit[1]]]) else NA_character_
  
  return(kind)
}

#' Collect call heads from an expression
#'
#' Recursively walks an expression and returns the head of every call.
#'
#' @param expr - an R expression, call or symbol
#'
#' @return Character vector of deparsed call heads.
#' @noRd
walk_calls <- function(expr) {
  
  heads <- character(0)
  is_call <- tryCatch(is.call(expr), error = function(e) FALSE)
  
  if (is_call) {
    parts <- as.list(expr)
    head_name <- paste(deparse(parts[[1]]), collapse = "")
    heads <- c(head_name, unlist(lapply(parts, walk_calls)))
  }
  
  return(heads)
}

#' Detect an S7 constructor body
#'
#' Checks whether a function body calls an S7 object constructor.
#'
#' @param body_expr - function body expression
#'
#' @return TRUE if an S7 constructor call head is present, else FALSE.
#' @noRd
is_s7_constructor_body <- function(body_expr) {
  
  constructor_heads <- c(
    "new_object", "S7::new_object", "S7_object", "S7::S7_object",
    "S7::new", "new"
  )
  
  result <- any(walk_calls(body_expr) %in% constructor_heads)
  
  return(result)
}

#' Collect functions from a method environment
#'
#' Recursively gathers functions from nested environments.
#'
#' @param env - environment holding S7 methods
#'
#' @return List of method functions, empty list if none.
#' @noRd
collect_method_env <- function(env) {
  
  items <- lapply(ls(env, all.names = TRUE), function(nm) {
    item <- get(nm, envir = env, inherits = FALSE)
    if (is.environment(item)) {
      collect_method_env(item)
    } else if (is.function(item)) {
      list(item)
    } else {
      list()
    }
  })
  
  result <- Reduce(c, items, list())
  
  return(result)
}

#' Get methods of an S7 generic
#'
#' Extracts method functions of an S7 generic without throwing.
#'
#' @param generic - an S7 generic object
#'
#' @return List of method functions, empty list if none or on failure.
#' @noRd
get_s7_generic_methods <- function(generic) {
  
  result <- list()
  
  if (!requireNamespace("S7", quietly = TRUE)) {
    message("S7 not installed; cannot extract S7 methods")
  } else {
    result <- tryCatch({
      method_env <- S7::prop(generic, "methods")
      if (is.environment(method_env)) collect_method_env(method_env) else list()
    }, error = function(e) list())
    
    if (length(result) == 0) {
      result <- tryCatch({
        found <- utils::getFromNamespace("methods", "S7")(generic)
        if (is.list(found)) found else list()
      }, error = function(e) list())
    }
  }
  
  return(result)
}

#' Format S7 method bodies
#'
#' Deparses method bodies and joins them with blank lines.
#'
#' @param methods - list of method functions
#'
#' @return Single string of method bodies, empty string if none.
#' @noRd
format_s7_method_bodies <- function(methods) {
  
  bodies <- vapply(methods, function(m) {
    body_expr <- tryCatch(suppressWarnings(body(m)), error = function(e) NULL)
    if (is.null(body_expr)) "" else paste(deparse(body_expr), collapse = "\n")
  }, character(1))
  
  result <- paste(bodies, collapse = "\n\n")
  
  return(result)
}

#' Placeholder body for S7 objects
#'
#' Maps an S7 kind to a fixed placeholder body text.
#'
#' @param kind - S7 kind string
#'
#' @return Placeholder string, empty string for unknown kinds.
#' @noRd
s7_placeholder_body <- function(kind) {
  
  placeholders <- c(
    "S7 class" = "<S7 class definition>",
    "S7 external class" = "<S7 external class reference>",
    "S7 external generic" = "<S7 external generic placeholder>"
  )
  
  result <- if (kind %in% names(placeholders)) unname(placeholders[[kind]]) else ""
  
  return(result)
}

#' Describe an S7 class object
#'
#' Builds a summary line (name, parent, properties, abstract) plus the constructor body.
#'
#' @param obj - S7 class object
#'
#' @return Multi-line string, placeholder if nothing readable.
#' @noRd
describe_s7_class <- function(obj) {
  
  read_attr <- function(which) {
    tryCatch(attr(obj, which, exact = TRUE), error = function(e) NULL)
  }
  
  name <- read_attr("name")
  parent <- read_attr("parent")
  properties <- read_attr("properties")
  abstract <- read_attr("abstract")
  
  parent_name <- if (is.null(parent)) {
    NULL
  } else {
    tryCatch(attr(parent, "name", exact = TRUE), error = function(e) NULL)
  }
  
  property_names <- tryCatch(names(properties), error = function(e) NULL)
  
  body_text <- if (is.function(obj)) {
    tryCatch(
      paste(deparse(body(obj)), collapse = "\n"),
      error = function(e) ""
    )
  } else {
    ""
  }
  
  if (is.null(name) && !nzchar(body_text)) {
    result <- s7_placeholder_body("S7 class")
  } else {
    summary_line <- sprintf(
      "S7 class %s; parent: %s; properties: %s; abstract: %s",
      if (is.character(name) && length(name) == 1L) name else "unknown",
      if (is.character(parent_name) && length(parent_name) == 1L) parent_name else "none",
      if (length(property_names)) paste(property_names, collapse = ", ") else "none",
      if (isTRUE(abstract)) "TRUE" else "FALSE"
    )
    result <- if (nzchar(body_text)) paste(summary_line, body_text, sep = "\n") else summary_line
  }
  
  return(result)
}
