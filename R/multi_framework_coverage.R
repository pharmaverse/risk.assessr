#' Detect multi-framework coverage
#'
#' Checks whether a test.assessr coverage list holds results for several testing frameworks.
#'
#' @param covr_list coverage list from test.assessr.
#'
#' @return TRUE if multi-framework, otherwise FALSE.
#' @noRd
is_multi_framework_covr <- function(covr_list) {
  out <- is.list(covr_list) &&
    isTRUE(covr_list$multi_framework) &&
    is.list(covr_list$results) &&
    length(covr_list$results) > 0
  return(out)
}

#' Select coverage object for traceability matrix
#'
#' Returns the whole list for multi-framework packages, otherwise res_cov.
#'
#' @param covr_list coverage list from test.assessr, or NULL.
#'
#' @return NULL, covr_list (multi-framework) or covr_list$res_cov.
#' @noRd
select_func_covr <- function(covr_list) {
  if (is.null(covr_list)) {
    out <- NULL
  } else if (is_multi_framework_covr(covr_list)) {
    out <- covr_list
  } else {
    out <- covr_list$res_cov
  }
  return(out)
}

#' Get total coverage percent of one framework
#'
#' @param res_cov res_cov list of one framework.
#'
#' @return numeric 0-100, or NA if unavailable.
#' @noRd
get_framework_total_pct <- function(res_cov) {
  tc <- tryCatch(res_cov$coverage$totalcoverage, error = function(e) NULL)
  if (is.null(tc) || length(tc) == 0 || !is.numeric(tc)) {
    out <- NA_real_
  } else {
    out <- as.numeric(tc)[1L]
  }
  return(out)
}

#' Compute overall coverage on a 0-1 scale
#'
#' Single framework returns total_cov unchanged; multi-framework averages per-framework percentages.
#'
#' @param covr_list coverage list from test.assessr.
#'
#' @return numeric overall coverage, 0-1 scale.
#' @noRd
compute_total_covr <- function(covr_list) {
  if (is_multi_framework_covr(covr_list)) {
    pcts <- vapply(
      covr_list$results,
      function(x) get_framework_total_pct(x$res_cov),
      FUN.VALUE = numeric(1)
    )
    pcts <- pcts[!is.na(pcts)]
    out <- if (length(pcts) == 0) 0 else mean(pcts) / 100
  } else {
    out <- covr_list$total_cov
  }
  return(out)
}

#' Convert file coverage to a join table
#'
#' Normalises file coverage keys to R/script form for joining to the traceability matrix.
#'
#' @param fc file coverage vector or 1-d array.
#'
#' @return data.frame with .join_key and coverage_percent, or NULL.
#' @noRd
coverage_to_join_df <- function(fc) {
  if (!is.null(fc) && (is.numeric(fc) || is.integer(fc)) &&
      !is.array(fc) && !inherits(fc, "table")) {
    dn <- names(fc)
    if (is.null(dn)) dn <- as.character(seq_along(fc))
    fc <- structure(as.numeric(fc), dim = length(fc), dimnames = list(dn))
  }
  # stringsAsFactors = FALSE keeps Var1 as character
  func_coverage <- as.data.frame.table(fc, stringsAsFactors = FALSE)
  
  if (!"Var1" %in% names(func_coverage)) {
    out <- NULL
  } else {
    func_coverage$Var1 <- vapply(
      func_coverage$Var1,
      extract_short_path,
      FUN.VALUE = character(1),
      USE.NAMES = FALSE
    )
    names(func_coverage)[names(func_coverage) == "Var1"] <- "code_script"
    names(func_coverage)[names(func_coverage) == "Freq"] <- "coverage_percent"
    
    func_coverage$code_script <- ifelse(
      !is.na(func_coverage$code_script) &
        !grepl("/", func_coverage$code_script),
      paste0("R/", func_coverage$code_script),
      func_coverage$code_script
    )
    
    func_coverage$.join_key <- normalize_code_script_key(func_coverage$code_script)
    func_coverage <- func_coverage[!duplicated(func_coverage$.join_key), , drop = FALSE]
    out <- func_coverage[, c(".join_key", "coverage_percent"), drop = FALSE]
  }
  return(out)
}

#' Combine file coverage across frameworks
#'
#' Builds per-framework coverage columns and a combined maximum per script.
#'
#' @param covr_list multi-framework coverage list from test.assessr.
#'
#' @return list with func_coverage and fw_cols, or NULL if none usable.
#' @noRd
combine_framework_coverage <- function(covr_list) {
  results <- covr_list$results
  fws <- as.character(unlist(covr_list$frameworks))
  if (length(fws) == 0) fws <- names(results)
  fws <- fws[fws %in% names(results)]
  
  dfs <- lapply(fws, function(fw) {
    fc <- tryCatch(results[[fw]]$res_cov$coverage$filecoverage,
                   error = function(e) NULL)
    keys <- if (is.null(dimnames(fc))) names(fc) else dimnames(fc)[[1]]
    if (is.null(fc) || !is.numeric(fc) ||
        (length(keys) > 0 && all(keys %in% "No functions tested"))) {
      df <- NULL
    } else {
      df <- coverage_to_join_df(fc)
      if (!is.null(df)) {
        names(df)[names(df) == "coverage_percent"] <-
          paste0("coverage_percent_", fw)
      }
    }
    return(df)
  })
  names(dfs) <- fws
  dfs <- dfs[!vapply(dfs, is.null, logical(1))]
  
  if (length(dfs) == 0) {
    out <- NULL
  } else {
    merged <- Reduce(
      function(a, b) merge(a, b, by = ".join_key", all = TRUE),
      dfs
    )
    fw_cols <- paste0("coverage_percent_", names(dfs))
    mat <- as.matrix(merged[, fw_cols, drop = FALSE])
    merged$coverage_percent <- vapply(
      seq_len(nrow(mat)),
      function(i) {
        v <- mat[i, ]
        if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE)
      },
      FUN.VALUE = numeric(1)
    )
    out <- list(func_coverage = merged, fw_cols = fw_cols)
  }
  return(out)
}

#' Get first usable file coverage
#'
#' Returns file coverage of the first framework that has any, for report checks.
#'
#' @param covr_list multi-framework coverage list from test.assessr.
#'
#' @return file coverage array of first usable framework, or NULL.
#' @noRd
get_first_filecoverage <- function(covr_list) {
  fcs <- lapply(covr_list$results, function(x) {
    tryCatch(x$res_cov$coverage$filecoverage, error = function(e) NULL)
  })
  fcs <- fcs[!vapply(fcs, is.null, logical(1))]
  out <- if (length(fcs) == 0) NULL else fcs[[1]]
  return(out)
}
