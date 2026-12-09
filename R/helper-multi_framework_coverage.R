# helpers for test-multi_framework_coverage
make_fw <- function(files, pct, prefix = "") {
  list(res_cov = list(
    name = "pls",
    coverage = list(
      filecoverage = structure(
        files,
        dim = length(files),
        dimnames = list(paste0(prefix, names(files)))
      ),
      totalcoverage = pct
    ),
    errors = NA,
    notes = NA
  ))
}

make_multi <- function() {
  list(
    multi_framework = TRUE,
    frameworks = c("testthat", "runit"),
    total_cov = 22.3,
    results = list(
      testthat = make_fw(c("R/a.R" = 50, "R/b.R" = 0), 44.9, "/tmp/RtmpA/pls/"),
      runit = make_fw(c("R/a.R" = 30, "R/c.R" = 90), 44.1, "/tmp/RtmpB/pls/")
    )
  )
}