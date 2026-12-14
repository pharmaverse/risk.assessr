# helpers for test-generate_html_report
toy_assessment_results <- list(
  results = list(
    pkg_name = "test.package.0001",
    pkg_version = "0.1.0",
    pkg_source_path = structure("/tmp/Rtmpnn3wNN/temp_file_7b003b884e49/test.package.0001", names = "/tmp/Rtmpnn3wNN/temp_file_7b003b884e49/test.package.0001"),
    date_time = "2025-01-02 09:15:18",
    executor = "u1004798",
    sysname = "Linux",
    version = "#1 SMP Tue Aug 18 14:50:17 EDT 2020",
    release = "3.10.0-1160.el7.x86_64",
    machine = "x86_64",
    comments = " ",
    has_bug_reports_url = 0,
    license = 1,
    has_examples = list(
      data = data.frame(
        function_name = c("here", "i_am", "dr_here", "set_here"),
        documentation_name = c("here", "i_am", "dr_here", "set_here"),
        documentation_location = c(
          "man/here.Rd",
          "man/i_am.Rd",
          "man/dr_here.Rd",
          "man/set_here.Rd"
        ),
        example = c(
          "here()\n\nhere(\"some\", \"path\", \"below\", \"your\", \"project\", \"root.txt\")\nhere(\"some/path/below/your",
          "here::i_am(\"prepare/penguins.R\")\nhere::i_am(\"analysis/report.Rmd\", uuid = \"f9e884084b84794d762a535f3facec85\")",
          "dr_here()",
          "no example"
        ),
        stringsAsFactors = FALSE
      ),
      example_score = .75
    ),
    has_docs = list(
      data = data.frame(
        function_name = c("here", "i_am", "dr_here", "set_here"),
        documentation_name = c("here", "i_am", "dr_here", "set_here"),
        documentation_location = c(
          "man/here.Rd",
          "man/i_am.Rd",
          "man/dr_here.Rd",
          "man/set_here.Rd"
        ),
        stringsAsFactors = FALSE
      ),
      has_docs_score = 1
    ),
    has_maintainer = 1,
    size_codebase = 0.026,
    has_news = 0,
    has_source_control = 0,
    has_vignettes = 0,
    has_website = 0,
    news_current = 0,
    export_help = 1,
    export_calc = 0.731,
    check = 1,
    covr = 1,
    github_data = list(
      created_at = "2016-07-19T14:47:19Z",
      stars = 422,
      forks = 45,
      date = "2025-07-02",
      recent_commits_count = 0,
      open_issues = 29
    ),
    download = list(
      total_download = 11369237,
      last_month_download = 299354
    ),
    dependencies = list(
      imports = list(checkmate = "2.1.0"),
      suggests = list(testthat = "3.2.1.1")
    ),
    dep_score = 0.000203,
    rev_deps = logical(0),
    revdep_score = 0.0966,
    risk_profile = "High",
    license_name = "MIT + file LICENSE"
  ),
  covr_list = list(
    total_cov = 1,
    res_cov = list(
      name = "test.package.0001",
      coverage = list(
        filecoverage = structure(50, dim = c(1L), dimnames = list("R/myscript.R")),
        totalcoverage = 50
      ),
      errors = NA,
      notes = NA
    )
  ),
  tm_list = list(
    tm = dplyr::tibble(
      exported_function = "myfunction",
      function_type = "regular",
      code_script = "R/myscript.R",
      documentation = "myfunction.Rd",
      description = "Adds 1 to x",
      coverage_percent = 50
    ),
    coverage = list(
      high_risk = dplyr::tibble(
        exported_function = "myfunction",
        class = NA,
        function_type = "regular",
        function_body = "{\n    check_string(encoding)\n    stri_conv(string, encoding, \"UTF-8\")\n}",
        where = "stringr",
        code_script = "R/myscript.R",
        documentation = "myfunction.Rd",
        description = "Adds 1 to x",
        coverage_percent = 50
      ),
      medium_risk = list(
        pkg_name = "test.package.0001",
        coverage = list(
          filecoverage = 0,
          totalcoverage =  0
        ),
        errors = NA,
        notes  = NA
      ),
      low_risk = list(
        pkg_name = "test.package.0001",
        coverage = list(
          filecoverage = 0,
          totalcoverage =  0
        ),
        errors = NA,
        notes  = NA
      )
    ),
    function_type = list(
      defunct = dplyr::tibble(
        pkg_name = "test.package.0001",
        coverage = list(
          filecoverage = 0,
          totalcoverage =  0
        ),
        errors = NA,
        notes  = NA
      ),
      imported = dplyr::tibble(
        pkg_name = "test.package.0001",
        coverage = list(
          filecoverage = 0,
          totalcoverage =  0
        ),
        errors = NA,
        notes  = NA
      ),
      rexported = dplyr::tibble(
        pkg_name = "test.package.0001",
        coverage = list(
          filecoverage = 0,
          totalcoverage =  0
        ),
        errors = NA,
        notes  = NA
      )
    )
  ),
  check_list = list(
    res_check = list(
      stdout = "* using log directory ‘/tmp/Rtmpnn3wNN/file7b001de03ced/test.package.0001.Rcheck’\n* using R version 4.2.1 (2022-06-23)\n* using platform: x86_64-pc-linux-gnu (64-bit)\n* using session charset: UTF-8\n* checking for file ‘test.package.0001/DESCRIPTION’ ... OK\n* this is package ‘test.package.0001’ version ‘0.1.0’\n* package encoding: UTF-8\n* checking package namespace information ... OK\n* checking package dependencies ... OK\n* checking if this is a source package ... OK\n* checking if there is a namespace ... OK\n* checking for executable files ... OK\n* checking for hidden files and directories ... OK\n* checking for portable file names ... OK\n* checking for sufficient/correct file permissions ... OK\n* checking whether package ‘test.package.0001’ can be installed ... OK\n* checking installed package size ... OK\n* checking package directory ... OK\n* checking DESCRIPTION meta-information ... OK\n* checking top-level files ... OK\n* checking for left-over files ... OK\n* checking index information ... OK\n* checking package subdirectories ... OK\n* checking R files for non-ASCII characters ... OK\n* checking R files for syntax errors ... OK\n* checking whether the package can be loaded ... OK\n* checking whether the package can be loaded with stated dependencies ... OK\n* checking whether the package can be unloaded cleanly ... OK\n* checking whether the namespace can be loaded with stated dependencies ... OK\n* checking whether the namespace can be unloaded cleanly ... OK\n* checking loading without being on the library search path ... OK\n* checking dependencies in R code ... OK\n* checking S3 generic/method consistency ... OK\n* checking replacement functions ... OK\n* checking foreign function calls ... OK\n* checking R code for possible problems ... OK\n* checking Rd files ... OK\n* checking Rd metadata ... OK\n* checking Rd cross-references ... OK\n* checking for missing documentation entries ... OK\n* checking for code/documentation mismatches ... OK\n* checking Rd \\\\usage sections ... OK\n* checking Rd contents ... OK\n* checking for unstated dependencies in examples ... OK\n* checking examples ... OK\n* checking for non-standard things in the check directory ... OK\n* checking for detritus in the temp directory ... OK\n* DONE\nStatus: OK\n",
      stderr = character(0),
      status = 0,
      duration = 40.2,
      timeout = FALSE,
      rversion = "4.2.1",
      platform = "x86_64-pc-linux-gnu",
      errors = character(0),
      warnings = character(0),
      notes = character(0),
      description = "Package: test.package.0001\nType: Package\nTitle: Test Package\nVersion: 0.1.0\nAuthors@R: \n    person(\"Jane\", \"Doe\", email = \"jane.doe@example.com\", role = c(\"aut\", \"cre\"))\nDescription: A test package.\nLicense: GPL-3\nEncoding: UTF-8\nLazyData: true\nImports: checkmate (>= 2.1.0)\nSuggests: testthat (>= 3.2.1.1)\n",
      package = "test.package.0001",
      version = "0.1.0",
      cran = FALSE,
      bioc = FALSE,
      checkdir = "/tmp/Rtmpnn3wNN/file7b001de03ced/test.package.0001.Rcheck",
      test_fail = list(),
      test_output = list(testthat = "> library(testthat)\n> library(test.package.0001)\n> \n> test_check(\"test.package.0001\")\n[ FAIL 0 | WARN 0 | SKIP 0 | PASS 1 ]\n"),
      install_out = "* installing *source* package ‘test.package.0001’ ...\n** using staged installation\n** R\n** byte-compile and prepare package for lazy loading\n** help\n*** installing help indices\n** building package indices\n** testing if installed package can be loaded from temporary location\n** testing if installed package can be loaded from final location\n** testing if installed package keeps a record of temporary installation path\n* DONE (test.package.0001)\n",
      session_info = list(
        platform = list(
          version = "R version 4.2.1 (2022-06-23)",
          os = "Red Hat Enterprise Linux Server 7.9 (Maipo)",
          system = "x86_64, linux-gnu",
          ui = "X11",
          language = "(EN)",
          collate = "C",
          ctype = "en_US.UTF-8",
          tz = "Europe/Paris",
          date = "2025-01-02",
          pandoc = "3.1.4 @ /cm/easybuild/software/Pandoc/3.1.4/bin/pandoc"
        ),
        packages = structure(list(
          package = c("backports", "checkmate", "test.package.0001"),
          ondiskversion = c("1.4.1", "2.1.0", "0.1.0"),
          loadedversion = c(NA, NA, NA),
          path = c("/cm/easybuild/software/R/4.2.1-foss-2020b-REL-001/lib64/R/library/backports", "/cm/easybuild/software/R/4.2.1-foss-2020b-REL-001/lib64/R/library/checkmate", "/tmp/Rtmpnn3wNN/file7b001de03ced/test.package.0001.Rcheck/test.package.0001"),
          loadedpath = c(NA, NA, NA),
          attached = c(FALSE, FALSE, FALSE),
          is_base = c(FALSE, FALSE, FALSE),
          date = c("2021-12-13", "2022-04-21", "2025-01-02"),
          source = c("CRAN (R 4.2.1)", "CRAN (R 4.2.1)", "local"),
          md5ok = c(NA, NA, NA),
          library = factor(c("/tmp/Rtmpnn3wNN/file7b001de03ced/test.package.0001.Rcheck", "/tmp/Rtmpnn3wNN/file7b001de03ced/test.package.0001.Rcheck", "/tmp/Rtmpnn3wNN/file7b001de03ced/test.package.0001.Rcheck"))
        ), class = c("packages_info", "data.frame"))
      ),
      cleaner = new.env()
    ),
    check_score = 1
  )
)
