# every package a test file uses (pkg::fun, library(), require(), requireNamespace(), loadNamespace(),
# skip_if_not_installed()) must be a base package, the package itself, or declared in DESCRIPTION;
# otherwise R CMD check warns "'::' or ':::' import not declared from"

base_pkgs_F1 = c("base", "compiler", "datasets", "graphics", "grDevices", "grid", "methods", "parallel",
                 "splines", "stats", "stats4", "tcltk", "tools", "utils")


declared_pkgs_F1 = function() {

  desc = read.dcf(system.file("DESCRIPTION", package = "elmNNRcpp"))

  fields = intersect(c("Package", "Depends", "Imports", "LinkingTo", "Suggests", "Enhances"), colnames(desc))

  pkgs = unlist(strsplit(desc[1, fields], ","))
  pkgs = trimws(sub("\\(.*$", "", trimws(pkgs)))

  setdiff(pkgs[nzchar(pkgs)], "R")
}


used_pkgs_F1 = function(file) {

  pd = utils::getParseData(parse(file, keep.source = TRUE))

  out = pd$text[pd$token == "SYMBOL_PACKAGE"]                               # pkg::fun and pkg:::fun

  calls = c("library", "require", "requireNamespace", "loadNamespace", "skip_if_not_installed")

  idx = which(pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% calls)

  for (i in idx) {                                                           # first argument of these calls
    call_expr = pd$parent[pd$id == pd$parent[i]]
    args = pd[pd$parent == call_expr & pd$token == "expr", ]
    if (nrow(args) < 2) next
    first = pd[pd$parent == args$id[2], ]
    first = first[first$token %in% c("STR_CONST", "SYMBOL"), ]
    if (nrow(first) > 0) out = c(out, gsub("^[\"']|[\"']$", "", first$text[1]))
  }

  unique(out)
}


testthat::test_that("the used-package scanner finds pkg::fun and skip_if_not_installed() packages", {

  tmp = tempfile(fileext = ".R")
  on.exit(unlink(tmp), add = TRUE)

  writeLines(c("testthat::skip_if_not_installed('aaPkg')", "x = bbPkg::f(1)", "y = ccPkg:::g", "library(ddPkg)"), tmp)

  testthat::expect_setequal(used_pkgs_F1(tmp), c("testthat", "aaPkg", "bbPkg", "ccPkg", "ddPkg"))
})


testthat::test_that("every package used by the test files is declared in DESCRIPTION", {

  files = list.files(testthat::test_path(), pattern = "\\.[rR]$", full.names = TRUE)

  testthat::expect_true(length(files) > 0)

  used = unique(unlist(lapply(files, used_pkgs_F1)))

  undeclared = setdiff(used, c(base_pkgs_F1, declared_pkgs_F1()))

  testthat::expect_identical(undeclared, character(0))
})
