source_path <- function(...) {
  root <- Sys.getenv("OPTICS_SOURCE_DIR", unset = "")
  if (!nzchar(root)) {
    root <- testthat::test_path("..", "..")
  }
  file.path(root, ...)
}
