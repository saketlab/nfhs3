.onLoad <- function(libname, pkgname) {
  op <- options()
  op_nfhs3 <- list(
    nfhs3.data_dir = NULL
  )
  to_set <- !(names(op_nfhs3) %in% names(op))
  if (any(to_set)) options(op_nfhs3[to_set])
  invisible()
}
