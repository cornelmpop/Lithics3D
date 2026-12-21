#' Small helper to handle detectCores() returning NA.
#'
#' Fall back to sequential execution if detectCores() cannot
#' determine the number of available cores.
#'
#' @noRd
.worker_count <- function(limit) {
  n <- detectCores()
  if (is.na(n)) return(1L)
  if (is.na(limit) || limit <= 0) return(n)
  min(n, limit)
}
