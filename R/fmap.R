#' Functional mapping with optional parallelism and progress bars
#'
#' Applies a function `.f` to each element of `.x`, with optional parallel processing and progress bar support.
#' Progress behavior is inherited from `fapply()`, including completion-driven updates
#' in the parallel execution paths, bounded redraw frequency for large workloads,
#' and elapsed/ETA status reporting.
#'
#' @param .x A list or atomic vector of elements to iterate over.
#' @param .f A function to apply to each element of `.x`. Can be a function or a string naming a function.
#' @param ncores Integer. Number of CPU cores to use for parallel processing. Default is `NULL` (sequential).
#' @param pb Logical. Whether to show a progress bar. Default is `FALSE`. In parallel
#' mode, progress updates as each completed task returns.
#' @param .on_error How errors thrown by `.f` are handled: `"stop"` (default),
#'   `"pass"` (keep going, store a `"functionals_error"` object), or `"fill"`
#'   (replace with `.fill`). See [fapply()].
#' @param .fill Replacement for failed elements when `.on_error = "fill"`.
#' @param .seed Optional single number for reproducible per-task RNG streams.
#' @param ... Additional arguments passed to `.f`.
#' @param cl Optional cluster, from [fcluster()] or [parallel::makeCluster()].
#' @param nodes Optional machines and number of workers, for example
#'   `c(localhost = 4, node1 = 8)`. Workers are opened over SSH for this call and
#'   closed at the end. See [fcluster()].
#'
#' @return A list of results, one for each element of `.x`.
#'
#' @examples
#' slow_fn <- function(x) { Sys.sleep(0.01); x^2 }
#' x <- 1:100
#'
#' # Basic usage
#' fmap(x, slow_fn)
#'
#' # With progress bar
#' fmap(x, slow_fn, pb = TRUE)
#'
#' # With parallel execution (non-Windows)
#' \donttest{
#' if (.Platform$OS.type != "windows") {
#'   fmap(x, slow_fn, ncores = 2, pb = TRUE)
#' }
#' }
#'
#' @export
fmap <- function(.x, .f, ncores = NULL, pb = FALSE,
                 .on_error = c("stop", "pass", "fill"), .fill = NULL, .seed = NULL, ..., cl = NULL, nodes = NULL) {
  .f <- match.fun(.f)
  fapply(.x, .f, ncores = ncores, pb = pb,
         .on_error = .on_error, .fill = .fill, .seed = .seed, ..., cl = cl, nodes = nodes)
}
