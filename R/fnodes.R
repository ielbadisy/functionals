#' Show the machines of a cluster
#'
#' @param cl A cluster from [fcluster()], or the machines to look at, for
#'   example `c("node1", "node2")`.
#'
#' @return A data frame, one row per machine: `machine`, `name` (the name the
#'   machine gives itself), `workers` (alive), `lost`, `cores`, `ram` and `free`
#'   (memory in GB, `NA` where the system does not report it), `r` (R version)
#'   and `os`. A machine without any worker left has `NA` values.
#'
#' @examples
#' \donttest{
#' cl <- fcluster(c(localhost = 2))
#' fnodes(cl)
#' fstop(cl)
#' }
#' @export
fnodes <- function(cl) {
  if (!inherits(cl, "fcluster")) {
    cl <- fcluster(cl)
    on.exit(fstop(cl))
  }
  nds <- unclass(cl)
  for (nd in nds) if (nd$st$io) .nd_lose(nd)
  host <- vapply(nds, `[[`, "", "host")
  dead <- vapply(nds, function(nd) nd$st$dead, NA)
  idx <- .pick(cl)
  res <- .node_call(cl, idx, .w_info, list())
  none <- data.frame(name = NA_character_, cores = NA_integer_, ram = NA_real_, free = NA_real_,
                     r = NA_character_, os = NA_character_)
  do.call(rbind, lapply(unique(host), function(h) {
    k <- match(h, host[idx])
    i <- if (!is.na(k) && res[[k]]$ok) res[[k]]$value else none
    data.frame(machine = h, name = i$name, workers = sum(host == h & !dead), lost = sum(host == h & dead),
               i[c("cores", "ram", "free", "r", "os")])
  }))
}

.w_info <- function() {
  mem <- if (file.exists("/proc/meminfo")) readLines("/proc/meminfo")
  gb <- function(key) {
    x <- grep(paste0("^", key, ":"), mem, value = TRUE)
    if (length(x)) round(as.numeric(gsub("[^0-9]", "", x)) / 1024^2, 1) else NA_real_
  }
  s <- Sys.info()
  data.frame(name = s[["nodename"]], cores = parallel::detectCores(), ram = gb("MemTotal"),
             free = gb("MemAvailable"), r = as.character(getRversion()), os = s[["sysname"]])
}
environment(.w_info) <- baseenv()


#' Close the machines of a cluster
#'
#' Closes the workers opened by [fcluster()]. Workers that are still computing
#' are stopped.
#'
#' @param cl A cluster from [fcluster()] or [parallel::makeCluster()].
#'
#' @return `NULL`, invisibly.
#'
#' @examples
#' \donttest{
#' cl <- fcluster(c(localhost = 2))
#' fmap(1:4, sqrt, cl = cl)
#' fstop(cl)
#' }
#' @export
fstop <- function(cl) {
  stopCluster(cl)
  invisible()
}
