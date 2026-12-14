#' Run R code on other machines
#'
#' Evaluates an expression in the R session of each machine and returns the
#' values to the calling session.
#'
#' @param cl A cluster from [fcluster()], or a node specification as in
#'   `fcluster()`, opened for this call only.
#' @param expr Expression to evaluate in the global environment of the workers.
#' @param ... Named values the expression can use.
#' @param .all If `TRUE`, evaluate on every worker instead of once per machine.
#'   Use it to change the state of the sessions, for example with `library()`
#'   or `options()`.
#'
#' @return A list named by machine. A failure is returned as a
#'   `"functionals_error"` object, with a warning.
#'
#' @examples
#' \donttest{
#' cl <- fcluster(c(localhost = 2))
#' feval(cl, R.version.string)
#' feval(cl, x <- n + 1, n = 1, .all = TRUE)
#' parallel::stopCluster(cl)
#' }
#' @export
feval <- function(cl, expr, ..., .all = FALSE) {
  expr <- substitute(expr)
  vals <- list(...)
  if (!inherits(cl, "fcluster")) {
    cl <- fcluster(cl)
    on.exit(stopCluster(cl))
  }
  .nd_check(cl)
  idx <- .pick(cl, .all)
  res <- .node_call(cl, idx, .w_eval, list(expr, vals))
  out <- lapply(res, function(r) if (r$ok) r$value else .functionals_error(r$message))
  names(out) <- vapply(unclass(cl)[idx], `[[`, "", "host")
  bad <- vapply(out, inherits, NA, "functionals_error")
  if (any(bad)) warning(paste(sprintf("%s: %s", names(out)[bad], vapply(out[bad], conditionMessage, "")),
                              collapse = "\n"), call. = FALSE)
  out
}

# live workers: all of them, or the first of each machine (idle ones preferred)
.pick <- function(cl, all = FALSE) {
  nds <- unclass(cl)
  live <- which(!vapply(nds, function(nd) nd$st$dead, NA))
  if (all) return(live)
  live <- live[order(vapply(nds[live], function(nd) nd$st$busy, NA))]
  sort(live[!duplicated(vapply(nds[live], `[[`, "", "host"))])
}

# quoted arguments arrive as values: `expr` is evaluated once, here
.w_eval <- function(expr, vals) {
  if (!length(vals)) return(eval(expr, globalenv()))
  old <- mget(names(vals), envir = globalenv(), ifnotfound = list(NULL))
  had <- vapply(names(vals), exists, NA, envir = globalenv(), inherits = FALSE)
  list2env(vals, globalenv())
  on.exit({
    rm(list = intersect(names(vals), ls(globalenv(), all.names = TRUE)), envir = globalenv())
    list2env(old[had], globalenv())
  })
  eval(expr, globalenv())
}
environment(.w_eval) <- baseenv()


#' Install packages on other machines
#'
#' Installs packages on every machine of a cluster at the same time, from this
#' session. Packages come from a repository, or from source files of this
#' machine, which are copied to the other machines.
#'
#' @param cl A cluster from [fcluster()], or the machines to use, for example
#'   `c("node1", "node2")`.
#' @param pkgs Package names, or paths on this machine to source tarballs
#'   (`.tar.gz`) or package directories.
#' @param repos Repositories used for named packages and for dependencies.
#' @param force Install named packages again when they are already installed.
#'
#' @details When the main library of a machine is not writable, packages go to the
#' personal library of the user, which is created if needed. Packages are built on
#' each machine, so the machines can have different systems.
#'
#' @return A data frame, one row per machine and package: `machine`, `package`,
#'   `version` (installed there), `here` (installed on this machine), `ok` and
#'   `message`.
#'
#' @examples
#' \dontrun{
#' finstall(c("node1", "node2"), c("survival", "data.table"))
#' finstall(c("node1", "node2"), "mypackage_0.1.0.tar.gz")
#' }
#' @export
finstall <- function(cl, pkgs, repos = getOption("repos"), force = FALSE) {
  repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
  is_file <- grepl("[/\\\\]|\\.tar\\.gz$", pkgs) | pkgs == "."
  if (any(bad <- is_file & !file.exists(pkgs))) stop("file not found: ", paste(pkgs[bad], collapse = ", "), call. = FALSE)
  src <- lapply(pkgs[is_file], .read_source)
  if (!inherits(cl, "fcluster")) {
    cl <- fcluster(if (is.character(cl)) unique(cl) else cl)
    on.exit(stopCluster(cl))
  }
  .nd_check(cl)
  idx <- .pick(cl)
  res <- .node_call(cl, idx, .w_install, list(pkgs[!is_file], src, repos, force))
  # the other workers of the machine must see a library created by the install
  .node_call(cl, .pick(cl, TRUE), .w_setup, list(NULL, list(), NULL, NULL))
  names <- c(pkgs[!is_file], vapply(src, `[[`, "", "name"))
  here <- vapply(names, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), "")
  out <- do.call(rbind, Map(function(r, nd) {
    v <- if (r$ok) r$value else list(version = NA_character_, ok = FALSE, message = r$message)
    data.frame(machine = nd$host, package = names, version = v$version, here = here, ok = v$ok,
               message = v$message, row.names = NULL)
  }, res, unclass(cl)[idx]))
  rownames(out) <- NULL
  if (!all(out$ok)) warning(sprintf("%d installation(s) failed, see the `message` column.", sum(!out$ok)), call. = FALSE)
  out
}

.read_source <- function(path) {
  if (dir.exists(path)) {
    path <- normalizePath(path)
    tmp <- tempfile("fbuild-")
    dir.create(tmp)
    old <- setwd(tmp)
    on.exit({ setwd(old); unlink(tmp, recursive = TRUE) })
    log <- suppressWarnings(system2(file.path(R.home("bin"), "R"),
                                    c("CMD", "build", "--no-build-vignettes", shQuote(path)), stdout = TRUE, stderr = TRUE))
    path <- list.files(tmp, "\\.tar\\.gz$", full.names = TRUE)
    if (!length(path)) stop("R CMD build failed:\n", paste(utils::tail(log, 5), collapse = "\n"), call. = FALSE)
  }
  list(name = sub("_.*", "", basename(path)), file = basename(path), bytes = readBin(path, "raw", file.size(path)))
}

.w_install <- function(pkgs, src, repos, force) {
  if (file.access(.libPaths()[1], 2) != 0) {
    lib <- path.expand(Sys.getenv("R_LIBS_USER"))
    dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    .libPaths(c(lib, .libPaths()))
  }
  tmp <- tempfile("finstall-")
  dir.create(tmp)
  old <- setwd(tmp)
  on.exit({ setwd(old); unlink(tmp, recursive = TRUE) })
  has <- function(p) nzchar(system.file(package = p))
  ver <- function(p) if (has(p)) as.character(utils::packageVersion(p)) else NA_character_
  stamp <- function(p) if (has(p)) file.mtime(system.file("DESCRIPTION", package = p)) else NA
  install <- function(what, p, ...) {
    before <- stamp(p)
    msg <- character()
    withCallingHandlers(
      tryCatch(utils::install.packages(what, quiet = TRUE, keep_outputs = tmp, ...),
               error = function(e) msg <<- c(msg, conditionMessage(e))),
      warning = function(w) { msg <<- c(msg, conditionMessage(w)); invokeRestart("muffleWarning") })
    ok <- has(p) && !identical(before, stamp(p))
    log <- file.path(tmp, paste0(p, ".out"))
    if (!ok && file.exists(log)) msg <- c(msg, utils::tail(readLines(log, warn = FALSE), 5))
    list(ok = ok, message = if (ok) "" else paste(msg, collapse = "\n"))
  }
  one <- function(p) if (has(p) && !force) list(ok = TRUE, message = "already installed") else install(p, p, repos = repos)
  file <- function(s) {
    writeBin(s$bytes, s$file)
    utils::untar(s$file, file.path(s$name, "DESCRIPTION"))
    d <- read.dcf(file.path(s$name, "DESCRIPTION"))
    deps <- d[, intersect(colnames(d), c("Depends", "Imports", "LinkingTo"))]
    deps <- setdiff(trimws(sub("\\(.*", "", unlist(strsplit(deps, ",")))), c("R", ""))
    for (p in deps) if (!has(p)) install(p, p, repos = repos)
    install(s$file, s$name, repos = NULL, type = "source")
  }
  res <- c(lapply(pkgs, one), lapply(src, file))
  list(version = vapply(c(pkgs, vapply(src, `[[`, "", "name")), ver, ""),
       ok = vapply(res, `[[`, NA, "ok"), message = vapply(res, `[[`, "", "message"))
}
environment(.w_install) <- baseenv()
