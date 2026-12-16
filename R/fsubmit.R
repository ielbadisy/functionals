#' Send a job to another machine and leave
#'
#' Runs an R expression on another machine, detached from this session. The call
#' returns at once: this machine can then be shut down or leave the network, the
#' job goes on. The result stays on the other machine until [fresult()] brings it
#' back.
#'
#' @param expr Expression to run, usually a mapper with its own workers, for
#'   example `fmap(1:2000, sim, ncores = 22, .seed = 1)`.
#' @param on Machine that runs the job: any name that works with `ssh <name>`,
#'   as in [fcluster()]. `"localhost"` runs it on this machine, in the background.
#' @param packages Packages to attach before the job runs. Packages used by the
#'   expression are detected and attached automatically.
#' @param export Names of objects to copy that cannot be detected, for example
#'   objects reached with `get()`. Global objects used by the expression are
#'   copied automatically.
#' @param dir Folder of the jobs on that machine.
#' @param rscript Command that starts `Rscript` on that machine.
#' @param sshopts Extra options for `ssh`, for example `c("-i", "~/.ssh/key")`.
#' @param envir Environment in which the objects are looked up.
#'
#' @details The job runs in its own session on the other machine, so it survives
#' the end of the SSH connection, of this R session and of this machine. Its
#' files (`job.rds`, `log`, `result.rds`) are kept in `dir/<id>` until [fcancel()].
#' The other machine must stay on: a machine that goes to sleep stops the job.
#'
#' Jobs are recorded on this machine, so [fjobs()] and [fresult()] work in a new
#' R session, after a restart, as soon as the other machine can be reached again.
#'
#' @return A job, of class `"fjob"`: its `id`, `machine`, `dir` and time of
#'   submission. The id is enough to find it later.
#'
#' @seealso [fjobs()] to follow the jobs, [fresult()] to get a result, [fcancel()]
#'   to stop a job and delete its files.
#'
#' @examples
#' \donttest{
#' job <- fsubmit(fmap(1:4, sqrt), on = "localhost", dir = tempfile())
#' fresult(job, wait = TRUE)
#' fcancel(job)
#' }
#' \dontrun{
#' sim <- function(i) mean(rnorm(1e6))
#' job <- fsubmit(fmap(1:2000, sim, ncores = 22, .seed = 1, pb = TRUE), on = "user@node1")
#' # ... shut down, come back later ...
#' fjobs()
#' res <- fresult(job)
#' }
#' @export
fsubmit <- function(expr, on, packages = NULL, export = NULL, dir = "~/.functionals/jobs",
                    rscript = "Rscript", sshopts = NULL, envir = parent.frame()) {
  # a closure over the caller: local objects travel with it, globals are found below
  fun <- eval(call("function", NULL, substitute(expr)), envir)
  g <- .find_globals(fun)
  vars <- c(g$vars, if (length(export)) mget(export, envir = envir, inherits = TRUE))
  vars <- vars[!duplicated(names(vars))]
  id <- paste0(format(Sys.time(), "%Y%m%d-%H%M%S-"), paste(sample(c(0:9, letters[1:6]), 4, TRUE), collapse = ""))
  job <- structure(list(id = id, machine = on, dir = file.path(dir, id), time = Sys.time(),
                        sshopts = sshopts), class = "fjob")
  if (.is_local(on) && rscript == "Rscript") rscript <- shQuote(file.path(R.home("bin"), "Rscript"))
  tmp <- tempfile()
  on.exit(unlink(tmp))
  saveRDS(list(fun = fun, vars = vars, need = union(packages, g$need)), tmp)
  d <- .sq(job$dir)
  .remote(job, paste0("mkdir -p ", d, " && cat > ", d, "/job.rds"), input = tmp)
  .remote(job, paste0("cd ", d, " && printf '%s' ", shQuote(.JOB_MAIN), " > run.R && ",
                      "nohup setsid ", rscript, " run.R > log 2>&1 < /dev/null & echo $! > ", d, "/pid"))
  .jobs_save(rbind(.jobs_read(), .job_row(job)))
  job
}

#' Follow the jobs sent with fsubmit()
#'
#' @param machine Show only the jobs of these machines.
#'
#' @return A data frame, one row per job, newest last: `id`, `machine`,
#'   `submitted`, `status` (`"running"`, `"done"`, `"failed"`, `"stopped"` when the
#'   job ended without a result, for example after a restart of the machine, or
#'   `"unreachable"` when the machine cannot be reached from here) and `info`
#'   (the last line of the log, which shows the progress bar of a mapper with
#'   `pb = TRUE`).
#'
#' @examples
#' \donttest{
#' fjobs()
#' }
#' @export
fjobs <- function(machine = NULL) {
  jb <- .jobs_read()
  if (!is.null(machine)) jb <- jb[jb$machine %in% machine, ]
  st <- rep(NA_character_, nrow(jb))
  info <- st
  for (h in unique(jb$machine)) {
    k <- which(jb$machine == h)
    cmd <- paste(vapply(k, function(i) paste0("cd ", .sq(jb$dir[i]), " 2>/dev/null && ", .STATUS_SH), ""),
                 collapse = "; echo '@@'; ")
    out <- tryCatch(.remote(.job_of(jb[k[1], ]), cmd), error = function(e) NULL)
    if (is.null(out)) { st[k] <- "unreachable"; next }
    out <- c("@@", out)
    parts <- split(out, cumsum(out == "@@"))
    for (j in seq_along(k)) {
      p <- setdiff(parts[[j]], "@@")
      st[k[j]] <- if (length(p)) p[1] else "deleted"
      info[k[j]] <- if (length(p) > 1) p[2] else ""
    }
  }
  data.frame(id = jb$id, machine = jb$machine, submitted = jb$time, status = st, info = info,
             row.names = NULL)
}

#' Get the result of a job sent with fsubmit()
#'
#' @param job A job from [fsubmit()], or its id.
#' @param wait If `TRUE`, wait until the job ends.
#' @param every Seconds between two checks when waiting.
#'
#' @return The value of the expression. An error is raised when the job failed
#'   (with its message and the end of its log), is still running, or its machine
#'   cannot be reached. The files stay on the machine until [fcancel()].
#'
#' @examples
#' \donttest{
#' job <- fsubmit(1 + 1, on = "localhost", dir = tempfile())
#' fresult(job, wait = TRUE)
#' fcancel(job)
#' }
#' @export
fresult <- function(job, wait = FALSE, every = 10) {
  job <- .job_get(job)
  d <- .sq(job$dir)
  repeat {
    s <- tryCatch(.remote(job, paste0("cd ", d, " && ", .STATUS_SH)), error = function(e)
      stop(sprintf("%s cannot be reached: %s", job$machine, conditionMessage(e)), call. = FALSE))
    if (!length(s)) stop("the files of job ", job$id, " are gone.", call. = FALSE)
    if (s[1] != "running" || !wait) break
    Sys.sleep(every)
  }
  if (s[1] == "running") stop(sprintf("job %s is still running. %s", job$id, if (length(s) > 1) s[2] else ""),
                              call. = FALSE)
  if (s[1] == "stopped") stop(sprintf("job %s ended without a result. End of its log:\n%s", job$id,
                                      paste(.remote(job, paste0("tail -n 5 ", d, "/log")), collapse = "\n")),
                              call. = FALSE)
  tmp <- tempfile()
  on.exit(unlink(tmp))
  .remote(job, paste0("cat ", d, "/result.rds"), output = tmp)
  r <- readRDS(tmp)
  if (!r$ok) stop(sprintf("job %s failed: %s", job$id, r$message), call. = FALSE)
  r$value
}

#' Stop a job sent with fsubmit() and delete its files
#'
#' @param job A job from [fsubmit()], or its id.
#'
#' @return `NULL`, invisibly. The job is also removed from [fjobs()]. When its
#'   machine cannot be reached, an error is raised and nothing is removed.
#'
#' @examples
#' \donttest{
#' job <- fsubmit(Sys.sleep(60), on = "localhost", dir = tempfile())
#' fcancel(job)
#' }
#' @export
fcancel <- function(job) {
  job <- .job_get(job)
  d <- .sq(job$dir)
  # setsid made the job a process group: its forked workers stop with it
  .remote(job, paste0("if [ -f ", d, "/pid ]; then kill -- -$(cat ", d, "/pid) 2>/dev/null; fi; rm -rf ", d))
  jb <- .jobs_read()
  .jobs_save(jb[jb$id != job$id, ])
  invisible()
}

#' @export
print.fjob <- function(x, ...) {
  cat(sprintf("<fjob %s on %s>\nfjobs() to follow it, fresult() to get the result.\n", x$id, x$machine))
  invisible(x)
}

.JOB_MAIN <- paste(
  "j <- readRDS(\"job.rds\")",
  "for (p in j$need) library(p, character.only = TRUE)",
  "invisible(list2env(j$vars, globalenv()))",
  "r <- tryCatch(list(ok = TRUE, value = j$fun()),",
  "              error = function(e) list(ok = FALSE, message = conditionMessage(e)))",
  "saveRDS(r, \"result.tmp\"); invisible(file.rename(\"result.tmp\", \"result.rds\"))",
  "writeLines(if (r$ok) \"done\" else \"failed\", \"status\")",
  sep = "\n")

# prints the status, then the last line of the log; nothing when the folder is gone
.STATUS_SH <- paste0(
  "{ if [ -f status ]; then cat status; elif kill -0 $(cat pid 2>/dev/null) 2>/dev/null; then echo running; ",
  "else echo stopped; fi; tail -c 2000 log 2>/dev/null | tr '\\r' '\\n' | grep -v '^ *$' | tail -n 1; }")

# quotes a path for the remote shell, keeping ~ expandable
.sq <- function(p) if (startsWith(p, "~/")) paste0("~/", shQuote(substring(p, 3))) else shQuote(p)

.remote <- function(job, cmd, input = NULL, output = NULL) {
  local <- .is_local(job$machine)
  args <- if (local) c("-c", shQuote(cmd)) else
    c("-T -o BatchMode=yes -o ConnectTimeout=10", vapply(job$sshopts, function(o) shQuote(path.expand(o)), ""),
      shQuote(job$machine), shQuote(cmd))
  out <- suppressWarnings(system2(if (local) "sh" else "ssh", args, stdout = if (is.null(output)) TRUE else output,
                                  stderr = FALSE, stdin = if (is.null(input)) "/dev/null" else input))
  code <- if (is.null(output)) attr(out, "status") else out
  if (!is.null(code) && code == 255) stop("ssh failed", call. = FALSE)
  if (is.null(output)) out else invisible()
}

.jobs_file <- function() file.path(tools::R_user_dir("functionals", "data"), "jobs.rds")

.jobs_read <- function() {
  f <- .jobs_file()
  if (file.exists(f)) readRDS(f) else .job_row(NULL)
}

.jobs_save <- function(jb) {
  dir.create(dirname(.jobs_file()), recursive = TRUE, showWarnings = FALSE)
  saveRDS(jb, .jobs_file())
}

.job_row <- function(job) {
  if (is.null(job)) return(data.frame(id = character(), machine = character(), dir = character(),
                                      time = as.POSIXct(character()), sshopts = I(list())))
  data.frame(id = job$id, machine = job$machine, dir = job$dir, time = job$time,
             sshopts = I(list(job$sshopts)))
}

.job_of <- function(row) structure(list(id = row$id, machine = row$machine, dir = row$dir, time = row$time,
                                        sshopts = row$sshopts[[1]]), class = "fjob")

.job_get <- function(job) {
  if (inherits(job, "fjob")) return(job)
  jb <- .jobs_read()
  if (!job %in% jb$id) stop("no job with id ", job, " in fjobs().", call. = FALSE)
  .job_of(jb[jb$id == job, ])
}
