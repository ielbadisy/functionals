#' Open R workers on several machines
#'
#' Starts R workers on this machine and on remote machines over SSH, and returns
#' a cluster usable by every mapper of the package (`nodes =` or `cl =`). The
#' calling session controls the workers, nothing has to be started by hand on
#' the other machines.
#'
#' @param nodes Machines and number of workers, as a named numeric vector:
#'   `c(localhost = 4, node1 = 8, "ana@@node2" = 16)`. A character vector of
#'   machine names starts one worker per occurrence. Any name that works with
#'   `ssh <name>` is accepted, including aliases from `~/.ssh/config` and
#'   `ssh://user@@host:port`.
#' @param packages Packages to attach on every worker. Packages used by the
#'   mapped function are detected and attached automatically.
#' @param export Names of objects to copy to every worker. Global objects used by
#'   the mapped function are detected and copied automatically. Use `export` for
#'   what cannot be detected, for example objects reached with `get()`. Objects that
#'   point to memory, such as functions compiled with `Rcpp::sourceCpp()`, cannot be
#'   copied: put them in a package and use [finstall()].
#' @param rscript Command that starts `Rscript` on the remote machines.
#' @param sshopts Extra options for `ssh`, for example `c("-i", "~/.ssh/key")`.
#' @param timeout Seconds to wait for the workers to connect.
#' @param envir Environment in which `export` is looked up.
#'
#' @details
#' Each remote machine needs R (>= 4.0.0), a POSIX shell and SSH access without a
#' password prompt (`ssh-copy-id`). All traffic goes through one SSH tunnel per
#' machine, so no port has to be opened in a firewall.
#'
#' A machine that cannot be reached is skipped with a warning that gives the
#' reason. An error is raised only when no worker could be started.
#'
#' During a run, tasks of a lost worker or machine are given to the remaining
#' workers. With `.seed`, a task that is run again gives the same result. A task
#' lost twice is treated as a failed task and follows `.on_error`. If all workers
#' are lost, they are started again for the rest of the run. A machine that
#' stops answering is detected after about one minute.
#'
#' @return An object of class `"fcluster"`, also a `parallel` cluster. Close it
#'   with [fstop()].
#'
#' @seealso [fnodes()] to see the machines, [feval()] to run code on the machines, [finstall()] to install
#'   packages on them.
#'
#' @examples
#' \donttest{
#' cl <- fcluster(c(localhost = 2))
#' fmap(1:4, function(i) i^2, cl = cl)
#' fstop(cl)
#' }
#' \dontrun{
#' # one call, the workers are closed at the end
#' fmap(1:100, function(i) mean(rnorm(1e6)), .seed = 1, pb = TRUE,
#'      nodes = c(localhost = 4, node1 = 8, node2 = 16))
#' }
#' @export
fcluster <- function(nodes, packages = NULL, export = NULL, rscript = "Rscript",
                     sshopts = NULL, timeout = 60, envir = parent.frame()) {
  vars <- if (length(export)) mget(export, envir = envir, inherits = TRUE) else list()
  cl <- .launch(.parse_nodes(nodes), rscript, sshopts, timeout)
  ok <- FALSE
  on.exit(if (!ok) stopCluster(cl))
  if (length(packages) || length(vars)) {
    res <- .node_call(cl, seq_along(cl), .w_setup, list(NULL, vars, packages, NULL))
    .stop_failed(res, cl)
  }
  ok <- TRUE
  cl
}


#' Normalize a node specification to a named integer vector
#' @keywords internal
#' @noRd
.parse_nodes <- function(nodes) {
  if (is.character(nodes)) {
    u <- unique(nodes)
    nodes <- stats::setNames(tabulate(match(nodes, u)), u)
  }
  if (!is.numeric(nodes) || !length(nodes) || is.null(names(nodes)) || any(!nzchar(names(nodes))) ||
      anyNA(nodes) || any(nodes < 1) || any(nodes != floor(nodes)))
    stop("`nodes` must give a number of workers per machine, e.g. c(localhost = 4, node1 = 8).", call. = FALSE)
  if (any(startsWith(names(nodes), "-"))) stop("machine names cannot start with '-'.", call. = FALSE)
  vapply(split(nodes, factor(names(nodes), unique(names(nodes)))), function(v) as.integer(sum(v)), 1L)
}

.is_local <- function(host) host %in% c("localhost", "127.0.0.1", Sys.info()[["nodename"]])

.ssh_cmd <- function(host, cmd, sshopts = NULL, tunnel = NULL) {
  opts <- c("BatchMode=yes", "ConnectTimeout=10", "ServerAliveInterval=15", "ServerAliveCountMax=3",
            "ExitOnForwardFailure=yes", "ControlMaster=no", "ControlPath=none")
  paste(c("ssh -n -T", paste("-o", opts), if (!is.null(tunnel)) paste("-R", tunnel),
          vapply(sshopts, function(o) shQuote(path.expand(o)), ""), shQuote(host), shQuote(cmd)), collapse = " ")
}


#' Start the workers of every machine and wait for them to connect
#'
#' One `ssh` per machine carries a reverse tunnel shared by its workers. Workers
#' identify themselves by the `WORKER=` argument of their command line.
#'
#' @keywords internal
#' @noRd
.launch <- function(nodes, rscript, sshopts, timeout) {
  windows <- .Platform$OS.type == "windows"
  srv <- NULL
  for (try in 1:20) {
    port <- .rand_port()
    srv <- tryCatch(serverSocket(port), error = function(e) NULL)
    if (!is.null(srv)) break
  }
  if (is.null(srv)) stop("no free local port for the workers.", call. = FALSE)
  hosts <- names(nodes)
  owner <- rep(seq_along(nodes), nodes)
  logs <- vapply(hosts, function(h) tempfile("fcluster-"), "")
  got <- vector("list", length(owner))
  ok <- FALSE
  on.exit({
    close(srv)
    unlink(logs)
    if (!ok) .stop_nodes(Filter(Negate(is.null), got))
  })

  start <- function(h) {
    local <- .is_local(hosts[h])
    if (local) {                    # same libraries as this session
      old <- Sys.getenv("R_LIBS", NA)
      Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
      on.exit(if (is.na(old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = old))
    }
    rport <- if (local) port else .rand_port()
    r <- if (local) shQuote(file.path(R.home("bin"), "Rscript")) else rscript
    quote_e <- if (windows && local) shQuote("parallel:::.workRSOCK()") else "\"parallel:::.workRSOCK()\""
    cmd <- function(w) paste0(
      r, " --default-packages=datasets,utils,grDevices,graphics,stats,methods -e ", quote_e,
      " MASTER=127.0.0.1 PORT=", rport, " OUT=", if (windows && local) "NUL" else "/dev/null",
      " SETUPTIMEOUT=", timeout, " TIMEOUT=2592000 XDR=TRUE SETUPSTRATEGY=sequential WORKER=", w)
    ids <- which(owner == h)
    if (windows && local) {
      for (w in ids) system(cmd(w), wait = FALSE, input = "")
      return()
    }
    loop <- sprintf("for w in %s; do %s & done; wait", paste(ids, collapse = " "), cmd("$w"))
    full <- if (local) paste("R_HOME= sh -c", shQuote(loop)) else
      .ssh_cmd(hosts[h], paste("sh -c", shQuote(loop)), sshopts,
               sprintf("127.0.0.1:%d:127.0.0.1:%d", rport, port))
    if (windows) return(system(full, wait = FALSE, input = ""))
    system(sprintf("(%s; echo __exit__) > %s 2>&1 < /dev/null", full, shQuote(logs[h])), wait = FALSE)
  }
  log_of <- function(h) if (file.exists(logs[h])) readLines(logs[h], warn = FALSE) else character()

  for (h in seq_along(hosts)) start(h)
  state <- rep("wait", length(hosts))
  tries <- rep(1L, length(hosts))
  deadline <- proc.time()[["elapsed"]] + timeout
  while (any(state == "wait") && proc.time()[["elapsed"]] < deadline) {
    if (socketSelect(list(srv), timeout = 0.2)) {
      con <- socketAccept(srv, blocking = TRUE, open = "a+b", timeout = 2592000L)
      nd <- .new_node(con)
      id <- if (.nd_send(nd, .w_hello, list(), "hello") && socketSelect(list(con), timeout = 20)) .nd_recv(nd)$value
      w <- if (is.list(id)) id$worker else NA
      if (is.na(w) || w > length(owner) || !is.null(got[[w]])) {
        .nd_lose(nd)
        next
      }
      nd$host <- hosts[owner[w]]
      nd$rank <- w
      nd$st$pid <- id$pid
      nd$st$r <- id$r
      nd$st$sshopts <- sshopts
      nd$st$opts <- list(rscript = rscript, sshopts = sshopts, timeout = timeout)
      got[[w]] <- nd
    }
    for (h in which(state == "wait")) {
      if (!any(vapply(got[owner == h], is.null, NA))) {
        state[h] <- "ok"
      } else if (any(log_of(h) == "__exit__")) {
        # the random remote port may be taken: try another one
        if (tries[h] < 4L && any(grepl("port forwarding failed", log_of(h)))) {
          tries[h] <- tries[h] + 1L
          start(h)
        } else state[h] <- "failed"
      }
    }
  }

  miss <- vapply(got, is.null, NA)
  for (h in unique(owner[miss])) {
    why <- setdiff(log_of(h), c("__exit__", ""))
    why <- if (length(why)) paste(utils::tail(why, 3), collapse = " | ") else sprintf("no answer after %g s", timeout)
    warning(sprintf("%s: %d of %d workers not started (%s)", hosts[h], sum(miss & owner == h), nodes[h], why),
            call. = FALSE)
  }
  if (all(miss)) stop("no worker could be started.", call. = FALSE)
  cl <- got[!miss]
  mine <- sub("\\.[^.]*$", "", as.character(getRversion()))
  theirs <- vapply(cl, function(nd) nd$st$r, "")
  for (h in unique(vapply(cl, `[[`, "", "host")[sub("\\.[^.]*$", "", theirs) != mine]))
    warning(sprintf("%s runs R %s, this machine runs R %s: results may differ.", h,
                    theirs[match(h, vapply(cl, `[[`, "", "host"))], getRversion()), call. = FALSE)
  ok <- TRUE
  structure(cl, class = c("fcluster", "SOCKcluster", "cluster"))
}

.relaunch <- function(nds) {
  host <- vapply(nds, `[[`, "", "host")
  unclass(do.call(.launch, c(list(.parse_nodes(host)), nds[[1]]$st$opts)))
}

# outside the RNG stream of the user: a random port must not change their results
.rand_port <- function() {
  snap <- .rng_snapshot()
  on.exit(.rng_restore(snap))
  .nd_env$port <- .nd_env$port + 1
  set.seed((as.numeric(Sys.time()) * 1000 + Sys.getpid() * 7919 + .nd_env$port * 104729) %% 2147483647)
  sample(20000:32000, 1L)
}


#' Close an fcluster, killing workers that are still computing
#' @param cl An `"fcluster"`.
#' @return `NULL`, invisibly.
#' @importFrom parallel stopCluster
#' @export
#' @keywords internal
#' @noRd
stopCluster.fcluster <- function(cl) .stop_nodes(cl)

.stop_nodes <- function(nds) {
  busy <- Filter(function(nd) isTRUE(nd$st$busy) && !is.null(nd$st$pid), unclass(nds))
  by <- split(busy, vapply(busy, `[[`, "", "host"))
  for (h in names(by)) {
    pids <- vapply(by[[h]], function(nd) nd$st$pid, 1L)
    if (.is_local(h)) tools::pskill(pids) else
      system(paste(.ssh_cmd(h, paste(c("kill", pids), collapse = " "), by[[h]][[1]]$st$sshopts),
                   if (.Platform$OS.type != "windows") "> /dev/null 2>&1"), wait = FALSE)
  }
  post <- get("postNode", envir = asNamespace("parallel"))
  for (nd in unclass(nds)) if (!nd$st$dead) {
    if (!nd$st$busy && !nd$st$io) try(post(nd, "DONE"), silent = TRUE)
    .nd_lose(nd)
  }
  invisible()
}

#' @export
#' @noRd
print.fcluster <- function(x, ...) {
  host <- factor(vapply(x, `[[`, "", "host"), unique(vapply(x, `[[`, "", "host")))
  dead <- vapply(x, function(nd) nd$st$dead, NA)
  cat(sprintf("<fcluster> %d workers on %d machines\n", sum(!dead), length(unique(host[!dead]))))
  cat(sprintf("  %s: %d%s\n", levels(host), tapply(!dead, host, sum),
              ifelse(tapply(dead, host, sum) > 0, sprintf(" (%d lost)", tapply(dead, host, sum)), "")), sep = "")
  invisible(x)
}
