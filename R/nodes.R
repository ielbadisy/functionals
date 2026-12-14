# Messages between the session and the workers of an fcluster.
# node$st (an environment) holds the state shared by all copies of a node:
#   dead: connection closed, busy: an answer is expected,
#   io: a message is half read or written (an interrupt there makes the worker unusable)

.nd_env <- new.env()
.nd_env$run <- 0
.nd_env$port <- 0

.new_node <- function(con) {
  st <- new.env()
  st$dead <- st$busy <- st$io <- FALSE
  structure(list(con = con, host = "", rank = 0L, st = st), class = "SOCKnode")
}

.nd_lose <- function(nd) {
  if (!nd$st$dead) try(close(nd$con), silent = TRUE)
  nd$st$dead <- TRUE
  nd$st$busy <- FALSE
  invisible()
}

.nd_send <- function(nd, fun, args, tag) {
  nd$st$io <- TRUE
  send <- get("sendCall", envir = asNamespace("parallel"))
  ok <- tryCatch({ send(nd, fun, args, tag = tag); TRUE }, error = function(e) FALSE)
  if (!ok) .nd_lose(nd) else nd$st$busy <- TRUE
  nd$st$io <- FALSE
  ok
}

# NULL when the worker is lost
.nd_recv <- function(nd) {
  nd$st$io <- TRUE
  msg <- tryCatch(suppressWarnings(unserialize(nd$con)), error = function(e) NULL)
  nd$st$io <- FALSE
  if (is.null(msg)) .nd_lose(nd) else nd$st$busy <- FALSE
  msg
}

.nd_run_id <- function() .nd_env$run <- .nd_env$run + 1

.nd_check <- function(cl) {
  for (nd in unclass(cl)) if (nd$st$io) .nd_lose(nd)
  if (all(vapply(cl, function(nd) nd$st$dead, NA))) stop("all workers of the cluster are closed or lost.", call. = FALSE)
}


#' Call a function once on each of the workers `idx`
#'
#' @return One list per worker: `list(ok, value)` or `list(ok, message)`.
#' @keywords internal
#' @noRd
.node_call <- function(cl, idx, fun, args) {
  cl <- unclass(cl)
  run <- .nd_run_id()
  out <- rep(list(list(ok = FALSE, message = "worker lost")), length(idx))
  sent <- logical(length(idx))
  left <- which(!vapply(cl[idx], function(nd) nd$st$dead, NA))
  while (length(left)) {
    # a worker still busy with an interrupted run is used once it has answered
    for (k in left[!sent[left]]) if (!cl[[idx[k]]]$st$busy) sent[k] <- .nd_send(cl[[idx[k]]], fun, args, run)
    left <- left[!vapply(cl[idx[left]], function(nd) nd$st$dead, NA)]
    if (!length(left)) break
    for (k in left[socketSelect(lapply(cl[idx[left]], `[[`, "con"), timeout = 1)]) {
      msg <- .nd_recv(cl[[idx[k]]])
      if (!is.null(msg) && !identical(msg$tag, run)) next
      if (!is.null(msg)) out[[k]] <- if (msg$success) list(ok = TRUE, value = msg$value) else
        list(ok = FALSE, message = as.character(msg$value))
      left <- setdiff(left, k)
    }
  }
  out
}

.stop_failed <- function(res, cl) {
  bad <- which(!vapply(res, `[[`, NA, "ok"))
  if (length(bad)) stop(paste(unique(sprintf("%s: %s", vapply(unclass(cl)[bad], `[[`, "", "host"),
                                             vapply(res[bad], `[[`, "", "message"))), collapse = "\n"), call. = FALSE)
}


# Functions run on the workers. They live in baseenv() because `functionals`
# does not have to be installed on the other machines.

.w_hello <- function() {
  a <- grep("^WORKER=", commandArgs(TRUE), value = TRUE)
  list(worker = as.integer(sub("WORKER=", "", a)), pid = Sys.getpid(), r = as.character(getRversion()))
}

.w_setup <- function(task, vars, need, want) {
  lib <- path.expand(Sys.getenv("R_LIBS_USER"))
  if (nzchar(lib) && dir.exists(lib) && !normalizePath(lib) %in% .libPaths()) .libPaths(c(.libPaths(), lib))
  load <- function(p) suppressWarnings(suppressPackageStartupMessages(
    require(p, character.only = TRUE, quietly = TRUE)))
  for (p in want) load(p)
  miss <- need[!vapply(need, load, NA)]
  if (length(miss)) stop("package not available: ", paste(miss, collapse = ", "), " (see finstall())")
  list2env(vars, globalenv())
  assign(".functionals_task", task, envir = globalenv())
  NULL
}

.w_exec <- function(xs, seeds) {
  task <- get(".functionals_task", envir = globalenv())
  t0 <- proc.time()[[3]]
  res <- lapply(seq_along(xs), function(k) {
    if (!is.null(seeds)) assign(".Random.seed", seeds[[k]], envir = globalenv())
    tryCatch(list(ok = TRUE, value = task(xs[[k]])),
             error = function(e) list(ok = FALSE, message = conditionMessage(e), call = conditionCall(e)))
  })
  list(res = res, time = proc.time()[[3]] - t0)
}

environment(.w_hello) <- environment(.w_setup) <- environment(.w_exec) <- baseenv()


#' Find the global objects and attached packages used by functions
#'
#' Follows closures, lists of functions, `...` and quoted expressions.
#'
#' @return `list(vars, need)`: global objects to copy, packages to attach.
#' @keywords internal
#' @noRd
.find_globals <- function(...) {
  vars <- list()
  need <- character()
  seen <- list()
  stops <- function(e) identical(e, emptyenv()) || identical(e, baseenv())

  lookup <- function(nm, env, fun_only = FALSE) {
    e <- env
    while (!stops(e)) {
      if (exists(nm, envir = e, inherits = FALSE)) {
        if (isNamespace(e)) return()
        pkg <- attr(e, "name")
        if (!identical(e, globalenv()) && is.character(pkg) && startsWith(pkg, "package:")) {
          need <<- union(need, sub("package:", "", pkg))
          return()
        }
        v <- tryCatch(get(nm, envir = e, inherits = FALSE), error = function(e) NULL)
        if (is.null(v) && !identical(e, globalenv())) return()
        if (inherits(v, c("cluster", "connection")) || (fun_only && !is.function(v))) return()
        if (identical(e, globalenv())) {
          if (nm %in% names(vars)) return()
          vars[nm] <<- list(v)
        }
        return(walk(v, e))
      }
      e <- parent.env(e)
    }
  }
  # codetools skips formulas: y ~ s(x) still needs s()
  formula_names <- function(x) {
    if (!is.call(x)) return(if (is.pairlist(x) || is.expression(x)) unlist(lapply(as.list(x), formula_names)))
    if (identical(x[[1]], as.name("~"))) return(all.names(x))
    unlist(lapply(as.list(x), function(a) if (!missing(a)) formula_names(a)))
  }
  walk <- function(v, env) {
    if (is.function(v)) {
      if (is.primitive(v)) return()
      e <- environment(v)
      if (isNamespace(e) || any(vapply(seen, identical, NA, v))) return()
      seen[[length(seen) + 1L]] <<- v
      for (nm in suppressWarnings(codetools::findGlobals(v))) if (nm != "...") lookup(nm, e)
      for (nm in unique(formula_names(body(v)))) lookup(nm, e, fun_only = TRUE)
      if (!identical(e, globalenv()) && exists("...", envir = e, inherits = FALSE))
        walk(eval(quote(list(...)), e), e)
    } else if (is.call(v) || is.name(v) || is.expression(v)) {
      for (nm in setdiff(all.names(v, unique = TRUE), "")) lookup(nm, globalenv())
    } else if (is.list(v) && !is.data.frame(v)) {
      # functions inside plain lists, not the inner parts of fitted models
      if (!is.object(v)) for (el in v) if (is.function(el) || is.call(el) || (is.list(el) && !is.object(el))) walk(el, env)
    }
  }
  for (f in list(...)) walk(f, globalenv())
  list(vars = vars, need = setdiff(need, c("base", "methods", "datasets", "utils", "grDevices", "graphics", "stats")))
}

.node_task <- function(.f, ...) {
  force(.f)
  list(...)
  function(.item) .f(.item, ...)
}


#' Run tasks on an fcluster
#'
#' Idle workers get the next tasks, so faster machines do more. Short tasks are
#' sent in groups of about 0.2 s. Tasks of a lost worker are sent again, one by
#' one, so that a task that kills its worker is isolated and stopped after two losses.
#'
#' @param seeds RNG streams, one per task, or `NULL`.
#' @keywords internal
#' @noRd
.fcluster_run <- function(cl, .x, .f, seeds, on_error, fill, pb_bar = NULL, ...) {
  .nd_check(cl)
  nds <- unclass(cl)
  n <- length(.x)
  nw <- length(nds)
  spare <- list()                   # workers started again during this run
  mark <- -1L
  on.exit(if (length(spare)) .stop_nodes(spare))
  run <- .nd_run_id()
  task <- .node_task(.f, ...)
  glob <- .find_globals(task, if (is.list(.x)) .x)
  want <- setdiff(rev(.packages()), c("base", "methods", "datasets", "utils", "grDevices", "graphics", "stats"))

  out <- vector("list", n)
  done <- logical(n)
  ndone <- 0L
  lost <- integer(n)
  redo <- integer()
  fresh <- 1L
  avg <- Inf
  jobs <- vector("list", nw)
  stage <- ifelse(vapply(nds, function(nd) nd$st$dead, NA), "out", "new")   # new -> setup -> ready, or out

  finish <- function(i, r) {
    if (done[i]) return()
    done[i] <<- TRUE
    ndone <<- ndone + 1L
    out[i] <<- list(if (r$ok) r$value else if (on_error == "fill") fill else .functionals_error(r$message, r$call))
  }
  fail <- function(i, host, r) {
    if (on_error == "stop") stop(sprintf("task %d failed on %s: %s", i, host, r$message), call. = FALSE)
    finish(i, r)
  }
  take <- function() {
    if (length(redo)) {
      i <- redo[1]
      redo <<- redo[-1]
      return(i)
    }
    if (fresh > n) return(integer())
    size <- max(1, min(floor(0.2 / max(avg, 1e-6)), ceiling((n - fresh + 1) / (2 * nw))))
    i <- seq.int(fresh, length.out = size)
    fresh <<- fresh + as.integer(size)
    i
  }
  gone <- function(k) {
    stage[k] <<- "out"
    ids <- jobs[[k]]
    jobs[k] <<- list(NULL)
    warning(sprintf("worker %d on %s was lost%s", nds[[k]]$rank, nds[[k]]$host,
                    if (length(ids)) sprintf(", %d task(s) to run again", length(ids)) else ""), call. = FALSE)
    for (i in ids) {
      lost[i] <<- lost[i] + 1L
      if (lost[i] < 2L) redo <<- c(redo, i) else
        fail(i, nds[[k]]$host, list(ok = FALSE, message = "the task was lost twice with its worker", call = NULL))
    }
  }

  while (ndone < n) {
    for (k in which(stage %in% c("new", "ready"))) {
      nd <- nds[[k]]
      if (nd$st$busy) next
      if (stage[k] == "new") {
        stage[k] <- "setup"
        if (!.nd_send(nd, .w_setup, list(task, glob$vars, glob$need, want), run)) gone(k)
      } else if (length(ids <- take())) {
        jobs[[k]] <- ids
        if (!.nd_send(nd, .w_exec, list(lapply(ids, function(i) .x[[i]]), seeds[ids]), run)) gone(k)
      }
    }
    if (ndone >= n) break
    act <- which(stage != "out" & vapply(nds, function(nd) nd$st$busy, NA))
    if (!length(act)) {
      if (any(stage != "out")) next
      # all workers lost: start them again, as long as the run makes progress
      died <- Filter(function(nd) nd$st$dead, nds)
      if (length(died) && ndone + sum(lost) > mark) {
        mark <- ndone + sum(lost)
        new <- tryCatch(.relaunch(died), error = function(e) NULL)
        if (length(new)) {
          spare <- c(spare, new)
          nds <- new
          nw <- length(nds)
          jobs <- vector("list", nw)
          stage <- rep("new", nw)
          next
        }
      }
      if (!ndone || on_error == "stop") stop(sprintf("no worker left, %d of %d tasks done.", ndone, n), call. = FALSE)
      warning(sprintf("no worker left, %d of %d tasks done.", ndone, n), call. = FALSE)
      for (i in which(!done)) finish(i, list(ok = FALSE, message = "no worker left", call = NULL))
      break
    }
    for (k in act[socketSelect(lapply(nds[act], `[[`, "con"), timeout = 0.25)]) {
      msg <- .nd_recv(nds[[k]])
      if (is.null(msg)) {
        gone(k)
      } else if (!identical(msg$tag, run)) {
        next                                      # answer of an interrupted run
      } else if (stage[k] == "setup") {
        stage[k] <- if (msg$success) "ready" else "out"
        if (!msg$success) warning(sprintf("%s not used: %s", nds[[k]]$host, as.character(msg$value)), call. = FALSE)
      } else {
        ids <- jobs[[k]]
        jobs[k] <- list(NULL)
        if (!msg$success) {
          for (i in ids) fail(i, nds[[k]]$host, list(ok = FALSE, message = as.character(msg$value), call = NULL))
          next
        }
        avg <- msg$value$time / length(ids)
        for (j in seq_along(ids)) {
          r <- msg$value$res[[j]]
          if (r$ok) finish(ids[j], r) else fail(ids[j], nds[[k]]$host, r)
        }
      }
    }
    if (!is.null(pb_bar)) { pb_bar$up(ndone); pb_bar$tick() }
  }
  if (!is.null(pb_bar)) pb_bar$up(n)
  out
}
