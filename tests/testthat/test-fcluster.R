# real SSH machines are covered by a separate stress test, here workers are local
skip_on_cran()

with_cl <- function(code, n = 2) {
  cl <- fcluster(c(localhost = n))
  on.exit(fstop(cl))
  code(cl)
}
glob <- function(nm, v) {
  assign(nm, v, envir = globalenv())
  function() rm(list = nm, envir = globalenv())
}

test_that("node specifications are normalized", {
  expect_identical(.parse_nodes(c("a", "b", "a")), c(a = 2L, b = 1L))
  expect_identical(.parse_nodes(c(b = 2, a = 1, b = 3)), c(b = 5L, a = 1L))
  for (bad in list(4, c(a = 0), c(a = 1.5), c(a = NA_real_), numeric(), c("-oProxyCommand=x" = 1), NULL))
    expect_error(.parse_nodes(bad))
})

test_that("every mapper runs on the workers", {
  with_cl(function(cl) {
    me <- Sys.getpid()
    pid <- function(...) Sys.getpid()
    d <- data.frame(a = 1:4, g = c(1, 1, 2, 2))
    res <- list(fapply(1:4, pid, cl = cl), fmap(1:4, pid, cl = cl), fmapn(list(1:4, 1:4), pid, cl = cl),
                fmapr(d, pid, cl = cl), fmapc(d, pid, cl = cl), fmapg(d, pid, by = "g", cl = cl),
                fcv(list(1, 2), pid, cl = cl), frepeat(times = 4, expr = pid, cl = cl))
    for (r in res) expect_false(me %in% unlist(r))
    expect_identical(fwalk(1:3, pid, cl = cl), 1:3)
  })
})

test_that("results, names, NULL and seeds match a sequential run", {
  with_cl(function(cl) {
    x <- c(a = 1, b = 2, c = 3)
    f <- function(i) if (i == 2) NULL else rnorm(2)
    expect_identical(fmap(x, f, .seed = 1, cl = cl), fmap(x, f, .seed = 1))
    expect_identical(fmap(1:5000, sqrt, cl = cl), lapply(1:5000, sqrt))
    expect_identical(fmap(integer(), sqrt, cl = cl), list())
    set.seed(1); a <- runif(1)
    set.seed(1); fmap(1:3, rnorm, .seed = 5, cl = cl)
    expect_identical(runif(1), a)
  })
})

test_that("opening workers leaves the RNG state unchanged", {
  set.seed(1); a <- runif(1)
  set.seed(1); r <- fmap(1:3, sqrt, nodes = c(localhost = 1))
  expect_identical(runif(1), a)
  expect_identical(r, lapply(1:3, sqrt))
})

test_that("global objects and packages are found", {
  rm1 <- glob("zz_b", 10); on.exit(rm1())
  g <- function(x) x + zz_b
  environment(g) <- globalenv()
  rm2 <- glob("zz_g", g); on.exit(rm2(), add = TRUE)
  h <- function(x) zz_g(x) * 2
  expect_setequal(names(.find_globals(h)$vars), c("zz_g", "zz_b"))
  expect_setequal(names(.find_globals(list(h))$vars), c("zz_g", "zz_b"))
  expect_setequal(names(.find_globals(quote(zz_g(1)))$vars), c("zz_g", "zz_b"))
  expect_named(.find_globals(function(d) lm(y ~ zz_g(x) + zz_b, d))$vars, c("zz_g", "zz_b"), ignore.order = TRUE)
  expect_true("testthat" %in% .find_globals(function() expect_true(TRUE))$need)
  with_cl(function(cl) {
    expect_identical(fmap(1:3, h, cl = cl), list(22, 24, 26))
    expect_identical(frepeat(times = 2, expr = quote(zz_g(1)), cl = cl), list(11, 11))
  })
})

test_that("errors follow .on_error and leave the cluster usable", {
  with_cl(function(cl) {
    f <- function(i) if (i == 2) stop("boom") else i
    expect_error(fmap(1:20, f, cl = cl), "task 2 failed on localhost: boom")
    expect_identical(fmap(1:3, f, .on_error = "fill", .fill = NA, cl = cl), list(1L, NA, 3L))
    expect_warning(r <- fmap(1:3, f, .on_error = "pass", cl = cl), "1 of 3")
    expect_s3_class(r[[2]], "functionals_error")
  })
})

test_that("a lost worker does not change the results", {
  flag <- tempfile()
  with_cl(function(cl) {
    f <- function(i) {
      if (i == 5 && !file.exists(flag)) { file.create(flag); tools::pskill(Sys.getpid(), 9) }
      rnorm(1)
    }
    ref <- fmap(1:30, function(i) rnorm(1), .seed = 2)
    expect_warning(r <- fmap(1:30, f, .seed = 2, cl = cl), "was lost")
    expect_identical(r, ref)
  })
})

test_that("a task that always kills its worker is the only failure", {
  with_cl(function(cl) {
    f <- function(i) if (i == 2) tools::pskill(Sys.getpid(), 9) else i
    r <- suppressWarnings(fmap(1:10, f, .on_error = "pass", cl = cl))
    expect_identical(which(vapply(r, inherits, NA, "functionals_error")), 2L)
    expect_error(suppressWarnings(fmap(1:4, function(i) tools::pskill(Sys.getpid(), 9), nodes = c(localhost = 1))), "lost")
  })
})

test_that("feval runs once per machine, or on all workers", {
  with_cl(function(cl) {
    expect_identical(feval(cl, n + 1, n = 1), list(localhost = 2))
    expect_length(feval(cl, zz <- 3, .all = TRUE), 2)
    expect_identical(unname(feval(cl, zz, .all = TRUE)), list(3, 3))
    expect_warning(r <- feval(cl, stop("no")), "localhost: no")
    expect_s3_class(r[[1]], "functionals_error")
  })
})

test_that("finstall installs a local source package", {
  lib <- tempfile("lib"); dir.create(lib)
  old <- .libPaths(); .libPaths(c(lib, old)); on.exit(.libPaths(old))
  pkg <- file.path(tempfile(), "zzpkg"); dir.create(file.path(pkg, "R"), recursive = TRUE)
  writeLines(c("Package: zzpkg", "Version: 0.1", "Title: T", "Description: D.", "License: GPL-3", "Author: A",
               "Maintainer: A <a@b.c>"), file.path(pkg, "DESCRIPTION"))
  writeLines("export(f)", file.path(pkg, "NAMESPACE")); writeLines("f <- function() 42", file.path(pkg, "R/f.R"))
  with_cl(function(cl) {
    r <- finstall(cl, pkg)
    expect_true(r$ok, info = r$message)
    expect_true(dir.exists(file.path(lib, "zzpkg")))
    expect_identical(fmap(1:2, function(i) zzpkg::f(), cl = cl), list(42, 42))
  })
  expect_error(finstall(c(localhost = 1), "nofile.tar.gz"), "not found")
})

test_that("an unreachable machine or a closed cluster gives a clear error", {
  expect_error(suppressWarnings(fcluster(c("no-such-host.invalid" = 1), timeout = 15)), "no worker")
  cl <- fcluster(c(localhost = 1))
  fstop(cl)
  expect_error(fmap(1:2, sqrt, cl = cl), "closed or lost")
  expect_error(fmap(1:2, sqrt, cl = cl, nodes = c(localhost = 1)), "not both")
})

test_that("fnodes describes the machines and fstop closes them", {
  cl <- fcluster(c(localhost = 2))
  d <- fnodes(cl)
  expect_identical(d$name, Sys.info()[["nodename"]])
  expect_identical(c(d$workers, d$lost), c(2L, 0L))
  expect_identical(d$r, as.character(getRversion()))
  suppressWarnings(fmap(1:4, function(i) if (i == 1) tools::pskill(Sys.getpid(), 9), .on_error = "fill", cl = cl))
  d <- fnodes(cl)
  expect_identical(c(d$workers, d$lost), c(0L, 2L))
  expect_identical(d$name, NA_character_)
  expect_null(fstop(cl))
  psock <- parallel::makeCluster(1)
  expect_null(fstop(psock))
})
