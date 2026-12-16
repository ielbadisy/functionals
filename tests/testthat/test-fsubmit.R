skip_on_cran()
skip_on_os("windows")

# a fresh job registry per test, outside the user's own
OLD_DATA <- Sys.getenv("R_USER_DATA_DIR", NA)
fresh_registry <- function() Sys.setenv(R_USER_DATA_DIR = tempfile())

test_that("a job runs detached and its result comes back", {
  fresh_registry()
  k <- 3
  f <- function(i) i * k
  job <- fsubmit(fmap(1:6, f, ncores = 2, .seed = 1), on = "localhost", dir = tempfile())
  expect_s3_class(job, "fjob")
  expect_equal(fresult(job, wait = TRUE, every = 0.2), fmap(1:6, f, .seed = 1))
  expect_equal(fjobs()$status, "done")
  fcancel(job)
  expect_equal(nrow(fjobs()), 0)
})

test_that("the id is enough, from the registry", {
  fresh_registry()
  job <- fsubmit(1 + 1, on = "localhost", dir = tempfile())
  expect_equal(fresult(job$id, wait = TRUE, every = 0.2), 2)
  fcancel(job$id)
  expect_error(fresult(job$id), "no job")
})

test_that("a failed job reports its error", {
  fresh_registry()
  job <- fsubmit(stop("boom"), on = "localhost", dir = tempfile())
  expect_error(fresult(job, wait = TRUE, every = 0.2), "failed: boom")
  expect_equal(fjobs()$status, "failed")
  fcancel(job)
})

test_that("a running job can be followed and cancelled with its workers", {
  fresh_registry()
  d <- tempfile()
  job <- fsubmit(fmap(1:4, function(i) Sys.sleep(30), ncores = 2), on = "localhost", dir = d)
  Sys.sleep(1)
  expect_equal(fjobs()$status, "running")
  expect_error(fresult(job), "still running")
  pid <- readLines(file.path(d, job$id, "pid"))
  fcancel(job)
  Sys.sleep(0.5)
  expect_false(dir.exists(file.path(d, job$id)))
  expect_length(suppressWarnings(system2("pgrep", c("-g", pid), stdout = TRUE)), 0)
})

test_that("a job that ends without a result is reported as stopped", {
  fresh_registry()
  d <- tempfile()
  job <- fsubmit(Sys.sleep(30), on = "localhost", dir = d)
  Sys.sleep(1)
  tools::pskill(as.integer(readLines(file.path(d, job$id, "pid"))))
  Sys.sleep(0.5)
  expect_equal(fjobs()$status, "stopped")
  expect_error(fresult(job), "without a result")
  fcancel(job)
})

test_that("an unreachable machine is reported, not an error", {
  fresh_registry()
  job <- fsubmit(1, on = "localhost", dir = tempfile())
  jb <- readRDS(functionals:::.jobs_file())
  jb$machine <- "nobody@host.invalid"
  saveRDS(jb, functionals:::.jobs_file())
  expect_equal(fjobs()$status, "unreachable")
})

if (is.na(OLD_DATA)) Sys.unsetenv("R_USER_DATA_DIR") else Sys.setenv(R_USER_DATA_DIR = OLD_DATA)
