# cache_result ---------------------------------------------------------------

test_that("cache_result returns the evaluated result", {
  skip_if_not_installed("fs")
  withr::with_tempdir({
    expect_equal(cache_result(1 + 1, "out.rds"), 2)
  })
})

test_that("cache_result places a bare filename in cache/ subdirectory", {
  skip_if_not_installed("fs")
  withr::with_tempdir({
    cache_result(TRUE, "flag.rds")
    expect_true(file.exists(file.path("cache", "flag.rds")))
  })
})

test_that("cache_result returns cached value on subsequent calls", {
  skip_if_not_installed("fs")
  withr::with_tempdir({
    cache_result(1L, "out.rds")
    # Expression differs but file exists — must come from cache
    expect_equal(cache_result(99L, "out.rds"), 1L)
  })
})

test_that("cache_result re-evaluates when update = TRUE", {
  skip_if_not_installed("fs")
  withr::with_tempdir({
    cache_result(1L, "out.rds")
    expect_equal(cache_result(99L, "out.rds", update = TRUE), 99L)
  })
})

test_that("cache_result respects an explicit directory in the path", {
  skip_if_not_installed("fs")
  withr::with_tempdir({
    dir.create("mydir")
    cache_result(42L, "mydir/out.rds")
    expect_true(file.exists("mydir/out.rds"))
    expect_false(file.exists(file.path("cache", "out.rds")))
  })
})

# cache_object ----------------------------------------------------------------

test_that("cache_object stores the result in the provided environment", {
  env <- new.env(parent = emptyenv())
  cache_object("x", 42L, cache = env)
  expect_true(exists("x", envir = env, inherits = FALSE))
  expect_equal(get("x", envir = env), 42L)
})

test_that("cache_object does not re-evaluate when key already exists", {
  env <- new.env(parent = emptyenv())
  assign("x", 10L, envir = env)
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  cache_object("x", { calls$n <- calls$n + 1L; 99L }, cache = env)
  expect_equal(calls$n, 0L)    # expression was not evaluated
  expect_equal(get("x", envir = env), 10L)
})

test_that("cache_object re-evaluates when update = TRUE", {
  env <- new.env(parent = emptyenv())
  assign("x", 1L, envir = env)
  cache_object("x", 2L, cache = env, update = TRUE)
  expect_equal(get("x", envir = env), 2L)
})

test_that("cache_object rejects non-environment cache argument", {
  expect_error(cache_object("x", 1L, cache = list()), "is.environment")
})

# cache_fn -------------------------------------------------------------------

test_that("cache_fn rejects a non-function", {
  expect_error(cache_fn(42), "f must be a function")
})

test_that("cache_fn rejects invalid expire_days", {
  expect_error(cache_fn(identity, expire_days = -1),      "expire_days must be positive")
  expect_error(cache_fn(identity, expire_days = "7"),     "expire_days must be numeric")
  expect_error(cache_fn(identity, expire_days = c(1, 2)), "single value")
})

test_that("cache_fn returns a function preserving original formals", {
  skip_if_not_installed("cachem")
  skip_if_not_installed("memoise")
  skip_if_not_installed("qs2")
  f <- function(x, n = 10L) x
  withr::with_tempdir({
    withr::with_envvar(c(XDG_CACHE_HOME = getwd()), {
      cached_f <- cache_fn(f, subdir = "test_formals")
      expect_type(cached_f, "closure")
      nms <- names(formals(cached_f))
      expect_true("x"      %in% nms)
      expect_true("n"      %in% nms)
      expect_true("update" %in% nms)
    })
  })
})

test_that("cache_fn uses '.update' when original function already has 'update'", {
  skip_if_not_installed("cachem")
  skip_if_not_installed("memoise")
  skip_if_not_installed("qs2")
  f <- function(x, update = FALSE) x
  withr::with_tempdir({
    withr::with_envvar(c(XDG_CACHE_HOME = getwd()), {
      cached_f <- cache_fn(f, subdir = "test_rename")
      expect_true(".update" %in% names(formals(cached_f)))
    })
  })
})

test_that("cache_dir and cache_path fall back to local cache/ when ECON_DATA_CACHE_ROOT is unset", {
  withr::with_tempdir({
    withr::with_envvar(c(ECON_DATA_CACHE_ROOT = ""), {
      expect_equal(as.character(cache_dir()), as.character(fs::path(fs::path_abs("."), "cache")))
      expect_equal(as.character(cache_path("a.qs2")), as.character(fs::path(fs::path_abs("."), "cache", "a.qs2")))
      expect_equal(as.character(cache_path("sub/a.qs2")), "sub/a.qs2")
    })
  })
})

test_that("cache_dir and cache_result redirect under ECON_DATA_CACHE_ROOT for git repos", {
  withr::with_tempdir({
    root <- fs::path_abs("ext_cache")
    repo <- fs::path_abs("my_paper")
    exp1 <- fs::path(repo, "experiments", "01_base")
    exp2 <- fs::path(repo, "experiments", "02_alt")
    fs::dir_create(fs::path(repo, ".git"))
    fs::dir_create(exp1)
    fs::dir_create(exp2)

    withr::with_envvar(c(ECON_DATA_CACHE_ROOT = as.character(root)), {
      expect_equal(as.character(cache_dir(repo)), as.character(fs::path(root, "my_paper", "_root")))
      expect_equal(as.character(cache_dir(exp1)), as.character(fs::path(root, "my_paper", "experiments", "01_base")))
      expect_false(identical(as.character(cache_path("x.rds", exp1)), as.character(cache_path("x.rds", exp2))))

      withr::with_dir(exp1, {
        val <- cache_result(list(k = 123L), "sample.rds")
        expect_equal(val, list(k = 123L))
        expect_false(fs::dir_exists(fs::path(exp1, "cache")))
        expect_true(fs::file_exists(fs::path(root, "my_paper", "experiments", "01_base", "sample.rds")))
      })
    })
  })
})
