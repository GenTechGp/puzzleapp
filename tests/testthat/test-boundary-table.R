# make_boundary_table(): the first data the variant tables render, so their
# column filters get each number column's range and each factor's levels.
# Rows: dummy1, dummy2, number min, number max, one row per factor level.

boundary_data <- function() data.table::data.table(
  NUM    = c(NA, 12.5, -3, NA, 47, 8),
  INT    = c(5L, NA, 21L, 3L, NA, 9L),
  INF    = c(NA, 2, Inf, NA, 1, NA),
  EMPTY  = NA_real_,
  NODATE = as.Date(NA),
  FAC    = factor(c(NA, "b", "a", "b", NA, "a"), levels = c("a", "b", "c")),
  ONE    = factor(c("x", NA, "x", "x", "x", NA)),
  NONE   = factor(rep(NA_character_, 6)),
  TXT    = c("t1", "t2", "t3", "t4", "t5", "t6")
)

test_that("number min/max rows round the observed range and skip all-NA columns", {
  out <- make_boundary_table(boundary_data(), round_base = 10, slice_pct = 100)
  expect_equal(out$NUM[3:4], c(-10, 50))
  expect_equal(out$INT[3:4], c(0L, 30L))
  expect_equal(out$INF[3:4], c(0, Inf))
  # all NA: the min/max rows keep the first row's value
  expect_true(all(is.na(out$EMPTY[3:4])))
  expect_true(all(is.na(out$NODATE[3:4])))
})

test_that("data_ranges set the dummy and min/max rows of a number column", {
  out <- make_boundary_table(boundary_data(), slice_pct = 100,
                             data_ranges = data.table::data.table(name = "NUM", min = 1, max = 0))
  expect_equal(out$NUM[1:4], c(0, 1, 0, 1))
})

test_that("factor dummies are the first two values in row order, synthetic when fewer are used", {
  out <- make_boundary_table(boundary_data(), slice_pct = 100)
  expect_identical(as.character(out$FAC[1:2]), c("b", "a"))
  expect_identical(levels(out$FAC), c("a", "b", "c"))
  expect_identical(as.character(out$ONE[1:2]), c("x", "dummy2_ONE"))
  expect_identical(levels(out$ONE), c("x", "dummy2_ONE"))
  expect_identical(as.character(out$NONE[1:2]), c("dummy1_NONE", "dummy2_NONE"))
  # one row per level after dummy1, dummy2, min, max
  expect_identical(nrow(out), 4L + 3L + 2L + 2L)
  expect_identical(as.character(out$FAC[5:7]), c("a", "b", "c"))
  expect_identical(out$.row_id, seq_len(nrow(out)))
})

test_that("the input table is left unchanged", {
  x <- boundary_data()
  before <- data.table::copy(x)
  make_boundary_table(x, slice_pct = 100)
  expect_identical(x, before)
})

test_that("no column of the input is copied (FEAT-09: seconds on a 5M-row table)", {
  skip_if_not(capabilities("profmem"))
  n <- 1e5
  x <- data.table::data.table(NUM = c(NA, seq_len(n - 1) / 3),
                              FAC = factor(rep(c("a", "b", NA), length.out = n)))
  make_boundary_table(x[1:10], slice_pct = 100)  # first call loads code: not counted
  f <- tempfile()
  on.exit(unlink(f))
  # report every allocation of at least 1e5 bytes; a column is 4e5 to 8e5
  utils::Rprofmem(f, threshold = n)
  make_boundary_table(x, slice_pct = 100)
  utils::Rprofmem(NULL)
  big <- grep("^[0-9]+ :", readLines(f), value = TRUE)
  # allowed: unique() of the factor marks duplicates in one 4-byte-per-row vector
  expect_lte(sum(as.numeric(sub(" :.*", "", big))), 4 * n + 1024)
})
