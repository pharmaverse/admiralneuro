# Helper: call compute_cdrgs() with M and a vector of the five secondary boxes
# (orientation, judgment, community, home, personal_care)
cdrgs <- function(m, s) {
  compute_cdrgs(
    memory = m,
    orientation = s[1],
    judgment = s[2],
    community = s[3],
    home = s[4],
    personal_care = s[5]
  )
}

# ---- Memory = 0 ----
test_that("Test 1: M = 0 with fewer than two impaired secondary boxes gives 0", {
  expect_equal(cdrgs(0, c(0.5, 0, 0, 0, 0)), 0)
})

test_that("Test 2: M = 0 with two or more secondary boxes >= 0.5 gives 0.5", {
  expect_equal(cdrgs(0, c(0.5, 1, 0, 0, 0)), 0.5)
})

# ---- Memory = 0.5 ----
test_that("Test 3: M = 0.5 with three or more secondary boxes >= 1 gives 1", {
  expect_equal(cdrgs(0.5, c(1, 1, 2, 0, 0)), 1)
})

test_that("Test 4: M = 0.5 with fewer than three secondary boxes >= 1 gives 0.5", {
  expect_equal(cdrgs(0.5, c(1, 1, 0.5, 0, 0)), 0.5)
})

test_that("Test 5: M = 0.5 cannot give 0", {
  expect_equal(cdrgs(0.5, c(0, 0, 0, 0, 0)), 0.5)
})

# ---- Memory >= 1 ----
test_that("Test 6: three or more secondary boxes equal to M gives M", {
  expect_equal(cdrgs(2, c(2, 2, 2, 2, 0)), 2)
  expect_equal(cdrgs(3, c(3, 3, 3, 2, 1)), 3)
})

test_that("Test 7: three or more secondary boxes below M gives their majority score", {
  expect_equal(cdrgs(2, c(2, 1, 1, 1, 1)), 1)
  expect_equal(cdrgs(2, c(2, 2, 1, 1, 1)), 1)
})

test_that("Test 8: three or more secondary boxes above M gives their majority score", {
  expect_equal(cdrgs(1, c(2, 2, 3, 1, 0)), 2)
})

test_that("Test 9: three on one side of M and two on the other gives M", {
  expect_equal(cdrgs(2, c(3, 3, 3, 1, 1)), 2)
})

test_that("Test 10: ties on one side of M are resolved by the score closest to M", {
  # Below M: 2, 2, 1, 1 -> tie between 2 and 1 -> 2 is closest to M = 3
  expect_equal(cdrgs(3, c(3, 2, 2, 1, 1)), 2)
})

test_that("Test 11: no more than two secondary boxes on either side of M gives M", {
  expect_equal(cdrgs(1, c(0.5, 2, 2, 0.5, 1)), 1)
})

test_that("Test 12: M >= 1 cannot give 0; majority 0 gives 0.5", {
  expect_equal(cdrgs(1, c(0, 0, 0, 0, 0)), 0.5)
  expect_equal(cdrgs(1, c(1, 0, 0, 0.5, 0)), 0.5)
})

# ---- Vector input and missing values ----
test_that("Test 13: vector input returns one score per assessment", {
  expect_equal(
    compute_cdrgs(
      memory = c(0, 2, 3),
      orientation = c(0.5, 2, 3),
      judgment = c(0.5, 1, 3),
      community = c(0, 1, 3),
      home = c(0, 1, 2),
      personal_care = c(0, 1, 1)
    ),
    c(0.5, 1, 3)
  )
})

test_that("Test 14: any missing box score gives NA", {
  expect_equal(cdrgs(NA_real_, c(0, 0, 0, 0, 0)), NA_real_)
  expect_equal(cdrgs(1, c(1, 1, NA_real_, 1, 1)), NA_real_)
})

# ---- Input validation ----
test_that("Test 15: a value outside 0, 0.5, 1, 2, 3 triggers an error", {
  expect_snapshot_error(cdrgs(0.7, c(0, 0, 0, 0, 0)))
})

test_that("Test 16: Personal Care rated 0.5 triggers an error", {
  expect_snapshot_error(cdrgs(1, c(1, 1, 1, 1, 0.5)))
})

test_that("Test 17: box score vectors of different lengths trigger an error", {
  expect_snapshot_error(
    compute_cdrgs(
      memory = c(1, 2),
      orientation = 1,
      judgment = 1,
      community = 1,
      home = 1,
      personal_care = 1
    )
  )
})

test_that("Test 18: non-numeric input triggers an error", {
  expect_snapshot_error(cdrgs("1", c(1, 1, 1, 1, 1)))
})
