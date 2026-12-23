test_that("shade errors with NULLs", {
  expect_snapshot(
    error = TRUE,
    shade(NULL)
  )
})

test_that("shade errors with objects of length 0", {
  expect_snapshot(
    error = TRUE,
    shade(numeric(0))
  )
})

test_that("shade errors with list of length 0", {
  expect_snapshot(
    error = TRUE,
    shade(list())
  )
})


test_that("shade returns an object of class shade", {
  expect_s3_class(shade(c(1, 2, NA)), "shade")
  expect_s3_class(shade(c(1, 2, NA), broken_machine = 2), "shade")
})

test_that("shade returns right levels when no extra levels provided", {
  expect_equal(levels(shade(c(1, 2, NA))), c("!NA", "NA"))
})

test_that("shade returns the correct levels when extra levels provided", {
  expect_equal(
    levels(shade(c(1, 2, NA), broken_machine = 2)),
    c("!NA", "NA", "NA_broken_machine")
  )
})

sh_1 <- shade(c(3, 1, 2, NA), broken = 3)
act_1 <- paste0(sh_1)
exp_1 <- c("NA_broken", "!NA", "!NA", "NA")

sh_2 <- shade(c(3, 1, 2, NA), broken = 1)
act_2 <- paste0(sh_2)
exp_2 <- c("!NA", "NA_broken", "!NA", "NA")

sh_3 <- shade(c(3, 1, 2, NA), broken = 2)
act_3 <- paste0(sh_3)
exp_3 <- c("!NA", "!NA", "NA_broken", "NA")

test_that("shade returns the correct values", {
  expect_equal(act_1, exp_1)
  expect_equal(act_2, exp_2)
  expect_equal(act_3, exp_3)
})

sh_4 <- shade(list(3, list(1), c(2, 3), list()))
act_4 <- paste0(sh_4)
exp_4 <- c("!NA", "!NA", "!NA", "NA")

test_that("shade returns the correct values with list columns", {
  expect_equal(act_4, exp_4)
  expect_snapshot(
    error = TRUE,
    shade(list(3, list(1), c(2, 3), list()), broken = 3)
  )
})

test_that("shade class is preserved across vctrs and dplyr row-binding", {
  s_plain <- shade(c(1, NA))
  s_extra <- shade(c(2, NA), broken = 2)

  combined <- vctrs::vec_c(s_plain, s_extra)
  expect_s3_class(combined, c("shade", "factor"), exact = TRUE)
  expect_equal(levels(combined), c("!NA", "NA", "NA_broken"))
  expect_equal(as.character(combined), c("!NA", "NA", "NA_broken", "NA"))

  with_na <- vctrs::vec_c(NA, s_plain)
  expect_s3_class(with_na, c("shade", "factor"), exact = TRUE)

  expect_equal(
    vctrs::vec_c(s_plain, factor("other")),
    factor(c("!NA", "NA", "other"), levels = c("!NA", "NA", "other"))
  )
  expect_equal(vctrs::vec_c(s_plain, "other"), c("!NA", "NA", "other"))
  expect_equal(
    vctrs::vec_cast(c("!NA", "NA"), s_plain),
    shade(c(1, NA))
  )

  d1 <- nabular(tibble::tibble(x = c(1, NA)))
  d2 <- nabular(tibble::tibble(x = c(2, NA))) %>%
    recode_shadow(x = .where(x == 2 ~ "broken"))
  bound <- dplyr::bind_rows(d1, d2)
  expect_s3_class(bound$x_NA, c("shade", "factor"), exact = TRUE)
  expect_equal(levels(bound$x_NA), c("!NA", "NA", "NA_broken"))
})
