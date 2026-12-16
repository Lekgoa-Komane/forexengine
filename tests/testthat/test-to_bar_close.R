# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Tests for to_bar_close()   (registry times at the bar close)
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>

utc <- function(x) as.POSIXct(x, tz = "UTC")

test_that("a daily time moves to 23:59 of the same day", {
  expect_equal(
    to_bar_close(utc("2024-03-05 00:00:00"), "daily"),
    utc("2024-03-05 23:59:00")
  )
})

test_that("a weekly time moves from Monday 00:00 to Friday 23:59", {
  # 2024-03-04 is a Monday
  expect_equal(
    to_bar_close(utc("2024-03-04 00:00:00"), "weekly"),
    utc("2024-03-08 23:59:00")
  )
})

test_that("h1 and h4 times do not change", {
  x <- utc("2024-03-05 08:00:00")

  expect_equal(to_bar_close(x, "h1"), x)
  expect_equal(to_bar_close(x, "h4"), x)
})

test_that("seconds since 1970, as the C++ returns them, are accepted", {
  secs <- as.numeric(utc("2024-03-05 00:00:00"))

  expect_equal(to_bar_close(secs, "daily"), utc("2024-03-05 23:59:00"))
  expect_equal(to_bar_close(secs, "h1"), utc("2024-03-05 00:00:00"))
})

test_that("NA stays NA", {
  res <- to_bar_close(c(NA_real_, as.numeric(utc("2024-03-05"))), "daily")

  expect_true(is.na(res[1]))
  expect_equal(res[2], utc("2024-03-05 23:59:00"))
})

test_that("several times keep their order", {
  x <- utc(c("2024-03-04", "2024-03-11", "2024-03-18"))

  res <- to_bar_close(x, "weekly")

  expect_equal(
    res,
    utc(c("2024-03-08 23:59:00", "2024-03-15 23:59:00", "2024-03-22 23:59:00"))
  )
})

test_that("a daily zone formed on a day is not known before that day closes", {
  formed_at <- to_bar_close(utc("2024-03-05 00:00:00"), "daily")
  h1_swing_during_the_day <- utc("2024-03-05 14:00:00")
  h1_swing_next_day <- utc("2024-03-06 01:00:00")

  expect_false(formed_at <= h1_swing_during_the_day)
  expect_true(formed_at <= h1_swing_next_day)
})
