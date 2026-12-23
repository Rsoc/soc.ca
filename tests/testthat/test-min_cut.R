test_that("min_cut handles floating-point values without factor label errors", {
  set.seed(1)
  x <- rnorm(450)
  res <- min_cut(x, min.size = 10)

  expect_s3_class(res, "ordered")
  expect_length(res, 450)
  expect_equal(nlevels(res), 45)
  expect_true(all(table(res) == 10))
})

test_that("min_cut orders levels and assigns values in numerical order", {
  b <- c(rep(0, 50), 1:500)
  res <- min_cut(b, min.size = 20)

  expect_s3_class(res, "ordered")
  expect_equal(levels(res)[1:6], c("0:0", "1:20", "21:40", "41:60", "61:80", "81:100"))

  ranges <- tapply(b, res, range)
  expect_equal(ranges[["0:0"]], c(0, 0))
  expect_equal(ranges[["1:20"]], c(1, 20))
  expect_equal(ranges[["21:40"]], c(21, 40))
  expect_equal(ranges[["101:120"]], c(101, 120))
  expect_equal(ranges[["481:500"]], c(481, 500))

  neg <- -50:50
  res_neg <- min_cut(neg, min.size = 10)
  expect_equal(levels(res_neg)[1:6], c("-50:-41", "-40:-31", "-30:-21", "-20:-11", "-10:-1", "0:9"))
  neg_ranges <- tapply(neg, res_neg, range)
  expect_equal(neg_ranges[["-50:-41"]], c(-50, -41))
  expect_equal(neg_ranges[["-10:-1"]], c(-10, -1))
})

test_that("min_cut preserves NAs and handles single-unique-value and all-NA inputs", {
  x_na <- c(NA, 1:30, NA)
  res_na <- min_cut(x_na, min.size = 10)
  expect_length(res_na, 32)
  expect_true(is.na(res_na[1]))
  expect_true(is.na(res_na[32]))
  expect_equal(levels(res_na), c("1:10", "11:20", "21:30"))

  res_const <- min_cut(rep(5, 20), min.size = 5)
  expect_s3_class(res_const, "ordered")
  expect_equal(levels(res_const), "5:5")
  expect_equal(as.character(res_const), rep("5:5", 20))

  res_all_na <- min_cut(c(NA_real_, NA_real_))
  expect_s3_class(res_all_na, "ordered")
  expect_length(res_all_na, 2)
  expect_true(all(is.na(res_all_na)))
})
