test_that("non-finite values are screened as missing and do not stop triage()", {
  set.seed(1)
  df <- data.frame(a = c(stats::rnorm(30), Inf, -Inf, NaN), b = stats::rnorm(33))
  fd <- triage(df)
  expect_s3_class(fd, "frame_df")

  pair <- Filter(function(f) f$type == "numeric_numeric",
                 fd$relationship_findings)
  expect_length(pair, 1L)
  expect_equal(pair[[1]]$evidence$n, 30L)

  out <- Filter(function(f) f$type == "outlier" && f$column == "a",
                fd$anomaly_findings)
  expect_length(out, 1L)
  expect_true(all(c(31L, 32L) %in% out[[1]]$indices))
})

test_that("sums that overflow leave the pair unscreened", {
  set.seed(1)
  df <- data.frame(
    a = c(1e308, -1e308, stats::rnorm(40)),
    b = stats::rnorm(42),
    g = sample(letters[1:3], 42, replace = TRUE)
  )
  expect_s3_class(triage(df), "frame_df")
})

test_that("a column that is constant on the complete cases of a pair is skipped", {
  set.seed(1)
  df <- data.frame(
    x = c(rep(5, 60), stats::rnorm(40)),
    y = c(stats::rnorm(60), rep(NA, 40))
  )
  fd <- triage(df)
  expect_length(
    Filter(function(f) f$type == "numeric_numeric", fd$relationship_findings),
    0L
  )
})

test_that("C++ primitives return NULL when nothing can be estimated", {
  expect_null(lm_simple_cpp(c(1, 2), c(1, 2)))
  expect_null(lm_simple_cpp(c(1, 2, 3, 4), c(1, 1, 1, 1)))
  expect_null(group_summary_cpp(c(1, 2, 3, 4), rep("a", 4)))
})

test_that("residualisation handles a rank-deficient design", {
  set.seed(1)
  y <- stats::rnorm(40)
  z <- stats::rnorm(40)
  X <- cbind(z, 2 * z)
  res <- as.numeric(residualize_cpp(y, X))
  expect_false(anyNA(res))
  expect_equal(res, unname(stats::residuals(stats::lm(y ~ z))))
})

test_that("unused factor levels do not change the triage", {
  set.seed(1)
  n <- 60
  g_chr <- rep(c("a", "b"), n / 2)
  h     <- rep(c("p", "q"), n / 2)
  y     <- stats::rnorm(n)
  y[which(g_chr == "a")[1:20]] <- NA

  with_unused <- data.frame(
    g = factor(g_chr, levels = c("a", "A", "b", letters[3:26])),
    h = h, y = y
  )
  plain <- data.frame(g = g_chr, h = h, y = y)

  fd_f <- triage(with_unused)
  fd_c <- triage(plain)

  expect_equal(fd_f$roles, fd_c$roles)
  types <- function(x) sort(vapply(x, function(f) f$type, character(1L)))
  expect_equal(types(fd_f$relationship_findings),
               types(fd_c$relationship_findings))
  expect_true("cat_cat" %in% types(fd_f$relationship_findings))
  expect_equal(types(fd_f$missingness_findings),
               types(fd_c$missingness_findings))
  expect_true("missingness_clustered" %in% types(fd_f$missingness_findings))
  expect_equal(types(fd_f$anomaly_findings), types(fd_c$anomaly_findings))
})

test_that("a POSIXlt column is read as temporal", {
  df <- data.frame(v = seq_len(50) / 7)
  df$t <- as.POSIXlt(as.POSIXct("2020-01-01", tz = "UTC") + seq_len(50) * 86400)
  fd <- triage(df)
  expect_equal(fd$roles[["t"]], "temporal")
})

test_that("triage() leaves the caller's random-number stream untouched", {
  set.seed(1)
  df <- data.frame(x = stats::rnorm(400), y = stats::rnorm(400))
  df$y <- df$y + df$x

  set.seed(42)
  expected <- stats::runif(1)

  set.seed(42)
  triage(df, subsample_threshold = 100L, subsample_probe = 50L,
         subsample_confirm = 200L)
  expect_equal(stats::runif(1), expected)
})

test_that("adjustment columns are validated", {
  set.seed(1)
  df <- data.frame(a = stats::rnorm(50), b = stats::rnorm(50),
                   g = sample(letters[1:3], 50, replace = TRUE))
  expect_error(triage(df, adjustment = "g"), "must be numeric")
  expect_error(triage(df, adjustment = 1), "must be a character vector")
  expect_error(triage(df, adjustment = c("a", "not_a_column")),
               "not found in `data`: not_a_column")
})

test_that("relationships() rejects an unknown min_strength", {
  fd <- triage(data.frame(x = 1:30, y = stats::rnorm(30)))
  expect_error(relationships(fd, min_strength = "huge"), "min_strength")
  out <- NULL
  utils::capture.output(
    out <- suppressMessages(relationships(fd, min_strength = "structural"))
  )
  expect_type(out, "list")
})

test_that("anomalies() returns an empty list when nothing is flagged", {
  fd <- triage(data.frame(x = seq(0.5, 29.5)))
  out <- NULL
  utils::capture.output(out <- anomalies(fd))
  expect_identical(out, list())
})
