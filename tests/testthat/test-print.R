test_that("print.frame_df runs without error and includes the headline shape", {
  set.seed(1)
  df <- data.frame(x = 1:50, y = stats::rnorm(50))
  fd <- triage(df)
  out <- capture.output(print(fd))
  expect_true(any(grepl("^framedf", out)))
  expect_true(any(grepl("rows", out)))
  expect_true(any(grepl("^Structure",     out)))
  expect_true(any(grepl("^Relationships", out)))
  expect_true(any(grepl("^Anomalies",     out)))
})

test_that("relationships() prints meaningful section when a strong pair exists", {
  set.seed(1)
  x <- stats::rnorm(200)
  fd <- triage(data.frame(x = x, y = 0.9 * x + stats::rnorm(200, sd = 0.3)))
  out <- capture.output(relationships(fd))
  expect_true(any(grepl("meaningful", out)))
  expect_true(any(grepl("strong", out)))
})

test_that("details() prints the four sections", {
  fd <- triage(data.frame(x = 1:30, y = stats::rnorm(30)))
  out <- capture.output(details(fd))
  expect_true(any(grepl("Analysis mode", out)))
  expect_true(any(grepl("Column roles",  out)))
  expect_true(any(grepl("Skipped",       out)))
  expect_true(any(grepl("Backend",       out)))
})

test_that("anomalies() prints something when nothing is wrong", {
  fd <- triage(data.frame(x = stats::rnorm(50), y = stats::rnorm(50)))
  expect_silent({ out <- capture.output(anomalies(fd)) })
  expect_true(any(grepl("Anomalies", out)))
})

test_that("relationships() describes every finding type", {
  set.seed(2)
  n    <- 300
  site <- sample(c("a", "b", "c"), n, replace = TRUE)
  eff  <- c(a = 0, b = 5, c = 10)[site]
  df <- data.frame(
    site = site,
    grp  = ifelse(site == "a", "u", sample(c("u", "v"), n, replace = TRUE)),
    y1   = eff + stats::rnorm(n),
    y2   = -eff + stats::rnorm(n),
    x    = stats::rnorm(n)
  )
  df$q <- df$x^2 + stats::rnorm(n, sd = 0.2)
  fd <- triage(df)

  types <- vapply(fd$relationship_findings, function(f) f$type, character(1L))
  expect_true(all(c("confounded", "nonlinear", "multi_target", "cat_cat")
                  %in% types))

  out <- capture.output(relationships(fd))
  expect_true(any(grepl("pattern: weakens after adjustment", out)))
  expect_true(any(grepl("adjusted for: site", out)))
  expect_true(any(grepl("pattern: curved relationship", out)))
  expect_true(any(grepl("pattern: group effect on several columns", out)))
  expect_true(any(grepl("pattern: association between categories", out)))
  expect_true("y1, y2 ~ site" %in% out)

  # Every pair header is followed by at least one indented field.
  headers <- grep(" ~ ", out)
  headers <- headers[!grepl("^  ", out[headers])]
  expect_true(all(grepl("^  ", out[headers + 1L])))
})

test_that("anomalies() describes isolated dates and swapped coordinates", {
  set.seed(1)
  df <- data.frame(
    lat  = stats::runif(100, 100, 170),
    lon  = stats::runif(100, 10, 50),
    date = as.Date("2020-01-01") + c(sample(0:365, 98, replace = TRUE),
                                     20000, 30000)
  )
  out <- capture.output(anomalies(triage(df)))
  expect_false(any(grepl("^  type:", out)))
  expect_true(any(grepl("isolated values outside the main sampling period",
                        out)))
  expect_true(any(grepl("fence: \\[20[0-9]{2}-[0-9]{2}-[0-9]{2}, ", out)))
  expect_true(any(grepl("latitude and longitude possibly swapped", out)))
  expect_true(any(grepl("columns: lat, lon", out)))
})

test_that("anomaly sentences agree with the number of columns", {
  phrase <- function(tag, cols) {
    .anomaly_phrase(tag, lapply(cols, function(nm) list(column = nm)))
  }
  expected <- list(
    implausible_values          = c("contains", "contain"),
    exceed_expected_totals      = c("occasionally exceeds",
                                    "occasionally exceed"),
    inconsistent_capitalization = c("contains", "contain"),
    very_few_rows_levels        = c("has", "have"),
    outliers                    = c("contains", "contain"),
    skewed_distribution         = c("shows", "show"),
    isolated_temporal           = c("has", "have")
  )
  for (tag in names(expected)) {
    verb <- expected[[tag]]
    expect_match(phrase(tag, "a"), paste0("^a ", verb[[1L]], " "), info = tag)
    expect_match(phrase(tag, c("a", "b")), paste0("^a and b ", verb[[2L]], " "),
                 info = tag)
  }
})
