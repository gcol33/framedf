test_that("triage() returns an object of class frame_df", {
  fd <- triage(data.frame(x = 1:30, y = stats::rnorm(30)))
  expect_s3_class(fd, "frame_df")
})

test_that("triage() rejects non data frames", {
  expect_error(triage(1:10), "data frame")
})

test_that("framedf_settings() returns a named list with sane defaults", {
  s <- framedf_settings()
  expect_type(s, "list")
  expect_true(all(c("min_obs", "strong_threshold", "moderate_threshold",
                    "weak_threshold", "subsample_threshold") %in% names(s)))
  expect_true(s$strong_threshold > s$moderate_threshold)
  expect_true(s$moderate_threshold > s$weak_threshold)
})

test_that("framedf_settings() accepts overrides through ...", {
  s <- framedf_settings(strong_threshold = 0.7)
  expect_equal(s$strong_threshold, 0.7)
})

test_that("framedf exports no name that masks base or recommended packages", {
  ours <- getNamespaceExports("framedf")
  theirs <- unlist(lapply(
    c("base", "stats", "utils", "graphics", "grDevices", "methods"),
    getNamespaceExports
  ))
  expect_length(intersect(ours, theirs), 0L)
})

test_that("nested structure on large data is exact and ignores the RNG state", {
  set.seed(1)
  n    <- 60000L
  site <- sample(rep_len(1:600, n))
  df <- data.frame(site_id = site,
                   region  = paste0("r", site %% 20L),
                   v       = stats::rnorm(n))
  nested <- triage(df)$structure$nested
  expect_length(nested, 1L)
  expect_equal(nested[[1]], list(child = "site_id", parent = "region"))

  # One row that puts a site into a second region breaks the nesting,
  # whichever rows a random draw would have picked.
  df$region[which(df$site_id == 7L)[1L]] <- "zz"
  for (seed in 1:8) {
    set.seed(seed)
    expect_length(triage(df)$structure$nested, 0L)
  }
})

test_that(".is_nested follows the definition", {
  a <- c(1, 1, 2, 2, 3, 3)
  expect_true(.is_nested(a, c("x", "x", "x", "x", "y", "y")))
  expect_false(.is_nested(a, c("x", "y", "x", "x", "y", "y")))
  expect_false(.is_nested(1:6, a))
  expect_false(.is_nested(rep(1, 6), a))
  expect_true(.is_nested(factor(a), factor(c("x", "x", "x", "x", "y", "y"))))
})
