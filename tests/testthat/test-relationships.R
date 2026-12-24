test_that("a strong linear pair is flagged as meaningful and strong", {
  set.seed(1)
  x <- stats::rnorm(200)
  df <- data.frame(x = x, y = 0.9 * x + stats::rnorm(200, sd = 0.3))
  fd <- triage(df)
  meas <- Filter(function(f) f$type == "numeric_numeric",
                 fd$relationship_findings)
  expect_length(meas, 1L)
  expect_equal(meas[[1]]$strength, "strong")
  expect_equal(meas[[1]]$kind, "meaningful")
})

test_that("a categorical with id-like name and strong group effect is suspicious", {
  set.seed(1)
  obs <- sample(letters[1:8], 400, replace = TRUE)
  effect <- stats::setNames(stats::rnorm(8, 0, 5), letters[1:8])
  y <- effect[obs] + stats::rnorm(400)
  df <- data.frame(observer_id = obs, y = as.numeric(y))
  fd <- triage(df)
  cat_findings <- Filter(function(f) f$type == "categorical_numeric",
                         fd$relationship_findings)
  expect_true(length(cat_findings) >= 1L)
  expect_equal(cat_findings[[1]]$kind, "suspicious")
  expect_equal(cat_findings[[1]]$concern, "possible observer effect")
})

test_that("temporal × spatial drift fires when present", {
  set.seed(1)
  yr <- sample(2000:2020, 500, replace = TRUE)
  df <- data.frame(year = yr,
                   longitude = 10 + (yr - 2010) * 0.3 + stats::rnorm(500, sd = 0.1),
                   y = stats::rnorm(500))
  fd <- triage(df)
  drift <- Filter(function(f) f$type == "drift", fd$relationship_findings)
  expect_true(length(drift) >= 1L)
  expect_true(drift[[1]]$kind %in% c("suspicious", "negligible"))
})

test_that("constrained complement pairs are flagged as structural", {
  set.seed(1)
  a <- stats::runif(200, 0, 1)
  df <- data.frame(native_cover = a, alien_cover = 1 - a)
  fd <- triage(df)
  comp <- Filter(function(f) f$type == "compositional",
                 fd$relationship_findings)
  expect_length(comp, 1L)
  expect_equal(comp[[1]]$kind, "structural")
})

test_that("ignored columns are excluded from the numeric pair sweep", {
  df <- data.frame(plot_id = 1:50, x = stats::rnorm(50), y = stats::rnorm(50))
  fd <- triage(df)
  expect_true("plot_id" %in% fd$ignored_cols)
  pair_x <- vapply(fd$relationship_findings, `[[`, character(1L), "x")
  pair_y <- vapply(fd$relationship_findings, `[[`, character(1L), "y")
  expect_false("plot_id" %in% c(pair_x, pair_y))
})

test_that("adjustment shrinks an apparent correlation through a confounder", {
  set.seed(1)
  z <- stats::rnorm(200)
  df <- data.frame(
    x = z + stats::rnorm(200, sd = 1.5),
    y = z + stats::rnorm(200, sd = 1.5),
    z = z
  )
  raw <- triage(df)
  adj <- triage(df, adjustment = "z")

  raw_finding <- raw$relationship_findings[[
    which(vapply(raw$relationship_findings,
                 function(f) all(c("x", "y") %in% c(f$x, f$y)),
                 logical(1L)))[1L]
  ]]
  adj_finding <- adj$relationship_findings[[
    which(vapply(adj$relationship_findings,
                 function(f) all(c("x", "y") %in% c(f$x, f$y)),
                 logical(1L)))[1L]
  ]]
  expect_gt(abs(raw_finding$evidence$r), abs(adj_finding$evidence$r))
})

test_that("a grouping column with few rows per level yields no confounded finding", {
  set.seed(3)
  n <- 20
  hits <- 0L
  for (i in seq_len(100)) {
    x <- stats::rnorm(n)
    df <- data.frame(
      x = x,
      y = 0.7 * x + stats::rnorm(n, sd = 0.7),
      z = sample(rep_len(paste0("L", 1:15), n))
    )
    types <- vapply(triage(df)$relationship_findings,
                    function(f) f$type, character(1L))
    hits <- hits + ("confounded" %in% types)
  }
  expect_equal(hits, 0L)
})

test_that("a grouping column that drives both variables is reported as a confounder", {
  set.seed(1)
  n    <- 300
  site <- sample(c("a", "b", "c"), n, replace = TRUE)
  eff  <- c(a = 0, b = 5, c = 10)[site]
  df <- data.frame(site = site,
                   x = eff + stats::rnorm(n),
                   y = eff + stats::rnorm(n))
  conf <- Filter(function(f) f$type == "confounded",
                 triage(df)$relationship_findings)
  expect_length(conf, 1L)
  expect_equal(conf[[1]]$adjustment_vars, "site")
})

test_that("relationships() prints every finding it returns", {
  set.seed(1)
  n  <- 200
  g  <- sample(c("a", "b", "c"), n, replace = TRUE)
  df <- data.frame(x = stats::rnorm(n), g = g,
                   h = sample(c("u", "v"), n, replace = TRUE))
  df$y <- 0.2 * df$x + stats::rnorm(n) + 0.4 * (g == "a")
  fd <- triage(df)

  shown <- function(...) {
    res <- NULL
    out <- utils::capture.output(
      res <- suppressMessages(relationships(fd, ...))
    )
    list(out = out, findings = res,
         headers = grep("^[^ ].* ~ ", out, value = TRUE))
  }
  expected <- function(res) vapply(res, .relationship_header, character(1L))

  for (s in c("negligible", "weak", "moderate", "strong")) {
    r <- shown(min_strength = s)
    expect_setequal(r$headers, expected(r$findings))
  }
  expect_length(shown(min_strength = "negligible")$findings,
                length(fd$relationship_findings))

  default <- shown()
  expect_true("weak" %in% default$out)
  expect_false("negligible" %in% default$out)
  expect_setequal(default$headers, c("y ~ x", "y ~ g"))

  negligible <- shown(kind = "negligible")
  expect_gt(length(negligible$headers), 0L)
  expect_setequal(negligible$headers, expected(negligible$findings))
  expect_error(relationships(fd, kind = "huge"), "`kind` must be")
})

test_that("a weak finding has kind weak whatever its type", {
  for (type in c("numeric_numeric", "categorical_numeric", "cat_cat", "drift")) {
    f <- list(type = type, x = "g", y = "y", n_levels = 3L)
    kind <- function(strength) {
      .finding_kind(c(f, strength = strength), c(g = "categorical"), list(),
                    framedf_settings())
    }
    expect_equal(kind("weak"), "weak", info = type)
    expect_equal(kind("negligible"), "negligible", info = type)
  }
})
