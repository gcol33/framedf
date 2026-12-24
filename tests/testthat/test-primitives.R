test_that("lm_simple_cpp matches stats::lm", {
  set.seed(1)
  x <- stats::rnorm(60)
  y <- 2 - 0.4 * x + stats::rnorm(60)
  fit <- lm_simple_cpp(y, x)
  ref <- summary(stats::lm(y ~ x))
  expect_equal(c(fit$beta0, fit$beta1), unname(stats::coef(ref)[, "Estimate"]))
  expect_equal(fit$se, ref$coefficients["x", "Std. Error"])
  expect_equal(fit$p,  ref$coefficients["x", "Pr(>|t|)"])
  expect_equal(fit$r2, ref$r.squared)
  expect_equal(fit$r,  stats::cor(x, y))
})

test_that("residualize_cpp matches the residuals of stats::lm", {
  set.seed(1)
  X <- cbind(stats::rnorm(50), stats::rnorm(50))
  y <- X[, 1] - X[, 2] + stats::rnorm(50)
  expect_equal(as.numeric(residualize_cpp(y, X)),
               unname(stats::residuals(stats::lm(y ~ X))))
})

test_that("group_summary_cpp matches a one-way analysis of variance", {
  set.seed(1)
  g <- sample(c("b", "a", "c"), 90, replace = TRUE)
  y <- c(a = 0, b = 1, c = 3)[g] + stats::rnorm(90)
  fit <- group_summary_cpp(y, g)
  ref <- stats::anova(stats::lm(y ~ g))

  expect_equal(fit$f, ref[["F value"]][1])
  expect_equal(fit$p, ref[["Pr(>F)"]][1])
  expect_equal(fit$eta2, ref[["Sum Sq"]][1] / sum(ref[["Sum Sq"]]))

  ref_means <- tapply(y, g, mean)
  expect_equal(fit$means[names(ref_means)], c(ref_means)[names(ref_means)])
  expect_equal(c(fit$ns[names(ref_means)]), c(table(g))[names(ref_means)])
})

test_that(".lm_multiple matches stats::lm", {
  set.seed(1)
  x <- stats::rnorm(80)
  y <- x^2 + stats::rnorm(80, sd = 0.3)
  fit <- .lm_multiple(y, cbind(x, x^2))
  ref <- stats::lm(y ~ x + I(x^2))
  expect_equal(unname(fit$coef), unname(stats::coef(ref)))
  expect_equal(fit$r2, summary(ref)$r.squared)
})
