# Least-squares primitives written in R. The simple regression, the
# residualisation and the one-way ANOVA summary live in src/primitives.cpp.

# Multiple regression of y on the columns of X (intercept added).
# NA-free input assumed.
.lm_multiple <- function(y, X) {
  n <- nrow(X); p <- ncol(X)
  if (n < p + 2L) return(NULL)

  Xd     <- cbind(1, X)
  qr_fit <- qr(Xd)
  coef   <- qr.coef(qr_fit, y)
  yhat   <- qr.fitted(qr_fit, y)
  resid  <- y - yhat

  sse <- sum(resid^2)
  sst <- sum((y - mean(y))^2)
  r2  <- if (sst > 0) 1 - sse / sst else 0

  list(coef = coef, r2 = r2, residuals = resid, n = n)
}
