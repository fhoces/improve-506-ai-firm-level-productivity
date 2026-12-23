# Estimators behind Table 2 of the article, in base R. No package is needed.

# Drops columns that are linear combinations of earlier ones.
full_rank <- function(X) { q <- qr(X, tol = 1e-9); X[, sort(q$pivot[seq_len(q$rank)]), drop = FALSE] }

# Two-stage least squares, weighted. OLS when Z is X. Robust covariance of the sandwich form.
#   y outcome, X regressors (intercept included), Z instruments (all exogenous columns of X included), w weights
tsls <- function(y, X, Z = X, w = rep(1, length(y)), robust = "HC1") {
  s <- sqrt(w); ys <- y * s; Xs <- X * s; Zs <- Z * s; n <- length(y); k <- ncol(X)
  Xh <- if (identical(X, Z)) Xs else qr.fitted(qr(Zs), Xs)                       # first stage
  A <- solve(crossprod(Xh)); b <- drop(A %*% crossprod(Xh, ys))
  e <- drop(y - X %*% b)                                                         # residual with the actual X
  V <- A %*% crossprod(Xh * (e * s)) %*% A                                       # (Xh * s * e) = w * x * e
  if (robust == "HC1") V <- V * n / (n - k)
  ybar <- sum(w * y) / sum(w)
  list(b = setNames(b, colnames(X)), se = setNames(sqrt(diag(V)), colnames(X)), V = V, e = e, n = n, k = k,
       r2 = 1 - sum(w * e^2) / sum(w * (y - ybar)^2))
}

# F statistic that the coefficients named in `set` are all zero, from a robust covariance.
wald_F <- function(fit, set) { i <- match(set, names(fit$b)); drop(t(fit$b[i]) %*% solve(fit$V[i, i], fit$b[i])) / length(i) }

# Hansen's J: two-step efficient GMM, weighting matrix from the 2SLS residuals.
hansen_J <- function(y, X, Z, w = rep(1, length(y)), e = tsls(y, X, Z, w)$e) {
  if (ncol(Z) <= ncol(X)) return(c(J = NA, df = 0, p = NA))
  W <- solve(crossprod(Z * (w * e))); ZX <- crossprod(Z, X * w); Zy <- crossprod(Z, y * w)
  b <- solve(t(ZX) %*% W %*% ZX, t(ZX) %*% W %*% Zy); m <- Zy - ZX %*% b
  J <- drop(t(m) %*% W %*% m); df <- ncol(Z) - ncol(X); c(J = J, df = df, p = pchisq(J, df, lower.tail = FALSE))
}

# Entropy balancing (Hainmueller 2012): weights for the controls, as close as possible to equal, such that the
# weighted moments of the controls equal the moments of the treated. Solved on the dual by Newton steps.
#   X covariates without intercept, d 1 for treated; moments 1 mean, 2 + variance, 3 + skewness
entropy_balance <- function(X, d, moments = 3, scale = "treated", tol = 1e-9, maxit = 500) {
  X <- as.matrix(X); m1 <- colMeans(X[d == 1, , drop = FALSE]); s1 <- apply(X[d == 1, , drop = FALSE], 2, sd)
  s1[!is.finite(s1) | s1 == 0] <- 1; S <- sweep(sweep(X, 2, m1), 2, s1, "/")
  C <- S                                                                         # equal powers = equal mean, sd, skewness
  if (moments >= 2) C <- cbind(C, S^2)
  if (moments >= 3) C <- cbind(C, S^3)
  C0 <- full_rank(cbind(1, C))[, -1, drop = FALSE]                               # powers of a dummy repeat the dummy
  G <- sweep(C0[d == 0, , drop = FALSE], 2, colMeans(C0[d == 1, , drop = FALSE]))
  l <- rep(0, ncol(G)); obj <- function(l) { v <- drop(G %*% l); a <- max(v); a + log(sum(exp(v - a))) }
  f <- obj(l)
  for (it in seq_len(maxit)) { v <- drop(G %*% l); p <- exp(v - max(v)); p <- p / sum(p); g <- drop(crossprod(G, p))
    if (max(abs(g)) < tol) break
    H <- crossprod(G * sqrt(p)) - tcrossprod(g); st <- -solve(H + diag(1e-12 * max(diag(H)), ncol(H)), g); a <- 1
    repeat { fn <- obj(l + a * st); if (is.finite(fn) && fn <= f + 1e-4 * a * sum(g * st)) break; a <- a / 2; if (a < 1e-10) break }
    if (a < 1e-10) { l <- l + st * 1e-10; break }
    l <- l + a * st; f <- obj(l) }
  v <- drop(G %*% l); p <- exp(v - max(v)); p <- p / sum(p); gap <- max(abs(crossprod(G, p)))
  if (gap > 1e-6) stop(sprintf("entropy balancing did not converge: largest gap %.2g (standard deviations of the AI users)", gap))
  w <- rep(1, length(d)); w[d == 0] <- p * if (scale == "treated") sum(d == 1) else sum(d == 0)
  attr(w, "gap") <- gap; attr(w, "constraints") <- ncol(G); w
}

read_switches <- function(path) { s <- read.delim(path, quote = ""); setNames(as.character(s$value), s$switch) }
