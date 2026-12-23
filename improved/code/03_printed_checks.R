# Checks of the article's printed numbers against each other. No data are needed. They say nothing about the cause of a difference.
# Two-stage R-squared values are not used: they can be computed in more than one way, and the article does not say which.
# Rounding is handled by intervals: a printed 0.139 stands for any value from 0.1385 to 0.1395.
# usage: Rscript code/03_printed_checks.R      (from the folder of the repository)
rd <- function(t) read.delim(file.path("printed", paste0(t, ".tsv")), colClasses = "character", na.strings = "NA")
num <- function(x) as.numeric(gsub("\\*", "", x)); stars <- function(x) nchar(gsub("[^*]", "", x))
half <- function(x) { s <- gsub("\\*|-", "", x); d <- ifelse(grepl("\\.", s), nchar(sub(".*\\.", "", s)), 0); 0.5 * 10^-d }
iv <- function(x) { v <- num(x); h <- half(x); c(v - h, v + h) }
sub_iv <- function(a, b) c(a[1] - b[2], a[2] - b[1])
div_iv <- function(a, b) { q <- outer(a, b, "/"); range(q) }              # b must not contain 0
overlap <- function(a, b) max(a[1], b[1]) <= min(a[2], b[2])
g <- function(tab, row, col, stat = "b") tab[tab$row == row & tab$stat == stat, col]
f <- function(i, d = 4) sprintf(paste0("[%.", d, "f, %.", d, "f]"), i[1], i[2])
res <- list(); add <- function(id, what, value, target, verdict) res[[length(res) + 1]] <<- data.frame(id, what, value, target, verdict)
ok <- function(x) if (isTRUE(x)) "agrees" else "the printed numbers do not agree"
t1 <- rd("table1"); t2 <- rd("table2"); t3 <- rd("table3"); t4 <- rd("table4"); t9 <- rd("table9"); t10 <- rd("table10")
N <- 5851; N1 <- 409; N0 <- 5442

# A. counts -------------------------------------------------------------------------------------------------
n9 <- sapply(t9, num)
add("A1", "Table 9, sum of non-users over 17 groups", sum(n9[, "nonusers"]), N0, ok(sum(n9[, "nonusers"]) == N0))
add("A2", "Table 9, sum of AI users over 17 groups", sum(n9[, "users"]), N1, ok(sum(n9[, "users"]) == N1))
add("A3", "Table 9, sum of all firms over 17 groups", sum(n9[, "all"]), N, ok(sum(n9[, "all"]) == N))
bad <- which(n9[, "nonusers"] + n9[, "users"] != n9[, "all"])
add("A4", "Table 9, rows where non-users + users = all", sprintf("%d of 17; group %s: %s", 17 - length(bad), paste(bad, collapse = ","),
    paste(n9[bad, "nonusers"], "+", n9[bad, "users"], "against", n9[bad, "all"], collapse = "; ")), "17", ok(!length(bad)))
for (k in c("nonusers", "users", "all")) { q <- round(100 * n9[, k] / c(nonusers = N0, users = N1, all = N)[k], 2)
  b <- which(abs(q - n9[, paste0(k, "_pct")]) > 0.0101)
  add(paste0("A5", substr(k, 1, 1)), paste("Table 9, percentages recomputed (0.01 allowed for rounding),", k), sprintf("%d of 17%s", 17 - length(b),
      if (length(b)) paste0("; group ", paste(b, collapse = ","), ": ", paste(q[b], "against", n9[b, paste0(k, "_pct")], collapse = "; ")) else ""), "17", ok(!length(b))) }

# B. degrees of freedom printed under the tables -------------------------------------------------------------
dfc <- function(id, tab, n, k, printed) add(id, paste0(tab, ": N - k, k = ", k), n - k, printed, ok(n - k == printed))
base <- 1 + 3 + 3                                   # intercept, three inputs, three instruments
dfc("B1", "Table 5 (no controls)", 5569, base, 5562)
dfc("B2", "Table 10, column 3 (no controls)", N, base, 5844)
dfc("B3", "Table 10, column 5 (+3 controls, 16 industry dummies)", N, base + 3 + 16, 5825)
dfc("B4", "Table 7 (value added: two inputs, +3 controls, 16 dummies)", 5693, base - 1 + 3 + 16, 5668)
dfc("B5", "Table 4 (+3 controls, 16 dummies, software, D(MISSING))", N, base + 3 + 16 + 2, 5823)
dfc("B6", "Table 2 (same regressors as Table 4)", N, base + 3 + 16 + 2, 5816)
add("B7", "instruments named, against the first number of F(,) under Table 2, Table 10 (unweighted), then Tables 4, 5, 7 and Table 10 (weighted)", 3, "5, 5, then 3, 3, 3, 3", "the printed numbers do not agree")

# C. Table 1 against itself ----------------------------------------------------------------------------------
for (v in c("RDCON", "TECHIMP", "RESIST")) for (u in 0:1) { p <- iv(t1[t1$variable == v, paste0("mean", u)]); n <- c(N0, N1)[u + 1]
  s <- range(sqrt(p * (1 - p) * n / (n - 1))); add(paste0("C1", v, u), paste("Table 1, sd of the dummy from its mean,", v, c("non-users", "users")[u + 1]),
  f(s), t1[t1$variable == v, paste0("sd", u)], ok(overlap(s, iv(t1[t1$variable == v, paste0("sd", u)])) || overlap(s + c(-.0005, .0005), iv(t1[t1$variable == v, paste0("sd", u)])))) }
ms <- (N0 * 33.549 + N1 * 114.47) / N
add("C2", "mean sales of all firms, million EUR, from Table 1", round(ms, 1), "about 40", ok(abs(ms - 40) < 1))
add("C3", "29 to 33 percent of mean sales, million EUR (columns 6 and 7 as shares)", paste(round(c(.299, .332) * ms, 1), collapse = " to "), "roughly 12", ok(.299 * ms < 12.5))
add("C4", "largest AI_IND (one two-digit industry) against AI users in the largest Table 9 group", 58, paste("at most", max(n9[, "users"])), ok(58 <= max(n9[, "users"])))
# D. coefficient over standard error against the stars ----------------------------------------------------------
crit <- qnorm(1 - c(.10, .05, .01) / 2)
for (nm in c("table2", "table3", "table4")) { tb <- get(sub("table", "t", nm)); cnt <- 0; badl <- character()
  for (r in unique(tb$row[tb$stat == "se"])) for (cc in grep("^c", names(tb), value = TRUE)) { b <- g(tb, r, cc); s <- g(tb, r, cc, "se")
    if (is.na(b)) next; cnt <- cnt + 1; z <- abs(iv(b)); if (num(b) == 0 || prod(sign(iv(b))) < 0) z[1] <- 0; z <- sort(z); zz <- c(z[1] / iv(s)[2], z[2] / iv(s)[1])
    k <- stars(b); lo <- c(0, crit)[k + 1]; hi <- c(crit, Inf)[k + 1]; if (zz[2] < lo || zz[1] > hi) badl <- c(badl, sprintf("%s %s: %s (%s)", r, cc, b, s)) }
  add(paste0("D", sub("table", "", nm)), paste(nm, "stars agree with coefficient / standard error"), sprintf("%d of %d%s", cnt - length(badl), cnt, if (length(badl)) paste0("; ", paste(badl, collapse = "; ")) else ""), cnt, ok(!length(badl))) }

# E. the OLS and 2SLS columns against each other -------------------------------------------------------------------
# With the same controls X, both estimators leave a residual orthogonal to X, so for any control k
#   b_ols(k) - b_2sls(k) = d(k) * (a_2sls - a_ols),   d(k) = coefficient of k in the regression of AI on X alone.
# d(k) depends on neither estimator. Table 2 gives it twice (columns 2 and 4, columns 3 and 5): the two must agree
# up to the change of software variable. test/test_chain.R proves the identity on made-up data.
implied_d <- function(tb, row, trt, a, b) div_iv(sub_iv(iv(g(tb, row, a)), iv(g(tb, row, b))), sub_iv(iv(g(tb, trt, b)), iv(g(tb, trt, a))))
for (k in c("lnEMP", "lnCAP", "lnMAT", "lnAGE", "RDCON", "TECHIMP")) { i <- implied_d(t2, k, "AI", "c2", "c4"); j <- implied_d(t2, k, "AI", "c3", "c5")
  add(paste0("E1", k), paste("implied coefficient of", k, "in AI on controls: columns 2 and 4, then 3 and 5"), f(i), f(j), ok(overlap(i, j))) }

# F. same regression printed twice; labels of the software rows; a repeated row -----------------------------------------------
r1 <- c("AI", "lnEMP", "lnCAP", "lnMAT"); same <- all(sapply(r1, function(r) g(t2, r, "c1") == g(t10, r, "c1") && g(t2, r, "c1", "se") == g(t10, r, "c1", "se"))) && g(t2, "R2", "c1") == g(t10, "R2", "c1")
add("F1", "Table 2 column 1 equals Table 10 column 1 (four coefficients, errors, R2)", if (same) "same" else "differs", "same", ok(same))
row_of <- function(tb, col) if (is.na(g(tb, "lnAVGSOFT", col))) "lnPASTSOFT" else "lnAVGSOFT"
for (p in list(c("c2", "c1"), c("c3", "c2"))) { x <- c("lnEMP", "lnCAP", "lnMAT", "lnAGE", "D_MISSING"); near <- all(abs(num(sapply(x, function(r) g(t2, r, p[1]))) - num(sapply(x, function(r) g(t4, r, p[2])))) < .0015)
  add(paste0("F2", p[1]), sprintf("software row of Table 2 column %s and of Table 4 column %s, whose other controls agree to 0.001 (%s); D(MISSING) %s and %s", substr(p[1], 2, 2), substr(p[2], 2, 2), near, g(t2, "D_MISSING", p[1]), g(t4, "D_MISSING", p[2])),
      row_of(t2, p[1]), row_of(t4, p[2]), ok(row_of(t2, p[1]) == row_of(t4, p[2]))) }
rep10 <- sapply(c("c2", "c4", "c5"), function(k) g(t10, "TECHIMP", k, "se") == g(t10, "AI", k))
add("F3", "Table 10, the row under TECHIMP, where standard errors stand, against the AI coefficients of the same columns", paste(sapply(c("c2", "c4", "c5"), function(k) g(t10, "TECHIMP", k, "se")), collapse = " "),
    "standard errors", if (all(rep10)) "the same numbers, stars included" else "agrees")
out <- do.call(rbind, res); write.table(out, "out/printed_checks.tsv", sep = "\t", quote = FALSE, row.names = FALSE)
options(width = 400); print(table(out$verdict)); print(out[, c("id", "value", "target", "verdict")], right = FALSE, row.names = FALSE, width = 400)
