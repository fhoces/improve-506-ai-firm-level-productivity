# Tests of the code on made-up files with known answers.   usage: Rscript test/test_chain.R   (one to three minutes)
source("code/functions.R"); source("code/01_build_sample.R"); source("code/02_table2.R"); source("test/make_fixture.R")
sw <- read_switches("config/switches.tsv"); vars <- read.delim("config/variables.tsv", quote = ""); groups <- read.delim("config/industry_groups.tsv", quote = "")
build <- function(x, s = sw) build_sample(x$firms, x$panel, s, vars, groups)
R <- list(); check <- function(name, value, ok) { R[[length(R) + 1]] <<- data.frame(test = name, value = value, result = if (isTRUE(ok)) "passed" else "FAILED"); cat(if (isTRUE(ok)) "passed " else "FAILED ", name, " | ", value, "\n", sep = "") }
mx <- function(a, b) max(abs(a - b)); sci <- function(x) formatC(x, format = "e", digits = 1)

# 1. variables -----------------------------------------------------------------------------------------------------------
x <- make_fixture(40000, 1); b <- build(x); d <- b$data; L <- x$latent[match(d$id, x$latent$id), ]; own <- d$id <= 40000
v <- c("AI", "lnEMP", "lnCAP", "lnMAT", "lnAGE", "RDCON", "TECHIMP", "PASTINNO", "RESIST", "industry")
check("built variables equal the values used to make the files (10 variables)", paste("largest difference", sci(max(sapply(v, function(k) mx(d[own, k], L[own, k]))))), max(sapply(v, function(k) mx(d[own, k], L[own, k]))) < 1e-9)
check("software variable and missing dummy equal the values used", sci(max(mx(d$lnAVGSOFT[own], L$soft[own]), mx(d$D_AVGSOFT[own], L$D_MISSING[own]))), max(mx(d$lnAVGSOFT[own], L$soft[own]), mx(d$D_AVGSOFT[own], L$D_MISSING[own])) < 1e-9)
left <- d$id[!own] - 40000; check("of the seven problem firms only the one that ticked 'Others' alone stays, as a non-user", paste("kept:", paste(left, collapse = ",")), identical(as.numeric(left), 5) && d$AI[d$id == 40005] == 0)
check("no other firm is lost", nrow(d), nrow(d) == 40001)
hand <- sapply(c(62, 26, 46), function(k) sum(x$firms$nace2 == k & x$firms$ai_use %in% 1 & x$firms$ai_first_year %in% 2011:2017)); got <- sapply(c(62, 26, 46), function(k) unique(d$AI_IND[d$nace2 == k]))
check("AI_IND counted by hand in three industries", paste(got, collapse = ", "), identical(as.numeric(hand), as.numeric(got)))
s1 <- sw; s1["ai_only_others"] <- "user"; s1["ai_yes_no_cell"] <- "zero"; s1["pastinno_missing"] <- "zero"; d1 <- build(x, s1)$data
own_start <- x$firms$ai_first_year[match(d$id, x$firms$id)] %in% 2011:2017 & d$AI == 1; so <- sw; so["ai_ind_own"] <- "left_out"
check("the switch that leaves the firm out of its industry count", sci(mx(build(x, so)$data$AI_IND, d$AI_IND - own_start)), mx(build(x, so)$data$AI_IND, d$AI_IND - own_start) == 0)
sp <- sw; sp["soft_unit"] <- "per_employee"; de0 <- build(x, sp)$data; e17 <- with(x$panel[x$panel$year == 2017, ], employees[match(d$id, id)]); k <- d$D_PASTSOFT == 0
check("software per employee changes the 2017 variable only, by the log of the employees of 2017", sci(max(mx(de0$lnAVGSOFT, d$lnAVGSOFT), mx(de0$lnPASTSOFT[k], (d$lnPASTSOFT - log(e17))[k]))), max(mx(de0$lnAVGSOFT, d$lnAVGSOFT), mx(de0$lnPASTSOFT[k], (d$lnPASTSOFT - log(e17))[k])) < 1e-9)
check("switches move the problem firms as named", paste(d1$id[d1$id > 40000] - 40000, collapse = ","), identical(as.numeric(d1$id[d1$id > 40000] - 40000), c(5, 6, 7)) && d1$AI[d1$id == 40005] == 1 && d1$PASTINNO[d1$id == 40007] == 0)

sf <- read.delim("config/switches.tsv", quote = ""); xs <- make_fixture(6000, 11); runs <- 0; bad <- character()
for (i in seq_len(nrow(sf))) for (o in strsplit(sf$options[i], " | ", fixed = TRUE)[[1]]) { s2 <- sw; s2[sf$switch[i]] <- o; z <- try({ t <- table2(build(xs, s2)$data, s2); stopifnot(all(sapply(t, function(k) is.finite(k$fit$b[["AI"]]) && k$fit$se[["AI"]] > 0))) }, silent = TRUE)
  runs <- runs + 1; if (inherits(z, "try-error")) bad <- c(bad, paste(sf$switch[i], o)) }
check("all seven columns run under every option of every switch", paste0(runs, " options", if (length(bad)) paste(", failed:", paste(bad, collapse = "; "))), !length(bad))

# 2. known coefficients recovered ----------------------------------------------------------------------------------------------
rec <- function(col, soft) { t <- TRUTH; names(t)[names(t) == "soft"] <- paste0("ln", soft); f <- col$fit; z <- (f$b[names(t)] - t) / f$se[names(t)]; list(z = z, worst = max(abs(z))) }
# The industry count is taken without the firm itself here: with the firm in it, the instrument moves with the firm's own
# error term, and the set value is not what 2SLS aims at. This is a property of the made-up files, not a statement on the survey.
so <- sw; so["ai_ind_own"] <- "left_out"
c4 <- one_column(d, "iv", TRUE, "AVGSOFT", sw); r4 <- rec(one_column(build(x, so)$data, "iv", TRUE, "AVGSOFT", so), "AVGSOFT"); check("2SLS (column 4): all nine set coefficients within 3.5 standard errors", sprintf("largest distance %.2f standard errors", r4$worst), r4$worst < 3.5)
c2 <- one_column(d, "ols", TRUE, "AVGSOFT", sw); z2 <- rec(c2, "AVGSOFT")$z[["AI"]]; check("OLS misses the AI coefficient when AI use is not random, as it should", sprintf("%.0f standard errors away", z2), abs(z2) > 10)
xp <- make_fixture(40000, 2, soft_true = "PASTSOFT"); dp <- build(xp, so)$data; r5 <- rec(one_column(dp, "iv", TRUE, "PASTSOFT", sw), "PASTSOFT"); check("2SLS with the 2017 software variable (column 5)", sprintf("largest distance %.2f standard errors", r5$worst), r5$worst < 3.5)
xe <- make_fixture(40000, 3, endogenous = FALSE); de <- build(xe)$data; re <- rec(one_column(de, "ols", TRUE, "AVGSOFT", sw), "AVGSOFT"); check("OLS (column 2) when AI use is random given the controls", sprintf("largest distance %.2f standard errors", re$worst), re$worst < 3.5)
c6 <- one_column(de, "iv_eb", TRUE, "AVGSOFT", sw); r6 <- rec(c6, "AVGSOFT"); check("2SLS with balancing (column 6), AI use random given the controls", sprintf("largest distance %.2f standard errors", r6$worst), r6$worst < 3.5)

ds <- build(x, so)$data; sc <- so; sc["balance_scale"] <- "controls"; e1 <- one_column(ds, "iv_eb", TRUE, "AVGSOFT", so)$fit; e2 <- one_column(ds, "iv_eb", TRUE, "AVGSOFT", sc)$fit
check("the setting for the scale of the balancing weights reaches the estimate", "the two scales give two estimates", abs(e1$b[["AI"]] - e2$b[["AI"]]) > .05)

ly <- layout(list(c1 = list(fit = list(b = c(AI = 0.00052), se = c(AI = 0.00047), r2 = .5, n = 10), F = NA, J = c(p = NA)))  , "AI"); v <- as.numeric(gsub("\\*", "", ly$c1[1:2]))
check("the tables keep enough decimals for the numbers Table 3 prints with four", paste(round(v, 4), collapse = " and "), identical(round(v, 4), c(0.0005, 0.0005)))

# 3. against other programs ----------------------------------------------------------------------------------------------------------
if (requireNamespace("fixest", quietly = TRUE)) { suppressMessages(library(fixest)); setFixest_nthreads(1)
  cmp <- function(dd, col, soft, w) { dd$S <- dd[[paste0("ln", soft)]]; dd$DM <- dd[[paste0("D_", soft)]]; dd$w <- w
    m <- feols(lnSALES ~ lnEMP + lnCAP + lnMAT + lnAGE + RDCON + TECHIMP + S + DM + i(industry) | AI ~ AI_IND + PASTINNO + RESIST, dd, weights = ~w, vcov = "hetero", notes = FALSE)
    k <- c("lnEMP", "lnCAP", "lnMAT", "lnAGE", "RDCON", "TECHIMP"); nm <- c("fit_AI", k); mine <- c("AI", k)
    c(mx(coef(m)[nm], col$fit$b[mine]), mx(se(m)[nm], col$fit$se[mine])) }
  a <- cmp(d, c4, "AVGSOFT", rep(1, nrow(d))); check("fixest: 2SLS coefficients and robust errors", paste(sci(a), collapse = " and "), max(a) < 1e-6)
  a <- cmp(de, c6, "AVGSOFT", c6$w); check("fixest: weighted 2SLS coefficients and robust errors", paste(sci(a), collapse = " and "), max(a) < 1e-6) } else check("fixest not installed", "skipped", FALSE)
if (requireNamespace("sandwich", quietly = TRUE)) { m <- lm(lnSALES ~ AI + lnEMP + lnCAP + lnMAT + lnAGE + RDCON + TECHIMP + lnAVGSOFT + D_AVGSOFT + factor(industry), d); se <- sqrt(diag(sandwich::vcovHC(m, "HC1"))); k <- c("AI", "lnEMP", "lnCAP", "lnMAT", "lnAGE", "RDCON", "TECHIMP")
  e <- c(mx(coef(m)[k], c2$fit$b[k]), mx(se[k], c2$fit$se[k]), abs(summary(m)$r.squared - c2$fit$r2)); check("lm and sandwich: OLS coefficients, robust errors, R-squared", paste(sci(e), collapse = ", "), max(e) < 1e-8)
  m1 <- lm(AI ~ AI_IND + PASTINNO + RESIST + lnEMP + lnCAP + lnMAT + lnAGE + RDCON + TECHIMP + lnAVGSOFT + D_AVGSOFT + factor(industry), d)
  if (requireNamespace("lmtest", quietly = TRUE)) { m0 <- update(m1, . ~ . - AI_IND - PASTINNO - RESIST); W <- lmtest::waldtest(m0, m1, vcov = sandwich::vcovHC(m1, "HC1")); check("lmtest: first-stage F and its degrees of freedom", sprintf("%.4f and %.4f, %d and %d", W$F[2], c4$F, abs(W$Df[2]), W$Res.Df[2]), abs(W$F[2] - c4$F) < 1e-5 && abs(W$Df[2]) == 3 && W$Res.Df[2] == nrow(d) - 28) } }

# 4. balancing ------------------------------------------------------------------------------------------------------------------------------
w <- c6$w; t <- de$AI == 1; m3 <- function(z, w) { w <- w / sum(w); m <- sum(w * z); s <- sqrt(sum(w * (z - m)^2)); c(m, s, sum(w * (z - m)^3) / s^3) }
bv <- c("lnEMP", "lnCAP", "lnMAT", "lnAGE", "lnAVGSOFT", "RDCON", "TECHIMP", "D_AVGSOFT"); gap <- max(sapply(bv, function(k) mx(m3(de[[k]][t], w[t]), m3(de[[k]][!t], w[!t]))))
check("mean, standard deviation and skewness of eight controls equal in both groups after balancing", paste("largest gap", sci(gap)), gap < 1e-6)
ig <- max(sapply(1:17, function(j) abs(mean(de$industry[t] == j) - weighted.mean(de$industry[!t] == j, w[!t])))); check("industry shares equal after balancing", sci(ig), ig < 1e-8)
set.seed(9); X0 <- cbind(rnorm(800), rexp(800)); d0 <- rbinom(800, 1, plogis(-1 + .5 * X0[, 1])); w1 <- entropy_balance(X0, d0, 1); G <- sweep(X0[d0 == 0, ], 2, colMeans(X0[d0 == 1, ])); o <- optim(c(0, 0), function(l) log(sum(exp(G %*% l))), method = "BFGS", control = list(reltol = 1e-14)); w2 <- exp(drop(G %*% o$par)); w2 <- w2 / sum(w2) * sum(d0)
check("balancing weights against a general optimizer", sci(mx(w1[d0 == 0], w2)), mx(w1[d0 == 0], w2) < 1e-4); check("balancing weights add to the number of AI users", sprintf("%.6f and %d", sum(w[!t]), sum(t)), abs(sum(w[!t]) - sum(t)) < 1e-6)
wl <- tsls(de$AI, cbind(1, as.matrix(de[bv])), w = w); check("after balancing, the controls do not predict AI use", sci(max(abs(wl$b[-1]))), max(abs(wl$b[-1])) < 1e-6)

# 5. the relation used on the printed table (code/03_printed_checks.R, E) -------------------------------------------------------------
C <- setdiff(names(c2$fit$b), "AI"); aux <- tsls(d$AI, cbind(`(Intercept)` = 1, model.matrix(~ lnEMP + lnCAP + lnMAT + lnAGE + RDCON + TECHIMP + lnAVGSOFT + D_AVGSOFT + factor(industry), d)[, -1])); da <- c4$fit$b[["AI"]] - c2$fit$b[["AI"]]
k <- c("lnEMP", "lnCAP", "lnMAT", "lnAGE", "RDCON", "TECHIMP"); id1 <- mx((c2$fit$b[k] - c4$fit$b[k]) / da, aux$b[k]); check("relation between the OLS and 2SLS coefficients of the controls", sci(id1), id1 < 1e-8)

# 6. repeated draws -------------------------------------------------------------------------------------------------------------------------------
one <- function(i, bad = 0, s = so) { z <- build(make_fixture(4000, 1000 + i, bad_iv = bad, problems = FALSE), s)$data; c <- one_column(z, "iv", TRUE, "AVGSOFT", s); c(cover = abs(c$fit$b[["AI"]] - TRUTH[["AI"]]) < 1.96 * c$fit$se[["AI"]], rej = c$J[["p"]] < .05) }
A <- rowMeans(sapply(1:200, one)); check("95 percent interval of the AI coefficient covers the set value (firm left out of its industry count)", sprintf("%.1f percent of 200 draws", 100 * A[1]), abs(A[1] - .95) < .05)
check("Hansen's J rejects valid instruments about 5 percent of the time", sprintf("%.1f percent of 200 draws", 100 * A[2]), abs(A[2] - .05) < .05)
B <- mean(sapply(1:40, one, bad = .3)["rej", ]); check("Hansen's J rejects an invalid instrument", sprintf("%.0f percent of 40 draws", 100 * B), B > .9)

out <- do.call(rbind, R); dir.create("out", showWarnings = FALSE); write.table(out, "out/fixture_tests.tsv", sep = "\t", quote = FALSE, row.names = FALSE); cat(sum(out$result == "passed"), "of", nrow(out), "tests passed\n"); if (any(out$result != "passed")) quit(status = 1)
