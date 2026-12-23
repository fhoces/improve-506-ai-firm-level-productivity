# Table 2 (seven columns), Table 3 (its first stages) and Table 10 (the same without software spending).
# usage: Rscript code/02_table2.R <folder with sample.tsv> [config folder]
if (!exists("tsls")) source("code/functions.R")
IV <- c("AI_IND", "PASTINNO", "RESIST")

# One column. controls: FALSE gives column 1 (inputs only). soft: "" none, "PASTSOFT" or "AVGSOFT". est: ols, iv, iv_eb
one_column <- function(d, est, controls = TRUE, soft = "", sw, treat = "AI") {
  C <- as.matrix(d[c("lnEMP", "lnCAP", "lnMAT")])
  if (controls) { C <- cbind(C, as.matrix(d[c("lnAGE", "RDCON", "TECHIMP")]))
    if (soft != "") C <- cbind(C, as.matrix(setNames(d[c(paste0("ln", soft), paste0("D_", soft))], c(paste0("ln", soft), "D_MISSING"))))
    g <- sort(unique(d$industry)); I <- sapply(g[-1], function(j) as.numeric(d$industry == j)); colnames(I) <- paste0("industry_", g[-1]); C <- cbind(C, I) }
  if (soft != "" && var(C[, "D_MISSING"]) == 0) C <- C[, colnames(C) != "D_MISSING"]
  w <- if (est == "iv_eb") entropy_balance(C, d$AI, as.integer(sw[["balance_moments"]]), sw[["balance_scale"]]) else rep(1, nrow(d))
  X <- cbind(`(Intercept)` = 1, d[[treat]], C); colnames(X)[2] <- treat
  if (est == "ols") return(list(fit = tsls(d$lnSALES, X, robust = sw[["robust"]]), first = NULL, F = NA, J = c(J = NA, df = NA, p = NA), w = w))
  Z <- cbind(`(Intercept)` = 1, C, as.matrix(d[IV]))
  first <- tsls(d[[treat]], Z, Z, w, sw[["robust"]]); fit <- tsls(d$lnSALES, X, Z, w, sw[["robust"]])
  list(fit = fit, first = first, F = wald_F(first, IV), J = hansen_J(d$lnSALES, X, Z, w, fit$e), w = w)
}

table2 <- function(d, sw) { s <- if (sw[["software_labels"]] == "swapped") c("PASTSOFT", "AVGSOFT") else c("AVGSOFT", "PASTSOFT")
  list(c1 = one_column(d, "ols", FALSE, "", sw), c2 = one_column(d, "ols", TRUE, s[1], sw), c3 = one_column(d, "ols", TRUE, s[2], sw),
       c4 = one_column(d, "iv", TRUE, s[1], sw), c5 = one_column(d, "iv", TRUE, s[2], sw), c6 = one_column(d, "iv_eb", TRUE, s[1], sw), c7 = one_column(d, "iv_eb", TRUE, s[2], sw)) }
table10 <- function(d, sw) list(c1 = one_column(d, "ols", FALSE, "", sw), c2 = one_column(d, "ols", TRUE, "", sw), c3 = one_column(d, "iv", FALSE, "", sw),
       c4 = one_column(d, "iv", TRUE, "", sw), c5 = one_column(d, "iv_eb", TRUE, "", sw))

# Six decimals: Table 3 prints some numbers with four (0.0005), and code/04_compare.R rounds to the printed ones.
layout <- function(cols, rows, part = "fit") { L <- list(); st <- function(b, s) { p <- 2 * pnorm(-abs(b / s)); paste0(rep("*", (p < .1) + (p < .05) + (p < .01)), collapse = "") }
  dec <- function(x, k = 3) formatC(x, format = "f", digits = k)
  for (r in rows) { b <- sapply(cols, function(k) { f <- k[[part]]; if (is.null(f) || !(r %in% names(f$b))) NA else paste0(dec(f$b[[r]], 6), st(f$b[[r]], f$se[[r]])) })
    s <- sapply(cols, function(k) { f <- k[[part]]; if (is.null(f) || !(r %in% names(f$b))) NA else dec(f$se[[r]], 6) })
    if (all(is.na(b))) next; L[[length(L) + 1]] <- c(row = r, stat = "b", b); L[[length(L) + 1]] <- c(row = r, stat = "se", s) }
  if (part == "fit") L <- c(L, list(c(row = "R2", stat = "b", sapply(cols, function(k) dec(k$fit$r2))), c(row = "F_first", stat = "b", sapply(cols, function(k) if (is.na(k$F)) NA else dec(k$F))),
    c(row = "HansenJ_p", stat = "b", sapply(cols, function(k) if (is.na(k$J[["p"]])) NA else dec(k$J[["p"]])))), list(c(row = "N", stat = "b", sapply(cols, function(k) k$fit$n))))
  as.data.frame(do.call(rbind, L)) }

if (sys.nframe() == 0) {
  a <- commandArgs(TRUE); if (length(a) < 1) stop("usage: Rscript code/02_table2.R <folder with sample.tsv> [config folder]")
  sw <- read_switches(file.path(if (length(a) > 1) a[2] else "config", "switches.tsv")); d <- read.delim(file.path(a[1], "sample.tsv"))
  wt <- function(x, f) write.table(x, file.path(a[1], f), sep = "\t", quote = FALSE, row.names = FALSE)
  ctl <- c("lnEMP", "lnCAP", "lnMAT", "lnAGE", "RDCON", "TECHIMP", "lnPASTSOFT", "lnAVGSOFT", "D_MISSING"); t2 <- table2(d, sw)
  wt(layout(t2, c("AI", ctl)), "table2.tsv"); f <- t2[c("c4", "c5", "c6", "c7")]; names(f) <- paste0("c", 1:4)
  wt(layout(f, c(setdiff(ctl, "D_MISSING"), "PASTINNO", "AI_IND", "RESIST"), "first"), "table3.tsv"); wt(layout(table10(d, sw), c("AI", ctl)), "table10.tsv")
  cat("Tables 2, 3 and 10 written to", a[1], "\n")
}
