# For a holder of the survey data: sets the computed tables beside the printed ones, cell by cell.
# Rule: a coefficient or standard error agrees when it rounds to the printed number, with the same sign.
# Three printed cells of Table 10 cannot agree: the row under TECHIMP, where standard errors stand, prints the AI coefficients.
# usage: Rscript code/04_compare.R <folder with table2.tsv, table3.tsv, table10.tsv> [folder with the printed tables]
a <- commandArgs(TRUE); if (length(a) < 1) stop("usage: Rscript code/04_compare.R <folder> [printed]"); pr <- if (length(a) > 1) a[2] else "printed"
num <- function(x) as.numeric(gsub("\\*", "", x)); dec <- function(x) { s <- gsub("[*-]", "", x); ifelse(grepl("\\.", s), nchar(sub(".*\\.", "", s)), 0) }
for (t in c("table2", "table3", "table10")) { m <- read.delim(file.path(a[1], paste0(t, ".tsv")), colClasses = "character"); p <- read.delim(file.path(pr, paste0(t, ".tsv")), colClasses = "character")
  # Table 2 prints the lnAVGSOFT column first and Table 3 the lnPASTSOFT column first, so each column's one software row is compared whatever its label.
  soft <- c("lnPASTSOFT", "lnAVGSOFT"); one_row <- function(x) { for (s in c("b", "se")) { r <- lapply(soft, function(v) unlist(x[x$row == v & x$stat == s, grep("^c", names(x))])); if (length(r[[1]]) && length(r[[2]])) { z <- x[x$row == soft[1] & x$stat == s, ]; z$row <- "software"
    z[grep("^c", names(x))] <- as.list(ifelse(is.na(r[[1]]), r[[2]], r[[1]])); x <- rbind(x[!(x$row %in% soft & x$stat == s), ], z) } }; x }
  m <- one_row(m); p <- one_row(p); n <- 0; hit <- 0; ai <- character(); for (i in seq_len(nrow(p))) { j <- which(m$row == p$row[i] & m$stat == p$stat[i]); for (k in grep("^c", names(p), value = TRUE)) { if (is.na(p[i, k])) next; n <- n + 1
    v <- if (length(j)) num(m[j, k]) else NA; same <- !is.na(v) && abs(round(v, dec(p[i, k])) - num(p[i, k])) < 1e-9; hit <- hit + same
    if (t == "table2" && p$row[i] == "AI" && p$stat[i] == "b") ai <- c(ai, sprintf("  %s: %s against %s printed, %s", k, m[j, k], p[i, k], if (same) "agrees" else "does not agree")) } }
  cat(sprintf("%s: %d of %d printed cells agree\n", t, hit, n)); if (length(ai)) cat(ai, sep = "\n"); if (length(ai)) cat("\n") }
