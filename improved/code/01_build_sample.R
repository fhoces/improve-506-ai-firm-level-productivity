# From the raw survey files to the variables of Table 1.
# usage: Rscript code/01_build_sample.R <firms.csv> <panel.csv> <output folder> [config folder]
if (!exists("full_rank")) source("code/functions.R")

build_sample <- function(firms, panel, sw, vars, groups) {
  col <- function(role) vars$column[vars$role == role]
  F <- function(role) { x <- firms[[col(role)]]; if (is.null(x)) stop("column not found for ", role, ": ", col(role)); x }
  P <- function(role) { x <- panel[[col(role)]]; if (is.null(x)) stop("column not found for ", role, ": ", col(role)); x }
  pos_log <- function(x) ifelse(!is.na(x) & x > 0, log(pmax(x, .Machine$double.xmin)), NA)
  log_rows <- list(); note <- function(step, n) log_rows[[length(log_rows) + 1]] <<- data.frame(step = step, firms = n)
  note("firms in the survey file", nrow(firms))

  # AI use (Figure 1, Table 1). Rows of the question: 1 to 4 are the named methods, 5 is "Others".
  cells <- function(m) sapply(m, function(i) rowSums(sapply(1:5, function(a) { x <- firms[[gsub("\\{m\\}", i, gsub("\\{a\\}", a, col("ai_cell")))]]
    if (is.null(x)) stop("AI cell not found: ", i, " ", a); as.integer(!is.na(x) & x == 1) })))
  named <- rowSums(cells(1:4)); other <- rowSums(cells(5)); yes <- F("ai_filter")
  pick <- function(s) switch(s, zero = 0, user = 1, drop = NA_real_, stop("unknown option ", s))
  AI <- ifelse(named > 0, 1, ifelse(other > 0, pick(sw[["ai_only_others"]]), ifelse(is.na(yes), NA, ifelse(yes == 1, pick(sw[["ai_yes_no_cell"]]), 0))))

  # industries (Table 9)
  map <- do.call(rbind, lapply(seq_len(nrow(groups)), function(i) data.frame(div = as.integer(strsplit(groups$divisions[i], ",")[[1]]), group = groups$group[i])))
  map <- rbind(map, data.frame(div = 18L, group = as.integer(sw[["division_18"]])))
  nace <- as.integer(F("nace2")); ind <- map$group[match(nace, map$div)]
  note("in a division that Table 9 does not name (dropped)", sum(is.na(ind) & !is.na(nace)))

  d <- data.frame(id = F("id"), nace2 = nace, industry = ind, AI = AI, AIint = named / 20,
    SALES = F("sales") / 1000, EMP = F("emp"), MAT = F("mat") / 1000, CAP = F("cap") / 1000,
    RDCON = as.numeric(F("rd")), TECHIMP = as.numeric(F("tech_improved") == 1 | F("tech_new") == 1), lnAGE = pos_log(2018 - F("founded")),
    RESIST = as.numeric(F("resist_notstarted") == 1 | F("resist_stopped") == 1 | F("resist_delayed") == 1))
  for (v in c("SALES", "EMP", "MAT", "CAP")) d[[paste0("ln", v)]] <- pos_log(d[[v]])

  # past innovation spending per employee, million euros (Table 1, Section 4.4)
  p <- data.frame(id = P("p_id"), year = P("p_year"), inno = P("p_inno") / 1000, emp = P("p_emp"), soft = P("p_soft") / 1000)
  if (anyDuplicated(p[c("id", "year")])) stop("the panel file has two rows for one firm and year")
  p <- p[p$year %in% 2011:2017, ]; p$emp[!is.na(p$emp) & p$emp <= 0] <- NA
  by_firm <- function(x, id) { k <- !is.na(x); m <- tapply(x[k], id[k], mean); as.numeric(m[match(as.character(d$id), names(m))]) }
  d$PASTINNO <- if (sw[["pastinno_ratio"]] == "yearly") by_firm(p$inno / p$emp, p$id) else by_firm(p$inno, p$id) / d$EMP
  if (sw[["pastinno_missing"]] == "zero") d$PASTINNO[is.na(d$PASTINNO)] <- 0

  # past software spending, million euros (Table 1, Section 5.1): log; missing set to 0, with a dummy
  p$soft17 <- if (sw[["soft_unit"]] == "per_employee") p$soft / p$emp else p$soft             # Section 4.3 says per employee of the 2017 variable only
  soft <- list(PASTSOFT = { q <- p[p$year == 2017, ]; q$soft17[match(d$id, q$id)] }, AVGSOFT = by_firm(p$soft, p$id))
  drop_zero <- rep(FALSE, nrow(d))
  for (v in names(soft)) { x <- soft[[v]]; if (sw[["soft_zero"]] == "drop") drop_zero <- drop_zero | (!is.na(x) & x <= 0)
    l <- pos_log(x); d[[paste0("D_", v)]] <- as.numeric(is.na(l)); d[[paste0("ln", v)]] <- ifelse(is.na(l), 0, l) }

  # firms that began to use AI from 2011 to the last year, by two-digit industry (Table 1, Section 4.4)
  need <- c("lnSALES", "AI", "lnEMP", "lnCAP", "lnMAT", "lnAGE", "RDCON", "TECHIMP", "RESIST", "PASTINNO", "industry")
  keep <- complete.cases(d[need]) & !drop_zero
  yr <- F("ai_year"); starts <- !is.na(AI) & AI == 1 & !is.na(yr) & yr >= 2011 & yr <= as.integer(sw[["ai_ind_last_year"]])
  if (sw[["ai_ind_firms"]] == "sample") starts <- starts & keep
  cnt <- tapply(starts, nace, sum); d$AI_IND <- as.numeric(cnt[match(as.character(nace), names(cnt))])
  if (sw[["ai_ind_own"]] == "left_out") d$AI_IND <- d$AI_IND - starts
  for (v in need) note(paste("missing or not usable:", v), sum(is.na(d[[v]])))
  d <- d[keep & !is.na(d$AI_IND), ]; note("with every variable", nrow(d))
  d <- drop_outliers(d, sw[["outlier_rule"]]); note(paste("after the outlier rule:", sw[["outlier_rule"]]), nrow(d))
  list(data = d, log = do.call(rbind, log_rows))
}

# The article names "erroneous responses, and outliers" and gives no rule. A holder of the data puts the rule here.
drop_outliers <- function(d, rule) {
  if (rule == "none") return(d)
  if (rule != "table1_range") stop("unknown outlier rule ", rule)
  r <- read.delim("printed/table1.tsv"); r <- r[r$variable %in% c("SALES", "EMP", "MAT", "CAP", "lnAGE", "PASTINNO"), ]; k <- rep(TRUE, nrow(d))
  for (i in seq_len(nrow(r))) { x <- d[[r$variable[i]]]; lo <- ifelse(d$AI == 1, r$min1[i], r$min0[i]); hi <- ifelse(d$AI == 1, r$max1[i], r$max0[i])
    k <- k & x >= lo * (1 - .005) - .0005 & x <= hi * (1 + 1e-4) + .0005 }
  d[k, ]
}

table1 <- function(d) { v <- c("AIint", "SALES", "EMP", "MAT", "CAP", "RDCON", "TECHIMP", "lnAGE", "AI_IND", "PASTINNO", "RESIST", "lnPASTSOFT", "lnAVGSOFT")
  s <- function(x) c(mean = mean(x), sd = sd(x), min = min(x), max = max(x))
  data.frame(variable = v, t(sapply(v, function(k) c(s(d[[k]][d$AI == 0]), s(d[[k]][d$AI == 1]))))) }

if (sys.nframe() == 0) {
  a <- commandArgs(TRUE); if (length(a) < 3) stop("usage: Rscript code/01_build_sample.R <firms.csv> <panel.csv> <output folder> [config folder]")
  cf <- if (length(a) > 3) a[4] else "config"; dir.create(a[3], showWarnings = FALSE, recursive = TRUE)
  r <- build_sample(read.csv(a[1]), read.csv(a[2]), read_switches(file.path(cf, "switches.tsv")),
                    read.delim(file.path(cf, "variables.tsv"), quote = ""), read.delim(file.path(cf, "industry_groups.tsv"), quote = ""))
  wt <- function(x, f) write.table(x, file.path(a[3], f), sep = "\t", quote = FALSE, row.names = FALSE)
  wt(r$data, "sample.tsv"); wt(r$log, "sample_log.tsv"); t1 <- table1(r$data)
  names(t1)[-1] <- paste0(rep(c("mean", "sd", "min", "max"), 2), rep(0:1, each = 4)); wt(t1, "table1.tsv")
  wt(as.data.frame.matrix(cbind(group = 1:17, table(factor(r$data$industry, 1:17), factor(r$data$AI, 0:1)))), "table9.tsv")
  print(r$log, row.names = FALSE)
}
