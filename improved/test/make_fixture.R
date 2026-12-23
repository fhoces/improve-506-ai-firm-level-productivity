# Made-up survey files with known coefficients. They test the code. Nothing computed from them says anything about firms.
# The coefficients are set by hand and are not the article's.
TRUTH <- c(AI = 0.40, lnEMP = 0.50, lnCAP = 0.10, lnMAT = 0.35, lnAGE = 0.05, RDCON = 0.10, TECHIMP = -0.08, soft = 0.04, D_MISSING = -0.20)

# endogenous: AI use shares an unobserved term with sales, so OLS is wrong and 2SLS is right.
# soft_true: which software variable enters sales. bad_iv: internal resistance enters sales too (an invalid instrument).
make_fixture <- function(n = 40000, seed = 1, endogenous = TRUE, soft_true = "AVGSOFT", bad_iv = 0, problems = TRUE) {
  set.seed(seed); g <- read.delim("config/industry_groups.tsv", quote = ""); map <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) data.frame(div = as.integer(strsplit(g$divisions[i], ",")[[1]]), group = i)))
  k <- sample(nrow(map), n, TRUE); div <- map$div[k]; grp <- map$group[k]; pull <- rnorm(nrow(map), 0, .45)[k]; ind_eff <- rnorm(17, 0, .3)[grp]
  le <- rnorm(n, 3, 1.1); emp <- pmax(1, round(exp(le))); rd <- rbinom(n, 1, plogis(-1.6 + .3 * (le - 3))); tn <- rbinom(n, 1, .3); ti <- rbinom(n, 1, .4)
  cap <- round(exp(6 + .9 * (le - 3) + rnorm(n)), 1) + 1; mat <- round(exp(7 + le - 3 + rnorm(n)), 1) + 1; founded <- 2018 - pmax(1, round(exp(rnorm(n, 3.2, .7))))
  rs <- matrix(rbinom(3 * n, 1, .06), n); resist <- as.numeric(rowSums(rs) > 0)
  int <- exp(rnorm(n, -6, .8)); panel <- expand.grid(id = seq_len(n), year = 2011:2017); seen <- runif(nrow(panel)) < .45 | panel$year == sample(2011:2017, n, TRUE)[panel$id]; panel <- panel[seen, ]
  m <- nrow(panel); panel$employees <- pmax(1, round(emp[panel$id] * exp(rnorm(m, 0, .1)))); panel$innovation_spending <- round(1000 * int[panel$id] * panel$employees * exp(rnorm(m, 0, .3)), 3)
  panel$software_spending <- ifelse(runif(m) < .35, NA, round(exp(3 + .8 * (le[panel$id] - 3) + rnorm(m, 0, .8)) + .05, 3))
  mn <- function(x) { ok <- !is.na(x); t <- tapply(x[ok], panel$id[ok], mean); as.numeric(t[match(as.character(seq_len(n)), names(t))]) }
  past <- mn(panel$innovation_spending / 1000 / panel$employees); s17 <- panel$software_spending[panel$year == 2017][match(seq_len(n), panel$id[panel$year == 2017])]
  soft <- log((if (soft_true == "AVGSOFT") mn(panel$software_spending) else s17) / 1000); D <- as.numeric(is.na(soft)); soft[is.na(soft)] <- 0
  v <- rnorm(n); ai <- as.numeric(-2.1 + .25 * (le - 3) + .5 * rd + .2 * (tn | ti) + 60 * pmin(past, .02) + .5 * resist + pull + v > 0)
  u <- (if (endogenous) .25 * v else 0) + rnorm(n, 0, .25) * (1 + .3 * rd)                 # unequal variance
  X <- cbind(AI = ai, lnEMP = log(emp), lnCAP = log(cap / 1000), lnMAT = log(mat / 1000), lnAGE = log(2018 - founded), RDCON = rd, TECHIMP = as.numeric(tn | ti), soft = soft, D_MISSING = D)
  sales <- 1000 * exp(1 + drop(X %*% TRUTH[colnames(X)]) + ind_eff + bad_iv * resist + u)
  firms <- data.frame(id = seq_len(n), nace2 = div, sales_2018 = sales, employees_2018 = emp, inputs_2018 = mat, fixed_assets_start_2018 = cap, year_founded = founded, rd_continuous = rd, tech_improved = ti, tech_new = tn,
    resist_notstarted = rs[, 1], resist_stopped = rs[, 2], resist_delayed = rs[, 3], ai_use = ai)
  cell <- matrix(rbinom(25 * n, 1, .1) * ai, n); f <- 1 + (seq_len(n) %% 20); cell[cbind(seq_len(n), f)] <- pmax(cell[cbind(seq_len(n), f)], ai)     # at least one of the 20 named cells
  for (a in 1:5) for (i in 1:5) firms[[sprintf("ai_m%d_a%d", i, a)]] <- cell[, (i - 1) * 5 + a]
  firms$ai_first_year <- ifelse(ai == 1, sample(2009:2018, n, TRUE), NA)
  latent <- data.frame(id = seq_len(n), X, PASTINNO = past, RESIST = resist, industry = grp)
  if (problems) {                                                                            # seven firms with one known problem each
    p <- firms[rep(which(ai == 0 & div == 46)[1], 7), ]; p$id <- n + 1:7; cells <- grep("^ai_m", names(p)); p$resist_delayed <- 0
    p$sales_2018[1] <- 0; p$fixed_assets_start_2018[2] <- NA; p$nace2[3] <- 94; p$ai_use[4] <- NA                       # zero sales; no capital; division not in Table 9; AI question blank
    p$ai_use[5] <- 1; p$ai_m5_a1[5] <- 1; p$ai_use[6] <- 1                                                                 # only "Others" ticked; yes with an empty table; firm 7 has no earlier survey
    add <- panel[panel$id == p$id[1] - 1, ][0, ]; q <- data.frame(id = n + 1:6, year = 2015, employees = 10, innovation_spending = 20, software_spending = 0)
    firms <- rbind(firms, p); panel <- rbind(panel, q[names(panel)]) }
  list(firms = firms, panel = panel, latent = latent)
}
if (sys.nframe() == 0) { a <- commandArgs(TRUE); out <- if (length(a)) a[1] else "out/fixture"; dir.create(out, showWarnings = FALSE, recursive = TRUE); x <- make_fixture(n = 6000, seed = 506)
  write.csv(x$firms, file.path(out, "fixture_firms.csv"), row.names = FALSE, na = ""); write.csv(x$panel, file.path(out, "fixture_panel.csv"), row.names = FALSE, na = "") }
