# =============================================================================
# The three gaps no data setting closes, tested on the authors' 1980 data:
#   1. ln(family income), Table 7: how zero or negative family income is logged.
#   2. Husbands' OLS, Table 7 columns 7: whose age, age at first birth and race
#      are the covariates (the paper's note does not say; the posted program has
#      no husbands' regressions).
#   3. Table 1 counts: does leaving out answers the Census filled in (allocated
#      age, sex, children ever born, weeks worked) reproduce them?
# Each section also shows the effect of dropping the mothers m_d_806 lists twice.
#
# Output (tests/output/): definition_lnfaminc.csv, definition_husbands.csv,
# definition_table1.csv. About 2 minutes.
# =============================================================================
source(if (file.exists("helpers.R")) "helpers.R" else "tests/helpers.R")

need_data()
a <- read_authors80()
mt <- match_authors_ipums(a, build_ipums80_mothers(align_to_authors = FALSE, return_children = TRUE))
mt[!is.na(SERIAL), copies := .N, by = .(SERIAL, PERNUM)]
a[, duplicated_mother := mt$copies[match(aid, mt$aid)] > 1]
a[is.na(duplicated_mother), duplicated_mother := FALSE]
S <- port_samples(a)
W <- S$all                                  # all women, Table 7 columns 1-3
M <- add_husband_race(S$married)            # married women and their husbands, columns 4-9

wife    <- c("agem1", "agefstm", "boy1st", "boy2nd", "blackm", "hispm", "othracem")
husband <- c("aged1", "agefstd", "boy1st", "boy2nd", "blackd", "hispd", "othraced")
# Table 7 column types: OLS, or 2SLS with Same sex as the instrument
fit7 <- function(D, y, x = wife, iv = FALSE) {
  rhs <- paste(c("morekids", x), collapse = " + ")
  if (!iv) lm(as.formula(paste(y, "~", rhs)), D)
  else ivreg(as.formula(paste(y, "~", rhs, "|", paste(c("samesex", x), collapse = " + "))), data = D)
}
est <- function(f) coef(f)[["morekids"]]
paper_es <- function(smp, col, rw) sprintf("%s (%s)", paper_cells()[table == 7 & sample == smp & column == col & row == rw & stat == "est", printed],
                                            paper_cells()[table == 7 & sample == smp & column == col & row == rw & stat == "se", printed])

# ---- 1. ln(family income) ------------------------------------------------------------
rules <- list("log(max(income, 1)) - the posted program" = function(v) log(pmax(v, 1)),
              "income below $100 set to $100"            = function(v) log(pmax(v, 100)),
              "income below $1,000 set to $1,000"        = function(v) log(pmax(v, 1000)),
              "zero or negative income dropped"          = function(v) fifelse(v > 0, log(pmax(v, 1)), NA_real_))
cols <- list(`(1) OLS all` = list(W, FALSE), `(2) 2SLS all` = list(W, TRUE), `(4) OLS married` = list(M, FALSE), `(5) 2SLS married` = list(M, TRUE))
one_rule <- function(rule, keep = function(D) rep(TRUE, nrow(D))) sapply(cols, function(cc) {
  D <- cc[[1]][keep(cc[[1]])]; D[, y := rule(faminc1)]; coef_se(fit7(D, "y", iv = cc[[2]])) })
L1 <- rbind(
  data.table(version = "paper", t(c(paper_es("all", "1", "lnfaminc"), paper_es("all", "2", "lnfaminc"),
                                    paper_es("married", "4", "lnfaminc"), paper_es("married", "5", "lnfaminc")))),
  rbindlist(lapply(names(rules), function(r) data.table(version = r, t(one_rule(rules[[r]]))))),
  data.table(version = "posted rule, duplicated mothers dropped",
             t(one_rule(rules[[1]], function(D) !D$duplicated_mother))), use.names = FALSE)
setnames(L1, c("version", names(cols)))
Md <- M[duplicated_mother == FALSE][, y := log(pmax(faminc1, 1))]
avg <- sapply(c(FALSE, TRUE), function(iv) mean(c(est(fit7(Md, "y", wife, iv)), est(fit7(Md, "y", husband, iv)))))
L1 <- rbind(L1, data.table(version = "married: average of wife's- and husband's-covariate estimates, duplicates dropped",
                           `(1) OLS all` = "", `(2) 2SLS all` = "",
                           `(4) OLS married` = sprintf("%.4f", avg[1]), `(5) 2SLS married` = sprintf("%.4f", avg[2])))
cat("=== 1. ln(family income), Table 7: coefficient on More than 2 children (se) ===\n")
print(L1)
cat(sprintf("Women with zero or negative family income: %.2f%% (%.2f%% with more than 2 children, %.2f%% with 2)\n",
            100 * W[, mean(faminc1 <= 0)], 100 * W[morekids == 1, mean(faminc1 <= 0)], 100 * W[morekids == 0, mean(faminc1 <= 0)]))
fwrite(L1, file.path(out_dir, "definition_lnfaminc.csv"))

# ---- 2. husbands' OLS -------------------------------------------------------------------
ys <- c(worked = "workedd", weeks = "weeksd1", hours = "hourswd", labinc = "incomed")
pp <- paper_cells()[table == 7 & sample == "husbands" & column == "7"]
p_est <- setNames(pp[stat == "est"][match(names(ys), row), paper], names(ys))
p_se  <- setNames(pp[stat == "se"][match(names(ys), row), paper], names(ys))
AGE  <- list(wife = "agem1", husband = "aged1", both = c("agem1", "aged1"))
AFB  <- list(wife = "agefstm", husband = "agefstd", both = c("agefstm", "agefstd"))
RACE <- list(wife = c("blackm", "hispm", "othracem"), husband = c("blackd", "hispd", "othraced"))
spec_row <- function(label, x, D = M) {
  e <- sapply(ys, function(y) est(fit7(D, y, x)))
  data.table(spec = label, t(round(e, 4)), mean_gap_se = round(mean(abs((e - p_est) / p_se)), 2))
}
grid <- CJ(age = names(AGE), afb = names(AFB), race = names(RACE), sorted = FALSE)
L2 <- rbindlist(lapply(seq_len(nrow(grid)), function(i) with(grid[i], spec_row(
  sprintf("age: %s, age at first birth: %s, race: %s", age, afb, race),
  c(AGE[[age]], AFB[[afb]], "boy1st", "boy2nd", RACE[[race]])))))
setorder(L2, mean_gap_se)
avg_row <- function(D, label) {
  e <- sapply(ys, function(y) mean(c(est(fit7(D, y, wife)), est(fit7(D, y, husband)))))
  data.table(spec = label, t(round(e, 4)), mean_gap_se = round(mean(abs((e - p_est) / p_se)), 2))
}
Mn <- M[duplicated_mother == FALSE]
L2 <- rbind(data.table(spec = "paper", t(p_est), mean_gap_se = 0), L2,
            avg_row(M, "average of the wife's- and husband's-covariate estimates"),
            spec_row("wife's covariates, duplicated mothers dropped", wife, Mn),
            spec_row("husband's covariates, duplicated mothers dropped", husband, Mn),
            avg_row(Mn, "average of the two, duplicated mothers dropped"))
cat("\n=== 2. Husbands' OLS, Table 7 column (7): coefficient on More than 2 children ===\n")
cat("(boy1st and boy2nd are always included; mean_gap_se = average gap over the four outcomes, in the paper's SEs)\n")
print(L2, nrows = 50)
fwrite(L2, file.path(out_dir, "definition_husbands.csv"))

# ---- 3. Table 1 counts --------------------------------------------------------------------
u <- read_ipums_1980(ipums_dat, ipums_xml,
                     c("SERIAL", "PERNUM", "SEX", "AGE", "CHBORN", "MARST", "WKSWORK1", "GQ"))
u <- u[SEX == 2 & AGE >= 21 & AGE <= 50 & GQ %in% 1:2]
fl <- as.data.table(read_dta(flags_file,
                             col_select = c(us80a_serial, us80a_pernum, us80a_qage, us80a_qsex, us80a_qchborn, us80a_qwkswork)))
setnames(fl, c("SERIAL", "PERNUM", "qage", "qsex", "qchborn", "qwks"))
fl[, (names(fl)) := lapply(.SD, as.integer)]
u <- merge(u, fl, by = c("SERIAL", "PERNUM"))
u[, `:=`(ceb = CHBORN - 1L, worked = WKSWORK1 > 0)]
groups <- list(w21_35 = quote(AGE <= 35), w36_50 = quote(AGE >= 36), w21_35_2plus = quote(AGE <= 35 & ceb >= 2),
               mar21_35_2plus = quote(AGE <= 35 & ceb >= 2 & MARST %in% 1:2))
variants <- list("all women in households (as in tables_1to7.R)" = quote(TRUE),
                 "age and sex not allocated" = quote(qage == 0 & qsex == 0),
                 "children ever born not allocated" = quote(qchborn == 0),
                 "age, sex and children ever born not allocated" = quote(qage == 0 & qsex == 0 & qchborn == 0),
                 "... and weeks worked not allocated" = quote(qage == 0 & qsex == 0 & qchborn == 0 & qwks == 0))
p1 <- dcast(paper_cells()[table == 1 & year == 1980], sample ~ row, value.var = "paper")
L3 <- rbindlist(lapply(names(variants), function(v) rbindlist(lapply(names(groups), function(g) {
  G <- u[eval(variants[[v]])][eval(groups[[g]])]
  share <- if (g %in% c("w21_35", "w36_50")) mean(G$ceb >= 2) else mean(G$ceb > 2)
  data.table(variant = v, group = g, n = nrow(G), mean_ceb = round(mean(G$ceb), 3),
             pct_children = round(100 * share, 2), pct_worked = round(100 * mean(G$worked), 2))
}))))
L3 <- merge(L3, p1[, .(group = sample, n_paper = n, ceb_paper = mean_ceb,
                       pct_children_paper = fcoalesce(pct_2plus, pct_more2), worked_paper = pct_worked)], by = "group")
L3[, n_ratio := round(n / n_paper, 4)]
setcolorder(L3, c("variant", "group", "n", "n_paper", "n_ratio", "mean_ceb", "ceb_paper",
                  "pct_children", "pct_children_paper", "pct_worked", "worked_paper"))
L3 <- L3[order(match(variant, names(variants)), match(group, names(groups)))]
cat("\n=== 3. Table 1, 1980: women aged 21-50 in households ===\n")
cat("(pct_children: share with 2+ children for the age groups, with more than 2 for the 2+ groups)\n")
print(L3, nrows = 40)
fwrite(L3, file.path(out_dir, "definition_table1.csv"))
cat("\nWritten to tests/output/\n")
