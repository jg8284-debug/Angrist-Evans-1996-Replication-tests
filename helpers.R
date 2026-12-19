# =============================================================================
# Shared setup for the tests in this folder (see README.md).
# =============================================================================
pkgs <- c("data.table", "haven", "AER", "readr")
pkgs <- pkgs[!vapply(pkgs, requireNamespace, TRUE, quietly = TRUE)]
if (length(pkgs)) stop("Install these packages first: install.packages(c(", paste0('"', pkgs, '"', collapse = ", "), "))")
suppressMessages({
  library(data.table)
  library(haven)
  library(AER)
  library(readr)
})

source(if (file.exists("paths.R")) "paths.R" else "../paths.R")   # file locations
out_dir <- file.path(rep_dir, "tests", "output")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

source(file.path(rep_dir, "ipums80_mothers.R"))   # build_ipums80_mothers(), authors_keys(), ipums_keys()
source(file.path(rep_dir, "tables_1to7.R"))       # compute_tables_1to7(), round_half_up()
source(file.path(rep_dir, "paper_tables.R"))      # paper_tables(): every number printed in Tables 1-7

num <- function(x) suppressWarnings(as.numeric(x))
cell_keys <- c("table", "year", "sample", "column", "row", "stat")

# The authors' 1980 mothers file (m_d_806), with a row number
read_authors80 <- function() {
  a <- as.data.table(read_sas(authors80_file))
  setnames(a, tolower(names(a)))
  a[, aid := .I][]
}

# Run the authors' SAS sample steps (angev80_port.R) on a mothers file:
# "authors", "ipums" (with align = FALSE / "duplicates" / TRUE) or a data frame.
# Returns the samples of women 21-35 with 2+ children: all and married.
port_samples <- function(input = "authors", align = FALSE) {
  old <- options(angev80.input = input, angev80.ipums_align = align, angev80.checks = FALSE)
  on.exit(options(old))
  e <- new.env()
  sys.source(file.path(rep_dir, "angev80_port.R"), envir = e)
  list(all = e$twoa, married = e$twob)
}

# Match every m_d_806 row to its rebuilt IPUMS mother (SERIAL, PERNUM) on her own,
# her husband's and her children's census answers plus state. Rows with the same
# answers pair up in order; extra copies go to the first woman. ambiguous = more
# than one IPUMS woman has those answers.
match_authors_ipums <- function(a, built) {
  m <- built$mothers
  kl <- built$children[, .(SERIAL, PERNUM, ageq = kageq, sex, o)]
  ka <- data.table(aid = a$aid, mkey = paste(authors_keys(a), a$state))      # (a column named "key" would
  ki <- data.table(SERIAL = m$SERIAL, PERNUM = m$PERNUM, mkey = paste(ipums_keys(m, kl), m$state))  # be taken as setkey)
  ki[, k := rowid(mkey)]
  ki[, n_ipums := .N, by = mkey]
  ka[, k := rowid(mkey)]
  ka <- merge(ka, unique(ki[, .(mkey, n_ipums)]), by = "mkey", all.x = TRUE)
  ka[!is.na(n_ipums) & k > n_ipums, k := 1L]
  out <- merge(ka, ki[, .(mkey, k, SERIAL, PERNUM)], by = c("mkey", "k"), all.x = TRUE)
  out[order(aid), .(aid, SERIAL, PERNUM, ambiguous = !is.na(n_ipums) & n_ipums > 1)]
}

# The husband's race, coded as the wife's (racem): 01 white, 02 black, 12 Spanish write-in
add_husband_race <- function(D) {
  D[, `:=`(blackd = as.numeric(raced == "02"), hispd = as.numeric(raced == "12"),
           othraced = as.numeric(!raced %in% c("01", "02", "12")))][]
}

# The paper's printed numbers with their decimals
paper_cells <- function() {
  p <- paper_tables()
  p[, `:=`(paper = as.numeric(printed),
           dec = fifelse(grepl(".", printed, fixed = TRUE), nchar(sub(".*[.]", "", printed)), 0L))][]
}
paper_value <- function(t, smp, col, rw, st = "est") {
  p <- paper_cells()
  p[table == t & year == 1980 & sample == smp & column == as.character(col) & row == rw & stat == st, paper]
}

# One coefficient as "est (se)", with a fixed number of decimals
coef_se <- function(f, v = "morekids", decimals = 4) {
  s <- coef(summary(f))[v, ]
  sprintf("%.*f (%.*f)", decimals, s[[1]], decimals, s[[2]])
}
