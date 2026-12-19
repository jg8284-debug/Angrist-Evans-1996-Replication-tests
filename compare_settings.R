# =============================================================================
# Which 1980 data setting comes closest to the paper's printed Tables 1-7?
#
# Computes every table under five settings for the 1980 mothers file, then
# compares each with the paper. Only the 1980 cells of Tables 2-7 depend on the
# setting; Table 1 and the 1990 panels are the same in all of them.
#   authors                 the authors' posted file (m_d_806)
#   ipums                   rebuilt from IPUMS USA alone
#   ipums_duplicates        + the mothers m_d_806 lists twice
#   ipums_duplicates_order  + m_d_806's order of same-quarter siblings
#   authors_listing_order   m_d_806 with the census listing order of
#                           same-quarter siblings (keeps the authors' flags)
#
# Output (tests/output/): tables_<setting>.rds (cached; set refresh = TRUE after
# changing the code), compare_settings_cells.csv (every cell, every setting),
# compare_settings_summary.csv, compare_settings_by_table.csv. About 2 minutes per
# setting on the first run.
# =============================================================================
source(if (file.exists("helpers.R")) "helpers.R" else "tests/helpers.R")
refresh <- getOption("tests.refresh", FALSE)   # or set TRUE here

authors_listing_order <- function() {
  a <- read_authors80()
  b <- build_ipums80_mothers(align_to_authors = FALSE, return_children = TRUE)
  mt <- match_authors_ipums(a, b)[!is.na(SERIAL) & !ambiguous]
  mt <- merge(mt, b$mothers[, .(SERIAL, PERNUM, sexk_i = sexk, sex2nd_i = sex2nd)], by = c("SERIAL", "PERNUM"))
  a[mt$aid, `:=`(sexk = as.character(mt$sexk_i),
                 sex2nd = fifelse(is.na(mt$sex2nd_i), sex2nd, as.character(mt$sex2nd_i)))]
  a[, aid := NULL][]
}
settings <- list(
  authors                = list(input = function() "authors", align = FALSE),
  ipums                  = list(input = function() "ipums",   align = FALSE),
  ipums_duplicates       = list(input = function() "ipums",   align = "duplicates"),
  ipums_duplicates_order = list(input = function() "ipums",   align = TRUE),
  authors_listing_order  = list(input = authors_listing_order, align = FALSE))

# ---- compute (or reuse) the tables for each setting ---------------------------
for (s in names(settings)) {
  f <- file.path(out_dir, paste0("tables_", s, ".rds"))
  if (file.exists(f) && !refresh) next
  need_data()
  message("computing ", s, " ...")
  options(angev80.input = settings[[s]]$input(), angev80.ipums_align = settings[[s]]$align)
  saveRDS(compute_tables_1to7(), f)
}
options(angev80.input = NULL, angev80.ipums_align = FALSE)

# ---- score every printed cell ---------------------------------------------------
P <- paper_cells()
S <- rbindlist(lapply(names(settings), function(s)
  merge(P, readRDS(file.path(out_dir, paste0("tables_", s, ".rds"))), by = cell_keys)[, setting := s]))
S[, setting := factor(setting, names(settings))]
S[, off := round((round_half_up(value, dec) - paper) * 10^dec)]            # in units of the last printed digit
S[, status := fcase(off == 0, "match", abs(off) == 1, "off by 1", default = "differs")]
se <- S[stat == "se", .(table, year, sample, column, row, setting, paper_se = paper)]
S <- merge(S, se, by = c("table", "year", "sample", "column", "row", "setting"), all.x = TRUE)
S[stat != "est", paper_se := NA]
S[, gap_se := (value - paper) / paper_se]                                  # estimates only

dep <- S[, .(spread = max(value) - min(value)), by = cell_keys][spread > 1e-12, ..cell_keys]
D <- S[dep, on = cell_keys]
cat("\nCells that depend on the 1980 setting:", nrow(dep), "of", nrow(P), "printed cells\n")

cat("\nExact matches by table:\n")
by_table <- dcast(D[, .(n = sum(status == "match")), by = .(table, setting)], table ~ setting, value.var = "n")
print(by_table)

summary_tab <- D[, .(exact_matches = sum(status == "match"), off_by_1 = sum(status == "off by 1"),
                     differs = sum(status == "differs"),
                     mean_gap_se_t5_7 = round(mean(abs(gap_se[table %in% 5:7]), na.rm = TRUE), 3),
                     within_0.1se_t5_7 = sum(abs(gap_se[table %in% 5:7]) < 0.1, na.rm = TRUE)), keyby = setting]
cat("\nTotals over those cells (estimates in Tables 5-7: gap in the paper's standard errors):\n")
print(summary_tab)

head_cells <- D[stat == "est" & ((table == 6 & column == "1" & row == "samesex" & sample == "all") |
                                 (table == 7 & row == "worked" & column %in% c("2", "5")))]
cat("\nHeadline estimates:\n")
print(dcast(head_cells, table + sample + column + row + printed ~ setting, value.var = "value",
            fun.aggregate = function(v) round(v[1], 5)))
n_tab <- D[table == 2 & row == "n" & sample %in% c("all", "wives")]
cat("\nSample sizes (paper vs each setting):\n")
print(dcast(n_tab, sample + printed ~ setting, value.var = "value"))

fwrite(dcast(D, table + year + sample + column + row + stat + printed ~ setting, value.var = "value"),
       file.path(out_dir, "compare_settings_cells.csv"))
fwrite(summary_tab, file.path(out_dir, "compare_settings_summary.csv"))
fwrite(by_table, file.path(out_dir, "compare_settings_by_table.csv"))
cat("\nWritten to tests/output/\n")
