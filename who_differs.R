# =============================================================================
# Who differs between the authors' 1980 file (m_d_806) and the IPUMS rebuild?
#   1. The mothers m_d_806 lists twice: who they are and where the copies sit.
#   2. The women counted a different number of times in the two samples of
#      women 21-35 with 2+ children (IPUMS + duplicates vs m_d_806), and why.
#
# Output (tests/output/): duplicated_mothers_1980.csv, sample_differences_1980.csv.
# About 3 minutes.
# =============================================================================
source(if (file.exists("helpers.R")) "helpers.R" else "tests/helpers.R")

need_data()
a <- read_authors80()
b <- build_ipums80_mothers(align_to_authors = FALSE, return_children = TRUE)
mt <- match_authors_ipums(a, b)
mt[!is.na(SERIAL), copies := .N, by = .(SERIAL, PERNUM)]
cat("m_d_806 rows:", nrow(a), "  matched to an IPUMS mother:", mt[!is.na(SERIAL), .N],
    "  distinct mothers:", uniqueN(mt[!is.na(SERIAL), .(SERIAL, PERNUM)]), "\n")
cat("m_d_806 mothers whose first birth was triplets (oldest three share a quarter):",
    a[, sum(!is.na(ageq3rd) & ageqk == ageq2nd & ageq2nd == ageq3rd)], "\n")

# ---- 1. duplicated mothers ------------------------------------------------------
ipums_only <- port_samples(b$mothers)
flag_in <- function(D, v) { x <- unique(D[, .(SERIAL = serial, PERNUM = pernum)]); x[, (v) := TRUE][] }
dup <- mt[copies > 1, .(m_d_806_rows = paste(aid, collapse = ";"), copies = .N, ambiguous = ambiguous[1]),
          by = .(SERIAL, PERNUM)]
dup <- merge(dup, b$mothers[, .(SERIAL, PERNUM, state)], by = c("SERIAL", "PERNUM"))
dup <- merge(dup, flag_in(ipums_only$all, "in_2plus_sample"), by = c("SERIAL", "PERNUM"), all.x = TRUE)
dup <- merge(dup, flag_in(ipums_only$married, "in_married_sample"), by = c("SERIAL", "PERNUM"), all.x = TRUE)
dup[is.na(in_2plus_sample), in_2plus_sample := FALSE][is.na(in_married_sample), in_married_sample := FALSE]
cat("\nMothers listed more than once:", nrow(dup), " extra copies:", dup[, sum(copies - 1)],
    " unambiguous:", dup[ambiguous == FALSE, .N], " in the 2+ sample:", dup[, sum(in_2plus_sample)],
    " in the married sample:", dup[, sum(in_married_sample)], "\n")

r <- rle(!is.na(mt$copies) & mt$copies > 1)                 # where the copies sit in the file
ends <- cumsum(r$lengths); longest <- which.max(fifelse(r$values, r$lengths, 0L))
blk <- c(ends[longest] - r$lengths[longest] + 1L, ends[longest])
cat(sprintf("Longest run of rows belonging to duplicated mothers: rows %d-%d (%d rows), between state %s and state %s;\n",
            blk[1], blk[2], diff(blk) + 1L, a$state[blk[1] - 1L], a$state[blk[2] + 1L]))
cat(sprintf("  %d of the %d duplicated mothers have a row there.\n",
            mt[aid >= blk[1] & aid <= blk[2] & copies > 1, uniqueN(paste(SERIAL, PERNUM))], nrow(dup)))
sh <- merge(b$mothers[, .(mothers = .N), by = state], dup[, .(duplicated = .N), by = state], by = "state")
cat(sprintf("Share of mothers duplicated, by state: %.2f%% to %.2f%%\n",
            100 * min(sh$duplicated / sh$mothers), 100 * max(sh$duplicated / sh$mothers)))
cmp <- b$mothers[, .(dup = paste(SERIAL, PERNUM) %in% dup[, paste(SERIAL, PERNUM)],
                     agem, kidcount, married = marital == 0, worked = weeksm > 0, faminc)]
cat("Duplicated vs other mothers (means):\n")
print(cmp[, lapply(.SD, function(x) round(mean(x, na.rm = TRUE), 3)), keyby = dup])
fwrite(dup[order(state, SERIAL, PERNUM)], file.path(out_dir, "duplicated_mothers_1980.csv"))

# ---- 2. women in one 2+ sample but not the other ----------------------------------
ours <- port_samples("ipums", align = "duplicates")$all[, .(n_ours = .N), by = .(SERIAL = serial, PERNUM = pernum)]
theirs_rows <- merge(port_samples(a)$all[, .(aid)], mt[, .(aid, SERIAL, PERNUM)], by = "aid")
theirs <- theirs_rows[!is.na(SERIAL), .(n_authors = .N), by = .(SERIAL, PERNUM)]
D <- merge(ours, theirs, by = c("SERIAL", "PERNUM"), all = TRUE)
D[is.na(n_ours), n_ours := 0L][is.na(n_authors), n_authors := 0L]
total_diff <- D[, sum(n_ours) - sum(n_authors)] - theirs_rows[is.na(SERIAL), .N]
D <- D[n_ours != n_authors]

# allocation flags the sample rule uses: m_d_806 rows vs the IPUMS-International flags
flags <- c(aage = "first child's age", aqtrbrth = "first child's quarter of birth", asex = "first child's sex",
           aage2nd = "second child's age", asex2nd = "second child's sex")
fa <- merge(mt[!is.na(SERIAL), .(aid, SERIAL, PERNUM)], a[, c("aid", names(flags)), with = FALSE], by = "aid")
fa[, (names(flags)) := lapply(.SD, function(x) !is.na(num(x)) & num(x) != 0), .SDcols = names(flags)]
fa <- fa[, c(lapply(.SD, any), rows = paste(aid, collapse = ";"), n_rows = .N, mixed = uniqueN(do.call(paste, .SD)) > 1),
         by = .(SERIAL, PERNUM), .SDcols = names(flags)]
fi <- b$mothers[, c("SERIAL", "PERNUM", "state", names(flags)), with = FALSE]
fi[, (names(flags)) := lapply(.SD, function(x) !is.na(x) & x != 0), .SDcols = names(flags)]
X <- merge(merge(D, fa, by = c("SERIAL", "PERNUM"), all.x = TRUE), fi, by = c("SERIAL", "PERNUM"),
           all.x = TRUE, suffixes = c("_a", "_i"))
X[, reason := mapply(function(i) {
  x <- X[i]
  if (is.na(x$n_rows)) return("no record in the authors' file")
  if (isTRUE(x$mixed)) return("the authors' copies of this mother differ in an allocation flag")
  w <- names(flags)[unlist(x[, paste0(names(flags), "_a"), with = FALSE]) != unlist(x[, paste0(names(flags), "_i"), with = FALSE])]
  if (!length(w)) return("other")
  where <- if (unlist(x[, paste0(w[1], "_a"), with = FALSE])) "the authors' file" else "IPUMS"
  paste(paste(flags[w], collapse = " and "), "flagged as allocated in", where, "only")
}, seq_len(nrow(X)))]
out <- X[, .(SERIAL, PERNUM, state, m_d_806_rows = rows, n_ours, n_authors, difference = n_ours - n_authors, reason)]
un <- theirs_rows[is.na(SERIAL)]
if (nrow(un)) out <- rbind(out, data.table(m_d_806_rows = as.character(un$aid), n_ours = 0L, n_authors = 1L,
                                           difference = -1L, reason = "no IPUMS match"), fill = TRUE)
cat("\n2+ sample, IPUMS + duplicates minus the authors' file:", total_diff, "women\n")
print(out[, .(women = .N, net = sum(difference)), by = reason][order(-abs(net))])
stopifnot(out[, sum(difference)] == total_diff)
fwrite(out[order(reason, state, SERIAL)], file.path(out_dir, "sample_differences_1980.csv"))
cat("\nWritten to tests/output/\n")
