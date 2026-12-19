# Tests for the Angrist & Evans (1998) replication

Three scripts that check the 1980 replication against the paper's printed tables and explain where it still differs, and an R Markdown file that runs all three. They use the same code as `Replication1_simple.R` (`tables_1to7.R`, `angev80_port.R` and `ipums80_mothers.R`), so what they test is exactly what the tables show.

| File | Question it answers | Run time | Output in `tests/output/` |
|---|---|---|---|
| `run_tests.Rmd` | Runs everything below and puts the results on one page | about 15 min to recompute, seconds from saved results | `<script>.txt`: what each script printed |
| `compare_settings.R` | Which 1980 data setting comes closest to the paper's Tables 1–7? | about 10 min the first time, seconds after that | `compare_settings_summary.csv`, `compare_settings_by_table.csv`, `compare_settings_cells.csv`, `tables_<setting>.rds` |
| `who_differs.R` | Which mothers does the authors' file list twice, and which women are in one sample but not the other? | about 3 min | `duplicated_mothers_1980.csv`, `sample_differences_1980.csv` |
| `definition_tests.R` | Why are ln(family income), the husbands' OLS and the Table 1 counts still off? | about 2 min | `definition_lnfaminc.csv`, `definition_husbands.csv`, `definition_table1.csv` |

`helpers.R` is shared setup that the scripts load themselves. `reference_cells.csv` holds the original run's results, so a run on another computer can be compared with it.

## Setting up on a new computer

### 1. Files

Keep this layout. The folder can be anywhere and have any name.

```
project folder/
  paths.R  angev80_port.R  ipums80_mothers.R  tables_1to7.R  paper_tables.R
  tests/   (this folder, with output/ if you want the saved results)
  data/    (see step 3)
```

### 2. R and packages

R 4.1 or newer. RStudio is the easiest way to knit the Rmd; without it you also need pandoc. `run_tests.Rmd` knits to PDF by default, which needs LaTeX. If you don't have it, run `tinytex::install_tinytex()` once, or knit to HTML instead.

```r
install.packages(c("data.table", "haven", "readr", "AER", "rmarkdown", "knitr", "tinytex"))
```

### 3. Data

You only need the data to recompute the results. With the saved files in `tests/output/`, `run_tests.Rmd` knits without any.

| File in `data/` | What it is | How to get it |
|---|---|---|
| `angev98_original/data/AngEv98/m_d_806.sas7bdat`, `m_d_903.sas7bdat` | the authors' posted 1980 and 1990 files | run `source("paths.R"); get_authors_data()` from the project folder (about 78 MB, from the Angrist Data Archive at MIT) |
| `usa_00001.dat`, `usa_00001.xml` | an IPUMS USA extract and its codebook | make the extract below at usa.ipums.org (free account) |
| `raw pums80 slim.dta` | an IPUMS-International extract from Professor Dehejia's assignment

| Note, these are the names used for the files in the code. Please follow the instructions below for recreating them and either rename the files to these or edit the appropriate code.

**IPUMS USA extract**
- Samples: 1980 5% and 1990 5%, both in one extract.
- Variables, besides the ones IPUMS adds itself: GQ, PERWT, RELATE, CBSUBFAM, CBSFRELATE, SEX, AGE, BIRTHQTR, CHBORN, MARST, MARRNO, AGEMARR, MARRQTR, WKSWORK1, UHRSWORK, INCWAGE, INCBUS, INCTOT, RACE, HIGRADE, HISPAN.
- Format: fixed-width text (`.dat`), rectangular by person.
- Download the data and the DDI codebook (`.xml`), and unzip the `.dat.gz`. The number in the name doesn't matter, as long as both files have the same one and it is the only `usa_*.xml` in the folder.

**IPUMS-International extract**
- Sample: United States 1980.
- Source variables: US80A_SERIAL, US80A_PERNUM, US80A_STATEFIP, US80A_QAGE, US80A_QSEX, US80A_QBIRTHMO, US80A_QCHBORN, US80A_QWKSWORK.
- Format: Stata. Save it as `raw pums80 slim.dta`.

To keep the data somewhere else, such as an external drive, set `Sys.setenv(REPLICATION_DATA = "D:/folder")` before running anything.

To see what is still missing, run `source("paths.R"); check_setup()` from the project folder.

### 4. Memory and disk

Recomputing the results needed up to about 9 GB of memory for R, so use a computer with at least 16 GB of RAM.

## How to run

**All at once:** open `run_tests.Rmd` in RStudio and click **Knit** for a PDF, or choose **Knit to HTML** from the arrow next to it. It shows saved results where they exist and says when they were made. To recompute everything, choose **Knit > Knit with Parameters** and tick `rerun`, or change `rerun: false` to `true` at the top of the file. The last table should show every cell the same as the original run.

**One at a time:** each script also runs on its own, in any order. Set the working directory to the project folder (opening `Replication.Rproj` does this), then:

```r
source("tests/compare_settings.R")
source("tests/who_differs.R")
source("tests/definition_tests.R")
```

**From a terminal**, in the project folder:

```
Rscript -e "rmarkdown::render('tests/run_tests.Rmd', params = list(rerun = TRUE))"
```

This makes the PDF; add `'html_document'` after the file name for a web page instead.

On Windows, if `Rscript` isn't found, use its full path, such as `& "C:\Program Files\R\R-4.5.1\bin\Rscript.exe"`.

## What each script does

### `compare_settings.R`

It computes all seven tables under five versions of the 1980 mothers file, then compares every cell with the number printed in the paper.

| Setting | 1980 mothers file | Independent of the authors' file? |
|---|---|---|
| `authors` | the authors' posted file (`m_d_806`) | — |
| `ipums` | rebuilt from IPUMS USA alone | yes |
| `ipums_duplicates` | the rebuild plus the mothers `m_d_806` lists twice | no |
| `ipums_duplicates_order` | the above plus `m_d_806`'s order of children born in the same quarter | no |
| `authors_listing_order` | `m_d_806`, with same-quarter children in census listing order instead | no |

Only the 1980 cells of Tables 2–7 depend on the setting; Table 1 and the 1990 panels are identical in all five. The printout gives, for those cells:

- **Exact matches by table:** our value, rounded the way the paper prints it, equals the printed number.
- **Totals:** exact matches, cells off by one in the last printed digit, and cells off by more. For the estimates in Tables 5–7 it also gives the average gap in the paper's standard errors and how many are within 0.1 standard errors.
- **Headline estimates and sample sizes:** the same-sex first stage, the 2SLS estimates for worked for pay, and the number of women, under each setting.

The tables for each setting are saved as `tables_<setting>.rds` and reused on later runs. After changing any of the replication code or the data, recompute them: set `refresh <- TRUE` at the top of the script, tick `rerun` in the Rmd, or delete those files.

### `who_differs.R`

It matches every record of the authors' file to its IPUMS mother, on her own, her husband's and her children's census answers plus state.

1. **Duplicated mothers.** It writes `duplicated_mothers_1980.csv`, one row per mother the authors' file lists more than once:
   - `SERIAL` and `PERNUM`: the IPUMS household and person numbers
   - `m_d_806_rows`: the row numbers of the copies in `m_d_806`
   - `ambiguous`: TRUE if more than one IPUMS woman has identical answers, so which one was copied can't be told
   - `in_2plus_sample` and `in_married_sample`: whether she is in the two analysis samples

   The printout says where in the authors' file the copies sit, how evenly they are spread across states, and how the duplicated mothers compare with the rest.
2. **Sample differences.** It writes `sample_differences_1980.csv`, one row per woman counted a different number of times in the two samples of women aged 21–35 with two or more children: IPUMS plus duplicates vs the authors' file.
   - `n_ours` and `n_authors`: how often she is counted in each sample
   - `reason`: why, usually an allocation flag (a value the Census filled in) set in one file but not the other

   The differences add up to the gap in sample size.

### `definition_tests.R`

It works on the authors' own data, so no data setting is involved.

1. **ln(family income), Table 7.** It tries four ways of taking the log of zero or negative family income, the posted program's rule among them, and repeats that rule without the duplicated mothers. For married women it also averages the estimates using the wife's and the husband's covariates. Shown for columns 1, 2, 4 and 5 next to the paper.
2. **Husbands' OLS, Table 7 column 7.** It runs 18 versions of the husbands' regressions, taking age, age at first birth and race from the wife, the husband or both, for worked for pay, weeks, hours and labor income. They are sorted by how close they come to the paper, followed by the average of the wife's- and husband's-covariate estimates and the versions without the duplicated mothers.
3. **Table 1, 1980.** It recounts the four groups of women while leaving out those with Census-filled age, sex, children ever born or weeks worked, next to the paper's counts and shares.

## What the results say

The scripts print the numbers; in brief:

- **Closest setting:** `ipums_duplicates` comes closest to the paper.
- **Sibling order:** changing only the sibling order in the authors' file (`authors_listing_order`) closes most of the gap between their posted file and the paper. That makes the order of same-quarter children the main difference between the authors' 2007 re-run and the 1998 tables.
- **Duplicates:** one copy of every duplicated mother sits in a single block of rows at the end of Connecticut, just before Delaware. The duplicated mothers look like everyone else, so the copies are an assembly error rather than a sample rule.
- **Sample differences:** every difference between the IPUMS-plus-duplicates sample and the authors' sample comes from an allocation flag that differs between the two files.
- **Definition tests:** no log rule, covariate mix or allocation rule reproduces all the printed numbers. These three gaps come from choices the paper doesn't document.

## Other scripts in the main folder

- `check_against_paper.R`: the cell-by-cell check of one setting against the paper (`paper_check.csv`).
- `twin_order_sim.R`: re-estimates Tables 6–7 over 1,000 random orders of same-quarter siblings.
- `Replication1_simple.R`: the seven tables in the paper's layout. Its settings `sample_source` and `ipums_copy_authors_quirks` correspond to the first four settings above.
