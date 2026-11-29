## ============================================================================
## NCD-E-06  STEP 0b: EXTRACT FOR OUTCOMES, REFERRAL AND EQUITY       the analysis server only
##
## Adds the raw rows that the outcome, patient-flow and equity chapters need and
## that 00_extract.R never copied: every hospital claim of the heart-failure
## family (not only the heart-failure claims), their primary-care (FKTP) visits,
## their membership editions WITH the membership status, and the number of
## members per year by group (the denominators of the admission rates).
## The files of 00_extract.R are not touched, so every earlier table stays
## identical. Nothing here decides who is a case or how an outcome is counted:
## those decisions are written out in R/03_outcomes.R.
##
## Source: the raw extract of the same database (the BPJS Kesehatan sample database (BPJS_DB_NAME), schema reguler) that
## ARC keeps for secondary-care work at <internal path>
## secondary_care/extract (fkrtl, fktp and member as parquet, raw BPJS column
## names, sha256 of each file in its manifest). It is read instead of the
## database because it can be read without a password and its checksums make
## the copy verifiable; the candidate heart-failure claims it yields are the same
## 645,568 rows as fkrtl_hf_candidates.rds (checked below).
##
##   Rscript analysis/R/00b_extract_outcomes.R      (about 6 minutes)
##   Rscript analysis/R/00b_extract_outcomes.R members_by_year.rds   (only the files named)
##
## People: everyone with I50, I11 or I13 anywhere in the hospital diagnosis
## fields (FKL15A, FKL16, FKL17A, FKL18, SDX), as in 00_extract.R, PLUS everyone
## with one of these codes on a primary-care visit (FKP15), because a patient
## whose first record is in primary care may never have a hospital claim.
##
## Files written:
##   fkrtl_cohort_claims.rds  every hospital claim (inpatient and outpatient) of
##                            those people: dates, setting, discharge status,
##                            the five diagnosis fields, hospital province, the
##                            primary-care visit key it carries (FKP02)
##   fktp_cohort_visits.rds   every primary-care visit of those people: date,
##                            diagnosis FKP15, discharge status FKP13, the
##                            chronic-disease programme label (PNK16 PRB/Prolanis),
##                            the visit key when a hospital claim of the same
##                            person carries it, and keep_once (see below)
##   member_cohort_status.rds every membership edition of those people, with the
##                            status (Active, Inactive, Dead) that 00_extract.R
##                            did not copy
##   members_by_year.rds      JKN members per calendar year by status, sex,
##                            membership segment, province and age band, summed
##                            weight, summed squared weight (for the confidence
##                            interval of a rate) and count (all 15.7 million rows,
##                            one row per person and edition, the heaviest record kept)
##
## keep_once: a primary-care visit key (FKP02) can appear on more than one record.
## A key shared by two people or two dates is unreliable and is marked FALSE; for
## the other keys exactly one record is marked TRUE (newest source table first).
## This needs every primary-care record of every member, not only this cohort's,
## so it is done here, as NCD-E-20 analysis/c07b_patient_flow.py does it.
## ============================================================================
suppressPackageStartupMessages({ library(DBI); library(duckdb) })
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
SRC <- Sys.getenv("ARC_LOCAL_DIR", ".")
stopifnot(dir.exists(DATA), dir.exists(SRC))

# The copy must be the one its manifest describes.
man <- jsonlite::fromJSON(file.path(SRC, "manifest.json"))
sha <- vapply(c("fkrtl", "fktp", "member"), function(tb) {
  got <- digest::digest(file = file.path(SRC, paste0(tb, ".parquet")), algo = "sha256")
  if (!identical(got, man$tables[[tb]]$file_sha256)) stop(tb, ".parquet differs from its manifest")
  got
}, "")

con <- dbConnect(duckdb::duckdb())
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
dbExecute(con, "SET threads = 12; SET memory_limit = '40GB'; SET preserve_insertion_order = false")
q <- function(sql) dbGetQuery(con, sql)
x <- function(sql) invisible(dbExecute(con, sql))
pq <- function(tb) sprintf("read_parquet('%s/%s.parquet')", SRC, tb)
ONLY <- commandArgs(trailingOnly = TRUE)       # optional: extract only the files named
want <- function(name) !length(ONLY) || name %in% ONLY
save_data <- function(df, name) {
  saveRDS(df, file.path(DATA, name), compress = "xz")
  message(sprintf("%-26s %9d rows", name, nrow(df)))
  invisible(df)
}

# Wide net of people (see the header).
x(sprintf("CREATE TEMP TABLE P AS
  SELECT DISTINCT PSTV01 FROM %s
    WHERE regexp_matches(upper(concat_ws(' ', FKL15A, FKL16, FKL17A, FKL18, SDX)), 'I50|I11|I13')
  UNION
  SELECT DISTINCT PSTV01 FROM %s WHERE regexp_matches(upper(coalesce(FKP15, '')), 'I50|I11|I13')",
  pq("fkrtl"), pq("fktp")))

# Same source as 00_extract.R: the candidate heart-failure claims must match row for row.
n_cand <- q(sprintf("SELECT count(*) n FROM %s
  WHERE regexp_matches(upper(concat_ws(' ', FKL15A, FKL16, FKL17A, FKL18, SDX)), 'I50|I11|I13')", pq("fkrtl")))$n
n_have <- nrow(readRDS(file.path(DATA, "fkrtl_hf_candidates.rds")))
if (n_cand != n_have) stop("the raw extract has ", n_cand, " candidate claims, fkrtl_hf_candidates.rds ", n_have)

# 1. Every hospital claim of these people.
if (want("fkrtl_cohort_claims.rds")) save_data(q(sprintf("
  SELECT CAST(f.PSTV01 AS VARCHAR) AS PSTV01, f.FKL03, f.FKL04,
         CAST(f.FKL10 AS INTEGER) AS FKL10, CAST(f.FKL14 AS INTEGER) AS FKL14,
         f.FKL15A, f.FKL16, f.FKL17A, f.FKL18, f.SDX, CAST(f.FKL25 AS INTEGER) AS FKL25,
         CASE WHEN coalesce(f.FKP02, '') <> '' THEN f.FKP02 END AS FKP02
  FROM %s f JOIN P USING (PSTV01)", pq("fkrtl"))), "fkrtl_cohort_claims.rds")

# 2. Every primary-care visit of these people, with the key reconciliation.
x(sprintf("CREATE TEMP VIEW tp_raw AS SELECT * FROM %s", pq("fktp")))
x("CREATE TEMP TABLE coll AS SELECT FKP02, count(DISTINCT PSTV01) people, count(DISTINCT date_kap) dates
   FROM tp_raw GROUP BY FKP02 HAVING count(*) > 1")
cols <- q("DESCRIBE tp_raw")$column_name
tie <- paste0("md5(concat_ws('|',", paste0('r."', cols, '"', collapse = ","), "))")
x(sprintf("CREATE TEMP TABLE hkeys AS SELECT DISTINCT f.PSTV01, f.FKP02 FROM %s f JOIN P USING (PSTV01)
           WHERE coalesce(f.FKP02, '') <> ''", pq("fkrtl")))
if (want("fktp_cohort_visits.rds")) save_data(q(sprintf("
  SELECT CAST(r.PSTV01 AS VARCHAR) AS PSTV01, r.date_kap, r.FKP15, CAST(r.FKP13 AS INTEGER) AS FKP13,
         coalesce(r.PNK16 LIKE '%%PRB/Prolanis%%', false) AS prb,
         CASE WHEN h.FKP02 IS NOT NULL THEN r.FKP02 END AS key_ref,
         (coalesce(k.people, 1) = 1 AND coalesce(k.dates, 1) = 1 AND r.year BETWEEN 2015 AND 2024
          AND row_number() OVER (PARTITION BY r.FKP02, (coalesce(k.people, 1) = 1 AND coalesce(k.dates, 1) = 1
                                                       AND r.year BETWEEN 2015 AND 2024)
                                 ORDER BY r.src_table DESC, %s) = 1) AS keep_once
  FROM tp_raw r JOIN P USING (PSTV01)
  LEFT JOIN coll k USING (FKP02)
  LEFT JOIN hkeys h ON h.PSTV01 = r.PSTV01 AND h.FKP02 = r.FKP02", tie)), "fktp_cohort_visits.rds")

# 3. Membership editions of these people, with the status.
if (want("member_cohort_status.rds")) save_data(q(sprintf("
  SELECT CAST(m.PSTV01 AS VARCHAR) AS PSTV01, m.year AS edition, m.member_status, m.PSTV03,
         m.PSTV05, m.PSTV08, m.PSTV09, m.PSTV15, m.PSTV18
  FROM %s m JOIN P USING (PSTV01)", pq("member"))), "member_cohort_status.rds")

# 4. Members per calendar year by group (denominators). One record per person and edition (the
#    heaviest weight, as for the cohort), spread over the calendar years the edition covers.
if (want("members_by_year.rds")) save_data(q(sprintf("
  WITH m AS (SELECT r.* FROM %s r
             QUALIFY row_number() OVER (PARTITION BY r.year, r.PSTV01 ORDER BY r.PSTV15 DESC NULLS LAST) = 1),
       y AS (SELECT y.yr AS year, m.member_status AS status, TRY_CAST(m.PSTV05 AS INTEGER) AS sex,
                    TRY_CAST(m.PSTV08 AS INTEGER) AS seg, TRY_CAST(m.PSTV09 AS INTEGER) AS prov,
                    y.yr - year(m.PSTV03) AS age, m.PSTV15 AS w
             FROM m JOIN range(2015, 2025) y(yr)
               ON y.yr BETWEEN TRY_CAST(substr(m.year, 1, 4) AS INTEGER) AND TRY_CAST(right(m.year, 4) AS INTEGER))
  SELECT year, status, sex, seg, prov,
         CASE WHEN age IS NULL THEN NULL WHEN age < 18 THEN '<18' WHEN age <= 39 THEN '18-39'
              WHEN age <= 54 THEN '40-54' WHEN age <= 64 THEN '55-64' WHEN age <= 74 THEN '65-74'
              ELSE '75+' END AS age_band,
         count(*)::INTEGER AS n, sum(w) AS w, sum(w * w) AS w2
  FROM y GROUP BY ALL", pq("member"))), "members_by_year.rds")

new <- c("fkrtl_cohort_claims.rds", "fktp_cohort_visits.rds", "member_cohort_status.rds", "members_by_year.rds")
f <- file.path(DATA, new)
writeLines(c(paste("# Extract log, outcomes (00b_extract_outcomes.R),", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
             sprintf("Source: %s (manifest generated %s)", SRC, man$generated_at_utc),
             sprintf("- sha256 %s.parquet %s", names(sha), sha), "",
             "| file | rows | MB | md5 |", "|---|---|---|---|",
             sprintf("| %s | %d | %.1f | %s |", basename(f), vapply(f, function(p) nrow(readRDS(p)), 1L),
                     file.size(f) / 1e6, tools::md5sum(f))),
           file.path(DATA, "EXTRACT_LOG_OUTCOMES.md"))
message("done")
