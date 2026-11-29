## ============================================================================
## NCD-E-06  STEP 0: EXTRACT (database -> analysis/data/)       the analysis server only
##
## Copies the raw rows this analysis needs out of the BPJS Kesehatan sample database (BPJS_DB_NAME)
## (schema `reguler`, the ~1% household sample of BPJS Kesehatan) into
## analysis/data/. Nothing here decides who is a heart-failure case, how a
## patient is counted, or how an outcome is defined: those decisions live in
## 01_clean.R and 02_tables.R, which run from the files below without the
## database. Run this again only when the source database changes.
##
##   Rscript analysis/R/00_extract.R       (about 5 minutes)
##   Password: libpq reads ~/.pgpass or the PGPASSWORD variable.
##
## Files written (raw columns keep their BPJS names; see the codebook):
##   fkrtl_hf_candidates.rds  every FKRTL claim with I50, I11 or I13 anywhere in
##                            FKL15A, FKL16, FKL17A, FKL18 or SDX (wider than the
##                            case definition, so the definition can be changed)
##   fkrtl_cohort_dx.rds      diagnosis columns of ALL FKRTL claims of those people
##                            (for comorbidity)
##   member_cohort.rds        every membership row of those people
##   pop_latest.rds           JKN members (latest record per person), summed
##                            weight by segment x province x sex x class x birth year
##   pop_latest_birth.rds     same, restricted to records with a birth year
##                            1900-2019, summed weight by birth year
##   member_faskes_geo.rds    member rows whose registered facility is in the
##                            same province / district as their residence
##   fktp_icd3.rds            FKTP claim counts by table x year x ICD-10 3-char (I codes)
##   fkrtl_icd3.rds           FKRTL claim counts and weight by year x ICD-10 3-char
##                            of FKL15A (I codes)
## The last five are reference aggregates over all 15.7 million membership rows
## and 9.5 million FKRTL claims; they are too large to ship row by row.
## ============================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, showWarnings = FALSE)
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
q <- function(sql) dbGetQuery(con, sql)
save_data <- function(x, name) { saveRDS(x, file.path(DATA, name)); message(sprintf("%-26s %9d rows", name, nrow(x))); invisible(x) }

# People with any heart-failure-family code on any FKRTL claim (wide net).
dbExecute(con, "
  CREATE TEMP TABLE hf_people AS
  SELECT DISTINCT \"PSTV01\" FROM reguler.fkrtl
  WHERE upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\")) ~ 'I50|I11|I13'")

# The person ID is a large integer stored as double; it is carried as text so no digit is lost.
save_data(q("
  SELECT (\"PSTV01\"::bigint)::text AS \"PSTV01\", \"PSTV15\", year,
         \"FKL03\", \"FKL04\", \"FKL05\", \"FKL06\", \"FKL07\", \"FKL09\", \"FKL10\", \"FKL11\", \"FKL14\",
         \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\", \"FKL19A\", \"FKL23\",
         \"FKL25\", \"FKL26\", \"FKL28\", \"FKL48\", \"FKP02\"
  FROM reguler.fkrtl
  WHERE upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\")) ~ 'I50|I11|I13'"),
  "fkrtl_hf_candidates.rds")

save_data(q("
  SELECT (f.\"PSTV01\"::bigint)::text AS \"PSTV01\", f.year, f.\"FKL15A\", f.\"SDX\"
  FROM reguler.fkrtl f JOIN hf_people USING (\"PSTV01\")"),
  "fkrtl_cohort_dx.rds")

save_data(q("
  SELECT (m.\"PSTV01\"::bigint)::text AS \"PSTV01\", m.member_year, m.\"PSTV03\", m.\"PSTV05\", m.\"PSTV07\",
         m.\"PSTV08\", m.\"PSTV09\", m.\"PSTV10\", m.\"PSTV13\", m.\"PSTV14\", m.\"PSTV15\", m.\"PSTV18\"
  FROM reguler.member m JOIN hf_people USING (\"PSTV01\")"),
  "member_cohort.rds")

# Population reference: one record per person (the latest membership year).
save_data(q("
  SELECT seg, prov, sex, kelas, birth_year, count(*)::int AS n, sum(w) AS w
  FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text)
          \"PSTV08\"::int seg, \"PSTV09\"::int prov, \"PSTV05\"::int sex, \"PSTV07\"::int kelas,
          EXTRACT(YEAR FROM \"PSTV03\")::int birth_year, \"PSTV15\"::numeric w
        FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) z
  GROUP BY 1, 2, 3, 4, 5"),
  "pop_latest.rds")

save_data(q("
  SELECT birth_year, count(*)::int AS n, sum(w) AS w
  FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text)
          EXTRACT(YEAR FROM \"PSTV03\")::int birth_year, \"PSTV15\"::numeric w
        FROM reguler.member
        WHERE \"PSTV03\" IS NOT NULL AND EXTRACT(YEAR FROM \"PSTV03\") BETWEEN 1900 AND 2019
        ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) z
  GROUP BY 1"),
  "pop_latest_birth.rds")

save_data(q("
  SELECT count(*)::int AS n_rows,
         count(*) FILTER (WHERE \"PSTV09\" = \"PSTV13\") ::int AS n_same_prov,
         count(*) FILTER (WHERE \"PSTV10\" = \"PSTV14\") ::int AS n_same_kab
  FROM reguler.member WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL"),
  "member_faskes_geo.rds")

# FKTP: the diagnosis column is FKP15 in 2015-2016 and FKP14A afterwards.
fktp_tables <- c(fktp_2015_2016 = "FKP15", fktp_2017_2018 = "FKP14A", fktp_2019_2020 = "FKP14A",
                 fktp_2021 = "FKP14A", fktp_2022 = "FKP14A", fktp_2023 = "FKP14A", fktp_2024 = "FKP14A")
save_data(do.call(rbind, lapply(names(fktp_tables), function(tb) q(sprintf("
  SELECT '%1$s' AS source_table, left(date_kap::text, 4)::int AS yr,
         upper(left(trim(\"%2$s\"), 3)) AS icd3, count(*)::int AS n
  FROM reguler.%1$s WHERE upper(left(trim(\"%2$s\"), 3)) ~ '^I' GROUP BY 2, 3", tb, fktp_tables[[tb]])))),
  "fktp_icd3.rds")

# raw3 = first three characters before trimming (what a '^I..' test on FKL15A sees).
save_data(q("
  SELECT year, left(upper(\"FKL15A\"), 3) AS raw3, left(upper(trim(\"FKL15A\")), 3) AS icd3,
         count(*)::int AS n, sum(\"PSTV15\") AS w
  FROM reguler.fkrtl WHERE upper(\"FKL15A\") ~ '^I' GROUP BY 1, 2, 3"),
  "fkrtl_icd3.rds")

dbDisconnect(con)
files <- list.files(DATA, "\\.rds$", full.names = TRUE)
writeLines(c(paste("# Extract log,", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
             "| file | rows | MB | md5 |", "|---|---|---|---|",
             sprintf("| %s | %d | %.1f | %s |", basename(files), vapply(files, function(f) nrow(readRDS(f)), 1L),
                     file.size(files) / 1e6, tools::md5sum(files))),
           file.path(DATA, "EXTRACT_LOG.md"))
message("done")
