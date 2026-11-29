## ============================================================================
## INF-E-01  STEP 0: EXTRACT (database -> analysis/data/)       the analysis server only
##
## Copies the raw rows this analysis needs out of the BPJS Kesehatan sample database (BPJS_DB_NAME)
## (schema `reguler`, the ~1% household sample of BPJS Kesehatan) into
## analysis/data/. Nothing here decides who is a pneumonia patient, how a patient
## is counted or what a cost is: those decisions live in 01_clean.R and
## 02_tables.R, which run from the files below without the database.
## Run this again only when the source database changes.
##
##   Rscript analysis/R/00_extract.R
##   Password: libpq reads ~/.pgpass or the PGPASSWORD variable (never written here).
##
## Files written (raw columns keep their BPJS names):
##   fkrtl_pn_claims.rds   EVERY FKRTL claim 2015-2024 of every person who has J12-J18 or J20-J22
##                         anywhere in FKL15A, FKL16, FKL17A, FKL18 or SDX (a wide net
##                         around the case definition, so the definition can be changed)
##   fktp_pn_claims.rds    FKTP claims (all 7 FKTP tables) whose FKP15 contains J12-J18 or J20-J22
##   member_pn.rds         every membership row of the people in the two files above
##   member_latest.rds     JKN members (latest record per person), counted and weighted by
##                         segment x province x sex x class x age in 2024
##   ref_counts.rds        two counts over the whole sample (members, people with any FKRTL claim)
## The person ID is a large integer stored as double; it is carried as text so no digit is lost.
## ============================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, showWarnings = FALSE)
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
q <- function(sql) dbGetQuery(con, sql)
save_data <- function(x, name) { saveRDS(x, file.path(DATA, name)); message(sprintf("%-22s %9d rows", name, nrow(x))); invisible(x) }

# People with J12-J18 / J20-J22 on any FKRTL claim 2015-2024 (wide net: the code anywhere in the diagnosis text).
dbExecute(con, "
  CREATE TEMP TABLE pn_people AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text AS pid FROM reguler.fkrtl
  WHERE year BETWEEN 2015 AND 2024
    AND upper(concat_ws(' ', \"FKL15A\", \"FKL16\", \"FKL17A\", \"FKL18\", \"SDX\")) ~ 'J1[2-8]|J2[0-2]'")
fktp_tables <- q("SELECT table_name FROM information_schema.tables
                  WHERE table_schema = 'reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name

save_data(q("
  SELECT (f.\"PSTV01\"::bigint)::text AS \"PSTV01\", f.\"PSTV15\", f.\"PSTV05\", f.\"PSTV03\", f.\"PSTV08\", f.\"PSTV07\",
         f.\"PSTV09\", f.\"PSTV10\", f.\"PSTV18\", f.year,
         f.\"FKL03\", f.\"FKL04\", f.\"FKL05\", f.\"FKL06\", f.\"FKL07\", f.\"FKL09\", f.\"FKL10\", f.\"FKL11\", f.\"FKL14\",
         f.\"FKL15A\", f.\"FKL16\", f.\"FKL17A\", f.\"FKL18\", f.\"SDX\", f.\"FKL19A\", f.\"FKL23\",
         f.\"FKL25\", f.\"FKL26\", f.\"FKL28\", f.\"FKL48\", f.\"FKP02\"
  FROM reguler.fkrtl f JOIN pn_people p ON (f.\"PSTV01\"::bigint)::text = p.pid
  WHERE f.year BETWEEN 2015 AND 2024"),
  "fkrtl_pn_claims.rds")

fktp <- do.call(rbind, lapply(fktp_tables, function(tb) q(sprintf("
  SELECT '%1$s' AS source_table, (\"PSTV01\"::bigint)::text AS \"PSTV01\", \"PSTV15\", \"PSTV05\", \"PSTV03\", \"PSTV08\",
         \"PSTV07\", \"PSTV09\", \"PSTV10\", date_kap, \"FKP15\"
  FROM reguler.%1$s WHERE upper(\"FKP15\") ~ 'J1[2-8]|J2[0-2]'", tb))))
save_data(fktp, "fktp_pn_claims.rds")

people <- unique(c(readRDS(file.path(DATA, "fkrtl_pn_claims.rds"))$PSTV01, fktp$PSTV01))
dbWriteTable(con, "pn_all", data.frame(pid = people), temporary = TRUE)
save_data(q("
  SELECT (m.\"PSTV01\"::bigint)::text AS \"PSTV01\", m.member_year, m.\"PSTV09\", m.\"PSTV10\", m.\"PSTV13\", m.\"PSTV14\"
  FROM reguler.member m JOIN pn_all p ON (m.\"PSTV01\"::bigint)::text = p.pid"),
  "member_pn.rds")

# Reference population: one record per person (the latest membership year), age in 2024.
save_data(q("
  SELECT seg, prov, sex, kelas, age, count(*)::int AS n, sum(w) AS w
  FROM (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text)
          \"PSTV08\"::int seg, \"PSTV09\"::int prov, \"PSTV05\"::int sex, \"PSTV07\"::int kelas,
          (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age, \"PSTV15\"::numeric w
        FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) z
  GROUP BY 1, 2, 3, 4, 5"),
  "member_latest.rds")

save_data(q("
  SELECT (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member)::float8 AS member_cohort,
         (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl)::float8 AS any_fkrtl_claim"),
  "ref_counts.rds")

dbDisconnect(con)
files <- list.files(DATA, "\\.rds$", full.names = TRUE)
writeLines(c(paste("# Extract log,", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
             "| file | rows | MB | md5 |", "|---|---|---|---|",
             sprintf("| %s | %d | %.1f | %s |", basename(files), vapply(files, function(f) nrow(readRDS(f)), 1L),
                     file.size(files) / 1e6, tools::md5sum(files))),
           file.path(DATA, "EXTRACT_LOG.md"))
message("done")
