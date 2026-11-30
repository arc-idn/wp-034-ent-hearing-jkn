## ==========================================================================
## NCD-W-01  ENT disease and hearing loss in JKN claims: DATABASE STEP (raw rows only, no analytic decisions)
##
## Who runs it: an authorised person, once, with read access to the BPJS Kesehatan sample database (BPJS_DB_NAME).
## The report does NOT need it; the report renders from data/frozen/. What this step adds is the raw rows that
## the engine (R/sql_engine/01_engine_ent_hearing.R) used to clean and aggregate inside the database:
##   * pillar G of the report (comorbidity, Tables 48 and 49) is recomputed from data/raw/ent_fkrtl_claims.csv.gz as soon
##     as that file exists (the "three or more conditions" row and the share denominators are corrected by it);
##   * the other files are the rest of what a full R port (01_clean.R, 02_tables.R) needs; they are written now so
##     the database is read once.
##
## Run from the analysis/ folder (or from RStudio with the project open):
##     Sys.setenv(PGPASSWORD = "<ask the data steward>")    # in the console only; never in a file
##     source("R/00_extract.R")
## Connection: the BPJS Kesehatan sample database (BPJS_DB_NAME), host/port/user from BPJS_DB_HOST / BPJS_DB_PORT / BPJS_DB_USER (defaults
## the database host, $BPJS_DB_PORT, $BPJS_DB_USER). The password is read by the PostgreSQL client library from PGPASSWORD or ~/.pgpass;
## this script never reads, prints or stores it. Every statement is a SELECT: nothing is written to the database.
##
## Which rows: the engine's own case pids. A patient is a case when any hospital (FKRTL) claim 2015-2024 carries an
## ear code H60-H95 or a nose/throat code J30-J35 in FKL15A, FKL16, FKL17A, FKL18 or SDX, or an ENT-surgery INA-CBG
## string (the same two SQL fragments as the engine, copied below). All hospital claims of those patients are written,
## so cleaning decisions (which claim counts, which diagnosis field) stay in R.
##
## Writes (data/raw/, patient-level: stays in this folder, never goes to a Research Hub card):
##   ent_fkrtl_claims.csv.gz   all FKRTL claims 2015-2024 of the case pids, the columns the engine reads, with BOTH amount columns:
##                             fkl47 (claimed, what the hospital billed) and fkl48 (verified by BPJS Kesehatan); every cost figure
##                             of the report uses fkl48 (PI decision 7 Nov 2026), fkl47 stays for the claimed-against-verified table
##   ent_fktp_rows.csv.gz      FKTP rows 2015-2024 whose FKP15 is H60-H95 or J30-J35 (all pids, as the engine)
##   member_latest.csv.gz      one row per member: the latest member_year (the general-membership reference)
##   member_case_geo.csv.gz    member rows of the analytic pids with member and facility province/district
##   counts.csv                member_cohort and any_fkrtl_claim (cohort flow)
##   extract_log.csv           what was written, row counts, md5, the date
## Expected from the engine run of 5 September 2026 and the extract of 7 November 2026: 95,301 case pids and 2,181,794 FKRTL
## claims, of which 2,181,793 have fkl47 > 0 and the sum of fkl47 is 1,404,253,468,959 rupiah; 2,590,751 members; 976,214 members with
## any FKRTL claim. The step stops if the pids, the claims or the sum of fkl47 differ (set ARC_ALLOW_DRIFT=1 to continue after a
## data refresh and report the new counts to the PI). The claims file is large (about 2.2 million rows). The second run of
## 8 November 2026 only adds the fkl48 column; the whole script is re-run so that all files come from one read-only snapshot.
## ==========================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })

## ---- work from analysis/ whatever the working directory is -----------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!dir.exists(file.path(d, "data", "frozen")) || !dir.exists(file.path(d, "R"))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of NCD-W-01 (it holds data/, R/).")
    d <- p
  }
  d
})
setwd(ROOT)
RAW <- file.path("data", "raw"); dir.create(RAW, recursive = TRUE, showWarnings = FALSE)

## ---- connection: no password in the call; libpq takes PGPASSWORD or ~/.pgpass -------------------------------
con <- dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
q <- function(sql) dbGetQuery(con, sql)
## one read-only snapshot for the whole step: nothing can be written, and every file is read at the same instant
dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")

## ---- the case definition fragments, copied from the engine (R/sql_engine/01_engine_ent_hearing.R) ----------
ENT_DX_BOOL <- "(upper(\"FKL15A\") ~ '^H[6-9][0-9]' OR upper(\"FKL16\") ~ '^H[6-9][0-9]' OR upper(\"FKL17A\") ~ '^H[6-9][0-9]' OR upper(\"FKL18\") ~ '^H[6-9][0-9]' OR upper(\"SDX\") ~ '(^|[^A-Z])H[6-9][0-9]' OR upper(\"FKL15A\") ~ '^J3[0-5]' OR upper(\"FKL16\") ~ '^J3[0-5]' OR upper(\"FKL17A\") ~ '^J3[0-5]' OR upper(\"FKL18\") ~ '^J3[0-5]' OR upper(\"SDX\") ~ '(^|[^A-Z])J3[0-5]')"
SURG_CBG    <- "(upper(\"FKL19A\") ~ 'PROSEDUR TONSIL|ADENOID|PROSEDUR MASTOID|SINUS & MASTOID|MASTOID DAN SINUS|PROSEDUR PADA SINUS|PROSEDUR PADA TELINGA TENGAH|PROSEDUR BESAR PADA TELINGA')"
CASE_PIDS   <- paste0("SELECT DISTINCT (\"PSTV01\"::bigint)::text pid FROM reguler.fkrtl ",
                      "WHERE year BETWEEN 2015 AND 2024 AND (", ENT_DX_BOOL, " OR ", SURG_CBG, ")")

LOG <- data.frame(file = character(), rows = numeric(), md5 = character(), written = character())
save_gz <- function(df, name) {
  path <- file.path(RAW, name)
  con_gz <- gzfile(path, "w"); write.csv(df, con_gz, row.names = FALSE, na = ""); close(con_gz)
  LOG[nrow(LOG) + 1, ] <<- list(name, nrow(df), unname(tools::md5sum(path)), format(Sys.time(), "%Y-%m-%d %H:%M"))
  message(sprintf("wrote %s: %s rows", name, format(nrow(df), big.mark = ",")))
}

## ---- 1. all hospital claims of the case pids (raw columns; the engine's entrtl) ------------------------------------
message("1/5 hospital claims of the case pids")
claims <- q(paste0("WITH cs AS (", CASE_PIDS, ")
  SELECT (f.\"PSTV01\"::bigint)::text pid, f.year::int AS year,
    f.\"PSTV05\"::int sex, f.\"PSTV03\"::date birth, f.\"PSTV07\"::int kelas, f.\"PSTV08\"::int seg,
    f.\"PSTV09\"::int prov, f.\"PSTV10\"::int kab, f.\"PSTV15\"::numeric w, f.\"PSTV18\"::int dyear,
    f.\"FKL03\"::date adm_date, f.\"FKL04\"::date dis_date, f.\"FKL05\" fkl05, f.\"FKL06\" fkl06,
    f.\"FKL07\"::int fkl07, f.\"FKL09\"::int fkl09, f.\"FKL10\"::int fkl10, f.\"FKL11\"::int fkl11, f.\"FKL14\"::int fkl14,
    f.\"FKL15A\" fkl15a, f.\"FKL16\" fkl16, f.\"FKL17A\" fkl17a, f.\"FKL18\" fkl18, f.\"FKL19A\" fkl19a,
    f.\"FKL25\" fkl25, f.\"FKL26\" fkl26, f.\"FKL28\"::int fkl28, f.\"FKL47\"::numeric fkl47, f.\"FKL48\"::numeric fkl48,
    f.\"SDX\" sdx, f.\"FKP02\" fkp02
  FROM reguler.fkrtl f JOIN cs ON (f.\"PSTV01\"::bigint)::text = cs.pid
  WHERE f.year BETWEEN 2015 AND 2024
  ORDER BY pid, year, adm_date"))
n_case <- length(unique(claims$pid)); n_rows <- nrow(claims)
sum47 <- sum(claims$fkl47, na.rm = TRUE)
message(sprintf("   %s case pids, %s claims (engine run of 5 Sep 2026: 95,301 and 2,181,794)",
                format(n_case, big.mark = ","), format(n_rows, big.mark = ",")))
message(sprintf("   fkl47 > 0 on %s claims, sum %s (expected 2,181,793 and 1,404,253,468,959); fkl48 > 0 on %s claims, sum %s, missing on %s",
                format(sum(claims$fkl47 > 0, na.rm = TRUE), big.mark = ","), format(sum47, big.mark = ",", scientific = FALSE),
                format(sum(claims$fkl48 > 0, na.rm = TRUE), big.mark = ","), format(sum(claims$fkl48, na.rm = TRUE), big.mark = ",", scientific = FALSE),
                format(sum(is.na(claims$fkl48)), big.mark = ",")))
if ((n_case != 95301 || n_rows != 2181794 || sum47 != 1404253468959) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
  stop("Counts differ from the engine run of 5 Sep 2026 (", n_case, " pids, ", n_rows, " claims, sum fkl47 ", sum47, "). ",
       "Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")
save_gz(claims, "ent_fkrtl_claims.csv.gz"); rm(claims)

## ---- 2. primary-care rows with an ENT diagnosis (the engine's fktp_union) --------------------------------------
message("2/5 primary-care rows (FKTP)")
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
fktp_sel <- function(tab) sprintf(
  "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
     \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab,
     date_kap::date date_kap, upper(left(trim(\"FKP15\"),3)) fkp15
   FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
     AND upper(left(trim(\"FKP15\"),3)) ~ '^H[6-9][0-9]|^J3[0-5]'", tab)
FKTP_UNION <- paste(vapply(fktp_tabs, fktp_sel, ""), collapse = "\n  UNION ALL\n  ")
fktp <- q(FKTP_UNION)
save_gz(fktp[order(fktp$pid, fktp$date_kap), ], "ent_fktp_rows.csv.gz"); rm(fktp)

## ---- 3. the general-membership reference (latest member_year of every member) -------------------------------------
message("3/5 members, latest member_year")
mem <- q("SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid, member_year,
    \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
    \"PSTV03\"::date birth
  FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
save_gz(mem, "member_latest.csv.gz"); rm(mem)

## ---- 4. member rows of the analytic pids: member province/district and facility province/district ----------------
message("4/5 member and facility geography of the analytic pids")
geo <- q(paste0("WITH ids AS (SELECT pid FROM (", CASE_PIDS, ") a UNION SELECT pid FROM (", FKTP_UNION, ") b)
  SELECT (m.\"PSTV01\"::bigint)::text pid, m.member_year, m.\"PSTV09\"::int prov, m.\"PSTV10\"::int kab,
    m.\"PSTV13\"::int fkp_prov, m.\"PSTV14\"::int fkp_kab
  FROM reguler.member m JOIN ids ON (m.\"PSTV01\"::bigint)::text = ids.pid
  ORDER BY pid, member_year"))
save_gz(geo, "member_case_geo.csv.gz"); rm(geo)

## ---- 5. cohort-flow counts -------------------------------------------------------------------------------
message("5/5 counts")
cnt <- q("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim")
cnt[] <- lapply(cnt, as.numeric)
write.csv(cnt, file.path(RAW, "counts.csv"), row.names = FALSE)
message(sprintf("   members %s, with any FKRTL claim %s (engine run: 2,590,751 and 976,214)",
                format(cnt$member_cohort, big.mark = ","), format(cnt$any_fkrtl_claim, big.mark = ",")))

write.csv(LOG, file.path(RAW, "extract_log.csv"), row.names = FALSE)
dbExecute(con, "COMMIT")
dbDisconnect(con)
message("Done. Re-render analysis/report_ent_hearing_EN.qmd: pillar G and every cost table are now recomputed from data/raw/ (cost on fkl48).")
