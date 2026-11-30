## ==========================================================================
## Ear, Nose, Throat Disorders and Hearing Loss in Indonesia's National Health
## Insurance (JKN), 2015-2024
## ENGINE: build on schema `reguler` (true 1% household sample -> unbiased trends
## + population rates). Case universe = any ENT dx: Ear H60-H95 + Nose/throat
## J30-J35 (any dx field + SDX), 2015-2024. Theme procedure layer = ENT surgery
## (tonsillectomy/adenoidectomy + ear/mastoid + sinus surgery), identified via
## INA-CBG (FKL19A 'PROSEDUR TONSIL & ADENOID' / 'PROSEDUR MASTOID DAN SINUS' /
## 'PROSEDUR PADA TELINGA TENGAH' / 'PROSEDUR BESAR PADA TELINGA'). Weighted PSTV15.
## Cloned from the Cataract Eye engine (cataract surgery -> ENT surgery analogue).
## Read references/bpjs_codebook.md for field gotchas (FKL15A vs FKL16, casts,
##   comorbidity=FKL15A+SDX, integer64+bit64, na.rm, save A$pt last).
## GOTCHA: FKL15A is ENTIRELY NULL in 2015-2016 -> dx lives in FKL16 (verified);
##   the COALESCE/scan of FKL16 preserves those 2 years. INA-CBG (FKL19A) is
##   NUMERIC pre-2017, DESCRIPTIVE from 2017 -> surgery series starts 2017.
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
# Run from the analysis/ folder:  Rscript R/sql_engine/01_engine_ent_hearing.R
#   writes data/frozen/ent_hearing_jkn_aggregates.rds (what the report reads) and the same bundle at
#   analysis/ent_hearing_jkn_aggregates.rds (the path paper-build/build_numbers_tables.R reads).
# The password is read from the environment only (PGPASSWORD) or ~/.pgpass, never from a file.
OUT <- "."; dir.create("data/frozen", recursive=TRUE, showWarnings=FALSE)
dir.create("outputs", showWarnings=FALSE)
LOG <- file.path(OUT,"outputs","engine.log")
if (!nzchar(Sys.getenv("BPJS_DB_PASSWORD")) && !file.exists(file.path(Sys.getenv("HOME"), ".pgpass"))) stop("Set PGPASSWORD in the environment first (never write it in a file).")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))   # environment only (or ~/.pgpass), never in a file
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- SQL fragments (SWAP POINTS) -------------------------------------------
## ENT active set = Ear chapter H60-H95 (regex ^H[6-9][0-9]; H96-99 do not exist)
## + Nose/throat J30-J35 (regex ^J3[0-5]). Scan FKL15A/16/17A/18/SDX (FKL15A is
## null 2015-2016 so FKL16 is essential). 3-char on primary dx, prefix on SDX.
nc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '^H[6-9][0-9]|^J3[0-5]' THEN upper(left(trim(%s),3)) END", col, col)
ENT_DX_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from 'H[6-9][0-9]'), substring(upper(\"SDX\") from 'J3[0-5]'))",
                        nc('"FKL15A"'), nc('"FKL17A"'), nc('"FKL16"'), nc('"FKL18"'))
ENT_DX_BOOL  <- "(upper(\"FKL15A\") ~ '^H[6-9][0-9]' OR upper(\"FKL16\") ~ '^H[6-9][0-9]' OR upper(\"FKL17A\") ~ '^H[6-9][0-9]' OR upper(\"FKL18\") ~ '^H[6-9][0-9]' OR upper(\"SDX\") ~ '(^|[^A-Z])H[6-9][0-9]' OR upper(\"FKL15A\") ~ '^J3[0-5]' OR upper(\"FKL16\") ~ '^J3[0-5]' OR upper(\"FKL17A\") ~ '^J3[0-5]' OR upper(\"FKL18\") ~ '^J3[0-5]' OR upper(\"SDX\") ~ '(^|[^A-Z])J3[0-5]')"
## ENT SURGERY universe (INA-CBG centric; surgery coded via CBG, not a dx). Verified
## surgical CBG families (exclude the diagnostic/test/lain-lain outpatient catch-alls):
## tonsillectomy/adenoidectomy, mastoid+sinus surgery, middle-ear surgery, major ENT.
SURG_CBG  <- "(upper(\"FKL19A\") ~ 'PROSEDUR TONSIL|ADENOID|PROSEDUR MASTOID|SINUS & MASTOID|MASTOID DAN SINUS|PROSEDUR PADA SINUS|PROSEDUR PADA TELINGA TENGAH|PROSEDUR BESAR PADA TELINGA')"
## day-case (FKL10=1) vs inpatient (FKL10=2) for a surgery claim
DAYCASE_SQL <- "(\"FKL10\"=1)"
## surgery subtype from CBG string (order: ear/mastoid before sinus since 'MASTOID
## DAN SINUS' carries both; classify combined as ear/mastoid).
SURGTYPE <- "CASE
   WHEN upper(\"FKL19A\") ~ 'TONSIL|ADENOID' THEN 'Tonsilektomi/Adenoidektomi'
   WHEN upper(\"FKL19A\") ~ 'MASTOID|TELINGA TENGAH' THEN 'Bedah Telinga/Mastoid'
   WHEN upper(\"FKL19A\") ~ 'SINUS' THEN 'Bedah Sinus/Hidung'
   WHEN upper(\"FKL19A\") ~ 'BESAR PADA TELINGA' THEN 'Bedah THT Besar (lain)'
   ELSE NULL END"
## surgery complexity tier from CBG string
SURGTIER <- "CASE
   WHEN upper(\"FKL19A\") ~ 'BESAR' THEN 'Berat/Besar'
   WHEN upper(\"FKL19A\") ~ 'SEDANG' THEN 'Sedang'
   WHEN upper(\"FKL19A\") ~ 'RINGAN' THEN 'Ringan'
   ELSE NULL END"
## diagnostic subgroup (grank per the theme spec):
## 1 Otitis media & middle ear H65-H75; 2 Hearing loss H90/H91; 3 Vertigo/inner ear
## H80-H83; 4 Tonsil/adenoid J35; 5 Sinusitis/rhinitis J30-J32; 6 Other ENT.
grank <- function(code) sprintf("CASE WHEN %1$s ~ '^H(6[5-9]|7[0-5])' THEN 1
   WHEN %1$s IN ('H90','H91') THEN 2 WHEN %1$s ~ '^H8[0-3]' THEN 3
   WHEN %1$s = 'J35' THEN 4 WHEN %1$s ~ '^J3[0-2]' THEN 5
   WHEN %1$s ~ '^H[6-9][0-9]|^J3[0-5]' THEN 6 ELSE 9 END", code)
RANK_LAB <- c("Otitis Media & Telinga Tengah (H65-H75)","Gangguan Pendengaran (H90/H91)",
              "Vertigo & Telinga Dalam (H80-H83)","Tonsil & Adenoid (J35)",
              "Sinusitis & Rinitis (J30-J32)","Penyakit THT Lain (H60-62/H92-95/J33-34)")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=6, RANK_LAB[r], "Penyakit THT Lain (H60-62/H92-95/J33-34)")

## visit typology
VTYPE <- sprintf("CASE
   WHEN %s THEN 'Operasi THT (episode bedah)'
   WHEN %s THEN 'Rawat penyakit THT (diagnosis)'
   ELSE 'Lainnya (kontak peserta THT)' END", SURG_CBG, ENT_DX_BOOL)
## "strict" ENT encounter (seen FOR an ENT disease or ENT surgery) for LOS/quality
ENT_STRICT <- sprintf("(%s OR %s)", ENT_DX_BOOL, SURG_CBG)

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ===========================================================================
## Define case pids: scan reguler.fkrtl once, materialize the ENT/ENT-surgery
## visit universe into a TEMP table `mh` (restricted to the case pid set).
## ===========================================================================
lg("define case pids (reguler.fkrtl scan)")
ex("DROP TABLE IF EXISTS entpid")
ex(sprintf("CREATE TEMP TABLE entpid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND (%s OR %s)", ENT_DX_BOOL, SURG_CBG))
ex("CREATE INDEX ON entpid(pid)"); ex("ANALYZE entpid")
ncase <- as.numeric(q("SELECT count(*) n FROM entpid")$n); lg("case pids:", ncase)

## materialize all FKRTL claims of case pids (fast per-patient pillars)
lg("materialize entrtl (all fkrtl claims of cases)")
ex("DROP TABLE IF EXISTS entrtl")
ex("CREATE TEMP TABLE entrtl AS SELECT f.* FROM reguler.fkrtl f JOIN entpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON entrtl((\"PSTV01\"::bigint))"); ex("ANALYZE entrtl")

## discover FKTP partitions for reguler (7)
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
## FKTP ENT case rows (FKP15 dx H60-H95 or J30-J35) for case pids
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr, 'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::numeric cost_claimed, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) code, 'FKTP: layanan primer' vtype, true ent_strict, false surg,
    false daycase, NULL::text surgtype, NULL::text surgtier
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND upper(left(trim(\"FKP15\"),3)) ~ '^H[6-9][0-9]|^J3[0-5]'", fktp_tabs), collapse="\n  UNION ALL\n  ")

lg("build temp mh")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, 'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost,
    CASE WHEN \"FKL47\">0 THEN \"FKL47\"::numeric END cost_claimed, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
    %s code, %s vtype, %s ent_strict, %s surg, (%s AND %s) daycase, %s surgtype, %s surgtier
  FROM entrtl WHERE %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  ENT_DX_FKRTL, VTYPE, ENT_STRICT, SURG_CBG, SURG_CBG, DAYCASE_SQL, SURGTYPE, SURGTIER,
  sprintf("(%s OR %s)", ENT_DX_BOOL, SURG_CBG), fktp_union, grank("code")))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", nmh$n, " distinct pid:", nmh$p)
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien THT = >=1 klaim ICD-10 telinga H60-H95 ATAU hidung/tenggorok J30-J35 (FKL15A/16/17A/18/SDX), 2015-2024. FKL15A kosong 2015-2016 sehingga FKL16 dipindai untuk mempertahankan 2 tahun itu. FKTP: FKP15 H60-H95 / J30-J35.",
  surg_def="Operasi THT dideteksi via INA-CBG FKL19A (tonsilektomi/adenoidektomi 'PROSEDUR TONSIL & ADENOID', bedah telinga/mastoid 'PROSEDUR MASTOID DAN SINUS'/'PROSEDUR PADA TELINGA TENGAH', bedah sinus, bedah THT besar), BUKAN diagnosis. Rangkaian bedah mulai 2017 (INA-CBG numerik pra-2017).",
  excl_def="Alat bantu dengar & implan koklea BUKAN kode klaim JKN fee-for-service -> celah yang tak terlihat di klaim (disebut eksplisit sebagai gap, bukan dihitung).",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh WHERE %s) ent_dx_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE surg) surg_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_ent_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort",
  "ent_strict AND src='FKRTL' AND code IS NOT NULL"))

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  count(*) FILTER (WHERE surg) n_surg_claims,
  bool_or(surg) any_surg, bool_or(surg AND daycase) any_daycase,
  bool_or(surg AND lvl='fkrtl_inp') any_inp_surg,
  bool_or(surg AND surgtype='Tonsilektomi/Adenoidektomi') any_tonsil,
  bool_or(surg AND surgtype='Bedah Telinga/Mastoid') any_earsurg,
  sum(cost) total_cost, sum(cost) FILTER (WHERE surg) surg_cost, min(grank) primary_rank
  FROM mh GROUP BY pid")
lg("patients:", nrow(pt))
pt <- pt |> mutate(across(c(any_surg,any_daycase,any_inp_surg,any_tonsil,any_earsurg), ~coalesce(.x, FALSE)),
  n_surg_claims=coalesce(n_surg_claims,0L))
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,17,39,59,Inf),labels=c("<18","18-39","40-59",">=60")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  surg_path=case_when(any_daycase & any_inp_surg~"Operasi (rawat jalan + inap)",
                      any_daycase~"Operasi rawat jalan (day-case)",
                      any_inp_surg~"Operasi rawat inap", TRUE~"Tanpa operasi THT"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0)
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
lg("A prev/inc/geo")
A$prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr, min(grank) grank FROM mh GROUP BY pid, yr)
  SELECT yr, grank, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,grank ORDER BY yr,grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
## per-subgroup prevalence by year (for the leading subgroups)
A$subgrp_year <- A$prev_year |> group_by(grp,yr) |> summarise(wt_pts=sum(wt_pts),.groups="drop")
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))
## stable cohort (debias accrual)
A$stable_prev <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid),
  st AS (SELECT pid FROM fl WHERE fy<=2016 AND ly>=2023),
  py AS (SELECT m.pid,m.yr,max(m.w) w FROM mh m JOIN st USING(pid) GROUP BY m.pid,m.yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM py GROUP BY yr ORDER BY yr")
A$stable_n <- as.numeric(q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid)
  SELECT count(*) n FROM fl WHERE fy<=2016 AND ly>=2023")$n)

## ===========================================================================
## THEME-SPECIFIC: ENT surgery (volume/rate, subtype mix, day-case, LOS, waiting)
## ===========================================================================
lg("Theme: ENT surgery indicators")
## an ENT-surgery EPISODE = one distinct surgery date per patient
A$surg_vol_year <- q(sprintf("WITH e AS (SELECT pid, d, max(w) w FROM mh WHERE %s AND d IS NOT NULL GROUP BY pid, d)
  SELECT EXTRACT(YEAR FROM d)::int yr, count(*) raw_episodes, round(sum(w)) wt_episodes,
   count(DISTINCT pid) raw_pts, round(sum(w)) wt_pts
  FROM e GROUP BY 1 ORDER BY 1","surg"))
## incident surgery patients (first ENT surgery) per year
A$surg_incidence <- q("WITH fs AS (SELECT pid, max(w) w, min(yr) fy FROM mh WHERE surg GROUP BY pid)
  SELECT fy yr, count(*) raw_new, round(sum(w)) wt_new FROM fs WHERE fy>=2016 GROUP BY fy ORDER BY fy")
## surgery subtype mix (tonsil/adenoid vs ear/mastoid vs sinus vs major)
A$surgtype_mix <- q("SELECT surgtype, count(*) raw, round(sum(w)) wt FROM mh WHERE surg AND surgtype IS NOT NULL
   GROUP BY 1 ORDER BY wt DESC") |> mutate(pct=round(100*raw/sum(raw),1))
## surgery subtype volume by year (leading subtypes)
A$surgtype_year <- q("SELECT EXTRACT(YEAR FROM d)::int yr, surgtype, count(DISTINCT (pid||d::text)) raw_ep, round(sum(w)) wt_ep
   FROM mh WHERE surg AND surgtype IS NOT NULL AND d IS NOT NULL GROUP BY 1,2 ORDER BY 1,2")
## day-case vs inpatient share for ENT surgery, by year
A$daycase_year <- q(sprintf("SELECT yr, count(*) FILTER (WHERE daycase) raw_daycase,
   count(*) FILTER (WHERE %s AND NOT daycase) raw_inpat, count(*) FILTER (WHERE %s) raw_surg_claims,
   round(100.0*count(*) FILTER (WHERE daycase)/NULLIF(count(*) FILTER (WHERE %s),0),1) pct_daycase
   FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr","surg","surg","surg"))
## surgery complexity tier mix
A$surg_tier <- q("SELECT surgtier, count(*) raw, round(sum(w)) wt FROM mh WHERE surg AND surgtier IS NOT NULL
   GROUP BY 1 ORDER BY wt DESC") |> mutate(pct=round(100*raw/sum(raw),1))
## LOS for INPATIENT ENT surgery
A$surg_los <- q(sprintf("SELECT count(*) n_inp, round(avg(los)::numeric,1) mean_los,
   percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
   percentile_cont(0.9) WITHIN GROUP (ORDER BY los) p90_los
   FROM (SELECT (dis-d) los FROM mh WHERE %s AND lvl='fkrtl_inp' AND dis IS NOT NULL AND d IS NOT NULL
         AND (dis-d) BETWEEN 0 AND 60) z","surg"))
## tonsil/adenoid dx (J35) -> first tonsillectomy time (waiting / appropriateness proxy)
A$dx_to_surgery <- q("WITH cx AS (SELECT pid, min(d) FILTER (WHERE grank=4) tons_first FROM mh GROUP BY pid),
   sx AS (SELECT pid, min(d) FILTER (WHERE surg AND surgtype='Tonsilektomi/Adenoidektomi') surg_first FROM mh GROUP BY pid)
   SELECT count(*) n_tonsil_dx, count(*) FILTER (WHERE surg_first IS NOT NULL) n_operated,
     round(100.0*count(*) FILTER (WHERE surg_first IS NOT NULL)/count(*),1) pct_operated,
     round(percentile_cont(0.5) WITHIN GROUP (ORDER BY (surg_first-tons_first))
        FILTER (WHERE surg_first IS NOT NULL AND surg_first>=tons_first)) median_days_dx_to_surg
   FROM cx LEFT JOIN sx USING(pid) WHERE tons_first IS NOT NULL")

## ===========================================================================
## THEME-SPECIFIC: otitis -> CSOM pathway; hearing loss; vertigo
## ===========================================================================
lg("Theme: otitis/CSOM, hearing loss, vertigo")
## Otitis (H65-H67) pediatric share + CSOM (chronic suppurative otitis media H66.1-3)
A$otitis_peds <- q("WITH o AS (SELECT (f.\"PSTV01\"::bigint)::text pid, max(f.\"PSTV15\") w,
    min(f.year - EXTRACT(YEAR FROM f.\"PSTV03\"::date)) age0
    FROM entrtl f WHERE f.year BETWEEN 2015 AND 2024
      AND (upper(f.\"FKL15A\") ~ '^H6[567]' OR upper(f.\"FKL16\") ~ '^H6[567]' OR upper(f.\"SDX\") ~ '(^|[^A-Z])H6[567]') GROUP BY 1)
  SELECT count(*) n_otitis, count(*) FILTER (WHERE age0 BETWEEN 0 AND 14) n_peds,
    round(100.0*count(*) FILTER (WHERE age0 BETWEEN 0 AND 14)/count(*),1) pct_peds,
    round(sum(w)) wt_otitis FROM o WHERE age0 BETWEEN 0 AND 110")
## CSOM (H66.1/2/3 chronic suppurative) vs acute/unspecified otitis media (H66.x)
A$csom <- q("WITH om AS (SELECT (f.\"PSTV01\"::bigint)::text pid, max(f.\"PSTV15\") w,
    bool_or(upper(left(trim(f.\"FKL16\"),4)) IN ('H661','H662','H663')) csom,
    bool_or(upper(left(trim(f.\"FKL16\"),3))='H66') anyom
    FROM entrtl f WHERE f.year BETWEEN 2015 AND 2024 AND upper(left(trim(f.\"FKL16\"),3))='H66' GROUP BY 1)
  SELECT count(*) FILTER (WHERE anyom) n_om, count(*) FILTER (WHERE csom) n_csom,
    round(sum(w) FILTER (WHERE csom)) wt_csom,
    round(100.0*count(*) FILTER (WHERE csom)/NULLIF(count(*) FILTER (WHERE anyom),0),1) pct_csom_of_om FROM om")
## Hearing loss (H90/H91) served by year (frame vs GBD YLD; devices not codable)
A$hearing_year <- q("WITH vr AS (SELECT pid, max(w) w, yr FROM mh WHERE grank=2 GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr")
A$hearing_age <- q("WITH h AS (SELECT pid, max(w) w,
    min(yr - EXTRACT(YEAR FROM birth)) age0 FROM mh WHERE grank=2 GROUP BY pid)
  SELECT CASE WHEN age0<18 THEN '<18' WHEN age0<40 THEN '18-39' WHEN age0<60 THEN '40-59' ELSE '>=60' END age_kat,
    count(*) raw_pts, round(sum(w)) wt_pts FROM h WHERE age0 BETWEEN 0 AND 110 GROUP BY 1 ORDER BY 1")
## Vertigo / dysequilibrium (H81/H82/H83) served by year
A$vertigo_year <- q("WITH vr AS (SELECT pid, max(w) w, yr FROM mh WHERE grank=3 GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr")

## ---- PILLAR B: FKTP ---------------------------------------------------------
lg("B FKTP")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM mh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND ent_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND ent_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM entrtl WHERE year BETWEEN 2015 AND 2024 GROUP BY yr ORDER BY yr")
A$referrer_type <- q("SELECT \"FKL28\"::int code, count(*) raw FROM entrtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC") |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM entrtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98")

## ---- PILLAR E: member <-> facility geography -------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL GROUP BY 1 HAVING count(*)>=50")

## ---- PILLAR F: process / outcome / mortality -------------------------------
lg("F outcome/mortality")
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear,wt=w,name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear")
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct=round(100*sum(!is.na(pt$dyear))/nrow(pt),2))
## in-hospital CFR by setting (inpatient) - procedural-safety signal (low expected)
A$cfr_inp <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),3) cfr_pct FROM mh WHERE lvl='fkrtl_inp' AND ent_strict")
## continuity: median interval between successive ENT FKRTL visits (follow-up proxy)
A$visit_gap <- q("WITH g AS (SELECT pid, d - lag(d) OVER (PARTITION BY pid ORDER BY d) gap
     FROM mh WHERE src='FKRTL' AND d IS NOT NULL)
  SELECT count(*) n_gaps, round(percentile_cont(0.5) WITHIN GROUP (ORDER BY gap)) median_gap,
   round(100.0*count(*) FILTER(WHERE gap>365)/count(*),1) pct_gap_gt365 FROM g WHERE gap IS NOT NULL AND gap>0")

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
lg("G comorbidity")
N_ENT <- nrow(pt); A$n_ent_pts <- N_ENT
## CORRECTION 7 Nov 2026 (rebuild): the conditions below are scanned in `entrtl`, the hospital (FKRTL) claims of the case
## patients, so the share of patients carrying a condition has to be taken over THOSE patients (N_HOSP), not over all
## N_ENT patients (which also holds the primary-care-only patients whose hospital claims were never scanned).
N_HOSP <- as.numeric(q("SELECT count(DISTINCT (f.\"PSTV01\"::bigint)::text) n FROM entrtl f
  JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid WHERE f.year BETWEEN 2015 AND 2024")$n)
A$n_hosp_pts <- N_HOSP
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s dm, %s ht, %s uri, %s asthma, %s allergy, %s ihd, %s stroke, %s tb
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM entrtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN mhpid p USING (pid)",
   cmd('E1[0-4]'),cmd('I1[0-5]'),cmd('J0[0-6]'),cmd('J4[56]'),cmd('J30'),cmd('I2[0-5]'),cmd('I6'),cmd('A1[5-9]'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, dm="Diabetes (E10-14)", ht="Hipertensi (I10-15)",
    uri="ISPA Akut (J00-06)", asthma="Asma (J45-46)", allergy="Rinitis Alergi (J30)",
    ihd="Penyakit Jantung Iskemik (I20-25)", stroke="Stroke (I60-69)", tb="Tuberkulosis (A15-19)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_HOSP,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
A$comorbid_count <- q("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   COALESCE(max((f.\"FKL15A\" ~ '^E1[0-4]' OR f.\"SDX\" ~ '(^|[^A-Z])E1[0-4]')::int),0)+
   COALESCE(max((f.\"FKL15A\" ~ '^I1[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I1[0-5]')::int),0)+
   COALESCE(max((f.\"FKL15A\" ~ '^J4[56]' OR f.\"SDX\" ~ '(^|[^A-Z])J4[56]')::int),0)+
   COALESCE(max((f.\"FKL15A\" ~ '^J30' OR f.\"SDX\" ~ '(^|[^A-Z])J30')::int),0)+
   COALESCE(max((f.\"FKL15A\" ~ '^J0[0-6]' OR f.\"SDX\" ~ '(^|[^A-Z])J0[0-6]')::int),0) ncc
  FROM entrtl f JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  -- CORRECTION 7 Nov 2026: each term above is COALESCEd to 0. A claim whose diagnosis fields are all empty makes the
  -- test NULL, the sum of the five terms became NULL, and the CASE below filed that patient under '3+'.
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1") |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))

## ---- PILLAR H: economics ----------------------------------------------------
## 8 Nov 2026 (PI decision 7 Nov): "cost" is the VERIFIED amount FKL48 (it was FKL47, the CLAIMED amount, up to the run of
## 5 Sep 2026). "cost_claimed" keeps FKL47 only for the claimed-against-verified table cost_claimed_year. Not run: the report
## computes the same tables in R from the raw claims (R/cost_from_claims.R), which reproduced this SQL's FKL47 tables exactly.
lg("H economics")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_claimed_year <- q("SELECT yr, count(*) n_claims, round(sum(cost_claimed*w)/1e9,1) total_bil_idr
  FROM mh WHERE src='FKRTL' AND cost_claimed IS NOT NULL GROUP BY yr ORDER BY yr")
A$surg_cost_year <- q("SELECT yr, round(sum(cost*w) FILTER(WHERE surg)/1e9,1) surg_bil,
  round(sum(cost*w)/1e9,1) all_ent_bil, count(*) FILTER(WHERE surg) n_surg_claims
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_setting <- q("SELECT CASE WHEN surg AND daycase THEN 'Operasi THT (day-case/RJ)'
   WHEN surg THEN 'Operasi THT (rawat inap)'
   WHEN lvl='fkrtl_inp' THEN 'Rawat inap THT (non-operasi)' ELSE 'Rawat jalan THT (non-operasi)' END kategori,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
## cost per ENT-surgery episode per year
A$surg_cost_per_ep <- q(sprintf("WITH e AS (SELECT pid, d, sum(cost) c FROM mh WHERE %s AND cost IS NOT NULL AND d IS NOT NULL GROUP BY pid,d)
   SELECT EXTRACT(YEAR FROM d)::int yr, count(*) n_episodes, round(avg(c)) mean_cost_per_ep,
    percentile_cont(0.5) WITHIN GROUP (ORDER BY c) median_cost_per_ep
   FROM e GROUP BY 1 ORDER BY 1","surg"))
## Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
A$surg_cost_total_bil <- round(sum(pt$surg_cost*pt$w,na.rm=TRUE)/1e9,1)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop) ====
## ===========================================================================
lg("Table 1 + General Pop genm")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18-39' WHEN age<60 THEN '40-59' ELSE '>=60' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
o  <- col_long(pt,TRUE)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp),TRUE)  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop ==========================
## ===========================================================================
lg("I equity")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, ent_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(ent_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
ent_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="ent_wt")
A$ses_gradient <- ent_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(ent_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
## ENT-SURGERY served-rate by segment (the elective, equity-sensitive service)
surg_seg <- pt |> filter(seg %in% 1:5, any_surg) |> count(seg, wt=w, name="surg_wt")
A$ses_gradient_surg <- surg_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per100k=round(surg_wt/genpop_wt*1e5,1)) |> arrange(desc(rate_per100k))
## ENT-SURGERY served-rate per province (surgery-access map / deserts)
surg_prov <- pt |> filter(any_surg) |> count(prov, wt=w, name="surg_wt")
A$surg_rate_prov <- surg_prov |> left_join(prov_lu, by="prov") |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(surg_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(ent_wt=sum(ent_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per100k=round(ent_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))

## ---- save A$pt LAST (after island col + all derived cols) ------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"data","frozen","ent_hearing_jkn_aggregates.rds"))
saveRDS(A, file.path(OUT,"ent_hearing_jkn_aggregates.rds"))   # legacy path, read by paper-build/build_numbers_tables.R
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$strata_patient)
cat("surgery volume/yr:\n"); print(A$surg_vol_year)
cat("surgery subtype mix:\n"); print(A$surgtype_mix)
cat("day-case share/yr:\n"); print(A$daycase_year)
cat("tonsil dx->surgery:\n"); print(A$dx_to_surgery)
cat("otitis peds:\n"); print(A$otitis_peds)
cat("CSOM:\n"); print(A$csom)
cat("hearing loss/yr:\n"); print(A$hearing_year)
cat("hearing age:\n"); print(A$hearing_age)
cat("surg cost total (miliar):", A$surg_cost_total_bil, " all ENT (miliar):", A$cost_total_bil, "\n")
cat("DONE\n")
