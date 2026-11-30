# Step 3. Loads the analysis objects. The 67 aggregate tables of the engine (list A) come from data/frozen/. The comorbidity tables are recomputed
# from the raw hospital claims in data/raw/ and checked against the engine's per-condition counts. Every cost table is rebuilt from the same raw
# claims on the verified amount (FKL48) by R/cost_from_claims.R, after the same code on the claimed amount (FKL47) has reproduced the frozen cost
# tables exactly. The primary-care series is rebuilt as unique patients per year from the raw primary-care rows (the engine counted contact rows).
# The anchor gate result (89 published DJSN values) is read from data/frozen/anchor/. The Indonesian labels of the engine are turned into English
# (labels only; grouping and weights are not touched).
# Reads data/frozen/ent_hearing_jkn_aggregates.rds, data/frozen/anchor/, data/raw/ent_fkrtl_claims.csv.gz, data/raw/ent_fktp_rows.csv.gz,
# R/comorbidity.R, R/cost_from_claims.R; writes nothing.

A  <- readRDS("data/frozen/ent_hearing_jkn_aggregates.rds")
fix64 <- function(x){
  if(is.data.frame(x)){ x[] <- lapply(x, function(c) if(inherits(c,"integer64")) as.numeric(c) else c); x }
  else if(is.list(x)) lapply(x, fix64)
  else if(inherits(x,"integer64")) as.numeric(x) else x }
A  <- fix64(A)
OUT_DIR <- "outputs"; dir.create(file.path(OUT_DIR, "tables"), recursive = TRUE, showWarnings = FALSE)
RAWCL <- "data/raw/ent_fkrtl_claims.csv.gz"
RAWFK <- "data/raw/ent_fktp_rows.csv.gz"
if (!file.exists(RAWCL) || !file.exists(RAWFK))
  stop("data/raw/ is empty. Run R/00_extract.R once with database read access (README.md, section 2); the paper needs the raw hospital claims and the raw primary-care rows.")

## ---- Comorbidity on its correct denominator --------------------------------------------------------------------------
## The engine counted the conditions over the patients whose hospital claims it scanned (N_HOSP = 95,301, the case patients) but divided the
## shares by all 228,726 patients, and a missing diagnosis field made a patient "three or more". With the raw claims the tables are recomputed.
source("R/comorbidity.R")
N_HOSP <- A$meta$case_pids                       # patients with at least one hospital (FKRTL) ENT claim: the patients scanned
cl <- read.csv(RAWCL, colClasses = c(pid = "character", fkl15a = "character", sdx = "character"),
               na.strings = "")[, c("pid", "fkl15a", "sdx")]
g  <- comorbidity_from_claims(cl)
chk <- merge(A$comorbid[, c("komorbid", "n_pts")], g$comorbid[, c("komorbid", "n_pts")], by = "komorbid", suffixes = c("_engine", "_raw"))
if (nrow(chk) != nrow(A$comorbid) || any(chk$n_pts_engine != chk$n_pts_raw))
  stop("The raw claims do not reproduce the engine's per-condition patient counts; do not render until this is explained.")
if (g$n_hosp != N_HOSP) stop("The raw claims hold ", g$n_hosp, " patients, the engine ", N_HOSP, ".")
A$comorbid <- g$comorbid; A$comorbid_count <- g$comorbid_count
rm(cl, g, chk)

## ---- Cost: the verified amount (FKL48), rebuilt from the raw hospital claims ---------------------------------------
## The engine summed FKL47, the claimed amount. Every ARC cost figure uses FKL48, the verified amount (PI, 7 November 2026). The cost tables are
## rebuilt in R from the raw claims. Before FKL48 is used, the same code run on FKL47 must give back the engine's frozen tables exactly (the stop
## below); the frozen tables are kept in A$ed4_cost (edition 4, claimed amount).
source("R/cost_from_claims.R")
COST_NAMES <- c("cost_year", "surg_cost_year", "cost_setting", "cbg_top", "surg_cost_per_ep", "pareto", "cost_total_bil", "surg_cost_total_bil")
A$ed4_cost <- A[COST_NAMES]
mh <- ent_claims(read_cost_claims(RAWCL))
if (!"fkl48" %in% names(mh) || !any(mh$fkl48 > 0, na.rm = TRUE))
  stop("data/raw/ent_fkrtl_claims.csv.gz has no verified amount (fkl48). Run R/00_extract.R again (README.md, section 2).")
## the claims that pass the engine's ENT rule must be the engine's hospital contacts, year by year and level of care
got  <- table(mh$yr, ifelse(mh$inp, "fkrtl_inp", "fkrtl_out"))
uy0  <- A$util_year[A$util_year$lvl != "fktp", ]
want <- tapply(uy0$raw_visits, list(uy0$yr, uy0$lvl), sum)
if (!setequal(rownames(got), rownames(want)) || !all(as.matrix(got) == want[rownames(got), colnames(got), drop = FALSE]))
  stop("The hospital claims that pass the ENT rule do not match the engine's contacts by year and level (A$util_year).")
claimed <- cost_tables(mh, "fkl47", A$pt)
COST_PARITY <- cost_parity(claimed, A)
if (!all(COST_PARITY)) stop("The cost tables rebuilt on FKL47 do not equal the engine's frozen tables: ", paste(names(COST_PARITY)[!COST_PARITY], collapse = ", "))
verified <- cost_tables(mh, "fkl48", A$pt)
for (nm in COST_NAMES) A[[nm]] <- verified[[nm]]
A$pt$total_cost <- verified$pt_cost$total_cost
A$pt$surg_cost  <- verified$pt_cost$surg_cost
COST_LABEL <- "verified amount (FKL48)"
pos47 <- !is.na(mh$fkl47) & mh$fkl47 > 0
pos48 <- !is.na(mh$fkl48) & mh$fkl48 > 0
COST_BY_YEAR <- data.frame(
  yr = claimed$cost_year$yr, claimed_bil = claimed$cost_year$total_bil_idr,
  verified_bil = verified$cost_year$total_bil_idr[match(claimed$cost_year$yr, verified$cost_year$yr)],
  n_claimed = as.numeric(tapply(pos47, mh$yr, sum)[as.character(claimed$cost_year$yr)]),
  n_verified = as.numeric(tapply(pos48, mh$yr, sum)[as.character(claimed$cost_year$yr)]),
  n_claimed_only = as.numeric(tapply(pos47 & !pos48, mh$yr, sum)[as.character(claimed$cost_year$yr)]))
COST_BY_YEAR$ratio <- round(100 * COST_BY_YEAR$verified_bil / COST_BY_YEAR$claimed_bil, 1)
## the edition 5 tables (verified amount) are kept for the revision history; the claimed-amount tables of edition 4 are A$ed4_cost
rm(mh, claimed, verified)

## ---- Operated patients: unique patients per year ----------------------------------------------------------------------
## The engine's table surg_vol_year printed the weighted episodes as weighted patients (both were summed over the episode rows). The raw hospital claims give
## the episodes exactly as the engine counts them (checked below) and the operated patients once a year, with the largest weight of the patient.
mh2 <- ent_claims(read_cost_claims(RAWCL))
sg2 <- mh2[mh2$surg & !is.na(mh2$d), ]; sg2$ey <- as.integer(format(sg2$d, "%Y"))
ep2 <- aggregate(w ~ pid + d, sg2, max); ep2$yr <- as.integer(format(ep2$d, "%Y"))
OPER_EP <- do.call(rbind, lapply(split(ep2, ep2$yr), function(g) data.frame(yr = g$yr[1], raw_episodes = nrow(g), wt_episodes = round(sum(g$w)))))
sv_chk <- A$surg_vol_year[order(A$surg_vol_year$yr), ]
if (!isTRUE(all(OPER_EP$yr == sv_chk$yr)) || !isTRUE(all(OPER_EP$raw_episodes == sv_chk$raw_episodes)) || !isTRUE(all(abs(OPER_EP$wt_episodes - sv_chk$wt_episodes) <= 1)))
  stop("The raw hospital claims do not reproduce the engine's surgical episodes by year.")
op2 <- aggregate(w ~ pid + ey, sg2, max)
OPER <- do.call(rbind, lapply(split(op2, op2$ey), function(g) data.frame(yr = g$ey[1], raw_pts = nrow(g), wt_pts = round(sum(g$w)))))
A$surg_vol_year_old <- A$surg_vol_year                      # edition 5: weighted episodes printed as weighted patients
A$surg_vol_year$raw_pts <- OPER$raw_pts[match(A$surg_vol_year$yr, OPER$yr)]
A$surg_vol_year$wt_pts  <- OPER$wt_pts[match(A$surg_vol_year$yr, OPER$yr)]
rm(mh2, sg2, ep2, op2, sv_chk)

## ---- Primary care: unique patients per year ------------------------------------------------------------------------
## The engine's table fktp_year counted the contact rows and their weights and printed them as patients. The raw primary-care rows give both:
## the first check reproduces the engine's rows and weights exactly, then the patients are counted once per year (largest weight, as for every
## other patient-year of the engine).
fk <- read.csv(RAWFK, colClasses = c(pid = "character", date_kap = "character", fkp15 = "character"), na.strings = "")[, c("pid", "w", "date_kap")]
fk$yr <- as.integer(substr(fk$date_kap, 1, 4))
fk_rows <- do.call(rbind, lapply(split(fk, fk$yr), function(d) data.frame(yr = d$yr[1], raw = nrow(d), wt = round(sum(d$w)))))
fy0 <- A$fktp_year[order(A$fktp_year$yr), ]
if (!isTRUE(all(fk_rows$yr == fy0$yr)) || !isTRUE(all(fk_rows$raw == fy0$raw)) || !isTRUE(all(abs(fk_rows$wt - fy0$wt) <= 1 + 1e-6 * fy0$wt)))
  stop("The raw primary-care rows do not reproduce the engine's table of primary-care contacts by year.")
A$fktp_year_rows <- fy0                                    # edition 5: contact rows printed as patients
py <- aggregate(w ~ pid + yr, fk, max)
A$fktp_year <- do.call(rbind, lapply(split(py, py$yr), function(d) data.frame(yr = d$yr[1], raw = nrow(d), wt = round(sum(d$w)))))
rownames(A$fktp_year) <- NULL
rm(fk, py, fk_rows, fy0)

## ---- EN display relabelling (labels only; grouping/weights unchanged) -------------------------------------------------
EN_LAB <- c(
  "Otitis Media & Telinga Tengah (H65-H75)"="Otitis Media & Middle Ear (H65-H75)",
  "Gangguan Pendengaran (H90/H91)"="Hearing Loss (H90/H91)",
  "Vertigo & Telinga Dalam (H80-H83)"="Vertigo & Inner Ear (H80-H83)",
  "Tonsil & Adenoid (J35)"="Tonsil & Adenoid (J35)",
  "Sinusitis & Rinitis (J30-J32)"="Sinusitis & Rhinitis (J30-J32)",
  "Penyakit THT Lain (H60-62/H92-95/J33-34)"="Other ENT Disease (H60-62/H92-95/J33-34)",
  "Tonsilektomi/Adenoidektomi"="Tonsillectomy/Adenoidectomy","Bedah Telinga/Mastoid"="Ear/Mastoid Surgery",
  "Bedah Sinus/Hidung"="Sinus/Nasal Surgery","Bedah THT Besar (lain)"="Major ENT Surgery (other)",
  "Ringan"="Minor","Sedang"="Moderate","Berat/Besar"="Major",
  "Operasi THT (day-case/RJ)"="ENT surgery (day-case/OP)","Operasi THT (rawat inap)"="ENT surgery (inpatient)",
  "Rawat inap THT (non-operasi)"="ENT inpatient (non-surgical)","Rawat jalan THT (non-operasi)"="ENT outpatient (non-surgical)",
  "Diabetes (E10-14)"="Diabetes (E10-14)","Hipertensi (I10-15)"="Hypertension (I10-15)",
  "ISPA Akut (J00-06)"="Acute URI (J00-06)","Asma (J45-46)"="Asthma (J45-46)",
  "Rinitis Alergi (J30)"="Allergic Rhinitis (J30)","Penyakit Jantung Iskemik (I20-25)"="Ischaemic Heart Disease (I20-25)",
  "Stroke (I60-69)"="Stroke (I60-69)","Tuberkulosis (A15-19)"="Tuberculosis (A15-19)",
  "FKTP saja"="FKTP only","FKRTL saja"="FKRTL only","FKTP + FKRTL"="FKTP + FKRTL","Lainnya"="Other",
  "FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient",
  "Rawat Jalan (RJTL)"="Outpatient (RJTL)","Rawat Inap (RITL)"="Inpatient (RITL)",
  "Publik"="Public","Swasta"="Private",
  "Rumah Sakit"="Hospital","Klinik Pratama"="Primary Clinic","Dokter Umum"="General Practitioner","Puskesmas"="Puskesmas",
  "Klinik Utama"="Main Clinic","Apotik"="Pharmacy","Pemerintah"="Government","Laboratorium"="Laboratory","Dokter Gigi"="Dentist",
  "PBI (disubsidi)"="PBI (subsidised)","PBPU (Mandiri)"="PBPU (Self-paying)","Bukan Pekerja"="Non-worker",
  "Laki-laki"="Male","Perempuan"="Female",
  "Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III",
  "RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C",
  "RS Kelas D"="Hospital Class D","Klinik"="Clinic","RS Khusus/Lain"="Special/Other Hospital",
  "Jawa"="Java","Sumatera"="Sumatra","Bali-Nusra"="Bali-Nusra","Kalimantan"="Kalimantan","Sulawesi"="Sulawesi",
  "Maluku-Papua"="Maluku-Papua","Tidak diketahui"="Unknown",
  "Jenis Kelamin"="Sex","Kelompok Usia"="Age Group","Segmentasi (Membership)"="Membership Segment",
  "Kelas Rawat"="Ward Class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic Group"
)
EN_LAB_COLS <- c("grp","level","grpc","setting","owner","kategori","pbi","segmen","seg_lab",
                 "komorbid","perujuk","island","sex_lab","kelas_lab","char","surgtype","surgtier","kelas_rs")
.relab <- function(x){
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(EN_LAB)
    if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }; x
  } else if (is.character(x)) { hit <- !is.na(x) & x %in% names(EN_LAB)
    if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]]); x
  } else x }
.relab_df <- function(d){ if (is.data.frame(d)) for (cn in intersect(names(d), EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]]); d }
A <- lapply(A, function(e) if(is.data.frame(e)) .relab_df(e) else e)
A$ed4_cost$cost_setting$kategori <- .relab(A$ed4_cost$cost_setting$kategori)
pt <- A$pt
## share of patients with a hospital claim carrying each condition (English labels)
cpct <- setNames(A$comorbid$pct, as.character(A$comorbid$komorbid))

## ---- The anchor gate result: the 89 published DJSN values against the sample (family, gap to the published figure, gated or held out) ----
ANC  <- read.csv("data/frozen/anchor/anchor_table.csv", stringsAsFactors = FALSE)
ANCJ <- jsonlite::fromJSON("data/frozen/anchor/anchor.json")
ANC$gap <- ANC$rel_diff_pct
gated_n <- sum(ANC$gated == "yes"); gated_ok <- sum(ANC$gated == "yes" & ANC$within_band %in% TRUE)
held_n  <- sum(ANC$held_out == "yes"); nonrepro_n <- sum(ANC$reproducible == "no")
fam <- function(f) ANC[ANC$family == f, ]
## Papua and Papua Barat, population 2015 (BPS projection), the published DJSN membership and the sample roster: values carried from the earlier editions,
## where they were typed; the sources are not on disk (README, notes for the PI)
PAP <- data.frame(province = c("Papua", "Papua Barat"), population_2015 = c(3568544, 947245), published_members = c(976911, 3333377),
                  published_coverage = c(27.4, 351.9), sample_members = c(2789479, 847445), sample_coverage = c(78.2, 89.5))
