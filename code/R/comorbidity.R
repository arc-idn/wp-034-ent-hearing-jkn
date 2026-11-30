## ==========================================================================
## NCD-W-01  Pillar G (comorbidity) from raw hospital claims.
##
## Why this file exists: the engine counted the five conditions of Table 49 in SQL. A condition whose diagnosis fields
## were all empty came out as NULL, the sum of the five terms became NULL, and the CASE that bins the sum filed that
## patient under "3+". A missing field is not a diagnosis: here a missing field counts as "no hit". The engine also
## divided every share by all 228,726 patients although the conditions were scanned only in the hospital claims of the
## 95,301 case patients; the shares here use the patients whose claims were scanned.
##
## Input: the hospital claims of the case patients written by R/00_extract.R (columns pid, fkl15a, sdx).
## Definition (same as the engine): a claim hits a condition when its main diagnosis FKL15A starts with the ICD-10 code
## or its secondary-diagnosis text SDX contains the code at a word start. A patient carries a condition when any of
## their hospital claims hits it. Table 48 lists eight conditions; Table 49 counts the first five.
## Output: list(comorbid = Table 48, comorbid_count = Table 49, n_hosp = patients with a hospital claim).
## ==========================================================================
COMORB <- data.frame(
  rx       = c("E1[0-4]", "I1[0-5]", "J0[0-6]", "J4[56]", "J30", "I2[0-5]", "I6", "A1[5-9]"),
  komorbid = c("Diabetes (E10-14)", "Hipertensi (I10-15)", "ISPA Akut (J00-06)", "Asma (J45-46)", "Rinitis Alergi (J30)",
               "Penyakit Jantung Iskemik (I20-25)", "Stroke (I60-69)", "Tuberkulosis (A15-19)"),
  counted  = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
  stringsAsFactors = FALSE)

comorbidity_from_claims <- function(cl) {
  dx  <- toupper(cl$fkl15a); sdx <- toupper(cl$sdx)
  ## claim-by-condition hits; grepl() on a missing value is FALSE, which is the "missing is not a diagnosis" rule
  hit <- vapply(COMORB$rx, function(rx) grepl(paste0("^", rx), dx, perl = TRUE) |
                                         grepl(paste0("(^|[^A-Z])", rx), sdx, perl = TRUE), logical(nrow(cl)))
  pat <- rowsum(hit * 1L, cl$pid) > 0                       # patient-by-condition
  n_hosp <- nrow(pat)
  per <- data.frame(komorbid = COMORB$komorbid, n_pts = as.numeric(colSums(pat)), stringsAsFactors = FALSE)
  per$pct <- round(100 * per$n_pts / n_hosp, 1)
  per <- per[order(-per$n_pts), ]; rownames(per) <- NULL
  ncc <- rowSums(pat[, COMORB$counted, drop = FALSE])
  bin <- ifelse(ncc >= 3, "3+", as.character(ncc))
  cnt <- data.frame(n_komorbid = c("0", "1", "2", "3+"), stringsAsFactors = FALSE)
  cnt$n_pts <- as.numeric(vapply(cnt$n_komorbid, function(b) sum(bin == b), numeric(1)))
  cnt$pct   <- round(100 * cnt$n_pts / sum(cnt$n_pts), 1)
  list(comorbid = per, comorbid_count = cnt, n_hosp = n_hosp)
}
