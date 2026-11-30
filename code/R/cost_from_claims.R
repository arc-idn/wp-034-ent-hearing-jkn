## ==========================================================================
## NCD-W-01  Cost tables of the report (Tables 51 to 56 and the headline spend figure), rebuilt in R from the raw hospital claims.
##
## Why this file exists. The engine (R/sql_engine/01_engine_ent_hearing.R) summed FKL47 inside the database. FKL47 is the CLAIMED
## amount (what the hospital billed); FKL48 is the VERIFIED amount (the amount BPJS Kesehatan verified, and the amount every ARC
## cost figure uses, PI decision of 7 November 2026). The raw claims written by R/00_extract.R carry both columns (fkl47, fkl48),
## so the cost tables are computed here for any one of them with the engine's own rules:
##   * universe: the hospital (FKRTL) claims of the case patients that carry an ENT diagnosis (H60-H95 or J30-J35 in FKL15A, FKL16,
##     FKL17A, FKL18 or SDX) or an ENT-surgery INA-CBG text in FKL19A, 2015-2024: the engine's table "mh" for FKRTL rows;
##   * a claim whose amount is missing or <= 0 is left out of every cost figure (the engine's "CASE WHEN cost > 0");
##   * weights: the claim row's PSTV15 for the yearly, category and case-mix tables; the patient's largest weight (A$pt$w, as the
##     engine) for the concentration table.
## The same code run on fkl47 must give back the bundle's frozen tables (parity check in the report); only then is fkl48 used.
##
## Input: the claims data frame read by read_cost_claims() below (data/raw/ent_fkrtl_claims.csv.gz) and the frozen bundle A.
## Output: list of the cost tables, same names and columns as the bundle (cost_year, surg_cost_year, cost_setting, cbg_top,
## surg_cost_per_ep, pareto, cost_total_bil, surg_cost_total_bil, pt_cost).
## ==========================================================================

## SQL numeric round() takes halves away from zero; R round() takes halves to even.
rnd <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5 + 1e-7) / 10^d

## The engine's ENT case rule and surgery rule (R/sql_engine/01_engine_ent_hearing.R, ENT_DX_BOOL and SURG_CBG).
ENT_RX_EAR  <- "^H[6-9][0-9]"
ENT_RX_NOSE <- "^J3[0-5]"
SURG_RX <- "PROSEDUR TONSIL|ADENOID|PROSEDUR MASTOID|SINUS & MASTOID|MASTOID DAN SINUS|PROSEDUR PADA SINUS|PROSEDUR PADA TELINGA TENGAH|PROSEDUR BESAR PADA TELINGA"

## Which columns exist in the raw claims file (fkl48 only after the extract of 8 November 2026 or later).
claims_columns <- function(path) names(read.csv(path, nrows = 1, check.names = FALSE))

## Reads the columns the cost tables need. fkl48 is read when the file has it; otherwise the result has no fkl48 column.
read_cost_claims <- function(path) {
  have <- claims_columns(path)
  want <- c("pid", "year", "w", "adm_date", "fkl10", "fkl15a", "fkl16", "fkl17a", "fkl18", "fkl19a", "sdx", "fkl47", "fkl48")
  cc <- setNames(rep("NULL", length(have)), have)
  for (nm in intersect(want, have)) cc[[nm]] <- NA
  cc[["pid"]] <- "character"; cc[["adm_date"]] <- "character"
  for (nm in intersect(c("fkl15a", "fkl16", "fkl17a", "fkl18", "fkl19a", "sdx"), have)) cc[[nm]] <- "character"
  read.csv(path, colClasses = cc, na.strings = "")
}

## The engine's "mh" rows among hospital claims: ENT diagnosis in any field, or an ENT-surgery case-mix text.
ent_claims <- function(cl) {
  up <- function(x) toupper(x)
  dx <- grepl(ENT_RX_EAR, up(cl$fkl15a)) | grepl(ENT_RX_EAR, up(cl$fkl16)) | grepl(ENT_RX_EAR, up(cl$fkl17a)) | grepl(ENT_RX_EAR, up(cl$fkl18)) |
        grepl(paste0("(^|[^A-Z])", substring(ENT_RX_EAR, 2)), up(cl$sdx)) |
        grepl(ENT_RX_NOSE, up(cl$fkl15a)) | grepl(ENT_RX_NOSE, up(cl$fkl16)) | grepl(ENT_RX_NOSE, up(cl$fkl17a)) | grepl(ENT_RX_NOSE, up(cl$fkl18)) |
        grepl(paste0("(^|[^A-Z])", substring(ENT_RX_NOSE, 2)), up(cl$sdx))
  sg <- grepl(SURG_RX, up(cl$fkl19a))
  m <- cl[dx | sg, , drop = FALSE]
  sg <- sg[dx | sg]
  m$surg <- sg
  m$day  <- sg & (m$fkl10 %in% 1)               # day-case: surgery with FKL10 = 1 (outpatient)
  m$inp  <- m$fkl10 %in% 2                      # inpatient: FKL10 = 2
  m$cbg  <- toupper(trimws(m$fkl19a))
  m$d    <- as.Date(m$adm_date)
  m$yr   <- as.integer(m$year)
  m
}

## The cost tables for one amount column ("fkl47" claimed or "fkl48" verified); pt = the bundle's patient table (pid, w).
cost_tables <- function(m, col, pt) {
  m$cost <- ifelse(!is.na(m[[col]]) & m[[col]] > 0, m[[col]], NA_real_)
  pos <- m[!is.na(m$cost), ]
  out <- list()
  by_yr <- split(pos, pos$yr)
  out$cost_year <- do.call(rbind, lapply(by_yr, function(g) data.frame(
    yr = g$yr[1], n_claims = nrow(g), total_bil_idr = rnd(sum(g$cost * g$w) / 1e9, 1),
    mean_cost = rnd(mean(g$cost)), median_cost = unname(quantile(g$cost, 0.5, type = 7)))))
  out$surg_cost_year <- do.call(rbind, lapply(by_yr, function(g) data.frame(
    yr = g$yr[1], surg_bil = if (any(g$surg)) rnd(sum(g$cost[g$surg] * g$w[g$surg]) / 1e9, 1) else NA_real_,
    all_ent_bil = rnd(sum(g$cost * g$w) / 1e9, 1), n_surg_claims = sum(g$surg))))
  kat <- ifelse(pos$day, "Operasi THT (day-case/RJ)", ifelse(pos$surg, "Operasi THT (rawat inap)",
         ifelse(pos$inp, "Rawat inap THT (non-operasi)", "Rawat jalan THT (non-operasi)")))
  cs <- do.call(rbind, lapply(split(pos, kat), function(g) data.frame(
    n_claims = nrow(g), total_bil_idr = rnd(sum(g$cost * g$w) / 1e9, 2), mean_cost = rnd(mean(g$cost)))))
  cs <- data.frame(kategori = rownames(cs), cs, row.names = NULL)
  out$cost_setting <- cs[order(-cs$total_bil_idr), ]
  cb <- m[!is.na(m$cbg) & m$cbg != "", ]
  cbt <- do.call(rbind, lapply(split(cb, cb$cbg), function(g) data.frame(
    n_claims = nrow(g), total_bil_idr = rnd(sum(g$cost * g$w, na.rm = TRUE) / 1e9, 2),
    mean_cost = if (all(is.na(g$cost))) NA_real_ else rnd(mean(g$cost, na.rm = TRUE)))))
  cbt <- data.frame(cbg = rownames(cbt), cbt, row.names = NULL)
  out$cbg_top <- head(cbt[order(-cbt$total_bil_idr, cbt$cbg), ], 15)
  sg <- pos[pos$surg & !is.na(pos$d), ]
  ep <- aggregate(cost ~ pid + d, sg, sum)
  ep$yr <- as.integer(format(ep$d, "%Y"))
  out$surg_cost_per_ep <- do.call(rbind, lapply(split(ep, ep$yr), function(g) data.frame(
    yr = g$yr[1], n_episodes = nrow(g), mean_cost_per_ep = rnd(mean(g$cost)),
    median_cost_per_ep = unname(quantile(g$cost, 0.5, type = 7)))))
  ## patient level: total and surgery cost over the patient's ENT hospital claims; NA when the patient has none
  tc <- tapply(pos$cost, pos$pid, sum)
  sc <- tapply(pos$cost[pos$surg], pos$pid[pos$surg], sum)
  ptc <- data.frame(pid = as.character(pt$pid), w = pt$w)
  ptc$total_cost <- unname(tc[ptc$pid])
  ptc$surg_cost  <- unname(sc[ptc$pid])
  pc <- ptc[!is.na(ptc$total_cost) & ptc$total_cost > 0, ]
  pc <- pc[order(-pc$total_cost), ]
  pc$cum  <- cumsum(pc$total_cost * pc$w) / sum(pc$total_cost * pc$w)
  pc$cump <- cumsum(pc$w) / sum(pc$w)
  out$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
    spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
  out$cost_total_bil      <- round(sum(ptc$total_cost * ptc$w, na.rm = TRUE) / 1e9, 1)
  out$surg_cost_total_bil <- round(sum(ptc$surg_cost * ptc$w, na.rm = TRUE) / 1e9, 1)
  out$pt_cost <- ptc
  out
}

## Parity: every table rebuilt on the claimed amount against the bundle's frozen table. Returns a named logical vector.
cost_parity <- function(new, A) {
  eq <- function(n, o, key) {
    n <- as.data.frame(n); o <- as.data.frame(o)
    if (nrow(n) != nrow(o)) return(FALSE)
    n <- n[do.call(order, n[key]), ]; o <- o[do.call(order, o[key]), ]
    for (v in setdiff(names(o), key)) {
      a <- as.numeric(n[[v]]); b <- as.numeric(o[[v]])
      if (!isTRUE(all(abs(a - b) < 1e-6 | (is.na(a) & is.na(b))))) return(FALSE)
    }
    all(as.character(n[[key[1]]]) == as.character(o[[key[1]]]))
  }
  c(cost_year = eq(new$cost_year, A$cost_year, "yr"),
    surg_cost_year = eq(new$surg_cost_year, A$surg_cost_year, "yr"),
    cost_setting = eq(new$cost_setting, A$cost_setting, "kategori"),
    cbg_top = eq(new$cbg_top, A$cbg_top, "cbg"),
    surg_cost_per_ep = eq(new$surg_cost_per_ep, A$surg_cost_per_ep, "yr"),
    pareto = isTRUE(all(abs(new$pareto$spend_share - A$pareto$spend_share) < 1e-6)),
    totals = isTRUE(new$cost_total_bil == A$cost_total_bil && new$surg_cost_total_bil == A$surg_cost_total_bil))
}
