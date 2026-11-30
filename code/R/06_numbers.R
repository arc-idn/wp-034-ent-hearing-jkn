# Step 6. The register of every number quoted in the text. Each number is computed once here from list A and the objects of R/03_load.R (or is an
# external figure, with its source on the same line) and registered with num(); the text reads it as N$key$text, so no number is typed by hand.
# Reads list A (R/03_load.R), the anchor gate table, the cost tables on the verified amount and the helpers of R/05_text_helpers.R; writes nothing
# (outputs/_numbers.csv is written at the end of the render).

n0 <- function(key, v) num(key, v, f(v, 0))                 # a count
p1 <- function(key, v, d = 1) num(key, v, pct(v, d))        # a share already in per cent
d1 <- function(key, v, d = 1) num(key, v, f(v, d))          # a number with decimals
mi <- function(key, v, d = 2) num(key, v, paste0(f(v / 1e6, d), " million"))   # a count in millions
sg <- function(x, d = 1) paste0(ifelse(x >= 0, "+", "-"), f(abs(x), d), "%")
sp <- function(key, v, d = 1) num(key, v, sg(v, d))         # a signed relative gap
yv <- function(d, y, col, yc = "yr") d[[col]][d[[yc]] == y]
words <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")

## ---- External figures (source on the line) ---------------------------------------------------------------------------------------------
num("gbd_n", 1.57, "1.57 billion"); num("gbd_pct", 20.3, "20.3%"); num("gbd_old", 62.1, "62.1%")             # GBD 2019 Hearing Loss Collaborators 2021: people with hearing loss, share of population, share older than 50
num("mon_aom", 709, "709 million"); num("mon_csom", 31, "31 million")                                          # Monasta et al. 2012: acute otitis media cases a year; chronic suppurative otitis media cases a year (2005)
num("ang_n", 7005, "7,005"); num("ang_rural", 2.7, "2.7%"); num("ang_urban", 0.7, "0.7%")                      # Anggraeni et al. 2014: school children 6 to 15 years; chronic suppurative otitis media, rural and urban
num("ang_om", 2.5, "2.5%"); num("ang_csom", 67, "67%"); num("ang_hl", 57, "57%")                               # Anggraeni et al. 2019: children with otitis media; chronic suppurative form among them; otitis media share of hearing loss
num("neu_vert", 4.9, "4.9%")                                                                                    # Neuhauser 2007: one-year prevalence of vertigo in a neurotologic survey
num("nt_oto", 32.9, "32.9%"); num("nt_img", 18.0, "18.0%"); num("nt_img_c", 6.9, "6.9%")                       # Newman-Toker et al. 2008: otologic or vestibular diagnosis; imaged with dizziness; imaged without
num("mit_n", 289000, "289,000")                                                                                 # Mitchell et al. 2019: ambulatory tonsillectomies a year in children younger than 15 years, United States
num("orji_need", 401.4, "401.4 million"); num("orji_unmet", 83, "83%")                                          # Orji et al. 2020: people in need of a hearing aid; share of them who do not use one
## the anchor gate probe of 5 September 2026 (R/sql_engine/02_anchor_gate.R, probe mode): the passing count before and after one value is corrupted
num("probe_before", 29, "29"); num("probe_after", 28, "28")

## ---- Cohort and data ----------------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
n0("n_cohort", cf$analytic_cohort); n0("n_members", cf$member_cohort); n0("n_hosp", N_HOSP); n0("n_fktp", cf$fktp_ent_pts)
n0("n_fktp_only", cf$analytic_cohort - N_HOSP); p1("p_fktp_only", 100 * (cf$analytic_cohort - N_HOSP) / cf$analytic_cohort)
mi("mem24", denom$jkn[denom$yr == 2024] / 1, 2)
## anchor gate
n0("n_anchor", nrow(ANC)); n0("gated_n", gated_n); n0("gated_ok", gated_ok); n0("held_n", held_n); n0("nonrepro_n", nonrepro_n)
fam_in <- sapply(unique(ANC$family[ANC$gated == "yes"]), function(f) sum(ANC$within_band[ANC$family == f & ANC$gated == "yes"] %in% TRUE))
num("fam_fail_w", sum(fam_in == 0), words[sum(fam_in == 0)])
mm <- fam("membership_national_level"); gp <- function(y) mm$gap[mm$year == y]
p1("gap_abs_lo", min(mm$gap)); p1("gap_abs_hi", max(mm$gap)); sp("gap_mem15", gp(2015)); sp("gap_mem18", gp(2018)); sp("gap_mem21", gp(2021)); sp("gap_mem22", gp(2022)); sp("gap_mem23", gp(2023))
single <- gp(c(2021, 2022, 2023)); sp("gap_mem_lo", min(single)); sp("gap_mem_hi", max(single))
p1("mem_growth_2123", 100 * (mm$published_value[mm$year == 2023] / mm$published_value[mm$year == 2021] - 1))
pv <- fam("membership_province_share"); pg <- function(s) pv$gap[pv$stratum == s]
g34 <- pv[pv$gated == "yes", ]
n0("prov_n", nrow(g34)); n0("prov_in", sum(g34$within_band %in% TRUE)); p1("prov_band", unique(as.numeric(g34$tolerance_pct))[1], 0)
java6 <- c("JAWA BARAT", "JAWA TENGAH", "JAWA TIMUR", "BANTEN", "DKI JAKARTA", "DI YOGYAKARTA")
j4 <- pv[pv$stratum %in% java6, ]; j4 <- j4[order(-j4$published_value), ][1:4, ]
p1("java4_max", max(abs(j4$gap)), 0)
sp("gap_papua", pg("PAPUA")); sp("gap_pbarat", pg("PAPUA BARAT")); sp("gap_kepri", pg("KEPULAUAN RIAU")); sp("gap_kaltara", pg("KALIMANTAN UTARA")); sp("gap_sulsel", pg("SULAWESI SELATAN"))
n0("pb_pub", PAP$published_members[2]); n0("pb_pop", PAP$population_2015[2]); p1("pb_pubcov", PAP$published_coverage[2]); n0("pb_smp", PAP$sample_members[2]); p1("pb_smpcov", PAP$sample_coverage[2])
n0("p_pub", PAP$published_members[1]); n0("p_pop", PAP$population_2015[1]); p1("p_pubcov", PAP$published_coverage[1]); n0("p_smp", PAP$sample_members[1]); p1("p_smpcov", PAP$sample_coverage[1])
wc <- fam("membership_ward_class_share"); wcv <- function(s, col) wc[[col]][wc$stratum == s]
p1("wc_pub1", wcv("CI", "published_value")); p1("wc_pub2", wcv("CII", "published_value")); p1("wc_pub3", wcv("CIII", "published_value"))
p1("wc_smp1", wcv("CI", "reproduced_value")); p1("wc_smp2", wcv("CII", "reproduced_value")); p1("wc_smp3", wcv("CIII", "reproduced_value"))
sp("wc_gap1", wcv("CI", "gap")); sp("wc_gap2", wcv("CII", "gap")); sp("wc_gap3", wcv("CIII", "gap")); p1("wc_band", wcv("CI", "tolerance_pct"), 0)
ul <- fam("utilisation_national_level"); ul <- ul[ul$reproducible == "yes", ]
rj <- ul[ul$stratum == "RJTL", ]; ri <- ul[ul$stratum == "RITL", ]
p1("ut_rjtl_lo", min(abs(rj$gap))); p1("ut_rjtl_hi", max(abs(rj$gap))); sp("ut_rjtl15", rj$gap[rj$year == 2015])
p1("ut_ritl15", ri$gap[ri$year == 2015]); p1("ut_ritl_lo", min(abs(ri$gap[ri$year >= 2020]))); p1("ut_ritl_hi", max(abs(ri$gap[ri$year >= 2020])))
ur <- fam("utilisation_rate_per_1000_members")
p1("rate_gap_lo", min(abs(ur$gap))); p1("rate_gap_hi", max(abs(ur$gap)))
d1("rate_gap_span", round(max(abs(ur$gap)), 1) - round(min(abs(ur$gap)), 1))

## ---- RQ1: size and trend ----------------------------------------------------------------------------------------------------------
pyt <- A$prev_year_total; pyt$rate <- per100k(pyt$wt_pts, pyt$yr)
mi("w15", yv(pyt, 2015, "wt_pts")); mi("w24", yv(pyt, 2024, "wt_pts"))
d1("w_fold", yv(pyt, 2024, "wt_pts") / yv(pyt, 2015, "wt_pts")); d1("mem_fold", denom$jkn[10] / denom$jkn[1]); d1("pt_fold", yv(pyt, 2024, "wt_pts") / yv(pyt, 2015, "wt_pts"))
n0("rate15", yv(pyt, 2015, "rate")); n0("rate24", yv(pyt, 2024, "rate")); d1("rate_fold", yv(pyt, 2024, "rate") / yv(pyt, 2015, "rate"))
for (y in 2019:2023) n0(paste0("rate", substr(y, 3, 4)), yv(pyt, y, "rate"))
p1("pand_drop", 100 * (1 - yv(pyt, 2020, "rate") / yv(pyt, 2019, "rate"))); p1("pand_drop21", 100 * (1 - yv(pyt, 2021, "rate") / yv(pyt, 2019, "rate")))
p1("above19", 100 * (yv(pyt, 2024, "rate") / yv(pyt, 2019, "rate") - 1))
inc <- A$incidence
mi("new16", yv(inc, 2016, "wt_new")); mi("new24", yv(inc, 2024, "wt_new")); p1("new_share24", 100 * yv(inc, 2024, "wt_new") / yv(pyt, 2024, "wt_pts"))
n0("n_stable", A$stable_n); n0("stable_lo", min(A$stable_prev$wt_pts)); n0("stable_hi", max(A$stable_prev$wt_pts))
sgy <- A$subgrp_year; sgf <- function(g, y) sgy$wt_pts[sgy$grp == g & sgy$yr == y]
gnm <- c(vert = "Vertigo & Inner Ear (H80-H83)", hl = "Hearing Loss (H90/H91)", om = "Otitis Media & Middle Ear (H65-H75)",
         oth = "Other ENT Disease (H60-62/H92-95/J33-34)", sin = "Sinusitis & Rhinitis (J30-J32)", ton = "Tonsil & Adenoid (J35)")
for (k in names(gnm)) d1(paste0(k, "_fold"), sgf(gnm[[k]], 2024) / sgf(gnm[[k]], 2015))
p1("ton_drop20", 100 * (1 - sgf(gnm[["ton"]], 2020) / sgf(gnm[["ton"]], 2019)))

## ---- RQ2: profile and geography -------------------------------------------------------------------------------------------------------
st <- A$strata_patient; sv_ <- function(g) st$pct_w[st$grp == g]
p1("strata_vert", sv_(gnm[["vert"]])); p1("strata_om", sv_(gnm[["om"]])); p1("strata_oth", sv_(gnm[["oth"]])); p1("strata_sin", sv_(gnm[["sin"]]))
p1("strata_ton", sv_(gnm[["ton"]])); p1("strata_hl", sv_(gnm[["hl"]]))
n0("hl_oneIn", round(100 / sv_(gnm[["hl"]])))
t1v <- function(ch, lv, col) A$table1[[col]][A$table1$char == ch & A$table1$level == lv]
p1("fem_pat", t1v("Sex", "Female", "Overall")); p1("fem_gen", t1v("Sex", "Female", "GeneralPop"))
p1("u18_pat", t1v("Age Group", "<18", "Overall")); p1("u18_gen", t1v("Age Group", "<18", "GeneralPop"))
p1("o60_pat", t1v("Age Group", ">=60", "Overall")); p1("o60_gen", t1v("Age Group", ">=60", "GeneralPop"))
ri_ <- A$repr_index; rr <- function(ch, lv) ri_$repr[ri_$char == ch & ri_$level == lv]
d1("rr_c2", rr("Ward Class", "Class II"), 2); d1("rr_c1", rr("Ward Class", "Class I"), 2); d1("rr_c3", rr("Ward Class", "Class III"), 2)
d1("rr_ppu", rr("Membership Segment", "PPU"), 2); d1("rr_pbi", rr("Membership Segment", "PBI APBN"), 2); d1("rr_pbpu", rr("Membership Segment", "PBPU (Self-paying)"), 2)
d1("rr_mp", rr("Island", "Maluku-Papua"), 2)
rs <- function(ch, lv, col) ri_[[col]][ri_$char == ch & ri_$level == lv]
p1("mem_mp", rs("Island", "Maluku-Papua", "GeneralPop")); p1("pat_mp", rs("Island", "Maluku-Papua", "Overall"))
p1("mem_java", rs("Island", "Java", "GeneralPop")); p1("pat_java", rs("Island", "Java", "Overall"))
sri <- A$served_rate_island; sri <- sri[sri$island != "Unknown", ]
n0("isl_hi", max(sri$rate_per100k)); n0("isl_mp", sri$rate_per100k[sri$island == "Maluku-Papua"]); n0("isl_lo5", min(sri$rate_per100k[sri$island != "Maluku-Papua"]))
srp <- A$served_rate_prov; srp <- srp[!grepl("diketahui|Unknown", srp$prov_name), ]; srp <- srp[order(-srp$rate_per100k), ]
n0("prov_hi", srp$rate_per100k[1]); n0("prov_2", srp$rate_per100k[2]); n0("prov_3", srp$rate_per100k[3])
n0("prov_lo", srp$rate_per100k[nrow(srp)]); n0("prov_lo2", srp$rate_per100k[nrow(srp) - 1]); n0("prov_lo3", srp$rate_per100k[nrow(srp) - 2])
d1("prov_ratio", srp$rate_per100k[1] / srp$rate_per100k[nrow(srp)])
dq <- quantile(A$district_prev$wt_pts, c(0, .5, 1))
n0("dist_min", dq[[1]]); n0("dist_med", dq[[2]]); n0("dist_max", dq[[3]])
p1("mf_prov", A$mf_geo$same_prov); p1("mf_kab", A$mf_geo$same_kab); p1("mf_med", median(A$mf_geo_prov$pct_same_kab))

## ---- RQ3: pathway and service use -----------------------------------------------------------------------------------------------------
cv <- A$coverage
p1("route_fktp", cv$pct[cv$grpc == "FKTP only"]); p1("route_both", cv$pct[cv$grpc == "FKTP + FKRTL"]); p1("route_fkrtl", cv$pct[cv$grpc == "FKRTL only"])
fk <- A$fktp_year
mi("fk15", yv(fk, 2015, "wt")); mi("fk24", yv(fk, 2024, "wt")); d1("fk_fold", yv(fk, 2024, "wt") / yv(fk, 2015, "wt"))
n0("fk_rate15", per100k(yv(fk, 2015, "wt"), 2015)); n0("fk_rate24", per100k(yv(fk, 2024, "wt"), 2024))
p1("fk_hl", t1v("Diagnostic Group", gnm[["hl"]], "FKTP")); p1("rf_hl", t1v("Diagnostic Group", gnm[["hl"]], "FKRTL"))
p1("fk_ton", t1v("Diagnostic Group", gnm[["ton"]], "FKTP")); p1("rf_ton", t1v("Diagnostic Group", gnm[["ton"]], "FKRTL"))
p1("fk_oth", t1v("Diagnostic Group", gnm[["oth"]], "FKTP")); p1("rf_oth", t1v("Diagnostic Group", gnm[["oth"]], "FKRTL"))
ss <- A$setting_split
mi("set_out", ss$wt[grepl("RJTL", ss$setting)]); mi("set_inp", ss$wt[grepl("RITL", ss$setting)])
uy <- A$util_year; ut <- function(l) uy$wt_visits[uy$yr == 2024 & uy$level == l]
mi("ct_fk24", ut("FKTP (Primary)")); mi("ct_out24", ut("FKRTL Outpatient")); mi("ct_inp24", ut("FKRTL Inpatient"))
ow <- A$ownership; p1("own_priv", 100 * ow$wt[ow$owner == "Private"] / sum(ow$wt)); p1("own_pub", 100 * ow$wt[ow$owner == "Public"] / sum(ow$wt))
rrt <- A$referral_rate_year
p1("ref15", yv(rrt, 2015, "pct_via_fktp")); p1("ref17", yv(rrt, 2017, "pct_via_fktp")); p1("ref18", yv(rrt, 2018, "pct_via_fktp"))
p1("ref_lo", min(rrt$pct_via_fktp[rrt$yr >= 2019])); p1("ref_hi", max(rrt$pct_via_fktp[rrt$yr >= 2019]))
rt <- A$referrer_type; rtp <- function(n) rt$pct[rt$perujuk == n][1]
p1("refr_clinic", rtp("Primary Clinic")); p1("refr_pusk", rtp("Puskesmas")); p1("refr_gp", rtp("General Practitioner")); p1("refr_hosp", rtp("Hospital"))
rg <- A$referral_geo
mi("rg_tot", rg$tot); p1("rg_same", 100 * rg$same_kab / rg$tot); p1("rg_cross_kab", 100 * rg$cross_kab / rg$tot); p1("rg_cross_prov", 100 * rg$cross_prov / rg$tot)
ey <- A$emergency_year
p1("igd15", yv(ey, 2015, "pct_igd")); p1("igd24", yv(ey, 2024, "pct_igd")); p1("igd_peak", max(ey$pct_igd))
n0("gap_med", A$visit_gap$median_gap); p1("gap_365", A$visit_gap$pct_gap_gt365)

## ---- RQ4: conditions -----------------------------------------------------------------------------------------------------------------
op <- A$otitis_peds
n0("om_n", op$n_otitis); n0("om_u18", op$n_peds); p1("om_peds", op$pct_peds)
cs_ <- A$csom
n0("csom_n", cs_$n_om); n0("csom_csom", cs_$n_csom); p1("csom_pct", cs_$pct_csom_of_om)
hy <- A$hearing_year
n0("hear15", yv(hy, 2015, "wt_pts")); n0("hear24", yv(hy, 2024, "wt_pts")); d1("hear_fold", yv(hy, 2024, "wt_pts") / yv(hy, 2015, "wt_pts"))
n0("hear_r15", per100k(yv(hy, 2015, "wt_pts"), 2015)); n0("hear_r24", per100k(yv(hy, 2024, "wt_pts"), 2024))
ha <- A$hearing_age; hp <- function(a) 100 * ha$wt_pts[ha$age_kat == a] / sum(ha$wt_pts)
p1("hear_a1839", hp("18-39")); p1("hear_a4059", hp("40-59")); p1("hear_a60", hp(">=60")); p1("hear_u18", hp("<18"))
vy <- A$vertigo_year
mi("vert15", yv(vy, 2015, "wt_pts")); mi("vert24", yv(vy, 2024, "wt_pts"))
n0("vert_r15", per100k(yv(vy, 2015, "wt_pts"), 2015)); n0("vert_r24", per100k(yv(vy, 2024, "wt_pts"), 2024))
lg_ <- A$los[!duplicated(A$los$grp), ]; lgv <- function(g, col) lg_[[col]][lg_$grp == g]
n0("los_vert_n", lgv(gnm[["vert"]], "n_inp")); d1("los_vert_mean", lgv(gnm[["vert"]], "mean_los"))
d1("los_vert_x", lgv(gnm[["vert"]], "n_inp") / max(lg_$n_inp[lg_$grp != gnm[["vert"]]]))

## ---- RQ5: surgery ---------------------------------------------------------------------------------------------------------------------
sv <- A$surg_vol_year; sv$per_mn <- round(sv$wt_episodes / denom$jkn[match(sv$yr, denom$yr)] * 1e6, 0)
n0("sv17", yv(sv, 2017, "wt_episodes")); n0("sv24", yv(sv, 2024, "wt_episodes"))
n0("svr17", yv(sv, 2017, "per_mn")); n0("svr24", yv(sv, 2024, "per_mn")); n0("svr19", yv(sv, 2019, "per_mn")); n0("svr20", yv(sv, 2020, "per_mn"))
p1("svr_rise", 100 * (yv(sv, 2024, "per_mn") / yv(sv, 2017, "per_mn") - 1)); p1("svr_drop", 100 * (1 - yv(sv, 2020, "per_mn") / yv(sv, 2019, "per_mn")))
n0("pat_per_surg", round(yv(pyt, 2024, "wt_pts") / yv(sv, 2024, "wt_episodes")))
sm <- A$surgtype_mix; smv <- function(g) sm$pct[sm$surgtype == g]
p1("st_ton", smv("Tonsillectomy/Adenoidectomy")); p1("st_ear", smv("Ear/Mastoid Surgery")); p1("st_maj", smv("Major ENT Surgery (other)"))
sy <- A$surgtype_year; syv <- function(g, y) { v <- sy$wt_ep[sy$surgtype == g & sy$yr == y]; if (length(v)) v else 0 }
d1("st_ton_fold", syv("Tonsillectomy/Adenoidectomy", 2024) / syv("Tonsillectomy/Adenoidectomy", 2017))
d1("st_ear_fold", syv("Ear/Mastoid Surgery", 2024) / syv("Ear/Mastoid Surgery", 2017))
tot_y <- function(y) sum(sy$wt_ep[sy$yr == y])
p1("st_ear17", 100 * syv("Ear/Mastoid Surgery", 2017) / tot_y(2017)); p1("st_ear24", 100 * syv("Ear/Mastoid Surgery", 2024) / tot_y(2024))
sti <- A$surg_tier
p1("tier_min", sti$pct[sti$surgtier == "Minor"]); p1("tier_mod", sti$pct[sti$surgtier == "Moderate"]); p1("tier_maj", sti$pct[sti$surgtier == "Major"])
dcy <- A$daycase_year
for (y in 2017:2024) p1(paste0("dc", substr(y, 3, 4)), yv(dcy, y, "pct_daycase"))
ds <- A$dx_to_surgery
n0("dx_n", ds$n_tonsil_dx); n0("dx_op", ds$n_operated); p1("dx_pct", ds$pct_operated); n0("dx_med", ds$median_days_dx_to_surg)
spv <- A$surg_rate_prov; spv <- spv[!grepl("diketahui|Unknown", spv$prov_name), ]; spv <- spv[order(-spv$rate_per100k), ]
n0("sprov_hi", spv$rate_per100k[1]); n0("sprov_lo", spv$rate_per100k[nrow(spv)]); n0("sprov_ratio", round(spv$rate_per100k[1] / spv$rate_per100k[nrow(spv)]))
sl <- A$surg_los
n0("sl_n", sl$n_inp); d1("sl_mean", sl$mean_los); n0("sl_med", sl$median_los); n0("sl_p90", sl$p90_los)

## ---- RQ6: stay, mortality, comorbidity -----------------------------------------------------------------------------------------------
d1("los_ton_mean", lgv(gnm[["ton"]], "mean_los")); num("los_ton_iqr", NA, paste(lgv(gnm[["ton"]], "q1"), "to", lgv(gnm[["ton"]], "q3")))
d1("los_hl_mean", lgv(gnm[["hl"]], "mean_los")); n0("los_hl_n", lgv(gnm[["hl"]], "n_inp")); d1("los_om_mean", lgv(gnm[["om"]], "mean_los"))
lc <- A$los_class; d1("los_d", lc$mean_los[lc$kelas_rs == "Hospital Class D"]); d1("los_a", lc$mean_los[lc$kelas_rs == "Hospital Class A"])
d1("los_ratio", lc$mean_los[lc$kelas_rs == "Hospital Class A"] / lc$mean_los[lc$kelas_rs == "Hospital Class D"])
cfr <- A$cfr_inp
num("cfr", cfr$cfr_pct, paste0(f(cfr$cfr_pct, 3), "%")); n0("cfr_deaths", cfr$n_death); n0("cfr_n", cfr$n_inp)
p1("crude", A$mort_overall$crude_pct, 2); n0("crude_deaths", A$mort_overall$deaths_pstv18)
ccs <- setNames(A$comorbid_count$pct, A$comorbid_count$n_komorbid)
p1("cc0", ccs[["0"]]); p1("cc1", ccs[["1"]]); p1("cc2", ccs[["2"]]); p1("cc3", ccs[["3+"]]); p1("cc_any", 100 - ccs[["0"]]); p1("cc_two", ccs[["2"]] + ccs[["3+"]])
cm <- setNames(A$comorbid$pct, as.character(A$comorbid$komorbid))
p1("cm_uri", cm[["Acute URI (J00-06)"]]); p1("cm_ht", cm[["Hypertension (I10-15)"]]); p1("cm_dm", cm[["Diabetes (E10-14)"]]); p1("cm_ihd", cm[["Ischaemic Heart Disease (I20-25)"]])

## ---- RQ7: cost (verified amount) ------------------------------------------------------------------------------------------------------
cy <- A$cost_year; cy$pp <- cy$total_bil_idr * 1e9 / pyt$wt_pts[match(cy$yr, pyt$yr)]
n0("sp15", yv(cy, 2015, "total_bil_idr")); n0("sp24", yv(cy, 2024, "total_bil_idr"))
d1("sp_fold", yv(cy, 2024, "total_bil_idr") / yv(cy, 2015, "total_bil_idr"))
n0("pp15", yv(cy, 2015, "pp")); n0("pp24", yv(cy, 2024, "pp")); n0("pp_min", min(cy$pp)); num("pp_min_yr", cy$yr[which.min(cy$pp)], as.character(cy$yr[which.min(cy$pp)]))
n0("mc15", yv(cy, 2015, "mean_cost")); n0("mc20", yv(cy, 2020, "mean_cost")); n0("mc24", yv(cy, 2024, "mean_cost"))
n0("md15", yv(cy, 2015, "median_cost")); n0("md24", yv(cy, 2024, "median_cost"))
p1("md_chg", 100 * (yv(cy, 2024, "median_cost") / yv(cy, 2015, "median_cost") - 1), 0)
cst <- A$cost_setting; crow <- function(l) cst[cst$kategori == l, ]
c_inp <- crow("ENT inpatient (non-surgical)"); c_out <- crow("ENT outpatient (non-surgical)"); c_si <- crow("ENT surgery (inpatient)"); c_sd <- crow("ENT surgery (day-case/OP)")
n0("cs_inp_bn", c_inp$total_bil_idr); n0("cs_inp_n", c_inp$n_claims); n0("cs_out_bn", c_out$total_bil_idr); n0("cs_out_n", c_out$n_claims)
n0("cs_si_bn", c_si$total_bil_idr); n0("cs_si_n", c_si$n_claims); d1("cs_sd_bn", c_sd$total_bil_idr, 1); n0("cs_sd_n", c_sd$n_claims)
tot_bn <- sum(cst$total_bil_idr)
n0("cs_surg_bn", c_si$total_bil_idr + c_sd$total_bil_idr); p1("cs_surg_share", 100 * (c_si$total_bil_idr + c_sd$total_bil_idr) / tot_bn); n0("cs_tot", tot_bn)
p1("cs_inpall_share", 100 * (c_inp$total_bil_idr + c_si$total_bil_idr) / tot_bn)
n0("cs_lo", min(cst$mean_cost)); n0("cs_hi", max(cst$mean_cost)); n0("cs_factor", round(max(cst$mean_cost) / min(cst$mean_cost)))
n0("dc_cost", c_sd$mean_cost); n0("si_cost", c_si$mean_cost); d1("dc_ratio", c_si$mean_cost / c_sd$mean_cost)
pa <- setNames(A$pareto$spend_share, A$pareto$top_pct)
p1("par1", pa[["1"]]); p1("par5", pa[["5"]]); p1("par10", pa[["10"]]); p1("par20", pa[["20"]])
cg <- A$cbg_top; cg$nm <- gsub("\\s+", " ", trimws(cg$cbg))
n0("cbg1_bn", cg$total_bil_idr[1]); n0("cbg1_n", cg$n_claims[1]); n0("cbg2_bn", cg$total_bil_idr[2]); n0("cbg2_n", cg$n_claims[2]); d1("cbg2_mean", cg$mean_cost[2] / 1e6, 2)
stopifnot(cg$nm[1] == "PENYAKIT KRONIS KECIL LAIN-LAIN", cg$nm[2] == "PROSEDUR TONSIL & ADENOID RINGAN")
num_cg <- cg[grepl("^[0-9]+$", cg$nm), ]
num("cbg_num_n", nrow(num_cg), words[nrow(num_cg)]); num("cbg_num_codes", NA, paste(num_cg$nm, collapse = " and ")); n0("cbg_num_bn", sum(num_cg$total_bil_idr))
n0("cbg_ct", cg$total_bil_idr[cg$nm == "CT-SCAN KEPALA"]); n0("cbg_inf", cg$total_bil_idr[cg$nm == "KECEDERAAN PEMBULUH DARAH OTAK DENGAN INFARK RINGAN"])
sce <- A$surg_cost_per_ep; scy <- A$surg_cost_year
d1("ep17", yv(sce, 2017, "mean_cost_per_ep") / 1e6, 2); d1("ep24", yv(sce, 2024, "mean_cost_per_ep") / 1e6, 2)
d1("epm17", yv(sce, 2017, "median_cost_per_ep") / 1e6, 2); d1("epm24", yv(sce, 2024, "median_cost_per_ep") / 1e6, 2)
p1("sc_mean_chg", 100 * (1 - yv(sce, 2024, "mean_cost_per_ep") / yv(sce, 2017, "mean_cost_per_ep"))); p1("sc_med_chg", 100 * (1 - yv(sce, 2024, "median_cost_per_ep") / yv(sce, 2017, "median_cost_per_ep")))
d1("ss17", yv(scy, 2017, "surg_bil")); d1("ss24", yv(scy, 2024, "surg_bil"))
p1("sh17", 100 * yv(scy, 2017, "surg_bil") / yv(scy, 2017, "all_ent_bil")); p1("sh24", 100 * yv(scy, 2024, "surg_bil") / yv(scy, 2024, "all_ent_bil"))

## ---- RQ8: inequality ------------------------------------------------------------------------------------------------------------------
sg_ <- A$ses_gradient; sgr <- function(s) sg_$rate_per1000[sg_$segmen == s]
d1("ses_ppu", sgr("PPU")); d1("ses_pbpu", sgr("PBPU (Self-paying)")); d1("ses_nw", sgr("Non-worker")); d1("ses_apbd", sgr("PBI APBD")); d1("ses_apbn", sgr("PBI APBN"))
d1("ses_ratio", max(sg_$rate_per1000) / min(sg_$rate_per1000))
sub <- sg_$pbi == "PBI (subsidised)"
p1("sub_mem", 100 * sum(sg_$genpop_wt[sub]) / sum(sg_$genpop_wt)); p1("sub_pat", 100 * sum(sg_$ent_wt[sub]) / sum(sg_$ent_wt))
ss_ <- A$ses_gradient_surg; ssr <- function(s) ss_$rate_per100k[ss_$segmen == s]
d1("sg_ppu", ssr("PPU")); d1("sg_apbn", ssr("PBI APBN")); d1("sg_ratio", max(ss_$rate_per100k) / min(ss_$rate_per100k))
eq_calc <- function() {                                   # Kakwani index and inverse-care-law ratio of ENT surgery on the canonical segment ranking
  s2 <- A$ses_gradient_surg; s2$rate_prop <- as.numeric(s2$surg_wt) / as.numeric(s2$genpop_wt)
  source("R/arc_equity.R", local = TRUE)
  seg_canon <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")[as.character(s2$seg)]
  list(ci = arc_ci(seg_canon, s2$genpop_wt, s2$rate_prop, index = "kakwani"), icl = arc_icl(seg_canon, s2$genpop_wt, s2$rate_per100k))
}
EQ <- eq_calc()
num("ci_val", EQ$ci$CI, sprintf("%.3f", EQ$ci$CI)); num("icl_val", EQ$icl$icl_aggregate, sprintf("%.2f", EQ$icl$icl_aggregate))
d1("icl_nonpbi", EQ$icl$r_nonpbi); d1("icl_pbi", EQ$icl$r_pbi)
