# Step 8. Tables of the paper, one function per table. Each writes the data it shows to outputs/tables/<name>.csv (and the workbook) through addXL() of
# R/04_house.R and returns the pipe table that its chunk in the text prints. The title of each table is its caption in the text. The file names T01 to
# T65 are the table numbers of edition 5, so that the companion files can be compared one to one. Reads the objects of R/03_load.R and R/06_numbers.R.

# a numeric column shows the decimals the data carry (0, 1 or at most 2); a year is never given a thousands separator
.decs <- function(x) { x <- x[is.finite(x)]
  if (!length(x) || all(abs(x - round(x)) < 1e-9)) return(0L)
  if (all(abs(x * 10 - round(x * 10)) < 1e-9)) return(1L)
  2L }
showtab <- function(df, title = NULL, name = NULL, cap = NULL) {
  d <- as.data.frame(df, check.names = FALSE)
  num <- names(d)[vapply(d, is.numeric, logical(1))]
  num <- setdiff(num, intersect(num, c("Year", "yr", "year", "Province code")))
  ex_tab(d, name, digits = setNames(lapply(num, function(cn) .decs(d[[cn]])), num)) }

# Table 1, Anchor gate result by family. Unit: published aggregates; writes outputs/tables/T01_anchor_summary.csv
t_anchor_summary <- function() {
  sm <- do.call(rbind, lapply(unique(ANC$family[ANC$gated=="yes"]), function(f){
    g <- ANC[ANC$family==f & ANC$gated=="yes",]
    fl <- c(membership_national_level = "National membership by year", membership_province_share = "Province share of members",
            membership_ward_class_share = "Ward class share of members", utilisation_national_level = "National utilisation by year",
            utilisation_rate_per_1000_members = "Utilisation rate per 1,000 members")   # plain words for the reader
    data.frame(Family=unname(ifelse(f %in% names(fl), fl[f], f)), `Gated anchors`=nrow(g), `Within band`=sum(g$within_band %in% TRUE),
               `Band (%)`=unique(as.numeric(g$tolerance_pct))[1],
               `Worst absolute gap (%)`=round(max(abs(g$gap),na.rm=TRUE),2), check.names=FALSE)}))
  showtab(sm, "Table 1. Anchor gate result by family. Unit: published aggregates", "T01_anchor_summary")
}

# Table 2, National JKN membership, published against sample weighted roster. Unit: members; writes outputs/tables/T02_membership_level.csv
t_anchor_member <- function() {
  mm <- fam("membership_national_level")[,c("year","published_value","reproduced_value","gap","tolerance_pct","gated","held_out","note")]
  names(mm) <- c("Year","Published members","Sample weighted roster","Gap (%)","Band (%)","Gated","Held out","Comparability")
  mm$`Gap (%)` <- round(mm$`Gap (%)`,2)
  showtab(mm[order(mm$Year),], "Table 2. National JKN membership, published against sample weighted roster. Unit: members", "T02_membership_level")
}

# Table 3, Provincial share of national membership 2015, twelve largest disagreements. Unit: per cent of national members; writes outputs/tables/T03_province_share.csv
t_anchor_prov <- function() {
  pp <- fam("membership_province_share")
  pp$gap <- round(pp$gap,2)
  pp <- pp[order(-abs(pp$gap)), c("stratum","published_value","reproduced_value","gap","gated","held_out")]
  names(pp) <- c("Province","Published share (%)","Sample share (%)","Gap (%)","Gated","Held out")
  pp$`Published share (%)` <- round(pp$`Published share (%)`,3); pp$`Sample share (%)` <- round(pp$`Sample share (%)`,3)
  showtab(head(pp,12), "Table 3. Provincial share of national membership 2015, twelve largest disagreements. Unit: per cent of national members", "T03_province_share")
}

# Table 4, Adjudicating the Papua disagreement against provincial population. Unit: members and per cent of provincial population; writes outputs/tables/T04_papua_adjudication.csv
t_papua <- function() {
  pap <- data.frame(Province = PAP$province, `Population 2015` = PAP$population_2015, `DJSN published members` = PAP$published_members,
                    `DJSN implied coverage (%)` = PAP$published_coverage, `Sample weighted members` = PAP$sample_members,
                    `Sample implied coverage (%)` = PAP$sample_coverage, check.names = FALSE)
  showtab(pap, "Table 4. Adjudicating the Papua disagreement against provincial population. Unit: members and per cent of provincial population", "T04_papua_adjudication")
}

# Table 5, Entitlement ward class composition, 2015. Unit: per cent of national members; writes outputs/tables/T05_ward_class_share.csv
t_anchor_class <- function() {
  cc <- fam("membership_ward_class_share")[,c("stratum","published_value","reproduced_value","gap","tolerance_pct","gated","held_out")]
  names(cc) <- c("Ward class","Published share (%)","Sample share (%)","Gap (%)","Band (%)","Gated","Held out")
  cc$`Published share (%)` <- round(cc$`Published share (%)`,2); cc$`Sample share (%)` <- round(cc$`Sample share (%)`,2); cc$`Gap (%)` <- round(cc$`Gap (%)`,2)
  showtab(cc, "Table 5. Entitlement ward class composition, 2015. Unit: per cent of national members", "T05_ward_class_share")
}

# Table 6, National referral visits, published against sample weighted counts. Unit: visits; writes outputs/tables/T06_utilisation_level.csv
t_anchor_util <- function() {
  uu <- fam("utilisation_national_level")
  uu <- uu[uu$reproducible=="yes", c("stratum","year","published_value","reproduced_value","gap","gated","held_out")]
  uu$reproduced_value <- round(uu$reproduced_value); uu$gap <- round(uu$gap,2)
  names(uu) <- c("Setting","Year","Published visits","Sample weighted visits","Gap (%)","Gated","Held out")
  showtab(uu[order(uu$Setting,uu$Year),], "Table 6. National referral visits, published against sample weighted counts. Unit: visits", "T06_utilisation_level")
}

# Table 7, Visits per 1,000 members, published against sample. Unit: visits per 1,000 members; writes outputs/tables/T07_utilisation_rate.csv
t_anchor_rate <- function() {
  rr <- fam("utilisation_rate_per_1000_members")[,c("stratum","year","published_value","reproduced_value","gap","tolerance_pct","gated","held_out")]
  rr$published_value <- round(rr$published_value,1); rr$reproduced_value <- round(rr$reproduced_value,1); rr$gap <- round(rr$gap,2)
  names(rr) <- c("Setting","Year","Published per 1,000 members","Sample per 1,000 members","Gap (%)","Band (%)","Gated","Held out")
  showtab(rr[order(rr$Setting,rr$Year),], "Table 7. Visits per 1,000 members, published against sample. Unit: visits per 1,000 members", "T07_utilisation_rate")
}

# Table 8, Cohort construction. Unit: unique members, raw sample counts; reads A$cohort_flow; writes outputs/tables/T08_cohort_flow.csv
t_cohort_flow <- function() {
  cf <- A$cohort_flow
  cfd <- data.frame(Step=c("Members in the 2024 roster","With any referral claim, 2015-2024",
                           "With an ENT diagnosis on a referral claim","With an ENT surgical group",
                           "With an ENT diagnosis in primary care","Analytic cohort, union of both routes"),
                    `Unique members`=c(cf$member_cohort, cf$any_fkrtl_claim, cf$ent_dx_pts, cf$surg_pts,
                                       cf$fktp_ent_pts, cf$analytic_cohort), check.names=FALSE)
  cfd$`Share of roster (%)` <- round(cfd$`Unique members`/cf$member_cohort*100,2)
  showtab(cfd, "Table 8. Cohort construction. Unit: unique members, raw sample counts", "T08_cohort_flow")
}

# Table 9, Diagnostic composition of the served ENT population. Unit: unique patients, weighted and raw; reads A$strata_patient; writes outputs/tables/T09_diagnostic_mix.csv
t_strata <- function() {
  sp <- A$strata_patient
  names(sp) <- c("Diagnostic group","Weighted patients","Raw sample patients","Share (%)")
  showtab(sp, "Table 9. Diagnostic composition of the served ENT population. Unit: unique patients, weighted and raw", "T09_diagnostic_mix")
}

# Table 10, Served ENT prevalence by year. Unit: unique patients per year; reads A$prev_year_total; writes outputs/tables/T10_served_prevalence.csv
t_prev_year <- function() {
  pv <- A$prev_year_total
  pv$per100k <- per100k(pv$wt_pts, pv$yr)
  pv$members <- denom$jkn[match(pv$yr, denom$yr)]
  pv <- pv[,c("yr","raw_pts","wt_pts","members","per100k")]
  names(pv) <- c("Year","Raw sample patients","Weighted patients","JKN members (denominator)","Served per 100,000")
  showtab(pv, "Table 10. Served ENT prevalence by year. Unit: unique patients per year", "T10_served_prevalence")
}

# Table 11, Incident ENT patients by year of first contact. Unit: unique patients, first observed ENT contact; reads A$incidence; writes outputs/tables/T11_incidence.csv
t_incidence <- function() {
  inc <- A$incidence
  inc$per100k <- per100k(inc$wt_new, inc$yr)
  names(inc) <- c("Year","Weighted new patients","Raw sample new patients","New per 100,000 members")
  showtab(inc, "Table 11. Incident ENT patients by year of first contact. Unit: unique patients, first observed ENT contact", "T11_incidence")
}

# Table 12, Weighted served patients by diagnostic group and year. Unit: unique patients per year; reads A$subgrp_year; writes outputs/tables/T12_subgroup_year.csv
t_subgrp <- function() {
  sg <- A$subgrp_year
  w <- tidyr::pivot_wider(sg, names_from=yr, values_from=wt_pts)
  showtab(w, "Table 12. Weighted served patients by diagnostic group and year. Unit: unique patients per year", "T12_subgroup_year")
}

# Table 13, Served ENT patients among members present in every roster, 2015 to 2024. Unit: unique patients per year, closed cohort of 3,826 members; reads A$stable_prev; writes outputs/tables/T13_stable_cohort.csv
t_stable <- function() {
  st <- A$stable_prev
  names(st) <- c("Year","Raw sample patients","Weighted patients")
  showtab(st, "Table 13. Served ENT patients among members present in every roster, 2015 to 2024. Unit: unique patients per year, closed cohort of 3,826 members", "T13_stable_cohort")
}

# Table 14, Characteristics of the served ENT population against all JKN members. Unit: per cent of column, weighted; reads A$table1; writes outputs/tables/T14_table1.csv
t_table1 <- function() {
  t1 <- A$table1
  names(t1) <- c("Characteristic","Level","Primary care (%)","Referral (%)","Overall (%)","All members (%)")
  showtab(t1, "Table 14. Characteristics of the served ENT population against all JKN members. Unit: per cent of column, weighted", "T14_table1")
}

# Table 15, Denominators behind Table 14. Unit: unique members, weighted and raw; reads A$table1_n; writes outputs/tables/T15_table1_denominators.csv
t_table1n <- function() {
  t1n <- A$table1_n
  names(t1n) <- c("Column","Weighted denominator","Raw sample denominator")
  showtab(t1n, "Table 15. Denominators behind Table 14. Unit: unique members, weighted and raw", "T15_table1_denominators")
}

# Table 16, Representation of each group in ENT care relative to its share of membership. Unit: ratio of shares; reads A$repr_index; writes outputs/tables/T16_representation.csv
t_repr <- function() {
  ri <- A$repr_index
  names(ri) <- c("Characteristic","Level","Served share (%)","Member share (%)","Representation ratio")
  showtab(ri, "Table 16. Representation of each group in ENT care relative to its share of membership. Unit: ratio of shares", "T16_representation")
}

# Table 17, Route into ENT care. Unit: unique patients, weighted and raw; reads A$coverage; writes outputs/tables/T17_care_route.csv
t_coverage <- function() {
  cv <- A$coverage
  names(cv) <- c("Route","Weighted patients","Raw sample patients","Share (%)")
  showtab(cv, "Table 17. Route into ENT care. Unit: unique patients, weighted and raw", "T17_care_route")
}

# Table 18, Served ENT patients by island group. Unit: unique patients; reads A$geo_island; writes outputs/tables/T18_island_patients.csv
t_island <- function() {
  gi <- A$geo_island
  names(gi) <- c("Island group","Weighted patients","Raw sample patients","Share of patients (%)")
  showtab(gi, "Table 18. Served ENT patients by island group. Unit: unique patients", "T18_island_patients")
}

# Table 19, Served ENT rate by island group. Unit: patients per 100,000 members of the same island; reads A$served_rate_island; writes outputs/tables/T19_island_rate.csv
t_island_rate <- function() {
  sri <- A$served_rate_island
  names(sri) <- c("Island group","Weighted ENT patients","Weighted members","Served per 100,000")
  showtab(sri, "Table 19. Served ENT rate by island group. Unit: patients per 100,000 members of the same island", "T19_island_rate")
}

# Table 20, Served ENT rate by province, ranked. Unit: patients per 100,000 members of the same province; reads A$served_rate_prov; writes outputs/tables/T20_province_rate.csv
t_prov_rate <- function() {
  sp <- A$served_rate_prov
  sp <- sp[,c("prov_name","island","ent_wt","genpop_wt","rate_per100k")]
  names(sp) <- c("Province","Island group","Weighted ENT patients","Weighted members","Served per 100,000")
  showtab(sp, "Table 20. Served ENT rate by province, ranked. Unit: patients per 100,000 members of the same province", "T20_province_rate")
}

# Table 21, Distribution of weighted ENT patients across 516 districts. Unit: unique patients per district, pooled 2015 to 2024; reads A$district_prev; writes outputs/tables/T21_district_distribution.csv
t_district <- function() {
  dp <- A$district_prev
  q <- quantile(dp$wt_pts, c(0,.05,.25,.5,.75,.95,1))
  dq <- data.frame(Statistic=c("Minimum","5th percentile","Lower quartile","Median","Upper quartile","95th percentile","Maximum"),
                   `Weighted ENT patients in the district`=round(as.numeric(q)), check.names=FALSE)
  showtab(dq, "Table 21. Distribution of weighted ENT patients across 516 districts. Unit: unique patients per district, pooled 2015 to 2024", "T21_district_distribution")
}

# Table 22, Alignment between member residence and registered primary-care facility. Unit: members with a registered facility; reads A$mf_geo; writes outputs/tables/T22_member_facility.csv
t_mfgeo <- function() {
  mg <- A$mf_geo
  mgd <- data.frame(Measure=c("Members with a registered facility","Registered in the same province (%)","Registered in the same district (%)"),
                    Value=c(fmt(mg$tot), pctn(mg$same_prov,1), pctn(mg$same_kab,1)))
  showtab(mgd, "Table 22. Alignment between member residence and registered primary-care facility. Unit: members with a registered facility", "T22_member_facility")
}

# Table 23, Share of members registered to a facility in their own district, by province. Unit: per cent of members of the province; reads A$mf_geo_prov; writes outputs/tables/T23_member_facility_province.csv
t_mfgeo_prov <- function() {
  mp <- A$mf_geo_prov
  names(mp) <- c("Province code","Members","Registered in the same district (%)")
  showtab(mp, "Table 23. Share of members registered to a facility in their own district, by province. Unit: per cent of members of the province", "T23_member_facility_province")
}

# Table 24, ENT surgery volume by year. Unit: surgical episodes and unique operated patients; reads A$surg_vol_year; writes outputs/tables/T24_surgery_volume.csv
t_surg_vol <- function() {
  sv <- A$surg_vol_year
  sv$per_mn <- round(sv$wt_episodes/denom$jkn[match(sv$yr, denom$yr)]*1e6,0)
  names(sv) <- c("Year","Raw episodes","Weighted episodes","Raw patients","Weighted patients","Episodes per million members")
  showtab(sv, "Table 24. ENT surgery volume by year. Unit: surgical episodes and unique operated patients", "T24_surgery_volume")
}

# Table 25, ENT surgery by procedure family. Unit: surgical episodes, pooled 2017 to 2024; reads A$surgtype_mix; writes outputs/tables/T25_surgery_type.csv
t_surgtype <- function() {
  sm <- A$surgtype_mix
  names(sm) <- c("Procedure family","Raw episodes","Weighted episodes","Share (%)")
  showtab(sm, "Table 25. ENT surgery by procedure family. Unit: surgical episodes, pooled 2017 to 2024", "T25_surgery_type")
}

# Table 26, Weighted ENT surgical episodes by procedure family and year. Unit: surgical episodes; reads A$surgtype_year; writes outputs/tables/T26_surgery_type_year.csv
t_surgtype_year <- function() {
  sy <- A$surgtype_year
  w <- tidyr::pivot_wider(sy[,c("yr","surgtype","wt_ep")], names_from=yr, values_from=wt_ep)
  showtab(w, "Table 26. Weighted ENT surgical episodes by procedure family and year. Unit: surgical episodes", "T26_surgery_type_year")
}

# Table 27, ENT surgery by case-mix severity tier. Unit: surgical episodes; reads A$surg_tier; writes outputs/tables/T27_surgery_tier.csv
t_surgtier <- function() {
  st <- A$surg_tier
  names(st) <- c("Severity tier","Raw episodes","Weighted episodes","Share (%)")
  showtab(st, "Table 27. ENT surgery by case-mix severity tier. Unit: surgical episodes", "T27_surgery_tier")
}

# Table 28, ENT surgery performed as day-case. Unit: surgical claims; reads A$daycase_year; writes outputs/tables/T28_daycase.csv
t_daycase <- function() {
  dc <- A$daycase_year
  names(dc) <- c("Year","Raw day-case claims","Raw inpatient claims","Raw surgical claims","Day-case share (%)")
  showtab(dc, "Table 28. ENT surgery performed as day-case. Unit: surgical claims", "T28_daycase")
}

# Table 29, Tonsil and adenoid pathway, diagnosis to operation. Unit: unique patients, raw sample; reads A$dx_to_surgery; writes outputs/tables/T29_dx_to_surgery.csv
t_dxsurg <- function() {
  ds <- A$dx_to_surgery
  dsd <- data.frame(Measure=c("Patients with a tonsil or adenoid diagnosis","Of whom operated","Operated (%)","Median days from diagnosis to operation"),
                    Value=c(fmt(ds$n_tonsil_dx), fmt(ds$n_operated), pctn(ds$pct_operated,1), fmt(ds$median_days_dx_to_surg)))
  showtab(dsd, "Table 29. Tonsil and adenoid pathway, diagnosis to operation. Unit: unique patients, raw sample", "T29_dx_to_surgery")
}

# Table 30, ENT surgery rate by province, ranked. Unit: surgical episodes per 100,000 members; reads A$surg_rate_prov; writes outputs/tables/T30_surgery_rate_province.csv
t_surg_prov <- function() {
  sp <- A$surg_rate_prov[,c("prov_name","island","surg_wt","genpop_wt","rate_per100k")]
  names(sp) <- c("Province","Island group","Weighted surgical episodes","Weighted members","Episodes per 100,000 members")
  showtab(sp, "Table 30. ENT surgery rate by province, ranked. Unit: surgical episodes per 100,000 members", "T30_surgery_rate_province")
}

# Table 31, Otitis media and middle-ear disease, paediatric share. Unit: unique patients; reads A$otitis_peds; writes outputs/tables/T31_otitis_paediatric.csv
t_otitis <- function() {
  op <- A$otitis_peds
  opd <- data.frame(Measure=c("Patients with otitis media or middle-ear disease","Of whom aged under 18","Paediatric share (%)","Weighted otitis patients"),
                    Value=c(fmt(op$n_otitis), fmt(op$n_peds), pctn(op$pct_peds,1), fmt(op$wt_otitis)))
  showtab(opd, "Table 31. Otitis media and middle-ear disease, paediatric share. Unit: unique patients", "T31_otitis_paediatric")
}

# Table 32, Chronic suppurative otitis media within the otitis population. Unit: unique patients; reads A$csom; writes outputs/tables/T32_csom.csv
t_csom <- function() {
  cs <- A$csom
  csd <- data.frame(Measure=c("Patients with any otitis media diagnosis","Of whom with chronic suppurative otitis media",
                              "Chronic share of otitis patients (%)","Weighted patients with the chronic form"),
                    Value=c(fmt(cs$n_om), fmt(cs$n_csom), pctn(cs$pct_csom_of_om,1), fmt(cs$wt_csom)))
  showtab(csd, "Table 32. Chronic suppurative otitis media within the otitis population. Unit: unique patients", "T32_csom")
}

# Table 33, Served hearing-loss patients by year. Unit: unique patients; reads A$hearing_year; writes outputs/tables/T33_hearing_year.csv
t_hearing_year <- function() {
  hy <- A$hearing_year
  hy$per100k <- per100k(hy$wt_pts, hy$yr)
  names(hy) <- c("Year","Raw sample patients","Weighted patients","Served per 100,000 members")
  showtab(hy, "Table 33. Served hearing-loss patients by year. Unit: unique patients", "T33_hearing_year")
}

# Table 34, Served hearing-loss patients by age group. Unit: unique patients, pooled 2015 to 2024; reads A$hearing_age; writes outputs/tables/T34_hearing_age.csv
t_hearing_age <- function() {
  ha <- A$hearing_age
  ha$share <- round(ha$wt_pts/sum(ha$wt_pts)*100,1)
  names(ha) <- c("Age group","Raw sample patients","Weighted patients","Share (%)")
  showtab(ha, "Table 34. Served hearing-loss patients by age group. Unit: unique patients, pooled 2015 to 2024", "T34_hearing_age")
}

# Table 35, Served vertigo and inner-ear patients by year. Unit: unique patients; reads A$vertigo_year; writes outputs/tables/T35_vertigo_year.csv
t_vertigo <- function() {
  vy <- A$vertigo_year
  vy$per100k <- per100k(vy$wt_pts, vy$yr)
  names(vy) <- c("Year","Raw sample patients","Weighted patients","Served per 100,000 members")
  showtab(vy, "Table 35. Served vertigo and inner-ear patients by year. Unit: unique patients", "T35_vertigo_year")
}

# Table 36, Primary-care ENT patients by year. Unit: unique patients with an ENT diagnosis in primary care; reads A$fktp_year; writes outputs/tables/T36_primary_care_year.csv
t_fktp_year <- function() {
  fy <- A$fktp_year
  fy$per100k <- per100k(fy$wt, fy$yr)
  names(fy) <- c("Year","Raw sample patients","Weighted patients","Per 100,000 members")
  showtab(fy, "Table 36. Primary-care ENT patients by year. Unit: unique patients with an ENT diagnosis in primary care", "T36_primary_care_year")
}

# Table 37, Primary-care ENT contacts by diagnostic group. Unit: contacts, pooled; reads A$fktp_dx; writes outputs/tables/T37_primary_care_diagnosis.csv
t_fktp_dx <- function() {
  fd <- A$fktp_dx[,c("grp","raw","wt")]
  fd$share <- round(fd$wt/sum(fd$wt)*100,1)
  names(fd) <- c("Diagnostic group","Raw sample contacts","Weighted contacts","Share (%)")
  showtab(fd, "Table 37. Primary-care ENT contacts by diagnostic group. Unit: contacts, pooled", "T37_primary_care_diagnosis")
}

# Table 38, Referral ENT claims by setting. Unit: claims; reads A$setting_split; writes outputs/tables/T38_setting_split.csv
t_setting <- function() {
  ss <- A$setting_split
  ss$share <- round(ss$wt/sum(ss$wt)*100,1)
  names(ss) <- c("Setting","Raw claims","Weighted claims","Share (%)")
  showtab(ss, "Table 38. Referral ENT claims by setting. Unit: claims", "T38_setting_split")
}

# Table 39, Weighted ENT service contacts by year and level of care. Unit: visits and claims; reads A$util_year; writes outputs/tables/T39_utilisation_by_level.csv
t_util_year <- function() {
  uy <- A$util_year
  w <- tidyr::pivot_wider(uy[,c("yr","level","wt_visits")], names_from=level, values_from=wt_visits)
  showtab(w, "Table 39. Weighted ENT service contacts by year and level of care. Unit: visits and claims", "T39_utilisation_by_level")
}

# Table 40, Length of stay by diagnostic group. Unit: inpatient episodes; reads A$los; writes outputs/tables/T40_los_group.csv
t_los <- function() {
  lo <- A$los[,c("grp","n_inp","mean_los","median_los","q1","q3")]
  names(lo) <- c("Diagnostic group","Inpatient episodes","Mean length of stay (days)","Median","Lower quartile","Upper quartile")
  showtab(lo, "Table 40. Length of stay by diagnostic group. Unit: inpatient episodes", "T40_los_group")
}

# Table 41, Length of stay by hospital class. Unit: inpatient episodes; reads A$los_class; writes outputs/tables/T41_los_class.csv
t_los_class <- function() {
  lc <- A$los_class
  names(lc) <- c("Hospital class","Inpatient episodes","Mean length of stay (days)","Median")
  showtab(lc, "Table 41. Length of stay by hospital class. Unit: inpatient episodes", "T41_los_class")
}

# Table 42, Share of referral ENT episodes arriving through a recorded primary-care referral. Unit: referral episodes; reads A$referral_rate_year; writes outputs/tables/T42_referral_rate.csv
t_referral_rate <- function() {
  rr <- A$referral_rate_year
  names(rr) <- c("Year","Referral episodes arriving via a primary-care referral (%)")
  showtab(rr, "Table 42. Share of referral ENT episodes arriving through a recorded primary-care referral. Unit: referral episodes", "T42_referral_rate")
}

# Table 43, Type of referring facility. Unit: referral records; reads A$referrer_type; writes outputs/tables/T43_referrer_type.csv
t_referrer <- function() {
  rt <- A$referrer_type[,c("perujuk","raw","pct")]
  names(rt) <- c("Referring facility type","Raw referrals","Share (%)")
  showtab(rt, "Table 43. Type of referring facility. Unit: referral records", "T43_referrer_type")
}

# Table 44, Geography of referral. Unit: referral records; reads A$referral_geo; writes outputs/tables/T44_referral_geography.csv
t_referral_geo <- function() {
  rg <- A$referral_geo
  rgd <- data.frame(Measure=c("Referrals within the same district","Referrals crossing a district boundary","Referrals crossing a province boundary","Total referral records"),
                    Records=c(rg$same_kab, rg$cross_kab, rg$cross_prov, rg$tot))
  rgd$`Share (%)` <- round(rgd$Records/rg$tot*100,1)
  showtab(rgd, "Table 44. Geography of referral. Unit: referral records", "T44_referral_geography")
}

# Table 45, ENT referral episodes arriving through emergency. Unit: referral episodes; reads A$emergency_year; writes outputs/tables/T45_emergency.csv
t_emergency <- function() {
  ey <- A$emergency_year
  names(ey) <- c("Year","Raw emergency episodes","Total referral episodes","Weighted emergency episodes","Emergency share (%)")
  showtab(ey, "Table 45. ENT referral episodes arriving through emergency. Unit: referral episodes", "T45_emergency")
}

# Table 46, In-hospital deaths among ENT inpatient episodes by year. Unit: deaths; reads A$mort_inhosp; writes outputs/tables/T46_inhospital_deaths.csv
t_mortality <- function() {
  mi <- A$mort_inhosp
  names(mi) <- c("Year","Raw in-hospital deaths","Weighted in-hospital deaths")
  showtab(mi, "Table 46. In-hospital deaths among ENT inpatient episodes by year. Unit: deaths", "T46_inhospital_deaths")
}

# Table 47, Mortality among ENT patients. Unit: episodes and unique patients; reads A$cfr_inp, A$mort_overall; writes outputs/tables/T47_mortality.csv
t_cfr <- function() {
  cf <- A$cfr_inp
  cfd <- data.frame(Measure=c("ENT inpatient episodes","In-hospital deaths","Case fatality (%)",
                              "ENT patients in the cohort","Deaths recorded in the member file","Crude mortality (%)"),
                    Value=c(fmt(cf$n_inp), fmt(cf$n_death), pctn(cf$cfr_pct,3),
                            fmt(A$mort_overall$n_pts), fmt(A$mort_overall$deaths_pstv18), pctn(A$mort_overall$crude_pct,2)))
  showtab(cfd, "Table 47. Mortality among ENT patients. Unit: episodes and unique patients", "T47_mortality")
}

# Table 48, Tracked comorbidities among ENT patients. Unit: unique patients; reads A$comorbid; writes outputs/tables/T48_comorbidity.csv
t_comorbid <- function() {
  cb <- A$comorbid
  names(cb) <- c("Comorbidity","Patients","Share of patients with a hospital claim (%)")
  showtab(cb, "Table 48. Tracked comorbidities among ENT patients. Unit: unique patients, shares of the patients with a hospital claim", "T48_comorbidity")
}

# Table 49, Comorbidity count among ENT patients. Unit: unique patients; reads A$comorbid_count; writes outputs/tables/T49_comorbidity_count.csv
t_comorbid_count <- function() {
  cc <- A$comorbid_count
  names(cc) <- c("Number of the five counted conditions","Patients","Share (%)")
  showtab(cc, "Table 49. Comorbidity count among ENT patients. Unit: unique patients", "T49_comorbidity_count")
}

# Table 50, Intervals between consecutive ENT contacts. Unit: intervals between contacts of the same patient; reads A$visit_gap; writes outputs/tables/T50_visit_gap.csv
t_visitgap <- function() {
  vg <- A$visit_gap
  vgd <- data.frame(Measure=c("Intervals between consecutive ENT contacts","Median interval (days)","Intervals longer than a year (%)"),
                    Value=c(fmt(vg$n_gaps), fmt(vg$median_gap), pctn(vg$pct_gap_gt365,1)))
  showtab(vgd, "Table 50. Intervals between consecutive ENT contacts. Unit: intervals between contacts of the same patient", "T50_visit_gap")
}

# Table 51, ENT spend by year. Unit: claims and rupiah, weighted national projection; reads A$cost_year, A$prev_year_total; writes outputs/tables/T51_cost_year.csv
t_cost_year <- function() {
  cy <- A$cost_year
  cy$per_pt <- round(cy$total_bil_idr*1e9 / A$prev_year_total$wt_pts[match(cy$yr, A$prev_year_total$yr)])
  names(cy) <- c("Year","Claims","Total spend (IDR bn, weighted)","Mean cost per claim (IDR)","Median cost per claim (IDR)","Spend per served patient (IDR)")
  showtab(cy, paste0("Table 51. ENT spend by year, ", COST_LABEL, ". Unit: claims and rupiah, weighted national projection"), "T51_cost_year", CAP_COST)
}

# Table 51a, claimed and verified spending by year. Unit: rupiah (weighted, billions) and claims (raw sample); reads COST_BY_YEAR made in load-bundle from data/raw/ent_fkrtl_claims.csv.gz; writes outputs/tables/T51a_claimed_verified_year.csv
t_cost_claimed_verified <- function() {
  cv <- COST_BY_YEAR[, c("yr", "claimed_bil", "verified_bil", "ratio", "n_claimed", "n_verified", "n_claimed_only")]
  names(cv) <- c("Year", "Claimed spend, FKL47 (IDR bn, weighted)", "Verified spend, FKL48 (IDR bn, weighted)", "Verified as per cent of claimed",
                 "Claims with a claimed amount", "Claims with a verified amount", "Claims with a claimed but no verified amount")
  showtab(cv, "Table 51a. Claimed and verified spending by year. Unit: rupiah, weighted national projection; claims, raw sample", "T51a_claimed_verified_year")
}

# Table 52, ENT spend by category. Unit: claims and rupiah, pooled 2015 to 2024; reads A$cost_setting; writes outputs/tables/T52_cost_setting.csv
t_cost_setting <- function() {
  cs <- A$cost_setting
  cs$share <- round(cs$total_bil_idr/sum(cs$total_bil_idr)*100,1)
  names(cs) <- c("Category","Claims","Total spend (IDR bn)","Mean cost per claim (IDR)","Share of spend (%)")
  showtab(cs, paste0("Table 52. ENT spend by category, ", COST_LABEL, ". Unit: claims and rupiah, pooled 2015 to 2024"), "T52_cost_setting", CAP_COST)
}

# Table 53, Concentration of ENT spend. Unit: per cent of patients and per cent of spend; reads A$pareto; writes outputs/tables/T53_pareto.csv
t_pareto <- function() {
  pa <- A$pareto
  names(pa) <- c("Top share of patients (%)","Share of ENT spend (%)")
  showtab(pa, paste0("Table 53. Concentration of ENT spend, ", COST_LABEL, ". Unit: per cent of patients and per cent of spend"), "T53_pareto", CAP_COST)
}

# Table 54, Fifteen largest case-mix groups by ENT spend. Unit: claims and rupiah; reads A$cbg_top; writes outputs/tables/T54_case_mix_groups.csv
t_cbg <- function() {
  cg <- A$cbg_top
  names(cg) <- c("Case-mix group","Claims","Total spend (IDR bn)","Mean cost per claim (IDR)")
  showtab(cg, paste0("Table 54. Fifteen largest case-mix groups by ENT spend, ", COST_LABEL, ". Unit: claims and rupiah"), "T54_case_mix_groups", CAP_COST)
}

# Table 55, ENT surgery spend by year. Unit: rupiah, weighted projection; reads A$surg_cost_year; writes outputs/tables/T55_surgery_cost_year.csv
t_surg_cost <- function() {
  sc <- A$surg_cost_year
  sc$share <- round(sc$surg_bil/sc$all_ent_bil*100,1)
  names(sc) <- c("Year","ENT surgery spend (IDR bn)","All ENT spend (IDR bn)","Surgical claims","Surgery share of ENT spend (%)")
  showtab(sc, paste0("Table 55. ENT surgery spend by year, ", COST_LABEL, ". Unit: rupiah, weighted projection"), "T55_surgery_cost_year", CAP_COST)
}

# Table 56, Cost per ENT surgical episode. Unit: rupiah per episode, raw sample episodes; reads A$surg_cost_per_ep; writes outputs/tables/T56_surgery_cost_per_episode.csv
t_surg_cost_ep <- function() {
  se <- A$surg_cost_per_ep
  names(se) <- c("Year","Episodes","Mean cost per episode (IDR)","Median cost per episode (IDR)")
  showtab(se, paste0("Table 56. Cost per ENT surgical episode, ", COST_LABEL, ". Unit: rupiah per episode, raw sample episodes"), "T56_surgery_cost_per_episode", CAP_COST)
}

# Table 57, Length of stay for inpatient ENT surgery. Unit: inpatient surgical episodes; reads A$surg_los; writes outputs/tables/T57_surgery_los.csv
t_surg_los <- function() {
  sl <- A$surg_los
  sld <- data.frame(Measure=c("Inpatient surgical episodes","Mean length of stay (days)","Median","90th percentile"),
                    Value=c(fmt(sl$n_inp), pctn(sl$mean_los,1), fmt(sl$median_los), fmt(sl$p90_los)))
  showtab(sld, "Table 57. Length of stay for inpatient ENT surgery. Unit: inpatient surgical episodes", "T57_surgery_los")
}

# Table 58, ENT referral claims by facility ownership. Unit: claims; reads A$ownership; writes outputs/tables/T58_ownership.csv
t_ownership <- function() {
  ow <- A$ownership
  ow$share <- round(ow$wt/sum(ow$wt)*100,1)
  names(ow) <- c("Facility ownership","Raw claims","Weighted claims","Share (%)")
  showtab(ow, "Table 58. ENT referral claims by facility ownership. Unit: claims", "T58_ownership")
}

# Table 59, Served ENT rate by membership segment. Unit: patients per 1,000 members of the segment; reads A$ses_gradient; writes outputs/tables/T59_equity_segment.csv
t_ses <- function() {
  sg <- A$ses_gradient[,c("segmen","pbi","ent_wt","genpop_wt","rate_per1000")]
  names(sg) <- c("Membership segment","Subsidy status","Weighted ENT patients","Weighted members","ENT patients per 1,000 members")
  showtab(sg, "Table 59. Served ENT rate by membership segment. Unit: patients per 1,000 members of the segment", "T59_equity_segment")
}

# Table 60, ENT surgery rate by membership segment. Unit: surgical episodes per 100,000 members of the segment; reads A$ses_gradient_surg; writes outputs/tables/T60_equity_segment_surgery.csv
t_ses_surg <- function() {
  sgs <- A$ses_gradient_surg[,c("segmen","pbi","surg_wt","genpop_wt","rate_per100k")]
  names(sgs) <- c("Membership segment","Subsidy status","Weighted surgical episodes","Weighted members","Episodes per 100,000 members")
  showtab(sgs, "Table 60. ENT surgery rate by membership segment. Unit: surgical episodes per 100,000 members of the segment", "T60_equity_segment_surgery")
}

# Table 61, the concentration index and the inverse care law for ENT surgery on the canonical segment ranking; reads EQ of R/06_numbers.R; writes outputs/tables/T61_concentration_index.csv
t_ci <- function() {
  ci <- EQ$ci; icl <- EQ$icl
  cid <- data.frame(Measure = c("Concentration index for ENT surgery (Kakwani)", "Segment ranking used by the index", "Number of segments entering the index",
                                "Inverse-care-law ratio, non-subsidised to subsidised", "ENT surgery rate, subsidised segments (per 100,000)",
                                "ENT surgery rate, non-subsidised segments (per 100,000)"),
                    Value = c(sprintf("%.3f", ci$CI), ci$rank, as.character(ci$n_seg), sprintf("%.2f", icl$icl_aggregate), sprintf("%.1f", icl$r_pbi), sprintf("%.1f", icl$r_nonpbi)))
  showtab(cid, "Table 61. Equity summary for ENT surgery. Unit: index on the canonical segment ranking", "T61_concentration_index")
}

# Table 62, what each class of number can bear; reads the anchor gate table (the gap of the referral outpatient series); writes outputs/tables/T62_reading_rules.csv
t_reading <- function() {
  u <- fam("utilisation_national_level"); u <- u[u$reproducible == "yes" & u$stratum == "RJTL", ]
  gp <- abs(u$gap)
  rd <- data.frame(
    `Class of number` = c("Weighted patient counts", "Weighted claim and episode counts", "Rupiah totals", "Rates per 100,000 or 1,000 members",
                          "Shares within the served population", "Ratios between provinces, segments, groups or years", "Rates for 2024",
                          "District-level counts", "Hearing-loss treatment", "Primary-care visit totals"),
    `How the number may be read` = c(
      "As an order of magnitude on the scale of the sample, not as a national count",
      sprintf("As an order of magnitude on the scale of the sample; the published national series of referral outpatient visits is %s to %s per cent higher", f(min(gp), 0), f(max(gp), 0)),
      "For comparison between years and categories, not as a national budget figure",
      "For comparison across places, groups and years, not as levels, because numerator and denominator sit on different scales",
      "As sound, because numerator and denominator are both inside the sample",
      "As sound; the findings of the paper rest on ratios",
      "As above, with a membership denominator that has no published source on disk, because the published series ends in 2023",
      "As a distribution only, never ranked or mapped, because a one per cent sample thins out below province level",
      "As not measurable, because hearing devices are not fee-for-service claim items",
      "As not comparable with the published national series, which the sample tables held here could not reproduce"),
    check.names = FALSE)
  showtab(rd, "Table 62. What each class of number in this report can bear. Unit: reading rules derived from the anchor gate", "T62_reading_rules")
}

# Table 63, named gaps in the evidence; reads A$cbg_top for the numeric case-mix codes; writes outputs/tables/T63_named_gaps.csv
t_gaps <- function() {
  cg <- A$cbg_top; cg$nm <- gsub("\\s+", " ", trimws(cg$cbg)); num_cg <- cg[grepl("^[0-9]+$", cg$nm), ]
  codes <- if (nrow(num_cg) > 0) sprintf("%s of the fifteen largest spend groups %s a bare numeric code from before 2017 (%s) and carry%s %s billion rupiah%s",
                                         c("One", "Two", "Three", "Four", "Five")[min(nrow(num_cg), 5)], ifelse(nrow(num_cg) == 1, "is", "are"), paste(num_cg$nm, collapse = " and "),
                                         ifelse(nrow(num_cg) == 1, "s", ""), f(sum(num_cg$total_bil_idr), 0), ifelse(nrow(num_cg) == 1, "", " between them")) else
                                         "None of the fifteen largest spend groups is a bare numeric code"
  gp <- data.frame(
    Gap = c("Hearing aids and cochlear implants", "Primary-care visit anchors", "The 2024 membership denominator", "Sinus surgery as a separate family",
            "Surgical series before 2017", "Numeric case-mix codes before 2017", "Provider identity", "Design-based variance"),
    `What is missing` = c(
      "Devices are not fee-for-service claim items in JKN, so the treatment of a major ear, nose and throat disability generates no claim",
      "Outpatient and inpatient primary-care visits cannot be separated from capitation records in the sample tables held here, so 18 published anchors are recorded and not reproduced",
      "The published DJSN series on disk ends in 2023, and the figure of 277.86 million members used for 2024 has no on-disk source",
      "The case-mix text that names mastoid work also names sinus work, so combined groups are assigned to ear and mastoid surgery and sinus procedures cannot be separated",
      "The case-mix field is numeric before 2017, so no procedure family can be read and no surgical series can begin earlier",
      codes,
      "The sample holds no hospital identifier; the finest facility resolution is ownership, class and province",
      "Cluster and stratum identifiers are not used, so every estimate is a weighted point with a raw denominator beside it and no standard error"),
    check.names = FALSE)
  showtab(gp, "Table 63. Named gaps. Unit: gaps in the evidence, stated rather than estimated", "T63_named_gaps")
}

# Table 64, the reproduction path from the published values to the paper; writes outputs/tables/T64_reproducibility.csv
t_repro <- function() {
  rp <- data.frame(
    Step = c("Anchor transcription", "Anchor gate", "Corruption probe", "Engine", "Raw rows", "Paper"),
    Artefact = c("data/published_values.csv", "R/sql_engine/02_anchor_gate.R, written to data/frozen/anchor/", "R/sql_engine/02_anchor_gate.R in probe mode",
                 "R/sql_engine/01_engine_ent_hearing.R, written to data/frozen/ent_hearing_jkn_aggregates.rds",
                 "R/00_extract.R, written to data/raw/; R/cost_from_claims.R and R/comorbidity.R",
                 "report_ent_hearing_EN.qmd and sections/, rendered from data/frozen/ and data/raw/"),
    `What the step establishes` = c(
      "89 published values with workbook, sheet and column recorded; 43 gated, with bands fixed before the comparison",
      "The gate verdict family by family, with the held-out anchors computed only afterwards",
      "The gate rejects a corrupted value: the passing count falls from 29 to 28",
      "67 aggregate tables from the regular sample; the run of 5 September 2026 reproduced every aggregate of the August build, 228,726 patients by 36 columns, and differed only in row order and the build timestamp",
      "The raw hospital claims of the case patients with the claimed (FKL47) and the verified (FKL48) amount, and the raw primary-care rows, so that comorbidity, every cost table and the primary-care series are computed in R from rows; the cost code is first run on the claimed amount and must return the frozen tables of the engine exactly",
      "One source renders the page and every exhibit, so the text and the tables cannot diverge; every number in the text is registered once"),
    check.names = FALSE)
  showtab(rp, "Table 64. Reproduction path. Unit: pipeline steps", "T64_reproducibility")
}

# Table 65, the engine metadata as recorded in the bundle; reads A$meta; writes outputs/tables/T65_engine_metadata.csv
t_meta <- function() {
  mt <- A$meta
  mtd <- data.frame(Field = c("Source", "Case definition", "Surgery definition", "Excluded by benefit design", "Years", "Weight", "Claim rows scanned", "Patients in the claim universe"),
                    Value = c(mt$source, mt$case_def, mt$surg_def, mt$excl_def, mt$years, mt$weight, fmt(mt$mh_rows), fmt(mt$mh_pids)))
  showtab(mtd, "Table 65. Engine metadata as recorded in the bundle. Unit: engine parameters", "T65_engine_metadata")
}

# Table of the hypotheses read against the evidence; reads the number register; writes outputs/tables/hypothesis_verdict.csv
t_hyp_verdict <- function() {
  d <- data.frame(
    Hypothesis = c("H1 Served population", "H2 Conditions that reach care", "H3 Primary care and the hospital", "H4 Surgery", "H5 Cost", "H6 Inequality between members", "H7 Geography"),
    Verdict = c("Supported", "Supported", "Supported", "Supported", "Supported in part", "Supported", "Supported"),
    `Evidence in the claims` = c(
      sprintf("The served rate rose %s-fold against %s-fold for the membership, and fell by %s between 2019 and 2020.", N$rate_fold$text, N$mem_fold$text, N$pand_drop$text),
      sprintf("Vertigo and inner-ear disease are %s and otitis media %s of the patients; hearing loss is %s.", N$strata_vert$text, N$strata_om$text, N$strata_hl$text),
      sprintf("%s of the patients are seen in primary care only; hearing loss is %s of primary-care patients and %s of hospital patients; the recorded referral was %s in 2015.", N$route_fktp$text, N$fk_hl$text, N$rf_hl$text, N$ref15$text),
      sprintf("There are %s served patients for each surgical episode; tonsil and adenoid work is %s of the episodes and %s of the episodes are at the minor tier; the day-case share rose from %s to %s; the surgical rate fell by %s in 2020 against %s for the served rate.", N$pat_per_surg$text, N$st_ton$text, N$tier_min$text, N$dc17$text, N$dc24$text, N$svr_drop$text, N$pand_drop$text),
      sprintf("Inpatient claims carry %s of the spend and the top 10 per cent of patients carry %s; the nominal mean cost of a surgical episode fell by %s, and no deflator is applied, so the real change is not read.", N$cs_inpall_share$text, N$par10$text, N$sc_mean_chg$text),
      sprintf("The ratio between the highest and the lowest segment is %s for consultation and %s for surgery.", N$ses_ratio$text, N$sg_ratio$text),
      sprintf("Maluku-Papua is served at %s per 100,000 members against at least %s in the other island groups; %s of referral records stay in the district; the surgical ratio between provinces is %s against %s for consultation.", N$isl_mp$text, N$isl_lo5$text, N$rg_same$text, N$sprov_ratio$text, N$prov_ratio$text)),
    check.names = FALSE)
  ex_tab(d, "hypothesis_verdict")
}

# Corrections of the earlier edition, printed value and value now shown; reads A (the corrected series), A$fktp_year_rows and the number register; writes outputs/tables/corrections.csv
t_corrections <- function() {
  fr <- A$fktp_year_rows; fn <- A$fktp_year
  sv0 <- A$surg_vol_year
  d <- data.frame(
    Item = c("Weighted primary-care patients, 2015", "Weighted primary-care patients, 2024", "Primary-care patients per 100,000 members, 2015", "Primary-care patients per 100,000 members, 2024",
             "Weighted operated patients, 2017", "Weighted operated patients, 2024",
             "Surgical episodes per million members, 2017", "Fastest growing diagnostic group, 2015 to 2024",
             "Fastest growing family of operations, 2017 to 2024", "Age profile of hearing-loss patients (18-39, 40-59, 60 and over, under 18, per cent)",
             "Subsidised segments, share of members and of patients (per cent)", "Recovery of the surgical rate after 2020",
             "Weighted ear, nose and throat patients carried by the closed cohort of members present in every roster"),
    `Edition 5` = c(fmt(yv(fr, 2015, "wt")), fmt(yv(fr, 2024, "wt")), fmt(per100k(yv(fr, 2015, "wt"), 2015)), fmt(per100k(yv(fr, 2024, "wt"), 2024)),
                    fmt(yv(sv0, 2017, "wt_pts", "yr")), fmt(yv(sv0, 2024, "wt_pts", "yr")),
                    "231", "Hearing loss, 4.5-fold against 3.7-fold for all patients", "Tonsil and adenoid operations",
                    "23.3, 28.5, 25.2, 17.6", "61.2 and 33.7", "Above the rate of 2018 in 2022 and above the rate of 2019 in 2023", "Not changed"),
    `Edition 6` = c(fmt(yv(fn, 2015, "wt")), fmt(yv(fn, 2024, "wt")), fmt(per100k(yv(fn, 2015, "wt"), 2015)), fmt(per100k(yv(fn, 2024, "wt"), 2024)),
                    fmt(OPER$wt_pts[OPER$yr == 2017]), fmt(OPER$wt_pts[OPER$yr == 2024]),
                    N$svr17$text, paste0("Vertigo and inner-ear disease, ", N$vert_fold$text, "-fold against ", N$w_fold$text, "-fold for all patients; hearing loss ", N$hl_fold$text, "-fold"),
                    paste0("Ear and mastoid operations, ", N$st_ear_fold$text, "-fold against ", N$st_ton_fold$text, "-fold for tonsil and adenoid operations"),
                    paste(N$hear_a1839$text, N$hear_a4059$text, N$hear_a60$text, N$hear_u18$text, sep = ", "), paste(N$sub_mem$text, "and", N$sub_pat$text),
                    paste0("Above the rate of 2018 in 2023 and above the rate of 2019 only in 2024"), "Not changed"),
    Reason = c("Contact rows printed as patients", "Contact rows printed as patients", "Contact rows printed as patients", "Contact rows printed as patients",
               "Weighted episodes printed as weighted patients", "Weighted episodes printed as weighted patients",
               "The text did not agree with the table", "The text did not agree with the table", "The text did not agree with the table", "The text did not agree with the table",
               "The text did not agree with the table", "The text did not agree with the table", "No change"),
    check.names = FALSE)
  d <- d[d$Reason != "No change", ]
  ex_tab(d, "corrections")
}

# Revision history: editions 1 to 5 as published (edition 5 is built from the cost tables, every changed rupiah figure listed with its edition 4 value) and edition 6;
# reads A, A$ed4_cost, the number register; writes outputs/tables/revision_history.csv
t_revision <- function() {
  old <- A$ed4_cost; old_cs <- old$cost_setting
  spp <- function(cyt, yr) cyt$total_bil_idr[cyt$yr == yr] * 1e9 / A$prev_year_total$wt_pts[A$prev_year_total$yr == yr]
  chg <- function(lbl, o, n, f = fmt) sprintf("%s %s to %s", lbl, f(o), f(n))
  oc <- old$cost_year; nc <- A$cost_year
  ed5 <- paste0(
    "Cost on the verified amount (FKL48) instead of the claimed amount (FKL47), per the ARC process standard (PI decision of 7 November 2026): every rupiah figure and every figure derived from cost is rebuilt in R from the raw hospital claims; the same code run on FKL47 first reproduced the edition 4 cost tables exactly. Table 51a (claimed and verified spending by year) is added. Changed figures, edition 4 to edition 5: ",
    paste(c(
      chg("weighted spend 2015 (IDR bn)", oc$total_bil_idr[oc$yr == 2015], nc$total_bil_idr[nc$yr == 2015]), chg("2024", oc$total_bil_idr[oc$yr == 2024], nc$total_bil_idr[nc$yr == 2024]),
      chg("pooled 2015-2024 (IDR bn)", sum(old_cs$total_bil_idr), sum(A$cost_setting$total_bil_idr)),
      chg("surgery spend 2024 (IDR bn)", old$surg_cost_year$surg_bil[old$surg_cost_year$yr == 2024], A$surg_cost_year$surg_bil[A$surg_cost_year$yr == 2024]),
      chg("spend per served patient 2015 (IDR)", spp(oc, 2015), spp(nc, 2015)), chg("2024", spp(oc, 2024), spp(nc, 2024)),
      chg("mean cost per claim 2015 (IDR)", oc$mean_cost[oc$yr == 2015], nc$mean_cost[nc$yr == 2015]), chg("2024", oc$mean_cost[oc$yr == 2024], nc$mean_cost[nc$yr == 2024]),
      chg("median cost per claim 2015 (IDR)", oc$median_cost[oc$yr == 2015], nc$median_cost[nc$yr == 2015]), chg("2024", oc$median_cost[oc$yr == 2024], nc$median_cost[nc$yr == 2024]),
      chg("mean cost per surgical episode 2017 (IDR)", old$surg_cost_per_ep$mean_cost_per_ep[old$surg_cost_per_ep$yr == 2017], A$surg_cost_per_ep$mean_cost_per_ep[A$surg_cost_per_ep$yr == 2017]),
      chg("2024", old$surg_cost_per_ep$mean_cost_per_ep[old$surg_cost_per_ep$yr == 2024], A$surg_cost_per_ep$mean_cost_per_ep[A$surg_cost_per_ep$yr == 2024]),
      sprintf("share of spend carried by the top 1, 5, 10 and 20 per cent of patients %s to %s per cent", paste(old$pareto$spend_share, collapse = ", "), paste(A$pareto$spend_share, collapse = ", ")),
      paste0("spend by category (IDR bn): ", paste(sprintf("%s %s to %s", A$cost_setting$kategori, fmt(old_cs$total_bil_idr[match(A$cost_setting$kategori, old_cs$kategori)]), fmt(A$cost_setting$total_bil_idr)), collapse = "; "))
    ), collapse = "; "),
    ". The remaining values of Tables 51 to 56 and the text that quotes them follow the same change. Three sentences of the text were corrected against the tables: the non-surgical inpatient and outpatient spend, the spend of the cerebral infarction case-mix group and the year of the lowest spend per served patient.")
  ed6 <- paste0(
    "Rewritten as a paper in the house style of the CKG impact report: an abstract, eight research questions, a framework with seven hypotheses written after the earlier editions, a data section with the anchor gate, methods, results by question, discussion, data still required, answers, 15 checked references, a code map and this revision history; English only. All 65 tables and 37 figures of edition 5 are kept (Appendix A.3). Every number in the text comes from the number register. Corrections, edition 5 to edition 6 (Appendix A.2): primary-care patients by year are now unique patients (2015: ",
    fmt(yv(A$fktp_year_rows, 2015, "wt")), " to ", fmt(yv(A$fktp_year, 2015, "wt")), "; 2024: ", fmt(yv(A$fktp_year_rows, 2024, "wt")), " to ", fmt(yv(A$fktp_year, 2024, "wt")),
    "); weighted operated patients are now counted once a year (2024: ", fmt(A$surg_vol_year_old$wt_pts[A$surg_vol_year_old$yr == 2024]), " to ", fmt(OPER$wt_pts[OPER$yr == 2024]),
    "); the sentences that disagreed with the tables were rewritten from the tables. Statements without a computed source or a checked reference were removed (comparisons with consumer prices, with other chronic diseases and with the clinical literature on the share of children). Writing: the directorate rules of 18 November 2026, then a language pass by Codex Luna; every change was read against the earlier text.")
  rev <- list(
    c("1", "2 August 2026", "First edition."),
    c("2", "5 September 2026", "Rebuilt to the depth contract: the engine was re-run and all 67 aggregates reproduced; an external anchor gate on 89 published DJSN values was added (43 gated, 6 held out, 18 not reproduced; verdict fail) with the Papua adjudication. The August editions were archived."),
    c("3", "8 September 2026", "Executable technical edition with every source block visible; text and numbers as in edition 2."),
    c("4", "7 November 2026", "ARC house layout, one Quarto source reading its inputs from the folder; every table except three identical to edition 3. Corrections: (1) the shares of the tracked comorbidities are over the 95,301 patients with a hospital claim and not over all 228,726 patients (acute respiratory infection 10.0 to 24.0, hypertension 9.6 to 23.1, diabetes 4.6 to 11.1, ischaemic heart disease 3.8 to 9.1, allergic rhinitis 3.5 to 8.5, stroke 3.5 to 8.3, asthma 2.4 to 5.7, tuberculosis 2.2 to 5.4 per cent); (2) the share of patients with three or more of the five counted conditions fell from 8.1 to 4.7 per cent, because a missing diagnosis field had been counted as a condition; (3) the text on tracked comorbidities was rewritten to five counted conditions; (4) section references were corrected."),
    c("5", "8 November 2026", ed5),
    c("6", "19 November 2026", ed6),
    c("7", "24 November 2026", "Reader language: builder terms and references to builder appendices removed from the reader's text; no number changed."),
    c("8", "26 November 2026", "English wording revised throughout under the ARC Editorial Standard (substantive prose edit). Numbers, exhibits and pages unchanged."))
  d <- data.frame(Edition = vapply(rev, `[`, "", 1), Date = vapply(rev, `[`, "", 2), `What changed` = vapply(rev, `[`, "", 3), check.names = FALSE)
  ex_tab(d, "revision_history")
}
