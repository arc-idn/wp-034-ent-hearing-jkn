# Step 7. Figures of the paper, one function per figure. Each returns the ggplot that its chunk in the text prints; the title, the note and the source
# of each figure are written in its caption in the text. Reads the objects of R/03_load.R and R/06_numbers.R, the chart theme and the colours of
# R/04_house.R; every figure also writes the numbers it shows to outputs/tables/<figure>_fig<n>.csv. The axes are black lines on every chart (theme_arc).

# Figure: The sample roster is larger than the published membership in every year; drawn here (black axes, report palette)
f_anchor_member <- function() {
  d <- fam("membership_national_level")
  ggplot(d, aes(x=year)) +
    geom_col(aes(y=gap, fill=gated), width=.62) +
    geom_hline(yintercept=c(-2,2), linetype="22", colour=RED) +
    scale_fill_manual(values=c(no=GREY, yes=NAVY), name="Gated") +
    scale_x_continuous(breaks=2015:2023) +
    labs(x=NULL, y="Gap (%)") + th()
}

# Figure: Twenty-nine of thirty-four provinces sit on the line; drawn here (black axes, report palette)
f_anchor_prov <- function() {
  pp2 <- fam("membership_province_share")
  ggplot(pp2, aes(x=published_value, y=reproduced_value)) +
    geom_abline(slope=1, intercept=0, linetype="22", colour=GREY) +
    geom_point(aes(colour=abs(gap)>15), size=2.6) +
    ggrepel::geom_text_repel(data=subset(pp2, abs(gap)>15), aes(label=stratum), size=3, colour=RED, max.overlaps=20) +
    scale_colour_manual(values=c(`FALSE`=NAVY, `TRUE`=RED), guide="none") +
    scale_x_log10() + scale_y_log10() +
    labs(x="Published share of national members (%)", y="Sample share of national members (%)") + th()
}

# Figure: The sample carries too many class I and II members and too few class III; drawn here (black axes, report palette)
f_anchor_class <- function() {
  cc <- fam("membership_ward_class_share")
  d <- rbind(data.frame(kls=cc$stratum, v=cc$published_value, src="DJSN published"),
             data.frame(kls=cc$stratum, v=cc$reproduced_value, src="Sample weighted"))
  ggplot(d, aes(x=kls, y=v, fill=src)) + geom_col(position="dodge", width=.62) +
    scale_fill_manual(values=c(`DJSN published`=NAVY, `Sample weighted`=AMBER), name=NULL) +
    labs(x="Entitlement ward class", y="Share of members (%)") + th()
}

# Figure: Referral outpatient volume is short of the published series in every year; drawn here (black axes, report palette)
f_anchor_util <- function() {
  d <- fam("utilisation_national_level"); d <- d[d$reproducible=="yes",]
  ggplot(d, aes(x=year, y=gap, colour=stratum)) +
    geom_hline(yintercept=0, colour=GREY, linewidth=.4) +
    geom_line(linewidth=1) + geom_point(size=2.4) +
    scale_colour_manual(values=c(RJTL=NAVY, RITL=AMBER), name=NULL,
      labels=c(RITL="Referral inpatient", RJTL="Referral outpatient")) +
    scale_x_continuous(breaks=2015:2023) +
    labs(x=NULL, y="Gap (%)") + th()
}

# Figure: The ratio does not survive either, and it fails in the same direction every time; drawn here (black axes, report palette)
f_anchor_rate <- function() {
  d <- fam("utilisation_rate_per_1000_members")
  d$lab <- paste0(d$stratum," ",d$year)
  ggplot(d, aes(x=reorder(lab, gap), y=gap, fill=stratum)) +
    geom_col(width=.6) + coord_flip() +
    geom_hline(yintercept=c(-10,10), linetype="22", colour=RED) +
    scale_fill_manual(values=c(RJTL=NAVY, RITL=AMBER), name=NULL,
      labels=c(RITL="Referral inpatient", RJTL="Referral outpatient")) +
    labs(x=NULL, y="Gap (%)") + th()
}

# Figure: Primary care contributes twice as many ENT patients as hospital claims; reads A$cohort_flow; drawn here (black axes, report palette)
f_cohort <- function() {
  d <- data.frame(step=factor(c("Roster","Any referral claim","ENT referral dx","ENT primary care","Analytic cohort"),
          levels=rev(c("Roster","Any referral claim","ENT referral dx","ENT primary care","Analytic cohort"))),
         n=c(A$cohort_flow$member_cohort, A$cohort_flow$any_fkrtl_claim, A$cohort_flow$ent_dx_pts,
             A$cohort_flow$fktp_ent_pts, A$cohort_flow$analytic_cohort))
  ggplot(d, aes(x=step, y=n)) + geom_col(fill=NAVY, width=.62) +
    geom_text(aes(label=fmt(n)), hjust=-0.08, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(labels=scales::comma, breaks=c(0, 1e6, 2e6), expand=expansion(mult=c(0,.16))) +
    labs(x=NULL, y="Unique members, raw sample") + th()
}

# Figure: Vertigo, not deafness, is what the scheme mostly sees; reads A$strata_patient; drawn here (black axes, report palette)
f_strata <- function() {
  d <- A$strata_patient
  ggplot(d, aes(x=reorder(grp, pct_w), y=pct_w)) + geom_col(fill=BLUE, width=.6) +
    geom_text(aes(label=paste0(pct_w,"%")), hjust=-0.12, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.14))) +
    labs(x=NULL, y="Share of served ENT patients (%)") + th()
}

# Figure: The served rate doubles over the decade, with a pandemic trough in 2020 and 2021; reads A$prev_year_total; drawn here (black axes, report palette)
f_prev_year <- function() {
  pv <- A$prev_year_total; pv$per100k <- per100k(pv$wt_pts, pv$yr)
  ggplot(pv, aes(x=yr, y=per100k)) +
    geom_line(colour=NAVY, linewidth=1.1) + geom_point(colour=NAVY, size=2.6) +
    geom_text(aes(label=fmt(per100k)), vjust=-1.0, size=3, colour=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14))) +
    labs(x=NULL, y="Served ENT patients per 100,000 members") + th()
}

# Figure: Growth is driven by new entrants rather than by returning patients; reads A$incidence, A$prev_year_total; drawn here (black axes, report palette)
f_incidence <- function() {
  inc <- A$incidence; inc$per100k <- per100k(inc$wt_new, inc$yr)
  pv <- A$prev_year_total; pv$per100k <- per100k(pv$wt_pts, pv$yr)
  d <- rbind(data.frame(yr=pv$yr, v=pv$per100k, s="All served patients"),
             data.frame(yr=inc$yr, v=inc$per100k, s="First observed contact"))
  ggplot(d, aes(x=yr, y=v, colour=s)) + geom_line(linewidth=1) + geom_point(size=2.2) +
    scale_colour_manual(values=c(`All served patients`=NAVY, `First observed contact`=TEAL), name=NULL) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(x=NULL, y="Per 100,000 members") + th()
}

# Figure: Every diagnostic group falls in 2020 and every one recovers above its pre-pandemic level; reads A$subgrp_year; drawn here (black axes, report palette)
f_subgrp <- function() {
  sg <- A$subgrp_year
  ggplot(sg, aes(x=yr, y=wt_pts/1000, colour=grp)) + geom_line(linewidth=.9) + geom_point(size=1.6) +
    scale_colour_manual(values=COLS7, name=NULL) + yrx() +
    scale_y_continuous(limits=c(0,NA), labels=scales::comma) +
    guides(colour=guide_legend(nrow=3)) +
    labs(x=NULL, y="Weighted patients (thousands)") + th()
}

# Figure: The served population is more female and younger than the membership; reads A$table1; drawn here (black axes, report palette)
f_table1 <- function() {
  t1x <- A$table1
  t1x <- t1x[t1x$char %in% c("Sex","Age Group","Jenis Kelamin","Kelompok Usia") & !is.na(t1x$GeneralPop),]
  d <- rbind(data.frame(lvl=t1x$level, char=t1x$char, v=t1x$Overall, src="Served ENT patients"),
             data.frame(lvl=t1x$level, char=t1x$char, v=t1x$GeneralPop, src="All JKN members"))
  ggplot(d, aes(x=lvl, y=v, fill=src)) + geom_col(position="dodge", width=.65) +
    facet_wrap(~char, scales="free_x") +
    scale_fill_manual(values=c(`Served ENT patients`=NAVY, `All JKN members`=GREY), name=NULL) +
    labs(x=NULL, y="Share (%)") + th()
}

# Figure: Ward class and island separate the served population from the insured one; reads A$repr_index; drawn here (black axes, report palette)
f_repr <- function() {
  ri <- A$repr_index
  ri$lab <- paste0(ri$level)
  ggplot(ri, aes(x=reorder(lab, repr), y=repr, fill=repr>=1)) +
    geom_col(width=.62) + geom_hline(yintercept=1, colour=NAVY, linewidth=.5) + coord_flip() +
    scale_fill_manual(values=c(`TRUE`=TEAL, `FALSE`=RED), guide="none") +
    facet_wrap(~char, scales="free_y", ncol=2) +
    labs(x=NULL, y="Representation ratio") + th(10)
}

# Figure: Nearly three fifths of ENT patients never reach a hospital; reads A$coverage; drawn here (black axes, report palette)
f_coverage <- function() {
  cv2 <- A$coverage
  ggplot(cv2, aes(x=reorder(grpc, pct), y=pct)) + geom_col(fill=TEAL, width=.6) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.12, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x=NULL, y="Share of served ENT patients (%)") + th()
}

# Figure: Maluku and Papua are served at less than a third of the rate of anywhere else; reads A$served_rate_island; drawn here (black axes, report palette)
f_island_rate <- function() {
  d <- A$served_rate_island; d <- d[d$island!="Tidak diketahui" & d$island!="Unknown",]
  ggplot(d, aes(x=reorder(island, rate_per100k), y=rate_per100k)) +
    geom_col(fill=NAVY, width=.6) + geom_text(aes(label=fmt(rate_per100k)), hjust=-0.1, size=3.2, colour=NAVY) +
    coord_flip() + scale_y_continuous(expand=expansion(mult=c(0,.15))) +
    labs(x=NULL, y="Served ENT patients per 100,000 members") + th()
}

# Figure: Bali is served at seven times the rate of Papua; reads A$served_rate_prov; drawn here (black axes, report palette)
f_prov_rate <- function() {
  d <- A$served_rate_prov; d <- d[!grepl("diketahui|Unknown", d$prov_name),]
  ggplot(d, aes(x=reorder(prov_name, rate_per100k), y=rate_per100k, fill=island)) +
    geom_col(width=.7) + coord_flip() + scale_fill_manual(values=COLS7, name=NULL) +
    labs(x=NULL, y="Served ENT patients per 100,000 members") + th(10)
}

# Figure: Half of Indonesia's districts contribute fewer than 17,000 weighted ENT patients in a decade; reads A$district_prev; drawn here (black axes, report palette)
f_district <- function() {
  dp <- A$district_prev
  ggplot(dp, aes(x=wt_pts)) + geom_histogram(bins=48, fill=BLUE, colour="white", linewidth=.2) +
    scale_x_continuous(labels=scales::comma) +
    labs(x="Weighted ENT patients in the district", y="Districts") + th()
}

# Figure: In most provinces nearly nine members in ten are registered locally; reads A$mf_geo_prov; drawn here (black axes, report palette)
f_mfgeo <- function() {
  mp2 <- A$mf_geo_prov
  ggplot(mp2, aes(x=pct_same_kab)) + geom_histogram(bins=24, fill=BLUE, colour="white", linewidth=.2) +
    labs(x="Members registered in their own district (%)", y="Provinces") + th()
}

# Figure: Surgical volume nearly doubles, and loses two years to the pandemic on the way; reads A$surg_vol_year; drawn here (black axes, report palette)
f_surg_vol <- function() {
  sv <- A$surg_vol_year; sv <- sv[sv$yr>=2017,]
  sv$per_mn <- round(sv$wt_episodes/denom$jkn[match(sv$yr, denom$yr)]*1e6,0)
  ggplot(sv, aes(x=yr, y=per_mn)) + geom_col(fill=NAVY, width=.6) +
    geom_text(aes(label=fmt(per_mn)), vjust=-0.6, size=3.2, colour=NAVY) +
    scale_x_continuous(breaks=2017:2024, labels=function(x) paste0("'",substr(x,3,4))) +
    scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14))) +
    labs(x=NULL, y="ENT surgical episodes per million members") + th()
}

# Figure: Tonsil and adenoid work is three fifths of ENT surgery and grows fastest; reads A$surgtype_year; drawn here (black axes, report palette)
f_surgtype <- function() {
  sy <- A$surgtype_year
  ggplot(sy, aes(x=yr, y=wt_ep, fill=surgtype)) + geom_area(alpha=.9) +
    scale_fill_manual(values=c(NAVY,TEAL,AMBER,RED), name=NULL) +
    scale_x_continuous(breaks=2017:2024, labels=function(x) paste0("'",substr(x,3,4))) +
    scale_y_continuous(labels=scales::comma) + guides(fill=guide_legend(nrow=2)) +
    labs(x=NULL, y="Weighted surgical episodes") + th()
}

# Figure: Nineteen ENT operations in twenty are coded at the minor tier; reads A$surg_tier; drawn here (black axes, report palette)
f_surgtier <- function() {
  st2 <- A$surg_tier
  ggplot(st2, aes(x=reorder(surgtier, pct), y=pct)) + geom_col(fill=AMBER, width=.55) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.12, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x=NULL, y="Share of surgical episodes (%)") + th()
}

# Figure: One ENT operation in four is now a day case, up from one in fifteen; reads A$daycase_year; drawn here (black axes, report palette)
f_daycase <- function() {
  dc <- A$daycase_year; dc <- dc[!is.na(dc$pct_daycase),]
  ggplot(dc, aes(x=yr, y=pct_daycase)) + geom_line(colour=TEAL, linewidth=1.1) + geom_point(colour=TEAL, size=2.6) +
    geom_text(aes(label=pct_daycase), vjust=-1.1, size=3, colour=TEAL) +
    scale_x_continuous(breaks=2017:2024, labels=function(x) paste0("'",substr(x,3,4))) +
    scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.16))) +
    labs(x=NULL, y="Day-case share (%)") + th()
}

# Figure: The surgical gap between provinces is five times wider than the consultation gap; reads A$surg_rate_prov; drawn here (black axes, report palette)
f_surg_prov <- function() {
  d <- A$surg_rate_prov; d <- d[!grepl("diketahui|Unknown", d$prov_name),]
  ggplot(d, aes(x=reorder(prov_name, rate_per100k), y=rate_per100k, fill=island)) +
    geom_col(width=.7) + coord_flip() + scale_fill_manual(values=COLS7, name=NULL) +
    labs(x=NULL, y="ENT surgical episodes per 100,000 members") + th(10)
}

# Figure: Nearly half the middle-ear disease the scheme records is already chronic; reads A$csom; drawn here (black axes, report palette)
f_csom <- function() {
  cs2 <- A$csom
  d <- data.frame(g=c("Chronic suppurative form","Other otitis media"),
                  n=c(cs2$n_csom, cs2$n_om-cs2$n_csom))
  d$p <- round(d$n/sum(d$n)*100,1)
  ggplot(d, aes(x="", y=p, fill=g)) + geom_col(width=.55) + coord_flip() +
    geom_text(aes(label=paste0(p,"%")), position=position_stack(vjust=.5), colour="white", size=3.6) +
    scale_fill_manual(values=c(`Chronic suppurative form`=RED, `Other otitis media`=NAVY), name=NULL) +
    labs(x=NULL, y="Share of otitis patients (%)") + th()
}

# Figure: Hearing loss grows faster than vertigo and stays an order of magnitude smaller; reads A$hearing_year, A$vertigo_year; drawn here (black axes, report palette)
f_hearing <- function() {
  hy <- A$hearing_year; hy$per100k <- per100k(hy$wt_pts, hy$yr)
  vy <- A$vertigo_year; vy$per100k <- per100k(vy$wt_pts, vy$yr)
  d <- rbind(data.frame(yr=hy$yr, v=hy$per100k, s="Hearing loss (H90/H91)"),
             data.frame(yr=vy$yr, v=vy$per100k, s="Vertigo and inner ear (H80-H83)"))
  ggplot(d, aes(x=yr, y=v, colour=s)) + geom_line(linewidth=1.05) + geom_point(size=2.3) +
    scale_colour_manual(values=c(`Hearing loss (H90/H91)`=RED, `Vertigo and inner ear (H80-H83)`=NAVY), name=NULL) +
    yrx() + scale_y_continuous(limits=c(0,NA)) + guides(colour=guide_legend(nrow=2)) +
    labs(x=NULL, y="Served patients per 100,000 members") + th()
}

# Figure: Primary care and hospital outpatient carry the volume; inpatient is a thin band throughout; reads A$util_year; drawn here (black axes, report palette)
f_util <- function() {
  uy <- A$util_year
  ggplot(uy, aes(x=yr, y=wt_visits, fill=level)) + geom_col(position="stack", width=.68) +
    scale_fill_manual(values=c(NAVY,BLUE,AMBER), name=NULL) + yrx() +
    scale_y_continuous(labels=scales::comma) + guides(fill=guide_legend(nrow=1)) +
    labs(x=NULL, y="Weighted contacts") + th()
}

# Figure: Class A hospitals keep ENT patients twice as long as class D; reads A$los_class; drawn here (black axes, report palette)
f_los <- function() {
  lc <- A$los_class
  ggplot(lc, aes(x=reorder(kelas_rs, mean_los), y=mean_los)) + geom_col(fill=TEAL, width=.6) +
    geom_text(aes(label=sprintf("%.1f", mean_los)), hjust=-0.15, size=3.2, colour=TEAL) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x=NULL, y="Mean length of stay (days)") + th()
}

# Figure: Recorded referral rises from nothing to about two thirds and then stops rising; reads A$referral_rate_year; drawn here (black axes, report palette)
f_referral <- function() {
  rr <- A$referral_rate_year
  ggplot(rr, aes(x=yr, y=pct_via_fktp)) + geom_line(colour=NAVY, linewidth=1.1) + geom_point(colour=NAVY, size=2.5) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(x=NULL, y="Episodes with a recorded referral (%)") + th()
}

# Figure: Emergency arrival stays close to one ENT episode in twenty; reads A$emergency_year; drawn here (black axes, report palette)
f_emergency <- function() {
  ey2 <- A$emergency_year
  ggplot(ey2, aes(x=yr, y=pct_igd)) + geom_line(colour=RED, linewidth=1.05) + geom_point(colour=RED, size=2.4) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(x=NULL, y="Emergency share of referral episodes (%)") + th()
}

# Figure: Acute respiratory infection and hypertension lead the comorbidity profile; reads A$comorbid; drawn here (black axes, report palette)
f_comorbid <- function() {
  cb <- A$comorbid
  ggplot(cb, aes(x=reorder(komorbid, pct), y=pct)) + geom_col(fill=BLUE, width=.62) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-0.12, size=3.2, colour=NAVY) + coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x=NULL, y="Share of patients with a hospital claim (%)") + th()
}

# Figure: Spend per served patient by year; reads A$cost_year, A$prev_year_total; drawn here (black axes, report palette)
f_cost_perpatient <- function() {
  cy2 <- A$cost_year
  cy2$per_pt <- cy2$total_bil_idr*1e9 / A$prev_year_total$wt_pts[match(cy2$yr, A$prev_year_total$yr)]
  ggplot(cy2, aes(x=yr, y=per_pt/1000)) + geom_line(colour=NAVY, linewidth=1.05) + geom_point(colour=NAVY, size=2.4) +
    yrx() + scale_y_continuous(limits=c(0,NA)) +
    labs(x=NULL, y="Spend per served patient (IDR '000)") + th()
}

# Figure: Weighted ENT spend by year; reads A$cost_year; drawn here (black axes, report palette)
f_cost_year <- function() {
  cy <- A$cost_year
  ggplot(cy, aes(x=yr, y=total_bil_idr)) + geom_col(fill=NAVY, width=.62) +
    geom_text(aes(label=fmt(total_bil_idr)), vjust=-0.6, size=3, colour=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,NA), expand=expansion(mult=c(0,.14)), labels=scales::comma) +
    labs(x=NULL, y="Weighted ENT spend (IDR bn)") + th()
}

# Figure: Weighted ENT spend by category; reads A$cost_setting; drawn here (black axes, report palette)
f_cost_setting <- function() {
  cs <- A$cost_setting
  ggplot(cs, aes(x=reorder(kategori, total_bil_idr), y=total_bil_idr)) +
    geom_col(fill=AMBER, width=.6) + geom_text(aes(label=fmt(total_bil_idr)), hjust=-0.12, size=3.2, colour=NAVY) +
    coord_flip() + scale_y_continuous(expand=expansion(mult=c(0,.18)), labels=scales::comma) +
    labs(x=NULL, y="Weighted spend (IDR bn)") + th()
}

# Figure: Concentration of ENT spend (title quotes the top 10 per cent share); reads A$pareto; drawn here (black axes, report palette)
f_pareto <- function() {
  pa <- A$pareto
  d <- rbind(data.frame(x=0,y=0), data.frame(x=pa$top_pct, y=pa$spend_share))
  ggplot(d, aes(x=x, y=y)) + geom_line(colour=NAVY, linewidth=1.1) + geom_point(colour=NAVY, size=2.6) +
    geom_abline(slope=1, intercept=0, linetype="22", colour=GREY) +
    scale_x_continuous(limits=c(0,20)) + scale_y_continuous(limits=c(0,NA)) +
    labs(x="Top share of patients (%)", y="Share of ENT spend (%)") + th()
}

# Figure: Cost per ENT surgical episode, 2017 to 2024; reads A$surg_cost_per_ep; drawn here (black axes, report palette)
f_surg_cost <- function() {
  se <- A$surg_cost_per_ep; se <- se[se$yr>=2017,]
  ggplot(se, aes(x=yr)) +
    geom_line(aes(y=mean_cost_per_ep/1e6, colour="Mean"), linewidth=1.05) +
    geom_line(aes(y=median_cost_per_ep/1e6, colour="Median"), linewidth=1.05) +
    geom_point(aes(y=mean_cost_per_ep/1e6, colour="Mean"), size=2.2) +
    geom_point(aes(y=median_cost_per_ep/1e6, colour="Median"), size=2.2) +
    scale_colour_manual(values=c(Mean=NAVY, Median=AMBER), name=NULL) +
    scale_x_continuous(breaks=2017:2024, labels=function(x) paste0("'",substr(x,3,4))) +
    scale_y_continuous(limits=c(0,NA)) +
    labs(x=NULL, y="Cost per surgical episode (IDR mn)") + th()
}

# Figure: The subsidised segments hold most of the membership and a third of the care; reads A$ses_gradient; drawn here (black axes, report palette)
f_segshare <- function() {
  sgx <- A$ses_gradient
  d <- rbind(data.frame(seg=sgx$segmen, v=sgx$ent_wt/sum(sgx$ent_wt)*100, src="Share of served ENT patients"),
             data.frame(seg=sgx$segmen, v=sgx$genpop_wt/sum(sgx$genpop_wt)*100, src="Share of JKN members"))
  ggplot(d, aes(x=reorder(seg, v), y=v, fill=src)) + geom_col(position="dodge", width=.66) + coord_flip() +
    scale_fill_manual(values=c(`Share of served ENT patients`=NAVY, `Share of JKN members`=GREY), name=NULL) +
    guides(fill=guide_legend(nrow=2)) +
    labs(x=NULL, y="Share (%)") + th()
}

# Figure: Salaried members reach ENT care at more than three times the subsidised rate; reads A$ses_gradient; drawn here (black axes, report palette)
f_ses <- function() {
  sg <- A$ses_gradient
  ggplot(sg, aes(x=reorder(segmen, rate_per1000), y=rate_per1000, fill=pbi)) +
    geom_col(width=.62) + geom_text(aes(label=sprintf("%.1f", rate_per1000)), hjust=-0.12, size=3.2, colour=NAVY) +
    coord_flip() + scale_fill_manual(values=c(NAVY, AMBER), name=NULL) +
    scale_y_continuous(expand=expansion(mult=c(0,.16))) +
    labs(x=NULL, y="Served ENT patients per 1,000 members") + th()
}

# Figure: The surgical gap between segments is wider than the consultation gap; reads A$ses_gradient_surg; drawn here (black axes, report palette)
f_ses_surg <- function() {
  sgs <- A$ses_gradient_surg
  ggplot(sgs, aes(x=reorder(segmen, rate_per100k), y=rate_per100k, fill=pbi)) +
    geom_col(width=.62) + geom_text(aes(label=sprintf("%.1f", rate_per100k)), hjust=-0.12, size=3.2, colour=NAVY) +
    coord_flip() + scale_fill_manual(values=c(NAVY, AMBER), name=NULL) +
    scale_y_continuous(expand=expansion(mult=c(0,.18))) +
    labs(x=NULL, y="ENT surgical episodes per 100,000 members") + th()
}

# ---- Conceptual framework: no data ----------------------------------------------------------------------------------------------
# the pathway of a patient with ear, nose or throat disease in JKN and what claims record at each step; reads nothing; writes outputs/tables/framework_fig1.csv.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Disease in the community", "Contact with primary care (FKTP)", "Referral to a hospital (FKRTL)", "Hospital care: clinic, emergency, admission, operation", "Outcomes over the years")
  seen <- c("Not recorded: only the member who reaches a covered service appears", "Primary-care diagnoses; capitation, so no amount per visit",
            "Referral number and type of the referring facility", "Diagnoses, INA-CBG group, stay, operation and verified amount", "Claims over the years, in-hospital death, cost")
  hyp  <- c("H1, H2", "H2, H3", "H3, H7", "H4, H5, H6", "H1, H5")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: members with symptoms who do not seek care, audiograms, hearing devices supplied outside the benefit package, medicines, care paid out of pocket, deaths outside hospital")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}
