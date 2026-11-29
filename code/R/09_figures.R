# Step 9. Figures of the paper, one function per figure. Each draws one chart with the chart theme of R/06_house.R and writes the numbers it shows
# to outputs/tables/<sheet>.csv (addXL). The title, the unit and the source of each figure are written in its caption in the text (labs() of
# R/06_house.R drops any title, subtitle and caption). Reads the objects of R/05_load.R and the colours of R/06_house.R; every chart has black
# x and y axes (theme_arc). The province map is drawn by R/arc_map.R.

source("R/arc_map.R")

f_riskesdas_prev <- function() {   # earlier chunk riskesdas-prev: Riskesdas/SKI Triangulation (Treatment Gap): figure. Reads RK$r2018, RK$r2023.
  rk <- tibble::tibble(
    Indicator=c("Pneumonia (diagnosed by health worker, 12 mo)","ARI (1 mo, period prevalence)"),
    `2018 (%)`=c(RK$r2018$pneu_prev, RK$r2018$ispa_prev),
    `2023 (%)`=c(RK$r2023$pneu_prev, RK$r2023$ispa_prev),
    `Cases 2023 (projected)`=c(RK$r2023$pneu_cases, RK$r2023$ispa_cases))
  addXL("riskesdas_prev", rk)
  # The two waves ask different questions, so each survey is drawn in its own panel as its own level, not as a trend.
  rkl <- rk |> select(Indicator,`2018 (%)`,`2023 (%)`) |>
    tidyr::pivot_longer(-Indicator, names_to="thn", values_to="prev") |>
    mutate(wave=factor(ifelse(thn=="2018 (%)", "Riskesdas 2018", "SKI 2023 (lower bound)"),
                       levels=c("Riskesdas 2018", "SKI 2023 (lower bound)")),
           short=factor(ifelse(grepl("^Pneumonia", Indicator), "Pneumonia\n(12 months)", "ARI\n(1 month)"),
                        levels=c("Pneumonia\n(12 months)", "ARI\n(1 month)")))
  ggplot(rkl, aes(short, prev, fill=short)) +
    geom_col(width=.62) +
    geom_text(aes(label=sprintf("%.2f%%",prev)), vjust=-.4, size=3.4, color=NAVY) +
    facet_wrap(~wave) +
    scale_fill_manual(values=c(NAVY,TEAL), guide="none") +
    scale_y_continuous(limits=c(0, max(rkl$prev)*1.18), expand=expansion(c(0,0))) +
    labs(title="Community pneumonia and ARI: two surveys, different instruments",
         subtitle="Each panel is one survey's own level, not a trend: the 2018 and 2023 questions differ.\nSelf-reported health-worker diagnosis, not radiology/culture; SKI 2023 is a lower bound",
         x=NULL, y="Weighted prevalence (%)", caption="Source: ARC AMALGAM Riskesdas 2018 + SKI 2023") + th()
}

f_immun <- function() {   # earlier chunk riskesdas-immun: Riskesdas/SKI Triangulation (Treatment Gap): figure. Reads RK$r2018, RK$r2023.
  imm <- tibble::tibble(
    Immunisation=c("DPT-Hib3 (Hib-preventable)","Measles-Rubella (MR)"),
    `2018 (%)`=c(RK$r2018$dpt_hib3_cov, RK$r2018$mr_cov),
    `2023 (%)`=c(RK$r2023$dpt_hib3_cov, RK$r2023$mr_cov))
  addXL("immun_coverage", imm)
  imml <- imm |> tidyr::pivot_longer(-Immunisation, names_to="thn", values_to="cov")
  ggplot(imml, aes(Immunisation, cov, fill=thn)) +
    geom_col(position=position_dodge(.8), width=.7) +
    geom_text(aes(label=sprintf("%.0f%%",cov), colour=thn), position=position_dodge(.8), vjust=1.5, size=3.6, show.legend=FALSE) +
    scale_colour_manual(values=c(NAVY,"white")) +
    geom_hline(yintercept=90, linetype="dashed", color=RED) +
    annotate("text", x=1.5, y=93, label="Target 90%", color=RED, size=3, hjust=.5) +
    scale_fill_manual(values=c(TEAL,NAVY)) +
    scale_y_continuous(limits=c(0,100), expand=expansion(c(0,0))) +
    labs(title="Vaccine-preventable immunisation coverage related to childhood pneumonia",
         subtitle="DPT-Hib (Hib-preventable proxy); PCV not shown: Riskesdas 2018 did not ask it, SKI 2023 asks PCV doses 1-3 (not analysed here)",
         x=NULL, y="Coverage (%)", fill=NULL, caption="Source: ARC AMALGAM Riskesdas 2018 + SKI 2023") + th()
}

f_prev_year <- function() {   # earlier chunk prev-year: Trend of patients served per year: figure. Reads A$prev_year, A$prev_year_total.
  py <- A$prev_year |> mutate(grp=factor(glab2 <- as.character(grp), levels=names(GRP_COLS)))
  pyt <- A$prev_year_total
  addXL("prev_year", A$prev_year)
  ggplot(A$prev_year, aes(yr, wt_pts, fill=grp)) +
    geom_col(width=.78) +
    scale_fill_manual(values=GRP_COLS, labels=GRP_LAB) + yrx() + guides(fill=guide_legend(nrow=2)) +
    scale_y_continuous(labels=scales::label_number(scale=1e-6,suffix=" M"), expand=expansion(c(0,.05))) +
    labs(title="Pneumonia/LRTI patients served per year, by diagnostic subgroup",
         subtitle="Weighted national projection (PSTV15); Unit: unique patients per year",
         x=NULL, y="Patients (millions)", fill=NULL, caption=CAP) + th()
}

f_age <- function() {   # earlier chunk age-bimodal: Bimodal age demographics: figure. Reads A$age_dist.
  ad <- A$age_dist
  addXL("age_dist", ad)
  ggplot(ad, aes(age_kat, wt_pts, fill=age_kat)) +
    geom_col(width=.72) +
    geom_text(aes(label=sprintf("%.1f%%",pct)), vjust=-.4, size=3.6, color=NAVY) +
    scale_fill_manual(values=AGE_COLS, guide="none") +
    scale_x_discrete(labels=AGE_LAB) +
    scale_y_continuous(labels=scales::label_number(scale=1e-6,suffix=" M"), expand=expansion(c(0,.1))) +
    labs(title="Age distribution of pneumonia/LRTI patients (bimodal pattern)",
         subtitle="Peaks at under-fives (1-4 yr) and elderly (>=60 yr), typical of community-acquired pneumonia; Unit: unique patients",
         x=NULL, y="Patients (millions)", caption=CAP) + th()
}

f_age_sex <- function() {   # earlier chunk age-sex: Bimodal age demographics: figure. Reads A$age_sex.
  asx <- A$age_sex
  addXL("age_sex", asx)
  ggplot(asx, aes(age_kat, pct, fill=sex_lab)) +
    geom_col(position="dodge", width=.72) +
    scale_x_discrete(labels=AGE_LAB) +
    scale_fill_manual(values=c("Laki-laki"=BLUE,"Perempuan"=AMBER), labels=c("Laki-laki"="Male","Perempuan"="Female")) +
    scale_y_continuous(expand=expansion(c(0,.05))) +
    labs(title="Sex composition by age group",
         subtitle="Percentage within each age group; Unit: unique patients",
         x=NULL, y="Percent (%)", fill=NULL, caption=CAP) + th()
}

f_inp_age <- function() {   # earlier chunk inp-by-age: Bimodal age demographics: figure. Reads A$inp_by_age.
  iba <- A$inp_by_age
  addXL("inp_by_age", iba)
  ggplot(iba, aes(age_kat, inp_pct, fill=age_kat)) +
    geom_col(width=.72) +
    geom_text(aes(label=sprintf("%.1f%%",inp_pct)), vjust=-.4, size=3.6, color=NAVY) +
    scale_fill_manual(values=AGE_COLS, guide="none") +
    scale_x_discrete(labels=AGE_LAB) +
    scale_y_continuous(limits=c(0,max(iba$inp_pct)*1.15), expand=expansion(c(0,0))) +
    labs(title="Proportion of patients reaching inpatient care, by age",
         subtitle="Severity/access to admission; Unit: unique patients (% ever admitted)",
         x=NULL, y="Patients with admission (%)", caption=CAP) + th()
}

f_j18 <- function() {   # earlier chunk j18-share: Diagnostic subgroups & J18 coding: figure. Reads A$j18_share_year.
  js <- A$j18_share_year
  addXL("j18_share", js)
  ggplot(js, aes(yr, pct_j18)) +
    geom_line(color=PURPLE, linewidth=1.1) + geom_point(color=PURPLE, size=2.2) +
    geom_text(aes(label=sprintf("%.0f%%",pct_j18)), vjust=-.9, size=3, color=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,100), expand=expansion(c(0,.1))) +
    labs(title="Share of pneumonia coded J18 'unspecified organism' per year",
         subtitle="Unspecified coding dominates: pathogen not identified in claims (surveillance limitation)",
         x=NULL, y="J18 share of all pneumonia (%)", caption=CAP) + th()
}

f_vprev <- function() {   # earlier chunk vprev: Diagnostic subgroups & J18 coding: figure. Reads A$vprev, A$vprev_summary.
  vp <- A$vprev
  if(nrow(vp)>0){
    addXL("vaccine_preventable", vp)
    ggplot(vp, aes(reorder(vprev,wt_claims), wt_claims, fill=vprev)) +
      geom_col(width=.66) + coord_flip() +
      scale_fill_manual(values=COLS6, guide="none") +
      scale_y_continuous(labels=scales::label_number(scale=1e-3,suffix=" K"), expand=expansion(c(0,.08))) +
      labs(title="Pneumonia claims with vaccine-preventable pathogen markers",
           subtitle="Only a small fraction is specifically coded; the J18 majority hides the vaccine-preventable fraction; Unit: claims",
           x=NULL, y="Claims (weighted)", caption=CAP) + th()
  }
}

f_fktp_year <- function() {   # earlier chunk fktp-year: FKTP volume per year: figure. Reads A$fktp_year.
  fy <- A$fktp_year
  addXL("fktp_year", fy)
  ggplot(fy, aes(yr, wt)) + geom_col(fill=TEAL, width=.78) +
    yrx() + scale_y_continuous(labels=scales::label_number(scale=1e-6,suffix=" M"), expand=expansion(c(0,.05))) +
    labs(title="FKTP visits with a pneumonia/LRTI diagnosis (FKP15) per year",
         subtitle="Primary care; Unit: weighted visits", x=NULL, y="Visits (millions)", caption=CAP) + th()
}

f_coverage <- function() {   # earlier chunk coverage: FKTP volume per year: figure. Reads A$coverage.
  cv <- A$coverage
  addXL("coverage", cv)
  ggplot(cv, aes(reorder(grpc,wt), wt, fill=grpc)) + geom_col(width=.66) + coord_flip() +
    geom_text(aes(label=sprintf("%.1f%%",pct)), hjust=-.1, size=3.4, color=NAVY) +
    scale_fill_manual(values=COLS6, guide="none") +
    scale_x_discrete(labels=GRPC_LAB) +
    scale_y_continuous(labels=scales::label_number(scale=1e-6,suffix=" M"), expand=expansion(c(0,.12))) +
    labs(title="Coverage across service levels (FKTP vs FKRTL)",
         subtitle="Unit: unique patients", x=NULL, y="Patients (millions)", caption=CAP) + th()
}

f_util <- function() {   # earlier chunk util-year: Utilisation per year (level): figure. Reads A$util_year.
  uy <- A$util_year
  addXL("util_year", uy)
  ggplot(uy, aes(yr, wt_visits, fill=level)) + geom_col(width=.78) +
    scale_fill_manual(values=LVL_COLS, labels=LVL_LAB) + yrx() +
    scale_y_continuous(labels=scales::label_number(scale=1e-6,suffix=" M"), expand=expansion(c(0,.05))) +
    labs(title="Visits by service level per year",
         subtitle="Unit: weighted visits/claims", x=NULL, y="Visits (millions)", fill=NULL, caption=CAP) + th()
}

f_los <- function() {   # earlier chunk los: Length of stay (LOS): figure. Reads A$los.
  lo <- A$los |> filter(!is.na(grp))
  addXL("los", A$los)
  ggplot(lo, aes(grp, median_los, fill=grp)) +
    geom_col(width=.6) +
    geom_errorbar(aes(ymin=q1, ymax=q3), width=.2, color=NAVY) +
    geom_text(aes(label=sprintf("%.0f days",median_los)), vjust=-.5, hjust=-.25, size=3.4, color=NAVY) +
    scale_fill_manual(values=GRP_COLS, guide="none") +
    scale_x_discrete(labels=GRP_LAB) +
    scale_y_continuous(expand=expansion(c(0,.12))) +
    labs(title="Length of stay (median, IQR) by subgroup",
         subtitle="Unit: inpatient episodes (LOS 0-365 days)", x=NULL, y="Median LOS (days)", caption=CAP) +
    th() + theme(axis.text.x=element_text(angle=12,hjust=1))
}

f_setting <- function() {   # earlier chunk setting: Setting, ownership, ED & ICU: figure. Reads A$ownership, A$setting_split.
  ss <- A$setting_split
  addXL("setting_split", ss)
  p1 <- ggplot(ss, aes(reorder(setting,wt), wt, fill=setting)) + geom_col(width=.6) + coord_flip() +
    geom_text(aes(label=fmt(wt)), hjust=-.05, size=3, color=NAVY) +
    scale_fill_manual(values=c(NAVY,BLUE), guide="none") +
    scale_x_discrete(labels=SET_LAB) +
    scale_y_continuous(labels=scales::label_number(scale=1e-6,suffix="M"), expand=expansion(c(0,.32))) +
    labs(title="Inpatient vs outpatient", x=NULL, y="Claims (weighted)") + th(11)
  ow <- A$ownership; addXL("ownership", ow)
  p2 <- ggplot(ow, aes(reorder(owner,wt), wt, fill=owner)) + geom_col(width=.6) + coord_flip() +
    geom_text(aes(label=fmt(wt)), hjust=-.05, size=3, color=NAVY) +
    scale_fill_manual(values=c(TEAL,AMBER,GREY), guide="none") +
    scale_x_discrete(labels=OWN_LAB) +
    scale_y_continuous(labels=scales::label_number(scale=1e-6,suffix="M"), expand=expansion(c(0,.32))) +
    labs(title="Facility ownership (Public vs Private)", x=NULL, y="Claims (weighted)") + th(11)
  p1 + p2
}

f_emergency <- function() {   # earlier chunk emergency: Setting, ownership, ED & ICU: figure. Reads A$emergency_year.
  em <- A$emergency_year
  addXL("emergency_year", em)
  ggplot(em, aes(yr, pct_igd)) + geom_line(color=RED, linewidth=1.1) + geom_point(color=RED, size=2.2) +
    geom_text(aes(label=sprintf("%.0f%%",pct_igd)), vjust=-.9, size=3, color=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,max(em$pct_igd)*1.2), expand=expansion(c(0,0))) +
    labs(title="Share of FKRTL visits entering via the emergency department (ED)",
         subtitle="Acute-acuity proxy: high emergency entry = disease presenting severely; Unit: FKRTL claims",
         x=NULL, y="Via ED (%)", caption=CAP) + th()
}

f_severity <- function() {   # earlier chunk severity: Setting, ownership, ED & ICU: figure. Reads A$severity_dist.
  sv <- A$severity_dist
  addXL("severity_dist", sv)
  ggplot(sv, aes(sev, wt, fill=sev)) + geom_col(width=.66) +
    geom_text(aes(label=fmt(wt)), vjust=-.4, size=3.2, color=NAVY) +
    scale_fill_manual(values=c(.sev, GREY), guide="none") +
    scale_x_discrete(labels=SEV_LAB) +
    scale_y_continuous(labels=scales::label_number(scale=1e-3,suffix=" K"), expand=expansion(c(0,.1))) +
    labs(title="Pneumonia inpatient severity by INA-CBG severity level (FKL23)",
         subtitle="FKL23 codes 2=Mild, 3=Moderate, 4=Severe; Unit: inpatient claims", x=NULL, y="Claims (weighted)", caption=CAP) + th()
}

f_referral <- function() {   # earlier chunk referral-year: Referral flow: figure. Reads A$referral_rate_year.
  rr <- A$referral_rate_year
  addXL("referral_rate", rr)
  ggplot(rr, aes(yr, pct_via_fktp)) + geom_line(color=BLUE, linewidth=1.1) + geom_point(color=BLUE, size=2.2) +
    geom_text(aes(label=sprintf("%.0f%%",pct_via_fktp)), vjust=-.9, size=3, color=NAVY) +
    yrx() + scale_y_continuous(limits=c(0,100), expand=expansion(c(0,.02))) +
    labs(title="Share of FKRTL claims with an FKTP referral link (FKP02 populated)",
         subtitle="Primary-referral connectivity; FKP02 only populated ~2018-2023; Unit: FKRTL claims",
         x=NULL, y="With FKTP referral link (%)", caption=CAP) + th()
}

f_referrer <- function() {   # earlier chunk referrer-type: Referral flow: figure. Reads A$referrer_type.
  rt <- A$referrer_type |> slice_max(raw, n=8)
  addXL("referrer_type", rt)
  ggplot(rt, aes(reorder(perujuk,raw), raw, fill=perujuk)) + geom_col(width=.66) + coord_flip() +
    geom_text(aes(label=sprintf("%.1f%%",pct)), hjust=-.1, size=3.2, color=NAVY) +
    scale_fill_manual(values=rep(COLS6,2), guide="none") +
    scale_x_discrete(labels=PERUJUK_LAB) +
    scale_y_continuous(expand=expansion(c(0,.12))) +
    labs(title="Referring facility type for pneumonia admissions (FKL28)",
         subtitle="Unit: inpatient claims with a referrer", x=NULL, y="Claims (sample)", caption=CAP) + th()
}

f_prov <- function() {   # earlier chunk geo-prov: Burden by province: figure. Reads A$served_rate_prov.
  gp <- A$served_rate_prov |> slice_max(rate_per100k, n=20)
  addXL("served_rate_prov", A$served_rate_prov)
  ggplot(gp, aes(reorder(prov_name,rate_per100k), rate_per100k, fill=island)) +
    geom_col(width=.72) + coord_flip() +
    geom_text(aes(label=fmt(rate_per100k)), hjust=-.1, size=2.9, color=NAVY) +
    scale_fill_manual(values=ISLAND_COLS, labels=ISLAND_LAB) +
    scale_y_continuous(expand=expansion(c(0,.12))) +
    labs(title="Pneumonia/LRTI patients served per 100k ever enrolled, by province (Top 20)",
         subtitle="Ten-year cumulative: patients served in 2015-2024 per 100k people enrolled at any time in 2015-2024 (sample membership); Unit: patients per 100k",
         x=NULL, y="Patients served per 100k ever enrolled", fill="Island", caption=CAP) + th()
}

f_island <- function() {   # earlier chunk geo-island: Burden by province: figure. Reads A$served_rate_island.
  gi <- A$served_rate_island
  addXL("served_rate_island", gi)
  ggplot(gi, aes(reorder(island,rate_per100k), rate_per100k, fill=island)) +
    geom_col(width=.66) + coord_flip() +
    geom_text(aes(label=fmt(rate_per100k)), hjust=-.1, size=3.2, color=NAVY) +
    scale_fill_manual(values=ISLAND_COLS, guide="none") +
    scale_x_discrete(labels=ISLAND_LAB) +
    scale_y_continuous(expand=expansion(c(0,.12))) +
    labs(title="Patients served per 100k ever enrolled, by island",
         subtitle="Ten-year cumulative: patients served in 2015-2024 per 100k people enrolled at any time in 2015-2024 (sample membership); Unit: patients per 100k", x=NULL, y="Per 100k ever enrolled", caption=CAP) + th()
}

f_map <- function() {   # earlier chunk map-pneumonia: Province map (choropleth): figure. Reads A$served_rate_prov.
  gpm <- A$served_rate_prov |> dplyr::filter(!grepl("diketahui|unknown", prov_name, ignore.case=TRUE))
  .m <- arc_map(gpm, region="prov_name", value="rate_per100k", level="province",
                legend="per 100k", palette="burden", collapse_papua=TRUE, write=FALSE)
  .m$plot + scale_fill_gradientn(colours = .seq, na.value = "grey92") +
    labs(title="Pneumonia/LRTI patients served per 100k ever enrolled, by province",
                 subtitle="Ten-year cumulative: patients served in 2015-2024 per 100k people enrolled at any time in 2015-2024 (sample membership); Unit: patients per 100k",
                 caption=CAP)
}

f_deserts <- function() {   # earlier chunk geo-deserts: Service deserts (E3): figure. Reads A$served_rate_prov.
  sd <- A$served_rate_prov |>
    dplyr::filter(!is.na(prov_name), !grepl("diketahui|unknown", prov_name, ignore.case=TRUE), rate_per100k>0) |>
    mutate(per_1000=rate_per100k/1e2, ratio_vs_best=max(rate_per100k)/rate_per100k) |>
    arrange(per_1000) |> head(12) |> mutate(prov_name=forcats::fct_reorder(prov_name,-per_1000))
  addXL("service_deserts", sd |> transmute(prov_name, island, served_wt=pn_wt, member_wt=genpop_wt, per_1000, ratio_vs_best))
  ggplot(sd, aes(per_1000, prov_name, fill=per_1000)) + geom_col(width=.72) +
    scale_fill_gradientn(colours=rev(.seq[2:7]), guide="none") +
    geom_text(aes(label=sprintf("%.1f (%.1fx)", per_1000, ratio_vs_best)), hjust=-.04, size=2.8, color=NAVY) +
    scale_x_continuous(expand=expansion(c(0,.3))) +
    labs(title="Pneumonia service deserts: 12 provinces with the lowest served rate (capacity proxy)",
         subtitle="Ten-year cumulative: patients served in 2015-2024 per 1,000 people enrolled in the province at any time in 2015-2024. Parentheses = ratio vs best province. Unit: patients per 1,000",
         x="Pneumonia patients served 2015-2024 per 1,000 people ever enrolled", y=NULL, caption=CAP) + th()
}

f_cfr_age <- function() {   # earlier chunk cfr-age: CFR by age (gradient): figure. Reads A$cfr_by_age.
  ca <- A$cfr_by_age
  addXL("cfr_by_age", ca)
  ggplot(ca, aes(reorder(age_kat,ord), cfr_pct, fill=age_kat)) +
    geom_col(width=.72) +
    geom_text(aes(label=sprintf("%.1f%%",cfr_pct)), vjust=-.4, size=3.6, color=NAVY) +
    scale_fill_manual(values=AGE_COLS, guide="none") +
    scale_x_discrete(labels=AGE_LAB) +
    scale_y_continuous(limits=c(0,max(ca$cfr_pct)*1.18), expand=expansion(c(0,0))) +
    labs(title="Pneumonia inpatient case fatality rate (CFR) by age",
         subtitle="In-hospital death (FKL14=3) per pneumonia admission; sharp age gradient; Unit: inpatient episodes",
         x=NULL, y="CFR (%)", caption=CAP) + th()
}

f_cfr_group <- function() {   # earlier chunk cfr-group: CFR by age (gradient): figure. Reads A$cfr_by_group.
  cg <- A$cfr_by_group |> filter(!is.na(grp))
  addXL("cfr_by_group", A$cfr_by_group)
  ggplot(cg, aes(grp, cfr_pct, fill=grp)) + geom_col(width=.6) +
    geom_text(aes(label=sprintf("%.1f%%",cfr_pct)), vjust=-.4, size=3.4, color=NAVY) +
    scale_fill_manual(values=GRP_COLS, guide="none") +
    scale_x_discrete(labels=GRP_LAB) +
    scale_y_continuous(limits=c(0,max(cg$cfr_pct)*1.18), expand=expansion(c(0,0))) +
    labs(title="Inpatient CFR by diagnostic subgroup",
         subtitle="Unit: inpatient episodes", x=NULL, y="CFR (%)", caption=CAP) +
    th() + theme(axis.text.x=element_text(angle=12,hjust=1))
}

f_deaths <- function() {   # earlier chunk mort-year: Mortality & readmission: figure. Reads A$mort_inhosp.
  my <- A$mort_inhosp
  addXL("mort_inhosp", my)
  ggplot(my, aes(yr, wt_deaths)) + geom_col(fill=RED, width=.78) +
    yrx() + scale_y_continuous(labels=scales::label_number(scale=1e-3,suffix=" K"), expand=expansion(c(0,.05))) +
    labs(title="In-hospital deaths (FKL14=3) on pneumonia/LRTI claims per year",
         subtitle="Unit: claims with discharge status deceased (weighted)", x=NULL, y="Deaths (weighted)", caption=CAP) + th()
}

f_comorbid <- function() {   # earlier chunk comorbid: Most common comorbidities: figure. Reads A$comorbid.
  co <- A$comorbid
  addXL("comorbid", co)
  ggplot(co, aes(reorder(komorbid,n_pts), n_pts, fill=komorbid)) + geom_col(width=.7) + coord_flip() +
    geom_text(aes(label=sprintf("%.1f%%",pct)), hjust=-.1, size=3.1, color=NAVY) +
    scale_fill_manual(values=rep(COLS6,2), guide="none") +
    scale_x_discrete(labels=KOMORBID_LAB) +
    scale_y_continuous(labels=scales::label_number(scale=1e-3,suffix=" K"), expand=expansion(c(0,.12))) +
    labs(title="Comorbidities in pneumonia/LRTI patients (FKL15A + SDX)",
         subtitle="Patients with >=1 comorbidity-coded claim; Unit: unique patients", x=NULL, y="Patients (sample)", caption=CAP) + th()
}

f_comorbid_count <- function() {   # earlier chunk comorbid-count: Most common comorbidities: figure. Reads A$comorbid_count.
  cc <- A$comorbid_count
  n_nc <- attr(cc, "n_not_coded")     # patients with no comorbidity-coded field, left out of the table
  addXL("comorbid_count", cc)
  ggplot(cc, aes(n_komorbid, pct, fill=n_komorbid)) + geom_col(width=.66) +
    geom_text(aes(label=sprintf("%.1f%%",pct)), vjust=-.4, size=3.4, color=NAVY) +
    scale_fill_manual(values=COLS6, guide="none") +
    scale_y_continuous(limits=c(0,max(cc$pct)*1.15), expand=expansion(c(0,0))) +
    labs(title="Number of cardiometabolic/respiratory comorbidities per patient",
         subtitle=paste0("From 5 groups (DM, HT, IHD, COPD/asthma, CKD); Unit: unique patients; ", fmt(n_nc), " patients with no comorbidity-coded field are not shown"), x="Number of comorbidities", y="Percent (%)", caption=CAP) + th()
}

f_cost_year <- function() {   # earlier chunk cost-year: Cost trend per year: figure. Reads A$cost_year.
  cy <- A$cost_year
  addXL("cost_year", cy)
  ggplot(cy, aes(yr, cost_bil_proj)) + geom_col(fill=TEAL, width=.78) +
    geom_text(aes(label=sprintf("%.0f",cost_bil_proj)), vjust=-.4, size=3, color=NAVY) +
    yrx() + scale_y_continuous(expand=expansion(c(0,.1))) +
    labs(title="Pneumonia/LRTI FKRTL spending per year (FKL48, national projection)",
         subtitle=paste0("Billion Rupiah, PSTV15-weighted (projection); top label = national projection. ",
                         "Raw in-sample available in the companion table. Unit: FKRTL claims"),
         x=NULL, y="Spending (billion Rp, projection)", caption=CAP) + th()
}

f_cost_setting <- function() {   # earlier chunk cost-setting: Cost trend per year: figure. Reads A$cost_setting.
  cs <- A$cost_setting
  addXL("cost_setting", cs)
  ggplot(cs, aes(reorder(setting,total_bil_idr), total_bil_idr, fill=setting)) + geom_col(width=.6) + coord_flip() +
    geom_text(aes(label=sprintf("Rp %.0f B",total_bil_idr)), hjust=-.05, size=3.2, color=NAVY) +
    scale_fill_manual(values=c(NAVY,BLUE), guide="none") +
    scale_x_discrete(labels=SET_LAB) +
    scale_y_continuous(expand=expansion(c(0,.18))) +
    labs(title="FKL48 cost by setting (inpatient vs outpatient)",
         subtitle="Unit: claims", x=NULL, y="Cost (billion Rp)", caption=CAP) + th()
}

f_cost_age <- function() {   # earlier chunk cost-age: Cost by age & subgroup: figure. Reads A$cost_by_age.
  cba <- A$cost_by_age
  addXL("cost_by_age", cba)
  ggplot(cba, aes(reorder(age_kat,ord), total_bil_idr, fill=age_kat)) + geom_col(width=.72) +
    geom_text(aes(label=sprintf("Rp %.0f B",total_bil_idr)), vjust=-.4, size=3, color=NAVY) +
    scale_fill_manual(values=AGE_COLS, guide="none") +
    scale_x_discrete(labels=AGE_LAB) +
    scale_y_continuous(expand=expansion(c(0,.1))) +
    labs(title="Total FKL48 cost by age group",
         subtitle="Unit: claims", x=NULL, y="Cost (billion Rp)", caption=CAP) + th()
}

f_cost_group <- function() {   # earlier chunk cost-group: Cost by age & subgroup: figure. Reads A$cost_group.
  cgr <- A$cost_group |> filter(!is.na(grp))
  addXL("cost_group", A$cost_group)
  ggplot(cgr, aes(reorder(grp,total_bil_idr), total_bil_idr, fill=grp)) + geom_col(width=.6) + coord_flip() +
    geom_text(aes(label=sprintf("Rp %.0f B",total_bil_idr)), hjust=-.05, size=3.2, color=NAVY) +
    scale_fill_manual(values=GRP_COLS, guide="none") +
    scale_x_discrete(labels=GRP_LAB) +
    scale_y_continuous(expand=expansion(c(0,.2))) +
    labs(title="FKL48 cost by diagnostic subgroup",
         subtitle="Unit: pneumonia/LRTI-coded claims", x=NULL, y="Cost (billion Rp)", caption=CAP) + th()
}

f_pareto <- function() {   # earlier chunk pareto: Costliest INA-CBG & cost concentration: figure. Reads A$pareto.
  pa <- A$pareto
  addXL("pareto", pa)
  ggplot(pa, aes(factor(top_pct), spend_share)) +
    geom_col(fill=AMBER, width=.6) +
    geom_text(aes(label=sprintf("%.0f%%",spend_share)), vjust=-.4, size=3.6, color=NAVY) +
    scale_y_continuous(limits=c(0,100), expand=expansion(c(0,0))) +
    labs(title="Cost concentration: cost share among the costliest patients (Pareto)",
         subtitle="The highest-cost patients absorb a disproportionate cost share; Unit: unique patients (weighted cost)",
         x="Top % of patients (highest cost)", y="Share of total cost (%)", caption=CAP) + th()
}

f_ses <- function() {   # earlier chunk ses-gradient: Socioeconomic gradient (segment): figure. Reads A$ses_gradient.
  sg <- A$ses_gradient
  addXL("ses_gradient", sg)
  ggplot(sg, aes(reorder(segmen,rate_per1000), rate_per1000, fill=pbi)) + geom_col(width=.66) + coord_flip() +
    geom_text(aes(label=sprintf("%.2f",rate_per1000)), hjust=-.1, size=3.2, color=NAVY) +
    scale_fill_manual(values=c("PBI (disubsidi)"=TEAL,"Non-PBI"=NAVY), labels=PBI_LAB) +
    scale_x_discrete(labels=SEGMEN_LAB) +
    scale_y_continuous(expand=expansion(c(0,.12))) +
    labs(title="Pneumonia/LRTI patients served per 1,000 ever enrolled, by segment",
         subtitle="Ten-year cumulative: patients served in 2015-2024 per 1,000 people enrolled at any time in 2015-2024 (same regular frame); Unit: patients per 1,000",
         x=NULL, y="Per 1,000 ever enrolled in the segment", fill=NULL, caption=CAP) + th()
}

f_ses_inp <- function() {   # earlier chunk ses-inp: Socioeconomic gradient (segment): figure. Reads A$ses_gradient_inp.
  si <- A$ses_gradient_inp
  addXL("ses_gradient_inp", si)
  ggplot(si, aes(reorder(segmen,rate_per100k), rate_per100k, fill=pbi)) + geom_col(width=.66) + coord_flip() +
    geom_text(aes(label=sprintf("%.0f",rate_per100k)), hjust=-.1, size=3.2, color=NAVY) +
    scale_fill_manual(values=c("PBI (disubsidi)"=AMBER,"Non-PBI"=NAVY), labels=PBI_LAB) +
    scale_x_discrete(labels=SEGMEN_LAB) +
    scale_y_continuous(expand=expansion(c(0,.12))) +
    labs(title="Pneumonia INPATIENTS per 100k ever enrolled, by segment",
         subtitle="Ten-year cumulative, inpatients in 2015-2024, same denominator as above; admission (severe pneumonia) is the more relevant equity measure; Unit: inpatient patients per 100k",
         x=NULL, y="Per 100k ever enrolled in the segment", fill=NULL, caption=CAP) + th()
}

# Conceptual framework: the care pathway of a person with pneumonia, what claims record at each step and what lies outside claims. Draws boxes and
# arrows from text and writes the labels to outputs/tables/framework_fig1.csv. The diagram is conceptual: no arrow was estimated.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Illness and first care seeking", "Diagnosis in primary care (FKTP) or hospital (FKRTL)", "Admission and severity of hospital care",
            "Outcome: recovery, death, readmission", "Spending by JKN on hospital claims")
  seen <- c("Membership segment, province, first claim with a case code", "Primary-care and hospital claims with a case code; referral",
            "Length of stay, severity group, emergency entry, intensive-care marker", "Death in hospital and readmission within 30 days; no outcome after discharge",
            "Verified amount of hospital claims")
  hyp  <- c("H1, H2, H7", "H3, H4", "H5", "H5", "H6")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: people who never seek care, care outside JKN, imaging, culture and vaccination records, outcome after discharge, deaths outside hospital")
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
