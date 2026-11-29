# Step 10. Tables of the paper, one function per table. Each returns the table that its chunk in the text prints and writes the data it shows to
# outputs/tables/<sheet>.csv (addXL). The title and the note of each table are written in its caption and note in the text. Reads the objects of
# R/05_load.R and the table style of R/06_house.R.

t_cohort_flow <- function() {   # earlier chunk cohort-flow: Cohort Flow (STROBE): table. Reads A$cohort_flow.
  cf <- A$cohort_flow
  cft <- tibble::tibble(
    Stage=c("Regular sample members (population denominator)",
            "Ever >=1 FKRTL claim (any)",
            "Pneumonia/LRTI patients at FKRTL (J12-J22)",
            "Pneumonia/LRTI patients at FKTP (FKP15)",
            "Patients with a pneumonia/LRTI admission",
            "Analytic cohort (FKTP + FKRTL combined)"),
    `Unique patients (sample)`=c(cf$member_cohort, cf$any_fkrtl_claim, cf$pneu_fkrtl_pts,
                             cf$fktp_pneu_pts, cf$inpatient_pts, cf$analytic_cohort))
  addXL("cohort_flow", cft)
  gfmt(gt::gt(cft) |> gt::fmt_number(2, decimals=0, sep_mark=","))
}

t_gap <- function() {   # earlier chunk riskesdas-gap: Riskesdas/SKI Triangulation (Treatment Gap): table. Reads A$prev_year, A$prev_year_total, RK$r2018, RK$r2023, RK$comparability.
  comm23 <- RK$r2023$pneu_cases
  served_cmp <- A$prev_year_total$wt_pts[A$prev_year_total$yr==2023]    # JKN, same year as SKI 2023 (edition 5: the earlier table used 2024)
  served23 <- A$prev_year_total$wt_pts[A$prev_year_total$yr==2023]                         # JKN, same year as SKI 2023
  served23_pn <- sum(A$prev_year$wt_pts[A$prev_year$yr==2023 & A$prev_year$grank %in% 1:2])  # J12-J18 only
  gap_tab <- tibble::tibble(
    Source=c("Community, health-worker-diagnosed pneumonia 12 mo (SKI 2023)",
             "JKN-served pneumonia/LRTI 2023 (weighted claims)"),
    `Estimated persons`=c(comm23, served_cmp))
  addXL("treatment_gap", gap_tab)
  gfmt(gt::gt(gap_tab) |> gt::fmt_number(2, decimals=0, sep_mark=","))
}

t_comparability <- function() {   # earlier chunk riskesdas-comp: Riskesdas/SKI Triangulation (Treatment Gap): comparability table. Reads RK$comparability, RK$comparability_n.
  cmp <- RK$comparability
  addXL("comparability", RK$comparability)
  ci_txt <- function(e, l, h) ifelse(is.na(l), sprintf("%.2f", e), sprintf("%.2f (%.2f-%.2f)", e, l, h))
  cmp_tab <- tibble::tibble(Measure=cmp$Measure,
    `Riskesdas 2018, % (95% CI)`=ci_txt(cmp$est_2018, cmp$lo_2018, cmp$hi_2018),
    `SKI 2023, % (95% CI)`=ci_txt(cmp$est_2023, cmp$lo_2023, cmp$hi_2023),
    `2018 / 2023`=sprintf("%.1f", cmp$ratio))
  gfmt(gt::gt(cmp_tab))
}

t_prev_year <- function() {   # earlier chunk prev-year-tab: Trend of patients served per year: table. Reads A$prev_year_total.
  pytab <- A$prev_year_total |> transmute(Year=yr, `Patients (sample)`=raw_pts, `Patients (weighted)`=wt_pts,
    `Per 100k JKN members`=round(wt_pts/denom$jkn[match(yr,denom$yr)]*1e5))
  addXL("prev_year_total", pytab)
  gfmt(gt::gt(pytab) |> gt::fmt_number(2:4, decimals=0, sep_mark=",") |> gt::sub_missing(columns=4, missing_text=""))
}

t_dx_detail <- function() {   # earlier chunk dx-detail-tab: Diagnostic subgroups & J18 coding: table. Reads A$dx_detail.
  dxt <- A$dx_detail |> transmute(`Diagnosis (ICD-10)`=dxname, `Claims (sample)`=raw,
    `Claims (weighted)`=wt, `Percent of claims (%)`=pct)
  addXL("dx_detail", dxt)
  gfmt(gt::gt(dxt) |> gt::fmt_number(2:3, decimals=0, sep_mark=","))
}

t_los_class <- function() {   # earlier chunk los-class: Length of stay (LOS): table. Reads A$los_class.
  lc <- A$los_class
  addXL("los_class", lc)
  gfmt(gt::gt(lc) |> gt::fmt_number("n_inp", decimals=0, sep_mark=",") |> gt::fmt_number(c("mean_los","median_los"), decimals=1) |>
    gt::cols_label(kelas_rs="Hospital class", n_inp="Inpatient episodes", mean_los="Mean LOS", median_los="Median LOS"))
}

t_deserts <- function() {   # earlier chunk geo-deserts-tab: Service deserts (E3): table. Reads A$served_rate_prov.
  sdt <- A$served_rate_prov |>
    dplyr::filter(!is.na(prov_name), !grepl("diketahui|unknown", prov_name, ignore.case=TRUE), rate_per100k>0) |>
    mutate(per_1000=rate_per100k/1e2, ratio_vs_best=max(rate_per100k)/rate_per100k) |>
    arrange(per_1000) |> head(12) |>
    transmute(Province=prov_name, Island=island, `Served (weighted)`=round(pn_wt),
              `JKN members (weighted)`=round(genpop_wt), `per 1,000`=per_1000, `Ratio vs best`=ratio_vs_best)
  addXL("service_deserts_tab", sdt)
  gfmt(gt::gt(sdt) |> gt::fmt_number(c(3,4), decimals=0, sep_mark=",") |>
    gt::fmt_number(c(5,6), decimals=1))
}

t_cost_year <- function() {   # earlier chunk cost-year-tab: Cost trend per year: table. Reads A$cost_year.
  cyt <- A$cost_year |> transmute(Year=yr, `Claims (sample)`=n_claims_raw,
    `Raw in-sample spending (billion Rp)`=cost_bil_insample,
    `National projected spending (billion Rp)`=cost_bil_proj, `Mean per claim (Rp)`=mean_cost)
  addXL("cost_year_tab", cyt)
  gfmt(gt::gt(cyt) |> gt::fmt_number(c(2,5), decimals=0, sep_mark=",") |>
    gt::fmt_number(3:4, decimals=1, sep_mark=","))
}

t_cbg <- function() {   # earlier chunk cbg-top: Costliest INA-CBG & cost concentration: table. Reads A$cbg_top.
  cb <- A$cbg_top |> transmute(`INA-CBG (FKL19A)`=cbg, `Claims`=n_claims,
    `Cost (billion Rp)`=total_bil_idr, `Mean per claim (Rp)`=mean_cost)
  addXL("cbg_top", cb)
  gfmt(gt::gt(cb) |> gt::fmt_number(c("Claims","Mean per claim (Rp)"), decimals=0, sep_mark=",") |>
    gt::fmt_number("Cost (billion Rp)", decimals=2))
}

t_repr <- function() {   # earlier chunk repr: Representation index: table. Reads A$repr_index.
  ri <- A$repr_index |> filter(char %in% c("Kelompok Usia","Segmentasi (Membership)","Pulau")) |>
    transmute(Characteristic=recode(as.character(char), "Kelompok Usia"="Age group",
                "Segmentasi (Membership)"="Membership segment", "Pulau"="Island"),
              Level=relab(level, LEVEL_LAB), `Patients (%)`=Overall,
              `General Population (%)`=GeneralPop, `Index (patient/general)`=repr)
  addXL("repr_index", ri)
  gfmt(gt::gt(ri) |> gt::fmt_number(3:4, decimals=1) |> gt::fmt_number(5, decimals=2))
}

t_table1 <- function() {   # earlier chunk table1: Table 1: Sample Characteristics: table. Reads A$table1, A$table1_n.
  t1 <- A$table1 |> mutate(char=as.character(char)) |>
    transmute(Characteristic=relab(char, CHAR_LAB), Category=relab(level, LEVEL_LAB), `FKTP (%)`=FKTP, `FKRTL (%)`=FKRTL,
              `Overall (%)`=Overall, `General Population (%)`=GeneralPop)
  addXL("table1", t1)
  gfmt(gt::gt(t1, groupname_col="Characteristic") |>
    gt::fmt_number(3:6, decimals=1) |> gt::sub_missing(missing_text="-"))
}

t_table1_n <- function() {   # earlier chunk table1 (second table): denominators of Table 1. Reads A$table1_n.
  t1n <- A$table1_n |> transmute(Column=kolom, `Weighted`=wt, `Raw sample`=raw)
  addXL("table1_n", t1n)
  t1n$Column <- relab(t1n$Column, c(Overall="All patients", GeneralPop="Members of JKN (general population)"))
  gfmt(gt::gt(t1n) |> gt::fmt_number(2:3, decimals=0, sep_mark=","))
}

t_validator <- function() {   # earlier chunk qa-validator: Consistency Validation (QA): table. Reads A$cohort_flow, A$pareto, A$strata_patient, A$table1.
  strata_raw_sum <- sum(A$strata_patient$raw)
  cohort_n <- A$cohort_flow$analytic_cohort
  wge_raw  <- as.integer(all(A$strata_patient$weighted >= A$strata_patient$raw))
  t1o <- A$table1; t1o$Overall <- suppressWarnings(as.numeric(t1o$Overall))
  t1_sum_min <- min((t1o |> dplyr::group_by(char) |> dplyr::summarise(s=sum(Overall,na.rm=TRUE),.groups="drop"))$s)
  inp_pts <- sum(pt$any_inp)
  pareto_ok <- as.integer(all(A$pareto$spend_share>=0 & A$pareto$spend_share<=100) && all(diff(A$pareto$spend_share)>=0))
  qv <- data.frame(
    check=c("Patients by stratum add up to the cohort","Weighted counts are at least the sample counts",
            "Percentages of each characteristic in the table of patient characteristics add up to about 100",
            "Patients in the cohort are at least as many as patients with an inpatient stay",
            "Cumulative shares of spending lie between 0 and 100 and never decrease"),
    observed=c(as.character(strata_raw_sum), wge_raw, sprintf("%.1f",t1_sum_min), as.character(cohort_n), pareto_ok),
    expected=c(as.character(cohort_n), 1L, "100", as.character(inp_pts), 1L),
    status=c(ifelse(strata_raw_sum==cohort_n,"OK","FLAG"), ifelse(wge_raw==1,"OK","FLAG"),
             ifelse(abs(t1_sum_min-100)<1,"OK","FLAG"), ifelse(cohort_n>=inp_pts,"OK","FLAG"),
             ifelse(pareto_ok==1,"OK","FLAG")), check.names=FALSE)
  addXL("validator", qv)
  gfmt(gt::gt(qv) |>
    gt::cols_label(check="Check", observed="Observed", expected="Expected", status="Status") |>
    gt::tab_style(style=gt::cell_text(weight="bold"), locations=gt::cells_body(columns=status)))
}
