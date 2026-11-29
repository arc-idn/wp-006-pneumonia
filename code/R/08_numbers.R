# Step 8. The register of every number quoted in the text. Each number is computed here once, from list A, list RK, the data files or a source
# cited in the text, and registered under a key (num()); the text prints N$key$text. A number that the text uses and the register lacks stops the
# render. Reads list A, list RK, denom and pt (R/05_load.R); the external figures are written in this file with their sources.
# Edition 5 correction used here: shares of recorded conditions are over the patients with a hospital claim (A$n_hosp_pts).

# ---- helpers -------------------------------------------------------------------------------------------------------------------
r2 <- function(x, d = 1) floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d * sign(x)           # round half away from zero
cnt0 <- function(key, x) num(key, x, f(x, 0))                                         # a count: thousands separator, no decimals
pc  <- function(key, x, d = 1) num(key, x, pct(r2(x, d), d))                           # a share in per cent
dec <- function(key, x, d = 1) num(key, x, f(r2(x, d), d))                             # a number with fixed decimals
yv  <- function(d, yr, col) d[[col]][d$yr == yr]
millions <- function(key, x, d = 1) num(key, x, paste0(f(x / 1e6, d), " million"))

# ---- sources outside the data (figures printed in the cited study; each is the value of the abstract of that study) ------------------
cnt0("gbd_deaths", 2377697); cnt0("gbd_u5", 652572); cnt0("gbd_70", 1080958); pc("gbd_wasting", 61.4)     # GBD 2016 Lower Respiratory Infections Collaborators 2018
pc("mca_share", 54, 0)                                                                                        # McAllister 2019: five countries, more than 54% of cases in 2015
cnt0("torres_inc", 14); dec("dherani_or", 1.78, 2)                                                            # Torres 2013 (per 1,000 person-years, age 65+); Dherani 2008
pc("safari_carr", 56.3); pc("titaley_nocare", 25, 0)                                                          # Safari 2024 (combined, 2017); Titaley 2020 (around 25%)
pc("ramirez_mort", 6.5); pc("dharm_readm", 18.3); pc("jain_path", 38, 0); pc("nug_fall", 27.8)                # Ramirez 2017; Dharmarajan 2013; Jain 2015; Nugraheni 2023

# ---- cohort, data and checks -------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
cnt0("n_cohort", cf$analytic_cohort); cnt0("n_member", cf$member_cohort); cnt0("n_fkrtl_pts", cf$pneu_fkrtl_pts); cnt0("n_hosp", A$n_hosp_pts)
cnt0("claims_case", sum(A$setting_split$raw))
.fk <- readRDS("data/fkrtl_pn_claims.rds"); .fkp <- readRDS("data/fktp_pn_claims.rds"); .mem <- readRDS("data/member_pn.rds"); .gm <- readRDS("data/member_latest.rds")
cnt0("fkrtl_rows", nrow(.fk)); cnt0("fkrtl_pers", length(unique(.fk$PSTV01))); cnt0("fktp_rows", nrow(.fkp)); cnt0("member_rows", nrow(.mem)); cnt0("genm_cells", nrow(.gm))
.e <- (is.na(.fk$FKL15A) | trimws(.fk$FKL15A) == "")[.fk$year %in% 2017:2018]
pc("fkl15a_1718", 100 * mean(.e), 0)
rm(.fk, .fkp, .mem, .gm)
millions("members_2023", yv(denom, 2023, "jkn")); millions("gen_wt", A$table1_n$wt[A$table1_n$kolom == "GeneralPop"])
cnt0("pt_missing", sum(is.na(pt$seg))); pc("pt_missing_pct", 100 * sum(is.na(pt$seg)) / nrow(pt))
cnt0("pt_noprov", sum(A$geo_prov$raw_pts[A$geo_prov$prov_name == "Tidak diketahui"]))
dec("w_min", min(pt$w), 1); cnt0("w_max", max(pt$w)); dec("w_med", median(pt$w), 1)
.k <- sum(pt$w)^2 / sum(pt$w^2); cnt0("kish", .k); pc("kish_pct", 100 * .k / nrow(pt))
.one <- function(x) if (x == 1) "one" else f(x, 0)
num("los_excl", 1, .one(A$cfr_inp$n_inp - sum(A$los$n_inp)))
num("cost_zero", 1, .one(sum(A$setting_split$raw) - sum(A$cost_year$n_claims_raw)))

# ---- RQ1: patients per year -------------------------------------------------------------------------------------------------------
py <- A$prev_year_total
for (yy in c(15, 19, 20, 21, 22, 23, 24)) cnt0(paste0("y", yy), yv(py, 2000 + yy, "wt_pts"))
cnt0("wt_total", A$table1_n$wt[A$table1_n$kolom == "Overall"])
pc("fall_2020", 100 * (N$y19$value - N$y20$value) / N$y19$value); pc("fall_2021", 100 * (N$y19$value - N$y21$value) / N$y19$value)
pc("gain_2024", 100 * (N$y24$value / N$y19$value - 1), 0); pc("gain_2023", 100 * (N$y23$value / N$y19$value - 1), 0)
dec("fold_24_15", N$y24$value / N$y15$value); dec("fold_23_15", N$y23$value / yv(py, 2015, "wt_pts"))
dec("mem_fold", yv(denom, 2023, "jkn") / yv(denom, 2015, "jkn"))
for (yy in c(15, 19, 20, 21, 22, 23)) cnt0(paste0("rate", yy), r2(yv(py, 2000 + yy, "wt_pts") / yv(denom, 2000 + yy, "jkn") * 1e5, 0))
for (yy in c(21, 23, 24)) cnt0(paste0("raw", yy), yv(py, 2000 + yy, "raw_pts"))
.pg <- function(yr, g) sum(A$prev_year$wt_pts[A$prev_year$yr == yr & A$prev_year$grank == g])
cnt0("j18_21", .pg(2021, 1)); cnt0("j18_23", .pg(2023, 1))
cnt0("inp_raw21", A$util_year$raw_visits[A$util_year$yr == 2021 & A$util_year$lvl == "fkrtl_inp"])
cnt0("inp_raw23", A$util_year$raw_visits[A$util_year$yr == 2023 & A$util_year$lvl == "fkrtl_inp"])
cnt0("new24", A$y2024$inc$wt_new[1]); pc("new24_share", 100 * A$y2024$inc$wt_new[1] / N$y24$value)

# ---- RQ2: age, sex, groups ----------------------------------------------------------------------------------------------------------
ad <- A$age_dist; gd <- A$genpop_dist
.age_p <- function(lv) ad$wt_pts[ad$age_kat == lv] / sum(ad$wt_pts) * 100
.mem_p <- function(lv) gd$pct[gd$char == "Kelompok Usia" & gd$level == lv]
pc("age_1859", .age_p("18-59 (dewasa)")); pc("age_60", .age_p(">=60 (lansia)"))
pc("u5_share", .age_p("<1 (bayi)") + .age_p("1-4 (balita)")); pc("u5_mem", .mem_p("<1 (bayi)") + .mem_p("1-4 (balita)")); pc("mem_60", .mem_p(">=60 (lansia)"))
ri <- A$repr_index; .ri <- function(ch, lv) ri$repr[ri$char == ch & ri$level == lv]
dec("repr_inf", .ri("Kelompok Usia", "<1 (bayi)"), 2); dec("repr_14", .ri("Kelompok Usia", "1-4 (balita)"), 2)
dec("repr_60", .ri("Kelompok Usia", ">=60 (lansia)"), 2); dec("repr_1859", .ri("Kelompok Usia", "18-59 (dewasa)"), 2)
dec("repr_ppu", .ri("Segmentasi (Membership)", "PPU"), 2); dec("repr_apbn", .ri("Segmentasi (Membership)", "PBI APBN"), 2)
dec("repr_apbd", .ri("Segmentasi (Membership)", "PBI APBD"), 2); dec("repr_mp", .ri("Pulau", "Maluku-Papua"), 2)
ib <- A$inp_by_age; .ib <- function(lv) ib$inp_pct[ib$age_kat == lv]
pc("inp_inf", .ib("<1 (bayi)")); pc("inp_14", .ib("1-4 (balita)")); pc("inp_517", .ib("5-17 (anak/remaja)")); pc("inp_1859", .ib("18-59 (dewasa)")); pc("inp_60", .ib(">=60 (lansia)"))
t1 <- A$table1; .t1 <- function(ch, lv, col) t1[[col]][t1$char == ch & t1$level == lv]
pc("male_pat", .t1("Jenis Kelamin", "Laki-laki", "Overall")); pc("male_mem", .t1("Jenis Kelamin", "Laki-laki", "GeneralPop"))
asx <- A$age_sex; .as <- function(lv, sx) asx$pct[asx$age_kat == lv & asx$sex_lab == sx]
pc("male_inf", .as("<1 (bayi)", "Laki-laki")); pc("male_14", .as("1-4 (balita)", "Laki-laki")); pc("female_1859", .as("18-59 (dewasa)", "Perempuan"))
sp <- A$strata_patient; .sp <- function(g) sp$pct_w[sp$grp == g]
pc("grp_j18", .sp("Pneumonia tak spesifik (J18)")); pc("grp_lri", .sp("Infeksi napas bawah lain (J20-J22)")); pc("grp_spec", .sp("Pneumonia spesifik/per-patogen (J12-J17)"))
pc("grp_j18_fkrtl", .t1("Kelompok Diagnostik", "Pneumonia tak spesifik (J18)", "FKRTL")); pc("grp_lri_fktp", .t1("Kelompok Diagnostik", "Infeksi napas bawah lain (J20-J22)", "FKTP"))

# ---- RQ3: codes, vaccine markers, community ---------------------------------------------------------------------------------------
js <- A$j18_share_year
pc("j18_24", yv(js, 2024, "pct_j18")); pc("j18_min", min(js$pct_j18)); pc("j18_max", max(js$pct_j18))
dd <- A$dx_detail; .dd <- function(rx) dd$pct[grepl(rx, dd$dxname, fixed = TRUE)]
pc("dx_j180", .dd("(J18.0)")); pc("dx_j189", .dd("(J18.9)")); pc("dx_j209", .dd("(J20.9)"))
vp <- A$vprev; .vp <- function(rx) vp$raw_pts[grepl(rx, vp$vprev, fixed = TRUE)]
cnt0("jp13", A$vprev_summary$jp13_pts); cnt0("jp14", .vp("(J14")); cnt0("jp12", .vp("(J12"))
cnt0("pneu_pts", A$vprev_summary$pneu_pts); pc("vprev_pct", 100 * A$vprev_summary$vprev_pts / A$vprev_summary$pneu_pts)
pc("rk18", RK$r2018$pneu_prev, 2); pc("rk23", RK$r2023$pneu_prev, 2); cnt0("rk18_cases", RK$r2018$pneu_cases); cnt0("rk23_cases", RK$r2023$pneu_cases)
pc("ari18", RK$r2018$ispa_prev, 2); pc("ari23", RK$r2023$ispa_prev, 2)
cm <- RK$comparability
pc("rk23_std", cm$est_2023[2], 2); pc("rk_sym18", cm$est_2018[4], 2); pc("rk_sym23", cm$est_2023[4], 2); pc("rk_last18", cm$est_2018[3], 2); pc("rk_last23", cm$est_2023[3], 2)
dec("ratio_12m", cm$ratio[1], 1); dec("ratio_last", cm$ratio[3], 1)
cnt0("cmp_n18", RK$comparability_n[["2018"]]); cnt0("cmp_n23", RK$comparability_n[["2023"]])
cnt0("served23", N$y23$value); cnt0("served23_pn", sum(A$prev_year$wt_pts[A$prev_year$yr == 2023 & A$prev_year$grank %in% 1:2]))
pc("served_ratio", 100 * N$served23_pn$value / N$rk23_cases$value, 0); pc("dpt18", RK$r2018$dpt_hib3_cov); pc("dpt23", RK$r2023$dpt_hib3_cov); pc("mr18", RK$r2018$mr_cov); pc("mr23", RK$r2023$mr_cov)

# ---- RQ4: services -------------------------------------------------------------------------------------------------------------------
cv <- A$coverage; .cv <- function(g) cv$pct[cv$grpc == g]
pc("cov_fkrtl", .cv("FKRTL saja")); pc("cov_fktp", .cv("FKTP saja")); pc("cov_both", .cv("FKTP + FKRTL"))
uy <- A$util_year; .uy <- function(yr, l) uy$wt_visits[uy$yr == yr & uy$lvl == l]
cnt0("out15", .uy(2015, "fkrtl_out")); cnt0("out24", .uy(2024, "fkrtl_out")); cnt0("inp15", .uy(2015, "fkrtl_inp")); cnt0("inp24", .uy(2024, "fkrtl_inp"))
fy <- A$fktp_year
for (yy in c(15, 19, 20, 24)) cnt0(paste0("fktp", yy), yv(fy, 2000 + yy, "wt"))
dec("out_fold", N$out24$value / N$out15$value); dec("inp_fold", N$inp24$value / N$inp15$value); dec("fktp_fold", N$fktp24$value / N$fktp15$value)
pc("fktp_fall", 100 * (N$fktp19$value - N$fktp20$value) / N$fktp19$value, 0)
ss <- A$setting_split; ow <- A$ownership
.ss <- function(s) ss$wt[ss$setting == s]; .ow <- function(o) ow$wt[ow$owner == o]
pc("set_out", 100 * .ss("Rawat Jalan (RJTL)") / sum(ss$wt)); pc("own_priv", 100 * .ow("Swasta") / sum(ow$wt))
millions("set_out_wt", .ss("Rawat Jalan (RJTL)")); millions("set_inp_wt", .ss("Rawat Inap (RITL)")); millions("own_priv_wt", .ow("Swasta")); millions("own_pub_wt", .ow("Publik"))
rr <- A$referral_rate_year
stopifnot(yv(rr, 2015, "pct_via_fktp") == 0, yv(rr, 2016, "pct_via_fktp") == 0)
pc("ref_2015", 0); pc("ref_2017", yv(rr, 2017, "pct_via_fktp")); pc("ref_2018", yv(rr, 2018, "pct_via_fktp")); pc("ref_2020", yv(rr, 2020, "pct_via_fktp")); pc("ref_2024", yv(rr, 2024, "pct_via_fktp"))
rt <- A$referrer_type; .rt <- function(l) rt$pct[rt$perujuk == l][1]
pc("refr_hosp", .rt("Rumah Sakit")); pc("refr_puskesmas", .rt("Puskesmas")); pc("refr_clinic", .rt("Klinik Pratama")); pc("refr_gp", .rt("Dokter Umum"))
rg <- A$referral_geo; addXL("referral_geo", as.data.frame(rg))
cnt0("refg_tot", rg$tot); pc("refg_same", 100 * rg$same_kab / rg$tot); pc("refg_cross", 100 * rg$cross_kab / rg$tot); pc("refg_prov", 100 * rg$cross_prov / rg$tot)
mf <- A$mf_geo; addXL("mf_geo", as.data.frame(mf)); cnt0("mf_tot", mf$tot); pc("mf_prov", mf$same_prov); pc("mf_kab", mf$same_kab)

# ---- RQ5: severity and outcome -----------------------------------------------------------------------------------------------------
lo <- A$los; dec("los_mean_j18", lo$mean_los[lo$grank == 1]); dec("los_mean_spec", lo$mean_los[lo$grank == 2]); cnt0("los_med", lo$median_los[lo$grank == 1])
lc <- A$los_class; .lc <- function(k, col) lc[[col]][grepl(k, lc$kelas_rs, fixed = TRUE)]
dec("los_a", .lc("Class A", "mean_los")); cnt0("los_a_med", .lc("Class A", "median_los")); dec("los_c", .lc("Class C", "mean_los")); dec("los_d", .lc("Class D", "mean_los"))
sv <- A$severity_dist; .sv <- function(l) sv$wt[sv$sev == l]
pc("sev_mild", 100 * .sv("2. Ringan") / sum(sv$wt)); pc("sev_mod", 100 * .sv("3. Sedang") / sum(sv$wt)); pc("sev_severe", 100 * .sv("4. Berat") / sum(sv$wt))
ic <- A$icu_proxy; cnt0("icu_n", ic$raw_icu); cnt0("icu_inp", ic$raw_inp); pc("icu_pct", ic$pct_icu, 2)
em <- A$emergency_year; pc("igd24", yv(em, 2024, "pct_igd")); pc("igd_min", min(em$pct_igd)); pc("igd_max", max(em$pct_igd))
ci <- A$cfr_inp; cnt0("cfr_n", ci$n_inp); cnt0("cfr_deaths", ci$n_death); pc("cfr", 100 * ci$n_death / ci$n_inp)
ca <- A$cfr_by_age; .ca <- function(lv) 100 * ca$n_death[ca$age_kat == lv] / ca$n_inp[ca$age_kat == lv]
pc("cfr_inf", .ca("<1 (bayi)")); pc("cfr_14", .ca("1-4 (balita)")); pc("cfr_517", .ca("5-17 (anak/remaja)")); pc("cfr_1859", .ca("18-59 (dewasa)")); pc("cfr_60", .ca(">=60 (lansia)"))
cg <- A$cfr_by_group; pc("cfr_spec", 100 * cg$n_death[cg$grank == 2] / cg$n_inp[cg$grank == 2]); pc("cfr_j18", 100 * cg$n_death[cg$grank == 1] / cg$n_inp[cg$grank == 1])
mi <- A$mort_inhosp; for (yy in c(15, 17, 23, 24)) cnt0(paste0("death", yy), yv(mi, 2000 + yy, "wt_deaths"))
ra <- A$readmission; addXL("readmission", as.data.frame(ra))
cnt0("readm_n", ra$n_adm_seq); cnt0("readm_k", ra$n_readmit30); pc("readm", ra$pct_readmit30); pc("readm_per_adm", 100 * ra$n_readmit30 / A$n_adm_index)
rs <- A$readmission_sens; cnt0("readm_pairs", rs$same_date_pairs[1])
cnt0("readm_ord_a", rs$n_readmit30[1]); cnt0("readm_ord_b", rs$n_readmit30[2]); cnt0("readm_ord_c", rs$n_readmit30[3])

# ---- RQ6: conditions ----------------------------------------------------------------------------------------------------------------
co <- A$comorbid; .co <- function(l) co$pct[co$komorbid == l]
for (k in list(c("ht", "Hipertensi (I10-15)"), c("copd", "PPOK (J40-44)"), c("tb", "Tuberkulosis (A15-19)"), c("dm", "Diabetes (E10-14)"), c("hf", "Gagal Jantung (I50)"),
               c("ihd", "Penyakit Jantung Iskemik (I20-25)"), c("asthma", "Asma (J45-46)"), c("ckd", "Penyakit Ginjal Kronik (N17-19)"), c("stroke", "Stroke (I60-69)"), c("malnut", "Malnutrisi/gizi buruk (E40-46)"))) {
  pc(paste0("cm_", k[1]), .co(k[2]))
  pc(paste0("old_", k[1]), 100 * co$n_pts[co$komorbid == k[2]] / A$n_pneu_pts)          # the earlier editions divided by all patients
}
cc <- A$comorbid_count; .cc <- function(l) cc$pct[cc$n_komorbid == l]
cnt0("cc_n", sum(cc$n_pts)); cnt0("cc_nc", attr(cc, "n_not_coded")); pc("cc_0", .cc("0")); pc("cc_1", .cc("1")); pc("cc_2", .cc("2")); pc("cc_3", .cc("3+"))

# ---- RQ7: cost ---------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year
for (yy in c(15, 19, 20, 22, 23, 24)) cnt0(paste0("cost", yy), yv(cy, 2000 + yy, "cost_bil_proj"))
dec("cost24_tn", yv(cy, 2024, "cost_bil_proj") / 1000)
cnt0("mean15", yv(cy, 2015, "mean_cost")); cnt0("mean24", yv(cy, 2024, "mean_cost"))
cs <- A$cost_setting; .cs <- function(s, col) cs[[col]][cs$setting == s]
cnt0("cost_inp", .cs("Rawat Inap (RITL)", "total_bil_idr")); cnt0("cost_out", .cs("Rawat Jalan (RJTL)", "total_bil_idr"))
cnt0("mean_inp", .cs("Rawat Inap (RITL)", "mean_cost")); cnt0("mean_out", .cs("Rawat Jalan (RJTL)", "mean_cost"))
pc("inp_share", A$inp_cost_share_latest); pc("inp_share_all", 100 * sum(cs$total_bil_idr[cs$setting == "Rawat Inap (RITL)"]) / sum(cs$total_bil_idr))
cb <- A$cost_by_age; .cb <- function(lv, col) cb[[col]][cb$age_kat == lv]
cnt0("cage_1859", .cb("18-59 (dewasa)", "total_bil_idr")); cnt0("cage_60", .cb(">=60 (lansia)", "total_bil_idr"))
pc("cage_share", 100 * (.cb("18-59 (dewasa)", "total_bil_idr") + .cb(">=60 (lansia)", "total_bil_idr")) / sum(cb$total_bil_idr)); cnt0("mean_60", .cb(">=60 (lansia)", "mean_cost"))
cgr <- A$cost_group; .cgr <- function(g, col) cgr[[col]][cgr$grank == g]
cnt0("cgrp_j18", .cgr(1, "total_bil_idr")); cnt0("cgrp_spec", .cgr(2, "total_bil_idr")); cnt0("cgrp_lri", .cgr(3, "total_bil_idr"))
pc("cgrp_j18_share", 100 * .cgr(1, "total_bil_idr") / sum(cgr$total_bil_idr)); cnt0("mean_spec", .cgr(2, "mean_cost"))
cbt <- A$cbg_top
cnt0("cbg1", cbt$total_bil_idr[1]); cnt0("cbg1_n", cbt$n_claims[1]); cnt0("cbg2", cbt$total_bil_idr[2]); cnt0("cbg2_n", cbt$n_claims[2]); cnt0("cbg2_mean", cbt$mean_cost[2])
pa <- A$pareto; for (k in c(1, 5, 10, 20)) pc(paste0("par", k), pa$spend_share[pa$top_pct == k])

# ---- RQ8: equity ---------------------------------------------------------------------------------------------------------------------
.rep <- function(lv, col) ri[[col]][ri$char == "Segmentasi (Membership)" & ri$level == lv]
pc("seg_ppu_p", .rep("PPU", "Overall")); pc("seg_ppu_m", .rep("PPU", "GeneralPop")); pc("seg_apbn_p", .rep("PBI APBN", "Overall")); pc("seg_apbn_m", .rep("PBI APBN", "GeneralPop"))
pc("seg_apbd_p", .rep("PBI APBD", "Overall")); pc("seg_apbd_m", .rep("PBI APBD", "GeneralPop"))
sg <- A$ses_gradient; .sg <- function(s) sg$rate_per1000[sg$segmen == s]
dec("seg_pbpu", .sg("PBPU (Mandiri)"), 2); dec("seg_bp", .sg("Bukan Pekerja"), 2); dec("seg_ppu_r", .sg("PPU"), 2); dec("seg_apbd", .sg("PBI APBD"), 2); dec("seg_apbn", .sg("PBI APBN"), 2)
dec("seg_ratio", .sg("PBPU (Mandiri)") / .sg("PBI APBN"), 1)
si <- A$ses_gradient_inp; .si <- function(s) si$rate_per100k[si$segmen == s]
cnt0("segi_bp", .si("Bukan Pekerja")); cnt0("segi_apbn", .si("PBI APBN")); dec("segi_ratio", .si("Bukan Pekerja") / .si("PBI APBN"), 1)
sr <- A$served_rate_prov |> dplyr::filter(prov_name != "Tidak diketahui", rate_per100k > 0) |> dplyr::arrange(dplyr::desc(rate_per100k))
cnt0("prov_high", sr$rate_per100k[1]); num("prov_high_name", 0, sr$prov_name[1]); cnt0("prov_low", sr$rate_per100k[nrow(sr)]); num("prov_low_name", 0, sr$prov_name[nrow(sr)])
cnt0("prov20_low", sr$rate_per100k[20])
num("prov_top3", 0, paste0(sr$prov_name[1], " (", f(sr$rate_per100k[1], 0), "), ", sr$prov_name[2], " (", f(sr$rate_per100k[2], 0), ") and ", sr$prov_name[3], " (", f(sr$rate_per100k[3], 0), ")"))
si2 <- A$served_rate_island; .is <- function(i) si2$rate_per100k[si2$island == i]
cnt0("isl_sum", .is("Sumatera")); cnt0("isl_java", .is("Jawa")); cnt0("isl_sul", .is("Sulawesi")); cnt0("isl_kal", .is("Kalimantan")); cnt0("isl_bn", .is("Bali-Nusra")); cnt0("isl_mp", .is("Maluku-Papua"))
pc("mp_member", t1$GeneralPop[t1$char == "Pulau" & t1$level == "Maluku-Papua"]); pc("mp_patient", t1$Overall[t1$char == "Pulau" & t1$level == "Maluku-Papua"])
des <- sr |> dplyr::mutate(per_1000 = rate_per100k / 100) |> dplyr::arrange(per_1000) |> head(12)
dec("des_low", min(des$per_1000), 1); dec("des_high", max(des$per_1000), 1); dec("des_ratio_max", max(sr$rate_per100k) / min(sr$rate_per100k), 1)
.nmp <- sum(sr$island == "Maluku-Papua"); num("des_mp", sum(des$island == "Maluku-Papua"), if (sum(des$island == "Maluku-Papua") == .nmp) paste("all", c("one","two","three","four","five","six")[.nmp], "provinces") else paste(sum(des$island == "Maluku-Papua"), "of the", .nmp, "provinces"))
