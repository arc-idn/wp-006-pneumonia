## ============================================================================
## INF-E-01  STEP 2: TABLES (mh + pt + pnrtl -> list A)
##
## Needs the objects made by 01_clean.R. Builds every number the report shows
## into one list, A, organised by the report's pillars (A prevalence ... I equity).
## The report reads A$<name>. "wt" columns are weighted by PSTV15 (national
## projection); "raw" columns are sample counts.
##
## Rounding: pg_round() rounds halves away from zero, as the original PostgreSQL
## engine did for numeric values; round() (R) rounds halves to even and is kept
## where the original engine rounded a double or rounded in R.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })
source("R/arc_engine_helpers.R", local = TRUE)    # cost_headline_str() only; no database is used here

pg_round <- function(x, digits = 0) sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
wsum <- function(w) if (length(w) == 0 || all(is.na(w))) NA_real_ else pg_round(sum(w, na.rm = TRUE))
q_type7 <- function(x, p) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else unname(quantile(x, p, type = 7)) }  # = percentile_cont
cnt <- function(x) sum(x %in% TRUE)                                   # count(*) FILTER (WHERE x)
pgmean <- function(x, digits = 1) pg_round(mean(x), digits)           # round(avg(x)::numeric, digits)
pcost <- function(cost, w) if (all(is.na(cost))) NA_real_ else sum(cost * w, na.rm = TRUE)   # sum(cost * w)
fkrtl <- mh[mh$src == "FKRTL", ]
strict <- !is.na(mh$code) & mh$grank %in% c(1L, 2L)                   # true pneumonia (J12-J18)
age_band <- function(age) ifelse(age < 1, "<1 (bayi)", ifelse(age < 5, "1-4 (balita)", ifelse(age < 18, "5-17 (anak/remaja)",
                                 ifelse(age < 60, "18-59 (dewasa)", ">=60 (lansia)"))))
age_ord <- function(age) ifelse(age < 1, 1L, ifelse(age < 5, 2L, ifelse(age < 18, 3L, ifelse(age < 60, 4L, 5L))))

A <- list()
A$meta <- list(built = as.character(Sys.time()),
  source = "the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def = "Pasien pneumonia/ISPB = >=1 klaim J12-J18 (pneumonia) ATAU J20-J22 (infeksi saluran napas bawah akut) di FKL15A/16/17A/18/SDX (FKRTL) atau FKP15 (FKTP).",
  cost_def = "Biaya = FKL48 (biaya verifikasi / verified-paid). Total disetahunkan dengan bobot PSTV15. /1e9 = miliar.",
  scope_def = "Biaya penyakit = klaim FKRTL ber-kode tema (J12-J22) di FKL15A/SDX (claim-level), konsisten antara demand & supply.",
  years = "2015-2024", weight = "PSTV15 (proyeksi nasional)", rank_lab = RANK_LAB,
  mh_rows = nrow(mh), mh_pids = length(mhpid), case_pids = length(pnpid), fktp_tabs = FKTP_TABLES)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
A$cohort_flow <- data.frame(
  member_cohort = ref_counts$member_cohort, any_fkrtl_claim = ref_counts$any_fkrtl_claim,
  pneu_fkrtl_pts = n_distinct(fkrtl$pid[!is.na(fkrtl$code)]),
  fktp_pneu_pts = n_distinct(mh$pid[mh$src == "FKTP"]),
  inpatient_pts = n_distinct(mh$pid[mh$lvl == "fkrtl_inp" & !is.na(mh$code)]),
  analytic_cohort = length(mhpid))

A$strata_patient <- pt |> count(grp, wt = w, name = "weighted") |>
  left_join(count(pt, grp, name = "raw"), by = "grp") |>
  mutate(pct_w = round(100 * weighted / sum(weighted), 1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo / bimodal age ------------------
vr <- mh |> group_by(pid, yr) |> summarise(w = mxn(w), grank = min(grank), .groups = "drop")
A$prev_year <- vr |> group_by(yr, grank) |> summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |>
  arrange(yr, grank) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
A$incidence <- pt |> filter(first_yr >= 2016) |> count(first_yr, wt = w, name = "wt_new") |>
  left_join(count(filter(pt, first_yr >= 2016), first_yr, name = "raw_new"), by = "first_yr") |> rename(yr = first_yr)
A$age_dist <- pt |> filter(!is.na(age_kat)) |> count(age_kat, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(age_kat)), age_kat, name = "raw_pts"), by = "age_kat") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1))
A$age_sex <- pt |> filter(!is.na(age_kat), sex %in% c(1, 2)) |>
  count(age_kat, sex_lab, wt = w, name = "wt_pts") |>
  group_by(age_kat) |> mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> ungroup()
A$inp_by_age <- pt |> filter(!is.na(age_kat)) |>
  group_by(age_kat) |> summarise(n_pts = n(), wt_pts = round(sum(w)),
    n_inp = sum(any_inp), inp_pct = round(100 * mean(any_inp), 1), .groups = "drop")
A$geo_prov <- pt |> count(prov, wt = w, name = "wt_pts") |> left_join(count(pt, prov, name = "raw_pts"), by = "prov") |>
  left_join(prov_lu, by = "prov") |> mutate(prov_name = coalesce(prov_name, "Tidak diketahui"),
  island = coalesce(island, "Tidak diketahui"), pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island != "Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts = sum(wt_pts), raw_pts = sum(raw_pts), .groups = "drop") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(kab)), kab, name = "raw_pts"), by = "kab") |> arrange(desc(wt_pts))

## ---- diagnostic detail: J18 dominance + per-pathogen + dx-name table -------
A$dx_detail <- fkrtl |> filter(!is.na(dxname)) |> group_by(dxname) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$dx_detail <- A$dx_detail |> mutate(pct = round(100 * raw / sum(raw), 1))
A$vprev <- fkrtl |> filter(!is.na(vprev)) |> group_by(vprev) |>
  summarise(raw_claims = n(), wt_claims = wsum(w), raw_pts = n_distinct(pid), .groups = "drop") |> arrange(desc(wt_claims))
A$vprev_summary <- data.frame(
  vprev_pts = n_distinct(fkrtl$pid[!is.na(fkrtl$vprev)]),
  pneu_pts = n_distinct(fkrtl$pid[!is.na(fkrtl$code) & fkrtl$grank %in% c(1L, 2L)]),
  jp13_pts = n_distinct(fkrtl$pid[code3(fkrtl$code) %in% "J13"]))
A$j18_share_year <- fkrtl |> group_by(yr) |>
  summarise(raw_j18 = cnt(code3(code) == "J18"), raw_pneu = cnt(!is.na(code) & grank %in% c(1L, 2L)), .groups = "drop") |>
  mutate(pct_j18 = ifelse(raw_pneu == 0, NA_real_, pg_round(100 * raw_j18 / raw_pneu, 1))) |> arrange(yr)

## ---- PILLAR B: FKTP ---------------------------------------------------------
A$fktp_dx <- mh |> filter(src == "FKTP") |> group_by(grank) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |>
  arrange(desc(wt)) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$fktp_year <- mh |> filter(src == "FKTP") |> group_by(yr) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(yr)
ptc <- pt |> mutate(grpc = case_when(any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
                                     !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"))
A$coverage <- ptc |> count(grpc, wt = w, name = "wt") |> left_join(count(ptc, grpc, name = "raw"), by = "grpc") |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity / LOS / setting / ICU proxy ------------------
A$util_year <- mh |> group_by(yr, lvl) |> summarise(raw_visits = n(), wt_visits = wsum(w), .groups = "drop") |> arrange(yr, lvl) |>
  mutate(level = recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap"))
inp <- mh[mh$lvl == "fkrtl_inp" & strict & !is.na(mh$dis) & !is.na(mh$d), ]
inp$los <- as.integer(inp$dis - inp$d)
inp <- inp[inp$los >= 0 & inp$los <= 365, ]
A$los <- inp |> group_by(grank) |> summarise(n_inp = n(), mean_los = pgmean(los, 1), median_los = q_type7(los, .5),
    q1 = q_type7(los, .25), q3 = q_type7(los, .75), .groups = "drop") |> arrange(grank) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
inp$kelas_rs <- ifelse(inp$htype %in% c(1, 5, 9), "RS Kelas A", ifelse(inp$htype %in% c(2, 6, 10), "RS Kelas B",
                ifelse(inp$htype %in% c(3, 7, 11), "RS Kelas C", ifelse(inp$htype %in% c(4, 8, 12), "RS Kelas D",
                ifelse(inp$htype %in% 25, "Klinik", "RS Khusus/Lain")))))
A$los_class <- inp |> group_by(kelas_rs) |> summarise(n_inp = n(), mean_los = pgmean(los, 1), median_los = q_type7(los, .5),
    .groups = "drop") |> arrange(desc(n_inp))
fkrtl$setting <- ifelse(fkrtl$lvl == "fkrtl_inp", "Rawat Inap (RITL)", "Rawat Jalan (RJTL)")
A$setting_split <- fkrtl |> group_by(setting) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$ownership <- fkrtl |> mutate(owner = ifelse(own %in% 9, "Swasta", ifelse(own %in% 1:8, "Publik", "Lainnya"))) |>
  group_by(owner) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$emergency_year <- fkrtl |> group_by(yr) |>
  summarise(raw_igd = cnt(poli %in% c(7, 14)), tot_fkrtl = n(), wt_igd = wsum(w[poli %in% c(7, 14)]), .groups = "drop") |>
  arrange(yr) |> mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1))
cb <- fkrtl[!is.na(fkrtl$cbg), ]
A$icu_proxy <- data.frame(raw_icu = sum(grepl("INTENSIF|ICU|ICCU|HCU|VENTILAT", cb$cbg)),
  raw_inp = sum(cb$lvl == "fkrtl_inp" & !is.na(cb$code))) |>
  mutate(pct_icu = ifelse(raw_inp == 0, NA_real_, pg_round(100 * raw_icu / raw_inp, 2)))
sev <- pnrtl[pnrtl$FKL10 %in% 2 & (or3(rx(toupper(pnrtl$FKL15A), "^J1[2-8]"), rx(toupper(pnrtl$SDX), "(^|[^A-Z])J1[2-8]")) %in% TRUE), ]
# FKL23 is the INA-CBG severity level: the data hold codes 2, 3 and 4, and the ARC rule is 2 = Mild, 3 = Moderate, 4 = Severe.
# (Edition 3 correction: editions 1 and 2 labelled the codes 1-3 and showed code 4 as "Not recorded".)
sev$sev <- ifelse(sev$FKL23 %in% 2, "2. Ringan", ifelse(sev$FKL23 %in% 3, "3. Sedang", ifelse(sev$FKL23 %in% 4, "4. Berat", "Tidak tercatat")))
A$severity_dist <- sev |> group_by(sev) |> summarise(raw = n(), wt = wsum(PSTV15), .groups = "drop") |> arrange(sev)

## ---- PILLAR D: referral & connectivity -------------------------------------
A$referral_rate_year <- pnrtl |> group_by(yr = as.integer(year)) |>
  summarise(pct_via_fktp = pg_round(100 * cnt(!is.na(FKP02) & btrim(FKP02) != "") / n(), 1), .groups = "drop") |> arrange(yr)
A$referrer_type <- pnrtl |> filter(FKL10 %in% 2, !is.na(FKL28), FKL28 != 98) |> group_by(code = as.integer(FKL28)) |>
  summarise(raw = n(), .groups = "drop") |> arrange(desc(raw)) |>
  mutate(perujuk = recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
    `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
    pct = round(100 * raw / sum(raw), 1))
rg <- pnrtl[pnrtl$FKL10 %in% 2 & !is.na(pnrtl$FKL25) & pnrtl$FKL25 != 98, ]
A$referral_geo <- data.frame(
  same_kab = cnt(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26),
  cross_kab = cnt(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26),
  cross_prov = cnt(rg$FKL05 != rg$FKL25), tot = nrow(rg))

## ---- PILLAR E: member <-> facility geography -------------------------------
mfm <- members[!is.na(members$PSTV09) & !is.na(members$PSTV13), ]
A$mf_geo <- data.frame(tot = nrow(mfm),
  same_prov = pg_round(100 * cnt(mfm$PSTV09 == mfm$PSTV13) / nrow(mfm), 1),
  same_kab = pg_round(100 * cnt(mfm$PSTV10 == mfm$PSTV14) / nrow(mfm), 1))

## ---- PILLAR F: outcome / mortality / CFR -----------------------------------
A$mort_inhosp <- fkrtl |> filter(fkl14 %in% 3) |> group_by(yr) |>
  summarise(raw_deaths = n(), wt_deaths = wsum(w), .groups = "drop") |> arrange(yr)
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear, wt = w, name = "wt_deaths") |>
  left_join(count(filter(pt, !is.na(dyear)), dyear, name = "raw_deaths"), by = "dyear")
A$mort_overall <- list(n_pts = nrow(pt), deaths_pstv18 = sum(!is.na(pt$dyear)),
  deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct = round(100 * sum(!is.na(pt$dyear)) / nrow(pt), 2))
sinp <- mh[mh$lvl == "fkrtl_inp" & strict, ]                         # true-pneumonia admissions
A$cfr_inp <- data.frame(n_inp = nrow(sinp), n_death = cnt(sinp$fkl14 == 3)) |>
  mutate(cfr_pct = pg_round(100 * n_death / n_inp, 2))
sa <- sinp[!is.na(sinp$birth), ]; sa$age <- sa$yr - as.integer(format(sa$birth, "%Y")); sa <- sa[sa$age >= 0 & sa$age <= 110, ]
sa$age_kat <- age_band(sa$age); sa$ord <- age_ord(sa$age)
A$cfr_by_age <- sa |> group_by(age_kat, ord) |> summarise(n_inp = n(), n_death = cnt(fkl14 == 3), .groups = "drop") |>
  arrange(ord) |> mutate(cfr_pct = pg_round(100 * n_death / n_inp, 2))
A$cfr_by_group <- sinp |> group_by(grank) |> summarise(n_inp = n(), n_death = cnt(fkl14 == 3), .groups = "drop") |>
  arrange(grank) |> mutate(cfr_pct = pg_round(100 * n_death / n_inp, 2), grp = factor(glab(grank), levels = RANK_LAB))
# Readmission within 30 days: next pneumonia admission starting 0-30 days after the previous discharge.
# Order of a patient's admissions: admission date, then discharge date. (Edition 3 correction: the first editions ordered by
# admission date only, so 74 patient-date pairs with two admissions on the same date had no defined order.)
adm <- sinp[!is.na(sinp$d), ] |> arrange(pid, d, dis) |> group_by(pid) |>
  mutate(gap = as.integer(d - lag(dis))) |> ungroup()
adm <- adm[!is.na(adm$gap), ]
A$readmission <- data.frame(n_adm_seq = nrow(adm), n_readmit30 = cnt(adm$gap >= 0 & adm$gap <= 30)) |>
  mutate(pct_readmit30 = ifelse(n_adm_seq == 0, NA_real_, pg_round(100 * n_readmit30 / n_adm_seq, 1)))

# Sensitivity of the readmission count to the order of two admissions of one patient on the same date (edition 5; the count of the table above is the
# first row). Writes A$readmission_sens only; no earlier object changes.
sx <- sinp[!is.na(sinp$d), ]
n_readmit <- function(a) {
  a <- a |> group_by(pid) |> mutate(gap = as.integer(d - lag(dis))) |> ungroup(); a <- a[!is.na(a$gap), ]
  cnt(a$gap >= 0 & a$gap <= 30)
}
A$readmission_sens <- data.frame(
  order = c("admission date, then discharge date ascending (used)", "admission date, then discharge date descending", "admission date only (order of the file)"),
  n_readmit30 = c(n_readmit(arrange(sx, pid, d, dis)), n_readmit(arrange(sx, pid, d, desc(dis))), n_readmit(arrange(sx, pid, d))),
  same_date_pairs = sum(duplicated(sx[c("pid", "d")])))
A$n_adm_index <- nrow(sinp)

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
# A comorbidity counts when its code starts FKL15A or sits in SDX (not glued to a letter).
N_PN <- nrow(pt); A$n_pneu_pts <- N_PN
# Edition 5 correction: a comorbidity can only be read from a hospital claim, so the share is taken over the patients with at least one hospital
# claim (N_HOSP), not over all patients. Editions 1 to 4 divided by all patients, primary-care-only patients included, which lowered every share.
N_HOSP <- n_distinct(pnrtl$PSTV01); A$n_hosp_pts <- N_HOSP
cmd <- function(r) n_distinct(pnrtl$PSTV01[grepl(paste0("^", r), toupper(pnrtl$FKL15A)) | grepl(paste0("(^|[^A-Z])", r), toupper(pnrtl$SDX))])
cm <- c(dm = cmd("E1[0-4]"), ht = cmd("I1[0-5]"), ihd = cmd("I2[0-5]"), hf = cmd("I50"), copd = cmd("J4[0-4]"),
        asthma = cmd("J4[5-6]"), tb = cmd("A1[5-9]"), ckd = cmd("N1[789]"), malnut = cmd("E4[0-6]"), stroke = cmd("I6"))
A$comorbid <- data.frame(key = names(cm), n_pts = as.numeric(cm)) |>
  mutate(komorbid = recode(key, dm = "Diabetes (E10-14)", ht = "Hipertensi (I10-15)",
    ihd = "Penyakit Jantung Iskemik (I20-25)", hf = "Gagal Jantung (I50)", copd = "PPOK (J40-44)",
    asthma = "Asma (J45-46)", tb = "Tuberkulosis (A15-19)", ckd = "Penyakit Ginjal Kronik (N17-19)",
    malnut = "Malnutrisi/gizi buruk (E40-46)", stroke = "Stroke (I60-69)"),
    pct = round(100 * n_pts / N_HOSP, 1)) |> arrange(desc(n_pts)) |> select(komorbid, n_pts, pct) |> tibble::as_tibble()
# Number of chronic comorbidities per patient (diabetes, hypertension, IHD, COPD/asthma, CKD).
# SQL semantics kept: when every claim of a patient is empty in FKL15A and SDX for one group, that group is missing,
# the sum is missing. Edition 3 correction: those patients are left out of the table (editions 1 and 2 counted them in "3+");
# their number is kept in attr(A$comorbid_count, "n_not_coded").
flag_max <- function(r) {
  f <- or3(rx(pnrtl$FKL15A, paste0("^", r)), rx(pnrtl$SDX, paste0("(^|[^A-Z])", r)))
  tapply(as.integer(f), pnrtl$PSTV01, function(x) if (all(is.na(x))) NA_integer_ else max(x, na.rm = TRUE))
}
ncc <- flag_max("E1[0-4]") + flag_max("I1[0-5]") + flag_max("I2[0-5]") + flag_max("J4[0-6]") + flag_max("N1[789]")
ncc <- ncc[names(ncc) %in% mhpid]
n_not_coded <- sum(is.na(ncc))
ncc <- ncc[!is.na(ncc)]
A$comorbid_count <- data.frame(n_komorbid = ifelse(ncc %in% 0, "0", ifelse(ncc %in% 1, "1", ifelse(ncc %in% 2, "2", "3+")))) |>
  count(n_komorbid, name = "n_pts") |> arrange(n_komorbid) |> mutate(n_pts = as.numeric(n_pts), pct = round(100 * n_pts / sum(n_pts), 1))
attr(A$comorbid_count, "n_not_coded") <- n_not_coded

## ---- PILLAR H: economics (FKL48) -------------------------------------------
# Cost per year from every claim that meets the case definition (FKL48 above zero): raw in-sample and weighted projection.
cy <- pnrtl[pnrtl$pn_hit & pnrtl$FKL48 > 0 & !is.na(pnrtl$FKL48), ]
A$cost_year <- cy |> group_by(yr = as.numeric(year)) |>
  summarise(n_claims_raw = n(), cost_bil_insample = round(sum(FKL48) / 1e9, 1), cost_bil_proj = round(sum(FKL48 * PSTV15) / 1e9, 1),
            mean_cost = round(mean(FKL48), 0), .groups = "drop") |> arrange(yr) |> as.data.frame()
.ly <- max(A$cost_year$yr); .lr <- A$cost_year[A$cost_year$yr == .ly, ]
attr(A$cost_year, "latest_year") <- .ly
attr(A$cost_year, "cost_latest_bil_proj") <- as.numeric(.lr$cost_bil_proj[1])
attr(A$cost_year, "cost_latest_bil_insample") <- as.numeric(.lr$cost_bil_insample[1])
attr(A$cost_year, "mean_cost_latest") <- as.numeric(.lr$mean_cost[1])
A$cost_headline <- cost_headline_str(A$cost_year)   # latest year only, never cumulative
A$cost_median_year <- fkrtl |> filter(!is.na(cost)) |> group_by(yr) |>
  summarise(n_claims = n(), median_cost = q_type7(cost, .5), .groups = "drop") |> arrange(yr)
A$cost_setting <- fkrtl |> filter(!is.na(cost)) |> group_by(setting) |>
  summarise(n_claims = n(), total_bil_idr = pg_round(pcost(cost, w) / 1e9, 2), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr))
A$cost_group <- fkrtl |> filter(!is.na(cost), !is.na(code)) |> group_by(grank) |>
  summarise(n_claims = n(), total_bil_idr = pg_round(pcost(cost, w) / 1e9, 2), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr)) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$cbg_top <- fkrtl |> filter(!is.na(cbg), cbg != "") |> group_by(cbg) |>
  summarise(n_claims = n(), total_bil_idr = pg_round(pcost(cost, w) / 1e9, 2),
            mean_cost = if (all(is.na(cost))) NA_real_ else pg_round(mean(cost, na.rm = TRUE)), .groups = "drop") |>
  arrange(desc(total_bil_idr)) |> head(15)
ca <- fkrtl[!is.na(fkrtl$cost) & !is.na(fkrtl$birth), ]; ca$age <- ca$yr - as.integer(format(ca$birth, "%Y")); ca <- ca[ca$age >= 0 & ca$age <= 110, ]
ca$age_kat <- age_band(ca$age); ca$ord <- age_ord(ca$age)
A$cost_by_age <- ca |> group_by(age_kat, ord) |>
  summarise(n_claims = n(), total_bil_idr = pg_round(sum(cost * w) / 1e9, 2), mean_cost = pg_round(mean(cost)), .groups = "drop") |> arrange(ord)
pc <- pt |> filter(!is.na(total_cost) & total_cost > 0) |> arrange(desc(total_cost)) |>
  mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
  spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
A$cost_latest_year         <- attr(A$cost_year, "latest_year")
A$cost_latest_bil_proj     <- attr(A$cost_year, "cost_latest_bil_proj")
A$cost_latest_bil_insample <- attr(A$cost_year, "cost_latest_bil_insample")
cl <- fkrtl[!is.na(fkrtl$cost) & fkrtl$yr == as.integer(.ly), ]
A$inp_cost_share_latest <- pg_round(100 * sum((cl$cost * cl$w)[cl$lvl == "fkrtl_inp"]) / sum(cl$cost * cl$w), 1)

## ===========================================================================
## Table 1: sample characteristics (FKTP / FKRTL / Overall / General Population)
## ===========================================================================
# General JKN membership: genm is one row per segment x province x sex x class x age cell (n people, w weight).
gl <- function(chr, level) {
  d <- data.frame(chr = chr, level = level, n = genm$n, w = genm$w)
  d <- d[!is.na(d$level), ]
  d |> group_by(chr, level) |> summarise(n = sum(n), w = sum(w), .groups = "drop") |>
    mutate(pct = pg_round(100 * w / sum(w), 1)) |> select(chr, level, pct, n)
}
ok_age <- !is.na(genm$age) & genm$age >= 0 & genm$age <= 110
gen <- bind_rows(
  gl("Jenis Kelamin", ifelse(genm$sex %in% 1, "Laki-laki", ifelse(genm$sex %in% 2, "Perempuan", NA))),
  gl("Kelompok Usia", ifelse(ok_age, age_band(genm$age), NA)),
  gl("Segmentasi (Membership)", c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")[as.character(genm$seg)]),
  gl("Kelas Rawat", c(`1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III")[as.character(genm$kelas)]),
  gl("Pulau", ifelse(genm$prov >= 11 & genm$prov <= 21, "Sumatera", ifelse(genm$prov >= 31 & genm$prov <= 36, "Jawa",
        ifelse(genm$prov >= 51 & genm$prov <= 53, "Bali-Nusra", ifelse(genm$prov >= 61 & genm$prov <= 65, "Kalimantan",
        ifelse(genm$prov >= 71 & genm$prov <= 76, "Sulawesi", ifelse(genm$prov >= 81, "Maluku-Papua", NA))))))))
A$genpop_dist <- as.data.frame(gen) |> rename(char = chr)
gp_n <- data.frame(raw = sum(genm$n), wt = pg_round(sum(genm$w)))
pt$island <- coalesce(prov_lu$island[match(pt$prov, prov_lu$prov)], "Tidak diketahui")
wdist <- function(df, var, lab) {
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
    count(level = as.character(.data[[var]]), wt = w, name = "n") |>
    mutate(pct = round(100 * n / sum(n), 1), char = lab) |> select(char, level, pct) }
col_long <- function(df, with_grp) {
  out <- bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
    wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"),
    wdist(df, "island", "Pulau"))
  if (with_grp) out <- bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
o  <- col_long(pt, TRUE)    |> rename(Overall = pct)
ff <- col_long(filter(pt, any_fktp), TRUE)  |> rename(FKTP = pct)
fr <- col_long(filter(pt, any_fkrtl), TRUE) |> rename(FKRTL = pct)
gp <- A$genpop_dist |> transmute(char = char, level, GeneralPop = pct)
A$table1 <- ff |> full_join(fr, by = c("char", "level")) |> full_join(o, by = c("char", "level")) |>
  full_join(gp, by = c("char", "level")) |>
  mutate(char = factor(char, levels = char_order)) |> arrange(char, desc(Overall)) |>
  select(char, level, FKTP, FKRTL, Overall, GeneralPop)
A$table1_n <- data.frame(kolom = c("FKTP", "FKRTL", "Overall", "GeneralPop"),
  wt = c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw = c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I: equity and representation against the general population
## ===========================================================================
A$genpop_prov <- genm[!is.na(genm$prov), ] |> group_by(prov) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop")
A$genpop_seg  <- genm[genm$seg %in% 1:5, ] |> group_by(seg) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, pn_wt = wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(pn_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
pn_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt = w, name = "pn_wt")
A$ses_gradient <- pn_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per1000 = round(pn_wt / genpop_wt * 1000, 2)) |> arrange(desc(rate_per1000))
pn_inp_seg <- pt |> filter(seg %in% 1:5, any_inp) |> count(seg, wt = w, name = "inp_wt")
A$ses_gradient_inp <- pn_inp_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per100k = round(inp_wt / genpop_wt * 1e5, 1)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop > 0) |>
  mutate(repr = round(Overall / GeneralPop, 2)) |> select(char, level, Overall, GeneralPop, repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(pn_wt = sum(pn_wt), genpop_wt = sum(genpop_wt), .groups = "drop") |>
  mutate(rate_per100k = round(pn_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))

## ---- latest-year (2024) snapshot ----------------------------------------------
A$y2024 <- list(
  prev_pts = A$prev_year_total |> filter(yr == 2024),
  inc = A$incidence |> filter(yr == 2024),
  cost_bil = A$cost_year |> filter(yr == 2024),
  igd = A$emergency_year |> filter(yr == 2024),
  deaths = A$mort_inhosp |> filter(yr == 2024),
  j18_share = A$j18_share_year |> filter(yr == 2024),
  util = A$util_year |> filter(yr == 2024))
A$pt <- pt
