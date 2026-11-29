## ============================================================================
## INF-E-01  STEP 2b: community pneumonia, ISPA and immunisation (list RK)
##
## Reads data/riskesdas2018_pn.rds and data/ski2023_pn.rds (made once by
## 00b_extract_riskesdas.R from the Dataverse) and builds RK, the community
## benchmark for JKN-served pneumonia: pneumonia diagnosed by a health worker in the
## last 12 months, ISPA in the last month, DPT-Hib3 and measles-rubella coverage.
## All are self-reported, so they are lower bounds, not radiology or culture results.
## RK$comparability (end of file) compares the two waves, whose questions differ, from the
## aggregate files data/pneumonia_comparability_psu.rds and _age.rds.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"

wprev <- function(flag, w) { ok <- !is.na(flag) & !is.na(w) & w > 0; 100 * sum(w[ok & flag], na.rm = TRUE) / sum(w[ok], na.rm = TRUE) }
wn    <- function(flag, w) { ok <- !is.na(flag) & !is.na(w) & w > 0; sum(w[ok & flag], na.rm = TRUE) }
age_band_rk <- function(a) cut(a, c(-Inf, 0, 4, 17, 59, Inf),
  labels = c("<1 (bayi)", "1-4 (balita)", "5-17 (anak/remaja)", "18-59 (dewasa)", ">=60 (lansia)"))

summ_year <- function(dt, year) {
  out <- list(year = year,
    n_pneu_raw = sum(!is.na(dt$pneu)), n_ispa_raw = sum(!is.na(dt$ispa)),
    pneu_prev = wprev(dt$pneu, dt$w), pneu_cases = wn(dt$pneu, dt$w),
    ispa_prev = wprev(dt$ispa, dt$w), ispa_cases = wn(dt$ispa, dt$w))
  # pneumonia prevalence by age band (bimodal pattern, cross-check against JKN). Not used by the report.
  # The harmonised `age` is 0 for every child under five, so "<1 (bayi)" here holds ages 0-4 and
  # "1-4 (balita)" stays empty; the comparability table below splits under-fives by age in months.
  out$pneu_age <- dt |> filter(!is.na(pneu), !is.na(age), age >= 0, age <= 110) |>
    mutate(ab = age_band_rk(age)) |> group_by(ab) |>
    summarise(prev = wprev(pneu, w), n_raw = n(), cases = wn(pneu, w), .groups = "drop") |> filter(!is.na(ab))
  # by province, and urban/rural
  out$pneu_prov <- dt |> filter(!is.na(pneu), !is.na(prov)) |> group_by(prov) |>
    summarise(prev = wprev(pneu, w), n_raw = n(), .groups = "drop") |> filter(n_raw >= 200) |> arrange(desc(prev))
  out$pneu_urb <- dt |> filter(!is.na(pneu), urb %in% c("CITY", "DISTRICT")) |> group_by(urb) |>
    summarise(prev = wprev(pneu, w), n_raw = n(), .groups = "drop") |>
    mutate(urb = recode(urb, CITY = "Perkotaan", DISTRICT = "Perdesaan"))
  # immunisation coverage among children with a record: DPT-Hib3 (Hib-preventable) and measles-rubella
  dpt_ok <- !is.na(dt$dpt); mr_ok <- !is.na(dt$mr)
  out$dpt_hib3_cov <- if (any(dpt_ok)) wprev(dt$dpt[dpt_ok], dt$w[dpt_ok]) else NA
  out$mr_cov <- if (any(mr_ok)) wprev(dt$mr[mr_ok], dt$w[mr_ok]) else NA
  out$dpt_n_raw <- sum(dpt_ok); out$mr_n_raw <- sum(mr_ok)
  if (any(dpt_ok)) {
    dd <- data.frame(prov = dt$prov[dpt_ok], dpt = dt$dpt[dpt_ok], w = dt$w[dpt_ok])
    out$dpt_prov <- dd |> filter(!is.na(prov)) |> group_by(prov) |>
      summarise(cov = wprev(dpt, w), n_raw = n(), .groups = "drop") |> filter(n_raw >= 100) |> arrange(cov)
  }
  out
}

RK <- list(r2018 = summ_year(readRDS(file.path(DATA, "riskesdas2018_pn.rds")), 2018),
           r2023 = summ_year(readRDS(file.path(DATA, "ski2023_pn.rds")), 2023),
  meta = list(built = as.character(Sys.time()),
    source = "ARC AMALGAM harmonized Riskesdas 2018 + SKI 2023 (Data Integrasi Stabil)",
    var_pneu = "pneumonia_diagnose_year (pneumonia didiagnosis nakes dalam 12 bln terakhir, self-report)",
    var_ispa = "ispa_diagnose (ISPA dalam 1 bln terakhir, self-report; period prevalence)",
    var_immun = "immun_dpt_hib3 (DPT-Hib dosis ke-3 lengkap, Hib-preventable) + immun_mr (Measles-Rubella)",
    note = "Self-report (didiagnosis nakes), bukan radiologi/kultur -> lower bound vs prevalensi sebenarnya. Riskesdas 2018 tidak menanyakan PCV; SKI 2023 menanyakan PCV dosis 1-3 (immun_pcv1-3) tetapi cakupannya belum dianalisis di sini; Hib (via DPT-Hib) dipakai sebagai proksi vaccine-preventable pneumonia."))

## ---- Comparability of the two waves --------------------------------------------
# The 2018 and 2023 pneumonia questions differ (see R/00b_extract_riskesdas.R, section 2), so the two
# published values are separate levels. This table shows what the alignments the data allow give:
# the published indicator, 2023 standardised to the 2018 age structure, diagnoses in the last month
# only, and one symptom rule (the Riskesdas 2018 report's D/G rule) applied to both waves.
# Input: data/pneumonia_comparability_psu.rds (weighted totals per sampling unit) and
# data/pneumonia_comparability_age.rds (weighted totals per age band); aggregates only.
# Each estimate is a ratio sum(y) / sum(w) with the linearised variance of a stratified cluster
# design (sampling units within strata). A stratum with one unit is centred at the grand mean, as
# survey::svydesign does with options(survey.lonely.psu = "adjust").
ratio_ci <- function(p, y) {
  X <- sum(p$w); R <- sum(p[[y]]) / X
  z <- (p[[y]] - R * p$w) / X                      # linearised contribution of each sampling unit
  zbar <- mean(z)
  v <- sum(vapply(split(z, p$strata), function(zh) {
    n <- length(zh)
    if (n > 1) n / (n - 1) * sum((zh - mean(zh))^2) else (zh - zbar)^2
  }, 0))
  se <- sqrt(v)
  c(est = 100 * R, lo = 100 * (R - 1.96 * se), hi = 100 * (R + 1.96 * se))
}
cmp_psu <- readRDS(file.path(DATA, "pneumonia_comparability_psu.rds"))
cmp_age <- readRDS(file.path(DATA, "pneumonia_comparability_age.rds"))
by_year <- split(cmp_psu, cmp_psu$year)
std_age <- local({                                  # 2023 rate per band, weighted by the 2018 age shares
  a18 <- cmp_age[cmp_age$year == 2018, ]; a23 <- cmp_age[cmp_age$year == 2023, ]
  a23 <- a23[match(a18$band, a23$band), ]
  100 * sum(a18$w / sum(a18$w) * a23$d12 / a23$w)
})
row_ci <- function(label, y, std = NULL) {
  e18 <- ratio_ci(by_year[["2018"]], y); e23 <- ratio_ci(by_year[["2023"]], y)
  if (!is.null(std)) e23 <- c(est = std, lo = NA, hi = NA)
  data.frame(Measure = label, est_2018 = e18[["est"]], lo_2018 = e18[["lo"]], hi_2018 = e18[["hi"]],
             est_2023 = e23[["est"]], lo_2023 = e23[["lo"]], hi_2023 = e23[["hi"]], ratio = e18[["est"]] / e23[["est"]])
}
RK$comparability <- rbind(
  row_ci("Diagnosed by a health worker, last 12 months (published indicator)", "d12"),
  row_ci("Same, 2023 standardised to the 2018 age structure", "d12", std = std_age),
  row_ci("Diagnosed in the last month only", "d1"),
  row_ci("Diagnosed, or fever + cough + difficult breathing (Riskesdas 2018 rule, both waves)", "dg3"))
RK$comparability_n <- vapply(by_year, function(p) sum(p$n), 0)   # people in each survey
