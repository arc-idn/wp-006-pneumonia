## ============================================================================
## INF-E-01  STEP 0b: EXTRACT from the Dataverse (Dataverse -> analysis/data/)
##
## Reads three Dataverse sources, read-only, through the single ARC_DATAVERSE variable,
## and keeps only what the report needs. No estimate is decided here; that is R/02b_riskesdas.R
## and the report. Run again only if a source file changes.
##   Rscript analysis/R/00b_extract_riskesdas.R
## Files written:
##   data/riskesdas2018_pn.rds, data/ski2023_pn.rds   survey columns for the community benchmark (section 1)
##   data/pneumonia_comparability_psu.rds             weighted totals per sampling unit, both waves (section 2)
##   data/pneumonia_comparability_age.rds             weighted totals per age band, both waves (section 2)
##   data/djsn_members.rds                            national JKN membership per year, DJSN (section 3)
## Sections 2 and 3 write aggregates only: no row describes one person.
## ============================================================================
suppressPackageStartupMessages({ library(haven); library(dplyr); library(readxl) })
DATAVERSE <- Sys.getenv("ARC_DATAVERSE", "data/dataverse")
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, showWarnings = FALSE)
RK_DIR <- file.path(DATAVERSE, "1. Population Based", "Riskesdas", "2. Data Hasil")
SURVEYS <- c(`2018` = "Data Integrasi Stabil Riskesdas 2018.rds", `2023` = "Data Integrasi Stabil SKI 2023.rds")
WEIGHTS <- list(`2018` = c("weight_final", "weight_total"), `2023` = c("weight_total", "weight_final"))

# yes/no items as TRUE/FALSE/NA ("Yes", "Yes memory", "Yes note" all count as yes)
yn <- function(x) { f <- as.character(haven::as_factor(x)); ifelse(grepl("^Yes", f), TRUE, ifelse(f == "No", FALSE, NA)) }

## ---- 1. Survey columns for the community benchmark ------------------------------
pull_year <- function(d, file, weight_candidates) {
  wv <- intersect(weight_candidates, names(d))[1]
  has <- function(v) v %in% names(d)
  na_lgl <- rep(NA, nrow(d))
  out <- data.frame(
    w = as.numeric(d[[wv]]),
    age = suppressWarnings(as.numeric(haven::zap_labels(d$age))),
    prov = as.character(d$province_gis_name),
    urb = as.character(haven::as_factor(d$district_type)),
    pneu = if (has("pneumonia_diagnose_year")) yn(d[["pneumonia_diagnose_year"]]) else na_lgl,
    ispa = if (has("ispa_diagnose")) yn(d[["ispa_diagnose"]]) else na_lgl,
    dpt = if (has("immun_dpt_hib3")) yn(d[["immun_dpt_hib3"]]) else na_lgl,
    mr = if (has("immun_mr")) yn(d[["immun_mr"]]) else na_lgl)
  message(file, ": weight variable ", wv, ", ", nrow(out), " rows")
  out
}

## ---- 2. Comparability aggregates (the 2018 and 2023 pneumonia items differ) -------
# The two waves ask about pneumonia with different wording (2018 A03 names "with or without a chest
# X-ray" and "doctor/nurse/midwife"; 2023 A09 names neither), a different symptom stem (2023 A11 asks
# about breathlessness "accompanied by" fever, cough and difficult breathing) and in different seasons.
# The report therefore compares the waves only through the alignments the microdata allow:
#   d12  diagnosed by a health worker in the last 12 months (answer 1 or 2), the published indicator
#   d1   diagnosed in the last month only (answer 1)
#   dg3  diagnosed, or (not diagnosed and) high fever + cough + difficult breathing all reported:
#        the Riskesdas 2018 report's D/G rule, applied to both waves
# "Don't know" is No in both harmonised files. Age bands follow the national report tables; the
# harmonised `age` is 0 for every child under five, so under-fives are split by `age.month`.
AGE_BANDS <- c("<1", "1-4", "5-14", "15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")
age_band <- function(age, age_month) {
  b <- as.character(cut(age, c(4, 14, 24, 34, 44, 54, 64, 74, Inf), labels = AGE_BANDS[-(1:2)]))
  u5 <- !is.na(age) & age < 5
  b[u5] <- ifelse(age_month[u5] < 12, "<1", ifelse(age_month[u5] <= 59, "1-4", NA))
  factor(b, levels = AGE_BANDS)
}
comparability <- function(d, year, weight_candidates) {
  wv <- intersect(weight_candidates, names(d))[1]
  x <- data.frame(
    strata = as.character(haven::zap_labels(d$strata)), psu = as.character(haven::zap_labels(d$psu)),
    w = as.numeric(d[[wv]]),
    d12 = yn(d$pneumonia_diagnose_year) %in% TRUE, d1 = yn(d$pneumonia_diagnose_month) %in% TRUE,
    sym3 = yn(d$pneumonia_high_fever) %in% TRUE & yn(d$pneumonia_cough) %in% TRUE & yn(d$pneumonia_dyspneu) %in% TRUE,
    band = age_band(suppressWarnings(as.numeric(haven::zap_labels(d$age))),
                    suppressWarnings(as.numeric(haven::zap_labels(d[["age.month"]])))))
  stopifnot(!anyNA(x$w), all(x$w > 0), !anyNA(x$strata), !anyNA(x$psu))
  x$dg3 <- x$d12 | (!x$d12 & x$sym3)
  # weighted sums first: summarise() evaluates in order, so `w = sum(w)` must come last
  psu <- x |> group_by(strata, psu) |>
    summarise(n = n(), d12 = sum(w * d12), d1 = sum(w * d1), dg3 = sum(w * dg3), w = sum(w), .groups = "drop") |>
    collapse_small() |> mutate(year = year, .before = 1) |> relocate(w, .after = n)
  age <- x |> filter(!is.na(band)) |> group_by(band) |>
    summarise(n = n(), d12 = sum(w * d12), w = sum(w), .groups = "drop") |>
    mutate(year = year, .before = 1) |> relocate(w, .after = n)
  message(year, ": ", nrow(psu), " sampling units in ", n_distinct(psu$strata), " strata after merging small units; ",
          sum(is.na(x$band)), " people without an age band (kept in the national totals)")
  list(psu = psu, age = age)
}
# No row may describe fewer than MIN_N people. A sampling unit below that is merged with the smallest
# other unit of the same stratum (a collapsed unit, the usual step for variance estimation); the merged
# row keeps both unit codes joined by "+". The national totals do not change; the CI changes negligibly.
MIN_N <- 5
collapse_small <- function(p) {
  p <- as.data.frame(arrange(p, strata, psu))
  repeat {
    small <- which(p$n < MIN_N)
    if (!length(small)) break
    i <- small[1]
    j <- setdiff(which(p$strata == p$strata[i]), i)
    if (!length(j)) stop("stratum ", p$strata[i], " has a single sampling unit with fewer than ", MIN_N, " people")
    j <- j[which.min(p$n[j])]
    p$psu[j] <- paste(p$psu[j], p$psu[i], sep = "+")
    for (v in c("n", "d12", "d1", "dg3", "w")) p[[v]][j] <- p[[v]][j] + p[[v]][i]
    p <- p[-i, ]
  }
  p
}

## Read each survey once and write sections 1 and 2.
comp <- list()
for (yr in names(SURVEYS)) {
  d <- readRDS(file.path(RK_DIR, SURVEYS[[yr]]))
  saveRDS(pull_year(d, SURVEYS[[yr]], WEIGHTS[[yr]]),
          file.path(DATA, if (yr == "2018") "riskesdas2018_pn.rds" else "ski2023_pn.rds"))
  comp[[yr]] <- comparability(d, as.integer(yr), WEIGHTS[[yr]])
  rm(d); invisible(gc())
}
saveRDS(as.data.frame(bind_rows(lapply(comp, `[[`, "psu"))), file.path(DATA, "pneumonia_comparability_psu.rds"))
saveRDS(as.data.frame(bind_rows(lapply(comp, `[[`, "age"))), file.path(DATA, "pneumonia_comparability_age.rds"))

## ---- 3. National JKN membership per year (DJSN) -----------------------------------
# DJSN handed over JKN members per district and care class, 2015-2023, on 21 February 2024 (signed
# handover record "BAST Permintaan Data.pdf" in the same Dataverse folder, item 1d). The national total
# per year is the sum over districts and classes I, II and III. It is checked against the province
# file built from the same handover; the two must agree exactly. DJSN gave no 2024 figure.
DJSN_DIR <- file.path(DATAVERSE, "2. Region Based", "DJSN")
raw <- read_excel(file.path(DJSN_DIR, "Raw Data", "Kepesertaan, Biaya Manfaat, dan Utilisasi.xlsx"), sheet = "Peserta by Kelas")
cls <- grep("^20[0-9]{2}_CI{1,3}$", names(raw), value = TRUE)
djsn <- data.frame(yr = as.integer(substr(cls, 1, 4)), members = vapply(raw[cls], function(v) sum(as.numeric(v), na.rm = TRUE), 0)) |>
  group_by(yr) |> summarise(members = sum(members), .groups = "drop")
prov <- read_excel(file.path(DJSN_DIR, "Dataset Kepesertaan BPJS.xlsx")) |>
  group_by(yr = as.integer(Year)) |> summarise(members_prov = sum(as.numeric(BPJS_Membership)), .groups = "drop")
chk <- inner_join(djsn, prov, by = "yr")
if (nrow(chk) != nrow(djsn) || any(chk$members != chk$members_prov)) stop("DJSN district and province totals disagree")
djsn$source <- "DJSN handover 21 Feb 2024: Kepesertaan, Biaya Manfaat, dan Utilisasi.xlsx, sheet Peserta by Kelas (sum of classes I-III over districts)"
saveRDS(as.data.frame(djsn), file.path(DATA, "djsn_members.rds"))
message("DJSN members: ", paste0(djsn$yr, " ", round(djsn$members / 1e6, 2), " M", collapse = "; "))
message("done")
