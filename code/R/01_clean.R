## ============================================================================
## INF-E-01  STEP 1: CLEANING (analysis/data/ -> pneumonia claims and patients)
##
## Reads only files in analysis/data/ (made once by 00_extract.R) and builds:
##   pnrtl       every FKRTL claim 2015-2024 of every pneumonia patient (hospital claims)
##   mh          one row per contact: FKRTL claims that meet the case definition plus FKTP
##               claims coded J12-J18 / J20-J22, with the member's demographics attached
##   pt          one row per patient (all their contacts summarised)
##   genm        the general JKN membership (one record per person), counted and weighted
##
## Sourced by the report (report_pneumonia_EN.Rmd); can also be run on its own:
##   source("R/01_clean.R")  with analysis/ as the working directory.
##
## Every decision that shapes the numbers is in section 1 and is written out in
## words next to the code. Change it there, knit again, and every table follows.
##
## SQL semantics kept on purpose (the numbers were first made in PostgreSQL):
##   NULL is not FALSE: a test on a missing value is missing (NA), and a row is kept
##   only when the whole condition is TRUE; max/min/sum/bool_or ignore missing values.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(lubridate) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"

## ---- 1. DECISIONS -------------------------------------------------------------

YEARS <- 2015:2024

# Case definition. A person is a pneumonia / lower-respiratory-infection patient when ANY hospital
# (FKRTL) claim of 2015-2024 carries J12-J18 (pneumonia) or J20-J22 (acute bronchitis, bronchiolitis,
# unspecified acute lower respiratory infection):
#   (a) the field starts with the code in FKL15A, FKL16, FKL17A or FKL18 (FKL15A is empty in
#       2015-2016, so the diagnosis is read from all four fields); or
#   (b) the secondary diagnoses SDX contain the code (not glued to a letter before it).
# A primary-care (FKTP) contact counts when FKP15 starts with the code.
PN_RX <- "^(J1[2-8]|J2[0-2])"
PN_RX3 <- "^J1[2-8]|^J2[0-2]"                 # same test on the 3-character code
SDX_PN <- "(^|[^A-Z])(J1[2-8]|J2[0-2])"

# Diagnostic group of a patient (the lowest rank over all their contacts):
#   1 = unspecified pneumonia (J18), 2 = pneumonia by pathogen (J12-J17), 3 = other lower respiratory (J20-J22).
# "True pneumonia" (ranks 1 and 2) is used for severity, length of stay, case fatality and readmission.
RANK_LAB <- c("Pneumonia tak spesifik (J18)", "Pneumonia spesifik/per-patogen (J12-J17)",
              "Infeksi napas bawah lain (J20-J22)", "Lainnya")
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 3, RANK_LAB[r], "Lainnya")
grank_of <- function(code) ifelse(code %in% "J18", 1L,
                                  ifelse(code %in% c("J12", "J13", "J14", "J15", "J16", "J17"), 2L,
                                         ifelse(code %in% c("J20", "J21", "J22"), 3L, 9L)))

# Vaccine-preventable markers (J13 pneumococcal, J14 H. influenzae type b, J12 viral) and the 4-character
# diagnosis names shown in the diagnosis table (read from FKL16).
VPREV_LAB <- c(j13 = "Pneumokokus (J13, PCV-preventable)", j14 = "H. influenzae (J14, Hib-preventable)",
               j12 = "Viral (J12, incl. influenza-related)")
DXNAME_LU <- c(J180 = "Bronkopneumonia, tak spesifik (J18.0)", J181 = "Pneumonia lobar, tak spesifik (J18.1)",
  J188 = "Pneumonia lain, organisme tak spesifik (J18.8)", J189 = "Pneumonia, tak spesifik (J18.9)",
  J159 = "Pneumonia bakterial, tak spesifik (J15.9)", J156 = "Pneumonia akibat bakteri Gram-negatif lain (J15.6)",
  J128 = "Pneumonia viral lain (J12.8)", J129 = "Pneumonia viral, tak spesifik (J12.9)",
  J13 = "Pneumonia akibat Streptococcus pneumoniae (J13)", J14 = "Pneumonia akibat Haemophilus influenzae (J14)",
  J690 = "Pneumonia aspirasi (J69.0)", J210 = "Bronkiolitis akut akibat RSV (J21.0)",
  J219 = "Bronkiolitis akut, tak spesifik (J21.9)", J209 = "Bronkitis akut, tak spesifik (J20.9)",
  J22 = "Infeksi saluran napas bawah akut, tak spesifik (J22)")

# Cost field: FKL48 (verified claim cost), kept when above zero. Unit IDR; weighted by PSTV15.
# Province lookup (Kemendagri code -> name, island).
prov_lu <- tibble::tribble(~prov, ~prov_name, ~island,
  11, "Aceh", "Sumatera", 12, "Sumatera Utara", "Sumatera", 13, "Sumatera Barat", "Sumatera", 14, "Riau", "Sumatera",
  15, "Jambi", "Sumatera", 16, "Sumatera Selatan", "Sumatera", 17, "Bengkulu", "Sumatera", 18, "Lampung", "Sumatera",
  19, "Kep. Bangka Belitung", "Sumatera", 21, "Kepulauan Riau", "Sumatera", 31, "DKI Jakarta", "Jawa",
  32, "Jawa Barat", "Jawa", 33, "Jawa Tengah", "Jawa", 34, "DI Yogyakarta", "Jawa", 35, "Jawa Timur", "Jawa", 36, "Banten", "Jawa",
  51, "Bali", "Bali-Nusra", 52, "Nusa Tenggara Barat", "Bali-Nusra", 53, "Nusa Tenggara Timur", "Bali-Nusra",
  61, "Kalimantan Barat", "Kalimantan", 62, "Kalimantan Tengah", "Kalimantan", 63, "Kalimantan Selatan", "Kalimantan",
  64, "Kalimantan Timur", "Kalimantan", 65, "Kalimantan Utara", "Kalimantan", 71, "Sulawesi Utara", "Sulawesi",
  72, "Sulawesi Tengah", "Sulawesi", 73, "Sulawesi Selatan", "Sulawesi", 74, "Sulawesi Tenggara", "Sulawesi",
  75, "Gorontalo", "Sulawesi", 76, "Sulawesi Barat", "Sulawesi", 81, "Maluku", "Maluku-Papua", 82, "Maluku Utara", "Maluku-Papua",
  91, "Papua Barat", "Maluku-Papua", 94, "Papua", "Maluku-Papua", 95, "Papua Barat Daya", "Maluku-Papua",
  96, "Papua Selatan", "Maluku-Papua", 97, "Papua Tengah", "Maluku-Papua", 98, "Papua Pegunungan", "Maluku-Papua")

## ---- 2. helpers with SQL semantics ---------------------------------------------
btrim <- function(x) sub(" +$", "", sub("^ +", "", x))                 # SQL trim(): spaces only
rx <- function(x, p) ifelse(is.na(x), NA, grepl(p, x))                 # NA stays NA, like SQL ~
or3 <- function(...) Reduce(function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(is.na(a) | is.na(b), NA, FALSE)), list(...))
left_n <- function(x, n) substr(x, 1, n)
code3 <- function(x) toupper(left_n(btrim(x), 3))                      # upper(left(trim(x), 3))
mxn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else max(x, na.rm = TRUE)   # SQL max()
mnn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else min(x, na.rm = TRUE)   # SQL min()

# Does a diagnosis field start with a case code? (upper-cased, untrimmed text, as in the first engine)
dx_hit <- function(x) rx(toupper(x), PN_RX)
pn_dx_bool <- function(d) or3(dx_hit(d$FKL15A), dx_hit(d$FKL16), dx_hit(d$FKL17A), dx_hit(d$FKL18), rx(toupper(d$SDX), SDX_PN))
nc <- function(x) ifelse(grepl(PN_RX3, code3(x)), code3(x), NA_character_)   # 3-character case code, else missing
sdx_code <- function(sdx) { u <- toupper(sdx); m <- regexpr("J1[2-8]|J2[0-2]", u); ifelse(m > 0, substr(u, m, m + 2), NA_character_) }
# Diagnosis code of a claim: first of FKL15A, FKL17A, FKL16, FKL18, then the first case code inside SDX.
pn_dx_code <- function(d) dplyr::coalesce(nc(d$FKL15A), nc(d$FKL17A), nc(d$FKL16), nc(d$FKL18), sdx_code(d$SDX))

## ---- 3. HOSPITAL CLAIMS: who is a patient, and which claims count ------------------
fkrtl_raw <- readRDS(file.path(DATA, "fkrtl_pn_claims.rds"))
fkrtl_raw <- fkrtl_raw[fkrtl_raw$year %in% YEARS, ]
fkrtl_raw$pn_hit <- pn_dx_bool(fkrtl_raw) %in% TRUE
pnpid <- unique(fkrtl_raw$PSTV01[fkrtl_raw$pn_hit])        # people with a case code on an FKRTL claim
pnrtl <- fkrtl_raw[fkrtl_raw$PSTV01 %in% pnpid, ]          # all their FKRTL claims
rm(fkrtl_raw)

sel <- pnrtl[pnrtl$pn_hit, ]                                # claims that meet the case definition
f4 <- toupper(left_n(btrim(sel$FKL16), 4))
f3 <- toupper(left_n(btrim(sel$FKL15A), 3))
vprev <- ifelse(f4 %in% c("J13", "J131") | f3 %in% "J13", VPREV_LAB[["j13"]],
         ifelse(f4 %in% c("J14", "J140") | f3 %in% "J14", VPREV_LAB[["j14"]],
         ifelse(f3 %in% "J12", VPREV_LAB[["j12"]], NA_character_)))
dxname <- unname(DXNAME_LU[f4]); dxname[is.na(f4)] <- NA_character_
fkrtl_mh <- transmute(sel, pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03),
    seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10),
    dyear = as.integer(PSTV18), yr = as.integer(year), src = "FKRTL",
    lvl = ifelse(FKL10 %in% 2, "fkrtl_inp", "fkrtl_out"), d = as.Date(FKL03), dis = as.Date(FKL04),
    cost = ifelse(FKL48 > 0, FKL48, NA_real_), fkl14 = as.integer(FKL14), own = as.integer(FKL07),
    htype = as.integer(FKL09), poli = as.integer(FKL11), cbg = toupper(btrim(FKL19A)),
    code = pn_dx_code(sel), vprev = vprev, dxname = dxname)

## ---- 4. PRIMARY-CARE CLAIMS ----------------------------------------------------
fktp_all <- readRDS(file.path(DATA, "fktp_pn_claims.rds"))
fktp_raw <- fktp_all
fktp_raw$yr <- as.integer(format(fktp_raw$date_kap, "%Y"))
fktp_raw <- fktp_raw[fktp_raw$yr %in% YEARS & grepl(PN_RX3, code3(fktp_raw$FKP15)) %in% TRUE, ]
fktp_mh <- transmute(fktp_raw, pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03),
    seg = as.integer(PSTV08), kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10),
    dyear = NA_integer_, yr = yr, src = "FKTP", lvl = "fktp", d = as.Date(date_kap), dis = as.Date(date_kap),
    cost = NA_real_, fkl14 = NA_integer_, own = NA_integer_, htype = NA_integer_, poli = NA_integer_,
    cbg = NA_character_, code = code3(FKP15), vprev = NA_character_, dxname = NA_character_)
FKTP_TABLES <- sort(unique(fktp_all$source_table))

mh <- bind_rows(fkrtl_mh, fktp_mh)
mh$grank <- grank_of(mh$code)
mhpid <- unique(mh$pid)

## ---- 5. PATIENTS: one row per person ---------------------------------------------
pt <- mh |> group_by(pid) |>
  summarise(w = mxn(w), sex = mxn(sex), birth = mnn(birth), seg = mxn(seg), kelas = mxn(kelas), prov = mxn(prov),
    kab = mxn(kab), dyear = mxn(dyear), first_yr = min(yr), last_yr = max(yr),
    n_fktp = sum(lvl == "fktp"), n_rjtl = sum(lvl == "fkrtl_out"), n_ritl = sum(lvl == "fkrtl_inp"),
    n_pneu_inp = sum(lvl == "fkrtl_inp" & !is.na(code)),
    any_igd = if (all(is.na(poli))) NA else any(poli %in% c(7, 14), na.rm = TRUE),
    any_death_claim = if (all(is.na(fkl14))) NA else any(fkl14 %in% 3, na.rm = TRUE),
    total_cost = if (all(is.na(cost))) NA_real_ else sum(cost, na.rm = TRUE),
    inp_cost = if (all(is.na(cost[lvl == "fkrtl_inp"]))) NA_real_ else sum(cost[lvl == "fkrtl_inp"], na.rm = TRUE),
    primary_rank = min(grank), .groups = "drop")
pt <- pt |> mutate(across(c(any_igd, any_death_claim), ~ coalesce(.x, FALSE)),
  n_pneu_inp = coalesce(n_pneu_inp, 0L))
pt <- pt |> mutate(grp = factor(glab(primary_rank), levels = RANK_LAB),
  age = first_yr - year(birth), age = ifelse(age < 0 | age > 110, NA, age),
  age_kat = cut(age, c(-Inf, 0, 4, 17, 59, Inf), labels = c("<1 (bayi)", "1-4 (balita)", "5-17 (anak/remaja)", "18-59 (dewasa)", ">=60 (lansia)")),
  sex_lab = recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
  seg_lab = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
  pbi = case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
  kelas_lab = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
  visits_total = coalesce(n_fktp, 0L) + coalesce(n_rjtl, 0L) + coalesce(n_ritl, 0L),
  any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = (n_rjtl + n_ritl) > 0)
pt <- as.data.frame(pt)

## ---- 6. COMPARISON: the general JKN membership ------------------------------------
# One record per person (latest membership year), counted and weighted by segment x province x sex x class x age.
genm <- readRDS(file.path(DATA, "member_latest.rds"))
members <- readRDS(file.path(DATA, "member_pn.rds"))
members <- members[members$PSTV01 %in% mhpid, ]
ref_counts <- readRDS(file.path(DATA, "ref_counts.rds"))
message(sprintf("01_clean: %d patients, %d contacts", nrow(pt), nrow(mh)))
