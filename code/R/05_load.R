# Step 5. Cleaning, tables and display labels. Runs R/01_clean.R and R/02_tables.R (list A, every table of the paper) and R/02b_riskesdas.R
# (list RK, community prevalence and immunisation), then adds English display labels. Reads data/*.rds; writes nothing.

A <- local({
  source("R/01_clean.R", local = TRUE)
  source("R/02_tables.R", local = TRUE)
  A
})
RK <- local({ source("R/02b_riskesdas.R", local = TRUE); RK })
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
A <- fix64(A); pt <- A$pt

# English display labels for hospital classes, INA-CBG groups, diagnoses and vaccine markers (labels only; keys from data/display_translation_en.json
# and the two extra tables below). Province and membership labels are left alone: the map and the colour keys match on them.
TR <- unlist(jsonlite::read_json("data/display_translation_en.json"))
TR <- TR[!names(TR) %in% c("Tidak diketahui", "Kelas I", "Kelas II", "Kelas III", "Kepulauan Riau")]
TR <- c(TR, c("RS Khusus/Lain" = "Special or other hospital", "Klinik" = "Clinic"),
  c("Pneumonia, tak spesifik (J18.9)" = "Pneumonia, unspecified (J18.9)",
    "Bronkopneumonia, tak spesifik (J18.0)" = "Bronchopneumonia, unspecified (J18.0)",
    "Bronkitis akut, tak spesifik (J20.9)" = "Acute bronchitis, unspecified (J20.9)",
    "Bronkiolitis akut, tak spesifik (J21.9)" = "Acute bronchiolitis, unspecified (J21.9)",
    "Infeksi saluran napas bawah akut, tak spesifik (J22)" = "Acute lower respiratory infection, unspecified (J22)",
    "Pneumonia viral, tak spesifik (J12.9)" = "Viral pneumonia, unspecified (J12.9)",
    "Pneumonia lain, organisme tak spesifik (J18.8)" = "Other pneumonia, organism unspecified (J18.8)",
    "Pneumonia bakterial, tak spesifik (J15.9)" = "Bacterial pneumonia, unspecified (J15.9)",
    "Pneumonia viral lain (J12.8)" = "Other viral pneumonia (J12.8)",
    "Bronkiolitis akut akibat RSV (J21.0)" = "Acute bronchiolitis due to respiratory syncytial virus (J21.0)",
    "Pneumonia lobar, tak spesifik (J18.1)" = "Lobar pneumonia, unspecified (J18.1)",
    "Pneumonia akibat Haemophilus influenzae (J14)" = "Pneumonia due to Haemophilus influenzae (J14)",
    "Pneumonia akibat Streptococcus pneumoniae (J13)" = "Pneumonia due to Streptococcus pneumoniae (J13)",
    "Pneumonia aspirasi (J69.0)" = "Aspiration pneumonia (J69.0)",
    "Pneumonia akibat bakteri Gram-negatif lain (J15.6)" = "Pneumonia due to other Gram-negative bacteria (J15.6)"),
  c("Pneumokokus (J13, PCV-preventable)" = "Pneumococcal (J13, preventable with PCV)",
    "H. influenzae (J14, Hib-preventable)" = "H. influenzae (J14, preventable with Hib vaccine)",
    "Viral (J12, incl. influenza-related)" = "Viral (J12, including influenza-related)"))
tr_lab <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, tr_lab); x }
  else if (is.factor(x)) { lv <- levels(x); h <- lv %in% names(TR); lv[h] <- unname(TR[lv[h]]); levels(x) <- lv; x }
  else if (is.character(x)) { h <- !is.na(x) & x %in% names(TR); x[h] <- unname(TR[x[h]]); x }
  else x
}
for (k in c("los_class", "cbg_top", "dx_detail", "vprev")) A[[k]] <- tr_lab(A[[k]])

# National JKN members per year, DJSN (2015-2023), written by R/00b_extract_riskesdas.R section 3. DJSN gave no 2024 total and no dated
# source exists, so the 2024 rate per member stays blank.
denom <- readRDS("data/djsn_members.rds") |> dplyr::transmute(yr, jkn = members)
