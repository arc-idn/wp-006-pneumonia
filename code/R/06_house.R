# Step 6. House look of the exhibits: the chart colours of the paper (the infectious-disease palette by name), the chart theme with black x and
# y axes and no title (title, unit and source of each exhibit are written in its caption), English display labels, number formats, and the helper
# that writes the numbers behind every exhibit to outputs/tables/ (addXL). Reads R/arc_style.R (through R/04_setup.R) and the objects of
# R/05_load.R; writes nothing by itself.

th   <- function(b = 12) theme_arc(b)          # the chart theme is the ARC house theme (black axes, no grid)
gfmt <- function(g) gt_arc(g)                  # ARC house table style
yrx  <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))   # '15 ... '24
fmt  <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")

# Chart colours: the infectious-disease (teal) palette of the house style, taken by name from R/arc_style.R. Ordered groups (age bands, care
# level) take steps of the one-way ramp; unordered groups take the series colours in order of prominence (lead, accent, tint, dark); grey is 'other'.
.seq <- arc_palette("INF-E-01", "seq"); .div <- arc_palette("INF-E-01", "div"); .sev <- arc_palette("INF-E-01", "sev")
.lead <- arc_palette("INF-E-01", "lead"); .tint <- arc_palette("INF-E-01", "tint"); .acc <- arc_palette("INF-E-01", "accent")
.cat <- c(.lead, .acc, .tint, .seq[7], ARC_FIX[["grey"]], .seq[2])
NAVY <- .lead; BLUE <- .seq[5]; TEAL <- .tint; AMBER <- .acc; RED <- .div[2]; PURPLE <- .lead
GREEN <- .div[6]; GREY <- ARC_FIX[["grey"]]; ORANGE <- .div[3]
COLS6 <- c(.cat[1], .cat[2], .cat[3], .cat[4], .div[2], .seq[5])   # up to six unordered groups
GRP_COLS <- c("Pneumonia tak spesifik (J18)" = .cat[1], "Pneumonia spesifik/per-patogen (J12-J17)" = .cat[2],
              "Infeksi napas bawah lain (J20-J22)" = .cat[3], "Lainnya" = GREY)
LVL_COLS <- c("FKTP (Primer)" = .seq[3], "FKRTL Rawat Jalan" = .seq[5], "FKRTL Rawat Inap" = .seq[7])
AGE_COLS <- c("<1 (bayi)" = .seq[3], "1-4 (balita)" = .seq[4], "5-17 (anak/remaja)" = .seq[5], "18-59 (dewasa)" = .seq[6], ">=60 (lansia)" = .seq[7])
ISLAND_COLS <- c("Jawa" = .cat[1], "Sumatera" = .cat[2], "Bali-Nusra" = .cat[3], "Kalimantan" = .cat[4], "Sulawesi" = .div[2],
                 "Maluku-Papua" = .seq[5], "Tidak diketahui" = GREY)

# English legend and axis labels (display only; the factor values of the data stay as they are, so that joins and colour keys match)
GRP_LAB <- c("Pneumonia tak spesifik (J18)" = "Unspecified pneumonia (J18)",
             "Pneumonia spesifik/per-patogen (J12-J17)" = "Specific/per-pathogen pneumonia (J12-J17)",
             "Infeksi napas bawah lain (J20-J22)" = "Other lower respiratory infection (J20-J22)", "Lainnya" = "Other")
LVL_LAB <- c("FKTP (Primer)" = "FKTP (primary care)", "FKRTL Rawat Jalan" = "FKRTL outpatient", "FKRTL Rawat Inap" = "FKRTL inpatient")
AGE_LAB <- c("<1 (bayi)" = "<1 (infant)", "1-4 (balita)" = "1-4 (under-five)", "5-17 (anak/remaja)" = "5-17 (child/adolescent)",
             "18-59 (dewasa)" = "18-59 (adult)", ">=60 (lansia)" = ">=60 (elderly)")
ISLAND_LAB <- c("Jawa" = "Java", "Sumatera" = "Sumatra", "Bali-Nusra" = "Bali-Nusra", "Kalimantan" = "Kalimantan", "Sulawesi" = "Sulawesi",
                "Maluku-Papua" = "Maluku-Papua", "Tidak diketahui" = "Unknown")
PBI_LAB <- c("PBI (disubsidi)" = "PBI (subsidised)", "PBI (Disubsidi)" = "PBI (subsidised)", "Non-PBI" = "Non-PBI")
SET_LAB <- c("Rawat Inap (RITL)" = "Inpatient (RITL)", "Rawat Jalan (RJTL)" = "Outpatient (RJTL)")
OWN_LAB <- c("Publik" = "Public", "Swasta" = "Private", "Lainnya" = "Other")
SEGMEN_LAB <- c("Bukan Pekerja" = "Non-worker", "PBI APBN" = "PBI national budget", "PBI APBD" = "PBI local budget",
                "PBPU (Mandiri)" = "PBPU (Self-paying)", "PPU" = "PPU (Wage earner)", "Missing" = "Missing")
SEV_LAB <- c("2. Ringan" = "2. Mild", "3. Sedang" = "3. Moderate", "4. Berat" = "4. Severe", "Tidak tercatat" = "Not recorded")   # FKL23 codes 2, 3, 4
GRPC_LAB <- c("FKTP + FKRTL" = "FKTP + FKRTL", "FKTP saja" = "FKTP only", "FKRTL saja" = "FKRTL only", "Lainnya" = "Other")
PERUJUK_LAB <- c("Puskesmas" = "Community health centre", "Rumah Sakit" = "Hospital", "Klinik Pratama" = "Primary clinic",
                 "Dokter Umum" = "General practitioner", "Klinik Utama" = "Specialist clinic", "Apotik" = "Pharmacy",
                 "Dokter Gigi" = "Dentist", "Laboratorium" = "Laboratory", "Pemerintah" = "Government", "Lainnya" = "Other")
KOMORBID_LAB <- c("Diabetes (E10-14)" = "Diabetes (E10-14)", "Hipertensi (I10-15)" = "Hypertension (I10-15)",
                  "Penyakit Jantung Iskemik (I20-25)" = "Ischaemic heart disease (I20-25)", "Gagal Jantung (I50)" = "Heart failure (I50)",
                  "PPOK (J40-44)" = "COPD (J40-44)", "Asma (J45-46)" = "Asthma (J45-46)", "Tuberkulosis (A15-19)" = "Tuberculosis (A15-19)",
                  "Penyakit Ginjal Kronik (N17-19)" = "Chronic kidney disease (N17-19)",
                  "Malnutrisi/gizi buruk (E40-46)" = "Malnutrition (E40-46)", "Stroke (I60-69)" = "Stroke (I60-69)")
CHAR_LAB <- c("Jenis Kelamin" = "Sex", "Kelompok Usia" = "Age group", "Segmentasi (Membership)" = "Membership segment",
              "Kelas Rawat" = "Care class", "Pulau" = "Island", "Kelompok Diagnostik" = "Diagnostic group")
LEVEL_LAB <- c(c("Laki-laki" = "Male", "Perempuan" = "Female", "Kelas III" = "Class III", "Kelas II" = "Class II", "Kelas I" = "Class I"),
               AGE_LAB, SEGMEN_LAB, ISLAND_LAB, GRP_LAB)
relab <- function(x, map) { y <- map[as.character(x)]; ifelse(is.na(y), as.character(x), unname(y)) }

# A chart has no title, subtitle or source line of its own: the caption in the text carries all three
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

# Companion tables: every exhibit writes the numbers it shows to outputs/tables/<sheet>.csv and keeps them for the workbook (R/11_workbook.R)
XL <- list()
addXL <- function(name, df) {
  if (is.null(df) || !length(df)) return(invisible(df))
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  XL[[name]] <<- d
  utils::write.csv(d, file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df)
}
