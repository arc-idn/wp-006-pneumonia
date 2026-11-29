## ===========================================================================
## arc_engine_helpers.R, shared engine contract for ARC BPJS thematic engines
## (demand-side claims) AND supply-side reports. Source by ABSOLUTE path:
##   source("R/arc_engine_helpers.R")
##
## NOTE on bit64: PostgreSQL bigint columns come back as integer64. Load
##   library(bit64) in the engine BEFORE summing FKL48/PSTV15 or you risk silent
##   integer64 overflow / class-coercion surprises. round() on integer64 can also
##   error, so all numeric outputs here are coerced with as.numeric() first.
##
## ICD-theme convention (every engine swaps ONE regex):
##   icd_regex is a POSIX regex WITHOUT the leading caret, matched against the
##   first 3 chars of the dx code, case-insensitive. Examples:
##     DM      = 'E1[0-4]'      TB      = 'A1[5-9]'
##     mental  = 'F[0-9]'       CVD     = 'I[0-9]'      maternal = 'O[0-9]'
## ===========================================================================

## ---------------------------------------------------------------------------
## themecase_fkrtl(icd_regex)
##   -> SQL boolean WHERE fragment: TRUE when the theme ICD appears in ANY of the
##      FKRTL diagnosis fields, COALESCE-style across FKL15A / FKL16 / FKL17A /
##      FKL18 / SDX. Case-insensitive, anchored to the start of each (3-char) code.
##   Why all five: FKL15A "diagnosis masuk" is NULL for many 2015-2016 rows; the
##   secondary/primer fields (FKL16/FKL17A/FKL18) recover those, and SDX catches
##   theme dx coded as a secondary. Use this in the FKRTL WHERE of the temp build.
## ---------------------------------------------------------------------------
themecase_fkrtl <- function(icd_regex) {
  rx <- paste0("^", icd_regex)
  sprintf(
    "(upper(left(trim(\"FKL15A\"),3)) ~ '%1$s'
   OR upper(left(trim(\"FKL16\"),3))  ~ '%1$s'
   OR upper(left(trim(\"FKL17A\"),3)) ~ '%1$s'
   OR upper(left(trim(\"FKL18\"),3))  ~ '%1$s'
   OR upper(\"SDX\") ~ '(^|[^A-Z])%2$s')",
    rx, icd_regex)
}

## ---------------------------------------------------------------------------
## z09_exclude_safe(icd_regex)
##   -> NULL-safe Z09 follow-up exclusion fragment. TRUE when the row is a pure
##      Z09 administrative follow-up (FKL15A starts 'Z09') AND the theme ICD does
##      NOT also appear in FKL16 or SDX. AND this (combined with AND NOT ...) to a
##      themecase to drop visits that are only Z09 follow-up with no real theme dx.
##   COALESCE(left(FKL15A,3),'') keeps it NULL-safe (NULL never equals 'Z09').
## ---------------------------------------------------------------------------
z09_exclude_safe <- function(icd_regex) {
  sprintf(
    "(COALESCE(upper(left(trim(\"FKL15A\"),3)),'') = 'Z09'
      AND NOT (upper(left(trim(\"FKL16\"),3)) ~ '^%1$s' OR upper(\"SDX\") ~ '(^|[^A-Z])%1$s'))",
    icd_regex)
}

## ---------------------------------------------------------------------------
## themecase_fktp(icd_regex)
##   -> FKTP fragment on FKP14A / FKP15 (NEVER FKP15A, that is the dx *name*, not
##      the code; well-known gotcha). TRUE when theme ICD appears in either FKTP
##      diagnosis-code field. Case-insensitive, anchored.
## ---------------------------------------------------------------------------
themecase_fktp <- function(icd_regex) {
  rx <- paste0("^", icd_regex)
  sprintf(
    "(upper(left(trim(\"FKP14A\"),3)) ~ '%1$s' OR upper(left(trim(\"FKP15\"),3)) ~ '%1$s')",
    rx)
}

## ---------------------------------------------------------------------------
## build_cost_year(con, fkrtl_table, case_where)
##   -> data.frame with one row per year (yr) of FKRTL cost, built on reguler.*
##      only (the unbiased projection basis), NO cumulative columns:
##        yr                 - claim year
##        n_claims_raw       - raw in-sample claim count
##        cost_bil_insample  - sum(FKL48)/1e9          (raw in-sample spend, IDR bil)
##        cost_bil_proj      - sum(FKL48*PSTV15)/1e9   (national projection, IDR bil)
##        mean_cost          - avg(FKL48) per claim (raw, IDR)
##   Args:
##     con         DBI connection
##     fkrtl_table fully-qualified FKRTL table, e.g. "reguler.fkrtl"
##                 (MUST be a reguler.* table, projection weights are valid only there)
##     case_where  SQL boolean (e.g. themecase_fkrtl(icd_regex)) selecting theme claims
##   Attributes attached to the returned df (latest-year scalars, no cumulative):
##     attr(,"cost_latest_bil_proj"), attr(,"cost_latest_bil_insample"),
##     attr(,"latest_year"), attr(,"mean_cost_latest")
##   Robust: FKL48>0 filter, na.rm in aggregates, as.numeric() coercion (bit64-safe).
## ---------------------------------------------------------------------------
build_cost_year <- function(con, fkrtl_table, case_where) {
  if (!grepl("^reguler\\.", fkrtl_table))
    warning("build_cost_year: fkrtl_table is not a reguler.* table; PSTV15 projection may be biased: ", fkrtl_table)
  sql <- sprintf(
    "SELECT year::int AS yr,
            count(*) AS n_claims_raw,
            sum(\"FKL48\")::numeric / 1e9                  AS cost_bil_insample,
            sum(\"FKL48\" * \"PSTV15\")::numeric / 1e9     AS cost_bil_proj,
            avg(\"FKL48\")::numeric                        AS mean_cost
       FROM %s
      WHERE %s AND \"FKL48\" > 0
      GROUP BY 1 ORDER BY 1",
    fkrtl_table, case_where)
  d <- DBI::dbGetQuery(con, sql)
  ## bit64-safe numeric coercion
  for (cl in c("yr","n_claims_raw","cost_bil_insample","cost_bil_proj","mean_cost"))
    if (cl %in% names(d)) d[[cl]] <- as.numeric(d[[cl]])
  d$cost_bil_insample <- round(d$cost_bil_insample, 1L)
  d$cost_bil_proj     <- round(d$cost_bil_proj, 1L)
  d$mean_cost         <- round(d$mean_cost, 0L)
  ## latest-year scalar helpers (NO cumulative)
  if (nrow(d) > 0) {
    ly <- max(d$yr, na.rm = TRUE)
    row <- d[d$yr == ly, , drop = FALSE]
    attr(d, "latest_year")               <- ly
    attr(d, "cost_latest_bil_proj")      <- as.numeric(row$cost_bil_proj[1])
    attr(d, "cost_latest_bil_insample")  <- as.numeric(row$cost_bil_insample[1])
    attr(d, "mean_cost_latest")          <- as.numeric(row$mean_cost[1])
  }
  d
}

## ---------------------------------------------------------------------------
## cost_headline_str(cost_year_df)
##   -> single labelled headline string for the LATEST year only (never
##      "kumulatif"). Reads the attributes set by build_cost_year(); falls back to
##      computing from the df if attrs are missing.
##   e.g. "Belanja JKN tema (2024): Rp 12,3 triliun (proyeksi nasional); Rp 0,4
##         triliun in-sample; rata-rata Rp 3.450.000/klaim"
## ---------------------------------------------------------------------------
cost_headline_str <- function(cost_year_df) {
  ly   <- attr(cost_year_df, "latest_year")
  proj <- attr(cost_year_df, "cost_latest_bil_proj")
  insm <- attr(cost_year_df, "cost_latest_bil_insample")
  mc   <- attr(cost_year_df, "mean_cost_latest")
  if (is.null(ly) && nrow(cost_year_df) > 0) {
    ly   <- max(cost_year_df$yr, na.rm = TRUE)
    row  <- cost_year_df[cost_year_df$yr == ly, , drop = FALSE]
    proj <- as.numeric(row$cost_bil_proj[1]); insm <- as.numeric(row$cost_bil_insample[1])
    mc   <- as.numeric(row$mean_cost[1])
  }
  if (is.null(ly)) return("Belanja JKN tema: data biaya tidak tersedia.")
  ## Indonesian number format: "." thousands sep, "," decimal, build without
  ## passing both marks to formatC at once (that warns / mis-renders).
  id_num <- function(x, digits = 0) {
    x <- as.numeric(x)
    s <- formatC(round(x, digits), format = "f", digits = digits, big.mark = ",")
    if (digits > 0) {                                  # swap , <-> . to ID convention
      s <- chartr(",.", ".,", s)
    } else {
      s <- gsub(",", ".", s, fixed = TRUE)
    }
    s
  }
  trio <- function(bil) id_num(bil / 1000, 1)          # bil -> triliun, 1 dp
  idr  <- function(x)   id_num(x, 0)
  sprintf("Belanja JKN tema (%d): Rp %s triliun (proyeksi nasional); Rp %s triliun in-sample; rata-rata Rp %s/klaim",
          as.integer(ly), trio(proj), trio(insm), idr(mc))
}

## ---------------------------------------------------------------------------
## addXL(df, sheet, path)
##   -> append/write a data.frame as one sheet of an xlsx workbook AND return
##      invisible(df) so it NEVER console-dumps when used inline in a pipeline.
##      Pattern: A$cost_year <- addXL(build_cost_year(...), "cost_year", XLSX)
##   Uses openxlsx; creates the workbook on first call, loads+overwrites the sheet
##   on subsequent calls. Sheet name truncated to the 31-char Excel limit.
##   Robust: na.rm not applicable (writes as-is); coerces integer64 cols to numeric.
## ---------------------------------------------------------------------------
addXL <- function(df, sheet, path) {
  if (!requireNamespace("openxlsx", quietly = TRUE))
    install.packages("openxlsx", quiet = TRUE, repos = "https://cloud.r-project.org")
  x <- as.data.frame(df)
  x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c)
  sheet <- substr(gsub("[\\[\\]:*?/\\\\]", "_", sheet), 1, 31)
  wb <- if (file.exists(path)) openxlsx::loadWorkbook(path) else openxlsx::createWorkbook()
  if (sheet %in% openxlsx::sheets(wb)) openxlsx::removeWorksheet(wb, sheet)
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, x)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(df)
}
