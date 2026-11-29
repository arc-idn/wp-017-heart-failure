# Step 21. Loads the objects of the paper: list A (cleaning and tables of Pillars A to I and the heart-failure section), lists O, P and FU (outcomes,
# pathways and follow-up of Pillars J to M), the companion-table writer wcsv(), the number formats and the chart colours. The code is that of the earlier
# editions, moved here from the report file without change. Reads data/ (through R/01_clean.R, 02_tables.R, 03_outcomes.R, 11_pathway.R, 12_followup.R);
# writes outputs/tables/*.csv (through wcsv).
# Cleaning and tables run here, from the files in data/ (see the appendix for the code).
# R/03_outcomes.R adds the outcomes, patient flow and equity after a first admission (Pillars J to M), list O.
# R/11_pathway.R classifies the primary care of the year before each first admission into the six pathways of ARC's
# ACSC analysis (list P); R/12_followup.R reads outpatient follow-up within 30 days of a live discharge, the total and
# by place, and readmission within 30 days and one year (list FU).
AO <- local({
  source("R/01_clean.R", local = TRUE)
  source("R/02_tables.R", local = TRUE)
  source("R/03_outcomes.R", local = TRUE)
  source("R/11_pathway.R", local = TRUE)
  source("R/12_followup.R", local = TRUE)
  list(A = A, O = O, P = P, FU = FU)
})
A <- AO$A
O <- AO$O
P <- AO$P
FU <- AO$FU
rm(AO)
# The objects in A are plain R tables. fix64() is a safety net: if a count ever arrives as a 64-bit
# integer (bit64), it is turned into an ordinary number, because printing an integer64 without
# the bit64 package gives nonsense values without any error.
fix64 <- function(x) {
  if (is.data.frame(x)) {
    x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c)
    x
  } else if (is.list(x)) lapply(x, fix64) else if (inherits(x, "integer64")) as.numeric(x) else x
}
A <- fix64(A)
PT <- A$pt # one row per HF patient (hf_patients from 01_clean.R)
OUT_DIR <- "outputs"
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR)
# Every figure and table writes the numbers it shows to outputs/tables/<name>.csv via wcsv(),
# and the last chunk bundles them all into outputs/HF_JKN_tables.xlsx.
TBL <- file.path(OUT_DIR, "tables")
if (!dir.exists(TBL)) dir.create(TBL)
wcsv <- function(df, name) {
  write.csv(df, file.path(TBL, paste0(name, ".csv")), row.names = FALSE)
  df
}
# ICD-10 3-character code -> disease name, for tables that list diagnoses.
ICDLAB <- tryCatch(read.csv("data/icd3_label.csv", stringsAsFactors = FALSE), error = function(e) data.frame(icd3 = character(), disease = character()))
icdname <- function(code) {
  d <- ICDLAB$disease[match(code, ICDLAB$icd3)]
  ifelse(is.na(d) | d == "", "(lihat ICD-10)", d)
}
# ---- Colours (ARC house palette) and the fixed colour of each category ----
NAVY <- "#1E3A5F"
BLUE <- "#7FA8C9"
TEAL <- "#3d7f86"
AMBER <- "#C9A04F"
RED <- "#8f3b17"
PURPLE <- "#6b5b95"
GREEN <- "#5b8a5a"
ORANGE <- "#c06a3d"
GREY <- "#6b7280"
ARCBR <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE, GREEN, ORANGE, GREY)
INK <- NAVY
NAVY2 <- NAVY
STEEL <- BLUE
MIST <- "#93b4d6"
LGRAY <- "#eef2f6"
PANEL <- "#f7f9fb"
GRID <- "#dbe3ea"
INKLAB <- NAVY
# Age bands in display order (the same bands as age_band() in 01_clean.R).
ABLAB <- c("<40", "40-54", "55-64", "65-74", "75+")
TYPE_COLS <- c("GJ sistolik (I50.0)" = NAVY, "GJ tak dirinci (I50.9)" = BLUE, "GJ hipertensif (I11/I13)" = AMBER, "GJ diastolik (I50.1)" = TEAL)
SEV_COLS <- c("2 Ringan" = TEAL, "3 Sedang" = AMBER, "4 Berat" = RED, "9 Lainnya" = GREY)
DEC_COLS <- c("1 Ringan" = TEAL, "2 Sedang" = AMBER, "3 Berat" = RED, "9 Paket lain" = GREY)
LVL_COLS <- c("Rawat Jalan" = BLUE, "Rawat Inap" = NAVY, "RJ" = BLUE, "RI" = NAVY)
ABAND_COLS <- c("<40" = TEAL, "40-54" = GREEN, "55-64" = AMBER, "65-74" = ORANGE, "75+" = RED)
ISL_COLS <- c("Jawa" = NAVY, "Sumatera" = BLUE, "Sulawesi" = TEAL, "Kalimantan" = AMBER, "Bali-Nusra" = GREEN, "Maluku-Papua" = PURPLE, "Tidak diketahui" = GREY)
SEQ <- c("#e3e8ee", "#1e3a5f")
SEQ_R <- c("#f3e3d9", "#8f3b17")
# ---- Number formatting used in labels and inline text ----
# fmt(): whole number with thousands separator; pc1()/pc2(): percentage with 1 or 2 decimals.
fmt <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")
pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")
pc2 <- function(x) paste0(formatC(x, format = "f", digits = 2), "%")
# yrx(): year axis labelled '15, '16, ... over the years the figure shows
yrx <- function() scale_x_continuous(breaks = function(l) seq(ceiling(l[1]), floor(l[2])), labels = function(x) paste0("'", substr(x, 3, 4)))
# th(): the theme of every figure, and gfmt(): the style of every gt table, both from R/arc_style.R
# (Arial, black x and y axes, no grid; dark header row, light zebra).
th <- function(b = 10) theme_arc(b)
gfmt <- function(g) gt_arc(g)
# CAP: the source line printed under every figure and table.
CAP <- "Source: BPJS Kesehatan Sample Data 2015-2024 | regular sample (~1% of households) | heart failure I50 (+I11.0/I13 hypertensive) in FKL15A or SDX | weighted by PSTV15 (national JKN member projection)"
# English name for a disease code that the label file does not hold (the earlier editions printed an Indonesian phrase)
icdname <- function(code) {
  d <- ICDLAB$disease[match(code, ICDLAB$icd3)]
  ifelse(is.na(d) | d == "", "(see ICD-10)", d)
}
