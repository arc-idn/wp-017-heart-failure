## ============================================================================
## NCD-E-06  STEP 1: CLEANING (analysis/data/ -> heart-failure claims and patients)
##
## Reads only files in analysis/data/ (made once by 00_extract.R) and builds:
##   hf_claims    one row per FKRTL claim that meets the heart-failure case
##                definition, with the claimant's demographics attached
##   hf_patients  one row per heart-failure patient (all their HF claims summarised)
##
## Sourced by the report (HF_JKN_Analysis.Rmd); can also be run on
## its own:  source("R/01_clean.R")  with analysis/ as the working directory.
##
## Every decision that shapes the numbers is in section 1 and is written out in
## words next to the code. Change it there, knit again, and every table follows.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"

## ---- 1. DECISIONS -------------------------------------------------------------

YEARS <- 2015:2024

# Case definition. A claim is a heart-failure claim when ANY of these holds:
#   (a) the admission diagnosis FKL15A starts with I50 (heart failure);
#   (b) the secondary diagnoses SDX contain I50, I11.0, I13.0 or I13.2
#       (written without the dot in the data: I50*, I110, I130, I132);
#   (c) FKL15A is I11 or I13 (hypertensive heart / heart-kidney disease) AND SDX contains I50.
# FKL15A is stored at 3 characters, so I11.0 can only be recognised in SDX.
# Known gap (flagged to the PI, not changed here): FKL15A is empty in 2015-2016;
# the admission diagnosis for those years is in FKL16, which this definition does not read.
in_sdx <- function(sdx, codes) grepl(paste0("(^|;|[^A-Z0-9])(", codes, ")"), toupper(sdx))
is_hf_claim <- function(fkl15a, sdx) {
  dx <- toupper(fkl15a)
  grepl("^I50", dx) |
    in_sdx(sdx, "I50|I110|I130|I132") |
    (grepl("^I1[13]", dx) & in_sdx(sdx, "I50"))
}

# Heart-failure subtype of a claim, first match wins.
claim_subtype <- function(fkl15a, sdx) {
  dx <- toupper(fkl15a)
  case_when(
    in_sdx(sdx, "I501") | grepl("^I501", dx)            ~ "GJ diastolik (I50.1)",
    in_sdx(sdx, "I500")                                 ~ "GJ sistolik (I50.0)",
    grepl("^I1[13]", dx) | in_sdx(sdx, "I110|I130|I132") ~ "GJ hipertensif (I11/I13)",
    TRUE                                                ~ "GJ tak dirinci (I50.9)"
  )
}

# Procedures and intensity are read from the INA-CBG package description (FKL19A).
# A missing FKL19A gives NA (unknown), not FALSE.
cbg_has <- function(fkl19a, pattern) ifelse(is.na(fkl19a), NA, grepl(pattern, toupper(fkl19a)))

AGE_BANDS <- c("<40", "40-54", "55-64", "65-74", "75+")
age_band <- function(age) cut(age, c(-Inf, 39, 54, 64, 74, Inf), labels = AGE_BANDS)

## ---- 2. DEMOGRAPHICS: one record per person ----------------------------------
# From the membership file, keep records with a date of birth and take the
# latest membership year per person. Death year = the largest PSTV18 on any record.
members <- readRDS(file.path(DATA, "member_cohort.rds"))

demographics <- members |>
  filter(!is.na(PSTV03)) |>
  arrange(PSTV01, desc(member_year)) |>
  distinct(PSTV01, .keep_all = TRUE) |>
  transmute(pid = PSTV01, birth = PSTV03, sex = as.integer(PSTV05), seg = as.integer(PSTV08),
            kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10))

death_year <- members |>
  filter(!is.na(PSTV18)) |>
  group_by(pid = PSTV01) |>
  summarise(dyear = as.integer(max(PSTV18)), .groups = "drop")

## ---- 3. HEART-FAILURE CLAIMS ----------------------------------------------------
# Apply the case definition, keep claimants found in the membership file, and
# derive the fields the tables use. Weight = PSTV15 on the claim.
candidates <- readRDS(file.path(DATA, "fkrtl_hf_candidates.rds"))
trim_spaces <- function(x) gsub("^ +| +$", "", x)

hf_claims <- candidates |>
  filter(year %in% YEARS, is_hf_claim(FKL15A, SDX)) |>
  inner_join(demographics, by = c("PSTV01" = "pid")) |>
  left_join(death_year, by = c("PSTV01" = "pid")) |>
  transmute(
    pid    = PSTV01,
    w      = PSTV15,
    sex, birth, seg, kelas, prov, kab, dyear,
    yr     = as.integer(year),
    age    = yr - as.integer(format(birth, "%Y")),
    lvl    = ifelse(FKL10 %in% 2, "RI", "RJ"),          # RI = inpatient, RJ = outpatient
    d      = FKL03,                                     # admission date
    dis    = FKL04,                                     # discharge date
    cost   = ifelse(FKL48 > 0, FKL48, NA),              # verified paid amount; 0 = not paid
    fkl14  = as.integer(FKL14),                         # discharge status, 3 = died
    sev    = as.integer(FKL23),                         # severity 2 mild, 3 moderate, 4 severe
    htype  = as.integer(FKL09),                         # hospital type / class
    own    = as.integer(FKL07),                         # ownership, 9 = private
    cbg    = toupper(trim_spaces(FKL19A)),
    code   = toupper(substr(trim_spaces(FKL15A), 1, 3)),
    prim_hf = ifelse(is.na(FKL15A), NA, grepl("^I50", toupper(FKL15A))),
    mtype  = claim_subtype(FKL15A, SDX),
    hf_severe = cbg_has(FKL19A, "KEGAGALAN JANTUNG BERAT"),
    icu    = cbg_has(FKL19A, "INTENSIF|ICU|ICCU|VENTILASI"),
    cath   = cbg_has(FKL19A, "KATETERISASI JANTUNG"),
    device = cbg_has(FKL19A, "PACU JANTUNG|PACEMAKER|DEFIBRILATOR|ALAT PACU|RESINKRONISASI|CRT|ICD ")
  )

## ---- 4. HEART-FAILURE PATIENTS ----------------------------------------------------
# One row per patient. "ever_*" = on at least one HF claim; NA when never recorded.
any_true <- function(x) if (all(is.na(x))) NA else any(x, na.rm = TRUE)
max_or_na <- function(x) if (all(is.na(x))) NA else max(x, na.rm = TRUE)
sum_or_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm = TRUE)

province_lookup <- read.csv(file.path(DATA, "province_lookup.csv"))

hf_patients <- hf_claims |>
  group_by(pid) |>
  summarise(
    w = max_or_na(w), sex = max_or_na(sex), birth = min(birth), age = max_or_na(age),
    seg = max_or_na(seg), kelas = max_or_na(kelas), prov = max_or_na(prov), kab = max_or_na(kab),
    dyear = max_or_na(dyear), first_yr = min(yr), last_yr = max(yr),
    n_ri = sum(lvl == "RI"), n_rj = sum(lvl == "RJ"),
    ever_systolic  = any(mtype == "GJ sistolik (I50.0)"),
    ever_diastolic = any(mtype == "GJ diastolik (I50.1)"),
    ever_htnhd     = any(mtype == "GJ hipertensif (I11/I13)"),
    died_inhosp = any_true(fkl14 == 3),
    ever_icu = any_true(icu), ever_cath = any_true(cath), ever_device = any_true(device),
    ever_severe = any_true(hf_severe),
    total_cost = sum_or_na(cost),
    .groups = "drop"
  ) |>
  mutate(
    ageband   = age_band(age),
    sex_lab   = recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
    seg_lab   = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD",
                       `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
    pbi       = case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
    kelas_lab = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Tidak diketahui"),
    # patient subtype: systolic > diastolic > hypertensive > unspecified
    type = case_when(ever_systolic ~ "GJ sistolik (I50.0)", ever_diastolic ~ "GJ diastolik (I50.1)",
                     ever_htnhd ~ "GJ hipertensif (I11/I13)", TRUE ~ "GJ tak dirinci (I50.9)"),
    island = coalesce(province_lookup$island[match(prov, province_lookup$prov)], "Tidak diketahui"),
    any_ri = n_ri > 0
  )

message(sprintf("01_clean: %d HF claims, %d HF patients", nrow(hf_claims), nrow(hf_patients)))
