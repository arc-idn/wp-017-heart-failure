## ============================================================================
## NCD-E-06  STEP 2: TABLES (hf_claims + hf_patients -> list A)
##
## Needs the objects made by 01_clean.R. Builds every number the report shows
## into one list, A, organised by the report's pillars (A burden ... I equity).
## The report reads A$<name>; outputs/BUNDLE_CONTENTS.md lists every name.
##
## Units: claim rows of hf_claims are "claims" (lvl RI rows = inpatient
## episodes); rows of hf_patients are unique patients. "wt" columns are
## weighted by PSTV15 (national projection); "raw" columns are sample counts.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })
BASE <- if (dir.exists("data")) "." else "analysis"

# Rounding. pg_round rounds halves away from zero, as the original PostgreSQL
# engine did; round() (R) rounds halves to even. Each table keeps the rule it
# was first published with, so re-running reproduces the published figures.
pg_round <- function(x, digits = 0) sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
pct <- function(part, whole, digits = 1) pg_round(100 * part / whole, digits)
wsum <- function(w) if (length(w) == 0 || all(is.na(w))) NA_real_ else pg_round(sum(w, na.rm = TRUE))
bil <- function(x, digits = 2) pg_round(sum(x, na.rm = TRUE) / 1e9, digits)
q_type7 <- function(x, p) unname(quantile(x, p, type = 7))   # = PostgreSQL percentile_cont

band_sql <- function(age) as.character(age_band(age))
sev_label <- function(sev) case_when(sev == 2 ~ "2 Ringan", sev == 3 ~ "3 Sedang", sev == 4 ~ "4 Berat", TRUE ~ "9 Lainnya")
sex_label <- function(sex) case_when(sex == 1 ~ "Laki-laki", sex == 2 ~ "Perempuan", TRUE ~ "Tidak diketahui")
setting_label <- function(lvl) ifelse(lvl == "RI", "Rawat Inap", "Rawat Jalan")
is_true <- function(x) x %in% TRUE

# National JKN membership per year (DJSN), denominator of the per-100k trend.
djsn <- data.frame(yr = 2015:2024, jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6)
icd_labels <- tryCatch(read.csv(file.path(BASE, "data", "icd3_label.csv"), stringsAsFactors = FALSE),
                       error = function(e) data.frame(icd3 = character(), disease = character()))

dv <- hf_claims                       # claims
pt <- hf_patients                     # patients
inp <- dv |> filter(lvl == "RI")      # inpatient episodes
inp_los <- inp |> filter(!is.na(d), !is.na(dis)) |> mutate(los = as.numeric(dis - d)) |> filter(los >= 0, los <= 120)
count_w <- function(df, ...) df |> count(..., wt = w, name = "wt")
raw_n <- function(df, ...) df |> count(..., name = "raw")

A <- list(meta = list(
  built = as.character(Sys.time()),
  source = "Data Sampel BPJS Kesehatan 2015-2024, sampel reguler (rumah tangga ~1%); gagal jantung I50 (+I11.0/I13 hipertensif) di FKL15A atau SDX; tertimbang PSTV15",
  rows = nrow(dv), pts = n_distinct(dv$pid),
  note = "Klaim JKN = beban gagal jantung yang TERLAYANI di FKRTL, BUKAN prevalensi nasional. Gagal jantung adalah endpoint dari rantai hipertensi->penyakit jantung koroner->gagal jantung; banyak kasus tahap awal tak terdiagnosis atau dikelola di layanan primer, sehingga laju terlayani adalah batas bawah beban sesungguhnya."))

A$cohort <- data.frame(rows = nrow(dv), pts = n_distinct(dv$pid), raw_pt = nrow(pt), wt_pt = round(sum(pt$w)),
  pct_systolic = round(100 * mean(pt$ever_systolic), 1), pct_htnhd = round(100 * mean(pt$ever_htnhd), 1),
  pct_ever_inpatient = round(100 * mean(pt$any_ri), 1), pct_icu = round(100 * mean(pt$ever_icu), 1))

## ---- PILLAR A: burden, demography, geography ------------------------------------
# A patient counts once per year in which they had any HF claim (patient-years).
patient_years <- dv |> group_by(pid, yr) |>
  summarise(w = max_or_na(w), systolic = any(mtype == "GJ sistolik (I50.0)"), inp = any(lvl == "RI"),
            age = max_or_na(age), .groups = "drop")
A$year <- patient_years |> group_by(yr) |>
  summarise(raw = n(), wt = wsum(w), wt_systolic = wsum(w[systolic]), wt_inp = wsum(w[inp]), .groups = "drop") |>
  arrange(yr)
new_pts <- pt |> filter(first_yr >= 2016)
A$incidence <- count(new_pts, first_yr, wt = w, name = "wt_new") |>
  left_join(count(new_pts, first_yr, name = "raw_new"), by = "first_yr") |> rename(yr = first_yr) |>
  left_join(djsn, by = "yr") |> mutate(per100k = round(wt_new / jkn * 1e5, 2))
A$prev_rate <- A$year |> left_join(djsn, by = "yr") |> mutate(per100k = round(wt / jkn * 1e5, 2))
pt_as <- pt |> filter(!is.na(ageband), sex %in% c(1, 2))
A$pyramid <- count_w(pt_as, ageband, sex_lab) |> left_join(raw_n(pt_as, ageband, sex_lab), by = c("ageband", "sex_lab"))
pt_a <- pt |> filter(!is.na(ageband))
A$age_dist <- count_w(pt_a, ageband) |> left_join(raw_n(pt_a, ageband), by = "ageband") |> mutate(pct = round(100 * wt / sum(wt), 1))
A$age_sex <- count_w(pt_as, ageband, sex_lab) |> pivot_wider(names_from = sex_lab, values_from = wt, values_fill = 0)
pt_s <- pt |> filter(sex %in% c(1, 2))
A$sex_split <- count_w(pt_s, sex_lab) |> left_join(raw_n(pt_s, sex_lab), by = "sex_lab") |> mutate(pct = round(100 * wt / sum(wt), 1))
A$year_age <- patient_years |> filter(!is.na(age)) |> mutate(ageband = band_sql(age)) |>
  group_by(yr, ageband) |> summarise(wt = wsum(w), .groups = "drop") |> arrange(yr, ageband)
A$geo_island <- count_w(pt, island) |> mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))
A$geo_prov <- count_w(pt, prov) |> left_join(raw_n(pt, prov), by = "prov") |> left_join(province_lookup, by = "prov") |>
  mutate(prov_name = coalesce(prov_name, "Tidak diketahui"), pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))
pt_k <- pt |> filter(!is.na(kab))
A$district_prev <- count_w(pt_k, kab) |> left_join(raw_n(pt_k, kab), by = "kab") |> arrange(desc(wt))
A$subtype_split <- count_w(pt, type) |> left_join(raw_n(pt, type), by = "type") |> mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## ---- PILLAR B: primary care (FKTP) --------------------------------------------------
# All FKTP claims in the sample (not only this cohort), by ICD-10 3-character code.
fktp <- readRDS(file.path(BASE, "data", "fktp_icd3.rds")) |> mutate(n = as.numeric(n))
A$fktp_year <- fktp |> filter(grepl("^I50", icd3), yr >= min(YEARS), yr <= max(YEARS)) |>
  group_by(yr) |> summarise(n = sum(n), .groups = "drop") |> arrange(yr)
A$fktp_note <- data.frame(n = sum(A$fktp_year$n))
A$fktp_cardiac <- data.frame(n = sum(fktp$n[grepl("^I(1[0-5]|2[0-5]|50)", fktp$icd3)]))
ptc <- pt |> mutate(grpc = ifelse(any_ri, "Pernah rawat inap", "Hanya rawat jalan FKRTL"))
A$coverage <- count_w(ptc, grpc) |> left_join(raw_n(ptc, grpc), by = "grpc") |> mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## ---- PILLAR C: severity, length of stay, hospital setting -------------------------------
A$care_level <- dv |> group_by(lvl) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(lvl))   # RJ first, as published
A$care_year <- dv |> group_by(yr, lvl) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(yr, lvl)
A$severity_split <- count_w(pt, type) |> left_join(raw_n(pt, type), by = "type") |> mutate(pct = round(100 * wt / sum(wt), 1))
A$sev_fkl23 <- inp |> group_by(severity = sev_label(sev)) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(severity)
A$sev_age <- inp |> filter(!is.na(age)) |> group_by(ageband = band_sql(age), severity = sev_label(sev)) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(ageband, severity)
los_summary <- function(df) summarise(df, n_inp = n(), mean_los = pg_round(mean(los), 1), median_los = q_type7(los, .5), .groups = "drop")
A$los_overall <- los_summary(inp_los)
A$los_band <- inp_los |> filter(!is.na(age)) |> group_by(ageband = band_sql(age)) |>
  summarise(n_inp = n(), mean_los = pg_round(mean(los), 1), median_los = q_type7(los, .5),
            q1 = q_type7(los, .25), q3 = q_type7(los, .75), .groups = "drop") |> arrange(ageband)
A$los_year <- inp_los |> group_by(yr) |> los_summary() |> arrange(yr)
A$los_type <- inp_los |> group_by(type = mtype) |> los_summary()
hospital_class <- function(h) case_when(h %in% c(1, 5, 9) ~ "RS Kelas A", h %in% c(2, 6, 10) ~ "RS Kelas B",
  h %in% c(3, 7, 11) ~ "RS Kelas C", h %in% c(4, 8, 12) ~ "RS Kelas D", h == 25 ~ "Klinik",
  h %in% c(13:24, 26) ~ "RS Khusus", TRUE ~ "Lainnya/Missing")
A$kelas_rs <- inp |> group_by(kelas_rs = hospital_class(htype)) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$ownership <- inp |> group_by(owner = case_when(own == 9 ~ "Swasta", own >= 1 & own <= 8 ~ "Publik", TRUE ~ "Lainnya")) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$dx_top <- dv |> filter(grepl("^[A-Z][0-9]", code)) |> group_by(icd3 = code) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(raw)) |> head(15)

## ---- PILLAR D: referral --------------------------------------------------------------
# All HF-definition claims, whether or not the claimant is in the membership file.
hf_all <- readRDS(file.path(BASE, "data", "fkrtl_hf_candidates.rds")) |>
  filter(year %in% YEARS, is_hf_claim(FKL15A, SDX))
A$referral_rate_year <- hf_all |> group_by(yr = as.integer(year)) |>
  summarise(pct_via_fktp = pct(sum(!is.na(FKP02) & trim_spaces(FKP02) != ""), n()), .groups = "drop") |> arrange(yr)
A$referrer_type <- hf_all |> filter(FKL10 %in% 2, !is.na(FKL28), FKL28 != 98) |>
  count(code = as.integer(FKL28), name = "raw") |> arrange(desc(raw)) |>
  mutate(perujuk = recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
    `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
    pct = round(100 * raw / sum(raw), 1))
ref <- hf_all |> filter(FKL10 %in% 2, !is.na(FKL25), FKL25 != 98)
A$referral_geo <- ref |> summarise(same_kab = sum(is_true(FKL05 == FKL25 & FKL06 == FKL26)),
  cross_kab = sum(is_true(FKL05 == FKL25 & FKL06 != FKL26)), cross_prov = sum(is_true(FKL05 != FKL25)), tot = n())

## ---- PILLAR E: member-facility geography (all members) -------------------------------------
mf <- readRDS(file.path(BASE, "data", "member_faskes_geo.rds")) |> mutate(across(everything(), as.numeric))
A$mf_geo <- data.frame(tot = mf$n_rows, same_prov = pct(mf$n_same_prov, mf$n_rows), same_kab = pct(mf$n_same_kab, mf$n_rows))

## ---- PILLAR F: outcomes (in-hospital death, 30-day mortality, readmission) ------------------------
cfr_by <- function(df) summarise(df, n_inp = n(), deaths = sum(is_true(fkl14 == 3)),
                                 cfr_pct = pct(deaths, n_inp, 2), .groups = "drop")
A$cfr_overall <- cfr_by(inp)
A$cfr_age <- inp |> filter(!is.na(age)) |> group_by(ageband = band_sql(age)) |> cfr_by() |> arrange(ageband)
A$cfr_sex <- inp |> filter(sex %in% c(1, 2)) |> group_by(sex_lab = sex_label(sex)) |> cfr_by() |> arrange(desc(sex_lab))
A$cfr_sev <- inp |> group_by(severity = sev_label(sev)) |> cfr_by() |> arrange(severity)
A$cfr_year <- inp |> group_by(yr) |> cfr_by() |> arrange(yr)
A$cfr_type <- inp |> group_by(type = mtype) |> cfr_by()
A$cfr_icu <- inp |> group_by(grp = ifelse(is_true(icu), "Dengan perawatan intensif (ICU/ICCU)", "Tanpa perawatan intensif")) |>
  cfr_by() |> arrange(grp)
A$cfr_pathway <- inp |> group_by(jalur = ifelse(is_true(prim_hf), "GJ diagnosis utama (FKL15A I50)",
  "GJ hanya diagnosis sekunder (SDX/hipertensif)")) |> cfr_by() |> arrange(jalur)
A$deaths_age <- A$cfr_age |> mutate(death_share = round(100 * deaths / sum(deaths), 1))

# 30-day mortality: died in hospital with a stay of 0 to 30 days.
inp_dated <- inp |> filter(!is.na(d), !is.na(dis)) |> mutate(stay = as.numeric(dis - d))
mort30_by <- function(df) summarise(df, n_inp = n(), d30 = sum(is_true(fkl14 == 3) & stay >= 0 & stay <= 30),
                                    m30_pct = pct(d30, n_inp, 2), .groups = "drop")
A$mort30 <- mort30_by(inp_dated)
A$mort30_age <- inp_dated |> filter(!is.na(age)) |> group_by(ageband = band_sql(age)) |> mort30_by() |> arrange(ageband)
A$mort30_sex <- inp_dated |> filter(sex %in% c(1, 2)) |> group_by(sex_lab = sex_label(sex)) |> mort30_by() |> arrange(desc(sex_lab))
pt_d <- pt |> filter(!is.na(dyear))
A$mort_pstv18 <- count(pt_d, dyear, wt = w, name = "wt_deaths") |> left_join(count(pt_d, dyear, name = "raw_deaths"), by = "dyear") |> arrange(dyear)
A$mort_overall <- list(n_pts = nrow(pt), deaths_pstv18 = sum(!is.na(pt$dyear)),
  deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])), crude_pct = round(100 * mean(!is.na(pt$dyear)), 1))

# Readmission: a discharge is followed by a new inpatient admission of the same
# patient within 30 (or 90) days after the discharge date. All causes of the
# heart-failure claim set count as readmission.
readmitted_within <- function(discharges, days) {
  admissions <- inp |> filter(!is.na(d)) |> select(pid, next_adm = d)
  hit <- discharges |> mutate(lo = dis, hi = dis + days) |>
    semi_join(admissions, by = join_by(pid, lo < next_adm, hi >= next_adm))
  discharges$row %in% hit$row
}
discharges <- inp_dated |> mutate(row = row_number())
discharges$r30 <- readmitted_within(discharges, 30)
discharges$r90 <- readmitted_within(discharges, 90)
A$readmit <- discharges |> summarise(n_disc = n(), readmit30_pct = pct(sum(r30), n()), readmit90_pct = pct(sum(r90), n()))
A$readmit_age <- discharges |> filter(!is.na(age)) |> group_by(ageband = band_sql(age)) |>
  summarise(n_disc = n(), readmit30_pct = pct(sum(r30), n()), .groups = "drop") |> arrange(ageband)
A$readmit_year <- discharges |> group_by(yr) |>
  summarise(n_disc = n(), readmit30_pct = pct(sum(r30), n()), .groups = "drop") |> arrange(yr)

## ---- HF-specific: decompensation, devices, intensive care ------------------------------------
A$proc_overall <- inp |> summarise(n_inp = n(), icu = sum(is_true(icu)), cath = sum(is_true(cath)),
  device = sum(is_true(device)), severe = sum(is_true(hf_severe)),
  icu_pct = pct(icu, n_inp, 1), cath_pct = pct(cath, n_inp, 2), device_pct = pct(device, n_inp, 2), severe_pct = pct(severe, n_inp, 1))
A$decomp_cbg <- inp |> group_by(decomp = case_when(grepl("KEGAGALAN JANTUNG BERAT", cbg) ~ "3 Berat",
  grepl("KEGAGALAN JANTUNG SEDANG", cbg) ~ "2 Sedang", grepl("KEGAGALAN JANTUNG RINGAN", cbg) ~ "1 Ringan", TRUE ~ "9 Paket lain")) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(decomp)
icu_by <- function(df) summarise(df, n_inp = n(), icu = sum(is_true(icu)), icu_pct = pct(icu, n_inp, 1), .groups = "drop")
A$icu_year <- inp |> group_by(yr) |> icu_by() |> arrange(yr)
A$icu_age <- inp |> filter(!is.na(age)) |> group_by(ageband = band_sql(age)) |> icu_by() |> arrange(ageband)

# Decompensation-prevention cascade: served -> outpatient contact -> sustained
# outpatient follow-up -> any admission -> repeated admissions.
A$cascade <- data.frame(step = c("Pasien gagal jantung terlayani (FKRTL)", "Pernah kontak rawat jalan (RJ)",
  "Tindak lanjut RJ berkelanjutan (>=2 kunjungan RJ)", "Pernah rawat inap (dekompensasi)",
  "Rawat inap berulang (>=2 episode inap, dekompensasi berulang)"), stringsAsFactors = FALSE)
steps <- list(rep(TRUE, nrow(pt)), pt$n_rj > 0, pt$n_rj >= 2, pt$any_ri, pt$n_ri >= 2)
A$cascade$n_pts <- vapply(steps, sum, 1)
A$cascade$pct <- round(100 * A$cascade$n_pts / nrow(pt), 1)
A$cascade$wt <- vapply(steps, function(s) round(sum(pt$w[s])), 1)
pt_rj <- pt |> mutate(rjband = cut(n_rj, c(-Inf, 0, 1, 3, 5, Inf), labels = c("0", "1", "2-3", "4-5", "6+")))
A$rj_intensity <- count_w(pt_rj, rjband) |> left_join(raw_n(pt_rj, rjband), by = "rjband") |> mutate(pct = round(100 * wt / sum(wt), 1))
pt_ri <- pt |> filter(any_ri) |> mutate(riband = cut(n_ri, c(-Inf, 1, 2, 3, Inf), labels = c("1", "2", "3", "4+")))
A$ri_intensity <- count_w(pt_ri, riband) |> left_join(raw_n(pt_ri, riband), by = "riband") |> mutate(pct = round(100 * wt / sum(wt), 1))

## ---- PILLAR G: comorbidity ------------------------------------------------------------------
# Any FKRTL claim of the patient, 2015-2024, with the code as admission (FKL15A)
# or secondary diagnosis (SDX). A missing diagnosis field is "unknown", not "no".
N_HF <- nrow(pt); A$n_hf_pts <- N_HF
cohort_dx <- readRDS(file.path(BASE, "data", "fkrtl_cohort_dx.rds")) |>
  filter(year %in% YEARS, PSTV01 %in% pt$pid) |>
  transmute(pid = PSTV01, dx = toupper(FKL15A), sdx = toupper(SDX))
has_code <- function(rx) {
  a <- ifelse(is.na(cohort_dx$dx), NA, grepl(paste0("^", rx), cohort_dx$dx))
  b <- ifelse(is.na(cohort_dx$sdx), NA, grepl(paste0("(^|;|[^A-Z0-9])", rx), cohort_dx$sdx))
  a | b
}
conditions <- c(ht = "I1[0-5]", ihd = "I2[0-5]", dm = "E1[0-4]", ckd = "N1[7-9]", af = "I48", stroke = "I6", copd = "J4[0-4]", dys = "E78")
flags <- lapply(conditions, has_code)
A$comorbid <- data.frame(key = names(conditions),
  n_pts = vapply(flags, function(f) n_distinct(cohort_dx$pid[is_true(f)]), 1)) |>
  mutate(komorbid = recode(key, ht = "Hipertensi (I10-15)", ihd = "Penyakit Jantung Iskemik (I20-25)", dm = "Diabetes (E10-14)",
    ckd = "Penyakit Ginjal Kronik (N17-19)", af = "Fibrilasi Atrium (I48)", stroke = "Stroke (I60-69)",
    copd = "PPOK/Asma (J40-44)", dys = "Dislipidemia (E78)"), pct = round(100 * n_pts / N_HF, 1)) |>
  arrange(desc(n_pts)) |> select(komorbid, n_pts, pct)
# Count of the five chain conditions per patient (hypertension, IHD, diabetes, CKD, AF).
# A condition that is unknown on every claim leaves the count unknown, grouped with "3+" as before.
per_patient <- as.data.frame(lapply(flags[c("ht", "ihd", "dm", "ckd", "af")], as.integer))
per_patient$pid <- cohort_dx$pid
A$comorbid_count <- per_patient |> group_by(pid) |> summarise(across(everything(), max_or_na), .groups = "drop") |>
  mutate(ncc = ht + ihd + dm + ckd + af,
         n_komorbid = case_when(ncc == 0 ~ "0", ncc == 1 ~ "1", ncc == 2 ~ "2", TRUE ~ "3+")) |>
  count(n_komorbid, name = "n_pts") |> arrange(n_komorbid) |> mutate(pct = round(100 * n_pts / sum(n_pts), 1))
rm(cohort_dx, flags, per_patient)

## ---- PILLAR H: economics (FKL48, verified paid) -------------------------------------------------
paid <- dv |> filter(!is.na(cost))
cost_by <- function(df) summarise(df, n_claims = n(), mean_cost = pg_round(mean(cost)), total_bil = bil(cost * w), .groups = "drop")
A$cost_year <- paid |> group_by(yr) |> summarise(n_claims = n(), total_bil_idr = bil(cost * w), insample_bil_idr = bil(cost),
  mean_cost = pg_round(mean(cost)), median_cost = q_type7(cost, .5), .groups = "drop") |> arrange(yr)
LY <- max(A$cost_year$yr, na.rm = TRUE)
A$cost_latest <- list(yr = LY, bil_proj = A$cost_year$total_bil_idr[A$cost_year$yr == LY],
                      bil_insample = A$cost_year$insample_bil_idr[A$cost_year$yr == LY])
A$cost_setting <- paid |> group_by(setting = setting_label(lvl)) |> cost_by() |> arrange(desc(total_bil))
A$cost_age <- paid |> filter(!is.na(age)) |> group_by(ageband = band_sql(age)) |> cost_by() |> arrange(ageband)
A$cost_icu <- paid |> filter(lvl == "RI") |> group_by(grp = ifelse(is_true(icu), "Dengan perawatan intensif", "Tanpa perawatan intensif")) |>
  cost_by() |> arrange(desc(mean_cost))
A$cost_island <- pt |> filter(!is.na(island)) |> group_by(island) |>
  summarise(total_bil = round(sum(total_cost * w, na.rm = TRUE) / 1e9, 2), .groups = "drop") |> arrange(desc(total_bil))
A$cost_island_latest <- paid |> filter(!is.na(prov), yr == LY) |> group_by(prov) |> summarise(total_bil = bil(cost * w), .groups = "drop") |>
  left_join(province_lookup, by = "prov") |> mutate(island = coalesce(island, "Tidak diketahui")) |>
  group_by(island) |> summarise(total_bil = round(sum(total_bil, na.rm = TRUE), 2), .groups = "drop") |> arrange(desc(total_bil))
A$cbg_top <- paid |> filter(!is.na(cbg), cbg != "") |> group_by(cbg) |>
  summarise(n = n(), mean_cost = pg_round(mean(cost)), total_bil = bil(cost * w), .groups = "drop") |> arrange(desc(n)) |> head(12)
A$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)
pc <- pt |> filter(!is.na(total_cost) & total_cost > 0) |> arrange(desc(total_cost)) |>
  mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
  spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
A$vhc <- data.frame(p99 = round(q_type7(paid$cost, .99)), p95 = round(q_type7(paid$cost, .95)), maxc = pg_round(max(paid$cost)))

## ---- PILLAR I: equity against the general JKN population --------------------------------------------
# Population = all JKN members in the sample, latest record per person (data/pop_latest.rds).
pop <- readRDS(file.path(BASE, "data", "pop_latest.rds")) |> mutate(n = as.numeric(n))
seglab <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
gseg <- pop |> filter(seg %in% 1:5) |> group_by(seg) |> summarise(wt = wsum(w), .groups = "drop")
A$equity_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt = w, name = "served_wt") |> left_join(gseg, by = "seg") |>
  mutate(segmen = seglab[as.character(seg)], pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         per100k = round(served_wt / wt * 1e5, 1)) |> arrange(desc(per100k))
gprov <- pop |> filter(!is.na(prov)) |> group_by(prov) |> summarise(wt = wsum(w), .groups = "drop")
A$served_prov <- A$geo_prov |> select(prov, prov_name, island, served_wt = wt) |> left_join(gprov, by = "prov") |>
  filter(!is.na(wt) & wt > 0 & !is.na(prov_name)) |> mutate(per100k = round(served_wt / wt * 1e5, 1)) |> arrange(desc(per100k))
gisl <- gprov |> left_join(province_lookup, by = "prov") |> mutate(island = coalesce(island, "Tidak diketahui")) |>
  group_by(island) |> summarise(memb = sum(wt), .groups = "drop")
A$served_island <- A$geo_island |> left_join(gisl, by = "island") |> filter(!is.na(memb) & memb > 0) |>
  mutate(per100k = round(wt / memb * 1e5, 1)) |> arrange(desc(per100k))
# Age denominator anchored at mid-period (2019), records with a birth year 1900-2019.
gage <- readRDS(file.path(BASE, "data", "pop_latest_birth.rds")) |>
  group_by(ageband = band_sql(2019 - birth_year)) |> summarise(memb = wsum(w), .groups = "drop")
A$served_age <- A$age_dist |> select(ageband, wt) |> left_join(gage |> mutate(ageband = factor(ageband, AGE_BANDS)), by = "ageband") |>
  mutate(per100k = round(wt / memb * 1e5, 1))
A$kelas_pt <- count_w(pt, kelas_lab) |> mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))
gp_sex <- pop |> filter(sex %in% c(1, 2)) |> group_by(sex) |> summarise(wt = wsum(w), .groups = "drop")
A$repr_sex <- A$sex_split |> mutate(sex = ifelse(sex_lab == "Laki-laki", 1, 2)) |> left_join(gp_sex, by = "sex") |>
  mutate(gp_pct = round(100 * wt.y / sum(wt.y), 1), repr = round(pct / gp_pct, 2)) |>
  select(sex_lab, served_pct = pct, genpop_pct = gp_pct, repr)

## ---- SENSITIVITY: which part of the case definition finds the claims --------------------------------
cand <- readRDS(file.path(BASE, "data", "fkrtl_hf_candidates.rds")) |> filter(year %in% YEARS) |>
  mutate(dx = toupper(FKL15A), main_i50 = grepl("^I50", dx), code3 = toupper(substr(trim_spaces(FKL15A), 1, 3)))
path_counts <- function(df, jalur, ord) data.frame(jalur = jalur, ord = ord, n_ri = sum(df$FKL10 %in% 2), n_all = nrow(df),
                                                   deaths_ri = sum(df$FKL10 %in% 2 & df$FKL14 %in% 3))
not_main <- cand |> filter(!is.na(dx), !main_i50)       # a missing FKL15A is in neither group, as in SQL
sdx_route <- not_main |> filter(in_sdx(SDX, "I50|I110|I130|I132") | (grepl("^I1[13]", dx) & in_sdx(SDX, "I50")))
A$sens_pathway <- rbind(
  path_counts(filter(cand, main_i50), "FKL15A diagnosis utama (I50)", 1),
  path_counts(filter(sdx_route, !code3 %in% "Z09"), "GJ via SDX/hipertensif saja (utama bukan I50)", 2),
  path_counts(filter(not_main, in_sdx(SDX, "I50|I110|I130|I132"), code3 %in% "Z09"), "Hanya Z09 administratif (dikeluarkan)", 3))
rm(cand, not_main, sdx_route, hf_all)
fkrtl_icd3 <- readRDS(file.path(BASE, "data", "fkrtl_icd3.rds")) |> mutate(n = as.numeric(n))
A$cardiac_context <- fkrtl_icd3 |> filter(year %in% YEARS, grepl("^I(1[0-5]|2[0-5]|4[2-9]|50)", raw3)) |>
  group_by(icd3) |> summarise(raw = sum(n), wt = round(sum(w)), .groups = "drop") |> arrange(desc(raw)) |> head(14) |>
  left_join(icd_labels, by = "icd3") |> mutate(disease = coalesce(disease, "(nama tidak tersedia)"))

## ---- LATEST YEAR (2024) headline ------------------------------------------------------------------
y24 <- dv |> filter(yr == 2024)
A$y2024 <- y24 |> group_by(pid) |> summarise(w = max_or_na(w), inp = any(lvl == "RI"), .groups = "drop") |>
  summarise(raw_pts = n(), wt_pts = wsum(w), wt_inp = wsum(w[inp]))
y24_inp <- y24 |> filter(lvl == "RI") |> mutate(stay = as.numeric(dis - d))
A$y2024_inp <- y24_inp |> summarise(n_inp = n(), deaths = sum(is_true(fkl14 == 3)), cfr_pct = pct(deaths, n_inp, 2),
  icu = sum(is_true(icu)), icu_pct = pct(icu, n_inp, 1),
  mean_los = pg_round(mean(stay[!is.na(stay) & stay >= 0 & stay <= 120]), 1), total_bil = bil(cost * w, 1))
A$y2024_cost <- data.frame(total_bil = bil(y24$cost * y24$w, 1))
A$y2024_setting <- y24 |> filter(!is.na(cost)) |> group_by(setting = setting_label(lvl)) |>
  summarise(n_claims = n(), total_bil = bil(cost * w), .groups = "drop") |> arrange(desc(total_bil))
A$y2024_readmit <- discharges |> filter(yr == 2024) |> summarise(n_disc = n(), readmit30_pct = pct(sum(r30), n()))
A$coverage_years <- data.frame(yr_lo = min(dv$yr), yr_hi = max(dv$yr))

A$pt <- as.data.frame(pt)
message(sprintf("02_tables: %d objects", length(A)))

# Table of contents of A, for humans: analysis/outputs/BUNDLE_CONTENTS.md (rewritten on every run).
local({
  desc <- vapply(names(A), function(k) {
    x <- A[[k]]
    if (is.data.frame(x)) sprintf("| `%s` | %d x %d | %s |", k, nrow(x), ncol(x), paste(names(x), collapse = ", "))
    else sprintf("| `%s` | %s | %s |", k, class(x)[1], if (is.atomic(x) && length(x) <= 3) paste(format(x), collapse = ", ") else paste(length(x), "values"))
  }, character(1))
  dir.create(file.path(BASE, "outputs"), showWarnings = FALSE)
  writeLines(c("# Contents of A (built by 02_tables.R)", "", "The report reads each object as `A$<name>`.", "",
               "| object | rows x columns | columns |", "|---|---|---|", desc), file.path(BASE, "outputs", "BUNDLE_CONTENTS.md"))
})
