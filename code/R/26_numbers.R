# Step 26. The register of every number quoted in the text. Each number is computed here once, from list A, list O, list P, list FU or the data files, and
# registered under a key (num()); the text prints N$key$text. A number that the text uses and the register lacks stops the render.
# Reads lists A, O, P and FU (R/21_load.R) and the helpers of R/23_outcome_helpers.R and R/25_text_helpers.R; the external figures are written in this
# file with the source of each. Writes nothing (outputs/_numbers.csv is written at the end of the render).

local({
# ---- helpers -------------------------------------------------------------------------------------------------------------------
r2 <- function(x, d = 1) floor(abs(x) * 10^d + 0.5 + 1e-9) / 10^d * sign(x)           # round half away from zero
cnt0 <- function(key, x) num(key, x, fx(x, 0))                                         # a count: thousands separator, no decimals
pc  <- function(key, x, d = 1) num(key, x, pcx(r2(x, d), d))                           # a share in per cent
dec <- function(key, x, d = 1) num(key, x, fx(r2(x, d), d))                            # a number with fixed decimals
yv  <- function(d, yr, col, key = "yr") d[[col]][d[[key]] == yr]
tn  <- function(key, bil, d = 2) num(key, bil, fx(bil / 1000, d))                      # billions of rupiah to trillions
fold <- function(key, a, b, d = 1) num(key, a / b, fx(r2(a / b, d), d))
rng <- function(key, lo, hi, d = 1) num(key, c(lo, hi), paste0(fx(r2(lo, d), d), "% to ", fx(r2(hi, d), d), "%"))
orci <- function(key, hr, lo, hi) num(key, hr, sprintf("%.2f, 95%% CI %.2f to %.2f", hr, lo, hi))   # an odds or hazard ratio with its interval
orci2 <- function(key, hr, lo, hi) num(key, hr, sprintf("%.2f (95%% CI %.2f to %.2f)", hr, lo, hi))

# ---- sources outside the data (figures printed in the cited study; each is the value of the abstract of that study) ------------------------
dec("savarese_m", 64, 0)                                                         # Savarese 2022: heart failure affects more than 64 million people worldwide
pc("levy_ht", 91, 0); pc("levy_m5", 24, 0); pc("levy_f5", 31, 0)                  # Levy 1996: hypertension antedated 91% of new cases; 5-year survival 24% of men and 31% of women after hypertensive heart failure
pc("asian_sea", 13.0); pc("asian_ne", 7.4)                                       # MacDonald 2020 (ASIAN-HF): one-year all-cause death, Southeast Asia and Northeast Asia
pc("dh_readm", 24.8); pc("dh_same", 35.2)                                        # Dharmarajan 2013: 30-day readmission after hospitalisation for heart failure; share readmitted for the same condition
pc("bhatt_fall", 43.4)                                                           # Bhatt 2020: fewer estimated daily hospitalisations for acute cardiovascular conditions, March 2020 against March 2019

# ---- cohort, units and checks ---------------------------------------------------------------------------------------------------
cnt0("n_claims", A$cohort$rows); cnt0("n_pts", A$cohort$raw_pt); cnt0("n_pts_wt", A$cohort$wt_pt); cnt0("n_inp", A$cfr_overall$n_inp)
local({
  cand <- readRDS("data/fkrtl_hf_candidates.rds")
  cnt0("n_cand", nrow(cand))
  for (y in 2015:2018) pc(paste0("emp_", y), 100 * mean(is.na(cand$FKL15A[cand$year == y]) | trimws(cand$FKL15A[cand$year == y]) == ""))   # claims with an empty admission diagnosis
})
cnt0("n_dxrows", nrow(readRDS("data/fkrtl_cohort_dx.rds")))
cnt0("n_member_rows", nrow(readRDS("data/member_cohort.rds")))
cnt0("n_k_cohort", O$cohort$n); cnt0("n_k_wt", O$cohort$weighted)
dec("dsn_2024_m", yv(A$prev_rate, 2024, "jkn") / 1e6, 1)
fold("mem_fold", yv(A$prev_rate, 2024, "jkn"), yv(A$prev_rate, 2017, "jkn"), 2)
sp <- A$sens_pathway
cnt0("n_prim", sp$n_ri[sp$ord == 1]); cnt0("n_sdx", sp$n_ri[sp$ord == 2])
pc("cfr_prim", 100 * sp$deaths_ri[sp$ord == 1] / sp$n_ri[sp$ord == 1], 2); pc("cfr_sdx", 100 * sp$deaths_ri[sp$ord == 2] / sp$n_ri[sp$ord == 2], 2)
cnt0("fktp_2015", yv(A$fktp_year, 2015, "n")); cnt0("fktp_2024", yv(A$fktp_year, 2024, "n"))
for (y in c(2016, 2017, 2020, 2023)) pc(paste0("dr_", y), O$death_record_year$pct[O$death_record_year$year == y])
rng("dr_20_23", min(O$death_record_year$pct[O$death_record_year$year >= 2020]), max(O$death_record_year$pct[O$death_record_year$year >= 2020]))
num("dr_below90", NA, paste(sprintf("%d: %s", O$death_record_year$year[O$death_record_year$pct < 90], pcx(r2(O$death_record_year$pct[O$death_record_year$pct < 90], 1), 1)), collapse = "; "))
pc("link_2018", yv(A$referral_rate_year, 2018, "pct_via_fktp")); pc("link_2020", yv(A$referral_rate_year, 2020, "pct_via_fktp")); pc("link_2024", yv(A$referral_rate_year, 2024, "pct_via_fktp"))
pc("via_fktp", OA$via_fktp, 1)

# ---- RQ1: patients served per year ---------------------------------------------------------------------------------------------------
for (y in 2015:2024) { cnt0(paste0("y", y), yv(A$year, y, "wt")); dec(paste0("rate", y), yv(A$prev_rate, y, "per100k"), 1) }
for (y in c(2018, 2021, 2024)) dec(paste0("inc", y), yv(A$incidence, y, "per100k"), 1)
cnt0("raw17", yv(A$year, 2017, "raw")); cnt0("raw24", yv(A$year, 2024, "raw"))
fold("fold_24_17", yv(A$year, 2024, "wt"), yv(A$year, 2017, "wt"), 2)
fold("fold_24_21", yv(A$year, 2024, "wt"), yv(A$year, 2021, "wt"), 1)
pc("fall_2020", 100 * (1 - yv(A$year, 2020, "wt") / yv(A$year, 2019, "wt"))); pc("fall_2021", 100 * (1 - yv(A$year, 2021, "wt") / yv(A$year, 2019, "wt")))
pc("gain_24_19", 100 * (yv(A$year, 2024, "wt") / yv(A$year, 2019, "wt") - 1), 0)
cnt0("new24", yv(A$incidence, 2024, "wt_new")); pc("new24_share", 100 * yv(A$incidence, 2024, "wt_new") / yv(A$year, 2024, "wt"), 1)
pc("cfr_2024", A$y2024_inp$cfr_pct, 1); pc("readmit_2024", A$y2024_readmit$readmit30_pct, 1)
tn("cost17", yv(A$cost_year, 2017, "total_bil_idr")); tn("cost24", yv(A$cost_year, 2024, "total_bil_idr")); tn("cost_total", A$cost_total_bil)

# ---- RQ2: the patients -------------------------------------------------------------------------------------------------------------
ad <- A$age_dist; sx <- A$sex_split
pc("age_u40", ad$pct[ad$ageband == "<40"]); pc("age_75", ad$pct[ad$ageband == "75+"])
pc("age_55_74", sum(ad$pct[ad$ageband %in% c("55-64", "65-74")])); pc("age_65plus", sum(ad$pct[ad$ageband %in% c("65-74", "75+")]))
pc("female_pct", sx$pct[sx$sex_lab == "Perempuan"])
dec("repr_male", A$repr_sex$repr[A$repr_sex$sex_lab == "Laki-laki"], 2); dec("repr_female", A$repr_sex$repr[A$repr_sex$sex_lab == "Perempuan"], 2)
pc("gp_female", A$repr_sex$genpop_pct[A$repr_sex$sex_lab == "Perempuan"])
ya <- A$year_age; ya$ab <- as.character(ya$ageband)
pc("age75_2017", 100 * ya$wt[ya$yr == 2017 & ya$ab == "75+"] / sum(ya$wt[ya$yr == 2017])); pc("age75_2024", 100 * ya$wt[ya$yr == 2024 & ya$ab == "75+"] / sum(ya$wt[ya$yr == 2024]))
ss <- A$subtype_split
pc("sub_sys", ss$pct[grepl("I50.0", ss$type, fixed = TRUE)]); pc("sub_unsp", ss$pct[grepl("I50.9", ss$type, fixed = TRUE)])
pc("sub_htn", ss$pct[grepl("I11/I13", ss$type, fixed = TRUE)]); pc("sub_dia", ss$pct[grepl("I50.1", ss$type, fixed = TRUE)])
.grp <- function(d) c(p65 = 100 * sum(d$w[d$ageband %in% c("65-74", "75+")]) / sum(d$w), pbi = 100 * sum(d$w[grepl("^PBI", d$pbi)]) / sum(d$w))
g_all <- .grp(PT); g_adm <- .grp(PT[PT$any_ri, ]); g_out <- .grp(PT[!PT$any_ri, ])
pc("pbi_pat", g_all["pbi"]); pc("pbi_pop", 100 * sum(A$equity_seg$wt[grepl("^PBI", A$equity_seg$pbi)]) / sum(A$equity_seg$wt))
pc("t1_65_adm", g_adm["p65"]); pc("t1_pbi_adm", g_adm["pbi"]); pc("t1_65_out", g_out["p65"]); pc("t1_pbi_out", g_out["pbi"])
pc("class3", 100 * sum(PT$w[PT$kelas_lab == "Kelas III"]) / sum(PT$w[PT$kelas_lab != "Tidak diketahui"]))
gi <- A$geo_island; si <- A$served_island; mem_tot <- sum(si$memb)
pc("isl_java", gi$pct[gi$island == "Jawa"]); pc("isl_mp", gi$pct[gi$island == "Maluku-Papua"])
pc("pop_java", 100 * si$memb[si$island == "Jawa"] / mem_tot); pc("pop_mp", 100 * si$memb[si$island == "Maluku-Papua"] / mem_tot)
gp <- A$geo_prov
pc("prov_top3", sum(gp$pct[gp$prov_name %in% c("Jawa Barat", "Jawa Tengah", "Jawa Timur")]))

# ---- RQ3: way into hospital ------------------------------------------------------------------------------------------------------------
cnt0("n_fktp_hf", A$fktp_note$n); cnt0("n_fktp_card", A$fktp_cardiac$n); fold("fktp_ratio", A$fktp_cardiac$n, A$fktp_note$n, 1)
pc("cov_out", A$coverage$pct[A$coverage$grpc == "Hanya rawat jalan FKRTL"]); pc("cov_inp", A$coverage$pct[A$coverage$grpc == "Pernah rawat inap"])
rt <- A$referrer_type
pc("ref_hosp", rt$pct[rt$perujuk == "Rumah Sakit"]); pc("ref_puskesmas", rt$pct[rt$perujuk == "Puskesmas"])
rg <- A$referral_geo
cnt0("ref_geo_n", rg$tot); pc("cross_share", 100 * (rg$cross_kab + rg$cross_prov) / rg$tot); pc("cross_prov_share", 100 * rg$cross_prov / rg$tot)
pc("mf_same_kab", A$mf_geo$same_kab); pc("mf_same_prov", A$mf_geo$same_prov)
bf <- O$before
bfy <- bf[bf$group == "All patients" & bf$year %in% as.character(2017:2023), ]
rng("before_any30", min(bfy$any30), max(bfy$any30)); rng("before_ref7", min(bfy$ref7), max(bfy$ref7))
pc("before_365_2017", bf$any365[bf$group == "All patients" & bf$year == "2017"]); pc("before_365_2023", bf$any365[bf$group == "All patients" & bf$year == "2023"])
cnt0("path_n", PDV("all", "All patients", "A")[1] * 0 + P$path_dist$n_group[1])
pc("path_A", PDV("all", "All patients", "A")[1]); pc("path_B", PDV("all", "All patients", "B")[1]); pc("path_C", PDV("all", "All patients", "C")[1])
pc("path_D", PDV("all", "All patients", "D")[1]); pc("path_E", PDV("all", "All patients", "E")[1]); pc("path_managed", PDV("all", "All patients", "CF")[1])
pc("path_routine", PSm$routine_pct, 1)
cnt0("path_left", P$path_steps$n[2] - P$path_steps$n[3])
pc("path_A_m30", POv("A", "mort30")[1]); pc("path_C_m30", POv("C", "mort30")[1])
fsum <- O$flow_summary
pc("flow_h_first", 100 - fsum$pc_first); pc("flow_ref0", fsum$ref0_of_pc); pc("flow_back", fsum$back_of_hosp); pc("flow_none", fsum$none_of_hosp)

# ---- RQ4: care in primary care and hospital, other conditions -------------------------------------------------------------------------
cl <- A$care_level; cy <- A$care_year
pc("rj_share", 100 * cl$wt[cl$lvl == "RJ"] / sum(cl$wt)); pc("ri_share", 100 * cl$wt[cl$lvl == "RI"] / sum(cl$wt))
fold("rj_fold", cy$wt[cy$yr == 2024 & cy$lvl == "RJ"], cy$wt[cy$yr == 2017 & cy$lvl == "RJ"], 2)
fold("ri_fold", cy$wt[cy$yr == 2024 & cy$lvl == "RI"], cy$wt[cy$yr == 2017 & cy$lvl == "RI"], 2)
sv <- A$sev_fkl23
pc("sev_mild", 100 * sv$wt[grepl("Ringan", sv$severity)] / sum(sv$wt)); pc("sev_mod", 100 * sv$wt[grepl("Sedang", sv$severity)] / sum(sv$wt)); pc("sev_sev", 100 * sv$wt[grepl("Berat", sv$severity)] / sum(sv$wt))
dec("los_med", A$los_overall$median_los, 0); dec("los_mean", A$los_overall$mean_los, 1)
dec("los_17", yv(A$los_year, 2017, "mean_los"), 1); dec("los_24", yv(A$los_year, 2024, "mean_los"), 1)
kr <- A$kelas_rs; ow <- A$ownership
pc("cls_A", 100 * kr$wt[kr$kelas_rs == "RS Kelas A"] / sum(kr$wt)); pc("cls_B", 100 * kr$wt[kr$kelas_rs == "RS Kelas B"] / sum(kr$wt))
pc("cls_C", 100 * kr$wt[kr$kelas_rs == "RS Kelas C"] / sum(kr$wt)); pc("cls_D", 100 * kr$wt[kr$kelas_rs == "RS Kelas D"] / sum(kr$wt))
pc("own_pub", 100 * ow$wt[ow$owner == "Publik"] / sum(ow$wt)); pc("own_priv", 100 * ow$wt[ow$owner == "Swasta"] / sum(ow$wt))
cm <- A$comorbid
pc("co_ht", cm$pct[grepl("^Hipertensi", cm$komorbid)]); pc("co_ihd", cm$pct[grepl("^Penyakit Jantung Iskemik", cm$komorbid)]); pc("co_dm", cm$pct[grepl("^Diabetes", cm$komorbid)])
pc("co_copd", cm$pct[grepl("^PPOK", cm$komorbid)]); pc("co_ckd", cm$pct[grepl("^Penyakit Ginjal", cm$komorbid)]); pc("co_dys", cm$pct[grepl("^Dislipidemia", cm$komorbid)])
pc("co_stroke", cm$pct[grepl("^Stroke", cm$komorbid)]); pc("co_af", cm$pct[grepl("^Fibrilasi", cm$komorbid)])
cc <- A$comorbid_count; pc("cc_0", cc$pct[cc$n_komorbid == "0"]); pc("cc_3plus", cc$pct[cc$n_komorbid == "3+"])
cs <- A$cascade
pc("casc_op", cs$pct[grepl("^Pernah kontak", cs$step)]); pc("casc_sust", cs$pct[grepl("berkelanjutan", cs$step)])
pc("casc_adm", cs$pct[grepl("^Pernah rawat inap", cs$step)]); pc("casc_rep", cs$pct[grepl("^Rawat inap berulang", cs$step)])
pc("rj_0", A$rj_intensity$pct[A$rj_intensity$rjband == "0"]); pc("rj_6", A$rj_intensity$pct[A$rj_intensity$rjband == "6+"])
pc("ri_1", A$ri_intensity$pct[A$ri_intensity$riband == "1"]); pc("ri_4", A$ri_intensity$pct[A$ri_intensity$riband == "4+"])
cnt0("icu_n", A$proc_overall$icu); cnt0("cath_n", A$proc_overall$cath); cnt0("dev_n", A$proc_overall$device); pc("sev_pkg", A$proc_overall$severe_pct, 1)
pc("cfr_icu", A$cfr_icu$cfr_pct[grepl("^Dengan", A$cfr_icu$grp)], 1); pc("cfr_noicu", A$cfr_icu$cfr_pct[grepl("^Tanpa", A$cfr_icu$grp)], 1)

# ---- RQ5: after the admission ----------------------------------------------------------------------------------------------------------
pc("cfr_all", A$cfr_overall$cfr_pct, 2); cnt0("cfr_deaths", A$cfr_overall$deaths); pc("m30_all", A$mort30$m30_pct, 2)
ca <- A$cfr_age
pc("cfr_u40", ca$cfr_pct[ca$ageband == "<40"], 2); pc("cfr_4054", ca$cfr_pct[ca$ageband == "40-54"], 2); pc("cfr_5564", ca$cfr_pct[ca$ageband == "55-64"], 2)
pc("cfr_6574", ca$cfr_pct[ca$ageband == "65-74"], 2); pc("cfr_75", ca$cfr_pct[ca$ageband == "75+"], 2)
cv <- A$cfr_sev
pc("cfr_sev_mild", cv$cfr_pct[grepl("Ringan", cv$severity)], 2); pc("cfr_sev_mod", cv$cfr_pct[grepl("Sedang", cv$severity)], 2); pc("cfr_sev_sev", cv$cfr_pct[grepl("Berat", cv$severity)], 2)
pc("cfr_f", A$cfr_sex$cfr_pct[A$cfr_sex$sex_lab == "Perempuan"], 2); pc("cfr_m", A$cfr_sex$cfr_pct[A$cfr_sex$sex_lab == "Laki-laki"], 2)
pc("cfr_dia", A$cfr_type$cfr_pct[grepl("I50.1", A$cfr_type$type, fixed = TRUE)], 2)
pc("cfr_2017", yv(A$cfr_year, 2017, "cfr_pct"), 2); pc("cfr_2024", yv(A$cfr_year, 2024, "cfr_pct"), 2)
ay <- O$adm_year
pc("adm_m30_2017", ay$died30[ay$year == 2017 & ay$type == "All admissions"], 1); pc("adm_m30_2024", ay$died30[ay$year == 2024 & ay$type == "All admissions"], 1)
at <- O$adm_trend; ar <- at[at$outcome == "died30" & at$type == "Repeat admission", ]
pc("adm_rep_fall", 100 * (1 - ar$or_per_year), 0); orci2("adm_rep_or", ar$or_per_year, ar$lo, ar$hi)
KM <- O$km
pc("km0", 100 * KM$S[KM$time == 0]); pc("km1", 100 * KM$S[KM$time == 1]); pc("km6", 100 * KM$S[KM$time == 6])
pc("k_died_index", OA$died_year0)
ky <- O$km_year[O$km_year$time == 1, ]
pc("km1_min", 100 * min(ky$S)); pc("km1_max", 100 * max(ky$S))
hr <- O$hr; hra <- hr[hr$model == "All cohorts, 2016-2023", ]; hrb <- hr[hr$model == "Cohorts 2018-2023", ]
hrx <- function(d, var, grp = NULL) { r <- if (is.null(grp)) d[d$variable == var, ] else d[d$variable == var & d$group == grp, ]; r[1, ] }
h <- hrx(hra, "Age", "75 and over"); orci2("hr_75", h$hr, h$lo, h$hi)
h <- hrx(hra, "Membership segment", "Informal self-paying"); orci2("hr_pbpu", h$hr, h$lo, h$hi)
h <- hrx(hra, "Year of discharge"); orci2("hr_year", h$hr, h$lo, h$hi)
h <- hrx(hra, "Sex", "Female"); orci2("hr_f", h$hr, h$lo, h$hi)
h <- hrx(hrb, "Year of discharge"); orci2("hr_year_1823", h$hr, h$lo, h$hi)
pc("re30", OA$re30); pc("re365", RS("all", "All patients", "re365")[1]); pc("re90_same", OA$re90_same)
pc("readmit_ep30", A$readmit$readmit30_pct, 1); pc("readmit_ep90", A$readmit$readmit90_pct, 1)
pc("fu_any", FS("all", "All patients", "op_any")[1]); pc("fu_hosp_only", FS("all", "All patients", "hosp_only")[1]); pc("fu_both", FS("all", "All patients", "both")[1])
pc("fu_fktp_only", FS("all", "All patients", "fktp_only")[1]); pc("fu_none", FS("all", "All patients", "none")[1])
pc("back_hosp30", bk("hosp_op", 30)); pc("back_cm30", bk("fktp_cm", 30))
mk <- O$markov
mkv <- function(f, t) mk$pct[mk$from == f & mk$to == t]
pc("mk_ip_op", mkv("Hospital admission", "Hospital outpatient")); pc("mk_ip_pc", mkv("Hospital admission", "Primary care")); pc("mk_ip_ip", mkv("Hospital admission", "Hospital admission"))
pc("mk_ip_none", mkv("Hospital admission", "No contact within 90 days")); pc("mk_op_op", mkv("Hospital outpatient", "Hospital outpatient")); pc("mk_op_pc", mkv("Hospital outpatient", "Primary care"))
yc <- O$year_ci; tt <- O$trend_test
pc("y_m30_min", min(yc$mort30[yc$year >= 2017])); pc("y_m30_max", max(yc$mort30[yc$year >= 2017]))
pc("y_re30_2017", yc$re30[yc$year == 2017]); pc("y_re30_2023", yc$re30[yc$year == 2023])
pc("y_surv_2017", yc$surv1[yc$year == 2017]); pc("y_surv_2023", yc$surv1[yc$year == 2023])
dec("y_los_2017", yc$los_mean[yc$year == 2017], 1); dec("y_los_2023", yc$los_mean[yc$year == 2023], 1)
orci("or_m30", tt$or_per_year[tt$outcome == "mort30"], tt$lo[tt$outcome == "mort30"], tt$hi[tt$outcome == "mort30"])
orci("or_re30", tt$or_per_year[tt$outcome == "re30"], tt$lo[tt$outcome == "re30"], tt$hi[tt$outcome == "re30"])

# ---- RQ6: spending ----------------------------------------------------------------------------------------------------------------------
cyr <- A$cost_year
fold("cost_fold", yv(cyr, 2024, "total_bil_idr"), yv(cyr, 2017, "total_bil_idr"), 2)
dec("cost24_in_bil", yv(cyr, 2024, "insample_bil_idr"), 1)
dec("cost_mean17", yv(cyr, 2017, "mean_cost") / 1e6, 2); dec("cost_mean24", yv(cyr, 2024, "mean_cost") / 1e6, 2)
cs_ <- A$cost_setting
pc("cost_inp_share", 100 * cs_$total_bil[cs_$setting == "Rawat Inap"] / sum(cs_$total_bil))
dec("cost_inp_mean", cs_$mean_cost[cs_$setting == "Rawat Inap"] / 1e6, 2); dec("cost_out_mean", cs_$mean_cost[cs_$setting == "Rawat Jalan"] / 1e3, 0)
ci_ <- A$cost_icu
dec("cost_icu_mean", ci_$mean_cost[grepl("^Dengan", ci_$grp)] / 1e6, 1); dec("cost_noicu_mean", ci_$mean_cost[grepl("^Tanpa", ci_$grp)] / 1e6, 1)
cg <- A$cost_age
dec("cost_age_u40", cg$mean_cost[cg$ageband == "<40"] / 1e6, 2); dec("cost_age_6574", cg$mean_cost[cg$ageband == "65-74"] / 1e6, 2)
cj <- A$cost_island; pc("cost_java", 100 * cj$total_bil[cj$island == "Jawa"] / sum(cj$total_bil))
cb <- A$cbg_top
cnt0("cbg1_n", cb$n[cb$cbg == "PENYAKIT KRONIS KECIL LAIN-LAIN"]); dec("cbg1_mean_k", cb$mean_cost[cb$cbg == "PENYAKIT KRONIS KECIL LAIN-LAIN"] / 1e3, 1)
cnt0("cbg_mild_n", cb$n[cb$cbg == "KEGAGALAN JANTUNG RINGAN"]); dec("cbg_mild_mean", cb$mean_cost[cb$cbg == "KEGAGALAN JANTUNG RINGAN"] / 1e6, 2)
cnt0("cbg_mod_n", cb$n[cb$cbg == "KEGAGALAN JANTUNG SEDANG"]); dec("cbg_mod_mean", cb$mean_cost[cb$cbg == "KEGAGALAN JANTUNG SEDANG"] / 1e6, 2)
pr <- A$pareto; for (p in c(1, 5, 10, 20)) pc(paste0("par", p), pr$spend_share[pr$top_pct == p])
dec("vhc_p99", A$vhc$p99 / 1e6, 1)

# ---- RQ7: equality ----------------------------------------------------------------------------------------------------------------------
es <- A$equity_seg
dec("seg_nonworker", es$per100k[es$segmen == "Bukan Pekerja"], 1); dec("seg_pbpu", es$per100k[es$segmen == "PBPU (Mandiri)"], 1); dec("seg_apbn", es$per100k[es$segmen == "PBI APBN"], 1)
dec("seg_ppu", es$per100k[es$segmen == "PPU"], 1); dec("seg_apbd", es$per100k[es$segmen == "PBI APBD"], 1)
dec("is_java", si$per100k[si$island == "Jawa"], 1); dec("is_sum", si$per100k[si$island == "Sumatera"], 1); dec("is_kal", si$per100k[si$island == "Kalimantan"], 1)
dec("is_bn", si$per100k[si$island == "Bali-Nusra"], 1); dec("is_sul", si$per100k[si$island == "Sulawesi"], 1); dec("is_mp", si$per100k[si$island == "Maluku-Papua"], 1)
fold("is_fold", si$per100k[si$island == "Jawa"], si$per100k[si$island == "Maluku-Papua"], 1)
sprv <- A$served_prov[!is.na(A$served_prov$prov_name) & A$served_prov$prov_name != "Tidak diketahui" & A$served_prov$wt > 0, ]
dec("sp_min", min(sprv$per100k), 0); num("sp_min_name", NA, sprv$prov_name[which.min(sprv$per100k)])
dec("sp_max", max(sprv$per100k), 0); num("sp_max_name", NA, sprv$prov_name[which.max(sprv$per100k)])
sa <- A$served_age; dec("age_rate_6574", sa$per100k[sa$ageband == "65-74"], 0); dec("age_rate_75", sa$per100k[sa$ageband == "75+"], 0)
dec("icl_pbpu", ICL$r_pbpu, 1); dec("icl_pbi", mean(ES$per_1000[grepl("^PBI", ES$pbi)]), 1); dec("icl_ratio", ICL$icl_pbpu, 2); dec("icl_agg", ICL$icl_aggregate, 2)
.ct <- table(PT$seg_lab, PT$any_ri); .chi <- suppressWarnings(chisq.test(.ct, correct = FALSE))
dec("ses_chi", as.numeric(.chi$statistic), 0); cnt0("ses_df", as.numeric(.chi$parameter)); dec("ses_v", sqrt(as.numeric(.chi$statistic) / (sum(.ct) * (min(dim(.ct)) - 1))), 3)
.sg <- do.call(rbind, lapply(split(PT, PT$seg_lab), function(d) data.frame(pct = 100 * sum(d$w[d$any_ri]) / sum(d$w))))
pc("ses_min", min(.sg$pct)); pc("ses_max", max(.sg$pct))
.seg_inp <- do.call(rbind, lapply(split(PT, PT$seg_lab), function(d) data.frame(segmen = d$seg_lab[1], r_inp = sum(d$w[d$any_ri]) / sum(d$w))))
.cij <- merge(ES[, c("segmen", "wt", "prop")], .seg_inp, by = "segmen")
dec("ci_served", arc_ci(.cij$segmen, .cij$wt, .cij$prop, index = "kakwani")$CI, 3); dec("ci_inp", arc_ci(.cij$segmen, .cij$wt, .cij$r_inp, index = "kakwani")$CI, 3)
dsr <- sprv; dsr$per_1000 <- dsr$served_wt / dsr$wt * 1000; dsr <- dsr[dsr$served_wt > 0, ]; dsr <- dsr[order(dsr$per_1000), ]
dec("desert_min", dsr$per_1000[1], 1); num("desert_min_name", NA, dsr$prov_name[1]); dec("desert_12th", dsr$per_1000[12], 1); fold("desert_fold", max(dsr$per_1000), dsr$per_1000[1], 1)
ip <- O$inc_pooled
ipv <- function(dim, g, m = "per100k") ip[[m]][ip$dimension == dim & ip$group == g]
dec("adm_non", ipv("segment", "Non-worker"), 0); dec("adm_inf", ipv("segment", "Informal self-paying"), 0); dec("adm_cen", ipv("segment", "Subsidised, central"), 0); dec("adm_for", ipv("segment", "Formal-sector employee"), 0)
dec("std_inf", ipv("segment", "Informal self-paying", "per100k_agestd"), 0); dec("std_non", ipv("segment", "Non-worker", "per100k_agestd"), 0)
dec("std_for", ipv("segment", "Formal-sector employee", "per100k_agestd"), 0); dec("std_cen", ipv("segment", "Subsidised, central", "per100k_agestd"), 0)
amx <- O$age_mix; pc("non_65plus", amx$pct_65plus[amx$group == "Non-worker"], 1)
dec("adm_age_6574", ipv("age", "65 to 74"), 0); dec("adm_age_75", ipv("age", "75 and over"), 0); dec("adm_male", ipv("sex", "Male"), 0); dec("adm_female", ipv("sex", "Female"), 0)
bg <- O$back_group
pc("bk_hosp_inf", bg$hosp_op_30[bg$group == "Informal self-paying"]); pc("bk_hosp_cen", bg$hosp_op_30[bg$group == "Subsidised, central"])
pc("bk_pc_isl_min", min(bg$fktp_any_30[bg$dimension == "island"]), 1); pc("bk_pc_isl_max", max(bg$fktp_any_30[bg$dimension == "island"]), 1)
pc("m30_cen", OV("segment", "Subsidised, central", "mort30")); pc("m30_for", OV("segment", "Formal-sector employee", "mort30"))
ms <- O$mort_std
pc("m30s_cen", ms$mort30_agestd[ms$group == "Subsidised, central"]); pc("m30s_for", ms$mort30_agestd[ms$group == "Formal-sector employee"])
pc("surv1_inf", OV("segment", "Informal self-paying", "surv1")); pc("surv1_cen", OV("segment", "Subsidised, central", "surv1"))
dg <- O$death_record_group; dgs <- dg[dg$dimension == "segment", ]
pc("dr_cen", dgs$death_year_recorded_pct[dgs$group == "Subsidised, central"]); pc("dr_oth_min", min(dgs$death_year_recorded_pct[dgs$group != "Subsidised, central"])); pc("dr_oth_max", max(dgs$death_year_recorded_pct[dgs$group != "Subsidised, central"]))
pc("m30_f", OV("sex", "Female", "mort30")); pc("m30_m", OV("sex", "Male", "mort30"))
osi <- OS[OS$dimension == "island" & OS$year == "all", ]; pc("isl_m30_min", min(osi$mort30)); pc("isl_m30_max", max(osi$mort30))
ist <- O$inc_std_year
.gap <- function(y) { r <- ist[ist$year == y, ][1, ]; sprintf("%.1f (%.1f to %.1f)", r$gap_agestd, r$gap_agestd_lo, r$gap_agestd_hi) }
num("gap_2017", NA, .gap(2017)); num("gap_2023", NA, .gap(2023))
dec("gap_crude_min", min(ist$gap_crude), 1); dec("gap_crude_max", max(ist$gap_crude), 1)

# ---- RQ8: comparison with other conditions ----------------------------------------------------------------------------------------------
cx <- A$cardiac_context
cnt0("ctx_hf", cx$raw[cx$icd3 == "I50"]); cnt0("ctx_i11", cx$raw[cx$icd3 == "I11"]); cnt0("ctx_i25", cx$raw[cx$icd3 == "I25"])
kmc <- P_KM[P_KM$group %in% names(CND), ]; kmc6 <- kmc[kmc$time == max(kmc$time), ]
pc("cond_surv_min", 100 * min(kmc6$S)); pc("cond_surv_max", 100 * max(kmc6$S))
pe <- P_ENG[P_ENG$dimension == "all" & P_ENG$year == "all" & P_ENG$condition %in% names(CND), ]
pc("cond_m30_min", min(pe$mort30)); pc("cond_m30_max", max(pe$mort30)); pc("cond_re30_min", min(pe$re30)); pc("cond_re30_max", max(pe$re30))
pc("m30_first", OA$mort30); pc("re30_first", OA$re30)

})
