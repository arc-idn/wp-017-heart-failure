# Step 23. Helpers of the chapters on outcomes (Pillars J to M): readers of lists O, P and FU, the published comparison inputs, interval formats and the colour
# sets of the groups. The code is that of the earlier editions. Reads lists O, P and FU (R/21_load.R) and data/published_inputs/; writes nothing.
# ---- Pillars J to M: outcomes, patient flow and equity after a first heart-failure admission ----
# O comes from R/03_outcomes.R (sourced in the load chunk). Every number in these four pillars is read
# from O, or, for the comparison with other conditions, from the published inputs in
# data/published_inputs/ (see PROVENANCE.md there). The deck reads the same files.
OS <- O$strata
OA <- OS[OS$dimension == "all" & OS$year == "all", ]
OV <- function(dim, grp, m, yr = "all") OS[[m]][OS$dimension == dim & OS$group == grp & OS$year == yr]
KM <- O$km
S_at <- function(t) 100 * KM$S[KM$time == t]
pubr <- function(f) read.csv(file.path("data", "published_inputs", f), stringsAsFactors = FALSE, check.names = FALSE)
P_KM <- pubr("ncd_e_20_c09_survival.csv")
P_ENG <- pubr("cv_engine_cv_outcomes_strata.csv")
P_FLOW <- pubr("ncd_e_20_c07b_flow_condition.csv")
CND <- c(ht = "High blood pressure", ihd = "Coronary heart disease", ami = "Heart attack", hf = "Heart failure", stroke = "Stroke")
FAM <- c(ht = "High blood pressure", ihd = "Coronary heart disease", hf = "Heart failure", cv = "Stroke and cerebrovascular")
SEGLAB <- c("Formal-sector employee", "Informal self-paying", "Non-worker", "Subsidised, central", "Subsidised, regional")
SEGC <- c("Formal-sector employee" = NAVY, "Informal self-paying" = AMBER, "Non-worker" = ORANGE,
          "Subsidised, central" = "#475569", "Subsidised, regional" = "#94A3B8")
AGE5 <- c("18 to 39", "40 to 54", "55 to 64", "65 to 74", "75 and over")
OCAP <- paste("Source: BPJS Kesehatan Sample Data 2015-2024, regular sample (~1% of households), claims and membership file",
              "| adults with a first admission for heart failure (admission diagnosis I50, I11.0, I13.0 or I13.2), discharged 2016-2023",
              "| weighted by PSTV15")
oc <- function(...) paste0(OCAP, ". ", ...)   # one line: arc_wrap_labels() wraps it to the figure width
# patchwork figures are not wrapped by arc_wrap_labels(); wrp() wraps their title and caption by hand
wrp <- function(x, n) paste(strwrap(x, n), collapse = "\n")
yr_ci <- O$year_ci
tt <- O$trend_test
bk <- function(o, t) O$back$cum[O$back$outcome == o & O$back$time == t]
fsum <- O$flow_summary
bf <- O$before
ip <- O$inc_pooled
ipv <- function(dim, g, m = "per100k") ip[[m]][ip$dimension == dim & ip$group == g]
ms <- O$mort_std
amx <- O$age_mix
ist <- O$inc_std_year
# a share as text with one decimal and the per cent sign, as elsewhere in the report
p1 <- function(x) pc1(x)
# a value with its 95% confidence interval: "11.4 (10.3 to 12.6)"; NA interval prints the value alone
cit <- function(v, lo, hi, d = 1) ifelse(is.na(lo) | is.na(hi), formatC(v, format = "f", digits = d, big.mark = ","),
                                          sprintf("%s (%s to %s)", formatC(v, format = "f", digits = d, big.mark = ","),
                                                  formatC(lo, format = "f", digits = d, big.mark = ","),
                                                  formatC(hi, format = "f", digits = d, big.mark = ",")))
CIN <- "95% confidence intervals from the survey design, weighted."
# the same in running text, per cent sign on the value: "70.7% (68.8 to 72.4)"
citp <- function(v, lo, hi, d = 1) sprintf("%s%% (95%% CI %s to %s)", formatC(v, format = "f", digits = d),
                                           formatC(lo, format = "f", digits = d), formatC(hi, format = "f", digits = d))
# ratio of two rates with a delta-method 95% interval from their intervals (standard error = width / 3.92)
lr <- function(v1, lo1, hi1, v2, lo2, hi2) {
  se <- sqrt(((hi1 - lo1) / 3.92 / v1)^2 + ((hi2 - lo2) / 3.92 / v2)^2)
  c(v1 / v2, v1 / v2 * exp(-1.96 * se), v1 / v2 * exp(1.96 * se))
}
# (value, lo, hi) of outpatient follow-up (FU$fu_strata) or readmission (FU$ra_strata), R/12_followup.R
FS <- function(dim, group, m, year = "all", src = FU$fu_strata) {
  r <- src[src$dimension == dim & src$group == group & src$year == as.character(year) & src$measure == m, ]
  if (!nrow(r)) c(NA_real_, NA_real_, NA_real_) else c(r$pct, r$lo, r$hi)
}
RS <- function(dim, group, m, year = "all") FS(dim, group, m, year, FU$ra_strata)
ct3 <- function(x) citp(x[1], x[2], x[3])        # "70.7% (95% CI 68.8 to 72.4)" from c(value, lo, hi)
# the blocks of the group figures, and a group's label as printed
BLK <- c(all = "All patients", year = "Year of discharge", segment = "Membership segment", age = "Age band", island = "Island group")
glab <- function(dim, g) {
  m <- c("Subsidised, central" = "Centrally subsidised", "Subsidised, regional" = "Regionally subsidised")
  unname(ifelse(dim == "segment" & g %in% names(m), m[g], g))
}

# The six pathways of ARC's ambulatory-care-sensitive-condition analysis (HFN-C-01, Section4_Failure_Pathway.qmd),
# applied to the primary care of the year before each first heart-failure admission (R/11_pathway.R, list P).
PDV <- function(dim, group, code) { r <- P$path_dist[P$path_dist$dimension == dim & P$path_dist$group == group & P$path_dist$code == code, ]
  if (nrow(r) == 0) c(NA, NA, NA) else c(r$pct, r$lo, r$hi) }
POv <- function(code, m) { r <- P$path_outcome[P$path_outcome$code == code, ]; c(r[[m]], r[[paste0(m, "_lo")]], r[[paste0(m, "_hi")]]) }
PSm <- P$path_summary
PCOL <- c(A = "#475569", B = "#94A3B8", C = NAVY, D = "#4A7BB0", E = "#7B8BA1", F = "#CBD5E1")
PLAB <- c(A = "A. No primary care in the year", B = "B. Primary care, risk not recorded",
          C = "C. Risk managed, last control within 90 days", D = "D. Risk managed, control lapsed",
          E = "E. Referred by primary care", F = "F. Other closure")
CAPPW <- paste("Source: BPJS Kesehatan Sample Data 2015-2024, regular sample (~1% of households) | adults with a first heart-failure",
               "admission (admission diagnosis I50, I11.0, I13.0 or I13.2) arriving in 2018 to 2023, active members in the year before,",
               "and their primary-care records 1 to 365 days before the admission | weighted by PSTV15")
