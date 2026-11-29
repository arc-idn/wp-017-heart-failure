## ============================================================================
## NCD-E-06  STEP 3: OUTCOMES, PATIENT FLOW AND EQUITY (analysis/data/ -> list O)
##
## Reads only files in analysis/data/ (00_extract.R and 00b_extract_outcomes.R)
## and builds, for adults with a FIRST heart-failure admission:
##   O$strata    30-day in-hospital death, death in the discharge year, one-year
##               survival, readmission (30 days any cause, 90 days heart failure),
##               the referral field, length of stay; all patients and by sex, age
##               band, membership segment and island group, pooled and by year
##   O$km        Kaplan-Meier survival by year since the discharge year, 95% band
##   O$km_group  one-year survival curve points by group (for the equity chapter)
##   O$inc       first admissions per 100,000 adult members, by group and year
##   O$gap       the highest group over the lowest, by year
##   O$back      days to the first contact after a live discharge, by place of care
##   O$flow_*    where heart-failure patients are first seen and what follows
##   O$def       the same headline outcomes under the report's wider definition
## and writes each as outputs/outcomes/<name>.csv, which the deck reads.
##
## Sourced by the report after 01_clean.R and 02_tables.R; can also be run on its
## own:  source("R/03_outcomes.R")  with analysis/ as the working directory.
##
## The rules are the ones shared with NCD-E-20 (analysis/c09_survival_referral.py,
## c07b_patient_flow.py) and with the cardiovascular outcome engine used for the
## heart-attack, stroke and hypertension cards (c11_cv_outcomes_equity.py), written
## again here in R so that this work re-runs from its own folder. Where this file
## departs from them it says so beside the code.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(survey); library(survival) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"
if (!exists("is_hf_claim")) source(file.path(dirname(DATA), "R", "01_clean.R"), local = TRUE)
OUTO <- file.path(dirname(DATA), "outputs", "outcomes")
dir.create(OUTO, showWarnings = FALSE, recursive = TRUE)

## ---- 1. DECISIONS -------------------------------------------------------------

# Heart-failure ADMISSION: heart failure is the admission diagnosis, FKL15A (3 characters) or FKL16
# (the full code), I50, I11.0, I13.0 or I13.2. This is the convention of heart-failure outcome
# measures (an admission FOR heart failure) and the rule NCD-E-20 and the cardiovascular cards use,
# so the five conditions compare on one rule. It is narrower than the served-patient definition of
# chapters A to I (01_clean.R), which also counts heart failure written as a secondary diagnosis;
# section 9 repeats the headline outcomes under that wider definition.
HF_CODES <- c("I50", "I110", "I130", "I132")
# A code test as the SQL engines do it: upper case, dots removed, a prefix match, no trimming.
norm <- function(x) toupper(gsub(".", "", ifelse(is.na(x), "", x), fixed = TRUE))
has_prefix <- function(x, codes) grepl(paste0("^(", paste(codes, collapse = "|"), ")"), norm(x))

COHORT_YEARS <- 2016:2023     # discharge years of the index admission; 2015 is the look-back
FOLLOW_END <- 2024            # the last year of the records
MIN_N <- 30                   # a cell built on fewer sampled patients is not reported
LOS_MAX <- 365                # an admission longer than this is a record error

SEG <- c(`1` = "Non-worker", `2` = "Subsidised, central", `3` = "Subsidised, regional",
         `4` = "Informal self-paying", `5` = "Formal-sector employee")
AGE_BANDS <- c("18 to 39", "40 to 54", "55 to 64", "65 to 74", "75 and over")
age_band5 <- function(a) as.character(cut(a, c(17, 39, 54, 64, 74, Inf), labels = AGE_BANDS))
DEN_BAND <- c(`18-39` = "18 to 39", `40-54` = "40 to 54", `55-64` = "55 to 64", `65-74` = "65 to 74", `75+` = "75 and over")
island_of <- function(p) case_when(p >= 11 & p <= 21 ~ "Sumatra", p >= 31 & p <= 36 ~ "Java",
                                   p >= 51 & p <= 53 ~ "Bali and Nusa Tenggara", p >= 61 & p <= 65 ~ "Kalimantan",
                                   p >= 71 & p <= 76 ~ "Sulawesi", p >= 81 & p <= 82 ~ "Maluku",
                                   p >= 91 & p <= 96 ~ "Papua", TRUE ~ NA_character_)
# Primary-care visit recording a cardiometabolic condition (c09's list, for the return to care).
CM_BACK <- c("E10", "E11", "E12", "E13", "E14", "G45", "I10", "I11", "I110", "I12", "I13", "I130", "I132", "I15",
             "I20", "I21", "I22", "I23", "I24", "I25", "I50", "I60", "I61", "I62", "I63", "I64", "I69", "N18")
# The six condition groups of the patient-flow analysis (c07b, cardiometabolic.yaml c2-2026-09-12).
FLOW_GROUPS <- list(ht = c("I10", "I11", "I12", "I13", "I14", "I15"), dm = c("E10", "E11", "E12", "E13", "E14"),
                    ihd = c("I20", "I21", "I22", "I23", "I24", "I25"), hf = HF_CODES,
                    cv = c("I60", "I61", "I62", "I63", "I64", "G45", "I69"), ckd = "N18")
FLOW_ENTRY <- c(2021, 2022); FLOW_WINDOW <- 730; FLOW_ROUTINE <- 6

wmean <- function(x, w) sum(x * w) / sum(w)
any_or <- function(x) { x <- x[!is.na(x)]; if (length(x)) any(x) else NA }     # SQL bool_or
all_or <- function(x) { x <- x[!is.na(x)]; if (length(x)) all(x) else NA }     # SQL bool_and
f_ <- function(x) !is.na(x) & x                                                 # NA counts as FALSE
yr <- function(d) as.integer(format(d, "%Y"))

## ---- 95% CONFIDENCE INTERVALS (one method on the four cardiovascular cards) -----------------
# Survey design on the sampled patients: ids = ~1, weights = the membership weight.
#   shares            svyciprop, logit (a share of exactly 0 or 100% uses the beta method, where the
#                     logit is undefined)
#   admission rates   the svyratio linearisation, patients over members, both weighted; the members are
#                     held as sums by group (n, sum of w, sum of w squared), so the svyratio variance is
#                     computed from those sums (identical to svyratio on member rows)
#   Kaplan-Meier      weighted survfit, log-log intervals, the weights scaled to the sample size (with
#                     non-integer weights survfit uses the robust, infinitesimal-jackknife variance)
#   standardised      the sum of the squared standard weights times each band's variance
#   gap ratios        delta method on the log ratio of two independent groups
ci_prop <- function(x, w) {
  ok <- !is.na(x); x <- as.numeric(x[ok]); w <- w[ok]
  if (length(x) < 2) return(c(NA_real_, NA_real_, NA_real_))
  d <- svydesign(ids = ~1, weights = ~w, data = data.frame(x = x, w = w))
  p <- svyciprop(~x, d, method = if (all(x == 0) || all(x == 1)) "beta" else "logit")
  100 * c(sum(w * x) / sum(w), as.numeric(attr(p, "ci")))   # the estimate exactly as the weighted share
}
se_prop <- function(x, w) {
  if (length(x) < 2) return(NA_real_)
  as.numeric(SE(svymean(~x, svydesign(ids = ~1, weights = ~w, data = data.frame(x = as.numeric(x), w = w)))))
}
km_ci <- function(t, e, w, grid) {
  f <- survfit(Surv(t, e) ~ 1, weights = w / mean(w), conf.type = "log-log")
  s <- summary(f, times = grid, extend = TRUE)
  data.frame(time = s$time, S_fit = s$surv, lo = s$lower, hi = s$upper)
}
rate_se <- function(P, P2, W, W2, N) {            # admission rate (per member) and its standard error
  R <- P / W
  c(R = R, SE = sqrt(N / (N - 1) * (P2 * (1 - R)^2 + pmax(0, W2 - P2) * R^2)) / W)
}
log_ratio_ci <- function(r1, se1, r2, se2) {       # ratio r1 / r2 with a delta-method 95% interval
  se <- sqrt((se1 / r1)^2 + (se2 / r2)^2)
  c(ratio = r1 / r2, lo = r1 / r2 * exp(-1.96 * se), hi = r1 / r2 * exp(1.96 * se))
}

## ---- 2. MEMBERSHIP: one row per person and calendar year ------------------------
# Heaviest record per person and edition, spread over the calendar years the edition covers.
mem_raw <- readRDS(file.path(DATA, "member_cohort_status.rds"))
editions <- unique(mem_raw$edition)
edition_years <- do.call(rbind, lapply(editions, function(e)
  data.frame(edition = e, year = seq(as.integer(substr(e, 1, 4)), as.integer(substr(e, nchar(e) - 3, nchar(e)))))))
mem <- mem_raw |>
  arrange(PSTV01, edition, desc(PSTV15)) |>
  distinct(PSTV01, edition, .keep_all = TRUE) |>
  inner_join(edition_years, by = "edition", relationship = "many-to-many") |>
  filter(year >= 2015, year <= 2024) |>
  transmute(pid = PSTV01, year, w = PSTV15, st = member_status, dyear = as.integer(round(PSTV18)), dob = PSTV03,
            sex = case_when(PSTV05 == 1 ~ "Male", PSTV05 == 2 ~ "Female"), seg = as.integer(PSTV08),
            island = island_of(as.integer(PSTV09)))
death <- mem |> filter(!is.na(dyear)) |> group_by(pid) |> summarise(dyear = min(dyear), .groups = "drop")
active <- mem |> filter(st %in% "Active") |> distinct(pid, year)

## ---- 3. INPATIENT EPISODES (every cause) -----------------------------------------
claims <- readRDS(file.path(DATA, "fkrtl_cohort_claims.rds"))
ip <- claims |> filter(FKL10 %in% 2, !is.na(FKL03), !is.na(FKL04)) |>
  mutate(los = as.numeric(FKL04 - FKL03)) |> filter(los >= 0, los <= LOS_MAX)
ep <- ip |>
  mutate(hf_c = has_prefix(FKL15A, HF_CODES) | has_prefix(FKL16, HF_CODES),
         # the report's wider rule (01_clean.R), for the comparison in section 9
         hfw_c = is_hf_claim(FKL15A, SDX)) |>
  group_by(pid = PSTV01, arr = FKL03, dis = FKL04) |>
  # SQL bool_or / bool_and ignore missing values: died = any known status is 3 (died); discharged alive
  # = every KNOWN status is 1, 2 or 5; an episode with no known status is neither
  summarise(hf = any(hf_c), hfw = any(hfw_c), died = f_(any_or(FKL14 == 3)),
            alive = f_(all_or(ifelse(is.na(FKL14), NA, FKL14 %in% c(1, 2, 5)))), .groups = "drop") |>
  mutate(los = as.numeric(dis - arr))
ipdeath <- ep |> filter(died) |> group_by(pid) |> summarise(ipd = min(dis), .groups = "drop")
# The referral field: does any admission claim of that arrival name a primary-care visit (FKP02)?
gate <- claims |> filter(FKL10 %in% 2, !is.na(FKL03)) |>
  group_by(pid = PSTV01, arr = FKL03) |> summarise(via_fktp = any(!is.na(FKP02)), .groups = "drop")

## ---- flow counts for Figure S1 (written by R/06_flow_counts.R; head = sections 2 and 3 of R/03_outcomes.R) ----
yr <- function(x) as.integer(format(x, "%Y"))
OUTP <- if (dir.exists("outputs/tables")) "outputs/tables" else "analysis/outputs/tables"
wf <- function(flag, label) {
  first <- ep[ep[[flag]], ] |> arrange(pid, arr, dis) |> distinct(pid, .keep_all = TRUE) |> mutate(y0 = yr(dis))
  n <- c("Patients with an inpatient episode that meets the definition" = nrow(first))
  s <- first |> filter(yr(arr) >= 2016); n["First admitted in 2016 or later (2015 is the look-back)"] <- nrow(s)
  s <- s |> filter(y0 %in% 2016:2023); n["Discharged 2016 to 2023 (2024 has no follow-up)"] <- nrow(s)
  s <- s |> inner_join(mem, by = c("pid", "y0" = "year")); n["With a membership edition for the discharge year"] <- nrow(s)
  s <- s |> mutate(age = yr(arr) - yr(dob)) |> filter(!is.na(age), age >= 18); n["Aged 18 or over"] <- nrow(s)
  data.frame(definition = label, step = names(n), patients = as.integer(n), row.names = NULL)
}
W <- rbind(wf("hf", "Heart failure as the admission diagnosis (outcome cohort)"), wf("hfw", "Heart failure on any field of the claim (sensitivity)"))
first <- hf_claims |> arrange(pid, d) |> group_by(pid) |> summarise(lvl0 = first(lvl), y0 = yr(first(d)), anyri = any(lvl == "RI"), .groups = "drop")
r <- first[first$lvl0 == "RJ", ]
W2 <- data.frame(definition = "Outpatient-first cohort", step = c("First heart-failure claim was an outpatient visit", "First claim in 2015 or 2016 (admission-diagnosis field empty)", "First claim in 2024 (no follow-up)", "First claim in 2017 to 2023 (analysed)", "Later admitted", "Not admitted by the end of 2024"),
  patients = c(nrow(r), sum(r$y0 %in% 2015:2016), sum(r$y0 == 2024), sum(r$y0 %in% 2017:2023), sum(r$anyri[r$y0 %in% 2017:2023]), sum(!r$anyri[r$y0 %in% 2017:2023])))
write.csv(rbind(W, W2), file.path(OUTP, "P9_flow_counts.csv"), row.names = FALSE)
