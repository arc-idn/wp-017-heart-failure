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

## ---- 4. INDEX ADMISSION AND ITS OUTCOMES ------------------------------------------
index_cohort <- function(flag) {
  first <- ep[ep[[flag]], ] |> arrange(pid, arr, dis) |> distinct(pid, .keep_all = TRUE) |> mutate(y0 = yr(dis))
  idx <- first |>
    inner_join(mem, by = c("pid", "y0" = "year")) |>
    mutate(age = yr(arr) - yr(dob)) |>
    filter(yr(arr) >= 2016, y0 %in% COHORT_YEARS, !is.na(age), age >= 18)
  # readmission after a live discharge: the next episode of any cause, and the next one for heart failure
  nxt <- idx |> filter(alive) |> select(pid, dis0 = dis) |>
    inner_join(ep |> select(pid, arr, hf_e = all_of(flag)), by = "pid", relationship = "many-to-many") |>
    filter(arr > dis0) |> mutate(dd = as.numeric(arr - dis0)) |>
    group_by(pid) |> summarise(dd_any = min(dd), dd_same = suppressWarnings(min(dd[hf_e])), .groups = "drop") |>
    mutate(dd_same = ifelse(is.finite(dd_same), dd_same, NA))
  # the first later calendar year without an ACTIVE membership edition (follow-up stops there)
  gaps <- idx |> select(pid, y0) |> tidyr::crossing(y = 2017:2024) |> filter(y > y0) |>
    anti_join(active, by = c("pid", "y" = "year")) |> group_by(pid) |> summarise(gap = min(y), .groups = "drop")
  d <- idx |> left_join(nxt, by = "pid") |> left_join(gate, by = c("pid", "arr")) |>
    left_join(death |> rename(dyr = dyear), by = "pid") |> left_join(ipdeath, by = "pid") |> left_join(gaps, by = "pid") |>
    mutate(dy = pmin(coalesce(dyr, 9999L), coalesce(yr(ipd), 9999L)), gap = coalesce(gap, 9999L),
           age_band = age_band5(age), segment = unname(SEG[as.character(seg)]),
           mort30 = as.integer(died & los <= 30), died_y0 = as.integer(died),
           re30 = as.integer(alive & coalesce(dd_any, 1e6) <= 30),
           re90_same = as.integer(alive & coalesce(dd_same, 1e6) <= 90),
           via_fktp = f_(via_fktp))
  # survival time in years since the discharge year (c09): a death in year k is an event in interval
  # k; censoring at the end of year k comes after that year's deaths
  dyx <- ifelse(d$died, d$y0, d$dy)
  bad <- dyx < d$y0                           # a death year before the admission: a record error, left out
  d <- d[!bad, ]; dyx <- dyx[!bad]
  dead <- dyx <= FOLLOW_END & dyx <= d$gap
  last <- pmin(d$gap - 1, FOLLOW_END)
  t <- ifelse(dead, dyx - d$y0, last - d$y0)
  d$ev <- as.integer(dead); d$tt <- ifelse(dead, t, t + 0.5)
  attr(d, "n_before_exclusion") <- nrow(idx)
  attr(d, "death_before_index") <- sum(bad)
  d
}

# Weighted Kaplan-Meier at chosen times, with the Greenwood interval from the sampled counts (c09.km).
km_grid <- function(t, e, w, grid) {
  times <- sort(unique(t[e == 1]))
  S <- Su <- 1; v <- 0
  est <- data.frame(u = numeric(0), S = numeric(0), Su = numeric(0), v = numeric(0))
  for (u in times) {
    at <- t >= u; ev <- at & t == u & e == 1
    S <- S * (1 - sum(w[ev]) / sum(w[at])); Su <- Su * (1 - sum(ev) / sum(at))
    v <- v + if (sum(at) > sum(ev)) sum(ev) / (sum(at) * (sum(at) - sum(ev))) else 0
    est <- rbind(est, data.frame(u = u, S = S, Su = Su, v = v))
  }
  out <- do.call(rbind, lapply(grid, function(g) {
    k <- which(est$u <= g)
    s <- if (length(k)) est[max(k), ] else data.frame(u = NA, S = 1, Su = 1, v = 0)
    data.frame(time = g, S = s$S, S_unw = s$Su, at_risk = sum(t >= g), events = sum(t <= g & e == 1))
  }))
  ci <- km_ci(t, e, w, grid)
  stopifnot(nrow(ci) == nrow(out), max(abs(ci$S_fit - out$S)) < 1e-9)   # the same estimate, two ways
  out$lo <- ci$lo; out$hi <- ci$hi
  out
}

summ_cell <- function(s) {
  if (nrow(s) < MIN_N) return(NULL)
  a <- s[s$alive, ]
  m <- ci_prop(s$mort30, s$w); dy <- ci_prop(s$died_y0, s$w); vf <- ci_prop(s$via_fktp, s$w)
  r3 <- if (nrow(a) >= MIN_N) ci_prop(a$re30, a$w) else rep(NA_real_, 3)
  r9 <- if (nrow(a) >= MIN_N) ci_prop(a$re90_same, a$w) else rep(NA_real_, 3)
  k <- km_grid(s$tt, s$ev, s$w, 1)
  data.frame(n = nrow(s), weighted = sum(s$w),
             mort30 = m[1], mort30_lo = m[2], mort30_hi = m[3],
             died_year0 = dy[1], died_year0_lo = dy[2], died_year0_hi = dy[3],
             surv1 = 100 * k$S, surv1_lo = 100 * k$lo, surv1_hi = 100 * k$hi,
             re30 = r3[1], re30_lo = r3[2], re30_hi = r3[3],
             re90_same = r9[1], re90_same_lo = r9[2], re90_same_hi = r9[3],
             via_fktp = vf[1], via_fktp_lo = vf[2], via_fktp_hi = vf[3], los_mean = wmean(s$los, s$w))
}
DIMS <- c(sex = "sex", age = "age_band", segment = "segment", island = "island")
strata_table <- function(d) {
  one <- function(dd, year) {
    rows <- list(cbind(dimension = "all", group = "All patients", summ_cell(dd)))
    for (dim in names(DIMS)) for (g in sort(unique(na.omit(dd[[DIMS[[dim]]]])))) {
      cell <- summ_cell(dd[f_(dd[[DIMS[[dim]]]] == g), ])
      if (!is.null(cell)) rows[[length(rows) + 1]] <- cbind(dimension = dim, group = g, cell)
    }
    cbind(year = year, do.call(rbind, rows))
  }
  rbind(one(d, "all"), do.call(rbind, lapply(sort(unique(d$y0)), function(y) one(d[d$y0 == y, ], as.character(y)))))
}

O <- list()
ix <- index_cohort("hf")
O$cohort <- data.frame(definition = "Heart failure as the admission diagnosis",
                       index_before_exclusion = attr(ix, "n_before_exclusion"),
                       death_year_before_admission = attr(ix, "death_before_index"),
                       n = nrow(ix), weighted = sum(ix$w), died_in_hospital_pct = 100 * wmean(ix$died_y0, ix$w),
                       alive_discharges = sum(ix$alive), median_age = median(ix$age))
O$strata <- strata_table(ix)
O$km <- km_grid(ix$tt, ix$ev, ix$w, 0:6)
O$km_group <- do.call(rbind, lapply(names(DIMS), function(dim) {
  do.call(rbind, lapply(sort(unique(na.omit(ix[[DIMS[[dim]]]]))), function(g) {
    s <- ix[f_(ix[[DIMS[[dim]]]] == g), ]
    if (nrow(s) < MIN_N) return(NULL)
    cbind(dimension = dim, group = g, km_grid(s$tt, s$ev, s$w, 0:6))
  }))
}))

## ============================================================================
## NCD-E-06  SURVIVAL OVER A SHORT HORIZON THAT USES EVERY DISCHARGE YEAR (PI comment, 12 October 2026)
## The six-year curve rests on the earliest cohorts only. This script reports survival to three years after the discharge year by groups of
## discharge years, so each group is followed at most three years, and pooled. Head = sections 1 to 4 of R/03_outcomes.R (index_cohort, km_ci).
## ============================================================================
## (the head lines are pasted in front of this file by the runner)
d <- index_cohort("hf")
d$grp <- cut(d$y0, c(2015, 2018, 2021, 2023), labels = c("Discharged 2016 to 2018", "Discharged 2019 to 2021", "Discharged 2022 to 2023"))
km3 <- function(x, label) { k <- km_ci(x$tt, x$ev, x$w, 0:3); data.frame(group = label, n = nrow(x), weighted = sum(x$w), k, at_risk = sapply(0:3, function(g) sum(x$tt >= g))) }
out <- rbind(km3(d, "All discharge years (pooled)"), do.call(rbind, lapply(levels(d$grp), function(g) km3(d[d$grp == g, ], g))))
names(out)[names(out) == "S_fit"] <- "S"
write.csv(out, file.path(if (dir.exists("outputs/tables")) "outputs/tables" else "analysis/outputs/tables", "P11_survival_3y_by_period.csv"), row.names = FALSE)
print(out |> mutate(across(where(is.numeric), ~round(., 3))))
