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

## ---- 5. ADMISSION RATES: first admissions per 100,000 ADULT members ----------------
# Numerator: index patients by discharge year and the group on their membership record that year.
# Denominator: ACTIVE members aged 18 and over that year (membership status is recorded from 2017, so
# no denominator exists for 2016). The cardiovascular outcome engine divides by members of ALL ages;
# an adult numerator over a denominator with children dilutes the segments with more children, so
# adults are used here (section 9 of the report reconciles the two).
den <- readRDS(file.path(DATA, "members_by_year.rds")) |>
  filter(status %in% "Active", year %in% COHORT_YEARS) |>
  mutate(adult = age_band %in% names(DEN_BAND), age_band = unname(DEN_BAND[age_band]),
         sex = case_when(sex == 1 ~ "Male", sex == 2 ~ "Female"), segment = unname(SEG[as.character(seg)]),
         island = island_of(prov))
inc_table <- function(d, adults_only = TRUE) {
  dd <- if (adults_only) den[den$adult, ] else den
  out <- list()
  for (dim in c("all", names(DIMS))) {
    col <- if (dim == "all") NULL else DIMS[[dim]]
    if (!adults_only && dim == "age") next
    for (y in COHORT_YEARS) {
      dy_ <- dd[dd$year == y, ]; nm_ <- d[d$y0 == y, ]
      labs <- if (is.null(col)) NA else sort(unique(na.omit(dy_[[col]])))
      for (g in labs) {
        a <- if (is.null(col)) dy_ else dy_[f_(dy_[[col]] == g), ]
        b <- if (is.null(col)) nm_ else nm_[f_(nm_[[col]] == g), ]
        if (sum(a$w) <= 0 || sum(b$w) <= 0) next
        rs <- rate_se(sum(b$w), sum(b$w^2), sum(a$w), sum(a$w2), sum(a$n))
        out[[length(out) + 1]] <- data.frame(dimension = dim, group = if (is.null(col)) "All members" else g, year = y,
                                             n = nrow(b), patients = sum(b$w), members = sum(a$w),
                                             per100k = 1e5 * sum(b$w) / sum(a$w),
                                             per100k_lo = 1e5 * max(0, rs[["R"]] - 1.96 * rs[["SE"]]),
                                             per100k_hi = 1e5 * (rs[["R"]] + 1.96 * rs[["SE"]]), se = 1e5 * rs[["SE"]])
      }
    }
  }
  do.call(rbind, out)
}
O$inc <- inc_table(ix, adults_only = TRUE)
O$inc_allages <- inc_table(ix, adults_only = FALSE)      # the engine's basis, for the reconciliation only

## ---- 6. THE GAP: highest group over lowest, each year --------------------------------
gap_table <- function(src, metric) {
  src |> filter(dimension != "all", year != "all", !is.na(.data[[metric]])) |>
    group_by(dimension, year) |> filter(n() >= 2) |>
    summarise(metric = metric, high_group = group[which.max(.data[[metric]])], high = max(.data[[metric]]),
              low_group = group[which.min(.data[[metric]])], low = min(.data[[metric]]), .groups = "drop") |>
    mutate(ratio = high / low)
}
O$gap <- bind_rows(gap_table(O$inc |> mutate(year = as.character(year)), "per100k"),
                   gap_table(O$strata, "mort30"), gap_table(O$strata, "surv1"), gap_table(O$strata, "re30"))

## ---- 7. THE WAY BACK: first contact after a live discharge (c10) -----------------------
# Kaplan-Meier on days after a live discharge, to 180: a primary-care (FKTP) visit of any kind, one
# recording a cardiometabolic condition, a test billed under the chronic-disease programme label
# (PRB/Prolanis), and a hospital outpatient visit. Censored at an in-hospital death at readmission,
# at 31 December 2024, and at 31 December of the discharge year when there is no active edition the
# next year. The index is the cohort before the death-year exclusion, as in c09.
visits <- readRDS(file.path(DATA, "fktp_cohort_visits.rds"))
tp_back <- visits |> filter(!is.na(date_kap)) |>
  transmute(pid = PSTV01, d = date_kap, cm = has_prefix(FKP15, CM_BACK), prb) |> distinct()
op_back <- claims |> filter(FKL10 %in% 1, !is.na(FKL03)) |> distinct(pid = PSTV01, d = FKL03)
back_idx <- local({
  first <- ep[ep$hf, ] |> arrange(pid, arr, dis) |> distinct(pid, .keep_all = TRUE) |> mutate(y0 = yr(dis))
  first |> inner_join(mem, by = c("pid", "y0" = "year")) |>
    filter(yr(arr) >= 2016, y0 %in% COHORT_YEARS, !is.na(dob), yr(arr) - yr(dob) >= 18, alive) |>
    left_join(ipdeath, by = "pid") |>
    left_join(active |> transmute(pid, y0 = year - 1L, act_next = TRUE), by = c("pid", "y0")) |>
    mutate(cens = pmin(180, as.numeric(as.Date("2024-12-31") - dis),
                       ifelse(!is.na(ipd) & ipd > dis, as.numeric(ipd - dis), 999),
                       ifelse(f_(act_next), 999, as.numeric(as.Date(paste0(y0, "-12-31")) - dis))),
           age_band = age_band5(yr(arr) - yr(dob)), segment = unname(SEG[as.character(seg)]))
})
back_one <- function(src, keep, idx = back_idx, grid = c(7, 14, 30, 60, 90, 120, 150, 180)) {
  nx <- idx |> select(pid, dis) |> inner_join(src[keep, c("pid", "d")], by = "pid", relationship = "many-to-many") |>
    filter(d > dis, d <= dis + 180) |> group_by(pid) |> summarise(dd = min(as.numeric(d - dis)), .groups = "drop")
  b <- idx |> left_join(nx, by = "pid")
  ev <- !is.na(b$dd) & b$dd <= b$cens
  tt <- ifelse(ev, b$dd, b$cens + 0.5)
  k <- km_grid(tt, as.integer(ev), b$w, grid)
  k$cum <- 100 * (1 - k$S); k$cum_lo <- 100 * (1 - k$hi); k$cum_hi <- 100 * (1 - k$lo); k$n_discharges <- nrow(b)
  k
}
O$back <- bind_rows(
  cbind(outcome = "fktp_any", back_one(tp_back, rep(TRUE, nrow(tp_back)))),
  cbind(outcome = "fktp_cm", back_one(tp_back, tp_back$cm)),
  cbind(outcome = "prb_test", back_one(tp_back, f_(tp_back$prb))),
  cbind(outcome = "hosp_op", back_one(op_back, rep(TRUE, nrow(op_back)))))

## ---- 8. PATIENT FLOW: where heart-failure patients are first seen (c07b, heart-failure panel) ----
# Adults whose FIRST cardiometabolic record since 2015 falls in 2021 or 2022 and records heart failure
# that day, members through the next two editions, followed 24 months. The cohort rule needs each
# person's whole cardiometabolic history, which is why the extract carries every primary-care visit
# and every hospital claim of the heart-failure family. Primary-care visits are the reconciled ones
# (keep_once, see 00b_extract_outcomes.R).
grp_flags <- function(df, fun) { for (g in names(FLOW_GROUPS)) df[[g]] <- fun(FLOW_GROUPS[[g]]); df$cm <- Reduce(`|`, df[names(FLOW_GROUPS)]); df }
# codes are normalised once (upper case, dots removed), then tested by prefix, or as a token in SDX
pre <- function(x, codes) grepl(paste0("^(", paste(codes, collapse = "|"), ")"), x)
tok <- function(x, codes) grepl(paste0("(^|[;,|[:space:]])(", paste(codes, collapse = "|"), ")"), x)
tp <- visits |> filter(keep_once) |> transmute(pid = PSTV01, d = date_kap, key = key_ref, st = FKP13, dx = norm(FKP15))
tp <- grp_flags(tp, function(cd) pre(tp$dx, cd))
hp <- claims |> filter(!is.na(FKL03), !is.na(FKL04), FKL04 >= FKL03) |>
  transmute(pid = PSTV01, arr = FKL03, dis = FKL04, setting = FKL10, died = FKL14 == 3,
            refkey = ifelse(nchar(coalesce(FKP02, "")) > 3, FKP02, NA),
            a = norm(FKL15A), b = norm(FKL16), c = norm(FKL17A), e = norm(FKL18), sdx = norm(SDX))
all_codes <- unlist(FLOW_GROUPS)
hp$strict_cm <- pre(hp$a, all_codes) | pre(hp$b, all_codes) | pre(hp$c, all_codes) | pre(hp$e, all_codes)
hp <- grp_flags(hp, function(cd) pre(hp$a, cd) | pre(hp$b, cd) | pre(hp$c, cd) | pre(hp$e, cd) | tok(hp$sdx, cd))
hp <- hp |> select(-a, -b, -c, -e, -sdx)
hp_ref <- hp |> filter(!is.na(refkey)) |> select(pid, arr, dis, setting, refkey) |>
  inner_join(tp |> filter(cm, !is.na(key)) |> select(pid, key), by = c("pid", "refkey" = "key"), relationship = "many-to-many") |>
  select(pid, arr, dis, setting)

flow <- local({
  a <- tp |> filter(cm) |> group_by(pid) |> summarise(d_pc = min(d), .groups = "drop")
  b <- hp |> filter(cm) |> group_by(pid) |> summarise(d_h = min(arr), .groups = "drop")
  first <- full_join(a, b, by = "pid") |>
    mutate(entry = ifelse(is.na(d_h) | (!is.na(d_pc) & d_pc <= d_h), "pc", "hosp"),
           d0 = pmin(coalesce(d_pc, as.Date("2099-01-01")), coalesce(d_h, as.Date("2099-01-01"))), E = yr(d0))
  steps <- c(first_in_entry_years = sum(first$E %in% FLOW_ENTRY))
  coh <- first |> filter(E %in% FLOW_ENTRY) |> inner_join(mem, by = c("pid", "E" = "year")) |>
    mutate(age = yr(d0) - yr(dob))
  steps["entry_year_edition"] <- nrow(coh)
  coh <- coh |> filter(!is.na(age), age >= 18); steps["aged_18_plus"] <- nrow(coh)
  coh <- coh |> filter(st %in% "Active"); steps["active_entry_year"] <- nrow(coh)
  coh <- coh |> filter(pid %in% mem$pid[mem$year == 2018]); steps["in_2017_2018_edition"] <- nrow(coh)
  stay <- coh |> select(pid, E) |> tidyr::crossing(off = 1:2) |> mutate(year = E + off) |>
    left_join(mem |> select(pid, year, st, dyear), by = c("pid", "year")) |>
    group_by(pid) |> summarise(ok = all(!is.na(st) & (st %in% c("Active", "Dead") | coalesce(dyear, 9999L) <= E + off)),
                               .groups = "drop")
  coh <- coh |> semi_join(stay |> filter(ok), by = "pid"); steps["member_next_two_editions"] <- nrow(coh)
  coh <- coh |> select(pid, E, entry, d0, w, age)

  g <- names(FLOW_GROUPS)
  day0 <- bind_rows(
    tp |> filter(cm) |> semi_join(coh, by = "pid") |> transmute(src = "pc", pid, d, st, setting = NA_integer_,
      refkey = NA_character_, strict_cm = NA, dis = as.Date(NA), across(all_of(g))),
    hp |> filter(cm) |> semi_join(coh, by = "pid") |> transmute(src = "h", pid, d = arr, st = NA_integer_, setting,
      refkey, strict_cm, dis, across(all_of(g)))) |>
    inner_join(coh |> select(pid, d0, entry), by = "pid") |> filter(d == d0, entry == "hosp" | src == "pc") |>
    group_by(pid) |>
    summarise(across(all_of(g), any), ref0 = any(src == "pc" & f_(st == 2)), adm0 = any(src == "h" & f_(setting == 2)),
              key0 = any(src == "h" & !is.na(refkey)), strict0 = any(src == "h" & f_(strict_cm)),
              dis0 = if (any(src == "h")) max(dis[src == "h"]) else as.Date(NA), .groups = "drop")
  h1 <- bind_rows(
    hp |> filter(cm) |> select(pid, arr, dis, setting, refkey) |> mutate(keyed = !is.na(refkey)) |> select(-refkey),
    hp_ref |> mutate(keyed = TRUE)) |>
    inner_join(coh |> select(pid, d0), by = "pid") |> filter(arr >= d0, arr <= d0 + FLOW_WINDOW) |>
    group_by(pid) |> mutate(h0 = min(arr)) |> filter(arr == h0) |>
    summarise(h_arr = first(h0), h_dis = max(dis), h_adm = any(f_(setting == 2)), h_key = any(keyed), .groups = "drop")
  ipd <- hp |> filter(f_(died)) |> inner_join(coh |> select(pid, d0), by = "pid") |> filter(dis >= d0) |>
    group_by(pid) |> summarise(ip_death = min(dis), .groups = "drop")
  pers <- coh |> left_join(day0, by = "pid") |> left_join(h1, by = "pid") |>
    left_join(death |> rename(dy_ = dyear), by = "pid") |> left_join(ipd, by = "pid") |>
    mutate(across(all_of(g), ~ coalesce(.x, FALSE)),
           h_arr = if_else(entry == "hosp", d0, h_arr), h_dis = if_else(entry == "hosp", dis0, h_dis))
  stopifnot(nrow(pers) == nrow(coh), !any(pers$entry == "hosp" & is.na(pers$h_dis)))
  later_pc <- tp |> filter(cm) |> select(pid, d) |> inner_join(pers |> select(pid, h_dis, d0), by = "pid")
  later <- later_pc |> group_by(pid) |>
    summarise(pc_after_h = if (any(!is.na(h_dis) & d > h_dis)) min(d[!is.na(h_dis) & d > h_dis]) else as.Date(NA),
              q24 = n_distinct(ceiling(as.numeric(d[d > d0 & d <= d0 + FLOW_WINDOW] - d0[1]) / (FLOW_WINDOW / 8))),
              .groups = "drop")
  later_h <- hp |> filter(cm) |> select(pid, arr) |> inner_join(pers |> select(pid, h_dis), by = "pid") |>
    filter(!is.na(h_dis), arr > h_dis) |> group_by(pid) |> summarise(h_after_h = min(arr), .groups = "drop")
  pers <- pers |> left_join(later, by = "pid") |> left_join(later_h, by = "pid") |> mutate(q24 = coalesce(q24, 0L))
  attr(pers, "steps") <- steps
  pers
})

flow_classify <- function(df) {
  end <- df$d0 + FLOW_WINDOW
  died <- (f_(df$ip_death <= end)) | f_(df$dy_ >= df$E & df$dy_ <= df$E + 1)
  h_in <- f_(df$h_arr <= end)
  hosp <- df$entry == "hosp"; ref0 <- f_(df$ref0); adm0 <- f_(df$adm0)
  second <- ifelse(hosp, ifelse(adm0, "h_adm", "h_op"), ifelse(ref0, "pc_ref0", ifelse(h_in, "pc_hlater", "pc_only")))
  back <- f_(df$pc_after_h <= end); later <- f_(df$h_after_h <= end)
  after <- ifelse(died, "died", ifelse(back, "back", ifelse(later, "hosp", "none")))
  pco <- ifelse(died, "died", ifelse(df$q24 >= FLOW_ROUTINE, "routine", ifelse(df$q24 >= 1, "occ", "never")))
  term <- ifelse(second == "pc_only", paste0("pc_only.", pco), paste0(second, ".", after))
  term[second == "pc_ref0" & !h_in & !died] <- "pc_ref0.nohosp"
  term
}
FLOW_NODES <- data.frame(
  node = c("all", "pc", "h", "pc_ref0", "pc_hlater", "pc_only", "h_adm", "h_op",
           paste0(rep(c("pc_ref0", "pc_hlater", "h_adm", "h_op"), each = 4), ".", c("died", "back", "hosp", "none")),
           "pc_ref0.nohosp", paste0("pc_only.", c("died", "routine", "occ", "never"))),
  stringsAsFactors = FALSE)
FLOW_NODES$parent <- ifelse(FLOW_NODES$node == "all", NA, ifelse(FLOW_NODES$node %in% c("pc", "h"), "all",
  ifelse(grepl("\\.", FLOW_NODES$node), sub("\\..*$", "", FLOW_NODES$node),
         ifelse(grepl("^pc_", FLOW_NODES$node), "pc", "h"))))
FLOW_NODES$label <- c("First record of heart failure", "First seen in primary care", "First seen in hospital",
  "Referred at the first visit", "Reached hospital later", "Stayed in primary care", "Admitted", "Hospital clinic",
  rep(c("Died", "Back in primary care", "Hospital care only", "No further contact"), 4), "No hospital claim",
  "Died", "Seen routinely", "Seen occasionally", "Not seen again")
chain_has <- function(term, node) {          # is `node` on the path that ends at `term`?
  vapply(term, function(t) { while (!is.na(t)) { if (t == node) return(TRUE); t <- FLOW_NODES$parent[FLOW_NODES$node == t] }; FALSE }, TRUE)
}
fl <- flow[flow$hf, ]
fl_term <- flow_classify(fl)
O$flow_steps <- data.frame(step = names(attr(flow, "steps")), people_all_groups = unname(attr(flow, "steps")))
O$flow_nodes <- do.call(rbind, lapply(seq_len(nrow(FLOW_NODES)), function(i) {
  m <- chain_has(fl_term, FLOW_NODES$node[i])
  data.frame(node = FLOW_NODES$node[i], parent = FLOW_NODES$parent[i], label = FLOW_NODES$label[i],
             n_raw = sum(m), weighted = sum(fl$w[m]), pct = 100 * sum(fl$w[m]) / sum(fl$w), suppressed = sum(m) < MIN_N)
}))
O$flow_summary <- local({
  w <- fl$w; pc <- fl$entry == "pc"
  after <- grepl("^(h_|pc_hlater|pc_ref0)", fl_term) & fl_term != "pc_ref0.nohosp"
  p <- function(m, d) 100 * sum(w[m & d]) / sum(w[d])
  ci_cols <- function(name, m, d) { v <- ci_prop(m[d], w[d]); setNames(as.list(v), paste0(name, c("", "_lo", "_hi"))) }
  cis <- c(ci_cols("pc_first", pc, rep(TRUE, length(pc))), ci_cols("ref0_of_pc", startsWith(fl_term, "pc_ref0"), pc),
           ci_cols("back_of_hosp", endsWith(fl_term, ".back"), after), ci_cols("none_of_hosp", endsWith(fl_term, ".none"), after),
           ci_cols("died_of_hosp", endsWith(fl_term, ".died"), after))
  data.frame(n_raw = nrow(fl), weighted = sum(w), median_age = median(fl$age), as.data.frame(cis)[, c(2, 3, 5, 6, 8, 9, 11, 12, 14, 15)],
             pc_first = p(pc, TRUE), ref0_of_pc = p(startsWith(fl_term, "pc_ref0"), pc),
             reach_of_pc = p(grepl("^(pc_hlater|pc_ref0)", fl_term) & fl_term != "pc_ref0.nohosp", pc),
             adm_of_h = p(startsWith(fl_term, "h_adm"), !pc),
             back_of_hosp = p(endsWith(fl_term, ".back"), after), hosp_only_of_hosp = p(endsWith(fl_term, ".hosp"), after),
             none_of_hosp = p(endsWith(fl_term, ".none"), after), died_of_hosp = p(endsWith(fl_term, ".died"), after),
             died_all = p(endsWith(fl_term, ".died"), TRUE),
             hosp_first_with_referral_key = p(f_(fl$key0), !pc), n_pc = sum(pc), n_h = sum(!pc), n_after = sum(after))
})

## ---- 8b. TRANSITIONS BETWEEN PLACES OF CARE: a Markov view of the same panel (PI, 10 October 2026) ----
# Every cardiometabolic contact of the heart-failure panel in its 24 months is a state: primary care (FKTP), hospital
# outpatient, or hospital admission. Its next state is the next contact within 90 days (counted from discharge for an
# admission), death in hospital at an admission, or no contact within 90 days. Each origin's transitions sum to 100%.
# Same-day contacts count once, at the highest level (admission, then hospital outpatient, then primary care); a
# contact during a stay belongs to the stay. Origins whose 90 days run past the panel's 24 months are left out, so each
# transition is fully observed. A death outside hospital has only a year in the records: a contact counts as followed
# by death outside hospital when it is the person's last contact of any kind and the membership file records a death
# in that calendar year or the next (PI comment ddffa4ceb5256db9: "died ini kan harusnya tidak hanya in hospital");
# the 90-day window cannot be checked for these deaths, because their date is unknown.
# Weighted by the person's membership weight; 95% CI from the survey design clustered on the person, because one person
# contributes several transitions.
MK_DAYS <- 90
MK_STATE <- c(`1` = "Primary care", `2` = "Hospital outpatient", `3` = "Hospital admission")
ci_clu <- function(y, w, id) {
  d <- svydesign(ids = ~id, weights = ~w, data = data.frame(y = as.numeric(y), w = w, id = id))
  p <- svyciprop(~y, d, method = if (all(y == 0) || all(y == 1)) "beta" else "logit")
  100 * c(sum(w * y) / sum(w), as.numeric(attr(p, "ci")))
}
mk <- local({
  ids <- fl |> select(pid, d0, w)
  last_any <- bind_rows(tp |> select(pid, d), hp |> select(pid, d = dis)) |> semi_join(ids, by = "pid") |>
    group_by(pid) |> summarise(last_any = max(d), .groups = "drop")
  pc <- tp |> filter(cm) |> semi_join(ids, by = "pid") |> transmute(pid, d, dis = d, lvl = 1L, died = FALSE)
  hh <- hp |> filter(cm) |> semi_join(ids, by = "pid") |>
    transmute(pid, d = arr, adm = f_(setting == 2), dis = if_else(adm, dis, arr), lvl = if_else(adm, 3L, 2L),
              died = adm & f_(died)) |> select(-adm)
  x <- bind_rows(pc, hh) |> inner_join(ids, by = "pid") |> filter(d >= d0, d <= d0 + FLOW_WINDOW) |>
    group_by(pid, d) |> filter(lvl == max(lvl)) |>
    summarise(lvl = first(lvl), dis = max(dis), died = any(died), d0 = first(d0), w = first(w), .groups = "drop") |>
    arrange(pid, d) |> group_by(pid) |>
    # drop a contact inside an earlier stay (a transfer extends the stay)
    mutate(stay_end = cummax(as.numeric(if_else(lvl == 3L, dis, as.Date("1900-01-01")))),
           prev_end = lag(stay_end, default = -Inf)) |>
    filter(as.numeric(d) > prev_end) |>
    mutate(end = if_else(lvl == 3L, dis, d), nxt = lead(lvl), gap = as.numeric(lead(d) - end),
           entry = row_number() == 1) |> ungroup() |>
    left_join(last_any, by = "pid") |> left_join(death |> rename(dy_mk = dyear), by = "pid") |>
    mutate(died_out = !died & is.na(nxt) & end >= last_any & !is.na(dy_mk) & dy_mk >= yr(end) & dy_mk <= yr(end) + 1)
  x |> mutate(to = case_when(died ~ "Died in hospital", !is.na(gap) & gap <= MK_DAYS ~ unname(MK_STATE[as.character(nxt)]),
                             died_out ~ "Died outside hospital", TRUE ~ "No contact within 90 days"),
              from = unname(MK_STATE[as.character(lvl)]),
              observed = died | died_out | as.numeric(end) + MK_DAYS <= as.numeric(d0) + FLOW_WINDOW)
})
MK_TO <- c(unname(MK_STATE), "Died in hospital", "Died outside hospital", "No contact within 90 days")
O$markov <- bind_rows(lapply(unname(MK_STATE), function(f) {
  s <- mk[mk$observed & mk$from == f, ]
  bind_rows(lapply(MK_TO, function(t) {
    if (t == "Died in hospital" && f != "Hospital admission") return(NULL)
    v <- ci_clu(s$to == t, s$w, s$pid)
    data.frame(from = f, to = t, transitions = sum(s$to == t), origin_transitions = nrow(s), people = n_distinct(s$pid),
               pct = v[1], lo = v[2], hi = v[3])
  }))
}))
O$markov_entry <- local({
  e <- mk[mk$entry, ]
  bind_rows(lapply(unname(MK_STATE), function(f) { v <- ci_prop(e$from == f, e$w)
    data.frame(state = f, people = sum(e$from == f), panel = nrow(e), pct = v[1], lo = v[2], hi = v[3]) }))
})
stopifnot(all(abs(tapply(O$markov$pct, O$markov$from, sum) - 100) < 1e-6), abs(sum(O$markov_entry$pct) - 100) < 1e-6)

## ---- 9. THE SAME OUTCOMES UNDER THE REPORT'S WIDER DEFINITION ---------------------------
ixw <- index_cohort("hfw")
O$def <- bind_rows(
  cbind(definition = "Heart failure as the admission diagnosis (used in this chapter)",
        O$strata |> filter(dimension == "all", year == "all") |> select(-dimension, -group, -year)),
  cbind(definition = "Heart failure anywhere on the claim (chapters A to I)",
        summ_cell(ixw) |> mutate(n = nrow(ixw))))


## ---- 9b. WHAT SITS BEHIND THE GROUPS: completeness of the death record, age mix ----------
# Of the patients who died in hospital at the index admission, the share whose membership record
# carries a death year in the discharge year or the next: how often a death reaches the membership file.
O$death_record <- ix |> filter(died) |>
  summarise(died_in_hospital = n(), with_death_year = sum(!is.na(dyr) & dyr >= y0 & dyr <= y0 + 1)) |>
  mutate(pct = 100 * with_death_year / died_in_hospital)
# The same by group, with the share whose membership lapses by the end of the next year: survival compares
# groups fairly only if deaths reach the membership file equally often and follow-up lasts equally long.
O$death_record_group <- bind_rows(lapply(c("sex", "segment", "island"), function(dim)
  ix |> filter(!is.na(.data[[DIMS[[dim]]]])) |> group_by(group = .data[[DIMS[[dim]]]]) |>
    summarise(dimension = dim, n = n(), died_in_hospital = sum(died),
              death_year_recorded_pct = 100 * mean(!is.na(dyr[died]) & dyr[died] >= y0[died] & dyr[died] <= y0[died] + 1),
              lapsed_by_next_year_pct = 100 * wmean(gap <= y0 + 1, w), .groups = "drop")))
O$age_mix <- bind_rows(lapply(c("sex", "segment", "island"), function(dim)
  ix |> filter(!is.na(.data[[DIMS[[dim]]]])) |> group_by(group = .data[[DIMS[[dim]]]]) |>
    summarise(dimension = dim, n = n(), mean_age = wmean(age, w), pct_65plus = 100 * wmean(age >= 65, w), .groups = "drop")))

## ---- 9c. POOLED ADMISSION RATES, crude and age-standardised (2017-2023) -------------------
# Seven years pooled: weighted first admissions over weighted adult member-years. The age-standardised
# rate weights each group's age-band rates by the age structure of all adult members over the same years
# (direct standardisation), so a group is compared as if it had the age mix of the membership.
POOL_YEARS <- 2017:2023
den_p <- den |> filter(adult, year %in% POOL_YEARS)
num_p <- ix |> filter(y0 %in% POOL_YEARS)
std_age <- den_p |> group_by(age_band) |> summarise(m = sum(w), .groups = "drop") |> mutate(s = m / sum(m))
O$inc_pooled <- bind_rows(lapply(c("all", names(DIMS)), function(dim) {
  col <- if (dim == "all") NULL else DIMS[[dim]]
  labs <- if (is.null(col)) "All members" else sort(unique(na.omit(den_p[[col]])))
  bind_rows(lapply(labs, function(g) {
    a <- if (is.null(col)) den_p else den_p[f_(den_p[[col]] == g), ]
    b <- if (is.null(col)) num_p else num_p[f_(num_p[[col]] == g), ]
    if (nrow(b) == 0) return(NULL)
    rb <- a |> group_by(age_band) |> summarise(m = sum(w), m2 = sum(w2), mn = sum(n), .groups = "drop") |>
      left_join(b |> group_by(age_band) |> summarise(p = sum(w), p2 = sum(w^2), .groups = "drop"), by = "age_band") |>
      mutate(p = coalesce(p, 0), p2 = coalesce(p2, 0)) |> inner_join(std_age |> select(age_band, s), by = "age_band") |>
      mutate(se = sqrt(mn / (mn - 1) * (p2 * (1 - p / m)^2 + pmax(0, m2 - p2) * (p / m)^2)) / m)
    rs <- rate_se(sum(b$w), sum(b$w^2), sum(a$w), sum(a$w2), sum(a$n))
    std <- sum(rb$s * rb$p / rb$m); std_se <- sqrt(sum(rb$s^2 * rb$se^2))
    data.frame(dimension = dim, group = g, n = nrow(b), patients = sum(b$w), member_years = sum(a$w),
               per100k = 1e5 * rs[["R"]], per100k_lo = 1e5 * max(0, rs[["R"]] - 1.96 * rs[["SE"]]),
               per100k_hi = 1e5 * (rs[["R"]] + 1.96 * rs[["SE"]]),
               per100k_agestd = if (dim == "age") NA else 1e5 * std,
               per100k_agestd_lo = if (dim == "age") NA else 1e5 * max(0, std - 1.96 * std_se),
               per100k_agestd_hi = if (dim == "age") NA else 1e5 * (std + 1.96 * std_se))
  }))
}))


# The same, year by year, for the membership segments: is the gap that remains after age changing?
O$inc_std_year <- bind_rows(lapply(POOL_YEARS, function(y) bind_rows(lapply(unname(SEG), function(g) {
  a <- den_p[den_p$year == y & f_(den_p$segment == g), ]; b <- num_p[num_p$y0 == y & f_(num_p$segment == g), ]
  rb <- a |> group_by(age_band) |> summarise(m = sum(w), m2 = sum(w2), mn = sum(n), .groups = "drop") |>
    left_join(b |> group_by(age_band) |> summarise(p = sum(w), p2 = sum(w^2), .groups = "drop"), by = "age_band") |>
    mutate(p = coalesce(p, 0), p2 = coalesce(p2, 0)) |> inner_join(std_age |> select(age_band, s), by = "age_band") |>
    mutate(se = sqrt(mn / (mn - 1) * (p2 * (1 - p / m)^2 + pmax(0, m2 - p2) * (p / m)^2)) / m)
  rs <- rate_se(sum(b$w), sum(b$w^2), sum(a$w), sum(a$w2), sum(a$n))
  std <- sum(rb$s * rb$p / rb$m); std_se <- sqrt(sum(rb$s^2 * rb$se^2))
  data.frame(year = y, group = g, n = nrow(b), per100k = 1e5 * rs[["R"]], se = 1e5 * rs[["SE"]],
             per100k_lo = 1e5 * max(0, rs[["R"]] - 1.96 * rs[["SE"]]), per100k_hi = 1e5 * (rs[["R"]] + 1.96 * rs[["SE"]]),
             per100k_agestd = 1e5 * std, se_agestd = 1e5 * std_se,
             per100k_agestd_lo = 1e5 * max(0, std - 1.96 * std_se), per100k_agestd_hi = 1e5 * (std + 1.96 * std_se))
}))))
# the gap each year: highest segment over lowest, with a delta-method interval on the log ratio
gap_ci <- function(v, se) { hi <- which.max(v); lo <- which.min(v); log_ratio_ci(v[hi], se[hi], v[lo], se[lo]) }
O$inc_std_year <- O$inc_std_year |> group_by(year) |>
  mutate(gap_crude = gap_ci(per100k, se)[["ratio"]], gap_crude_lo = gap_ci(per100k, se)[["lo"]],
         gap_crude_hi = gap_ci(per100k, se)[["hi"]],
         gap_agestd = gap_ci(per100k_agestd, se_agestd)[["ratio"]], gap_agestd_lo = gap_ci(per100k_agestd, se_agestd)[["lo"]],
         gap_agestd_hi = gap_ci(per100k_agestd, se_agestd)[["hi"]],
         gap_crude_high = group[which.max(per100k)], gap_crude_low = group[which.min(per100k)],
         gap_agestd_high = group[which.max(per100k_agestd)], gap_agestd_low = group[which.min(per100k_agestd)]) |> ungroup()

## ---- 9d. AGE-STANDARDISED 30-DAY DEATH ----------------------------------------------------
# Each group's age-band death rates weighted by the age structure of all first admissions. A group with a
# band of fewer than 10 sampled patients is not standardised (the estimate would rest on a handful).
std_ix <- ix |> group_by(age_band) |> summarise(m = sum(w), .groups = "drop") |> mutate(s = m / sum(m))
O$mort_std <- bind_rows(lapply(c("sex", "segment", "island"), function(dim)
  ix |> filter(!is.na(.data[[DIMS[[dim]]]])) |> group_by(group = .data[[DIMS[[dim]]]], age_band) |>
    summarise(k = n(), r = wmean(mort30, w), se = se_prop(mort30, w), .groups = "drop") |> inner_join(std_ix, by = "age_band") |>
    group_by(group) |> summarise(dimension = dim, min_band_n = min(k), bands = n(),
                                 ok = min(k) >= 10 & n() == 5, est = 100 * sum(s * r), se = 100 * sqrt(sum(s^2 * se^2)),
                                 .groups = "drop") |>
    transmute(group, dimension, min_band_n, bands, mort30_agestd = ifelse(ok, est, NA),
              mort30_agestd_lo = ifelse(ok, pmax(0, est - 1.96 * se), NA), mort30_agestd_hi = ifelse(ok, est + 1.96 * se, NA))))

## ---- 9e. SERVICE BY GROUP: back in care within 30 days of a live discharge -------------------
O$back_group <- bind_rows(lapply(names(DIMS), function(dim) bind_rows(lapply(sort(unique(na.omit(back_idx[[DIMS[[dim]]]]))), function(g) {
  sub <- back_idx[f_(back_idx[[DIMS[[dim]]]] == g), ]
  if (nrow(sub) < MIN_N) return(NULL)
  fa <- back_one(tp_back, rep(TRUE, nrow(tp_back)), sub, 30); fc <- back_one(tp_back, tp_back$cm, sub, 30)
  ho <- back_one(op_back, rep(TRUE, nrow(op_back)), sub, 30)
  data.frame(dimension = dim, group = g, n_discharges = nrow(sub),
             fktp_any_30 = fa$cum, fktp_any_30_lo = fa$cum_lo, fktp_any_30_hi = fa$cum_hi,
             fktp_cm_30 = fc$cum, fktp_cm_30_lo = fc$cum_lo, fktp_cm_30_hi = fc$cum_hi,
             hosp_op_30 = ho$cum, hosp_op_30_lo = ho$cum_lo, hosp_op_30_hi = ho$cum_hi)
})))) 

## ---- 9f. BEFORE THE FIRST ADMISSION: primary care in the days before ----------------------------
# Any primary-care visit in the 30 days up to and including the admission day; one recording a
# cardiometabolic condition; a visit closed as a referral onward (FKP13 = 2, rujuk lanjut) in the 7 days
# before; any visit in the year before. Read from every primary-care record of these patients.
vis_pre <- visits |> filter(!is.na(date_kap)) |>
  transmute(pid = PSTV01, d = date_kap, cm = has_prefix(FKP15, CM_BACK), ref = FKP13 %in% 2)
pre_flags <- ix |> select(pid, arr) |> inner_join(vis_pre, by = "pid", relationship = "many-to-many") |>
  filter(d <= arr, d >= arr - 365) |> group_by(pid) |>
  summarise(any30 = any(d >= arr - 30), cm30 = any(cm & d >= arr - 30), ref7 = any(ref & d >= arr - 7), any365 = TRUE,
            .groups = "drop")
pre_ix <- ix |> left_join(pre_flags, by = "pid") |> mutate(across(c(any30, cm30, ref7, any365), f_))
pre_sum <- function(s) {
  out <- data.frame(n = nrow(s))
  for (m in c("any30", "cm30", "ref7", "any365")) {
    v <- ci_prop(s[[m]], s$w); out[[m]] <- v[1]; out[[paste0(m, "_lo")]] <- v[2]; out[[paste0(m, "_hi")]] <- v[3]
  }
  out
}
O$before <- bind_rows(cbind(year = "all", group = "All patients", pre_sum(pre_ix)),
                      bind_rows(lapply(sort(unique(pre_ix$y0)), function(y) cbind(year = as.character(y), group = "All patients", pre_sum(pre_ix[pre_ix$y0 == y, ])))),
                      bind_rows(lapply(sort(unique(na.omit(pre_ix$segment))), function(g) cbind(year = "all", group = g, pre_sum(pre_ix[f_(pre_ix$segment == g), ])))))

## ---- 9g. YEAR BY YEAR, WITH WHAT THE SAMPLE CAN SUPPORT -------------------------------------
# Approximate 95% intervals: for a share, from the sampled count (no design effect); for one-year survival,
# the Greenwood band. The trend test is a weighted logistic regression of the outcome on the discharge year,
# 2017-2023 (2016 carries prevalent patients), reported as the odds ratio per year.
O$year_ci <- bind_rows(lapply(sort(unique(ix$y0)), function(y) {
  s <- ix[ix$y0 == y, ]; a <- s[s$alive, ]; k <- km_grid(s$tt, s$ev, s$w, 1)
  pm <- ci_prop(s$mort30, s$w); pr <- ci_prop(a$re30, a$w)
  data.frame(year = y, n = nrow(s), alive_n = nrow(a),
             mort30 = pm[1], mort30_lo = pm[2], mort30_hi = pm[3],
             re30 = pr[1], re30_lo = pr[2], re30_hi = pr[3],
             surv1 = 100 * k$S, surv1_lo = 100 * k$lo, surv1_hi = 100 * k$hi, los_mean = wmean(s$los, s$w))
}))
trend_fit <- function(y, d) {
  d <- d[d$y0 %in% 2017:2023, ]
  d$yy <- d[[y]]; d$t <- d$y0 - 2017
  fit <- svyglm(yy ~ t, design = svydesign(ids = ~1, weights = ~w, data = d), family = quasibinomial())
  b <- coef(summary(fit))[2, ]
  data.frame(outcome = y, or_per_year = exp(b[["Estimate"]]), lo = exp(b[["Estimate"]] - 1.96 * b[["Std. Error"]]),
             hi = exp(b[["Estimate"]] + 1.96 * b[["Std. Error"]]), p = b[["Pr(>|t|)"]], n = nrow(d))
}
O$trend_test <- bind_rows(trend_fit("mort30", ix), trend_fit("re30", ix[ix$alive, ]), trend_fit("re90_same", ix[ix$alive, ]))

## ---- 9h. RECONCILIATION with the shared analyses (published inputs) ---------------------------
# Every heart-failure cell this file shares with the cardiovascular outcome engine and with NCD-E-20 is
# compared here. They read the same claims; the one rule that differs is named in the explanation.
PUB <- file.path(DATA, "published_inputs")
pub <- function(f) read.csv(file.path(PUB, f), stringsAsFactors = FALSE, check.names = FALSE)
eng <- pub("cv_engine_cv_outcomes_strata.csv") |> filter(condition == "hf")
c09 <- pub("ncd_e_20_c09_survival.csv") |> filter(group == "hf")
c10 <- pub("ncd_e_20_c10_back.csv") |> filter(group == "hf")
c7c <- pub("ncd_e_20_c07b_flow_condition.csv") |> filter(group == "hf")
c7n <- pub("ncd_e_20_c07b_flow_nodes.csv") |> filter(panel == "hf")
einc <- pub("cv_engine_cv_incidence.csv") |> filter(condition == "hf")
# R with the follow-up NOT stopped at a membership lapse (what the published survival run does in practice)
cell_diff <- function(metric) {
  j <- O$strata |> inner_join(eng, by = c("dimension", "group", "year"), suffix = c("", ".pub"))
  c(cells = nrow(j), max_abs_diff = max(abs(j[[metric]] - j[[paste0(metric, ".pub")]]), na.rm = TRUE))
}
sa <- O$strata[O$strata$dimension == "all" & O$strata$year == "all", ]
ea <- eng[eng$dimension == "all" & eng$year == "all", ]
fs <- O$flow_summary
bk <- function(o, t) O$back$cum[O$back$outcome == o & O$back$time == t]
pb <- function(o, t) c10$cum[c10$outcome == o & c10$time == t]
inc23 <- O$inc_allages$per100k[O$inc_allages$dimension == "all" & O$inc_allages$year == 2023]
O$xcheck <- data.frame(
  measure = c("First heart-failure admissions, sampled", "First heart-failure admissions, weighted",
              "Died in hospital within 30 days, %", "Died in hospital at the first admission, %",
              "Readmitted within 30 days, any cause, %", "Readmitted within 90 days for heart failure, %",
              "Admission claim names a primary-care visit (FKP02), %", "Mean length of stay, days",
              "Alive one year after the discharge year, %", "Alive six years after the discharge year, %",
              "Seen in primary care within 30 days of discharge, any reason, %",
              "Seen in primary care within 30 days, cardiometabolic visit, %", "Seen at a hospital clinic within 30 days, %",
              "Flow cohort: people first recorded with heart failure 2021-2022", "Flow: first seen in primary care, %",
              "Flow: referred at the first primary-care visit, % of these", "Flow: back in primary care after hospital, %",
              "Flow: no further contact after hospital, %",
              "First admissions per 100,000 members (all ages), 2023", "First admissions per 100,000 ADULT members, 2023"),
  this_report = c(sa$n, sa$weighted, sa$mort30, sa$died_year0, sa$re30, sa$re90_same, sa$via_fktp, sa$los_mean,
                  100 * O$km$S[O$km$time == 1], 100 * O$km$S[O$km$time == 6],
                  bk("fktp_any", 30), bk("fktp_cm", 30), bk("hosp_op", 30),
                  fs$n_raw, fs$pc_first, fs$ref0_of_pc, fs$back_of_hosp, fs$none_of_hosp,
                  inc23, O$inc$per100k[O$inc$dimension == "all" & O$inc$year == 2023]),
  published = c(ea$n, ea$weighted, ea$mort30, ea$died_year0, ea$re30, ea$re90_same, ea$via_fktp, ea$los_mean,
                100 * c09$S[c09$time == 1], 100 * c09$S[c09$time == 6],
                pb("fktp_any", 30), pb("fktp_cm", 30), pb("hosp_op", 30),
                c7c$n_raw, c7c$pc_first, c7c$ref0_of_pc, c7c$back_of_hosp, c7c$none_of_hosp,
                einc$per100k[einc$dimension == "all" & einc$year == 2023], einc$per100k[einc$dimension == "all" & einc$year == 2023]),
  source = c(rep("cardiovascular outcome engine", 8), "NCD-E-20 c09", "NCD-E-20 c09",
             rep("NCD-E-20 c10", 3), rep("NCD-E-20 c07b", 5), "cardiovascular outcome engine", "cardiovascular outcome engine"),
  stringsAsFactors = FALSE)
O$xcheck$difference <- O$xcheck$this_report - O$xcheck$published
O$xcheck$explanation <- ifelse(abs(O$xcheck$difference) < 1e-6, "identical",
  ifelse(grepl("^Alive", O$xcheck$measure),
         "survival definitions differ",
         "this report divides by adult members (the numerator is adults); the engine divides by members of all ages"))
O$xcheck_cells <- data.frame(
  check = c(paste("group cells,", c("died in hospital within 30 days", "died in hospital at the first admission", "readmitted within 30 days", "readmitted within 90 days for heart failure", "admission claim names a primary-care visit", "mean length of stay", "weighted first admissions")),
            "admission rates (all ages), every group and year", "patient-flow nodes, weighted", "survival curve, every year",
            "return-to-care curves, every outcome and day"),
  rbind(cell_diff("mort30"), cell_diff("died_year0"), cell_diff("re30"), cell_diff("re90_same"), cell_diff("via_fktp"),
        cell_diff("los_mean"), cell_diff("weighted"),
        local({ j <- O$inc_allages |> inner_join(einc, by = c("dimension", "group", "year"), suffix = c("", ".pub"))
                c(cells = nrow(j), max_abs_diff = max(abs(j$per100k - j$per100k.pub))) }),
        local({ j <- O$flow_nodes |> inner_join(c7n, by = "node", suffix = c("", ".pub"))
                c(cells = nrow(j), max_abs_diff = max(abs(j$weighted - j$weighted.pub))) }),
        local({ j <- O$km |> inner_join(c09, by = "time", suffix = c("", ".pub"))
                c(cells = nrow(j), max_abs_diff = max(abs(j$S - j$S.pub))) }),
        local({ j <- O$back |> inner_join(c10, by = c("outcome", "time"), suffix = c("", ".pub"))
                c(cells = nrow(j), max_abs_diff = max(abs(j$cum - j$cum.pub))) })))

## ---- 9i. EVERY ADMISSION BY YEAR: first and repeat admissions (PI, 10 October 2026) ------------
# The burden chapter counts deaths per admission over EVERY admission; the outcome chapter follows each patient's
# FIRST admission. To read the two together: every heart-failure admission (the admission-diagnosis rule of the
# index cohort), adults, discharged 2016-2024, is a FIRST admission when it is the patient's first heart-failure
# episode since 2015 and a REPEAT admission otherwise. Death in hospital during the stay (any length) and within a
# stay of 30 days, weighted by the membership weight of the discharge year, 95% CI (svyciprop logit); readmission
# = the next episode of any cause within 30 days of a live discharge, as for the first admission (section 4), for
# discharges 2016-2023 (a 2024 discharge has no complete 30 days). The trend tests (death within a 30-day stay
# 2017-2024, readmission 2017-2023) cluster on the patient because one patient can have several admissions.
adm <- ep[ep$hf, ] |> arrange(pid, arr, dis) |> group_by(pid) |> mutate(k = row_number()) |> ungroup() |>
  mutate(y0 = yr(dis), first = k == 1) |>
  inner_join(mem |> select(pid, year, w, dob), by = c("pid", "y0" = "year")) |>
  mutate(age = yr(arr) - yr(dob)) |> filter(yr(arr) >= 2016, y0 %in% 2016:2024, !is.na(age), age >= 18)
adm_nxt <- adm |> filter(alive) |> select(pid, dis0 = dis) |> distinct() |>
  inner_join(ep |> select(pid, arr), by = "pid", relationship = "many-to-many") |> filter(arr > dis0) |>
  group_by(pid, dis0) |> summarise(dd = min(as.numeric(arr - dis0)), .groups = "drop")
adm <- adm |> left_join(adm_nxt, by = c("pid", "dis" = "dis0")) |>
  mutate(died30 = as.integer(died & los <= 30), re30 = as.integer(alive & coalesce(dd, 1e6) <= 30))
cell_adm <- function(s) {
  m <- ci_prop(as.integer(s$died), s$w); m30 <- ci_prop(s$died30, s$w)
  a <- s[s$alive & s$y0 <= 2023, ]
  r <- if (nrow(a) >= MIN_N) ci_prop(a$re30, a$w) else rep(NA_real_, 3)
  data.frame(n = nrow(s), weighted = sum(s$w), died = m[1], died_lo = m[2], died_hi = m[3],
             died30 = m30[1], died30_lo = m30[2], died30_hi = m30[3], alive_n = nrow(a),
             re30 = r[1], re30_lo = r[2], re30_hi = r[3], los_mean = wmean(s$los, s$w))
}
O$adm_year <- bind_rows(lapply(2016:2024, function(y) {
  s <- adm[adm$y0 == y, ]
  bind_rows(cbind(year = y, type = "All admissions", cell_adm(s)),
            cbind(year = y, type = "First admission", cell_adm(s[s$first, ])),
            cbind(year = y, type = "Repeat admission", cell_adm(s[!s$first, ])))
}))
O$adm_repeat_share <- bind_rows(lapply(2016:2024, function(y) {
  s <- adm[adm$y0 == y, ]; r <- ci_prop(as.integer(!s$first), s$w)
  data.frame(year = y, n = nrow(s), repeat_pct = r[1], repeat_lo = r[2], repeat_hi = r[3])
}))
adm_trend <- function(s, lab, outcome = "died30") {
  s <- if (outcome == "re30") s[s$alive & s$y0 %in% 2017:2023, ] else s[s$y0 %in% 2017:2024, ]
  s$yy <- s[[outcome]]; s$t <- s$y0 - 2017
  fit <- svyglm(yy ~ t, design = svydesign(ids = ~pid, weights = ~w, data = s), family = quasibinomial())
  b <- coef(summary(fit))[2, ]
  data.frame(type = lab, outcome = outcome, or_per_year = exp(b[["Estimate"]]), lo = exp(b[["Estimate"]] - 1.96 * b[["Std. Error"]]),
             hi = exp(b[["Estimate"]] + 1.96 * b[["Std. Error"]]), p = b[["Pr(>|t|)"]], n = nrow(s))
}
O$adm_trend <- bind_rows(lapply(c("died30", "re30"), function(o)
  bind_rows(adm_trend(adm, "All admissions", o), adm_trend(adm[adm$first, ], "First admission", o),
            adm_trend(adm[!adm$first, ], "Repeat admission", o))))
# How often an in-hospital death at the first admission reaches the membership file (death year in the discharge
# year or the next), by discharge year: the year-by-year survival curves are only as complete as this.
O$death_record_year <- ix |> filter(died) |> group_by(year = y0) |>
  summarise(died_in_hospital = n(), with_death_year = sum(!is.na(dyr) & dyr >= y0 & dyr <= y0 + 1), .groups = "drop") |>
  mutate(pct = 100 * with_death_year / died_in_hospital)
# Kaplan-Meier by year of discharge: each cohort its own curve, followed to the end of 2024 (PI, 10 October 2026)
O$km_year <- bind_rows(lapply(sort(unique(ix$y0)), function(y) {
  s <- ix[ix$y0 == y, ]
  cbind(year = y, n = nrow(s), km_grid(s$tt, s$ev, s$w, 0:(FOLLOW_END - y)))
}))

## ---- 9j. HAZARD RATIOS FOR DEATH AFTER A FIRST ADMISSION (PI comment 8fa10a453f29df3e, 10 October 2026) ----
# Death is known by calendar year, so the hazard model is discrete-time: one row per patient and year of follow-up
# (interval 0 = the discharge year), complementary log-log link with one intercept per interval; the exponentiated
# coefficients are hazard ratios under proportional hazards on the annual scale. Mutually adjusted for age band, sex,
# membership segment, island group and year of discharge (linear, per year); survey-weighted, clustered on the patient.
# A sensitivity model keeps the 2018-2023 cohorts, whose death record is more complete (section 9i).
pp_of <- function(d) d |> mutate(k_end = as.integer(floor(tt))) |>
  select(pid, w, ev, k_end, age_band, sex, segment, island, y0) |>
  filter(!is.na(age_band), !is.na(sex), !is.na(segment), !is.na(island)) |>
  mutate(island = ifelse(island %in% c("Maluku", "Papua"), "Maluku and Papua", island),
         age_band = relevel(factor(age_band), "18 to 39"), sex = relevel(factor(sex), "Male"),
         segment = relevel(factor(segment), "Formal-sector employee"), island = relevel(factor(island), "Java"),
         yr_c = y0 - 2016) |>
  tidyr::uncount(k_end + 1L, .id = "k") |> mutate(k = factor(k - 1L), event = as.integer(ev == 1 & as.integer(as.character(k)) == k_end))
hr_fit <- function(d, label) {
  pp <- pp_of(d)
  fit <- svyglm(event ~ k + age_band + sex + segment + island + yr_c, family = quasibinomial(link = "cloglog"),
                design = svydesign(ids = ~pid, weights = ~w, data = pp))
  cf <- coef(summary(fit)); cf <- cf[!grepl("^\\(Intercept\\)|^k", rownames(cf)), , drop = FALSE]
  data.frame(model = label, term = rownames(cf), hr = exp(cf[, 1]), lo = exp(cf[, 1] - 1.96 * cf[, 2]),
             hi = exp(cf[, 1] + 1.96 * cf[, 2]), p = cf[, 4], patients = n_distinct(pp$pid), deaths = sum(pp$event),
             row.names = NULL)
}
O$hr <- bind_rows(hr_fit(ix, "All cohorts, 2016-2023"), hr_fit(ix[ix$y0 >= 2018, ], "Cohorts 2018-2023")) |>
  mutate(variable = case_when(startsWith(term, "age_band") ~ "Age", startsWith(term, "sex") ~ "Sex",
                              startsWith(term, "segment") ~ "Membership segment", startsWith(term, "island") ~ "Island group",
                              term == "yr_c" ~ "Year of discharge"),
         group = case_when(term == "yr_c" ~ "Per later year", TRUE ~ sub("^(age_band|sex|segment|island)", "", term)))

## ---- 10. WRITE --------------------------------------------------------------------
for (nm in c("cohort", "strata", "km", "km_group", "inc", "inc_allages", "gap", "back", "flow_steps", "flow_nodes",
             "flow_summary", "def", "death_record", "age_mix", "inc_pooled", "mort_std", "back_group", "before",
             "year_ci", "trend_test", "xcheck", "xcheck_cells", "inc_std_year", "death_record_group",
             "adm_year", "adm_repeat_share", "adm_trend", "km_year", "death_record_year", "markov", "markov_entry", "hr")) {
  write.csv(O[[nm]], file.path(OUTO, paste0(nm, ".csv")), row.names = FALSE)
}
message(sprintf("03_outcomes: %d first heart-failure admissions (%.0f weighted); flow panel %d people",
                nrow(ix), sum(ix$w), nrow(fl)))
