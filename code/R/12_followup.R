## ============================================================================
## NCD-E-06  STEP 12: OUTPATIENT FOLLOW-UP AND READMISSION AFTER A LIVE DISCHARGE
##
## The PI asked (15 October 2026) for follow-up after a discharge to be read as one total first,
## an outpatient visit within 30 days in primary care (FKTP) or at a hospital clinic (FKRTL outpatient)
## counted together, and only then by place: primary care only, hospital clinic only, both. A return as an
## inpatient is a readmission, not follow-up; readmission within one year is added as a performance
## indicator. Every measure by year of discharge, membership segment, age band and island group, with 95%
## intervals. The same script runs on the stroke card (NCD-N-04, R/06_followup.R).
##
## Runs after R/03_outcomes.R in the same environment (it reads back_idx, tp_back, op_back, ix, active, ci_prop(),
## back_one(), MIN_N, DIMS). Builds list FU and writes every table to outputs/followup/*.csv, which the deck also
## reads. Alone, with analysis/ as the working directory:  source("R/03_outcomes.R"); source("R/12_followup.R")
## ============================================================================
if (!exists("back_idx") || !exists("ix")) source(if (dir.exists("R")) "R/03_outcomes.R" else "analysis/R/03_outcomes.R", local = TRUE)
READMIT_ANY <- 30
# days to the first primary-care visit and the first hospital outpatient claim, within 180 days, as section 7
first_dd <- function(src) {
  back_idx |> select(pid, dis) |> inner_join(src |> select(pid, d), by = "pid", relationship = "many-to-many") |>
    filter(d > dis, d <= dis + 180) |> group_by(pid) |> summarise(dd = min(as.numeric(d - dis)), .groups = "drop")
}
base <- back_idx |>
  left_join(first_dd(tp_back) |> rename(dd_fktp_any = dd), by = "pid") |>
  left_join(first_dd(op_back) |> rename(dd_hosp_op = dd), by = "pid")

## ---- 1. DECISIONS (each one changes a number; change it here and knit) ------------------------
# Follow-up window: an outpatient record dated 1 to 30 days after the discharge day.
FU_DAYS <- 30
# Who is followed: the live discharges of R/03_outcomes.R section 7 (back_idx) who were alive and still members on
# day 30 (base$cens, the day an in-hospital death, the end of 2024 or a lapsed membership stops follow-up, is
# 30 or more). A patient who died or left JKN before day 30 could not be seen and is not counted as unseen.
# The parts (primary care only, hospital clinic only, both) then add up to the total exactly.
# Readmission: a later inpatient episode arriving 1 to 30 and 1 to 365 days after a live discharge, any cause,
# over every live discharge of the outcome cohort (ix, as the 30-day readmission of Pillar J). A death before
# a readmission counts as not readmitted, so the share is a cumulative incidence with death as a competing
# event; discharges end in 2023 and claims run to the end of 2024, so no one is cut short by the end of data.
# A member whose membership lapses cannot be readmitted under JKN, so the one-year share is a floor; ra_lapse
# counts the patients with no active membership in the year after discharge and no death recorded by then.
# (Keeping only patients active the year after is no check: it drops the patients who died, who are readmitted
# more often, and gives a lower share for that reason.)
READMIT_YEAR <- 365

## ---- 2. FOLLOW-UP WITHIN 30 DAYS: the total, then by place ------------------------------------------
fu <- base |> filter(cens >= FU_DAYS) |>
  mutate(fk = f_(dd_fktp_any <= FU_DAYS), hs = f_(dd_hosp_op <= FU_DAYS),
         op_any = as.integer(fk | hs), fktp_only = as.integer(fk & !hs), hosp_only = as.integer(hs & !fk),
         both = as.integer(fk & hs), none = as.integer(!fk & !hs), fktp_any = as.integer(fk), hosp_any = as.integer(hs))
stopifnot(all(fu$fktp_only + fu$hosp_only + fu$both == fu$op_any), all(fu$op_any + fu$none == 1))
FU_M <- c("op_any", "fktp_only", "hosp_only", "both", "none", "fktp_any", "hosp_any")

## ---- 3. READMISSION WITHIN 30 DAYS AND ONE YEAR ------------------------------------------------------
ra <- ix |> filter(alive) |>
  left_join(active |> transmute(pid, y0 = year - 1L, act_next = TRUE), by = c("pid", "y0")) |>
  mutate(re30 = as.integer(f_(dd_any <= READMIT_ANY)), re365 = as.integer(f_(dd_any <= READMIT_YEAR)),
         act_next = coalesce(act_next, FALSE), lapse = as.integer(!act_next & !(dy <= y0 + 1L)))
RA_M <- c("re30", "re365")

## ---- 4. EVERY MEASURE BY GROUP, POOLED AND YEAR BY YEAR, WITH 95% INTERVALS ---------------------------
shares <- function(s, ms) {
  if (nrow(s) < MIN_N) return(NULL)
  bind_rows(lapply(ms, function(m) { v <- ci_prop(s[[m]], s$w)
    data.frame(measure = m, pct = v[1], lo = v[2], hi = v[3], n = nrow(s), weighted = sum(s$w)) }))
}
by_group <- function(d, ms) {
  one <- function(s, dim, g, y) { r <- shares(s, ms); if (!is.null(r)) cbind(dimension = dim, group = g, year = y, r) }
  out <- list(one(d, "all", "All patients", "all"))
  for (dim in c("segment", "age", "island")) for (g in sort(unique(na.omit(d[[DIMS[[dim]]]]))))
    out[[length(out) + 1]] <- one(d[f_(d[[DIMS[[dim]]]] == g), ], dim, g, "all")
  for (y in sort(unique(d$y0))) {
    s <- d[d$y0 == y, ]
    out[[length(out) + 1]] <- one(s, "all", "All patients", as.character(y))
    for (g in sort(unique(na.omit(s$segment)))) out[[length(out) + 1]] <- one(s[f_(s$segment == g), ], "segment", g, as.character(y))
  }
  bind_rows(out)
}
fu_strata <- by_group(fu, FU_M)
ra_strata <- by_group(ra, RA_M)
ra_lapse <- shares(ra, "lapse")                                 # no membership the year after, no death recorded
# the 30-day readmission here is the one of Pillar J (O$strata), over the same patients
stopifnot(abs(ra_strata$pct[ra_strata$dimension == "all" & ra_strata$year == "all" & ra_strata$measure == "re30"] -
                O$strata$re30[O$strata$dimension == "all" & O$strata$year == "all"]) < 1e-9)

## ---- 5. THE FIRST OUTPATIENT VISIT DAY BY DAY (weighted Kaplan-Meier, censored as Figure J.5) -----------
op_any_src <- bind_rows(tp_back |> select(pid, d), op_back |> select(pid, d))
fu_curve <- bind_rows(cbind(outcome = "op_any", back_one(op_any_src, rep(TRUE, nrow(op_any_src)))),
                      cbind(outcome = "hosp_op", back_one(op_back, rep(TRUE, nrow(op_back)))),
                      cbind(outcome = "fktp_any", back_one(tp_back, rep(TRUE, nrow(tp_back)))))
fu_cohort <- data.frame(step = c("live discharges (R/03_outcomes.R section 7)", "alive and still members on day 30",
                                 "live discharges of the outcome cohort (readmission)"),
                        n = c(nrow(base), nrow(fu), nrow(ra)), weighted = c(sum(base$w), sum(fu$w), sum(ra$w)))

## ---- 6. EVERYTHING THE REPORT AND THE DECK READ ------------------------------------------------------
FU <- list(fu_strata = fu_strata, ra_strata = ra_strata, ra_lapse = ra_lapse, fu_curve = fu_curve, fu_cohort = fu_cohort)
OUTF <- file.path(dirname(DATA), "outputs", "followup")
dir.create(OUTF, recursive = TRUE, showWarnings = FALSE)
for (nm in names(FU)) write.csv(FU[[nm]], file.path(OUTF, paste0(nm, ".csv")), row.names = FALSE)
message(sprintf("12_followup: %d live discharges followed 30 days, %d for readmission", nrow(fu), nrow(ra)))
