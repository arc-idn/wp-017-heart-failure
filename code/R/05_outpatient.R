## ============================================================================
## NCD-E-06  OUTPATIENT ANALYSIS (adds to the report's pillars; run from analysis/ as working directory)
## Most heart-failure data are hospital outpatient: 92.4% of claims and 60.3% (weighted) of patients use outpatient care only.
## Reads hf_claims and hf_patients from R/01_clean.R and writes outputs/tables/P*.csv. PSTV15 weights; 95% CIs from the survey design
## (patient as cluster, logit scale for proportions). Nothing here changes an existing number.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(survey); library(survival) })
source("R/01_clean.R")
OUT <- if (dir.exists("outputs/tables")) "outputs/tables" else "outputs"
des <- svydesign(ids = ~pid, weights = ~w, data = hf_patients |> mutate(grp = ifelse(any_ri, "Ever admitted", "Outpatient care only")))
pc <- function(f, d) { r <- svyciprop(f, d, method = "logit"); ci <- confint(r); data.frame(pct = 100*as.numeric(r), lo = 100*ci[1], hi = 100*ci[2]) }
grp <- c("Outpatient care only", "Ever admitted")
## P1 who is in each group --------------------------------------------------------------
vars <- list(
  "Aged 65 or older"            = ~I(age >= 65),
  "Aged under 55"               = ~I(age < 55),
  "Female"                      = ~I(sex_lab == "Perempuan"),
  "Non-PBI segment"             = ~I(pbi == "Non-PBI"),
  "Lives on Java"               = ~I(island == "Jawa"),
  "Lives in Maluku or Papua"    = ~I(island == "Maluku-Papua"),
  "Systolic subtype (I50.0)"    = ~I(ever_systolic),
  "Hypertensive subtype"        = ~I(ever_htnhd & !ever_systolic & !ever_diastolic),
  "First recorded 2017 or later"= ~I(first_yr >= 2017)
)
P1 <- do.call(rbind, lapply(grp, function(g) {
  d <- subset(des, grp == g)
  do.call(rbind, lapply(names(vars), function(v) cbind(group = g, measure = v, pc(vars[[v]], d))))
}))
P1 <- rbind(P1, do.call(rbind, lapply(grp, function(g) { d <- hf_patients[(hf_patients$any_ri) == (g == "Ever admitted"), ]
  data.frame(group = g, measure = "Patients (n, weighted)", pct = nrow(d), lo = sum(d$w), hi = NA) })))
write.csv(P1, file.path(OUT, "P1_outpatient_profile.csv"), row.names = FALSE)
## P2 outpatient visits per patient ----------------------------------------------------------
hp <- hf_patients |> mutate(grp = ifelse(any_ri, "Ever admitted", "Outpatient care only"), rj = n_rj)
wq <- function(x, w, p) { o <- order(x); cw <- cumsum(w[o])/sum(w); x[o][which(cw >= p)[1]] }
P2 <- do.call(rbind, lapply(c(grp, "All patients"), function(g) {
  d <- if (g == "All patients") hp else hp[hp$grp == g, ]
  dd <- svydesign(ids = ~pid, weights = ~w, data = d)
  data.frame(group = g, n = nrow(d), weighted = sum(d$w), mean_visits = as.numeric(svymean(~rj, dd)), median_visits = wq(d$rj, d$w, .5), p90_visits = wq(d$rj, d$w, .9),
    pct_none = pc(~I(rj == 0), dd)$pct, pct_2plus = pc(~I(rj >= 2), dd)$pct, pct_2plus_lo = pc(~I(rj >= 2), dd)$lo, pct_2plus_hi = pc(~I(rj >= 2), dd)$hi, pct_6plus = pc(~I(rj >= 6), dd)$pct)
}))
write.csv(P2, file.path(OUT, "P2_outpatient_visits.csv"), row.names = FALSE)
## gap between consecutive outpatient visits (days), patients with two or more visits
rj <- hf_claims |> filter(lvl == "RJ") |> arrange(pid, d) |> group_by(pid) |> mutate(gap = as.numeric(d - lag(d))) |> ungroup() |> filter(!is.na(gap))
rjp <- rj |> group_by(pid) |> summarise(med_gap = median(gap), w = first(w), .groups = "drop") |> left_join(hp |> select(pid, grp), by = "pid")
P2b <- do.call(rbind, lapply(c(grp, "All patients"), function(g) { d <- if (g == "All patients") rjp else rjp[rjp$grp == g, ]
  data.frame(group = g, patients_2plus = nrow(d), median_of_median_gaps_days = wq(d$med_gap, d$w, .5), p25 = wq(d$med_gap, d$w, .25), p75 = wq(d$med_gap, d$w, .75)) }))
write.csv(P2b, file.path(OUT, "P2b_outpatient_gaps.csv"), row.names = FALSE)
## P3 patients with an outpatient and an inpatient claim, by year -----------------------------------
P3 <- hf_claims |> filter(yr >= 2017) |> group_by(yr, lvl) |> summarise(patients_sample = n_distinct(pid), claims_sample = n(), patients_weighted = sum(!duplicated(pid) * w), .groups = "drop")
P3 <- hf_claims |> filter(yr >= 2017) |> distinct(pid, yr, lvl, .keep_all = TRUE) |> group_by(yr, lvl) |> summarise(patients_sample = n(), patients_weighted = sum(w), .groups = "drop") |>
  left_join(hf_claims |> filter(yr >= 2017) |> group_by(yr, lvl) |> summarise(claims_sample = n(), claims_weighted = sum(w), .groups = "drop"), by = c("yr", "lvl"))
write.csv(P3, file.path(OUT, "P3_setting_by_year.csv"), row.names = FALSE)
## P4 time from the first outpatient heart-failure contact to the first admission ------------------------
first <- hf_claims |> arrange(pid, d) |> group_by(pid) |> summarise(d0 = first(d), lvl0 = first(lvl), ri1 = suppressWarnings(min(d[lvl == "RI"])), w = first(w), y0 = as.integer(format(first(d), "%Y")), .groups = "drop")
ent <- first |> filter(lvl0 == "RJ", y0 >= 2017, y0 <= 2023) |> mutate(ev = is.finite(as.numeric(ri1)), tt = ifelse(ev, as.numeric(ri1 - d0), as.numeric(as.Date("2024-12-31") - d0)) / 30.4375)
ent <- ent |> mutate(tt = pmax(tt, 0.0001))
dk <- svydesign(ids = ~pid, weights = ~w, data = ent)
km <- svykm(Surv(tt, ev) ~ 1, dk, se = TRUE)
at <- c(3, 6, 12, 24, 36, 48)
kk <- sapply(at, function(a) { s <- stepfun(km$time, c(1, km$surv)); se <- tryCatch(stepfun(km$time, c(0, attr(km, "varlog")))(a), error = function(e) NA); c(1 - s(a), se) })
ci_ <- confint(km, parm = at, level = .95)
P4 <- data.frame(months = at, admitted_pct = 100*(1 - sapply(at, function(a) stepfun(km$time, c(1, km$surv))(a))), at_risk_n = nrow(ent), weighted = sum(ent$w), ever_admitted_by_end_pct = 100*weighted.mean(ent$ev, ent$w))
if (!is.null(dim(ci_))) { P4$lo <- 100*(1 - ci_[, 2]); P4$hi <- 100*(1 - ci_[, 1]) }
write.csv(P4, file.path(OUT, "P4_time_to_first_admission.csv"), row.names = FALSE)
## monthly curve for the figure
mm <- 0:60; ff <- stepfun(km$time, c(1, km$surv)); cc <- confint(km, parm = mm[-1], level = .95)
write.csv(data.frame(months = mm, admitted = 100*(1 - ff(mm)), lo = c(0, 100*(1 - cc[, 2])), hi = c(0, 100*(1 - cc[, 1]))), file.path(OUT, "P4_curve.csv"), row.names = FALSE)
## P5 outpatient spending ----------------------------------------------------------------------------------
cp <- hf_claims |> filter(lvl == "RJ") |> group_by(pid) |> summarise(cost_rj = sum(cost, na.rm = TRUE), w = first(w), .groups = "drop") |> right_join(hp |> select(pid, grp, any_ri), by = "pid") |> mutate(cost_rj = ifelse(is.na(cost_rj), 0, cost_rj), w = coalesce(w, hp$w[match(pid, hp$pid)]))
cp$w <- hp$w[match(cp$pid, hp$pid)]
tot <- sum(cp$cost_rj * cp$w); o <- order(-cp$cost_rj); cs <- cumsum((cp$cost_rj * cp$w)[o])/tot; cw <- cumsum(cp$w[o])/sum(cp$w)
P5 <- data.frame(measure = c("Outpatient spending, Rp billion (weighted)", "Mean outpatient spending per patient, Rp (weighted)", "Share of outpatient spending taken by the costliest 10% of patients (%)", "Share taken by the costliest 1% (%)", "Mean paid amount per outpatient claim, Rp", "Mean outpatient spending per patient among outpatient-only patients, Rp", "Mean outpatient spending per patient among ever-admitted patients, Rp"),
  value = c(tot/1e9, tot/sum(cp$w), 100*cs[which(cw >= .1)[1]], 100*cs[which(cw >= .01)[1]], weighted.mean(hf_claims$cost[hf_claims$lvl == "RJ"], hf_claims$w[hf_claims$lvl == "RJ"], na.rm = TRUE),
    weighted.mean(cp$cost_rj[!cp$any_ri], cp$w[!cp$any_ri]), weighted.mean(cp$cost_rj[cp$any_ri], cp$w[cp$any_ri])))
write.csv(P5, file.path(OUT, "P5_outpatient_spend.csv"), row.names = FALSE)
## P6 share of patients with outpatient care only, by segment and island -------------------------------------------
sh <- function(by) do.call(rbind, lapply(sort(unique(hf_patients[[by]])), function(v) { d <- subset(des, hf_patients[[by]] == v); r <- pc(~I(!any_ri), d); data.frame(dimension = by, group = v, n = sum(hf_patients[[by]] == v), r) }))
P6 <- rbind(sh("seg_lab"), sh("island"), sh("ageband"))
write.csv(P6, file.path(OUT, "P6_outpatient_only_share.csv"), row.names = FALSE)
## P7 death recorded on the membership file, by group -----------------------------------------------------------
P7 <- do.call(rbind, lapply(grp, function(g) { d <- subset(des, grp == g); cbind(group = g, pc(~I(!is.na(dyear)), d)) }))
write.csv(P7, file.path(OUT, "P7_death_recorded_by_group.csv"), row.names = FALSE)
cat("done\n")
