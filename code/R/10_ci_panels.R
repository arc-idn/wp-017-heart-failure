## ============================================================================
## NCD-E-06  CONFIDENCE INTERVALS FOR THE YEARLY AND AGE-SEX PANELS (PI comment, 12 October 2026: "a CI band every time it is possible")
## Weighted patient totals with survey-design intervals (patient as cluster); rates divide by the published member counts held fixed.
## Outputs: P12_year_ci.csv, P13_pyramid_ci.csv, P14_visits_dist.csv
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(survey) })
source("R/01_clean.R")
OUT <- if (dir.exists("outputs/tables")) "outputs/tables" else "analysis/outputs/tables"
tabl <- function(f) read.csv(file.path(OUT, f), check.names = FALSE)
mem <- tabl("A2_prev_rate.csv")[, c("yr", "jkn")]; mem2 <- tabl("A3_incidence.csv")[, c("yr", "jkn")]
tot_by <- function(df, by, label, members) {
  df$one <- 1; des <- svydesign(ids = ~pid, weights = ~w, data = df)
  r <- svyby(~one, as.formula(paste("~", by)), des, svytotal); names(r) <- c("key", "total", "se")
  r$lo <- r$total - 1.96*r$se; r$hi <- r$total + 1.96*r$se; r$series <- label
  r$members <- members$jkn[match(r$key, members$yr)]; r
}
py <- hf_claims |> distinct(pid, yr, .keep_all = TRUE) |> select(pid, yr, w)
pl <- hf_claims |> distinct(pid, yr, lvl, .keep_all = TRUE) |> select(pid, yr, lvl, w)
new <- hf_patients |> transmute(pid, yr = first_yr, w)
out <- bind_rows(tot_by(py, "yr", "Patients served", mem), tot_by(new, "yr", "Newly served patients", mem2),
  tot_by(pl[pl$lvl == "RJ", ], "yr", "Outpatient patients", mem), tot_by(pl[pl$lvl == "RI", ], "yr", "Inpatient patients", mem))
out <- out |> mutate(rate = 1e5*total/members, rate_lo = 1e5*lo/members, rate_hi = 1e5*hi/members)
write.csv(out, file.path(OUT, "P12_year_ci.csv"), row.names = FALSE)
hf_patients$one <- 1; des <- svydesign(ids = ~pid, weights = ~w, data = hf_patients)
pyr <- svyby(~one, ~ageband + sex_lab, des, svytotal); names(pyr) <- c("ageband", "sex", "total", "se")
pyr$lo <- pyr$total - 1.96*pyr$se; pyr$hi <- pyr$total + 1.96*pyr$se
write.csv(pyr, file.path(OUT, "P13_pyramid_ci.csv"), row.names = FALSE)
v <- hf_patients |> mutate(cat = cut(n_rj, c(-1, 0, 1, 3, 5, Inf), labels = c("0", "1", "2 to 3", "4 to 5", "6 or more"))) |> count(cat)
write.csv(v, file.path(OUT, "P14_visits_dist.csv"), row.names = FALSE)
print(out |> filter(series %in% c("Patients served")) |> mutate(across(where(is.numeric), ~round(., 1))) |> select(key, total, lo, hi, rate, rate_lo, rate_hi))
print(v)
## weighted share of patients by number of outpatient visits, with survey-design intervals (the deck panel is weighted)
hp2 <- hf_patients |> mutate(cat = as.character(cut(n_rj, c(-1, 0, 1, 3, 5, Inf), labels = c("0", "1", "2 to 3", "4 to 5", "6 or more"))))
d2 <- svydesign(ids = ~pid, weights = ~w, data = hp2)
vw <- do.call(rbind, lapply(c("0", "1", "2 to 3", "4 to 5", "6 or more"), function(k) { r <- svyciprop(eval(bquote(~I(cat == .(k)))), d2, method = "logit"); ci <- confint(r)
  data.frame(cat = k, n = sum(hp2$cat == k), pct = 100*as.numeric(r), lo = 100*ci[1], hi = 100*ci[2]) }))
write.csv(vw, file.path(OUT, "P14_visits_dist.csv"), row.names = FALSE)
print(vw)
