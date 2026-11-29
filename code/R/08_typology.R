## ============================================================================
## NCD-E-06  PATIENT TYPOLOGY (PI comment, 12 October 2026): five trajectories from the order of hospital outpatient and inpatient claims.
## Uses hf_claims and hf_patients from R/01_clean.R. PSTV15 weights, 95% CIs from the survey design (patient as cluster).
##   1 Outpatient only                      no inpatient claim
##   2 Outpatient first, admitted, stayed   first claim outpatient, admitted, no outpatient claim after the first discharge
##   3 Outpatient first, admitted, returned first claim outpatient, admitted, an outpatient claim after the first discharge
##   4 Admitted first, no outpatient after  first claim inpatient, no outpatient claim after the first discharge
##   5 Admitted first, then outpatient      first claim inpatient, an outpatient claim after the first discharge
## Follow-up ends on 31 December 2024: a patient discharged late in 2024 cannot show a later outpatient claim.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(survey) })
source("R/01_clean.R")
OUT <- if (dir.exists("outputs/tables")) "outputs/tables" else "analysis/outputs/tables"
cl <- hf_claims |> arrange(pid, d)
first <- cl |> group_by(pid) |> summarise(lvl0 = first(lvl), .groups = "drop")
adm1 <- cl |> filter(lvl == "RI") |> group_by(pid) |> summarise(dis1 = dis[which.min(d)], .groups = "drop")
rj_after <- cl |> filter(lvl == "RJ") |> inner_join(adm1, by = "pid") |> filter(d > dis1) |> distinct(pid) |> mutate(back = TRUE)
typ <- hf_patients |> left_join(first, by = "pid") |> left_join(adm1, by = "pid") |> left_join(rj_after, by = "pid") |>
  mutate(back = coalesce(back, FALSE),
         type_grp = case_when(!any_ri ~ "1 Outpatient only",
                              lvl0 == "RJ" & !back ~ "2 Outpatient first, admitted, no outpatient visit after",
                              lvl0 == "RJ" & back ~ "3 Outpatient first, admitted, back to outpatient",
                              lvl0 == "RI" & !back ~ "4 Admitted first, no outpatient visit after",
                              lvl0 == "RI" & back ~ "5 Admitted first, then outpatient"))
stopifnot(!anyNA(typ$type_grp))
des <- svydesign(ids = ~pid, weights = ~w, data = typ)
pc <- function(f, d) { r <- svyciprop(f, d, method = "logit"); ci <- confint(r); data.frame(p = 100*as.numeric(r), lo = 100*ci[1], hi = 100*ci[2]) }
tot <- sum(typ$w)
out <- do.call(rbind, lapply(sort(unique(typ$type_grp)), function(g) {
  d <- subset(des, type_grp == g); t <- typ[typ$type_grp == g, ]
  sh <- pc(eval(bquote(~I(type_grp == .(g)))), des); dr <- pc(~I(!is.na(dyear)), d); ih <- if (any(t$any_ri)) pc(~I(died_inhosp %in% TRUE), d) else data.frame(p = NA, lo = NA, hi = NA)
  data.frame(group = g, n = nrow(t), weighted = sum(t$w), share = sh$p, share_lo = sh$lo, share_hi = sh$hi,
    mean_age = weighted.mean(t$age, t$w, na.rm = TRUE), pct_female = pc(~I(sex_lab == "Perempuan"), d)$p, pct_systolic = pc(~I(ever_systolic), d)$p,
    median_outpatient_visits = { o <- order(t$n_rj); cw <- cumsum(t$w[o])/sum(t$w); t$n_rj[o][which(cw >= .5)[1]] },
    mean_inpatient_episodes = weighted.mean(t$n_ri, t$w), death_recorded = dr$p, death_recorded_lo = dr$lo, death_recorded_hi = dr$hi,
    inhospital_death = ih$p, inhospital_death_lo = ih$lo, inhospital_death_hi = ih$hi, mean_cost_rp = weighted.mean(typ$total_cost[typ$type_grp == g], t$w, na.rm = TRUE))
}))
write.csv(out, file.path(OUT, "P10_typology.csv"), row.names = FALSE)
print(out |> mutate(across(where(is.numeric), ~round(., 1))))
