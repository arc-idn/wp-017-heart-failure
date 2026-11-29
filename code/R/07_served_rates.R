## Served rates per 100,000 members with 95% CIs (members treated as fixed denominators): patients served 2015-2024 (any heart-failure claim) over weighted members.
suppressPackageStartupMessages({ library(dplyr); library(survey) })
source("R/01_clean.R")  # run with analysis/ as the working directory
tab <- function(f) read.csv(file.path("outputs/tables", f), check.names = FALSE)
des <- svydesign(ids = ~pid, weights = ~w, data = hf_patients)
one <- function(dim, grp, ind, memb) { tot <- svytotal(ind, des); se <- as.numeric(SE(tot))[2]; v <- as.numeric(tot)[2]  # the TRUE level of the indicator
  data.frame(dimension = dim, group = grp, n_sample = sum(model.frame(ind, hf_patients)[[1]]), served_weighted = v, members = memb, per100k = 1e5*v/memb, lo = 1e5*(v - 1.96*se)/memb, hi = 1e5*(v + 1.96*se)/memb) }
seg <- tab("I1_equity_seg.csv"); isl <- tab("I2_served_island.csv"); age <- tab("I4_served_age.csv")
out <- bind_rows(
  lapply(seq_len(nrow(seg)), function(i) one("segment", seg$segmen[i], eval(bquote(~I(seg_lab == .(seg$segmen[i])))), seg$wt[i])),
  lapply(seq_len(nrow(isl)), function(i) one("island", isl$island[i], eval(bquote(~I(island == .(isl$island[i])))), isl$memb[i])),
  lapply(seq_len(nrow(age)), function(i) one("ageband", age[["Age group"]][i], eval(bquote(~I(ageband == .(age[["Age group"]][i])))), age[["Age-group members (weighted)"]][i])))
write.csv(out, file.path(if (dir.exists("outputs/tables")) "outputs/tables" else "analysis/outputs/tables", "P8_served_rates.csv"), row.names = FALSE)
print(out |> mutate(across(where(is.numeric), ~round(., 1))))
