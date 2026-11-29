# Step 24. Objects that several exhibits and sentences of the paper share (headline numbers of 2024, the equity set-up and the inverse care law ratios, the counts
# of procedures and intensive care). The code is that of the earlier editions. Reads lists A, O, P and FU; writes nothing.
# ---- from the earlier report, chunk f-2024 ----
# 2024 headline numbers, used by the inline `r ...` values in the highlight box below.
# Reads A$y2024 (patients), A$y2024_inp (inpatient episodes), A$y2024_readmit (discharges).
y <- A$y2024
yi <- A$y2024_inp
yr2 <- A$y2024_readmit

# ---- from the earlier report, chunk i-equity-setup ----
# Equity set-up used by the next five chunks (ARC's fixed equity method, R/arc_equity.R).
source("R/arc_equity.R")
# Rates are ALWAYS recomputed from numerator and denominator, never from the stored (rounded) rate column.
# prop = share of the segment served; per_1000 = the same per 1,000 members.
ES <- A$equity_seg |> mutate(per_1000 = served_wt / wt * 1000, prop = served_wt / wt)
# arc_icl(): inverse care law ratios between segments (PBPU vs PBI).
ICL <- arc_icl(ES$segmen, ES$wt, ES$per_1000)

# ---- from the earlier report, chunk star-proc ----
# Procedure and intensive-care counts; used by inline `r pr2$...` values in the text below (A$proc_overall).
pr2 <- A$proc_overall

# ---- the case-definition functions of R/01_clean.R, made available to the check of the case rule (Appendix A.2) ----
.cl <- parse("R/01_clean.R")
for (.e in .cl) if (is.call(.e) && identical(.e[[1]], as.name("<-")) && as.character(.e[[2]]) %in% c("in_sdx", "is_hf_claim")) eval(.e, globalenv())
