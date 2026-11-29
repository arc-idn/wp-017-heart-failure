# arc_equity.R - one LOCKED, documented, reproducible equity method for JKN reports.
#
# BASE R ONLY, on purpose (2026-08-11). The tidyverse is unloadable on the analysis server
# ("vctrs.so: undefined symbol: SETLENGTH"), which killed dplyr and ggplot2 and therefore this
# module, whose only tidyverse use was one dplyr::case_when. That call is now a base-R equivalent
# with identical semantics (first matching rule wins), so the module loads and reproduces the
# published Concentration Index exactly. Do NOT reintroduce a tidyverse dependency here.
# `arc_equity_base.R` is a compatibility alias that sources this file.
#
# Why this exists: the 2026-07-03 enrichment added a "Concentration Index (I6)" to the equity pillar,
# but its exact method + SES rank were lost. Recomputing with ad-hoc ranks gave wildly different values
# (CKD 0.077 vs 0.14 vs 0.32) and some published CIs (HT 0.261) are unreproducible. Worse, the JKN
# membership segment is an AMBIGUOUS SES proxy and served-rates are NON-MONOTONIC in any rank, so a single
# CI number is fragile. This module locks ONE method so every report is consistent + reproducible, and is
# honest about the proxy. Robust equity signal = the binary PBI-vs-non-PBI inverse-care-law ratio (below);
# the grouped CI is a caveated SECONDARY measure.

# LOCKED ordinal SES rank of JKN segments (poor -> rich). Documented assumption, not ground truth:
# PBI = government-subsidised poor/near-poor (APBN central-subsidised poorest, then APBD regional);
# PBPU = self-paying informal (Mandiri); PPU = formal wage-employed (higher SES); Bukan-Pekerja (non-PBI,
# e.g. pensioners/veterans) placed at top. Changing this rank changes the CI -> it is fixed here on purpose.
ARC_SEG_RANK <- c("PBI APBN", "PBI APBD", "PBPU (Mandiri)", "PPU", "Bukan Pekerja")
# normaliser so varied labels (PBPU/PBPU (Mandiri)/Mandiri, PBI-APBN/PBI APBN, etc.) map to the rank
.arc_seg_norm <- function(x) {
  x <- toupper(trimws(as.character(x)))
  out <- rep(NA_character_, length(x))
  # first matching rule wins, exactly like the dplyr::case_when this replaces
  set <- function(cond, val) { i <- is.na(out) & cond; out[i] <<- val }
  set(grepl("APBN", x), "PBI APBN")
  set(grepl("APBD", x), "PBI APBD")
  set(grepl("PBPU|MANDIRI", x), "PBPU (Mandiri)")
  set(grepl("\\bPPU\\b|PEKERJA PENERIMA|FORMAL", x), "PPU")
  set(grepl("BUKAN PEKERJA|\\bBP\\b|PENSIUN|VETERAN", x), "Bukan Pekerja")
  set(grepl("^PBI", x), "PBI APBD")
  out
}

# Grouped Concentration Index (Kakwani) on SES-ranked segment data, with optional Erreygers correction
# for a bounded [0,1] outcome (use erreygers=TRUE only for a proportion/binary). Returns list.
#   seg  : segment labels; pop : population weight per segment (fractional-rank basis, use general-pop
#          denominator not the served count); rate : outcome mean per segment (served rate or proportion).
# index: "kakwani" (LOCKED DEFAULT) = raw C. Scale-invariant and REGIME-SAFE: stable whether the outcome is
#   rare (adult disease utilisation, mu~0.005-0.03) or common (U5 contact, mu~0.5+). This is why it is the
#   default -- the alternatives break in one regime or the other:
#   "wagstaff" = C/(1-mu): fine for a RARE bounded proportion (~=Kakwani) but BLOWS UP as mu->1 (U5 gave 0.751
#     vs a Kakwani ~0.2) -- only use when mu is small and the outcome is a true bounded proportion.
#   "erreygers" = 4*mu*C: COMPRESSES a rare-outcome CI to ~0 (JKN utilisation gave ~0.006) -- only valid for a
#     balanced [0,1] outcome (mu~0.5).
# GUARD: any segment proportion > 1 means served exceeds its own denominator (numerator/denominator mismatch,
# e.g. weighted served against differently-scoped genpop). We do NOT silently return a CI for that -- the data
# is wrong, not the index. Returns CI=NA with a flag so the report shows a caveat instead of a bogus number.
arc_ci <- function(seg, pop, rate, index = c("kakwani","wagstaff","erreygers"), rank = ARC_SEG_RANK) {
  index <- match.arg(index)
  s <- .arc_seg_norm(seg)
  keep <- !is.na(s) & !is.na(pop) & !is.na(rate) & pop > 0
  s <- s[keep]; pop <- pop[keep]; rate <- rate[keep]
  o <- order(match(s, rank))
  s <- s[o]; pop <- pop[o]; rate <- rate[o]
  w  <- pop / sum(pop)                 # population share, SES-ordered (poor->rich)
  R  <- cumsum(w) - w/2                 # fractional rank at the group midpoint
  mu <- sum(w * rate)                  # overall mean outcome
  C  <- 2/mu * sum(w * rate * R) - 1   # Kakwani concentration index
  # denominator-integrity guard: a "proportion served" above 1 is impossible
  bad <- any(rate > 1, na.rm = TRUE)
  if (bad) return(list(CI = NA_real_, mu = mu, method = index, flag = "DENOMINATOR_MISMATCH",
    note = sprintf("max segment proportion %.3f > 1: served exceeds its denominator; CI not computed", max(rate, na.rm=TRUE)),
    rank = paste(rank, collapse = " < "), n_seg = length(s), segments = s))
  if (index == "wagstaff" && mu > 0.2)
    warning("wagstaff C/(1-mu) inflates at mu=", round(mu,3), "; use index='kakwani' for a common outcome")
  CI <- switch(index, kakwani = C, wagstaff = C/(1-mu), erreygers = 4*mu*C)
  list(CI = round(CI, 3), mu = mu, method = index, flag = NA_character_,
       rank = paste(rank, collapse = " < "), n_seg = length(s), segments = s)
}

# Robust primary equity measure: inverse-care-law ratio. Rank-free (binary subsidised-poor vs better-off), so
# it does NOT inherit the CI's rank fragility. Returns BOTH accepted definitions - they answer different
# questions and must not silently compete (this bit us: a report's published ICL was the PBPU variant while
# the aggregate variant gave a different number for the same data):
#   icl_aggregate = pop-weighted ALL non-PBI / ALL PBI  (system-wide: better-off vs subsidised-poor)
#   icl_pbpu      = PBPU (self-paying informal) / simple mean(PBI)  (the classic inverse-care framing used in
#                   the published JKN reports; sharper because PBPU are self-payers, not employer-enrolled)
# ALWAYS pass rates recomputed from the RAW numerator/denominator (served_wt/genpop_wt*1000), never the
# aggregate's stored rate column: those are PRE-ROUNDED to integers (568.0 vs a true 568.2) and can flip ratios.
arc_icl <- function(seg, pop, rate) {
  s <- .arc_seg_norm(seg); keep <- !is.na(s) & !is.na(rate) & !is.na(pop)
  s<-s[keep]; pop<-pop[keep]; rate<-rate[keep]
  pbi <- s %in% c("PBI APBN","PBI APBD")
  r_pbi    <- sum(pop[pbi]*rate[pbi]) / sum(pop[pbi])       # pop-weighted PBI mean
  r_nonpbi <- sum(pop[!pbi]*rate[!pbi]) / sum(pop[!pbi])
  r_pbpu   <- if (any(s == "PBPU (Mandiri)")) mean(rate[s == "PBPU (Mandiri)"]) else NA_real_
  list(icl_aggregate = round(r_nonpbi / r_pbi, 2),
       icl_pbpu      = round(r_pbpu / mean(rate[pbi]), 2),
       r_pbi = round(r_pbi,2), r_nonpbi = round(r_nonpbi,2), r_pbpu = round(r_pbpu,2))
}

ARC_CI_CAVEAT <- paste(
  "Concentration Index uses the JKN membership segment as an ordinal SES proxy (claims carry no household",
  "wealth) with a fixed rank (PBI-APBN < PBI-APBD < PBPU < PPU < Bukan-Pekerja); it is a segment-rank proxy,",
  "NOT a wealth-based index. A true socioeconomic Concentration Index requires household-wealth data (Susenas).",
  "The robust equity signal is the PBI-vs-non-PBI inverse-care-law ratio.")
