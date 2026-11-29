## ============================================================================
## NCD-E-06  STEP 11: PRIMARY CARE IN THE YEAR BEFORE THE FIRST HEART-FAILURE ADMISSION
##
## Classifies every first heart-failure admission into one of the six pathways that ARC's
## ambulatory-care-sensitive-condition analysis uses (HFN-C-01, Section4_Failure_Pathway.qmd,
## public at arcinstitute.or.id/reports/acsc/explore): A no contact, B detection failure,
## C management failure, D continuity failure, E referral or system, F not preventable.
## Heart failure is itself an ACSC condition, so the pathway describes the primary care the
## patient had for it and for the conditions that lead to it (high blood pressure, diabetes,
## lipids, coronary disease) in the year before the admission: routine control, irregular
## control, or a hospital reached without primary care. The rule is the one the stroke card
## (NCD-N-04, R/04_pathway.R) applies, so the two cards read the same way.
##
## Runs after R/03_outcomes.R in the same environment (it reads ix, visits, active, km_grid(),
## ci_prop(), has_prefix() and the groups defined there). Builds list P and writes every table to
## outputs/pathway/*.csv, which the deck also reads. Alone, with analysis/ as the working
## directory:  source("R/01_clean.R"); source("R/03_outcomes.R"); source("R/11_pathway.R")
## ============================================================================
if (!exists("ix") || !exists("visits")) source(if (dir.exists("R")) "R/03_outcomes.R" else "analysis/R/03_outcomes.R", local = TRUE)

## ---- 1. DECISIONS (each one changes a number; change it here and knit) ------------------------
# Who: the index admissions of R/03_outcomes.R (first heart-failure admission since 2015, adults, death-year
# check passed) arriving in 2018 to 2023, so that the 365 days before the admission lie in 2017 or
# later, when the primary-care tables are complete (2015-2016 hold about half the visits of later years).
PATH_YEARS <- 2018:2023
# The patient must hold an ACTIVE membership edition for the calendar year before the admission: a person
# who was not a member could not have a primary-care claim, and would be counted as "no contact" for that
# reason alone. People excluded by this rule are counted (they joined the scheme around the admission).
# Look-back: primary-care records dated 1 to 365 days before the admission day (the admission day itself is
# not read, as in the ACSC analysis, where the shortest gap is one day).
LOOKBACK <- 365
RECENT <- 90
# Related visit ("cluster match"): a primary-care record whose diagnosis (FKP15, three characters) is in the
# ACSC metabolic-cardiovascular supercluster, which holds heart failure (I50, J81) and the conditions that lead to
# it. Unlike the stroke card, no codes are added: heart failure is in the cluster already.
CLUSTER <- c("E10", "E11", "E12", "E13", "E14", "E66", "E78", "I10", "I11", "I12", "I13", "I20", "I24", "I25",
             "I50", "J81", "R73")                                        # ACSC supercluster_metabolic_cv
# Pathways, exactly as the ACSC rule (FKP13 = status at the end of the visit: 1 sent home under primary-care
# management, 2 referred onward, 3 to 9 other closures; 98 = a record without a diagnosis, code 9999, such as
# a dispensing or test record, which counts as contact but can never be a related visit):
#   A  no primary-care record in the 365 days
#   B  records, none related                                          (the conditions not recorded)
#   C  related visits; the last one within 90 days, closed with FKP13 = 1   (managed, recent control)
#   D  related visits; the last one more than 90 days before, FKP13 = 1      (managed, control lapsed)
#   E  related visits; the last one closed with FKP13 = 2                    (referred by primary care)
#   F  related visits; the last one closed with another code (3 to 9)
# The ACSC rule puts an ACUTE condition with no related visit and little contact in F; heart failure is a
# CHRONIC ACSC condition, so a patient with no related visit is B, exactly as the ACSC rule does.
PATHWAYS <- c(A = "A. No contact", B = "B. Detection failure", C = "C. Management failure",
              D = "D. Continuity failure", E = "E. Referral / System", F = "F. Not preventable")
PLAIN <- c(A = "No primary care in the year", B = "Primary care, risk not recorded",
           C = "Risk managed, last control within 90 days", D = "Risk managed, control lapsed",
           E = "Referred by primary care", F = "Other closure")
# Regularity of control: the number of the four three-month periods before the admission with a related
# visit (routine = 3 or 4, occasional = 1 or 2).
ROUTINE_Q <- 3
# The programme label on primary-care tests (PNK16 "PRB/Prolanis") appears in these patients only after their
# hospital care (back-referral) far more than before it, so it is not used to mark routine control here.

## ---- 2. THE COHORT ---------------------------------------------------------------------------
psteps <- list()
# survival in whole years after the discharge year, as Pillar J: an event in year t, or censored after year t
pc <- ix |> mutate(ya = yr(arr), dead = ev == 1, t = ifelse(dead, tt, tt - 0.5), last = y0 + t)
psteps[["First heart-failure admissions of Pillar J (adults, death-year check passed)"]] <- nrow(pc)
pc <- pc |> filter(ya %in% PATH_YEARS)
psteps[["Admitted 2018 to 2023"]] <- nrow(pc)
pc <- pc |> mutate(yb = ya - 1L) |> left_join(active |> transmute(pid, yb = year, act_before = TRUE), by = c("pid", "yb")) |>
  mutate(act_before = coalesce(act_before, FALSE))
n_new_member <- sum(!pc$act_before)
pc <- pc |> filter(act_before)
psteps[["With an active membership edition in the year before the admission"]] <- nrow(pc)
path_steps <- data.frame(step = names(psteps), n = unlist(psteps), row.names = NULL)

## ---- 3. PRIMARY CARE IN THE 365 DAYS BEFORE -----------------------------------------------------
v <- visits |> filter(!is.na(date_kap)) |>
  transmute(pid = PSTV01, d = date_kap, st = as.integer(FKP13), rel = has_prefix(FKP15, CLUSTER),
            cond = has_prefix(FKP15, c(HF_CODES, "J81")),
            htn = has_prefix(FKP15, c("I10", "I11", "I12", "I13")), dm = has_prefix(FKP15, c("E10", "E11", "E12", "E13", "E14"))) |>
  distinct()
pv <- pc |> select(pid, arr) |> inner_join(v, by = "pid", relationship = "many-to-many") |>
  mutate(gap = as.integer(arr - d)) |> filter(gap >= 1, gap <= LOOKBACK)
agg <- pv |> group_by(pid) |>
  summarise(n_any = n(), n_rel = sum(rel), last_any = min(gap),
            last_rel = if (any(rel)) min(gap[rel]) else NA_integer_,
            # the status of the LAST related visit (several on that day: a referral wins, then home)
            st_last = if (any(rel)) { g <- min(gap[rel]); s <- st[rel & gap == g]; if (2 %in% s) 2L else if (1 %in% s) 1L else min(s) } else NA_integer_,
            # the last related visit recorded heart failure itself
            cond_last = if (any(rel)) any(cond[rel & gap == min(gap[rel])]) else FALSE,
            q_rel = n_distinct(ceiling(gap[rel] / (LOOKBACK / 4))), htn = any(htn), dm = any(dm), .groups = "drop")
pc <- pc |> left_join(agg, by = "pid") |>
  mutate(n_any = coalesce(n_any, 0L), n_rel = coalesce(n_rel, 0L), q_rel = coalesce(q_rel, 0L),
         across(c(cond_last, htn, dm), ~ coalesce(.x, FALSE)),
         code = case_when(n_any == 0 ~ "A", n_rel == 0 ~ "B", st_last == 2 ~ "E",
                          st_last == 1 & last_rel <= RECENT ~ "C", st_last == 1 ~ "D", TRUE ~ "F"),
         pathway = unname(PATHWAYS[code]), plain = unname(PLAIN[code]),
         regular = ifelse(n_rel == 0, NA, ifelse(q_rel >= ROUTINE_Q, "Routine (3 or 4 quarters)", "Occasional (1 or 2 quarters)")),
         alive_y1 = case_when(died ~ "Died in hospital", dead & t <= 1 ~ "Died by the end of the next year",
                              last >= y0 + 1 ~ "Alive at the end of the next year", TRUE ~ "Follow-up ended"))
stopifnot(!anyNA(pc$code))

## ---- 4. DISTRIBUTION, WITH 95% INTERVALS ------------------------------------------------------------
# the six pathways, and the two groupings the equity slides read: risk managed in primary care (C to F, a
# related visit in the year) and in primary care at all (B to F)
GROUPING <- c(as.list(setNames(names(PATHWAYS), names(PATHWAYS))), list(CF = c("C", "D", "E", "F"), BF = c("B", "C", "D", "E", "F")))
GLABEL <- c(PATHWAYS, CF = "C to F. Risk managed in primary care", BF = "B to F. Any primary care")
GPLAIN <- c(PLAIN, CF = "Risk managed in primary care", BF = "Any primary care in the year")
dist_of <- function(s) bind_rows(lapply(names(GROUPING), function(k) {
  y <- s$code %in% GROUPING[[k]]; p <- ci_prop(as.integer(y), s$w)
  data.frame(code = k, pathway = GLABEL[[k]], plain = GPLAIN[[k]], n = sum(y), n_group = nrow(s),
             pct = p[1], lo = p[2], hi = p[3])
}))
PDIMS <- c(year = "ya", segment = "segment", island = "island", age_band = "age_band", sex = "sex")
path_dist <- bind_rows(
  cbind(dimension = "all", group = "All patients", dist_of(pc)),
  bind_rows(lapply(names(PDIMS), function(dm) bind_rows(lapply(sort(unique(na.omit(pc[[PDIMS[[dm]]]]))), function(g) {
    s <- pc[f_(pc[[PDIMS[[dm]]]] == g), ]
    if (nrow(s) < MIN_N) NULL else cbind(dimension = dm, group = as.character(g), dist_of(s))
  })))))

## ---- 5. WHAT EACH PATHWAY LOOKS LIKE, AND WHAT FOLLOWS IT ---------------------------------------------
desc_of <- function(s) {
  m30 <- ci_prop(s$mort30, s$w); r30 <- ci_prop(s$re30[s$alive], s$w[s$alive])
  k1 <- km_grid(s$tt, s$ev, s$w, 1)
  data.frame(n = nrow(s), weighted = sum(s$w), mean_age = wmean(s$age, s$w),
             median_visits = median(s$n_any), median_related = median(s$n_rel),
             median_days_last_related = if (all(is.na(s$last_rel))) NA else median(s$last_rel, na.rm = TRUE),
             htn_pct = 100 * wmean(s$htn, s$w), dm_pct = 100 * wmean(s$dm, s$w),
             cond_last_pct = 100 * wmean(s$cond_last, s$w), last7_pct = 100 * wmean(f_(s$last_rel <= 7), s$w),
             mort30 = m30[1], mort30_lo = m30[2], mort30_hi = m30[3],
             re30 = r30[1], re30_lo = r30[2], re30_hi = r30[3],
             surv1 = 100 * k1$S, surv1_lo = 100 * k1$lo, surv1_hi = 100 * k1$hi)
}
path_outcome <- bind_rows(cbind(code = "All", pathway = "All patients", desc_of(pc)),
  bind_rows(lapply(names(PATHWAYS), function(k) cbind(code = k, pathway = PATHWAYS[[k]], desc_of(pc[pc$code == k, ])))))
path_outcome$small <- path_outcome$n < MIN_N
# regularity of control among patients with any related visit, by pathway
path_regular <- pc |> filter(n_rel > 0) |> group_by(code, pathway, q_rel) |>
  summarise(n = n(), w = sum(w), .groups = "drop") |> group_by(code) |> mutate(pct = 100 * w / sum(w)) |> ungroup()
reg_all <- ci_prop(as.integer(pc$q_rel >= ROUTINE_Q), pc$w)
path_summary <- data.frame(n = nrow(pc), weighted = sum(pc$w), n_new_member = n_new_member,
  routine_pct = reg_all[1], routine_lo = reg_all[2], routine_hi = reg_all[3],
  managed_pct = ci_prop(as.integer(pc$code %in% c("C", "D", "E", "F")), pc$w)[1],
  managed_lo = ci_prop(as.integer(pc$code %in% c("C", "D", "E", "F")), pc$w)[2],
  managed_hi = ci_prop(as.integer(pc$code %in% c("C", "D", "E", "F")), pc$w)[3])

## ---- 6. THE PATHWAY TO AND THROUGH THE ADMISSION (Sankey) ----------------------------------------------
# Three columns, every patient in each: pathway before the admission -> outcome of the first admission ->
# status at the end of the year after the discharge year (survival in whole years, as Pillar J).
pc <- pc |> mutate(stay = ifelse(died, "Died in hospital", "Discharged alive"))
sk_nodes <- bind_rows(
  pc |> group_by(col = 1L, node = plain, code) |> summarise(n = n(), w = sum(w), .groups = "drop"),
  pc |> group_by(col = 2L, node = stay) |> summarise(n = n(), w = sum(w), .groups = "drop") |> mutate(code = NA),
  pc |> filter(!died) |> group_by(col = 3L, node = alive_y1) |> summarise(n = n(), w = sum(w), .groups = "drop") |> mutate(code = NA)) |>
  group_by(col) |> mutate(pct = 100 * w / sum(pc$w)) |> ungroup()
sk_links <- bind_rows(
  pc |> group_by(from = plain, to = stay) |> summarise(n = n(), w = sum(w), .groups = "drop") |> mutate(step = 1L),
  pc |> filter(!died) |> group_by(from = stay, to = alive_y1) |> summarise(n = n(), w = sum(w), .groups = "drop") |> mutate(step = 2L)) |>
  mutate(pct = 100 * w / sum(pc$w), small = n < MIN_N)

## ---- 7. EVERYTHING THE REPORT AND THE DECK READ ------------------------------------------------------
# the three columns jointly, for the report's alluvial figure (died in hospital carries into the last column)
path_flow3 <- pc |> group_by(code, plain, stay, end = alive_y1) |> summarise(n = n(), w = sum(w), .groups = "drop") |>
  mutate(pct = 100 * w / sum(w))
P <- list(path_flow3 = as.data.frame(path_flow3), path_steps = path_steps, path_dist = path_dist, path_outcome = path_outcome, path_regular = path_regular,
          path_summary = path_summary, sankey_nodes = as.data.frame(sk_nodes), sankey_links = as.data.frame(sk_links))
OUTP <- file.path(dirname(DATA), "outputs", "pathway")
dir.create(OUTP, recursive = TRUE, showWarnings = FALSE)
for (nm in names(P)) if (is.data.frame(P[[nm]])) write.csv(P[[nm]], file.path(OUTP, paste0(nm, ".csv")), row.names = FALSE)
message(sprintf("11_pathway: %d first heart-failure admissions classified (%d left out: no active membership the year before)",
                nrow(pc), n_new_member))
