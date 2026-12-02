## =============================================================
## STA330 Group 07 - Commuter Stress
## Script 03: Model building (ordinal logistic regression)
## Run this locally (R >= 4.0). Paste back the console output.
## =============================================================

## ---- 0. Packages -------------------------------------------------------
pkgs <- c("readxl", "dplyr", "MASS", "brant", "car", "DescTools", "openxlsx")
to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(to_install) > 0) install.packages(to_install)
lapply(pkgs, library, character.only = TRUE)

## ---- 1. Load the cleaned data ------------------------------------------
# Point this at wherever you keep the repo locally, e.g.:
# path <- "data/clean/commuter-survey-cleaned.xlsx"
path <- "C:/Users/ASUS/OneDrive/Desktop/STA330-Group07-CommuterStress/data/clean/commuter-survey-cleaned.xlsx"
df <- read_excel(path, sheet = "Cleaned data")

cat("n =", nrow(df), "\n")

## ---- 1b. Sparse-cell check (run BEFORE fitting anything) ---------------
## stress_level has only 15 "Low" cases out of 132. Several predictor
## categories have ZERO Low observations, which causes (quasi-)complete
## separation when those categories are modelled as full factors - you'll
## see it as absurd coefficients / huge SEs (wait_time below) or as the
## "glm.fit: fitted probabilities numerically 0 or 1" warning later.
## This is a property of the data, not a bug - but you need to see it
## before interpreting anything downstream.
print(table(df$wait_time, df$stress_level))
print(table(df$distance, df$stress_level))
print(table(df$main_mode, df$stress_level))
print(table(df$vehicle_changes, df$stress_level))
## Notice: wait_time "15–30 min" and "Over 30 min" both have ZERO Low
## cases, and "Over 30 min" has only 1 respondent total. main_mode
## "Train" also has zero Low cases. vehicle_changes "2 changes" and
## "3 or more changes" both have zero Low cases too. None of this is
## fixable by recoding - it reflects how rare "Low stress" is in this
## sample - but it explains every separation symptom below.

## ---- 2. Recode variables ------------------------------------------------
## 2a. Outcome: ordered factor, Low < Moderate < High
df$stress_level <- factor(df$stress_level,
                          levels = c("Low", "Moderate", "High"),
                          ordered = TRUE)

## 2b. H1 - main_mode (nominal, 5 levels) -> factor, Bus as reference
df$main_mode <- factor(df$main_mode)
df$main_mode <- relevel(df$main_mode, ref = "Bus")

## 2c. H2 - distance (ordinal, 5 levels)
dist_levels <- c("Less than 5 km", "5–14 km", "15–29 km", "30–49 km", "50 km or more")
df$distance_f <- factor(df$distance, levels = dist_levels, ordered = TRUE)
df$distance_num <- as.numeric(df$distance_f)     # 1..5 trend score

## 2d. H3 - vehicle_changes (ordinal, 4 levels)
vc_levels <- c("No change", "1 change", "2 changes", "3 or more changes")
df$vehicle_changes_f <- factor(df$vehicle_changes, levels = vc_levels, ordered = TRUE)
df$vehicle_changes_num <- as.numeric(df$vehicle_changes_f) - 1   # 0..3

## 2e. H4 - "delay": decide HERE which variable operationalises delay.
##     Primary choice (recommended): wait_time - the time cost that is
##     actually incurred while commuting, and the variable most strongly
##     associated with stress in the screening (Cramer's V = .25, Spearman
##     rho = .47). late_arrivals is kept as a secondary / robustness check
##     because it was NOT associated with stress at all in the screening,
##     and conceptually it is a downstream consequence of delay (confounded
##     by how much buffer time a person builds into their schedule) rather
##     than the delay itself.
## "Over 30 min" has n = 1 in the whole sample, and together with
## "15–30 min" it has zero "Low" stress cases - fitting it as its own
## factor level is what blew up check_trend("wait_time_f") below (SEs in
## the hundreds, nonsense coefficients like 9.78). Merge the two longest
## waits into one "15+ min" category so the factor-level check is at
## least estimable; the numeric trend score doesn't need this merge
## (it's already 1 df), but build it from the same merged levels so the
## factor check and the numeric score stay consistent with each other.
wait_time_merged <- dplyr::recode(df$wait_time,
                                  "Over 30 min" = "15+ min",
                                  "15–30 min"   = "15+ min")
wait_levels <- c("I don't wait", "Under 5 min", "5–15 min", "15+ min")
df$wait_time_f <- factor(wait_time_merged, levels = wait_levels, ordered = TRUE)
df$wait_time_num <- as.numeric(df$wait_time_f) - 1   # 0..3

late_levels <- c("0 days per week (Never)", "1 day per week",
                 "2–3 days per week", "4+ days per week")
df$late_arrivals_f <- factor(df$late_arrivals, levels = late_levels, ordered = TRUE)
df$late_arrivals_num <- as.numeric(df$late_arrivals_f) - 1   # 0..3

## 2f. H5 - seat (nominal/ordinal-ish, 3 levels incl. "Not applicable")
## "Not applicable (walk / bicycle)" only occurs for walk/bike commuters.
## Keep as an unordered factor so "not applicable" isn't forced onto a
## stand<->seat scale; the walk/bike group is already distinguished by
## main_mode anyway.
df$seat <- factor(df$seat,
                  levels = c("Usually stand", "Usually get a seat",
                             "Not applicable (walk / bicycle)"))

## 2g. Controls named in the STS guide: sleep_quality, workload_pressure
sleep_levels <- c("Very poor", "Poor", "Average", "Good", "Very good")
df$sleep_quality_f <- factor(df$sleep_quality, levels = sleep_levels, ordered = TRUE)
df$sleep_quality_num <- as.numeric(df$sleep_quality_f) - 1   # 0..4

work_levels <- c("Very low", "Low", "Moderate", "High", "Very high")
df$workload_pressure_f <- factor(df$workload_pressure, levels = work_levels, ordered = TRUE)
df$workload_pressure_num <- as.numeric(df$workload_pressure_f) - 1  # 0..4

## ---- 3. Check: is "numeric trend score" a safe simplification? ---------
## For each ordinal predictor, fit it as an ORDERED factor (R gives
## polynomial contrasts: .L linear, .Q quadratic, .C cubic, ...) inside a
## simple cumulative-link model against stress_level alone, and see
## whether anything beyond the linear (.L) term is significant.
## If only .L matters, collapsing to a single numeric trend score is a
## *tested* simplification, not an assumption.

check_trend <- function(var_f, data) {
  f <- as.formula(paste("stress_level ~", var_f))
  m <- polr(f, data = data, Hess = TRUE)
  print(summary(m))
  cat("\n-- t-values above ~1.96 in absolute value are 'significant' --\n\n")
}

check_trend("distance_f", df)
check_trend("vehicle_changes_f", df)
check_trend("wait_time_f", df)   # should now be stable after the 15+min merge above
check_trend("sleep_quality_f", df)
check_trend("workload_pressure_f", df)
## If you still see coefficients in the single digits with SEs in the
## hundreds for wait_time_f even after merging, that's residual
## separation from the zero-Low cell at "15+ min" itself (not fixable by
## recoding - there just are no Low-stress long-wait respondents in this
## sample). Treat that specific check as uninformative and rely on the
## numeric version plus the full-model diagnostics in Sections 5-7.

## Read the output: if only the .L (linear) row has |t| > ~2 and .Q/.C
## rows don't, use the *_num version of that variable in the main model.
## If a .Q term is clearly significant too, keep that variable as a
## factor (or add a quadratic term) instead of flattening it to numeric.

## ---- 4. Multicollinearity among the FINAL candidate predictors ---------
## (Only the variables actually going into the model - not the full
## 20-variable screen, which you've already done.)
final_vars <- df %>%
  dplyr::select(main_mode, distance_num, vehicle_changes_num,
                wait_time_num, seat, sleep_quality_num, workload_pressure_num)

## quick numeric-vs-numeric correlation among the trend scores
num_vars <- final_vars %>% dplyr::select(where(is.numeric))
print(round(cor(num_vars, use = "pairwise.complete.obs"), 2))

## main_mode and seat are NOT just correlated, they're structurally
## nested: "seat = Not applicable" occurs almost exclusively for
## Private vehicle / Three-wheeler / Walk-bicycle, and almost never for
## Bus / Train. VIF won't flag this cleanly (it's a near-empty-cell
## problem, not a linear-correlation problem), so look at the table
## directly:
print(table(df$main_mode, df$seat))
## If most of a seat level is concentrated in one or two main_mode
## categories, the model is close to re-estimating the same contrast
## twice. Keep both in because H1 and H5 are separate hypotheses, but
## read seat's coefficient as "stand vs seat, among people for whom
## seating is a meaningful question" rather than as fully independent
## of main_mode.

## formal check once the model is fit: car::vif() in step 6 below

## ---- 5. Primary (hypothesis-driven) model -------------------------------
## One model containing all five hypotheses + the two named controls.
## This is the CONFIRMATORY model: report it in full regardless of which
## terms are significant, because the point is to test H1-H5, not to
## optimise AIC.

m_full <- polr(
  stress_level ~ main_mode + distance_num + vehicle_changes_num +
    wait_time_num + seat + sleep_quality_num + workload_pressure_num,
  data = df, Hess = TRUE
)
summary(m_full)

## p-values (polr doesn't print them by default)
ctable <- coef(summary(m_full))
p_vals <- pnorm(abs(ctable[, "t value"]), lower.tail = FALSE) * 2
ctable <- cbind(ctable, "p value" = p_vals)
print(round(ctable, 4))

## odds ratios + 95% CI (easier to interpret than log-odds)
or_ci <- exp(cbind(OR = coef(m_full), confint(m_full)))
print(round(or_ci, 3))

## variance inflation factors - flags any remaining collinearity problem
## (car::vif needs a model with a "terms" object; polr supports it)
print(car::vif(m_full))

## ---- 6. Proportional-odds assumption ------------------------------------
## Tests whether the effect of each predictor is the same across both
## cut-points (Low|Moderate vs Moderate|High). If this fails for a
## predictor, a partial-proportional-odds model (VGAM::vglm) is the
## usual next step for that term.
brant(m_full)
## brant() will warn "N combinations in table(dv,ivs) do not occur" -
## that's the same sparse-Low-cell issue from Section 1b feeding into
## this test, so treat a borderline omnibus p-value (~.05-.10) as
## inconclusive rather than a clean pass/fail. If distance_num,
## wait_time_num and main_mode (private vehicle) keep showing up as
## violations after you've looked at the cross-tabs above, that is a
## real signal, not just noise - those are exactly the variables with
## the emptiest Low cells.
##
## Two practical responses if the violation persists, in order of effort:
## (a) report it as a limitation and keep the standard polr model - fine
##     for a course project, since the ordinal model is still the
##     confirmatory test the hypotheses call for; OR
## (b) refit with a partial-proportional-odds model, letting only the
##     flagged terms vary across the two cut-points:
# library(VGAM)
# m_partial <- vglm(
#   stress_level ~ main_mode + distance_num + vehicle_changes_num +
#     wait_time_num + seat + sleep_quality_num + workload_pressure_num,
#   family = cumulative(parallel = FALSE ~ distance_num + wait_time_num),
#   data = df
# )
# summary(m_partial)

## ---- 7. Simplification (only if m_full has clearly non-significant,
## non-hypothesis terms you want to drop - do NOT drop H1-H5 terms just
## because they're non-significant; that's the point of a confirmatory test)
# m_reduced <- MASS::stepAIC(m_full, direction = "backward")
# anova(m_reduced, m_full)   # LR test: reduced vs full

## ---- 8. Robustness check: swap in late_arrivals instead of wait_time ---
m_alt <- polr(
  stress_level ~ main_mode + distance_num + vehicle_changes_num +
    late_arrivals_num + seat + sleep_quality_num + workload_pressure_num,
  data = df, Hess = TRUE
)
summary(m_alt)

## ---- 9. Overall fit -------------------------------------------------
DescTools::PseudoR2(m_full, which = c("McFadden", "Nagelkerke", "CoxSnell"))

## ---- 10. Save key output for the write-up -------------------------------
dir.create("output/tables/model", recursive = TRUE, showWarnings = FALSE)
openxlsx::write.xlsx(
  list(coefficients = as.data.frame(round(ctable, 4)),
       odds_ratios  = as.data.frame(round(or_ci, 3))),
  file = "output/tables/model/model_results.xlsx"
)

