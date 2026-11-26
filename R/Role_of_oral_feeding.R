# =============================================================================
# 03_oral_feeding.R
# Role of oral feeding
#
# The days on exclusive oral feeding (days 1-4) are a marker of clinical
# condition: patients who are able to eat normally early on are more stable,
# do not require artificial nutrition and therefore receive hardly any
# artificial protein. This script shows (1) that oral feeding is associated
# with the patient's state of health, and (2) how strongly it affects the
# results for protein intake.
#
# Run from the project root (open Fortgeschrittenes-Praxisprojekt.Rproj first).
# Figures are saved to figures/.
# =============================================================================

library(haven)
library(logistf)
library(ggplot2)

dir.create("figures", showWarnings = FALSE)

theme_set(theme_minimal(base_size = 16))

save_slide <- function(plot, name, width = 10, height = 6.5) {
  ggsave(file.path("figures", paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "white")
}

col_blue <- "#1f4e79"
col_red  <- "#c0504d"


# -----------------------------------------------------------------------------
# 1) Data
# -----------------------------------------------------------------------------
daten <- read_sav("data/raw/Datenbank_Praktikum_FINAL.sav")

# Helper: "Yes"/1 -> 1, "No"/0 -> 0, NA stays NA
to01 <- function(x) {
  x <- as.character(as_factor(x))
  ifelse(is.na(x), NA, ifelse(x %in% c("Yes", "yes", "1", "Ja", "ja"), 1, 0))
}

daten$AKI_new           <- to01(daten$modified_new_AKI_any_day_after_day4)  # Primary outcome
daten$AKI_on_day_5_or_6 <- to01(daten$modified_new_AKI_on_day_5_or_6)       # Secondary outcome
daten$AKI_worst         <- to01(daten$AKI_any_sensitivity_worst_case)       # Worst case
daten$died              <- to01(daten$died_in_ICU)


# -----------------------------------------------------------------------------
# 2) Figure: AKI and death by days on oral feeding
# -----------------------------------------------------------------------------
oral_long <- do.call(rbind, lapply(split(daten, daten$days_onexclusive_oral_feeding), function(g) {
  aki <- binom.test(sum(g$AKI_new, na.rm = TRUE), sum(!is.na(g$AKI_new)))$conf.int
  dth <- binom.test(sum(g$died,    na.rm = TRUE), sum(!is.na(g$died)))$conf.int
  rbind(
    data.frame(Days = g$days_onexclusive_oral_feeding[1], Outcome = "New AKI",
               Proportion = mean(g$AKI_new, na.rm = TRUE), lower = aki[1], upper = aki[2]),
    data.frame(Days = g$days_onexclusive_oral_feeding[1], Outcome = "Death in ICU",
               Proportion = mean(g$died, na.rm = TRUE), lower = dth[1], upper = dth[2]))
}))

p_oral_outcomes <- ggplot(oral_long, aes(x = factor(Days), y = Proportion, fill = Outcome)) +
  geom_col(position = position_dodge(0.8), width = 0.7, alpha = 0.85) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("New AKI" = col_blue, "Death in ICU" = col_red)) +
  labs(x = "Days on exclusive oral feeding (days 1–4)", y = "Proportion of patients", fill = NULL,
       title = "AKI and death by days on oral feeding") +
  theme(legend.position = "bottom")

print(p_oral_outcomes)
save_slide(p_oral_outcomes, "aki_death_by_oral_feeding")


# -----------------------------------------------------------------------------
# 3) Comparison: not adjusted vs. adjusted for oral feeding
#    If the two estimates differ clearly, oral feeding (or the clinical
#    condition behind it) explains the association between protein intake
#    and AKI.
# -----------------------------------------------------------------------------
cov_full  <- "log(EuroScore2) + BMI + Duration_of_cardiopulmonary_bypass_minutes + SBP"
cov_small <- "log(EuroScore2) + Duration_of_cardiopulmonary_bypass_minutes"   # for Firth (few events)

fit_or <- function(outcome, expo, cov, oral, data, firth = FALSE) {
  rhs <- paste(expo, cov, sep = " + ")
  if (oral) rhs <- paste(rhs, "days_onexclusive_oral_feeding", sep = " + ")
  f <- as.formula(paste(outcome, "~", rhs))
  if (firth) {
    m <- logistf(f, data = data)
    i <- which(names(coef(m)) == expo)
    c(OR = unname(exp(coef(m)[i])), lower = unname(exp(m$ci.lower[i])),
      upper = unname(exp(m$ci.upper[i])))
  } else {
    m  <- glm(f, family = binomial, data = data)
    ci <- exp(confint.default(m)[expo, ])
    c(OR = unname(exp(coef(m)[expo])), lower = unname(ci[1]), upper = unname(ci[2]))
  }
}

analyses <- list(
  list(name = "Primary: new AKI after day 4",      outcome = "AKI_new",           expo = "Protein_intake__d1_4",          firth = FALSE),
  list(name = "Secondary: AKI on day 5 or 6",      outcome = "AKI_on_day_5_or_6", expo = "Protein_intake__d1_4",          firth = TRUE),
  list(name = "Worst case: AKI or death",          outcome = "AKI_worst",         expo = "Protein_intake__d1_4",          firth = FALSE),
  list(name = "Exposure: protein intake on day 4", outcome = "AKI_new",           expo = "Protein_intake_per_kg_on_day4", firth = FALSE)
)

strategies <- c("Not adjusted for oral feeding",
                "Adjusted for oral feeding")

comparison <- do.call(rbind, lapply(analyses, function(a) {
  cov_all <- if (a$firth) cov_small else cov_full
  rbind(
    data.frame(Analysis = a$name, Strategy = strategies[1],
               t(fit_or(a$outcome, a$expo, cov_all, FALSE, daten, a$firth)), check.names = FALSE),
    data.frame(Analysis = a$name, Strategy = strategies[2],
               t(fit_or(a$outcome, a$expo, cov_all, TRUE, daten, a$firth)), check.names = FALSE)
  )
}))
comparison$Analysis <- factor(comparison$Analysis, levels = rev(sapply(analyses, `[[`, "name")))
comparison$Strategy <- factor(comparison$Strategy, levels = strategies)


# -----------------------------------------------------------------------------
# 4) Figure: comparison (forest plot)
# -----------------------------------------------------------------------------
p_comparison <- ggplot(comparison, aes(x = OR, y = Analysis, colour = Strategy)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.25,
                 position = position_dodge(width = 0.5)) +
  geom_point(size = 3.5, position = position_dodge(width = 0.5)) +
  scale_x_log10() +
  scale_colour_manual(values = c(col_red, col_blue)) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(x = "Odds ratio of protein intake per 1 g/kg (95% CI, log scale)", y = NULL, colour = NULL,
       title = "Effect of oral feeding on the protein–AKI association") +
  theme(legend.position = "bottom")

print(p_comparison)
save_slide(p_comparison, "oral_feeding_comparison", width = 11, height = 7)


message("Done. Figures saved in: ", normalizePath("figures"))

