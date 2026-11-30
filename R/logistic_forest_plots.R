# logistic_forest_plots.R
# Forest plots for the binary logistic models (OR per 0.1 g/kg/day protein).
# Each plot is made in two layouts, to compare:
#   rows   = one panel, 4 rows below each other
#   panels = 2 x 2 (Outcome A / B  x  average protein / protein on Day 4)
#
#   1. Crude vs adjusted
#   2. Competing risk of death: best case vs worst case
#      best case  = deaths without any AKI count as "no AKI"
#      worst case = deaths without any AKI count as "AKI"
#
# Run from the project root (open the .Rproj first).
# Output: figures/logistic_crude_vs_adjusted.png
#         figures/logistic_best_vs_worst.png
#         figures/logistic_crude_vs_adjusted_panels.png
#         figures/logistic_best_vs_worst_panels.png
#         output/logistic_protein_or.csv

source("R/helpers.R")
source("R/data_prep.R")

library(ggplot2)

# ---- 1. Build the analysis data ---------------------------------------------
# Works whether the columns are still "Yes"/"No" or already 0/1
is_yes <- function(x) as.integer(as.character(x) %in% c("Yes", "yes", "1"))

conf_no_oral <- c("EuroScore2", "BMI", "Duration_of_cardiopulmonary_bypass_minutes", "SBP")
conf_all     <- c(conf_no_oral, "days_onexclusive_oral_feeding")

d <- data.frame(
  prot_avg = dat$Protein_intake__d1_4 * 10,          # per 0.1 g/kg/day
  prot_d4  = dat$Protein_intake_per_kg_on_day4 * 10,
  aki_A    = is_yes(dat$modified_new_AKI_any_day_after_day4),
  aki_B    = is_yes(dat$modified_new_AKI_on_day_5_or_6),
  died     = is_yes(dat$died_in_ICU),
  dat[conf_all]
)

# Competing risk: deaths without ANY AKI after Day 4
died_no_aki <- d$died == 1 & d$aki_A == 0
d$worst_A <- as.integer(d$aki_A == 1 | died_no_aki)
d$worst_B <- as.integer(d$aki_B == 1 | died_no_aki)

# Same patients in every model, so the models are comparable
d <- d[complete.cases(d), ]
cat("Complete cases:", nrow(d), "| died without AKI:", sum(died_no_aki, na.rm = TRUE), "\n")

# ---- 2. Fit one model and return the protein OR -----------------------------
protein_or <- function(outcome, exposure, covars, data) {
  fit <- glm(reformulate(c(exposure, covars), outcome), family = binomial, data = data)
  est <- coef(fit)[[exposure]]
  se  <- sqrt(vcov(fit)[exposure, exposure])
  data.frame(OR = exp(est),                          # Wald CI
             lo = exp(est - 1.96 * se),
             hi = exp(est + 1.96 * se),
             events = sum(data[[outcome]]),
             n = nobs(fit))
}

exposures <- c("Average protein Days 1-4" = "prot_avg",
               "Protein on Day 4"         = "prot_d4")
outcome_labs <- c(A = "Outcome A: AKI after Day 4", B = "Outcome B: AKI on Day 5-6")

# One row per model: which plot, model label, outcome column, covariates, data
# (outcome is given per letter A/B; "aki" or "worst" picks the variable)
models <- list(
  list(plot = "crude_adj", model = "Crude",    var = "aki",   covars = NULL,         data = "d"),
  list(plot = "crude_adj", model = "Adjusted", var = "aki",   covars = conf_all,     data = "d"),
  list(plot = "best_worst", model = "Best case (death without AKI = no AKI)", var = "aki",   covars = conf_all, data = "d"),
  list(plot = "best_worst", model = "Worst case (death without AKI = AKI)",   var = "worst", covars = conf_all, data = "d")
)

res <- do.call(rbind, lapply(models, function(m) {
  do.call(rbind, lapply(names(outcome_labs), function(o) {
    do.call(rbind, lapply(names(exposures), function(ex_lab) {
      cbind(plot = m$plot, model = m$model, outcome_lab = outcome_labs[[o]],
            exposure = ex_lab,
            protein_or(paste0(m$var, "_", o), exposures[[ex_lab]], m$covars, get(m$data)))
    }))
  }))
}))
res$label <- sprintf("%.2f (%.2f-%.2f)", res$OR, res$lo, res$hi)
rownames(res) <- NULL

print(res[, c("plot", "outcome_lab", "exposure", "model", "label", "events", "n")])

dir.create("output", showWarnings = FALSE)
write.csv(res[, c("plot", "outcome_lab", "exposure", "model",
                  "OR", "lo", "hi", "events", "n")],
          "output/logistic_protein_or.csv", row.names = FALSE)

# No plot titles: the slide title already says what the plot is.
# ---- 3. Plot function: one panel, 4 rows ----------------------------------
row_levels <- c("Outcome A: AKI after Day 4\naverage protein Days 1-4",
                "Outcome A: AKI after Day 4\nprotein on Day 4",
                "Outcome B: AKI on Day 5-6\naverage protein Days 1-4",
                "Outcome B: AKI on Day 5-6\nprotein on Day 4")

forest_rows <- function(df, colours, title, subtitle) {
  df$row <- paste0(df$outcome_lab, "\n",
                   ifelse(df$exposure == "Protein on Day 4",
                          "protein on Day 4", "average protein Days 1-4"))
  # y positions: first row on top; first model of `colours` just above the line
  df$row_id <- length(row_levels) + 1 - match(df$row, row_levels)
  df$y      <- df$row_id + ifelse(df$model == names(colours)[1], 0.15, -0.15)
  df$model  <- factor(df$model, levels = names(colours))
  x_text <- max(df$hi) * 1.12        # where the "OR (CI)" text starts
  
  ggplot(df, aes(x = OR, y = y, colour = model)) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
    geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.1, linewidth = 0.7,
                  orientation = "y") +
    geom_point(size = 3) +
    geom_text(aes(x = x_text, label = label), hjust = 0, size = 3.5,
              show.legend = FALSE) +
    scale_y_continuous(breaks = rev(seq_along(row_levels)), labels = row_levels) +
    scale_x_log10(limits = c(min(df$lo) * 0.95, max(df$hi) * 1.6),
                  breaks = c(0.8, 0.9, 1, 1.1, 1.2, 1.3)) +
    scale_colour_manual(values = colours) +
    labs(subtitle = subtitle, colour = NULL, y = NULL,
         x = "Odds ratio per 0.1 g/kg/day protein (95% CI, log scale)") +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom",
          panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold"))
}

adj_text <- "Adjusted for EuroSCORE II, BMI, CPB time, lowest SBP, oral feeding days"

# ---- 4. Plot 1: crude vs adjusted -------------------------------------------
p1 <- forest_rows(subset(res, plot == "crude_adj"),
                  colours = c("Crude" = "#C0504D", "Adjusted" = "#2E5A87"),
                  title = "Binary logistic regression: crude vs adjusted",
                  subtitle = adj_text)
ggsave("figures/logistic_crude_vs_adjusted.png", p1, width = 11, height = 5.5,
       dpi = 300, bg = "white")

# ---- 5. Plot 2: competing risk, best case vs worst case ---------------------
p2 <- forest_rows(subset(res, plot == "best_worst"),
                  colours = c("Best case (death without AKI = no AKI)" = "#2E5A87",
                              "Worst case (death without AKI = AKI)"   = "#D08C2E"),
                  title = "Competing risk of death: best case vs worst case",
                  subtitle = paste("Both models", sub("^A", "a", adj_text)))
ggsave("figures/logistic_best_vs_worst.png", p2, width = 11, height = 5.5,
       dpi = 300, bg = "white")

# ---- 6. Alternative layout: 2 x 2 panels -------------------------------------
# columns = Outcome A / B, rows = average protein / protein on Day 4
forest_panels <- function(df, colours, title, subtitle) {
  wrap <- function(x) sub(" \\(", "\n(", x)          # long labels on 2 lines
  df$model <- wrap(df$model)
  names(colours) <- wrap(names(colours))
  df$model    <- factor(df$model, levels = rev(names(colours)))  # first on top
  df$exposure <- factor(df$exposure, levels = names(exposures))
  x_text <- max(df$hi) * 1.15        # where the "OR (CI)" text starts
  
  ggplot(df, aes(x = OR, y = model, colour = model)) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
    geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.2, linewidth = 0.8,
                  orientation = "y") +
    geom_point(size = 3) +
    geom_text(aes(x = x_text, label = label), hjust = 0, size = 3.4,
              colour = "grey20") +
    facet_grid(exposure ~ outcome_lab) +
    scale_x_log10(limits = c(min(df$lo) * 0.9, max(df$hi) * 2.1),
                  breaks = c(0.8, 0.9, 1, 1.1, 1.2, 1.3)) +
    scale_colour_manual(values = colours, guide = "none") +
    labs(subtitle = subtitle,
         x = "Odds ratio per 0.1 g/kg/day protein (log scale, 95% CI)", y = NULL) +
    theme_bw(base_size = 12) +
    theme(panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold"),
          plot.title = element_text(face = "bold"))
}

p1_panels <- forest_panels(subset(res, plot == "crude_adj"),
                           colours = c("Crude" = "#C0504D", "Adjusted" = "#2E5A87"),
                           title = "Binary logistic regression: crude vs adjusted",
                           subtitle = adj_text)
ggsave("figures/logistic_crude_vs_adjusted_panels.png", p1_panels,
       width = 10, height = 5.5, dpi = 300, bg = "white")

p2_panels <- forest_panels(subset(res, plot == "best_worst"),
                           colours = c("Best case (death without AKI = no AKI)" = "#2E5A87",
                                       "Worst case (death without AKI = AKI)"   = "#D08C2E"),
                           title = "Competing risk of death: best case vs worst case",
                           subtitle = paste("Both models", sub("^A", "a", adj_text)))
ggsave("figures/logistic_best_vs_worst_panels.png", p2_panels,
       width = 10.5, height = 5.8, dpi = 300, bg = "white")