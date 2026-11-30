# outcome_group_plots.R
# Figure for the presentation: how the 293 patients are split into the
# 3 outcome groups of the multinomial model (Outcome A).
# Nodes show the question / group, edges show the answer (Yes/No),
# the number of patients is written under each node.
#
# Run from the project root (open the .Rproj first).
# Output: figures/outcome_groups.png

source("R/helpers.R")
source("R/data_prep.R")

library(ggplot2)

# ---- 1. Count the groups from the data --------------------------------------
# Works whether the columns are still "Yes"/"No" or already 0/1
is_yes <- function(x) as.character(x) %in% c("Yes", "yes", "1")

aki  <- is_yes(dat$modified_new_AKI_any_day_after_day4)
died <- is_yes(dat$died_in_ICU)

n_all      <- nrow(dat)
n_aki      <- sum(aki)
n_aki_died <- sum(aki & died)      # died later, but AKI came first -> AKI group
n_no_aki   <- sum(!aki)
n_died     <- sum(!aki & died)     # died without AKI
n_surv     <- sum(!aki & !died)    # survived without AKI (reference)

# The 3 groups must add up to everyone
stopifnot(n_surv + n_died + n_aki == n_all)
cat("Survived w/o AKI:", n_surv, "| Died w/o AKI:", n_died,
    "| AKI:", n_aki, "| Total:", n_all, "\n")   # expect 204 | 15 | 74 | 293

n_pct <- function(n) paste0("n = ", n, " (", round(100 * n / n_all), "%)")

# ---- 2. Colours (same blue/red as the forest plots) -------------------------
col_surv <- "#2E5A87"
col_died <- "#7F7F7F"
col_aki  <- "#C0504D"

# ---- 3. Layout (x/y positions on a 0-10 canvas) -----------------------------
# Question nodes
q <- data.frame(
  x     = c(5, 3.4),
  y     = c(9, 6.0),
  label = c("New AKI after Day 4?", "Died in ICU?"),
  n     = c(paste0("n = ", n_all), paste0("n = ", n_no_aki))
)

# Outcome groups (leaves)
y_leaf <- 3.2
leaves <- data.frame(
  x     = c(1.7, 5.1, 8.3),
  label = c("Survived without AKI", "Died without AKI", "AKI after Day 4"),
  n     = c(n_pct(n_surv), n_pct(n_died), n_pct(n_aki)),
  note  = c("reference group", "", paste0("incl. ", n_aki_died, " who died later")),
  fill  = c(col_surv, col_died, col_aki)
)

# Edges start below the "n = ..." text and end at the top of the next box
edges <- data.frame(
  x     = c(5,    5,    3.4,  3.4),
  y     = c(7.9,  7.9,  4.9,  4.9),
  xend  = c(3.4,  8.3,  1.7,  5.1),
  yend  = c(6.45, 3.65, 3.65, 3.65),
  label = c("No", "Yes", "No", "Yes")
)
edges$xmid <- (edges$x + edges$xend) / 2
edges$ymid <- (edges$y + edges$yend) / 2

# Bottom bar: the 3 groups side by side = all patients
bar_x0 <- 0.3; bar_w <- 9.4
bar <- data.frame(n = c(n_surv, n_died, n_aki), fill = c(col_surv, col_died, col_aki))
bar$xmax <- bar_x0 + cumsum(bar$n) / n_all * bar_w
bar$xmin <- c(bar_x0, head(bar$xmax, -1))
bar$mid  <- (bar$xmin + bar$xmax) / 2

# ---- 4. Plot ----------------------------------------------------------------
p <- ggplot() +
  # edges with Yes/No
  geom_segment(data = edges, aes(x = x, y = y, xend = xend, yend = yend),
               colour = "grey40", linewidth = 0.8) +
  geom_label(data = edges, aes(x = xmid, y = ymid, label = label),
             size = 3.8, fontface = "bold", fill = "white", label.size = 0) +
  # question nodes + n underneath
  geom_label(data = q, aes(x = x, y = y, label = label),
             size = 4.2, fontface = "bold", fill = "grey92", label.size = 0,
             label.padding = unit(0.5, "lines")) +
  geom_text(data = q, aes(x = x, y = y - 0.7, label = n), size = 3.8, colour = "grey15") +
  # outcome groups + n (and a short note) underneath
  geom_label(data = leaves, aes(x = x, y = y_leaf, label = label, fill = fill),
             colour = "white", size = 4, fontface = "bold", label.size = 0,
             label.padding = unit(0.5, "lines")) +
  geom_text(data = leaves, aes(x = x, y = y_leaf - 0.7, label = n),
            size = 3.8, colour = "grey15") +
  geom_text(data = leaves, aes(x = x, y = y_leaf - 1.1, label = note),
            size = 3.3, colour = "grey35", fontface = "italic") +
  # bar: the 3 groups add up to 100 %
  geom_rect(data = bar, aes(xmin = xmin, xmax = xmax, ymin = 0.55, ymax = 1.15,
                            fill = fill), colour = "white", linewidth = 0.6) +
  annotate("text", x = bar$mid[c(1, 3)], y = 0.85, colour = "white",
           fontface = "bold", size = 3.8, label = bar$n[c(1, 3)]) +
  annotate("text", x = bar$mid[2], y = 1.45, size = 3.6, label = bar$n[2]) +
  annotate("text", x = 5, y = 0.15, size = 3.8, colour = "grey20",
           label = paste0(n_surv, " + ", n_died, " + ", n_aki, " = ", n_all,
                          " patients: every patient is in exactly one group")) +
  scale_fill_identity() +
  coord_cartesian(xlim = c(0, 10), ylim = c(0, 9.8), expand = FALSE) +
  theme_void()

ggsave("figures/outcome_groups.png", p, width = 9, height = 5.5, dpi = 300,
       bg = "white")