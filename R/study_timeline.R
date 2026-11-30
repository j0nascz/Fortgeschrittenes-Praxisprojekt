# Study timeline figure: exposure window (free amino acid intake) and outcome window (AKI)
# Same layout as the original figure, without the confounders (EuroScore II, BMI, CPB, SBP)

library(ggplot2)

# Curly brace between x_start and x_end at height y; direction = 1 opens upwards, -1 downwards
make_brace <- function(x_start, x_end, y, height = 0.45, direction = 1, n_points = 200) {
  sigmoid <- function(t, steepness = 60) 1 / (1 + exp(-steepness * t))
  t <- seq(0, 1, length.out = n_points)
  half_shape <- 0.5 * sigmoid(t - 0.06) + 0.5 * sigmoid(t - 0.94)
  x_mid <- (x_start + x_end) / 2
  data.frame(
    x = c(x_start + t * (x_mid - x_start), x_end - rev(t) * (x_end - x_mid)),
    y = y + direction * height * c(half_shape, rev(half_shape))
  )
}

braces <- list(
  # Above the axis: exposure on day 4, outcome after day 4
  exposure_day_4     = list(x_start = 3.8, x_end = 5.0, y = 1.2,  direction = 1,
                            label = "Free Amino Acid\nIntake on Day 4", label_x = 4.4),
  aki_after_day_4    = list(x_start = 5.0, x_end = 9.2, y = 1.2,  direction = 1,
                            label = "AKI on any Day after Day 4", label_x = 7.3),
  # Below the axis: exposure on days 1-4, outcome on days 5 and 6
  exposure_days_1_4  = list(x_start = 0.0, x_end = 5.0, y = -1.5, direction = -1,
                            label = "Free Amino Acid Intake on Day 1-4\n/Days of Oral Feeding", label_x = NA),
  aki_days_5_6       = list(x_start = 5.0, x_end = 7.0, y = -1.5, direction = -1,
                            label = "AKI on Days\n5 and 6", label_x = NA)
)

brace_paths <- do.call(rbind, lapply(names(braces), function(brace_name) {
  b <- braces[[brace_name]]
  path <- make_brace(b$x_start, b$x_end, b$y, direction = b$direction)
  path$group <- brace_name
  path
}))

brace_labels <- do.call(rbind, lapply(braces, function(b) {
  data.frame(
    x = ifelse(is.na(b$label_x), (b$x_start + b$x_end) / 2, b$label_x),
    y = b$y + b$direction * 0.65,
    label = b$label,
    vjust = ifelse(b$direction == 1, 0, 1)
  )
}))

# Vertical markers on the time axis
time_markers <- data.frame(
  x     = c(0, 5, 7),
  y_top = c(0, 1.2, 0.4),
  y_bot = c(-1.5, -1.5, -1.5),
  label = c("Surgery", "Day 5\nin ICU", "Day 7\nin ICU")
)

study_timeline_plot <- ggplot() +
  # Time axis
  annotate("segment", x = 0, xend = 9.8, y = 0, yend = 0, linewidth = 0.6,
           arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  annotate("text", x = 9.9, y = 0, label = "Time", hjust = 0, size = 4.5) +
  # Vertical markers
  geom_segment(data = time_markers, aes(x = x, xend = x, y = y_bot, yend = y_top),
               linewidth = 0.5) +
  geom_text(data = time_markers[-1, ], aes(x = x, y = -0.25, label = label),
            hjust = -0.08, vjust = 1, size = 4.5, lineheight = 0.9) +
  annotate("text", x = 0.15, y = -0.45, label = "Surgery", hjust = 0, size = 5) +
  # Braces and their labels
  geom_path(data = brace_paths, aes(x = x, y = y, group = group), linewidth = 0.5) +
  geom_text(data = brace_labels, aes(x = x, y = y, label = label, vjust = vjust),
            size = 4.5, lineheight = 0.9) +
  coord_cartesian(xlim = c(-0.3, 10.6), ylim = c(-3.1, 2.6), clip = "off") +
  theme_void()

print(study_timeline_plot)

ggsave(file.path("figures", "study_timeline.png"), study_timeline_plot,
       width = 10, height = 3.6, dpi = 300, bg = "white")