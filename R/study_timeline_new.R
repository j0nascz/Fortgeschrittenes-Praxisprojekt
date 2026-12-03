
library(ggplot2)

# Colours
exposure_col <- "#3974B8"
outcome_col  <- "#16877E"
text_col     <- "#273444"

# Exposure and outcome windows
timeline <- data.frame(
  label = c(
    "Average protein intake",
    "Protein intake on day 4",
    "Primary outcome: new AKI",
    "Secondary outcome: new AKI"
  ),
  xmin = c(1, 4, 5, 5),
  xmax = c(5, 5, 8.7, 7),
  y = c(4, 3, 1.5, 0.5),
  type = c("Exposure", "Exposure", "Outcome", "Outcome"),
  annotation = c(
    "Days 1–4",
    "Day 4",
    "Until ICU discharge or death",
    "Days 5–6"
  )
)

# Create timeline
study_timeline_plot <- ggplot() +
  
  # Background: exposure period
  annotate(
    "rect",
    xmin = 1, xmax = 5,
    ymin = -0.1, ymax = 4.7,
    fill = exposure_col, alpha = 0.04
  ) +
  
  # Background: outcome period
  annotate(
    "rect",
    xmin = 5, xmax = 9,
    ymin = -0.1, ymax = 4.7,
    fill = outcome_col, alpha = 0.04
  ) +
  
  # Daily grid lines
  geom_vline(
    xintercept = 1:8,
    colour = "#DDE2E8",
    linewidth = 0.35
  ) +
  
  # Horizontal separation between sections
  annotate(
    "segment",
    x = -2.8, xend = 9,
    y = 2.25, yend = 2.25,
    colour = "#DDE2E8",
    linewidth = 0.5
  ) +
  
  # Exposure and outcome bars
  geom_rect(
    data = timeline,
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = y - 0.32,
      ymax = y + 0.32,
      fill = type
    )
  ) +
  
  # Arrow indicating continued follow-up
  annotate(
    "polygon",
    x = c(8.7, 9.0, 8.7),
    y = c(1.18, 1.5, 1.82),
    fill = outcome_col
  ) +
  
  # Labels inside the bars
  geom_text(
    data = timeline,
    aes(
      x = (xmin + xmax) / 2,
      y = y,
      label = annotation
    ),
    colour = "white",
    fontface = "bold",
    size = 4.3
  ) +
  
  # Row labels
  geom_text(
    data = timeline,
    aes(y = y, label = label),
    x = 0.8,
    hjust = 1,
    colour = text_col,
    size = 4.5
  ) +
  
  # Section headings
  annotate(
    "text",
    x = -2.8, y = 4.7,
    label = "EXPOSURE",
    hjust = 0,
    colour = exposure_col,
    fontface = "bold",
    size = 4.8
  ) +
  
  annotate(
    "text",
    x = -2.8, y = 1.95,
    label = "OUTCOMES",
    hjust = 0,
    colour = outcome_col,
    fontface = "bold",
    size = 4.8
  ) +
  
  # Separation between exposure and outcome periods
  geom_vline(
    xintercept = 5,
    linetype = "dashed",
    linewidth = 0.7,
    colour = "#667085"
  ) +
  
  # ICU day labels
  annotate(
    "text",
    x = seq(1.5, 7.5, by = 1),
    y = 5.1,
    label = c(paste("Day", 1:6), "Day 7+"),
    colour = text_col,
    fontface = "bold",
    size = 4.5
  ) +
  
  # Timeline boundary labels
  annotate(
    "text",
    x = 1, y = -0.5,
    label = "ICU admission",
    colour = text_col,
    size = 4
  ) +
  
  annotate(
    "text",
    x = 5, y = -0.5,
    label = "End of day 4",
    colour = text_col,
    fontface = "bold",
    size = 4
  ) +
  
  # Colour mapping
  scale_fill_manual(
    values = c(
      "Exposure" = exposure_col,
      "Outcome" = outcome_col
    )
  ) +
  
  coord_cartesian(
    xlim = c(-3, 9.3),
    ylim = c(-0.9, 5.5),
    clip = "off",
    expand = FALSE
  ) +
  
  theme_void() +
  
  theme(
    legend.position = "none",
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    plot.margin = margin(15, 20, 15, 20)
  )

# Display the plot
print(study_timeline_plot)

# Save the plot


ggsave(
  filename = file.path("figures", "study_timeline_new.png"),
  plot = study_timeline_plot,
  width = 12,
  height = 4.8,
  dpi = 300,
  bg = "white"
)
