# patient_table.R
# Table for the presentation: study population by AKI and ICU mortality,
# saved as a figure so it fits the slide like the other plots.
#
# Run from the project root (open the .Rproj first).
# Output: figures/patient_table.png

source("R/helpers.R")
source("R/data_prep.R")

library(ggplot2)

# ---- 1. Counts --------------------------------------------------------------
# Works whether the columns are still "Yes"/"No" or already 0/1
is_yes <- function(x) as.character(x) %in% c("Yes", "yes", "1")

stopifnot(!anyDuplicated(dat$PatientID))

aki  <- is_yes(dat$AKI_any)       # new AKI after day 4
died <- is_yes(dat$died_in_ICU)

n_all <- nrow(dat)
tab <- data.frame(
  category = c("Total number of patients",
               "Patients who developed AKI",
               "Patients without AKI who died in ICU",
               "Patients without AKI who survived ICU"),
  n = c(n_all, sum(aki), sum(!aki & died), sum(!aki & !died))
)
tab$pct <- sprintf("%.1f%%", 100 * tab$n / n_all)

stopifnot(sum(tab$n[2:4]) == n_all)   # the 3 groups cover everyone
print(tab)                            # expect 293 | 74 | 15 | 204

# ---- 2. Draw the table ------------------------------------------------------
tab$y <- rev(seq_len(nrow(tab)))      # first row on top
x_lab <- 0; x_n <- 7.2; x_pct <- 8.8
y_head <- nrow(tab) + 1

p <- ggplot(tab) +
  # light shading on every second row
  geom_rect(data = tab[tab$y %% 2 == 0, ],
            aes(xmin = -0.2, xmax = 9.6, ymin = y - 0.5, ymax = y + 0.5),
            fill = "grey95") +
  # header
  annotate("text", x = x_lab, y = y_head, label = "Patient category",
           hjust = 0, fontface = "bold", size = 5) +
  annotate("text", x = x_n, y = y_head, label = "Patients",
           fontface = "bold", size = 5) +
  annotate("text", x = x_pct, y = y_head, label = "% of total",
           fontface = "bold", size = 5) +
  geom_hline(yintercept = y_head - 0.5, linewidth = 0.6) +
  geom_hline(yintercept = 0.5, linewidth = 0.6) +
  # rows (total row in bold)
  geom_text(aes(x = x_lab, y = y, label = category,
                fontface = ifelse(y == max(y), "bold", "plain")),
            hjust = 0, size = 5) +
  geom_text(aes(x = x_n, y = y, label = n,
                fontface = ifelse(y == max(y), "bold", "plain")), size = 5) +
  geom_text(aes(x = x_pct, y = y, label = pct,
                fontface = ifelse(y == max(y), "bold", "plain")), size = 5) +
  coord_cartesian(xlim = c(-0.2, 9.6), ylim = c(0.4, y_head + 0.5), expand = FALSE) +
  theme_void()

ggsave("figures/patient_table.png", p, width = 10, height = 3.2, dpi = 300,
       bg = "white")