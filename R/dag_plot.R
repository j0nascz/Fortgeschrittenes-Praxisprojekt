# dag_plot.R
# Redrawn DAG for the presentation (same nodes and arrows as figures/dag.png),
# in the colours of the other figures: exposure blue, outcome red,
# confounders grey, unmeasured illness severity with dashed arrows.
#
# Run from the project root (open the .Rproj first).
# Output: figures/dag_clean.png   (the original figures/dag.png is not touched)

library(ggplot2)

# ---- 1. Nodes (x/y positions on a plain canvas) -----------------------------
nodes <- data.frame(
  id    = c("sev", "oral", "bmi", "sbp", "euro", "cpb", "pro", "aki"),
  label = c("Illness severity\n(not measured)", "Oral feeding days", "BMI", "SBP",
            "EuroSCORE II", "CPB duration", "Protein intake\n(exposure)", "AKI\n(outcome)"),
  x     = c(5.0, 0.6, 2.3, 5.0, 7.9, 9.7, 1.4, 8.6),
  y     = c(5.3, 3.2, 3.2, 3.2, 3.2, 3.2, 0.8, 0.8),
  type  = c("unmeasured", rep("confounder", 5), "exposure", "outcome")
)

# ---- 2. Edges (from -> to) --------------------------------------------------
edges <- data.frame(
  from = c("sev", "sev", "sev", "oral", "bmi", "bmi", "sbp", "sbp",
           "euro", "euro", "cpb", "cpb", "pro"),
  to   = c("oral", "pro", "aki", "pro", "pro", "aki", "pro", "aki",
           "pro", "aki", "pro", "aki", "aki")
)
edges <- cbind(edges,
               setNames(nodes[match(edges$from, nodes$id), c("x", "y")], c("x0", "y0")),
               setNames(nodes[match(edges$to,   nodes$id), c("x", "y")], c("x1", "y1")))

# Shorten each arrow so it starts/ends outside the labels
len <- sqrt((edges$x1 - edges$x0)^2 + (edges$y1 - edges$y0)^2)
ux  <- (edges$x1 - edges$x0) / len
uy  <- (edges$y1 - edges$y0) / len
edges$xs <- edges$x0 + ux * 0.45;  edges$ys <- edges$y0 + uy * 0.45
edges$xe <- edges$x1 - ux * 0.60;  edges$ye <- edges$y1 - uy * 0.60

edges$kind <- ifelse(edges$from == "pro" & edges$to == "aki", "main",
                     ifelse(edges$from == "sev", "unmeasured", "confounder"))

# ---- 3. Plot ----------------------------------------------------------------
# One layer per edge kind and per node type, with fixed colours (no scales needed)
arr <- arrow(length = unit(0.14, "inches"), type = "closed")

edge_layer <- function(k, col, lwd, lty) {
  geom_segment(data = subset(edges, kind == k),
               aes(x = xs, y = ys, xend = xe, yend = ye),
               colour = col, linewidth = lwd, linetype = lty, arrow = arr)
}

node_layer <- function(t, fill, col, face, border = 0) {
  geom_label(data = subset(nodes, type == t),
             aes(x = x, y = y, label = label),
             fill = fill, colour = col, fontface = face, size = 4.4,
             label.padding = unit(0.5, "lines"), label.size = border)
}

p <- ggplot() +
  edge_layer("confounder", "grey60", 0.5, "solid") +
  edge_layer("unmeasured", "grey60", 0.5, "dashed") +
  edge_layer("main",       "grey15", 1.3, "solid") +
  node_layer("confounder", "grey92",  "grey10", "plain") +
  node_layer("unmeasured", "white",   "grey35", "italic", border = 0.4) +
  node_layer("exposure",   "#2E5A87", "white",  "bold") +
  node_layer("outcome",    "#C0504D", "white",  "bold") +
  annotate("text", x = 5, y = 0.5, label = "?", size = 6, fontface = "bold") +
  coord_cartesian(xlim = c(-0.6, 10.8), ylim = c(0, 6), expand = FALSE) +
  theme_void()

ggsave("figures/dag_clean.png", p, width = 11, height = 5.5, dpi = 300, bg = "white")