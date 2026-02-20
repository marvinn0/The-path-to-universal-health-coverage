# Load libraries
library(ggplot2)
library(tidyr)
library(dplyr)
library(grid)

# Palette
col_private   <- "#F78311"
col_public    <- "#5EB76B"
col_uninsured <- "#C4C4BC"

# Data extracted from Table 2 for KENYA (weighted counts)
kenya_long <- data.frame(
  Education = c("None/Primary", "Secondary", "Post-secondary"),
  Public_Insurance = c(288, 183, 118),
  Private_Insurance = c(20, 11, 39),
  Uninsured = c(965, 328, 69)
) |>
  pivot_longer(cols = -Education, names_to = "Status", values_to = "Count") |>
  group_by(Education) |>
  mutate(
    Percent = (Count / sum(Count)) * 100,
    Education = factor(Education, levels = c("None/Primary", "Secondary", "Post-secondary"))
  ) |>
  ungroup()

# Build plot
p <- ggplot(kenya_long, aes(Education, Percent, fill = Status)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65) +
  geom_text(aes(label = ifelse(Status == "Uninsured" & Education %in% c("None/Primary", "Post-secondary"),
                               paste0(round(Percent), "%"), NA), group = Status),
            position = position_dodge(width = 0.72),
            vjust = -0.5, size = 2.9, color = "black", na.rm = TRUE) +
  # Bracket annotation: uninsured decline
  annotate("segment", x = 1.24, xend = 1.24, y = 88, yend = 82,
           color = "gray55", linewidth = 0.35) +
  annotate("segment", x = 1.24, xend = 3.24, y = 88, yend = 88,
           color = "gray55", linewidth = 0.35) +
  annotate("segment", x = 3.24, xend = 3.24, y = 88, yend = 38,
           color = "gray55", linewidth = 0.35) +
  annotate("text", x = 2.24, y = 92,
           label = "Uninsured rate more than halved",
           size = 3.2, color = "gray40", hjust = 0.5) +
  labs(
    title = "Health Insurance Coverage in Kenya by Education Level",
    subtitle = "Higher education levels correlate with significantly higher insurance uptake",
    x = NULL,
    y = "Percentage (%)",
    fill = NULL
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.18)),
    breaks = seq(0, 100, 25)
  ) +
  scale_fill_manual(
    labels = c("Private Insurance", "Public Insurance", "Uninsured"),
    values = c(col_private, col_public, col_uninsured)
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title           = element_text(face = "bold", color = "#1a1a1a", size = 11, margin = margin(b = 3)),
    plot.subtitle        = element_text(color = "gray40", size = 8.5, margin = margin(b = 10)),
    plot.background      = element_rect(fill = "white", color = NA),
    panel.grid           = element_blank(),
    axis.line.x          = element_line(color = "gray80", linewidth = 0.4),
    axis.ticks           = element_blank(),
    axis.text.x          = element_text(color = "gray30", size = 9),
    axis.text.y          = element_text(color = "gray60", size = 8),
    axis.title.y         = element_text(color = "gray50", size = 8, margin = margin(r = 6)),
    legend.position      = "top",
    legend.justification = "left",
    legend.text          = element_text(color = "gray30", size = 8.5),
    legend.key.size      = unit(0.45, "cm"),
    legend.key.spacing.x = unit(0.3, "cm"),
    plot.margin          = margin(t = 10, r = 10, b = 2, l = 10)
  )

# Render plot with perfectly aligned left/right captions
grid.newpage()
pushViewport(viewport(layout = grid.layout(2, 1, heights = unit(c(1, 20), c("null", "points")))))

pushViewport(viewport(layout.pos.row = 1))
print(p, newpage = FALSE)
popViewport()

pushViewport(viewport(layout.pos.row = 2))
grid.text("Data source: Odipo et al. (2024), The Lancet Global Health",
          x = 0.02, y = 0.6, just = c("left", "top"),
          gp = gpar(fontsize = 7.5, col = "gray55"))
grid.text("Chart: github.com/marvinn0",
          x = 0.98, y = 0.6, just = c("right", "top"),
          gp = gpar(fontsize = 7.5, col = "gray55"))
popViewport()
