# Load ggplot2 for visualization
library(ggplot2)
library(tidyr)
library(dplyr)

# Data extracted from Table 2 for KENYA (weighted counts) 
# Education: None/Primary vs. Secondary vs. Post-secondary
kenya_data <- data.frame(
  Education = c("None/Primary", "Secondary", "Post-secondary"),
  Public_Insurance = c(288, 183, 118),
  Private_Insurance = c(20, 11, 39),
  Uninsured = c(965, 328, 69)
)

# Reshape data for plotting (Pivot Longer)
kenya_long <- kenya_data %>% pivot_longer(cols = -Education, names_to = "Status", values_to = "Count") %>%
  group_by(Education) %>%
  mutate(Percent = (Count / sum(Count)) * 100) %>%
  ungroup()

#factoring our labels to avoid alphabetical order sorting
kenya_long$Education <- factor(kenya_long$Education, 
                               levels = c("None/Primary", "Secondary", "Post-secondary"))

# Create the plot
ggplot(kenya_long, aes(Education, Percent, fill = Status)) +
  geom_col(position = "dodge") +
  theme_classic() +
  labs(
    title = "Health Insurance Coverage in Kenya by Education Level",
    subtitle = "Higher education levels correlate with significantly higher insurance uptake",
    caption = "Data source: Odipo et al. (2024), The Lancet Global Health\nChart by: github.com/marvinn0",
    x = NULL,
    y = "Percentage",
    fill = "Insurance Status"
  ) +
  scale_fill_manual(
    labels = c("Private Insurance.", "Public Insurance.", "Uninsured."),
    values = c("#F78311", "#5EB76B", "#E2E2DC")
    ) +
  theme(
    plot.title = element_text(face = "bold", color = "black"),
    plot.subtitle = element_text(face = "plain", color = "gray30"),
    plot.caption = element_text(hjust = 0, size = 8, color = "gray50"),
    plot.caption.position = "plot"
  )