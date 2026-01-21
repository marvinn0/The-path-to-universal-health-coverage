# Load ggplot2 for visualization
library(ggplot2)

# Data extracted from Table 2 for KENYA (weighted counts) 
# Education: None/Primary vs. Secondary vs. Post-secondary
kenya_data <- data.frame(
  Education = c("None/Primary", "Secondary", "Post-secondary"),
  Public_Insurance = c(288, 183, 118),
  Private_Insurance = c(20, 11, 39),
  Uninsured = c(965, 328, 69)
)

# Reshape data for plotting (Pivot Longer)
library(tidyr)
kenya_long <- pivot_longer(kenya_data, cols = -Education, names_to = "Status", values_to = "Count")

#factoring our labels to avoid alphabetical order sorting
kenya_long$Education <- factor(kenya_long$Education, 
                               levels = c("None/Primary", "Secondary", "Post-secondary"))

# Create the plot
ggplot(kenya_long, aes(Education, Count, fill = Status)) +
  geom_col(position = "dodge") +
  theme_classic() +
  theme(
    plot.subtitle = element_text(face = "plain", color = "gray30", size = 12),
    plot.caption = element_text(hjust = 0, face = "plain", size = 8, color = "gray50")
  ) +
  labs(
    title = "Health Insurance Coverage in Kenya by Education Level",
    subtitle = "How the level of education affects health coverage seeking behavior",
    caption = "Data source: Odipo et al. (2024), The Lancet Global Health",
    x = NULL,
    y = NULL,
    fill = "Insurance Status"
  ) +
  scale_fill_manual(
    labels = c("Private Insurance.", "Public Insurance.", "Uninsured."),
    values = c("#F78311", "#5EB76B", "#E2E2DC")
    )