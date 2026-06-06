library(palmerpenguins)
library(ggplot2)
library(dplyr)

data("penguins")

penguins_clean <- penguins %>%
  filter(!is.na(flipper_length_mm),
         !is.na(bill_length_mm),
         !is.na(species),
         !is.na(island))

print(paste("Clean data rows:", nrow(penguins_clean)))

correlation_plot <- ggplot(penguins_clean, 
                           aes(x = flipper_length_mm, 
                               y = bill_length_mm,
                               color = species,
                               shape = island)) +
  
  geom_point(size = 3, alpha = 0.7) +
  
  geom_smooth(method = "lm", 
              se = TRUE, 
              alpha = 0.2,
              aes(group = 1),
              color = "black",
              linetype = "dashed") +
  
  scale_color_manual(values = c("Adelie" = "#FF6B6B", 
                                "Chinstrap" = "#4ECDC4", 
                                "Gentoo" = "#45B7D1")) +
  
  scale_shape_manual(values = c("Torgersen" = 16, 
                                "Biscoe" = 17, 
                                "Dream" = 15)) +
  
  labs(
    title = "Biometric Correlation: Flipper Length vs Bill Length",
    subtitle = "Linear regression showing positive correlation across Antarctic penguins",
    x = "Flipper Length (mm)",
    y = "Bill Length (mm)",
    color = "Species",
    shape = "Island",
    caption = "Dashed line represents linear trend with 95% confidence band"
  ) +
  
  theme_bw() +
  theme(
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray30"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10),
    legend.position = "right"
  )

print(correlation_plot)

ggsave(
  filename = "penguin_correlation_plot.png",
  plot = correlation_plot,
  width = 11,
  height = 7,
  dpi = 300,
  bg = "white"
)

cor_value <- cor(penguins_clean$flipper_length_mm, 
                 penguins_clean$bill_length_mm,
                 use = "complete.obs")

print(paste("Pearson correlation coefficient: r =", round(cor_value, 3)))
print("SUCCESS! Project 2 complete!")

cat("\n=== INTERPRETATION ===\n")
cat("1. Strong positive correlation (r =", round(cor_value, 3), ")\n")
cat("2. Gentoo penguins have the longest flippers and bills\n")
cat("3. Adelie penguins cluster at smaller measurements\n")
cat("4. The linear trendline confirms morphological scaling\n")