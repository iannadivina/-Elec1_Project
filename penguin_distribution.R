library(palmerpenguins)
library(ggplot2)
library(dplyr)

data("penguins")

penguins_clean <- penguins %>%
  filter(!is.na(species),
         !is.na(body_mass_g),
         !is.na(flipper_length_mm),
         !is.na(bill_length_mm))

nrow(penguins_clean)

penguin_plot <- ggplot(penguins_clean, aes(x = species, y = body_mass_g, fill = species)) +
  
  geom_violin(alpha = 0.6, trim = FALSE) +
  
  geom_boxplot(alpha = 0.3, width = 0.2, color = "black", outlier.shape = 16) +
  
  facet_wrap(~species, scales = "free_x") +
  
  scale_fill_manual(values = c("Adelie" = "#FF6B6B", 
                               "Chinstrap" = "#4ECDC4", 
                               "Gentoo" = "#45B7D1")) +
  
  labs(
    title = "Physiological Variations Among Antarctic Penguin Species",
    subtitle = "Body mass distribution with median and quartile boundaries",
    x = "Penguin Species",
    y = "Body Mass (g)",
    fill = "Species",
    caption = "Source: Palmer Station Antarctica LTER Data"
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray30"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 10),
    legend.position = "bottom",
    strip.text = element_text(size = 12, face = "bold", color = "white"),
    strip.background = element_rect(fill = "gray30")
  )

print(penguin_plot)

ggsave(
  filename = "penguin_distribution_plot.png",
  plot = penguin_plot,
  width = 10,
  height = 7,
  dpi = 300,
  bg = "white"
)
