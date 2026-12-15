#This R script uses the information table of the number of introns within each species and their respective families to create a graph showing the specific number of introns for each of the 150 species.

library(readxl)
library(ggplot2)
library(dplyr)

df <- read_excel("intron_data.xlsx", sheet = 1)

df$species <- factor(df$species, levels = unique(df$species))
df$original_order <- 1:nrow(df)  

df <- df %>% 
  mutate(reversed_row_num = nrow(df) - original_order + 1) 

family_info <- df %>%
  group_by(family) %>%
  summarise(
    start_row = min(reversed_row_num), 
    end_row = max(reversed_row_num),  
    mid_row = (start_row + end_row) / 2,
    .groups = 'drop'
  ) %>%
  arrange(start_row) 

x_max <- 60
x_min_for_labels <- -x_max * 0.45
n_species <- nrow(df)

p <- ggplot(df, aes(x = introns, y = species)) +
  geom_col(width = 0.5, fill = "gray50") +
  scale_y_discrete(limits = rev(levels(df$species))) +
  
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.05)),
    limits = c(x_min_for_labels, x_max),
    breaks = seq(0, 60, by = 10),
    name = "Total number of introns"
  ) +
  
  geom_segment(
    data = family_info,
    aes(
      x = x_min_for_labels + 0.08 * x_max, 
      xend = x_min_for_labels + 0.08 * x_max,
      y = start_row - 0.5, 
      yend = end_row + 0.5 
    ),
    color = "black", 
    linewidth = 0.5
  ) +
  
  geom_segment(
    data = family_info %>% 
      filter(end_row < n_species),  
    aes(
      x = x_min_for_labels + 0.05 * x_max,  
      xend = x_min_for_labels + 0.3 * x_max, 
      y = end_row + 0.5, 
      yend = end_row + 0.5
    ),
    color = "gray70",
    linetype = "dashed",
    linewidth = 0.5
  ) +
  
  geom_text(
    data = family_info,
    aes(
      x = x_min_for_labels + 0.06 * x_max,  
      y = mid_row ,           
      label = family
    ),
    hjust = 1,  
    vjust = 0.5,
    size = 3.5,
    angle = 0,
    fontface = "bold"
  ) +
  
  theme_minimal() +
  theme(
    axis.title.y = element_blank(),
    axis.title.x = element_text(size = 9, face = "bold"),
    axis.text.x = element_text(size = 9, color = "black"),
    axis.text.y = element_text(size = 9, hjust = 1, face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.x = element_line(color = "gray90", linewidth = 0.5),
    axis.ticks.y = element_line(color = "black"),
    axis.line.x = element_line(color = "black", linewidth = 0.5),
    plot.margin = margin(l = 150, r = 20, t = 20, b = 20)
  ) +
  
  geom_vline(xintercept = 0, color = "black", linetype = "solid", linewidth = 1) +
  
  coord_cartesian(xlim = c(0, x_max), clip = "off")

n_species <- nrow(df)
optimal_height <- max(8, n_species * 0.3)  

ggsave(
  "intron_plot.pdf",
  plot = p,
  width = 12,
  height = optimal_height,
  device = "pdf"
)
