#This R script creates a violin plot showing the proportion of coding density for  hosts group and environmental group..

library(readr)
library(ggplot2)
library(ggpubr)

df <- read_csv("coding density.csv", show_col_types = FALSE)

df$Group <- as.factor(trimws(df$Group))

df <- df[is.finite(df$CodingDensity), ]

theme_set(theme_minimal(base_family = "Times New Roman"))

group_levels <- levels(df$Group)
comparisons_list <- list(c(group_levels[1], group_levels[2]))

p <- ggviolin(df, x = "Group", y = "CodingDensity", 
              fill = "Group", 
              palette = c("#B2A3DD", "#96CCEA"), 
              add = "boxplot", 
              add.params = list(width = 0.1, alpha = 0.5),
              dot.plot = TRUE,
              dot.params = list(size = 1.5, jitter = 0.2),
              xlab = "",
              ylab = "Coding density(%)"
) + 
  stat_compare_means(
    method = "wilcox.test", 
    label = "p.signif",       
    label.y = 1 * max(df$CodingDensity, na.rm = TRUE),
    label.x = 1.5,            
    vjust = -0.5,             
    hjust = 0.5,              
    size = 5                  
  ) +
  stat_compare_means(
    method = "wilcox.test", 
    label = "p.format",       
    comparisons = comparisons_list,
    label.y = 1.05 * max(df$CodingDensity, na.rm = TRUE),
    label.x = 1.5,            
    vjust = -0.8,               
    hjust = 0.5,              
    size = 5,
    bracket.size = 1                  
  ) +
  labs(title = NULL) + 
  theme(
    legend.position = "none",
    legend.title = element_blank(), 
    plot.margin = margin(t = 15, r = 5, b = 5, l = 5, unit = "pt"),
    axis.title.y = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 12, color = "black"),
    axis.line = element_line(linewidth = 1, color = "black")
  )

print(p)

ggsave(
  filename = "Violin_CodingDensity.pdf", 
  plot = p, 
  width = 5, 
  height = 6,
  device = cairo_pdf,
  dpi = 300
)
