#This R script uses the intron domain table to draw pairwise comparison box plots for the three categories: HEGs, Other domain, and Without domain.

library(readxl)
library(ggplot2)
library(ggpubr)
library(showtext)

showtext_auto()

file_path <- "intron_HEG_analysis.xlsx"  
df <- read_excel(file_path)
df$HEGs <- as.factor(df$HEGs)

my_comparisons <- list(
  c("HEGs", "Without domain"),
  c("HEGs", "Other domain"),
  c("Without domain", "Other domain")
)

p <- ggboxplot(df, x = "HEGs", y = "Intron length",
               
               fill = "HEGs",                       
               color = "HEGs",                      
               palette = c("#0072B2", "#D55E00", "#009E73"),   
               alpha = 0.4,                         
               bxp.errorbar = TRUE,                 
               bxp.errorbar.width = 0.4,            
               size = 0.6,                          
               width = 0.6,                         
               add = "jitter",                      
               add.params = list(size = 0.5, alpha = 0.5)  
) +

  labs(
    x = "",                         
    y = "Intron length(bp)"         
  ) +

  stat_compare_means(
    comparisons = my_comparisons,  
    method = "wilcox.test",       
    label = "p.signif",            
    label.y.npc = 0.85,            
    vjust = 0.1,                  
    size = 5,                      
    bracket.size = 0.5             
  ) +

  theme_minimal(base_family = "Times New Roman") + 
  theme(
    legend.position = "none",      
    axis.text = element_text(size = 12, color = "black"), 
    axis.title = element_text(size = 14, face = "bold"),  
    axis.line = element_line(color = "black")           
  )

print(p)

ggsave("HEGs_Boxplot_ThreeGroups.pdf", plot = p, device = cairo_pdf, 
       width = 7, height = 6, dpi = 300)
