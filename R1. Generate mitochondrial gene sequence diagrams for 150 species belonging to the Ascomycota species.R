#This R script generates a mitochondrial gene sequence diagram for 150 species in the Ascomycota phylum, using the corresponding gene location order table in the annotation information of each species, and annotates the family information. Since mitochondrial genes are circular in structure, we designated the nad2 gene, which is present in all 150 species, as the starting point. Then, we arranged them in sequence and drew the diagram.

library(ComplexHeatmap)
library(readxl)
library(readr)
library(dplyr)
library(RColorBrewer)
library(circlize)
library(colorspace)

meta_data <- read_excel("shunxu.xlsx")
meta_data$GenBank <- as.character(meta_data$GenBank)

gene_data <- read_tsv("coregene.tsv", col_types = cols())
gene_data$GenBank <- as.character(gene_data$GenBank)

reorder_genome <- function(df) {  
  if (!("nad2" %in% df$Gene_Name)) {
    return(df)
  }

  nad2_idx <- which(df$Gene_Name == "nad2")[1]  
  df_reordered <- bind_rows(
    df %>% slice(nad2_idx:nrow(df)),
    df %>% slice(1:(nad2_idx - 1))
  )
  
  return(df_reordered)
}
gene_data_reordered <- gene_data %>%
  group_by(GenBank) %>%
  group_modify(~ reorder_genome(.x)) %>%  
  ungroup()

gene_data_sorted <- gene_data_reordered %>%  
  mutate(Species_ID = factor(GenBank, levels = unique(meta_data$GenBank))) %>% 
  arrange(Species_ID) %>% 
  group_by(GenBank) %>% 
  mutate(Gene_Pos_Index = row_number()) %>% 
  ungroup()

target_genes <- c("nad2", "nad3", "atp9", "cox2", "nad4L", "nad5", "cob", "cox1", "nad1", "nad4", "atp8", "atp6", "cox3", "nad6")
all_genes <- unique(gene_data_sorted$Gene_Name)
other_genes <- setdiff(all_genes, target_genes)
plot_genes <- c(target_genes, other_genes)

cols_paired <- brewer.pal(12, "Paired")
cols_set3 <- brewer.pal(12, "Set3")
all_gene_cols <- c(cols_paired, cols_set3)
gene_colors <- setNames(all_gene_cols[1:length(plot_genes)], plot_genes)

families <- unique(meta_data$Family)
num_families <- length(families)

if (num_families <= 12) {
  family_palette <- brewer.pal(num_families, "Set3")
} else {
  cols_set3 <- brewer.pal(12, "Set3")
  cols_paired <- brewer.pal(12, "Paired")
  cols_dark2 <- brewer.pal(8, "Dark2")

  combined_cols <- c(cols_set3, cols_paired, cols_dark2)

  if (num_families > length(combined_cols)) {
    set.seed(123) 
    extra_cols <- rainbow(num_families - length(combined_cols), s = 0.8, v = 0.9)
    family_palette <- c(combined_cols, extra_cols)
  } else {
    family_palette <- combined_cols[1:num_families]
  }
}

family_colors <- setNames(family_palette, families)

species_order <- unique(gene_data_sorted$GenBank)
max_gene_pos <- max(gene_data_sorted$Gene_Pos_Index)

mat <- matrix(NA, nrow = length(species_order), ncol = max_gene_pos)
rownames(mat) <- species_order
colnames(mat) <- 1:max_gene_pos

for (i in 1:nrow(gene_data_sorted)) {
  sp <- gene_data_sorted$GenBank[i]
  pos <- gene_data_sorted$Gene_Pos_Index[i]
  gene <- gene_data_sorted$Gene_Name[i]
  mat[sp, pos] <- gene
}

meta_data_ordered <- meta_data[match(rownames(mat), meta_data$GenBank), ]

ha <- rowAnnotation(
  Family = meta_data_ordered$Family,
  col = list(Family = family_colors),
  show_annotation_name = FALSE,
  width = unit(20, "mm"),
  show_legend = FALSE
)

ht <- Heatmap(
  mat,
  name = "Genes",
  col = gene_colors,
  na_col = "white",            
  rect_gp = gpar(col = "white", lwd = 0.4), 
  cluster_rows = FALSE,         
  cluster_columns = FALSE,      
  show_row_names = FALSE,       
  show_column_names = FALSE,    
  row_title = NULL,
  column_title = NULL,
  left_annotation = ha,         
  show_heatmap_legend = FALSE
)


lgd_genes <- Legend(
  title = "Genes", 
  at = names(gene_colors),              
  legend_gp = gpar(fill = gene_colors), 
  type = "points", 
  pch = 22,                  
  size = unit(6, "mm"),
  labels_gp = gpar(fontsize = 12),
  direction = "horizontal"   
)

lgd_family <- Legend(
  title = "Family", 
  at = names(family_colors),            
  legend_gp = gpar(fill = family_colors), 
  type = "points", 
  pch = 22,                  
  size = unit(6, "mm"),
  labels_gp = gpar(fontsize = 12),
  direction = "vertical"     
)

draw(ht, padding = unit(c(30, 100, 10, 10), "mm")) 

draw(lgd_genes, x = unit(0.97, "npc"), y = unit(0.05, "npc"), just = "bottom")

draw(lgd_family, x = unit(0.01, "npc"), y = unit(0.5, "npc"), just = "left")

pdf("mitochondrial_gene_order.pdf", width = 16, height = 9)
draw(ht, padding = unit(c(30, 100, 10, 10), "mm"))
draw(lgd_genes, x = unit(0.97, "npc"), y = unit(0.05, "npc"), just = "bottom")
draw(lgd_family, x = unit(0.01, "npc"), y = unit(0.5, "npc"), just = "left")
dev.off()
