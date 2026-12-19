####hierarchical clustering
# Fig. 2e (heatmap + hierarchical clustering) and Supplementary Fig. 8 (PCA, scree plot, cos2)
# Inputs: scale_sleep5.csv (scaled mean NMF components per genotype) and
#         summary_results_PDcollection_stats.csv (scaled mean sleep features per genotype)
# Outputs: $PD_FIGURES/Figure2/ (set by the top-level Makefile), else output/

library(data.table)

fig_dir <- if (Sys.getenv("PD_FIGURES") != "") file.path(Sys.getenv("PD_FIGURES"), "Figure2") else "output"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

dt_parameter <- read.csv("summary_results_PDcollection_stats.csv")

scale_sleep5 <- read.csv("scale_sleep5.csv")



combined_scale_sleep5_parameter<-merge(scale_sleep5, dt_parameter, by="genotype")


library(writexl)
write_xlsx(combined_scale_sleep5_parameter, file.path(fig_dir, "combined_scale_sleep5_parameter_park1_21_250728.xlsx"))

library(pheatmap)
data <- as.matrix(combined_scale_sleep5_parameter[,2:13])
rownames(data) <- combined_scale_sleep5_parameter$genotype


pheatmap(data,
         clustering_distance_rows="correlation",
         clustering_method="mcquitty",
         main = "mcquitty",
         cluster_cols = T, cellwidth = 15, cellheight = 15, angle_col = 45, treeheight_row = 100, cutree_rows = 5,
         width = 10, height = 20, units="cm",
         color=colorRampPalette(c("blue","white","red"))(50),
         filename = file.path(fig_dir, "Fig2e_heatmap_hierarchical_clustering.pdf"))


#### PCA


df.pca <- prcomp(combined_scale_sleep5_parameter[,2:13], center = FALSE,scale. = FALSE)

x <- as.data.frame(df.pca$x)
x$genotype <- combined_scale_sleep5_parameter$genotype
x
library(ggplot2)
ggsave(file.path(fig_dir, "SuppFig8a_PCA_labels.pdf"),
       ggplot(data=x, aes(x=PC1, y=PC2, label=genotype)) + geom_point() + geom_text(),
       width = 20, height = 15, units = "cm")


print(summary(df.pca))

library(ggbiplot)

ggsave(file.path(fig_dir, "SuppFig8a_PCA_biplot_labels.pdf"),
       ggbiplot(df.pca, labels=combined_scale_sleep5_parameter$genotype, alpha = 1, varname.adjust = 0.8, var.axes = TRUE),
       width = 20, height = 20, units = "cm")
ggsave(file.path(fig_dir, "SuppFig8a_PCA_biplot.pdf"),
       ggbiplot(df.pca, alpha = 1, varname.adjust = 0.8, var.axes = TRUE),
       width = 20, height = 20, units = "cm")
ggsave(file.path(fig_dir, "SuppFig8a_PCA_biplot_PC1_PC2.pdf"),
       ggbiplot(df.pca, choices = 1:2, labels=combined_scale_sleep5_parameter$genotype),
       width = 20, height = 20, units = "cm")


#### Quality of representation

# Squared loadings (squared coordinates of variables on principal components)
loadings_squared <- df.pca$rotation^2

# Variance explained by each principal component
variance_explained <- df.pca$sdev^2

# Calculate the cos2 values
cos2 <- sweep(loadings_squared, 2, variance_explained, FUN = "*")

library(corrplot)
pdf(file.path(fig_dir, "SuppFig8c_cos2.pdf"), width = 8, height = 8)
corrplot(cos2, is.corr = FALSE, tl.col = 'black', col = COL1('Reds', 100))
invisible(dev.off())



### Create the Scree Plot
#calculate total variance explained by each principal component
var_explained = df.pca$sdev^2 / sum(df.pca$sdev^2)

#create scree plot
library(ggplot2)

ggsave(file.path(fig_dir, "SuppFig8b_scree_plot.pdf"),
       qplot(c(1:12), var_explained) +
         geom_col() +
         xlab("Principal Component") +
         ylab("Variance Explained") +
         ggtitle("Scree Plot") +
         ylim(0, 0.5),
       width = 12, height = 10, units = "cm")
