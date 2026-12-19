# Supplementary Fig. 10b, step 2: hierarchical clustering of the Parkinsonism mutants
# together with pdf KO. Copied from _revision_pdfKO/250215_script_mean_clustering_NMF_pdf.R;
# changes: relative input paths, figure written to a file, and the input pair fixed to the
# 2025-02-15 tables (the original script read them and then overwrote them with the
# 2024-06-27 versions; the 2025-02-15 pair is the one reproduced exactly by
# scaling_pdfKO_with_PD_mutants.R and matches the output name *_250215.xlsx).
# Inputs: scale_sleep5_pdf_250215.csv, summary_results_PDcollection_pdf_stats250215.csv
# Output: $PD_FIGURES/SuppFig10/
library(data.table)
fig_dir <- if (Sys.getenv("PD_FIGURES") != "") file.path(Sys.getenv("PD_FIGURES"), "SuppFig10") else "output"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

dt_parameter <- read.csv("summary_results_PDcollection_pdf_stats250215.csv")
scale_sleep5 <- read.csv("scale_sleep5_pdf_250215.csv")

combined_scale_sleep5_parameter_pdf<-merge(scale_sleep5, dt_parameter, by="genotype")

library(writexl)
write_xlsx(combined_scale_sleep5_parameter_pdf, file.path(fig_dir, "combined_scale_sleep5_parameter_pdf_250215.xlsx"))

library(pheatmap)
data <- as.matrix(combined_scale_sleep5_parameter_pdf[,2:13])
rownames(data) <- combined_scale_sleep5_parameter_pdf$genotype

pheatmap(data,
         clustering_distance_rows="correlation",
         clustering_method="ward.D",
         main = "ward.D",
         cluster_cols = T, cellwidth = 15, cellheight = 15, angle_col = 45, treeheight_row = 100, cutree_rows = 6,
         width = 10, height = 20, units="cm", fontsize=11,
         color=colorRampPalette(c("blue","white","red"))(50),
         filename = file.path(fig_dir, "SuppFig10b_heatmap_clustering_with_pdfKO.pdf"))
