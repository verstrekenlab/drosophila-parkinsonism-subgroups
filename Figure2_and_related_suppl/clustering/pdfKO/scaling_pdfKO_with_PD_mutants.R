# Supplementary Fig. 10b, step 1: scaled mean NMF components per genotype, including pdf KO.
# Copied from _revision_pdfKO/"scaling pdf KO with PD mutants.R" (2025-02-15); only the
# input/output paths were changed.
# Input:  ToSleepVector_aggregated_5c_all_pdf.csv (per-fly NMF components of the pdf KO revision)
# Output: $PD_FIGURES/SuppFig10/scale_sleep5_pdf_250215.xlsx (same values as scale_sleep5_pdf_250215.csv)
library(data.table)
fig_dir <- if (Sys.getenv("PD_FIGURES") != "") file.path(Sys.getenv("PD_FIGURES"), "SuppFig10") else "output"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

# load the data:
# first NMF data
dt <- read.csv("ToSleepVector_aggregated_5c_all_pdf.csv")

setDT(dt)
# calcualte the mean per genotype
mean_dt_sleep_5_pdf <- dt[ ,list(mean_comp_sleep_0=mean(component_0),
                             mean_comp_sleep_1=mean(component_1), 
                             mean_comp_sleep_2=mean(component_2), 
                             mean_comp_sleep_3=mean(component_3),
                             mean_comp_sleep_4=mean(component_4)),                 by=genotype]
#remove genotypes
row_names_df_to_remove<-c(";Dj-1a[KO];",";;Dj-1b[KO]")

rownames(mean_dt_sleep_5_pdf) <- mean_dt_sleep_5_pdf$genotype

mean_dt_sleep_5_2<-mean_dt_sleep_5_pdf[!(rownames(mean_dt_sleep_5_pdf) %in% row_names_df_to_remove),]

# scale NMF data
scale_sleep5_pdf<-cbind(mean_dt_sleep_5_2[,1], data.table(scale(mean_dt_sleep_5_2[,2:6])))

#export dataframe
library(writexl)
write_xlsx(scale_sleep5_pdf, file.path(fig_dir, "scale_sleep5_pdf_250215.xlsx"))
