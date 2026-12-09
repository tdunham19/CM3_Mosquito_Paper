#!/usr/bin/env Rscript

library(tidyverse)
library(readxl)
library(ggpubr)

# Analyze qPCR data from serial cDNA dilutions
# to assess limit of detection for assays
# to detect Aedes anphevirus, verdadero virus, Guadeloupe mosquito virus, and 
# Aedes aegypti actin 4C
#
# MDS 11/6/2026

# setup input and output paths
if (!interactive()) {
  # if running from Rscript
  args           = commandArgs(trailingOnly=TRUE)
  qpcr_input     = args[1]
  output_dir     = "./"
} else {
  # if running via RStudio
  qpcr_input     = "../data/qPCR_standard_curve_data.xlsx"
  output_dir     = "../paper/"
}

plot_output_dir   <- paste0(output_dir, "/figures/")
table_output_dir  <- paste0(output_dir, "/tables/")
text_output_dir   <- paste0(output_dir, "/text/")
rds_output_dir    <- paste0(output_dir, "/rds/")

# create output dirs if necessary
if (!dir.exists(plot_output_dir))  { dir.create(plot_output_dir) }
if (!dir.exists(table_output_dir)) { dir.create(table_output_dir) }
if (!dir.exists(text_output_dir))  { dir.create(text_output_dir) }
if (!dir.exists(rds_output_dir))   { dir.create(rds_output_dir) }


cts_wide <- read_excel(qpcr_input)

cts <- cts_wide %>% pivot_longer(
  cols = starts_with("rep"),
  names_to = c("replicate", ".value"),
  names_sep = "_")
  
# convert Cts to numeric value; Undetermined will be converted to NA
cts$ct  = as.numeric(cts$ct)
cts$tm1 = as.numeric(cts$tm1)

# find expected Tm for each target
# based on the triplicate average of the least dilute sample 
target_tms <- 
  cts %>% 
  filter(neg_log_cDNA_dilution == "1") %>%
  group_by(target, primers) %>%
  summarize(tm_target = mean(tm1), .groups="drop")

# replace "NA" string with "NTC" for NTC samples
cts$neg_log_cDNA_dilution <- replace_values(cts$neg_log_cDNA_dilution, from = "NA", to = "NTC")

# calculate delta from target TM
# call positive if within 1˚C of target Tm
tm_tolerance = 1
cts <- left_join(cts, target_tms)
cts <- cts %>% mutate(delta_tm = tm1 - tm_target,
                      positive = abs(delta_tm) < tm_tolerance)


# plot cts of replicates for an initial assessment
ggplot(filter(cts)) +
  geom_jitter(aes(x=neg_log_cDNA_dilution, 
                 y=ct,
                 fill = positive),
             shape=21, size = 2, color="black", 
             stroke = 0.5, alpha = 0.5,
             height=0, width=0.1) +
  theme_bw() + 
  facet_wrap(~target, ncol = 2) +
  xlab("Negative log10 cDNA dilution") +
  ylab("Ct") 

# based on this plot, decide which points to use for geom_smooth
cts <- 
  cts %>% mutate(max_log_dil = case_when(
    str_detect(target, "actin") ~ 4,
    str_detect(target, "anphe") ~ 5,
    str_detect(target, "GMV_RNA_1") ~ 6,
    str_detect(target, "GMV_RNA_2") ~ 6,
    str_detect(target, "verdadero_virus_RNA_1") ~ 5,
    str_detect(target, "verdadero_virus_RNA_2") ~ 6,
    .default = NA
  ))


# extract coefficients, efficiencies, and R2 for text
lm_data <- filter(cts, neg_log_cDNA_dilution <= max_log_dil)
# lm for each target
models <- by(lm_data, lm_data$target, function(sub) lm(ct ~ as.numeric(neg_log_cDNA_dilution), data = sub))

# this is what the output looks like
summary(models$`actin_5C`)
coef(models$`actin_5C`)
coef(models$`actin_5C`)[1]

# extract key metrics from each model
extracted_metrics <- sapply(models, function(fit) {
  # Get coefficients
  intercept <- unname(coef(fit)[1])
  slope     <- unname(coef(fit)[2])
  
  # Get R-squared from the summary
  r_squared <- summary(fit)$r.squared
  
  # return as named vector
  c(intercept = intercept, slope = slope, r_squared = r_squared)
})

# transpose and convert to a dataframe
assay_metrics <- as.data.frame(t(extracted_metrics))

assay_metrics$target <- row.names(assay_metrics)
row.names(assay_metrics) <- NULL
assay_metrics <- assay_metrics %>% relocate(target)

# calculate qPCR efficiencies from slopes
assay_metrics <- assay_metrics %>% mutate(efficiency = 100*((10 ^ (1/slope)) - 1))

# output to terminal
print(assay_metrics)

# order by R^2
assay_metrics <- assay_metrics %>% arrange(r_squared)

# calculate mean Cts at each point so we can define Ct cutoffs
mean_cts = filter(cts, neg_log_cDNA_dilution <= max_log_dil) %>% 
  group_by(target, neg_log_cDNA_dilution) %>%
  summarize(mean_cts = mean(ct, na.rm = T), .groups = "drop")

max_cts_for_positive_call <- 
  mean_cts %>% 
  group_by(target) %>% 
  arrange(neg_log_cDNA_dilution) %>%
  slice_tail(n=1) %>%
  select(-neg_log_cDNA_dilution, max_ct_for_pos_call = mean_cts)

max_cts_for_positive_call

actin_max <- 
  filter(max_cts_for_positive_call, target == "actin_5C") %>% pull(max_ct_for_pos_call)
gmv_max <- 
  filter(max_cts_for_positive_call, target == "GMV_RNA_1") %>% pull(max_ct_for_pos_call)
anphe_max <- 
  filter(max_cts_for_positive_call, target == "anphevirus") %>% pull(max_ct_for_pos_call)
verdadero_max <- 
  filter(max_cts_for_positive_call, target == "verdadero_virus_RNA_1") %>% pull(max_ct_for_pos_call)
  
# text for paper 
paper_text <- ""
paper_text <- paste0(
  "We established limits of detection for each assay using serially diluted pooled cDNA ",
  "from 24 Poza Rica colony adults (12 males and 12 females). ",
  "The resulting standard curves were used to establish maximum Ct values for calling ",
  "a mosquito positive for a particular virus target. ",
  "Maximum values corresponded to the mean ct value from the most dilute sample that produced 3 positive amplifications (**[@suppfig-qpcr-std]**). ",
  "These maximum Ct values were: ",
  sprintf("%0.1f", actin_max),
  " for actin-5C, ", 
  sprintf("%0.1f", anphe_max),
  " for Aedes anphevirus, ", 
  sprintf("%0.1f", gmv_max),
  " for Guadeloupe mosquito virus RNA 1, and ", 
  sprintf("%0.1f", verdadero_max),
  " for verdadero virus RNA 1 (**[@suppfig-qpcr-std]**)."
)
paper_text

writeLines(paper_text, file(paste0(text_output_dir, "standard_curve_text.txt")))

# save as RDS for use in other analysis scripts
saveRDS(max_cts_for_positive_call,
        paste0(rds_output_dir, "max_cts_for_positive_call.RDS"))

cts <- left_join(cts, max_cts_for_positive_call)

# make labels that include target name + primers
cts <- cts %>% mutate(target_primers = paste0(target, " (", primers, ")"))

# make plot for supp figure
ggplot(filter(cts)) +
  geom_jitter(aes(x=neg_log_cDNA_dilution, 
                 y=ct,
                 # fill = neg_log_cDNA_dilution <= max_log_dil),
                 fill = positive),
             shape=21, size = 2, color="black", 
             stroke = 0.5, alpha = 0.8,
             height=0, width=0.1) +
  geom_smooth(data = filter(cts, neg_log_cDNA_dilution <= max_log_dil),
              aes(x=as.numeric(neg_log_cDNA_dilution), y=ct),
              method = "lm",
             color="slateblue",
             linewidth = 0.5) +
  geom_hline(aes(yintercept = max_ct_for_pos_call),
             color="slateblue",
             linewidth = 0.5, linetype = 2) +
  # add in the R^2 values
  stat_regline_equation(data = filter(cts, neg_log_cDNA_dilution <= max_log_dil),
              aes(x=as.numeric(neg_log_cDNA_dilution), y=ct,
                  label = paste(after_stat(eq.label), after_stat(rr.label), sep = "~~~~")),
    label.x = 4.05, label.y = 18, size = 3, coef.digits = 3, rr.digits = 3) +
  theme_bw() + 
  facet_wrap(~target_primers, ncol = 2) +
  scale_fill_manual(values = c(NA, "slateblue")) +
  theme(legend.position = "none") +
  xlab("-log10 cDNA dilution") +
  ylab("Ct") 

# save PDF
ggsave(paste0(plot_output_dir, "supplemental_figure_qPCR_standard_curves.pdf"), 
       units="in", width=7, height=9)
# save PNG
ggsave(paste0(plot_output_dir, "supplemental_figure_qPCR_standard_curves.png"), 
       units="in", width=7, height=9, device=grDevices::png)
