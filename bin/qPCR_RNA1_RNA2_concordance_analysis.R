#!/usr/bin/env Rscript

library(tidyverse)
library(readxl)
library(patchwork)
library(ggpubr)

# Analyze qPCR data related to the concordance between
# detection of Guadeloupe mosquito virus and verdadero virus
# using qPCR targeting RNA 1 vs. RNA 2
#
# We would expect that legitimate positive mosquitoes are positive
# for both viral RNAs and that detection of these RNAs
# should be at similar levels
#
# MDS 10/26/2026

# setup input and output paths
if (!interactive()) {
  # if running from Rscript
  args            = commandArgs(trailingOnly=TRUE)
  gmv_qpcr_input  = args[1]
  vedv_qpcr_input = args[2]
  lod_input       = args[3]
  output_dir      = "./"
} else {
  # if running via RStudio
  gmv_qpcr_input    = "../data/2026_10_25_GMV_followup_qPCR_data.xlsx" 
  vedv_qpcr_input   = "../data/2026_10_25_verdadero_virus_followup_qPCR_data.xlsx" 
  output_dir        = "../paper/"
  lod_input         = paste0(output_dir, "rds/max_cts_for_positive_call.RDS")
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

# read in assay limits of detection
assay_lod <- readRDS(lod_input)

# define min/max Cts to be plotted so plots consistent
min_ct_p <- 5
max_ct_p <- 40

# --------------------------------------------
# first, deal with GMV in parental populations
# --------------------------------------------

gmv_parent_cts_wide <- read_excel(gmv_qpcr_input, sheet="FUQ_3")

# parse mosquito ID into population / sex / number
mosquito_metadata <-  str_match(gmv_parent_cts_wide$Mosquito_ID, "^(.+) ([MF])(\\d++)$")

gmv_parent_cts_wide$population      = mosquito_metadata[,2]
gmv_parent_cts_wide$sex             = mosquito_metadata[,3]
gmv_parent_cts_wide$mosquito_number = mosquito_metadata[,4]

# convert ct values to numeric in case some values are "Undetermined", which will get turned to NA
gmv_parent_cts_wide$GMV_RNA1_1688_1689_ct <- as.numeric(gmv_parent_cts_wide$GMV_RNA1_1688_1689_ct)
gmv_parent_cts_wide$GMV_RNA2_2408_2409_ct <- as.numeric(gmv_parent_cts_wide$GMV_RNA2_2408_2409_ct)

gmv_parent_cts <- gmv_parent_cts_wide %>% 
  pivot_longer(
    cols = starts_with("GMV_"),
    names_to = c("target", ".value"),
    names_pattern = "^(GMV_RNA\\d+_\\d+_\\d+)_(ct|tm1|manual_pos_neg_call)$"
  )

gmv_parent_cts

# identify legitimate positive Tm1 values
# base this on row A, which are all legit positives 
legit_tms <- 
  gmv_parent_cts %>% 
  filter(str_detect(well, "^A")) %>%
  group_by(target) %>% 
  summarize(tm_target = mean(tm1))

# join in legit tms
gmv_parent_cts <- left_join(gmv_parent_cts, legit_tms)

# make legit TM calls based on cutoff
tm_tolerance <- 1
gmv_parent_cts <- 
  gmv_parent_cts %>% 
  mutate(delta_tm = tm1 - tm_target,
         tm_pos_neg = abs(delta_tm) < tm_tolerance)

# pivot_back to slightly wider
gmv_parent_cts_rewide <- 
  gmv_parent_cts %>%
  pivot_wider(
    names_from = target,
    values_from = c(ct, tm1, tm_pos_neg, tm_target, delta_tm, manual_pos_neg_call),
    names_glue = "{target}_{.value}",
    names_vary = "slowest"
  )

# deal with positive/negative calls from inspection of melt curves
gmv_parent_cts_rewide <- 
  gmv_parent_cts_rewide %>% mutate(
    pos_neg_tm1 = case_when(
      GMV_RNA1_1688_1689_tm_pos_neg  & GMV_RNA2_2408_2409_tm_pos_neg   ~ "Both positive",
      GMV_RNA1_1688_1689_tm_pos_neg  & !GMV_RNA2_2408_2409_tm_pos_neg  ~ "RNA 1 positive",
      !GMV_RNA1_1688_1689_tm_pos_neg & GMV_RNA2_2408_2409_tm_pos_neg   ~ "RNA 2 positive",
      !GMV_RNA1_1688_1689_tm_pos_neg & !GMV_RNA2_2408_2409_tm_pos_neg  ~ "Both negative",
      .default = NA),
    pos_neg = case_when(
      GMV_RNA1_1688_1689_manual_pos_neg_call == "Positive" & GMV_RNA2_2408_2409_manual_pos_neg_call == "Positive"  ~ "Both positive",
      GMV_RNA1_1688_1689_manual_pos_neg_call == "Positive" & GMV_RNA2_2408_2409_manual_pos_neg_call == "Negative"  ~ "RNA 1 positive",
      GMV_RNA1_1688_1689_manual_pos_neg_call == "Negative" & GMV_RNA2_2408_2409_manual_pos_neg_call == "Positive"  ~ "RNA 2 positive",
      GMV_RNA1_1688_1689_manual_pos_neg_call == "Negative" & GMV_RNA2_2408_2409_manual_pos_neg_call == "Negative"  ~ "Both negative",
      .default = NA)
    )

gmv_RNA1_lod = assay_lod %>% filter(target == "GMV_RNA_1") %>% pull(max_ct_for_pos_call)
gmv_RNA2_lod = assay_lod %>% filter(target == "GMV_RNA_2") %>% pull(max_ct_for_pos_call)

# color scale for pos/neg calls
# p_n_pal <- c("Both positive" = "#000000", "Both negative" = "#d95f02", "RNA 1 positive" = "#7570b3", "RNA 2 positive" = "#1b9e77")
p_n_pal <- setNames(palette.colors(n = 4, palette = "R4"),  c("Both positive", "Both negative", "RNA 1 positive", "RNA 2 positive"))

# plot Cts of RNA2 vs RNA1
# are both reliably detected?
gmv_parents_p <- 
  ggplot(gmv_parent_cts_rewide) +
  geom_point(aes(x=GMV_RNA1_1688_1689_ct, 
                 y=GMV_RNA2_2408_2409_ct, 
                 fill = pos_neg
                 # fill = GMV_1688_1689 < gmv_RNA1_lod
                 ),
             shape=21, size = 2, color = "black", stroke=0.5) +
  scale_fill_manual(values=p_n_pal, limits=names(p_n_pal)) + 
  theme_bw(base_size = 11) + 
  theme(panel.grid = element_blank(), 
        legend.position = "right"
        ) + 
  geom_hline(yintercept = gmv_RNA2_lod, color = "lightslateblue", linetype = 2, linewidth = 0.25) +
  geom_vline(xintercept = gmv_RNA1_lod, color = "lightslateblue", linetype = 2, linewidth = 0.25) +
  coord_equal() +
  stat_cor(data = filter(gmv_parent_cts_rewide, pos_neg == "Both positive"),
           aes(x=GMV_RNA1_1688_1689_ct, 
               y=GMV_RNA2_2408_2409_ct),
             method = "pearson", label.x = 7.5, label.y = 37.5, size = 3, digits =2, r.digits = 2, p.digits = 2) +
  xlim(c(min_ct_p, max_ct_p)) +
  ylim(c(min_ct_p, max_ct_p)) +
  facet_wrap(~fct_relevel(population, "Poza Rica")) +
  xlab("Ct, GMV RNA 1\nprimers: 1688/1689") +
  ylab("Ct, GMV RNA 2\nprimers: 2408/2409") +
  labs(fill = "Melt curve\npositive/negative calls")

gmv_parents_p 
  
# ggsave(paste0(plot_output_dir, "Supplemental_figure_GMV_RNA1_RNA2_qPCR_concordance_in_parents.pdf"),
       # units="in", width=7.5, height = 5)

# ----------------------------------
# second, deal with offspring data
# ----------------------------------

gmv_offspring_cts_wide <- read_excel(gmv_qpcr_input, sheet="FUQ_6")

# parse mosquito ID into population / sex / number
mosquito_metadata <-  str_match(gmv_offspring_cts_wide$Mosquito_ID, 
                                "^(.+)_([MF])(\\d++)$")
gmv_offspring_cts_wide$population      = mosquito_metadata[,2]
gmv_offspring_cts_wide$sex             = mosquito_metadata[,3]
gmv_offspring_cts_wide$mosquito_number = mosquito_metadata[,4]

# convert ct values to numeric in case some values are "Undetermined", which will get turned to NA
gmv_offspring_cts_wide$GMV_RNA1_1688_1689_ct <- as.numeric(gmv_offspring_cts_wide$GMV_RNA1_1688_1689_ct)
gmv_offspring_cts_wide$GMV_RNA2_2408_2409_ct <- as.numeric(gmv_offspring_cts_wide$GMV_RNA2_2408_2409_ct)

# pivot slightly longer
gmv_offspring_cts <- gmv_offspring_cts_wide %>% 
  pivot_longer(
    cols = starts_with("GMV_"),
    names_to = c("target", ".value"),
    names_pattern = "^(GMV_RNA\\d+_\\d+_\\d+)_(ct|tm1|manual_pos_neg_call)$"
  )

# identify legitimate positive Tm1 values
# base this on row A, which are all legit positives 
legit_tms <- 
  gmv_offspring_cts %>% 
  filter(str_detect(well, "^A")) %>%
  group_by(target) %>% 
  summarize(tm_target = mean(tm1))

# join in legit tms
gmv_offspring_cts <- left_join(gmv_offspring_cts, legit_tms)

# make legit TM calls based on cutoff
tm_tolerance <- 1
gmv_offspring_cts <- 
  gmv_offspring_cts %>% 
  mutate(delta_tm = tm1 - tm_target,
         tm_pos_neg = abs(delta_tm) < tm_tolerance)

# pivot_back to slightly wider
gmv_offspring_cts_rewide <- 
  gmv_offspring_cts %>%
  pivot_wider(
    names_from = target,
    values_from = c(ct, tm1, tm_pos_neg, tm_target, delta_tm, manual_pos_neg_call),
    names_glue = "{target}_{.value}",
    names_vary = "slowest"
  )

# deal with positive/negative calls from inspection of melt curves
gmv_offspring_cts_rewide <- 
  gmv_offspring_cts_rewide %>% mutate(
    pos_neg_tm1 = case_when(
      GMV_RNA1_1688_1689_tm_pos_neg  & GMV_RNA2_2408_2409_tm_pos_neg   ~ "Both positive",
      GMV_RNA1_1688_1689_tm_pos_neg  & !GMV_RNA2_2408_2409_tm_pos_neg  ~ "RNA 1 positive",
      !GMV_RNA1_1688_1689_tm_pos_neg & GMV_RNA2_2408_2409_tm_pos_neg   ~ "RNA 2 positive",
      !GMV_RNA1_1688_1689_tm_pos_neg & !GMV_RNA2_2408_2409_tm_pos_neg  ~ "Both negative",
      .default = NA),
    pos_neg = case_when(
      GMV_RNA1_1688_1689_manual_pos_neg_call == "Positive" & GMV_RNA2_2408_2409_manual_pos_neg_call == "Positive"  ~ "Both positive",
      GMV_RNA1_1688_1689_manual_pos_neg_call == "Positive" & GMV_RNA2_2408_2409_manual_pos_neg_call == "Negative"  ~ "RNA 1 positive",
      GMV_RNA1_1688_1689_manual_pos_neg_call == "Negative" & GMV_RNA2_2408_2409_manual_pos_neg_call == "Positive"  ~ "RNA 2 positive",
      GMV_RNA1_1688_1689_manual_pos_neg_call == "Negative" & GMV_RNA2_2408_2409_manual_pos_neg_call == "Negative"  ~ "Both negative",
      .default = NA)
    )

# plot Cts of RNA2 vs RNA1
# are both reliably detected?
gmv_offspring_p <- 
  ggplot(filter(gmv_offspring_cts_rewide, !is.na(population))) +
  geom_point(aes(x=GMV_RNA1_1688_1689_ct, 
                 y=GMV_RNA2_2408_2409_ct, 
                 fill = pos_neg
                 # fill = GMV_1688_1689 < gmv_RNA1_lod
                 ),
             shape=21, size = 2, color = "black", stroke=0.5) +
  scale_fill_manual(values=p_n_pal, limits = names(p_n_pal)) + 
  theme_bw(base_size = 11) + 
  theme(panel.grid = element_blank(), 
        legend.position = "none"
        ) +
  geom_hline(yintercept = gmv_RNA2_lod, color = "lightslateblue", linetype = 2, linewidth = 0.25) +
  geom_vline(xintercept = gmv_RNA1_lod, color = "lightslateblue", linetype = 2, linewidth = 0.25) +
  coord_equal() +
  stat_cor(data = filter(gmv_offspring_cts_rewide, pos_neg == "Both positive"),
           aes(x=GMV_RNA1_1688_1689_ct, 
               y=GMV_RNA2_2408_2409_ct),
             method = "pearson", label.x = 7.5, label.y = 37.5, size = 3) +
  xlim(c(min_ct_p, max_ct_p)) +
  ylim(c(min_ct_p, max_ct_p)) +
  facet_wrap(~population) +
  xlab("Ct, GMV RNA 1\nprimers: 1688/1689") +
  ylab("Ct, GMV RNA 2\nprimers: 2408/2409") +
  labs(fill = "Melt curve\npositive/negative calls")

gmv_offspring_p 

# ggsave(paste0(plot_output_dir, "Supplemental_figure_GMV_RNA1_RNA2_qPCR_concordance_in_offspring.pdf"),
       # units="in", width=7.5, height = 5)


# ----------------------------------------
# Now deal with verdadero virus data
# ----------------------------------------

verdadero_cts <- read_excel(vedv_qpcr_input)

# parse mosquito ID into population / sex / number
mosquito_metadata <-  str_match(verdadero_cts$Mosquito_ID, 
                                "^(.+)_([MF])(\\d++)$")
verdadero_cts$population      = mosquito_metadata[,2]
verdadero_cts$sex             = mosquito_metadata[,3]
verdadero_cts$mosquito_number = mosquito_metadata[,4]

# convert character (including "Undetermined) to numeric
# "Undetermined" will convert to NA
verdadero_cts$Verdadero_virus_RNA1_1662_1663_ct <- as.numeric(verdadero_cts$Verdadero_virus_RNA1_1662_1663_ct)
verdadero_cts$Verdadero_virus_RNA2_2350_2351_ct <- as.numeric(verdadero_cts$Verdadero_virus_RNA2_2350_2351_ct)
verdadero_cts$Chaq_like_virus_1662_1663_ct      <- as.numeric(verdadero_cts$Chaq_like_virus_1662_1663_ct)

# pivot slightly longer
verdadero_cts_longer <- verdadero_cts %>% 
  pivot_longer(
    cols = starts_with(c("Verdadero","Chaq")),
    names_to = c("target", ".value"),
    names_pattern = "^(\\S+_\\d+_\\d+)_(ct|tm1|manual_pos_neg_call)$"
  )

# identify legitimate positive Tm1 values
# base this on row C, which are all legit positives 
legit_tms <- 
  verdadero_cts_longer %>% 
  filter(str_detect(well, "^C")) %>%
  group_by(target) %>% 
  summarize(tm_target = mean(tm1))

# join in legit tms
verdadero_cts_longer <- left_join(verdadero_cts_longer, legit_tms)

# make legit TM calls based on cutoff
tm_tolerance <- 1
verdadero_cts_longer <- 
  verdadero_cts_longer %>% 
  mutate(delta_tm = tm1 - tm_target,
         tm_pos_neg = abs(delta_tm) < tm_tolerance)

# pivot_back to slightly wider
verdadero_cts_rewide <- 
  verdadero_cts_longer %>%
  pivot_wider(
    names_from = target,
    values_from = c(ct, tm1, tm_pos_neg, tm_target, delta_tm, manual_pos_neg_call),
    names_glue = "{target}_{.value}",
    names_vary = "slowest"
  )

# deal with positive/negative calls from inspection of melt curves
verdadero_cts <- 
  verdadero_cts_rewide %>% mutate(
    pos_neg_tm1 = case_when(
      Verdadero_virus_RNA1_1662_1663_tm_pos_neg  & Verdadero_virus_RNA2_2350_2351_tm_pos_neg  ~ "Both positive",
      Verdadero_virus_RNA1_1662_1663_tm_pos_neg  & !Verdadero_virus_RNA2_2350_2351_tm_pos_neg  ~ "RNA 1 positive",
      !Verdadero_virus_RNA1_1662_1663_tm_pos_neg & Verdadero_virus_RNA2_2350_2351_tm_pos_neg  ~ "RNA 2 positive",
      !Verdadero_virus_RNA1_1662_1663_tm_pos_neg & !Verdadero_virus_RNA2_2350_2351_tm_pos_neg  ~ "Both negative",
      .default = NA),
    pos_neg = case_when(
      Verdadero_virus_RNA1_1662_1663_manual_pos_neg_call == "Positive" & Verdadero_virus_RNA2_2350_2351_manual_pos_neg_call == "Positive" ~ "Both positive",
      Verdadero_virus_RNA1_1662_1663_manual_pos_neg_call == "Positive" & Verdadero_virus_RNA2_2350_2351_manual_pos_neg_call == "Negative" ~ "RNA 1 positive",
      Verdadero_virus_RNA1_1662_1663_manual_pos_neg_call == "Negative" & Verdadero_virus_RNA2_2350_2351_manual_pos_neg_call == "Positive" ~ "RNA 2 positive",
      Verdadero_virus_RNA1_1662_1663_manual_pos_neg_call == "Negative" & Verdadero_virus_RNA2_2350_2351_manual_pos_neg_call == "Negative" ~ "Both negative",
      .default = NA)
    
    )

verdadero_RNA1_lod = assay_lod %>% filter(target == "verdadero_virus_RNA_1") %>% pull(max_ct_for_pos_call)
verdadero_RNA2_lod = assay_lod %>% filter(target == "verdadero_virus_RNA_2") %>% pull(max_ct_for_pos_call)

# plot Cts of RNA2 vs RNA1
# are both reliably detected?
verdadero_p <- 
  ggplot(verdadero_cts) +
  geom_point(aes(x=Verdadero_virus_RNA1_1662_1663_ct, 
                 y=Verdadero_virus_RNA2_2350_2351_ct,
                 fill = pos_neg),
             shape=21, size = 2, color="black", stroke = 0.5) +
  geom_hline(yintercept = verdadero_RNA2_lod, color = "lightslateblue", linetype = 2, linewidth = 0.25) +
  geom_vline(xintercept = verdadero_RNA1_lod, color = "lightslateblue", linetype = 2, linewidth = 0.25) +
  scale_fill_manual(values=p_n_pal, limits = names(p_n_pal)) + 
  theme_bw() + 
  theme(panel.grid = element_blank(), 
        legend.position = "none"
        ) + 
  coord_equal() +
  stat_cor(data = filter(verdadero_cts, pos_neg == "Both positive"),
           aes(x=Verdadero_virus_RNA1_1662_1663_ct, 
               y=Verdadero_virus_RNA2_2350_2351_ct),
             method = "pearson", label.x = 7.5, label.y = 37.5, size = 3) +
  xlim(c(min_ct_p, max_ct_p)) +
  ylim(c(min_ct_p, max_ct_p)) +
  facet_wrap(~population) +
  xlab("Ct, Verdadero virus RNA 1\nprimers: 1662/1663") +
  ylab("Ct, Verdadero virus RNA 2\nprimers: 2350/2351") +
  labs(fill = "Melt curve\npositive/negative calls")

verdadero_p

# verdadero virus correlation

# ggsave(paste0(plot_output_dir, "Supplemental_figure_Verdadero_virus_RNA1_RNA2_qPCR_concordance.pdf"),
       # units="in", width=7.5, height = 5)

# make a combined plot
# gmv_parents_p + gmv_offspring_p + verdadero_p + 
verdadero_p + gmv_offspring_p + gmv_parents_p +
  plot_layout(ncol = 1) + 
  plot_annotation(tag_levels = "A")

ggsave(paste0(plot_output_dir, "Supplemental_figure_RNA1_RNA2_qPCR_concordance.pdf"),
       units="in", width=7.5, height = 10)
ggsave(paste0(plot_output_dir, "Supplemental_figure_RNA1_RNA2_qPCR_concordance.png"),
       units="in", width=7.5, height = 10, device=grDevices::png)
