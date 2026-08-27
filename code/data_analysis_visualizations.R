# ---- header ----
#
# author: Hannah Ferriby
# date created: 2026-08-27
# email:  hannah.ferriby@tetratech.com
# 
# script name: data_analysis_visualizations.R
# 
#
# script description:
# 
#
# ---- load libraries ----
library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(here)
library(readxl)
library(ggplot2)

color_pal <- c("#0B1D51", "#725CAD", "#8CCDEB", "#FFE3A9", "#f5f1e9")

#---- load data ----

data <- read_csv(here::here("data/Lab Data for GIS.csv")) 

meta <- read_xlsx(here::here("data/Barnstable Water Quality notes.xlsx")) %>%
  #total coliform is making things difficult and it doesn't seem like Matt wanted to include it anyway
  filter(`Suggested Abbrev` != "Total Coliform")

#--- reformat data ----
#pivot from wide data to long data - did not remove
data_long <- data %>%
  mutate(across(any_of(meta$`Name in .csv`), as.character)) %>%
  select(`Client ID`, `Sample Location Name`, Town, State, Resample, `Sample Date`,
         `Sample Time`, any_of(meta$`Name in .csv`)) %>%
  pivot_longer(cols = any_of(meta$`Name in .csv`),
               names_to = "Parameter_full",
               values_to = "Result") %>%
  filter(!is.na(Result),
         Result != "",
         Parameter_full != "ROUTINE WELL TEST - Total Coliform") %>%
  #join with Matt's info
  left_join(meta, by = c("Parameter_full" = "Name in .csv")) %>%
  #set ND as 1/2 DL
  mutate(Flag = ifelse(Result == "ND", "ND", NA),
         #warning is for pH which has an MDL of NA
         Result = ifelse(Result == "ND", as.character(0.5*as.numeric(`Reporting Limit/MDL`)), Result),
         Result = as.numeric(Result)) %>%
  rename(client_ID = `Client ID`,
         sample_loc = `Sample Location Name`,
         date = `Sample Date`,
         time = `Sample Time`,
         param_abbrev = `Suggested Abbrev`,
         mdl = `Reporting Limit/MDL`,
         fed_threshold = `Federal threshold`,
         ma_threshold = `MA state threshold`)


#---- stats table----
stats_by_family <- data_long %>%
  group_by(Family, param_abbrev) %>%
  summarize(n_samples = n(),
            n_nds = sum(Flag == "ND", na.rm = T),
            min = min(Result),
            quant_25 = quantile(Result, 0.25),
            median = median(Result),
            mean = mean(Result),
            quant_75 = quantile(Result, 0.75),
            max = max(Result),
            .groups = "drop")


stats_by_town <- data_long %>%
  group_by(Town, Family, param_abbrev) %>%
  summarize(n_samples = n(),
            n_nds = sum(Flag == "ND", na.rm = T),
            min = min(Result),
            quant_25 = quantile(Result, 0.25),
            median = median(Result),
            mean = mean(Result),
            quant_75 = quantile(Result, 0.75),
            max = max(Result),
            .groups = "drop")


#---- boxplots----
#PFAS
ggplot() + 
  geom_boxplot(data = subset(data_long, Family == "PFAS" & is.na(Flag)),
               aes(x = Town, y = Result),
               outliers = F) + 
  geom_hline(data = subset(data_long, Family == "PFAS" & is.na(Flag)),
             aes(yintercept = fed_threshold),
             color = color_pal[1],
             linewidth = 1.2) +
  geom_hline(data = subset(data_long, Family == "PFAS" & is.na(Flag)),
             aes(yintercept = ma_threshold),
             color = color_pal[2],
             linewidth = 1.2) +
  theme_bw() + 
  facet_wrap(~param_abbrev, scales = "free_y") + 
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        strip.background = element_rect(fill = color_pal[5]))

#VOC
ggplot() + 
  geom_boxplot(data = subset(data_long, Family == "VOC" & is.na(Flag)),
               aes(x = Town, y = Result),
               outliers = F) + 
  theme_bw() + 
  facet_wrap(~param_abbrev, scales = "free_y") + 
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))

#Well
ggplot() + 
  geom_boxplot(data = subset(data_long, Family == "Routine Well Test" & is.na(Flag)),
               aes(x = Town, y = Result),
               outliers = F) + 
  theme_bw() + 
  facet_wrap(~param_abbrev, scales = "free_y") + 
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))
