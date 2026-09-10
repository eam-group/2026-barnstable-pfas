# ---- header ----
#
# author: Hannah Ferriby & Sheila Saia
# date created: 2026-08-27
# email:  hannah.ferriby@tetratech.com; sheila.saia@tetratech.com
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
library(NADA) # look into NADA2?
library(ggcorrplot)
library(factoextra)
library(sf)
library(tmap)


# set color palette
color_pal <- c("#0B1D51", "#725CAD", "#8CCDEB", "#FFE3A9", "#f5f1e9")


#---- load data ----
# lab data
data <- read_csv(here::here("data", "Lab Data for GIS.csv")) 

# metadata
meta <- read_xlsx(here::here("data", "Barnstable Water Quality notes.xlsx")) %>%
  #total coliform is making things difficult and it doesn't seem like Matt wanted to include it anyway
  filter(`Suggested Abbrev` != "Total Coliform") %>%
  select(-`...6`)

#--- reformat data ----
#pivot from wide data to long data - did not remove
data_long <- data %>%
  mutate(across(any_of(meta$`Name in .csv`), as.character),
         sample_id = str_pad(as.character(seq(1, dim(data)[1], 1)),
                             width = 4,
                             side = "left",
                             pad = "0")) %>%
  select(`Client ID`, `Sample Location Name`, sample_id, Town, State, Resample, `Sample Date`,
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
         Result = as.numeric(Result),
         Town = case_when(sample_id == "0325" & is.na(Town) ~ "Mashpee", # fill in sample with missing town
                          .default = Town)) %>%
  rename(client_ID = `Client ID`,
         sample_loc = `Sample Location Name`,
         date = `Sample Date`,
         time = `Sample Time`,
         param_abbrev = `Suggested Abbrev`,
         mdl = `Reporting Limit/MDL`,
         fed_threshold = `Federal threshold`,
         ma_threshold = `MA state threshold`)

# check
length(unique(data_long$sample_id))
# 343 unique values, was originally 359
# sample_id = 0002 was dropped b/c no all values were na
length(unique(data$Town)) # 16 unique towns but this includes na value
length(unique(data_long$Town)) # 15 unique towns b/c na value was fixed


#---- stats table----
stats_by_family <- data_long %>%
  group_by(Family, param_abbrev) %>%
  summarize(n_samples = n(),
            n_nds = sum(Flag == "ND", na.rm = T),
            perc_nds = round(n_nds/n_samples * 100, 1),
            min = min(Result),
            quant_25 = quantile(Result, 0.25),
            median = median(Result),
            mean = mean(Result),
            quant_75 = quantile(Result, 0.75),
            max = max(Result),
            .groups = "drop")

write_csv(stats_by_family, "output/stats_by_family.csv")

stats_by_town <- data_long %>%
  group_by(Town, Family, param_abbrev) %>%
  summarize(n_samples = n(),
            n_nds = sum(Flag == "ND", na.rm = T),
            perc_nds = round(n_nds/n_samples * 100, 1),
            min = min(Result),
            quant_25 = quantile(Result, 0.25),
            median = median(Result),
            mean = mean(Result),
            quant_75 = quantile(Result, 0.75),
            max = max(Result),
            .groups = "drop")

write_csv(stats_by_town, "output/stats_by_town.csv")


#---- boxplots ----
#PFAS
ggplot() + 
  geom_boxplot(data = subset(data_long, Family == "PFAS" & is.na(Flag)),
               aes(x = Town, y = Result),
               outliers = F) + 
  geom_hline(data = subset(data_long, Family == "PFAS" & is.na(Flag)),
             aes(yintercept = fed_threshold, color = "Federal"),
             linewidth = 1.2) +
  geom_hline(data = subset(data_long, Family == "PFAS" & is.na(Flag)),
             aes(yintercept = ma_threshold, color = "MA"),
             linewidth = 1.2) +
  theme_bw() + 
  facet_wrap(~param_abbrev, scales = "free_y", nrow = 4) + 
  scale_color_manual(name = "Threshold",
                     values = c("Federal" = color_pal[1],
                                "MA" = color_pal[2])) + 
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        strip.background = element_rect(fill = color_pal[5]),
        legend.position = "top")

ggsave("output/boxplot_pfas.jpg", width = 10, height = 8, dpi = 200)

#VOC
ggplot() + 
  geom_boxplot(data = subset(data_long, Family == "VOC" & is.na(Flag)),
               aes(x = Town, y = Result),
               outliers = F) + 
  theme_bw() + 
  facet_wrap(~param_abbrev, scales = "free_y") + 
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        strip.background = element_rect(fill = color_pal[5]))

ggsave("output/boxplot_voc.jpg", width = 8, height = 7, dpi = 200)


#Well
ggplot() + 
  geom_boxplot(data = subset(data_long, Family == "Routine Well Test" & is.na(Flag)),
               aes(x = Town, y = Result),
               outliers = F) + 
  theme_bw() + 
  facet_wrap(~param_abbrev, scales = "free_y") + 
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        strip.background = element_rect(fill = color_pal[5]))

ggsave("output/boxplot_well.jpg", width = 8, height = 7, dpi = 200)


#----pfo_ vs conductance----
data_4_wide_figs <- data_long %>% 
  filter(param_abbrev %in% c("PFOS", "PFOA", "Conductance")) %>%
  filter(!is.na(Result)) %>%
  filter(is.na(Flag)) %>%
  group_by(param_abbrev, date, time, Town, sample_loc) %>%
  summarize(Result = mean(Result),
            .groups = "drop") %>% 
  pivot_wider(id_cols = c("Town", "date", "time", "sample_loc"),
              names_from = "param_abbrev",
              values_from = "Result") %>%
  filter(!is.na(Conductance))

ggplot() +
  geom_point(data = data_4_wide_figs, aes(x = Conductance, y = PFOA, fill = Town),
             shape = 21, size = 2) + 
  theme_bw() +
  scale_y_log10() + 
  scale_x_log10() +
  viridis::scale_fill_viridis(discrete = T)


ggplot() +
  geom_point(data = data_4_wide_figs, aes(x = Conductance, y = PFOS, fill = Town),
             shape = 21, size = 2) + 
  theme_bw() +
  scale_y_log10() + 
  scale_x_log10() +
  viridis::scale_fill_viridis(discrete = T)

# ---- pca analysis ----
# keep variables majority of obs
keep_list <- stats_by_family |>
  select(param_abbrev, perc_nds) |>
  filter(perc_nds < 95) |>
  select(param_abbrev)

# data for pca
# leave out nc values for now
data_long_pca <- data_long |>
  filter(param_abbrev %in% keep_list$param_abbrev) |>
  filter(is.na(Flag)) |>
  select(sample_id, Town, Result, param_abbrev) |>
  mutate(Result_log10 = log10(Result))

# check original result distributions
ggplot() +
  geom_density(data = data_long_pca,
           mapping = aes(x = Result)) +
  facet_wrap(~param_abbrev,
             scale = "free")
# without log10 transform many are skewed to the left

# check log10(result) distribution
ggplot() +
  geom_density(data = data_long_pca,
               mapping = aes(x = Result_log10)) +
  facet_wrap(~param_abbrev,
             scale = "free")
# skew is still slightly there but much more normal

# make data wide for pca
data_wide_pca <- data_long_pca |>
  select(sample_id, param_abbrev, Result_log10) |>
  pivot_wider(id_cols = sample_id,
              names_from = param_abbrev,
              values_from = Result_log10)

# check for complete rows
sum(complete.cases(data_wide_pca)) # 0 complete rows...
nrow(data_wide_pca) # 325
mean(complete.cases(data_wide_pca)) # 0
# this won't work because we don't have any complete rows

# need to narrow down parameters more so we have complete rows
# make a second to keep list
keep_list_v2 <- c("Conductance", "Nitrate", "pH", "PFOS", "PFOA")
# picking these based on a quick look at which parameters look most complete
# could dig into this more and/or try different combinations

# make data wide again
data_wide_pca_v2 <- data_long_pca |>
  select(sample_id, Town, param_abbrev, Result_log10) |>
  filter(param_abbrev %in% keep_list_v2) |>
  pivot_wider(id_cols = sample_id:Town,
              names_from = param_abbrev,
              values_from = Result_log10)

# check for complete rows
sum(complete.cases(data_wide_pca_v2)) # 86 complete rows...
nrow(data_wide_pca_v2) # 319 (original was 325)
mean(complete.cases(data_wide_pca_v2)) # 0.2695925

# explore data first
test = data_wide_pca_v2 |> na.omit() |> select(-sample_id, -Town)
data_corr_matrix <- cor(scale(test))
ggcorrplot(data_corr_matrix,
           hc.order = TRUE,
           type = "lower",
           lab = TRUE)

ggsave("output/pca_corr_plot.jpg")
# pfos and pfoa look most correlated with conductance

# final data tidying
data_wide_pca_fin <- data_wide_pca_v2 |>
  na.omit()

# check
unique(data_wide_pca_fin$Town)

# pca analysis
barnstable_pca_fit <- prcomp(x = data_wide_pca_fin |> select(-sample_id, -Town),
                             center = TRUE,
                             scale. = TRUE)
# center = TRUE subtracts the mean
# scale. = TRUE divides by the standard deviation
# this will make all chem data have same scale

# pca fit summary
summary(barnstable_pca_fit)
# first and second components combined explain 55% of total variance
(barnstable_pca_fit$sdev^2) / sum(barnstable_pca_fit$sdev^2) * 100
# incremental (non-cumulative) variance explained for each component

# pca plot
# plot(barnstable_pca_fit)
biplot(barnstable_pca_fit)
# similar to cor plot - pfos and pfoa are correlated b/c in same direction
# conductance is in a similar direction to pfos and pfoa so correlated with those
# since conductance is closer to the origin it is not represented by components
# as arrows that are longer in the plot (e.g., pfoa)
# arrows at 90deg from each other have little or no correlation (e.g., ph and nitrate)

# prettier pca plot
fviz_pca_var(barnstable_pca_fit,
             col.var = "black",
             repel = TRUE,
             title = "")

ggsave("output/pca_plot.jpg")
# fviz_cos2(barnstable_pca_fit,
#           choice = "var",
#           axes = 1:2)

# 
fviz_pca_var(barnstable_pca_fit,
             col.var = "cos2",
             gradient.cols = rev(c(color_pal[1], color_pal[3], color_pal[5])),
             repel = TRUE,
             title = "")

ggsave("output/pca_plot_cos2.jpg")

# higher the cos2 value, the better the parameter is represented in the components
# pfoa and pfos are better respresented compared to ph
# i'm not sure why conductance is getting dropped in this plot

# pca plot by town
# fviz_pca_ind(barnstable_pca_fit,
#              geom.ind = "point", # points only, no labels
#              col.ind = data_wide_pca_fin$Town, # color by town
#              palette = "jco", # colourblind-safe journal palette
#              addEllipses = TRUE, # concentration ellipses
#              legend.title = "")
# this plot isn't all that helpful b/c there are 15 towns...


# can do more digging if matt wants to go in this direction more


# ---- plot pfoa and pfos vs conductance? ----




# ---- ros analysis ----
# ros stands for regression on ordered statistics
# use this when there are lots of non-detects
# rather than using a hard mdl/2 it will use the observed distribution to infer
# where each non-detect observation probably belongs

# data for ros
data_long_ros <- data_long |>
  select(sample_id, Town, Result:Flag) |>
  mutate(censored = case_when(Flag == "ND" ~ TRUE,
                              .default = FALSE))

# ros analysis
barnstable_ros <- NADA::ros(obs = data_long_ros$Result,
                            censored = data_long_ros$censored)
# noting "80% censored -- Results are tenuous"

# add estimate in
data_long_ros$estimated <- barnstable_ros$modeled

# compare updated samples only
data_long_ros_nds_updated <- data_long_ros |>
  mutate(Result_updated = case_when(Flag == "ND" ~ estimated,
                                    .default = Result)) |>
  filter(censored == "TRUE") |>
  select(sample_id, param_abbrev, Result, Result_updated) |>
  pivot_longer(cols = c(Result, Result_updated),
               names_to = "result_type",
               values_to = "result")

# density plot
# ggplot(data_long_ros_nds_updated,
#        mapping = aes(x = result, color = result_type)) +
#   geom_density(na.rm = TRUE) +
#   facet_wrap(~ param_abbrev, scales = "free") +
#   theme_classic() +
#   labs(x = "Result",
#        y = "Density",
#        color = "Result")

# boxplot
# ggplot(data_long_ros_nds_updated,
#        mapping = aes(x = param_abbrev, y = result, color = result_type)) +
#   geom_boxplot(na.rm = TRUE) +
#   theme_classic() +
#   labs(x = "Result",
#        y = "Parameter",
#        color = "Result")

# plots are hard to really see but updated results look much larger than mdl/2
# not really sure if this is what matt was wanting here so going to stop for now


# ---- mapping ----
# matt said not to focus on this but did a little exploration
# load in town boundary data
town_bounds_sf <- sf::st_read(dsn = here::here("data", "spatial_data", "TOWNSSURVEY_POLYM.shp"))

# barnstable co bounds
bs_co_bounds_sf <- town_bounds_sf |>
  filter(COUNTY == "BARNSTABLE")

# check
sf::st_crs(town_bounds_sf) # epsg = 26986 nad83 ma mainland

# plot barnstable co bounds to check
tm_shape(bs_co_bounds_sf) +
  tm_polygons(fill = "white") +
  tm_compass(position = c("top", "left")) +
  tm_scalebar(position = c("bottom", "center"))

# make a second to keep list
keep_list_v3 <- c("Conductance", "Nitrate", "pH", "PFOS", "PFOA")

# join spatial data
data_sf <- data_long |>
  filter(is.na(Flag)) |>
  select(sample_id, Town, param_abbrev, Result) |>
  filter(param_abbrev %in% keep_list_v3) |>
  pivot_wider(id_cols = sample_id:Town,
              names_from = param_abbrev,
              values_from = Result) |>
  na.omit() |>
  mutate(TOWN = str_to_upper(Town)) |>
  group_by(TOWN) |>
  summarize(mean_Conductance = mean(Conductance),
            mean_Nitrate = mean(Nitrate),
            mean_pH = mean(pH),
            mean_PFOS = mean(PFOS),
            mean_PFOA = mean(PFOA)) |>
  right_join(bs_co_bounds_sf, by = "TOWN") |>
  st_as_sf(sf_column_name = "geometry")

# plot mean pfos
tm_shape(data_sf) +
  tm_polygons(fill = "mean_PFOS") +
  tm_compass() +
  tm_scalebar()

# plot mean conductance
tm_shape(data_sf) +
  tm_polygons(fill = "mean_Conductance") +
  tm_compass() +
  tm_scalebar()

# can do more digging if matt wants to go in this direction more

# matt requested map of pfas6
pfas6_data_sf <- data_long |>
  filter(is.na(Flag)) |>
  select(sample_id, Town, param_abbrev, Result) |>
  filter(param_abbrev %in% "PFAS6 (Sum)") |>
  pivot_wider(id_cols = sample_id:Town,
              names_from = param_abbrev,
              values_from = Result) |>
  # na.omit() |>
  mutate(TOWN = str_to_upper(Town)) |>
  group_by(TOWN) |>
  summarize(mean_PFAS6 = mean(`PFAS6 (Sum)`, na.rm = TRUE)) |>
  right_join(bs_co_bounds_sf, by = "TOWN") |>
  st_as_sf(sf_column_name = "geometry")

# plot mean pfas6
tm_shape(pfas6_data_sf) +
  tm_polygons(fill = "mean_PFAS6") +
  tm_options(label.na = "ND") +
  tm_compass() +
  tm_scalebar()


# ---- adding in pfas6 and sodium ----
# need to narrow down parameters more so we have complete rows
keep_list_v4 <- c("Conductance", "Nitrate", "pH", "PFOS", "PFOA", "PFAS6 (Sum)", "Sodium")
# matt asked to add in pfas6 and sodium)

# make data wide again
data_wide_pca_v3 <- data_long_pca |>
  select(sample_id, Town, param_abbrev, Result_log10) |>
  filter(param_abbrev %in% keep_list_v4) |>
  pivot_wider(id_cols = sample_id:Town,
              names_from = param_abbrev,
              values_from = Result_log10)

# check for complete rows
sum(complete.cases(data_wide_pca_v3)) # 50 complete rows...
nrow(data_wide_pca_v3) # 319 (was 325 originally)
mean(complete.cases(data_wide_pca_v3)) # 0.1567398

# explore data first
test = data_wide_pca_v3 |> na.omit() |> select(-sample_id, -Town)
data_corr_matrix <- cor(scale(test))
ggcorrplot(data_corr_matrix,
           hc.order = TRUE,
           type = "lower",
           lab = TRUE)

ggsave("output/pca_corr_plot_v2.jpg")
# pfos and pfoa look most correlated with conductance

# final data tidying
data_wide_pca_redo <- data_wide_pca_v3 |>
  na.omit()

# check
unique(data_wide_pca_redo$Town)

# pca analysis
barnstable_pca_fit_redo <- prcomp(x = data_wide_pca_redo |> select(-sample_id, -Town),
                             center = TRUE,
                             scale. = TRUE)
# center = TRUE subtracts the mean
# scale. = TRUE divides by the standard deviation
# this will make all chem data have same scale

# pca fit summary
summary(barnstable_pca_fit_redo)
# first and second components combined explain 59% of total variance
(barnstable_pca_fit_redo$sdev^2) / sum(barnstable_pca_fit_redo$sdev^2) * 100
# incremental (non-cumulative) variance explained for each component

# pca plot
# plot(barnstable_pca_fit_redo)
biplot(barnstable_pca_fit_redo)
# similar to cor plot - pfos, pfoa, pfas6 are correlated b/c in same direction
# since pH is closer to the origin it is not as well represented by components
# as arrows that are longer in the plot (e.g., pfoa and pfas6)
# arrows at 90deg from each other have little or no correlation (e.g., ph, sodium, conductance)

# prettier pca plot
fviz_pca_var(barnstable_pca_fit_redo,
             col.var = "black",
             repel = TRUE,
             title = "")

ggsave("output/pca_plot_v2.jpg")
# fviz_cos2(barnstable_pca_fit_redo,
#           choice = "var",
#           axes = 1:2)

# 
fviz_pca_var(barnstable_pca_fit_redo,
             col.var = "cos2",
             gradient.cols = rev(c(color_pal[1], color_pal[3], color_pal[5])),
             repel = TRUE,
             title = "")

ggsave("output/pca_plot_cos2_v2.jpg")

# higher the cos2 value, the better the parameter is represented in the components
# pfoa and pfos are better represented compared to ph


# ---- adding in pfas6 and sodium and taking out conductance ----
# need to narrow down parameters more so we have complete rows
keep_list_v5 <- c("Nitrate", "pH", "PFOS", "PFOA", "PFAS6 (Sum)", "Sodium")
# matt asked to add in pfas6 and sodium)

# make data wide again
data_wide_pca_v4 <- data_long_pca |>
  select(sample_id, Town, param_abbrev, Result_log10) |>
  filter(param_abbrev %in% keep_list_v5) |>
  pivot_wider(id_cols = sample_id:Town,
              names_from = param_abbrev,
              values_from = Result_log10)

# check for complete rows
sum(complete.cases(data_wide_pca_v4)) # 50 complete rows...
nrow(data_wide_pca_v4) # 319 (was 325 originally)
mean(complete.cases(data_wide_pca_v4)) # 0.1567398

# explore data first
test = data_wide_pca_v4 |> na.omit() |> select(-sample_id, -Town)
data_corr_matrix <- cor(scale(test))
ggcorrplot(data_corr_matrix,
           hc.order = TRUE,
           type = "lower",
           lab = TRUE)

ggsave("output/pca_corr_plot_v3.jpg")
# pfos and pfoa look most correlated with conductance

# final data tidying
data_wide_pca_redo <- data_wide_pca_v4 |>
  na.omit()

# check
unique(data_wide_pca_redo$Town)

# pca analysis
barnstable_pca_fit_redo <- prcomp(x = data_wide_pca_redo |> select(-sample_id, -Town),
                                  center = TRUE,
                                  scale. = TRUE)
# center = TRUE subtracts the mean
# scale. = TRUE divides by the standard deviation
# this will make all chem data have same scale

# pca fit summary
summary(barnstable_pca_fit_redo)
# first and second components combined explain 57% of total variance
# including both conductance and sodium together explains more (59%) of the total
# variance than either alone, alone for conductance (55%) and alone for sodium ins (57%, just above)
(barnstable_pca_fit_redo$sdev^2) / sum(barnstable_pca_fit_redo$sdev^2) * 100
# incremental (non-cumulative) variance explained for each component

# pca plot
# plot(barnstable_pca_fit_redo)
biplot(barnstable_pca_fit_redo)
# similar to cor plot - pfos, pfoa, pfas6 are correlated b/c in same direction
# since pH is closer to the origin it is not as well represented by components
# as arrows that are longer in the plot (e.g., pfoa and pfas6)
# arrows at 90deg from each other have little or no correlation (e.g., ph, sodium, nitrate)

# prettier pca plot
fviz_pca_var(barnstable_pca_fit_redo,
             col.var = "black",
             repel = TRUE,
             title = "")

ggsave("output/pca_plot_v3.jpg")
# fviz_cos2(barnstable_pca_fit_redo,
#           choice = "var",
#           axes = 1:2)

# 
fviz_pca_var(barnstable_pca_fit_redo,
             col.var = "cos2",
             gradient.cols = rev(c(color_pal[1], color_pal[3], color_pal[5])),
             repel = TRUE,
             title = "")

ggsave("output/pca_plot_cos2_v3.jpg")

# higher the cos2 value, the better the parameter is represented in the components
# pfoa and pfos are better represented compared to ph
