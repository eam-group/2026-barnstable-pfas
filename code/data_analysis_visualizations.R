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
library(forcats)
library(here)
library(readxl)
library(ggplot2)
library(NADA) # look into NADA2?
library(ggcorrplot)
library(factoextra)
library(sf)
library(tmap)
library(tidygeocoder)


# set color palette
color_pal <- c("#0B1D51", "#725CAD", "#8CCDEB", "#FFE3A9", "#f5f1e9")


#---- load data ----
# lab data
data <- read_csv(here::here("data", "Lab Data for GIS_updated20261016_v2.csv"))
# new version as of 2026-10-16 has 440 observations

# old lab data
data_old <- read_csv(here::here("data", "Lab Data for GIS.csv"))

# check
setdiff(names(data), names(data_old)) # isc notes, several nitrate columns
setdiff(names(data_old), names(data)) # town, state, resample
length(unique(data$`Sample#`)) # 440
length(unique(data_old$`Sample#`)) # 359
length(unique(data$`Sample#`)) - length(unique(data_old$`Sample#`)) # 81 new rows
# about some of these have duplicate samples (e.g., G26004975-001 and G26004975-002)

# metadata
meta <- read_xlsx(here::here("data", "Barnstable Water Quality notes.xlsx")) %>%
  #total coliform is making things difficult and it doesn't seem like Matt wanted to include it anyway
  filter(`Suggested Abbrev` != "Total Coliform") %>%
  select(-`...6`)

# survey data
survey <- read_xlsx(here::here("data", "Barnstable_PrivateWellSampling_Survey.xlsx"))


# ---- reformat data ----
# remove disqualified samples
data_sel <- data %>%
  filter(is.na(`ISC Notes`)) # removes samples that are disqualified (i.e., `ISC Notes` == "Disqualified (public water sample)")

# new data on 2026-10-16 does not have a "Town", "State", "Resample" column
# see if we can add that based on the old dataset
# make a lookup
data_old_lookup <- data_old %>%
  select(sample_num = `Sample#`,
         sample_loc_old = `Sample Location Name`,
         Town,
         State,
         Resample) %>%
  mutate(source = "original") %>%
  distinct()
  
#pivot from wide data to long data - did not remove
data_long <- data_sel %>%
  mutate(across(any_of(meta$`Name in .csv`), as.character)) %>%
  select(`Client ID`, `Sample Location Name`, `Sample Date`, `Sample#`,
         `Sample Time`, any_of(meta$`Name in .csv`)) %>%
  pivot_longer(cols = any_of(meta$`Name in .csv`),
               names_to = "Parameter_full",
               values_to = "Result") %>%
  # qa break
  filter(!is.na(Result),
         Result != "", # i think there are zero entries here - remove? (sheila)
         Parameter_full != "ROUTINE WELL TEST - Total Coliform") %>% # i think there are zero entries here - remove? (sheila)
  #join with Matt's info
  left_join(meta, by = c("Parameter_full" = "Name in .csv")) %>%
  #set ND as 1/2 DL
  mutate(Flag = ifelse(Result == "ND", "ND", NA),
         #warning is for pH which has an MDL of NA
         Result = ifelse(Result == "ND", as.character(0.5*as.numeric(`Reporting Limit/MDL`)), Result),
         Result = as.numeric(Result)) %>%
  rename(client_ID = `Client ID`,
         sample_num = `Sample#`,
         sample_loc = `Sample Location Name`,
         date = `Sample Date`,
         time = `Sample Time`,
         param_abbrev = `Suggested Abbrev`,
         mdl = `Reporting Limit/MDL`,
         fed_threshold = `Federal threshold`,
         ma_threshold = `MA state threshold`) %>%
  left_join(data_old_lookup, by = c("sample_num")) %>%
  mutate(loc_flag = if_else(!is.na(sample_loc) & sample_loc == sample_loc_old, TRUE, FALSE))
# warning is ok here some "Reporting Limit/MDL" column values are "NA"
# so as.numeric("NA") will give coersion warning


# ---- quality assurance checks ----
# check unique sample numbers
length(unique(data_long$sample_num)) # 417
# raw data had 440 unique sample numbers
# three samples removed because they were disqualified
# why were rest of samples removed? (b/c na?)

# check why samples were removed
pre_wrangle_test <- data_sel |> select(sample_num = `Sample#`) |> distinct()
post_wrangle_test <- data_long |> select(sample_num) |> distinct()
diff_list <- setdiff(pre_wrangle_test$sample_num, post_wrangle_test$sample_num)
removed_test <- data_sel |> filter(`Sample#` %in% diff_list)
# looks like all of removed_test (except one row) are na values
# 440 rows minus 3 disqualified rows minus 20 na rows = 417 rows, check!

# run up to line with "qa break" comment above and check these
# sum(is.na(data_long$Result)) # 6272
# sum(data_long$Result == "", na.rm = TRUE) # 0
# sum(data_long$Result == "ND", na.rm = TRUE) # 26789
# sum(data_long$Parameter_full == "ROUTINE WELL TEST - Total Coliform", na.rm = TRUE) # 0

# some sites have missing towns - need to ask matt and ian for these
missing_towns_check <- data_long %>%
  select(sample_num, sample_loc, Town, State, Resample, source) %>%
  filter(is.na(State)) %>%
  mutate(sample_num_short = str_split(sample_num, "-", simplify = TRUE)[, 1]) %>%
  distinct() %>%
  # distinct(sample_num_short, sample_loc, .keep_all = TRUE) %>%
  arrange(sample_num)

# check
length(unique(missing_towns_check$sample_num)) # 77
length(unique(missing_towns_check$sample_num_short)) # 67
# there are about 10 sample_num values that have 001 and 002 (resamples)
# G25005897-001 and G26001865-002 have no sample_loc value
missing_test <- data_old |> filter(`Sample#` %in% missing_towns_check$sample_num) # 0


# ---- exploration into missing town data ----
# load in town boundary data
town_bounds_sf <- sf::st_read(dsn = here::here("data", "spatial_data", "TOWNSSURVEY_POLYM.shp"))

# barnstable co bounds
bs_towns_sf <- town_bounds_sf |>
  filter(COUNTY == "BARNSTABLE") |>
  mutate(Town = str_to_title(TOWN)) |>
  select(Town)

# check
sf::st_crs(bs_towns_sf) # epsg = 26986 nad83 ma mainland

# geocode addresses
missing_towns_geocode <- missing_towns_check %>%
  mutate(State = "Massachusetts",
         sample_loc_fix = str_replace_all(string = sample_loc,
                                          pattern = " - Influent|- Effluent|, East Sandwich|,", "")) %>%
  geocode(street = sample_loc_fix, state = State)
# this will take ~1 min
  
# finalize spatial data
missing_towns_sf <- missing_towns_geocode %>%
  filter(!is.na(lat)) %>%
  select(-Town) %>%
  st_as_sf(coords = c("long", "lat"), crs = 4326) %>%
  st_transform(crs = st_crs(bs_towns_sf)) %>%
  st_intersection(bs_towns_sf)

# convert to dataframe
missing_towns_df <- missing_towns_sf %>%
  st_drop_geometry()
  
# export
write_csv(x = missing_towns_df,
          file = here::here("output", "missing_towns_qa_check.csv"))
# sent this to ian to get his input on the information that's missing and whether
# towns were assigned properly. he responded with confirmed assignments. (sheila)

# check
length(unique(data_old$Town)) # 16 unique towns but this includes na value
length(unique(data_long$Town)) # 16, looks ok
sort(unique(data_old$Town))
sort(unique(data_long$Town))

# get address
# survey_address <- survey %>% 
#   transmute(sample_loc = paste0(`Street Number`, " ", `Street Name`),
#             town_survey = `City/Town`)
# mutate(Town = case_when(sample_num == "G25005680-001" ~ "Mashpee", # fill in sample with missing town
#                         .default = Town))


# ---- add town into revised data ----
# town order (client request)
town_order <- c("Bourne", "Sandwich", "Mashpee", "Falmouth", "Barnstable", "Yarmouth", "Dennis", "Harwich", "Brewster", "Chatham", "Orleans", "Eastham", "Wellfleet", "Truro", "Provincetown")

# fix town names in revised data
data_long_townupdate <- data_long %>%
  mutate(Town = case_when(!is.na(Town) ~
                            Town,
                          sample_loc %in% c("80 Somerset",
                                            "100 Old Chequessett Neck Rd",
                                            "205 Delphi Path",
                                            "70 Sandpiper Hill Road",
                                            "2 River Harbor Road",
                                            "96 Wigwam Street",
                                            "36 Silver Spring Road",
                                            "206 Old Wharf Road",
                                            "80 Knowles Dyer Road",
                                            "41A Lecount Hollow Road",
                                            "50 Steele Road",
                                            "95 Clark Avenue",
                                            "330 Ocean View Drive",
                                            "130 Kerouach Road",
                                            "44 Old Salt Lane",
                                            "35 Noble Way",
                                            "30 Somerset Avenue") ~
                            "Wellfleet",
                          sample_loc %in% c("15 Fisher Point Road",
                                            "51 Sea Meadow Lane") ~
                            "Brewster",
                          sample_loc %in% c("7 Weather Vane Lane",
                                            "164 Cotuit Road",
                                            "16 Great Island Road",
                                            "15 Scorton Marsh Road",
                                            "7 Jarves Street",
                                            "18 Captain Greaves Road",
                                            "92 John Ewer Road",
                                            "37 Moon Compass Lane",
                                            "24 Captain Paine Road",
                                            "144 Old County Road,",
                                            "37 Discovery Hill Road",
                                            "37 Discovery Hill Road, East Sandwich",
                                            "53 Carleton Drive",
                                            "83 Great Hill Road",
                                            "5 Tarragon Drive",
                                            "16 Putting Green Circle",
                                            "15 Village Drive") ~
                            "Sandwich",
                          sample_loc %in% c("245 Aunt Helens Way",
                                            "670 Massasoit Road",
                                            "165 Oak Leaf Road",
                                            "25 Sparrow Road",
                                            "120 Thumpertown Road",
                                            "20 Bow Road",
                                            "10 Sullivan Lane",
                                            "30 Meadow Drive") ~
                            "Eastham",
                          sample_loc == "19 West Way" ~
                            "Mashpee",
                          sample_loc %in% c("71 Maggie Lane",
                                            "76 Nyes Neck Road East",
                                            "32 Old Toll Road",
                                            "77 Williams Path",
                                            "2140 Meetinghouse Way",
                                            "52 Deborah Drive",
                                            "16 Wild Rose Lane",
                                            "39 Salt Meadow Lane",
                                            "731 Cedar Street",
                                            "9 Five Corners Road",
                                            "251 Nyes Neck Road",
                                            "169 Route 6A",
                                            "195 Falmouth Road 13F",
                                            "109 School Street",
                                            "33 Spruce Street - Influent",
                                            "33 Spruce Street- Effluent",
                                            "71 Spruce Street",
                                            "1106 Main Street",
                                            "241 Maple Street",
                                            "45 Church Street") ~
                            "Barnstable",
                          sample_loc %in% c("40 Frederick Road",
                                            "106 Ryder Road") ~
                            "Falmouth",
                          sample_loc %in% c("13 Josephs Road",
                                            "1 Town Hall Road",
                                            "4 Pilgrims Path") ~
                            "Truro",
                          sample_loc %in% c("13 2nd Street") ~
                            "Harwich",
                          T ~ NA_character_)) %>%
  mutate(param_label = paste0(param_abbrev, " (", Units, ")"),
         Town = fct_relevel(Town, town_order))

# check
length(unique(data_long_townupdate$Town)) # 15
sort(unique(data_long_townupdate$Town))
setdiff(unique(data_long_townupdate$Town), town_order) # no diffs, ok
setdiff(town_order, unique(data_long_townupdate$Town)) # no diffs, ok

# export for qa checks (ian and tate requested)
write_csv(x = data_long_townupdate,
          file = here::here("output", "barnstable_pfas_data_long_townupdate.csv"))


#---- stats table----
# stats by family
# appendix f in the report
stats_by_family <- data_long_townupdate %>%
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

# export
# write_csv(stats_by_family, "output/stats_by_family.csv")
write_csv(stats_by_family, "output/appendix_f.csv")

# stats of param by town
stats_by_town <- data_long_townupdate %>%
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

# export
write_csv(stats_by_town, "output/stats_by_town.csv")

# stats for well samples
# table 9-1 in the report
sel_well_compounds_list <-c("Conductance", "Copper", "Iron", "Manganese", "Nitrate", "Sodium", "pH")
sel_well_stats <- data_long_townupdate %>%
  filter(Family == "Routine Well Test" & param_abbrev %in% sel_well_compounds_list) %>%
  mutate(param_abbrev = fct_relevel(param_abbrev, sel_well_compounds_list)) %>%
  group_by(param_abbrev) %>%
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

# export
# write_csv(selpfas_stats, "output/sel_well_stats.csv")
write_csv(selpfas_stats, "output/table_9-1.csv")

# stats for pfas6 sum by town
# table 9-2 in the report
pfas6sum_stats_by_town <- stats_by_town %>%
  filter(param_abbrev == "PFAS6 (Sum)")

# export
# write_csv(pfas6sum_stats_by_town, "output/pfas6sum_stats_by_town.csv")
write_csv(pfas6sum_stats_by_town, "output/table_9-2.csv")

# stats for select pfas compounds
# table 9-3 in the report
sel_pfas_compounds_list <-c("PFAS6 (Sum)", "PFOS", "PFOA", "PFNA", "PFDA", "HFPO-DA", "PFBS", "PFHxA", "PFHxS")
selpfas_stats <- data_long_townupdate %>%
  filter(Family == "PFAS" & param_abbrev %in% sel_pfas_compounds_list) %>%
  mutate(param_abbrev = fct_relevel(param_abbrev, sel_pfas_compounds_list)) %>%
  group_by(param_abbrev) %>%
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

# export
# write_csv(selpfas_stats, "output/selpfas_stats_by_town.csv")
write_csv(selpfas_stats, "output/table_9-3.csv")


#---- boxplots ----
#PFAS
# figure 9-11 in the report
ggplot() + 
  geom_boxplot(data = subset(data_long_townupdate, Family == "PFAS" & is.na(Flag)),
               aes(x = Town, y = Result),
               outliers = F) + 
  geom_hline(data = subset(data_long_townupdate, Family == "PFAS" & is.na(Flag)),
             aes(yintercept = fed_threshold, color = "Federal"),
             linewidth = 1.2) +
  geom_hline(data = subset(data_long_townupdate, Family == "PFAS" & is.na(Flag)),
             aes(yintercept = ma_threshold, color = "MA"),
             linewidth = 1.2) +
  theme_bw() + 
  facet_wrap(~param_label, scales = "free_y", nrow = 4) + 
  scale_color_manual(name = "Threshold",
                     values = c("Federal" = color_pal[1],
                                "MA" = color_pal[2])) + 
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        strip.background = element_rect(fill = color_pal[5]),
        legend.position = "top")

# ggsave("output/boxplot_pfas.jpg", width = 10, height = 8, dpi = 200)
ggsave("output/figure_9-11.jpg", width = 10, height = 8, dpi = 200)

#VOC
# figure e-5 in the report
ggplot() + 
  geom_boxplot(data = subset(data_long_townupdate, Family == "VOC" & is.na(Flag) & !is.na(Town)),
               aes(x = Town, y = Result),
               outliers = F) + 
  theme_bw() + 
  facet_wrap(~param_label, scales = "free_y") + 
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        strip.background = element_rect(fill = color_pal[5]))

# ggsave("output/boxplot_voc.jpg", width = 8, height = 7, dpi = 200)
ggsave("output/figure_e-5.jpg", width = 8, height = 7, dpi = 200)


# routine well samples
# figure 9-1 in the report
ggplot() + 
  geom_boxplot(data = subset(data_long_townupdate, Family == "Routine Well Test" & is.na(Flag) & !is.na(Town)),
               aes(x = Town, y = Result),
               outliers = F) + 
  theme_bw() + 
  facet_wrap(~param_label, scales = "free_y") + 
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        strip.background = element_rect(fill = color_pal[5]))

# ggsave("output/boxplot_well.jpg", width = 8, height = 7, dpi = 200)
ggsave("output/figure_9-1.jpg", width = 8, height = 7, dpi = 200)


#----pfo_ vs conductance----
data_4_wide_figs <- data_long_townupdate %>% 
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
data_long_pca <- data_long_townupdate |>
  filter(param_abbrev %in% keep_list$param_abbrev) |>
  filter(is.na(Flag)) |>
  select(sample_num, Town, Result, param_abbrev) |>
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
  select(sample_num, param_abbrev, Result_log10) |>
  pivot_wider(id_cols = sample_num,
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
  select(sample_num, Town, param_abbrev, Result_log10) |>
  filter(param_abbrev %in% keep_list_v2) |>
  pivot_wider(id_cols = sample_num:Town,
              names_from = param_abbrev,
              values_from = Result_log10)

# check for complete rows
sum(complete.cases(data_wide_pca_v2)) # 86 complete rows...
nrow(data_wide_pca_v2) # 319 (original was 325)
mean(complete.cases(data_wide_pca_v2)) # 0.2695925

# explore data first
test = data_wide_pca_v2 |> na.omit() |> select(-sample_num, -Town)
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
barnstable_pca_fit <- prcomp(x = data_wide_pca_fin |> select(-sample_num, -Town),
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
data_long_ros <- data_long_townupdate |>
  select(sample_num, Town, Result:Flag) |>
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
  select(sample_num, param_abbrev, Result, Result_updated) |>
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
data_sf <- data_long_townupdate |>
  filter(is.na(Flag)) |>
  select(sample_num, Town, param_abbrev, Result) |>
  filter(param_abbrev %in% keep_list_v3) |>
  pivot_wider(id_cols = sample_num:Town,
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
pfas6_data_sf <- data_long_townupdate |>
  filter(is.na(Flag)) |>
  select(sample_num, Town, param_abbrev, Result) |>
  filter(param_abbrev %in% "PFAS6 (Sum)") |>
  pivot_wider(id_cols = sample_num:Town,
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
  select(sample_num, Town, param_abbrev, Result_log10) |>
  filter(param_abbrev %in% keep_list_v4) |>
  pivot_wider(id_cols = sample_num:Town,
              names_from = param_abbrev,
              values_from = Result_log10)

# check for complete rows
sum(complete.cases(data_wide_pca_v3)) # 74 complete rows...
nrow(data_wide_pca_v3) # 384 (was 325 originally)
mean(complete.cases(data_wide_pca_v3)) # 0.1927083

# explore data first
test = data_wide_pca_v3 |> na.omit() |> select(-sample_num, -Town)
data_corr_matrix <- cor(scale(test))
ggcorrplot(data_corr_matrix,
           hc.order = TRUE,
           type = "lower",
           lab = TRUE)

# figure 9-12 in the report
# ggsave("output/pca_corr_plot_v2.jpg")
ggsave("output/figure_9-12.jpg")
# pfos and pfoa look most correlated with conductance

# final data tidying
data_wide_pca_redo <- data_wide_pca_v3 |>
  na.omit()

# check
unique(data_wide_pca_redo$Town)

# pca analysis
barnstable_pca_fit_redo <- prcomp(x = data_wide_pca_redo |> select(-sample_num, -Town),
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

# figure 9-13 in the report
# ggsave("output/pca_plot_v2.jpg")
ggsave("output/figure_9-13.jpg")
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
  select(sample_num, Town, param_abbrev, Result_log10) |>
  filter(param_abbrev %in% keep_list_v5) |>
  pivot_wider(id_cols = sample_num:Town,
              names_from = param_abbrev,
              values_from = Result_log10)

# check for complete rows
sum(complete.cases(data_wide_pca_v4)) # 50 complete rows...
nrow(data_wide_pca_v4) # 319 (was 325 originally)
mean(complete.cases(data_wide_pca_v4)) # 0.1567398

# explore data first
test = data_wide_pca_v4 |> na.omit() |> select(-sample_num, -Town)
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
barnstable_pca_fit_redo <- prcomp(x = data_wide_pca_redo |> select(-sample_num, -Town),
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


#---- survey visualizations ----
# remove blank survey responses and standardize the response options that are
# displayed in the survey plots
survey_plot_theme <- theme_bw() +
  theme(axis.text.y = element_text(size = 9),
        panel.grid.major.y = element_blank())

# breakdown by town
survey_by_town <- survey %>%
  transmute(response = str_squish(`City/Town`)) %>%
  mutate(response = case_when(response == "East Sandwich" ~ "Sandwich",
                              response == "South wellfleet" ~ "Wellfleet",
                              response == "West Barnstable" ~ "Barnstable",
                              T ~ response)) %>%
  filter(!is.na(response), response != "") %>%
  count(response, sort = TRUE) %>%
  mutate(response = case_when(response == "hyannis" ~ "Hyannis",
                              .default = response),
         response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_by_town, aes(x = response, y = n)) +
  geom_col(fill = color_pal[1], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 150)) +
  survey_plot_theme +
  labs(x = "Town", y = "Number of Respondents")

ggsave("output/survey_by_town.jpg", width = 8, height = 6, dpi = 200)


# preferred method of communication
# unique(survey$`Preferred Method of Contact`)
survey_contact_method <- survey %>%
  transmute(orig_response = `Preferred Method of Contact`,
            response = case_when(
              orig_response == "Email (this method will involve receiving electronic documents (PDF format) as well as text)" | orig_response == "Email" ~ "Email",
              orig_response == "Physical Mail" ~ "Physical mail",
              orig_response == "Phone" ~ "Phone",
              orig_response == "Text my phone number" ~ "Text",
              orig_response == "text" ~ "Text",
              orig_response == "Phone or text" ~ "Phone or text",
              # str_detect(`Preferred Method of Contact`, regex("mail", ignore_case = TRUE)) ~ "Physical mail",
              # str_detect(`Preferred Method of Contact`, regex("phone", ignore_case = TRUE)) ~ "Phone",
              # str_detect(`Preferred Method of Contact`, regex("text", ignore_case = TRUE)) ~ "Text",
              # str_detect(`Preferred Method of Contact`, regex("email", ignore_case = TRUE)) ~ "Email",
              T ~ NA_character_
            )) %>%
  filter(!is.na(response)) %>%
  count(response, sort = TRUE) %>%
  mutate(response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_contact_method, aes(x = response, y = n)) +
  geom_col(fill = color_pal[2], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 700)) +
  survey_plot_theme +
  labs(x = "Preferred Method of Communication", y = "Number of Respondents")

ggsave("output/survey_contact_method.jpg", width = 8, height = 4, dpi = 200)


# preferred method of communication by town
survey_contact_method_by_town <- survey %>%
  transmute(city_town = `City/Town`,
            orig_response = `Preferred Method of Contact`,
            response = case_when(
              orig_response == "Email (this method will involve receiving electronic documents (PDF format) as well as text)" | orig_response == "Email" ~ "Email",
              orig_response == "Physical Mail" ~ "Physical mail",
              orig_response == "Phone" ~ "Phone",
              orig_response == "Text my phone number" ~ "Text",
              orig_response == "text" ~ "Text",
              orig_response == "Phone or text" ~ "Phone or text",
              # str_detect(`Preferred Method of Contact`, regex("mail", ignore_case = TRUE)) ~ "Physical mail",
              # str_detect(`Preferred Method of Contact`, regex("phone", ignore_case = TRUE)) ~ "Phone",
              # str_detect(`Preferred Method of Contact`, regex("text", ignore_case = TRUE)) ~ "Text",
              # str_detect(`Preferred Method of Contact`, regex("email", ignore_case = TRUE)) ~ "Email",
    T ~ NA_character_
  )) %>%
  filter(!is.na(response)) %>%
  count(response, city_town, sort = TRUE) %>%
  mutate(city_town = case_when(city_town == "hyannis" ~ "Hyannis",
                              .default = city_town),
         #response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_contact_method_by_town, aes(x = response, y = n)) +
  geom_col(fill = color_pal[2], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 700)) +
  facet_wrap(~ city_town) +
  survey_plot_theme +
  labs(x = "Preferred Method of Communication", y = "Number of Respondents")

ggsave("output/survey_contact_method_by_town.jpg", width = 10, height = 8, dpi = 200)


# preferred method of signing up for a sampling event
# unique(survey$`Preferred Method to Sign Up for a Sampling Event`)
survey_signup_method <- survey %>%
  transmute(orig_response = `Preferred Method to Sign Up for a Sampling Event`,
            orig_c_m = `Preferred Method of Contact`,
            draft_response = case_when(
              str_detect(`Preferred Method to Sign Up for a Sampling Event`,
                         regex("internet based portal", ignore_case = TRUE)) ~ "Online portal",
              str_detect(`Preferred Method to Sign Up for a Sampling Event`,
                         regex("telephone|phone", ignore_case = TRUE)) ~ "Phone",
              str_detect(`Preferred Method to Sign Up for a Sampling Event`,
                         regex("preferred means of communication", ignore_case = TRUE)) ~
                "Preferred communication method",
              .default = NA_character_),
            contact_method = case_when(
              orig_c_m == "Email (this method will involve receiving electronic documents (PDF format) as well as text)" | orig_response == "Email" ~ "Email",
              orig_c_m == "Physical Mail" ~ "Physical mail",
              orig_c_m == "Phone" ~ "Phone",
              orig_c_m == "Text my phone number" ~ "Text",
              orig_c_m == "text" ~ "Text",
              orig_c_m == "Phone or text" ~ "Phone or text",
              # str_detect(`Preferred Method of Contact`, regex("mail", ignore_case = TRUE)) ~ "Physical mail",
              # str_detect(`Preferred Method of Contact`, regex("phone", ignore_case = TRUE)) ~ "Phone",
              # str_detect(`Preferred Method of Contact`, regex("text", ignore_case = TRUE)) ~ "Text",
              # str_detect(`Preferred Method of Contact`, regex("email", ignore_case = TRUE)) ~ "Email",
              .default = NA_character_),
            response = case_when(draft_response == "Preferred communication method" ~ contact_method,
                                .default = draft_response)) %>%
  filter(!is.na(response)) %>%
  count(response, sort = TRUE) %>%
  mutate(response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_signup_method, aes(x = response, y = n)) +
  geom_col(fill = color_pal[3], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 700)) +
  survey_plot_theme +
  labs(x = "Preferred Method to Sign Up", y = "Number of Respondents")

ggsave("output/survey_signup_method.jpg", width = 8, height = 4, dpi = 200)


# preferred method of signing up for a sampling event by town
survey_signup_method_by_town <- survey %>%
  transmute(city_town = `City/Town`,
            orig_response = `Preferred Method to Sign Up for a Sampling Event`,
            orig_c_m = `Preferred Method of Contact`,
            draft_response = case_when(
              str_detect(`Preferred Method to Sign Up for a Sampling Event`,
                         regex("internet based portal", ignore_case = TRUE)) ~ "Online portal",
              str_detect(`Preferred Method to Sign Up for a Sampling Event`,
                         regex("telephone|phone", ignore_case = TRUE)) ~ "Phone",
              str_detect(`Preferred Method to Sign Up for a Sampling Event`,
                         regex("preferred means of communication", ignore_case = TRUE)) ~
                "Preferred communication method",
              .default = NA_character_),
            contact_method = case_when(
              orig_c_m == "Email (this method will involve receiving electronic documents (PDF format) as well as text)" | orig_response == "Email" ~ "Email",
              orig_c_m == "Physical Mail" ~ "Physical mail",
              orig_c_m == "Phone" ~ "Phone",
              orig_c_m == "Text my phone number" ~ "Text",
              orig_c_m == "text" ~ "Text",
              orig_c_m == "Phone or text" ~ "Phone or text",
              # str_detect(`Preferred Method of Contact`, regex("mail", ignore_case = TRUE)) ~ "Physical mail",
              # str_detect(`Preferred Method of Contact`, regex("phone", ignore_case = TRUE)) ~ "Phone",
              # str_detect(`Preferred Method of Contact`, regex("text", ignore_case = TRUE)) ~ "Text",
              # str_detect(`Preferred Method of Contact`, regex("email", ignore_case = TRUE)) ~ "Email",
              .default = NA_character_),
            response = case_when(draft_response == "Preferred communication method" ~ contact_method,
                                 .default = draft_response)) %>%
  filter(!is.na(response)) %>%
  count(response, city_town, sort = TRUE) %>%
  mutate(city_town = case_when(city_town == "hyannis" ~ "Hyannis",
                               .default = city_town),
         #response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_signup_method_by_town, aes(x = response, y = n)) +
  geom_col(fill = color_pal[3], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 150)) +
  facet_wrap(~ city_town) +
  survey_plot_theme +
  labs(x = "Preferred Method to Sign Up", y = "Number of Respondents")

ggsave("output/survey_signup_method_by_town.jpg", width = 11, height = 8, dpi = 200)


# ability to collect a water sample
# unique(survey$`Are you able to collect your own water sample or do you require assistance`)
survey_sample_collection <- survey %>%
  transmute(orig_response = `Are you able to collect your own water sample or do you require assistance`,
    response = case_when(
    str_detect(`Are you able to collect your own water sample or do you require assistance`,
               regex("able to collect", ignore_case = TRUE)) ~ "Can collect sample",
    str_detect(`Are you able to collect your own water sample or do you require assistance`,
               regex("training|demonstration", ignore_case = TRUE)) ~ "Needs training/demonstration",
    str_detect(`Are you able to collect your own water sample or do you require assistance`,
               regex("need assistance", ignore_case = TRUE)) ~ "Needs assistance",
               str_detect(`Are you able to collect your own water sample or do you require assistance`,
               regex("need of assistance", ignore_case = TRUE)) ~ "Needs assistance",
    T ~ NA_character_
  )) %>%
  filter(!is.na(response)) %>%
  count(response, sort = TRUE) %>%
  mutate(response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_sample_collection, aes(x = response, y = n)) +
  geom_col(fill = color_pal[4], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 750)) +
  survey_plot_theme +
  labs(x = "Water-sample Collection Ability", y = "Number of Respondents")

ggsave("output/survey_sample_collection.jpg", width = 8, height = 4, dpi = 200)


# well-water sampling in the past year
# unique(survey$`Has a sample of your well water been analyzed in the past year?`)
survey_recent_sampling <- survey %>%
  transmute(response = `Has a sample of your well water been analyzed in the past year?`) %>%
  filter(!is.na(response), response != "") %>%
  count(response, sort = TRUE) %>%
  mutate(response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_recent_sampling, aes(x = response, y = n)) +
  geom_col(fill = color_pal[1], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 750)) +
  survey_plot_theme +
  labs(x = "Well Water Analyzed in the Past Year", y = "Number of Respondents")

ggsave("output/survey_recent_sampling.jpg", width = 8, height = 3, dpi = 200)


# private well use: consumption versus irrigation/outdoor use
#The response options divide use into consumption and irrigation/outdoor use.
is_consumption_use <- function(x) {
  well_use <- str_to_lower(str_squish(x))
  current_use <- !str_detect(well_use, regex("\\b(?:not currently|no longer|not) in use\\b", ignore_case = TRUE))
  all_water_uses <- str_detect(well_use, regex("\\ball\\s+water\\s+uses?\\b", ignore_case = TRUE))
  drinking_use <- str_detect(well_use, regex("\\bdrink(?:ing)?\\b", ignore_case = TRUE)) &
    !str_detect(well_use, regex("\\b(never|do not|don't|does not|doesn't|not)\\b.*\\bdrink(?:ing)?\\b|\\b(?:everything|all)\\b.*\\b(?:except|but)\\b.*\\bdrink(?:ing)?\\b|\\b(?:once|previously)\\b.*\\bused\\b.*\\bdrink(?:ing)?\\b", ignore_case = TRUE))
  other_consumption_use <- str_detect(well_use,
                                      regex("\\b(cook(?:ing)?|ice(?:[ -]making)?|brush(?:ing)?(?: my)? teeth)\\b|\\bfor (?:human )?consumption\\b", ignore_case = TRUE))

  current_use & (all_water_uses | drinking_use | other_consumption_use)
}

is_irrigation_use <- function(x) {
  well_use <- str_to_lower(str_squish(x))
  current_use <- !str_detect(well_use, regex("\\b(?:not currently|no longer|not) in use\\b", ignore_case = TRUE))
  all_water_uses <- str_detect(well_use, regex("\\ball\\s+water\\s+uses?\\b", ignore_case = TRUE))

  current_use & (all_water_uses | str_detect(well_use,
                                              regex("\\b(irrigat(?:e|ion)|landscap(?:e|ing)|lawn|garden(?:ing)?|pool|outdoors?|watering|fruit trees?|vegetable plants?)\\b", ignore_case = TRUE)))
}

survey_well_use <- survey %>%
  transmute(well_use = str_to_lower(str_squish(`My private well is used for: `))) %>%
  filter(!is.na(well_use), well_use != "") %>%
  mutate(consumption_use = is_consumption_use(well_use),
         irrigation_use = is_irrigation_use(well_use),
         response = case_when(
           consumption_use & irrigation_use ~ "Consumption and irrigation/outdoor use",
           consumption_use ~ "Consumption only",
           irrigation_use ~ "Irrigation/outdoor use only",
           .default = "Other or unclear")) %>%
  count(response, sort = TRUE) %>%
  mutate(response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_well_use, aes(x = response, y = n)) +
  geom_col(fill = color_pal[2], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 750)) +
  survey_plot_theme +
  labs(x = "Private Well Use", y = "Number of Respondents")

ggsave("output/survey_well_use.jpg", width = 8, height = 4, dpi = 200)


# opinion of drinking-water quality; this question allows multiple selections
# unique(survey$`Regarding your opinion of the quality of your drinking water, select any that apply. `)
survey_water_quality <- survey %>%
  transmute(orig_response = `Regarding your opinion of the quality of your drinking water, select any that apply. `) %>%
  filter(!is.na(orig_response), orig_response != "") %>%
  separate_rows(orig_response, sep = ";") %>%
  mutate(orig_response = str_squish(orig_response),
         orig_response = if_else(str_length(orig_response) == 0, "empty", orig_response),
         response = case_when(
           str_detect(orig_response, regex("clear and drinkable", ignore_case = TRUE)) ~ "Clear and drinkable",
           str_detect(orig_response, regex("color issue", ignore_case = TRUE)) ~ "Color issue",
           str_detect(orig_response, regex("odor issue", ignore_case = TRUE)) ~ "Odor issue",
           str_detect(orig_response, regex("excessive sediment", ignore_case = TRUE)) ~ "Excessive sediment",
           str_detect(orig_response, regex("causes staining", ignore_case = TRUE)) ~ "Causes staining",
           str_detect(orig_response, regex("concerned that there are chemicals", ignore_case = TRUE)) ~
             "Concerned about chemicals",
           str_detect(orig_response, regex("gastrointestinal", ignore_case = TRUE)) ~
             "Possible gastrointestinal issues",
           str_detect(orig_response, regex("empty", ignore_case = FALSE)) ~ NA_character_,
           .default = "Other comment")) %>%
  filter(!is.na(response)) %>%
  count(response, sort = TRUE) %>%
  mutate(response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_water_quality, aes(x = response, y = n)) +
  geom_col(fill = color_pal[3], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 650)) +
  survey_plot_theme +
  labs(x = "Opinion of Drinking-water Quality", y = "Number of Selections")

ggsave("output/survey_water_quality.jpg", width = 8, height = 5, dpi = 200)


# opinion of drinking-water quality; this question allows multiple selections by town
# unique(survey$`Regarding your opinion of the quality of your drinking water, select any that apply. `)
survey_water_quality_by_town <- survey %>%
  transmute(city_town = `City/Town`,
            orig_response = `Regarding your opinion of the quality of your drinking water, select any that apply. `) %>%
  filter(!is.na(orig_response), orig_response != "") %>%
  separate_rows(orig_response, sep = ";") %>%
  mutate(orig_response = str_squish(orig_response),
         orig_response = if_else(str_length(orig_response) == 0, "empty", orig_response),
         response = case_when(
           str_detect(orig_response, regex("clear and drinkable", ignore_case = TRUE)) ~ "Clear and drinkable",
           str_detect(orig_response, regex("color issue", ignore_case = TRUE)) ~ "Color issue",
           str_detect(orig_response, regex("odor issue", ignore_case = TRUE)) ~ "Odor issue",
           str_detect(orig_response, regex("excessive sediment", ignore_case = TRUE)) ~ "Excessive sediment",
           str_detect(orig_response, regex("causes staining", ignore_case = TRUE)) ~ "Causes staining",
           str_detect(orig_response, regex("concerned that there are chemicals", ignore_case = TRUE)) ~
             "Concerned about chemicals",
           str_detect(orig_response, regex("gastrointestinal", ignore_case = TRUE)) ~
             "Possible gastrointestinal issues",
           str_detect(orig_response, regex("empty", ignore_case = FALSE)) ~ NA_character_,
           .default = "Other comment")) %>%
  filter(!is.na(response)) %>%
  count(response, city_town, sort = TRUE) %>%
  mutate(city_town = case_when(city_town == "hyannis" ~ "Hyannis",
                               .default = city_town),
         #response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_water_quality_by_town, aes(x = response, y = n)) +
  geom_col(fill = color_pal[3], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 150)) +
  facet_wrap(~ city_town) +
  survey_plot_theme +
  labs(x = "Opinion of Drinking-water Quality", y = "Number of Selections")

ggsave("output/survey_water_quality_by_town.jpg", width = 11, height = 8, dpi = 200)


# septic system
# unique(survey$`Do you have a septic system`)
survey_septic <- survey %>%
  transmute(response = `Do you have a septic system`) %>%
  filter(!is.na(response), response != "") %>%
  count(response, sort = TRUE) %>%
  mutate(response = factor(response, levels = rev(response)),
         n_label = str_c("n = ", n))

ggplot(survey_septic, aes(x = response, y = n)) +
  geom_col(fill = color_pal[4], color = "black") +
  geom_text(aes(label = n_label), vjust = 0.5, hjust = -0.25, color = "black") +
  coord_flip(ylim = c(0, 750)) +
  survey_plot_theme +
  labs(x = "Septic System", y = "Number of Respondents")

ggsave("output/survey_septic.jpg", width = 8, height = 3, dpi = 200)


#---- survey mapping ----
# combine Barnstable villages with the Town of Barnstable and combine village
# responses with their corresponding town before calculating town percentages
survey_for_mapping <- survey %>%
  transmute(TOWN = case_when(
    str_to_upper(str_squish(`City/Town`)) %in%
      c("CENTERVILLE", "COTUIT", "CUMMAQUID", "HYANNIS", "MARSTONS MILLS",
        "WEST BARNSTABLE") ~ "BARNSTABLE",
    str_to_upper(str_squish(`City/Town`)) == "EAST SANDWICH" ~ "SANDWICH",
    str_to_upper(str_squish(`City/Town`)) == "SOUTH WELLFLEET" ~ "WELLFLEET",
    .default = str_to_upper(str_squish(`City/Town`))),
  can_collect = case_when(
    str_detect(`Are you able to collect your own water sample or do you require assistance`,
               regex("able to collect", ignore_case = TRUE)) ~ TRUE,
    !is.na(`Are you able to collect your own water sample or do you require assistance`) ~ FALSE,
    T ~ NA),
  has_septic = case_when(
    `Do you have a septic system` == "Yes" ~ TRUE,
    `Do you have a septic system` %in% c("No", "I don't know") ~ FALSE,
    T ~ NA),
  sampled_past_year = case_when(
    `Has a sample of your well water been analyzed in the past year?` == "Yes" ~ TRUE,
    `Has a sample of your well water been analyzed in the past year?` == "No" ~ FALSE,
    T ~ NA),
  drinking_use = case_when(
    is_consumption_use(`My private well is used for: `) ~ TRUE,
    !is.na(`My private well is used for: `) ~ FALSE,
    T ~ NA),
  irrigation_use = case_when(
    is_irrigation_use(`My private well is used for: `) ~ TRUE,
    !is.na(`My private well is used for: `) ~ FALSE,
    T ~ NA),
  chemical_concern = case_when(
    str_detect(`Regarding your opinion of the quality of your drinking water, select any that apply. `,
               regex("concerned that there are chemicals", ignore_case = TRUE)) ~ TRUE,
    !is.na(`Regarding your opinion of the quality of your drinking water, select any that apply. `) ~ FALSE,
    T ~ NA),
  staining_issue = case_when(
    str_detect(`Regarding your opinion of the quality of your drinking water, select any that apply. `,
               regex("causes staining", ignore_case = TRUE)) ~ TRUE,
    !is.na(`Regarding your opinion of the quality of your drinking water, select any that apply. `) ~ FALSE,
    T ~ NA),
  sediment_issue = case_when(
    str_detect(`Regarding your opinion of the quality of your drinking water, select any that apply. `,
               regex("excessive sediment", ignore_case = TRUE)) ~ TRUE,
    !is.na(`Regarding your opinion of the quality of your drinking water, select any that apply. `) ~ FALSE,
    T ~ NA),
  odor_issue = case_when(
    str_detect(`Regarding your opinion of the quality of your drinking water, select any that apply. `,
               regex("odor issue", ignore_case = TRUE)) ~ TRUE,
    !is.na(`Regarding your opinion of the quality of your drinking water, select any that apply. `) ~ FALSE,
    T ~ NA),
  color_issue = case_when(
    str_detect(`Regarding your opinion of the quality of your drinking water, select any that apply. `,
               regex("color issue", ignore_case = TRUE)) ~ TRUE,
    !is.na(`Regarding your opinion of the quality of your drinking water, select any that apply. `) ~ FALSE,
    T ~ NA)) %>%
  filter(!is.na(TOWN), TOWN != "")

survey_by_town_map <- survey_for_mapping %>%
  group_by(TOWN) %>%
  summarize(n_respondents = n(),
            percent_can_collect = mean(can_collect, na.rm = TRUE) * 100,
            percent_septic = mean(has_septic, na.rm = TRUE) * 100,
            percent_sampled_past_year = mean(sampled_past_year, na.rm = TRUE) * 100,
            percent_drinking_use = mean(drinking_use, na.rm = TRUE) * 100,
            percent_irrigation_use = mean(irrigation_use, na.rm = TRUE) * 100,
            percent_both_uses = mean(drinking_use & irrigation_use, na.rm = TRUE) * 100,
            percent_chemical_concern = mean(chemical_concern, na.rm = TRUE) * 100,
            percent_staining_issue = mean(staining_issue, na.rm = TRUE) * 100,
            percent_sediment_issue = mean(sediment_issue, na.rm = TRUE) * 100,
            percent_odor_issue = mean(odor_issue, na.rm = TRUE) * 100,
            percent_color_issue = mean(color_issue, na.rm = TRUE) * 100,
            .groups = "drop") %>%
  right_join(bs_co_bounds_sf, by = "TOWN") %>%
  st_as_sf(sf_column_name = "geometry")

write_csv(st_drop_geometry(survey_by_town_map), "output/survey_by_town_map.csv")

# number of survey respondents by town
tm_shape(survey_by_town_map) +
  tm_polygons(fill = "n_respondents", title = "Survey respondents",
  palette = color_pal[c(5, 1)], 
  fill.legend = tm_legend(position = tm_pos_out(cell.h = "right", 
                                                cell.v = "center"))) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar()

# percent of respondents able to collect their own sample
tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_can_collect", title = "Can collect own sample (%)",
  palette = color_pal[c(5, 2)], 
  fill.legend = tm_legend(position = tm_pos_out(cell.h = "right", 
                                                cell.v = "center"))) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar()

# percent of respondents with a septic system
tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_septic", title = "Has septic system (%)",
  palette = color_pal[c(5, 3)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 

# percent of respondents whose well water was sampled in the past year
tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_sampled_past_year", title = "Well sampled in past year (%)",
  palette = color_pal[c(5, 4)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 

# private-well use by town
tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_drinking_use", title = "Well used for drinking (%)",
  palette = color_pal[c(5, 1)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 

tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_irrigation_use", title = "Well used for irrigation (%)",
  palette = color_pal[c(5, 2)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 

tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_both_uses", title = "Well used for both (%)",
  palette = color_pal[c(5, 3)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 

# reported drinking-water quality concerns by town
tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_chemical_concern", title = "Concerned about chemicals (%)",
  palette = color_pal[c(5, 1)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 

tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_staining_issue", title = "Reports staining (%)",
  palette = color_pal[c(5, 2)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 

tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_sediment_issue", title = "Reports sediment (%)",
  palette = color_pal[c(5, 3)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 

tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_odor_issue", title = "Reports odor (%)",
  palette = color_pal[c(5, 4)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 

tm_shape(survey_by_town_map) +
  tm_polygons(fill = "percent_color_issue", title = "Reports color issue (%)",
  palette = color_pal[c(5, 1)]) +
  tm_options(label.na = "No responses") +
  tm_compass() +
  tm_scalebar() 
