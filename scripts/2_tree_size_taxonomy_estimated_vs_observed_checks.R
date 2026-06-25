#### TREE SIZE (2024) AND TAXONOMY #########################################################

## Pablo Sanchez Martinez
## 09/2023

source("initialization.R")


#### TAXONOMY ----------------------------------------------------------------- ####

taxonomy_a <- readxl::read_excel(paste0(data.path, "data_processed/caxuana_census/ID_taxonomy_2023.xlsx"), sheet = "plot_a") %>%
  mutate(plot = "Control",
         tree_number = round(as.numeric(tree_number), digits = 2),
         ID = paste0(plot, "_", tree_number)) %>%
  dplyr::select(ID, species)


taxonomy_b <- readxl::read_excel(paste0(data.path, "data_processed/caxuana_census/ID_taxonomy_2023.xlsx"), sheet = "plot_b") %>%
  mutate(plot = "TFE",
         tree_number = round(as.numeric(tree_number), digits = 2),
         ID = paste0(plot, "_",  tree_number)) %>%
  dplyr::select(ID, species)

taxonomy <- bind_rows(taxonomy_a, taxonomy_b)
dim(taxonomy)
head(taxonomy)


#### DBH INITIAL 2002 ---------------------------------------------------------- ####

dbh_2002_a <- readxl::read_excel(paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_control_2002-2026.xlsx"), sheet = "PA_2002") %>%
  mutate(plot = "Control",
         tree_number = round(as.numeric(tree_number), digits = 2),
         ID = paste0(plot, "_", tree_number),
         dbh_2002_cm = as.numeric(measured_dbh_2002_cm)) %>%
  dplyr::select(ID, plot, dbh_2002_cm) %>%
  filter(!is.na(dbh_2002_cm))
dim(dbh_2002_a)
head(dbh_2002_a)

dbh_2002_b <- readxl::read_excel(paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_tfe_2002-2026.xlsx"), sheet = "PB_2002") %>%
  mutate(plot = "TFE",
         tree_number = round(as.numeric(parse_number(tree_number, "E")), digits = 2),
         ID = paste0(plot, "_", tree_number),
         dbh_2002_cm = as.numeric(measured_dbh_2002_cm)) %>%
  dplyr::select(ID, plot, dbh_2002_cm) %>%
  filter(!is.na(dbh_2002_cm))
dim(dbh_2002_b)
head(dbh_2002_b)


#### DBH END EXPERIMENT 12-2024 ---------------------------------------------------------- ####

dbh_2024_a <- readxl::read_excel(paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_control_2002-2026.xlsx"), sheet = "PA_2024") %>%
  mutate(plot = "Control",
         tree_number = round(as.numeric(tree_number), digits = 2),
         ID = paste0(plot, "_", tree_number),
         dbh_12_2024_cm = (CAP_12_m * 100)/pi) %>%
  dplyr::select(ID, plot, dbh_12_2024_cm) %>%
  filter(!is.na(dbh_12_2024_cm))
dim(dbh_2024_a)
head(dbh_2024_a)

dbh_2024_b <- readxl::read_excel(paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_tfe_2002-2026.xlsx"), sheet = "PB_2024") %>%
  mutate(plot = "TFE",
         tree_number = round(as.numeric(parse_number(tree_number, "E")), digits = 2),
         ID = paste0(plot, "_", tree_number),
         dbh_12_2024_cm = (as.numeric(Cap_2024_12_CM) * 100)/pi) %>%
  dplyr::select(ID, plot, dbh_12_2024_cm) %>%
  filter(!is.na(dbh_12_2024_cm))
dim(dbh_2024_b)
head(dbh_2024_b)


#### DBH (ESTIMATED) END EXPERIMENT -------------------------------------------- ####

estimated_dbh_2024 <- read_csv(paste0("outputs/seasonal_growth_dbh_2002_2026.csv")) %>%
  filter(date == "2024-12-15") %>%
  dplyr::select(ID, plot, estimated_dbh_12_2024_cm = estimated_dbh_cm)
head(estimated_dbh_2024)

#### MERGE --------------------------------------------------------------------- ####

dbh_2002 <- bind_rows(dbh_2002_a, dbh_2002_b)
dbh_2024 <- bind_rows(dbh_2024_a, dbh_2024_b)

dbh <- merge(dbh_2002, dbh_2024, all = T, by = c("plot", "ID"))

dbh <- merge(dbh, estimated_dbh_2024, all = T, by = c("plot", "ID"))

head(dbh)
tail(dbh)
dim(dbh)

dbh_taxonomy <- merge(dbh, taxonomy, by = "ID", all.x = T) %>% 
  mutate(difference_estimated_observed_dbh_2024 = estimated_dbh_12_2024_cm - dbh_12_2024_cm)
tail(dbh_taxonomy)

write_csv(dbh_taxonomy, paste0(data.path, "data_processed/biomass/dbh_12_2024_taxonomy.csv"))


#### ANALYSES ------------------------------------------------------------------ ####

cor(dbh_taxonomy$estimated_dbh_12_2024_cm, dbh_taxonomy$dbh_12_2024_cm, use = "pairwise.complete.obs")

underestimated <- dbh_taxonomy %>%
  filter(difference_estimated_observed_dbh_2024 < -10) %>%
  arrange(plot, difference_estimated_observed_dbh_2024)
dim(underestimated)

overestimated <- dbh_taxonomy %>%
  filter(difference_estimated_observed_dbh_2024 > 10) %>%
  arrange(plot, desc(difference_estimated_observed_dbh_2024))
dim(overestimated)



