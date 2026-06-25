#### GROWTH, MORTAILITY AND BIOMASS DATA PREPARATION ###########################

## Pablo Sanchez Martinez
## 09/2023

source("initialization.R")

tfe_m2 <- 6423
control_m2 <- 6253

tfe_m2 <- 10000
control_m2 <- 10000


#### BIOMASS FUNCTIONS --------------------------------------------------------- ####

# Where wd is wood density (g/cm3), D is DBH (cm), H is height (m).

biomass.control.2018 = function (wd, D, H) {
  
  0.087735*((wd*(D^2)*H)^.953513)}

tfe.bio <-function(wd,D,H){
  
  0.01162*((wd*(D^2)*H)^1.119834)
}

caxiuana_height.tfe = function(D){
  43.979701*(1-exp(-0.060399*D^0.800062))
}

caxiuana_height.control = function(D){
  51.35899*(1-exp(-0.06958*D^0.70448))
}


#### DATA ---------------------------------------------------------------------- ####

growth_dbh_dataset <- read_csv(paste0("outputs/seasonal_growth_dbh_2002_2026.csv"))

## species info

a_id_species <- readxl::read_excel(paste0(data.path, "data_processed/caxuana_census/ID_taxonomy_2023.xlsx"), 
                                   sheet = "plot_a") %>%
  mutate(genus = str_split_fixed(species, " ", 2)[, 1],
         plot = "Control",
         ID = paste0(plot, "_", tree_number)) %>%
  dplyr::select(ID, plot, species, genus)

b_id_species <- readxl::read_excel(paste0(data.path, "data_processed/caxuana_census/ID_taxonomy_2023.xlsx"), 
                                   sheet = "plot_b") %>%
  mutate(genus = str_split_fixed(species, " ", 2)[, 1],
         plot = "TFE",
         ID = paste0(plot, "_", tree_number)) %>%
  dplyr::select(ID, plot, species, genus)

id_species <- bind_rows(a_id_species, b_id_species)

## wood density data

## WD measured (2018)

measured_wd <- read_csv(paste0(data.path, "data_processed/caxuana_traits/treeData.csv")) %>%
  mutate(plot = ifelse(treatment == "control", "Control", "TFE"),
         ID = paste0(plot, "_", tree)) %>%
  dplyr::select(ID, wd_g_cm3 = wood_density)

# 180 individuals with measured wd
unique_measured_wd <- aggregate(measured_wd[, "wd_g_cm3"], 
                                by = list(measured_wd$ID), 
                                FUN = mean, na.rm = T) %>%
  rename(ID = Group.1) 

# literature wood density data
# literature_wd <- read_csv(paste0(data.path,"biomass/carbon_growth_cax_2005_2019.csv")) %>%
literature_wd <- read_csv(paste0(data.path,"data_processed/biomass/growth_2005_2019_cax.csv")) %>%
  mutate(ID = paste0(plot, "_", Tree.ID)) %>%
  dplyr::select(ID, genus, wd_g_cm3 = wd.mean, se_wd_g_cm3 = wd.se)

# literature_wd <- getWoodDensity(genus = dbh.data$genus, species = dbh.data$species) %>%
# mutate(se_wd_g_cm3 = sdWD/nInd)

# 752 individuals with measured wd
unique_literature_wd <- aggregate(literature_wd[, c("wd_g_cm3", "se_wd_g_cm3")], 
                                  by = list(literature_wd$ID), 
                                  FUN = mean, na.rm = T) %>%
  rename(ID = Group.1)

## literature wood density data

genus_literature_wd_2 <- aggregate(literature_wd[, c("wd_g_cm3", "se_wd_g_cm3")],
                                   by = list(literature_wd$genus),
                                   FUN = mean, na.rm = T) %>%
  rename(genus = Group.1)


unique_genus_literature_wd_2 <- merge(literature_wd[, c("ID", "genus")],
                                      genus_literature_wd_2, by = "genus", all.x = T) %>%
  dplyr::select(-genus)

unique_genus_literature_wd_2 <- aggregate(unique_genus_literature_wd_2[, c("wd_g_cm3", "se_wd_g_cm3")],
                                          by = list(unique_genus_literature_wd_2$ID),
                                          FUN = mean, na.rm = T) %>%
  rename(ID = Group.1)

write_csv(unique_genus_literature_wd_2, "outputs/id_wood_density_gapfilled.csv")


#### COMPLETE DATASET ---------------------------------------------------------- ####

## add wood density

wd_gbm.data_1 <- merge(growth_dbh_dataset, 
                       unique_measured_wd, 
                       by = "ID", 
                       all.x = T)

## complete with literature wood density data

wd_gbm.data_2 <- merge(wd_gbm.data_1, unique_literature_wd,
                       by = "ID", all.x = T)
head(wd_gbm.data_2)

wd_gbm.data_3 <- combineData(wd_gbm.data_2, variablesToCombine = c("wd_g_cm3"))
summary(wd_gbm.data_3)

wd_gbm.data_3 %>%
  filter(is.na(wd_g_cm3)) %>%
  pull(ID) %>%
  unique() %>%
  length()

wd_gbm.data_4 <- merge(wd_gbm.data_3, unique_genus_literature_wd_2,
                       by = "ID", all.x = T)
head(wd_gbm.data_4)

wd_gbm.data_5 <- combineData(wd_gbm.data_4, variablesToCombine = c("wd_g_cm3", "se_wd_g_cm3"))
summary(wd_gbm.data_5)

unique(growth_dbh_dataset$date)
# head(growth_dbh_dataset)
# growth_dbh_dataset %>% filter(date == "2025-12-15")%>% filter(plot == "TFE") %>% pull(ID) %>% unique() %>%  length()
# growth_dbh_dataset %>% filter(date == "2025-12-15") %>% filter(plot == "TFE") %>% pull(ID) %>%  length()

## gap fill with mean wd

wd_gbm.data_5$gf_wd_g_cm3.x <- wd_gbm.data_5$wd_g_cm3
wd_gbm.data_5$gf_wd_g_cm3.y <- mean(wd_gbm.data_5$wd_g_cm3, na.rm = T)

wd_gbm.data_5$gf_se_wd_g_cm3.x <- wd_gbm.data_5$se_wd_g_cm3
wd_gbm.data_5$gf_se_wd_g_cm3.y <- mean(wd_gbm.data_5$se_wd_g_cm3, na.rm = T)

wd_gbm.data_6 <- combineData(wd_gbm.data_5, variablesToCombine = c("gf_wd_g_cm3", "gf_se_wd_g_cm3"))

summary(wd_gbm.data_6)

## upper and lower CI wd

wd_gbm.data_6 <- wd_gbm.data_6 %>%
  mutate(upper_95ci_gf_wd_g_cm3 = gf_wd_g_cm3 + (1.96 * gf_se_wd_g_cm3),
         lower_95ci_gf_wd_g_cm3 = gf_wd_g_cm3 - (1.96 * gf_se_wd_g_cm3))


#### CALCULATE INDIVIDUAL BIOMASS ---------------------------------------------- ####

wd_gbm.data_6$height_m <- caxiuana_height.control(wd_gbm.data_6$estimated_dbh_cm)

wd_gbm.data_6$biomass_kg <- biomass.control.2018(wd = wd_gbm.data_6$gf_wd_g_cm3, 
                                                 D = wd_gbm.data_6$estimated_dbh_cm,
                                                 H = wd_gbm.data_6$height_m)


wd_gbm.data_6$upper_95ci_biomass_kg <- biomass.control.2018(wd = wd_gbm.data_6$upper_95ci_gf_wd_g_cm3, 
                                                            D = wd_gbm.data_6$estimated_dbh_cm,
                                                            H = wd_gbm.data_6$height_m)

wd_gbm.data_6$lower_95ci_biomass_kg <- biomass.control.2018(wd = wd_gbm.data_6$lower_95ci_gf_wd_g_cm3, 
                                                            D = wd_gbm.data_6$estimated_dbh_cm,
                                                            H = wd_gbm.data_6$height_m)

wd_gbm.data_6 <- wd_gbm.data_6 %>%
  group_by(ID) %>%
  mutate(size_class = ifelse(mean(estimated_dbh_cm, na.rm = T) > 30, "emergent", "non-emergent"))  %>%  # more than 30m height
  ungroup() %>% 
  arrange(ID, date)

### save individual data ####

write_csv(wd_gbm.data_6, "data_processed/individual_seasonal_biomass_wc_2000_2026.csv")
# write_csv(wd_gbm.data_6, "data_processed/individual_annual_biomass_wc_2000_2023_census.csv")
write_csv(wd_gbm.data_6, paste0(data.path, "data_processed/biomass/individual_seasonal_biomass_wc_2000_2026.csv"))


### LARGE TREE PLOTTING -------------------------------------------------------- ####

big_trees <- wd_gbm.data_6 %>%
  filter(estimated_dbh_cm > 30) %>%
  pull(ID) %>%
  unique()

# wd_gbm.data_6 %>% filter(plot == "TFE") %>% filter(date == "2025-07-15") %>% pull(biomass_kg) %>% na.omit() %>% length()
# wd_gbm.data_6 %>% filter(plot == "TFE") %>% filter(date == "2026-01-15") %>% pull(ID) %>% na.omit() %>% unique() %>% length()
# 
# wd_gbm.data_6 %>% filter(plot == "TFE") %>% filter(date == "2026-03-15") %>% pull(biomass_kg) %>% na.omit() %>% length()

# error is something int eh biomass calculation, 2025-01 gots duplicated

wd_gbm.data_6 %>% 
  dplyr::filter(ID == "TFE_74") %>% tail()

for(tree in big_trees){
  print(tree)
  id_dbh_growth_raw <- wd_gbm.data_6 %>%
    filter(ID == tree)
  
  p <- ggplot(id_dbh_growth_raw,
              aes(x = year,
                  y = biomass_kg)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$ID)
  plot(p)
  
  png(paste0("outputs/plots/individual_trees/biomass/large_tree_", tree, ".png"))
  plot(p)
  dev.off()
}


id_biomass.plot <- ggplot(wd_gbm.data_6, 
                       aes(y = biomass_kg, 
                           x = date,
                           group = plot,
                           # shape = phase,
                           color = ID)) +
  geom_line(alpha = 0.3) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "gam", se = F) +
  theme_minimal() + theme(legend.position = "bottom", legend.title = element_blank()) + 
  # scale_color_manual(values = c(color_control, color_tfe)) +
  # scale_fill_manual(values = c(color_control, color_tfe)) +
  # ylim(140, 500) +
  ylab("Biomass (kg)") + xlab("") + theme(legend.position = "none")
id_biomass.plot

plotly::ggplotly(id_biomass.plot)

#### PLOT LEVEL DATA AGGREGATION ----------------------------------------------- ####

# id_with_problems <- c("Control_22", )

sum_variables <- c("biomass_kg", "lower_95ci_biomass_kg", "upper_95ci_biomass_kg")
mean_variables <- c("biomass_kg", "estimated_dbh_cm", "wd_g_cm3", "height_m")

wd_gbm.data_6$plot_date <- paste0(wd_gbm.data_6$plot, "/", wd_gbm.data_6$date)

sum_plot_wd_gbm.data <- aggregate(wd_gbm.data_6[, sum_variables], 
                                  by = list(wd_gbm.data_6$plot_date), 
                                  FUN = sum, na.rm = T) %>%
  rename(plot_date = Group.1)
tail(sum_plot_wd_gbm.data)

mean_plot_wd_gbm.data <- aggregate(wd_gbm.data_6[, mean_variables], 
                                   by = list(wd_gbm.data_6$plot_date), 
                                   FUN = mean, na.rm = T) %>%
  rename(plot_date = Group.1)

names(mean_plot_wd_gbm.data)[c(-1)] <- paste0("mean_", names(mean_plot_wd_gbm.data)[-1])

head(mean_plot_wd_gbm.data)

se_plot_wd_gbm.data <- aggregate(wd_gbm.data_6[, mean_variables], 
                                 by = list(wd_gbm.data_6$plot_date), 
                                 FUN = std.error) %>%
  rename(plot_date = Group.1)

names(se_plot_wd_gbm.data)[c(-1)] <- paste0("se_", names(se_plot_wd_gbm.data)[-1])
head(se_plot_wd_gbm.data)


### merge all data ####

plot_wd_gbm_1.data <- bind_cols(sum_plot_wd_gbm.data, mean_plot_wd_gbm.data[, -1], se_plot_wd_gbm.data[, -1])
head(plot_wd_gbm_1.data)

# Divide per 1000 to calculate biomass in Mg and divide by 2 to report results in carobn (substrancting the water component)
# calculate mortality rate

plot_wd_gbm.data <- plot_wd_gbm_1.data %>%
  mutate(
    plot = str_split_fixed(plot_date, "/", 2)[, 1],
    date = as_date(str_split_fixed(plot_date, "/", 2)[, 2]),
    
    # plot area
    plot_area_ha = ifelse(plot == "Control", control_m2/10000, tfe_m2/10000),
    
    # biomass per area, divide by 2 to get carbon
    carbon_biomass_MgC_ha = ((biomass_kg/1000)/plot_area_ha)/2,
    # CI
    lower_95ci_carbon_biomass_MgC_ha = ((lower_95ci_biomass_kg/1000)/plot_area_ha)/2,
    upper_95ci_carbon_biomass_MgC_ha = ((upper_95ci_biomass_kg/1000)/plot_area_ha)/2,
    
  ) %>%
  dplyr::select(plot, date, everything(), -plot_date)

head(plot_wd_gbm.data)


### save data ####

write_csv(plot_wd_gbm.data, "data_processed/plot_seasonal_biomass_pablo_2002_2026.csv")

write_csv(plot_wd_gbm.data, paste0(data.path, "data_processed/biomass/plot_seasonal_biomass_2002_2026.csv"))
# write_csv(plot_wd_gbm.data, paste0(data.path, "biomass/plot_annual_biomass_pablo_2002_2023_census.csv")


#### PLOT BIOMASS -------------------------------------------------------------- ####

biomass.plot <- ggplot(plot_wd_gbm.data, 
                       aes(y = carbon_biomass_MgC_ha, 
                           x = date,
                           group = plot,
                           # shape = phase,
                           color = plot)) +
  geom_ribbon(aes(ymin = lower_95ci_carbon_biomass_MgC_ha, ymax = upper_95ci_carbon_biomass_MgC_ha, fill = plot, color = NULL), alpha = 0.2) + 
  geom_line(alpha = 0.3) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "gam", se = F) +
  theme_minimal() + theme(legend.position = "bottom", legend.title = element_blank()) + 
  scale_color_manual(values = c(color_control, color_tfe)) +
  scale_fill_manual(values = c(color_control, color_tfe)) +
  # ylim(140, 500) +
  ylab("Biomass (Mg C/ha)") + xlab("")
biomass.plot

plotly::ggplotly(biomass.plot)

pdf("outputs/plots/seasonal_biomass_time_series.pdf", width = w * 2, height = h * 3)
biomass.plot
dev.off()
