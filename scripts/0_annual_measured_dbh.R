#### MEASURED DBH 2000-2022 #########################################################

## Pablo Sanchez Martinez
## 09/2023

source("initialization.R")

# Specify the path to your Excel file
dbh_annual.data <- read_csv(paste0(data.path, "data/caxuana_biomass/2000-2022/Census_2000_2022.csv")) %>%
  mutate(ID = str_replace(uniqueid, " ", "_"),
         plot = str_split_fixed(uniqueid, " ", n = 2)[, 1],
         measured_dbh_cm = dbh,
         year = round(year, 0)) %>%
  dplyr::select(ID, plot, year, measured_dbh_cm)
  # # filter(ID == "Control_100") %>%
  # pivot_wider(   # Select columns that start with "growth_"
  #   id_cols = c(ID, plot),
  #   names_from = "year",                 # New column to hold the year
  #   values_from = "measured_dbh_cm",               # New column to hold the growth values
  #   names_prefix = "measured_dbh_",
  #   values_fn = mean  # or values_fn = list, max, first, etc.
  # )

dbh_annual.data <- aggregate(dbh_annual.data[, 4], by = list("ID" = dbh_annual.data$ID,
                                                               "plot" = dbh_annual.data$plot,
                                                               "year" = dbh_annual.data$year), 
                                    FUN = mean) %>%
  arrange(ID, year)

length(unique(dbh_annual.data$ID))

dbh_annual.data %>%
  filter(ID == "Control_301")

head(dbh_annual.data)
View(dbh_annual.data)
write_csv(dbh_annual.data, "outputs/annual_measured_dbh_2000_2022.csv")
