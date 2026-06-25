#### GROWTH PROCESSING #########################################################

## Pablo Sanchez Martinez
## 09/2023

source("initialization.R")

#### CONTROL #######################################################################

#### READ DATA ----------------------------------------------------------------- ####

# Specify the path to your Excel file
# file_path <- paste0(data.path, "data/caxuana_biomass/2024-on/last_version/BIOMASSA.xlsx")
# file_path <- paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_control_updated_version.xlsx")
file_path <- paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_control_2002-2026.xlsx")

# List all sheet names
sheet_names <- excel_sheets(file_path)
sheet_names <- sheet_names[str_detect(sheet_names, "PA")]

combined_data <- data.frame()

## unify all years growth data

for(i in 1:length(sheet_names)){
  
  sht <- sheet_names[i]
  
  print(sht)
  
  sheet_data <- read_excel(file_path, sheet = sht) %>%
    mutate(tree_number = str_remove_all(tree_number, "\\( E \\)")) %>%
    mutate(tree_number = str_remove_all(tree_number, "\\(E\\)")) %>%
    mutate(tree_number = str_remove_all(tree_number, "E")) %>%
    mutate(tree_number = str_remove_all(tree_number, " ")) %>%
    mutate(tree_number = str_replace_all(tree_number, "A", ".1")) %>%
    mutate(tree_number = str_replace_all(tree_number, "B", ".2")) %>%
    mutate(tree_number = str_replace_all(tree_number, "C", ".3")) %>%
    mutate(tree_number = str_replace_all(tree_number, "D", ".4")) %>%
    mutate(tree_number = as.character(as.numeric(tree_number))) %>%
    dplyr::select(contains(c("tree_number", "growth"))) %>%
    dplyr::select(!contains(c("mm"))) %>%
    filter(!is.na(tree_number)) %>%
    pivot_longer(
      cols = starts_with("growth_"),    # Select columns that start with "growth_"
      names_to = "date",                 # New column to hold the year
      values_to = "growth_cm"               # New column to hold the growth values
    ) %>%
    mutate(date = str_remove_all(date, c("growth_"))) %>%
    mutate(date = ymd(paste0(str_remove_all(date, "_cm"), "15")))
  tail(sheet_data)
  
  combined_data <- bind_rows(combined_data, sheet_data)
  
}

combined_data <- combined_data %>%
  arrange(tree_number, date) %>% 
  filter(date >= "2024-11-01")

tail(combined_data)

#### FILTERING ----------------------------------------------------------------- ####

out_of_plot <- c("39.2", "39.3", "49.1", "50", "51", "52", "53", "54", "140", "141", "234", "235", "238", 
                 "442", "443", "444", "445", "446", "447", "448", "449", "450")


#### ALGORITHM TO CALCULATE DBH ------------------------------------------------ ####

## first year dbh (pre roof removal, dec. 2024)

## PA

dbh_2024_data <- read_excel(file_path, 
                            sheet = "PA_2024") %>%
  dplyr::select(contains(c("tree_number", "CAP_12_m"))) %>%
  mutate(tree_number = str_remove_all(tree_number, "\\( E \\)")) %>%
  mutate(tree_number = str_remove_all(tree_number, "\\(E\\)")) %>%
  mutate(tree_number = str_remove_all(tree_number, "E")) %>%
  mutate(tree_number = str_remove_all(tree_number, " ")) %>%
  mutate(tree_number = str_replace_all(tree_number, "A", ".1")) %>%
  mutate(tree_number = str_replace_all(tree_number, "B", ".2")) %>%
  mutate(tree_number = str_replace_all(tree_number, "C", ".3")) %>%
  mutate(tree_number = str_replace_all(tree_number, "D", ".4")) %>%
  mutate(tree_number = as.character(as.numeric(tree_number))) %>%
  mutate(dbh_2024_cm = (CAP_12_m/pi) * 100) %>% # it was actually measured in meters
  filter(!is.na(tree_number)) %>%
  pivot_longer(
    cols = "dbh_2024_cm",    # Select columns "
    names_to = "date",                 # New column to hold the year
    values_to = "dbh_cm"               # New column to hold the growth values
  ) %>%
  mutate(date = str_remove_all(date, c("dbh_"))) %>%
  mutate(date = ymd(paste0(str_remove_all(date, "_cm"), "01-15")))

tail(dbh_2024_data)


## combine with growth data

dbh_growth_raw <- merge(combined_data, dbh_2024_data, by = c("tree_number", "date"), all = T) %>%
  mutate(year = year(date),
         growth_cm = abs(growth_cm)) %>%
  arrange(tree_number, date) %>%
  filter(!tree_number %in% out_of_plot)

## separate non recruits from recruits

not_recruits <- dbh_growth_raw %>%
  filter(!str_detect(tree_number, "\\.")) %>%
  pull(tree_number)

recruits <- dbh_growth_raw %>%
  filter(str_detect(tree_number, "\\.")) %>%
  pull(tree_number)

### not recruits

## table to save tree info
all_tree_info <- data.frame()

## dbh growth data processed
dbh_growth_processed <- data.frame()

for(tree in unique(not_recruits)){
  
  print(tree)
  
  id_dbh_growth_raw <- dbh_growth_raw %>%
    filter(tree_number == tree)
  
  id_dbh_growth_raw$growth_cm[which(id_dbh_growth_raw$growth_cm == 0)] <- NA
  
  # last date with growth
  
  if(all(is.na(id_dbh_growth_raw$growth_cm))){
    last_date <- "2024-12-15"
  } else{
    last_date <- id_dbh_growth_raw %>%
      filter(!is.na(growth_cm)) %>%
      filter(growth_cm != 0) %>%
      pull(date) %>%
      max(na.rm = T)
  }
  
  tree_info <- data.frame("tree_number" = tree,
                          "first_date" = min(id_dbh_growth_raw$date),
                          "last_date" = as_date(last_date),
                          "mean_dbh_cm" = mean(as.numeric(id_dbh_growth_raw$dbh_cm), na.rm = T),
                          "mean_growth_cm" = mean(as.numeric(id_dbh_growth_raw$growth_cm), na.rm = T))
  tree_info
  
  all_tree_info <- bind_rows(all_tree_info, tree_info)
  
  id_dbh_growth_raw <- id_dbh_growth_raw %>%
    filter(date <= last_date)
  
  id_dbh_growth_raw$order <- 1:length(id_dbh_growth_raw$tree_number)
  id_dbh_growth_raw$estimated_growth_cm <- NA
  
  id_dbh_growth_raw$growth_cm[is.na(id_dbh_growth_raw$growth_cm)] <- 0
  
  if(length(id_dbh_growth_raw$order) > 1){
    for(i in 2:length(id_dbh_growth_raw$order)){
      
      
      last_growth_measure <- id_dbh_growth_raw %>%
        filter(order < i)
      
      if(!all(is.na(last_growth_measure$growth_cm))){
        
        last_growth_measure <- last_growth_measure %>%
          filter(!is.na(growth_cm)) %>%
          filter(order == max(order)) %>%
          pull(growth_cm)
      } else {
        last_growth_measure <- NA
      }
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] < as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.25, na.rm = T)),
                                                                                       ((id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - 0) / pi ),
                                                                                       ((id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - last_growth_measure) / pi ))
      
      # id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "growth_cm"]
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]), 
                                                                          # if there is growth data, calculate dbh from growth
                                                                          id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"] + 
                                                                            ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] ) ),
                                                                          # otherwise, maintain dbh from previous measurement
                                                                          id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"])
      
      # dbh calculation
      # 
      # id_dbh_growth_raw[id_dbh_growth_raw$order == i, "dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]), 
      #                                                                     # if there is growth data, calculaate dbh from growth
      #                                                                     id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"] + ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "growth_cm"]) /pi),
      #                                                                     # otherwise, maintain dbh from previous measurement
      #                                                                     id_dbh_growth_raw[id_dbh_growth_raw$order == i-1, "dbh_cm"])
      # 
    }
  }
  
  dbh_growth_processed <- bind_rows(dbh_growth_processed, id_dbh_growth_raw)
  
}
View(all_tree_info)

### recruits

## table to save tree info
recruits_all_tree_info <- data.frame()

## dbh growth data processed
recruits_dbh_growth_processed <- data.frame()

for(tree in unique(recruits)){
  # tree <- "497.1"
  print(tree)
  
  id_dbh_growth_raw <- dbh_growth_raw %>%
    filter(tree_number == tree)
  
  id_dbh_growth_raw$growth_cm[which(id_dbh_growth_raw$growth_cm == 0)] <- NA
  
  # first date with growth
  
  first_date <- id_dbh_growth_raw %>%
    # filter(!is.na(growth_cm)) %>%
    pull(date) %>%
    min(na.rm = T)
  
  # last date with growth
  
  last_date <- id_dbh_growth_raw %>%
    # filter(!is.na(growth_cm)) %>%
    # filter(growth_cm != 0) %>%
    pull(date) %>%
    max(na.rm = T)
  
  id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "dbh_cm"] <- 10
  
  # if first measurement growth is NA, set to zero (reference)
  if(is.na(id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "growth_cm"])){
    id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "growth_cm"] <- 0
  }
  
  # save tree information
  tree_info <- data.frame("tree_number" = tree,
                          "first_date" = as_date(first_date),
                          "last_date" = as_date(last_date),
                          "mean_dbh_cm" = mean(as.numeric(id_dbh_growth_raw$dbh_cm), na.rm = T),
                          "mean_growth_cm" = mean(as.numeric(id_dbh_growth_raw$growth_cm), na.rm = T))
  tree_info
  
  recruits_all_tree_info <- bind_rows(recruits_all_tree_info, tree_info)
  
  id_dbh_growth_raw <- id_dbh_growth_raw %>%
    filter(date <= last_date) %>%
    filter(date >= first_date)
  
  # id_dbh_growth_raw$growth_cm[is.na(id_dbh_growth_raw$growth_cm)] <- 0
  
  id_dbh_growth_raw$order <- 1:length(id_dbh_growth_raw$tree_number)
  id_dbh_growth_raw$estimated_growth_cm <- NA
  
  if(length(id_dbh_growth_raw$order) > 1){
    for(i in 2:length(id_dbh_growth_raw$order)){
      # i <- 73
      # dbh calculation
      
      last_growth_measure <- id_dbh_growth_raw %>%
        filter(order < i)
      
      if(!all(is.na(last_growth_measure$growth_cm))){
        
        last_growth_measure <- last_growth_measure %>%
          filter(!is.na(growth_cm)) %>%
          filter(order == max(order)) %>%
          pull(growth_cm)
      } else {
        last_growth_measure <- NA
      }
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] < as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.25, na.rm = T)),
                                                                                       ((id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - 0) / pi ),
                                                                                       ((id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - last_growth_measure) / pi ))
      
      # id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "growth_cm"]
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]), 
                                                                          # if there is growth data, calculate dbh from growth
                                                                          id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"] + 
                                                                            ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] ) ),
                                                                          # otherwise, maintain dbh from previous measurement
                                                                          id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"])
      
    }
  }
  
  recruits_dbh_growth_processed <- bind_rows(recruits_dbh_growth_processed, id_dbh_growth_raw)
  
  # p <- ggplot(id_dbh_growth_raw, 
  #        aes(x = date, 
  #            y = dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
  # plot(p)
}
View(recruits_all_tree_info)
View(recruits_dbh_growth_processed)

### combine non-recruits and recruits

dbh_growth_processed_all <- bind_rows(dbh_growth_processed, recruits_dbh_growth_processed) %>%
  arrange(tree_number, date) %>%
  mutate(ID = paste0("Control_", tree_number),
         plot = "Control",
         raw_growth_circumpherence_cm = growth_cm) %>%
  dplyr::select(ID, plot, date, year, dbh_cm, raw_growth_circumpherence_cm, estimated_growth_cm)


#### SAVE ---------------------------------------------------------------------- ####

write_csv(dbh_growth_processed_all, paste0(data.path, "data_processed/biomass/seasonal/control_seasonal_growth_dbh_2024_on.csv"))

#### PLOTS AND CHECKS ---------------------------------------------------------- ####

# all trees

dbh_growth_processed_all <- dbh_growth_processed %>%
  mutate(year = year(date)) %>%
  dplyr::select(-date) 

id_annual_dbh_growth_processed <- aggregate(dbh_growth_processed_all[, c(1, 3, 4)], 
                                            by = list("ID" = dbh_growth_processed_all$ID,
                                                      "year" = dbh_growth_processed_all$year), 
                                            FUN = max, na.rm = F)

plot_dbh_growth_processed <- aggregate(id_annual_dbh_growth_processed[, c(2, -2)], 
                                       by = list("year" = id_annual_dbh_growth_processed$year), 
                                       FUN = sum, na.rm = T)


# non-recruits

dbh_growth_processed_non_recruits <- dbh_growth_processed %>%
  mutate(year = year(date)) %>%
  dplyr::select(-date)  %>%
  filter(!str_detect(tree_number, "\\."))

non_recruits_id_annual_dbh_growth_processed <- aggregate(dbh_growth_processed_non_recruits[, c(-1, -4, -5)], 
                                                         by = list("tree_number" = dbh_growth_processed_non_recruits$tree_number,
                                                                   "year" = dbh_growth_processed_non_recruits$year), 
                                                         FUN = max, na.rm = F)

non_recruits_plot_dbh_growth_processed <- aggregate(non_recruits_id_annual_dbh_growth_processed[, c(-1, -2)], 
                                                    by = list("year" = non_recruits_id_annual_dbh_growth_processed$year), 
                                                    FUN = sum, na.rm = T)

# recruits

dbh_growth_processed_recruits <- dbh_growth_processed %>%
  mutate(year = year(date)) %>%
  dplyr::select(-date) %>%
  filter(str_detect(tree_number, "\\."))

recruits_id_annual_dbh_growth_processed <- aggregate(dbh_growth_processed_recruits[, c(-1, -4, -5)], 
                                                     by = list("tree_number" = dbh_growth_processed_recruits$tree_number,
                                                               "year" = dbh_growth_processed_recruits$year), 
                                                     FUN = max, na.rm = F)

recruits_plot_dbh_growth_processed <- aggregate(recruits_id_annual_dbh_growth_processed[, c(-1, -2)], 
                                                by = list("year" = recruits_id_annual_dbh_growth_processed$year), 
                                                FUN = sum, na.rm = T)

## plots

all_plot <- ggplot(plot_dbh_growth_processed, 
                   aes(x = year, 
                       y = dbh_cm)) + geom_line() + geom_point()
all_plot

non_recruit_plot <- ggplot(non_recruits_plot_dbh_growth_processed, 
                           aes(x = year, 
                               y = dbh_cm)) + geom_line() + geom_point()
non_recruit_plot

recruit_plot <- ggplot(recruits_plot_dbh_growth_processed, 
                       aes(x = year, 
                           y = dbh_cm)) + geom_line() + geom_point()
recruit_plot

## comparison with annual data previously processed

# initial_all_tree_info <- all_tree_info %>%
#   filter(str_detect(tree_number, "."))


# compare with previous calculations

prev_data <- read.csv(paste0(root.dir, "data_processed/biomass/individual_annual_biomass_wc_2000_2023.csv")) %>%
  filter(plot == "TFE") %>%
  mutate(tree_number = parse_number(ID)) %>%
  dplyr::select(tree_number, year, dbh_cm) %>%
  mutate(tree_number_year = paste0(tree_number, "_", year))

## individuals 

big_trees <- dbh_growth_processed %>%
  # filter(dbh_cm > 30) %>%
  filter(str_detect(tree_number, "\\.")) %>%
  pull(tree_number) %>%
  unique()

for(tree in big_trees){
  print(tree)
  id_dbh_growth_raw <- id_annual_dbh_growth_processed %>%
    filter(tree_number == tree)
  
  prev_id_dbh_growth_raw <- prev_data %>%
    filter(tree_number == tree)
  
  p <- ggplot(id_dbh_growth_raw,
              aes(x = year,
                  y = dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
  
  prev <- ggplot(prev_id_dbh_growth_raw,
                 aes(x = year,
                     y = dbh_cm)) + geom_line() + geom_point() + ggtitle("previous")
  
  pl <- ggarrange(p, prev, nrow = 2, ncol = 1)
  plot(pl)
  
}


## plot

prev_data_plot <- aggregate(prev_data[, "dbh_cm"],
                            by = list("year" = prev_data$year),
                            FUN = sum, na.rm = T)

non_recruit_prev_data <- prev_data %>%
  filter(!str_detect(tree_number, "\\."))

non_recruit_prev_data_plot <- aggregate(non_recruit_prev_data[, "dbh_cm"],
                                        by = list("year" = non_recruit_prev_data$year),
                                        FUN = sum, na.rm = T)

recruit_prev_data <- prev_data %>%
  filter(str_detect(tree_number, "\\."))

recruit_prev_data_plot <- aggregate(recruit_prev_data[, "dbh_cm"],
                                    by = list("year" = recruit_prev_data$year),
                                    FUN = sum, na.rm = T)


prev_all_plot <- ggplot(prev_data_plot,
                        aes(x = year,
                            y = x)) + geom_line() + geom_point()
prev_all_plot
ggarrange(all_plot, prev_all_plot, nrow = 2, ncol = 1)

prev_non_recruit_plot <- ggplot(non_recruit_prev_data_plot,
                                aes(x = year,
                                    y = x)) + geom_line() + geom_point()
prev_non_recruit_plot
ggarrange(non_recruit_plot, prev_non_recruit_plot, nrow = 2, ncol = 1)

prev_recruit_plot <- ggplot(recruit_prev_data_plot,
                            aes(x = year,
                                y = x)) + geom_line() + geom_point()
prev_recruit_plot
ggarrange(recruit_plot, prev_recruit_plot, nrow = 2, ncol = 1)


## new non recruits with previous recruits
names(recruit_prev_data)
recruit_prev_data$tree_number <- as.character(recruit_prev_data$tree_number)

a <- bind_rows(recruit_prev_data, non_recruits_id_annual_dbh_growth_processed[, -3])

aplot <- aggregate(a[, "dbh_cm"],
                   by = list("year" = a$year),
                   FUN = sum, na.rm = T)


ggplot(aplot,
       aes(x = year,
           y = x)) + geom_line() + geom_point()



#### TFE #######################################################################
#### READ DATA ----------------------------------------------------------------- ####

# Specify the path to your Excel file
file_path <- paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_control_2024_10_23_v2.xlsx")

# List all sheet names
sheet_names <- excel_sheets(file_path)[-1]

combined_data <- data.frame()

## unify all years growth data

for(i in 1:length(sheet_names)){
  
  sht <- sheet_names[i]
  
  print(sht)
  
  sheet_data <- read_excel(file_path, sheet = sht) %>%
    mutate(tree_number = str_remove_all(tree_number, "\\( E \\)")) %>%
    mutate(tree_number = str_remove_all(tree_number, "\\(E\\)")) %>%
    mutate(tree_number = str_remove_all(tree_number, "E")) %>%
    mutate(tree_number = str_remove_all(tree_number, " ")) %>%
    mutate(tree_number = str_replace_all(tree_number, "A", ".1")) %>%
    mutate(tree_number = str_replace_all(tree_number, "B", ".2")) %>%
    mutate(tree_number = str_replace_all(tree_number, "C", ".3")) %>%
    mutate(tree_number = str_replace_all(tree_number, "D", ".4")) %>%
    mutate(tree_number = as.character(as.numeric(tree_number))) %>%
    dplyr::select(contains(c("tree_number", "growth"))) %>%
    dplyr::select(!contains(c("mm"))) %>%
    filter(!is.na(tree_number)) %>%
    pivot_longer(
      cols = starts_with("growth_"),    # Select columns that start with "growth_"
      names_to = "date",                 # New column to hold the year
      values_to = "growth_cm"               # New column to hold the growth values
    ) %>%
    mutate(date = str_remove_all(date, c("growth_"))) %>%
    mutate(date = ymd(paste0(str_remove_all(date, "_cm"), "15")))
  tail(sheet_data)
  
  combined_data <- bind_rows(combined_data, sheet_data)
  
}

combined_data <- combined_data %>%
  arrange(tree_number, date)


#### FILTERING ----------------------------------------------------------------- ####

out_of_plot <- c("39.2", "39.3", "49", "49.1", "50", "51", "52", "53", "54", "71.1",
                 "140", "141", "234", "235", "238", "442", "443", "444", "445", "446", "447", "448", "449", "450")


#### ALGORITHM TO CALCULATE DBH ------------------------------------------------ ####

## first year dbh

dbh_2024_data <- read_excel(file_path, sheet = "PA_2005") %>%
  mutate(tree_number = str_remove_all(tree_number, "\\( E \\)")) %>%
  mutate(tree_number = str_remove_all(tree_number, "\\(E\\)")) %>%
  mutate(tree_number = str_remove_all(tree_number, "E")) %>%
  mutate(tree_number = str_remove_all(tree_number, " ")) %>%
  mutate(tree_number = str_replace_all(tree_number, "A", ".1")) %>%
  mutate(tree_number = str_replace_all(tree_number, "B", ".2")) %>%
  mutate(tree_number = str_replace_all(tree_number, "C", ".3")) %>%
  mutate(tree_number = str_replace_all(tree_number, "D", ".4")) %>%
  mutate(tree_number = as.character(as.numeric(tree_number))) %>%
  dplyr::select(contains(c("tree_number", "dbh_2002_cm"))) %>%
  filter(!is.na(tree_number)) %>%
  pivot_longer(
    cols = "dbh_2002_cm",    # Select columns that start with "growth_"
    names_to = "date",                 # New column to hold the year
    values_to = "dbh_cm"               # New column to hold the growth values
  ) %>%
  mutate(date = str_remove_all(date, c("dbh_"))) %>%
  mutate(date = ymd(paste0(str_remove_all(date, "_cm"), "01-15")))

## combine with growth data

dbh_growth_raw <- merge(combined_data, dbh_2024_data, by = c("tree_number", "date"), all = T) %>%
  mutate(year = year(date)) %>%
  arrange(tree_number, date) %>%
  mutate(dbh_cm = as.numeric(dbh_cm),
         growth_cm = abs(growth_cm)) %>%
  filter(!tree_number %in% out_of_plot)

## separate non recruits from recruits

not_recruits <- dbh_growth_raw %>%
  filter(!str_detect(tree_number, "\\.")) %>%
  pull(tree_number)

recruits <- dbh_growth_raw %>%
  filter(str_detect(tree_number, "\\.")) %>%
  pull(tree_number)

### not recruits

## table to save tree info
all_tree_info <- data.frame()

## dbh growth data processed
dbh_growth_processed <- data.frame()

for(tree in unique(not_recruits)){
  # tree <- "80"
  print(tree)
  
  id_dbh_growth_raw <- dbh_growth_raw %>%
    filter(tree_number == tree)
  
  id_dbh_growth_raw$growth_cm[which(id_dbh_growth_raw$growth_cm == 0)] <- NA
  
  # last date with growth
  
  if(all(is.na(id_dbh_growth_raw$growth_cm))){
    last_date <- "2002-01-15"
  } else{
    last_date <- id_dbh_growth_raw %>%
      filter(!is.na(growth_cm)) %>%
      filter(growth_cm != 0) %>%
      pull(date) %>%
      max(na.rm = T)
  }
  
  tree_info <- data.frame("tree_number" = tree,
                          "first_date" = min(id_dbh_growth_raw$date),
                          "last_date" = as_date(last_date),
                          "mean_dbh_cm" = mean(as.numeric(id_dbh_growth_raw$dbh_cm), na.rm = T),
                          "mean_growth_cm" = mean(as.numeric(id_dbh_growth_raw$growth_cm), na.rm = T))
  tree_info
  
  all_tree_info <- bind_rows(all_tree_info, tree_info)
  
  id_dbh_growth_raw <- id_dbh_growth_raw %>%
    filter(date <= last_date)
  
  id_dbh_growth_raw$order <- 1:length(id_dbh_growth_raw$tree_number)
  id_dbh_growth_raw$estimated_growth_cm <- NA
  
  id_dbh_growth_raw$growth_cm[is.na(id_dbh_growth_raw$growth_cm)] <- 0
  
  if(length(id_dbh_growth_raw$order) > 1){
    for(i in 2:length(id_dbh_growth_raw$order)){
      
      
      last_growth_measure <- id_dbh_growth_raw %>%
        filter(order < i)
      
      if(!all(is.na(last_growth_measure$growth_cm))){
        
        last_growth_measure <- last_growth_measure %>%
          filter(!is.na(growth_cm)) %>%
          filter(order == max(order)) %>%
          pull(growth_cm)
      } else {
        last_growth_measure <- NA
      }
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] < as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.25, na.rm = T)),
                                                                                       ((id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - 0) / pi ),
                                                                                       ((id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - last_growth_measure) / pi ))
      
      # id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "growth_cm"]
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]), 
                                                                          # if there is growth data, calculate dbh from growth
                                                                          id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"] + 
                                                                            ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] ) ),
                                                                          # otherwise, maintain dbh from previous measurement
                                                                          id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"])
      
      # dbh calculation
      # 
      # id_dbh_growth_raw[id_dbh_growth_raw$order == i, "dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]), 
      #                                                                     # if there is growth data, calculaate dbh from growth
      #                                                                     id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"] + ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "growth_cm"]) /pi),
      #                                                                     # otherwise, maintain dbh from previous measurement
      #                                                                     id_dbh_growth_raw[id_dbh_growth_raw$order == i-1, "dbh_cm"])
      # 
    }
  }
  
  dbh_growth_processed <- bind_rows(dbh_growth_processed, id_dbh_growth_raw)
  
}
View(all_tree_info)

### recruits

## table to save tree info
recruits_all_tree_info <- data.frame()

## dbh growth data processed
recruits_dbh_growth_processed <- data.frame()

for(tree in unique(recruits)){
  # tree <- "497.1"
  print(tree)
  
  id_dbh_growth_raw <- dbh_growth_raw %>%
    filter(tree_number == tree)
  
  id_dbh_growth_raw$growth_cm[which(id_dbh_growth_raw$growth_cm == 0)] <- NA
  
  # first date with growth
  
  first_date <- id_dbh_growth_raw %>%
    # filter(!is.na(growth_cm)) %>%
    pull(date) %>%
    min(na.rm = T)
  
  # last date with growth
  
  last_date <- id_dbh_growth_raw %>%
    # filter(!is.na(growth_cm)) %>%
    # filter(growth_cm != 0) %>%
    pull(date) %>%
    max(na.rm = T)
  
  id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "dbh_cm"] <- 10
  
  # if first measurement growth is NA, set to zero (reference)
  if(is.na(id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "growth_cm"])){
    id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "growth_cm"] <- 0
  }
  
  # save tree information
  tree_info <- data.frame("tree_number" = tree,
                          "first_date" = as_date(first_date),
                          "last_date" = as_date(last_date),
                          "mean_dbh_cm" = mean(as.numeric(id_dbh_growth_raw$dbh_cm), na.rm = T),
                          "mean_growth_cm" = mean(as.numeric(id_dbh_growth_raw$growth_cm), na.rm = T))
  tree_info
  
  recruits_all_tree_info <- bind_rows(recruits_all_tree_info, tree_info)
  
  id_dbh_growth_raw <- id_dbh_growth_raw %>%
    filter(date <= last_date) %>%
    filter(date >= first_date)
  
  # id_dbh_growth_raw$growth_cm[is.na(id_dbh_growth_raw$growth_cm)] <- 0
  
  id_dbh_growth_raw$order <- 1:length(id_dbh_growth_raw$tree_number)
  id_dbh_growth_raw$estimated_growth_cm <- NA
  
  if(length(id_dbh_growth_raw$order) > 1){
    for(i in 2:length(id_dbh_growth_raw$order)){
      # i <- 73
      # dbh calculation
      
      last_growth_measure <- id_dbh_growth_raw %>%
        filter(order < i)
      
      if(!all(is.na(last_growth_measure$growth_cm))){
        
        last_growth_measure <- last_growth_measure %>%
          filter(!is.na(growth_cm)) %>%
          filter(order == max(order)) %>%
          pull(growth_cm)
      } else {
        last_growth_measure <- NA
      }
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] < as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.25, na.rm = T)),
                                                                                       ((id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - 0) / pi ),
                                                                                       ((id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"] - last_growth_measure) / pi ))
      
      # id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "growth_cm"]
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]), 
                                                                          # if there is growth data, calculate dbh from growth
                                                                          id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"] + 
                                                                            ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] ) ),
                                                                          # otherwise, maintain dbh from previous measurement
                                                                          id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "dbh_cm"])
      
    }
  }
  
  recruits_dbh_growth_processed <- bind_rows(recruits_dbh_growth_processed, id_dbh_growth_raw)
  
  # p <- ggplot(id_dbh_growth_raw, 
  #        aes(x = date, 
  #            y = dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
  # plot(p)
}
View(recruits_all_tree_info)
View(recruits_dbh_growth_processed)

### combine non-recruits and recruits

dbh_growth_processed <- bind_rows(dbh_growth_processed, recruits_dbh_growth_processed) %>%
  arrange(tree_number, date)


#### SAVE ---------------------------------------------------------------------- ####

control_dbh_growth_processed_toSave <- dbh_growth_processed %>%
  mutate(ID = paste0("Control_", tree_number),
         plot = "Control",
         raw_growth_circumpherence_cm = growth_cm) %>%
  dplyr::select(ID, plot, date, year, dbh_cm, raw_growth_circumpherence_cm, estimated_growth_cm)

# write_csv(control_dbh_growth_processed_toSave, paste0(data.path, "data_processed/biomass/seasonal/control_seasonal_growth_dbh_2002_2024.csv"))


#### PLOTS AND CHECKS ---------------------------------------------------------- ####

# all trees

dbh_growth_processed_all <- dbh_growth_processed %>%
  mutate(year = year(date)) %>%
  dplyr::select(-date) 

id_annual_dbh_growth_processed <- aggregate(dbh_growth_processed_all[, c(-1, -4, -5)], 
                                            by = list("tree_number" = dbh_growth_processed_all$tree_number,
                                                      "year" = dbh_growth_processed_all$year), 
                                            FUN = max, na.rm = F)

plot_dbh_growth_processed <- aggregate(id_annual_dbh_growth_processed[, c(-1, -2)], 
                                       by = list("year" = id_annual_dbh_growth_processed$year), 
                                       FUN = sum, na.rm = T)


# non-recruits

dbh_growth_processed_non_recruits <- dbh_growth_processed %>%
  mutate(year = year(date)) %>%
  dplyr::select(-date)  %>%
  filter(!str_detect(tree_number, "\\."))

non_recruits_id_annual_dbh_growth_processed <- aggregate(dbh_growth_processed_non_recruits[, c(-1, -4, -5)], 
                                                         by = list("tree_number" = dbh_growth_processed_non_recruits$tree_number,
                                                                   "year" = dbh_growth_processed_non_recruits$year), 
                                                         FUN = max, na.rm = F)

non_recruits_plot_dbh_growth_processed <- aggregate(non_recruits_id_annual_dbh_growth_processed[, c(-1, -2)], 
                                                    by = list("year" = non_recruits_id_annual_dbh_growth_processed$year), 
                                                    FUN = sum, na.rm = T)

# recruits

dbh_growth_processed_recruits <- dbh_growth_processed %>%
  mutate(year = year(date)) %>%
  dplyr::select(-date) %>%
  filter(str_detect(tree_number, "\\."))

recruits_id_annual_dbh_growth_processed <- aggregate(dbh_growth_processed_recruits[, c(-1, -4, -5)], 
                                                     by = list("tree_number" = dbh_growth_processed_recruits$tree_number,
                                                               "year" = dbh_growth_processed_recruits$year), 
                                                     FUN = max, na.rm = F)

recruits_plot_dbh_growth_processed <- aggregate(recruits_id_annual_dbh_growth_processed[, c(-1, -2)], 
                                                by = list("year" = recruits_id_annual_dbh_growth_processed$year), 
                                                FUN = sum, na.rm = T)

## plots

all_plot <- ggplot(plot_dbh_growth_processed, 
                   aes(x = year, 
                       y = dbh_cm)) + geom_line() + geom_point()
all_plot

non_recruit_plot <- ggplot(non_recruits_plot_dbh_growth_processed, 
                           aes(x = year, 
                               y = dbh_cm)) + geom_line() + geom_point()
non_recruit_plot

recruit_plot <- ggplot(recruits_plot_dbh_growth_processed, 
                       aes(x = year, 
                           y = dbh_cm)) + geom_line() + geom_point()
recruit_plot

## comparison with annual data previously processed

initial_all_tree_info <- all_tree_info %>%
  filter(str_detect(tree_number, "."))


## compare with previous calculations

prev_data <- read.csv(paste0(root.dir, "data_processed/biomass/individual_annual_biomass_wc_2000_2023.csv")) %>%
  filter(plot == "Control") %>%
  mutate(tree_number = parse_number(ID)) %>%
  dplyr::select(tree_number, year, dbh_cm) %>%
  mutate(tree_number_year = paste0(tree_number, "_", year))


## individuals 

big_trees <- dbh_growth_processed %>%
  filter(dbh_cm > 30) %>%
  pull(tree_number) %>%
  unique()

for(tree in big_trees){
  print(tree)
  id_dbh_growth_raw <- id_annual_dbh_growth_processed %>%
    filter(tree_number == tree)
  
  prev_id_dbh_growth_raw <- prev_data %>%
    filter(tree_number == tree)
  
  p <- ggplot(id_dbh_growth_raw,
              aes(x = year,
                  y = dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
  
  prev <- ggplot(prev_id_dbh_growth_raw,
                 aes(x = year,
                     y = dbh_cm)) + geom_line() + geom_point() + ggtitle("previous")
  
  pl <- ggarrange(p, prev, nrow = 2, ncol = 1)
  plot(pl)
  
}



prev_data_plot <- aggregate(prev_data[, "dbh_cm"],
                            by = list("year" = prev_data$year),
                            FUN = sum, na.rm = T)

non_recruit_prev_data <- prev_data %>%
  filter(!str_detect(tree_number, "\\."))

non_recruit_prev_data_plot <- aggregate(non_recruit_prev_data[, "dbh_cm"],
                                        by = list("year" = non_recruit_prev_data$year),
                                        FUN = sum, na.rm = T)

recruit_prev_data <- prev_data %>%
  filter(str_detect(tree_number, "\\."))

recruit_prev_data_plot <- aggregate(recruit_prev_data[, "dbh_cm"],
                                    by = list("year" = recruit_prev_data$year),
                                    FUN = sum, na.rm = T)


prev_all_plot <- ggplot(prev_data_plot,
                        aes(x = year,
                            y = x)) + geom_line() + geom_point()
prev_all_plot
ggarrange(all_plot, prev_all_plot, rnow = 2, ncol = 1)

prev_non_recruit_plot <- ggplot(non_recruit_prev_data_plot,
                                aes(x = year,
                                    y = x)) + geom_line() + geom_point()
prev_non_recruit_plot
ggarrange(non_recruit_plot, prev_non_recruit_plot, rnow = 2, ncol = 1)

prev_recruit_plot <- ggplot(recruit_prev_data_plot,
                            aes(x = year,
                                y = x)) + geom_line() + geom_point()
prev_recruit_plot
ggarrange(recruit_plot, prev_recruit_plot, rnow = 2, ncol = 1)


#### MERGE BOTH PLOTS AND SAVE #################################################

dbh_growth_processed_toSave <- bind_rows(tfe_dbh_growth_processed_toSave, control_dbh_growth_processed_toSave)

write_csv(dbh_growth_processed_toSave, paste0(data.path, "data_processed/biomass/seasonal/seasonal_growth_dbh_2002_2024.csv"))
