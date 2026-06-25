#### GROWTH PROCESSING #########################################################

## Pablo Sanchez Martinez
## 09/2023

source("initialization.R")

manual <- F


#### CONTROL #######################################################################

#### READ DATA ----------------------------------------------------------------- ####

# Specify the path to your Excel file
# file_path <- paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_control_updated_version.xlsx")
file_path <- paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_control_2002-2026.xlsx")


# List all sheet names
sheet_names <- excel_sheets(file_path)[-1]

combined_data <- data.frame()

## unify all years growth data
# i <- 23
for(i in 1:length(sheet_names)){
  
  sht <- sheet_names[i]
  
  yr <- as.character(parse_number(sht))
  
  print(sht)
  
  ## growth
  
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
    dplyr::select(contains(c("tree_number", yr))) %>%
    dplyr::select(!contains(c("mm"))) %>%
    dplyr::select(!contains(c("CN"))) %>%
    filter(!is.na(tree_number)) %>%
    pivot_longer(
      cols = starts_with("growth_"),    # Select columns that start with "growth_"
      names_to = "date",                 # New column to hold the year
      values_to = "growth_cm"               # New column to hold the growth values
    ) %>%
    mutate(date = str_remove_all(date, c("growth_"))) %>%
    mutate(date = ymd(paste0(str_remove_all(date, "_cm"), "15")))

  ## dbh
  
  dbh_sheet_data <- read_excel(file_path, sheet = sht)
  names(dbh_sheet_data) <- tolower(names(dbh_sheet_data))
  
  ## for measured_dbh nomenclature
  
  if(any(str_detect(names(dbh_sheet_data), "measured_dbh_"))){
    dbh_sheet_data <- dbh_sheet_data %>%
      mutate(tree_number = str_remove_all(tree_number, "\\( E \\)")) %>%
      mutate(tree_number = str_remove_all(tree_number, "\\(E\\)")) %>%
      mutate(tree_number = str_remove_all(tree_number, "E")) %>%
      mutate(tree_number = str_remove_all(tree_number, " ")) %>%
      mutate(tree_number = str_replace_all(tree_number, "A", ".1")) %>%
      mutate(tree_number = str_replace_all(tree_number, "B", ".2")) %>%
      mutate(tree_number = str_replace_all(tree_number, "C", ".3")) %>%
      mutate(tree_number = str_replace_all(tree_number, "D", ".4")) %>%
      mutate(tree_number = as.character(as.numeric(tree_number))) %>%
      dplyr::select(contains(c("tree_number", "measured_dbh_"))) %>%
      mutate(across(starts_with("measured_dbh_"), as.numeric)) %>%
      dplyr::select(!contains(c("mm"))) %>%
      filter(!is.na(tree_number)) %>%
      pivot_longer(
        cols = starts_with("measured_dbh_"),    # Select columns that start with "growth_"
        names_to = "date",                 # New column to hold the year
        values_to = "measured_dbh_cm"               # New column to hold the growth values
      ) %>%
      mutate(date = min(sheet_data$date, na.rm = T)) %>% ## add dbh as the first date of the year
      aggregate(measured_dbh_cm ~ tree_number * date, FUN = max, na.rm = T) # to make sure there is no more than one value of dbh per year, as it creates duplicates when estimating biomass later on
    ## add dbh as the first date of the year
    
    ## merge growth and measured dbh
    
    sheet_data <- merge(sheet_data, dbh_sheet_data, by = c("tree_number", "date"), all = T)

  } else{
    
    ## for cap nomen clature
    
    if(any(str_detect(tolower(names(dbh_sheet_data)), "cap"))){
      dbh_sheet_data <- dbh_sheet_data %>%
        mutate(tree_number = str_remove_all(tree_number, "\\( E \\)")) %>%
        mutate(tree_number = str_remove_all(tree_number, "\\(E\\)")) %>%
        mutate(tree_number = str_remove_all(tree_number, "E")) %>%
        mutate(tree_number = str_remove_all(tree_number, " ")) %>%
        mutate(tree_number = str_replace_all(tree_number, "A", ".1")) %>%
        mutate(tree_number = str_replace_all(tree_number, "B", ".2")) %>%
        mutate(tree_number = str_replace_all(tree_number, "C", ".3")) %>%
        mutate(tree_number = str_replace_all(tree_number, "D", ".4")) %>%
        mutate(tree_number = as.character(as.numeric(tree_number))) %>%
        dplyr::select(contains(c("tree_number", "cap_"))) %>%
        mutate(across(starts_with("cap_"), as.numeric)) %>%
        dplyr::select(!contains(c("mm"))) %>%
        filter(!is.na(tree_number)) %>%
        pivot_longer(
          cols = starts_with("cap_"),    # Select columns that start with "growth_"
          names_to = "date",                 # New column to hold the year
          values_to = "measured_dbh_cm"               # New column to hold the growth values
        ) %>%
        mutate(measured_dbh_cm = measured_dbh_cm / pi ) %>% 
        mutate(date = min(sheet_data$date, na.rm = T)) %>% ## add dbh as the first date of the year
        aggregate(measured_dbh_cm ~ tree_number * date, FUN = max, na.rm = T) # to make sure there is no more than one value of dbh per year, as it creates duplicates when estimating biomass later on
        
      ## merge growth and measured dbh
        
        sheet_data <- merge(sheet_data, dbh_sheet_data, by = c("tree_number", "date"), all = T)
    }
    
  }

  combined_data <- bind_rows(combined_data, sheet_data) 
  
}

dbh_growth_raw <- combined_data %>%
  mutate(year = year(date)) %>%
  arrange(tree_number, date) %>%
  mutate(measured_dbh_cm = as.numeric(measured_dbh_cm),
         growth_cm = growth_cm)
  # filter(date < "2024-11-01")
head(dbh_growth_raw)
tail(dbh_growth_raw)

#### FILTERING ----------------------------------------------------------------- ####

# out_of_plot <- c("39.2", "39.3", "49", "49.1", "50", "51", "52", "53", "54", "71.1",
#                  "140", "141", "234", "235", "238", "442", "443", "444", "445", "446", "447", "448", "449", "450")


#### ALGORITHM TO CALCULATE DBH ------------------------------------------------ ####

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
  # tree <- "339"
  print(tree)
  
  ## for each tree
  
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
  
  # make sure that we start in 2002 (no growth data that year, so we'll assume zero as a start
  if(is.na(id_dbh_growth_raw$growth_cm[1])){
    id_dbh_growth_raw$growth_cm[1] <- 0
  }
  
  ## filter data
  
  id_dbh_growth_raw <- id_dbh_growth_raw %>%
    filter(date <= last_date)
  
  id_dbh_growth_raw$order <- 1:length(id_dbh_growth_raw$tree_number)
  id_dbh_growth_raw$estimated_growth_cm <- NA
  id_dbh_growth_raw$estimated_dbh_cm <- id_dbh_growth_raw$measured_dbh_cm
  
  # id_dbh_growth_raw$growth_cm[is.na(id_dbh_growth_raw$growth_cm)] <- 0
  
  ## dbh growth estimation loop
  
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
      
      ## estimated growth
      
      ## manually decide whether it is a new band (large decrease in values)
      
      # if growth missing, skip growth estimation
      if(is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"])){
        
        id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- NA
        
        ## otherwise, evaluate if it is a new band (value much lower than previous)
        
      } else{
        
        ## if growth not zero, evaluate if it's a new band (large decrease in values, either manually or not)
        
        prev.growth <- id_dbh_growth_raw %>% filter(order < i) %>% filter(!is.na(growth_cm)) %>% filter(order == max(order)) %>% pull(growth_cm)
        curr.growth <- id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]
        
        if(manual == T){
          
          ## manually decide new bands if values are smaller than previous one (potential srinkage or new band)
          ## to avoid checking all the data that is smnall decrease, only check those that are larger values (more likely new bands)
          
          if((curr.growth - prev.growth) < -as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.5, na.rm = T))){
            
            cat("month: ", month(as_date(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "date"])), "-",year(as_date(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "date"])),  "\n",
                "prev. value: ",  round(prev.growth, 2), "\n",
                "current value: ", round(curr.growth, 2), "\n",
                "q25 prev. values: ", round(as.numeric(quantile(abs(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"]), 0.25, na.rm = T)), 2), "\n")
            
            # plot
            
            p1 <- ggplot(id_dbh_growth_raw,
                         aes(x = date,
                             y = estimated_growth_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
            
            p2 <- ggplot(id_dbh_growth_raw,
                         aes(x = date,
                             y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
            
            plot(ggarrange(p1, p2, ncol = 1, nrow = 2))
            
            is.newBand <- readline(prompt = paste("Is this value a new band ", i, "? (T/F): "))
            
            id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse(is.newBand == "T",
                                                                                             # new band
                                                                                             ((curr.growth - 0) / pi ),
                                                                                             # old band
                                                                                             ((curr.growth - last_growth_measure) / pi ))
          } else {
            
            ## if values are > 25 quantile, new band very unlikely, so estiamte growth using previous value and current value
            
            id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ((curr.growth - last_growth_measure) / pi )
            
            
          }
        } else {
          
          ## automatic method
          
          id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse((curr.growth - prev.growth) < -abs(as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.5, na.rm = T))),
                                                                                           # new band
                                                                                           ((curr.growth - 0) / pi ),
                                                                                           # old band
                                                                                           ((curr.growth - last_growth_measure) / pi ))
          
        }
      }
      
      ## estimated seasonal dbh from growth
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"]), 
                                                                                    # if there is growth data, calculate dbh from growth
                                                                                    id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "estimated_dbh_cm"] + 
                                                                                      ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] ) ),
                                                                                    # otherwise, maintain dbh from previous measurement
                                                                                    id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "estimated_dbh_cm"])
    }
    
  }
  
  dbh_growth_processed <- bind_rows(dbh_growth_processed, id_dbh_growth_raw)
  
  ## tree info
  
  tree_info <- data.frame("tree_number" = tree,
                          "first_date" = min(id_dbh_growth_raw$date),
                          "last_date" = as_date(last_date),
                          "mean_estimated_dbh_cm" = mean(as.numeric(id_dbh_growth_raw$estimated_dbh_cm), na.rm = T),
                          "mean_growth_cm" = mean(as.numeric(id_dbh_growth_raw$growth_cm), na.rm = T))
  tree_info
  
  all_tree_info <- bind_rows(all_tree_info, tree_info)
  
}

# View(dbh_growth_processed)
length(unique(dbh_growth_processed$tree_number))
# View(all_tree_info)

write_csv(all_tree_info, "outputs/control_non_recruit_tree_info.csv")

### recruits

## table to save tree info
recruits_all_tree_info <- data.frame()

## dbh growth data processed
recruits_dbh_growth_processed <- data.frame()

for(tree in unique(recruits)){
  # tree <- "497.1"
  print(tree)
  
  id_dbh_growth_raw <- dbh_growth_raw %>%
    filter(tree_number == tree) %>% 
    filter(!is.na(date))
  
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
  
  id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "estimated_dbh_cm"] <- 10
  
  # if first measurement growth is NA, set to zero (reference)
  if(is.na(id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "growth_cm"])){
    id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "growth_cm"] <- 0
  }
  
  id_dbh_growth_raw <- id_dbh_growth_raw %>%
    filter(date <= last_date) %>%
    filter(date >= first_date) %>%
    filter(!is.na(growth_cm))
  
  id_dbh_growth_raw$order <- 1:length(id_dbh_growth_raw$tree_number)
  id_dbh_growth_raw$estimated_growth_cm <- NA
  
  ## dbh growth estimation loop
  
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
      
      ## estimated growth
      
      ## manually decide whether it is a new band (large decrease in values)
      
      # if growth missing, skip growth estimation
      if(is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"])){
        
        id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- NA
        
        ## otherwise, evaluate if it is a new band (value much lower than previous)
        
      } else{
        
        ## if growth not zero, evaluate if it's a new band (large decrease in values, either manually or not)
        
        prev.growth <- id_dbh_growth_raw %>% filter(order < i) %>% filter(!is.na(growth_cm)) %>% filter(order == max(order)) %>% pull(growth_cm)
        curr.growth <- id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]
        
        if(manual == T){
          
          ## manually decide new bands if values are smaller than previous one (potential srinkage or new band)
          ## to avoid checking all the data that is smnall decrease, only check those that are larger values (more likely new bands)
          
          if((curr.growth - prev.growth) < -as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.25, na.rm = T))){
            
            cat("month: ", month(as_date(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "date"])), "-",year(as_date(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "date"])),  "\n",
                "prev. value: ",  round(prev.growth, 2), "\n",
                "current value: ", round(curr.growth, 2), "\n",
                "q25 prev. values: ", round(as.numeric(quantile(abs(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"]), 0.25, na.rm = T)), 2), "\n")
            
            # plot
            
            p1 <- ggplot(id_dbh_growth_raw,
                         aes(x = date,
                             y = estimated_growth_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
            
            p2 <- ggplot(id_dbh_growth_raw,
                         aes(x = date,
                             y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
            
            plot(ggarrange(p1, p2, ncol = 1, nrow = 2))
            
            is.newBand <- readline(prompt = paste("Is this value a new band ", i, "? (T/F): "))
            
            id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse(is.newBand == "T",
                                                                                             # new band
                                                                                             ((curr.growth - 0) / pi ),
                                                                                             # old band
                                                                                             ((curr.growth - last_growth_measure) / pi ))
          } else {
            
            ## if values are > 25 quantile, new band very unlikely, so estiamte growth using previous value and current value
            
            id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ((curr.growth - last_growth_measure) / pi )
            
            
          }
        } else {
          
          ## automatic method
          
          
          
          id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse((curr.growth - prev.growth) < -as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.5, na.rm = T)),
                                                                                           # new band
                                                                                           ((curr.growth - 0) / pi ),
                                                                                           # old band
                                                                                           ((curr.growth - prev.growth) / pi ))
          
        }
      }
      
      ## estimated seasonal dbh from growth
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"]), 
                                                                                    # if there is growth data, calculate dbh from growth
                                                                                    id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "estimated_dbh_cm"] + 
                                                                                      ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] ) ),
                                                                                    # otherwise, maintain dbh from previous measurement
                                                                                    id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "estimated_dbh_cm"])
    }
    
  }
  
  recruits_dbh_growth_processed <- bind_rows(recruits_dbh_growth_processed, id_dbh_growth_raw)
  
  # save tree information
  tree_info <- data.frame("tree_number" = tree,
                          "first_date" = as_date(first_date),
                          "last_date" = as_date(last_date),
                          "mean_estimated_dbh_cm" = mean(as.numeric(id_dbh_growth_raw$estimated_dbh_cm), na.rm = T),
                          "mean_growth_cm" = mean(as.numeric(id_dbh_growth_raw$growth_cm), na.rm = T))
  
  recruits_all_tree_info <- bind_rows(recruits_all_tree_info, tree_info)
}

# View(recruits_all_tree_info)
# View(recruits_dbh_growth_processed)

write_csv(recruits_all_tree_info, "outputs/control_recruit_tree_info.csv")

### combine non-recruits and recruits

dbh_growth_processed <- bind_rows(dbh_growth_processed, recruits_dbh_growth_processed) %>%
  arrange(tree_number, date)


#### SAVE ---------------------------------------------------------------------- ####

control_dbh_growth_processed_toSave <- dbh_growth_processed %>%
  mutate(ID = paste0("Control_", tree_number),
         plot = "Control",
         raw_growth_circumpherence_cm = growth_cm) %>%
  dplyr::select(ID, plot, date, year, estimated_dbh_cm, raw_growth_circumpherence_cm, estimated_growth_cm)

write_csv(control_dbh_growth_processed_toSave, paste0(data.path, "data_processed/biomass/seasonal/control_seasonal_growth_dbh_2002_2025.csv"))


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
                       y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle("all")
all_plot

non_recruit_plot <- ggplot(non_recruits_plot_dbh_growth_processed, 
                           aes(x = year, 
                               y = estimated_dbh_cm)) + geom_line() + geom_point()  + ggtitle("non-recruits")
non_recruit_plot

recruit_plot <- ggplot(recruits_plot_dbh_growth_processed, 
                       aes(x = year, 
                           y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle("recruits")
recruit_plot

## comparison with annual data previously processed

initial_all_tree_info <- all_tree_info %>%
  filter(str_detect(tree_number, "."))


## compare with previous calculations

prev_data <- read.csv(paste0(root.dir, "data_processed/biomass/individual_annual_biomass_wc_2000_2023.csv")) %>%
  filter(plot == "Control") %>%
  mutate(tree_number = parse_number(ID)) %>%
  dplyr::select(tree_number, year, estimated_dbh_cm = dbh_cm) %>%
  mutate(tree_number_year = paste0(tree_number, "_", year))


## individuals 

big_trees <- dbh_growth_processed %>%
  filter(estimated_dbh_cm > 30) %>%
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
                  y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
  
  prev <- ggplot(prev_id_dbh_growth_raw,
              aes(x = year,
                  y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle("previous")
  
pl <- ggarrange(p, prev, nrow = 2, ncol = 1)
plot(pl)

pdf(paste0("outputs/plots/individual_trees/control/large_tree_", tree, ".pdf"), width = w * 2, height = h * 2)
plot(pl)
dev.off()
  
}

prev_data_plot <- aggregate(prev_data[, "estimated_dbh_cm"],
                            by = list("year" = prev_data$year),
                            FUN = sum, na.rm = T)

non_recruit_prev_data <- prev_data %>%
  filter(!str_detect(tree_number, "\\."))

non_recruit_prev_data_plot <- aggregate(non_recruit_prev_data[, "estimated_dbh_cm"],
                            by = list("year" = non_recruit_prev_data$year),
                            FUN = sum, na.rm = T)

recruit_prev_data <- prev_data %>%
  filter(str_detect(tree_number, "\\."))

recruit_prev_data_plot <- aggregate(recruit_prev_data[, "estimated_dbh_cm"],
                                        by = list("year" = recruit_prev_data$year),
                                        FUN = sum, na.rm = T)


prev_all_plot <- ggplot(prev_data_plot,
                        aes(x = year,
                            y = x)) + geom_line() + geom_point() + ggtitle("all previous")
prev_all_plot
ggarrange(all_plot, prev_all_plot, rnow = 2, ncol = 1)

prev_non_recruit_plot <- ggplot(non_recruit_prev_data_plot,
                        aes(x = year,
                            y = x)) + geom_line() + geom_point() + ggtitle("non-recruits previous")
prev_non_recruit_plot

ggarrange(non_recruit_plot, prev_non_recruit_plot, rnow = 2, ncol = 1)

prev_recruit_plot <- ggplot(recruit_prev_data_plot,
                        aes(x = year,
                            y = x)) + geom_line() + geom_point() + ggtitle("recruits previous")
prev_recruit_plot

ggarrange(recruit_plot, prev_recruit_plot, rnow = 2, ncol = 1)

pdf("outputs/plots/control_time_series.pdf", width = w * 4, height = h * 3)
ggarrange(all_plot, prev_all_plot, 
          non_recruit_plot, prev_non_recruit_plot,
          recruit_plot, prev_recruit_plot, 
          ncol = 2, nrow = 3)
dev.off()

#### TFE #######################################################################

#### READ DATA ----------------------------------------------------------------- ####

# Specify the path to your Excel file
# file_path <- paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_tfe_updated_version.xlsx")
file_path <- paste0(data.path, "data/caxuana_biomass/complete_datasets/complete_raw_growth_biomass_tfe_2002-2026.xlsx")

# for plot b, no perimeter or diameter data is avaialble... I only found it from this already processed data, I'll use it when possible to inform dbh estimations

dbh_annual.data <- read_csv("outputs/annual_measured_dbh_2000_2022.csv")

# List all sheet names
sheet_names <- excel_sheets(file_path)[c(-1)]

combined_data <- data.frame()

## unify all years growth data
# i <- 22
for(i in 1:length(sheet_names)){
  
  sht <- sheet_names[i]
  
  yr <- as.character(parse_number(sht))
  
  print(sht)
  
  ## growth
  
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
    dplyr::select(contains(c("tree_number", yr))) %>%
    dplyr::select(!contains(c("mm"))) %>%
    dplyr::select(!contains(c("CN"))) %>%
    filter(!is.na(tree_number)) %>%
    pivot_longer(
      cols = starts_with("growth_"),    # Select columns that start with "growth_"
      names_to = "date",                 # New column to hold the year
      values_to = "growth_cm"               # New column to hold the growth values
    ) %>%
    mutate(date = str_remove_all(date, c("growth_"))) %>%
    mutate(date = ymd(paste0(str_remove_all(date, "_cm"), "15")))
  
  ## dbh
  
  dbh_sheet_data <- read_excel(file_path, sheet = sht)
  names(dbh_sheet_data) <- tolower(names(dbh_sheet_data))
  
  ## for measured_dbh nomenclature
  
  if(any(str_detect(names(dbh_sheet_data), "measured_dbh_"))){
    dbh_sheet_data <- dbh_sheet_data %>%
      mutate(tree_number = str_remove_all(tree_number, "\\( E \\)")) %>%
      mutate(tree_number = str_remove_all(tree_number, "\\(E\\)")) %>%
      mutate(tree_number = str_remove_all(tree_number, "E")) %>%
      mutate(tree_number = str_remove_all(tree_number, " ")) %>%
      mutate(tree_number = str_replace_all(tree_number, "A", ".1")) %>%
      mutate(tree_number = str_replace_all(tree_number, "B", ".2")) %>%
      mutate(tree_number = str_replace_all(tree_number, "C", ".3")) %>%
      mutate(tree_number = str_replace_all(tree_number, "D", ".4")) %>%
      mutate(tree_number = as.character(as.numeric(tree_number))) %>%
      dplyr::select(contains(c("tree_number", "measured_dbh_"))) %>%
      mutate(across(starts_with("measured_dbh_"), as.numeric)) %>%
      dplyr::select(!contains(c("mm"))) %>%
      filter(!is.na(tree_number)) %>%
      pivot_longer(
        cols = starts_with("measured_dbh_"),   # Select columns that start with "growth_"
        names_to = "date",                 # New column to hold the year
        values_to = "measured_dbh_cm"               # New column to hold the growth values
      ) %>% 
      mutate(date = min(sheet_data$date, na.rm = T)) ## add dbh as the first date of the year
    
    ## merge growth and measured dbh
    
    sheet_data <- merge(sheet_data, dbh_sheet_data, by = c("tree_number", "date"), all = T)
    
  } else{
    
    ## for cap nomen clature
    
    if(any(str_detect(tolower(names(dbh_sheet_data)), "cap"))){
      dbh_sheet_data <- dbh_sheet_data %>%
        mutate(tree_number = str_remove_all(tree_number, "\\( E \\)")) %>%
        mutate(tree_number = str_remove_all(tree_number, "\\(E\\)")) %>%
        mutate(tree_number = str_remove_all(tree_number, "E")) %>%
        mutate(tree_number = str_remove_all(tree_number, " ")) %>%
        mutate(tree_number = str_replace_all(tree_number, "A", ".1")) %>%
        mutate(tree_number = str_replace_all(tree_number, "B", ".2")) %>%
        mutate(tree_number = str_replace_all(tree_number, "C", ".3")) %>%
        mutate(tree_number = str_replace_all(tree_number, "D", ".4")) %>%
        mutate(tree_number = as.character(as.numeric(tree_number))) %>%
        dplyr::select(contains(c("tree_number", "cap_"))) %>%
        mutate(across(starts_with("cap_"), as.numeric)) %>%
        dplyr::select(!contains(c("mm"))) %>%
        filter(!is.na(tree_number)) %>%
        pivot_longer(
          cols = starts_with("cap_"),    # Select columns that start with "growth_"
          names_to = "date",                 # New column to hold the year
          values_to = "measured_dbh_cm"               # New column to hold the growth values
        ) %>%
        mutate(measured_dbh_cm = measured_dbh_cm / pi ) %>% 
        mutate(date = min(sheet_data$date, na.rm = T)) ## add dbh as the first date of the year
      
      ## merge growth and measured dbh
      
      sheet_data <- merge(sheet_data, dbh_sheet_data, by = c("tree_number", "date"), all = T)
    }
    
  }
  
  combined_data <- bind_rows(combined_data, sheet_data) 
  
}

dbh_growth_raw <- combined_data %>%
  mutate(year = year(date)) %>%
  arrange(tree_number, date) %>%
  mutate(measured_dbh_cm = as.numeric(measured_dbh_cm),
         growth_cm = growth_cm) 
  # filter(date < "2024-11-01")
head(dbh_growth_raw)


#### ALGORITHM TO CALCULATE DBH ------------------------------------------------ ####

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
  # tree <- "315"
  print(tree)
  
  ## for each tree
  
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
  
  # make sure that we start in 2002 (no growth data that year, so we'll asume zero as a start
  if(is.na(id_dbh_growth_raw$growth_cm[1])){
    id_dbh_growth_raw$growth_cm[1] <- 0
  }
  
  ## filter data
  
  id_dbh_growth_raw <- id_dbh_growth_raw %>%
    filter(date <= last_date)
  
  id_dbh_growth_raw$order <- 1:length(id_dbh_growth_raw$tree_number)
  id_dbh_growth_raw$estimated_growth_cm <- NA
  id_dbh_growth_raw$estimated_dbh_cm <- id_dbh_growth_raw$measured_dbh_cm
  
  # id_dbh_growth_raw$growth_cm[is.na(id_dbh_growth_raw$growth_cm)] <- 0
  
  ## dbh growth estimation loop
  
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
      
      ## estimated growth
      
      ## manually decide whether it is a new band (large decrease in values)
      
      # if growth missing, skip growth estimation
      if(is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"])){
        
        id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- NA
        
        ## otherwise, evaluate if it is a new band (value much lower than previous)
        
      } else{
        
        ## if growth not zero, evaluate if it's a new band (large decrease in values, either manually or not)
        
        prev.growth <- id_dbh_growth_raw %>% filter(order < i) %>% filter(!is.na(growth_cm)) %>% filter(order == max(order)) %>% pull(growth_cm)
        curr.growth <- id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]
        
        if(manual == T){
          
          ## manually decide new bands if values are smaller than previous one (potential srinkage or new band)
          ## to avoid checking all the data that is smnall decrease, only check those that are larger values (more likely new bands)
          
          if((curr.growth - prev.growth) < -as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.5, na.rm = T))){
            
            cat("month: ", month(as_date(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "date"])), "-",year(as_date(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "date"])),  "\n",
                "prev. value: ",  round(prev.growth, 2), "\n",
                "current value: ", round(curr.growth, 2), "\n",
                "q25 prev. values: ", round(as.numeric(quantile(abs(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"]), 0.25, na.rm = T)), 2), "\n")
            
            # plot
            
            p1 <- ggplot(id_dbh_growth_raw,
                         aes(x = date,
                             y = estimated_growth_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
            
            p2 <- ggplot(id_dbh_growth_raw,
                         aes(x = date,
                             y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
            
            plot(ggarrange(p1, p2, ncol = 1, nrow = 2))
            
            is.newBand <- readline(prompt = paste("Is this value a new band ", i, "? (T/F): "))
            
            id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse(is.newBand == "T",
                                                                                             # new band
                                                                                             ((curr.growth - 0) / pi ),
                                                                                             # old band
                                                                                             ((curr.growth - last_growth_measure) / pi ))
          } else {
            
            ## if values are > 25 quantile, new band very unlikely, so estiamte growth using previous value and current value
            
            id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ((curr.growth - last_growth_measure) / pi )
            
            
          }
        } else {
          
          ## automatic method
          
          
          
          id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse((curr.growth - prev.growth) < -abs(as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.5, na.rm = T))),
                                                                                           # new band
                                                                                           ((curr.growth - 0) / pi ),
                                                                                           # old band
                                                                                           ((curr.growth - last_growth_measure) / pi ))
          
        }
      }
      
      ## estimated seasonal dbh from growth
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"]), 
                                                                                    # if there is growth data, calculate dbh from growth
                                                                                    id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "estimated_dbh_cm"] + 
                                                                                      ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] ) ),
                                                                                    # otherwise, maintain dbh from previous measurement
                                                                                    id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "estimated_dbh_cm"])
    }
    
  }
  
  dbh_growth_processed <- bind_rows(dbh_growth_processed, id_dbh_growth_raw)
  
  ## tree info
  
  tree_info <- data.frame("tree_number" = tree,
                          "first_date" = min(id_dbh_growth_raw$date),
                          "last_date" = as_date(last_date),
                          "mean_estimated_dbh_cm" = mean(as.numeric(id_dbh_growth_raw$estimated_dbh_cm), na.rm = T),
                          "mean_growth_cm" = mean(as.numeric(id_dbh_growth_raw$growth_cm), na.rm = T))
  tree_info
  
  all_tree_info <- bind_rows(all_tree_info, tree_info)
  
}

# View(dbh_growth_processed)
# View(all_tree_info)

write_csv(all_tree_info, "outputs/control_non_recruit_tree_info.csv")

### recruits

## table to save tree info
recruits_all_tree_info <- data.frame()

## dbh growth data processed
recruits_dbh_growth_processed <- data.frame()

for(tree in unique(recruits)){
  # tree <- "497.1"
  print(tree)
  
  id_dbh_growth_raw <- dbh_growth_raw %>%
    filter(tree_number == tree) %>% 
    filter(!is.na(date))
  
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
  
  if(is.na(id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "measured_dbh_cm"])){
    id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "estimated_dbh_cm"] <- 10
  } else{
    id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "estimated_dbh_cm"] <- id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "measured_dbh_cm"]
  }

  
  # if first measurement growth is NA, set to zero (reference)
  if(is.na(id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "growth_cm"])){
    id_dbh_growth_raw[id_dbh_growth_raw$date == first_date, "growth_cm"] <- 0
  }
  
  id_dbh_growth_raw <- id_dbh_growth_raw %>%
    filter(date <= last_date) %>%
    filter(date >= first_date) %>%
    filter(!is.na(growth_cm))
  
  id_dbh_growth_raw$order <- 1:length(id_dbh_growth_raw$tree_number)
  id_dbh_growth_raw$estimated_growth_cm <- NA
  
  ## dbh growth estimation loop
  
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
      
      ## estimated growth
      
      ## manually decide whether it is a new band (large decrease in values)
      
      # if growth missing, skip growth estimation
      if(is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"])){
        
        id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- NA
        
        ## otherwise, evaluate if it is a new band (value much lower than previous)
        
      } else{
        
        ## if growth not zero, evaluate if it's a new band (large decrease in values, either manually or not)
        
        prev.growth <- id_dbh_growth_raw %>% filter(order < i) %>% filter(!is.na(growth_cm)) %>% filter(order == max(order)) %>% pull(growth_cm)
        curr.growth <- id_dbh_growth_raw[id_dbh_growth_raw$order == i, "growth_cm"]
        
        if(manual == T){
          
          ## manually decide new bands if values are smaller than previous one (potential srinkage or new band)
          ## to avoid checking all the data that is smnall decrease, only check those that are larger values (more likely new bands)
          
          if((curr.growth - prev.growth) < -as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.5, na.rm = T))){
            
            cat("month: ", month(as_date(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "date"])), "-",year(as_date(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "date"])),  "\n",
                "prev. value: ",  round(prev.growth, 2), "\n",
                "current value: ", round(curr.growth, 2), "\n",
                "q25 prev. values: ", round(as.numeric(quantile(abs(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"]), 0.25, na.rm = T)), 2), "\n")
            
            # plot
            
            p1 <- ggplot(id_dbh_growth_raw,
                         aes(x = date,
                             y = estimated_growth_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
            
            p2 <- ggplot(id_dbh_growth_raw,
                         aes(x = date,
                             y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
            
            plot(ggarrange(p1, p2, ncol = 1, nrow = 2))
            
            is.newBand <- readline(prompt = paste("Is this value a new band ", i, "? (T/F): "))
            
            id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse(is.newBand == "T",
                                                                                             # new band
                                                                                             ((curr.growth - 0) / pi ),
                                                                                             # old band
                                                                                             ((curr.growth - last_growth_measure) / pi ))
          } else {
            
            ## if values are > 25 quantile, new band very unlikely, so estiamte growth using previous value and current value
            
            id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ((curr.growth - last_growth_measure) / pi )
            
            
          }
        } else {
          
          ## automatic method
          
          
          
          id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] <- ifelse((curr.growth - prev.growth) < -as.numeric(quantile(id_dbh_growth_raw[id_dbh_growth_raw$order < i, "growth_cm"], 0.5, na.rm = T)),
                                                                                           # new band
                                                                                           ((curr.growth - 0) / pi ),
                                                                                           # old band
                                                                                           ((curr.growth - last_growth_measure) / pi ))
          
        }
      }
      
      ## estimated seasonal dbh from growth
      
      id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_dbh_cm"] <- ifelse(!is.na(id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"]), 
                                                                                    # if there is growth data, calculate dbh from growth
                                                                                    id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "estimated_dbh_cm"] + 
                                                                                      ( (id_dbh_growth_raw[id_dbh_growth_raw$order == i, "estimated_growth_cm"] ) ),
                                                                                    # otherwise, maintain dbh from previous measurement
                                                                                    id_dbh_growth_raw[id_dbh_growth_raw$order == i - 1, "estimated_dbh_cm"])
    }
    
  }
  
  recruits_dbh_growth_processed <- bind_rows(recruits_dbh_growth_processed, id_dbh_growth_raw)
  
  # save tree information
  tree_info <- data.frame("tree_number" = tree,
                          "first_date" = as_date(first_date),
                          "last_date" = as_date(last_date),
                          "mean_estimated_dbh_cm" = mean(as.numeric(id_dbh_growth_raw$estimated_dbh_cm), na.rm = T),
                          "mean_growth_cm" = mean(as.numeric(id_dbh_growth_raw$growth_cm), na.rm = T))
  
  recruits_all_tree_info <- bind_rows(recruits_all_tree_info, tree_info)
}

# View(recruits_all_tree_info)
# View(recruits_dbh_growth_processed)

write_csv(recruits_all_tree_info, "outputs/control_recruit_tree_info.csv")

### combine non-recruits and recruits

dbh_growth_processed <- bind_rows(dbh_growth_processed, recruits_dbh_growth_processed) %>%
  arrange(tree_number, date)


#### SAVE ---------------------------------------------------------------------- ####

tfe_dbh_growth_processed_toSave <- dbh_growth_processed %>%
  mutate(ID = paste0("TFE_", tree_number),
         plot = "TFE",
         raw_growth_circumpherence_cm = growth_cm) %>%
  dplyr::select(ID, plot, date, year, estimated_dbh_cm, raw_growth_circumpherence_cm, estimated_growth_cm)

write_csv(control_dbh_growth_processed_toSave, paste0(data.path, "data_processed/biomass/seasonal/control_seasonal_growth_dbh_2002_2025.csv"))


#### FILTERING ----------------------------------------------------------------- ####

# out_of_plot <- c("39.2", "39.3", "49", "49.1", "50", "51", "52", "53", "54", "71.1",
#                  "140", "141", "234", "235", "238", "442", "443", "444", "445", "446", "447", "448", "449", "450")

#### PLOTS AND CHECKS ---------------------------------------------------------- ####

# all trees

dbh_growth_processed_all <- dbh_growth_processed %>%
  mutate(year = year(date)) %>%
  dplyr::select(-date)
  # filter(!tree_number %in% out_of_plot)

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
                       y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle("all")
all_plot

non_recruit_plot <- ggplot(non_recruits_plot_dbh_growth_processed, 
                           aes(x = year, 
                               y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle("non-recruit")
non_recruit_plot

recruit_plot <- ggplot(recruits_plot_dbh_growth_processed, 
                       aes(x = year, 
                           y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle("recruit")
recruit_plot

ggarrange(all_plot, non_recruit_plot, recruit_plot, ncol = 1, nrow = 3)

## comparison with annual data previously processed

initial_all_tree_info <- all_tree_info %>%
  filter(str_detect(tree_number, "."))


## compare with previous calculations

prev_data <- read.csv(paste0(root.dir, "data_processed/biomass/individual_annual_biomass_wc_2000_2023.csv")) %>%
  filter(plot == "TFE") %>%
  mutate(tree_number = parse_number(ID)) %>%
  dplyr::select(tree_number, year, estimated_dbh_cm = dbh_cm) %>%
  mutate(tree_number_year = paste0(tree_number, "_", year))


## individuals 

big_trees <- dbh_growth_processed %>%
  filter(estimated_dbh_cm > 30) %>%
  pull(tree_number) %>%
  unique()

for(tree in big_trees){
    # tree <- 27
    print(tree)
  id_dbh_growth_raw <- id_annual_dbh_growth_processed %>%
    filter(tree_number == tree)
  
  prev_id_dbh_growth_raw <- prev_data %>%
    filter(tree_number == tree)
  
  p <- ggplot(id_dbh_growth_raw,
              aes(x = year,
                  y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle(id_dbh_growth_raw$tree_number)
  
  prev <- ggplot(prev_id_dbh_growth_raw,
                 aes(x = year,
                     y = estimated_dbh_cm)) + geom_line() + geom_point() + ggtitle("previous")
  
  pl <- ggarrange(p, prev, nrow = 2, ncol = 1)
  plot(pl)
  
  pdf(paste0("outputs/plots/individual_trees/tfe/", tree, ".pdf"), width = w * 2, height = h * 2)
  plot(pl)
  dev.off()
  
}

prev_data_plot <- aggregate(prev_data[, "estimated_dbh_cm"],
                            by = list("year" = prev_data$year),
                            FUN = sum, na.rm = T)

non_recruit_prev_data <- prev_data %>%
  filter(!str_detect(tree_number, "\\."))

non_recruit_prev_data_plot <- aggregate(non_recruit_prev_data[, "estimated_dbh_cm"],
                                        by = list("year" = non_recruit_prev_data$year),
                                        FUN = sum, na.rm = T)

recruit_prev_data <- prev_data %>%
  filter(str_detect(tree_number, "\\."))

recruit_prev_data_plot <- aggregate(recruit_prev_data[, "estimated_dbh_cm"],
                                    by = list("year" = recruit_prev_data$year),
                                    FUN = sum, na.rm = T)


prev_all_plot <- ggplot(prev_data_plot,
                        aes(x = year,
                            y = x)) + geom_line() + geom_point() + ggtitle("all previous")
prev_all_plot
ggarrange(all_plot, prev_all_plot, rnow = 2, ncol = 1)

prev_non_recruit_plot <- ggplot(non_recruit_prev_data_plot,
                                aes(x = year,
                                    y = x)) + geom_line() + geom_point() + ggtitle("non-recruit previous")
prev_non_recruit_plot
ggarrange(non_recruit_plot, prev_non_recruit_plot, rnow = 2, ncol = 1)

prev_recruit_plot <- ggplot(recruit_prev_data_plot,
                            aes(x = year,
                                y = x)) + geom_line() + geom_point() + ggtitle("recruit previous")
prev_recruit_plot
ggarrange(recruit_plot, prev_recruit_plot, rnow = 2, ncol = 1)


pdf("outputs/plots/tfe_time_series.pdf", width = w * 2, height = h * 3)
ggarrange(all_plot, prev_all_plot, 
          non_recruit_plot, prev_non_recruit_plot,
          recruit_plot, prev_recruit_plot, 
          ncol = 2, nrow = 3)
dev.off()


#### MERGE BOTH PLOTS AND SAVE #################################################

dbh_growth_processed_toSave <- bind_rows(tfe_dbh_growth_processed_toSave, control_dbh_growth_processed_toSave) 

## make sure we only have one combiantion of id_date


write_csv(dbh_growth_processed_toSave, paste0("outputs/seasonal_growth_dbh_2002_2026.csv"))

write_csv(dbh_growth_processed_toSave, paste0(data.path, "data_processed/biomass/seasonal/seasonal_growth_dbh_2002_2026.csv"))