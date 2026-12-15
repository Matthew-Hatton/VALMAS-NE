
#**# Distribute IMR fishing effort over seabed habitats using GFW effort data

#### Set up ####

rm(list=ls())                                                                 # Wipe the brain
packages <- c("tidyverse", "sf", "raster", "exactextractr")                   # List packages
lapply(packages, library, character.only = TRUE)                              # Load packages

Domains <- st_transform(readRDS("./Objects/domain/Domains.rds"), crs = 4326)         # reproject to match EU data

habitats <- readRDS("./Objects/sediment/Habitats.rds") %>%
  dplyr::select(Type, Zone)                      # drop habitats' own Region column

gear <- read.csv("./Data/MiMeMo gears.csv") 

target <- expand.grid(Habitat = paste0(habitats$Zone, " ", habitats$Type),
                      Aggregated_gear = unique(gear$Aggregated_gear),
                      stringsAsFactors = FALSE) %>%
  distinct()




Regions <- st_read("./Data/IMR/Regions/") %>%
  st_join(Domains) %>%                  # Which regions are in the model domain?
  drop_na() %>%                         # Drop those outside
  dplyr::select(Region = havomr) %>%    # Select and rename region column
  group_by(Region) %>%
  summarise()                           # One row per region, geometries unioned

GFW_mobile <- brick("./Objects/fishing/GFW.nc", varname = "NOR_mobile_gear") %>%      # Get mean fishing effort across years from Global fishing watch
  calc(mean, na.rm = T)  

GFW_static <- brick("./Objects/fishing/GFW.nc", varname = "NOR_static_gear") %>%      # For each class of gear
  calc(mean, na.rm = T)

IMR <- data.table::fread("./Data/IMR/logbookNOR_00to20_b.lst", sep = ';',     # Import IMR fishing data
                         colClasses = c(RE = "character", HO = "character")) %>% # Overwriting default column types  
  `colnames<-`(c("Year", "Month", "Day", "Gear_code", "Fishing_time", "Area_code", "Economic_zone", 
                 "Region", "Location_Norway", "Vessel_length", "IMR.code", "Weight")) %>% # Set column names
  dplyr::select(Year, Month, Day, Gear_code, Fishing_time, Region) %>% 
  left_join(gear) %>%                                                         # Attach labels
  filter(Aggregated_gear != "Dropped", Region %in% Regions$Region,            # Limit to regions and gears of interest
         between(Year, 2011, 2019))   

Unrepresented <- expand.grid(Aggregated_gear = unique(IMR$Aggregated_gear),   # Averages were being inflated because years with 0 effort in gears
                             Gear_type = unique(IMR$Gear_type),               # Aren't represented. 
                             Region = unique(IMR$Region), 
                             Year = unique(IMR$Year))

IMR <- full_join(IMR, Unrepresented) %>%                                      # Add in 0s
  replace_na(list(Fishing_time = 0)) %>% 
  group_by(Aggregated_gear, Gear_type, Region, Year) %>% 
  summarise(Effort = sum(Fishing_time, na.rm = T)) %>%
  summarise(Effort = mean(Effort, na.rm = T)) %>%                             # Get mean effort per region and gear across years
  ungroup() %>% 
  merge(Regions, .)                                                           # Bind to sf polygons for regions

#### Proportion IMR effort across seabed habitats by IMR region ####

habitat_weights <- rownames_to_column(IMR, var = "Feature") %>%
  st_intersection(habitats) %>%
  st_collection_extract("POLYGON") %>%
  st_cast("MULTIPOLYGON") %>%
  mutate(GFW = if_else(Gear_type == "Mobile",
                       exact_extract(GFW_mobile, ., fun = "sum"),
                       exact_extract(GFW_static, ., fun = "sum")),
         Habitat = paste0(Zone, " ", Type)) %>%         
  group_by(Region, Aggregated_gear) %>%
  mutate(habitat_share = GFW / sum(GFW, na.rm = T)) %>%
  ungroup() %>%
  st_drop_geometry() %>%
  dplyr::select(habitat_share, Region, Aggregated_gear, Habitat)

check <- habitat_weights %>%                                                  # Check shares sum to 1 by gear
  group_by(Region, Aggregated_gear) %>% 
  summarise(check = sum(habitat_share, na.rm = T))

#### Absolute effort scaled by proportion of GFW activity in an IMR region falling in the model domain ####

IMR_effort <- readRDS("./Objects/fishing/IMR regional absolute effort and landings.rds") %>% 
  st_drop_geometry() %>% 
  dplyr::select(corrected_effort, Aggregated_gear, Region)

#### Scale and sum efforts by habitat type and gear ####

Absolute_effort_habitats <- left_join(habitat_weights, IMR_effort,
                                      by = c("Region", "Aggregated_gear"),
                                      relationship = "many-to-many") %>%
  mutate(effort = corrected_effort * habitat_share) %>%
  group_by(Aggregated_gear, Habitat) %>%
  summarise(effort = sum(effort, na.rm = T)) %>%
  ungroup() %>%
  drop_na() %>%
  right_join(target, by = c("Aggregated_gear", "Habitat")) %>%
  filter(Aggregated_gear != "Dropped") %>%
  replace_na(replace = list(effort = 0)) %>%
  pivot_wider(names_from = Aggregated_gear, values_from = effort) %>%
  column_to_rownames("Habitat") %>%
  as.matrix() %>%
  .[order(row.names(.)), order(colnames(.))]
saveRDS(Absolute_effort_habitats, "./Objects/fishing/IMR absolute habitat effort.rds")# Save

## How much of the corrected effort is allocated a habitat type? Should be 1
sum(Absolute_effort_habitats, na.rm = T) / sum(IMR_effort$corrected_effort, na.rm = T)
