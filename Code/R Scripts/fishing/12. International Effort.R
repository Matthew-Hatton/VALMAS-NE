
## Combine EU and Norwegian fishing effort, then inflate by missing Russian landings to get International effort

#### Set up ####

rm(list=ls())                                                               # Wipe the brain

packages <- c("tidyverse", "exactextractr", "raster", "furrr", "sf")        # List packages
lapply(packages, library, character.only = TRUE)                            # Load packages

plan(multisession,workers = availableCores()-2)

domain_size <- readRDS("./Objects/domain/Domains.rds") %>%                         # We need effort scaled per m^2
  sf::st_union() %>% 
  sf::st_area() %>% 
  as.numeric()

IMR <- readRDS("./Objects/fishing/IMR absolute fishing effort.rds")                 # Import Norwegian fishing effort        

EU <- readRDS("./Objects/fishing/EU absolute fishing effort.rds")                   # Import EU fishing effort

target <- read.csv("./Data/MiMeMo gears.csv") %>%                           # Load fishing gear classifications
  dplyr::select(Aggregated_gear, Gear_type) %>%                             # Select gear names
  distinct() %>%                                                            # Drop duplicates
  filter(Aggregated_gear != "Dropped")                                      # Drop unused gears

domain <- st_transform(readRDS("./Objects/domain/Domains.rds"), crs = 4326) %>%    # reproject to match EU data
  dplyr::select(-c(Shore, Elevation, area)) %>%                             # Drop unnecessary columns
  st_union() %>%                                                            # Create whole domain shape 
  nngeo::st_remove_holes() %>%                                              # Drop holes so we don't accidentally lose fishing near Svalbard
  st_make_valid() %>%                                                       # Still some residual holes so make valid
  nngeo::st_remove_holes()                                                  # And drop again

#### Get Russian correction factor ####
no_data_flags <- c("FRO", "ISL")

vars <- names(ncdf4::nc_open("./Objects/fishing/GFW.nc")$var) %>%      # All layers in the file
  str_subset("_(mobile|static)_gear$")                                 # Keep the flag/gear variables

Inflation <- vars %>%
  furrr::future_map(~{ brick("./Objects/fishing/GFW.nc", varname = .x) %>%
      calc(mean, na.rm = T) %>%
      exact_extract(st_as_sf(domain), fun = "sum") %>%
      data.frame(Hours = ., Variable = .x)},
      .progress = T, .options = furrr::furrr_options(seed = TRUE)) %>%    # Silences the RNG warning
  data.table::rbindlist() %>%
  separate(Variable, into = c("Flag", "Gear_type", NA), sep = "_") %>%
  mutate(Gear_type = str_to_sentence(Gear_type)) %>%
  group_by(Gear_type) %>%
  mutate(total_gear_effort = sum(Hours)) %>%
  filter(!Flag %in% no_data_flags) %>%                                    # Keep only flags we have data for
  summarise(Inflation = mean(total_gear_effort) / sum(Hours)) %>%
  ungroup() %>%
  right_join(target) %>%
  mutate(Inflation = ifelse(Aggregated_gear %in% c("Harpoons", "Rifles", "Kelp harvesting", "Recreational"),
                            1, Inflation)) %>%
  column_to_rownames("Aggregated_gear") %>%
  dplyr::select(Inflation) %>%
  as.matrix() %>%
  .[order(row.names(.)), , drop = FALSE]                                  # Keep it a one-column matrix

####  Scale to international effort ####

International <- (EU + IMR) * Inflation                                                           

# International["Recreational"] <- 1256616                                    # Hours from Mike's stories

transformed_International <- (International / 365) *                        # Convert to daily effort
  (60 * 60) /                                    # in seconds (from hours) 
  domain_size                                    # per m^2

transformed_International["Rifles"] <- 1                                    # We need a nominal effort for seal hunting so we can manipulate it in the model. Because it's one gear and 1 guild with no abrasion it doesn't matter it's not real
transformed_International["Kelp harvesting"] <- 1                           # We need a nominal effort even though real values are 0

saveRDS(transformed_International, "./Objects/fishing/International effort by gear.rds")