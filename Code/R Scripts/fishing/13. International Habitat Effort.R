
## Combine EU, Norwegian, Russian fishing effort, then get international effort proportion across habitats by gear

#### Set up ####

rm(list=ls())                                                               # Wipe the brain

packages <- c("tidyverse", "exactextractr", "raster", "furrr", "sf")        # List packages
lapply(packages, library, character.only = TRUE)                            # Load packages

plan(multisession,workers = availableCores()-2)

gear <- read.csv("./Data/MiMeMo gears.csv") 

no_data_flags <- c("FRO", "ISL")        

habitats <- readRDS("./Objects/sediment/Habitats.rds") %>%
  dplyr::select(Type, Zone) %>%          # drops the clashing Region column
  mutate(area = as.numeric(st_area(.)))

target <- expand.grid(Habitat = paste0(habitats$Zone, " ", habitats$Type),
                      Aggregated_gear = unique(gear$Aggregated_gear),
                      stringsAsFactors = FALSE) %>%
  distinct()


domain_size <- readRDS("./Objects/domain/Domains.rds") %>%                         # We need effort scaled per m^2
  sf::st_union() %>%                                                        # To match the final units for international effort
  sf::st_area() %>% 
  as.numeric()

Non_Russian_habitat <- (readRDS("./Objects/fishing/IMR absolute habitat effort.rds") + # Add Norwegian fishing effort        
                          readRDS("./Objects/fishing/EU absolute habitat effort.rds")) /    # to EU fishing effort
  365 * (60 * 60) / domain_size                                             # Convert to same units as international effort

Non_Russian_total <- (readRDS("./Objects/fishing/IMR absolute fishing effort.rds") +# Import Norwegian fishing effort        
                        readRDS("./Objects/fishing/EU absolute fishing effort.rds"))/                     # Import EU fishing effort
  365 * (60 * 60) / domain_size                                             # Convert to same units as international effort

#### Get Russian effort only ####

Russian_effort <- readRDS("./Objects/fishing/International effort by gear.rds") -   # Subtracting the above from
  Non_Russian_total                                                         # International effort gives us the Russian effort

#### Russian effort over habitat types ####
GFW_by_type <- function(type) {
  paste0(no_data_flags, "_", type, "_gear") %>%
    map(~ calc(brick("./Objects/fishing/GFW.nc", varname = .x), mean, na.rm = T)) %>%
    stack() %>%
    calc(sum, na.rm = T)
}

Habitat_weights <- c("mobile", "static") %>%
  map(function(type) {
    data.frame(Hours = exact_extract(GFW_by_type(type), habitats, fun = "sum"),
               Gear_type = str_to_sentence(type),
               st_drop_geometry(habitats))
  }) %>%
  bind_rows() %>%
  mutate(Habitat = paste0(Zone, " ", Type)) %>%
  group_by(Gear_type, Habitat) %>%
  summarise(Hours = sum(Hours, na.rm = T), .groups = "drop_last") %>%   # merges repeated Zone/Type polygons
  mutate(Proportion = Hours / sum(Hours)) %>%                           # share of effort within each gear type
  ungroup() %>%
  dplyr::select(-Hours) %>%
  left_join(distinct(dplyr::select(gear, Aggregated_gear, Gear_type)), by = "Gear_type") %>%
  right_join(target, by = c("Aggregated_gear", "Habitat")) %>%
  filter(Aggregated_gear != "Dropped") %>%
  dplyr::select(-Gear_type) %>%
  replace_na(replace = list(Proportion = 0)) %>%
  pivot_wider(names_from = Aggregated_gear, values_from = Proportion) %>%
  column_to_rownames("Habitat") %>%
  as.matrix() %>%
  .[order(row.names(.)), order(colnames(.))]

Russian <- t(t(Habitat_weights) * Russian_effort)                           # Scale effort by proportion over habitats

####  Scale to international effort ####

International <- Non_Russian_habitat                              # Get international effort by gear and habitat

# International[,"Recreational"] <- c(habitats$area[1:4],0,0,0,0)             # Distribute recreational activity across the inshore zone according to area

International[,"Kelp harvesting"] <- 0                                      # We force all kelp harvesting to happen
International["Inshore Rock (≥0.5)", "Kelp harvesting"] <- 1                       # over inshore rock.

International_proportion <- t(t(International)/colSums(International))      # Scale as proportions within gears
International_proportion[,"Rifles"] <- 0  
# International_proportion[,"Rifles"] <- Seal_habitats                        # Add seal hunting distribution

heatmap(International_proportion)                                           # Visualise

saveRDS(International_proportion, "./Objects/fishing/International effort proportion by gear and habitat.rds")
