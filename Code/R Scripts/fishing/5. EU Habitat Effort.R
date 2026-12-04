#**# Distribute EU fishing effort over seabed habitats using GFW effort data

#### Set up ####

rm(list=ls())                                                                 # Wipe the brain

packages <- c("tidyverse", "exactextractr", "raster", "sf", "furrr")          # List handy packages
lapply(c(packages), library, character.only = TRUE)                           # Load packages

sf_use_s2(FALSE)                                                              # Match the geometry settings of the effort script

plan(multisession, workers = availableCores() - 2)
options(future.globals.maxSize = 2 * 1024^3)                                  # Allow up to 2 GB to be sent to parallel workers - could speed things up?

habitats <- readRDS("./Objects/sediment/Habitats.rds") %>%                    # Load habitat polygons
  st_transform(crs = 4326) %>%                                                # reproject to match EU data
  st_make_valid()

gears <- read.csv("./Data/MiMeMo gears.csv")                                  # Load fishing gear classifications

target <- expand.grid(Habitat = unique(paste0(habitats$Zone, " ", habitats$Type)),
                      Aggregated_gear = unique(gears$Aggregated_gear))        # Get combinations of gear and guild

GFW_mobile <- brick("./Objects/GFW.nc", varname = "REST_mobile_gear") %>%     # Get mean fishing effort across years from Global fishing watch
  calc(mean, na.rm = T)

GFW_static <- brick("./Objects/GFW.nc", varname = "REST_static_gear") %>%     # For each class of gear
  calc(mean, na.rm = T)

EU_region <- readRDS("./Objects/EU corrected pixel fishing effort.rds") %>%   # EU effort with gears and rectangle shapes, from the effort script
  group_by(rectangle_type, rectangle_lon, rectangle_lat, Gear_type) %>%
  mutate(EU_polygon = as.character(cur_group_id())) %>%                       # One ID per rectangle and gear type
  ungroup()

#### Proportion EU effort across seabed habitats by EU polygon ####

tictoc::tic()
habitat_weights <- distinct(EU_region, EU_polygon, .keep_all = TRUE) %>%      # Only intersect each rectangle once per gear type
  dplyr::select(EU_polygon, Gear_type) %>%
  .[lengths(st_intersects(., habitats)) > 0, ] %>%                            # Skip shapes which don't meet any habitat
  split(f = as.factor(as.numeric(.$EU_polygon))) %>%                          # Isolate each shape for fast parallel processing
  future_map( ~ { sf::sf_use_s2(FALSE)                                        # Parallel workers need this setting too
    pieces <- st_intersection(.x, habitats)                                   # Crop the EU polygons to habitat types
    pieces <- pieces[st_dimension(pieces) == 2, ]                             # Drop lines and points where edges only touch
    if (any(st_geometry_type(pieces) == "GEOMETRYCOLLECTION")) {
      pieces <- st_collection_extract(pieces, "POLYGON")
    }
    if (nrow(pieces) == 0) return(NULL)
    
    mutate(pieces, GFW = if (first(Gear_type) %in% "Mobile") exact_extract(GFW_mobile, pieces, fun = "sum", progress = FALSE) # Get the GFW fishing effort in each shape
           else exact_extract(GFW_static, pieces, fun = "sum", progress = FALSE),
           Habitat = paste0(Zone, " ", Type)) %>%                             # Combine habitat labels
      st_drop_geometry() %>% 
      mutate(habitat_share = GFW / sum(GFW, na.rm = T)) %>%                   # Work out the proportion of activity in each piece split over habitats
      dplyr::select(habitat_share, EU_polygon, Habitat)
  }, 
  .progress = T) %>% 
  data.table::rbindlist()

check <- habitat_weights %>%                                                  # Check shares sum to 1 by polygon
  group_by(EU_polygon) %>% 
  summarise(check = sum(habitat_share, na.rm = T))
tictoc::toc()

#### Absolute effort scaled by proportion of GFW activity in a polygon falling in the model domain ####

EU_effort <- st_drop_geometry(EU_region) %>%                                  # Effort already scaled to the model domain, still separate by year
  dplyr::select(effort_contributions, Aggregated_gear, EU_polygon)

#### Scale and sum efforts by habitat type and gear ####

Absolute_effort_habitats <- EU_effort %>%
  group_by(EU_polygon, Aggregated_gear) %>%                                   # Total effort before joining, to keep the table small
  summarise(effort_contributions = sum(effort_contributions, na.rm = T), .groups = "drop") %>% 
  inner_join(habitat_weights, by = "EU_polygon", 
             relationship = "many-to-many") %>%                               # Combine actual effort with habitat distribution
  mutate(effort = effort_contributions * habitat_share) %>%                   # Scale
  group_by(Aggregated_gear, Habitat) %>%                                      # Sum by gear and habitat combination
  summarise(effort = sum(effort, na.rm = T)) %>%                              # Total by group
  ungroup() %>%                                                               # Ungroup for speed
  drop_na() %>%                                                               # Drop habitats labelled as NA
  right_join(target) %>%                                                      # Join to all combinations of gear and guild
  filter(Aggregated_gear != "Dropped") %>%                                    # Ditch the unneeded gear class
  replace_na(replace = list(effort = 0)) %>%                                  # Nas are actually landings of 0
  pivot_wider(names_from = Aggregated_gear, values_from = effort) %>%         # Spread dataframe to look like a matrix
  column_to_rownames('Habitat') %>%                                           # Remove character column
  as.matrix() %>%                                                             # Convert to matrix
  .[order(row.names(.)), order(colnames(.))]                                  # Alphabetise rows and columns
saveRDS(Absolute_effort_habitats, "./Objects/EU absolute habitat effort.rds") # Save

heatmap(Absolute_effort_habitats)

## Plot 
plot_data <- Absolute_effort_habitats %>%
  as.data.frame.matrix() %>%              # keeps the wide shape, even for table objects
  rownames_to_column("Habitat") %>%
  pivot_longer(-Habitat,
               names_to = "Aggregated_gear",
               values_to = "effort") %>%
  group_by(Aggregated_gear) %>%
  filter(sum(effort, na.rm = TRUE) > 0) %>%   # drop gears with no effort
  ungroup()

ggplot(plot_data, aes(y = Habitat, x = effort, fill = Habitat)) +
  geom_col() +
  facet_grid(cols = vars(Aggregated_gear)) +
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_short_scale()),
                     n.breaks = 3) +
  scale_y_discrete(limits = rev) +        # alphabetical from top to bottom
  labs(y = "Habitats", x = "log(Fishing effort (hours))") +
  theme_minimal() +
  theme(legend.position = "none") +
  NULL

ggsave("./Figures/fishing/Hours of fishing effort per habitat.png")
