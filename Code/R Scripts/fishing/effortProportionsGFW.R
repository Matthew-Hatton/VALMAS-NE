
# Calculate the proportion of fishing effort by gear and flag across habitat types according to global fishing watch data

#### Set up ####

rm(list=ls())                                                                 # Wipe the brain

packages <- c("tidyverse", "exactextractr", "raster", "furrr")                # List handy packages
lapply(c(packages), library, character.only = TRUE)                           # Load packages

plan(multisession,workers = availableCores())

habitat_polys <- readRDS("./Objects/sediment/Habitats.RDS")

ex <- nc_open("./Objects/GFW.nc") 
ex_names <- names(ex$var)[-1]
#### Extracting a domain wide summary ####

Proportion_effort <- ex_names %>% 
  future_map(~{ brick("./Objects/GFW.nc", varname = .x) %>%                   # Import a brick of all years
      exact_extract(habitat_polys, fun = "sum") %>%                             # Sum fishing hours within habitat types 
      mutate(Variable = .x) %>%                                            # Attach the variable name to keep track
      cbind(sf::st_drop_geometry(habitat_polys))}) %>%                          # Attach habitat metadata
  data.table::rbindlist() %>% 
  pivot_longer(starts_with("sum"), names_to = "Year", values_to = "Hours") %>%# Reshape so all years are in a column
  separate(Variable, into = c("Flag", "Gear"), sep = "_") %>%                 # Split variable name into flag and gear type
  mutate(Year = as.numeric(str_extract(Year, "\\d+$"))) %>%                  # Fix year column
  group_by(Year) %>%                                                          # Within a year 
  mutate(Proportion = Hours/sum(Hours)) %>%                                   # Calculate the proportion of fihing effort in each row
  ungroup()

ggplot(Proportion_effort) +
  geom_point(aes(x = Year, y = Proportion, colour = Zone)) +
  facet_grid(rows = vars(Flag), cols = vars(Gear)) +
  labs(colour = "Habitat") +
  theme_minimal()

ggsave("./Figures/GFW_habitat.png")

## Ignoring habitat types

Flag <- group_by(Proportion_effort, Flag, Gear, Year) %>% 
  summarise(Proportion = sum(Proportion)) %>% 
  ungroup()

ggplot(Flag) +
  geom_col(aes(x = Flag, y = Proportion, fill = Flag), position = "dodge2") +
  labs(y = "Proportion of total fishing hours") +
  facet_grid(rows = vars(Gear)) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("./Figures/GFW_no habitats.png")
