
# Calculate absolute landings by gear and guild across EU flags

#### Set up ####

rm(list=ls())                                                                 # Wipe the brain

packages <- c("tidyverse", "exactextractr", "raster", "sf", "furrr")          # List handy packages
lapply(c(packages), library, character.only = TRUE)                           # Load packages

source("./Code/R scripts/@_Region file.R")                                         # Get region mask

plan(multisession)                                                            # Set up parallel processing

# Region_mask <- st_transform(Region_mask, crs = 4326)                          # reproject to match EU data

domain <- st_transform(readRDS("./Objects/domain/Domains.rds"), crs = 4326) %>%      # reproject to match EU data
  st_union() %>%                                                              # Create whole domain shape 
  st_as_sf() %>% 
  mutate(Keep = T)

gear <- read.csv("./Data/MiMeMo gears.csv")                                   # Load fishing gear classifications

guild <- read.csv("./Data/MiMeMo fish guilds.csv") %>%                        # Get guilds for FAO codes
  dplyr::select(FAO, Guild) %>% 
  rename(species = FAO) %>% 
  drop_na() %>% 
  distinct() %>%                                                              # Drop duplicated rows which hang around after ditching other systems
  group_by(species) %>%                                                       # 1 duplicated code to remove ()
  slice_head() %>%                                                            # So only take the first instance of each code
  ungroup()

GFW_mobile <- brick("./Objects/GFW.nc", varname = "NOR_mobile_gear") %>%      # Get mean fishing effort across years from Global fishing watch
  calc(mean, na.rm = T)  

GFW_static <- brick("./Objects/GFW.nc", varname = "NOR_static_gear") %>%      # For each class of gear
  calc(mean, na.rm = T)

landings_target <- expand.grid(Guild = unique(read.csv("./Data/MiMeMo fish guilds.csv")$Guild), # reintroduces guilds not in FAO 
                               Aggregated_gear = unique(gear$Aggregated_gear),
                               year = 2015:2018) # Get combinations of gear, guild, and year to reintroduce unrepresented levels

sf_use_s2(FALSE)   # treat lon/lat edges as straight lines, so cells follow the grid

#### Import landings as a plain table ####

files <- str_glue("./Objects/fishing/FDI_spatial_data_EU28/FDI_spatial_data_EU28/EU28/spatial_landings_tableau_pts_{2013:2019}_EU28.csv")

EU_data <- map(files, ~ read_csv(.x, show_col_types = FALSE) %>%
                 dplyr::select(year, gear_type, rectangle_type, rectangle_lon,
                               rectangle_lat, species, totwghtlandg, totvallandg)) %>%
  bind_rows() %>%
  rename(Gear_code = gear_type) %>%
  mutate(EU_polygon = as.character(row_number()), .before = 1)

#### Build each unique rectangle once ####

count(EU_data, rectangle_type)          # CHECK these values against the table below

rect_size <- tribble(
  ~rectangle_type, ~width, ~height,     # degrees longitude, latitude
  "05*05",            0.5,     0.5,
  "05*1",             1.0,     0.5,     # ICES statistical rectangle size
  "1*1",              1.0,     1.0,
  "5*5",              5.0,     5.0)

cells <- distinct(EU_data, rectangle_type, rectangle_lon, rectangle_lat) %>%
  left_join(rect_size, by = "rectangle_type")

stopifnot(!anyNA(cells$width))          # stops if a rectangle type has no size

make_rect <- function(x, y, w, h) {     # assumes x, y are the CENTRE of the rectangle
  st_polygon(list(cbind(x + c(-1, 1, 1, -1, -1) * w/2,
                        y + c(-1, -1, 1, 1, -1) * h/2)))
}

cells <- st_sf(cells,
               geometry = st_sfc(pmap(list(cells$rectangle_lon, cells$rectangle_lat,
                                           cells$width, cells$height), make_rect),
                                 crs = 4326))

domain_valid <- st_make_valid(domain)
cells <- cells[lengths(st_intersects(cells, domain_valid)) > 0, ]  # keep overlapping cells

#### Effort inside the domain, without st_intersection ####

clip_effort <- function(effort) {
  effort * coverage_fraction(effort, domain_valid)[[1]]   # weight pixels by fraction inside
}

cells$total_mobile  <- exact_extract(GFW_mobile, cells, "sum")
cells$total_static  <- exact_extract(GFW_static, cells, "sum")
cells$inside_mobile <- exact_extract(clip_effort(GFW_mobile), cells, "sum")
cells$inside_static <- exact_extract(clip_effort(GFW_static), cells, "sum")

#### Join back to the landings ####

EU_region <- EU_data %>%
  inner_join(st_drop_geometry(cells),
             by = c("rectangle_type", "rectangle_lon", "rectangle_lat")) %>%
  left_join(gear) %>%
  left_join(guild)

weights <- EU_region %>%
  mutate(total   = if_else(Gear_type == "Mobile", total_mobile, total_static),
         feature = if_else(Gear_type == "Mobile", inside_mobile, inside_static),
         GFW_Scale = feature / total) %>%
  replace_na(list(GFW_Scale = 1)) %>%
  dplyr::select(GFW_Scale, EU_polygon)

#### Convert EU landings to a matrix by guild and gear ####

corrected_landings <- st_drop_geometry(EU_region) %>%
  left_join(weights) %>% 
  mutate(corrected_weight = totwghtlandg * GFW_Scale) %>%                          # Scale features effort per gear by the proportion of GFW activity by gear type in the model domain 
  group_by(Aggregated_gear, Guild, year) %>% 
  summarise(corrected_weight = sum(corrected_weight, na.rm = TRUE)) %>%       # Total within years by guild and gear
  ungroup() %>% 
  right_join(landings_target) %>%                                             # Reintroduce unrepresented combinations of gear, guild, and year
  filter(Aggregated_gear != "Dropped") %>%                                    # Ditch the unneeded gear class
  replace_na(replace = list(corrected_weight = 0)) %>%                        # Nas are actually landings of 0
  group_by(Aggregated_gear, Guild) %>% 
  summarise(corrected_weight = mean(corrected_weight, na.rm = TRUE)) %>%      # Average across years 
  ungroup() %>% 
  pivot_wider(names_from = Aggregated_gear, values_from = corrected_weight) %>% # Spread dataframe to look like a matrix
  column_to_rownames('Guild') %>%                                             # Remove character column
  as.matrix() %>%                                                             # Convert to matrix
  .[order(row.names(.)), order(colnames(.))]                                  # Alphabetise rows and columns

saveRDS(corrected_landings, "./Objects/EU landings by gear and guild.rds")

heatmap(corrected_landings)
