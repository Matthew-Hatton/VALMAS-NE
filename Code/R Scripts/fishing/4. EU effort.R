# Calculate absolute fishing effort by gear across EU flags

#### Set up ####

rm(list=ls())                                                                 # Wipe the brain

packages <- c("tidyverse", "exactextractr", "raster", "sf")                   # List handy packages (nngeo must also be installed)
invisible(lapply(packages, library, character.only = TRUE))                   # Load packages

sf_use_s2(FALSE)                                                              # Treat lon/lat edges as straight lines, so cells follow the grid

years <- 2014:2018                                                            # Years to analyse

GFW_mobile <- brick("./Objects/GFW.nc", varname = "REST_mobile_gear") %>%     # Get mean fishing effort across years from Global fishing watch
  calc(mean, na.rm = T)

GFW_static <- brick("./Objects/GFW.nc", varname = "REST_static_gear") %>%     # For each class of gear
  calc(mean, na.rm = T)

domain <- st_transform(readRDS("./Objects/domain/Domains.rds"), crs = 4326) %>% # reproject to match EU data
  dplyr::select(-c(Shore, Elevation, area)) %>%                               # Drop unnecessary columns
  st_union() %>%                                                              # Create whole domain shape
  nngeo::st_remove_holes() %>%                                                # Drop holes so we don't accidentally lose fishing near Svalbard
  st_make_valid() %>%                                                         # Still some residual holes so make valid
  nngeo::st_remove_holes() %>%                                                # And drop again
  st_make_valid()

domain <- st_sf(geometry = st_geometry(domain))                               # Store as an sf object

gears <- read.csv("./Data/MiMeMo gears.csv")                                  # Load fishing gear classifications

gear_lookup <- distinct(gears, Gear_code, Gear_type, Aggregated_gear)
stopifnot(!anyDuplicated(gear_lookup$Gear_code))                              # Duplicate codes would double count effort

#### Import EU effort ####

file <- "./Objects/fishing/FDI_spatial_data_EU28/FDI_spatial_data_EU28/EU28/spatial_effort_tableau_pts_EU28.csv"

EU_data <- read_csv(file, show_col_types = FALSE,
                    col_types = cols(totfishdays = col_character())) %>%      # Read as text so we can inspect non-numbers
  dplyr::select(any_of(c("quarter", "icesname")),
                year, gear_type, rectangle_type, rectangle_lon,
                rectangle_lat, totfishdays) %>%
  rename(Gear_code = gear_type) %>%
  filter(year %in% years)

# Convert effort to numeric, reporting anything which isn't a number
EU_data <- mutate(EU_data, ttfshdy = suppressWarnings(as.numeric(totfishdays))) # change name to same as it was when Jack did this

EU_data <- dplyr::select(EU_data, -totfishdays)

# Attach gear classifications
EU_data <- EU_data %>%
  left_join(gear_lookup, by = "Gear_code") %>%
  filter(Aggregated_gear != "Dropped")                                        # Also removes unmatched (NA) gears

#### Build each unique rectangle ####

rect_size <- tribble(
  ~rectangle_type, ~width, ~height,                                           # Degrees longitude, latitude
  "05*05",            0.5,     0.5,
  "05*1",             1.0,     0.5,
  "1*1",              1.0,     1.0,
  "5*5",              5.0,     5.0)

missing_location <- filter(EU_data, is.na(rectangle_type) | 
                             is.na(rectangle_lon) | is.na(rectangle_lat))

EU_data <- EU_data %>%
  filter(!is.na(rectangle_type), !is.na(rectangle_lon), !is.na(rectangle_lat)) %>%
  mutate(EU_polygon = as.character(row_number()), .before = 1)

keys <- c("rectangle_type", "rectangle_lon", "rectangle_lat")

cells <- distinct(EU_data, across(all_of(keys))) %>%
  left_join(rect_size, by = "rectangle_type")

if (anyNA(cells$width)) {
  stop("Add these types to rect_size: ",
       paste(unique(cells$rectangle_type[is.na(cells$width)]), collapse = ", "))
}

make_rect <- function(x, y, w, h) {                                           # Assumes x, y are the CENTRE of the rectangle
  st_polygon(list(cbind(x + c(-1, 1, 1, -1, -1) * w/2,
                        y + c(-1, -1, 1, 1, -1) * h/2)))
}

cells <- st_sf(cells,
               geometry = st_sfc(pmap(list(cells$rectangle_lon, cells$rectangle_lat,
                                           cells$width, cells$height), make_rect),
                                 crs = 4326))


#### Locate EU effort inside the model domain ####

tictoc::tic()

# Keep rectangles whose interiors overlap the domain (not those only touching its edge)
overlaps <- st_relate(cells, domain, pattern = "T********")
cells <- cells[lengths(overlaps) > 0, ]
stopifnot(nrow(cells) > 0)

clip_effort <- function(effort) {                                             # Weight pixels by the fraction inside the domain
  effort * coverage_fraction(effort, domain)[[1]]
}

cells$total_mobile  <- exact_extract(GFW_mobile, cells, "sum")                # Effort in the whole rectangle
cells$total_static  <- exact_extract(GFW_static, cells, "sum")
cells$inside_mobile <- exact_extract(clip_effort(GFW_mobile), cells, "sum")   # Effort inside the domain
cells$inside_static <- exact_extract(clip_effort(GFW_static), cells, "sum")

corrected_effort <- EU_data %>%
  inner_join(st_drop_geometry(cells), by = keys) %>%                          # Keeps only effort in retained rectangles
  mutate(total   = if_else(Gear_type == "Mobile", total_mobile, total_static),
         feature = if_else(Gear_type == "Mobile", inside_mobile, inside_static),
         GFW_Scale = feature / total) %>%                                     # Proportion of GFW effort inside the domain
  replace_na(list(GFW_Scale = 1)) %>%                                         # As in the original, undefined scales become 1
  mutate(effort_contributions = ttfshdy * GFW_Scale * 24) %>%                 # Scale effort, and convert days to hours
  left_join(dplyr::select(cells, all_of(keys)), by = keys) %>%                # Reattach full rectangle geometry
  st_as_sf()

tictoc::toc()

message("Range of GFW_Scale:")
range(corrected_effort$GFW_Scale)

saveRDS(corrected_effort, "./Objects/EU corrected pixel fishing effort.rds")  # Save

#### Summarise ####

target <- expand.grid(Aggregated_gear = unique(gear_lookup$Aggregated_gear),  # Select gear names
                      year = years,
                      stringsAsFactors = FALSE) %>%
  filter(Aggregated_gear != "Dropped")                                        # Drop unused gears

effort_summary <- corrected_effort %>%
  st_drop_geometry() %>%                                                      # Avoid slow geometry unions when summarising
  group_by(Aggregated_gear, year) %>%                                         # By year and gear
  summarise(effort = sum(effort_contributions, na.rm = TRUE), .groups = "drop") %>% # Total the fishing effort
  drop_na() %>%                                                               # Drop unassigned gears
  right_join(target, by = c("Aggregated_gear", "year")) %>%                   # Reintroduce unobserved gears and years
  replace_na(list(effort = 0)) %>%                                            # NAs are treated as 0 effort
  group_by(Aggregated_gear) %>%
  summarise(effort = mean(effort), .groups = "drop") %>%                      # Average for each gear across years
  column_to_rownames("Aggregated_gear") %>%                                   # Remove character column
  as.matrix() %>%                                                             # Convert to matrix
  .[order(row.names(.)),]                                                     # Alphabetise rows to match other objects

effort_summary

saveRDS(effort_summary, "./Objects/fishing/EU absolute fishing effort.rds")           # Save

#### Visualise ####

library(stars)

star <- st_as_stars(GFW_mobile)    # convert GFW to stars objects for use in sf plots

plot_cells <- corrected_effort %>%                                          # Total effort per rectangle
  st_drop_geometry() %>%
  group_by(across(all_of(keys))) %>%
  summarise(ttfshdy = sum(ttfshdy, na.rm = TRUE), .groups = "drop") %>%
  left_join(dplyr::select(cells, all_of(keys)), by = keys) %>%
  st_as_sf()

ggplot() +
  geom_sf(data = domain, fill = "white", colour = "black") +
  geom_sf(data = plot_cells, aes(fill = ttfshdy), alpha = 0.3, colour = NA) +
  labs(fill = "Total Fishing Days") +
  # geom_stars(data = star) +
  # scale_fill_continuous(na.value = NA, low = "purple", high = "limegreen", trans = "sqrt") +
  NULL

ggsave("./Figures/fishing/Total Fishing Days.png")
