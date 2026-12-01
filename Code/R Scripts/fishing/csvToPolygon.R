rm(list=ls())                                                                 # Wipe the brain

packages <- c("tidyverse", "exactextractr", "raster", "furrr")                # List handy packages
lapply(c(packages), library, character.only = TRUE)  

## need to convert this to a polygon
habitats <- read.csv("./Objects/sediment/NorthSeaSediment.csv") %>% 
  st_as_sf(coords = c("X","Y"))

dx <- 1/9      # assumed cell width in degrees
dy <- 1/15     # assumed cell height in degrees

xy <- st_coordinates(habitats)

# Position of each point on the grid
col <- (xy[, 1] - min(xy[, 1])) / dx
row <- (xy[, 2] - min(xy[, 2])) / dy

# Stop if points don't fit the grid
stopifnot(max(abs(col - round(col))) < 0.01,
          max(abs(row - round(row))) < 0.01)

make_cell <- function(i, j) {
  x <- min(xy[, 1]) + (c(i, i + 1) - 0.5) * dx
  y <- min(xy[, 2]) + (c(j, j + 1) - 0.5) * dy
  st_polygon(list(cbind(x[c(1, 2, 2, 1, 1)], y[c(1, 1, 2, 2, 1)])))
}

cells <- Map(make_cell, round(col), round(row))

habitat_polys <- st_set_geometry(habitats, st_sfc(cells)) %>%
  group_by(Type, Region, Zone) %>%
  summarise(.groups = "drop") %>%      # merge cells of the same habitat
  st_set_crs(4326)                     # assumes WGS84 longitude/latitude

## check ##
plot(habitat_polys["Type"])

saveRDS(habitat_polys,"./Objects/sediment/Habitats.RDS")
