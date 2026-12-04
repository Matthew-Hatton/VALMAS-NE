# GFW data from https://globalfishingwatch.org/data-download/datasets/public-fishing-effort
rm(list = ls()) # reset

packages <- c("MiMeMo.tools", "data.table", "furrr", "tictoc", "raster")   # List handy packages
lapply(c(packages), library, character.only = TRUE)                           # Load packages

plan(multisession,workers = availableCores()) 

source("./Code/R Scripts/@_Region file.R")

## Unzip files ##
# zip_path <- "I:/Science/MS/users/students/Hatton_Matthew/Documents/VALMAS/VALMAS-NE/Data/GFW daily_csvs/daily.zip"
# out_dir  <- "I:/Science/MS/users/students/Hatton_Matthew/Documents/VALMAS/VALMAS-NE/Data/GFW daily_csvs"
# staging  <- file.path(out_dir, "_staging")
# 
# dir.create(staging, showWarnings = FALSE)
# unzip(zip_path, exdir = staging, junkpaths = TRUE)
# 
# year_zips <- list.files(staging, pattern = "\\.zip$", full.names = TRUE, recursive = TRUE)
# print(basename(year_zips))  # check you see all 8 years
# 
# future_walk(
#   year_zips,
#   ~ unzip(.x, exdir = out_dir, junkpaths = TRUE,overwrite = T),
#   .progress = TRUE
# )

Files <- data.frame(File = list.files(path = "./Data/GFW daily_csvs",
                                      pattern = "\\.csv$", full.names = TRUE)) %>%
  mutate(Date = str_extract(File, "\\d{4}-\\d{2}-\\d{2}")) %>%   # pull out YYYY-MM-DD
  separate(Date, into = c("Year", "Month", "Day"), sep = "-", remove = FALSE)

target <- raster(xmn = W, xmx = E, ymn = S, ymx = N, res = c(0.01, 0.01), vals = NA)

#### Limit to the obervations of interest ###
Effort <- future_map(Files$File, ~ {                                               # For each csv
  read.csv(.x) %>%                                                               # Read in
    mutate(lat_bin = cell_ll_lat + 0.005,
           lon_bin = cell_ll_lon + 0.005,
           geartype = case_when(geartype %in% c("fixed_gear", "set_longlines", "set_gillnets", "pots_and_traps") ~ "static_gear",
                                geartype %in% c("trawlers", "squid_jigger", "tuna_purse_seines", "other_purse_seines",
                                                "purse_seines", "drifting_longlines", "dredge_fishing", "pole_and_line",
                                                "other_seines", "seiners","fishing") ~ "mobile_gear"), # Classify gears
           flag = ifelse(!flag %in% c("GBR", "DNK", "NOR", "NLD", "DEU", "BEL", "FRA", "IRL", "FRO", "ISL"), "REST", flag)) %>%       # Simplify flags of interest
    filter(between(lat_bin, S, N),
           between(lon_bin, W, E)) %>%
    group_by(lat_bin, lon_bin, flag, geartype, date) %>% 
    summarise(fishing_hours = sum(fishing_hours, na.rm = TRUE)) %>% 
    ungroup() %>% 
    pivot_wider(names_from = geartype, values_from = fishing_hours) %>% 
    as.data.frame()     
},          # Get each fishing gear as a column
.progress = TRUE) %>%
  rbindlist(fill = TRUE)



setDT(Effort)                                                                 # Convert to data.table for speed

Effort <- Effort[, Year := year(date)][                                      # Extract year from date column
  , lapply(.SD, sum, na.rm = TRUE),                                           # Sum values
  by = .(lon_bin, lat_bin, flag, Year),                                       # By pixel, nation, gear, and year
  .SDcols = c("mobile_gear", "static_gear")] %>%                              # For each gear 
  as.data.frame()                                                             # Convert to data frame to play nicely with rasters
saveRDS(Effort,"./Objects/fishing/Effort.RDS")
#### Make rasters ####

vars <- c("mobile_gear", "static_gear")

tic()
map(c("GBR", "DNK", "NOR", "NLD", "DEU", "BEL", "FRA", "IRL", "FRO", "ISL", "REST"), ~{                                               # For each flag
  
  data <- filter(Effort, flag == .x)                                          # Limit to one in turn
  
  print(glue::glue("Now processing {.x}"))                                    # Keeping track
  
  new <- map(vars, ~ {                                                        # Then for each fishing variable
    dplyr::select(data, c("lon_bin", "lat_bin", "Year", all_of(.x))) %>%      # Select it along with spatial and temporal variables
      split(f = .$Year) %>%                                                     # Split by year so we get one raster per time step
      map(function(x, target, var) {                                            # For each year
        
        raster <- target                                                        # Take the target grid
        cells <- cellFromXY(target, x[,c("lon_bin", "lat_bin")])                # Find which cells on the grid our observations fall on
        raster[cells] <- x[,var]                                                # Copy over the data
        return(raster)},                                                        # Return an updated raster
        target = target, var = .x) %>%                                            # Specify the target raster
      brick() }, data = data)                                                   # And bind each year into a raster brick of one variable for one flag
  
  print(glue::glue("Now saving {.x}"))                                        # Keeping track
  
  future_map2(new, paste0(.x, "_", vars), ~ {                                 # Then save to netcdf
    writeRaster(.x, filename = paste0("./Data/GFW daily_csvs/", .y, ".nc"), overwrite = TRUE, # Building a name from flag and variable
                format = "CDF", varname= .y, varunit = "Hours", xname = "Longitude",
                yname="Latitude", zname = "Year") }, .progress = T)
  
})
toc()

#### Combine Files ####
netcdfs <- list.files(path = "./Data/GFW daily_csvs", pattern = "\\.nc$", full.names = TRUE) # Get a list of files to import
years <- sort(unique(Effort$Year))

blank <- unique(raster::getValues(target))                                    # Value used for empty cells
stopifnot(length(blank) == 1)                                                 # target must be a constant blank grid

# The base file must contain all years
base_flag <- sub("_(mobile|static)_gear\\.nc$", "", basename(netcdfs[1]))
stopifnot(setequal(Effort$Year[Effort$flag == base_flag], years))

stopifnot(file.copy(netcdfs[1], "./Objects/GFW.nc", overwrite = TRUE))        # Use a copy of the first file as the base

out <- nc_open("./Objects/GFW.nc", write = TRUE)
base_name <- setdiff(names(out$var), "crs")
target_dims <- out$var[[base_name]]$dim
stopifnot(target_dims[[3]]$len == length(years))

for (f in netcdfs[-1]) {                                                      # Add each remaining variable in turn
  message("Processing ", f)
  src <- nc_open(f)
  vname <- setdiff(names(src$var), "crs")
  v <- src$var[[vname]]
  
  # Check that the longitude and latitude match
  same_grid <- isTRUE(all.equal(lapply(v$dim[1:2], `[[`, "vals"),
                                lapply(target_dims[1:2], `[[`, "vals")))
  if (!same_grid) stop("Grid doesn't match: ", f)
  
  # Work out which years this file's layers represent
  flag_name <- sub("_(mobile|static)_gear$", "", vname)
  file_years <- sort(unique(Effort$Year[Effort$flag == flag_name]))
  stopifnot(length(file_years) == v$dim[[3]]$len)
  
  # Put each layer in the correct year, leaving missing years blank
  full <- array(blank, dim = sapply(target_dims, `[[`, "len"))
  full[, , match(file_years, years)] <- ncvar_get(src, vname, collapse_degen = FALSE)
  
  new_var <- ncvar_def(vname, units = v$units, dim = target_dims,
                       missval = v$missval, prec = v$prec)
  out <- ncvar_add(out, new_var)                                              # Keep the updated object
  ncvar_put(out, vname, full)
  ncatt_put(out, vname, "grid_mapping", "crs")                                # Link to the map projection
  
  nc_close(src)
}

ncvar_put(out, "Year", years)                                                 # Replace layer numbers with actual years
nc_close(out)

#### Check ####
foo <- nc_open("./Objects/GFW.nc")
print(names(foo$var))       
print(length(names(foo$var)))  # Should be crs plus 22 variables
print(foo$dim$Year$vals)                                                      # Should be 2012 to 2019
nc_close(foo)