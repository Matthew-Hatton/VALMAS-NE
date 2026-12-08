rm(list = ls()) # reset

source("./Code/R Scripts/@_Region file.R")

library(dplyr)
library(tibble)
library(lubridate)
library(sf)
library(units)

period      <- 2011:2019
year_col    <- "Year"      # year column in WhalesInDomainAllYears.csv
catch_col   <- "Catch"     # column holding number of whales caught

## ---- inputs ---------------------------------------------------------------
target_template <- read.csv("C:/Users/psb22188/AppData/Local/R/win-library/4.5/StrathE2E2/extdata/Models/North_Sea/2003-2013/Target/annual_observed_NORTH_SEA_2003-2013.csv")

domain <- readRDS("./Objects/domain/Domains.rds")

# inshore + offshore area, forced to plain numeric m2
domain_area <- sum(st_area(domain)) %>%
  set_units("m^2") %>%
  drop_units()

nitrogen_WW <- read.csv("./Objects/fishing/nitrogen_WW_conversions.csv")

## ---- whaling --------------------------------------------------------------
whaling <- read.csv("./Objects/fishing/whaling/WhalingInDomain.csv") %>%
  filter(between(year(date), min(period), max(period)))

whaling_cropped <- read.csv("./Objects/fishing/whaling/WhalesInDomainAllYears.csv")

cet_WW_N <- as.numeric(nitrogen_WW$Cetaceans)[1]   # mmol N per g WW

# If there is no year column but there is a date column, derive the year
if (!year_col %in% names(whaling_cropped) && "date" %in% names(whaling_cropped)) {
  whaling_cropped[[year_col]] <- year(as.Date(whaling_cropped$date))
}
stopifnot(year_col %in% names(whaling_cropped),
          catch_col %in% names(whaling_cropped),
          "Species" %in% names(whaling_cropped))

# mean mass per individual, tonnes WW (rough, adult averages)
mass_lookup <- tibble::tribble(
  ~Species, ~mass_t,
  "TBlue",  100,    # (Antarctic) true blue
  "PBlue",  50,     # pygmy blue
  "Fin",    50,
  "Spm",    25,     # sperm
  "Hbk",    30,     # humpback
  "Sei",    17.5,
  "Bryd",   15,     # Bryde's
  "CMi",    6,      # common minke
  "AMi",    7,      # Antarctic minke
  "Gray",   20,
  "Bhd",    60,     # bowhead
  "Ri",     40,     # right whales
  "Bot",    6,      # northern bottlenose whale (Hyperoodon)
  "Ki",     4,      # killer whale
  "Pi",     2,      # pilot whale
  "BBk",    11      # Baird's beaked whale
)

whaling_mass <- whaling_cropped %>%
  rename(Year_ = all_of(year_col), Catch_ = all_of(catch_col)) %>%
  filter(Species != "Total") %>%                 # drop summed rows to avoid double counting
  left_join(mass_lookup, by = "Species")

# Unsp / Oth have no mass: use the catch-weighted mean of the identified animals
known <- whaling_mass %>% filter(!is.na(mass_t))
mean_mass_known <- sum(known$Catch_ * known$mass_t, na.rm = TRUE) /
  sum(known$Catch_, na.rm = TRUE)

whaling_mass <- whaling_mass %>%
  mutate(mass_t    = coalesce(mass_t, mean_mass_known),
         biomass_t = Catch_ * mass_t)

## ---- annual catch (t WW per year) -----------------------------------------
# Sum within each year then average
annual_catch <- tibble(Year_ = period) %>%
  left_join(whaling_mass %>%
              group_by(Year_) %>%
              summarise(biomass_t = sum(biomass_t, na.rm = TRUE), .groups = "drop"),
            by = "Year_") %>%
  mutate(biomass_t = coalesce(biomass_t, 0))

catch_CT_t <- mean(annual_catch$biomass_t)       # t WW per year

## ---- nitrogen flux: mmol N m-2 y-1 ----------------------------------------
# t WW -> g WW (1e6), x mmol N per g WW, / area in m2
N_mmol_m2_y <- catch_CT_t * 1e6 * cet_WW_N / domain_area
cat("\n\nWhaling N (mmol N m-2 y-1): ", N_mmol_m2_y, "\n")

## ---- update --------------------------------------------------------
target_template[nrow(target_template),1] = N_mmol_m2_y # whaling is last
target_template[nrow(target_template),8] = "2011-2019"
target_template[nrow(target_template),9] = "Extracted and cropped to the StrathE2E North Sea domain from the International Whaling Comission."

## ---- annual PP --------------------------------------------------------
# ## from Capuzzo, Elisa, et al. "A decline in primary production in the North Sea over 25 years, associated with reductions in zooplankton abundance and fish stock recruitment." Global change biology 24.1 (2018): e352-e364.
# capuzzo_mean <- 234
# capuzzp_sd <- 17
# 
# mmN_mean_PP <- 234 * 12.56814 # C:N = 106:16 -> 1000/12.01 (atomic mass of carbon) * 16/106 (Redfield ratio) = 12.56814
# mmN_sd_PP <- 17 * 12.56814

# From remote sensing data
PP <- read.csv("./Objects/target/PP_target_North_Sea.csv")

target_template[1,1] = PP$Annual_measure
target_template[1,2] = PP$SD_of_measure
target_template[1,8] = PP$Time_period
target_template[1,9] = PP$Source

## ---- chlorophyll --------------------------------------------------------
targets <- read.csv(stringr::str_glue("./Objects/target/CHLa_target_{implementation}.csv"))

monthly_template <- read.csv("C:/Users/psb22188/AppData/Local/R/win-library/4.5/StrathE2E2/extdata/Models/North_Sea/2003-2013/Target/monthly_observed_NORTH_SEA_2003-2013.csv") %>%
  filter(!Variable %in% targets$Variable)

monthly_new <- bind_rows(monthly_template, targets) 

write.csv(monthly_new, paste0("C:/Users/psb22188/AppData/Local/R/win-library/4.5/StrathE2E2/extdata/Models/North_Sea/",start_year,"-",end_year,"-",forcing,"-",ssp,"/Target/monthly_observed_NORTH_SEA_",start_year,"-",end_year,"-",forcing,"-",ssp,".csv"),
          row.names = F)
fn = paste0("C:/Users/psb22188/AppData/Local/R/win-library/4.5/StrathE2E2/extdata/Models/North_Sea/",start_year,"-",end_year,"-",forcing,"-",ssp,"/Target/monthly_observed_NORTH_SEA_2003-2013.csv")
if (file.exists(fn)){
  unlink(fn)
}
## ---- production rates --------------------------------------------------------
# some of these look quite different compared to the 1970s values.
# I will put them in then make a comparison script which will compare all targets.
production <- read.csv("./Objects/target/ProductionRates.csv")

target_template[4,1] <- production %>% 
  filter(Guild == "Zooplankton omnivorous") %>% 
  .$mmN_m2

target_template[5,1] <- production %>% 
  filter(Guild == "Zooplankton carnivore") %>% 
  .$mmN_m2

target_template[7,1] <- production %>% 
  filter(Guild == "Demersal (non quota)") %>% 
  .$mmN_m2

target_template[9,1] <- production %>% 
  filter(Guild == "Benthos carnivore/scavenge feeder") %>% 
  .$mmN_m2

target_template[10,1] <- production %>% 
  filter(Guild == "Birds") %>% 
  .$mmN_m2

target_template[11,1] <- production %>% 
  filter(Guild == "Pinnipeds") %>% 
  .$mmN_m2

target_template[12,1] <- production %>% 
  filter(Guild == "Cetacean") %>% 
  .$mmN_m2

target_template[c(4,5,6,9:12),]$Time_period <- "2010-2019"
target_template[c(4,5,6,9:12),]$Source <- "ICES 2015"

## ---- diet data ----------------------------------------------
# Romagoni 2019 states that most ecopath North Sea models are built for the year 1991 because this was the year a large
# effort for stomach content analysis. It's referred to as 'the year of the stomach'.
# Mike's 1970s model uses this data - so do multiple present day ecopath models, so here we take those values.
diet_1970 <- read.csv("C:/Users/psb22188/AppData/Local/R/win-library/4.5/StrathE2E2/extdata/Models/North_Sea/1970-1999/Target/annual_observed_NORTH_SEA_1970-1999.csv") %>% 
  .[20:32,]

target_template[20:32,] <- diet_1970
target_template[20:32,]$Time_period <- paste0(target_template[20:32,]$Time_period, "_as_substitute")
target_template[20:32,]$Source <- paste0(target_template[20:32,]$Source, "/ICES_2015")

## ---- winter nutrients ----------------------------------------------
winter_nut <- read.csv("./Objects/target/AmmNit Winter Concentrations.csv")
target_template[71,1] <- winter_nut$TotalNut[1]
target_template[69,1] <- winter_nut$TotalNut[2]
target_template[67,1] <- winter_nut$TotalNut[3]
target_template[65,1] <- winter_nut$TotalNut[4]
# names
target_template$Time_period[71] <- "2015-2020"
target_template$Time_period[69] <- "2015-2020"
target_template$Time_period[67] <- "2015-2020"
target_template$Time_period[65] <- "2015-2020"

target_template$Source[71] <- "OSPAR"
target_template$Source[69] <- "OSPAR"
target_template$Source[67] <- "OSPAR"
target_template$Source[65] <- "OSPAR"

write.csv(target_template,paste0("C:/Users/psb22188/AppData/Local/R/win-library/4.5/StrathE2E2/extdata/Models/North_Sea/",start_year,"-",end_year,"-",forcing,"-",ssp,"/Target/annual_observed_NORTH_SEA_",start_year,"-",end_year,"-",forcing,"-",ssp,".csv"),
          row.names = F)