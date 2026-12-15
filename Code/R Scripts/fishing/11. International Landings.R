
## Combine EU and Norwegian landings, then inflate by missing Russian landings to get International landings

#### Set up ####

rm(list=ls())                                                               # Wipe the brain

packages <- c("tidyverse")                                                  # List packages
lapply(packages, library, character.only = TRUE)                            # Load packages

domain_size <- readRDS("./Objects/domain/Domains.rds") %>%                         # We need landings as tonnes per m^2
  sf::st_union() %>% 
  sf::st_area() %>% 
  as.numeric()

Guilds <- unique(read.csv("./Data/MiMeMo fish guilds.csv")$Guild)           # Get vector of guilds

Inflation <- readRDS("./Objects/fishing/ICES landings inflation.rds") %>%           # Rule to convert non-russian to international landings from ICES
  right_join(data.frame(Guild = Guilds)) %>%                                # Introduce missing guilds
  replace_na(replace = list(Inflation = 1)) %>%                             # Any unrepresented guild shouldn't be inflated
  arrange(Guild)                                                            # Alphabetise to match matrices later

IMR <- readRDS("./Objects/fishing/IMR landings by gear and guild.rds")              # Import corrected IMR landings

EU <- readRDS("./Objects/fishing/EU landings by gear and guild.rds")                # Import corrected EU landings

#### Combine EU and IMR landings then inflate to international ####

International <- t(((EU + IMR) *                                            # Sum EU and IMR landings
                      Inflation$Inflation)) /                                 # then inflate by Russian activity                                            # add seals
  domain_size                                            # and convert to per m^2

International["Seines", "Macrophyte"] <- 0                                  # There's one tiny bit of seaweed we think should be removed.

heatmap(International)

saveRDS(International, "./Objects/fishing/International landings.rds")

write.csv(International,"./Objects/fishing/TARGET_raw_landings_t_m2_y_BARENTS_SEA_2011-2019.csv", row.names=TRUE) # Save out target data
