# PB ratios taken from 10.13140/RG.2.2.31198.59208 ecopath model of the North Sea
# sense check values from Mackinson and Daskalov 2007 (the values used in the original 1970-1990s North Sea model).
rm(list = ls()) # reset

library(tidyverse)

ecopath_groups <- read.csv("./Objects/target/north_sea_ecopath_groups_large.csv") %>%
  rename(Biomass = B..t.km..) %>% # naming is bad in original
  rename(PB = P.B...year.) %>%
  mutate(Production = PB*Biomass) %>% # t/km2/year
  subset(select = c(Group.name,Production,PB))

# One guild per se2e Groupname: the most common guild wins, so joins don't duplicate rows
guild_lookup <- read.csv("./Data/MiMeMo fish guilds.csv") %>%
  filter(!is.na(Groupname)) %>%
  count(Groupname, Guild) %>%
  group_by(Groupname) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(Groupname, Guild)

# Guild names don't match, so define my own table
name_map <- tribble(
  ~Group.name,                                       ~Groupname,            ~Guild_manual,
  "Baleen whales",                                   NA,                    "Cetacean",
  "Toothed whales",                                  NA,                    "Cetacean",
  "Seals",                                           NA,                    "Pinnipeds",
  "Diving seabirds",                                 NA,                    "Birds",
  "Surface-feeding seabirds",                        NA,                    "Birds",
  # Sharks and rays
  "Juvenile sharks",                                 "Sharks and dogfish",  NA,
  "Spurdog",                                         "Spurdog",             NA,
  "Large piscivorous sharks",                        "Sharks and dogfish",  NA,
  "Small sharks",                                    "Sharks and dogfish",  NA,
  "Juvenile rays",                                   "Skates and rays",     NA,
  "Starry ray + others",                             "Skates and rays",     NA,
  "Thornback & Spotted ray",                         "Skates and rays",     NA,
  "Skate + cuckoo ray",                              "Skates and rays",     NA,
  # Gadoids
  "Cod (juvenile 0-2)",                              "Atlantic cod",        NA,
  "Cod (adult)",                                     "Atlantic cod",        NA,
  "Whiting (juvenile 0-1)",                          "Whiting",             NA,
  "Whiting (adult)",                                 "Whiting",             NA,
  "Haddock (juvenile 0-1)",                          "Haddock",             NA,
  "Haddock (adult)",                                 "Haddock",             NA,
  "Saithe (juvenile 0-3)",                           "Saithe",              NA,
  "Saithe (adult)",                                  "Saithe",              NA,
  "Hake",                                            "Hake",                NA,
  "Blue whiting",                                    "Blue whiting",        NA,
  "Norway pout",                                     "Norway pout",         NA,
  "Other gadoids (large)",                           "Ling",                NA,
  "Other gadoids (small)",                           "Poor cod",            NA,
  # Other demersal
  "Monkfish",                                        "Anglerfish",          NA,
  "Gurnards",                                        "Gurnards",            "Demersal (quota limited)",
  # Pelagic
  "Herring (juvenile 0-1)",                          "Herring",             NA,
  "Herring (adult)",                                 "Herring",             NA,
  "Sprat",                                           "Sprat",               NA,
  "Mackerel",                                        "Mackerel",            NA,
  "Horse mackerel",                                  "Horse mackerel",      NA,
  "Sandeels",                                        "Sandeels",            NA,
  # Flatfish
  "Plaice",                                          "Plaice",              NA,
  "Dab",                                             "Dab",                 NA,
  "Long-rough dab",                                  "Long rough dab",      NA,
  "Flounder",                                        "Flounder",            NA,
  "Sole",                                            "Sole",                NA,
  "Lemon sole",                                      "Lemon sole",          NA,
  "Witch",                                           "Witch flounder",      NA,
  "Turbot",                                          "Turbot",              NA,
  "Megrim",                                          "Megrim",              NA,
  "Halibut",                                         "Atlantic halibut",    NA,
  "Dragonets",                                       "Dragonet",            NA,
  "Catfish (Wolf-fish)",                             "Wolffish",            NA,
  "Large demersal fish",                             NA,                    "Demersal (non quota)",
  "Small demersal fish",                             NA,                    "Demersal (non quota)",
  "Miscellaneous filterfeeding pelagic fish",        NA,                    "Planktivore",
  # Invertebrates
  "Squid & cuttlefish",                              "Squids nei",          NA,
  "Carnivorous zooplankton",                         NA,                    "Zooplankton carnivore",
  "Herbivorous & Omnivorous zooplankton (copepods)", NA,                    "Zooplankton omnivorous",
  "Large crabs",                                     "Edible crab",         NA,
  "Nephrops",                                        "Norway lobster",      NA,
  "Shrimp",                                          "Common shrimp",       NA
)

ecopath_groups <- ecopath_groups %>%
  left_join(name_map,     by = "Group.name") %>%
  left_join(guild_lookup, by = "Groupname") %>%
  mutate(Guild = coalesce(Guild_manual, Guild)) %>%
  select(-Guild_manual) %>%
  relocate(Guild, Groupname, .after = Group.name)


## Group by guild to make a mean production for that guild.
pb_per_guild <- ecopath_groups %>%
  group_by(Guild) %>%
  summarise(meanPB = mean(PB))
