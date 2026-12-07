
# Load packages
library(readxl)
library(tidyverse)

# 1. Read in the OSPAR dataset
ospar_data <- read_excel(
  "./Data/nutrient.xlsx"
)

# 2. Filter for DIN and North Sea assessment areas
north_sea_DIN <- ospar_data %>%
  filter(
    Element == "DIN",
    str_detect(
      RegionalAssessmentArea,
      regex(
        "North Sea|Dogger Bank|Norwegian Trench|German Bight|Elbe plume|Ems plume|Humber plume|East Coast \\(permanently mixed\\)",
        ignore_case = TRUE
      )
    )
  )

# 3. Convert achieved concentrations to numeric
# The original data uses commas as decimal separators
north_sea_DIN <- ospar_data %>%
  filter(
    Element == "DIN",
    Parameter == "CONC-W",
    str_detect(
      RegionalAssessmentArea,
      regex(
        "Northern North Sea|Southern North Sea|Eastern North Sea|Dogger Bank|German Bight|Norwegian Trench|Elbe plume|Ems plume|Humber plume|East Coast \\(permanently mixed\\)",
        ignore_case = TRUE
      )
    )
  ) %>%
  mutate(
    # Convert decimal-comma values to numeric
    DIN_mmol_N_m3 = parse_number(
      as.character(ValueAchievedUpper),
      locale = locale(decimal_mark = ",")
    ),
    Threshold_mmol_N_m3 = parse_number(
      as.character(ThresholdValueUpper),
      locale = locale(decimal_mark = ",")
    )
  ) %>%
  transmute(
    AssessmentArea = str_remove(
      RegionalAssessmentArea,
      "^winter-nutrient-concentrations-qsr23-ospar-"
    ),
    Nutrient = Element,
    Season = "Winter",
    DIN_mmol_N_m3,
    Threshold_mmol_N_m3,
    Status = DescriptionParameter,
    AssessmentPeriod
  )

# Split
old_nut <- read.csv("C:/Users/psb22188/AppData/Local/R/win-library/4.5/StrathE2E2/extdata/Models/North_Sea/1970-1999/Target/annual_observed_NORTH_SEA_1970-1999.csv")[65:72,] %>% 
  filter(str_detect(Description, regex("winter", ignore_case = TRUE))) %>% 
  mutate(period = "1970-2019")

# Get splits
nit <- old_nut %>% 
  filter(str_detect(Description, regex("nitrate", ignore_case = TRUE))) %>% 
  summarise(Total = sum(Annual_measure)) %>% 
  .$Total

amm <- old_nut %>% 
  filter(str_detect(Description, regex("ammonia", ignore_case = TRUE))) %>% 
  summarise(Total = sum(Annual_measure)) %>% 
  .$Total

nit/amm # ratio is 5.277329:1

# Calculate historical proportions
old_nut <- old_nut %>%
  mutate(
    Proportion = Annual_measure / sum(Annual_measure)
  )

# Extract historical proportions
ratios <- setNames(
  old_nut$Proportion,
  old_nut$Name
)

# Apply proportions to OSPAR DIN
north_sea_DIN <- north_sea_DIN %>%
  mutate(
    Winter_nitrate_shallow =
      DIN_mmol_N_m3 * ratios["Obs_NDJF_s_nitrate"],
    
    Winter_nitrate_deep =
      DIN_mmol_N_m3 * ratios["Obs_NDJF_d_nitrate"],
    
    Winter_ammonia_shallow =
      DIN_mmol_N_m3 * ratios["Obs_NDJF_s_ammonia"],
    
    Winter_ammonia_deep =
      DIN_mmol_N_m3 * ratios["Obs_NDJF_d_ammonia"]
  ) %>% 
  pivot_longer(cols = Winter_nitrate_shallow:Winter_ammonia_deep,names_to = "AmmNit",values_to = "Value") %>% 
  group_by(AmmNit) %>% 
  summarise(TotalNut = mean(Value)) %>% 
  mutate(period = "2010-2019")

old_nut_plt <- data.frame(AmmNit = north_sea_DIN$AmmNit,
                          TotalNut = c(0.853,2.367,6.995,9.998),
                          period = "1970-1999")

plt_data <- rbind(old_nut_plt,north_sea_DIN)

ggplot() +
  geom_col(data = plt_data,aes(x = AmmNit,y = TotalNut,fill = period),position = position_dodge())

write.csv(north_sea_DIN,"./Objects/target/AmmNit Winter Concentrations.csv",row.names = F)
