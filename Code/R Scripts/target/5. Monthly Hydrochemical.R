rm(list = ls())

library(tidyverse)

source("./Code/R Scripts/@_Region file.R")

ICES <- read.csv("./Data/ICES/ICES.csv") # file already cropped to region and data is 2010-2019 from ICES data portal

## surface nitrate
# names are weird so pull vars based on position
nit_chl <- ICES %>% 
  subset(select = c(
  4:6,        # date, lon, lat
  17,         # depth
  75,         # nitrate
  87,         # Ammonium
  113         # chlorophyll a
)) %>% 
  rename(Date = yyyy.mm.ddThh.mm.ss.sss,
         Longitude = Longitude..degrees_east.,
         Latitude = Latitude..degrees_north.,
         Depth = Depth..ADEPZZ01_ULAA...m.,
         Nitrate = Nitrate..NTRAZZXX_UPOX...umol.l.,
         Chlorophyll = Chlorophyll.a..CPHLZZXX_UGPL...ug.l.,
         Ammonia = Ammonium..AMONZZXX_UPOX...umol.l.)

# fix dates
d <- as.Date(nit_chl$Date, format = "%Y-%m-%d")

nit_chl$year  <- as.integer(format(d, "%Y"))
nit_chl$month <- as.integer(format(d, "%m"))
nit_chl$day   <- as.integer(format(d, "%d"))

nit_chl_means <- nit_chl %>% 
  filter(Depth <= DDepth) %>% # get rid of anything outside of domain
  mutate(zone = ifelse(Depth <= SDepth, "surface", "deep")) %>%  # classify domain zone
  group_by(month, zone) %>% 
  summarise(
    medianNit = median(Nitrate, na.rm = TRUE),
    lowerNit  = quantile(Nitrate, 0.17, na.rm = TRUE, names = FALSE),
    upperNit  = quantile(Nitrate, 0.83, na.rm = TRUE, names = FALSE),
    medianChl = median(Chlorophyll, na.rm = TRUE),
    lowerChl  = quantile(Chlorophyll, 0.17, na.rm = TRUE, names = FALSE),
    upperChl  = quantile(Chlorophyll, 0.83, na.rm = TRUE, names = FALSE),
    medianAmm = median(Ammonia, na.rm = TRUE),
    lowerAmm  = quantile(Ammonia, 0.17, na.rm = TRUE, names = FALSE),
    upperAmm  = quantile(Ammonia, 0.83, na.rm = TRUE, names = FALSE),
    .groups = "drop") %>% 
  ungroup() %>%
  pivot_longer(-c(month, zone),
               names_to = c(".value", "var"),
               names_pattern = "(median|lower|upper)(Nit|Chl|Amm)") %>%
  mutate(Variable = paste(zone,
                          recode(var, Nit = "nitrate", Chl = "chlorophyll", Amm = "ammonia"),
                          sep = "_")) %>%
  arrange(Variable, month) %>%
  transmute(Month = month.abb[month],
            Variable,
            median,
            lower_centile = lower,
            upper_centile = upper)
  
write.csv(nit_chl_means,"./Objects/target/monthly_nit_chl_amm.csv",row.names = F)

# plot
plot_dat <- nit_chl_means %>%
  separate(Variable, into = c("zone", "var"), sep = "_") %>%
  mutate(month = match(Month, month.abb),
         zone  = factor(zone, levels = c("surface", "deep"),
                        labels = c("Surface", "Deep")),
         var   = factor(var, levels = c("nitrate", "chlorophyll","ammonia"),
                        labels = c("Nitrate (mmol N/m³)",
                                   "Chlorophyll a (mg/m³)",
                                   "Ammonia (mmol N/m³)")))

p <- ggplot(plot_dat, aes(month, median, colour = zone, fill = zone)) +
  geom_ribbon(aes(ymin = lower_centile, ymax = upper_centile),
              alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ var, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = 1:12, labels = month.abb,
                     expand = expansion(mult = 0.02)) +
  scale_colour_manual(values = c(Surface = "#e6850e", Deep = "#08519c"),
                      aesthetics = c("colour", "fill")) +
  labs(x = NULL, y = NULL, colour = NULL, fill = NULL,
       title = "North Sea seasonal cycle, 2010–2019",
       caption = "Lines: monthly median. Shading: 17th–83rd percentile.") +
  theme_bw(base_size = 13) +
  theme(legend.position = "top",
        panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = "grey92"))

p
ggsave("./Figures/target/MonthlyTargetSeasonal.png", p, width = 8, height = 6, dpi = 300)