# Script to compare new targets against old

rm(list = ls())

library(tidyverse)
library(StrathE2E2)
library(patchwork)


dir_1970 <- "C:/Users/psb22188/AppData/Local/R/win-library/4.5/StrathE2E2/extdata/Models/North_Sea/1970-1999/Target/annual_observed_NORTH_SEA_1970-1999.csv"
dir_2003 <- "C:/Users/psb22188/AppData/Local/R/win-library/4.5/StrathE2E2/extdata/Models/North_Sea/2003-2013/Target/annual_observed_NORTH_SEA_2003-2013.csv"
dir_2010 <- "./Models/North_Sea/2010-2019-CNRM-ssp126/Target/annual_observed_NORTH_SEA_2010-2019-CNRM-ssp126.csv"

e2e_compare_targets <- function(model1_target_dir, model2_target_dir,
                                label1 = "Model 1", label2 = "Model 2",
                                out_file){
  
  # ---- Read data ----
  prep <- function(path) {
    df <- read.csv(path)
    
    use_col <- grep("^use", names(df), ignore.case = TRUE)
    needed  <- c("Name", "Annual_measure", "SD_of_measure", "Units")
    if (length(use_col) != 1 || !all(needed %in% names(df))) {
      stop("Unexpected column names in ", path,
           "\nColumns found: ", paste(names(df), collapse = ", "))
    }
    
    tibble(
      Name  = trimws(df$Name),
      value = df$Annual_measure,
      sd    = df$SD_of_measure,
      units = as.character(df$Units),
      use   = df[[use_col]],
      id    = seq_len(nrow(df))
    ) %>%
      filter(!is.na(Name), Name != "") %>%
      arrange(desc(coalesce(use, 0))) %>%      # if a name repeats, keep the "used" row
      distinct(Name, .keep_all = TRUE) %>%
      arrange(id) %>%
      select(-id)
  }
  
  # ---- Join, group and build text labels ----
  fmt <- function(x) {
    vapply(x, function(v) {
      if (is.na(v)) return("missing")
      format(signif(v, 3), big.mark = ",", trim = TRUE,
             scientific = v != 0 && abs(v) < 0.001)
    }, character(1))
  }
  
  wide <- full_join(prep(model1_target_dir), prep(model2_target_dir),
                    by = "Name", suffix = c("_1", "_2")) %>%
    mutate(
      Group = case_when(
        grepl("io_ratio$", Name)                                   ~ "Inshore/Offshore\nnutrient conc",
        grepl("_pb$", Name)                                        ~ "P/B\nratios",
        grepl("land_livewt$", Name)                                ~ "Landings &\ndiscards",
        grepl("Contotal_(bird|seal|ceta)|Prop.*(bird|seal|ceta)$", Name) ~ "Bird &\nmammal diets",
        grepl("discardp$|(bird|seal|ceta)disc$", Name)             ~ "Landings &\ndiscards",
        grepl("_x_|NDJF|MJJA", Name)                               ~ "Nutrients",
        grepl("exud_C_kelp|kelp_NC|Denitrif|beachcast", Name)      ~ "Kelp &\nnitrogen",
        grepl("^Obs_Con", Name)                                    ~ "Consumption",
        grepl("P$|maxbenth", Name)                                 ~ "Production",
        TRUE                                                       ~ "Other" # should be empty, just used to check if any didn't match up
      ),
      base      = ifelse(!is.na(value_1) & value_1 != 0, abs(value_1), NA_real_),
      both_zero = coalesce(value_1 == 0 & value_2 == 0, FALSE),
      change_txt = case_when(
        is.na(value_1) | is.na(value_2) ~ "",
        value_1 == value_2              ~ "(no change)",
        value_1 == 0                    ~ "(from zero)",
        TRUE ~ sprintf("(%+.0f%%)", 100 * (value_2 - value_1) / abs(value_1))
      ),
      units = coalesce(units_2, units_1),
      units_flag = ifelse(!is.na(units_1) & !is.na(units_2) & units_1 != units_2,
                          " UNITS DIFFER", ""),
      text = paste0(fmt(value_1), " \u2192 ", fmt(value_2), " ", coalesce(units, ""),
                    "  ", change_txt, units_flag)
    )
  
  wide$Name <- factor(wide$Name, levels = rev(wide$Name))
  
  # ---- Percentage change from the first period ----
  pct <- function(v, v1, base, both_zero) ifelse(both_zero, 0, 100 * (v - v1) / base)
  
  long <- bind_rows(
    wide %>% transmute(Name, Group, Period = label1,
                       x = pct(value_1, value_1, base, both_zero),
                       xsd = 100 * sd_1 / base, use = use_1),
    wide %>% transmute(Name, Group, Period = label2,
                       x = pct(value_2, value_1, base, both_zero),
                       xsd = 100 * sd_2 / base, use = use_2)
  ) %>%
    mutate(
      Use = ifelse(coalesce(use, 0) == 1, "Used", "Not used"),
      off = !is.na(x) & (x > 200 | x < -100),
      x   = pmin(pmax(x, -100), 200),       # pin extreme values to the edge
      xsd = ifelse(off, NA, xsd)
    ) # use is called differenty things across files
  
  # ---- Plotting ----
  periods <- c(label1, label2)
  
  make_column <- function(groups) {
    d   <- long %>% filter(Group %in% groups) %>% mutate(Group = factor(Group, levels = groups))
    txt <- wide %>% filter(Group %in% groups) %>% mutate(Group = factor(Group, levels = groups))
    
    # first period sits just above the row centre, second just below
    layers <- unlist(lapply(1:2, function(i) {
      di <- d %>% filter(Period == periods[i], !is.na(x))
      shift <- position_nudge(y = c(0.17, -0.17)[i])
      list(
        geom_errorbar(data = di, aes(xmin = x - xsd, xmax = x + xsd),
                      orientation = "y", width = 0.25, linewidth = 0.6,
                      position = shift, na.rm = TRUE, show.legend = FALSE),
        geom_point(data = di, size = 2.4, stroke = 0.9,
                   position = shift, show.legend = TRUE)
      )
    }), recursive = FALSE)
    
    ggplot(d, aes(x = x, y = Name, colour = Period)) +
      geom_vline(xintercept = 0, colour = "grey50", linetype = "dashed") +
      layers +
      # actual values on the rhs
      annotate("rect", xmin = 212, xmax = Inf, ymin = -Inf, ymax = Inf, fill = "grey97") +
      geom_text(data = txt, aes(x = 220, y = Name, label = text),
                inherit.aes = FALSE, hjust = 0, size = 3.1, colour = "grey15") +
      facet_grid(Group ~ ., scales = "free_y", space = "free_y") +
      scale_y_discrete(labels = function(n) sub("^Obs_", "", n)) +
      scale_x_continuous(breaks = c(-100, 0, 100, 200),
                         labels = c("-100%", "0", "+100%", "+200%")) +
      scale_colour_manual(values = setNames(c("#0072B2", "#E69F00"), periods),
                          limits = periods) +
      coord_cartesian(xlim = c(-110, 520)) +
      labs(x = paste("Change from", label1), y = NULL,
           colour = "Period") +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid.minor = element_blank(),
        panel.border     = element_rect(colour = "grey80", fill = NA),
        panel.spacing    = unit(0.6, "lines"),
        strip.background = element_rect(fill = "grey93", colour = NA),
        strip.text.y     = element_text(angle = 0, face = "bold"),
        axis.text.y      = element_text(colour = "grey10")
      )
  }
  
  left  <- c("Production", "P/B\nratios", "Consumption", "Kelp &\nnitrogen",
             "Inshore/Offshore\nnutrient conc", "Other")
  right <- c("Bird &\nmammal diets", "Landings &\ndiscards", "Nutrients")
  
  fig <- (make_column(left) | make_column(right)) +
    plot_layout(guides = "collect") +
    plot_annotation(
      title    = paste("Target data comparison:", label1, "vs", label2),
      theme = theme(plot.title    = element_text(face = "bold", size = 18),
                    plot.subtitle = element_text(colour = "grey35", size = 12))
    ) &
    theme(legend.position = "top")
  
  # ---- Save ----
  dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
  
  n_left  <- sum(wide$Group %in% left)
  n_right <- sum(wide$Group %in% right)
  
  ggsave(out_file, fig, width = 22,
         height = 3 + 0.33 * max(n_left, n_right),
         dpi = 300, bg = "white", limitsize = FALSE)
  
  invisible(list(plot = fig, data = wide))
}


# ---- Run ----
res <- e2e_compare_targets(dir_1970, dir_2010,
                           label1 = "1970-1999", label2 = "2010-2019",out_file = "./Figures/target/targetComparison.png")
