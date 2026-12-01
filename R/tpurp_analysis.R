library(tidyverse)
library(slider)
library(cmapplot)

#################################################
#                                               #
#                 Data Prep                     #
#                                               #
#################################################

setwd("~/GitHub/mydailytravel2024-2025")
source("R/helper_fns.R")
source("R/data_cleaning.R")


# Create base dataset for mode analyses

tpurp_analysis_base_mdt <-
  mdt %>%                            
  # Keep only travelers >= 5 years old, either through age, age bucket, or
  # school enrollment
  filter(age > 1)  %>%
  filter(distance_miles > 0) %>% 
  # Exclude trips with no mode
  filter(mode_c != "missing") %>%    # 97270
  # Put school bus back into "other" category
  mutate(mode_c = as.character(mode_c)) %>%
  mutate(mode_c = case_when(
    mode_c == "schoolbus" ~ "other",
    TRUE ~ mode_c)) %>%
  mutate(mode_c = factor(mode_c,levels = mode_c_levels)) %>%
  ungroup()

#################################################
#                                               #
#                  Analysis                     #
#                                               #
#################################################

detailed_allpurps_mode_c_mdt <-
  pct_calculator(tpurp_analysis_base_mdt,
                 breakdown_by = "mode_c",
                 second_breakdown = "d_purpose_category_c",
                 third_breakdown = "geog",
                 weight = "linked_trip_weight",
                 survey = "mdt")

figure1_8 <-
  # Get data
  detailed_allpurps_mode_c_mdt %>% 
  # Keep only the trip types of interest
  filter(d_purpose_category_c == "social/recreational") %>% 
  # Collapse low-percentage modes
  mutate(mode_c = recode_factor(mode_c,
                                "SOV" = "SOV",
                                "HOV" = "HOV",
                                "walk" = "Walking",
                                "transit" = "Transit",
                                "bike" = "Bike",
                                "other" = "Other")) %>%
  # Calculate new totals
  group_by(mode_c,geog) %>%
  summarize(pct = sum(pct)) %>%
  # Make driver/passenger go on the left-hand-side of the graph
  mutate(pct = ifelse(mode_c %in% c("SOV","HOV"),-1 *pct,pct)) %>%
  # Create ggplot object
  ggplot(aes(x = pct, y = geog,group = mode_c,
         # Only label bars that round to at least 5 percent
         label = ifelse(pct >.05,scales::label_percent(accuracy = 1)(pct),""))) +
  geom_col(aes(fill = mode_c), position = position_stack(reverse = T),width = 0.85) +
  
  theme_cmap(gridlines = "v", vline = 0,
             xlab = "Driving                                                      Alternatives to driving\nMode share for social/recreational trips \n by home jurisdiction") +
  # Add colors
  scale_fill_manual(values = c("#38B2D8","#2C2B7F","#D8BA37","#43B649","#D93636","#D88134"),
                    labels = c("SOV","HOV","Walk","Transit","Bike","Other")) +
  
  # Adjust axis
  scale_x_continuous(breaks = seq(-1,.5,by = .25), 
                     labels = scales::label_percent()(abs(seq(-1,.5,by = .25))),
                     limits = c(-1,.5),
                     expand = expansion(mult = c(.05,0))
  ) +
  
  # Adjust legend for formatting
  guides(fill = guide_legend(ncol = 7,
                             override.aes = list(fill = c("#2C2B7F","#38B2D8","#D8BA37",
                                                          "#43B649","#D93636",
                                                          "#D88134"),
                                                 pattern = "none")))

figure1_8_samplesize <-
  detailed_allpurps_mode_c_mdt %>%
  ungroup() %>% 
  filter(d_purpose_category_c =="social/recreational") %>% 
  select(d_purpose_category_c,geog,n = total_n) %>% 
  distinct()

# Export graphic
finalize_plot(figure1_8,
              "Walking and other non-car modes were significantly more common for social and recreational trips for residents in Chicago.",
              paste0(
                "Note: Includes trips by residents age 5 and older of the 
              CMAP seven-county region.
              Unlabeled bars have less than 5 percent mode share.
              <br><br>
              Sample size (Chicago/Suburban Cook/Collar and adjacent): 
              <br>- (",
                paste(
                  format(figure1_8_samplesize %>% 
                           filter(geog == "Chicago") %>%
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  format(figure1_8_samplesize %>% 
                           filter(geog == "Suburban Cook") %>%
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  format(figure1_8_samplesize %>% 
                           filter(geog == "Collar and adjacent counties") %>%
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  sep = "/"),
                ").
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              overwrite = T,
              height = 4.75,
              mode = c("png"),
              filename = "figure1_8")
