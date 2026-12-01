library(tidyverse)
library(cmapplot)
library(ggpattern)
library(lubridate)

#################################################
#                                               #
#                 Data Prep                     #
#                                               #
#################################################

setwd("~/GitHub/mydailytravel2024-2025")
source("R/helper_fns.R")
source("R/mdt_dates.R")
source("R/data_cleaning.R")

# Age bins--need to update
age_breaks_tnc <- c(1,4,6, 8, 10, 12)
age_labels_tnc <- c("5 to 17","18 to 34", "35 to 54",  "55 to 74", "75 and above")

# Create working dataset based on person/hh characteristics
tnc <-
  mdt_all_respondents %>% # 7057
  # Keep only travelers older than 18 (they are the ones that answered TNC survey
  # questions), either through age or age buckets
  filter(age >= 5) %>% # 5845
  # Select relevant variables
  select(hh_id,person_id,person_weight,home_county_chi,
         race_eth,age,income_c,tnc_freq) %>% 
  mutate(age_bin = cut(age, breaks = age_breaks_tnc,
                       labels = age_labels_tnc),
         race_eth = factor(race_eth,
                           levels = c("Other","White","Asian",
                                      "Black","Hispanic/Latino","missing")))

#################################################
#                                               #
#                  Analysis                     #
#                                               #
#################################################
################################################################################
# Usage
################################################################################

overall_usage <-
  tnc %>%
  filter(tnc_freq!=995) %>%
  # recode tnc frequency so that the categorical variable matches the number of days it stand for
  mutate(tnc_days = case_when(tnc_freq==1 ~ 6.5,
                              tnc_freq==2 ~ 5,
                              tnc_freq==3 ~ 4,
                              tnc_freq==4 ~ 3, 
                              tnc_freq==5 ~ 2,
                              tnc_freq==6 ~ 1,
                              tnc_freq==7 ~ 0.5,
                              tnc_freq==8 ~ 0.25)) %>%
  summarize(tnc_use = weighted.mean(tnc_days,person_weight, na.rm = TRUE),
            n = n())

# Usage by home county
home_usage <- 
  tnc %>%
  filter(tnc_freq!=995) %>%
  # recode tnc frequency so that the categorical variable matches the number of days it stand for
  mutate(tnc_days = case_when(tnc_freq==1 ~ 6.5,
                              tnc_freq==2 ~ 5,
                              tnc_freq==3 ~ 4,
                              tnc_freq==4 ~ 3, 
                              tnc_freq==5 ~ 2,
                              tnc_freq==6 ~ 1,
                              tnc_freq==7 ~ 0.5,
                              tnc_freq==8 ~ 0.25)) %>%
  group_by(home_county_chi) %>%
  summarize(tnc_use = weighted.mean(tnc_days,person_weight, na.rm = TRUE),
            n = n()) %>% 
  rbind(overall_usage %>% mutate(home_county_chi = "CMAP region"))

# Generate output chart for age
figure4_3 <-
  # Get data
  home_usage %>% 
  
  # Create ggplot object
  ggplot(aes(x = tnc_use, y = reorder(home_county_chi,tnc_use), fill = home_county_chi)) +
  geom_col(width = 0.85) +
  geom_label(aes(label = scales::label_number(accuracy = 0.1)(tnc_use)),
             hjust = 1.02,
             label.size = 0,
             label.r = grid::unit(0,"lines"),
             fill = NA) +
  
  # Add CMAP style
  theme_cmap(gridlines = "v",vline = 0,legend.position = "none",
             xlab = "TNC use by home jurisdiction (days/week)") +
  cmap_fill_highlight(home_usage$home_county_chi,
                      "CMAP region",
                      color_value = "#38B2D8") +
  
  # Adjust axes
  scale_x_continuous(limits = c(0,.87),
                     expand = expansion(mult = c(0.05,0)))

figure4_3_samplesize <-
  home_usage %>% 
  select(home_county_chi,
         n) %>% 
  mutate(n = format(n,big.mark = ",")) %>% 
  mutate(n = gsub(" ","",n))

finalize_plot(figure4_3,
              "Use of transportation network companies (TNCs) was greatest by 
              residents of Chicago.",
              paste0(
                "Note: These figures are based on survey responses and not 
              trip diaries. 
              Excludes travelers age 17 and younger, who were 
              not asked about TNC use. 
              <br><br>
              Sample size:
              <br>- Chicago (",
                figure4_3_samplesize %>% 
                  filter(home_county_chi == "Chicago") %>% 
                  select(n),
                ");
              <br>- Suburban Cook (",
                figure4_3_samplesize %>% 
                  filter(home_county_chi == "Suburban Cook") %>% 
                  select(n),
                ");
              <br>- DuPage (",
                figure4_3_samplesize %>% 
                  filter(home_county_chi == "DuPage") %>% 
                  select(n),
                ");
              <br>- Lake (",
                figure4_3_samplesize %>% 
                  filter(home_county_chi == "Lake") %>% 
                  select(n),
                ");
              <br>- Kane (",
                figure4_3_samplesize %>% 
                  filter(home_county_chi == "Kane") %>% 
                  select(n),
                ");
              <br>- Will (",
                figure4_3_samplesize %>% 
                  filter(home_county_chi == "Will") %>% 
                  select(n),
                "); 
              <br>- McHenry (",
                figure4_3_samplesize %>% 
                  filter(home_county_chi == "McHenry") %>% 
                  select(n),
                ");
              <br>- Kendall (",
                figure4_3_samplesize %>% 
                  filter(home_county_chi == "Kendall") %>% 
                  select(n),
                ").
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My 
              Daily Travel data."),
              filename = "tnc_county",
              height = 4.55,
              mode = c("png"),
              overwrite = T)

################################################################################
# PLOT OF AGE CHARACTERISTICS | USAGE AND COST
################################################################################

## Look at usage by age
age_usage <-
  tnc %>%
  filter(tnc_freq!=995) %>%
  # recode tnc frequency so that the categorical variable matches the number of days it stand for
  mutate(tnc_days = case_when(tnc_freq==1 ~ 6.5,
                              tnc_freq==2 ~ 5,
                              tnc_freq==3 ~ 4,
                              tnc_freq==4 ~ 3, 
                              tnc_freq==5 ~ 2,
                              tnc_freq==6 ~ 1,
                              tnc_freq==7 ~ 0.5,
                              tnc_freq==8 ~ 0.25)) %>%
  filter(!(is.na(age_bin))) %>%
  group_by(age_bin) %>%
  summarize(tnc_use = weighted.mean(tnc_days,person_weight, na.rm = TRUE),
            n = n())

# Combine age data for cost and usage
age_usage <- age_usage %>%
  rbind(overall_usage %>% mutate(age_bin = "CMAP region")) %>% 
  pivot_longer(cols = c("tnc_use")) %>% 
  # Adjust factor ordering for CMAP region
  mutate(age_bin = relevel(age_bin,"CMAP region"))

# Generate output chart for age
figure4_4 <-
  # Get data
  age_usage %>% 
  ggplot(aes(x = value, y = factor(age_bin,levels = rev(levels(age_bin))), 
             fill = age_bin)) +
  geom_col(width = 0.85) +
  
  geom_label(aes(label = scales::label_number(accuracy = 0.01)(value)),
             hjust = 1.02,
             label.size = 0,
             label.r = grid::unit(0,"lines"),
             fill = NA) +
  
  # Add CMAP style
  theme_cmap(gridlines = "v",vline = 0,legend.position = "none",
             xlab = "TNC use by age (days/week)") +
  cmap_fill_highlight(age_usage$age_bin,
                      "CMAP region",
                      color_value = "#38B2D8") +
  
  # Adjust axes
  scale_x_continuous(limits = c(0,1),
                     expand = expansion(mult = c(0.05,0)))

figure4_4_samplesize <- age_usage %>% 
  select(age_bin,
         n) %>% 
  mutate(n = format(n,big.mark = ",")) %>% 
  mutate(n = gsub(" ","",n))

finalize_plot(figure4_4,
              "Use of transportation network companies (TNCs) decreased with age.",
              paste0("Note: These figures are based on survey responses and not 
              trip diaries. Excludes travelers age 17 and younger, as they were 
              not asked about TNC use.
              <br><br>
              Sample size: 
              <br>- 18-34 (",
                     paste(figure4_4_samplesize %>% filter(age_bin == "18 to 34") %>% select(n),
                           sep = "/"),
                     "); 
              <br>- 35-54 (",
                     paste(figure4_4_samplesize %>% filter(age_bin == "35 to 54") %>% select(n),
                           sep = "/"),
                     "); 
              <br>- 55-74 (",
                     paste(figure4_4_samplesize %>% filter(age_bin == "55 to 74") %>% select(n),
                           sep = "/"),
                     "); 
              <br>- 75+ (",
                     paste(figure4_4_samplesize %>% filter(age_bin == "75 and above") %>% select(n),
                           sep = "/"),
                     ").
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My 
              Daily Travel data."),
              filename = "tnc_age",
              height = 4.25,
              mode = c("png"),
              overwrite = T)
