library(tidyverse)
library(cmapplot)

#################################################
#                                               #
#                 Data Prep                     #
#                                               #
#################################################

setwd("~/GitHub/mydailytravel2024-2025")
source("R/helper_fns.R")
source("R/data_cleaning.R")

# Age bins
age_breaks_wfh<- c(1,4,6, 8, 10, 12)
age_labels_wfh <- c("5 to 17","18 to 34", "35 to 54",  "55 to 74", "75 and above")

# Create base dataset
wfh_base_mdt <-
  mdt_all_respondents %>% # 7057 records
  # Keep only employed respondents (either those who report having 1+ jobs 
  # (0 jobs not an answer, this is coded as 995) or
  # those who report being employed)
  filter(employment %in% c(1,2,3,8) | (num_jobs < 10)) %>% # 3981 records
  # remove those with missing telecommute info
  filter(telework_freq!=995) %>% # 3623 records
  # Create a flag for people who telecommute and/or work from home
  mutate(
    # Do they telecommute at least once a week? 1 is yes, 0 is no.
    tc =
      case_when(
        telework_freq < 7 ~ 1,
        TRUE ~ 0),
    
    # How often do they telecommute? 0 is never, 1 is rarely (less than once a week),
    # 2 is 1-3 days/wk., 3 is 4+ days/wk.
    tc_frequency =
      case_when(
        telework_freq == 996 ~ 0,
        telework_freq %in% c(9, 8, 7) ~ 1, 
        telework_freq >= 4 & telework_freq <= 6 ~ 2,
        telework_freq <= 3 ~ 3,
        TRUE ~ 0)) %>%
  ungroup() %>% 
  # And add age bins
  mutate(age_bin=cut(age,breaks=age_breaks_wfh,labels=age_labels_wfh))

  
# Create working dataset for charts (relies on individuals with trips)
wfh_trips_mdt <-
  mdt %>% # 51985 records
  # Recode schoolbus trips as other (79 trips)
  mutate(mode_c = as.character(mode_c)) %>%
  mutate(mode_c = case_when(
    mode_c == "schoolbus" ~ "other",
    TRUE ~ mode_c)) %>%
  mutate(mode_c = factor(mode_c,levels = mode_c_levels)) %>%
  # Remove trips from weekends, mondays, and fridays
  filter(!(travel_dow %in% c(1,5,6,7))) %>% # 31331 records
  # Remove trips by individuals that do not appear in the filtered list of
  # employed individuals above. For those that are in the list, add the flags we
  # developed on telecommuting and working from home.
  inner_join(wfh_base_mdt %>% # 3623 records
               select(hh_id,person_id,tc,tc_frequency,age_bin),
             by = c("hh_id","person_id")) #18588 records

#################################################
#                                               #
#                 Analysis                      #
#                                               #
#################################################

################################################################################
# Summary statistics about TC and WFH
################################################################################

# Overall baseline statistics for plot
tc_overall <-
  wfh_base_mdt %>% 
  summarize(pct = weighted.mean(tc,person_weight),
            uw_pct = mean(tc),
            n = n(),
            w_n = sum(person_weight),
            tcwfhers = w_n * pct) %>% 
  mutate(type = "Overall",
         subtype = "Overall")

# Breakdown of tc behavior by household income
tc_income <-
  wfh_base_mdt %>% # 3623 records
  filter(income_c != "missing") %>% # 3213 records
  group_by(income_c) %>%
  summarize(pct = weighted.mean(tc,person_weight),
            uw_pct = mean(tc),
            n = n(),
            w_n = sum(person_weight),
            tcwfhers = w_n * pct) %>% 
  # Recode for ease of understanding
  mutate(type = "Household income",
         subtype = recode_factor(income_c,
                                 "low" = "Less than $35K",
                                 "middle-low" = "$35K to $59K",
                                 "middle-high" = "$60K to $99K",
                                 "high" = "$100K or more")) %>%
  select(-income_c)

# Breakdown of tc behavior by gender
tc_gender <-
  wfh_base_mdt %>% # 3623 records
  filter(gender < 4) %>% # 3479 records
  group_by(gender) %>%
  summarize(pct = weighted.mean(tc,person_weight),
            uw_pct = mean(tc),
            n = n(),
            w_n = sum(person_weight),
            tcwfhers = w_n * pct) %>% 
  # Recode for ease of understanding
  mutate(type = "Gender",
         subtype = recode_factor(gender,
                                 "1" = "Female",
                                 "2" = "Male",
                                 "3"="Nonbinary")) %>%
  select(-gender)

# Breakdown of tc behavior by home jurisdiction
tc_home <-
  wfh_base_mdt %>% # 3623 records
  group_by(home_county_chi) %>%
  summarize(pct = weighted.mean(tc,person_weight),
            uw_pct = mean(tc),
            n = n(),
            w_n = sum(person_weight),
            tcwfhers = w_n * pct) %>% 
  mutate(type = "Home jurisdiction") %>% 
  rename(subtype = home_county_chi)

# Breakdown of tc behavior by race and ethnicity
tc_race_eth <-
  wfh_base_mdt %>% # 3623 records
  filter(race_eth != "missing") %>% # 3573 records
  group_by(race_eth) %>%
  summarize(pct = weighted.mean(tc,person_weight),
            uw_pct = mean(tc),
            n = n(),
            w_n = sum(person_weight),
            tcwfhers = w_n * pct) %>% 
  # Recode for ease of understanding
  mutate(type = "Race and ethnicity",
         subtype = race_eth) %>%
  select(-race_eth)

# Breakdown of tc behavior by age
tc_age <-
  wfh_base_mdt %>% # 3623 records
  # Remove individuals without a response
  filter(!is.na(age_bin)) %>% # 3623 records
  # Remove 5-17 year olds 
  filter(age_bin != "5 to 17") %>% # 3623 records
  group_by(age_bin) %>%
  summarize(pct = weighted.mean(tc,person_weight),
            uw_pct = mean(tc),
            n = n(),
            w_n = sum(person_weight),
            tcwfhers = w_n * pct) %>% 
  mutate(type = "Age") %>% 
  rename(subtype = age_bin)

# Combine different travel statistic calculations
tc_summaries <-
  rbind(tc_overall,
        tc_gender,
        tc_age,
        tc_income,
        tc_race_eth,
        tc_home) %>% 
  # Keep relevant variables
  select(type,subtype,pct,uw_pct,n,tcwfhers) %>% 
  # Add levels
  mutate(type = factor(type,
                       levels = c("Race and ethnicity","Household income",
                                  "Age","Gender","Overall","Home jurisdiction"))) %>% 
  mutate(subtype = factor(subtype,
                          levels = c("Overall",
                                     "White","Asian","Black","Hispanic/Latino","Other",
                                     "Less than $35K","$35K to $59K","$60K to $99K","$100K or more",
                                     "18 to 34", "35 to 54",  "55 to 74", "75 and above",
                                     "Female","Male", "Nonbinary",
                                     "Chicago","Suburban Cook","DuPage","Kane","Kendall",
                                     "McHenry","Lake","Will"
                          ))) %>% 
  # Pivot longer
  pivot_longer(cols = c(pct,n,tcwfhers,uw_pct))

# Extract values for regional averages, which will be graphed as value lines
tc_summaries_vlines <-
  tc_summaries %>%
  filter(type == "Overall" & name == "pct") %>% 
  select(-subtype,-type) %>% 
  left_join(tibble(type = c("Gender","Race and ethnicity","Household income",
                            "Age")),by = character())

# Plot of trips by demographic characteristics
figure3_1 <-
  # Get data
  tc_summaries %>%
  # Reverse factors
  mutate(subtype = factor(subtype,levels = rev(levels(subtype)))) %>% 
  # Exclude overall
  filter(!(type %in% c("Overall","Home jurisdiction"))) %>%
  # Keep only percents
  filter(name == "pct") %>% 
  
  # Create ggplot object
  ggplot(aes(x = value, y = subtype, fill = type)) +
  # Add columns
  geom_col(width = .85) +
  # Add lines for average tc pct
  geom_vline(data = tc_summaries_vlines,
             mapping = aes(xintercept = value),
             linetype = "dashed",
             size = .33
  ) +
  
  # # Add line for 2019 average tc pct
  # geom_vline(data = tc_summaries_vlines,
  #            mapping = aes(xintercept = .14),
  #            linetype = "dashed",
  #            size = .33
  # ) +
  
  
  # Add regional label
  geom_label(data = tc_summaries_vlines %>% mutate(subtype = "Overall"),
             mapping = aes(x = 0.46,
                           label = paste0("Regional avg. (",
                                          round(100*value),
                                          "%)"),
                           y = 20.4),
             vjust = 0.5,
             hjust = 0,
             fill = "light gray",
             label.size = 0,
             label.r = grid::unit(0,"lines")
  ) +
  
  # # Add regional label for 2019
  # geom_label(data = tc_summaries_vlines %>% mutate(subtype = "Overall"),
  #            mapping = aes(x = 0.14,
  #                          label = "2019 avg. (14%)",
  #                          y = 20.4),
  #            vjust = 0.5,
  #            hjust = 0,
  #            fill = "light gray",
  #            label.size = 0,
  #            label.r = grid::unit(0,"lines")
  # ) +
  
  # Add labels
  geom_label(aes(label = scales::label_percent(accuracy = 1)(value),
                 group = name),
             fill = NA,
             label.size = 0,label.padding = unit(1.5,"bigpts"),
             label.r = grid::unit(0,"lines"),
             hjust = 1.05) +

  # Adjust axes
  scale_x_continuous(limits = c(0,.7),
                     breaks = scales::breaks_width(0.05),
                     labels = function(x) {
                       # percent labels for all ticks, then blank every other one
                       labs <- scales::percent(x, accuracy = 1)
                       labs[(seq_along(x) - 1) %% 2 == 1] <- ""     # blank 2nd, 4th, ...
                       labs
                     },
                     expand = expansion(mult =)) +
  scale_y_discrete(limits = c("Nonbinary", "Male","Female", 
                              "",
                              "75 and above","55 to 74","35 to 54","18 to 34",
                              "",
                              "$100K or more","$60K to $99K","$35K to $59K","Less than $35K",
                              "",
                              "Other","Hispanic/Latino","Black","Asian","White", "", "")) +
  
  # Add CMAP theme
  theme_cmap(gridlines = "v",vline = 0,
             xlab = "Share of residents who telecommute at least once a week",
             strip.text = element_text(hjust = 0.5,vjust = 1)) +
  scale_fill_discrete(type = c("#D8BA37","#D93636","#38B2D8","#7451A1"))


figure3_1_samplesize <-
  tc_summaries %>% 
  filter(name == "n") %>% 
  select(subtype,n = value) %>% 
  ungroup()

# Export finalized graphic
finalize_plot(figure3_1,
              " ",
              # caption = 
              #   paste0(
              #     "Note: Includes only employed residents age 18 and older from 
              #   the CMAP seven-county region.
              # <br><br>",
              #     "Sample size: Figures are based on a total of ",
              #     format(figure3_1_samplesize %>% filter(subtype == "Overall") %>% 
              #              select(n) %>% as.numeric(),big.mark =","),
              #     " residents. 
              # Source: Chicago Metropolitan Agency for Planning analysis of My 
              # Daily Travel data."),
              filename = "wfh_demographics",
              mode = c("png"),
              height = 6,
              sidebar_width = 0,
              overwrite = T)

################################################################################
# Data prep for charts of WFH/TC travel characteristics
################################################################################

# Specific analysis of work trips vs. non-work trips for individuals who report
# telecommuting or working from home (survey)
wfh_worktrip_status <-
  wfh_trips_mdt %>% # 18588 records
  # Flag trips that were part of a work trip chain
  mutate(worktrip = case_when(
    chain_c == "work" ~ 1,
    # Assign all other trips as 0
    TRUE ~ 0)) %>%
  # Exclude trips with zero distance
  filter(distance_miles > 0) # 18483 records

# Collapse trips into total distances traveled per traveler
wfh_trips_person_level_mdt <-
  wfh_worktrip_status %>% 
  # recode tc_frequency variable to combine rarely and never wfh
  mutate(tc_frequency_4 = tc_frequency,
         tc_frequency = ifelse(tc_frequency_4 %in% c(0,1), 0, tc_frequency_4)) %>%
  # we only want to calculate mean total traveled in a given day
  # first group by traveler, day, and work trip status
  group_by(hh_id, person_id, day_id, worktrip) %>%
  summarize(pertrips = n(),
            income_c = first(income_c),
            geog = first(geog),
            home_county_chi = first(home_county_chi),
            home_county = first(home_county_fips),
            tc_frequency = first(tc_frequency),
            distance_day = sum(distance_miles, na.rm=TRUE),
            duration_day = sum(duration_minutes, na.rm = TRUE),
            weight = first(person_weight)) %>%
  ungroup() %>%
  # Group by traveler and work trip status
  group_by(hh_id,person_id,worktrip) %>%
  # Collapse into traveler-level statistics
  summarize(pertrips = n(),
            income_c = first(income_c),
            geog = first(geog),
            home_county_chi = first(home_county_chi),
            home_county = first(home_county),
            tc_frequency = first(tc_frequency),
            distance = mean(distance_day, na.rm = TRUE),
            duration = mean(duration_day, na.rm = TRUE),
            weight = first(weight)) %>%
  ungroup()

# Calculate summary statistics for work trips
wfh_worktrips_summary <-
  wfh_trips_person_level_mdt %>%
  # Calculate based on TC status, work trip status, and geography
  group_by(tc_frequency,worktrip,geog) %>%
  summarize(distance_miles = weighted.mean(distance, w = weight),
            n = n()) %>%
  rename(flag = tc_frequency)

################################################################################
# Chart of work trips for individuals who report working from home sometimes but
# worked from the office today vs. those who do not telecommute but worked from
# the office today
################################################################################

figure3_2 <-
  # Get data
  wfh_worktrips_summary %>%
  # Filter out other trips
  filter(worktrip == 1) %>%
  # Due to low sample size, exclude work trips for those that almost always 
  # telecommute
  #filter(flag != 2) %>% 
  # Reformat and reorder
  mutate(flag = recode_factor(factor(flag),
                              "0" = "Rarely telecommutes",
                              "2" = "Sometimes telecommutes (1-3 days/week)",
                              "3" = "Almost always telecommutes (4+ days/week)"),
         geog = factor(geog, levels = c("Collar and adjacent counties",
                                        "Suburban Cook",
                                        "Chicago"))) %>%
  
  
  # Create ggplot object
  ggplot(aes(x = distance_miles, str_wrap_factor(geog,15))) +
  geom_col(aes(fill = flag), 
           position = position_dodge2(reverse = T),
           width = 0.85) +
  geom_label(aes(label = scales::label_number(accuracy = 1)(distance_miles),
                 group = flag),
             hjust = 1.05,
             fill=NA,
             label.size = 0,
             label.r = grid::unit(0,"lines"),
             position = position_dodge2(width= 0.9, reverse = T)) +
  
  # Adjust axis
  scale_x_continuous(limits = c(0,45),
                     expand = expansion(mult = c(0.05,0))) +
  
  # Add CMAP style
  theme_cmap(gridlines = "v",panel.spacing = unit(20,"bigpts"),
             legend.max.columns = 1,
             vline = 0,
             xlab = "Mean total miles traveled on work trips by home jurisdiction",
  ) +
  scale_fill_discrete(type = c("#38B2D8","#43B649", "#D88134"))

figure3_2_samplesize <-
  wfh_worktrips_summary %>% 
  ungroup() %>%
  filter(worktrip == 1) %>% 
  select(geog,flag,n)

# Export finalized graphic
finalize_plot(figure3_2,
              " ",
              paste0(
                "Note: Figures are for trips on weekdays by employed residents age 18 and older from the 
              CMAP seven-county region. Mean mileage 
              accounts for all trips associated with a work trip chain. 
              <br><br>
              Sample size (Chicago/Suburban Cook/Collar and adjacent):
              <br>- Rarely telecommutes (",
                paste(format(figure3_2_samplesize %>%
                               filter(geog == "Chicago",
                                      flag == 0) %>%
                               select(n) %>%
                               as.numeric(),
                             big.mark = ","),
                      format(figure3_2_samplesize %>%
                               filter(geog == "Suburban Cook",
                                      flag == 0) %>%
                               select(n) %>%
                               as.numeric(),
                             big.mark = ","),
                      format(figure3_2_samplesize %>%
                               filter(geog == "Collar and adjacent counties",
                                      flag == 0) %>%
                               select(n) %>%
                               as.numeric(),
                             big.mark = ","),
                      sep = "/"),
                ");
              <br>- Sometimes telecommutes (",
                paste(format(figure3_2_samplesize %>%
                               filter(geog == "Chicago",
                                      flag == 2) %>%
                               select(n) %>%
                               as.numeric(),
                             big.mark = ","),
                      format(figure3_2_samplesize %>%
                               filter(geog == "Suburban Cook",
                                      flag == 2) %>%
                               select(n) %>%
                               as.numeric(),
                             big.mark = ","),
                      format(figure3_2_samplesize %>%
                               filter(geog == "Collar and adjacent counties",
                                      flag == 2) %>%
                               select(n) %>%
                               as.numeric(),
                             big.mark = ","),
                      sep = "/"),
                ");
                <br>- Almost always telecommutes (",
                paste(format(figure3_2_samplesize %>%
                               filter(geog == "Chicago",
                                      flag == 3) %>%
                               select(n) %>%
                               as.numeric(),
                             big.mark = ","),
                      format(figure3_2_samplesize %>%
                               filter(geog == "Suburban Cook",
                                      flag == 3) %>%
                               select(n) %>%
                               as.numeric(),
                             big.mark = ","),
                      format(figure3_2_samplesize %>%
                               filter(geog == "Collar and adjacent counties",
                                      flag == 3) %>%
                               select(n) %>%
                               as.numeric(),
                             big.mark = ","),
                      sep = "/"),
                ").
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "miles_worktrip_tc_status",
              height = 5.25,
              mode = c("png"),
              overwrite = T)

################################################################################
# Chart of mode share comparing the habits of commuters by TC status
################################################################################

wfh_mode_share <-
  pct_calculator(
    wfh_worktrip_status %>%            # 18483 records
      # Keep only work trips
      filter(worktrip == 1) %>%        # 8881 records
      # Exclude improbable walk trips
      filter(improbable_walk == 0) %>% # 8872 records
      # Remove trips with missing mode
   # exclude work trips for those that almost always telecommute or who rarely telecommute
      filter(!(tc_frequency %in% c(1,3))) %>% # 6770 records
     filter(mode_c != "missing"), # 6708 records
    breakdown_by = "mode_c",
    second_breakdown = "tc_frequency",
    third_breakdown = "geog",
    weight = "day_weight")

figure3_3 <-
  wfh_mode_share %>% 
  # Reformat and reorder
  mutate(
    geog = factor(geog, levels = c("Chicago", "Suburban Cook", "Collar and adjacent counties")),
    tc_frequency = recode_factor(factor(tc_frequency,levels = c(0,2)),
                                      "2" = "Sometimes telecommutes \n (1-3 days/wk)",
                                      "0" = "Never telecommutes \n (0 days/wk)"),
         mode_c = recode_factor(factor(mode_c,levels = mode_c_levels),
                                "SOV" = "Car",
                                "HOV" = "Car",
                                "transit" = "Transit",
                                "walk" = "Walk",
                                "bike" = "Bicycle",
                                "other" = "Other")) %>%
  
  group_by(mode_c,tc_frequency,geog) %>% 
  summarize(pct = sum(pct)) %>% 
  
  # Create ggplot object
  ggplot(aes(x = pct, y = tc_frequency,
             # Only label bars that round to at least 5 percent
             label = ifelse(pct >=.05,scales::label_percent(accuracy = 1)(pct),""))) +
  geom_col(aes(fill = mode_c), 
           position = position_stack(reverse = T),
           width = 0.85) +
  geom_text(position = position_stack(vjust = 0.5),
            color = "white", size=4) +
  
  # Adjust axis
  scale_x_continuous(labels = scales::label_percent(accuracy = 1),
                     expand = expansion(mult = c(0.05,0))) +
  
  # Add CMAP style
  theme_cmap(gridlines = "v",panel.spacing = unit(20,"bigpts"),
             legend.max.columns = 7,
             vline = 0,
             xlab = "Mode share for work trips by home \n location and telecommute status",
             axis.title.x = element_text(hjust = 0.5),
             strip.text = element_text(hjust = 0.5,vjust = 1,
                                       family = "Whitney Semibold")) +
  # Manually add colors
  scale_fill_discrete(type = c("#38B2D8","#43B649","#D8BA37",
                               "#D93636","#D88134")) +
  
  
  # Add faceting
  facet_wrap(~geog,ncol = 1)

figure3_3_samplesize <-
  wfh_mode_share %>% 
  ungroup()

# Export finalized graphic
finalize_plot(figure3_3,
              " ",
              # paste0(
              #   "Note: Figures are for trips on weekdays by employed residents age 18 and older from the 
              # CMAP seven-county region. Mode share accounts for all work chain trips.
              # \"By car\" includes SOV and HOV trips (not including taxis or TNCs).
              # Unlabeled bars have less than 5 percent mode share.
              # <br><br>
              # Sample size (Chicago/Suburban Cook/Collar and adjacent):
              # <br>- Never telecommutes (",
              #   paste(
              #     format(figure3_3_samplesize %>% 
              #              filter(geog == "Chicago", 
              #                     mode_c == "SOV", tc_frequency == 0) %>% 
              #              select(total_n) %>% as.numeric(),
              #            big.mark = ","),
              #     format(figure3_3_samplesize %>% 
              #              filter(geog == "Suburban Cook", 
              #                     mode_c == "SOV", tc_frequency == 0) %>% 
              #              select(total_n) %>% as.numeric(),
              #            big.mark = ","),
              #     format(figure3_3_samplesize %>% 
              #              filter(geog == "Collar and adjacent counties", 
              #                     mode_c == "SOV", tc_frequency == 0) %>% 
              #              select(total_n) %>% as.numeric(),
              #            big.mark = ","),
              #     sep = "/"),
              #   ");
              # <br>- Sometimes telecommutes (",
              #   paste(
              #     format(figure3_3_samplesize %>% 
              #              filter(geog == "Chicago", 
              #                     mode_c == "SOV", tc_frequency == 2) %>% 
              #              select(total_n) %>% as.numeric(),
              #            big.mark = ","),
              #     format(figure3_3_samplesize %>% 
              #              filter(geog == "Suburban Cook", 
              #                     mode_c == "SOV", tc_frequency == 2) %>% 
              #              select(total_n) %>% as.numeric(),
              #            big.mark = ","),
              #     format(figure3_3_samplesize %>% 
              #              filter(geog == "Collar and adjacent counties", 
              #                     mode_c == "SOV", tc_frequency == 2) %>% 
              #              select(total_n) %>% as.numeric(),
              #            big.mark = ","),
              #     sep = "/"),
              #   ").
              # <br><br>
              # Source: Chicago Metropolitan Agency for Planning analysis of My
              # Daily Travel data."),
              filename = "mode_share_tc_status",
              sidebar_width = 0,
              height = 6,
              mode = c("png"),
              overwrite = T
)

################################################################################
# Chart of all mileage for trips for individuals by TC status
################################################################################

# Calculate averages for all trips
wfh_alltraveler_trips <-
  # Start with the universe of all relevant respondents in MDT
  wfh_base_mdt %>% # 3623 records
  # Add distances traveled by individuals who had trips
  left_join(wfh_trips_person_level_mdt %>%
              # Combine work and non-work trips
              group_by(hh_id,person_id) %>%
              summarize(distance_miles = sum(distance)) %>% 
              ungroup(),
            by = c("hh_id","person_id")) %>% 
  # Add trips for everyone who didn't travel today (these are included
  # in the averages as 0 distance)
  replace_na(list(distance_miles = 0))

# Calculate average distances by Chicago/Suburban Cook/Other
wfh_alltraveler_trips_summary <-
  wfh_alltraveler_trips %>%
  mutate(tc_frequency_4 = tc_frequency,
         tc_frequency = ifelse(tc_frequency_4 %in% c(0,1), 0, tc_frequency_4)) %>%
  # Calculate average distances
  group_by(tc_frequency,geog) %>%
  summarize(distance_miles = weighted.mean(distance_miles, w = person_weight),
            n = n()) %>%
  rename(flag = tc_frequency) %>% 
  ungroup()

# Create chart
figure3_4 <-
  # Get data
  wfh_alltraveler_trips_summary %>%
  # Reformat and reorder
  mutate(flag = recode_factor(factor(flag,levels = c(0,2,3)),
                              "0" = "Rarely telecommutes (< 1 day/week)",
                              "2" = "Sometimes telecommutes (1-3 days/week)",
                              "3" = "Almost always telecommutes (4+ days/week)"),
         
         geog = factor(geog, levels = c("Collar and adjacent counties",
                                        "Suburban Cook",
                                        "Chicago"))) %>%
  
  
  # Create ggplot object
  ggplot(aes(x = distance_miles, y = str_wrap_factor(geog,18), 
             label = scales::label_number(accuracy = .1)(distance_miles))) +
  geom_col(aes(fill = flag),
           position = position_dodge2(reverse = T,width = 0.9),
           width = 0.85) +
  
  # Add labels
  geom_label(aes(label = scales::label_number(accuracy = 1)(distance_miles),
                 group = flag),
             position = position_dodge2(reverse = T,width = 0.85),
             fill=NA,
             label.size = 0,
             label.r = grid::unit(0,"lines"),
             hjust = 1.05) +
  
  # Adjust axis
  scale_x_continuous(limits = c(0,40),
                     expand = expansion(mult = c(0.05,0))) +
  
  # Add CMAP style
  theme_cmap(gridlines = "v",panel.spacing = unit(20,"bigpts"),
             vline = 0,legend.max.columns = 1,
             axis.title.x = element_text(hjust = .5),
             strip.text = element_text(hjust = 0.5),
             xlab = "Mean total miles traveled per day by home jurisdiction",
  ) +
  scale_fill_discrete(type = c("#38B2D8","#43B649","#D88134"))

# Export finalized graphic
finalize_plot(figure3_4,
              "On average, part-time telecommuters living outside Chicago 
              traveled the greatest distances every day.",
              paste0(
                "Note: Figures are for trips on weekdays by employed residents age 18 and older from the
              CMAP seven-county region. Individuals who did 
              not travel are included as having zero travel distance.
              <br><br>
              Sample size (Chicago/Suburban Cook/Collar and adjacent):
              <br>- Not regular (",
                paste(
                  format(wfh_alltraveler_trips_summary %>% 
                           filter(geog == "Chicago", flag == 0) %>% 
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  format(wfh_alltraveler_trips_summary %>% 
                           filter(geog == "Suburban Cook", flag == 0) %>% 
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  format(wfh_alltraveler_trips_summary %>% 
                           filter(geog == "Collar and adjacent counties", flag == 0) %>% 
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  sep = "/"),
                ");
              <br>- Sometimes (",
                paste(
                  format(wfh_alltraveler_trips_summary %>% 
                           filter(geog == "Chicago", flag == 2) %>% 
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  format(wfh_alltraveler_trips_summary %>% 
                           filter(geog == "Suburban Cook", flag == 2) %>% 
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  format(wfh_alltraveler_trips_summary %>% 
                           filter(geog == "Collar and adjacent counties", flag == 2) %>% 
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  sep = "/"),
                ");
              <br>- Almost always (",
                paste(
                  format(wfh_alltraveler_trips_summary %>% 
                           filter(geog == "Chicago", flag == 3) %>% 
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  format(wfh_alltraveler_trips_summary %>% 
                           filter(geog == "Suburban Cook", flag == 3) %>% 
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  format(wfh_alltraveler_trips_summary %>% 
                           filter(geog == "Collar and adjacent counties", flag == 3) %>% 
                           select(n) %>% as.numeric(),
                         big.mark = ","),
                  sep = "/"),
                ").
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "miles_alltrips_tc_status",
              height = 4.25,
              mode = c("png"),
              overwrite = T)

