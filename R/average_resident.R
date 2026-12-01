library(tidyverse)
library(cmapplot)
library(ggpattern)

#################################################
#                                               #
#                 Data Prep                     #
#                                               #
#################################################

setwd("~/GitHub/mydailytravel2024-2025")
source("R/helper_fns.R")
source("R/data_cleaning.R")

# Age bins
age_breaks_avg_res <- c(1,4,6, 8, 10, 12)
age_labels_avg_res <- c("5 to 17","18 to 34", "35 to 54",  "55 to 74", "75 and above")

# filter out trips we don't want to evaluate
avgtravel <-
  mdt %>%                    # 51985records
  # Exclude people less than 5 yrs old
  filter(age > 1)  %>% # 51237 records
  # Filter out unwanted trips
  filter(
    # Remove trips > 15 hours
    duration_minutes < 15 * 60,     # 51191 records
    # Remove trips with zero travel time
    duration_minutes > 0,  # 49806 records
    # remove zero distance trips
    distance_miles> 0) %>%         # 49327 records
  # Exclude weekend, monday, and friday trips
  filter(!(travel_dow %in% c(1,5,6,7))) %>% # 29521 records
  # Keep only people who traveled (only people who travel are included in the trip data so this drops no obs.)
  filter(num_trips > 0) %>%   # 29521 records
  
  # Add age bins
  mutate(age_bin=cut(age,breaks=age_breaks_avg_res,labels=age_labels_avg_res)) %>% 
  mutate(survey = "mdt")  %>% 
  # Keep only variables of interest
  select(hh_id,person_id,age_bin,gender,income_c,race_eth,home_county_chi,disability,
         distance = distance_miles, travtime = duration_minutes,
         day_weight,person_weight, survey, telework_freq, employment, num_jobs) 

# Create a similarly filtered list of all respondents (with age filters but not
# travel)
avgtravel_all_respondents <- mdt_all_respondents %>%  # 7057
  # Keep only trips with travelers at least 5 years old.
  filter(age > 1) # 6729 records
      
# Identify distinct list of travelers that took at least one trip to enable
# summing by different demographic characteristics
distinct_daily_travelers <-
  avgtravel %>% # 29521
  select(hh_id,person_id,person_weight,race_eth,gender,income_c,disability,
         home_county_chi,age_bin, survey, telework_freq, employment, num_jobs) %>%
  distinct() # 5658

# Identify individuals who did travel in the survey, but are excluded based on 
# the filtering criteria (e.g., they did not travel in the CMAP area)
ineligible_travelers <-
  # Take the full list of respondents
  avgtravel_all_respondents %>% # 6729
  # Remove all respondents who are included in the list of distinct daily travelers
  anti_join(distinct_daily_travelers, by = c("hh_id","person_id")) %>% # 1071
  # Identify those of the remainder that did travel, and are thus excluded from
  # the list of distinct travelers based on some other condition
  filter(num_trips > 0) %>% # 165
  # add age bins and survey ID
  mutate(age_bin=cut(age,breaks=age_breaks_avg_res,labels=age_labels_avg_res)) %>%
  mutate(survey = "mdt")  %>% 
  # Keep relevant variables and rename weight for merging with TT
  select(hh_id,person_id,person_weight,race_eth,gender,income_c,disability,
         home_county_chi,age_bin, survey, telework_freq, employment, num_jobs)

# Add back the ineligible travelers for the purpose of travel percent calculation
total_traveler_universe <- rbind(ineligible_travelers, distinct_daily_travelers)

# Identify list of residents (includes ineligible travelers)
distinct_residents <-
  avgtravel_all_respondents %>% # 6729
  # And add age bins
  mutate(age_bin=cut(age,breaks=age_breaks_avg_res,labels=age_labels_avg_res)) %>%
  mutate(survey = "mdt")  %>% 
  # Keep relevant variables and rename weights for merging with TT
  select(hh_id,person_id,person_weight,race_eth,gender,income_c,disability,
         home_county_chi,age_bin, survey, telework_freq, employment, num_jobs)

# Prepare telework data to calculate summary statistics (we filter out extra residents for telecommute status)
avgtravel_tc <- avgtravel %>%
  filter(employment %in% c(1,2,3,8) | (num_jobs < 10)) %>% # 3981 records
  # remove those with missing telecommute info
  filter(telework_freq!=995) %>% # 3623 records
  # Create a flag for people who telecommute and/or work from home
  mutate(
    # How often do they telecommute? 0 is never, 1 is rarely (less than once a week),
    # 2 is 1-3 days/wk., 3 is 4+ days/wk.
    tc_frequency =
      case_when(
        telework_freq == 996 ~ 0,
        telework_freq %in% c(9, 8, 7) ~ 1,
        telework_freq >= 4 & telework_freq <= 6 ~ 2,
        telework_freq <= 3 ~ 3,
        TRUE ~ 0))

# Create a similarly filtered list of all respondents (with age filters but not
# travel)
avgtravel_all_respondents_tc <- mdt_all_respondents %>%  # 7057
  # Keep only trips with travelers at least 5 years old.
  filter(age > 1) %>% # 6729 records
  filter(employment %in% c(1,2,3,8) | (num_jobs < 10)) %>% # 3981 records
  # remove those with missing telecommute info
  filter(telework_freq!=995) %>% # 3623 records
  # Create a flag for people who telecommute and/or work from home
  mutate(
    # How often do they telecommute? 0 is never, 1 is rarely (less than once a week),
    # 2 is 1-3 days/wk., 3 is 4+ days/wk.
    tc_frequency =
      case_when(
        telework_freq == 996 ~ 0,
        telework_freq %in% c(9, 8, 7) ~ 1,
        telework_freq >= 4 & telework_freq <= 6 ~ 2,
        telework_freq <= 3 ~ 3,
        TRUE ~ 0))

# Identify distinct list of travelers that took at least one trip to enable
# summing by different demographic characteristics
distinct_daily_travelers_tc <-
  avgtravel_tc %>% # 18123
  select(hh_id,person_id,person_weight,race_eth,gender,income_c,disability,
         home_county_chi,age_bin, survey, tc_frequency) %>%
  distinct() # 3174

# Identify individuals who did travel in the survey, but are excluded based on
# the filtering criteria (e.g., they did not travel in the CMAP area)
ineligible_travelers_tc <-
  # Take the full list of respondents
  avgtravel_all_respondents_tc %>% # 6729
  # Remove all respondents who are included in the list of distinct daily travelers
  anti_join(distinct_daily_travelers_tc, by = c("hh_id","person_id")) %>% # 1048
  # Identify those of the remainder that did travel, and are thus excluded from
  # the list of distinct travelers based on some other condition
  filter(num_trips > 0) %>% # 142
  # add age bins and survey ID
  mutate(age_bin=cut(age,breaks=age_breaks_avg_res,labels=age_labels_avg_res)) %>%
  mutate(survey = "mdt")  %>%
  # Keep relevant variables and rename weight for merging with TT
  select(hh_id,person_id,person_weight,race_eth,gender,income_c,disability,
         home_county_chi,age_bin, survey, tc_frequency)

# Add back the ineligible travelers for the purpose of travel percent calculation
total_traveler_universe_tc <- rbind(ineligible_travelers_tc, distinct_daily_travelers_tc)

# Identify list of residents (includes ineligible travelers)
distinct_residents_tc <-
  avgtravel_all_respondents_tc %>% # 6729
  # And add age bins
  mutate(age_bin=cut(age,breaks=age_breaks_avg_res,labels=age_labels_avg_res)) %>%
  mutate(survey = "mdt")  %>%
  # Keep relevant variables and rename weights for merging with TT
  select(hh_id,person_id,person_weight,race_eth,gender,income_c,disability,
         home_county_chi,age_bin, survey, tc_frequency)

#################################################
#                                               #
#            Average resident behavior          #
#                                               #
#################################################

################################################################################
# Summary statistics
################################################################################

# Helper function to calculate summary statistics
travel_calculator <- function(data,grouping,
                              chosen_distance,trip_weight = "day_weight",
                              per_weight="person_weight") {
  data %>% 
    group_by(across(all_of(grouping))) %>% 
    summarize(
      total_distance = sum(.data[[chosen_distance]] * .data[[trip_weight]]),
      total_distance_uw = sum(.data[[chosen_distance]]),
      total_time = sum(travtime * .data[[trip_weight]]),
      total_time_uw = sum(travtime),
      total_trips = sum(.data[[trip_weight]]),
      total_trips_uw = n(),
      avg_trip_length = total_distance / total_trips,
      avg_trip_length_uw = total_distance_uw / total_trips_uw,
      avg_trip_time = total_time / total_trips,
      avg_trip_time_uw = total_time_uw / total_trips_uw,
      n = n()
    )  %>% 
    # Add total number of travelers (only eligible travelers)
    left_join(distinct_daily_travelers %>%
                group_by(across(all_of(grouping))) %>% 
                summarize(total_eligible_travelers = sum(.data[[per_weight]])),
              by = c(grouping)) %>%  
    # Add unweighted number of travelers (only eligible)
    left_join(distinct_daily_travelers %>% 
                # Remove double entries for multi-day surveys
                distinct() %>% 
                group_by(across(all_of(grouping))) %>% 
                summarize(total_eligible_travelers_uw = n()),
              by = c(grouping)) %>% 
    # Add total number of travelers (all travelers)
    left_join(total_traveler_universe %>%
                group_by(across(all_of(grouping))) %>% 
                summarize(total_travelers = sum(.data[[per_weight]])),
              by = c(grouping)) %>%
    # Add total number of unweighted travelers (all travelers)
    left_join(total_traveler_universe %>%
                # Remove double  entries for multi-day surveys
                distinct() %>% 
                group_by(across(all_of(grouping))) %>% 
                summarize(total_travelers_uw = n()),
              by = c(grouping)) %>%
    # Add total number of residents
    left_join(distinct_residents %>% 
                group_by(across(all_of(grouping))) %>% 
                summarize(total_residents = sum(.data[[per_weight]]),
                          total_residents_uw = n()),
              by = c(grouping)) %>% 
    # Calculate distance and trips per capita using total travelers
    mutate(distance_per_capita = total_distance / total_eligible_travelers,
           distance_per_capita_uw = total_distance_uw / total_eligible_travelers_uw,
           trips_per_capita = total_trips / total_eligible_travelers,
           trips_per_capita_uw = total_trips_uw / total_eligible_travelers_uw,
           time_per_capita = total_time / total_eligible_travelers,
           time_per_capita_uw = total_time_uw / total_eligible_travelers_uw,
           traveling_pct = total_travelers / total_residents,
           traveling_pct_uw = total_travelers_uw / total_residents_uw)
  
}

# Helper function to calculate summary statistics for telecommuters 
travel_calculator_tc <- function(data,grouping,
                              chosen_distance,trip_weight = "day_weight",
                              per_weight="person_weight") {
  data %>% 
    group_by(across(all_of(grouping))) %>% 
    summarize(
      total_distance = sum(.data[[chosen_distance]] * .data[[trip_weight]]),
      total_distance_uw = sum(.data[[chosen_distance]]),
      total_time = sum(travtime * .data[[trip_weight]]),
      total_time_uw = sum(travtime),
      total_trips = sum(.data[[trip_weight]]),
      total_trips_uw = n(),
      avg_trip_length = total_distance / total_trips,
      avg_trip_length_uw = total_distance_uw / total_trips_uw,
      avg_trip_time = total_time / total_trips,
      avg_trip_time_uw = total_time_uw / total_trips_uw,
      n = n()
    )  %>% 
    # Add total number of travelers (only eligible travelers)
    left_join(distinct_daily_travelers_tc %>%
                group_by(across(all_of(grouping))) %>% 
                summarize(total_eligible_travelers = sum(.data[[per_weight]])),
              by = c(grouping)) %>%  
    # Add unweighted number of travelers (only eligible)
    left_join(distinct_daily_travelers_tc %>% 
                # Remove double entries for multi-day surveys
                distinct() %>% 
                group_by(across(all_of(grouping))) %>% 
                summarize(total_eligible_travelers_uw = n()),
              by = c(grouping)) %>% 
    # Add total number of travelers (all travelers)
    left_join(total_traveler_universe_tc %>%
                group_by(across(all_of(grouping))) %>% 
                summarize(total_travelers = sum(.data[[per_weight]])),
              by = c(grouping)) %>%
    # Add total number of unweighted travelers (all travelers)
    left_join(total_traveler_universe_tc %>%
                # Remove double  entries for multi-day surveys
                distinct() %>% 
                group_by(across(all_of(grouping))) %>% 
                summarize(total_travelers_uw = n()),
              by = c(grouping)) %>%
    # Add total number of residents
    left_join(distinct_residents_tc %>% 
                group_by(across(all_of(grouping))) %>% 
                summarize(total_residents = sum(.data[[per_weight]]),
                          total_residents_uw = n()),
              by = c(grouping)) %>% 
    # Calculate distance and trips per capita using total travelers
    mutate(distance_per_capita = total_distance / total_eligible_travelers,
           distance_per_capita_uw = total_distance_uw / total_eligible_travelers_uw,
           trips_per_capita = total_trips / total_eligible_travelers,
           trips_per_capita_uw = total_trips_uw / total_eligible_travelers_uw,
           time_per_capita = total_time / total_eligible_travelers,
           time_per_capita_uw = total_time_uw / total_eligible_travelers_uw,
           traveling_pct = total_travelers / total_residents,
           traveling_pct_uw = total_travelers_uw / total_residents_uw)
  
}

# Calculate summary statistics (code reused below for variations by demography)
travel_overall <-
  travel_calculator(avgtravel,"survey","distance","day_weight", "person_weight") %>% 
  # Add variables for combining with other calculations
  mutate(type = "Overall",
         subtype = "Overall")

# Calculate summary statistics by gender (reusing overall code)
travel_gender <-
  travel_calculator(avgtravel,c("survey","gender"),"distance","day_weight", "person_weight") %>% 
  ungroup() %>% 
  mutate(type = "Gender") %>% 
  # Remove individuals without a response
  filter(gender %in% c(1,2,3)) %>% 
  # Recode for ease of understanding
  mutate(subtype = recode(gender,
                          "1" = "Female",
                          "2" = "Male",
                          "3"="Nonbinary")) %>% 
  select(-gender)

# Calculate summary statistics by income (reusing overall code)
travel_income <- 
  travel_calculator(avgtravel,c("survey","income_c"),"distance","day_weight", "person_weight") %>% 
  ungroup() %>% 
  # Remove individuals without a response
  filter(income_c != "missing") %>% 
  # Recode for ease of understanding
  mutate(type = "Household income",
         subtype = recode_factor(income_c,
                                 "low" = "Less than $35K",
                                 "middle-low" = "$35K to $59K",
                                 "middle-high" = "$60K to $99K",
                                 "high" = "$100K or more")) %>%
  select(-income_c)

# Calculate summary statistics by age (reusing overall code)
travel_age <-
  travel_calculator(avgtravel,c("survey","age_bin"),"distance","day_weight", "person_weight") %>% 
  ungroup() %>% 
  # Remove individuals without a response
  filter(!is.na(age_bin)) %>% 
  mutate(type = "Age") %>% 
  rename(subtype = age_bin)

# Calculate summary statistics by home jurisdiction (reusing overall code)
travel_home <-
  travel_calculator(avgtravel,c("survey","home_county_chi"),"distance","day_weight", "person_weight") %>% 
  ungroup() %>% 
  mutate(type = "Home jurisdiction") %>% 
  rename(subtype = home_county_chi)

# Calculate summary statistics by race and ethnicity (reusing overall code) -
travel_race_eth <- 
  travel_calculator(avgtravel,c("survey","race_eth"),"distance","day_weight", "person_weight") %>% 
  ungroup() %>% 
  # Remove missing 
  filter(race_eth != "missing") %>% 
  # Recode for ease of understanding
  mutate(type = "Race and ethnicity",
         subtype = race_eth) %>%
  select(-race_eth)

# Calculate summary statistics by telecommute status (reusing overall code) -
travel_tc <-
  travel_calculator_tc(avgtravel_tc, c("survey","tc_frequency"),"distance","day_weight", "person_weight") %>%
  ungroup() %>%
  # Recode for ease of understanding
  mutate(type = "Telecommute status",
         subtype = recode_factor(tc_frequency,
                                 "0" = "Never",
                                 "1" = "< 1 time/week",
                                 "2" = "1-3 times/week",
                                 "3" = "4+ times/week")) %>%
  select(-tc_frequency)

################################################################################
# Plot summary statistics
################################################################################

# Combine different travel statistic calculations
travel_summaries <-
  rbind(travel_overall,
        travel_tc,
        travel_gender,
        travel_age,
        travel_income,
        travel_race_eth) %>% 
  # Add levels
  mutate(type = factor(type,
                       levels = c("Race and ethnicity","Household income",
                                  "Age","Gender","Overall","Home jurisdiction", "Telecommute status"))) %>% 
  mutate(subtype = factor(subtype,
                          levels = c("Overall",
                                     "White","Asian","Black","Hispanic/Latino","Other",
                                     "Less than $35K","$35K to $59K","$60K to $99K","$100K or more",
                                     "5 to 17","18 to 34", "35 to 54",  "55 to 74", "75 and above",
                                     "Female","Male", "Nonbinary",
                                     "4+ times/week", "1-3 times/week", "< 1 time/week", "Never"))) %>% 
  # Pivot longer
  pivot_longer(cols = c(total_distance:traveling_pct_uw))

# Extract values for regional averages, which will be graphed as value lines
travel_summaries_vlines <-
  travel_summaries %>%
  group_by(survey) %>% 
  filter(type == "Overall" & name %in% c("trips_per_capita",
                                         "avg_trip_length",
                                         "avg_trip_time",
                                         "traveling_pct")) %>% 
  select(-subtype,-type) %>% 
  left_join(tibble(type = c("Telecommute status", "Gender","Race and ethnicity","Household income","Age")),
            by = character()) %>% 
  mutate(name = recode_factor(factor(name,levels = c("trips_per_capita",
                                                     "avg_trip_length",
                                                     "avg_trip_time",
                                                     "traveling_pct")),
                              "trips_per_capita" = "Trips/day",
                              "avg_trip_length" = "Distance/trip (mi.)",
                              "avg_trip_time" = "Time/trip (min.)",
                              "traveling_pct" = "Percent traveling"))

regional_averages <-
  travel_summaries_vlines %>% 
  filter(survey == "mdt") %>%
  ungroup() %>% 
  select(-survey) %>% 
  distinct()

################################################################################
# Plot of percent traveling for MDT
################################################################################

# Plot
figure2_1 <-
  # Get data
  travel_summaries %>%
  # Keep MDT
  filter(survey == "mdt") %>% 
  # Exclude total distances
  filter(name %in% c("traveling_pct")) %>% 
  # Reverse factors
  mutate(subtype = factor(subtype,levels = rev(levels(subtype)))) %>% 
  # Exclude overall and geography
  filter(!(type %in% c("Overall"))) %>%
  # Mutate name to match
  mutate(name = "Percent traveling") %>% 
  
  # Create ggplot object
  ggplot(aes(x = 1 - value, y = subtype, fill = type)) +
  # Add columns
  geom_col(width = .85) +
  
  # Add lines for average trips per day and average distance per trip
  geom_vline(data = travel_summaries_vlines %>% 
               filter(survey == "mdt") %>%
               filter(name == "Percent traveling"),# %>% 
             # mutate(color = paste0("Regional average (",round(100*(1-value[1])),"%)")),
             mapping = aes(xintercept = 1 - value,
                           # color = color
             ),
             linetype = "dashed",
             size = .33
  ) +
  
  # Add labels
  geom_label(aes(label = scales::label_percent(accuracy = 1)(1 - value),
                 group = name),
             position = position_dodge2(width = .9,reverse = T),
             fill = NA,
             label.size = 0,label.padding = unit(1.5,"bigpts"),
             label.r = grid::unit(0,"lines"),
             hjust = 1.05) +
  
  # Add regional label
  annotate(geom = "label",
           x = 0.01 + (1 - regional_averages %>% 
                          filter(name == "Percent traveling") %>% 
                          select(value) %>% distinct() %>% 
                          as.numeric()),
           y = 20,
           label = paste0("Regional average (",
                          round(100*(1- regional_averages %>% 
                                       filter(name == "Percent traveling") %>% 
                                       select(value) %>% distinct() %>% 
                                       as.numeric())),
                          "%)"),
           vjust = 0.5,
           hjust = 0,
           fill = "light gray",
           label.padding = grid::unit(2.5,"pt"),
           label.size = 0,
           label.r = grid::unit(0,"lines")
  ) +
  
  # Adjust scale
  scale_x_continuous(limits = c(0,.30),
                     labels = scales::label_percent(accuracy = 1),
                     breaks = c(0,.05,.1,.15,.2),
                     expand = expansion(mult = c(0.05,0))
  ) +
  scale_y_discrete(limits = c("4+ times/week", "1-3 times/week", "< 1 time/week", "Never",
                              "",
                              "Nonbinary", "Male","Female",
                              "",
                              "75 and above","55 to 74","35 to 54","18 to 34","5 to 17",
                              "",
                              "$100K or more","$60K to $99K","$35K to $59K","Less than $35K",
                              "",
                              "Other","Hispanic/Latino","Black","Asian","White")) +
  # Add CMAP theme
  theme_cmap(gridlines = "v",vline = 0,
             xlab = "Percent of residents who did not travel",
             strip.text.x = element_blank(),
             strip.text.y = element_blank()) +
  scale_fill_discrete(type = c("#D8BA37","#D93636","#38B2D8","#7451A1", "#43B649")) +
  scale_color_discrete(type = "black") +
  
  # Reorder legends
  guides(color = guide_legend(order = 2),fill = guide_legend(order = 1))

# Export finalized graphic
finalize_plot(figure2_1,
              "Residents from households with low income, non-white residents, 
              and older residents were the least likely to travel on a weekday.",
              caption = paste0(
                "Note: Figures are based on the travel behavior of
              residents age 5 or older of the CMAP seven-county region.
              Individuals were counted as \"traveling\" if they had at least one 
              trip on a weekday day.
              <br><br>
              Sample size: Figures are based on a total of ",
                format(nrow(distinct_residents),big.mark = ","),
                " residents. 
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My 
              Daily Travel data."),
              filename = "no_travel_demographics_wfh",
              mode = c("png"),
              overwrite = T)
################################################################################
# Plot of trips and distances by demographic characteristics
################################################################################
pd <- position_dodge2(width = 0.9, preserve = "single")

# create "demographic group" that is for regional averages
regional_avgs <- travel_summaries %>%
  filter(type=="Overall") %>%
  filter(name %in% c("trips_per_capita",
                     "avg_trip_length",
                     "avg_trip_time")) %>%
  mutate(subtype = ifelse(subtype=="Overall", "2025 average", subtype)) %>%
  mutate(type = ifelse(type=="Overall", "Regional averages", type))

trips_2019 <- data.frame(
  survey="mdt",
  type="Regional averages",
  subtype = "2019 average",
  name="trips_per_capita",
  value=3.9)
len_2019 <- data.frame(
  survey="mdt",
  type="Regional averages",
  subtype = "2019 average",
  name="avg_trip_length",
  value=4.5)
time_2019 <- data.frame(
  survey="mdt",
  type="Regional averages",
  subtype = "2019 average",
  name="avg_trip_time",
  value=21.1)
regional_avgs <- rbind(regional_avgs, trips_2019, len_2019, time_2019)


# Plot
figure2_2 <-
  # Get data
  travel_summaries %>%
  # Keep MDT
  filter(survey == "mdt") %>%
  # Exclude total distances
  filter(name %in% c("trips_per_capita",
                     "avg_trip_length",
                     "avg_trip_time")) %>%
  # Exclude overall and geography
  filter(!(type %in% c("Overall","Home jurisdiction", "Telecommute status"))) %>%
  rbind(regional_avgs) %>%
  # Reverse factors
  mutate(subtype = factor(subtype,levels = rev(levels(subtype)))) %>%
  # Add blank for label positioning
  mutate(blank = case_when(
    name == "trips_per_capita" ~ 5.5,
    name == "avg_trip_length" ~ 5.99,
    name == "avg_trip_time" ~ 36,
  )) %>%
  # Rename variables we are keeping
  mutate(name = recode_factor(factor(name,levels = c("trips_per_capita",
                                                     "avg_trip_length",
                                                     "avg_trip_time")),
                              "trips_per_capita" = "Trips/day",
                              "avg_trip_length" = "Distance/trip (mi.)",
                              "avg_trip_time" = "Time/trip (min.)")) %>%

  # Create ggplot object
  ggplot(aes(x = value, y = subtype, fill = type)) +
  # Add columns
  geom_col(width = 0.90, position=pd) +

  scale_y_discrete(limits = c("Nonbinary", "Male","Female",
                              "",
                              "75 and above","55 to 74","35 to 54","18 to 34","5 to 17",
                              "",
                              "$100K or more","$60K to $99K","$35K to $59K","Less than $35K",
                              "",
                              "Other","Hispanic/Latino","Black","Asian","White",
                              "",
                              "2025 average", "2019 average")) +
  scale_x_continuous(expand = expansion(mult = c(0.05,0.05))) +

  # Add labels
  geom_label(aes(label = scales::label_number(accuracy = 0.1)(value),
                 group = name),
             position = position_dodge2(width = .9,reverse = T),
             fill = NA,
             label.size = 0,label.padding = unit(1.5,"bigpts"),
             label.r = grid::unit(0,"lines"),
             hjust = 1.05) +
  # Add geom_blank for positioning
  #geom_blank(aes(x = blank)) +

  # Add CMAP theme
  theme_cmap(gridlines = "v",vline = 0,
             xlab = "Average behavior for residents who traveled",
             strip.text.x = element_text(family = "Whitney Semibold",
                                         hjust = 0.5,vjust = 1),
             strip.text.y = element_blank()) +
  scale_fill_discrete(type = c("#D8BA37","#D93636","#38B2D8","#7451A1", "grey")) +

  # # Add regional labels
  # geom_label(data = regional_averages %>%
  #              filter(name != "Percent traveling"),
  #            mapping = aes(x = value * .01,
  #                          y = 26.5,
  #                          label = paste0("Regional avg. (",
  #                                         round(value,1),")")),
  #            hjust = 0,
  #            label.size = 0,
  #            label.r = grid::unit(0,"lines"),
  #            fill = "light gray"
  # ) +
  #
  facet_grid(~name,
             scales = "free"
  )

# Export finalized graphic
finalize_plot(figure2_2,
              " ",
              # caption = paste0(
              #   "Note: Figures are calculated based only on individuals
              # who traveled on weekdays and thus exclude individuals with zero trips.
              # Includes trips by travelers age 5 and older who live in the
              # CMAP seven-county region.
              # <br><br>
              # Sample size: Figures are based on a total of ",
              #   format(nrow(distinct_daily_travelers),big.mark = ","),
              #   " travelers.
              # <br><br>
              # Source: Chicago Metropolitan Agency for Planning analysis of My
              # Daily Travel data."),
              filename = "avg_travel_demographics_w2019",
              sidebar_width = 0,
              mode = c("png"),
              height = 6.5,
              overwrite = T)


# ################################################################################
# # Plot of trips and distances by demographic characteristics
# ################################################################################
pd <- position_dodge2(width = 0.9, preserve = "single")

# create "demographic group" that is for regional averages
regional_avgs <- travel_summaries %>%
  filter(type=="Overall") %>%
  filter(name %in% c("trips_per_capita",
                     "avg_trip_length",
                     "avg_trip_time")) %>%
  mutate(subtype = ifelse(subtype=="Overall", "2025 average", subtype)) %>%
  mutate(type = ifelse(type=="Overall", "Regional averages", type))

trips_2019 <- data.frame(
  survey="mdt",
  type="Regional averages",
  subtype = "2019 average",
  name="trips_per_capita",
  value=3.9)
len_2019 <- data.frame(
  survey="mdt",
  type="Regional averages",
  subtype = "2019 average",
  name="avg_trip_length",
  value=4.5)
time_2019 <- data.frame(
  survey="mdt",
  type="Regional averages",
  subtype = "2019 average",
  name="avg_trip_time",
  value=21.1)
regional_avgs <- rbind(regional_avgs, trips_2019, len_2019, time_2019)


# Plot
figure2_2 <-
  # Get data
  travel_summaries %>%
  # Keep MDT
  filter(survey == "mdt") %>%
  # Exclude total distances
  filter(name %in% c("trips_per_capita",
                     "avg_trip_length",
                     "avg_trip_time")) %>%
  # Exclude overall and geography
  filter(!(type %in% c("Overall","Home jurisdiction"))) %>%
  rbind(regional_avgs) %>%
  # Reverse factors
  mutate(subtype = factor(subtype,levels = rev(levels(subtype)))) %>%
  # Add blank for label positioning
  mutate(blank = case_when(
    name == "trips_per_capita" ~ 5.5,
    name == "avg_trip_length" ~ 5.99,
    name == "avg_trip_time" ~ 36,
  )) %>%
  # Rename variables we are keeping
  mutate(name = recode_factor(factor(name,levels = c("trips_per_capita",
                                                     "avg_trip_length",
                                                     "avg_trip_time")),
                              "trips_per_capita" = "Trips/day",
                              "avg_trip_length" = "Distance/trip (mi.)",
                              "avg_trip_time" = "Time/trip (min.)")) %>%

  # Create ggplot object
  ggplot(aes(x = value, y = subtype, fill = type)) +
  # Add columns
  geom_col(width = 0.90, position=pd) +

  scale_y_discrete(limits = c("Never", "< 1 time/week", "1-3 times/week", "4+ times/week",
                              "",
                              "Nonbinary", "Male","Female",
                              "",
                              "75 and above","55 to 74","35 to 54","18 to 34","5 to 17",
                              "",
                              "$100K or more","$60K to $99K","$35K to $59K","Less than $35K",
                              "",
                              "Other","Hispanic/Latino","Black","Asian","White",
                              "",
                              "2025 average", "2019 average")) +
  scale_x_continuous(expand = expansion(mult = c(0.05,0.05))) +

  # Add labels
  geom_label(aes(label = scales::label_number(accuracy = 0.1)(value),
                 group = name),
             position = position_dodge2(width = .9,reverse = T),
             fill = NA,
             label.size = 0,label.padding = unit(1.5,"bigpts"),
             label.r = grid::unit(0,"lines"),
             hjust = 1.05) +
  # Add geom_blank for positioning
  #geom_blank(aes(x = blank)) +

  # Add CMAP theme
  theme_cmap(gridlines = "v",vline = 0,
             xlab = "Average behavior for residents who traveled",
             strip.text.x = element_text(family = "Whitney Semibold",
                                         hjust = 0.5,vjust = 1),
             strip.text.y = element_blank()) +
  scale_fill_discrete(type = c("#D8BA37","#D93636","#38B2D8","#7451A1", "#43B649", "grey")) +

  # # Add regional labels
  # geom_label(data = regional_averages %>%
  #              filter(name != "Percent traveling"),
  #            mapping = aes(x = value * .01,
  #                          y = 26.5,
  #                          label = paste0("Regional avg. (",
  #                                         round(value,1),")")),
  #            hjust = 0,
  #            label.size = 0,
  #            label.r = grid::unit(0,"lines"),
  #            fill = "light gray"
  # ) +
  #
  facet_grid(~name,
             scales = "free"
  )

# Export finalized graphic
finalize_plot(figure2_2,
              " ",
              # caption = paste0(
              #   "Note: Figures are calculated based only on individuals
              # who traveled on weekdays and thus exclude individuals with zero trips.
              # Includes trips by travelers age 5 and older who live in the
              # CMAP seven-county region.
              # <br><br>
              # Sample size: Figures are based on a total of ",
              #   format(nrow(distinct_daily_travelers),big.mark = ","),
              #   " travelers.
              # <br><br>
              # Source: Chicago Metropolitan Agency for Planning analysis of My
              # Daily Travel data."),
              filename = "avg_travel_demographics_wfh_w2019",
              sidebar_width = 0,
              mode = c("png"),
              height = 6.5,
              overwrite = T)

################################################################################
# Plot of statistics for MDT by disability status
################################################################################

# Calculate summary statistics by disability status
travel_disability <- 
  travel_calculator(avgtravel,c("survey","disability"),"distance","day_weight", "person_weight") %>% 
  ungroup() %>% 
  # Remove missing (and effectively filter out all <16)
  filter(disability %in% c(0,1)) %>%
  # Recode for ease of understanding
  mutate(type = "Disability",
         subtype = recode_factor(disability,
                                 "1" = "Has a disability",
                                 "0" = "Does not have a disability")) %>%
  select(-disability) %>% 
  # Pivot longer
  pivot_longer(cols = c(total_distance:traveling_pct_uw))


# Create travel percentages
figure2_4 <-
  # Get data
  travel_disability %>%
  # Keep MDT
  filter(survey == "mdt") %>% 
  # Keep only percents
  filter(name %in% c("traveling_pct")) %>% 
  # Reverse factors
  mutate(subtype = factor(subtype,levels = rev(levels(subtype)))) %>% 
  # Mutate name to match
  mutate(name = "Percent traveling") %>% 
  
  # Create ggplot object
  ggplot(aes(y = 1 - value, x = str_wrap_factor(subtype,30), fill = subtype)) +
  # Add columns
  geom_col(width = 0.85) +
  
  # Add labels
  geom_label(aes(label = scales::label_percent(accuracy = 1)(1 - value),
                 group = name),
             position = position_dodge2(width = .9,reverse = T),
             fill = "white",
             label.size = 0,
             label.r = grid::unit(0,"lines"),
             vjust = -.02) +
  
  # Adjust scale
  scale_y_continuous(limits = c(0,0.21),
                     labels = scales::label_percent(accuracy = 1),
                     breaks = c(0,.05,.1,.15,.2)) +
  
  # Add CMAP theme
  theme_cmap(gridlines = "h",hline = 0,
             ylab = "Percent of residents who did not travel",
             legend.position = "none",
             legend.max.columns = 1) +
  
  scale_fill_discrete(type = c("#38B2D8","#D88134"))

finalize_plot(figure2_4,
              "Residents with disabilities were slightly less likely to travel than were
              others in the region. Compared to pre-pandemic travel, this difference is much smaller.",
              caption = 
                paste0(
                  "Note: Includes trips by residents age 5 and older of the
              CMAP seven-county region.
              <br><br>
              Sample size: 
              <br>- Without disability (",
                  format(avgtravel_all_respondents %>% 
                           count(disability) %>% 
                           filter(disability == 0) %>% 
                           select(n) %>% 
                           as.numeric(),
                         big.mark = ","),
                  "); 
                <br>- With disability (",
                  format(avgtravel_all_respondents %>% 
                           count(disability) %>% 
                           filter(disability == 1) %>% 
                           select(n) %>% 
                           as.numeric(),
                         big.mark = ","),
                  ").
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "no_travel_disability",
              mode = c("png"),
              height = 4,
              overwrite = T)

