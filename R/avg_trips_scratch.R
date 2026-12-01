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
  # Exclude weekend trips
  filter(!(travel_dow %in% c(6,7))) %>% # 39577 records
  # Keep only people who traveled (only people who travel are included in the trip data so this drops no obs.)
  filter(num_trips > 0) %>%   # 39577 records
  
  # Add age bins
  mutate(age_bin=cut(age,breaks=age_breaks_avg_res,labels=age_labels_avg_res)) %>% 
  mutate(survey = "mdt")  %>% 
  # Keep only variables of interest
  select(hh_id,person_id,age_bin,gender,income_c,race_eth,home_county_chi,disability,
         distance = distance_miles, travtime = duration_minutes,
         linked_trip_weight,person_weight, survey, mode_c) 

travel_overall_no_transit <- avgtravel %>%
  filter(mode_c!="transit") %>%
  summarize(
    total_distance = sum(distance*linked_trip_weight),
    total_distance_uw = sum(distance),
    total_time = sum(travtime * linked_trip_weight),
    total_time_uw = sum(travtime),
    total_trips = sum(linked_trip_weight),
    total_trips_uw = n(),
    avg_trip_length = total_distance / total_trips,
    avg_trip_length_uw = total_distance_uw / total_trips_uw,
    avg_trip_time = total_time / total_trips,
    avg_trip_time_uw = total_time_uw / total_trips_uw,
    n = n())



travel_mode <- 
  avgtravel %>% 
  group_by(mode_c) %>% 
  summarize(
    total_distance = sum(distance*linked_trip_weight),
    total_distance_uw = sum(distance),
    total_time = sum(travtime * linked_trip_weight),
    total_time_uw = sum(travtime),
    total_trips = sum(linked_trip_weight),
    total_trips_uw = n(),
    avg_trip_length = total_distance / total_trips,
    avg_trip_length_uw = total_distance_uw / total_trips_uw,
    avg_trip_time = total_time / total_trips,
    avg_trip_time_uw = total_time_uw / total_trips_uw,
    n = n())
