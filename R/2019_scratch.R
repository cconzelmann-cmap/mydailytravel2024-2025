setwd("~/GitHub/mydailytravel")
source("R/helper_fns.R")
source("R/data_cleaning.R")

# Age bins
age_breaks_avg_res <- c(-1,17,29, 49, 69, 150)
age_labels_avg_res <- c("5 to 17","18 to 29", "30 to 49",  "50 to 69", "70 and above")

# filter out trips we don't want to evaluate
avgtravel_mdt <-
  mdt %>%                    # 125463 records
  filter(
    # Keep only trips with travelers at least 5 years old. age < 0 are all
    # respondents without a numeric age value.
    age >= 5 |               # 125447 records
      (age < 0 & aage %in% c(2,3,4,5,6,7)) |
      (age < 0 & schol %in% c(4,5,6,7,8))) %>%
  # Filter out "beginning" trips
  filter(mode != "beginning") %>% # 97365 records
  # Keep only people who traveled
  filter(pertrips > 0) %>%   # 97364 records
  # Keep only trips < 15 hours
  filter(travtime_pg_calc < 15*60) %>%  # 97354 records
  # Keep only trips > 0 minutes
  filter(travtime_pg_calc > 0) %>% # 97321 records
  
  ###### RUN ONE OF THE TWO BELOW (MDT-only vs. MDT + TT comparison)
  
  # ### MDT ONLY
  # # Eliminate 0 distance trips (network - use for MDT-specific analyses)
  # filter(distance_pg > 0) %>%   # 97264 records
  
  ### MDT VS TT
  # Eliminate 0 distance trips (haversine - only use for comparisons with TT)
  filter(hdist_pg > 0) %>%   # 96334 records
  # Filter out trips that were not within the TT travel region (only for
  # comparisons with TT - see explanation in TT data prep below)
  filter(out_tt_trip == 0) %>% # 95872 records
  
  # Add age bins
  mutate(age_bin=cut(age,breaks=age_breaks_avg_res,labels=age_labels_avg_res)) %>% 
  # Keep only variables of interest
  select(sampno,perno,age_bin,sex,income_c,race_eth,home_county_chi,disab,
         hdist = hdist_pg, distance = distance_pg, travtime = travtime_pg,
         weight,orig_weight, mode_c) %>% 
  mutate(survey = "mdt")

travel_mode <- 
  avgtravel_mdt %>% 
  group_by(mode_c) %>% 
  summarize(
    total_distance = sum(distance*weight),
    total_distance_uw = sum(distance),
    total_time = sum(travtime * weight),
    total_time_uw = sum(travtime),
    total_trips = sum(weight),
    total_trips_uw = n(),
    avg_trip_length = total_distance / total_trips,
    avg_trip_length_uw = total_distance_uw / total_trips_uw,
    avg_trip_time = total_time / total_trips,
    avg_trip_time_uw = total_time_uw / total_trips_uw,
    n = n())
