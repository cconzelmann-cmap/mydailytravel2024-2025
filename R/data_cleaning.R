# Load libraries used in data cleaning
library(tidyverse)
library(lubridate)
library(RODBC)
library(cmapgeo)
library(sf)

#################################################
#                                               #
#                 Load and clean MDT            #
#                                               #
#################################################

# Load recoding information
setwd("~/GitHub/mydailytravel2024-2025")
source("R/recoding.R")

# # Load My Daily Travel (directly download from internet)
# mdt_zip <- tempfile()
# download.file("https://stargishub01.blob.core.windows.net/cmap-arcgis-hub01-blob/Open_Data/TravelSurveys_PublicData_CMAP.zip",mdt_zip,quiet = T)
# 
# unzip(mdt_zip, files = "MyDailyTravel_2024_2025Phase1.zip", exdir = "./source/MDT",overwrite = T)
# unzip("./source/MDT/MyDailyTravel_2024_2025Phase1.zip", exdir = "./source/MDT",overwrite = T)
# unzip("./source/MDT/MyDailyTravelData.zip", exdir = "./source/MDT/MyDailyTravelData",overwrite = T)

# Import Chicago census tracts (from Chicago Data Portal)
chi_tracts <- read.csv("./source/CensusTractsTIGER2010_20260210.csv") %>%
  select(home_tract = GEOID10)
chi_tracts <- chi_tracts$home_tract

# person info
ppl <- read.csv("./source/MDT/MyDailyTravelData/person.csv") %>%
  select(hh_id, person_id, # Identifiers for household (hh_id) and person (person_id)
         is_complete, # Identifies if record is complete
         is_participant, # Identifies if person is 18+

         num_trips,   # The number of trips taken by the traveler.
         
         age,        # The age (in years) of the respondent.
         
         gender,        # male, female, nonbinary
         
         disability,      # Does this person have a disability? 1 is Yes, 2 is No
         
         ethnicity,       # The individual's status as Hispanic/non-Hispanic
         race,       # The individual's race (self-identified).
         
         employment,  # Is the respondent employed?
         num_jobs,       # How many jobs does the respondent report having?
         commute_freq, # How often person commutes to workplace
         telework_freq, # How often person works remotely
         telework_change, # How person's telework frequency compares to one year ago
         telework_freq_pre_covid, # How often person worked remotely before Mar 2020
         work_mode, # How does the respondent usually get to work?

         education,       # What is the highest grade or degree they earned?
         student, #student status
         school_type, # preschool, elem, middle, etc.
         school_freq, # How often travel to school
         remote_class_freq, # How often person attends school online
         school_mode, # Mode of transportation in school commute
         
         tnc_freq,    # How often do they use Uber, Lyft, or Via?
         
         person_weight    # The weight for the respondent.
  )

# household info
hh <- read.csv("./source/MDT/MyDailyTravelData/hh.csv") %>%
  select(hh_id,     # Identifier for the household.

         income_detailed,      # Household income

         num_people,     # Household size.
         
         num_vehicles,      # Number of vehicles in the household.
         
         hh_weight,    # Household weight
         
         home_tract_2020, # reported home location (use this over sample_tract according to RSG documentation)
  )

# vehicle info
veh <- read.csv("./source/MDT/MyDailyTravelData/vehicle.csv") %>% 
  select(hh_id,     # Household and vehicle identifiers
         vehicle_num, # vehicle number within each household      
         
         fuel_type,       # Fuel type of vehicle
)

# trip info 
trips <- read.csv("./source/MDT/MyDailyTravelData/trip_linked.csv") %>%
  select(hh_id, person_id, person_num, # Identifiers for household, person, and person within household
         day_id, tour_id, linked_trip_id, joint_trip_id, joint_trip_num, # Identifiers for the trip
         
         # departure and arrival time info
         depart_date,
         depart_hour,
         depart_minute,
         depart_seconds,
         arrive_date,
         arrive_hour,
         arrive_minute,
         arrive_second, 
         
         distance_miles, #trip distance
         duration_minutes, # trip duration
         
         flag_speed, flag_distance, flag_duration, # Flags to identify outliers
         
         o_tract_2020, d_tract_2020, # tracts of origin/destination
         
         o_purpose_category, d_purpose_category, # Trip category
         
         first_leg, last_leg, linked_trip_id, linked_trip_num, # Variables to identify linked trips
         
         linked_trip_mode, # Primary mode for trip
         
         linked_trip_weight
)

# tour info
tour <- read.csv("./source/MDT/MyDailyTravelData/tour.csv") %>%
  select(hh_id, person_id, day_id, tour_id, # Identifiers to merge to the other data
         tour_purpose # purpose of the tour (similar to the chain type in the 2019 analysis)
         )
# get travel day of weekinfo
day <- read.csv("./source/MDT/MyDailyTravelData/day.csv") %>%
  select(hh_id, person_id, day_id, travel_dow, is_complete, day_weight)

# Generate home jurisdiction variables
hh <- hh %>%
  mutate(home_state_fips = 17,
         home_county_fips = as.numeric(substr(as.character(home_tract_2020), 1, 5)),
         home_county_name = case_when(home_county_fips==17031 ~ "Cook",
                                      home_county_fips==17043 ~ "DuPage",
                                      home_county_fips==17089 ~ "Kane",
                                      home_county_fips==17093 ~ "Kendall",
                                      home_county_fips==17097 ~ "Lake",
                                      home_county_fips==17111 ~ "McHenry",
                                      home_county_fips==17197 ~ "Will"),
         home_county_chi = case_when(home_tract_2020 %in% chi_tracts ~ "Chicago", 
                                     home_county_name=="Cook" & !(home_tract_2020 %in% chi_tracts) ~ "Suburban Cook",
                                     TRUE ~ home_county_name),
         geog = case_when(home_county_chi %in% c("DuPage", "Kane", "Kendall", "Lake",
                                                 "McHenry", "Will") ~ "Collar and adjacent counties",
                          TRUE ~ home_county_chi)) %>%
  select (-c(home_tract_2020, home_county_name))

# Clean departure and arrival time variables
trips <- trips %>%
  mutate(depart_datetime = make_datetime(
           year  = year(depart_date),
           month = month(depart_date),
           day   = day(depart_date),
           hour  = depart_hour,
           min   = depart_minute,
           sec   = depart_seconds,
           tz    = "America/Chicago"),
         arrive_datetime = make_datetime(
           year  = year(arrive_date),
           month = month(arrive_date),
           day   = day(arrive_date),
           hour  = arrive_hour,
           min   = arrive_minute,
           sec   = arrive_second,
           tz    = "America/Chicago")) %>%
  select(-c(depart_date, depart_hour, depart_minute, depart_seconds, arrive_date, arrive_hour, arrive_minute, arrive_second))

# Generate flag for trips that start or end out of the region
trips <- trips %>%
  mutate(o_out_region = case_when(as.numeric(substr(as.character(o_tract_2020), 1, 2)) != 17  & o_tract_2020 !=995 ~ 1,
                                       o_tract_2020 == 995 ~ NA,
                                       TRUE ~ 0),
         d_out_region = case_when(as.numeric(substr(as.character(d_tract_2020), 1, 2)) != 17  & d_tract_2020 !=995 ~ 1,
                                  d_tract_2020 == 995 ~ NA,
                                  TRUE ~ 0),
         # flag for trips that start and end outside of the region
         trip_out_region = ifelse(d_out_region == 1 & o_out_region == 1, 1, 0)) %>%
  # Remove trips that do not start or end in the region (removes 661 observations)
  filter(trip_out_region==0 | is.na(trip_out_region)) %>%
  select(-trip_out_region)


# Filter and flag outlier trips
trips <- trips %>%
  filter(distance_miles<100) %>% # removes 303 observations
  # Flag walking trips that are greater than 25 miles, and those that are
  # greater than 10 miles that have an average rate of 5 minutes per mile or
  # less, both of which indicate that either the trip is an extraordinary
  # outlier or the entry was miscoded
  mutate(improbable_walk = case_when(linked_trip_mode == 15 & distance_miles >= 25 ~ 1,
                                     linked_trip_mode == 15 & 
                                       distance_miles >= 10 &
                                       duration_minutes / distance_miles <= 5 ~ 1,
                                     TRUE ~ 0) )

# Filter to only complete records
day <- day %>%
  filter(is_complete==1)

ppl <- ppl %>%
  filter(is_complete==1)

# Combine all dataframes
mdt <- trips %>% # 59,098 records
  inner_join(ppl, by = c("hh_id", "person_id")) %>% # 59,098 records 
  inner_join(hh, by = c("hh_id")) %>% # 59,098 records
  inner_join(tour, by = c("hh_id", "person_id", "day_id", "tour_id")) %>% # 59,098 records 
  inner_join(day, by =c("hh_id", "person_id", "day_id")) # 51,985 records

# Create dataframe for respondent info only 
mdt_all_respondents <- ppl %>% # 7,057 records
  inner_join(hh, by="hh_id") # 7,057 records 

#################################################
#                                               #
#                 Recode MDT                    #
#                                               #
#################################################
# Mode recodes
mdt <- mdt %>%
  mutate(mode_n = linked_trip_mode,
         linked_trip_mode = factor(recode(linked_trip_mode,
                                          !!!recode_mode))) %>%
  mutate(mode_c = fct_collapse(linked_trip_mode,
                               !!!recode_mode_buckets)) %>%
  mutate(mode_c = factor(mode_c,levels = mode_c_levels))

# trip purpose recode
mdt <- mdt %>%
  mutate(d_purpose_category_n = factor(recode(d_purpose_category,
                               !!!recode_purpose))) %>%
  mutate(d_purpose_category_c = fct_collapse(d_purpose_category_n,
                                !!!recode_purpose_buckets)) %>%
  mutate(d_purpose_category_c = factor(d_purpose_category_c,levels = purpose_c_levels))

# income recode
mdt <- mdt %>%
  mutate(income = factor(recode(income_detailed,
                                !!!recode_income))) %>%
  mutate(income_c = fct_collapse(income,!!!recode_income_buckets))

mdt_all_respondents <- mdt_all_respondents %>%
  mutate(income = factor(recode(income_detailed,
                                !!!recode_income))) %>%
  mutate(income_c = fct_collapse(income,!!!recode_income_buckets))

# Recode into race and ethnicity groups
mdt <- mdt %>%
  mutate(race_eth = recode(race,
                           "1" = "Black",
                           "2" = "Other",
                           "3" = "Asian",
                           "4" = "Other",
                           "5" = "White",
                           "6" = "Other",
                           "7" = "Other",
                           "995" = "missing",
                           "999" = "missing")) %>%
  mutate(race_eth = case_when(
    ethnicity == 1 ~ "Hispanic/Latino",
    TRUE ~ race_eth)) %>%
  select(-race, -ethnicity)

mdt_all_respondents <- mdt_all_respondents %>%
  mutate(race_eth = recode(race,
                           "1" = "Black",
                           "2" = "Other",
                           "3" = "Asian",
                           "4" = "Other",
                           "5" = "White",
                           "6" = "Other",
                           "7" = "Other",
                           "995" = "missing",
                           "999" = "missing")) %>%
  mutate(race_eth = case_when(
    ethnicity == 1 ~ "Hispanic/Latino",
    TRUE ~ race_eth)) %>%
  select(-race, -ethnicity)

# Recode trip chains (tours)
mdt <- mdt %>%
  mutate(chain = case_when(
    tour_purpose==2 | tour_purpose==3 ~ "Work trip",
    tour_purpose==7 | tour_purpose==10 ~ "Shopping trip",
    tour_purpose==995 | tour_purpose==-1 ~ "missing",
    TRUE ~ "Other trip")) %>%
  mutate(chain = factor(chain,
                        levels = c("Work trip",
                                   "Shopping trip",
                                   "Other trip"))) %>% 
  mutate(chain_c = fct_collapse(chain,
                                work = c("Work trip"),
                                shop = c("Shopping trip"),
                                missing = c("missing"),
                                other = "Other trip"))

# remove recoding helpers
rm(recode_income_buckets, recode_income, recode_mode_buckets, recode_mode, recode_purpose_buckets,
   recode_purpose, purpose_c_levels)
setwd("~/GitHub/mydailytravel2024-2025")

  