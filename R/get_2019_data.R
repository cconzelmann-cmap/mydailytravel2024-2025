# Load libraries used in data cleaning
library(tidyverse)
library(lubridate)
library(RODBC)
library(cmapgeo)
library(sf)
library(slider)
library(cmapplot)

#################################################
#                                               #
#                 Load and clean MDT            #
#                                               #
#################################################

# Load recoding information
setwd("~/GitHub/mydailytravel")
source("R/recoding.R")
source("~/GitHub/mydailytravel2024-2025/R/helper_fns.R")

# # Load My Daily Travel (directly download from internet)
# mdt_zip <- tempfile()
# download.file("https://datahub.cmap.illinois.gov/dataset/02a047a1-e7b8-4ca7-b754-54f2b9bfeab6/resource/c9e82b87-0b4c-45ea-9c06-9cdebdb7071f/download/MyDailyTravelData.zip",mdt_zip,quiet = T)

# Load My Daily Travel (download and place into source folder)
mdt_zip <- "./source/MyDailyTravelData.zip"

# Unzip My Daily Travel data
unzip(mdt_zip,exdir = "./source/MDT",overwrite = T)

# Load final weights (note that the weights currently included on the CMAP Data 
# Hub are an earlier iteration of the final weighting and are not accurate. This 
# code will be updated once that file has been appropriately revised).
mdt_weights <- read_csv("./source/Final_MyDailyTravel_weights.csv",
                        show_col_types = FALSE)

# Trips
trips <- read.csv("./source/MDT/place.csv") %>%
  select(sampno, perno, locno, placeno, # Identifiers for the household (sampno),
         # the person (perno), the destination of the trip (locno),
         # and the order in which that place was visited in the
         # context of the entire day (placeno).
         
         placeGroup, # A supplement for placeno that combines continuous trips
         # that were artificially broken apart into multiple
         # segments.
         
         tpurp,      # The purpose of the trip.
         mode,       # The mode of the trip.
         
         hhparty,    # The number of travelers (including the respondent) on the 
         party,      # trip, both household and non-household.
         
         arrtime,    # The arrival time to the place identified above. This
         # represents the end time of the trip to the identified
         # place.
         deptime,    # The departure time from the place identified above. This
         # represents the start time of the next trip (if
         # applicable).
         
         travtime,   # The travel time of the trip.
         
         distance,   # The network distance of the trip.
         hdist       # The haversine distance of the trip (used for comparisons
         # with Travel Tracker).
  )

# person info
ppl <- read.csv("./source/MDT/person.csv") %>%
  select(sampno, perno, # Identifiers for household (sampno) and person (perno)
         
         age,        # The age (in years) of the respondent.
         aage,       # Range of ages (only for those without an answer to age).
         age18,      # Either younger than 18 (2) or 18 or older (1)
         
         sex,        # Either male (1) or female (2)
         
         disab,      # Does this person have a disability? 1 is Yes, 2 is No
         
         schol,      # School enrollment status.
         smode,      # Regular mode used to get to school.
         
         hisp,       # The individual's status as Hispanic/non-Hispanic
         race,       # The individual's race (self-identified).
         
         pertrips,   # The number of trips taken by the traveler.
         
         tcoff,      # Whether or not telecommuting is offered by the
         # respondent's workplace.
         tcdays,     # How often the respondent telecommutes.
         
         emply_ask,  # Is the respondent employed?
         jobs,       # How many jobs does the respondent report having?
         
         wplace,     # What kind of workplace does the respondent have (i.e., a
         # fixed workplace, work at home, etc.)?
         wmode,      # How does the respondent usually get to work?
         wtrav,      # How many times a week does the respondent travel to work?
         
         educ,       # What is the highest grade or degree they earned?
         
         smrtphn,    # Do they own a smartphone?
         tnc_use,    # How often did they use Uber, Lyft, or Via in the last week?
         tnc_cost,   # How much do those trips usually cost?
         tnc_purp,   # For what type of trip do you use the service most?
         
         orig_weight = wtperfin    # The original weight for the respondent.
  ) %>% 
  # Add revised weights
  left_join(mdt_weights, by = c("sampno","perno")) %>% rename(weight = wtperfin)

# household info
hh <- read.csv("./source/MDT/household.csv") %>%
  select(sampno,     # Identifier for the household.
         
         hhinc,      # Household income (in dollars).
         
         hhsize,     # Household size.
         
         hhveh,      # Number of vehicles in the household.
         
         wthhfin,    # Household weight (note this is the same as wtperfin).
         
         travday     # The day of the week for the household's travel diary.
  )

# location file w/region flag
location_raw <- read.csv("./source/MDT/location.csv") %>%
  select(sampno,locno, # Identifier for the household (sampno) and location
         # (locno).
         
         loctype,    # The type of location (e.g., home, work, school).
         
         out_region, # Whether the location is outside the CMAP modeled region
         # (Cook, Kane, Kendall, DuPage, McHenry, Will, Lake, Grundy,
         # and DeKalb Counties, Illinois).
         
         state_fips,county_fips,tract_fips, # The state, tract, and county FIPS
         # codes for the location.
         
         home,       # Whether the location is a designated home location.
         
         latitude, longitude # The lat/long coordinates of the place (which are 
         # typically anonymized as the centroids of the tract
         # containing the place).
  )

# Pull vehicle data
veh <- read.csv("./source/MDT/vehicle.csv") %>% 
  select(sampno,     # Household and vehicle identifiers
         vehno,      
         
         fuel,       # Fuel type of vehicle
         
         parkd       # Location of vehicle parking
  )

# Remove references to zip file and weights
rm(mdt_zip, mdt_weights)

# Travel zones (provided by CMAP RAP staff).
zones <- read_csv("source/zones.csv",show_col_types = FALSE) %>%
  select(sampno,     # The household identifier.
         
         cluster)    # Designates the household's inclusion in one of 11 travel
# zones, used for weighting the overall survey.


# Municipalities of location IDs (provided by CMAP RAP staff).
munis <- read_csv("source/loc_city.csv",show_col_types = FALSE) %>%
  select(sampno,     # The household identifier
         
         locno,      # The location identifier (unique with HH identifier)
         
         city)       # The municipality of the location (if in an incorporated area)

# Trip chains (provided by CMAP RAP staff). Chains represent continuous journeys
# that may have more than one destination along a larger circuit (i.e., a
# commute to work with a stop at a coffee shop in the morning, lunch at mid-day,
# and a visit to the grocery store in the evening).
chains <- read_csv("source/chains.csv",show_col_types = FALSE) %>% 
  select(sampno,       # The household identifier
         perno,        # The person identifier
         placeno,      # The place number
         
         work_chain,   # Whether the trip is part of a chain to work
         
         home_to_work, # For work trip chains, is this trip part of the journey 
         work_to_work, # from home to work, a trip while at work, or a trip part
         work_to_home, # of the journey home from work?
         
         shop_chain,   # Whether the trip is part of a chain to shop
         
         home_to_shop, # Similar for shopping chains
         shop_to_shop,
         shop_to_home)

# Add flags to locations
location <- 
  location_raw %>% 
  # Add travel zones - note these correspond to the home location of the
  # household, and not the location of travel
  left_join(zones, by = "sampno") %>% 
  # Add municipality names
  left_join(munis, by = c("sampno","locno")) %>% 
  
  mutate(county_chi_name = case_when(
    # Use the municipality names to identify Chicago households
    city == "CHICAGO" ~ "Chicago", 
    # Everything else in Cook County belongs to Suburban Cook
    state_fips == 17 & county_fips == 31 ~ "Suburban Cook",
    # And everything else is assigned using state and county FIPS. Note that
    # some of the travel zones do not perfectly align with county boundaries,
    # and so county-specific results in outlying counties (especially Kane,
    # Kendall, Grundy, and DeKalb) should be treated with caution.
    state_fips == 17 & county_fips == 37 ~ "DeKalb",
    state_fips == 17 & county_fips == 63 ~ "Grundy",
    state_fips == 17 & county_fips == 97 ~ "Lake",
    state_fips == 17 & county_fips == 43 ~ "DuPage",
    state_fips == 17 & county_fips == 89 ~ "Kane",
    state_fips == 17 & county_fips == 93 ~ "Kendall",
    state_fips == 17 & county_fips == 111 ~ "McHenry",
    state_fips == 17 & county_fips == 197 ~ "Will")) %>% 
  # And add a flag for whether the location is in the set of locations that were
  # coded in TT (and thus have distances associated with them) - Cook, DuPage,
  # Grundy, Kane, Kendall, Lake, McHenry, and/or Will in Illinois, and Lake,
  # LaPorte, and Porter in Indiana. Since the MDT survey also covered DeKalb, we
  # add that to the list as well - while this is not directly comparable with
  # TT, it allows us to understand how regional travel patterns have changed
  # given the inclusion of more of NE IL in the CMAP travel models.
  mutate(outside_tt = case_when(
    state_fips == 17 & county_fips %in% c(cmap_nine_counties) ~ 0,
    state_fips == 18 & county_fips %in% c(89,91,127) ~ 0,
    TRUE ~ 1
  ))

# Home location flag
home_wip <- location %>%
  # Identify home locations
  filter(loctype == 1) %>%
  # Exclude home locations outside the CMAP region
  filter(county_fips %in% cmap_nine_counties,
         state_fips == "17") %>%
  # Keep relevant variables and rename
  select(sampno,
         home_state = state_fips,
         home_county = county_fips,
         home_tract = tract_fips,
         home_lat = latitude,
         home_long = longitude,
         county_chi_name) %>%
  # Keep distinct home locations based on sample. Note this will collapse
  # records for any households that have two homes in the same jurisdictions (as
  # intended).
  distinct(sampno,home_state,home_county,county_chi_name,.keep_all = TRUE)

# There is 1 household that is recorded as having a home in both Chicago and
# Suburban Cook
two_homes <- (home_wip %>%
                group_by(sampno) %>%
                summarize(n = n()) %>%
                filter(n > 1))$sampno

# Replace that one household with a separate county FIPS
home <- home_wip %>%
  mutate(
    # Make everyone's home state Illinois.
    home_state = 17,
    # Replace the multi-county home household with 999
    home_county = case_when(
      # The household with a home in Chicago and Suburban Cook
      sampno %in% two_homes ~ 999,
      # Otherwise, keep as before
      TRUE ~ as.double(home_county)),
    # Replace the multi-county home household with 999999 for the tract.
    home_tract = case_when(
      sampno %in% two_homes ~ 999999,
      TRUE ~ as.double(home_tract)
    )) %>%
  # Select distinct rows to eliminate double counting of the two-home household.
  distinct(sampno,home_county,.keep_all = TRUE) %>%
  # Create flag for home county with Chicago and suburban Cook
  mutate(home_county_chi = case_when(
    home_county == 999 ~ "Homes in multiple jurisdictions (Chicago/Cook)",
    TRUE ~ county_chi_name)) %>% 
  # Create flag for Chicago vs. Suburban Cook vs. Other
  mutate(geog = case_when(
    home_county_chi %in% c("Chicago",
                           "Homes in multiple jurisdictions (Chicago/Cook)") ~ home_county_chi,
    home_county_chi == "Suburban Cook" ~ "Suburban Cook County",
    # Assign the rest as "Collar and adjacent counties".
    TRUE ~ "Collar and adjacent counties"
  )) %>% 
  mutate(geog = factor(geog, 
                       levels = c("Chicago","Suburban Cook County",
                                  "Collar and adjacent counties",
                                  "Homes in multiple jurisdictions (Chicago/Cook)"))) %>% 
  # Remove unnecessary variable
  select(-county_chi_name)

# Remove WIP tables and Chicago tracts
rm(home_wip, two_homes, location_raw)

# Add combined duration and distance for placeGroup trips. These trips are
# single trips that were split across multiple records. We merge them, keeping
# the trip with the longest distance as the primary record for mode and purpose,
# but extracting the total distance, travel time, and start/end times and
# locations.
placeGroup_stats <- trips %>%
  mutate(
    # Replace negative hdist, distance, and time values (indicating no data)
    # with 0.
    hdist = ifelse(hdist >= 0,hdist,0),
    distance = ifelse(distance >= 0,distance,0),
    travtime = ifelse(travtime >= 0,travtime,0),
    # Put arrival and departure times as datetime objects.
    arrtime = lubridate::ymd_hms(arrtime, tz = "America/Chicago"),
    deptime = lubridate::ymd_hms(deptime, tz = "America/Chicago")) %>%
  # Now group by placeGroup and identifiers to collapse artificially separated
  # trips.
  group_by(sampno,perno,placeGroup) %>%
  # First, we need to know where the trip is going to
  arrange(placeno) %>% 
  # Flag the last location
  mutate(locno_last = tail(locno,1)) %>% 
  # Create new totals
  summarize(
    # For distance and time, sum all trips within a placeGroup.
    hdist_pg = sum(hdist, na.rm = TRUE),
    distance_pg = sum(distance, na.rm = TRUE),
    travtime_pg = sum(travtime, na.rm = TRUE),
    # Identify the latest arrival time within the placeGroup. This represents
    # the end of the trip.
    arrtime_pg = max(arrtime),
    # Identify the latest departure time within the placeGroup. This represents
    # the beginning of the next trip.
    deptime_pg = max(deptime),
    # And keep the location of the last trip
    locno_pg = first(locno_last)
  )

# Merge datasets (except location, which has to be added after accounting for
# placegroup trips)
mdt_wip1 <- trips %>% # 128,229 records
  inner_join(ppl, by = c("sampno", "perno")) %>% # 128,229 records
  inner_join(hh, by = "sampno") %>% # 128,229 records
  inner_join(home, by = c("sampno")) %>% # 128,229 records
  inner_join(chains, by = c("sampno", "perno", "placeno")) # 128,229 records

# take care of collapsed trips with placeGroup and add lags for trip origins
mdt_wip2 <- mdt_wip1 %>%
  # distinct takes the first row for duplicates, so order by distance to get the
  # "main" mode of the trip.
  arrange(desc(distance)) %>%
  distinct(sampno, perno, placeGroup, .keep_all = TRUE) %>% # 127333 records
  # Add combined distance and time values calculated above (note some trips are
  # missing one or more records)
  left_join(placeGroup_stats, by = c("sampno","perno","placeGroup")) %>% # 127333 records
  # Fill NAs in locno_pg
  mutate(locno_pg = case_when(
    is.na(locno_pg) ~ locno,
    TRUE ~ locno_pg
  )) %>% 
  # Add location information
  inner_join(location, by = c("sampno", "locno_pg" = "locno")) %>% # 128,229 records
  
  # Sort to allow lagging
  arrange(sampno,perno,placeGroup) %>%
  # Group by household and traveler ID for lagged figures
  group_by(sampno,perno) %>% 
  # Add lagged trip start time
  mutate(start_times_pg = lag(deptime_pg,1)) %>%
  # Add lagged trip origin location and TT inclusion
  mutate(county_chi_name_lag = lag(county_chi_name,1),
         outside_tt_lag = lag(outside_tt,1)) %>% 
  # Add lagged out_region flag
  mutate(out_region_lag = lag(out_region,1)) %>%
  # Ungroup
  ungroup() %>% 
  # Create new out_region flag for trips that neither started nor ended in the
  # CMAP region. We assign 0 to trips that started and/or ended in the region,
  # and 1 to other trips.
  mutate(out_region_trip = case_when(
    out_region == 0 | out_region_lag == 0 ~ 0,
    TRUE ~ 1
  )) %>%
  # Create a similar flag for trips that are in the TT travel region
  mutate(out_tt_trip = case_when(
    # If both the origin and destination are inside the TT region, it is 0
    outside_tt == 0 & outside_tt_lag == 0 ~ 0,
    # Otherwise, it is 1 (outside the TT region)
    TRUE ~ 1
  )) %>% 
  mutate(flag = mode != -1 & is.na(start_times_pg)) %>% 
  # Impute trip start times for those missing them that are not beginning trips.
  # There are 36 of these records: 35 of these are the first recorded trip of
  # travelers whose recorded trip days start after 3am and thus are missing
  # "beginning" trips to assign a starting location and trip departure time, and
  # the remaining traveler includes their "beginning" trip as part of the first
  # placeGroup.
  mutate(start_times_pg = case_when(
    mode == -1 ~ start_times_pg,
    is.na(start_times_pg) ~ arrtime_pg - 60 * travtime_pg,
    TRUE ~ start_times_pg
  )) %>% 
  # Calculate travel time based on actual departure and arrival
  mutate(travtime_pg_calc = case_when(
    # If the trip is a beginning trip, and thus has an NA start time, use
    # original figure
    is.na(start_times_pg) ~ travtime_pg,
    # If the trip is coded as having a start time in 1900, set travel time to 0
    start_times_pg < ymd_hms("2017-01-01 00:00:00") ~ 0,
    # If the trip start time is after the arrival time, use original figure
    arrtime_pg < start_times_pg ~ travtime_pg,
    # Otherwise, calculate travel time based on trip start time and trip arrival
    # time
    TRUE ~ as.numeric((arrtime_pg - start_times_pg)/60))) %>%
  # Remove unneeded variables
  select(-c(out_region_lag,outside_tt,outside_tt_lag))


mdt <- 
  mdt_wip2 %>% # 127333 records
  # Keep only trips that have an out_region_trip value of 0, implying they start
  # and/or end in the region
  filter(out_region_trip==0) %>% # 125752 records
  # Remove trips >= 100 miles
  filter(distance<100) %>% # 125463 records
  # Flag walking trips that are greater than 25 miles, and those that are
  # greater than 10 miles that have an average rate of 5 minutes per mile or
  # less, both of which indicate that either the trip is an extraordinary
  # outlier or the entry was miscoded
  mutate(improbable_walk = case_when(
    mode == 101 & distance_pg >= 25 ~ 1,
    mode == 101 & 
      distance_pg >= 10 &
      travtime_pg / distance_pg <= 5 ~ 1,
    TRUE ~ 0
  )) %>% 
  # Remove unneeded variables
  select(-c(
    # Flags used for filtering
    out_region_trip,home,
    # Original arrival and departures (superseded by pg)
    deptime,arrtime,
    # Original location number (superseded by pg)
    locno,
    # Deptime_pg - incorporated into new start_times_pg column
    deptime_pg,
    # Distances and durations (superseded by pg)
    hdist,distance,travtime))

# Remove placegroup stats
rm(placeGroup_stats,mdt_wip1,mdt_wip2)

# Create a dataset for all respondents (regardless of whether they traveled on
# survey day)
mdt_all_respondents <- ppl %>% # 30,683 records
  inner_join(hh, by = "sampno") %>% # 30,683 records
  inner_join(home, by = c("sampno")) # 30,863 records

#################################################
#                                               #
#                 Recoding                      #
#                                               #
#################################################


# Recode mode factors and group into buckets
mdt <- mdt %>%
  mutate(mode_n = mode,
         mode = factor(recode(mode,
                              !!!recode_mode_detailed_mdt))) %>%
  mutate(mode_c = fct_collapse(mode,
                               !!!recode_mode_buckets_mdt)) %>%
  mutate(mode_c = factor(mode_c,levels = mode_c_levels))

# Recode trip purposes and group into buckets for comparison
mdt <- mdt %>%
  mutate(tpurp = factor(recode(tpurp,
                               !!!recode_tpurp_detailed_mdt))) %>%
  mutate(tpurp_c = fct_collapse(tpurp,
                                !!!recode_tpurp_buckets_mdt)) %>%
  mutate(tpurp_c = factor(tpurp_c,levels = tpurp_c_levels))

# Recode incomes and group into buckets for comparison
mdt <- mdt %>%
  mutate(income = factor(recode(hhinc,
                                !!!recode_income_detailed_mdt))) %>%
  mutate(income_c = fct_collapse(income,!!!recode_income_buckets_mdt))

mdt_all_respondents <- mdt_all_respondents %>%
  mutate(income = factor(recode(hhinc,
                                !!!recode_income_detailed_mdt))) %>%
  mutate(income_c = fct_collapse(income,!!!recode_income_buckets_mdt))

# Recode into race and ethnicity groups
mdt <- mdt %>%
  mutate(race_eth = recode(race,
                           "1" = "white",
                           "2" = "black",
                           "3" = "asian",
                           "4" = "other",
                           "5" = "other",
                           "6" = "other",
                           "97" = "other",
                           "-8" = "missing",
                           "-7" = "missing")) %>%
  mutate(race_eth = case_when(
    hisp == 1 ~ "latino",
    TRUE ~ race_eth)) %>%
  select(-race,-hisp)

mdt_all_respondents <- mdt_all_respondents %>%
  mutate(race_eth = recode(race,
                           "1" = "white",
                           "2" = "black",
                           "3" = "asian",
                           "4" = "other",
                           "5" = "other",
                           "6" = "other",
                           "97" = "other",
                           "-8" = "missing",
                           "-7" = "missing")) %>%
  mutate(race_eth = case_when(
    hisp == 1 ~ "latino",
    TRUE ~ race_eth)) 

# Recode trip chains in MDT data
mdt <- mdt %>%
  mutate(chain = case_when(
    home_to_work == 1 ~ "Work trip",
    work_to_work == 1 ~ "Work trip",
    work_to_home == 1 ~ "Return home (work)",
    home_to_shop == 1 ~ "Shopping trip",
    shop_to_shop == 1 ~ "Shopping trip",
    shop_to_home == 1 ~ "Return home (shopping)",
    TRUE ~ "Other trip"
  )) %>%
  mutate(chain = factor(chain,
                        levels = c("Work trip","Return home (work)",
                                   "Shopping trip","Return home (shopping)",
                                   "Other trip"))) %>% 
  mutate(chain_c = fct_collapse(chain,
                                work = c("Work trip","Return home (work)"),
                                shop = c("Shopping trip","Return home (shopping)"),
                                other = "Other trip")) %>% 
  # Remove chain helper columns
  select(-c(home_to_work,work_to_work,work_to_home,
            home_to_shop,shop_to_shop,shop_to_home))

#################################################
#                                               #
#            Trips in Motion                    #
#                                               #
#################################################

# Create helper values for date identification and modification
threshold_tim <- as.numeric(ymd_hms("2020-01-01 03:00:00", tz = "America/Chicago"))
day_value <- 60*60*24

# Filter and process data into working file for calculations
tim_wip_mdt <-
  mdt %>%        # 125463 records
  # Keep only travelers >= 5 years old, either through age, age bucket, or
  # school enrollment
  filter(age >= 5 |                                  
           (age < 0 & aage %in% c(2,3,4,5,6,7)) |
           (age < 0 & schol %in% c(4,5,6,7,8))) %>% # 125447 records
  # Remove beginning trips
  filter(mode != "beginning") %>% # 97365 records
  # Remove all trips where the arrival time comes before the start time (there
  # are 10 records where this is a problem)
  mutate(ends_before_begins = case_when(
    is.na(start_times_pg) ~ 0,
    start_times_pg <= arrtime_pg ~ 0,
    TRUE ~ 1)) %>%
  filter(ends_before_begins == 0) %>% # 97355 records
  select(-ends_before_begins) %>%  
  # Filter out unwanted trips
  filter(
    # Remove trips > 15 hours
    travtime_pg_calc < 15 * 60,     # 97270 records
    # Remove trips with zero travel time
    travtime_pg_calc > 0,           # 97322 records
    # Remove trips with 0 place group distance
    distance_pg > 0                 # 97264 records
  ) %>%
  # Exclude improbable walk trips
  filter(improbable_walk == 0) %>%  # 97224 records
  
  # Make every trip on the same day (for analysis and graphing). We used January
  # 1, 2020 (arbitrarily). The code below extracts the time element of the
  # date-time object and replaces the date with 1/1/20.
  mutate(
    # Trips end at the arrival time of the record
    trip_end = force_tz(ymd_hms(paste0("2025-01-01 ",
                                       substr(arrtime_pg,12,19))),
                        tzone = "America/Chicago"),
    # Trips begin at the departure time of the previous record, which has been
    # added here as start_times_pg
    trip_start = force_tz(ymd_hms(paste0("2025-01-01 ",
                                         substr(start_times_pg,12,19))),
                          tzone = "America/Chicago")) %>%
  
  # Since we have made every trip onto the same day, but the survey window was
  # actually from 3am to 3am, we need to make times between midnight and 3am
  # into trips on the next day.
  mutate(
    trip_end = case_when(
      trip_end < threshold_tim ~ trip_end + day_value,
      TRUE ~ trip_end
    ),
    trip_start = case_when(
      trip_start < threshold_tim ~ trip_start + day_value,
      TRUE ~ trip_start
    )) %>%
  # Create trip interval - this can be used to identify whether a trip is within
  # a given time interval
  mutate(trip_interval = lubridate::interval(trip_start,trip_end,
                                             tz = "America/Chicago"))

#################################################
#                                               #
#                  Analysis                     #
#                                               #
#################################################


################################################################################
# Use the function we loaded to calculate the rolling averages as needed
################################################################################

# Trips in motion by mode category (25 minute rolling average)
trip_times_mode_c_mdt <-
  tim_calculator(data = tim_wip_mdt,
                 criteria = "mode_c",
                 weights = "weight")

trip_times_mdt <- trip_times_mode_c_mdt %>%
  group_by(time_band) %>%
  mutate(rolling_count_total = sum(rolling_count)) %>%
  summarize(rolling_count_total = first(rolling_count_total))

write.csv(trip_times_mdt, "~/GitHub/mydailytravel2024-2025/source/tim_2019.csv")

