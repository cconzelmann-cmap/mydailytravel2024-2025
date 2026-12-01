library(tidyverse)
library(lubridate)
library(slider)
library(cmapplot)

#################################################
#                                               #
#                 Data Prep                     #
#                                               #
#################################################

setwd("~/GitHub/mydailytravel2024-2025")
source("R/data_cleaning.R")
source("R/helper_fns.R")

# Create helper values for date identification and modification
threshold_tim <- as.numeric(ymd_hms("2025-01-01 03:00:00", tz = "America/Chicago"))
day_value <- 60*60*24

# Filter and process data into working file for calculations
tim_wip_mdt <-
  mdt %>%        # 51985 records
  # Exclude trips with no travel distance. 
  filter(distance_miles > 0) %>%  # 51436 records 
  # Exclude people less than 5 yrs old
  filter(age > 1)  %>% # 50731 records
  # Filter out unwanted trips
  filter(
    # Remove trips > 15 hours
    duration_minutes < 15 * 60,     # 50686 records
    # Remove trips with zero travel time
    distance_miles > 0) %>%          # 50686 records
  # Exclude improbable walk trips
  filter(improbable_walk == 0) %>%  # 50631 records
  # Exclude weekend trips
  filter(!(travel_dow %in% c(6,7))) %>% # 40493 records
  
  # Make every trip on the same day (for analysis and graphing). We used January
  # 1, 2025 (arbitrarily). The code below extracts the time element of the
  # date-time object and replaces the date with 1/1/25.
  mutate(
    # force_tz does not parse times that start at 00:00:00, will add 1 second to every time to overcome this
    trip_end = arrive_datetime + seconds(1),
    trip_start = depart_datetime + seconds(1),
    # Trips end at the arrival time of the record
    trip_end = force_tz(ymd_hms(paste0("2025-01-01 ",
                                       substr(trip_end,12,19))),
                        tzone = "America/Chicago"),
    # Trips begin at the departure time of the previous record, which has been
    # added here as start_times_pg
    trip_start = force_tz(ymd_hms(paste0("2025-01-01 ",
                                         substr(trip_start,12,19))),
                          tzone = "America/Chicago")) %>%
  
  # Since we have made every trip onto the same day, but the survey window was
  # actually from 3am to 3am, we need to make times between midnight and 3am
  # into trips on the next day.
  
  # Note: this makes some of the intervals have start times that are after the end time (the day after)
  # This happens for 51 records, all of which have a start time before 3am or an end time after 3am the next day (these are very long trips and are flagged for duration anyways)
  # and are therfore out of the interval
  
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

tim_wip_mdt <- tim_wip_mdt %>%
  mutate(chain_detail = case_when(
    tour_purpose==2 | tour_purpose==3 ~ "Work trip",
    tour_purpose==7 | tour_purpose==10 ~ "Shopping trip",
    tour_purpose==995 | tour_purpose==-1 ~ "missing",
    tour_purpose==7 ~ "meal",
    tour_purpose==9 ~ "social/recreational",
    tour_purpose==6 ~ "escort",
    tour_purpose==12 ~ "overnight",
    tour_purpose==14 ~ "loop",
    TRUE ~ "Other trip")) %>%
  mutate(chain_detail = factor(chain_detail,
                        levels = c("Work trip",
                                   "Shopping trip",
                                   "meal",
                                   "social/recreational",
                                   "escort",
                                   "overnight",
                                   "loop",
                                   "Other trip"))) %>% 
  mutate(chain_detail_c = fct_collapse(chain_detail,
                                work = c("Work trip"),
                                shop = c("Shopping trip"),
                                meal = c("meal"),
                                social = c("social/recreational"),
                                escort = c("escort"),
                                overnight = c("overnight"),
                                loop = c("loop"),
                                missing = c("missing"),
                                other = "Other trip"))


# Trips in motion by trip chain and mode category (25 minute rolling average)
trip_times_chain_c_mdt <-
  tim_calculator(data = tim_wip_mdt,
                 criteria = "chain_detail_c",
                 weights = "linked_trip_weight")

# Set breaks for charts (3 hour intervals)
tim_breaks <- seq.POSIXt(from = as.POSIXct("2025-01-01 03:00:00"),
                         to = as.POSIXct("2025-01-02 03:00:00"),
                         by = "3 hours")

figure1_4 <-
  # Get data
  trip_times_chain_c_mdt %>%
  filter(!is.na(chain_detail_c)) %>%
  # Capitalize for presentation
  mutate(chain_detail_c = recode_factor(chain_detail_c,
                                 "work" = "Work",
                                 "shop" = "Shopping",
                                 "meal" = "Meal",
                                 "social" = "Social",
                                 "escort" = "Escort",
                                 "overnight" = "Overnight",
                                 "loop" = "Loop",
                                 "other" = "Other")) %>% 
  
  # Create ggplot object
  ggplot(aes(x = time_band,y = rolling_count)) +
  geom_line(aes(color = chain_detail_c)) +
  
  # Adjust axes
  scale_x_datetime(labels = scales::date_format("%l%P", # Time without leading zero
                                                tz = "America/Chicago"),
                   breaks = tim_breaks) +
  scale_y_continuous(label = scales::comma,breaks = waiver(), n.breaks = 5) +
  
  # Add CMAP style
  theme_cmap(gridlines = "hv",
             panel.grid.major.x = element_line(color = "light gray",),
             legend.max.columns = 7,
             xlab = "Time of day",
             ylab = "Weekday trips in motion by chain type") +
  
  # Manually add colors
  scale_color_discrete(type = c("#2C2B7F","#38B2D8","#D8BA37","#43B649",
                                "#D93636","#7451A1","#D88134", "black"))


figure1_4_samplesize <-
  tim_wip_mdt %>% 
  ungroup() %>% 
  count(chain_detail_c)

finalize_plot(figure1_4,
              title = "Trips in motion by detailed chain type.",
              caption = 
                paste0("Note: Trips in motion are 25-minute rolling averages. Includes 
              trips by residents age 5 and older of the CMAP seven-county region. Includes only trips that were within, to, 
              and/or from one of those counties.
              <br><br>
              Sample size: 
              <br>- Work (",
                       format(figure1_4_samplesize %>%
                                filter(chain_detail_c == "work") %>%
                                select(n) %>% 
                                as.numeric(),
                              big.mark = ","),
                       ");
                <br>- Shopping (",
                       format(figure1_4_samplesize %>%
                                filter(chain_detail_c == "shop") %>%
                                select(n) %>% 
                                as.numeric(),
                              big.mark = ","),
                       ");
                <br>- Meal (",
                       format(figure1_4_samplesize %>%
                                filter(chain_detail_c == "meal") %>%
                                select(n) %>% 
                                as.numeric(),
                              big.mark = ","),
                       ");
                <br>- Social/recreational (",
                       format(figure1_4_samplesize %>%
                                filter(chain_detail_c == "social") %>%
                                select(n) %>% 
                                as.numeric(),
                              big.mark = ","),
                       ");
                <br>- Escorting others (",
                       format(figure1_4_samplesize %>%
                                filter(chain_detail_c == "escort") %>%
                                select(n) %>% 
                                as.numeric(),
                              big.mark = ","),
                       ");
                <br>- Overnight trip (",
                       format(figure1_4_samplesize %>%
                                filter(chain_detail_c == "overnight") %>%
                                select(n) %>% 
                                as.numeric(),
                              big.mark = ","),
                       ");
                <br>- Loop trip (",
                       format(figure1_4_samplesize %>%
                                filter(chain_detail_c == "loop") %>%
                                select(n) %>% 
                                as.numeric(),
                              big.mark = ","),
                       ");
                <br>- Other (",
                       format(figure1_4_samplesize %>%
                                filter(chain_detail_c == "other") %>%
                                select(n) %>% 
                                as.numeric(),
                              big.mark = ","),
                       ").
                <br><br>
                Source: Chicago Metropolitan Agency for Planning analysis of My
                Daily Travel data."),
              filename = "tim_detailed_chain",
              height = 4.25,
              mode = c("png"),
              overwrite = TRUE)
