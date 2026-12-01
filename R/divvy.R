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
source("R/helper_fns.R")
source("R/mdt_dates.R")

# Download 2024-2025 data (split into months)
divvy_zip <- tempfile()

download.file("https://divvy-tripdata.s3.amazonaws.com/202404-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2404 <-read.csv(unzip(divvy_zip,files = "202404-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202405-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2405 <-read.csv(unzip(divvy_zip,files = "202405-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202406-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2406 <-read.csv(unzip(divvy_zip,files = "202406-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202407-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2407 <-read.csv(unzip(divvy_zip,files = "202407-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202408-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2408 <-read.csv(unzip(divvy_zip,files = "202408-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202409-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2409 <-read.csv(unzip(divvy_zip,files = "202409-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202410-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2410 <-read.csv(unzip(divvy_zip,files = "202410-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202411-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2411 <-read.csv(unzip(divvy_zip,files = "202411-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202412-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2412 <-read.csv(unzip(divvy_zip,files = "202412-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202501-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2501 <-read.csv(unzip(divvy_zip,files = "202501-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202502-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2502 <-read.csv(unzip(divvy_zip,files = "202502-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202503-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2503 <-read.csv(unzip(divvy_zip,files = "202503-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202504-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2504 <-read.csv(unzip(divvy_zip,files = "202504-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202505-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2505 <-read.csv(unzip(divvy_zip,files = "202505-divvy-tripdata.csv"))

download.file("https://divvy-tripdata.s3.amazonaws.com/202506-divvy-tripdata.zip",divvy_zip,quiet = TRUE)
divvy_2506 <-read.csv(unzip(divvy_zip,files = "202506-divvy-tripdata.csv"))

# Combine all data
divvy <- rbind(divvy_2404,divvy_2405,divvy_2406,divvy_2407,divvy_2408,divvy_2409,divvy_2410,divvy_2411,
               divvy_2412,divvy_2501,divvy_2502,divvy_2503,divvy_2504,divvy_2505,divvy_2506)

# Create helper values

# 3am day threshold (since our day starts at 3am)
threshold_divvy <- as.numeric(ymd_hms("2025-01-01 03:00:00", tz = "America/Chicago"))
# The number of seconds in a day (used to add days)
day_value <- 60*60*24

# Clean and filter data for application of the TIM calculator function
divvy_wip <-
  divvy %>% # 7332269 records
  # Convert to datetime object
  mutate(start_time = ymd_hms(started_at, tz = "America/Chicago"),
         end_time = ymd_hms(ended_at, tz = "America/Chicago")) %>%
  mutate(trip_time = end_time - start_time) %>%
  # Exclude trips > 3 hours as outliers
  filter(trip_time <= 60 * 60 * 3) %>% # 7307379 records
  
  # Identify the day of the week of the trip using the `wday` function from the
  # lubridate package. Note that we subtract 3 hours from the day to use this
  # function since our days "begin" at 3am, i.e., a trip that starts at 2:35am
  # on a Saturday will be evaluated at 11:35pm the prior day, making it a
  # Friday.
  mutate(wday = wday(start_time - 3 * 60 * 60)) %>%
  # Create a day field for total trips by day
  mutate(day = floor_date(start_time - 3 * 60 * 60,"day")) %>% 
  # Keep out trips that are either Saturday (7) or Sunday (1)
  filter(!(wday %in% c(1,7))) %>% # 5200247 records
  # Keep only trips in the MDT interval
  filter(start_time %within% mdt_int) %>% # 4675548 records

  # Make every trip on the same day (for analysis and graphing)
  mutate(trip_start = force_tz(ymd_hms(paste0("2025-01-01 ",
                                              substr(start_time,12,19))),
                               tzone = "America/Chicago")) %>%
  # Since we just forced all trips to start on the same day, but our days do not
  # begin at midnight, make trips that start before 3am into trips on the next
  # day.
  mutate(trip_start = case_when(
    trip_start < threshold_divvy ~ trip_start + day_value,
    TRUE ~ trip_start)
  ) %>%
  # Add trip end based on trip duration
  mutate(trip_end = trip_start + trip_time) %>%
  # Create trip interval using the lubridate package
  mutate(trip_interval = interval(trip_start,trip_end,tz = "America/Chicago")) %>%
  # Add weight of 1 divided by the number of weekdays for summing the average TIMs
  mutate(weight = 1/number_of_weekdays)

#################################################
#                                               #
#                  Analysis                     #
#                                               #
#################################################

################################################################################
# Plot of Divvy ridership
################################################################################

# Use function defined in helper_fns.R to create trips in motion graph
trip_times_divvy_counts <-
  tim_calculator(
    data = divvy_wip,
    weights = "weight",
    criteria = "member_casual")

# Define breaks
divvy_breaks <- seq.POSIXt(from = as.POSIXct("2025-01-01 03:00:00"),
                           to = as.POSIXct("2025-01-02 03:00:00"),
                           by = "3 hours"
)
# Create chart
figure4_6 <-
  # Get data
  trip_times_divvy_counts %>%
  # Relevel user type
  mutate(usertype = recode_factor(factor(member_casual, levels = c("member",
                                                              "casual")),
                                  "member" = "Subscriber",
                                  "casual" = "One-time user")) %>%
  # Create ggplot object
  ggplot(aes(x = time_band,y = rolling_count, fill = usertype)) +
  geom_area(position = position_stack(reverse = TRUE)) +
  
  # Reformat axes
  scale_x_datetime(labels = scales::date_format("%l%P", # Time without leading zero
                                                tz = "America/Chicago"),
                   breaks = divvy_breaks) +
  
  # Add CMAP style
  scale_fill_discrete(type = c("#38B2D8","#D88134")) +
  theme_cmap(gridlines = "hv",
             panel.grid.major.x = element_line(color = "light gray"),
             xlab = "Time of day",
             ylab = "Weekday Divvy trips in motion"
  )

# Export plot
finalize_plot(figure4_6,
              title = "Divvy ridership was significantly higher in the afternoon
              peak, especially for non-subscribers.",
              caption = "Note: Trips in motion are 25-minute rolling averages.
              \"One-time user\" refers to Divvy customers that purchased a
              single ride or a day pass. Trips that were in motion as of 2:55 a.m. 
              and ended after 3:00 a.m. are captured only on the right side
              of the graph.
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of Divvy
              ridership data for weekdays between Apr. 28, 2024, and June 13, 2025.",
              filename = "figure4_6",
              height = 4,
              mode = c("png"),
              overwrite = T)
