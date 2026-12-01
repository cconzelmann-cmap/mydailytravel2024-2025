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

# create 2019 trips
tim_2019 <- read.csv("source/tim_2019.csv") %>%
  select(X, rolling_count_total)

time_bands <- tibble(time_band = seq.POSIXt(
  from = as.POSIXct("2025-01-01 03:00:00", tz = "America/Chicago"),
  to = as.POSIXct("2025-01-02 03:00:00", tz = "America/Chicago") - 5 * 60,
  # Interval using input above, defaults to 5
  by = paste0(5," min"))) %>%
  mutate(time_band_interval = interval(time_band, time_band + 5 * 60 - 1, tz = "America/Chicago")) %>%
  mutate(X = row_number())

tim_2019 <- tim_2019 %>%
  left_join(time_bands, by="X")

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
  # Exclude weekend, monday, and friday trips
  filter(!(travel_dow %in% c(1, 5, 6,7))) %>% # 40493 records
  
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

tim_wfh <- tim_wip_mdt %>%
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
        telework_freq < 9 ~ 1,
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
  ungroup()
  
#################################################
#                                               #
#                  Analysis                     #
#                                               #
#################################################

# Trips in motion by mode category (25 minute rolling average)
trip_times_mode_c_mdt <-
  tim_calculator(data = tim_wip_mdt,
                 criteria = "mode_c",
                 weights = "day_weight")

# Trips in motion by mode, for people who report wfh once per week or more
trip_times_mode_c_tc <-
  tim_calculator(data = tim_wfh %>%
                   filter(tc==1),
                 criteria = "mode_c",
                 weights = "day_weight")


# Trips in motion by mode, for people who do not wfh
trip_times_mode_c_nontc <-
  tim_calculator(data = tim_wfh %>%
                   filter(tc==0),
                 criteria = "mode_c",
                 weights = "day_weight")

# Trips in motion by trip chain and mode category (25 minute rolling average)
trip_times_chain_c_mdt <-
  tim_calculator(data = tim_wip_mdt,
                 criteria = "chain_c",
                 weights = "day_weight")

# Bike trips
tim_bike_mdt <-
  tim_wip_mdt %>% # 43333 records
  # Filter to just the purpose in question
  filter(mode_c == "bike") %>% # 918 records
  filter(chain_c!="missing") %>% #915 records
  # Recode chains to just be work and other
  mutate(chain_c = recode_factor(chain_c,
                                 "work" = "Work",
                                 "shop" = "Other",
                                 "other" = "Other")) 


mode_obs <- tim_wip_mdt %>%
  filter(mode_c!="missing") %>%
  nrow()

wfh_obs <- tim_wfh %>%
  filter(mode_c!="missing") %>%
  filter(tc==1) %>%
  nrow()

nonwfh_obs <- tim_wfh %>%
  filter(mode_c!="missing") %>%
  filter(tc==0) %>%
  nrow()

bike_obs <- tim_wip_mdt %>%
  filter(mode_c == "bike") %>% 
  filter(chain_c!="missing") %>% 
  nrow()
  
#################################################################
#                                                               #
#                        Charts                                 #
#                                                               #
#################################################################

################################################################################
# Overall trips in motion
################################################################################

# Set breaks for charts (3 hour intervals)
tim_breaks <- seq.POSIXt(from = as.POSIXct("2025-01-01 03:00:00"),
                         to = as.POSIXct("2025-01-02 03:00:00"),
                         by = "3 hours")

# Graph output of trips in motion by mode
figure1_3 <-
  # Get data
  trip_times_mode_c_mdt %>%
  # Remove missing modes
  filter(mode_c != "missing") %>%
  # Capitalize
  mutate(mode_c = recode_factor(mode_c,
                                "SOV" = "SOV",
                                "HOV" = "HOV",
                                "walk" = "Walk",
                                "transit" = "Transit",
                                "bike" = "Bike",
                                "schoolbus" = "School bus",
                                "other" = "Other")) %>% 
  
  # Create ggplot object
  ggplot(aes(x = time_band,y = rolling_count)) +
  geom_area(aes(fill = mode_c), position = position_stack(reverse = TRUE)) +
  #add 2019 trips in motion 
  geom_line(data=tim_2019, aes(x=time_band, y=rolling_count_total, color="2019 trips in motion", linetype="2019 trips in motion")) +
  
  # Adjust axes
  scale_x_datetime(labels = scales::date_format("%l%P", # Time without leading zero
                                                tz = "America/Chicago"),
                   breaks = tim_breaks) +
  scale_y_continuous(label = scales::comma,breaks = waiver(), n.breaks = 7) +
  
  # Manually add colors
  scale_fill_discrete(type = c("#2C2B7F","#38B2D8","#D8BA37","#43B649",
                               "#D93636","#7451A1","#D88134")) +

  scale_color_manual(
    name = NULL,
    values = c("2019 trips in motion" = "black")) +
  scale_linetype_manual(
    name = NULL, 
    values = c("2019 trips in motion" = 2)) +
  
  
  # Add CMAP style
  theme_cmap(gridlines = "hv",
             panel.grid.major.x = element_line(color = "light gray"),
             legend.max.columns = 7,
             xlab = "Time of day",
             ylab = "Weekday trips in motion")


finalize_plot(figure1_3,
              " ",
              # paste0(
              #   "Note: Trips in motion are 25-minute rolling averages of travelers in motion. Includes 
              #   trips by residents age 5 and older 
              # of the CMAP seven-county region. Includes
              # only trips that were within, to, and/or from one of those counties.
              # <br><br>
              # Sample size: Figures are based on a total of ",
              #   format(mode_obs,big.mark = ","),
              #   " records.
              # <br><br>
              # Source: Chicago Metropolitan Agency for Planning analysis of My
              # Daily Travel data."),
              filename = "tim_mode_w2019",
              mode = c("png"),
              height = 4.5,
              width = 8,
              sidebar_width = 0,
              overwrite = TRUE
)

################################################################################
# trips in motion for people who wfh at least once a week
################################################################################

# Graph output of trips in motion by mode
figure1_3_tc <-
  # Get data
  trip_times_mode_c_tc %>%
  # Remove missing modes
  filter(mode_c != "missing") %>%
  # Capitalize
  mutate(mode_c = recode_factor(mode_c,
                                "SOV" = "SOV",
                                "HOV" = "HOV",
                                "walk" = "Walk",
                                "transit" = "Transit",
                                "bike" = "Bike",
                                "schoolbus" = "School bus",
                                "other" = "Other")) %>% 
  
  # Create ggplot object
  ggplot(aes(x = time_band,y = rolling_count)) +
  geom_area(aes(fill = mode_c), position = position_stack(reverse = TRUE)) +
  
  # Adjust axes
  scale_x_datetime(labels = scales::date_format("%l%P", # Time without leading zero
                                                tz = "America/Chicago"),
                   breaks = tim_breaks) +
  scale_y_continuous(label = scales::comma,breaks = waiver(), n.breaks = 6) +
  
  # Manually add colors
  scale_fill_discrete(type = c("#2C2B7F","#38B2D8","#D8BA37","#43B649",
                               "#D93636","#7451A1","#D88134")) +
  
  # Add CMAP style
  theme_cmap(gridlines = "hv",
             panel.grid.major.x = element_line(color = "light gray"),
             legend.max.columns = 7,
             xlab = "Time of day",
             ylab = "Weekday trips in motion \n for residents who telecommute") 

finalize_plot(figure1_3_tc,
              "Residents who report telecommuting travel more mid-day and rely more on non-car modes
              compared to those that never telecommute.",
              paste0(
                "Note: Trips in motion are 25-minute rolling averages. Includes 
                trips by employed residents age 5 and older 
              of the CMAP seven-county region who report telecommuting. Includes
              only trips that were within, to, and/or from one of those counties.
              <br><br>
              Sample size: Figures are based on a total of ",
                format(wfh_obs,big.mark = ","),
                " records.
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "tim_wfh",
              mode = c("png"),
              height = 4.5,
              overwrite = TRUE
)

################################################################################
# trips in motion for people who never wfh
################################################################################

# Graph output of trips in motion by mode
figure1_3_nontc <-
  # Get data
  trip_times_mode_c_nontc %>%
  # Remove missing modes
  filter(mode_c != "missing") %>%
  # Capitalize
  mutate(mode_c = recode_factor(mode_c,
                                "SOV" = "SOV",
                                "HOV" = "HOV",
                                "walk" = "Walk",
                                "transit" = "Transit",
                                "bike" = "Bike",
                                "schoolbus" = "School bus",
                                "other" = "Other")) %>% 
  
  # Create ggplot object
  ggplot(aes(x = time_band,y = rolling_count)) +
  geom_area(aes(fill = mode_c), position = position_stack(reverse = TRUE)) +
  
  # Adjust axes
  scale_x_datetime(labels = scales::date_format("%l%P", # Time without leading zero
                                                tz = "America/Chicago"),
                   breaks = tim_breaks) +
  scale_y_continuous(label = scales::comma,breaks = waiver(), n.breaks = 6) +
  
  # Manually add colors
  scale_fill_discrete(type = c("#2C2B7F","#38B2D8","#D8BA37","#43B649",
                               "#D93636","#7451A1","#D88134")) +
  
  # Add CMAP style
  theme_cmap(gridlines = "hv",
             panel.grid.major.x = element_line(color = "light gray"),
             legend.max.columns = 7,
             xlab = "Time of day",
             ylab = "Weekday trips in motion \n for residents who never telecommute")

finalize_plot(figure1_3_nontc,
              "Those that never telecommute are more likely to use cars and travel less
              mid-day compared to those that do telecommute.",
              paste0(
                "Note: Trips in motion are 25-minute rolling averages. Includes 
                trips by employed residents age 5 and older 
              of the CMAP seven-county region who never telecommute. Includes
              only trips that were within, to, and/or from one of those counties.
              <br><br>
              Sample size: Figures are based on a total of ",
                format(nonwfh_obs,big.mark = ","),
                " records.
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "tim_nonwfh",
              mode = c("png"),
              height = 4.5,
              overwrite = TRUE
)

################################################################################
# Trips in motion by trip chains and mode
################################################################################

figure1_4 <-
  # Get data
  trip_times_chain_c_mdt %>%
  filter(!is.na(chain_c)) %>%
  # Capitalize for presentation
  mutate(chain_c = recode_factor(chain_c,
                                 "work" = "Work",
                                 "shop" = "Shopping",
                                 "other" = "Other")) %>% 
  
  # Create ggplot object
  ggplot(aes(x = time_band,y = rolling_count)) +
  #geom_area(aes(fill = chain_c), position = position_stack(reverse = FALSE)) +
  geom_line(aes(color = chain_c), linewidth=1.5) +
  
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
             ylab = "Weekday trips in motion by trip type") +
  
  # Manually add colors
  scale_color_discrete(type = c("#2C2B7F","#D88134","#43B649"))


figure1_4_samplesize <-
  tim_wip_mdt %>% 
  ungroup() %>% 
  count(chain_c)

finalize_plot(figure1_4,
              title = " ",
              # caption = 
              #   paste0("Note: Trips in motion are 25-minute rolling averages of travelers in motion. Includes 
              # trips by residents age 5 and older of the CMAP seven-county region. Includes only trips that were within, to, 
              # and/or from one of those counties.
              # <br><br>
              # Sample size: 
              # <br>- Work (",
              #          format(figure1_4_samplesize %>%
              #                   filter(chain_c == "work") %>%
              #                   select(n) %>% 
              #                   as.numeric(),
              #                 big.mark = ","),
              #          ");
              #   <br>- Shopping (",
              #          format(figure1_4_samplesize %>%
              #                   filter(chain_c == "shop") %>%
              #                   select(n) %>% 
              #                   as.numeric(),
              #                 big.mark = ","),
              #          ");
              #   <br>- Other (",
              #          format(figure1_4_samplesize %>%
              #                   filter(chain_c == "other") %>%
              #                   select(n) %>% 
              #                   as.numeric(),
              #                 big.mark = ","),
              #          ").
              #   <br><br>
              #   Source: Chicago Metropolitan Agency for Planning analysis of My
              #   Daily Travel data."),
              filename = "tim_chain",
              height = 5,
              sidebar_width = 0,
              mode = c("png"),
              overwrite = TRUE)

# Understand how mode share varies within these trip chain peaks

am_peak <- interval(start = as.POSIXct("2025-01-01 06:00", tz = "America/Chicago"),
                    end = as.POSIXct("2025-01-01 09:00", tz = "America/Chicago"))

pm_peak <- interval(start = as.POSIXct("2025-01-01 15:00", tz = "America/Chicago"),
                    end = as.POSIXct("2025-01-01 19:00", tz = "America/Chicago"))

chain_peak_breakdown <-
  tim_wip_mdt %>% 
  filter(!is.na(chain_c)) %>%
  mutate(peak = case_when(
    int_overlaps(trip_interval,am_peak) ~ "Peak",
    int_overlaps(trip_interval,pm_peak) ~ "Peak",
    TRUE ~ "Off-peak"
  )) %>% 
  filter(mode_c != "missing")


chain_peak_mode_share <-
  pct_calculator(
    chain_peak_breakdown,
    breakdown_by = "mode_c",
    second_breakdown = "chain_c",
    third_breakdown = "peak",
    weight = "day_weight") %>% 
  # Recode chain
  mutate(chain_c = recode(chain_c,
                          "work" = "Work",
                          "shop" = "Shopping",
                          "other" = "Other"),
         pct = round(pct, 4)) %>% 
  ungroup()

figure1_5 <-
  chain_peak_mode_share %>% 
  mutate(mode_c = recode_factor(factor(mode_c,levels = mode_c_levels),
                                "SOV" = "SOV",
                                "HOV" = "HOV",
                                "walk" = "Walk",
                                "transit" = "Transit",
                                "bike" = "Bicycle",
                                "schoolbus" = "School bus",
                                "other" = "Other")) %>% 
  # Create ggplot object
  ggplot(aes(x = pct, y = peak,group = mode_c,
             # Only label bars that round to at least 5 percent
             label = ifelse(pct >=.05,scales::label_percent(accuracy = 1)(pct),""))) +
  geom_col(aes(fill = mode_c), position = position_stack(reverse = T),width = 0.85) +
  geom_text(position = position_stack(vjust = 0.5,reverse = T),
            color = "white") +
  
  # Adjust axis
  scale_x_continuous(labels = scales::label_percent(accuracy = 1),
                     expand = expansion(mult = c(.05,0))) +
  
  # Add CMAP style
  theme_cmap(gridlines = "v",panel.spacing = unit(20,"bigpts"),
             legend.max.columns = 7,
             vline = 0,
             xlab = "Mode share by trip chain type",
             axis.title.x = element_text(hjust = 0.5),
             strip.text = element_text(hjust = 0.5,vjust = 1,
                                       family = "Whitney Semibold")) +
  # Manually add colors
  scale_fill_discrete(type = c("#2C2B7F","#38B2D8","#D8BA37","#43B649",
                               "#D93636","#7451A1","#D88134")) +
  
  
  
  # Add faceting
  facet_wrap(~chain_c,ncol = 1)

figure1_5_samplesize <-
  chain_peak_mode_share %>% 
  group_by(chain_c,peak) %>% 
  summarize(n = sum(breakdown_n)) %>% 
  ungroup()

# Export finalized graphic
finalize_plot(figure1_5,
              "Travel choices differ significantly between peak and off-peak trips.",
              paste0(
                "Note: Includes trips by residents age 5 and older 
              of the CMAP seven-county region. Includes
              only trips that were within, to, and/or from one of those counties.
              Peak trips include all trips that were in motion between 6:00 a.m. 
              and 9:00 a.m. or between 3:00 p.m. and 7:00 p.m. Unlabeled bars 
              have less than 5 percent mode share.
              <br><br>
              Sample size (Work/Shopping/ Other):
              <br>- Peak (",
                paste(
                  format(figure1_5_samplesize %>% 
                           filter(chain_c == "Work", 
                                  peak == "Peak") %>% 
                           select(n) %>% 
                           as.numeric(),
                         big.mark = ","),
                  format(figure1_5_samplesize %>% 
                           filter(chain_c == "Shopping", 
                                  peak == "Peak") %>% 
                           select(n) %>% 
                           as.numeric(),
                         big.mark = ","),
                  format(figure1_5_samplesize %>% 
                           filter(chain_c == "Other", 
                                  peak == "Peak") %>% 
                           select(n) %>% 
                           as.numeric(),
                         big.mark = ","),
                  sep = "/"),
                ");
              <br>- Off-peak (",
                paste(
                  format(figure1_5_samplesize %>% 
                           filter(chain_c == "Work", 
                                  peak == "Off-peak") %>% 
                           select(n) %>% 
                           as.numeric(),
                         big.mark = ","),
                  format(figure1_5_samplesize %>% 
                           filter(chain_c == "Shopping", 
                                  peak == "Off-peak") %>% 
                           select(n) %>% 
                           as.numeric(),
                         big.mark = ","),
                  format(figure1_5_samplesize %>% 
                           filter(chain_c == "Other", 
                                  peak == "Off-peak") %>% 
                           select(n) %>% 
                           as.numeric(),
                         big.mark = ","),
                  sep = "/"),
                ").
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "mode_peak",
              height = 4.5,
              sidebar_width = 2.25,
              mode = c("png"),
              overwrite = T)

################################################################################
# Bikes (personal)
################################################################################

trip_times_bike_and_chain_c_mdt <-
  tim_calculator(data = tim_bike_mdt,
                 weights = "day_weight",
                 criteria = "chain_c",
                 rolling_window = 85)

# Graph output of trips in motion by purpose for bike trips (personal bike only)
figure4_5 <-
  # Get data
  trip_times_bike_and_chain_c_mdt %>%
  
  # Create ggplot object
  ggplot(aes(x = time_band,y = rolling_count)) +
  geom_area(aes(fill = chain_c), position = position_stack(reverse = T)) +
  
  # Adjust axes
  scale_x_datetime(labels = scales::date_format("%l%P", # Time without leading zero
                                                tz = "America/Chicago"),
                   breaks = tim_breaks) +
  scale_y_continuous(label = scales::comma) +
  
  # Add colors
  scale_fill_discrete(type = c("#2C2B7F","#43B649")) +
  
  # Add CMAP style
  theme_cmap(gridlines = "hv",legend.max.columns = 3,
             panel.grid.major.x = element_line(color = "light gray"),
             xlab = "Time of day",
             ylab = "Weekday bike trips in motion")

finalize_plot(figure4_5,
              "Overall bike usage was highest during the morning peak.",
              caption = paste0(
                "Note: Trips in motion are 85-minute rolling averages. Includes 
              trips by residents age 5 and older of the CMAP seven-county region.
              <br><br>
              Sample size: Figures are based on a total of ",
                format(bike_obs,big.mark = ","),
                " records.
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "tim_bike",
              height = 4,
              mode = c("png"),
              overwrite = TRUE,
)

