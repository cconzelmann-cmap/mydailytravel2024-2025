library(lubridate)

# We want to keep all weekdays from April 28, 2024 to June 13, 2025. This
# represents the time period during which respondants reported travel
mdt_int <-  interval(ymd_hms("2024-04-28 03:00:00",tz = "America/Chicago"),
                     ymd_hms("2025-06-13 02:59:59",tz = "America/Chicago"))

number_of_weekdays <-
  sum(!weekdays(seq(ymd("2024-04-28"),
                    ymd("2025-06-13"),
                    by = "days")) %in% c("Saturday", "Sunday"))
  