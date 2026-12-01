# This script contains the recoding schemes for variables in the My Daily Travel survey data

# Mode recodes
recode_mode <-
  c(
    "1"  = "School bus",
    "2"  = "Drive to ferry",
    "3" = "Drive to rail",
    "4"  = "Drive to bus",
    "5"  = "Walk to ferry",
    "6"  = "Walk to rail",
    "7"  = "Walk to bus",
    "8"  = "HOV (3+)",
    "9" = "HOV (2)",
    "10" = "SOV",
    "11" = "Bike",
    "12" = "Micromobility",
    "13" = "Taxi",
    "14" = "TNC",
    "15" = "Walk", 
    "16" = "Long distance mode",
    "17" = "Other",
    "18" = "Transit",
    "-1" = "Missing")

recode_mode_buckets <- 
  list(
    walk = c("Walk"),
    bike = c("Bike", "Micromobility"),
    transit = c("Transit", "Drive to rail", "Drive to bus", "Walk to rail", "Walk to bus"),
    SOV = c("SOV"),
    HOV = c("HOV (2)", "HOV (3+)"),
    schoolbus = "School bus",
    other = c("Drive to ferry", "Walk to ferry",
              "Taxi", "TNC", "Long distance mode", "Other"),
    missing = c("Missing"))
mode_c_levels <- c("SOV","HOV","transit","walk",
                   "schoolbus","bike","other","missing")

# Trip purpose recodes
recode_purpose <- c(
  "1" = "Home",
  "2" = "Work",
  "3" = "Work related",
  "4" = "School",
  "5" = "School related",
  "6" = "Escort",
  "7" = "Shop",
  "8" = "Meal",
  "9" = "Social/recreational",
  "10" = "Errand",
  "11" = "Change mode",
  "12" = "Overnight",
  "13" = "Other",
  "14" = "Loop",
  "-1" = "Missing",
  "995" = "Missing"
)

recode_purpose_buckets <-
  list(
    home = "Home",
    
    work = c("Work",
             "Work related"),
    school = c("School",
               "School related"),
    
    "shopping/errands" =
      c("Shop", "Errand"),
  
    dining = c("Meal"),
    
    "social/recreational" = "Social/recreational",
    
    transport = c("Escort"),
    
    transfer = c("Change mode"),
    
    other = c("Overnight",
              "Other",
              "Loop"),
    
    missing = "Missing")

purpose_c_levels <- c("work","home","school","shopping/errands",
                    "dining","social/recreational",
                    "transport","transfer","other","missing")

# Income recodes
recode_income <-
  c("1" = "less than $15,000",
    "2" = "$15,000 to $24,999",
    "3" = "$25,000 to $29,999",
    "4" = "$30,000 to $34,999",
    "5" = "$35,000 to $49,999",
    "6" = "$50,000 to $59,999",
    "7" = "$60,000 to $74,999",
    "8" = "$75,000 to $99,999",
    "9" = "$100,000 to $149,999",
    "10" = "$150,000 to $199,999",
    "11" = "200,000 to $249,000",
    "12" = "$250,000 or more",
    "999" = "prefer not to answer")

recode_income_buckets <-
  list(low = c("less than $15,000", "$15,000 to $24,999", "$25,000 to $29,999","$30,000 to $34,999"),
       `middle-low` = c("$35,000 to $49,999", "$50,000 to $59,999"),
       `middle-high` = c("$60,000 to $74,999", "$75,000 to $99,999"),
       high = c("$100,000 to $149,999", "$150,000 to $199,999", "200,000 to $249,000", "$250,000 or more"),
       missing = c("prefer not to answer"))
