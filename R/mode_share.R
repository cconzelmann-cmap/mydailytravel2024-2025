library(tidyverse)
library(cmapplot)
library(ggpattern)

setwd("~/GitHub/mydailytravel2024-2025")
source("R/helper_fns.R")
source("R/data_cleaning.R")

#################################################
#                                               #
#                 Data Prep                     #
#                                               #
#################################################

mode_share_base_mdt <-mdt %>%          # 51985 records                    
   # Exclude trips with no travel distance. 
  filter(distance_miles > 0) %>%  # 51436 records         
  # Exclude trips with a "missing" mode
  filter(mode_c != "missing") %>%  # 50892 records 
  filter(age > 1)  %>% # 50188 records
  # Recode income buckets for publication
  mutate(hhinc_c = recode(income_detailed,
                          "12" = "$150K or more",
                          "11" = "$150K or more",
                          "10" = "$150K or more",
                          "9" = "$100K to $149K",
                          "8" = "$60K to $99K",
                          "7" = "$60K to $99K",
                          "6" = "$35K to $59K",
                          "5" = "$35K to $59K",
                          "4" = "$15K to $34K",
                          "3" = "$15K to $34K",
                          "2" = "$15K to $34K",
                          "1" = "Less than $15K",
                          .default = "")) %>% 
  # Exclude improbable walk trips
  filter(improbable_walk == 0)     %>%   # 50133 records
  filter(!(travel_dow %in% c(6,7, 1, 5))) #29832 records

#################################################
#                                               #
#                  Analysis                     #
#                                               #
#################################################

# Create baseline totals for percentage calculations
mode_all_mdt <-
  pct_calculator(mode_share_base_mdt,
                 breakdown_by = "mode_c",
                 weight = "day_weight") %>% 
  ungroup()

mode_detailed_all_mdt <-
  pct_calculator(mode_share_base_mdt,
                 breakdown_by = "linked_trip_mode",
                 weight = "day_weight") %>% 
  ungroup()

## Export overall mode share for prose
mode_all_mdt %>% select(mode_c,pct) %>% mutate(pct = round(pct * 100))

# Analyze percents at the county and region-wide level
mode_counties_mdt <-
  pct_calculator(
    mode_share_base_mdt,
    breakdown_by = "mode_c",
    second_breakdown = "home_county_chi",
    weight = "day_weight") %>% 
  # Add the regional total calculated above
  rbind(mode_all_mdt %>% mutate(home_county_chi = "CMAP region")) %>% 
  ungroup()

# Analyze percents by household income
mode_income_mdt <-
  pct_calculator(
    # Keep all respondents with a reported household income
    mode_share_base_mdt %>% filter(income_detailed !=999),
    # Execute the rest of the function
    breakdown_by = "mode_c",
    second_breakdown = "hhinc_c",
    weight = "day_weight") %>%
  # Add baseline totals
  rbind(mode_all_mdt %>% mutate(hhinc_c = "CMAP region")) %>% 
  ungroup() %>% 
  mutate(hhinc_c = factor(hhinc_c,levels = c("$150K or more",
                                             "$100K to $149K",
                                             "$60K to $99K",
                                             "$35K to $59K",
                                             "$15K to $34K",
                                             "Less than $15K",
                                             "CMAP region")))

# Analyze percents by race and ethnicity
mode_race_mdt <-
  pct_calculator(
    # Keep all respondents with a reported race and ethnicity
    mode_share_base_mdt %>% filter(race_eth != "missing"),
    # Execute the rest of the function
    breakdown_by = "mode_c",
    second_breakdown = "race_eth",
    weight = "day_weight") %>%
  # Add baseline totals
  rbind(mode_all_mdt %>% mutate(race_eth = "CMAP region")) %>% 
  # Recode for publication
  mutate(race_eth = recode_factor(factor(race_eth),
                                  "Other" = "Other",
                                  "Black" = "Black",
                                  "Asian" = "Asian",
                                  "Hispanic/Latino" = "Hispanic/Latino",
                                  "White" = "White",
                                  "CMAP region" = "CMAP region")) %>% 
  ungroup()

# Analyze percents by age
# Age bins
age_breaks <- c(1,4,6, 8, 10, 12)
age_labels <- c("5 to 17","18 to 34", "35 to 54",  "55 to 74", "75 and above")

mode_age_mdt <-
  pct_calculator(
    # Add age bins
    mode_share_base_mdt %>% 
      mutate(age_bin=cut(age,breaks=age_breaks,labels=age_labels)),
    # Execute the rest of the function
    breakdown_by = "mode_c",
    second_breakdown = "age_bin",
    weight = "day_weight") %>%
  # Add baseline totals
  rbind(mode_all_mdt %>% mutate(age_bin = "CMAP region")) %>% 
  # Reorder factors for publication
  mutate(age_bin = factor(age_bin,levels = c("75 and above",
                                             "55 to 74",
                                             "35 to 54",
                                             "18 to 34",
                                             "5 to 17",
                                             "CMAP region"))) %>%
  ungroup()

# Analyze percents by mileage
# Mileage bins
mileage_breaks <- c(-1,.25,.5,1,2.5,5,10,25,50,100)
mileage_labels <- c("<=0.25","0.25 to 0.5","0.5 to 1","1 to 2.5","2.5 to 5",
                    "5 to 10","10 to 25","25 to 50","50 to 100")

mode_mileage_mdt <-
  pct_calculator(
    # Add mileage bins
    mode_share_base_mdt %>% 
      mutate(mileage_bin=cut(distance_miles,breaks=mileage_breaks,
                             labels=mileage_labels)) %>% 
      filter(!is.na(mileage_bin)),
    # Execute the rest of the function
    breakdown_by = "mode_c",
    second_breakdown = "mileage_bin",
    weight = "day_weight") %>%
  mutate(mileage_bin = factor(mileage_bin)) %>% 
  ungroup()

# Analyze percents by gender
mode_gender_mdt <-
  pct_calculator(
    mode_share_base_mdt %>% filter(gender<900),
    breakdown_by = "mode_c",
    second_breakdown = "gender",
    weight = "day_weight") %>% 
  # Remove DK/RF
  # Recode sex
  mutate(gender = recode(gender,
                      "1" = "Female",
                      "2" = "Male",
                      "3" = "Nonbinary")) %>% 
  # Add the regional total calculated above
  rbind(mode_all_mdt %>% mutate(gender = "CMAP region")) %>% 
  ungroup()

################################################################################
# Mode share by home county
################################################################################

figure1_1_labels <-
  mode_counties_mdt %>%
  filter(mode_c %in% c("walk","transit","bike","schoolbus","other")) %>%
  group_by(home_county_chi) %>%
  summarize(label = sum(pct))

# Create plot
figure1_1 <-
  # Get data
  mode_counties_mdt %>%
  # Add labels
  left_join(figure1_1_labels, by = "home_county_chi") %>%
  # Make changes for graphing
  mutate(
    # Reorder factors and capitalize
    mode_c = recode_factor(factor(mode_c,levels = 
                                    c("SOV","HOV","walk",
                                      "transit","bike","schoolbus","other")),
                           "SOV" = "SOV",
                           "HOV" = "HOV",
                           "walk" = "Walk",
                           "transit" = "Transit",
                           "bike" = "Bike",
                           "schoolbus" = "School bus",
                           "other" = "Other"),
    # Make driver/passenger go on the left-hand-side of the graph
    pct = ifelse(mode_c %in% c("SOV","HOV"),-1 *pct,pct),
    # Add flag for CMAP region for pattern in display
    type = ifelse(home_county_chi == "CMAP region","1","0")) %>%
  
  # Create ggplot object
  ggplot(aes(x = pct, y = reorder(home_county_chi,label),group = mode_c)) +
  # Use "geom_col_pattern" to add texture to a subset of columns
  ggpattern::geom_col_pattern(aes(fill = mode_c,pattern = type),
                              pattern_color = "white",
                              pattern_fill = "white",
                              pattern_angle = 45,
                              pattern_density = 0.125,
                              pattern_size = 0.2,
                              pattern_spacing = 0.02,
                              position = position_stack(reverse = T),
                              width = 0.85) +  
  # Re-assign patterns manually
  scale_pattern_manual(values = c("1" = "stripe",
                                  "0" = "none"),
                       guide = "none") +
  
  # Add CMAP style
  theme_cmap(gridlines = "v", vline = 0,
             xlab = "Driving                                                      Alternatives to driving\nMode share by home jurisdiction") +
  # Add colors
  scale_fill_manual(values = c("#38B2D8","#2C2B7F","#D8BA37","#43B649","#D93636","#7451A1","#D88134"),
                    labels = c("SOV","HOV","Walk","Transit","Bike","School bus","Other")) +
  
  # Adjust axis
  scale_x_continuous(breaks = seq(-1,.5,by = .25), 
                     labels = scales::label_percent()(abs(seq(-1,.5,by = .25))),
                     limits = c(-1,.5),
                     expand = expansion(mult = c(.05,0))
  ) +
  
  # Adjust legend for formatting
  guides(fill = guide_legend(ncol = 7,
                             override.aes = list(fill = c("#2C2B7F","#38B2D8","#D8BA37",
                                                          "#43B649","#D93636","#7451A1",
                                                          "#D88134"),
                                                 pattern = "none")))

# Export finalized graphic
finalize_plot(figure1_1,
              title = " ",
              # caption = 
              #   paste0(
              #     "Note: Includes trips by residents age 5 and older of the 
              # CMAP seven-county region. Includes only 
              # trips that were within, to, and/or from one of those counties.
              # <br><br>
              # Sample size: Figures are based on a total of ",
              #     format(nrow(mode_share_base_mdt),big.mark = ","),
              #     " recorded trips. 
              # <br><br>
              # Source: Chicago Metropolitan Agency for Planning analysis of My
              # Daily Travel data, 2026."),
              filename = "mode_share_county",
              #height = 4.25,
              sidebar_width = 0,
              width = 10,
              mode = c("png"),
              overwrite = T)

################################################################################
# Chart of mode share by mileage (vertical)
################################################################################

# Create labels
figure1_2_labels <-
  mode_mileage_mdt %>%
  filter(mode_c %in% c("walk","transit","bike","schoolbus","other")) %>%
  group_by(mileage_bin) %>%
  summarize(label = sum(pct))

# Create plot
figure1_2 <-
  # Get data
  mode_mileage_mdt %>%
  # Make changes for graphing
  mutate(
    # Reorder factors and capitalize
    mode_c = recode_factor(factor(mode_c,levels = 
                                    c("SOV","HOV","walk",
                                      "transit","bike","schoolbus",
                                      "other")),
                           "SOV" = "By car",
                           "HOV" = "By car",
                           "walk" = "Walk",
                           "transit" = "Transit",
                           "bike" = "Bike",
                           "schoolbus" = "School bus",
                           "other" = "Other")) %>% 
  group_by(mode_c,mileage_bin) %>% 
  summarize(pct = sum(pct)) %>% 
  mutate(pct = ifelse(mode_c == "By car",-1*pct,pct)) %>% 
  # Join labels
  left_join(figure1_2_labels,by = c("mileage_bin")) %>% 
  
  # Create ggplot object
  ggplot(aes(x = mileage_bin,y = pct,group = mode_c,
             # Only label bars that are at least 5 percent
             label = ifelse(abs(pct) >=.05,scales::label_percent(accuracy = 1)(abs(pct)),""))) +
  geom_col(aes(fill = mode_c),
           position = position_stack(reverse = T),
           width = 0.85) +
  geom_text(aes(group = mode_c),
            position = position_stack(vjust = 0.5,reverse = T),
            color = "white") +
  geom_label(aes(label = scales::label_percent(accuracy = 1)(label),y = label),
             vjust = -.04,label.size = 0,
             label.r = grid::unit(0,"lines"),
             fill = "white") +
  
  # Add CMAP style
  theme_cmap(gridlines = "h",hline = 0, legend.max.columns = 7,
             axis.text = element_text(size = 11),
             xlab = "Mileage traveled from origin to destination",
             ylab = "Mode share\nDriving                Alternatives to driving") +
  # Add colors
  scale_fill_discrete(type = c("#38B2D8","#D8BA37","#43B649","#D93636","#7451A1","#D88134")) +
  
  # Adjust axis
  scale_y_continuous(breaks = seq(-1,.75,by = .25), 
                     labels = scales::label_percent()(abs(seq(-1,.75,by = .25))),
                     limits = c(-1,.8)
  )

# Export finalized graphic
finalize_plot(figure1_2,
              title = "Travelers relied most on non-car modes for the shortest trips.",
              caption = 
                paste0(
                  "Note: Includes trips by residents age 5 and older of the
              CMAP seven-county region. Includes only
              trips that were within, to, and/or from one of those counties.Unlabeled bars have less than
              5 percent mode share. \"By car\" includes trips as either HOV or SOV trips
              (not including services like taxis or TNCs).
              <br><br>
              Sample size: Figures are based on a total of ",
                  format(nrow(mode_share_base_mdt),big.mark = ","),
                  " recorded trips.
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "mode_share_mileage",
              sidebar_width = 2.25,
              height = 5,
              mode = c("png"),
              overwrite = T)

################################################################################
# Chart of mode share by race
################################################################################

# Create labels
figure2_5_labels <-
  mode_race_mdt %>%
  filter(mode_c %in% c("walk","transit","bike","schoolbus","other")) %>%
  group_by(race_eth) %>%
  summarize(label = sum(pct))

# Create plot
figure2_5 <-
  # Get data
  mode_race_mdt %>%
  # Add labels
  left_join(figure2_5_labels, by = "race_eth") %>%
  # Make changes for graphing
  mutate(
    # Reorder factors and capitalize
    mode_c = recode_factor(factor(mode_c,levels = 
                                    c("SOV","HOV","walk",
                                      "transit","bike","schoolbus",
                                      "other")),
                           "HOV" = "HOV",
                           "SOV" = "SOV",
                           "walk" = "Walk",
                           "transit" = "Transit",
                           "bike" = "Bike",
                           "schoolbus" = "School bus",
                           "other" = "Other"),
    # Make driver/passenger go on the left-hand-side of the graph
    pct = ifelse(mode_c %in% c("SOV","HOV"),-1 *pct,pct),
    # Add flag for CMAP region for pattern in display
    type = ifelse(race_eth == "CMAP region","1","0")) %>%
  
  # Create ggplot object
  ggplot(aes(x = pct, y = reorder(str_wrap(race_eth,18),label),group = mode_c)) +
  # Use "geom_col_pattern" to add texture to a subset of columns
  ggpattern::geom_col_pattern(aes(fill = mode_c,pattern = type),
                              pattern_color = "white",
                              pattern_fill = "white",
                              pattern_angle = 45,
                              pattern_density = 0.125,
                              pattern_size = 0.2,
                              pattern_spacing = 0.02,
                              position = position_stack(reverse = T),
                              width = 0.85) +  
  # Re-assign patterns manually
  scale_pattern_manual(values = c("1" = "stripe",
                                  "0" = "none"),
                       guide = "none") +
  
  # Add CMAP style
  theme_cmap(gridlines = "v", vline = 0, legend.max.columns = 6,
             xlab = "Driving                                Alternatives to driving\nMode share by race and ethnicity") +
  # Add colors
  scale_fill_manual(values = c("#38B2D8","#2C2B7F","#D8BA37","#43B649","#D93636","#7451A1","#D88134"),
                    labels = c("SOV","HOV","Walk","Transit","Bike","School bus","Other")) +
  
  # Adjust axis
  scale_x_continuous(breaks = seq(-1,.5,by = .25), 
                     labels = scales::label_percent()(abs(seq(-1,.5,by = .25))),
                     limits = c(-1,.5),
                     expand = expansion(mult = c(.05,0)))+
  
  # Adjust legend for formatting
  guides(fill = guide_legend(ncol = 7,
                             override.aes = list(fill = c("#2C2B7F","#38B2D8","#D8BA37",
                                                          "#43B649","#D93636","#7451A1",
                                                          "#D88134"),
                                                 pattern = "none")))
# Export finalized graphic
finalize_plot(figure2_5,
              title = "White residents in the region were the likeliest to rely 
              on cars for their transportation.",
              caption = 
                paste0(
                  "Note: Includes trips by residents age 5 and older of the 
              CMAP seven-county region. Includes only 
              trips that were within, to, and/or from one of those counties. 
              <br><br>
              Sample size: Figures are based on a total of ",
                  format(nrow(mode_share_base_mdt),big.mark = ","),
                  " recorded trips. 
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "mode_share_race_eth",
              height = 4,
              sidebar_width = 2.5,
              mode = c("png"),
              overwrite = T)

################################################################################
# Chart of mode share by income
################################################################################

# Create labels
figure2_6_labels <-
  mode_income_mdt %>%
  filter(mode_c %in% c("walk","transit","bike","schoolbus","other")) %>%
  group_by(hhinc_c) %>%
  summarize(label = sum(pct))

# Create plot
figure2_6 <-
  # Get data
  mode_income_mdt %>%
  # Add labels
  left_join(figure2_6_labels, by = "hhinc_c") %>%
  # Make changes for graphing
  mutate(
    # Reorder factors and capitalize
    mode_c = recode_factor(factor(mode_c,levels = 
                                    c("SOV","HOV","walk",
                                      "transit","bike","schoolbus",
                                      "other")),
                           "HOV" = "HOV",
                           "SOV" = "SOV",
                           "walk" = "Walk",
                           "transit" = "Transit",
                           "bike" = "Bike",
                           "schoolbus" = "School bus",
                           "other" = "Other"),
    # Make driver/passenger go on the left-hand-side of the graph
    pct = ifelse(mode_c %in% c("SOV","HOV"),-1 *pct,pct),
    # Add flag for CMAP region for pattern in display
    type = ifelse(hhinc_c == "CMAP region","1","0")) %>%
  
  # Create ggplot object
  ggplot(aes(x = pct, y = hhinc_c,group = mode_c)) +
  # Use "geom_col_pattern" to add texture to a subset of columns
  ggpattern::geom_col_pattern(aes(fill = mode_c,pattern = type),
                              pattern_color = "white",
                              pattern_fill = "white",
                              pattern_angle = 45,
                              pattern_density = 0.125,
                              pattern_size = 0.2,
                              pattern_spacing = 0.02,
                              position = position_stack(reverse = T),
                              width = 0.85) +   
  # Re-assign patterns manually
  scale_pattern_manual(values = c("1" = "stripe",
                                  "0" = "none"),
                       guide = "none") +
  
  # Add CMAP style
  theme_cmap(gridlines = "v", vline = 0, legend.max.columns = 6,
             xlab = "Driving                                Alternatives to driving\nMode share by household income") +
  # Add colors
  scale_fill_manual(values = c("#38B2D8","#2C2B7F","#D8BA37","#43B649","#D93636","#7451A1","#D88134"),
                    labels = c("SOV","HOV","Walk","Transit","Bike","School bus","Other")) +
  
  # Adjust axis
  scale_x_continuous(breaks = seq(-1,.5,by = .25), 
                     labels = scales::label_percent()(abs(seq(-1,.5,by = .25))),
                     limits = c(-1,.5),
                     expand = expansion(mult = c(.05,0)))+
  
  # Adjust legend for formatting
  guides(fill = guide_legend(ncol = 7,
                             override.aes = list(fill = c("#2C2B7F","#38B2D8","#D8BA37",
                                                          "#43B649","#D93636","#7451A1",
                                                          "#D88134"),
                                                 pattern = "none")))

# Export finalized graphic
finalize_plot(figure2_6,
              title = "Households with less than $35,000 in income were the most
              reliant  on non-car modes, but the highest-income households also
              neared the regional average.",
              caption = 
                paste0(
                  "Note: Includes trips by residents age 5 and older of the
              CMAP seven-county region. Includes only
              trips that were within, to, and/or from one of those counties.
              <br><br>
              Sample size: Figures are based on a total of ",
                  format(nrow(mode_share_base_mdt),big.mark = ","),
                  " recorded trips. 
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "mode_share_income",
              mode = c("png"),
              height = 4.5,
              sidebar_width = 2.5,
              overwrite = T)

################################################################################
# Chart of transit use by trip chain and income
################################################################################

# Analyze percents by household income for trip chain
transit_chain_income_mdt <-
  pct_calculator(
    # Keep all respondents with a reported household income
    mode_share_base_mdt %>% filter(income_detailed !=999) %>% filter(!is.na(chain_c)) %>%
      # Keep only transit trips
      filter(mode_c == "transit"),
    # Execute the rest of the function
    breakdown_by = "chain_c",
    second_breakdown = "hhinc_c",
    weight = "day_weight") %>% 
  arrange(chain_c) %>% 
  # Reorder
  mutate(hhinc_c = factor(hhinc_c,levels = c("$150K or more",
                                             "$100K to $149K",
                                             "$60K to $99K",
                                             "$35K to $59K",
                                             "$15K to $34K",
                                             "Less than $15K")))



# Create chart of transit use by income and trip chain
figure2_7 <-
  # Get data
  transit_chain_income_mdt %>% 
  # Rename for presentation
  mutate(chain_c = recode_factor(chain_c,
                                 "work" = "Work",
                                 "shop" = "Shopping",
                                 "other" = "Other")) %>%
  
  # Create ggplot object
  ggplot(aes(x = pct, y = hhinc_c, fill = chain_c,
             # Only label bars that round to at least 5 percent
             label = ifelse(pct >=.05,scales::label_percent(accuracy = 1)(pct),""))) + 
  geom_col(position = position_stack(reverse = T), width = 0.85) +
  geom_text(aes(group = chain_c), 
            position = position_stack(reverse = T,vjust = 0.5),
            color = "white") +
  
  # Add CMAP theme
  theme_cmap(xlab = "Share of transit trips by household income and trip purpose",
             gridlines = "v") +
  scale_fill_manual(values = c("#2C2B7F","#D88134","#43B649")) +
  
  # Adjust axis
  scale_x_continuous(labels = scales::label_percent(accuracy = 1),
                     expand = expansion(mult = c(.05,0)))

figure2_7_samplesize <-
  transit_chain_income_mdt %>% 
  ungroup() %>% 
  select(hhinc_c,n = total_n) %>% 
  distinct()

finalize_plot(figure2_7,
              title = " ",
              # caption = paste0(
              #   "Note: Includes trips by residents age 5 and older of the 
              # CMAP seven-county region. Includes only 
              # trips that were within, to, and/or from one of those counties. 
              # Unlabeled bars have less than 5 percent mode share.
              # <br><br>
              # Sample size:
              # <br>- <$15K (",
              #   format(figure2_7_samplesize %>% 
              #            filter(hhinc_c == "Less than $15K") %>% 
              #            select(n) %>% 
              #            as.numeric(),
              #          big.mark = ","),
              #   ")
              # <br>- $15-34K (",
              #   format(figure2_7_samplesize %>% 
              #            filter(hhinc_c == "$15K to $34K") %>% 
              #            select(n) %>% 
              #            as.numeric(),
              #          big.mark = ","),
              #   ")
              # <br>- $35-59K (",
              #   format(figure2_7_samplesize %>% 
              #            filter(hhinc_c == "$35K to $59K") %>% 
              #            select(n) %>% 
              #            as.numeric(),
              #          big.mark = ","),
              #   ")
              # <br>- $60-99K (",
              #   format(figure2_7_samplesize %>% 
              #            filter(hhinc_c == "$60K to $99K") %>% 
              #            select(n) %>% 
              #            as.numeric(),
              #          big.mark = ","),
              #   ")
              # <br>- $100-149K (",
              #   format(figure2_7_samplesize %>% 
              #            filter(hhinc_c == "$100K to $149K") %>% 
              #            select(n) %>% 
              #            as.numeric(),
              #          big.mark = ","),
              #   ")
              # <br>- >=$150K (",
              #   format(figure2_7_samplesize %>% 
              #            filter(hhinc_c == "$150K or more") %>% 
              #            select(n) %>% 
              #            as.numeric(),
              #          big.mark = ","),
              #   ")
              #   <br><br>
              #   Source: Chicago Metropolitan Agency for Planning analysis of My 
              #   Daily Travel data."),
              filename = "transit_chain_income",
              #height = 5,
              height = 5.5,
              sidebar_width = 0,
              mode = c("png"),
              overwrite = T)

################################################################################
# Chart of mode share by age
################################################################################

# Create labels
figure2_8_labels <-
  mode_age_mdt %>%
  filter(mode_c %in% c("walk","transit","bike","schoolbus","other")) %>%
  group_by(age_bin) %>%
  summarize(label = sum(pct))

# Create plot
figure2_8 <-
  # Get data
  mode_age_mdt %>%
  # Add labels
  left_join(figure2_8_labels, by = "age_bin") %>%
  # Make changes for graphing
  mutate(
    # Reorder factors and capitalize
    mode_c = recode_factor(factor(mode_c,levels = 
                                    c("SOV","HOV","walk",
                                      "transit","bike","schoolbus",
                                      "other")),
                           "HOV" = "HOV",
                           "SOV" = "SOV",
                           "walk" = "Walk",
                           "transit" = "Transit",
                           "bike" = "Bike",
                           "schoolbus" = "School bus",
                           "other" = "Other"),
    # Make driver/passenger go on the left-hand-side of the graph
    pct = ifelse(mode_c %in% c("SOV","HOV"),-1 *pct,pct),
    # Add flag for CMAP region for pattern in display
    type = ifelse(age_bin == "CMAP region","1","0")) %>%
  
  # Create ggplot object
  ggplot(aes(x = pct, y = age_bin)) +
  # Use "geom_col_pattern" to add texture to a subset of columns
  ggpattern::geom_col_pattern(aes(fill = mode_c,pattern = type),
                              pattern_color = "white",
                              pattern_fill = "white",
                              pattern_angle = 45,
                              pattern_density = 0.125,
                              pattern_size = 0.2,
                              pattern_spacing = 0.02,
                              position = position_stack(reverse = T),
                              width = 0.85) +  
  # Re-assign patterns manually
  scale_pattern_manual(values = c("1" = "stripe",
                                  "0" = "none"),
                       guide = "none") +
  
  # Add CMAP style
  theme_cmap(gridlines = "v", vline = 0, legend.max.columns = 6,
             xlab = "Driving                                Alternatives to driving\nMode share by age") +
  # Add colors
  scale_fill_manual(values = c("#38B2D8","#2C2B7F","#D8BA37","#43B649","#D93636","#7451A1","#D88134"),
                    labels = c("SOV","HOV","Walk","Transit","Bike","School bus","Other")) +
  
  # Adjust axis
  scale_x_continuous(breaks = seq(-1,.5,by = .25), 
                     labels = scales::label_percent()(abs(seq(-1,.5,by = .25))),
                     limits = c(-1,.5),
                     expand = expansion(mult = c(.05,0)))+
  
  # Adjust legend for formatting
  guides(fill = guide_legend(ncol = 7,
                             override.aes = list(fill = c("#2C2B7F","#38B2D8","#D8BA37",
                                                          "#43B649","#D93636","#7451A1",
                                                          "#D88134"),
                                                 pattern = "none")))
finalize_plot(figure2_8,
              title = "Children and young adults relied more on non-car modes.",
              caption = 
                paste0(
                  "Note: Includes trips by residents age 5 and older of the 
              CMAP seven-county region. Includes only 
              trips that were within, to, and/or from one of those counties.
              <br><br>
              Sample size: Figures are based on a total of ",
                  format(nrow(mode_share_base_mdt),big.mark = ","),
                  " recorded trips. 
              <br><br>
              Source: Chicago Metropolitan Agency for Planning analysis of My
              Daily Travel data."),
              filename = "mode_share_age",
              height = 3.5,
              sidebar_width = 2.5,
              mode = c("png"),
              overwrite = T)
