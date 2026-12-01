
age_breaks <- c(1,4,6, 8, 10, 12)
age_labels <- c("5 to 17","18 to 34", "35 to 54",  "55 to 74", "75 and above")

age_gender_check <- tim_wip_mdt %>% 
  mutate(tot_trips = sum(day_weight), 
         age_bin=cut(age,breaks=age_breaks,labels=age_labels)) %>% 
  group_by(gender, age_bin) %>% 
  mutate(tot_trips_gender_age = sum(day_weight), 
         pct = (tot_trips_gender_age/tot_trips)*100) %>% 
  summarize(pct_gender_age = first(pct))


inc_check <- tim_wip_mdt %>% 
  mutate(tot_trips = sum(day_weight)) %>% 
  group_by(income) %>% 
  mutate(tot_trips_inc = sum(day_weight), 
         pct = tot_trips_inc/tot_trips) %>% 
  summarize(pct_inc = first(pct))

