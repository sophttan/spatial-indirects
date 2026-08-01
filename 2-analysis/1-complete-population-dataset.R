# Sophia Tan
# generate complete dataset with test data, vaccine data, housing data, etc.

source(here::here("0-config.R"))

# load housing data
housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/housing_full_pandemic_051323-03182026.csv")

# get earliest day of incarceration (earliest is 2/28/2020) - cases and controls
# need to have been incarcerated by 3/31/2020
housing_first <- housing %>% group_by(ResidentId) %>% summarise(Night=min(Night))
# get list of residents that are eligible for inclusion based on housing requirement (must have been incarcerated by March 2020)
excluded <- (housing_first %>% group_by(ResidentId) %>% filter(min(Night)>="2021-01-01"))$ResidentId %>% unique()

# filter housing data to be used to identify roommates (starting closer to study period)
housing_relevant <- housing %>% filter(Night >= "2020-11-15")
rm(housing) # clear data for memory
gc()

# add column to know if a resident was incarcerated late (on or after 1/1/2021)
housing_relevant <- housing_relevant %>% mutate(inc_late=ResidentId%in%excluded)

## add security data (daily level)
security <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/cleaned_security_data_may.csv")

housing_relevant_security <- housing_relevant %>% arrange(ResidentId,Day) %>% 
  full_join(security %>% mutate(Day=Starting), by=c("ResidentId", "Day"))
housing_relevant_security <- housing_relevant_security %>% arrange(ResidentId,Day) %>%
  group_by(ResidentId) %>%
  fill(level, .direction = "down")
housing_relevant_security <- housing_relevant_security %>% filter(Day>="2020-11-15"&!RoomId%>%is.na())
rm(housing_relevant)
gc()

# get most common security level in a building to use as a covariate in the building analysis
building_security <- housing_relevant_security %>% group_by(Institution, BuildingId, Day, level) %>% 
  summarise(n=n()) %>%
  filter(!level%>%is.na()) %>%
  group_by(Institution, BuildingId, Day) %>% arrange(desc(n)) %>% summarise(building_level=first(level), n=sum(n))

building_security %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/building-security-may-032326.csv")

housing_relevant_security <- housing_relevant_security %>% select(!c(Starting, Ending))

gc()

## add testing data
testing <- read_csv("D:/CCHCS_premium/st/cleaned-data/complete_testing_data051324.csv")
housing_relevant_test <- housing_relevant_security %>%
  full_join(testing %>% 
              select(ResidentId, Day) %>% 
              mutate(has_test=T, last_test=Day) %>% 
              filter(ResidentId %in% housing_relevant_security$ResidentId), by=c("ResidentId","Day"))

housing_relevant_test <- housing_relevant_test %>% group_by(ResidentId) %>% 
  arrange(Day) %>% fill(last_test, .direction="down")
housing_relevant_test %>% arrange(ResidentId, Day) %>% head(100) %>% view()

housing_relevant_test_filtered <- housing_relevant_test %>% filter(Night >= "2020-11-15")
housing_relevant_test_filtered <- housing_relevant_test_filtered %>% mutate(time_since_test=difftime(Day, last_test, units="days")%>%as.numeric())
housing_relevant_test_filtered %>% filter(inc_late%>%is.na())


## add vaccine data
vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") 
vaccine <- vaccine %>% select(ResidentId, Date_offset, num_dose, full_vacc) %>%
  rename(last.dose=num_dose,
         full_vacc=full_vacc)

rm(housing_relevant_security, housing_relevant_test)
gc()

housing_relevant_test_filtered_vacc <- housing_relevant_test_filtered %>% 
  full_join(vaccine%>%mutate(last.vacc=Date_offset, new_vacc=T), by=c("ResidentId","Day"="Date_offset")) %>%
  group_by(ResidentId) %>% arrange(Day) %>% fill(last.vacc, last.dose, full_vacc,.direction="down") %>%
  mutate(has.vacc.binary=if_else(last.vacc%>%is.na(), 0, 1)) %>%
  mutate(dose.adjusted = case_when(last.vacc%>%is.na()|last.vacc==0~0,
                                   last.dose<full_vacc~1,
                                   last.dose==full_vacc~2,
                                   last.dose-full_vacc==1~3,
                                   last.dose-full_vacc>1~4)) %>%
  mutate(time_since_vacc = difftime(Day, last.vacc, units = "day")%>%as.numeric()) 
rm(housing_relevant_test_filtered)
gc()


# housing_relevant_grouped_vacc_summary <- housing_relevant_test_filtered_vacc %>% 
#   group_by(Institution, BuildingId, Day) %>% 
#   summarise(n=n(), 
#             inc_late=sum(inc_late), 
#             no_test_6mo=sum(time_since_test%>%is.na()|time_since_test>182),
#             both=sum(inc_late&(time_since_test%>%is.na()|time_since_test>182)),
#             any_vacc=sum(has.vacc.binary==1,na.rm=T),
#             boosted=sum(dose.adjusted>2,na.rm=T),
#             recent_1mo_vacc=sum(time_since_vacc<=30,na.rm=T),
#             recent_3mo_vacc=sum(time_since_vacc<=91,na.rm=T),
#             recent_6mo_vacc=sum(time_since_vacc<=182,na.rm=T))


##  save intermediate data if needed
housing_relevant_test_filtered_vacc %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/full-housing-test-vacc-security-121522-031523.csv")


## load intermediate data or continue running
housing_relevant_test_filtered_vacc <- read_csv("D:/CCHCS_premium/st/indirects/spatial/full-housing-test-vacc-security-121522-031523.csv")


## add infection history
inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") 
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc %>% full_join(inf %>% select(ResidentId, Day, num_pos) %>% mutate("last_inf_Day"=Day+14)) 
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>% group_by(ResidentId) %>% arrange(ResidentId, Day) %>% fill(num_pos, last_inf_Day, .direction="down")
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>%
  mutate(last_inf=num_pos)


housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>% select(ResidentId, Day, RoomId, Institution, BuildingId, inc_late, last.vacc, last.dose, dose.adjusted, time_since_vacc, num_pos, last_inf, last_inf_Day)

gc()

# adjust last_inf so that last_inf doesn't include current infection
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>%
  mutate(last_inf_Day=if_else(Day<last_inf_Day, NA, last_inf_Day),
         last_inf=if_else(Day<last_inf_Day, NA, last_inf)) %>%
  group_by(ResidentId)%>%
  fill(last_inf, last_inf_Day, .direction="down") %>%
  mutate(time_since_inf=as.numeric(Day-last_inf_Day)) %>%
  mutate(has_prior_inf=!last_inf%>%is.na()) %>%
  mutate(has_prior_vacc=!last.vacc%>%is.na())


## Create final dataset - filter out data that's before the start of the study period
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>% filter(Day>="2020-11-15") 
gc()

# filter out resident-days with no housing data
housing_relevant_test_filtered_vacc_inf_final <- housing_relevant_test_filtered_vacc_inf %>% filter(!RoomId%>%is.na()&Institution>0)
rm(housing_relevant_test_filtered_vacc_inf)
gc()


## save data
housing_relevant_test_filtered_vacc_inf_final %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-may-032926.csv")



room_recent_inf_summary <- read_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-may-032926.csv")
# room_recent_inf_summary <- room_recent_inf_summary %>% select(ResidentId, Institution, BuildingId, RoomId, Day, inc_late, time_since_inf, has_prior_inf, last_inf_Day)
# room_recent_inf_summary <- room_recent_inf_summary %>%
#   group_by(ResidentId) %>% arrange(ResidentId, Day) %>%
#   fill(last_inf_Day, .direction="down") %>% 
#   mutate(time_since_inf = as.numeric(Day-last_inf_Day)-14,
#          has_prior_inf=if_else(!last_inf_Day%>%is.na(),T,F))

room_recent_inf_summary <- room_recent_inf_summary %>% select(Institution, BuildingId, RoomId, Day, inc_late, time_since_inf, has_prior_inf)

room_recent_inf_summary_early <- room_recent_inf_summary %>% filter(Day<="2021-12-01")
room_recent_inf_summary_late <- room_recent_inf_summary %>% filter(Day>"2021-12-01")

rm(room_recent_inf_summary)
gc()

room_recent_inf_summary_early <- room_recent_inf_summary_early %>% 
  group_by(Institution, BuildingId, RoomId, Day) %>% 
  summarise(inc_late=mean(inc_late),
            has_prior_inf=mean(has_prior_inf),
            mean_time=mean(time_since_inf,na.rm=T))

room_recent_inf_summary_late <- room_recent_inf_summary_late %>% 
  group_by(Institution, BuildingId, RoomId, Day) %>% 
  summarise(inc_late=mean(inc_late),
            has_prior_inf=mean(has_prior_inf),
            mean_time=mean(time_since_inf,na.rm=T))

room_recent_inf_summary <- rbind(room_recent_inf_summary_early, room_recent_inf_summary_late)
rm(room_recent_inf_summary_early, room_recent_inf_summary_late)
gc()
room_recent_inf_summary %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/room_recent_infections-may-033026.csv")




room_recent_inf_summary <- read_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-may-032326.csv")
# room_recent_inf_summary <- room_recent_inf_summary %>% select(ResidentId, Institution, BuildingId, RoomId, Day, inc_late, time_since_inf, has_prior_inf, last_inf_Day)
# room_recent_inf_summary <- room_recent_inf_summary %>%
#   group_by(ResidentId) %>% arrange(ResidentId, Day) %>%
#   fill(last_inf_Day, .direction="down") %>% 
#   mutate(time_since_inf = as.numeric(Day-last_inf_Day)-14,
#          has_prior_inf=if_else(!last_inf_Day%>%is.na(),T,F))

room_recent_inf_summary <- room_recent_inf_summary %>% select(Institution, BuildingId, RoomId, Day, inc_late, time_since_inf, has_prior_inf)

room_recent_inf_summary_early <- room_recent_inf_summary %>% filter(Day<="2021-12-01")
room_recent_inf_summary_late <- room_recent_inf_summary %>% filter(Day>"2021-12-01")

rm(room_recent_inf_summary)
gc()

room_recent_inf_summary_early <- room_recent_inf_summary_early %>% 
  group_by(Institution, BuildingId, RoomId, Day) %>% 
  summarise(inc_late=mean(inc_late),
            has_prior_inf=mean(has_prior_inf),
            mean_time=mean(time_since_inf,na.rm=T))

room_recent_inf_summary_late <- room_recent_inf_summary_late %>% 
  group_by(Institution, BuildingId, RoomId, Day) %>% 
  summarise(inc_late=mean(inc_late),
            has_prior_inf=mean(has_prior_inf),
            mean_time=mean(time_since_inf,na.rm=T))

room_recent_inf_summary <- rbind(room_recent_inf_summary_early, room_recent_inf_summary_late)
rm(room_recent_inf_summary_early, room_recent_inf_summary_late)
gc()
room_recent_inf_summary %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/room_recent_infections-may-033026.csv")



housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-may.csv")
building_recent_inf_summary <- housing %>% group_by(Institution, BuildingId, Day)%>%summarise(prop_prior_inf=mean(has_prior_inf), mean_time=mean(time_since_inf,na.rm=T), prop_recent_inc=mean(inc_late))
building_recent_inf_summary %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/building_recent_infections-may.csv")


