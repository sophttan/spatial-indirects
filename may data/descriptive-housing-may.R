# Sophia Tan 2/26/24
# Identify infections and controls that meet study criteria

rm(list=ls())
gc() 

library(tidyverse)
library(readr)
library(lubridate)


# load testing and infection data
inf_full <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv")

# load housing data
housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/housing_full_pandemic_051323-03182026.csv")

# keep only pandemic housing data
housing <- housing %>% filter(Night>="2020-03-01")
gc()

# get list of residents that are eligible for inclusion based on housing requirement (must have been incarcerated by March 2020)
residents <- (housing %>% group_by(ResidentId))$ResidentId %>% unique() #177319 residents incarcerated at any point 3/1/2020-12/15/2022
included <- (housing %>% group_by(ResidentId) %>% filter(min(Night)<"2020-04-01"))$ResidentId %>% unique()
excluded <- (housing %>% group_by(ResidentId) %>% filter(min(Night)>="2020-04-01"))$ResidentId %>% unique()

# filter housing data to be used to identify roommates
housing_relevant <- housing %>% filter(Night >= "2020-11-20")
rm(housing)
gc()

housing_relevant <- housing_relevant %>% group_by(Night, Institution, BuildingId, RoomId) %>% mutate(n=n())
# housing_relevant <- housing_relevant %>% ungroup() %>% mutate(Day=Night+1) # housing defined by location at night - housing day is therefore morning/day after
gc()

housing_relevant_building <- housing_relevant %>% group_by(Institution, BuildingId, Day) %>% summarise(n=n())

# #### housing requirements #### 
# # fill in days for roommate definitions
# # in the main analysis, we require that cases and controls co-reside with one person for the entire preceding period 3-6 days prior to test collection
# # we conduct sensitivity analyses with 3 day, 0-6 days, and 6-9 days windows
min_days <- 3
max_days <- 6
num_days <- max_days-min_days+1

# housing_relevant_day <- housing_relevant %>% group_by(Institution, BuildingId, RoomId, Day) %>% summarise(n=n())
# housing_summary <- housing_relevant_day %>% 
#   group_by(Day, n) %>% summarise(num_rooms=n()) %>% 
#   mutate(above_2 = n>2, residents = n*num_rooms) %>% 
#   group_by(Day, above_2) %>% summarise(num_rooms=sum(num_rooms), residents=sum(residents))
# housing_summary %>% group_by(Day) %>% summarise(frac_above2 = residents[2]/sum(residents)) %>% 
#   ggplot(aes(Day, frac_above2)) + geom_line() + scale_y_continuous("Fraction of residents in rooms with more than 2 residents")
# 
# housing_relevant_day %>% group_by(Institution, BuildingId, Day) %>% summarise(n=sum(n)) %>% group_by(Institution, BuildingId) %>% summarise(n=mean(n))
# 
# (housing_relevant_day %>% group_by(Institution, BuildingId, Day) %>% summarise(dorms=sum(n>2)))$dorms %>%table()

#### identify cases ####
# filter infections so only include confirmed infections during study period
inf <- inf_full %>% filter(Day>="2020-12-01") %>%
  select(ResidentId, num_pos, Day)
inf

# cases must have been incarcerated before 4/1/2020
inf_eligible <- inf %>% filter(ResidentId %in% included) # 52075 eligible cases 

# join with housing data to check roommate requirements
inf_housing_full <- inf_eligible %>% left_join(housing_relevant, by=c("ResidentId")) %>% 
  rename("Day"="Day.y", "inf.Day"="Day.x") %>% 
  filter(inf.Day-Day<=max_days & inf.Day-Day>=min_days) %>% # filter for days within specified preceding period (i.e. 3-6 days)
  select(!c(Night)) %>% 
  group_by(ResidentId, num_pos) %>% 
  filter(n()==num_days) # make sure resident has housing data for all days in preceding period (163 missing any/all housing data)

# find nightly roommate(s) for each case
inf_housing_full_withroommate <- inf_housing_full %>% left_join(housing_relevant %>% rename("Roommate"="ResidentId") %>% select(Roommate, Institution, BuildingId, RoomId, Day))
inf_housing_full_withroommate <- inf_housing_full_withroommate %>% filter(n==1 | Roommate != ResidentId) # keep row if resident is living alone, otherwise keep only roommates

inf_housing_full_withroommate <- inf_housing_full_withroommate %>% group_by(ResidentId, num_pos) %>%
  arrange(ResidentId, num_pos, Day)

# inf_housing_full_withroommate %>% filter(all(n>2)) # 17573 cases in dorms during prior 3-6 days
inf_housing_full_withroommate %>% filter(any(n==1)) # 11890 cases are in quarantine/isolation at any point during preceding period

possible_dorm <- inf_housing_full_withroommate %>% filter(all(n>2)) # %>% filter(all(n==first(n))) %>% 
  # group_by(ResidentId, num_pos, Day) %>% 
  # mutate(Roommate_list=list(Roommate)) %>% 
  # group_by(ResidentId, num_pos) %>% 
  # filter(all(Roommate %in% unlist(first(Roommate_list))))
# possible_dorm <- possible_dorm %>% group_by(ResidentId, num_pos) %>% filter(Day==first(Day))
# possible_dorm %>% filter(all(n>8))
# (possible_dorm %>% summarise_all(first))$n%>%hist()

possible_dorm <- possible_dorm %>% # 420 move around
  filter(all(Institution==first(Institution))) %>% # make sure case doesnt move buildings during preceding period since case/controls will be matched by building
  filter(all(BuildingId==first(BuildingId))) %>% 
  filter(all(RoomId==first(RoomId)))

# dorm_summary <- possible_dorm %>% group_by(ResidentId, num_pos, Day) %>% summarise_all(first) %>%
#   group_by(ResidentId, num_pos) %>% summarise(avg_res=mean(n), range=max(n)-min(n), sd=sd(n))
# dorm_summary$avg_res%>%hist()
# dorm_summary$avg_res%>%summary() # avg size is 36 roommates (IQR: 19-56)
# 
# (possible_dorm %>% summarise_all(first))$inf.Day %>% hist(breaks=30) 
# possible_dorm %>% summarise_all(first) %>% 
#   mutate(month=((difftime(inf.Day, as.Date("2021-12-15"), units = "weeks")%>%as.numeric())/4.13)%>%floor()) %>%
#   group_by(Institution, BuildingId, month) %>% summarise(n_dorm=n(), size=mean(n), sd=sd(n))

write_csv(possible_dorm, "D:/CCHCS_premium/st/indirects/spatial/cases6-9daydorm-may-032326.csv")


two_person_building <- inf_housing_full_withroommate %>% # 17933 cases 
  filter(all(n==2)&all(Roommate==first(Roommate))&all(Institution==first(Institution))&all(BuildingId==first(BuildingId))) %>%
  filter(first(Roommate)%in% included) %>%
  select(!n)  %>%
  left_join(housing_relevant_building) %>% mutate(n_mean=mean(n)) %>%
  summarise_all(first)

write_csv(two_person_building, "D:/CCHCS_premium/st/indirects/spatial/cases6-9daybuilding-2person-may-032326.csv")

# two_person_building <- inf_housing_full_withroommate %>% 
#   filter(all(n==2)&all(Roommate==first(Roommate))&all(Institution==first(Institution))&all(BuildingId==first(BuildingId))&all(RoomId==first(RoomId))) %>%
#   filter(Roommate%in% included) %>%
#   rename(n_room=n) %>%
#   left_join(housing_relevant_building) %>% mutate(n_mean=mean(n)) %>%
#   summarise_all(first)
# 
# dorm_building <- inf_housing_full_withroommate %>%
#   filter(all(n>2)&all(Institution==first(Institution))&all(BuildingId==first(BuildingId)&all(RoomId==first(RoomId)))) %>%
#   rename(n_room=n) %>% group_by(ResidentId, Day) %>% mutate(n_room=mean(n_room)) %>% 
#   summarise_all(first) %>%
#   left_join(housing_relevant_building) %>% mutate(n_mean=mean(n)) %>%
#   summarise_all(first)
# 
# write_csv(rbind(two_person_building, dorm_building), "D:/CCHCS_premium/st/indirects/spatial/cases3-6daybuilding-2moreperson.csv")
# 
# 
# # find nightly roommate(s) for each case
# inf_housing_full_withroommate <- inf_housing_full %>% select(!n) %>%
#   filter(all(Institution==first(Institution))) %>%
#   filter(all(BuildingId==first(BuildingId))) %>%
#   left_join(housing_relevant_building)
# inf_housing_full_withroommate
# 
# write_csv(inf_housing_full_withroommate, "D:/CCHCS_premium/st/indirects/spatial/cases3-6daybuilding.csv")


#### identify controls ####
# tests during study period (includes positive and negative)
testing <- read_csv("D:/CCHCS_premium/st/cleaned-data/complete_testing_data051324.csv") 
testing <- testing %>% group_by(ResidentId, num_pos) %>% mutate(last_inf=if_else(num_pos==0, NA, min(Day))) # new column for when most recent infection was
testing <- testing %>% filter(Day >= "2020-12-01") 

# residents must have been incarcerated before 4/1/2020
testing_eligible <- testing %>% filter(Result=="Negative") %>% ungroup() %>% filter(ResidentId %in% included) #2418252 tests among residents 

# control cannot have had an infection within the last 90 days
testing_eligible <- testing_eligible %>% filter(Result=="Negative") %>% 
  filter(num_pos==0|Day-last_inf>90) # no prior infection or infection > 90 days ago # 2314257 included

# control also cannot have a new infection in the following 14 days after test collection
inf_full <- inf_full %>% 
  select(ResidentId, Day) %>% rename(new.inf=Day)
remove <- testing_eligible %>% left_join(inf_full, "ResidentId") %>%
  filter(new.inf>Day & new.inf-Day<14) %>%
  select(ResidentId, Day) %>% mutate(remove=1)
testing_eligible <- testing_eligible %>% left_join(remove) %>% filter(remove%>%is.na()) %>% select(!remove)

testing_eligible  <- testing_eligible  %>% select(!c(Result, pcr, antigen, unknown, last_inf))

gc()

# data is too big to test all at once, so loop through tests in groups of 25000 negative tests
# keep track of reasons why controls are excluded for different study criteria
test_final <- NULL # has controls that meet all inclusion criteria
building_final <- NULL
two_person_final <- NULL
dorm_person_final <- NULL


for(i in 0:floor(nrow(testing_eligible)/25000)) {
  gc()
  
  testing_sub <- testing_eligible[max(1,(i*25000)):min(((i+1)*25000-1),nrow(testing_eligible)),]
  test_housing_full <- testing_sub %>% left_join(housing_relevant, by=c("ResidentId")) 
  
  test_housing_full <- test_housing_full %>% 
    rename("Day"="Day.y", "test.Day"="Day.x") %>%
    filter(test.Day-Day<=max_days & test.Day-Day>=min_days) %>% 
    group_by(ResidentId, test.Day) %>%
    filter(n()==num_days) %>%
    select(!c(Night)) 
  
  test_housing_full_withroommate <- test_housing_full %>% left_join(housing_relevant %>% rename("Roommate"="ResidentId") %>% select(Roommate, Institution, BuildingId, RoomId, Day))
  test_housing_full_withroommate <- test_housing_full_withroommate %>% filter(n==1 | Roommate != ResidentId)
  
  dorm <- test_housing_full_withroommate %>% group_by(ResidentId, test.Day) %>% 
    filter(all(n>2)) %>% 
    arrange(ResidentId, test.Day, Day) 
  
  dorm <- dorm %>%
    filter(all(Institution==first(Institution))) %>% # make sure case doesnt move buildings during preceding period since case/controls will be matched by building
    filter(all(BuildingId==first(BuildingId))) %>% 
    filter(all(RoomId==first(RoomId)))
  
  test_final <- test_final %>% rbind(dorm %>% group_by(ResidentId, test.Day) %>% summarise_all(first))
  
  two_person_check <- test_housing_full_withroommate %>%
    filter(all(n==2)&all(Roommate==first(Roommate))&all(Institution==first(Institution))&all(BuildingId==first(BuildingId))) %>%
    filter(first(Roommate)%in% included) %>%
    select(!n)  %>%
    left_join(housing_relevant_building) %>% mutate(n_mean=mean(n)) %>%
    summarise_all(first)
  two_person_final <- rbind(two_person_final, two_person_check)
   
  # dorm_building_check <- test_housing_full_withroommate %>% 
  #   filter(all(n>2)&all(Institution==first(Institution))&all(BuildingId==first(BuildingId)&all(RoomId==first(RoomId)))) %>%
  #   rename(n_room=n) %>% group_by(ResidentId, Day) %>% mutate(n_room=mean(n_room)) %>% 
  #   summarise_all(first) %>%
  #   left_join(housing_relevant_building) %>% mutate(n_mean=mean(n)) %>%
  #   summarise_all(first)
  # dorm_person_final <- rbind(dorm_person_final, dorm_building_check)
  # 
  # test_housing_full_withroommate <- test_housing_full %>% select(!n) %>%
  #   filter(all(Institution==first(Institution))) %>%
  #   filter(all(BuildingId==first(BuildingId))) %>%
  #   left_join(housing_relevant_building)
  # building_final <- rbind(building_final, test_housing_full_withroommate)
}

# dorm1 <- test_final
# test_final <- rbind(dorm1, test_final)

test_final <- test_final %>% group_by(ResidentId, test.Day) %>% summarise_all(first)

write_csv(test_final, "D:/CCHCS_premium/st/indirects/spatial/controls6-9daydorm-may-032326.csv")
write_csv(two_person_final, "D:/CCHCS_premium/st/indirects/spatial/controls6-9daybuilding-2person-may-032326.csv")
# write_csv(building_final, "D:/CCHCS_premium/st/indirects/spatial/controls3-6daybuilding.csv")
# write_csv(rbind(two_person_final, dorm_person_final), "D:/CCHCS_premium/st/indirects/spatial/controls3-6daybuilding-2moreperson.csv")



#### combine case and control data ####
rm(list=ls())
gc()

cases_final <- read_csv("D:/CCHCS_premium/st/indirects/spatial/cases3-6daydorm-may-032326.csv")
tests_final <- read_csv("D:/CCHCS_premium/st/indirects/spatial/controls3-6daydorm-may-032326.csv")
total <- rbind(cases_final %>% mutate(case=1) %>% rename("test.Day"="inf.Day"), 
               tests_final %>% select(!c(ReceivedDate)) %>% mutate(case=0))
total

# cases_final %>% select(ResidentId, inf.Day) %>% select(ResidentId, inf.Day) %>% summarise_all(first) %>% mutate(new=T) %>% 
#     full_join(read_csv("D:/CCHCS_premium/st/indirects/spatial/cases3-6daybuilding-2person-after120120-042825.csv")%>%
#                 group_by(ResidentId, inf.Day)%>%summarise_all(first) %>% select(ResidentId, inf.Day) %>% mutate(old=T))%>%
#     filter(new%>%is.na())
# (tests_final %>% select(ResidentId, test.Day) %>% mutate(new=T) %>% full_join(read_csv("D:/CCHCS_premium/st/indirects/spatial/controls3-6daydorm-after120120.csv") %>% select(ResidentId, test.Day)%>%mutate(old=T))%>%filter(new%>%is.na()))

total <- total %>% group_by(ResidentId, test.Day) %>% summarise_all(first)
# total <- total %>% mutate(n_mean=mean(n)) %>% summarise_all(first)
total$case %>% table()

# label whether or not resident has prior infection
# num_pos marks the # of prior infections (+1 when resident has new infection) 
# if resident is a case, # prior infections = num_pos-1
total <- total %>% mutate(has.prior.inf=case_when(case==1&num_pos>1~1,
                                                  case==1&num_pos==1~0,
                                                  case==0&num_pos>0~1,
                                                  T~0))

# load covariate data  
vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") 
security <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/cleaned_security_data021324.csv") 
demo <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/demographic121523.csv") %>% mutate(age=2022-BirthYear) %>% select(ResidentId, age)

risk <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/covid_risk_score012324.csv")
risk2 <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/covid_risk_score_march.csv")
risk2 <- risk2 %>% mutate(risk.start="2022-12-16",risk.end="2023-05-26")
risk<-risk%>%rbind(risk2)

inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>%
  select(ResidentId, Day) %>% rename(last.inf=Day)


# add in date of last infection for case/control
total_inf <- total %>% left_join(inf, "ResidentId") %>% 
  mutate(last.inf=if_else(is.na(last.inf)|last.inf>=test.Day, NA, last.inf)) %>%
  group_by(ResidentId, test.Day) %>%
  filter(all(last.inf%>%is.na())|!last.inf%>%is.na()) %>% 
  filter(all(last.inf%>%is.na())|last.inf==max(last.inf)) %>% distinct(ResidentId, test.Day, last.inf, .keep_all = T)


# add in date of last vaccine for case/control
total_vacc <- total_inf %>% group_by(ResidentId, test.Day) %>%
  left_join(vaccine%>%select(ResidentId, Date_offset, num_dose, full_vacc), by=c("ResidentId")) %>% 
  mutate(Date_offset=if_else(Date_offset>test.Day, NA, Date_offset)) 
total_vacc <- total_vacc %>% 
  filter(all(Date_offset%>%is.na())|!Date_offset%>%is.na()) %>% 
  filter(all(Date_offset%>%is.na())|Date_offset==max(Date_offset)) %>% distinct(ResidentId, test.Day, Date_offset, .keep_all = T)
total_vacc <- total_vacc %>% mutate(num_dose=if_else(Date_offset%>%is.na(), 0, num_dose))


# relabel vaccine doses (unvacc=0, partial vacc=1, complete primary=2, 1 booster=3, 2+ boosters=4)
total_vacc <- total_vacc %>% 
  mutate(num_dose_adjusted = case_when(num_dose==0~0,
                                       num_dose<full_vacc~1,
                                       num_dose==full_vacc~2,
                                       num_dose-full_vacc==1~3,
                                       num_dose-full_vacc>1~4))


# add columns for time since inf and time since vacc
total_vacc <- total_vacc %>% 
  mutate(time_since_vacc = (test.Day-Date_offset)%>%as.numeric(),
         time_since_inf = (test.Day-last.inf) %>% as.numeric()) 


# add in security level for case/control on date of test collection
total_vacc_security <- total_vacc %>% left_join(security)
total_vacc_security <- total_vacc_security %>% filter(Starting<=test.Day) %>% filter(Ending %>% is.na() | Ending > test.Day)
total_vacc_security <- total_vacc_security %>% select(!c(Starting, Ending))


# add in age data for case/control and for roommates
total_vacc_security_demo <- total_vacc_security %>% 
  left_join(demo, by=c("ResidentId")) %>% 
  left_join(demo, by=c("Roommate"="ResidentId"), suffix=c("", ".roommate"))


# add in risk data for case/control and for roommates
total_vacc_security_demo_risk <- total_vacc_security_demo %>% 
  left_join(risk, by=c("ResidentId")) %>% 
  filter(risk.start<=test.Day) %>% filter(risk.end > test.Day) %>%
  left_join(risk, by=c("Roommate"="ResidentId"), suffix=c("", ".roommate")) %>% 
  filter(risk.start.roommate<=test.Day) %>% filter(risk.end.roommate > test.Day)


# scale factors for distance based matching (mean 0, SD 1)
# time since vacc scale and time since inf scale weighted 2x
total_vacc_security_demo_risk <- total_vacc_security_demo_risk %>% ungroup() %>%
  mutate(time_since_vacc.scale = (scale(time_since_vacc, T, T)%>%as.vector())*2,
         time_since_inf.scale = (scale(time_since_inf, T, T)%>%as.vector())*2,
         risk.scale = scale(risk, T, T)%>%as.vector(),
         risk.roommate.scale = scale(risk.roommate, T, T)%>%as.vector(),
         age.scale = scale(age, T, T)%>%as.vector(),
         age.roommate.scale = scale(age.roommate, T, T)%>%as.vector())


# total_vacc_security_demo_risk <- total_vacc_security_demo_risk %>% replace_na(list(time_since_vacc.scale=0, time_since_inf.scale=0))


inf <- inf %>% rename(last.inf.roommate=last.inf)
vaccine <- vaccine %>% select(ResidentId, Date_offset, num_dose, full_vacc) %>%
  rename(last.vacc.roommate=Date_offset,
         dose.roommate=num_dose,
         full_vacc.roommate=full_vacc)


# add roommate's most recent infection to determine prior infection status
# prior infection must be more than 14 days prior to test collection
total_vacc_security_demo_risk <- total_vacc_security_demo_risk %>% 
  left_join(inf, by=c("Roommate"="ResidentId")) %>%
  group_by(ResidentId, test.Day, Roommate) %>% 
  filter(last.inf.roommate%>%is.na()|all(test.Day-last.inf.roommate<14)|test.Day-last.inf.roommate>=14) %>%
  mutate(last.inf.roommate=if_else(is.na(last.inf.roommate)|test.Day-last.inf.roommate<14, NA, last.inf.roommate)) %>%
  summarise_all(last)

total_vacc_security_demo_risk <- total_vacc_security_demo_risk %>% mutate(has.prior.inf.roommate=if_else(last.inf.roommate%>%is.na(), 0, 1))


# add roommate's most recent vaccine to determine vaccine status
total_vacc_security_demo_risk <- total_vacc_security_demo_risk %>% 
  left_join(vaccine, by=c("Roommate"="ResidentId")) %>%
  group_by(ResidentId, test.Day, Roommate) %>% 
  filter(last.vacc.roommate%>%is.na()|all(last.vacc.roommate>=test.Day)|last.vacc.roommate<test.Day) %>%
  mutate(last.vacc.roommate=if_else(last.vacc.roommate>=test.Day, NA, last.vacc.roommate)) %>% 
  summarise_all(last) %>%
  mutate(has.vacc.roommate.binary=if_else(last.vacc.roommate%>%is.na(), 0, 1)) %>%
  mutate(dose.roommate.adjusted = case_when(last.vacc.roommate%>%is.na()~0,
                                            dose.roommate<full_vacc.roommate~1,
                                            dose.roommate==full_vacc.roommate~2,
                                            dose.roommate-full_vacc.roommate==1~3,
                                            dose.roommate-full_vacc.roommate>1~4))


total_vacc_security_demo_risk <- total_vacc_security_demo_risk %>% 
  mutate(time_since_vacc.roommate = (test.Day-last.vacc.roommate)%>%as.numeric(),
         time_since_inf.roommate = (test.Day-last.inf.roommate) %>% as.numeric()) 

total_vacc_security_demo_risk <- total_vacc_security_demo_risk %>% ungroup() %>%
  mutate(time_since_vacc.roommate.scale = (scale(time_since_vacc.roommate, T, T)%>%as.vector())*2,
         time_since_inf.roommate.scale = (scale(time_since_inf.roommate, T, T)%>%as.vector())*2)

write_csv(total_vacc_security_demo_risk, "D:/CCHCS_premium/st/indirects/spatial/case_control_6-9daybuilding_may-032326.csv")
