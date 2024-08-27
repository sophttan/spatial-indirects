rm(list=ls())
gc() 

library(tidyverse)
library(readr)
library(lubridate)
library(MatchIt)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building2person_072624.csv")

data

# data <- data %>% select(!c(Roommate, age.roommate, age.roommate.scale, risk.start.roommate, risk.end.roommate, risk.roommate, risk.roommate.scale))

# load housing data
housing <- NULL
for(i in 1:4){
  housing <- rbind(housing, read_csv(paste0("D:/CCHCS_premium/st/leaky/raw-data/housing_subset", i,".csv")))
}
# keep only pandemic housing data
housing <- housing %>% filter(Night>="2021-12-01") %>% filter(Night <= "2022-12-15") %>% mutate(Day=Night+1)
gc()

housing

roommate_data <- data %>% select(group, id, ResidentId, test.Day, Institution, BuildingId, RoomId)
roommate_data

roommate_data1 <- roommate_data %>% filter(group<=1500)
roommate_data2 <- roommate_data %>% filter(group>1500 & group<=3000)
roommate_data3 <- roommate_data %>% filter(group>3000)
rm(roommate_data)
gc()

roommate_data1 <- roommate_data1 %>% left_join(housing %>% rename("Coresident"="ResidentId") %>% select(!Night), by=c("Institution", "BuildingId")) %>%
  filter(test.Day-Day>=3&test.Day-Day<=6) %>% filter(ResidentId!=Coresident & RoomId.x!=RoomId.y)

roommate_data2 <- roommate_data2 %>% left_join(housing %>% rename("Coresident"="ResidentId") %>% select(!Night), by=c("Institution", "BuildingId")) %>%
  filter(test.Day-Day>=3&test.Day-Day<=6) %>% filter(ResidentId!=Coresident & RoomId.x!=RoomId.y)

roommate_data3 <- roommate_data3 %>% left_join(housing %>% rename("Coresident"="ResidentId") %>% select(!Night), by=c("Institution", "BuildingId")) %>%
  filter(test.Day-Day>=3&test.Day-Day<=6) %>% filter(ResidentId!=Coresident & RoomId.x!=RoomId.y)

roommate_data <- rbind(roommate_data1, roommate_data2, roommate_data3) %>% group_by(group, id)
gc()

# add prior infection and vaccine history of roommates 
vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") 
inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15") %>%
  select(ResidentId, Day) %>% rename(last.inf.coresident=Day)

vaccine <- vaccine %>% 
  filter(Date <= "2022-12-15") %>% select(ResidentId, Date_offset, num_dose, full_vacc) %>%
  rename(last.vacc.coresident=Date_offset,
         dose.coresident=num_dose,
         full_vacc.coresident=full_vacc)

# add coresident's most recent infection to determine prior infection status
# prior infection must be more than 14 days prior to test collection
roommate_data <- roommate_data %>% left_join(inf, by=c("Coresident"="ResidentId")) %>%
  group_by(group, id, Coresident, Day) %>% 
  filter(last.inf.coresident%>%is.na()|all(test.Day-last.inf.coresident<14)|test.Day-last.inf.coresident>=14) %>%
  mutate(last.inf.coresident=if_else(is.na(last.inf.coresident)|test.Day-last.inf.coresident<14, NA, last.inf.coresident)) %>%
  summarise_all(last)

roommate_data <- roommate_data %>% mutate(has.prior.inf.coresident=if_else(last.inf.coresident%>%is.na(), 0, 1))

# add coresident's most recent vaccine to determine vaccine status
roommate_data <- roommate_data %>% left_join(vaccine, by=c("Coresident"="ResidentId")) %>%
  group_by(group, id, Coresident, Day) %>% 
  filter(last.vacc.coresident%>%is.na()|all(last.vacc.coresident>=test.Day)|last.vacc.coresident<test.Day) %>%
  mutate(last.vacc.coresident=if_else(last.vacc.coresident>=test.Day, NA, last.vacc.coresident)) %>% 
  summarise_all(last) %>%
  mutate(has.vacc.coresident.binary=if_else(last.vacc.coresident%>%is.na(), 0, 1)) %>%
  mutate(dose.coresident.adjusted = case_when(last.vacc.coresident%>%is.na()~0,
                                              dose.coresident<full_vacc.coresident~1,
                                              dose.coresident==full_vacc.coresident~2,
                                              dose.coresident-full_vacc.coresident==1~3,
                                              dose.coresident-full_vacc.coresident>1~4))


roommate_data <- roommate_data %>% 
  mutate(time_since_vacc.coresident = ((difftime(test.Day, last.vacc.coresident-14, units = "day")%>%as.numeric())/30.437)%>%floor(),
         time_since_inf.coresident = ((difftime(test.Day, last.inf.coresident+14, units = "day")%>%as.numeric())/30.437)%>%floor()) 

roommate_data_simple_defs <- roommate_data %>% group_by(group, id, Day) %>% 
  summarise(n=n(),
            prop_vacc_1month = sum(time_since_vacc.coresident<1,na.rm=T)/n()*100,
            prop_vacc_3month = sum(time_since_vacc.coresident<3,na.rm=T)/n()*100,
            prop_vacc_6month = sum(time_since_vacc.coresident<6,na.rm=T)/n()*100,
            prop_inf_1month = sum(time_since_inf.coresident<1,na.rm=T)/n()*100,
            prop_inf_3month = sum(time_since_inf.coresident<3,na.rm=T)/n()*100,
            prop_inf_6month = sum(time_since_inf.coresident<6,na.rm=T)/n()*100,
            prop_infvacc_1month = sum(time_since_inf.coresident<1|time_since_vacc.coresident<1,na.rm=T)/n()*100,
            prop_infvacc_3month = sum(time_since_inf.coresident<3|time_since_vacc.coresident<3,na.rm=T)/n()*100,
            prop_infvacc_6month = sum(time_since_inf.coresident<6|time_since_vacc.coresident<6,na.rm=T)/n()*100) %>%
  group_by(group, id) %>%
  summarise(mean_vacc_1month = mean(prop_vacc_1month),
            mean_vacc_3month = mean(prop_vacc_3month),
            mean_vacc_6month = mean(prop_vacc_6month),
            mean_inf_1month = mean(prop_inf_1month),
            mean_inf_3month = mean(prop_inf_3month),
            mean_inf_6month = mean(prop_inf_6month),
            mean_infvacc_1month = mean(prop_infvacc_1month),
            mean_infvacc_3month = mean(prop_infvacc_3month),
            mean_infvacc_6month = mean(prop_infvacc_6month))

data_with_exposure <- data %>% left_join(roommate_data_simple_defs) %>% 
  mutate(month = format(test.Day, "%b-01-%y") %>% as.Date("%b-%d-%y"))

data_with_exposure %>%
  ggplot(aes(month, mean_vacc_1month, group=month)) + geom_boxplot() +
  scale_x_date("Month", breaks = "1 month", date_labels = "%b %y") +
  scale_y_continuous("Percentage of co-residents vaccinated within 3 months", limits = c(0,100))

data_with_exposure %>%
  ggplot(aes(month, mean_vacc_3month, group=month)) + geom_boxplot() +
  scale_x_date("Month", breaks = "1 month", date_labels = "%b %y") +
  scale_y_continuous("Percentage of co-residents vaccinated within 3 months", limits = c(0,100))

data_with_exposure %>%
  ggplot(aes(month, mean_vacc_6month, group=month)) + geom_boxplot() +
  scale_y_continuous("Percentage of co-residents vaccinated within 6 months", limits = c(0,100))

data_with_exposure %>%
  ggplot(aes(month, mean_inf_3month, group=month)) + geom_boxplot() +
  scale_x_date("Month", breaks = "1 month", date_labels = "%b %y") +
  scale_y_continuous("Percentage of co-residents infected within 3 months")

data_with_exposure %>%
  ggplot(aes(month, mean_inf_6month, group=month)) + geom_boxplot() +
  scale_y_continuous("Percentage of co-residents infected within 6 months")


waning_data <- read_csv("waning-data/waning-predictions.csv") %>% select(1:3, 5)

roommate_data <- roommate_data %>% mutate(min_time_since = pmin(time_since_vacc.coresident, time_since_inf.coresident, na.rm=T))
roommate_data <- roommate_data %>% 
  mutate(cat_dose = case_when(dose.coresident.adjusted<=1~"Unvaccinated",
                              dose.coresident.adjusted==2~"2-dose",
                              dose.coresident.adjusted>=3~"3-dose"),
         months=if_else(min_time_since==0, 0.5, min_time_since))

roommate_data <- roommate_data %>% left_join(waning_data, by=c("cat_dose"="num_doses", "has.prior.inf.coresident"="prior_inf", "months"))
roommate_data <- roommate_data %>% replace_na(list(ve_pred=0))

roommate_data_waning_defs <- roommate_data %>% group_by(group, id, Day) %>% 
  summarise(n=n(),
            protection = mean(ve_pred)*100) %>%
  group_by(group, id) %>%
  summarise(mean_protection=mean(protection))

data_with_exposure <- data_with_exposure %>% left_join(roommate_data_waning_defs)

data_with_exposure %>%
  ggplot(aes(month, mean_protection, group=month)) + geom_boxplot() +
  scale_x_date("Month", breaks = "1 month", date_labels = "%b %y") +
  scale_y_continuous("Average dorm protection against SARS-CoV-2 infection")

data_with_exposure %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building_currentinf_withexposure082624.csv")
