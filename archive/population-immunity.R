rm(list=ls())
gc() 

library(tidyverse)
library(readr)
library(lubridate)
library(MatchIt)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_dorm_120224.csv")

data

data <- data %>% select(!c(Roommate, age.roommate, age.roommate.scale, risk.start.roommate, risk.end.roommate, risk.roommate, risk.roommate.scale))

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

roommate_data <- roommate_data %>% left_join(housing %>% rename("Roommate"="ResidentId") %>% select(!Night), by=c("Institution", "BuildingId", "RoomId")) %>%
  filter(test.Day-Day>=3&test.Day-Day<=6) %>% filter(ResidentId!=Roommate)

roommate_data %>% arrange(group, id, Roommate)


# add prior infection and vaccine history of roommates 
vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") 
inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15") %>%
  select(ResidentId, Day) %>% rename(last.inf.roommate=Day)

vaccine <- vaccine %>% 
  filter(Date <= "2022-12-15") %>% select(ResidentId, Date_offset, num_dose, full_vacc) %>%
  rename(last.vacc.roommate=Date_offset,
         dose.roommate=num_dose,
         full_vacc.roommate=full_vacc)

# add roommate's most recent infection to determine prior infection status
# prior infection must be more than 14 days prior to test collection
roommate_data <- roommate_data %>% left_join(inf, by=c("Roommate"="ResidentId")) %>%
  group_by(group, id, Roommate, Day) %>% 
  filter(last.inf.roommate%>%is.na()|all(test.Day-last.inf.roommate<14)|test.Day-last.inf.roommate>=14) %>%
  mutate(last.inf.roommate=if_else(is.na(last.inf.roommate)|test.Day-last.inf.roommate<14, NA, last.inf.roommate)) %>%
  summarise_all(last)

roommate_data <- roommate_data %>% mutate(has.prior.inf.roommate=if_else(last.inf.roommate%>%is.na(), 0, 1))

# add roommate's most recent vaccine to determine vaccine status
roommate_data <- roommate_data %>% left_join(vaccine, by=c("Roommate"="ResidentId")) %>%
  group_by(group, id, Roommate, Day) %>% 
  filter(last.vacc.roommate%>%is.na()|all(last.vacc.roommate>=test.Day)|last.vacc.roommate<test.Day) %>%
  mutate(last.vacc.roommate=if_else(last.vacc.roommate>=test.Day, NA, last.vacc.roommate)) %>% 
  summarise_all(last) %>%
  mutate(has.vacc.roommate.binary=if_else(last.vacc.roommate%>%is.na(), 0, 1)) %>%
  mutate(dose.roommate.adjusted = case_when(last.vacc.roommate%>%is.na()~0,
                                            dose.roommate<full_vacc.roommate~1,
                                            dose.roommate==full_vacc.roommate~2,
                                            dose.roommate-full_vacc.roommate==1~3,
                                            dose.roommate-full_vacc.roommate>1~4))


roommate_data <- roommate_data %>% 
  mutate(time_since_vacc.roommate = ((difftime(test.Day, last.vacc.roommate-14, units = "day")%>%as.numeric())/30.437)%>%floor(),
         time_since_inf.roommate = ((difftime(test.Day, last.inf.roommate+14, units = "day")%>%as.numeric())/30.437)%>%floor()) 

roommate_data_simple_defs <- roommate_data %>% group_by(group, id, Day) %>% 
  summarise(n=n(),
            prop_vacc_3month = sum(time_since_vacc.roommate<3,na.rm=T)/n()*100,
            prop_vacc_6month = sum(time_since_vacc.roommate<6,na.rm=T)/n()*100,
            prop_inf_3month = sum(time_since_inf.roommate<3,na.rm=T)/n()*100,
            prop_inf_6month = sum(time_since_inf.roommate<6,na.rm=T)/n()*100,
            prop_infvacc_3month = sum(time_since_inf.roommate<3|time_since_vacc.roommate<3,na.rm=T)/n()*100,
            prop_infvacc_6month = sum(time_since_inf.roommate<6|time_since_vacc.roommate<6,na.rm=T)/n()*100) %>%
  group_by(group, id) %>%
  summarise(mean_vacc_3month = mean(prop_vacc_3month),
            mean_vacc_6month = mean(prop_vacc_6month),
            mean_inf_3month = mean(prop_inf_3month),
            mean_inf_6month = mean(prop_inf_6month),
            mean_infvacc_3month = mean(prop_infvacc_3month),
            mean_infvacc_6month = mean(prop_infvacc_6month))

data_with_exposure <- data %>% left_join(roommate_data_simple_defs) %>% 
  mutate(month = format(test.Day, "%b-01-%y") %>% as.Date("%b-%d-%y"))

data_with_exposure %>%
  ggplot(aes(month, mean_vacc_3month, group=month)) + geom_boxplot() +
  scale_x_date("Month", breaks = "1 month", date_labels = "%b %y") +
  scale_y_continuous("Percentage of co-residents vaccinated within 3 months")

data_with_exposure %>%
  ggplot(aes(month, mean_vacc_6month, group=month)) + geom_boxplot() +
  scale_y_continuous("Percentage of co-residents vaccinated within 6 months")

data_with_exposure %>%
  ggplot(aes(month, mean_inf_3month, group=month)) + geom_boxplot() +
  scale_x_date("Month", breaks = "1 month", date_labels = "%b %y") +
  scale_y_continuous("Percentage of co-residents infected within 3 months")

data_with_exposure %>%
  ggplot(aes(month, mean_inf_6month, group=month)) + geom_boxplot() +
  scale_y_continuous("Percentage of co-residents infected within 6 months")

data_with_exposure %>%
  ggplot(aes(month, mean_infvacc_3month, group=month)) + geom_boxplot() +
  scale_y_continuous("Percentage of co-residents infected or vaccinated within 3 months")

data_with_exposure %>%
  ggplot(aes(month, mean_infvacc_6month, group=month)) + geom_boxplot() +
  scale_y_continuous("Percentage of co-residents infected or vaccinated within 6 months")


waning_data <- read_csv("waning-data/waning-predictions.csv") %>% select(1:3, 5) %>%
  mutate(ve_pred=if_else(ve_pred<0, 0, ve_pred))

roommate_data <- roommate_data %>% mutate(min_time_since = pmin(time_since_vacc.roommate, time_since_inf.roommate, na.rm=T))
roommate_data <- roommate_data %>% 
  mutate(cat_dose = case_when(dose.roommate.adjusted<=1~"Unvaccinated",
                              dose.roommate.adjusted==2~"2-dose",
                              dose.roommate.adjusted>=3~"3-dose"),
         months=if_else(min_time_since==0, 0.5, min_time_since))

roommate_data <- roommate_data %>% left_join(waning_data, by=c("cat_dose"="num_doses", "has.prior.inf.roommate"="prior_inf", "months"))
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

data_with_exposure %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/matched_dorm_withexposure120224.csv")
