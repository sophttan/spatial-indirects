rm(list=ls())
gc() 

library(tidyverse)
library(readr)
library(lubridate)
library(MatchIt)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building2person_matchinfvacc_120524.csv")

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


vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") 
inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15") %>%
  select(ResidentId, Day) %>% rename(last.inf.coresident=Day)

vaccine <- vaccine %>% 
  filter(Date <= "2022-12-15") %>% select(ResidentId, Date_offset, num_dose, full_vacc) %>%
  rename(last.vacc.coresident=Date_offset,
         dose.coresident=num_dose,
         full_vacc.coresident=full_vacc)

add_roommates <- function(data, start, end) {
  data %>% left_join(housing %>% rename("Coresident"="ResidentId") %>% select(!Night), by=c("Institution", "BuildingId")) %>%
    filter(test.Day-Day>=start&test.Day-Day<=end) %>% 
    filter(ResidentId!=Coresident & RoomId.x!=RoomId.y)
}

add_inf_covariates <- function(data) {
  data %>% left_join(inf, by=c("Coresident"="ResidentId")) %>%
    group_by(group, id, Coresident, Day) %>% 
    mutate(current.inf.coresident=any(test.Day-last.inf.coresident<14&test.Day-last.inf.coresident>=0,na.rm=T)) %>%
    mutate(has.prior.inf.coresident=any(test.Day-last.inf.coresident>=14,na.rm=T)) %>%
    mutate(last.inf.coresident=if_else(!has.prior.inf.coresident, NA, last.inf.coresident)) %>%
    filter(all(last.inf.coresident%>%is.na())|test.Day-last.inf.coresident>=14) %>%
    summarise_all(last) %>%
    mutate(time_since_inf.coresident = ((difftime(test.Day, last.inf.coresident+14, units = "day")%>%as.numeric())/30.437)%>%floor()) 
}
  

add_vacc_covariates <- function(data) {
  data %>% 
    left_join(vaccine, by=c("Coresident"="ResidentId")) %>%
    group_by(group, id, Coresident, Day) %>% 
    mutate(last.vacc.coresident=if_else(last.vacc.coresident>=test.Day, NA, last.vacc.coresident)) %>%
    filter(all(last.vacc.coresident%>%is.na())|last.vacc.coresident<test.Day) %>%
    summarise_all(last) %>%
    mutate(has.vacc.coresident.binary=if_else(last.vacc.coresident%>%is.na(), 0, 1)) %>%
    mutate(dose.coresident.adjusted = case_when(last.vacc.coresident%>%is.na()~0,
                                                dose.coresident<full_vacc.coresident~1,
                                                dose.coresident==full_vacc.coresident~2,
                                                dose.coresident-full_vacc.coresident==1~3,
                                                dose.coresident-full_vacc.coresident>1~4)) %>%
    mutate(time_since_vacc.coresident = ((difftime(test.Day, last.vacc.coresident-14, units = "day")%>%as.numeric())/30.437)%>%floor()) 
}

final_data <- NULL
for(i in seq(0,3300,300)) {
  gc()
  test <- roommate_data %>% filter(id>=i & id<(i+300))
  print(min(test$id))
  print(max(test$id))
  
  test <- test %>% add_roommates(3,6)%>%add_inf_covariates()%>%add_vacc_covariates()
  final_data <- rbind(final_data, test) 
}

final_data_full <- data %>% left_join(final_data%>%select(!c(RoomType, RoomType.simple)))
names(data)
names(final_data)

final_data_full %>% 
  select(!c(subclass, key, duplicate,RoomId.x)) %>%
  rename("RoomId.coresident"="RoomId.y") %>%
  write_csv("D:/CCHCS_premium/st/indirects/spatial/building_coresidents_matchinfvacc_fullcovariates_120524.csv")




data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/building_coresidents_fullcovariates_120424.csv")

# check_similarity <- data %>% 
#   group_by(id, Coresident) %>% 
#   summarise(all_inf_same=all(time_since_inf.coresident%>%is.na()|all(time_since_inf.coresident==time_since_inf.coresident[1],na.rm=T)),
#             all_vacc_same=all(time_since_vacc.coresident%>%is.na()|all(time_since_vacc.coresident==time_since_vacc.coresident[1],na.rm=T)))
# data <- data %>% group_by(id, Coresident) %>% summarise_all(first)
# 
# data_summary <- data %>% 
#   group_by(group, id, case, ResidentId, test.Day) %>% 
#   summarise(n=n(),
#             prop_current_inf = mean(current.inf.coresident,na.rm=T)*100,
#             prop_vacc_1month = sum(time_since_vacc.coresident<1,na.rm=T)/n()*100,
#             prop_vacc_3month = sum(time_since_vacc.coresident<3,na.rm=T)/n()*100,
#             prop_vacc_6month = sum(time_since_vacc.coresident<6,na.rm=T)/n()*100,
#             prop_inf_1month = sum(time_since_inf.coresident<1,na.rm=T)/n()*100,
#             prop_inf_3month = sum(time_since_inf.coresident<3,na.rm=T)/n()*100,
#             prop_inf_6month = sum(time_since_inf.coresident<6,na.rm=T)/n()*100,
#             prop_infvacc_1month = sum(time_since_inf.coresident<1|time_since_vacc.coresident<1,na.rm=T)/n()*100,
#             prop_infvacc_3month = sum(time_since_inf.coresident<3|time_since_vacc.coresident<3,na.rm=T)/n()*100,
#             prop_infvacc_6month = sum(time_since_inf.coresident<6|time_since_vacc.coresident<6,na.rm=T)/n()*100)
#   
# data_summary <- data_summary %>% arrange(group, desc(case)) %>% group_by(group) %>% mutate(vacc=c(0, diff(prop_vacc_6month)))
# model <- clogit(case ~ vacc + prop_inf_6month + 
#                   strata(group), data=data_summary)
# format_results(model)
# 
# 
# 
# data_summary$prop_current_inf%>%hist()
# data_summary %>% ggplot(aes(prop_current_inf, prop_inf_6month)) +
#   geom_point() + 
#   geom_smooth(method="lm", formula=y~x) 
# data_summary %>% ggplot(aes(prop_current_inf, prop_vacc_3month)) + 
#   geom_point() + 
#   geom_smooth(method="lm", formula=y~x) 
# data_summary %>% ggplot(aes(prop_inf_6month, prop_vacc_3month)) + 
#   geom_point() + 
#   geom_smooth(method="lm", formula=y~x) 
# 
# glm(case~prop_vacc_3month, family="binomial",data=data_summary)%>%format_results()


data_simple_defs <- data %>% 
  select(!c(Coresident, RoomId.coresident, 
            last.inf.coresident, current.inf.coresident, has.prior.inf.coresident, 
            last.vacc.coresident, dose.coresident, full_vacc.coresident, has.vacc.coresident.binary, dose.coresident.adjusted)) %>%
  group_by(across(-contains("coresident"))) %>% 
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
  group_by(across(-c(contains("prop"), n, Day))) %>%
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

roommate_data_full <- data %>% mutate(min_time_since = pmin(time_since_vacc.coresident, time_since_inf.coresident, na.rm=T))
roommate_data_full <- roommate_data_full %>% 
  mutate(cat_dose = case_when(dose.coresident.adjusted<=1~"Unvaccinated",
                              dose.coresident.adjusted==2~"2-dose",
                              dose.coresident.adjusted>=3~"3-dose"),
         months=if_else(min_time_since==0, 0.5, min_time_since))

roommate_data_full <- roommate_data_full %>% left_join(waning_data, by=c("cat_dose"="num_doses", "has.prior.inf.coresident"="prior_inf", "months"))
roommate_data_full <- roommate_data_full %>% replace_na(list(ve_pred=0))

roommate_data_waning_defs <- roommate_data_full %>% group_by(group, id, Day) %>% 
  summarise(n=n(),
            protection = mean(ve_pred)*100) %>%
  group_by(group, id) %>%
  summarise(mean_protection=mean(protection))

data_with_exposure <- data_simple_defs %>% left_join(roommate_data_waning_defs)

data_with_exposure %>%
  ggplot(aes(month, mean_protection, group=month)) + geom_boxplot() +
  scale_x_date("Month", breaks = "1 month", date_labels = "%b %y") +
  scale_y_continuous("Average dorm protection against SARS-CoV-2 infection")

data_with_exposure %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building_withexposure120424.csv")
