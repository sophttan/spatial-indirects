# Sophia Tan
# Estimate population immunity (exposure)
# Primary analysis

source(here::here("0-config.R"))
  
data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_3-6daydorm_may_7day_092226.csv")

housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-may-032926.csv")

housing <- housing %>% rename_with(function(x){paste0(x,".roommate")})
housing <- housing %>% rename("Roommate"="ResidentId.roommate",
                              "Day"="Day.roommate",
                              "RoomId"="RoomId.roommate",
                              "Institution"="Institution.roommate",
                              "BuildingId"="BuildingId.roommate")

data <- data %>% mutate(row_label=1:n(), min_Day=test.Day-6, max_Day=test.Day-3) %>% 
  rowwise() %>%
  slice(rep(1, 4)) %>%
  group_by(row_label) %>%
  mutate(exp_date = seq(min_Day[1], max_Day[1], by = "days")) %>%
  ungroup() %>%
  select(-row_label) 

data <- data %>% select(!contains("roommate"))

housing <- housing %>% mutate(min_flu=case_when(Day<"2021-03-01"~"2019-08-01",
                                                Day<"2022-03-01"~"2020-08-01",
                                                Day<"2023-03-01"~"2021-08-01",
                                                T~"2022-08-01"),
                              max_flu=case_when(Day<"2021-03-01"~"2020-04-30",
                                                Day<"2022-03-01"~"2021-04-30",
                                                Day<"2023-03-01"~"2022-04-30",
                                                T~"2023-04-30"))
 
vacc <-  read_delim("D:/CCHCS_premium/CDCR Data/May 26 2023 Data/Immunization_20230526.csv", delim=";")
vacc$Vaccine%>%unique()

vacc_influenza <- vacc %>% filter(grepl("influenza", Vaccine))
vacc_influenza <- vacc_influenza %>% filter(Result=="Received")
vacc_influenza %>% filter(Date>="2020-01-01") %>% ggplot(aes(Date)) + geom_histogram(aes(y=..density..))

vacc_influenza_period <- vacc_influenza %>% filter(Date >= "2019-01-01") %>% rename(flu.date=Date) %>% select(ResidentId, flu.date)
# vacc_influenza_period <- vacc_influenza_period %>% mutate(flu.date.effective=flu.date+14, Day=flu.date.effective) %>% select(!flu.date)


data <- data %>% left_join(housing, by=c("Institution", "BuildingId", "RoomId", "exp_date"="Day"), suffix = c("",".roommate")) 
data <- data %>% group_by(ResidentId, test.Day, exp_date) %>% filter(ResidentId!=Roommate)

data <- data %>% left_join(vacc_influenza_period, by=c("Roommate"="ResidentId")) %>% group_by(ResidentId, test.Day, exp_date, Roommate)
data <- data %>% mutate(last.season.flu=any(flu.date>=min_flu&flu.date<=max_flu))
data <- data %>% mutate(flu.date=if_else(flu.date>exp_date, NA, flu.date)) %>% 
  distinct(ResidentId, test.Day, exp_date, Roommate, flu.date, .keep_all = T)
data <- data %>% arrange(desc(flu.date))
data <- data %>% summarise_all(first)

data <- data %>% mutate(time_since_flu.roommate=difftime(exp_date, flu.date, units="days")%>%as.numeric())
data <- data %>% left_join(first_inc_new%>%select(ResidentId,first),by=c("Roommate"="ResidentId"))
data <- data %>% mutate(time_since_incarcerated=difftime(exp_date,first,units="days")%>%as.numeric())


data <- data %>%
  # replace_na(list(ActivityMinutes.roommate=0))%>%
  group_by(ResidentId, test.Day, exp_date) %>% 
  mutate(n=n(), 
         prop_bivalent_vacc=sum(!last.vacc.roommate%>%is.na()&last.vacc.roommate-14>="2022-09-01")/n,
         prop_ba12_inf=sum(!last_inf_Day.roommate%>%is.na()&last_inf_Day.roommate-14>="2021-12-15"&last_inf_Day.roommate<"2022-05-01")/n,
         any_vacc=mean(has_prior_vacc.roommate),
         boosted=sum(dose.adjusted.roommate>2,na.rm=T)/n,
         recent_1mo_vacc=sum(time_since_vacc.roommate<=30,na.rm=T)/n,
         recent_2mo_vacc=sum(time_since_vacc.roommate<=60,na.rm=T)/n,
         recent_3mo_vacc=sum(time_since_vacc.roommate<=91,na.rm=T)/n,
         recent_4mo_vacc=sum(time_since_vacc.roommate<=121,na.rm=T)/n,
         recent_5mo_vacc=sum(time_since_vacc.roommate<=152,na.rm=T)/n,
         recent_6mo_vacc=sum(time_since_vacc.roommate<=182,na.rm=T)/n,
         recent_7mo_vacc=sum(time_since_vacc.roommate<=212,na.rm=T)/n,
         recent_8mo_vacc=sum(time_since_vacc.roommate<=242,na.rm=T)/n,
         recent_9mo_vacc=sum(time_since_vacc.roommate<=273,na.rm=T)/n,
         recent_10mo_vacc=sum(time_since_vacc.roommate<=304,na.rm=T)/n,
         recent_11mo_vacc=sum(time_since_vacc.roommate<=334,na.rm=T)/n,
         recent_1yr_vacc=sum(time_since_vacc.roommate<=365,na.rm=T)/n,
         mean_time_vacc=mean(time_since_vacc.roommate,na.rm=T),
         last_season_flu=sum(last.season.flu,na.rm=T)/n,
         last_season_flu_no_inclate=sum(last.season.flu[first<=min_flu],na.rm=T)/sum(first<=min_flu),
         recentflu_1mo_vacc=sum(time_since_flu.roommate<=30,na.rm=T)/n,
         recentflu_1mo_vacc_no_inclate=sum(time_since_flu.roommate[time_since_incarcerated>30]<=30,na.rm=T)/sum(time_since_incarcerated>30,na.rm=T),
         recentflu_3mo_vacc=sum(time_since_flu.roommate<=91,na.rm=T)/n,
         recentflu_3mo_vacc_no_inclate=sum(time_since_flu.roommate[time_since_incarcerated>91]<=91,na.rm=T)/sum(time_since_incarcerated>91,na.rm=T),
         recentflu_6mo_vacc=sum(time_since_flu.roommate<=182,na.rm=T)/n,
         recentflu_6mo_vacc_no_inclate=sum(time_since_flu.roommate[time_since_incarcerated>182]<=182,na.rm=T)/sum(time_since_incarcerated>182,na.rm=T),
         recentflu_9mo_vacc=sum(time_since_flu.roommate<=273,na.rm=T)/n,
         recentflu_9mo_vacc_no_inclate=sum(time_since_flu.roommate[time_since_incarcerated>273]<=273,na.rm=T)/sum(time_since_incarcerated>273,na.rm=T),
         recentflu_1yr_vacc=sum(time_since_flu.roommate<=365,na.rm=T)/n,
         recentflu_1yr_vacc_no_inclate=sum(time_since_flu.roommate[time_since_incarcerated>365]<=365,na.rm=T)/sum(time_since_incarcerated>365,na.rm=T),
         prop_prior_inf=mean(has_prior_inf.roommate),
         mean_time_inf=mean(time_since_inf.roommate,na.rm=T),
         recent_1mo_inf=sum(time_since_inf.roommate<=30,na.rm=T)/n,
         recent_3mo_inf=sum(time_since_inf.roommate<=91,na.rm=T)/n,
         recent_6mo_inf=sum(time_since_inf.roommate<=182,na.rm=T)/n,
         recent_1yr_inf=sum(time_since_inf.roommate<=365,na.rm=T)/n,
         prop_prior_infvacc=mean(has_prior_inf.roommate|has_prior_vacc.roommate),
         mean_time_infvacc=mean(pmin(time_since_vacc.roommate, time_since_inf.roommate,na.rm=T)),
         recent_1mo_infvacc=sum(time_since_inf.roommate<=30|time_since_vacc.roommate<=30,na.rm=T)/n,
         recent_3mo_infvacc=sum(time_since_inf.roommate<=91|time_since_vacc.roommate<=91,na.rm=T)/n,
         recent_6mo_infvacc=sum(time_since_inf.roommate<=182|time_since_vacc.roommate<=182,na.rm=T)/n,
         recent_1yr_infvacc=sum(time_since_inf.roommate<=365|time_since_vacc.roommate<=365,na.rm=T)/n) %>%
  summarise_all(first)
 
data <- data %>% group_by(ResidentId, test.Day) %>% 
  mutate_at(c("prop_bivalent_vacc","prop_ba12_inf","any_vacc", "boosted", "recent_1mo_vacc", "recent_3mo_vacc", "recent_6mo_vacc", "recent_1yr_vacc", "mean_time_vacc", 
              # "any_flu", 
              "last_season_flu", "last_season_flu_no_inclate",
              "recentflu_1mo_vacc", "recentflu_3mo_vacc", "recentflu_6mo_vacc", "recentflu_9mo_vacc", "recentflu_1yr_vacc", #"mean_time_flu", 
              "recentflu_1mo_vacc_no_inclate", "recentflu_3mo_vacc_no_inclate", "recentflu_6mo_vacc_no_inclate", "recentflu_9mo_vacc_no_inclate", "recentflu_1yr_vacc_no_inclate", #"mean_time_flu", 
                 "prop_prior_inf", "recent_1mo_inf", "recent_3mo_inf", "recent_6mo_inf", "recent_1yr_inf", "mean_time_inf",
                 "prop_prior_infvacc", "mean_time_infvacc", "recent_1mo_infvacc", "recent_3mo_infvacc", "recent_6mo_infvacc", "recent_1yr_infvacc"),mean,na.rm=T)%>%
  summarise_all(first)
data <- data %>% ungroup()

data %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_may-101426.csv")


data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_3-6daybuilding_may_nowindow-102126.csv")
housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-may-032926.csv")

housing <- housing %>% rename_with(function(x){paste0(x,".coresident")})
housing <- housing %>% rename("Coresident"="ResidentId.coresident",
                              "Day"="Day.coresident",
                              "RoomId"="RoomId.coresident",
                              "Institution"="Institution.coresident",
                              "BuildingId"="BuildingId.coresident")

data <- data %>% mutate(row_label=1:n(), min_Day=test.Day-6, max_Day=test.Day-3) %>% 
  rowwise() %>%
  slice(rep(1, 4)) %>%
  group_by(row_label) %>%
  mutate(exp_date = seq(min_Day[1], max_Day[1], by = "days")) %>%
  ungroup() %>%
  select(-row_label) 

housing <- housing %>% mutate(min_flu=case_when(Day<"2021-03-01"~"2019-08-01",
                                                Day<"2022-03-01"~"2020-08-01",
                                                Day<"2023-03-01"~"2021-08-01",
                                                T~"2022-08-01"),
                              max_flu=case_when(Day<"2021-03-01"~"2020-04-30",
                                                Day<"2022-03-01"~"2021-04-30",
                                                Day<"2023-03-01"~"2022-04-30",
                                                T~"2023-04-30"))

vacc <-  read_delim("D:/CCHCS_premium/CDCR Data/May 26 2023 Data/Immunization_20230526.csv", delim=";")
vacc$Vaccine%>%unique()

vacc_influenza <- vacc %>% filter(grepl("influenza", Vaccine))
vacc_influenza <- vacc_influenza %>% filter(Result=="Received")
vacc_influenza %>% filter(Date>="2020-01-01") %>% ggplot(aes(Date)) + geom_histogram(aes(y=..density..))

vacc_influenza_period <- vacc_influenza %>% filter(Date >= "2019-01-01") %>% rename(flu.date=Date) %>% select(ResidentId, flu.date)

data <- data %>% left_join(housing, by=c("Institution", "BuildingId", "exp_date"="Day"), suffix = c("",".coresident")) 
data <- data %>% filter(Coresident!=ResidentId&Coresident!=Roommate)
data <- data %>% left_join(vacc_influenza_period, by=c("Coresident"="ResidentId")) %>% group_by(ResidentId, test.Day, exp_date, Coresident)
data <- data %>% mutate(last.season.flu=any(flu.date>=min_flu&flu.date<=max_flu))
data <- data %>% mutate(flu.date=if_else(flu.date>exp_date, NA, flu.date)) %>% 
  distinct(ResidentId, test.Day, exp_date, Coresident, flu.date, .keep_all = T)
data <- data %>% arrange(desc(flu.date))
data <- data %>% summarise_all(first)
# data <- data %>% distinct(ResidentId, test.Day, Coresident, exp_date, .keep_all = T)
data <- data %>% mutate(time_since_flu.coresident=difftime(exp_date, flu.date, units="days")%>%as.numeric())

first_inc <- read_csv("D:/CCHCS_premium/st/indirects/spatial/housing_full_pandemic_051323-03182026.csv")
first_inc<- first_inc%>%filter(!RoomId%>%is.na())%>%group_by(ResidentId)%>%summarise(first=min(Day))
   
data <- data_save_new %>% select(!first) %>% left_join(first_inc_new%>%select(ResidentId,first),by=c("Coresident"="ResidentId"))
data <- data %>% mutate(time_since_incarcerated=difftime(exp_date,first,units="days")%>%as.numeric())

data <- data %>% group_by(ResidentId, test.Day, exp_date) %>% filter(Coresident!=ResidentId&Coresident!=Roommate)
data <- data %>%
  # replace_na(list(ActivityMinutes.coresident=0))%>%
  group_by(ResidentId, test.Day, exp_date) %>% 
  mutate(n=n(), 
         # ActivityMinutes=mean(ActivityMinutes.coresident),
         prop_bivalent_vacc=sum(!last.vacc.coresident%>%is.na()&last.vacc.coresident-14>="2022-09-01")/n,
         prop_ba12_inf=sum(!last_inf_Day.coresident%>%is.na()&last_inf_Day.coresident-14>="2021-12-15"&last_inf_Day.coresident<"2022-05-01")/n,
         any_vacc=mean(has_prior_vacc.coresident),
         boosted=sum(dose.adjusted.coresident>2,na.rm=T)/n,
         recent_1mo_vacc=sum(time_since_vacc.coresident<=30,na.rm=T)/n,
         recent_2mo_vacc=sum(time_since_vacc.coresident<=60,na.rm=T)/n,
         recent_3mo_vacc=sum(time_since_vacc.coresident<=91,na.rm=T)/n,
         recent_4mo_vacc=sum(time_since_vacc.coresident<=121,na.rm=T)/n,
         recent_5mo_vacc=sum(time_since_vacc.coresident<=152,na.rm=T)/n,
         recent_6mo_vacc=sum(time_since_vacc.coresident<=182,na.rm=T)/n,
         recent_1yr_vacc=sum(time_since_vacc.coresident<=365,na.rm=T)/n,
         mean_time_vacc=mean(time_since_vacc.coresident,na.rm=T),
         # any_flu=sum(!flu.date.effective.coresident%>%is.na())/n,
         # last_season_flu=sum(last.season.flu,na.rm=T)/n,
         # last_season_flu_no_inclate=sum(last.season.flu[first<=min_flu],na.rm=T)/sum(first<=min_flu),
         # recentflu_1mo_vacc=sum(time_since_flu.coresident<=30,na.rm=T)/n,
         # recentflu_1mo_vacc_no_inclate=sum(time_since_flu.coresident[time_since_incarcerated>30]<=30,na.rm=T)/sum(time_since_incarcerated>30,na.rm=T),
         # recentflu_3mo_vacc=sum(time_since_flu.coresident<=91,na.rm=T)/n,
         # recentflu_3mo_vacc_no_inclate=sum(time_since_flu.coresident[time_since_incarcerated>91]<=91,na.rm=T)/sum(time_since_incarcerated>91,na.rm=T),
         # recentflu_6mo_vacc=sum(time_since_flu.coresident<=182,na.rm=T)/n,
         # recentflu_6mo_vacc_no_inclate=sum(time_since_flu.coresident[time_since_incarcerated>182]<=182,na.rm=T)/sum(time_since_incarcerated>182,na.rm=T),
         # recentflu_9mo_vacc=sum(time_since_flu.coresident<=273,na.rm=T)/n,
         # recentflu_9mo_vacc_no_inclate=sum(time_since_flu.coresident[time_since_incarcerated>273]<=273,na.rm=T)/sum(time_since_incarcerated>273,na.rm=T),
         # recentflu_1yr_vacc=sum(time_since_flu.coresident<=365,na.rm=T)/n,
         # recentflu_1yr_vacc_no_inclate=sum(time_since_flu.coresident[time_since_incarcerated>365]<=365,na.rm=T)/sum(time_since_incarcerated>365,na.rm=T),
         # # mean_time_flu=mean(time_since_flu.coresident,na.rm=T),
         prop_prior_inf=mean(has_prior_inf.coresident),
         mean_time_inf=mean(time_since_inf.coresident,na.rm=T),
         recent_1mo_inf=sum(time_since_inf.coresident<=30,na.rm=T)/n,
         recent_3mo_inf=sum(time_since_inf.coresident<=91,na.rm=T)/n,
         recent_6mo_inf=sum(time_since_inf.coresident<=182,na.rm=T)/n,
         recent_1yr_inf=sum(time_since_inf.coresident<=365,na.rm=T)/n,
         prop_prior_infvacc=mean(has_prior_inf.coresident|has_prior_vacc.coresident),
         mean_time_infvacc=mean(pmin(time_since_vacc.coresident, time_since_inf.coresident,na.rm=T)),
         recent_1mo_infvacc=sum(time_since_inf.coresident<=30|time_since_vacc.coresident<=30,na.rm=T)/n,
         recent_3mo_infvacc=sum(time_since_inf.coresident<=91|time_since_vacc.coresident<=91,na.rm=T)/n,
         recent_6mo_infvacc=sum(time_since_inf.coresident<=182|time_since_vacc.coresident<=182,na.rm=T)/n,
         recent_1yr_infvacc=sum(time_since_inf.coresident<=365|time_since_vacc.coresident<=365,na.rm=T)/n) %>%
  summarise_all(first)
data <- data %>% group_by(ResidentId, test.Day) %>% 
  mutate_at(c("prop_bivalent_vacc","prop_ba12_inf","any_vacc", "boosted", "recent_1mo_vacc", "recent_2mo_vacc", "recent_3mo_vacc", "recent_4mo_vacc", "recent_5mo_vacc", "recent_6mo_vacc", "recent_1yr_vacc", "mean_time_vacc", 
              #"any_flu",
              # "last_season_flu", "last_season_flu_no_inclate",
              # "recentflu_1mo_vacc", "recentflu_3mo_vacc", "recentflu_6mo_vacc", "recentflu_9mo_vacc", "recentflu_1yr_vacc", #"mean_time_flu", 
              # "recentflu_1mo_vacc_no_inclate", "recentflu_3mo_vacc_no_inclate", "recentflu_6mo_vacc_no_inclate", "recentflu_9mo_vacc_no_inclate", "recentflu_1yr_vacc_no_inclate", #"mean_time_flu", 
              "prop_prior_inf", "recent_1mo_inf", "recent_3mo_inf", "recent_6mo_inf", "recent_1yr_inf", "mean_time_inf",
              "prop_prior_infvacc", "mean_time_infvacc", "recent_1mo_infvacc", "recent_3mo_infvacc", "recent_6mo_infvacc", "recent_1yr_infvacc"),mean,na.rm=T)%>%
  summarise_all(first)
data <- data %>% ungroup()
gc()

# data <- data %>% left_join(data_res_summary)

data %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_may_nowindow-102126.csv")


data <- data %>% left_join(housing %>% select(!n), by=c("Institution", "BuildingId"))
data <- data %>% mutate(min_Day=Day-6, max_Day=Day-3)
data_filtered <- data %>% filter(Day>=min_Day&Day<=max_Day)

data2 <- data_filtered %>% group_by(id) %>% 
  mutate_at(c("any_vacc", "boosted", "recent_1mo_vacc", "recent_3mo_vacc", 
              "recent_6mo_vacc", "recent_1yr_vacc", "mean_time_vacc", "prop_prior_inf.y", "mean_time_inf"),
            mean) %>% 
  summarise_all(first)

data <- data2
gc()

# data <- data %>% select(!c(Roommate, age.roommate, age.roommate.scale, risk.start.roommate, risk.end.roommate, risk.roommate, risk.roommate.scale))

# load housing data
housing <- NULL
for(i in 1:4){
  housing <- rbind(housing, read_csv(paste0("D:/CCHCS_premium/st/leaky/raw-data/housing_subset", i,".csv")))
}

housing <- housing %>% mutate(Day=Night+1)

incarcerated_later <- (housing %>% group_by(ResidentId) %>% summarise(Day=min(Day)) %>% filter(Day>="2020-04-01"))$ResidentId

# keep only pandemic housing data
housing <- housing %>% filter(Night>="2020-11-15") %>% filter(Night <= "2022-12-15")
gc()

housing

(data$ResidentId%in%incarcerated_later)%>%sum()
(data$Roommate%in%incarcerated_later)%>%sum()

roommate_data <- data %>% select(group, id, ResidentId, test.Day, Institution, BuildingId, RoomId)
roommate_data

vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") 
inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15") %>%
  select(ResidentId, Day) %>% rename(last.inf.coresident=Day)

vaccine <- vaccine %>% 
  filter(Date <= "2022-12-15") %>% select(ResidentId, Date, num_dose, full_vacc) %>%
  rename(last.vacc.coresident=Date,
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
for(i in seq(0,9900,300)) {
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
  write_csv("D:/CCHCS_premium/st/indirects/spatial/building_coresidents_fullcovariates_121124.csv")


housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/full-housing-test-vacc-security-111520-120121.csv")
housing <- housing %>% select(ResidentId, RoomId, Institution, BuildingId, last_vacc, last.dose, dose.adjusted, time_since_vacc, num_pos, last_inf, last_inf_Day)
data <- data %>% left_join(housing, by=c("Institution", "BuildingId"))

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/building_coresidents_fullcovariates_120424.csv")
data <- data %>% mutate(last.vacc.coresident.admin=last.vacc.coresident-14)

vaccine <- vaccine %>% 
  filter(last.vacc.coresident <= "2022-12-15") %>% select(ResidentId, last.vacc.coresident, dose.coresident) %>%
  rename(last.vacc.coresident.admin=last.vacc.coresident,
         dose.coresident.admin=dose.coresident)

data <- data %>% mutate(dose.coresident.next=case_when(dose.coresident%>%is.na()~1,
                                                       T~dose.coresident+1))

data <- data %>% left_join(vaccine, by=c("ResidentId", "dose.coresident.next"="dose.coresident.admin"))
data <- data %>% 
  mutate(last.vacc.coresident.admin.y=if_else(last.vacc.coresident.admin.y>test.Day, NA, last.vacc.coresident.admin.y),
         dose.coresident.next=if_else(last.vacc.coresident.admin.y%>%is.na(), NA, dose.coresident.next)) %>%
  mutate(last.vacc.coresident.admin=pmax(last.vacc.coresident.admin.x, last.vacc.coresident.admin.y,na.rm=T))
data <- data %>% select(!c(last.vacc.coresident.admin.x, last.vacc.coresident.admin.y))
data <- data %>% mutate(time_since_vacc.coresident.admin = ((difftime(test.Day, last.vacc.coresident.admin, units = "day")%>%as.numeric())/30.437)%>%floor()) 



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
  select(!c(Coresident, 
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

data <- data %>% 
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

data_with_exposure <- data %>% left_join(roommate_data_waning_defs) %>%
  mutate(month = format(test.Day, "%b-01-%y") %>% as.Date("%b-%d-%y"))

data_with_exposure %>%
  ggplot(aes(month, mean_protection, group=month)) + geom_boxplot() +
  scale_x_date("Month", breaks = "1 month", date_labels = "%b %y") +
  scale_y_continuous("Average dorm protection against SARS-CoV-2 infection")

data_with_exposure %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building_withexposure021125.csv")




housing <-  housing %>% filter(!Institution%>%is.na()) %>% group_by(Coresident) %>% mutate(building_diff=c(0,diff(BuildingId)), room_diff=c(0,diff(RoomId)))
housing <-  housing %>% mutate(room_diff=c(0,diff(RoomId)))
housing <- housing %>% mutate(changed=building_diff!=0, changed_room=room_diff!=0)
housing %>% summarise(changed=sum(changed), changed_room=sum(changed_room),days=n())%>%mutate(room_only=changed_room-changed)
change_summary <- housing %>% summarise(changed=sum(changed), changed_room=sum(changed_room),days=n())%>%mutate(room_only=changed_room-changed)
change_summary%>%filter(changed_room==0)
(change_summary%>%filter(changed_room>0))
(change_summary%>%filter(changed_room>0&changed==0))
(change_summary%>%filter(changed_room>0&changed>0&changed>room_only))
change_summary$changed%>%summary()
change_summary$changed%>%summary()
change_summary$days%>%summary()
