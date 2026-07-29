data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_after120121_building2person_loosebuildgroup_matchinf_prev_time_inc_scale2_91_91_182_20_abs5caliper_022525.csv") #%>% 

# load housing data
housing <- NULL
for(i in 1:4){
  housing <- rbind(housing, read_csv(paste0("D:/CCHCS_premium/st/leaky/raw-data/housing_subset", i,".csv")))
}
# keep only pandemic housing data
housing <- housing %>% filter(Night>="2020-03-01") %>% filter(Night <= "2022-12-15")
gc()

# get list of residents that are eligible for inclusion based on housing requirement (must have been incarcerated by March 2020)
housing_first <- housing %>% group_by(ResidentId) %>% summarise(Night=min(Night))
excluded <- (housing_first %>% group_by(ResidentId) %>% filter(min(Night)>="2021-01-01"))$ResidentId %>% unique()

# filter housing data to be used to identify roommates
housing_relevant <- housing %>% filter(Night >= "2020-11-15" & Night < "2021-12-02")
rm(housing)
gc()

housing_relevant <- housing_relevant %>% ungroup() %>% mutate(Day=Night+1)
housing_relevant <- housing_relevant %>% mutate(inc_late=ResidentId%in%excluded)

security <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/cleaned_security_data021324.csv")
security_filtered <- security %>% filter(Starting<="2021-12-02") %>% filter(Ending%>%is.na()|Ending>="2020-11-15")
# security_filtered <- security_filtered %>%
#   replace_na(list(Ending=as.Date("2022-12-17"))) %>% 
#   mutate(Starting=if_else(Starting<"2020-11-15", as.Date("2020-11-15"), Starting))

housing_relevant_security <- housing_relevant %>% left_join(security_filtered, by="ResidentId")
housing_relevant_security <- housing_relevant_security %>% 
  mutate(has_level=if_else(!level%>%is.na()&Day>=Starting&(Ending%>%is.na()|Day<Ending),T,F))
housing_relevant_security <- housing_relevant_security %>% 
  mutate(level=if_else(has_level,level,NA)) %>% 
  group_by(ResidentId, Day)
gc()

housing_relevant_security_one <- housing_relevant_security %>% 
  filter(n()==1) 
housing_relevant_security_more <- housing_relevant_security %>% filter(n()>1) 

rm(housing_relevant)
gc()

housing_relevant_security_more <- housing_relevant_security_more %>% arrange(has_level)%>%summarise_all(last)
housing_relevant_security <- housing_relevant_security_one%>%rbind(housing_relevant_security_more)%>%arrange(ResidentId, Day)

gc()
housing_relevant_security %>% group_by(Institution, BuildingId, level) %>% summarise(n=n())

housing_relevant_security <- housing_relevant_security %>% select(!c(Starting, Ending))

building_security_late <- read_csv("D:/CCHCS_premium/st/indirects/spatial/building-security.csv")
building_security <- housing_relevant_security %>% group_by(Institution, BuildingId, Day, level) %>% 
  summarise(n=n()) %>%
  filter(!level%>%is.na()) %>%
  group_by(Institution, BuildingId, Day) %>% arrange(desc(n)) %>% summarise(building_level=first(level))
rbind(building_security %>% filter(Day<="2021-12-01"), building_security_late) %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/building-security.csv")

testing <- read_csv("D:/CCHCS_premium/st/cleaned-data/complete_testing_data051324.csv") %>% filter(Day<="2022-12-15")
housing_relevant_test <- housing_relevant_security %>%
  full_join(testing %>% 
              select(ResidentId, Day) %>% 
              mutate(has_test=T, test.Day=Day) %>% 
              filter(ResidentId %in% housing_relevant_security$ResidentId), by=c("ResidentId","Day"))

housing_relevant_test <- housing_relevant_test %>% group_by(ResidentId) %>% 
  arrange(Day) %>% fill(test.Day, .direction="down")
housing_relevant_test <- housing_relevant_test %>% 
  mutate(last_test=if_else(Day==test.Day, NA, test.Day)) %>%
  group_by(ResidentId) %>% fill(last_test, .direction="down") 
housing_relevant_test <- housing_relevant_test %>% 
  group_by(ResidentId) %>%
  mutate(off_set=c(NA,test.Day[1:(n()-1)])[1:n()]%>%as.Date()) %>%
  mutate(last_test=if_else(last_test%>%is.na(), off_set, last_test)) 
housing_relevant_test %>% arrange(ResidentId, Day) %>% head(100) %>% view()

# housing_relevant_test_filtered <- housing_relevant_test %>% filter(Night >= "2021-12-01" & Night <= "2022-12-15")
housing_relevant_test_filtered <- housing_relevant_test %>% filter(Night >= "2020-11-15" & Night < "2021-12-01")
housing_relevant_test_filtered <- housing_relevant_test_filtered %>% mutate(time_since_test=difftime(Day, last_test, units="days")%>%as.numeric())
housing_relevant_test_filtered %>% filter(inc_late%>%is.na())


vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") 
vaccine <- vaccine %>% 
  filter(Date_offset < "2021-12-01") %>% select(ResidentId, Date_offset, num_dose, full_vacc) %>%
  rename(last.dose=num_dose,
         full_vacc=full_vacc)

rm(housing_relevant_security, housing_relevant_test)
gc()

housing_relevant_test_filtered_vacc <- housing_relevant_test_filtered %>% 
  full_join(vaccine%>%mutate(last.vacc=Date_offset, new_vacc=T), by=c("ResidentId","Day"="Date_offset")) %>%
  group_by(ResidentId) %>% arrange(Day) %>% fill(last.vacc, last.dose, full_vacc,.direction="down") %>%
  mutate(last.vacc=if_else(!new_vacc%>%is.na(), NA, last.vacc)) %>%
  mutate(last.dose=if_else(!new_vacc%>%is.na(), last.dose-1, last.dose)) %>%
  fill(last.vacc,.direction="down")%>%
  mutate(has.vacc.binary=if_else(last.vacc%>%is.na(), 0, 1)) %>%
  mutate(dose.adjusted = case_when(last.vacc%>%is.na()|last.vacc==0~0,
                                              last.dose<full_vacc~1,
                                              last.dose==full_vacc~2,
                                              last.dose-full_vacc==1~3,
                                              last.dose-full_vacc>1~4)) %>%
  mutate(time_since_vacc = difftime(Day, last.vacc, units = "day")%>%as.numeric()) 
rm(housing_relevant_test_filtered)
gc()


housing_relevant_grouped_vacc_summary <- housing_relevant_test_filtered_vacc %>% 
  group_by(Institution, BuildingId, Day) %>% 
  summarise(n=n(), 
            inc_late=sum(inc_late), 
            no_test_6mo=sum(time_since_test%>%is.na()|time_since_test>182),
            both=sum(inc_late&(time_since_test%>%is.na()|time_since_test>182)),
            any_vacc=sum(has.vacc.binary==1,na.rm=T),
            boosted=sum(dose.adjusted>2,na.rm=T),
            recent_1mo_vacc=sum(time_since_vacc<=30,na.rm=T),
            recent_3mo_vacc=sum(time_since_vacc<=91,na.rm=T),
            recent_6mo_vacc=sum(time_since_vacc<=182,na.rm=T))

housing_relevant_test_filtered_vacc %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/full-housing-test-vacc-security-111520-120121.csv")

housing_relevant_test_filtered_vacc <- read_csv("D:/CCHCS_premium/st/indirects/spatial/full-housing-test-vacc-security-111520-120121.csv")
housing_relevant_test_filtered_vacc_late <- read_csv("D:/CCHCS_premium/st/indirects/spatial/full-housing-test-vacc-security.csv")
housing_relevant_test_filtered_vacc <- rbind(housing_relevant_test_filtered_vacc, housing_relevant_test_filtered_vacc_late)

inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15")
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc %>% full_join(inf %>% select(ResidentId, Day, num_pos)) 
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>% group_by(ResidentId) %>% arrange(Day) %>% fill(num_pos, .direction="down")
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>% 
  group_by(ResidentId, num_pos) %>% 
  mutate(last_inf=if_else(Day==min(Day), num_pos-1, num_pos)) 
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>%
  left_join(inf %>% select(ResidentId, num_pos, Day) %>% rename("last_inf_Day"="Day"), by=c("ResidentId", "last_inf"="num_pos"))

housing_relevant_test_filtered_vacc_inf %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/full-housing-test-vacc-security-111520-120121.csv")
building_security <- housing_relevant_test_filtered_vacc_inf %>% group_by(Institution, BuildingId, Day, level) %>% 
  summarise(n=n()) %>%
  filter(!level%>%is.na()) %>%
  group_by(Institution, BuildingId, Day) %>% arrange(desc(n)) %>% summarise(building_level=first(level))
building_security %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/building-security.csv")

data <- data %>% mutate(check_date=test.Day-3) %>%
  left_join(housing_relevant_grouped_vacc_summary, by=c("Institution","BuildingId", "check_date"="Day"))
names(data)

data<-data %>% mutate(prop_any_vacc=any_vacc/n,
                      prop_boosted=boosted/n,
                      prop_recent_1mo=recent_1mo_vacc/n,
                      prop_recent_3mo=recent_3mo_vacc/n,
                      prop_recent_6mo=recent_6mo_vacc/n) 
data<-data%>%mutate(prop_inc_late=inc_late/n, prop_inc_test=both/n)
data



data%>%group_by(group)%>%
  arrange(desc(case))%>%
  summarise(case=case,diff=prop_inc_late[1]-prop_inc_late)%>%filter(case==0)%>%
  ggplot(aes(diff)) + geom_histogram() + scale_x_continuous("Within match difference in fraction of building incarcerated after 3/2020")
data%>%group_by(group)%>%
  arrange(desc(case))%>%
  summarise(case=case,diff=prop_inc_test[1]-prop_inc_test)%>%filter(case==0)%>%
  ggplot(aes(diff)) + geom_histogram() + scale_x_continuous("Within match difference in fraction of building incarcerated after 3/2020\nor not receiving testing within 6 months")
# look at testing data alone
# plot individual case/control data not within match difference for relationship

data%>%group_by(group)%>%arrange(desc(case))%>%
  summarise(case=case,diff_abs=prop_prior_inf[1]-prop_prior_inf,diff_inc=prop_inc_test[1]-prop_inc_test)%>%
  filter(case==0)%>%
  ggplot(aes(diff_abs, diff_inc))+
  geom_point()+scale_x_continuous("Within match difference in cumulative prior infection")+
  scale_y_continuous("Within match difference in fraction of\nbuilding without testing data")


data%>%ggplot(aes(Institution))+geom_bar()

data%>%group_by(group)%>%
  arrange(desc(case))%>%
  summarise(case=case,diff=prop_any_vacc[1]-prop_any_vacc)%>%filter(case==0)%>%
  ggplot(aes(diff)) + geom_histogram() + scale_x_continuous("Within match difference in cumulative vaccine coverage")


data%>%group_by(group)%>%
  arrange(desc(case))%>%
  summarise(case=case,diff=prop_boosted[1]-prop_boosted)%>%filter(case==0)%>%
  ggplot(aes(diff)) + geom_histogram() + scale_x_continuous("Within match difference in cumulative booster coverage")


data%>%group_by(group)%>%
  arrange(desc(case))%>%
  summarise(case=case,diff=prop_recent_1mo[1]-prop_recent_1mo)%>%filter(case==0)%>%
  ggplot(aes(diff)) + geom_histogram() + scale_x_continuous("Within match difference in recent vaccine coverage (1mo)")

data%>%group_by(group)%>%
  arrange(desc(case))%>%
  summarise(case=case,diff=prop_recent_3mo[1]-prop_recent_3mo)%>%filter(case==0)%>%
  ggplot(aes(diff)) + geom_histogram() + scale_x_continuous("Within match difference in recent vaccine coverage (3mo)")

data%>%group_by(group)%>%
  arrange(desc(case))%>%
  summarise(case=case,diff=prop_recent_6mo[1]-prop_recent_6mo)%>%filter(case==0)%>%
  ggplot(aes(diff)) + geom_histogram() + scale_x_continuous("Within match difference in recent vaccine coverage (6mo)")



housing_relevant_test_filtered_vacc_inf <- read_csv("D:/CCHCS_premium/st/indirects/spatial/full-housing-test-vacc-security-111520-120121.csv")
housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>% select(ResidentId, Day, RoomId, Institution, BuildingId, inc_late, last.vacc, last.dose, dose.adjusted, time_since_vacc, num_pos, last_inf, last_inf_Day)
housing_relevant_test_filtered_vacc_late <- read_csv("D:/CCHCS_premium/st/indirects/spatial/full-housing-test-vacc-security.csv")
housing_relevant_test_filtered_vacc_late <- housing_relevant_test_filtered_vacc_late %>% select(ResidentId, Day, RoomId, Institution, BuildingId, inc_late, last.vacc, last.dose, dose.adjusted, time_since_vacc, num_pos, last_inf, last_inf_Day)

housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>% filter(Day>="2020-11-15"&Day<="2021-12-01")
housing_relevant_test_filtered_vacc_late <- housing_relevant_test_filtered_vacc_late %>% filter(Day>"2021-12-01"&Day<="2022-12-15")
gc()

housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>% rbind(housing_relevant_test_filtered_vacc_late)
gc()

housing_relevant_test_filtered_vacc_inf <- housing_relevant_test_filtered_vacc_inf %>%
  mutate(has_prior_inf=!last_inf%>%is.na()&last_inf>0&Day-last_inf_Day>14,
         last_inf_Day=if_else(Day-last_inf_Day<14, NA, last_inf_Day),
         time_since_inf=as.numeric(Day-last_inf_Day-14)) %>%
  mutate(has_prior_vacc=!last.vacc%>%is.na())

housing_relevant_test_filtered_vacc_inf %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc.csv")
dorm_inc_late <- housing_relevant_test_filtered_vacc_inf %>% group_by(Institution, BuildingId, RoomId, Day) %>% summarise(inc_late=mean(inc_late))
dorm_inc_late %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/room_inc_late.csv")

housing_relevant_test_filtered_vacc_inf_summary <- housing_relevant_test_filtered_vacc_inf %>%
  group_by(Institution, BuildingId, Day) %>% 
  summarise(n=n(), 
            #inc_late=sum(inc_late), 
            #no_test_6mo=sum(time_since_test%>%is.na()|time_since_test>182),
            #both=sum(inc_late&(time_since_test%>%is.na()|time_since_test>182)),
            any_vacc=mean(has_prior_vacc),
            boosted=sum(dose.adjusted>2,na.rm=T)/n,
            recent_1mo_vacc=sum(time_since_vacc<=30,na.rm=T)/n,
            recent_3mo_vacc=sum(time_since_vacc<=91,na.rm=T)/n,
            recent_6mo_vacc=sum(time_since_vacc<=182,na.rm=T)/n,
            recent_1yr_vacc=sum(time_since_vacc<=365,na.rm=T)/n,
            mean_time_vacc=mean(time_since_vacc,na.rm=T),
            prop_prior_inf=mean(has_prior_inf),
            mean_time_inf=mean(time_since_inf,na.rm=T))

housing_relevant_test_filtered_vacc_inf_summary %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/building-infection-vacc.csv")

building_recent_inf <- housing_relevant_test_filtered_vacc_inf %>%
  mutate(has_prior_inf=!last_inf%>%is.na()&last_inf>0&Day-last_inf_Day>14,
         last_inf_Day=if_else(Day-last_inf_Day<14, NA, last_inf_Day),
         time_since_inf=as.numeric(Day-last_inf_Day-14))
building_recent_inf_summary <- building_recent_inf %>% 
  group_by(Institution, BuildingId, Day) %>%
  summarise(prop_prior_inf=mean(has_prior_inf),
            mean_time=mean(time_since_inf,na.rm=T),
            prop_recent_inc=mean(inc_late))


building_recent_inf2 <- housing_relevant_test_filtered_vacc_late %>%
  mutate(has_prior_inf=!last_inf%>%is.na()&last_inf>0&Day-last_inf_Day>14,
         last_inf_Day=if_else(Day-last_inf_Day<14, NA, last_inf_Day),
         time_since_inf=as.numeric(Day-last_inf_Day-14))
building_recent_inf2_summary <- building_recent_inf2 %>% 
  group_by(Institution, BuildingId, Day) %>%
  summarise(prop_prior_inf=mean(has_prior_inf),
            mean_time=mean(time_since_inf,na.rm=T),
            prop_recent_inc=mean(inc_late))

building_recent_inf_summary <- building_recent_inf_summary %>% rbind(building_recent_inf2_summary)
gc()
building_recent_inf_summary %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/building_recent_infections-full120120.csv")


housing_relevant_grouped_vacc_summary <- housing_relevant_test_filtered_vacc_inf %>% 
  group_by(Institution, BuildingId, Day) %>% 
  summarise(n=n(), 
            inc_late=sum(inc_late), 
            no_test_6mo=sum(time_since_test%>%is.na()|time_since_test>182),
            both=sum(inc_late&(time_since_test%>%is.na()|time_since_test>182)),
            any_vacc=sum(has.vacc.binary==1,na.rm=T),
            boosted=sum(dose.adjusted>2,na.rm=T),
            recent_1mo_vacc=sum(time_since_vacc<=30,na.rm=T),
            recent_3mo_vacc=sum(time_since_vacc<=91,na.rm=T),
            recent_6mo_vacc=sum(time_since_vacc<=182,na.rm=T))

housing_relevant_grouped_vacc2_summary <- housing_relevant_test_filtered_vacc_late %>% 
  group_by(Institution, BuildingId, Day) %>% 
  summarise(n=n(), 
            inc_late=sum(inc_late), 
            no_test_6mo=sum(time_since_test%>%is.na()|time_since_test>182),
            both=sum(inc_late&(time_since_test%>%is.na()|time_since_test>182)),
            any_vacc=sum(has.vacc.binary==1,na.rm=T),
            boosted=sum(dose.adjusted>2,na.rm=T),
            recent_1mo_vacc=sum(time_since_vacc<=30,na.rm=T),
            recent_3mo_vacc=sum(time_since_vacc<=91,na.rm=T),
            recent_6mo_vacc=sum(time_since_vacc<=182,na.rm=T))

housing_relevant_grouped_vacc_summary <- rbind(housing_relevant_grouped_vacc_summary, housing_relevant_grouped_vacc2_summary)
gc()

data <- data %>% mutate(check_date=test.Day-3) %>%
  left_join(housing_relevant_grouped_vacc_summary, by=c("Institution","BuildingId", "check_date"="Day"))
names(data)

data<-data %>% mutate(prop_any_vacc=any_vacc/n,
                      prop_boosted=boosted/n,
                      prop_recent_1mo=recent_1mo_vacc/n,
                      prop_recent_3mo=recent_3mo_vacc/n,
                      prop_recent_6mo=recent_6mo_vacc/n) 
data<-data%>%mutate(prop_inc_late=inc_late/n, prop_inc_test=both/n)
data

data %>% group_by(Institution, BuildingId) %>%
  filter(n()>1) %>% arrange(Institution, BuildingId, test.Day) %>% 
  select(id, group, case, Institution, BuildingId, test.Day) %>% 
  mutate(first=if_else(id==first(id), T, F), diff=c(NA, diff(test.Day)), diff_start=(test.Day-test.Day[1])%>%as.numeric()) %>% 
  filter(diff%>%is.na()|diff>0)
  mutate(keep=if_else(first|(diff!=0&diff_start>6),T,F)) 

cases <- data %>% ungroup() %>% filter(case==1)  
groups <- cases %>% group_by(Institution, BuildingId) %>% filter(n()>1) %>% group_keys()
with_window <- NULL
for (i in 1:nrow(groups)) {
  d <- cases %>% filter(Institution==groups$Institution[i]&BuildingId==groups$BuildingId[i])
  d <- d %>% arrange(test.Day)
  
  last_included_test <- d$test.Day[1]
  keep_vector <- NULL
  
  for (j in 1:nrow(d)) {
    include_test <- if_else(d$test.Day[j]-last_included_test>=7, T, F)
    if(include_test) {
      last_included_test <- d$test.Day[j]
    }
    keep_vector <- c(keep_vector, if_else(j==1, T, include_test))
  }
  
  d$keep <- keep_vector
  with_window <- rbind(with_window, d)
}

with_window <- rbind(with_window, cases %>% group_by(Institution, BuildingId) %>% filter(n()==1) %>% mutate(keep=T))
with_window %>% select(Institution, BuildingId, test.Day, keep) 
with_window %>% group_by(Institution, BuildingId) %>% filter(n()>1 & any(key%>%is.na()))  %>% select(Institution, BuildingId, test.Day, key, keep) 
