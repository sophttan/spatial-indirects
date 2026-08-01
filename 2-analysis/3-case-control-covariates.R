# Sophia Tan 2/26/24
# Combine case and control data and add case/control covariates prior to matching

source(here::here("0-config.R"))

#### combine case and control data ####
cases_final <- read_csv("D:/CCHCS_premium/st/indirects/spatial/cases3-6daydorm-may-032326.csv")
tests_final <- read_csv("D:/CCHCS_premium/st/indirects/spatial/controls3-6daydorm-may-032326.csv")
total <- rbind(cases_final %>% mutate(case=1) %>% rename("test.Day"="inf.Day"), 
               tests_final %>% select(!c(ReceivedDate)) %>% mutate(case=0))
total

total <- total %>% group_by(ResidentId, test.Day) %>% summarise_all(first)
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

# combine risk datasets
risk <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/covid_risk_score012324.csv")
risk2 <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/covid_risk_score_may.csv")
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
