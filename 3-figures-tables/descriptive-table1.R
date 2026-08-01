# Sophia Tan 3/4/24
# Evaluate plausibility of mechanism of indirect protection

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_may-033026.csv")
data_subset_1mo <- data %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(case==1|recent_1mo_vacc[1]!=recent_1mo_vacc) %>% filter(n()>1)
data_subset_1mo <- data_subset_1mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_3mo <- data %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(case==1|recent_3mo_vacc[1]!=recent_3mo_vacc) %>% filter(n()>1)
data_subset_3mo <- data_subset_3mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_6mo <- data %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(case==1|recent_6mo_vacc[1]!=recent_6mo_vacc) %>% filter(n()>1)
data_subset_6mo <- data_subset_6mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))

data %>% ggplot(aes(recent_1mo_vacc, group=factor(case), fill=factor(case))) + geom_histogram(aes(y=..density..), position = "identity", alpha=0.7)
data_subset_1mo %>% ggplot(aes(recent_1mo_vacc, group=factor(case), fill=factor(case))) + geom_histogram(aes(y=..density..), position = "identity", alpha=0.7)

data %>% ggplot(aes(InstitutionBuildingID, recent))

data %>% ggplot(aes(recent_3mo_vacc, group=factor(case), fill=factor(case))) + geom_histogram(aes(y=..density..), position = "identity", alpha=0.7)
data_subset_3mo %>% ggplot(aes(recent_3mo_vacc, group=factor(case), fill=factor(case))) + geom_histogram(aes(y=..density..), position = "identity", alpha=0.7)

data %>% ggplot(aes(recent_6mo_vacc, group=factor(case), fill=factor(case))) + geom_histogram(aes(y=..density..), position = "identity", alpha=0.7)
data_subset_6mo %>% ggplot(aes(recent_6mo_vacc, group=factor(case), fill=factor(case))) + geom_histogram(aes(y=..density..), position = "identity", alpha=0.7)

data_subset_1mo %>% 
  ggplot(aes(recent_1mo_vacc_cut, fill=factor(case))) + geom_bar(position="fill") + 
  scale_y_continuous(labels = scales::percent)

data_subset_3mo %>% 
  ggplot(aes(recent_3mo_vacc_cut, fill=factor(case))) + geom_bar(position="fill") + 
  scale_y_continuous(labels = scales::percent)

data_subset_6mo  %>% 
  ggplot(aes(recent_3mo_vacc_cut, fill=factor(case))) + geom_bar(position="fill") + 
  scale_y_continuous(labels = scales::percent)

data_subset_1mo %>% 
  group_by( recent_1mo_vacc_cut) %>% summarise(n=n(), case=mean(case)) %>% 
  ggplot(aes(recent_1mo_vacc_cut, case)) + geom_point() 


data %>% group_by(group) %>% arrange(group, desc(case)) %>% 
  mutate(diff=recent_1mo_vacc[1]-recent_1mo_vacc) %>% 
  filter(case==0) %>%
  filter(diff!=0) %>% #filter(Institution==29) %>%
  ggplot(aes(variant, diff, group=factor(variant))) + geom_boxplot() + geom_hline(yintercept=0)


data_subset_6mo %>% group_by(group) %>% arrange(group, desc(case)) %>% 
  mutate(diff=recent_6mo_vacc[1]-recent_6mo_vacc) %>% 
  filter(case==0) %>%
  ggplot(aes(variant, diff, group=factor(variant))) + geom_boxplot() + geom_hline(yintercept=0)


data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_may-033026.csv")

demo <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/demographic121523.csv")
demo

demo <- demo %>% mutate(Race=case_when(Race=="A"~"Asian or Pacific Islander",
                                       Race=="B"~"Black",
                                       Race=="H"|Race=="M"|Race=="C"~"Hispanic",
                                       Race=="I"~"American Indian/Alaskan Native",
                                       Race=="O"~"Other",
                                       Race=="W"~"White",
                                       Race=="U"~"Unknown"))

data <- data %>% 
  left_join(demo %>% select(!BirthYear), by="ResidentId") %>%
  left_join(demo %>% select(!BirthYear), by=c("Roommate"="ResidentId"), suffix=c("", ".roommate"))

data <- data %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))

data_multiple_controls <- data %>% mutate(age2=age*weights,
                                          num_dose_adjusted2=num_dose_adjusted*weights,
                                          has.prior.inf2=has.prior.inf*weights,
                                          time_since_vacc2=time_since_vacc*weights,
                                          time_since_inf2=time_since_inf*weights, 
                                          level2=level*weights, 
                                          prop_prior_inf2=prop_prior_inf*weights)


data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, num_dose_adjusted) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))

data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, dose.roommate.adjusted) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))

data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, has.prior.inf) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))

data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, has.prior.inf.roommate) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))

data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, Sex) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))

data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, Sex.roommate) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))

data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, Race) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))

data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, Race.roommate) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))

data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, level) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))

data_multiple_controls %>% group_by(case) %>% mutate(sum_weights=sum(weights)) %>%
  group_by(case, building_level) %>% summarise(n=n(), perc=sum(weights)/first(sum_weights))


library(Hmisc)
data_multiple_controls %>% group_by(case) %>% 
  summarise(mean=sum(weights*age)/sum(weights), sd=sqrt(wtd.var(age, weights)))

data_multiple_controls %>% group_by(case) %>% 
  summarise(mean=sum(weights*age.roommate)/sum(weights), sd=sqrt(wtd.var(age.roommate, weights)))

data_multiple_controls %>% group_by(case) %>% 
  summarise(mean=sum(weights*risk)/sum(weights), sd=sqrt(wtd.var(risk, weights)))

data_multiple_controls %>% group_by(case) %>% 
  summarise(mean=sum(weights*risk.roommate)/sum(weights), sd=sqrt(wtd.var(risk.roommate, weights)))

data_multiple_controls %>% filter(num_dose_adjusted>0) %>% group_by(case) %>% 
  summarise(mean=sum(weights*time_since_vacc)/sum(weights), sd=sqrt(wtd.var(time_since_vacc, weights)))

data_multiple_controls %>% filter(dose.roommate.adjusted>0) %>% group_by(case) %>% 
  summarise(mean=sum(weights*time_since_vacc.roommate)/sum(weights), sd=sqrt(wtd.var(time_since_vacc.roommate, weights)))

data_multiple_controls %>% filter(has.prior.inf==1) %>% group_by(case) %>% 
  summarise(mean=sum(weights*time_since_inf)/sum(weights), sd=sqrt(wtd.var(time_since_inf, weights)))

data_multiple_controls %>% filter(has.prior.inf.roommate==1) %>% group_by(case) %>% 
  summarise(mean=sum(weights*time_since_inf.roommate)/sum(weights), sd=sqrt(wtd.var(time_since_inf.roommate, weights)))


data_multiple_controls %>% group_by(case) %>% 
  summarise(mean=sum(weights*any_vacc)/sum(weights), sd=sqrt(wtd.var(any_vacc, weights)))

data %>% group_by(case) %>% 
  summarise(mean=sum(weights*recent_1mo_vacc)/sum(weights), sd=sqrt(wtd.var(recent_1mo_vacc, weights)))

data %>% group_by(case) %>% 
  summarise(mean=sum(weights*recent_3mo_vacc)/sum(weights), sd=sqrt(wtd.var(recent_3mo_vacc, weights)))

data %>% group_by(case) %>% 
  summarise(mean=sum(weights*recent_6mo_vacc)/sum(weights), sd=sqrt(wtd.var(recent_6mo_vacc, weights)))


data_multiple_controls %>% group_by(case) %>% 
  summarise(mean=sum(weights*prop_prior_inf)/sum(weights), sd=sqrt(wtd.var(prop_prior_inf, weights)))

data_multiple_controls %>% group_by(case) %>% 
  summarise(mean=sum(weights*prop_recent_inc)/sum(weights), sd=sqrt(wtd.var(prop_recent_inc, weights)))

data_multiple_controls %>% group_by(case) %>% 
  summarise(mean=sum(weights*n)/sum(weights), sd=sqrt(wtd.var(n, weights)))


data%>%group_by(Institution, BuildingId, case)%>%summarise(n=n()) %>% group_by(case)%>%summarise(n=n())

residents <- tableone::CreateTableOne(vars=c("age", "Sex", "Race", "risk", "num_dose_adjusted", "time_since_vacc", 
                                             "has.prior.inf", "time_since_inf", "level"),
                                      factorVars = c("level", "num_dose_adjusted", "has.prior.inf"),
                                      strata="case",
                                      data=data, addOverall = F, ) 

data %>% group_by(case) %>% summarise(mean(prop_prior_inf), sd(prop_prior_inf))
data %>% group_by(case) %>% summarise(mean(prop_recent_inc), sd(prop_recent_inc))
data %>% group_by(case) %>% summarise(mean(any_vacc), sd(any_vacc))
data %>% group_by(case) %>% summarise(mean(recent_1mo_vacc), sd(recent_1mo_vacc))
data %>% group_by(case) %>% summarise(mean(recent_3mo_vacc), sd(recent_3mo_vacc))
data %>% group_by(case) %>% summarise(mean(recent_6mo_vacc), sd(recent_6mo_vacc))
data %>% group_by(case) %>% summarise(mean(n_mean), sd(n_mean))


roommates <- tableone::CreateTableOne(vars=c("age.roommate", "Sex.roommate", "Race.roommate", "risk.roommate", 
                                             "dose.roommate.adjusted", "time_since_vacc.roommate",
                                             "has.prior.inf.roommate", "time_since_inf.roommate"),
                                      factorVars = c("dose.roommate.adjusted", "has.prior.inf.roommate"),
                                      strata = c("case"),
                                      data=data, addOverall=F)

print(residents)[,c(2,1)] %>% rbind(print(roommates)[,c(2,1)]) %>% as.data.frame() %>% write.csv("D:/CCHCS_premium/st/covid-indirects/tables/demo.csv")