housing_activity <- housing %>% group_by(Institution, BuildingId, Day) %>% 
  replace_na(list(ActivityMinutes=0)) %>%
  mutate(median_activity=median(ActivityMinutes,na.rm=T),
         mean_activity=mean(ActivityMinutes,na.rm=T),
         prop_0_activity=sum(ActivityMinutes==0,na.rm=T)/n())

housing_activity_day <- housing_activity %>% summarise(prop_0_activity=first(prop_0_activity),median_activity=first(median_activity), mean_activity=first(mean_activity))
housing_activity_day_filtered <- housing_activity_day %>% filter(any(median_activity==0))


housing_activity %>% filter(Institution==1&BuildingId==-913305970&Day<="2020-11-30") %>% 
  select(ResidentId, last.vacc, last.dose, dose.adjusted, num_pos, last_inf, ActivityMinutes) %>% view()


other_activities <- (housing_activity %>% 
  select(ResidentId, Day, Institution, BuildingId, ActivityMinutes, activities, median_activity) %>% 
  filter(!Institution%>%is.na()&!BuildingId%>%is.na()) %>% 
  filter(median_activity==0) %>% filter(ActivityMinutes>0))$activities %>% strsplit("\\|") %>% unlist()%>%table()
other_activities[other_activities%>%order(decreasing=T)]

activities_under_60 <- (housing_activity %>% 
    select(ResidentId, Day, Institution, BuildingId, ActivityMinutes, activities) %>% 
    filter(!Institution%>%is.na()&!BuildingId%>%is.na()) %>%
    filter(ActivityMinutes<60&ActivityMinutes!=0))$activities %>%
  strsplit("\\|")%>%unlist()%>%table()
activities_under_60[activities_under_60%>%order(decreasing=T)]

activities_over_60 <- (housing_activity %>% 
                          select(ResidentId, Day, Institution, BuildingId, ActivityMinutes, activities) %>% 
                          filter(!Institution%>%is.na()&!BuildingId%>%is.na()) %>%
                          filter(ActivityMinutes>=60))$activities %>%
  strsplit("\\|")%>%unlist()%>%table()
activities_over_60[activities_over_60%>%order(decreasing=T)]

housing_activity_day_diff <- housing_activity_day %>% filter(mean_activity>0) %>%
  group_by(Institution, BuildingId) %>%
  mutate(diff=c(1,diff(Day, units="days")%>%as.numeric()))


housing_activity_day_diff %>% filter(diff>10)

housing_activity_day %>% filter(Institution==1&BuildingId==-913305970&Day>="2020-12-01"&Day<="2020-12-18") 
housing_activity_day %>% filter(Institution==1&BuildingId==-913305970&Day>="2021-06-18"&Day<="2021-07-09") 



data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_7day_limitedrepeat.csv")
data 
data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_7day_limitedrepeat.csv")

data$ActivityMinutes %>% hist(breaks = 30)

data_activity <- data %>% left_join(housing_activity_day, by=c("Institution", "BuildingId")) %>% 
  group_by(ResidentId, test.Day) %>% filter(Day<=test.Day-6&test.Day-Day<=14)

data_activity_exp <- data %>% left_join(housing_activity_day, by=c("Institution", "BuildingId")) %>% 
  group_by(ResidentId, test.Day) %>% filter(Day>=test.Day-6&Day<=test.Day-3)
data_activity_exp <- data_activity_exp %>% mutate(mean_activity=mean(mean_activity)) %>% summarise_all(first)
data_activity_exp$mean_activity %>% hist(breaks = 30)
data_activity_exp$mean_activity %>% summary()

data_activity_exp <- data_activity_exp %>% mutate(mean_activity_cut=cut(mean_activity, quantile(data_activity_exp$mean_activity,na.rm=T), include.lowest=T, right=F))
data_activity_exp$mean_activity_cut
data_activity_exp <- data_activity_exp %>% mutate(mean_activity_hour=mean_activity/60)

model <- clogit(case ~ recent_1mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + mean_activity_hour + 
                  strata(group), data=data_activity_exp)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + mean_activity_hour + 
                  strata(group), data=data_activity_exp)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + mean_activity_hour + 
                  strata(group), data=data_activity_exp)
mo6<-format_results(model)

data_activity_exp %>% filter(sum(median_activity==0)>=3) %>% ggplot(aes(mean_activity)) + geom_histogram()


model <- clogit(case ~ recent_1mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + 
                  mean_activity_hour + 
                  strata(group), data=data_activity_exp)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate +
                  mean_activity_hour + 
                  strata(group), data=data_activity_exp)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + 
                  mean_activity_hour + 
                  strata(group), data=data_activity_exp)
mo6<-format_results(model)

