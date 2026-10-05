# Sophia Tan 9/16/26
# activity

library(tidyverse)
library(readr)
library(lubridate)
library(survival)
library(lmtest)
library(sandwich)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_may-092226.csv")

data2 <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_may-092526.csv")

activity <- read_delim("D:/CCHCS_premium/CDCR Data/May 26 2023 Data/Activity_20230526.csv",delim=";")
activity_filtered <- activity %>%
  filter(Day >= "2020-11-15") %>%
  filter(ResidentId %in% data$ResidentId) #| ResidentId %in% data2$ResidentId)
rm(activity)
gc()

data_activity <- data %>% left_join(activity_filtered %>% 
                                      select(ResidentId,Day,ActivityType,ActivityMinutes,PersonContactMinutes,PersonContacts), 
                                    by=c("ResidentId"))
data_activity_summary <- data_activity %>%
  group_by(ResidentId, test.Day) %>% 
  mutate(activity_avg=sum(ActivityMinutes[Day>=min_Day&Day<=max_Day],na.rm=T)/4) %>% 
  summarise_all(first)

data_activity_summary$activity_avg%>%hist()

data2_activity <- data2 %>% left_join(activity_filtered %>% 
                                      select(ResidentId,Day,ActivityType,ActivityMinutes,PersonContactMinutes,PersonContacts), 
                                    by=c("ResidentId"))
data2_activity_summary <- data2_activity %>%
  group_by(ResidentId, test.Day) %>% 
  mutate(activity_avg=sum(ActivityMinutes[Day>=min_Day&Day<=max_Day],na.rm=T)/4) %>% 
  summarise_all(first)


data2_activity_roommate <- data2_activity_summary %>% left_join(activity_filtered %>% 
                                        select(ResidentId,Day,ActivityType,ActivityMinutes,PersonContactMinutes,PersonContacts), 
                                      by=c("Roommate"="ResidentId"), suffix=c("",".roommate"))
data2_activity_summary_roommate <- data2_activity_roommate %>%
  group_by(ResidentId, test.Day, Roommate) %>% 
  mutate(activity_avg.roommate=sum(ActivityMinutes.roommate[Day.roommate>=min_Day&Day.roommate<=max_Day],na.rm=T)/4) %>% 
  summarise_all(first)

data2_activity_summary_roommate$activity_avg%>%hist()
data2_activity_summary_roommate$activity_avg.roommate%>%hist()



# Sophia Tan 3/4/24
# Plot descriptive data on match quality
library(patchwork)
require(ggplot2)
require(cowplot)
require(ggh4x)
require(RColorBrewer)

# summarise difference between cases and controls on covariates that were matched on
grouped <- data_activity_summary %>% group_by(group) %>% arrange(desc(case)) %>% 
  summarise(case=case, 
            activity_avg=activity_avg[1]-activity_avg) %>%
  filter(case!=1)

grouped2 <- data2_activity_summary_roommate %>% group_by(group) %>% arrange(desc(case)) %>% 
  summarise(case=case, 
            activity_avg=activity_avg[1]-activity_avg,
            activity_avg.roommate=activity_avg.roommate[1]-activity_avg.roommate) %>%
  filter(case!=1)


# plot within matched group differences
activity <- ggplot(grouped) + 
  geom_histogram(aes(activity_avg/60, y=..density..), binwidth = 1) + 
  scale_x_continuous("Difference between matched case and control", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(title="Match quality between cases and controls in dormitories",
       subtitle="Average daily activity (hours)") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

# plot within matched group differences
activity2a <- ggplot(grouped2) + 
  geom_histogram(aes(activity_avg.roommate/60, y=..density..), binwidth = 1) + 
  scale_x_continuous("Difference between roommates of matched cases and controls", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(title="Match quality between roommates in buildings",
       subtitle="Average daily activity (hours)") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

activity2b <- ggplot(grouped2) + 
  geom_histogram(aes(activity_avg/60, y=..density..), binwidth = 1) + 
  scale_x_continuous("Difference between matched case and control", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(title="Match quality between cases and controls in buildings",
       subtitle="Average daily activity (hours)") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

activity
activity2b/activity2a

ggplot(data_activity_summary, aes(group=level, x=level, y=activity_avg/60)) + geom_boxplot(aes())


# function to clean results 
format_results <- function(model) {
  res <- (exp(coef(model))%>%cbind(exp(confint(model))) %>% as.data.frame())
  
  res <- res %>% mutate(x=rownames(res))
  names(res) <- c("point", "lb", "ub", "x")
  
  res %>% select(x, point, lb, ub)
}


# run primary analysis adjusting for case/control and roommate activity
# dorm analysis
data <- data_activity_summary%>%mutate(activity_avg=activity_avg/60)

data <- data %>% mutate(InstitutionBuildingID=paste0(Institution, "+", BuildingId))
data <- data %>% mutate(recent_1mo_vacc_cut = cut(recent_1mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut = cut(recent_3mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut = cut(recent_6mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(mean_time_inf=if_else(prop_prior_inf==0, 2000, mean_time_inf))
data <- data %>% mutate(mean_time_month = mean_time_inf/30.4)
data <- data %>% mutate(variant=case_when(test.Day<"2021-06-01"~"alpha",
                                          test.Day<"2021-12-15"~"delta",
                                          T~"omicron"))

# conditional logistic regression models
model <- clogit(case ~ recent_1mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + activity_avg + 
                  strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + activity_avg + 
                  strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + activity_avg + 
                  strata(group), data=data)
mo6<-format_results(model)


rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results
cond_results %>% write_csv(here::here("results/may/dorm/activity_casecontrol_conditional.csv"))


# building analysis
data <- data2_activity_summary_roommate
data <- data%>%mutate(activity_avg=activity_avg/60, activity_avg.roommate=activity_avg.roommate/60)

data <- data %>% mutate(recent_1mo_vacc_cut = cut(recent_1mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut = cut(recent_3mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut = cut(recent_6mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1yr_vacc_cut = cut(recent_1yr_vacc, seq(0,1,.25),right = F, include.lowest = T))


data <- data %>% mutate(recent_1mo_vacc_cut_fix = cut(recent_1mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut_fix = cut(recent_3mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut_fix = cut(recent_6mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))

data <- data %>% mutate(mean_time=if_else(prop_prior_inf==0, 2000, mean_time))
data <- data %>% mutate(mean_time_month = mean_time/30.4)
data <- data %>% mutate(variant=case_when(test.Day<"2021-06-01"~"alpha",
                                          test.Day<"2021-12-15"~"delta",
                                          T~"omicron"))

model <- clogit(case ~ recent_1mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + activity_avg + activity_avg.roommate + strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + activity_avg + activity_avg.roommate + strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + activity_avg + activity_avg.roommate + strata(group), data=data)
mo6<-format_results(model)

rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results
cond_results %>% write_csv(here::here("results/may/building/activity_casecontrol_conditional.csv"))

