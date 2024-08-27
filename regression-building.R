# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building_currentinf_withexposure082624.csv")
data <- data %>% group_by(group) %>% filter(any(test.Day>="2022-03-01")) %>% ungroup()
data <- data %>% mutate(mean_inf_3month_cut = cut(mean_inf_3month, seq(0,100,25),right = F, include.lowest = T))
data <- data %>% mutate(mean_inf_6month_cut = cut(mean_inf_6month,  seq(0,100,25),right = F, include.lowest = T))

data <- data %>% mutate(mean_vacc_1month_cut = cut(mean_vacc_1month, seq(0,100,25),right = F, include.lowest = T))
data <- data %>% mutate(mean_vacc_3month_cut = cut(mean_vacc_3month, quantile(mean_vacc_3month, na.rm=T),right = F, include.lowest = T))
data <- data %>% mutate(mean_vacc_6month_cut = cut(mean_vacc_6month, quantile(mean_vacc_6month, na.rm=T),right = F, include.lowest = T))

data <- data %>% mutate(mean_infvacc_3month_cut = cut(mean_infvacc_3month, quantile(mean_infvacc_3month, na.rm=T),right = F, include.lowest = T))
data <- data %>% mutate(mean_infvacc_6month_cut = cut(mean_infvacc_6month, quantile(mean_infvacc_6month, na.rm=T),right = F, include.lowest = T))

data <- data %>% mutate(mean_protection_cut = cut(mean_protection, quantile(mean_protection, na.rm=T),right = F, include.lowest = T))

inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15") %>%
  select(ResidentId, Day) %>% rename(new.inf.roommate=Day)
data <- data %>% left_join(inf, by=c("Roommate"="ResidentId")) %>%
  group_by(group, id) %>%
  mutate(current.inf=new.inf.roommate-test.Day>=-14&new.inf.roommate-test.Day<=4) %>%
  mutate(new.inf.roommate=if_else(is.na(current.inf)|current.inf==F, NA, new.inf.roommate)) %>%
  arrange(group, id, new.inf.roommate) %>% summarise_all(first)

data <- data %>%
  mutate(current.inf=if_else(is.na(current.inf), F, current.inf))

data %>% group_by(case) %>% summarise(current.inf=mean(current.inf))

# TO FILL IN
# change to reflect analysis being run (results folder name)
analysis <- "main"
# uncomment if adjusting for time since infection and time since vaccine in case/control
# data <- data %>% replace_na(list(time_since_inf=1000, time_since_vacc=1000))


# function to clean results 
format_results <- function(model) {
  res <- (exp(coef(model))%>%cbind(exp(confint(model))) %>% as.data.frame())
  
  res <- res %>% mutate(x=rownames(res))
  names(res) <- c("point", "lb", "ub", "x")
  
  res %>% select(x, point, lb, ub)
}


# main model - binary vaccine and binary infection status
model <- clogit(case ~ mean_protection + 
                  current.inf + age + risk + 
                  age.roommate + risk.roommate +
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))


model <- clogit(case ~ mean_protection_cut + 
                  current.inf + 
                  age + risk + 
                  age.roommate + risk.roommate +
                  n_mean + 
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))


model <- clogit(case ~ mean_vacc_1month_cut + 
                  current.inf + age + risk + 
                  age.roommate + risk.roommate +
                  strata(group), data=data)
format_results(model)

model <- clogit(case ~ mean_vacc_3month_cut + 
                  current.inf + age + risk + 
                  age.roommate + risk.roommate +
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))

model <- clogit(case ~ mean_vacc_6month_cut + 
                  age + risk + 
                  age.roommate + risk.roommate +
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))


model <- clogit(case ~ mean_inf_3month_cut + 
                  current.inf + age + risk + 
                  age.roommate + risk.roommate +
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))

model <- clogit(case ~ mean_inf_6month_cut + 
                  current.inf + age + risk + 
                  age.roommate + risk.roommate +
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))


model <- clogit(case ~ mean_infvacc_3month_cut + 
                  age + risk +                   
                  age.roommate + risk.roommate +
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))

model <- clogit(case ~ mean_infvacc_6month_cut + 
                  age + risk + 
                  age.roommate + risk.roommate +
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))
