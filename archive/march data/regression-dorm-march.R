# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)
library(lmtest)
library(sandwich)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_limitedrepeat_100125.csv")
data2 <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_march.csv")

data <- data %>% select(names(data)[names(data)%in%names(data2)])
data <- data %>% rbind(data2%>% select(names(data2)[names(data2)%in%names(data)]))
data <- data %>% mutate(InstitutionBuildingID=paste0(Institution, "+", BuildingId))

data <- data %>% mutate(any_vacc_cut = cut(any_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(boosted_cut = cut(boosted, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1mo_vacc_cut = cut(recent_1mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_2mo_vacc_cut = cut(recent_2mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut = cut(recent_3mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_4mo_vacc_cut = cut(recent_4mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_5mo_vacc_cut = cut(recent_5mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut = cut(recent_6mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_7mo_vacc_cut = cut(recent_7mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_8mo_vacc_cut = cut(recent_8mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_9mo_vacc_cut = cut(recent_9mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_10mo_vacc_cut = cut(recent_10mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_11mo_vacc_cut = cut(recent_11mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1yr_vacc_cut = cut(recent_1yr_vacc, seq(0,1,.25),right = F, include.lowest = T))

data <- data %>% mutate(any_flu_cut = cut(any_flu, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recentflu_1mo_vacc_cut = cut(recentflu_1mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recentflu_3mo_vacc_cut = cut(recentflu_3mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recentflu_6mo_vacc_cut = cut(recentflu_6mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recentflu_1yr_vacc_cut = cut(recentflu_1yr_vacc, seq(0,1,.25),right = F, include.lowest = T))

# data <- data %>% mutate(mean_time_inf=if_else(prop_prior_inf==0, 2000, mean_time_inf))
data <- data %>% mutate(mean_time_month = mean_time_inf/30.4)
data <- data %>% mutate(variant=case_when(test.Day<"2021-06-01"~"alpha",
                                          test.Day<"2021-12-15"~"delta",
                                          T~"omicron"))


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




# variant era
model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="alpha"))
moa<-format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="delta"))
mod<-format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"))
moo<-format_results(model)

cond1mo_results <- rbind(moa%>%mutate(variant="alpha"), 
                         mod%>%mutate(variant="delta"), 
                         moo%>%mutate(variant="omicron")) %>% mutate(analysis="1 month")


model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="alpha"))
moa<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="delta"))
mod<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"))
moo<-format_results(model)

cond3mo_results <- rbind(moa%>%mutate(variant="alpha"), 
                         mod%>%mutate(variant="delta"), 
                         moo%>%mutate(variant="omicron")) %>% mutate(analysis="3 month")


model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="alpha"|variant=="delta"))
moa<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="delta"))
mod<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"))
moo<-format_results(model)

cond6mo_results <- rbind(moa%>%mutate(variant="alpha"), 
                         mod%>%mutate(variant="delta"), 
                         moo%>%mutate(variant="omicron")) %>% mutate(analysis="6 month")


cond_results <- rbind(cond1mo_results, cond3mo_results, cond6mo_results)
cond_results %>% write_csv(here::here("results/dorm/variant_analysis.csv"))




model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant!="omicron"))
format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-01"))
format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-01"))
format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-01"&test.Day<"2022-09-01"))
format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-09-01"))
format_results(model)


data$test.Day%>%hist(breaks=30)


