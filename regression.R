# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building_withexposure.csv")
data <- data %>% mutate(mean_vacc_3month_cut = cut(mean_vacc_3month, quantile(mean_vacc_3month, na.rm=T),right = F, include.lowest = T))
data <- data %>% mutate(mean_vacc_6month_cut = cut(mean_vacc_6month, quantile(mean_vacc_6month, na.rm=T),right = F, include.lowest = T))

data <- data %>% mutate(mean_infvacc_3month_cut = cut(mean_infvacc_3month, quantile(mean_infvacc_3month, na.rm=T),right = F, include.lowest = T))
data <- data %>% mutate(mean_infvacc_6month_cut = cut(mean_infvacc_6month, quantile(mean_infvacc_6month, na.rm=T),right = F, include.lowest = T))

data <- data %>% mutate(mean_protection_cut = cut(mean_protection, quantile(mean_protection, na.rm=T),right = F, include.lowest = T))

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
                  age + risk + # commented if running analysis with no adjustments for additional covariates
                  # time_since_inf + time_since_vacc + # commented unless running analysis with adjustment for time since vacc and/or inf of case/control
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))


model <- clogit(case ~ mean_protection_cut + 
                  age + risk + # commented if running analysis with no adjustments for additional covariates
                  # time_since_inf + time_since_vacc + # commented unless running analysis with adjustment for time since vacc and/or inf of case/control
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))


model <- clogit(case ~ mean_vacc_3month_cut + 
                  age + risk + # commented if running analysis with no adjustments for additional covariates
                  # time_since_inf + time_since_vacc + # commented unless running analysis with adjustment for time since vacc and/or inf of case/control
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))

model <- clogit(case ~ mean_vacc_6month_cut + 
                  age + risk + # commented if running analysis with no adjustments for additional covariates
                  # time_since_inf + time_since_vacc + # commented unless running analysis with adjustment for time since vacc and/or inf of case/control
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))


model <- clogit(case ~ mean_infvacc_3month_cut + 
                  age + risk + # commented if running analysis with no adjustments for additional covariates
                  # time_since_inf + time_since_vacc + # commented unless running analysis with adjustment for time since vacc and/or inf of case/control
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))

model <- clogit(case ~ mean_infvacc_6month_cut + 
                  age + risk + # commented if running analysis with no adjustments for additional covariates
                  # time_since_inf + time_since_vacc + # commented unless running analysis with adjustment for time since vacc and/or inf of case/control
                  strata(group), data=data)
format_results(model)
write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))
