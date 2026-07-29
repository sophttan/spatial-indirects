# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)
library(lmtest)
library(sandwich)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_7day_limitedrepeat.csv")
data <- data %>% mutate(InstitutionBuildingID=paste0(Institution, "+", BuildingId))

data <- data %>% mutate(any_vacc_cut = cut(any_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(boosted_cut = cut(boosted, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1mo_vacc_cut = cut(recent_1mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut = cut(recent_3mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut = cut(recent_6mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1yr_vacc_cut = cut(recent_1yr_vacc, seq(0,1,.25),right = F, include.lowest = T))


data <- data %>% mutate(recent_1mo_vacc_cut_fix = cut(recent_1mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_2mo_vacc_cut_fix = cut(recent_2mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut_fix = cut(recent_3mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_4mo_vacc_cut_fix = cut(recent_4mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_5mo_vacc_cut_fix = cut(recent_5mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut_fix = cut(recent_6mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_5mo_vacc_cut = cut(recent_5mo_vacc, seq(0,1,.25),right = F, include.lowest = T))



# function to clean results 
format_results <- function(model) {
  res <- (exp(coef(model))%>%cbind(exp(confint(model))) %>% as.data.frame())
  
  res <- res %>% mutate(x=rownames(res))
  names(res) <- c("point", "lb", "ub", "x")
  
  res %>% select(x, point, lb, ub)
}


data <- data %>% mutate(mean_time=if_else(prop_prior_inf==0, 2000, mean_time))
data <- data %>% mutate(mean_time_month = mean_time/30.4)
data <- data %>% mutate(variant=case_when(test.Day<"2021-06-01"~"alpha",
                                          test.Day<"2021-12-15"~"delta",
                                          T~"omicron"))

# fit <- mgcv::gam(formula = case ~ s(recent_1mo_vacc, bs="cr") + 
#                    n_mean + prop_prior_inf + mean_time_month +  prop_recent_inc + 
#                    dose.roommate.adjusted + has.prior.inf.roommate + 
#                    num_dose_adjusted + has.prior.inf + 
#                    age + age.roommate + risk + risk.roommate +
#                    factor(variant) + 
#                    factor(level) + factor(building_level) + 
#                    factor(InstitutionBuildingID) + factor(housing_label),family="binomial",data=data)
# plot(fit, trans=plogis, rug=T, se = T, 
#      xlab="Proportion of building with\nvaccination in last 1 month",
#      ylab="Risk of SARS-CoV-2 infection")
# 
# fit <- mgcv::gam(formula = case ~ s(recent_3mo_vacc, bs="cr") + 
#                    n_mean + prop_prior_inf + mean_time_month +  prop_recent_inc + 
#                    dose.roommate.adjusted + has.prior.inf.roommate + 
#                    num_dose_adjusted + has.prior.inf + 
#                    age + age.roommate + risk + risk.roommate + 
#                    factor(variant) + 
#                    factor(level) + factor(building_level) + 
#                    factor(InstitutionBuildingID) + factor(housing_label),family="binomial",data=data)
# plot(fit, trans=plogis, rug=T, se = T, 
#      xlab="Proportion of building with\nvaccination in last 3 months",
#      ylab="Risk of SARS-CoV-2 infection")
# 
# fit <- mgcv::gam(formula = case ~ s(recent_6mo_vacc, bs="cr") + 
#                    n_mean + prop_prior_inf + mean_time_month +  prop_recent_inc + 
#                    dose.roommate.adjusted + has.prior.inf.roommate + 
#                    num_dose_adjusted + has.prior.inf + 
#                    age + age.roommate + risk + risk.roommate + 
#                    factor(variant) + 
#                    factor(level) + factor(building_level) + 
#                    factor(InstitutionBuildingID) + factor(housing_label),family="binomial",data=data)
# plot(fit, trans=plogis, rug=T, se = T, 
#      xlab="Proportion of building with\nvaccination in last 6 months",
#      ylab="Risk of SARS-CoV-2 infection")

fit <- glm(formula = case ~ recent_1mo_vacc_cut_fix + n_mean + prop_prior_inf + 
             mean_time_month + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(housing_label) + factor(level) + factor(building_level) + factor(Institution),family="binomial",data=data)
uncondmo1_nose <- format_results(fit)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$InstitutionBuildingID))
uncondmo1<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_3mo_vacc_cut_fix + n_mean + prop_prior_inf +
             mean_time_month + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(housing_label) + factor(level) + factor(building_level),family="binomial",data=data)
uncondmo3_nose <- format_results(fit)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$InstitutionBuildingID))
uncondmo3<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_6mo_vacc_cut + n_mean + prop_prior_inf + 
             mean_time_month + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(housing_label) + factor(level) + factor(building_level),family="binomial",data=data)
uncondmo6_nose <- format_results(fit)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$InstitutionBuildingID))
uncondmo6<-format_results(coef_binary_robust)


model <- clogit(case ~ recent_1mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo1<-format_results(model)
mo1<-mo1%>%mutate(n=c((data$recent_1mo_vacc_cut_fix%>%table())[2:3],rep(NA,8)))

model <- clogit(case ~ recent_3mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo3<-format_results(model)
mo3<-mo3%>%mutate(n=c((data$recent_3mo_vacc_cut_fix%>%table())[2:3],rep(NA,8)))

model <- clogit(case ~ recent_6mo_vacc_cut + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo6<-format_results(model)
mo6<-mo6%>%mutate(n=c((data$recent_6mo_vacc_cut%>%table())[2:4],rep(NA,8)))


rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/30daywindow_casecontrol_conditional.csv"))

rownames(uncondmo1)<-NULL
rownames(uncondmo3)<-NULL
rownames(uncondmo6)<-NULL
uncond_results <- rbind(uncondmo1%>%mutate(analysis="1 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo3%>%mutate(analysis="3 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo6%>%mutate(analysis="6 month")%>%filter(!grepl("Institution",x)))
uncond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_unconditional.csv"))

rownames(uncondmo1_nose)<-NULL
rownames(uncondmo3_nose)<-NULL
rownames(uncondmo6_nose)<-NULL
uncond_results <- rbind(uncondmo1_nose%>%mutate(analysis="1 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo3_nose%>%mutate(analysis="3 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo6_nose%>%mutate(analysis="6 month")%>%filter(!grepl("Institution",x)))
uncond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_unconditional_norobust.csv"))

model <- clogit(case ~ recent_1mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo6<-format_results(model)

rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_continuous.csv"))


# model <- clogit(case ~ recent_1mo_vacc_cut_fix + 
#                   prop_prior_inf + mean_time + n_mean + 
#                   prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
# mo1<-format_results(model)
# 
# model <- clogit(case ~ recent_3mo_vacc_cut_fix + 
#                   prop_prior_inf + mean_time + n_mean + 
#                   prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
# mo3<-format_results(model)
# 
# model <- clogit(case ~ recent_6mo_vacc_cut_fix + 
#                   prop_prior_inf + mean_time + n_mean + 
#                   prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
# mo6<-format_results(model)
# 
# cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
#                       mo3%>%mutate(analysis="3 month"), 
#                       mo6%>%mutate(analysis="6 month"))
# cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_newbin.csv"))


data <- data %>% mutate(activity=if_else(ActivityMinutes<75, "low", "high") %>% factor(levels = c("low","high")))

# activity subset logistic regression models
low_model <- clogit(case ~ recent_1mo_vacc_cut_fix +  
                      prop_prior_inf + mean_time_month + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity_building=="low"))
high_model <- clogit(case ~ recent_1mo_vacc_cut_fix+ 
                       prop_prior_inf + mean_time_month + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity_building=="high"))
mo1_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_3mo_vacc_cut_fix+  
                      prop_prior_inf + mean_time_month + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity_building=="low"))
high_model <- clogit(case ~ recent_3mo_vacc_cut_fix+ 
                       prop_prior_inf + mean_time_month + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity_building=="high"))
mo3_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_6mo_vacc_cut+ 
                      prop_prior_inf + mean_time_month + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity_building=="low"))
high_model <- clogit(case ~ recent_6mo_vacc_cut+ 
                       prop_prior_inf + mean_time_month + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity_building=="high"))
mo6_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

rownames(mo1_activity)<-NULL
rownames(mo3_activity)<-NULL
rownames(mo6_activity)<-NULL
cond_results <- rbind(mo1_activity%>%mutate(analysis="1 month"), 
                      mo3_activity%>%mutate(analysis="3 month"), 
                      mo6_activity%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_buildingactivity.csv"))


# activity subset logistic regression models
low_model <- clogit(case ~ recent_1mo_vacc_cut_fix +  
                      prop_prior_inf + mean_time_month + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_1mo_vacc_cut_fix+ 
                       prop_prior_inf + mean_time_month + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="high"))
mo1_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_3mo_vacc_cut_fix+  
                      prop_prior_inf + mean_time_month + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_3mo_vacc_cut_fix+ 
                       prop_prior_inf + mean_time_month + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="high"))
mo3_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_6mo_vacc_cut+ 
                      prop_prior_inf + mean_time_month + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                    data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_6mo_vacc_cut+ 
                       prop_prior_inf + mean_time_month + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                     data=data%>%filter(activity=="high"))
mo6_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

rownames(mo1_activity)<-NULL
rownames(mo3_activity)<-NULL
rownames(mo6_activity)<-NULL
cond_results <- rbind(mo1_activity%>%mutate(analysis="1 month"), 
                      mo3_activity%>%mutate(analysis="3 month"), 
                      mo6_activity%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_activity.csv"))


fit <- glm(formula = case ~ recent_1mo_vacc_cut_fix + n_mean + prop_prior_inf + mean_time_month + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data%>%filter(activity_building=="low"))
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = (data%>%filter(activity_building=="low"))$InstitutionBuildingID))
uncondmo1_low<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_1mo_vacc_cut_fix + n_mean + prop_prior_inf + mean_time_month + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data%>%filter(activity_building=="high"))
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = (data%>%filter(activity_building=="high"))$InstitutionBuildingID))
uncondmo1_high<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_3mo_vacc_cut_fix + n_mean + prop_prior_inf + mean_time_month + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data%>%filter(activity_building=="low"))
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = (data%>%filter(activity_building=="low"))$InstitutionBuildingID))
uncondmo3_low<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_3mo_vacc_cut_fix + n_mean + prop_prior_inf + mean_time_month + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data%>%filter(activity_building=="high"))
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = (data%>%filter(activity_building=="high"))$InstitutionBuildingID))
uncondmo3_high<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_6mo_vacc_cut + n_mean + prop_prior_inf + mean_time_month + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data%>%filter(activity_building=="low"))
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = (data%>%filter(activity_building=="low"))$InstitutionBuildingID))
uncondmo6_low<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_6mo_vacc_cut + n_mean + prop_prior_inf + mean_time_month + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data%>%filter(activity_building=="high"))
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = (data%>%filter(activity_building=="high"))$InstitutionBuildingID))
uncondmo6_high<-format_results(coef_binary_robust)

mo1_activity <- uncondmo1_low%>%mutate(sub="low") %>% rbind(uncondmo1_high%>%mutate(sub="high")) %>% mutate(analysis="1 month")
mo3_activity <- uncondmo3_low%>%mutate(sub="low") %>% rbind(uncondmo3_high%>%mutate(sub="high")) %>% mutate(analysis="3 month")
mo6_activity <- uncondmo6_low%>%mutate(sub="low") %>% rbind(uncondmo6_high%>%mutate(sub="high")) %>% mutate(analysis="6 month")

rownames(mo1_activity)<-NULL
rownames(mo3_activity)<-NULL
rownames(mo6_activity)<-NULL

rbind(mo1_activity, mo3_activity, mo6_activity) %>% filter(grepl("vacc",x))

activity <- read_csv("D:/CCHCS_premium/st/indirects/spatial/activity_full.csv")
data <- data %>% mutate(row_label=1:n(), min_Day=test.Day-6, max_Day=test.Day-3) %>% 
  rowwise() %>%
  slice(rep(1, 4)) %>%
  group_by(row_label) %>%
  mutate(exp_date = seq(min_Day[1], max_Day[1], by = "days")) %>%
  ungroup() %>%
  select(-row_label) 
data <- data %>% rename(ActivityMinutes.building=ActivityMinutes) %>%
  left_join(activity, by=c("ResidentId", "exp_date"="Day")) %>%
  replace_na(list(ActivityMinutes=0))%>%
  group_by(ResidentId, test.Day) %>% 
  mutate(ActivityMinutes=mean(ActivityMinutes)) %>%
  summarise_all(first)
data <- data %>% mutate(activity=if_else(ActivityMinutes<75, "low", "high") %>% factor(levels = c("low","high")))



# flu logistic regression models
data <- data %>% mutate(recentflu_1yr_vacc_cut = cut(recentflu_1yr_vacc, seq(0,1,.25),right = F, include.lowest = T))

model <- clogit(case ~ recent_1mo_vacc_cut_fix + last_season_flu +
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut_fix + last_season_flu + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut + last_season_flu + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo6<-format_results(model)

rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_seasonflu.csv"))


# flu with no covid exposure
model <- clogit(case ~ last_season_flu +
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo1<-format_results(model)

rownames(mo1)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_seasonflu_nocovid.csv"))



fit <- glm(formula = case ~ recent_1mo_vacc_cut,family="binomial",data=data)
uncondmo1<-format_results(fit)

fit <- glm(formula = case ~ recent_3mo_vacc_cut,family="binomial",data=data)
uncondmo3<-format_results(fit)

fit <- glm(formula = case ~ recent_6mo_vacc_cut,family="binomial",data=data)
uncondmo6<-format_results(fit)

rbind(uncondmo1, uncondmo3, uncondmo6) %>% filter(x!="(Intercept)")


data <- data %>% mutate(time_since_vacc_month=time_since_vacc/30.4,
                        time_since_inf_month=time_since_inf/30.4,
                        time_since_vacc_month.roommate=time_since_vacc.roommate/30.4,
                        time_since_inf_month.roommate=time_since_inf.roommate/30.4)
data <- data %>% mutate(time_since_vacc_month=if_else(num_dose_adjusted==0, 2000/30.4, time_since_vacc_month),
                        time_since_inf_month=if_else(has.prior.inf==0, 2000/30.4, time_since_inf_month),
                        time_since_vacc_month.roommate=if_else(dose.roommate.adjusted==0, 2000/30.4, time_since_vacc_month.roommate),
                        time_since_inf_month.roommate=if_else(has.prior.inf.roommate==0, 2000/30.4, time_since_inf_month.roommate))

model <- clogit(case ~ recent_1mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + 
                  time_since_vacc_month + time_since_vacc_month.roommate +
                  time_since_inf_month + time_since_inf_month.roommate + strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + 
                  time_since_vacc_month + time_since_vacc_month.roommate +
                  time_since_inf_month + time_since_inf_month.roommate + strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + 
                  time_since_vacc_month + time_since_vacc_month.roommate +
                  time_since_inf_month + time_since_inf_month.roommate + strata(group), data=data)
mo6<-format_results(model)

rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_continuous.csv"))



# buidling infection
model <- clogit(case ~ recent_1mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data %>% filter(has_current_inf.coresident<=2))
mo11<-format_results(model)

model <- clogit(case ~ recent_1mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data %>% filter(has_current_inf.coresident>2))
mo12<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data %>% filter(has_current_inf.coresident<=2))
mo31<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data %>% filter(has_current_inf.coresident>2))
mo32<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data %>% filter(has_current_inf.coresident<=2))
mo61<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data %>% filter(has_current_inf.coresident>2))
mo62<-format_results(model)

rownames(mo11)<-NULL
rownames(mo31)<-NULL
rownames(mo61)<-NULL
rownames(mo12)<-NULL
rownames(mo32)<-NULL
rownames(mo62)<-NULL
cond_results <- rbind(mo11%>%mutate(analysis="1 month noinf"), 
                      mo12%>%mutate(analysis="1 month inf"),
                      mo31%>%mutate(analysis="3 month noinf"), 
                      mo32%>%mutate(analysis="3 month inf"), 
                      mo61%>%mutate(analysis="6 month noinf"),
                      mo62%>%mutate(analysis="6 month inf"))




model <- clogit(case ~ recent_1mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="alpha"))
moa<-format_results(model)

model <- clogit(case ~ recent_1mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="delta"))
mod<-format_results(model)

model <- clogit(case ~ recent_1mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="omicron"))
moo<-format_results(model)

cond1mo_results <- rbind(moa%>%mutate(variant="alpha"), 
                         mod%>%mutate(variant="delta"), 
                         moo%>%mutate(variant="omicron")) %>% mutate(analysis="1 month")


model <- clogit(case ~ recent_3mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="alpha"))
moa<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="delta"))
mod<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="omicron"))
moo<-format_results(model)

cond3mo_results <- rbind(moa%>%mutate(variant="alpha"), 
                         mod%>%mutate(variant="delta"), 
                         moo%>%mutate(variant="omicron")) %>% mutate(analysis="3 month")

model <- clogit(case ~ recent_6mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="alpha"))
moa<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="delta"))
mod<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="omicron"))
moo<-format_results(model)

cond6mo_results <- rbind(moa%>%mutate(variant="alpha"), 
                         mod%>%mutate(variant="delta"), 
                         moo%>%mutate(variant="omicron")) %>% mutate(analysis="6 month")

cond_results <- rbind(cond1mo_results, cond3mo_results, cond6mo_results)
cond_results %>% write_csv(here::here("results/building/variant_analysis.csv"))

model <- clogit(case ~ recent_1mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="omicron"&test.Day>="2022-10-01"))
mo2<-format_results(model)

model <- clogit(case ~ recent_1mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time_month + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), 
                data=data%>%filter(variant=="omicron"&test.Day<"2022-10-01"))
mo1<-format_results(model)

results <- rbind(mo1%>%mutate(analysis="ancestral"), 
                         mo2%>%mutate(analysis="bivalent")) 

results %>% write_csv(here::here("results/building/variant_analysis_bivalent.csv"))
results <-results %>% filter(grepl("vacc",x)) %>% select(x,point,lb,ub,analysis)
results <- results%>% mutate(point=(1-point)*100, 
                      lb=(1-lb)*100, 
                      ub=(1-ub)*100) 
results %>% select(x, point, ub, lb, analysis)
