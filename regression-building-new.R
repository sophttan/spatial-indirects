# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)
library(lmtest)
library(sandwich)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_dorm_withexposure120224.csv")
data <- data %>% mutate(InstitutionBuildingID=paste0(Institution, "+", BuildingId))

data <- data %>% mutate(any_vacc_cut = cut(any_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(boosted_cut = cut(boosted, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1mo_vacc_cut = cut(recent_1mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut = cut(recent_3mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut = cut(recent_6mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1yr_vacc_cut = cut(recent_1yr_vacc, seq(0,1,.25),right = F, include.lowest = T))


data <- data %>% mutate(recent_1mo_vacc_cut_fix = cut(recent_1mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut_fix = cut(recent_3mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut_fix = cut(recent_6mo_vacc, c(0, .25, .5, 1),right = F, include.lowest = T))


# function to clean results 
format_results <- function(model) {
  res <- (exp(coef(model))%>%cbind(exp(confint(model))) %>% as.data.frame())
  
  res <- res %>% mutate(x=rownames(res))
  names(res) <- c("point", "lb", "ub", "x")
  
  res %>% select(x, point, lb, ub)
}


data <- data %>% mutate(mean_time=if_else(prop_prior_inf==0, 2000, mean_time))
data <- data %>% mutate(variant=case_when(test.Day<"2021-06-01"~"alpha",
                                          test.Day<"2021-12-15"~"delta",
                                          T~"omicron"))

fit <- mgcv::gam(formula = case ~ s(recent_1mo_vacc, bs="cr") + 
                   n_mean + prop_prior_inf + mean_time +  prop_recent_inc + 
                   dose.roommate.adjusted + has.prior.inf.roommate + 
                   num_dose_adjusted + has.prior.inf + 
                   age + age.roommate + risk + risk.roommate +
                   factor(variant) + 
                   factor(level) + factor(building_level) + 
                   factor(InstitutionBuildingID) + factor(housing_label),family="binomial",data=data)
plot(fit, trans=plogis, rug=T, se = T, 
     xlab="Proportion of building with\nvaccination in last 1 month",
     ylab="Risk of SARS-CoV-2 infection")

fit <- mgcv::gam(formula = case ~ s(recent_3mo_vacc, bs="cr") + 
                   n_mean + prop_prior_inf + mean_time +  prop_recent_inc + 
                   dose.roommate.adjusted + has.prior.inf.roommate + 
                   num_dose_adjusted + has.prior.inf + 
                   age + age.roommate + risk + risk.roommate + 
                   factor(variant) + 
                   factor(level) + factor(building_level) + 
                   factor(InstitutionBuildingID) + factor(housing_label),family="binomial",data=data)
plot(fit, trans=plogis, rug=T, se = T, 
     xlab="Proportion of building with\nvaccination in last 3 months",
     ylab="Risk of SARS-CoV-2 infection")

fit <- mgcv::gam(formula = case ~ s(recent_6mo_vacc, bs="cr") + 
                   n_mean + prop_prior_inf + mean_time +  prop_recent_inc + 
                   dose.roommate.adjusted + has.prior.inf.roommate + 
                   num_dose_adjusted + has.prior.inf + 
                   age + age.roommate + risk + risk.roommate + 
                   factor(variant) + 
                   factor(level) + factor(building_level) + 
                   factor(InstitutionBuildingID) + factor(housing_label),family="binomial",data=data%>%filter(activity=="high"))
plot(fit, trans=plogis, rug=T, se = T, 
     xlab="Proportion of building with\nvaccination in last 6 months",
     ylab="Risk of SARS-CoV-2 infection")

fit <- glm(formula = case ~ recent_1mo_vacc_cut_fix + n_mean + prop_prior_inf + mean_time + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$InstitutionBuildingID))
uncondmo1<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_3mo_vacc_cut_fix + n_mean + prop_prior_inf + mean_time + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$InstitutionBuildingID))
uncondmo3<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_6mo_vacc_cut + n_mean + prop_prior_inf + mean_time + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$InstitutionBuildingID))
uncondmo6<-format_results(coef_binary_robust)


model <- clogit(case ~ recent_1mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo1<-format_results(model)
mo1<-mo1%>%mutate(n=c((data$recent_1mo_vacc_cut_fix%>%table())[2:3],rep(NA,8)))

model <- clogit(case ~ recent_3mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo3<-format_results(model)
mo3<-mo3%>%mutate(n=c((data$recent_3mo_vacc_cut_fix%>%table())[2:3],rep(NA,8)))

model <- clogit(case ~ recent_6mo_vacc_cut + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo6<-format_results(model)
mo6<-mo6%>%mutate(n=c((data$recent_6mo_vacc_cut%>%table())[2:4],rep(NA,8)))


rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional.csv"))

rownames(uncondmo1)<-NULL
rownames(uncondmo3)<-NULL
rownames(uncondmo6)<-NULL
uncond_results <- rbind(uncondmo1%>%mutate(analysis="1 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo3%>%mutate(analysis="3 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo6%>%mutate(analysis="6 month")%>%filter(!grepl("Institution",x)))
uncond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_unconditional.csv"))


model <- clogit(case ~ recent_1mo_vacc + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo6<-format_results(model)



model <- clogit(case ~ recent_1mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut_fix + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo6<-format_results(model)

cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_newbin.csv"))


data <- data %>% mutate(activity=if_else(ActivityMinutes<75, "low", "high") %>% factor(levels = c("low","high")))

# activity subset logistic regression models
low_model <- clogit(case ~ recent_1mo_vacc_cut_fix +  
                      prop_prior_inf + mean_time + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_1mo_vacc_cut_fix+ 
                       prop_prior_inf + mean_time + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="high"))
mo1_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_3mo_vacc_cut_fix+  
                      prop_prior_inf + mean_time + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_3mo_vacc_cut_fix+ 
                       prop_prior_inf + mean_time + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="high"))
mo3_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_6mo_vacc_cut+ 
                      prop_prior_inf + mean_time + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_6mo_vacc_cut+ 
                       prop_prior_inf + mean_time + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="high"))
mo6_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

rownames(mo1_activity)<-NULL
rownames(mo3_activity)<-NULL
rownames(mo6_activity)<-NULL
cond_results <- rbind(mo1_activity%>%mutate(analysis="1 month"), 
                      mo3_activity%>%mutate(analysis="3 month"), 
                      mo6_activity%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_activity.csv"))


# activity subset logistic regression models
low_model <- clogit(case ~ recent_1mo_vacc +  
                      prop_prior_inf + mean_time + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_1mo_vacc+ 
                       prop_prior_inf + mean_time + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="high"))
mo1_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_3mo_vacc+  
                      prop_prior_inf + mean_time + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_3mo_vacc+ 
                       prop_prior_inf + mean_time + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="high"))
mo3_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_6mo_vacc+ 
                      prop_prior_inf + mean_time + n_mean + 
                      prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_6mo_vacc+ 
                       prop_prior_inf + mean_time + n_mean + 
                       prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data%>%filter(activity=="high"))
mo6_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))


fit <- glm(formula = case ~ recent_6mo_vacc_cut + n_mean + prop_prior_inf + mean_time + prop_recent_inc + 
             dose.roommate.adjusted + has.prior.inf.roommate + 
             num_dose_adjusted + has.prior.inf + 
             age + age.roommate + risk + risk.roommate + 
             factor(variant) + 
             factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
             factor(housing_label),family="binomial",data=data%>%filter(activity=="low"))
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster =( data%>%filter(activity=="low"))$InstitutionBuildingID))
uncondmo6<-format_results(coef_binary_robust)

rownames(mo1_activity)<-NULL
rownames(mo3_activity)<-NULL
rownames(mo6_activity)<-NULL
cond_results <- rbind(mo1_activity%>%mutate(analysis="1 month"), 
                      mo3_activity%>%mutate(analysis="3 month"), 
                      mo6_activity%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_activity.csv"))


data <- data %>% mutate(recentflu_1yr_vacc_cut = cut(recentflu_1yr_vacc, seq(0,1,.25),right = F, include.lowest = T))

# conditional logistic regression models
model <- clogit(case ~ recent_1mo_vacc_cut_fix + recentflu_1yr_vacc_cut +
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut_fix + recentflu_1yr_vacc_cut + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut + recentflu_1yr_vacc_cut + 
                  prop_prior_inf + mean_time + n_mean + 
                  prop_recent_inc + age + age.roommate + risk + risk.roommate + strata(group), data=data)
mo6<-format_results(model)

rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/building/7daywindow_casecontrol_conditional_flu.csv"))

