# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)
library(lmtest)
library(sandwich)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_limitedrepeat_100125.csv")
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

data <- data %>% mutate(mean_time_inf=if_else(prop_prior_inf==0, 2000, mean_time_inf))
data <- data %>% mutate(mean_time_month = mean_time_inf/30.4)
data <- data %>% mutate(variant=case_when(test.Day<"2021-06-01"~"alpha",
                                          test.Day<"2021-12-15"~"delta",
                                          T~"omicron"))


data <- data %>% mutate(activity=if_else(ActivityMinutes==0, "low", "high") %>% factor(levels = c("low","high")))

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


fit <- mgcv::gam(formula = case ~ s(recent_1mo_vacc) + prop_prior_inf + mean_time_inf + 
                   n + inc_late + 
                   num_dose_adjusted + has.prior.inf + 
                   age + risk + factor(variant) + 
                   factor(InstitutionBuildingID) + factor(level),family="binomial",data=data)
plot(fit, trans=plogis, rug=T, se = T,
     xlab="Proportion of building with\nvaccination in last 1 month",
     ylab="Approximate risk of\nSARS-CoV-2 infection")

fit <- mgcv::gam(formula = case ~ s(recent_3mo_vacc) + prop_prior_inf + mean_time_inf + 
                   n + inc_late + 
                   num_dose_adjusted + has.prior.inf + 
                   age + risk + factor(variant) + 
                   factor(InstitutionBuildingID) + factor(level),family="binomial",data=data)
b<- plot(fit, trans=plogis, rug=T, se = T, 
     xlab="Proportion of building with\nvaccination in last 3 months",
     ylab="Approximate risk of\nSARS-CoV-2 infection")

fit <- mgcv::gam(formula = case ~ s(recent_6mo_vacc) + prop_prior_inf + mean_time_inf + 
                   n + inc_late + 
                   num_dose_adjusted + has.prior.inf + 
                   age + risk + factor(variant) + 
                   factor(InstitutionBuildingID) + factor(level),family="binomial",data=data)
c<-plot(fit, trans=plogis, rug=T, se = T, 
     xlab="Proportion of building with\nvaccination in last 6 months",
     ylab="Approximate risk of\nSARS-CoV-2 infection")

library(cowplot)
a/b/c

# glm models
fit <- glm(formula = case ~ recent_1mo_vacc_cut  + prop_prior_inf + mean_time_inf + 
             n + inc_late + 
             num_dose_adjusted + has.prior.inf + 
             age + risk + factor(variant) +
             factor(InstitutionBuildingID) + factor(level),family="binomial",data=data)
uncondmo1_nose <- format_results(fit)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$RoomId))
uncondmo1<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_3mo_vacc_cut + prop_prior_inf + mean_time_month + 
             n + inc_late + 
             num_dose_adjusted + has.prior.inf + 
             age + risk + factor(variant) +
             factor(InstitutionBuildingID) + factor(level),family="binomial",data)
uncondmo3_nose <- format_results(fit)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$RoomId))
uncondmo3<-format_results(coef_binary_robust)

fit <- glm(formula = case ~ recent_6mo_vacc_cut + prop_prior_inf + mean_time_month + 
             n + inc_late + 
             num_dose_adjusted + has.prior.inf + 
             age + risk + factor(variant) +
             factor(InstitutionBuildingID),family="binomial",data=data)
uncondmo6_nose <- format_results(fit)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$RoomId))
uncondmo6<-format_results(coef_binary_robust)
format_results(coef_binary_robust)[2:7,]
format_results(coef_binary_robust)%>%tail()


# conditional logistic regression models
model <- clogit(case ~ recent_1mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)
mo1<-mo1%>%mutate(n=c((data$recent_1mo_vacc_cut%>%table())[2:4],rep(NA,6)))

model <- clogit(case ~ recent_3mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo3<-format_results(model)
mo3<-mo3%>%mutate(n=c((data$recent_3mo_vacc_cut%>%table())[2:4],rep(NA,6)))

model <- clogit(case ~ recent_6mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo6<-format_results(model)
mo6<-mo6%>%mutate(n=c((data$recent_6mo_vacc_cut%>%table())[2:4],rep(NA,6)))


rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_6-9day.csv"))

rownames(uncondmo1)<-NULL
rownames(uncondmo3)<-NULL
rownames(uncondmo6)<-NULL
uncond_results <- rbind(uncondmo1%>%mutate(analysis="1 month")%>%filter(!grepl("Institution",x)), 
                      uncondmo3%>%mutate(analysis="3 month")%>%filter(!grepl("Institution",x)), 
                      uncondmo6%>%mutate(analysis="6 month")%>%filter(!grepl("Institution",x)))
uncond_results %>% write_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_unconditional.csv"))


rownames(uncondmo1_nose)<-NULL
rownames(uncondmo3_nose)<-NULL
rownames(uncondmo6_nose)<-NULL
uncond_results <- rbind(uncondmo1_nose%>%mutate(analysis="1 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo3_nose%>%mutate(analysis="3 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo6_nose%>%mutate(analysis="6 month")%>%filter(!grepl("Institution",x)))
uncond_results %>% write_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_unconditional_norobust.csv"))


# conditional logistic regression models
model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo6<-format_results(model)


rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_continuous.csv"))


# activity logistic regression models
model <- clogit(case ~ recent_1mo_vacc_cut*ActivityMinutes + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data%>%mutate(ActivityHours=ActivityMinutes/60))
format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut*ActivityMinutes + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut*ActivityMinutes + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
format_results(model)


# activity subset logistic regression models
low_model <- clogit(case ~ recent_1mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_1mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data%>%filter(activity=="high"))
mo1_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_3mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                      n + inc_late + 
                      age + risk + 
                      strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_3mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                       n + inc_late + 
                       age + risk + 
                       strata(group), data=data%>%filter(activity=="high"))
mo3_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_6mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                      n + inc_late + 
                      age + risk + 
                      strata(group), data=data%>%filter(activity=="low"))
high_model <- clogit(case ~ recent_6mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                       n + inc_late + 
                       age + risk + 
                       strata(group), data=data%>%filter(activity=="high"))
mo6_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

rownames(mo1_activity)<-NULL
rownames(mo3_activity)<-NULL
rownames(mo6_activity)<-NULL
cond_results <- rbind(mo1_activity%>%mutate(analysis="1 month"), 
                      mo3_activity%>%mutate(analysis="3 month"), 
                      mo6_activity%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_activity_fulltest.csv"))



# conditional logistic regression models
model <- clogit(case ~ recent_1mo_vacc_cut + last_season_flu +  prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut + last_season_flu + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut + last_season_flu + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo6<-format_results(model)

rownames(mo1)<-NULL
rownames(mo3)<-NULL
rownames(mo6)<-NULL
cond_results <- rbind(mo1%>%mutate(analysis="1 month"), 
                      mo3%>%mutate(analysis="3 month"), 
                      mo6%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_seasonflu.csv"))

model <- clogit(case ~ recentflu_1yr_vacc +  prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)
mo1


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
                  strata(group), data=data %>% filter(variant=="alpha"))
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
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-01"))
format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-01"&test.Day<"2022-09-01"))
format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-10-01"))
format_results(model)
