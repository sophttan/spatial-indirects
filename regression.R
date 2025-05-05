# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_dorm_withexposure120224.csv")
data <- data %>% mutate(InstitutionBuildingID=paste0(Institution, "+", BuildingId))
data <- data %>% mutate(recent_6mo_vacc_cut = cut(recent_6mo_vacc, c(0, 0.2,0.8, 1),right = F, include.lowest = T))

data <- data %>% mutate(any_vacc_cut = cut(any_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(boosted_cut = cut(boosted, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1mo_vacc_cut = cut(recent_1mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut = cut(recent_3mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut = cut(recent_6mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1yr_vacc_cut = cut(recent_1yr_vacc, seq(0,1,.25),right = F, include.lowest = T))

data <- data %>% mutate(mean_infvacc_3month_cut = cut(mean_infvacc_3month, seq(0,100,25),right = F, include.lowest = T))
data <- data %>% mutate(mean_infvacc_6month_cut = cut(mean_infvacc_6month, seq(0,100,25),right = F, include.lowest = T))

data <- data %>% mutate(mean_protection_cut = cut(mean_protection, seq(0,100,25),right = F, include.lowest = T))

data %>% ggplot(aes(mean_protection, group=as.factor(case), fill=as.factor(case))) + 
  geom_histogram(aes(y=..density..), position="identity", alpha=0.5) + 
  scale_fill_discrete("Control or Case") + 
  scale_y_continuous("Density") + 
  scale_x_continuous("Mean protection")

data %>% ggplot(aes(mean_vacc_3month, group=as.factor(case), fill=as.factor(case))) + 
  geom_histogram(aes(y=..density..), binwidth = 10, position="identity", alpha=0.5) + 
  scale_fill_discrete("Control or Case") + 
  scale_y_continuous("Density") + 
  scale_x_continuous("Proportion with vaccine within 3 months")

data %>% ggplot(aes(mean_vacc_6month, group=as.factor(case), fill=as.factor(case))) + 
  geom_histogram(aes(y=..density..), binwidth = 10, position="identity", alpha=0.5) + 
  scale_fill_discrete("Control or Case") + 
  scale_y_continuous("Density") + 
  scale_x_continuous("Proportion with vaccine within 6 months")


data %>% ggplot(aes(mean_infvacc_3month, group=as.factor(case), fill=as.factor(case))) + 
  geom_histogram(aes(y=..density..), binwidth = 10, position="identity", alpha=0.5) + 
  scale_fill_discrete("Control or Case") + 
  scale_y_continuous("Density") + 
  scale_x_continuous("Proportion with infection or vaccine within 3 months")

data %>% ggplot(aes(mean_infvacc_6month, group=as.factor(case), fill=as.factor(case))) + 
  geom_histogram(aes(y=..density..), binwidth = 10, position="identity", alpha=0.5) + 
  scale_fill_discrete("Control or Case") + 
  scale_y_continuous("Density") + 
  scale_x_continuous("Proportion with infection or vaccine within 6 months")

data %>% group_by(case) %>% summarise(vacc=mean(mean_vacc_3month))
data %>% group_by(case) %>% summarise(vacc=mean(mean_vacc_6month))
data %>% group_by(case) %>% summarise(vacc=mean(mean_vacc_6month))
data %>% group_by(case) %>% summarise(vacc=mean(mean_vacc_6month))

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

data <- data %>% mutate(mean_time=if_else(prop_prior_inf==0, 2000, mean_time))
fit <- mgcv::gam(formula = case ~ s(recent_6mo_vacc, bs="cr") + 
                                 n_mean + prop_prior_inf + mean_time +  prop_recent_inc + 
                                 dose.roommate.adjusted + has.prior.inf.roommate + 
                                 num_dose_adjusted + has.prior.inf + 
                                 age + age.roommate + risk + risk.roommate + 
                                 factor(level) + factor(building_level) + 
                                 factor(InstitutionBuildingID) + factor(housing_label),family="binomial",data=data %>% filter(prop_prior_inf>0))
summary(fit)

fit <- glm(formula = case ~ recent_6mo_vacc_cut + n_mean + prop_prior_inf + mean_time + prop_recent_inc + 
                   dose.roommate.adjusted + has.prior.inf.roommate + 
                   num_dose_adjusted + has.prior.inf + 
                   age + age.roommate + risk + risk.roommate + 
                   factor(InstitutionBuildingID) +  factor(level) + factor(building_level) + 
                   factor(housing_label),family="binomial",data=data)
summary(fit)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$ResidentId))
format_results(coef_binary_robust)

fit <- mgcv::gam(formula = case ~ s(recent_1mo_vacc, bs="cr") + 
                   n + prop_prior_inf + mean_time_inf + 
                   age + age.roommate + risk + risk.roommate + strata(group),family="binomial",data=data)
summary(fit)

model <- clogit(case ~ recent_1mo_vacc_cut + prop_prior_inf +
                  n +  
                  age + risk + 
                  strata(group), data=data)
format_results(model)


model <- clogit(case ~ any_vacc + recent_3mo_inf + 
                  n +  
                  age + risk + 
                  strata(group), data=data)
format_results(model)

housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/housing_labels_group.csv")
data <- data %>% mutate(mean_time_inf=if_else(prop_prior_inf==0, 2000, mean_time_inf))
data <- data %>% mutate(variant=case_when(test.Day<"2021-06-01"~"alpha",
                                          test.Day<"2021-12-15"~"delta",
                                          T~"omicron"))
data <- data %>% left_join(housing)
fit <- mgcv::gam(formula = case ~ s(recent_1mo_vacc) + prop_prior_inf + mean_time_inf + 
                   n + inc_late + 
                   num_dose_adjusted + has.prior.inf + 
                   age + risk + factor(variant) + 
                   factor(InstitutionBuildingID) + factor(level),family="binomial",data=data)

fit <- glm(formula = case ~ recent_1mo_vacc_cut + prop_prior_inf + mean_time_inf + 
                   n + inc_late + 
                   num_dose_adjusted + has.prior.inf + 
                   age + risk + factor(variant) +
                   factor(InstitutionBuildingID) + factor(level),family="binomial",data=data)
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$ResidentId))
format_results(coef_binary_robust)

model <- clogit(case ~ recent_6mo_vacc_cut + prop_prior_inf + mean_time_inf + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
format_results(model)

fit <- mgcv::gam(formula = case ~ recent_1mo_vacc + s(prop_prior_inf) + mean_time_inf + 
                   n + inc_late + 
                   num_dose_adjusted + has.prior.inf + 
                   age + risk + 
                   factor(InstitutionBuildingID) + factor(level),family="binomial",data=data)

summary(fit)
plot(fit, trans = plogis)
robust_vcov <- vcovCL(fit, cluster = data$InstitutionBuildingID)
robust_se <- sqrt(diag(robust_vcov))
# Display results
coeftest(fit, vcov. = robust_vcov)

newdata <- expand.grid(
  recent_6mo_vacc=seq(min(data$recent_6mo_vacc), max(data$recent_6mo_vacc),0.01),
  n=mean(data$n),
  prop_prior_inf=mean(data$prop_prior_inf),
  num_dose_adjusted=mean(data$num_dose_adjusted),
  has.prior.inf=mean(data$has.prior.inf),
  age=mean(data$age),
  risk=mean(data$risk),
  InstitutionBuildingID=Mode(data$InstitutionBuildingID),
  level=Mode(data$level)
)

predictions <- predict.gam(fit, data[1:5,], se.fit=T)

prediction_terms <- predict.gam(fit, data[1:5,], se.fit=T, type="lpmatrix")

predictions
pred_results <- data.frame(
  newdata,
  predicted_value = predictions$fit,
  se_lower = predictions$fit - (1.96 * robust_se),
  se_upper = predictions$fit + (1.96 * robust_se)
)

model <- clogit(case ~ any_vacc_cut + prop_prior_inf + 
                  n_mean + prop_prior_inf.y + mean_time + prop_recent_inc + 
                  age + risk + 
                  age.roommate + risk.roommate + # commented if running analysis with no adjustments for additional covariates
                  # time_since_inf + time_since_vacc + # commented unless running analysis with adjustment for time since vacc and/or inf of case/control
                  strata(group), data=data)
format_results(model)


model <- clogit(case ~ recent_1yr_vacc + 
                  n_mean + prop_prior_inf.y + mean_time + prop_recent_inc + 
                  age + risk + 
                  age.roommate + risk.roommate + # commented if running analysis with no adjustments for additional covariates
                  # time_since_inf + time_since_vacc + # commented unless running analysis with adjustment for time since vacc and/or inf of case/control
                  strata(group), data=data%>%mutate(recent_1yr_vacc=recent_1yr_vacc*100))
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




model <- glm(case ~ recent_3mo_vacc_cut + 
               n_mean + prop_prior_inf.y + mean_time + prop_recent_inc + 
               dose.roommate.adjusted + has.prior.inf.roommate + 
               num_dose_adjusted + has.prior.inf + 
               age + age.roommate + risk + risk.roommate + 
               factor(Institution) +  factor(level) + factor(building_level) + factor(housing_label), 
             data=data,  family = "binomial")
summary(model)
library(sandwich)
library(lmtest)

coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = data$InstitutionBuildingID))
format_results(coef_binary_robust)
