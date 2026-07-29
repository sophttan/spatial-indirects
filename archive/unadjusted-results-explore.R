# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)
library(lmtest)
library(sandwich)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_limitedrepeat_100125.csv")

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_7day_limitedrepeat.csv")


data_subset_any <- data %>% group_by(group) %>% 
  arrange(group, desc(case)) %>% 
  filter(case==1|any(any_vacc_cut[1]!=any_vacc_cut)) %>% 
  filter(n()>1)
data_subset_any <- data_subset_any %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_any %>% group_by(case) %>% 
  summarise(mean=sum(weights*any_vacc)/sum(weights), sd=sqrt(wtd.var(any_vacc, weights)))

data_subset_1mo <- data %>% group_by(group) %>% 
  arrange(group, desc(case)) %>% 
  filter(case==1|any(recent_1mo_vacc_cut[1]!=recent_1mo_vacc_cut)) %>% 
  filter(n()>1)
data_subset_1mo <- data_subset_1mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_1mo %>% group_by(case) %>% 
  summarise(mean=sum(weights*recent_1mo_vacc)/sum(weights), sd=sqrt(wtd.var(recent_1mo_vacc, weights)))

data_subset_3mo <- data %>% group_by(group) %>% 
  arrange(group, desc(case)) %>% 
  filter(case==1|any(recent_3mo_vacc_cut[1]!=recent_3mo_vacc_cut)) %>% 
  filter(n()>1)
data_subset_3mo <- data_subset_3mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_3mo %>% group_by(case) %>% 
  summarise(mean=sum(weights*recent_3mo_vacc)/sum(weights), sd=sqrt(wtd.var(recent_3mo_vacc, weights)))

data_subset_6mo <- data %>% group_by(group) %>% 
  arrange(group, desc(case)) %>% 
  filter(case==1|any(recent_6mo_vacc_cut[1]!=recent_6mo_vacc_cut)) %>% 
  filter(n()>1)
data_subset_6mo <- data_subset_6mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_6mo %>% group_by(case) %>% 
  summarise(mean=sum(weights*recent_6mo_vacc)/sum(weights), sd=sqrt(wtd.var(recent_6mo_vacc, weights)))

data_subset_1mo <- data_subset_1mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_3mo <- data %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(case==1|recent_3mo_vacc[1]!=recent_3mo_vacc) %>% filter(n()>1)
data_subset_3mo <- data_subset_3mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_6mo <- data %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(case==1|recent_6mo_vacc[1]!=recent_6mo_vacc) %>% filter(n()>1)
data_subset_6mo <- data_subset_6mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))


glm(formula = case ~ recent_1mo_vacc,family="binomial",data=data) %>% format_results()
glm(formula = case ~ recent_1mo_vacc,family="binomial",data=data_subset_1mo) %>% format_results()

glm(formula = case ~ recent_1mo_vacc + factor(variant) + factor(housing_label),family="binomial",data=data) %>% summary()

clogit(case ~ recent_1mo_vacc_cut_fix + strata(group), data=data) %>% format_results()
clogit(case ~ recent_1mo_vacc_cut_fix + strata(group), data=data_subset_1mo) %>% format_results()

data %>% group_by(group) %>% 
  select(group, case, recent_1mo_vacc_cut_fix) %>% 
  pivot_wider(id_cols = "group", names_from = "case", values_from = "recent_1mo_vacc_cut_fix") %>% unnest() %>%
  pivot_wider(id_cols = `0`, names_from = `1`, values_from = group, values_fn = length, names_sort = T) %>% arrange(`0`)

data %>% group_by(group) %>%
  select(group, case, recent_3mo_vacc_cut_fix) %>% 
  pivot_wider(id_cols = "group", names_from = "case", values_from = "recent_3mo_vacc_cut_fix") %>% unnest() %>%
  pivot_wider(id_cols = `0`, names_from = `1`, values_from = group, values_fn = length, names_sort = T) %>% arrange(`0`)

data %>% group_by(group) %>% 
  select(group, case, recent_6mo_vacc_cut) %>% 
  pivot_wider(id_cols = "group", names_from = "case", values_from = "recent_6mo_vacc_cut") %>% unnest() %>%
  pivot_wider(id_cols = `0`, names_from = `1`, values_from = group, values_fn = length, names_sort = T) %>% arrange(`0`)

data %>% group_by(recent_1mo_vacc_cut) %>% summarise(case=sum(case), control=n()-case) 
data_subset_1mo %>% group_by(recent_1mo_vacc_cut) %>% summarise(case=sum(case), control=n()-case) 

data_subset <- data %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(case==1|recent_1mo_vacc!=recent_1mo_vacc[1]) %>% filter(n()>1)
data_subset2 <- data %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(case==1|recent_1mo_vacc_cut!=recent_1mo_vacc_cut[1]) %>% filter(n()>1)

data_subset_1mo <- data_subset_1mo %>% mutate(recent_1mo_vacc_cut=cut(recent_1mo_vacc, c(0,0.25,1),right = F, include.lowest = T))
data_subset_1mo %>% group_by(recent_1mo_vacc_cut) %>% summarise(case=sum(case), control=n()-case)


fit <- glm(formula = case ~ recent_1mo_vacc,family="binomial",data=data)
format_results(fit)

fit <- glm(formula = case ~ recent_1mo_vacc,family="binomial",data=data_subset)
format_results(fit)

data <- data %>% mutate(InstitutionBuildingID=paste0(Institution, "+", BuildingId))

data <- data %>% mutate(any_vacc_cut = cut(any_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(boosted_cut = cut(boosted, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_1mo_vacc_cut = cut(recent_1mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_3mo_vacc_cut = cut(recent_3mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
data <- data %>% mutate(recent_6mo_vacc_cut = cut(recent_6mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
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


data <- data %>% mutate(activity=if_else(ActivityMinutes<75, "low", "high") %>% factor(levels = c("low","high")))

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
                      strata(group), data=data%>%filter(activity_room=="low"))
high_model <- clogit(case ~ recent_1mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                       n + inc_late + 
                       age + risk + 
                       strata(group), data=data%>%filter(activity_room=="high"))
mo1_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_3mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                      n + inc_late + 
                      age + risk + 
                      strata(group), data=data%>%filter(activity_room=="low"))
high_model <- clogit(case ~ recent_3mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                       n + inc_late + 
                       age + risk + 
                       strata(group), data=data%>%filter(activity_room=="high"))
mo3_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

low_model <- clogit(case ~ recent_6mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                      n + inc_late + 
                      age + risk + 
                      strata(group), data=data%>%filter(activity_room=="low"))
high_model <- clogit(case ~ recent_6mo_vacc_cut+ prop_prior_inf + mean_time_month + 
                       n + inc_late + 
                       age + risk + 
                       strata(group), data=data%>%filter(activity_room=="high"))
mo6_activity <- format_results(low_model)%>%mutate(sub="low") %>% rbind(format_results(high_model)%>%mutate(sub="high"))

rownames(mo1_activity)<-NULL
rownames(mo3_activity)<-NULL
rownames(mo6_activity)<-NULL
cond_results <- rbind(mo1_activity%>%mutate(analysis="1 month"), 
                      mo3_activity%>%mutate(analysis="3 month"), 
                      mo6_activity%>%mutate(analysis="6 month"))
cond_results %>% write_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_activity_fulltest.csv"))



# conditional logistic regression models
model <- clogit(case ~ recent_1mo_vacc + recentflu_1yr_vacc +  prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc + recentflu_1yr_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc + recentflu_1yr_vacc + prop_prior_inf + mean_time_month + 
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
cond_results %>% write_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_flu_contcovid.csv"))

model <- clogit(case ~ recentflu_1yr_vacc +  prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)
mo1

