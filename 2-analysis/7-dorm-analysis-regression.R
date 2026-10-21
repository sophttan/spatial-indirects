# Sophia Tan 3/4/24
# Main regression results

source(here::here("0-config.R"))

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_may-092226.csv")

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

# data <- data %>% mutate(any_flu_cut = cut(any_flu, seq(0,1,.25),right = F, include.lowest = T))
# data <- data %>% mutate(recentflu_1mo_vacc_cut = cut(recentflu_1mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
# data <- data %>% mutate(recentflu_3mo_vacc_cut = cut(recentflu_3mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
# data <- data %>% mutate(recentflu_6mo_vacc_cut = cut(recentflu_6mo_vacc, seq(0,1,.25),right = F, include.lowest = T))
# data <- data %>% mutate(recentflu_1yr_vacc_cut = cut(recentflu_1yr_vacc, seq(0,1,.25),right = F, include.lowest = T))

data <- data %>% mutate(mean_time_inf=if_else(prop_prior_inf==0, 2000, mean_time_inf))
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
cond_results %>% write_csv(here::here("results/may/dorm/nowindow_casecontrol_conditional.csv"))

rownames(uncondmo1)<-NULL
rownames(uncondmo3)<-NULL
rownames(uncondmo6)<-NULL
uncond_results <- rbind(uncondmo1%>%mutate(analysis="1 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo3%>%mutate(analysis="3 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo6%>%mutate(analysis="6 month")%>%filter(!grepl("Institution",x)))
uncond_results %>% write_csv(here::here("results/may/dorm/main_casecontrol_unconditional.csv"))


rownames(uncondmo1_nose)<-NULL
rownames(uncondmo3_nose)<-NULL
rownames(uncondmo6_nose)<-NULL
uncond_results <- rbind(uncondmo1_nose%>%mutate(analysis="1 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo3_nose%>%mutate(analysis="3 month")%>%filter(!grepl("Institution",x)), 
                        uncondmo6_nose%>%mutate(analysis="6 month")%>%filter(!grepl("Institution",x)))
uncond_results %>% write_csv(here::here("results/may/dorm/main_casecontrol_unconditional_norobust.csv"))


# continuous exposure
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
cond_results %>% write_csv(here::here("results/may/dorm/main_casecontrol_conditional_continuous.csv"))



# flu
model <- clogit(case ~ last_season_flu + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)
mo1 %>% write_csv(here::here("results/may/dorm/main_casecontrol_conditional_flu_nocovid.csv"))


model <- clogit(case ~ recent_1mo_vacc_cut + last_season_flu + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut + last_season_flu  + prop_prior_inf + mean_time_month + 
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
cond_results %>% write_csv(here::here("results/may/dorm/main_casecontrol_conditional_flu.csv"))



model <- clogit(case ~ recent_1mo_vacc_cut + recentflu_1yr_vacc_no_inclate + 
                  prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut + recentflu_1yr_vacc_no_inclate  + 
                  prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut + recentflu_1yr_vacc_no_inclate + 
                  prop_prior_inf + mean_time_month + 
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
cond_results %>% write_csv(here::here("results/may/dorm/main_casecontrol_conditional_1yrflu.csv"))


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
cond_results %>% write_csv(here::here("results/may/dorm/variant_analysis.csv"))




# model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
#                   n + inc_late + 
#                   age + risk + 
#                   strata(group), data=data %>% filter(variant!="omicron"))
# format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-01"))
mo_ba12 <- format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-01"&test.Day<"2022-09-01"))
mo_ba45 <- format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-10-01"))
mo_xbb <- format_results(model)

cond1mo_results <- rbind(mo_ba12%>%mutate(variant="ba12"), 
                         mo_ba45%>%mutate(variant="ba45"), 
                         mo_xbb%>%mutate(variant="xbb")) 

model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-01"))
mo_ba12 <- format_results(model)

model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-01"&test.Day<"2022-09-01"))
mo_ba45 <- format_results(model)

# model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
#                   n + inc_late + 
#                   age + risk + 
#                   strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-10-01"))
# mo_xbb <- format_results(model)

cond3mo_results <- rbind(mo_ba12%>%mutate(variant="ba12"), 
                         mo_ba45%>%mutate(variant="ba45")) 

model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-01"))
mo_ba12 <- format_results(model)

model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-01"&test.Day<"2022-09-01"))
mo_ba45 <- format_results(model)

cond6mo_results <- rbind(mo_ba12%>%mutate(variant="ba12"), 
                         mo_ba45%>%mutate(variant="ba45")) 

cond_results <- rbind(cond1mo_results, cond3mo_results, cond6mo_results) %>% filter(variant!="xbb")

cond_results %>% write_csv(here::here("results/may/dorm/omicron_analysis.csv"))


# bivalent
model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(test.Day<"2022-09-01"))
mo_anc <- format_results(model)

model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-09-01"))
mo_biv <- format_results(model)

cond1mo_results <- rbind(mo_anc%>%mutate(vaccine="ancestral"), 
                         mo_biv%>%mutate(vaccine="bivalent")) 

model <- clogit(case ~ recent_2mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(test.Day<"2022-09-01"))
mo_anc <- format_results(model)

model <- clogit(case ~ recent_2mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-09-01"))
mo_biv <- format_results(model)

cond2mo_results <- rbind(mo_anc%>%mutate(vaccine="ancestral"), 
                         mo_biv%>%mutate(vaccine="bivalent")) 

model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(test.Day<"2022-09-01"))
mo_anc <- format_results(model)

model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-09-01"))
mo_biv <- format_results(model)

cond3mo_results <- rbind(mo_anc%>%mutate(vaccine="ancestral"), 
                         mo_biv%>%mutate(vaccine="bivalent")) 

model <- clogit(case ~ recent_4mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(test.Day<"2022-09-01"))
mo_anc <- format_results(model)

model <- clogit(case ~ recent_4mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-10-01"))
mo_biv <- format_results(model)

cond4mo_results <- rbind(mo_anc%>%mutate(vaccine="ancestral"), 
                         mo_biv%>%mutate(vaccine="bivalent")) 

model <- clogit(case ~ recent_5mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(test.Day<"2022-09-01"))
mo_anc <- format_results(model)

model <- clogit(case ~ recent_5mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-10-01"))
mo_biv <- format_results(model)

cond5mo_results <- rbind(mo_anc%>%mutate(vaccine="ancestral"), 
                         mo_biv%>%mutate(vaccine="bivalent")) 

model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(test.Day<"2022-09-01"))
mo_anc <- format_results(model)

model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-10-01"))
mo_biv <- format_results(model)

cond6mo_results <- rbind(mo_anc%>%mutate(vaccine="ancestral"), 
                         mo_biv%>%mutate(vaccine="bivalent")) 

cond1mo_results%>%rbind(cond2mo_results, cond3mo_results, cond4mo_results, cond5mo_results, cond6mo_results) %>% write_csv(here::here("results/may/dorm/vaccine_analysis.csv"))


data_ba12 <- data%>%filter(variant=="omicron"&test.Day<"2022-05-01")
data_ba12$mean_time%>%hist()
data_ba45 <- data%>%filter(variant=="omicron"&test.Day>="2022-05-01"&test.Day<"2022-09-01")
data_ba45$mean_time%>%hist()


model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-15"&test.Day<"2022-09-01"))
mo1 <- format_results(model)

model <- clogit(case ~ recent_2mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-15"&test.Day<"2022-09-01"))
mo2 <- format_results(model)

model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-15"&test.Day<"2022-09-01"))
mo3 <- format_results(model)

model <- clogit(case ~ recent_4mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-15"&test.Day<"2022-09-01"))
mo4 <- format_results(model)

model <- clogit(case ~ recent_5mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-15"&test.Day<"2022-09-01"))
mo5 <- format_results(model)

model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day>="2022-05-15"&test.Day<"2022-09-01"))
mo6 <- format_results(model)

results<-rbind(mo1,mo2,mo3,mo4,mo5,mo6)
results <- results%>%filter(grepl("vacc",x))


model <- clogit(case ~ recent_1mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-15"))
mo1 <- format_results(model)

model <- clogit(case ~ recent_2mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-15"))
mo2 <- format_results(model)

model <- clogit(case ~ recent_3mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-15"))
mo3 <- format_results(model)

model <- clogit(case ~ recent_4mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-15"))
mo4 <- format_results(model)

model <- clogit(case ~ recent_5mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-15"))
mo5 <- format_results(model)

model <- clogit(case ~ recent_6mo_vacc + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-05-15"))
mo6 <- format_results(model)

results2<-rbind(mo1,mo2,mo3,mo4,mo5,mo6)
results2 <- results2%>%filter(grepl("vacc",x))

res <- results %>% mutate(variant="BA.4/BA.5")%>%
  rbind(results2%>%mutate(variant="BA.1/BA.2"))%>% mutate(analysis = rep(paste("Within", 1:6, "months"),2)) %>%
  mutate(analysis=factor(analysis,levels=rep(paste("Within", 1:6, "months"))))

res %>% write_csv(here::here("results/may/dorm/omicron_analysis.csv"))

res <- read_csv(here::here("results/may/dorm/omicron_analysis.csv"))

# convert OR to indirect protection
res <- res%>% mutate(point=(1-point)*100, 
                     lb=(1-lb)*100, 
                     ub=(1-ub)*100)

p2<-ggplot(res, aes(x=analysis, y=point, group=variant, color=variant)) + geom_point(position = position_dodge(0.2)) + 
  geom_errorbar(aes(ymin=lb, ymax=ub), width=0.2, position=position_dodge(0.2)) + 
  geom_hline(yintercept=0, linetype=2) +   
  scale_y_continuous(position = "left", "Indirect protection (%)",breaks=seq(-100,100,25)) + 
  scale_x_discrete("Complete dormitory room vaccine coverage") + 
  scale_color_brewer("SARS-CoV-2 Omicron variant", palette = "Dark2") + 
  theme(legend.position = "bottom",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=12, family="Arial")) 
p2

ggsave(here::here("figures/omicron_dorm_continuous_ser.jpg"), width=9.5, height=4, dpi=300)
ggsave(here::here("figures/omicron_dorm_continuous_ser.eps"), units="mm", width=190, height=80)

data<-data%>%mutate(subvariant=case_when(variant=="omicron"&test.Day<"2022-05-01"~"ba12",
                                         variant=="omicron"&test.Day>="2022-05-01"&test.Day<"2022-09-01"~"ba45",
                                         T~NA))
model <- clogit(case ~ recent_2mo_vacc*subvariant + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data %>% filter(variant=="omicron"&test.Day<"2022-09-01"))
mo12 <- format_results(model)

fit <- glm(formula = case ~ recent_1mo_vacc*subvariant + prop_prior_inf + mean_time_month + 
             n + inc_late + 
             num_dose_adjusted + has.prior.inf + 
             age + risk +
             factor(InstitutionBuildingID),family="binomial",data=data%>% filter(variant=="omicron"&test.Day<"2022-09-01"))
coef_binary_robust <- coeftest(fit, vcov. = vcovCL(fit, cluster = (data%>% filter(variant=="omicron"&test.Day<"2022-09-01"))$RoomId))
uncondmo6<-format_results(coef_binary_robust)
format_results(coef_binary_robust)[2:7,]
format_results(coef_binary_robust)%>%tail()
