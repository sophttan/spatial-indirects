# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)
library(lmtest)
library(sandwich)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_limitedrepeat_061625.csv")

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






model <- clogit(case ~ recent_1mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo1<-format_results(model)

model <- clogit(case ~ recent_2mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo2<-format_results(model)

model <- clogit(case ~ recent_3mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo3<-format_results(model)

model <- clogit(case ~ recent_4mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo4<-format_results(model)

model <- clogit(case ~ recent_5mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo5<-format_results(model)

model <- clogit(case ~ recent_6mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo6<-format_results(model)

model <- clogit(case ~ recent_7mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo7<-format_results(model)

model <- clogit(case ~ recent_8mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo8<-format_results(model)

model <- clogit(case ~ recent_9mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo9<-format_results(model)

model <- clogit(case ~ recent_10mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo10<-format_results(model)

model <- clogit(case ~ recent_11mo_vacc_cut + prop_prior_inf + mean_time_month + 
                  n + inc_late + 
                  age + risk + 
                  strata(group), data=data)
mo11<-format_results(model)

res <- mo1%>%rbind(mo2)%>%rbind(mo3)%>%rbind(mo4)%>%rbind(mo5)%>%rbind(mo6)%>%rbind(mo7)%>%rbind(mo8)%>%rbind(mo9)%>%rbind(mo10)%>%rbind(mo11)%>%
  filter(grepl("vacc", x)) 
res <- res %>% mutate(group=rep(c("25-49%", "50-74%", "75+%"), 11))
res <- res %>% mutate(month=rep(paste(1:11, "month"), each=3)) 
res <- res %>% mutate(month=factor(month, levels=paste(1:11, "month")))
res <- res %>% mutate(ip=(1-point)*100, ip_ub=(1-lb)*100, ip_lb=(1-ub)*100)
ggplot(res, aes(month, ip, color=group)) + geom_point(position = position_dodge(.4)) + 
  geom_errorbar(aes(ymin=ip_lb, ymax=ip_ub), position = position_dodge(.4), width=1)+ 
  geom_hline(yintercept=1) +
  scale_color_discrete("Vaccine coverage") + 
  scale_x_discrete("Dormitory room vaccine coverage within the last months") + 
  scale_y_continuous("Indirect protection (%)", breaks=seq(-125,75,25)) + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.text.x = element_text(angle=45, vjust = 1, hjust=0.9), 
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=12, family="Arial")) 
ggsave(here::here("figures/dorm-6-9day-sensitivity.jpg"),height=5,width=10,dpi=300)


res <- res %>% mutate(ip=(1-point)*100, ip_ub=(1-lb)*100, ip_lb=(1-ub)*100)
res <- res %>% mutate(group=c(rep(c("25-49%", "50+%"), 4), rep(c("25-49%", "50-74%", "75+%"), 2)))
res <- res %>% mutate(month=c(rep(paste(1:4, "month"), each=2), rep(paste(5:6, "month"), each=3)))
res <- res %>% mutate(month=factor(month, levels=paste(1:6, "month")))
ggplot(res, aes(month, ip, color=group)) + geom_point(position = position_dodge(.4)) + 
  geom_errorbar(aes(ymin=ip_lb, ymax=ip_ub), position = position_dodge(.4), width=1)+ 
  geom_hline(yintercept=1) +
  scale_color_discrete("Vaccine coverage") + 
  scale_x_discrete("Building vaccine coverage within the last months") + 
  scale_y_continuous("Indirect protection (%)", breaks=seq(-350,50,50)) + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.text.x = element_text(angle=45, vjust = 1, hjust=0.9), 
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=12, family="Arial")) 

ggsave(here::here("figures/building-30day.jpg"), height=4, width=6, dpi=300)

data1 <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_limitedrepeat_061625.csv")
data69 <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_6-9day.csv")
both <- data1 %>% 
  select(ResidentId, test.Day, Institution, RoomId, BuildingId, recent_1mo_vacc, recent_3mo_vacc, recent_6mo_vacc) %>% mutate(data1=T)%>% 
  full_join(data69 %>% select(ResidentId, test.Day, Institution, RoomId, BuildingId, recent_1mo_vacc, recent_3mo_vacc, recent_6mo_vacc)%>%mutate(data2=T),
            by=c("ResidentId", "test.Day", "Institution", "RoomId", "BuildingId"))
both %>% filter(data1&data2)
both %>% filter(data1%>%is.na())

both_housing <- both %>% left_join(housing, by=c("ResidentId")) %>% filter(test.Day-Day<=10&test.Day-Day>=0)
both_housing %>% select(ResidentId, test.Day, Day, data1, data2, Institution.x, Institution.y, BuildingId.x, BuildingId.y, RoomId.x, RoomId.y) %>% 
  group_by(ResidentId, test.Day) %>% filter(RoomId.x!=RoomId.y) %>% mutate(diff=Day-test.Day)

both_housing %>% select(ResidentId, test.Day, Day, data1, data2, Institution.x, Institution.y, BuildingId.x, BuildingId.y, RoomId.x, RoomId.y)



data1 <- data 
data1_filtered <- data1 %>% right_join(both %>% filter(data1&data2&recent_6mo_vacc.x!=recent_6mo_vacc.y)) 
data69_filtered <- data69 %>% right_join(both %>% filter(data1&data2&recent_6mo_vacc.x!=recent_6mo_vacc.y)) 
data<-data1_filtered

both %>% filter(data1&data2&recent_6mo_vacc.x!=recent_6mo_vacc.y)%>%select(ResidentId, test.Day, recent_6mo_vacc.x, recent_6mo_vacc.y)


data1_filtered <- data1 %>% right_join(both %>% filter(data1&data2%>%is.na()))
data69_filtered <- data69 %>% right_join(both %>% filter(data2&data1%>%is.na()))

                                       