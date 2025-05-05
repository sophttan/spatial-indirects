# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building_withexposure120424.csv")

data%>%ggplot(aes(mean_vacc_3month)) + geom_histogram() + 
  scale_x_continuous("Proportion with vaccine within 3 months", limits=c(0,100)) + 
  scale_y_continuous("Count")

data%>%
  group_by(group)%>%
  arrange(group, desc(case))%>%
  mutate(diff=abs(mean_vacc_3month[1]-mean_vacc_3month))%>%
  filter(case!=1)%>%
  ggplot(aes(diff)) + geom_histogram() + 
  scale_x_continuous("Mean absolute difference in exposure\nbetween matched case and control",limits=c(0,70)) + 
  scale_y_continuous("Count")

data%>%ggplot(aes(mean_vacc_6month)) + geom_histogram() + 
  scale_x_continuous("Proportion with vaccine within 6 months",limits=c(0,100)) + 
  scale_y_continuous("Count")

data%>%
  group_by(group)%>%
  arrange(group, desc(case))%>%
  mutate(diff=abs(mean_vacc_6month[1]-mean_vacc_6month))%>%
  filter(case!=1)%>%
  ggplot(aes(diff)) + geom_histogram() + 
  scale_x_continuous("Mean absolute difference in exposure\nbetween matched case and control",limits=c(0,70))

data%>%ggplot(aes(mean_protection)) + geom_histogram() + 
  scale_x_continuous("Mean population immunity",limits=c(0,100)) + 
  scale_y_continuous("Count")

data%>%
  group_by(group)%>%
  arrange(group, desc(case))%>%
  mutate(diff=abs(mean_protection[1]-mean_protection))%>%
  filter(case!=1)%>%
  ggplot(aes(diff)) + geom_histogram() + 
  scale_x_continuous("Mean absolute difference in exposure\nbetween matched case and control",limits=c(0,70))

#data <- data %>% group_by(group) %>% filter(any(test.Day<"2022-03-01")) %>% ungroup()
data <- data %>% mutate(mean_inf_3month_cut = cut(mean_inf_3month, c(0,5,10,100),right = F, include.lowest = T))
data <- data %>% mutate(mean_inf_6month_cut = cut(mean_inf_6month,  c(0,10,25,100),right = F, include.lowest = T))

data <- data %>% mutate(mean_vacc_1month_cut = cut(mean_vacc_1month, seq(0,100,25),right = F, include.lowest = T))
data <- data %>% mutate(mean_protection_cut = cut(mean_protection, seq(0,100,25),right = F, include.lowest = T))

data <- data %>% mutate(mean_vacc_3month_cut = cut(mean_vacc_3month, seq(0,100,25),right = F, include.lowest = T))
data <- data %>% mutate(mean_vacc_6month_cut = cut(mean_vacc_6month, seq(0,100,25),right = F, include.lowest = T))

data <- data %>% mutate(mean_infvacc_3month_cut = cut(mean_infvacc_3month, seq(0,100,25),right = F, include.lowest = T))
data <- data %>% mutate(mean_infvacc_6month_cut = cut(mean_infvacc_6month, seq(0,100,25),right = F, include.lowest = T))

data <- data %>% mutate(mean_protection_cut = cut(mean_protection, seq(0,100,25),right = F, include.lowest = T))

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

results <- NULL
for (i in 1:35) {
  subset <- data %>% filter(Institution!=i)
  if (nrow(subset)>0) {
    # n_tbl <- subset %>% group_by(mean_vacc_3month_cut) %>% 
    #   summarise(n=n()) %>% 
    #   complete(mean_vacc_3month, fill = list(n = 0)) 
    res <- format_results(clogit(case ~ mean_vacc_3month + 
                            mean_inf_6month_cut + 
                            age + risk + 
                            age.roommate + risk.roommate +
                            strata(group), data=subset))[1,]
    results <- rbind(results, cbind(res, Institution=i, n=nrow(subset)))
  }
}
rownames(results) <- NULL
results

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
                  mean_inf_6month +
                  age + risk + 
                  age.roommate + risk.roommate +
                  strata(group), data=data)
format_results(model)

model <- clogit(case ~ mean_vacc_3month_cut + 
                  mean_inf_6month + 
                  age + risk + 
                  age.roommate + risk.roommate +
                  strata(group), data=data)

model <- glm(case ~ mean_vacc_3month_cut + 
                  current.inf + age + risk + 
                  age.roommate + risk.roommate +
                  num_dose_adjusted + has.prior.inf +
                  factor(Institution) + factor(BuildingId) + factor(level), data=data)

library(sandwich)
library(lmtest)

coef_binary_robust <- coeftest(model, vcov. = vcovCL(model, cluster = data$group))
coef_binary_robust

format_results(model)

write_csv(format_results(model), here::here(paste0("results/", analysis, "/binary-results.csv")))

model <- clogit(case ~ mean_vacc_6month_cut + 
                  mean_inf_6month + age + risk + 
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
