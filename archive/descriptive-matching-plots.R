# Sophia Tan 3/4/24
# Plot descriptive data on match quality
library(tidyverse)
library(readr)
library(lubridate)
library(patchwork)

# building_recent_inf <- read_csv("D:/CCHCS_premium/st/indirects/spatial/building_recent_infections.csv")
# 
# data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/case_control_building2person.csv") %>% 
#   left_join(building_recent_inf, by=c("Institution","BuildingId","test.Day"="Day"))


data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_7day_limitedrepeat.csv") #%>% 
  # left_join(building_recent_inf, by=c("Institution","BuildingId","test.Day"="Day"))
data <- data %>% mutate(mean_time=if_else(prop_prior_inf==0, NA, mean_time))
# summarise difference between cases and controls on covariates that were matched on
grouped <- data %>% group_by(group) %>% arrange(desc(case)) %>% 
  summarise(case=case, 
            age_diff=age[1]-age,
            risk_diff=risk[1]-risk,
            vacc_diff=time_since_vacc[1]-time_since_vacc,
            inf_diff=time_since_inf[1]-time_since_inf,
            building_inf=prop_prior_inf[1]-prop_prior_inf,
            building_inf_time=mean_time[1]-mean_time, 
            building_recent_inf=prop_recent_inc[1]-prop_recent_inc) %>%
  filter(case!=1)

grouped_roommate <- data %>% group_by(group) %>% arrange(desc(case)) %>% 
  summarise(case=case, 
            age_diff=age.roommate[1]-age.roommate,
            risk_diff=risk.roommate[1]-risk.roommate,
            vacc_diff=time_since_vacc.roommate[1]-time_since_vacc.roommate,
            inf_diff=time_since_inf.roommate[1]-time_since_inf.roommate) %>%
  filter(case!=1)

# plot within matched group differences
age <- ggplot(grouped) + 
  geom_histogram(aes(age_diff, y=..density..), binwidth = 5) + 
  scale_x_continuous("Difference between matched case and control", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(title="A. Match quality between cases and controls",
       subtitle="Age (years)") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

risk <- ggplot(grouped) + 
  geom_histogram(aes(risk_diff, y=..density..), binwidth = 1) + 
  scale_x_continuous("Difference between matched case and control", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Risk for severe COVID-19") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

inf <- ggplot(grouped) + 
  geom_histogram(aes(inf_diff, y=..density..)) + 
  scale_x_continuous("Difference between matched case and control", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Days since last SARS-CoV-2 infection") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

vacc <- ggplot(grouped) + 
  geom_histogram(aes(vacc_diff, y=..density..)) + 
  scale_x_continuous("Difference between matched case and control", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Days since COVID-19 vaccination") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 


data <- data %>% mutate(case=factor(case, levels=c(1,0), labels=c("Case", "Control")))

# plot overall distributions 
age_overall <- data %>% ggplot(aes(age, group=case, fill=case)) + 
  geom_histogram(aes(y = ..density..), binwidth=5, position="identity", alpha=0.5) + 
  scale_fill_discrete("") + 
  scale_x_continuous("Age", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Age (years)") +
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

risk_overall <- data %>% ggplot(aes(risk, group=factor(case), fill=factor(case))) + 
  geom_histogram(aes(y = ..density..), binwidth=1, position="identity", alpha=0.5) + 
  scale_fill_discrete("") + 
  scale_x_continuous("Risk for severe COVID-19", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Risk") +
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

inf_overall <- data %>% ggplot(aes(time_since_inf, group=factor(case), fill=factor(case))) + 
  geom_histogram(aes(y = ..density..), position="identity", alpha=0.5) + 
  scale_fill_discrete("") + 
  scale_x_continuous("Days", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Days since last SARS-CoV-2 infection") +
  theme(legend.position = "bottom",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 


vacc_overall <- data %>% ggplot(aes(time_since_vacc, group=factor(case), fill=factor(case))) +
  geom_histogram(aes(y = ..density..), position="identity", alpha=0.5) + 
  scale_fill_discrete("") + 
  scale_x_continuous("Days", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Days since COVID-19 vaccination") +
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

age_overall/risk_overall/vacc_overall/inf_overall

case_control <- (age_overall + age)/(risk_overall + risk)/(vacc_overall + vacc)/(inf_overall + inf)

case_control <- age/risk/vacc/inf
case_control

# plot overall distributions 
age_overall <- data %>% ggplot(aes(age.roommate, group=case, fill=case)) + 
  geom_histogram(aes(y = ..density..), binwidth=5, position="identity", alpha=0.5) + 
  scale_fill_discrete("") + 
  scale_x_continuous("Age", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Age (years)") +
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

risk_overall <- data %>% ggplot(aes(risk.roommate, group=factor(case), fill=factor(case))) + 
  geom_histogram(aes(y = ..density..), binwidth=1, position="identity", alpha=0.5) + 
  scale_fill_discrete("") + 
  scale_x_continuous("Risk for severe COVID-19", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Risk") +
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

inf_overall <- data %>% ggplot(aes(time_since_inf.roommate, group=factor(case), fill=factor(case))) + 
  geom_histogram(aes(y = ..density..), position="identity", alpha=0.5) + 
  scale_fill_discrete("") + 
  scale_x_continuous("Days", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Days since last SARS-CoV-2 infection") +
  theme(legend.position = "bottom",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 


vacc_overall <- data %>% ggplot(aes(time_since_vacc.roommate, group=factor(case), fill=factor(case))) +
  geom_histogram(aes(y = ..density..), position="identity", alpha=0.5) + 
  scale_fill_discrete("") + 
  scale_x_continuous("Days", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Days since COVID-19 vaccination") +
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

# plot within matched group differences
age <- ggplot(grouped_roommate) + 
  geom_histogram(aes(age_diff, y=..density..), binwidth = 5) + 
  scale_x_continuous("Difference between matched roommates", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(title="B. Match quality between roommates",
       subtitle="Age (years)") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

risk <- ggplot(grouped_roommate) + 
  geom_histogram(aes(risk_diff, y=..density..), binwidth = 1) + 
  scale_x_continuous("Difference between matched roommates", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Risk for severe COVID-19") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

inf <- ggplot(grouped_roommate) + 
  geom_histogram(aes(inf_diff, y=..density..)) + 
  scale_x_continuous("Difference between matched roommates", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Days since last SARS-CoV-2 infection") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

vacc <- ggplot(grouped_roommate) + 
  geom_histogram(aes(vacc_diff, y=..density..)) + 
  scale_x_continuous("Difference between matched roommates", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Days since COVID-19 vaccination") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

roommate <- (age_overall + age)/(risk_overall + risk)/(vacc_overall + vacc)/(inf_overall + inf)
roommate <- age/risk/vacc/inf

case_control|roommate

# building
p1 <- ggplot(grouped) + 
  geom_histogram(aes(building_inf, y=..density..)) + 
  scale_x_continuous("Difference between matched buildings", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(title="C. Match quality between buildings",
       subtitle="Proportion of residents with prior SARS-CoV-2 infection") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

p2 <- ggplot(grouped) + 
  geom_histogram(aes(building_inf_time, y=..density..)) + 
  scale_x_continuous("Difference between matched buildings", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Average days since last SARS-CoV-2 infection") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        axis.title.x = element_blank(),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

p3 <- ggplot(grouped) + 
  geom_histogram(aes(building_recent_inf, y=..density..)) + 
  scale_x_continuous("Difference between matched buildings", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Proportion of residents recently incarcerated") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 
building <- p1/p2/p3


total <- case_control|roommate|building
total
ggsave(here::here("figures/match_building.jpg"), height=6, width=11.5, dpi=300)

ggplot(grouped) + 
  geom_histogram(aes(building_recent_inf, y=..density..)) + 
  scale_x_continuous("Difference between matched buildings", expand=c(0, 0)) + 
  scale_y_continuous("Density", expand=c(0, 0)) + 
  labs(subtitle="Proportion of residents incarcerated since 1/1/21") + 
  theme(panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial")) 

data %>% ggplot(aes(fill=as.factor(BuildingId), y=..count.., x=Institution)) + geom_bar(position="stack") + 
  theme(legend.position = "none")
data %>% mutate(month=((difftime(test.Day, as.Date("2020-12-01"), unit="day")%>%as.numeric())/30.4)%>%floor()) %>% 
  ggplot(aes(x=month)) + geom_bar(position="stack") 

(data %>% group_by(Institution, BuildingId) %>% summarise(n=n())) %>% arrange(desc(n)) %>%
  ggplot(aes(n)) + geom_histogram() + scale_x_continuous("Number of times a building is included\nas an exposure")
(data %>% group_by(Institution, BuildingId) %>% filter(case=="Case") %>% summarise(n=n()))$n %>% 
  hist(main="Distribution of number of times\na building is included as a case",
       xlab="n")

