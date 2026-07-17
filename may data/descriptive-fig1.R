# Sophia Tan 3/4/24
# Plot figure 1

rm(list=ls())
gc()

library(tidyverse)
library(readr)
library(patchwork)
require(ggplot2)
require(cowplot)
require(ggh4x)
require(RColorBrewer)

inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv")
vaccines <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") 
# testing <- read_csv("D:/CCHCS_premium/st/cleaned-data/complete_testing_data051324.csv") 

# overlay testing and infection data
inf <- inf %>% 
  mutate(week=difftime(Day, as.Date("2020-03-01"), units="weeks")%>%as.numeric()%>%round()) 

inf_plot_group <- inf %>% group_by(week) %>% 
  summarise(Day=min(Day), inf=n()) 

# tests_plot <- testing %>% 
#   mutate(week=difftime(Day, as.Date("2020-03-01"), units="weeks")%>%as.numeric()%>%round()) 
# 
# tests_plot_group <- tests_plot %>% group_by(week) %>% 
#   summarise(Day=min(Day), resident_tests=n())
housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-may-032926.csv")
housing <- housing %>% select(ResidentId, Day, RoomId, Institution, BuildingId)
housing_vacc <- housing %>% full_join(vaccines%>%select(ResidentId, Date,num_dose,full_vacc), by=c("ResidentId","Day"="Date"))
housing_vacc <- housing_vacc %>% group_by(ResidentId) %>% arrange(ResidentId, Day) %>% fill(num_dose, full_vacc,.direction = "down")
housing_vacc_summary <- housing_vacc %>% group_by(Institution, BuildingId, Day) %>%
  summarise(any=sum(num_dose>=1,na.rm=T)/n()*100,
            full=sum(num_dose>=full_vacc,na.rm=T)/n()*100,
            one=sum(num_dose>full_vacc,na.rm=T)/n()*100,
            two=sum(num_dose>full_vacc+1,na.rm=T)/n()*100)

housing_vacc_summary_day <- housing_vacc_summary %>% filter(Day>="2020-03-20") %>%
  filter(!Institution%>%is.na()) %>% 
  group_by(Day) %>%
  select(!c(Institution, BuildingId)) %>% 
  summarise_all(.funs = list(median=median, Q1=~quantile(., probs = 0.25),
                             Q3=~quantile(., probs = 0.75)))

vacc <- housing_vacc_summary_day %>% ggplot(aes(as.POSIXct(Day), any_median)) +
  # geom_rect(xmin=as.POSIXct("2020-12-01"), xmax=as.POSIXct("2022-12-15"), ymin=0, ymax=100, fill="grey93", alpha=0.1) + 
  # annotate("text", x=as.POSIXct("2021-12-15"), y=95, label="Study period", size=3) + 
  geom_line(aes(color="Any vaccine")) + 
  geom_ribbon(aes(ymin = any_Q1, ymax=any_Q3, fill="Any vaccine"), alpha=.3) + 
  geom_line(aes(y=full_median, color="Primary series only")) + 
  geom_ribbon(aes(ymin = full_Q1, ymax=full_Q3, fill="Primary series only"), alpha=.3) +
  geom_line(aes(y=one_median, color="One booster")) + 
  geom_ribbon(aes(ymin = one_Q1, ymax=one_Q3, fill="One booster"), alpha=.3) +
  geom_line(aes(y=two_median, color="Two or more boosters")) + 
  geom_ribbon(aes(ymin = two_Q1, ymax=two_Q3, fill="Two or more boosters"), alpha=.3) +
  scale_x_datetime("Time", date_labels = "%b %y",date_breaks = "1 month", expand=c(0.01, 0.01), limits = as.POSIXct(c("2020-12-01", "2023-05-26"))) + 
  scale_y_continuous("COVID-19 vaccine coverage (%)", limits=c(0, 100), expand=c(0, 0)) +
  scale_color_brewer(palette = "Dark2", breaks=c("Any vaccine", "Primary series only", "One booster", "Two or more boosters")) + 
  scale_fill_brewer(palette = "Dark2", breaks=c("Any vaccine", "Primary series only", "One booster", "Two or more boosters")) + 
  guides(fill="none")+
  labs(subtitle="B") +
  theme(legend.position = "bottom",
        legend.key=element_blank(),
        panel.border = element_rect(fill=NA),
        axis.text.x = element_text(angle=90),
        legend.title=element_blank(),
        panel.background = element_blank(),
        text=element_text(size=16, family="Arial"))  


inf <- inf_plot_group %>% filter(Day>="2020-12-01") %>%
  ggplot(aes(as.POSIXct(Day), inf)) + 
  # geom_rect(xmin=as.POSIXct("2020-12-01"), xmax=as.POSIXct("2022-12-15"), ymin=0, ymax=6300, fill="grey93", alpha=0.1) + 
  # annotate("text", x=as.POSIXct("2021-12-15"), y=5800, label="Study period", size=3) + 
  geom_line() +
  scale_y_continuous(name="Weekly SARS-CoV-2 infections", 
                     limits=c(0,6000),
                     expand = expansion(mult=c(0, 0.01))) + 
  scale_x_datetime("Time", date_labels = "%b %y", 
                   date_breaks = "1 month", expand = c(0.01,0.01)) + #, limits = as.POSIXct(c("2020-12-01", "2022-05-26"))) + 
  labs(subtitle = "A") +
  theme(panel.border = element_rect(fill=NA),
        axis.text.x = element_text(angle=90, vjust=1),
        legend.position="none",
        panel.background = element_blank(),
        text=element_text(size=16, family="Arial")) 
inf/vacc
ggsave(here::here("figures/descriptive-fig.jpg"), height=9, width=7.5, dpi=300)
ggsave(here::here("figures/descriptive-fig.eps"), units="mm", width=180, height=200)

housing_room_size <- housing %>% 
  filter(Day>="2020-12-01") %>% filter(!Institution%>%is.na()) %>%
  group_by(Institution, BuildingId, RoomId, Day) %>% 
  summarise(room_n=n())
housing_building_size <- housing %>% 
  filter(Day>="2020-12-01") %>% filter(!Institution%>%is.na()) %>%
  group_by(Institution, BuildingId, Day) %>%
  summarise(building_n=n())
housing_room_size <- housing_room_size %>% group_by(Institution, BuildingId, RoomId) %>% summarise(room_n=mean(room_n)) 
housing_building_size <- housing_building_size %>% group_by(Institution, BuildingId) %>% summarise(building_n=mean(building_n))

housing_dorm_size <- housing_room_size %>% filter(room_n>=3)

p1 <- housing_dorm_size%>%ggplot(aes(room_n)) + geom_histogram() + 
  scale_y_continuous("Count", expand=expansion(mult = c(0, .05))) + 
  scale_x_continuous("Average dormitory size")+
  labs(subtitle = "C")+
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Helvetica")) 

p2 <- housing_building_size%>%ggplot(aes(building_n)) + geom_histogram() + 
  scale_y_continuous("Count", expand=expansion(mult = c(0, .05))) + 
  scale_x_continuous("Average building size")+
  labs(subtitle = "D")+
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Helvetica")) 

inf/vacc/(p1|p2)


inf/vacc
ggsave("D:/CCHCS_premium/st/covid-indirects/figures/inf_test.jpg", width=10, height=5, dpi=300)

p1
p2


vacc <- vacc_summary %>% ggplot(aes(Date, any_cum)) + 
  geom_line(aes(color="Any vaccine")) + 
  geom_line(aes(y=full_cum, color="Primary series only")) + 
  geom_line(aes(y=one_cum, color="One booster")) + 
  geom_line(aes(y=two_cum, color="Two or more boosters")) +
  scale_x_date("Time", date_labels = "%b %y",date_breaks = "2 month", expand=c(0.01, 0.01), limits = as.Date(c("2020-03-01", "2022-12-15"))) + 
  scale_y_continuous("Vaccination coverage (%)", limits=c(0, 100), expand=c(0, 0)) +
  scale_color_manual(values=colors, breaks=c("Any vaccine", "Primary series only", "One booster", "Two or more boosters")) + 
  labs(subtitle="B") + 
  theme(legend.position = "bottom",
        legend.key=element_blank(),
        panel.border = element_rect(fill=NA),
        axis.text.x = element_text(angle=90),
        legend.title=element_blank(),
        panel.background = element_blank(),
        text=element_text(size=10, family="Helvetica"))  

vacc
vacc <- vacc_summary %>% ggplot(aes(Date, any_cum)) + 
   geom_line(aes(color="Any vaccine")) + 
    geom_line(aes(y=full_cum, color="Primary series only")) + 
    geom_line(aes(y=one_cum, color="One booster")) + 
    geom_line(aes(y=two_cum, color="Two or more boosters")) +
  scale_x_date("Time", date_labels = "%b %y", 
                   date_breaks = "1 month", expand = c(0.01,0.01)) + #, limits = as.POSIXct(c("2020-12-01", "2022-05-26"))) + 
  scale_y_continuous("Vaccination coverage (%)", limits=c(0, 100), expand=c(0, 0)) +
    scale_color_manual(values=colors, breaks=c("Any vaccine", "Primary series only", "One booster", "Two or more boosters")) + 
    labs(subtitle="B") + 
    theme(legend.position = "bottom",
          legend.key=element_blank(),
          panel.border = element_rect(fill=NA),
          axis.text.x = element_text(angle=90),
          legend.title=element_blank(),
          panel.background = element_blank(),
          text=element_text(size=13, family="Arial"))  

vacc
ggsave(here::here("figures/vaccination.jpg"), width=8, height=4, dpi=300)

