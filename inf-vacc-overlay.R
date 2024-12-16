# Sophia Tan 2/26/24
# Identify infections and controls that meet study criteria

rm(list=ls())
gc() 

library(tidyverse)
library(readr)
library(lubridate)


# load vaccine and infection data
inf_full <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv")
vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") 

# load housing data
housing <- NULL
for(i in 1:4){
  housing <- rbind(housing, read_csv(paste0("D:/CCHCS_premium/st/leaky/raw-data/housing_subset", i,".csv")))
}
# keep only pandemic housing data
housing <- housing %>% filter(Night>="2020-03-01") %>% filter(Night <= "2022-12-15")
gc()

# filter housing data to be used to identify roommates
housing_relevant <- housing %>% filter(Night >= "2021-09-01") %>% mutate(Day=Night+1)
rm(housing)
gc()

building_day_size <- housing_relevant %>% group_by(Day, Institution, BuildingId) %>% summarise(n=n())

housing <- housing_relevant %>% left_join(inf_full, by=c("ResidentId", "Day"))

housing <- housing %>% full_join(vaccine %>% select(ResidentId, Date_offset, num_dose, full_vacc), 
                                 by=c("ResidentId", "Day"="Date_offset"))

housing %>% head(1000) %>% select(ResidentId, Day, num_dose)

housing <- housing %>% arrange(ResidentId, Day)

# housing <- housing %>% group_by(ResidentId) %>% fill(num_dose, full_vacc, .direction="down")

housing <- housing %>% mutate(num_dose_adjusted=case_when(num_dose%>%is.na()|num_dose==0~NA,
                                                          num_dose<full_vacc~1,
                                                          num_dose==full_vacc~2,
                                                          num_dose-full_vacc==1~3,
                                                          T~4))

gc()

housing %>% select(ResidentId, Day, num_dose, num_dose_adjusted, full_vacc) %>% head(1000) %>% view()

housing_final <- housing %>% filter(Night >= "2021-09-01") %>% filter(Night <= "2022-12-15")
housing_final
housing_final %>% select(ResidentId, Day, num_dose, num_dose_adjusted, full_vacc) %>% head(1000) %>% view()


building_summary <- housing_final %>%
  group_by(Institution, BuildingId, Day) %>% 
  summarise(n=n(), 
            vaccine=sum(!num_dose_adjusted%>%is.na()),
            infection=sum(!num_pos%>%is.na()))
building_summary

building_summary %>% filter(Institution==1&BuildingId==-426688450) %>%
  ggplot(aes(Day)) + 
  geom_line(aes(y=vaccine, color="Vaccine")) + 
  geom_line(aes(y=infection, color="Infection")) + 
  scale_y_continuous("Number of new infections or new vaccines") +
  theme(legend.title = element_blank()) 

keys <- building_summary %>% filter(Institution==20) %>% group_keys()
pdf(here::here("figures/inf_vacc_inst20_building.pdf"))
for (i in 1:nrow(keys)) {
  (building_summary %>% filter(Institution==keys$Institution[i]&BuildingId==keys$BuildingId[i]) %>%
    {ggplot(data=., aes(Day)) + 
    geom_line(aes(y=vaccine, color="Vaccine")) + 
    geom_line(aes(y=infection, color="Infection")) + 
    scale_y_continuous("Number of new infections or new vaccines") +
    labs(title=paste("Institution", keys$Institution[i], "Building", keys$BuildingId[i]),
         subtitle=paste("n =", round(mean(.$n)))) + 
    theme(legend.title = element_blank())})%>%print()
}
dev.off()

pop_summary <- housing_final %>%
  group_by(Day) %>% 
  summarise(n=n(), 
            vaccine=sum(!num_dose_adjusted%>%is.na()),
            infection=sum(!num_pos%>%is.na()))
pop_summary %>% 
  ggplot(aes(Day)) + 
  geom_line(aes(y=vaccine, color="Vaccine")) + 
  geom_line(aes(y=infection, color="Infection"))


d <- building_summary %>% filter(Day<="2022-03-01") %>% group_by(Institution, BuildingId) %>%
  summarise(n=round(mean(n)), vaccine=sum(vaccine), infection=sum(infection)) %>%
  mutate(vacc=vaccine/n*100,
         inf=infection/n*100)
ggplot(d, aes(vacc, inf)) + geom_point() + geom_abline()

d %>% filter(inf/vacc>2)

keys <- building_summary %>% group_keys()
pdf(here::here("figures/inf_vacc_movement.pdf"))
for (i in 1:nrow(keys)) {
  subset <- housing_final %>% group_by(ResidentId) %>% 
    filter(Institution==keys$Institution[i] & BuildingId==keys$BuildingId[i])
  subset_keys <- subset %>% group_by(Institution, BuildingId) %>% group_keys() %>% mutate(label=1:n())
  subset <- subset %>% full_join(subset_keys)
  subset <- subset %>% group_by(ResidentId) %>%  
    mutate(color=match(label, unique(label))) %>%
    ungroup() %>%
    mutate(ResidentId=match(ResidentId, unique(ResidentId)))
  print(subset %>%
    ggplot(aes(Day, ResidentId, group=ResidentId, color=factor(color), shape="vaccine or infection")) + 
    scale_color_brewer(palette = "Paired") +
    geom_line(size=2) + 
    geom_point(data=. %>% filter(!num_dose%>%is.na()), aes(Day, ResidentId, group=ResidentId), shape=16, color="black") + 
    geom_point(data=. %>% filter(!num_pos%>%is.na()), aes(Day, ResidentId, group=ResidentId), shape=1, color="black") + 
    guides(color="none") +
    theme(legend.position = "bottom"))
  
}
dev.off()

random_residents <- sample(housing_final$ResidentId%>%unique(), 100)
