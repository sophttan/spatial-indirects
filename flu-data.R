library(tidyverse)
library(readr)
library(lubridate)

setwd("D:/CCHCS_premium/CDCR Data/May 26 2023 Data/")

###### COVID Infection Data ######
vacc <-  read_delim("Immunization_20230526.csv", delim=";")
vacc$Vaccine%>%unique()

vacc_influenza <- vacc %>% filter(grepl("influenza", Vaccine))
vacc_influenza <- vacc_influenza %>% filter(Result=="Received")
vacc_influenza %>% filter(Date>="2020-01-01") %>% ggplot(aes(Date)) + geom_histogram(aes(y=..density..))

vacc_influenza_period <- vacc_influenza %>% filter(Date <= "2022-12-15") %>% rename(flu.date=Date) %>% select(ResidentId, flu.date)
vacc_influenza_period <- vacc_influenza_period %>% mutate(flu.date.effective=flu.date+14, Day=flu.date.effective) %>% select(!flu.date)

housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-050125.csv")

housing <- housing %>% full_join(vacc_influenza_period, by=c("ResidentId", "Day"))
housing <- housing %>% arrange(ResidentId, Day) %>% group_by(ResidentId) %>% fill(flu.date.effective, .direction="down")
housing <- housing %>% mutate(time_since_flu = as.numeric(Day-flu.date.effective))

activity_total <- read_csv("D:/CCHCS_premium/st/indirects/spatial/activity_full.csv")

housing <- housing %>% left_join(activity_total%>%mutate(Day=as.Date(Day)), by=c("ResidentId", "Day"))

rm(activity_total, vacc, vacc_influenza, vacc_influenza_period)
gc()
housing %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-050525.csv")


