# Sophia Tan 12/15/23
# Clean nightly housing data 5/26/23

rm(list=ls())
gc() 

library(tidyverse)
library(readr)
library(lubridate)
library(sqldf)

setwd("D:/CCHCS_premium/CDCR Data/May 26 2023 Data/")

query_string <- "select ResidentId,Day,ActivityType,Detail,ActivityMinutes,PersonContactMinutes,PersonContacts from file where Day >= '2020-11-01' and Day <= '2022-12-16'"
activity <- read.csv.sql(file = "Activity_20230526.csv", sep=";", sql = query_string)

activity <- activity %>% select(!Detail)
activity

activity_total <- activity %>% group_by(ResidentId, Day) %>% summarise(activities=paste(ActivityType, collapse="|"), ActivityMinutes=sum(ActivityMinutes,na.rm=T))
activity_total

write_csv(activity_total, "D:/CCHCS_premium/st/indirects/spatial/activity_full.csv")
