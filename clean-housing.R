# Sophia Tan 12/15/23
# Clean nightly housing data 5/26/23

rm(list=ls())
gc() 

library(tidyverse)
library(readr)
library(lubridate)

setwd("D:/CCHCS_premium/CDCR Data/May 26 2023 Data/")

nh <- read.table("NightlyHousing_20230526.csv", sep = ";", header=T, nrows = 150000000)


chunk_size <- 5000000 # the larger the chunk the more RAM it'll take but the faster it'll go 
skip_size <- 20*chunk_size

i <- 0 # set i to 0 as it'll increase as we loop through the chunks

cols <- read.table("NightlyHousing_20230526.csv",sep=";",header = T,nrows = 1)%>%names()


library(sqldf)

query_string <- "select Night,ResidentId,RoomId,Institution,FacilityId,BuildingId,HousingProgram,ActivityCohortId,RoomType from file where Night >= '2020-03-01' and Night <= '2022-12-15'"
nh <- read.csv.sql(file = "NightlyHousing_20230526.csv", sep=";", sql = query_string)

#or rather than saving all of the raw data in f, you may want to perform a sum

f_sum <- read.csv.sql(file = "f.csv",
                      sql = "select sum(Value) from file where City=='Cambridge' " )

repeat {
  print(i)
  
  # things to do only on the first read-through 
  if(i==0){
    # read in columns only on the first go
    # grab_header <- TRUE
    # load the chunk
    tmp_chunk <- read.table("NightlyHousing_20230526.csv",sep=";",nrows = 10,skip=skip_size,col.names = cols,
                            colClasses = c("Date", "numeric","numeric","numeric","character","numeric","numeric",
                                           "numeric","numeric","numeric","character","numeric","numeric","numeric"))
    
    # subset only to desired criteria
    tmp_chunk_keep <- tmp_chunk[,"Night"] >= "2020-03-01" & tmp_chunk[,"Night"] <= "2022-12-15"
    
    # initiate container for desired data
    nh <- tmp_chunk[tmp_chunk_keep,] %>% select(!c(BunkId, BedLevel, FloorNumber, RoomCapacity, BunkCapacity)) # save desired subset in initial container
    # cols <- colnames(nh) # save column names to re-use on next chunks
  }
  
  # things to do on all subsequent non-first chunks
  else if(i>0){
    grab_header=FALSE
    tmp_chunk <- read.table("NightlyHousing_20230526.csv",sep=";",nrows = chunk_size,header=grab_header,skip=skip_size,col.names=cols,
                            colClasses = c("Date", "numeric","numeric","numeric","character","numeric","numeric",
                                           "numeric","numeric","numeric","character","numeric","numeric","numeric"))
    gc()
    
    # set stopping criteria for the loop
    # when it reads in 0 rows, exit loop
    if(nrow(tmp_chunk)==0){break}
    
    # subset only to desired criteria
    tmp_chunk_keep <- tmp_chunk[,"Night"] >= "2020-03-01" & tmp_chunk[,"Night"] <= "2022-12-15"
    
    # append to existing dataframe
    nh <- rbind(nh, tmp_chunk[tmp_chunk_keep,]%>% select(!c(BunkId, BedLevel, FloorNumber, RoomCapacity, BunkCapacity)))
  }
  # add 1 to i to avoid the things needed to do on the first read-in
  i<-i+1
  skip_size <- skip_size+chunk_size
  
  print(tail(nh))
}

nhfirst <- nh
nh %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/housing_full_pandemic033125.csv")

# check out the results
head(nh)

security <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/cleaned_security_data021324.csv") 

min(nh_after_3_1_2020$Night)
max(nh_after_3_1_2020$Night)

# keep only data during pandemic and study period
nh_after_3_1_2020 <- nh %>% filter(Night >= "2020-03-01" & Night <= "2022-12-15")
rm(nh)
gc()

names(nh_after_3_1_2020)

nh_after_3_1_2020 <- nh_after_3_1_2020 %>% mutate(Night=as.Date(Night), Day=Night+1)

nh_with_security <- nh_after_3_1_2020 %>% left_join(security, by="ResidentId")
nh_with_security <- nh_with_security %>% 
  mutate(has_level=if_else(Day>=Starting&(Ending%>%is.na()|Day<Ending), T, F)) 

nh_with_security_clean <- nh_with_security %>%
  group_by(ResidentId, Day) %>%
  filter(all(!has_level)|has_level) %>% summarise_all(first)
nh_with_security_clean %>% group_by(Institution, BuildingId, level) %>% summarise(n=n())

nh_with_security_clean <- nh_with_security_clean %>%
  mutate(hp_group=case_when(HousingProgram %in% general_housing~"G",
                            HousingProgram %in% medical~"M",
                            HousingProgram %in% reception~"R",
                            HousingProgram %in% sensitive~"S",
                            HousingProgram %in% work~"W"))

nh_with_security_clean %>% 
  group_by(Institution, BuildingId, Day, level) %>% 
  summarise(n=n(), HousingProgram=list(unique(hp_group))) %>%
  group_by(Institution, BuildingId, Day) %>% mutate(prop_level=n/sum(n)) %>%
  group_by(Institution, BuildingId, level) %>% 
  summarise(all_HP_same=all(HousingProgram==HousingProgram[1]), HousingProgram=first(HousingProgram), prop_level=mean(prop_level))
  


nh_after_3_1_2020 %>% group_by(Institution, FacilityId) %>% summarise(unique(HousingProgram)) %>% view()

nh_after_3_1_2020 %>% group_by(Institution, FacilityId, BuildingId, HousingProgram) %>% 
  summarise(n=n()) %>% 
  group_by(Institution, FacilityId, BuildingId) %>% 
  mutate(unique_programs=n()) %>% 
  view()

general_housing <- c("PF","VAR","FV","GP")
medical <- c("OHU","CTC","EOP","PIP","FLX","ICF","MCB","HSP","PSU")
work<-c("FH","WC","CMP")
sensitive <- c("SNY","ASU","DR","SHU","SRH","PHU","LRH","RGP")
reception <- c("THU","RC")

solid_80s <- c(1,2,3,6,7,8,13,16,19,20,21,22,23,24,25,26,27,28,29,31,33,34,35)
solid_40s <- c(4,5,10,15,17,30)
barred_unknown <- c(9,11,12,14,18,32)

# general <- c(1,2,3,7,10,15,16,18,20,23,26,31,34)
# institution_reception <- c(4,9,11,14,24,27,30,32,35)
# medical <- c(6,8,12)
# high_security <- c(5,13,19,21,22,25,28,29,33)

nh_after_3_1_2020 <- nh_after_3_1_2020 %>% 
  mutate(inst_group=case_when(Institution %in% solid_80s|Institution %in% solid_40s~"S",
                              Institution %in% barred_unknown~"B"),
         hp_group=case_when(HousingProgram %in% general_housing|HousingProgram %in% sensitive|HousingProgram %in% work~"G",
                            HousingProgram %in% medical~"M",
                            HousingProgram %in% reception~"R"))

summary_data <- nh_after_3_1_2020 %>% group_by(Institution, inst_group, BuildingId, hp_group) %>% group_keys()
summary_data %>% group_by(Institution, BuildingId) %>% filter(n()>1)
excluded_buildings <- summary_data %>% group_by(Institution, BuildingId) %>% filter(n()>1) %>% group_keys()
included_buildings <- summary_data %>% group_by(Institution, BuildingId) %>% filter(n()==1)
included_buildings_labeled <- included_buildings %>% group_by(inst_group, hp_group) %>% mutate(housing_label=cur_group_id())
included_buildings_labeled %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/housing_labels_group.csv")

nh_after_3_1_2020 <- nh_after_3_1_2020 %>%
  mutate(inst_group=case_when(Institution %in% general~"G",
                              Institution %in% institution_reception~"R",
                              Institution %in% medical~"M",
                              Institution %in% high_security~"H"))

nh_after_3_1_2020 %>% group_by(Institution, FacilityId, HousingProgram) %>% summarise(inst_group=first(inst_group), n=n()) %>% view()

# remove data if missing housing info
nh_after_3_1_2020 <- nh_after_3_1_2020 %>% filter(!BuildingId %>% is.na())

# update roomtypes (leftover cleaning from a different analysis - not needed for this one)
nh_after_3_1_2020_roomtypes <- nh_after_3_1_2020 %>% group_by(Institution, RoomId, RoomType) %>% 
  summarise(n=n()) %>%
  group_by(Institution, RoomId) %>% filter(!RoomType %>% is.na()) %>% 
  arrange(Institution, RoomId, desc(n)) %>% select(!n) %>%
  distinct(Institution, RoomId, .keep_all = T)

nh_after_3_1_2020 <- nh_after_3_1_2020 %>% left_join(nh_after_3_1_2020_roomtypes, by=c("Institution", "RoomId"))
nh_after_3_1_2020 <- nh_after_3_1_2020 %>% 
  select(!RoomType.x) %>% rename("RoomType"="RoomType.y") 

nh_after_3_1_2020_testroomtypes <- nh_after_3_1_2020 %>% group_by(Institution, RoomId, Night) %>% 
  summarise(RoomType=first(RoomType), n=n())
nh_after_3_1_2020_testroomtypes <- nh_after_3_1_2020_testroomtypes %>% mutate(roomtype_simple=if_else(n<3, "Cell", "Dorm"))
nh_after_3_1_2020_testroomtypes %>% group_by(RoomType) %>% summarise(sum(n>2)/n()) # almost all cells and rooms have <3 people and almost all dorms have >3 people

nh_after_3_1_2020 <- nh_after_3_1_2020 %>% 
  mutate(RoomType.simple=case_when(RoomType%in%c(1,2,4,6)~0,
                                   RoomType%in%c(3,5)~1,
                                   T~NA))

# Residents without RoomType data (n=2 with ResidentIds 1629006254 1630486718)
(nh_after_3_1_2020 %>% filter(Night>="2021-12-15"&RoomType%>%is.na()))$ResidentId %>% unique()

# split raw housing data into four groups for memory
residents <- nh_after_3_1_2020$ResidentId%>%unique()
residents <- data.frame(ResidentId = residents,
                        group = rep(1:4, length.out=length(residents)))

nh_after_3_1_2020 <- nh_after_3_1_2020 %>% left_join(residents)

list_housing_data <- nh_after_3_1_2020 %>% group_by(group) %>% group_split()

for(i in 1:4){
  write_csv(list_housing_data[[i]]%>%select(!group),paste0("D:/CCHCS_premium/st/leaky/raw-data/housing_subset", i,".csv"))
}


# load housing data
housing <- NULL
for(i in 1:4){
  housing <- rbind(housing, read_csv(paste0("D:/CCHCS_premium/st/leaky/raw-data/housing_subset", i,".csv")))
}
# keep only pandemic housing data
housing <- housing %>% filter(Night>="2020-03-01") %>% filter(Night <= "2022-12-15")
gc()

first_incarcerated <- housing %>% 
  group_by(ResidentId) %>%
  summarise(first=min(Night))

first_incarcerated %>% filter(first<"2020-04-01")
first_incarcerated %>% filter(first>="2020-04-01") # 54986 residents incarcerated on or after 4/1/2020

first_incarcerated %>% filter(first>="2020-04-01") %>% 
  ggplot(aes(first)) + geom_histogram() + 
  scale_x_date("Date incarcerated", date_breaks = "2 month") + 
  scale_y_continuous("Number of residents") +
  theme(axis.text.x = element_text(angle=90))


new <- housing %>% filter(ResidentId %in%(first_incarcerated %>% filter(first>="2020-04-01"))$ResidentId)

new_housing <- new %>% group_by(ResidentId, Institution, BuildingId) %>% 
  summarise(n=n()) %>% 
  group_by(ResidentId) %>% filter(n==max(n))

new_housing%>%ggplot(aes(Institution)) + geom_bar() + scale_y_continuous("Number of residents") + labs(title="Distribution of residents incarcerated after March 2020")
(new_housing$Institution%>%table())/nrow(new_housing)*100
