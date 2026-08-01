# Sophia Tan 2/26/24
# Identify infections and controls that meet study criteria

source(here::here("0-config.R"))

# load testing and infection data
inf_full <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv")

# load housing data
housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/housing_full_pandemic_051323-03182026.csv")

# keep only pandemic housing data
housing <- housing %>% filter(Night>="2020-03-01")
gc()

# get list of residents that are eligible for inclusion based on housing requirement (must have been incarcerated by March 2020)
residents <- (housing %>% group_by(ResidentId))$ResidentId %>% unique() #177319 residents incarcerated at any point 3/1/2020-12/15/2022
included <- (housing %>% group_by(ResidentId) %>% filter(min(Night)<"2020-04-01"))$ResidentId %>% unique()
excluded <- (housing %>% group_by(ResidentId) %>% filter(min(Night)>="2020-04-01"))$ResidentId %>% unique()

# filter housing data to be used to identify roommates
housing_relevant <- housing %>% filter(Night >= "2020-11-20")
rm(housing)
gc()

housing_relevant <- housing_relevant %>% group_by(Night, Institution, BuildingId, RoomId) %>% mutate(n=n())
# housing_relevant <- housing_relevant %>% ungroup() %>% mutate(Day=Night+1) # housing defined by location at night - housing day is therefore morning/day after
gc()

housing_relevant_building <- housing_relevant %>% group_by(Institution, BuildingId, Day) %>% summarise(n=n())

# #### housing requirements #### 
# # fill in days for roommate definitions
# # in the main analysis, we require that cases and controls co-reside with one person for the entire preceding period 3-6 days prior to test collection
# # we conduct sensitivity analyses with 3 day, 0-6 days, and 6-9 days windows
min_days <- 3
max_days <- 6
num_days <- max_days-min_days+1

#### identify cases ####
# filter infections so only include confirmed infections during study period
inf <- inf_full %>% filter(Day>="2020-12-01") %>%
  select(ResidentId, num_pos, Day)
inf

# cases must have been incarcerated before 4/1/2020
inf_eligible <- inf %>% filter(ResidentId %in% included) # 52075 eligible cases 

# join with housing data to check roommate requirements
inf_housing_full <- inf_eligible %>% left_join(housing_relevant, by=c("ResidentId")) %>% 
  rename("Day"="Day.y", "inf.Day"="Day.x") %>% 
  filter(inf.Day-Day<=max_days & inf.Day-Day>=min_days) %>% # filter for days within specified preceding period (i.e. 3-6 days)
  select(!c(Night)) %>% 
  group_by(ResidentId, num_pos) %>% 
  filter(n()==num_days) # make sure resident has housing data for all days in preceding period (163 missing any/all housing data)

# find nightly roommate(s) for each case
inf_housing_full_withroommate <- inf_housing_full %>% left_join(housing_relevant %>% rename("Roommate"="ResidentId") %>% select(Roommate, Institution, BuildingId, RoomId, Day))
inf_housing_full_withroommate <- inf_housing_full_withroommate %>% filter(n==1 | Roommate != ResidentId) # keep row if resident is living alone, otherwise keep only roommates

inf_housing_full_withroommate <- inf_housing_full_withroommate %>% group_by(ResidentId, num_pos) %>%
  arrange(ResidentId, num_pos, Day)

# inf_housing_full_withroommate %>% filter(all(n>2)) # 17573 cases in dorms during prior 3-6 days
inf_housing_full_withroommate %>% filter(any(n==1)) # 11890 cases are in quarantine/isolation at any point during preceding period

possible_dorm <- inf_housing_full_withroommate %>% filter(all(n>2)) # %>% filter(all(n==first(n))) %>% 

possible_dorm <- possible_dorm %>% # 420 move around
  filter(all(Institution==first(Institution))) %>% # make sure case doesnt move buildings during preceding period since case/controls will be matched by building
  filter(all(BuildingId==first(BuildingId))) %>% 
  filter(all(RoomId==first(RoomId)))

# save cases in dorms - will need to change name based on time definition
write_csv(possible_dorm, "D:/CCHCS_premium/st/indirects/spatial/cases6-9daydorm-may-032326.csv")


two_person_building <- inf_housing_full_withroommate %>% # 17933 cases 
  filter(all(n==2)&all(Roommate==first(Roommate))&all(Institution==first(Institution))&all(BuildingId==first(BuildingId))) %>%
  filter(first(Roommate)%in% included) %>%
  select(!n)  %>%
  left_join(housing_relevant_building) %>% mutate(n_mean=mean(n)) %>%
  summarise_all(first)

# save cases in two-person rooms in a larger building - will need to change name based on time definition
write_csv(two_person_building, "D:/CCHCS_premium/st/indirects/spatial/cases6-9daybuilding-2person-may-032326.csv")



#### identify controls ####
# tests during study period (includes positive and negative)
testing <- read_csv("D:/CCHCS_premium/st/cleaned-data/complete_testing_data051324.csv") 
testing <- testing %>% group_by(ResidentId, num_pos) %>% mutate(last_inf=if_else(num_pos==0, NA, min(Day))) # new column for when most recent infection was
testing <- testing %>% filter(Day >= "2020-12-01") 

# residents must have been incarcerated before 4/1/2020
testing_eligible <- testing %>% filter(Result=="Negative") %>% ungroup() %>% filter(ResidentId %in% included) #2418252 tests among residents 

# control cannot have had an infection within the last 90 days
testing_eligible <- testing_eligible %>% filter(Result=="Negative") %>% 
  filter(num_pos==0|Day-last_inf>90) # no prior infection or infection > 90 days ago # 2314257 included

# control also cannot have a new infection in the following 14 days after test collection
inf_full <- inf_full %>% 
  select(ResidentId, Day) %>% rename(new.inf=Day)
remove <- testing_eligible %>% left_join(inf_full, "ResidentId") %>%
  filter(new.inf>Day & new.inf-Day<14) %>%
  select(ResidentId, Day) %>% mutate(remove=1)
testing_eligible <- testing_eligible %>% left_join(remove) %>% filter(remove%>%is.na()) %>% select(!remove)

testing_eligible  <- testing_eligible  %>% select(!c(Result, pcr, antigen, unknown, last_inf))

gc()

# data is too big to test all at once, so loop through tests in groups of 25000 negative tests
# keep track of reasons why controls are excluded for different study criteria
test_final <- NULL # has controls that meet all inclusion criteria
building_final <- NULL
two_person_final <- NULL
dorm_person_final <- NULL

for(i in 0:floor(nrow(testing_eligible)/25000)) {
  gc()
  
  testing_sub <- testing_eligible[max(1,(i*25000)):min(((i+1)*25000-1),nrow(testing_eligible)),]
  test_housing_full <- testing_sub %>% left_join(housing_relevant, by=c("ResidentId")) 
  
  test_housing_full <- test_housing_full %>% 
    rename("Day"="Day.y", "test.Day"="Day.x") %>%
    filter(test.Day-Day<=max_days & test.Day-Day>=min_days) %>% 
    group_by(ResidentId, test.Day) %>%
    filter(n()==num_days) %>%
    select(!c(Night)) 
  
  test_housing_full_withroommate <- test_housing_full %>% left_join(housing_relevant %>% rename("Roommate"="ResidentId") %>% select(Roommate, Institution, BuildingId, RoomId, Day))
  test_housing_full_withroommate <- test_housing_full_withroommate %>% filter(n==1 | Roommate != ResidentId)
  
  dorm <- test_housing_full_withroommate %>% group_by(ResidentId, test.Day) %>% 
    filter(all(n>2)) %>% 
    arrange(ResidentId, test.Day, Day) 
  
  dorm <- dorm %>%
    filter(all(Institution==first(Institution))) %>% # make sure case doesnt move buildings during preceding period since case/controls will be matched by building
    filter(all(BuildingId==first(BuildingId))) %>% 
    filter(all(RoomId==first(RoomId)))
  
  test_final <- test_final %>% rbind(dorm %>% group_by(ResidentId, test.Day) %>% summarise_all(first))
  
  two_person_check <- test_housing_full_withroommate %>%
    filter(all(n==2)&all(Roommate==first(Roommate))&all(Institution==first(Institution))&all(BuildingId==first(BuildingId))) %>%
    filter(first(Roommate)%in% included) %>%
    select(!n)  %>%
    left_join(housing_relevant_building) %>% mutate(n_mean=mean(n)) %>%
    summarise_all(first)
  two_person_final <- rbind(two_person_final, two_person_check)
}

test_final <- test_final %>% group_by(ResidentId, test.Day) %>% summarise_all(first)

# save data - change names based on time period
write_csv(test_final, "D:/CCHCS_premium/st/indirects/spatial/controls6-9daydorm-may-032326.csv")
write_csv(two_person_final, "D:/CCHCS_premium/st/indirects/spatial/controls6-9daybuilding-2person-may-032326.csv")



