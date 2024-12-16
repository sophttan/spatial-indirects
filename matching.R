# Sophia Tan 2/27/24
# Match infections and controls
# Primary analysis
# Exact matching on building and security level, time, infection and vaccine status (cases and controls only)
# Distance matching on age (case and control and roommates), risk (case and control and roommates), time since last infection and last vaccine (cases and controls only)

rm(list=ls())
gc() 

library(tidyverse)
library(readr)
library(lubridate)
library(MatchIt)

housing <- NULL
for(i in 1:4){
  housing <- rbind(housing, read_csv(paste0("D:/CCHCS_premium/st/leaky/raw-data/housing_subset", i,".csv")))
}
# keep only pandemic housing data
housing <- housing %>% filter(Night>="2021-12-01") %>% filter(Night <= "2022-12-15") %>% mutate(Day=Night+1)
gc()

inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15")
vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") %>% filter(Date_offset <= "2022-12-15")
housing_inf <- housing %>% full_join(inf) %>% full_join(vaccine %>% select(ResidentId, num_dose, Date_offset), by=c("ResidentId", "Day"="Date_offset"))
housing_inf <- housing_inf %>% group_by(ResidentId) %>% arrange(Day) %>% fill(num_pos, num_dose, .direction="down")
housing_inf <- housing_inf %>% 
  group_by(ResidentId, num_pos) %>% 
  mutate(last_inf=if_else(Day==min(Day), num_pos-1, num_pos)) %>%
  group_by(ResidentId, num_dose) %>%
  mutate(time_since_vacc=if_else(num_dose%>%is.na(),NA,as.numeric(Day-first(Day))))
housing_inf <- housing_inf %>%
  left_join(inf %>% select(ResidentId, num_pos, Day) %>% rename("last_inf_Day"="Day"), by=c("ResidentId", "last_inf"="num_pos"))

building_recent_inf <- housing_inf %>% 
  mutate(has_prior_inf=!last_inf%>%is.na()&last_inf>0&Day-last_inf_Day>14,
         time_since_inf=as.numeric(Day-last_inf_Day))
building_recent_inf <- building_recent_inf %>% filter(Night>="2021-12-01") %>%
  group_by(Institution, BuildingId, Day) %>%
  summarise(prop_prior_inf=mean(has_prior_inf),
            prop_recent_inf=sum(has_prior_inf&time_since_inf<=182)/n(),
            prop_recent_vacc=sum(time_since_vacc<=182,na.rm=T)/n())

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/case_control_building2person.csv")
data <- data %>% mutate(prop_recent_inf.scale=scale(prop_recent_inf,T,T)*2)

data <- data %>% left_join(building_recent_inf, by=c("Institution", "BuildingId", "test.Day"="Day"))
# inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15") %>%
#   select(ResidentId, Day) %>% rename(new.inf.roommate=Day)
# data <- data %>% left_join(inf, by=c("Roommate"="ResidentId")) %>%
#   group_by(ResidentId, test.Day) %>% 
#   mutate(current.inf=new.inf.roommate-test.Day>=-14&new.inf.roommate-test.Day<=4) %>%
#   mutate(current.inf=if_else(is.na(current.inf), F, current.inf)) %>%
#   mutate(new.inf.roommate=if_else(!current.inf, NA, new.inf.roommate)) %>%
#   arrange(ResidentId, test.Day, new.inf.roommate) %>% summarise_all(first)

# function that generates pairwise distance matrix for cases and controls
# final distance matrix is n x n where n is number of rows of tbl (1 row per case/control)
# value in row 1, column 2 represents distance between resident in row 1 or tbl and resident in row 2 of tbl
# distance is Inf if match is not allowed (case and control are roommates or tests are >2 days apart)
# and otherwise distance is euclidean distance of scaled covariates 
# if include_time is T, distance includes time since infection and time since vaccination (primary analysis)
get_distance <- function(tbl, include_time=T, cutoff_size=0.2) {
  
  # generate distance matrix based on all covariates
  if(include_time) {
    dist_tbl <- dist(tbl %>% select(time_since_inf.scale, time_since_vacc.scale, risk.scale, age.scale), diag=T, upper=T) %>% as.matrix()
  } else {
    dist_tbl <- dist(tbl %>% select(risk.scale, age.scale), diag=T, upper=T) %>% as.matrix()
  }
  
  tbl <- tbl %>% mutate(label=1:n()) %>% select(label, ResidentId, RoomId, n_mean, test.Day) 
  
  # create table with n^2 number of rows (pairwise rows)
  tbl <- cross_join(tbl, tbl) %>% 
    mutate(roommates = RoomId.x==RoomId.y, # T if residents are roommates
           eligible=abs(test.Day.x-test.Day.y)%>%as.numeric(), # absolute number of days between test collection
           room_size = abs(n_mean.x-n_mean.y)/((n_mean.x+n_mean.y)/2))
           
  # create test day eligibility matrix
  test_matrix <- tbl%>% 
    select(label.x,label.y,eligible) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = eligible) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[test_matrix>2] <- Inf # set distance in distance matrix to be Inf if tests are more than 2 days apart
  
  # create roommate eligibility matrix
  roommate_matrix <- tbl%>% 
    select(label.x, label.y, roommates) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = roommates) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[roommate_matrix==T] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  # create room size eligibility matrix
  room_size_matrix <- tbl%>% 
    select(label.x, label.y, room_size) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = room_size) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[room_size_matrix>cutoff_size] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  dist_tbl
}


get_distance_building <- function(tbl, include_time=T, cutoff_size=0.2) {
  
  # generate distance matrix based on all covariates
  if(include_time) {
    dist_tbl <- dist(tbl %>% select(prop_recent_inf.scale, time_since_inf.scale, time_since_inf.roommate.scale, time_since_vacc.scale, time_since_vacc.roommate.scale, risk.scale, risk.roommate.scale, age.scale, age.roommate.scale), diag=T, upper=T) %>% as.matrix()
  } else {
    dist_tbl <- dist(tbl %>% select(risk.scale, risk.roommate.scale, age.scale, age.roommate.scale), diag=T, upper=T) %>% as.matrix()
  }
  
  tbl <- tbl %>% mutate(label=1:n()) %>% select(label, ResidentId, BuildingId, n_mean, test.Day, prop_recent_inf, prop_recent_vacc) 
  
  # create table with n^2 number of rows (pairwise rows)
  tbl <- cross_join(tbl, tbl) %>% 
    mutate(roommates = BuildingId.x==BuildingId.y, # T if residents are roommates
           eligible=abs(test.Day.x-test.Day.y)%>%as.numeric(), # absolute number of days between test collection
           # room_size = abs(n_room.x-n_room.y)/((n_room.x+n_room.y)/2),
           building_size = abs(n_mean.x-n_mean.y)/((n_mean.x+n_mean.y)/2),
           prop_recent_inf = abs(prop_recent_inf.x-prop_recent_inf.y)/((prop_recent_inf.x+prop_recent_inf.y)/2),
           prop_recent_vacc = abs(prop_recent_vacc.x-prop_recent_vacc.y))

  # create test day eligibility matrix
  test_matrix <- tbl%>% 
    select(label.x,label.y,eligible) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = eligible) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[test_matrix>2] <- Inf # set distance in distance matrix to be Inf if tests are more than 2 days apart
  
  # create roommate eligibility matrix
  roommate_matrix <- tbl%>% 
    select(label.x, label.y, roommates) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = roommates) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[roommate_matrix==T] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  # create room size eligibility matrix
  # room_size_matrix <- tbl%>% 
  #   select(label.x, label.y, room_size) %>% 
  #   pivot_wider(id_cols = label.x, names_from = label.y, values_from = room_size) %>% as.data.frame() %>% select(!label.x)
  # dist_tbl[room_size_matrix>cutoff_size] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  building_size_matrix <- tbl%>% 
    select(label.x, label.y, building_size) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = building_size) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[building_size_matrix>cutoff_size] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  # inf_matrix <- tbl%>% 
  #   select(label.x, label.y, prop_recent_inf) %>% 
  #   pivot_wider(id_cols = label.x, names_from = label.y, values_from = prop_recent_inf) %>% as.data.frame() %>% select(!label.x)
  # dist_tbl[inf_matrix>0.5] <- Inf # set distance in distance matrix to be Inf if residents are roommates
   
  vacc_matrix <- tbl%>% 
    select(label.x, label.y, prop_recent_vacc) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = prop_recent_vacc) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[vacc_matrix<0.1] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  dist_tbl
}

#### run matching #### 
# matching takes place iteratively for memory
# distance based matching takes place within exact matching strata (building and security level, vaccine status, prior infection)

# empty matched data
match <- NULL

# group data by exact strata
# summarise with number of controls and number of cases, give unique label (key) to strata
keys <- data %>% 
  group_by(Institution, num_dose_adjusted, has.prior.inf, dose.roommate.adjusted, has.prior.inf.roommate, level) %>% #, dose.roommate.adjusted, has.prior.inf.roommate
  summarise(control=sum(case!=1), case=sum(case==1)) %>% 
  ungroup() %>%
  mutate(key=1:n())

# remove strata where there are no controls or no cases (no matching possible)
keep <- keys %>% filter(control>0&case>0)
data <- data %>% left_join(keep %>% select(!c(control, case))) 


# matching ratio (can be changed)
# cases and control are matched 1:2 in primary analysis, matched 1:1 in sensitivity analysis
ratio <- 2


# iterate to conduct distance based matching for each exact strata
for (i in keep$key) {
  gc()
  for_matching_inst <- data %>% filter(key==i) %>% ungroup()
  for_matching_inst <- for_matching_inst %>% arrange(desc(case))
  
  # get distance matrix
  distance_matrix <- get_distance_building(for_matching_inst, include_time = T, cutoff_size = 0.2)
  
  # check for number of cases and number of controls
  num_cases <- sum(for_matching_inst$case==1)
  num_controls <- sum(for_matching_inst$case==0)
  
  # check if there are any valid matches (any distance that is not Inf) and skip to next strata if no possible matches
  no_valid_matches <- all(distance_matrix[(num_cases+1):nrow(for_matching_inst),1:num_cases]%>%is.infinite())
  if(no_valid_matches) {next}
  
  ## edge cases that break matchit package function
  # if there is only 1 case, match all possible controls in order of distance (number of matches can be anywhere from 1 to ratio)
  if(num_cases==1) {
    for_matching_inst$distance <- distance_matrix[,1]
    
    num_match <- min(nrow(for_matching_inst%>%filter(!distance%>%is.infinite())), ratio) + 1
    for_matching_inst <- (for_matching_inst %>% arrange(desc(case), distance))[1:num_match,] %>% select(!distance)
    
    match <- rbind(match, cbind(id=1:num_match, subclass=rep(1, num_match), for_matching_inst))
    next
  }
  
  # if there is only 1 control, match control to closest case
  if(num_controls==1) {
    for_matching_inst$distance <- distance_matrix[,num_cases+1]
    
    for_matching_inst <- (for_matching_inst %>% arrange(case, distance))[1:2,] %>% select(!distance)
    
    match <- rbind(match, cbind(id=1:2, subclass=c(1,1), for_matching_inst))
    next
  }
  
  # if >1 case and >1 control, use matchit function
  matched_data <- matchit(case~Institution,
                          data = for_matching_inst, 
                          distance = distance_matrix, 
                          ratio=ratio)
  
  print(matched_data %>% summary())
  match <- rbind(match, matched_data %>% get_matches() %>% select(!weights))
}

match


#### duplicate residents in matches ####
# some cases are matched to the same resident multiple times
# if the resident has multiple negative tests that meet matching criteria
duplicate_controls <- match %>% group_by(key, subclass) %>% 
  filter(length(unique(BuildingId))!=n()) 
duplicate_controls

unmatched <- data %>% 
  left_join(match %>% select(key, ResidentId, test.Day) %>% mutate(matched=1)) %>% 
  filter(matched%>%is.na()) %>%
  ungroup() %>% select(!matched)


no_duplicates <- NULL
for (i in duplicate_controls$key%>%unique()) {
  gc()
  # keep only unmatched cases and controls 
  # valid matches (no repeated controls) are untouched (keep matching without replacement)
  for_matching_inst <- unmatched %>% 
    filter(key==i) 
  # add in all matches with duplicate controls
  for_matching_inst <- rbind(for_matching_inst, duplicate_controls %>% filter(key==i) %>% ungroup() %>% select(names(for_matching_inst)))
  for_matching_inst <- for_matching_inst %>% arrange(desc(case))
  
  # get distance matrix
  distance_matrix <- get_distance_building(for_matching_inst)
  
  # check for number of cases and number of controls
  num_cases <- sum(for_matching_inst$case==1)
  num_controls <- sum(for_matching_inst$case==0)
  
  # check for multiple eligible tests from same control
  # check distance matrix between cases and controls (ignore part of distance matrix that compares controls to each other)
  distance_matrix_cases_res <- cbind(BuildingId=for_matching_inst[(num_cases+1):nrow(for_matching_inst),]$BuildingId, distance_matrix[(num_cases+1):nrow(for_matching_inst),1:num_cases]) %>% as.data.frame()
  distance_matrix_cases_res <- distance_matrix_cases_res %>% 
    group_by(BuildingId) %>% 
    mutate_at(2:ncol(.),
              # change distance to inf if resident is eligible as control for a single case multiple times
              # if eligible multiple times, keep the test that is the best match
              function(x){if_else(1:n()==which.min(x),x,Inf)}) 
  
  # update distance in full matrix
  distance_matrix[(num_cases+1):nrow(for_matching_inst),1:num_cases] <- distance_matrix_cases_res[,2:ncol(distance_matrix_cases_res)]%>%as.matrix()
  distance_matrix[1:num_cases,(num_cases+1):nrow(for_matching_inst)] <- t(distance_matrix_cases_res[,2:ncol(distance_matrix_cases_res)]%>%as.matrix())
  
  # check if there are any valid matches (any distance that is not Inf) and skip to next strata if no possible matches
  no_valid_matches <- all(distance_matrix[(num_cases+1):nrow(for_matching_inst),1:num_cases]%>%is.infinite())
  if(no_valid_matches) {next}
  
  ## edge cases that break matchit package function
  # if there is only 1 case, match all possible controls in order of distance (number of matches can be anywhere from 1 to ratio)
  if(num_cases==1) {
    for_matching_inst$distance <- distance_matrix[,1]
    for_matching_inst <- for_matching_inst %>% arrange(desc(case), distance) 
    
    num_match <- min(nrow(for_matching_inst%>%filter(case==0&!distance%>%is.infinite())), ratio) 
    for_matching_inst <- for_matching_inst[1:(num_match+1),] %>% select(!distance)
    
    no_duplicates <- rbind(no_duplicates, cbind(id=1:(num_match+1), subclass=rep(1,num_match+1), for_matching_inst))
    next
  }
  
  # if >1 case and >1 control, use matchit function
  matched_data <- matchit(case~Institution,
                          data = for_matching_inst, 
                          distance = distance_matrix, 
                          ratio=ratio)
  
  print(matched_data %>% summary())
  no_duplicates <- rbind(no_duplicates, matched_data %>% get_matches() %>% select(!weights))
}

# relabel match groups to be unique across all institutions (subclass currently 1:n within exact strata (keys))                                                                                 
full_match <- match %>% group_by(key, subclass) %>% 
  filter(length(unique(BuildingId))==n()) %>% mutate(duplicate=F) %>% 
  ungroup() %>%
  rbind(no_duplicates %>% mutate(duplicate=T))
matched_keys <- full_match %>%
  group_by(key, subclass, duplicate) %>% 
  group_keys() %>% mutate(group = 1:n())
full_match <- full_match %>% left_join(matched_keys) %>% mutate(id=1:n())

# check that case and controls have test within 2 days and case and controls are not roommates
full_match %>% group_by(group) %>% arrange(group, desc(case)) %>% 
  filter(any(abs(test.Day[2:n()]-first(test.Day))>2))

# check that case and controls have test within 2 days and case and controls are not roommates
full_match %>% group_by(group) %>% arrange(group, desc(case)) %>% 
  filter(any(BuildingId[1]==BuildingId[2:n()]))

# check that case and controls have test within 2 days and case and controls are not roommates
full_match %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(n()==3) %>%
  filter(BuildingId[2]==BuildingId[3])

full_match %>% select(group, case, test.Day, Institution, BuildingId, n_mean, has.prior.inf, num_dose_adjusted, has.prior.inf.roommate, dose.roommate.adjusted)


# change file path based on matching specifications
# primary analysis saves as matched_building_3_7days-12matching-[date].csv
full_match %>% select(!c(n, Day, Night)) %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building2person_matchinfvacc_120524.csv")

