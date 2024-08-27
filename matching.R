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

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/case_control_building2person.csv")
inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15") %>%
  select(ResidentId, Day) %>% rename(new.inf.roommate=Day)
data <- data %>% left_join(inf, by=c("Roommate"="ResidentId")) %>%
  group_by(ResidentId, test.Day) %>% 
  mutate(current.inf=new.inf.roommate-test.Day>=-14&new.inf.roommate-test.Day<=4) %>%
  mutate(current.inf=if_else(is.na(current.inf), F, current.inf)) %>%
  mutate(new.inf.roommate=if_else(!current.inf, NA, new.inf.roommate)) %>%
  arrange(ResidentId, test.Day, new.inf.roommate) %>% summarise_all(first)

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


get_distance_building <- function(tbl, include_time=T, cutoff_size=0.1) {
  
  # generate distance matrix based on all covariates
  if(include_time) {
    dist_tbl <- dist(tbl %>% select(time_since_inf.scale, time_since_inf.roommate.scale, time_since_vacc.scale, time_since_vacc.roommate.scale, risk.scale, risk.roommate.scale, age.scale, age.roommate.scale), diag=T, upper=T) %>% as.matrix()
  } else {
    dist_tbl <- dist(tbl %>% select(risk.scale, risk.roommate.scale, age.scale, age.roommate.scale), diag=T, upper=T) %>% as.matrix()
  }
  
  tbl <- tbl %>% mutate(label=1:n()) %>% select(label, ResidentId, BuildingId, n_mean, test.Day) 
  
  # create table with n^2 number of rows (pairwise rows)
  tbl <- cross_join(tbl, tbl) %>% 
    mutate(roommates = BuildingId.x==BuildingId.y, # T if residents are roommates
           eligible=abs(test.Day.x-test.Day.y)%>%as.numeric(), # absolute number of days between test collection
           # room_size = abs(n_room.x-n_room.y)/((n_room.x+n_room.y)/2),
           building_size = abs(n_mean.x-n_mean.y)/((n_mean.x+n_mean.y)/2))
  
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
  group_by(Institution, num_dose_adjusted, has.prior.inf, dose.roommate.adjusted, has.prior.inf.roommate, current.inf, level) %>% #, dose.roommate.adjusted, has.prior.inf.roommate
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


# check that case and controls have test within 2 days and case and controls are not roommates
match %>% group_by(key, subclass) %>% arrange(key, subclass, desc(case)) %>% 
  filter(any(abs(test.Day[2:n()]-first(test.Day))>2))

# check that case and controls have test within 2 days and case and controls are not roommates
match %>% group_by(key, subclass) %>% arrange(key, subclass, desc(case)) %>% 
  filter(any(BuildingId[1]==BuildingId[2:n()]))

# check that case and controls have test within 2 days and case and controls are not roommates
match %>% group_by(key, subclass) %>% arrange(key, subclass, desc(case)) %>% 
  filter(any(current.inf[1]!=current.inf[2:n()]))

match %>% select(key, subclass, case, test.Day, Institution, BuildingId, n_mean, has.prior.inf, num_dose_adjusted, has.prior.inf.roommate, dose.roommate.adjusted)

# relabel match groups to be unique across all institutions (subclass currently 1:n within exact strata (keys))                                                                                 
matched_keys <- match %>% 
  group_by(key, subclass) %>% group_keys() %>% mutate(group = 1:n())
match <- match %>% left_join(matched_keys) %>% mutate(id=1:n())


match %>% select(id, group, ResidentId, test.Day, Institution, BuildingId, RoomId, n_mean)

# change file path based on matching specifications
# primary analysis saves as matched_building_3_7days-12matching-[date].csv
match %>% select(!c(n, Day, Night)) %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building2person_081324.csv")

