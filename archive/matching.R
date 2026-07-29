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


get_distance_building <- function(tbl, include_time=T, cutoff_size=0.2, caliper_vacc=NA, caliper_inf=NA) {
  
  # generate distance matrix based on all covariates
  if(include_time) {
    dist_tbl <- dist(tbl %>% select(time_since_inf.roommate.scale, time_since_vacc.scale, time_since_vacc.roommate.scale, risk.scale, risk.roommate.scale, age.scale, age.roommate.scale), diag=T, upper=T) %>% as.matrix()
  } else {
    dist_tbl <- dist(tbl %>% select(risk.scale, risk.roommate.scale, age.scale, age.roommate.scale), diag=T, upper=T) %>% as.matrix()
  }
  
  tbl <- tbl %>% mutate(label=1:n()) %>% select(label, ResidentId, BuildingId, n_mean, test.Day, time_since_vacc, time_since_inf, time_since_vacc.roommate, time_since_inf.roommate) 
  
  # create table with n^2 number of rows (pairwise rows)
  tbl <- cross_join(tbl, tbl) %>% 
    mutate(roommates = BuildingId.x==BuildingId.y, # T if residents are roommates
           eligible=abs(test.Day.x-test.Day.y)%>%as.numeric(), # absolute number of days between test collection
           building_size = abs(n_mean.x-n_mean.y)/((n_mean.x+n_mean.y)/2),
           time_vacc = abs(time_since_vacc.x-time_since_vacc.y),
           time_inf = abs(time_since_inf.x-time_since_inf.y),
           time_vacc.roommate = abs(time_since_vacc.roommate.x-time_since_vacc.roommate.y),
           time_inf.roommate = abs(time_since_inf.roommate.x-time_since_inf.roommate.y))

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
  
  building_size_matrix <- tbl%>% 
    select(label.x, label.y, building_size) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = building_size) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[building_size_matrix>cutoff_size] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  inf_matrix <- tbl%>%
    select(label.x, label.y, time_inf) %>%
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_inf) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[inf_matrix>caliper_inf] <- Inf 
  
  inf_roommate_matrix <- tbl%>%
    select(label.x, label.y, time_inf.roommate) %>%
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_inf.roommate) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[inf_roommate_matrix>caliper_inf] <- Inf 
  
  vacc_matrix <- tbl%>% 
    select(label.x, label.y, time_vacc) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_vacc) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[vacc_matrix>caliper_vacc] <- Inf
  
  vacc_roommate_matrix <- tbl%>% 
    select(label.x, label.y, time_vacc.roommate) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_vacc.roommate) %>% as.data.frame() %>% select(!label.x)
  dist_tbl[vacc_roommate_matrix>caliper_vacc] <- Inf
  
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
  distance_matrix <- get_distance_building(for_matching_inst, include_time = T, cutoff_size = 0.2, caliper_inf = 365, caliper_vacc = 182)
  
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
  matched_data <- matchit(case~num_dose_adjusted,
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
  distance_matrix <- get_distance_building(for_matching_inst, caliper_inf = 365, caliper_vacc = 182)
  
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
full_match %>% select(!c(n, Day, Night)) %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/matched_building2person_182_365caliper_010625.csv")

