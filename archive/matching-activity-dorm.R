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

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/case_control_dorm_after120120.csv")

dorm <- read_csv("D:/CCHCS_premium/st/indirects/spatial/room_inc_late.csv")
room_recent_inf_summary <- read_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-050525.csv")
# room_recent_inf_summary <- room_recent_inf_summary %>% select(ResidentId, Institution, BuildingId, RoomId, Day, inc_late, time_since_inf, has_prior_inf, last_inf_Day)
# room_recent_inf_summary <- room_recent_inf_summary %>%
#   group_by(ResidentId) %>% arrange(ResidentId, Day) %>%
#   fill(last_inf_Day, .direction="down") %>% 
#   mutate(time_since_inf = as.numeric(Day-last_inf_Day)-14,
#          has_prior_inf=if_else(!last_inf_Day%>%is.na(),T,F))
activity_room_summary <- room_recent_inf_summary %>% replace_na(list(ActivityMinutes=0)) %>% group_by(Institution, BuildingId, RoomId, Day)%>%summarise(ActivityMinutes_room=mean(ActivityMinutes))
room_recent_inf_summary <- room_recent_inf_summary %>% select(Institution, BuildingId, RoomId, Day, inc_late, time_since_inf, has_prior_inf)

room_recent_inf_summary_early <- room_recent_inf_summary %>% filter(Day<="2021-12-01")
room_recent_inf_summary_late <- room_recent_inf_summary %>% filter(Day>"2021-12-01")

rm(room_recent_inf_summary)
gc()

room_recent_inf_summary_early <- room_recent_inf_summary_early %>% 
  group_by(Institution, BuildingId, RoomId, Day) %>% 
  summarise(inc_late=mean(inc_late),
            has_prior_inf=mean(has_prior_inf),
            mean_time=mean(time_since_inf,na.rm=T))

room_recent_inf_summary_late <- room_recent_inf_summary_late %>% 
  group_by(Institution, BuildingId, RoomId, Day) %>% 
  summarise(inc_late=mean(inc_late),
            has_prior_inf=mean(has_prior_inf),
            mean_time=mean(time_since_inf,na.rm=T))

room_recent_inf_summary <- rbind(room_recent_inf_summary_early, room_recent_inf_summary_late)
rm(room_recent_inf_summary_early, room_recent_inf_summary_late)
gc()

data <- data %>% mutate(row_label=1:n(), min_Day=test.Day-6, max_Day=test.Day-3) %>% 
  rowwise() %>%
  slice(rep(1, 4)) %>%
  group_by(row_label) %>%
  mutate(exp_date = seq(min_Day[1], max_Day[1], by = "days")) %>%
  ungroup() %>%
  select(-row_label) 

data <- data %>% left_join(room_recent_inf_summary, by=c("Institution", "BuildingId", "RoomId", "exp_date"="Day"))
data <- data %>% left_join(activity_room_summary, by=c("Institution", "BuildingId", "RoomId", "exp_date"="Day"))

data <- data %>% group_by(ResidentId, test.Day) %>% mutate(inc_late=mean(inc_late),
                                                           mean_time=mean(mean_time),
                                                           prop_prior_inf=mean(has_prior_inf),
                                                           mean_activity=mean(ActivityMinutes_room)) %>%
  summarise_all(first)
data <- data %>% select(!c(has_prior_inf))
data <- data %>% mutate(prop_prior_inc.scale=as.vector(scale(inc_late,T,T))*2)
data <- data %>% mutate(prop_prior_inf.scale=as.vector(scale(prop_prior_inf,T,T))*2)
data <- data %>% mutate(mean_time.scale=as.vector(scale(mean_time,T,T))*2)

data <- data %>% mutate(activity_room=if_else(mean_activity<75, "low", "high") %>% factor(levels = c("low","high")))

# function that generates pairwise distance matrix for cases and controls
# final distance matrix is n x n where n is number of rows of tbl (1 row per case/control)
# value in row 1, column 2 represents distance between resident in row 1 or tbl and resident in row 2 of tbl
# distance is Inf if match is not allowed (case and control are roommates or tests are >2 days apart)
# and otherwise distance is euclidean distance of scaled covariates 
# if include_time is T, distance includes time since infection and time since vaccination (primary analysis)
get_distance_dorm <- function(tbl, include_time=T, cutoff_size=0.2, caliper_vacc=NA, caliper_inf=NA) {
  
  # generate distance matrix based on all covariates
  if(include_time) {
    dist_tbl <- dist(tbl %>% select(time_since_inf.scale, time_since_vacc.scale, risk.scale, age.scale, prop_prior_inc.scale, prop_prior_inf.scale, mean_time.scale), diag=T, upper=T) %>% as.matrix()
  } else {
    dist_tbl <- dist(tbl %>% select(risk.scale, age.scale), diag=T, upper=T) %>% as.matrix()
  }
  
  tbl <- tbl %>% mutate(label=1:n()) %>% select(label, case, ResidentId, RoomId, n, test.Day, time_since_vacc, time_since_inf, inc_late, mean_time, prop_prior_inf)
  cases <- tbl$case%>%sum()
  total<-nrow(tbl)
  
  # create table with n^2 number of rows (pairwise rows)
  tbl <- cross_join(tbl[1:cases,], tbl[(cases+1):total,]) %>% 
    mutate(roommates = RoomId.x==RoomId.y, # T if residents are roommates
           eligible=abs(test.Day.x-test.Day.y)%>%as.numeric(), # absolute number of days between test collection
           room_size = abs(n.x-n.y)/((n.x+n.y)/2),
           time_vacc = abs(time_since_vacc.x-time_since_vacc.y),
           time_inf = abs(time_since_inf.x-time_since_inf.y),
           abs_prior_inf = abs(prop_prior_inf.x-prop_prior_inf.y),
           mean_time = abs(mean_time.x-mean_time.y),
           recent_inc=abs(inc_late.x-inc_late.y))
  
  sub_dist <- dist_tbl[1:cases,(cases+1):total]  
  
  # create test day eligibility matrix
  test_matrix <- tbl%>% 
    select(label.x,label.y,eligible) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = eligible) %>% as.data.frame() %>% select(!label.x)
  sub_dist[test_matrix>2] <- Inf # set distance in distance matrix to be Inf if tests are more than 2 days apart
  
  # create roommate eligibility matrix
  roommate_matrix <- tbl%>% 
    select(label.x, label.y, roommates) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = roommates) %>% as.data.frame() %>% select(!label.x)
  sub_dist[roommate_matrix==T] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  # create room size eligibility matrix
  room_size_matrix <- tbl%>% 
    select(label.x, label.y, room_size) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = room_size) %>% as.data.frame() %>% select(!label.x)
  sub_dist[room_size_matrix>cutoff_size] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  inf_matrix <- tbl%>%
    select(label.x, label.y, time_inf) %>%
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_inf) %>% as.data.frame() %>% select(!label.x)
  sub_dist[inf_matrix>caliper_inf] <- Inf 
  
  vacc_matrix <- tbl%>% 
    select(label.x, label.y, time_vacc) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_vacc) %>% as.data.frame() %>% select(!label.x)
  sub_dist[vacc_matrix>caliper_vacc] <- Inf
  
  building_inf_matrix <- tbl%>% 
    select(label.x, label.y, abs_prior_inf) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = abs_prior_inf) %>% as.data.frame() %>% select(!label.x)
  sub_dist[building_inf_matrix>0.05] <- Inf
  
  time <- tbl%>%
    select(label.x, label.y, mean_time) %>%
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = mean_time) %>% as.data.frame() %>% select(!label.x)
  sub_dist[time>182] <- Inf
  
  inc <- tbl%>%
    select(label.x, label.y, recent_inc) %>%
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = recent_inc) %>% as.data.frame() %>% select(!label.x)
  sub_dist[inc>0.2] <- Inf
  
  dist_tbl[1:cases,(cases+1):total] <- sub_dist
  dist_tbl[(cases+1):total,1:cases] <- t(sub_dist)
  dist_tbl
}

housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/housing_labels_group.csv")
data <- data %>% left_join(housing)

#### run matching #### 
# matching takes place iteratively for memory
# distance based matching takes place within exact matching strata (building and security level, vaccine status, prior infection)

# empty matched data
match <- NULL

# group data by exact strata
keys <- data %>% 
  group_by(Institution, housing_label, num_dose_adjusted, has.prior.inf, level, activity_room) %>% #, dose.roommate.adjusted, has.prior.inf.roommate
  summarise(control=sum(case!=1), case=sum(case==1)) %>% 
  ungroup() %>%
  mutate(key=1:n())

# remove strata where there are no controls or no cases (no matching possible)
keep <- keys %>% filter(control>0&case>0) %>% filter(!housing_label%>%is.na())
data <- data %>% left_join(keep %>% select(!c(control, case))) 


data <- data %>% group_by(key) %>% mutate(num_key=n())


cases <- NULL
controls <- NULL
# iterate to conduct distance based matching for each exact strata
for (i in keep$key) {
  gc()
  for_matching_inst <- data %>% filter(key==i) %>% ungroup()
  for_matching_inst <- for_matching_inst %>% arrange(desc(case))
  
  # get distance matrix
  distance_matrix <- get_distance_dorm(for_matching_inst, caliper_inf = 91, caliper_vacc = 91)
  
  # check for number of cases and number of controls
  num_cases <- sum(for_matching_inst$case==1)
  num_controls <- sum(for_matching_inst$case==0)
  
  # check if there are any valid matches (any distance that is not Inf) and skip to next strata if no possible matches
  num_valid_matches <- distance_matrix[,(num_cases+1):nrow(for_matching_inst)] %>% as.matrix() %>% apply(1, FUN = function(x){sum(!is.infinite((x)))})
  num_valid_matches_controls <- distance_matrix[,1:num_cases] %>% as.matrix() %>% apply(1, FUN = function(x){sum(!is.infinite((x)))})
  
  for_matching_inst <- for_matching_inst %>% mutate(num_matches=c(num_valid_matches[1:num_cases], num_valid_matches_controls[(num_cases+1):nrow(for_matching_inst)]))
  cases <- cases %>% rbind(for_matching_inst %>% filter(case==1))
  controls <- controls %>% rbind(for_matching_inst %>% filter(case==0))
}

cases
controls

# add key grouping if less restrictive
groups_cases <- cases %>% group_by(Institution, BuildingId, RoomId,key) %>% filter(n()>1) %>% group_keys()
with_window_cases <- NULL
for (i in 1:nrow(groups_cases)) {
  d <- cases %>% filter(Institution==groups_cases$Institution[i]&BuildingId==groups_cases$BuildingId[i]&RoomId==groups_cases$RoomId[i]&key==groups_cases$key[i])
  d <- d %>% arrange(test.Day, desc(num_matches))
  
  last_included_test <- d$test.Day[1]
  keep_vector <- NULL
  
  for (j in 1:nrow(d)) {
    include_test <- if_else(d$test.Day[j]-last_included_test>=7, T, F)
    if(include_test) {
      last_included_test <- d$test.Day[j]
    }
    keep_vector <- c(keep_vector, if_else(j==1, T, include_test))
  }
  
  d$keep <- keep_vector
  with_window_cases <- rbind(with_window_cases, d)
}

with_window_cases <- rbind(with_window_cases, cases %>% group_by(Institution, BuildingId, RoomId) %>% filter(n()==1) %>% mutate(keep=T))
with_window_cases %>% select(Institution, BuildingId, RoomId, test.Day, num_matches, keep) 
with_window_cases %>% group_by(Institution, BuildingId, RoomId) %>% filter(n()>1 & any(key%>%is.na()))  %>% select(Institution, BuildingId, RoomId, test.Day, key, keep) 

with_window_cases %>% filter(num_matches>0&keep)


groups_controls <- controls %>% group_by(Institution, BuildingId, RoomId,key) %>% filter(n()>1) %>% group_keys()
with_window_controls <- NULL
for (i in 1:nrow(groups_controls)) {
  d <- controls %>% filter(Institution==groups_controls$Institution[i]&BuildingId==groups_controls$BuildingId[i]&RoomId==groups_controls$RoomId[i]&key==groups_controls$key[i])
  d <- d %>% arrange(test.Day, desc(num_matches))
  
  last_included_test <- d$test.Day[1]
  keep_vector <- NULL
  
  for (j in 1:nrow(d)) {
    include_test <- if_else(d$test.Day[j]-last_included_test>=7, T, F)
    if(include_test) {
      last_included_test <- d$test.Day[j]
    }
    keep_vector <- c(keep_vector, if_else(j==1, T, include_test))
  }
  
  d$keep <- keep_vector
  with_window_controls <- rbind(with_window_controls, d)
}

with_window_controls <- rbind(with_window_controls, controls %>% group_by(Institution, BuildingId, RoomId) %>% filter(n()==1) %>% mutate(keep=T))
with_window_controls %>% select(Institution, BuildingId, RoomId, test.Day, num_matches, keep) 
with_window_controls %>% group_by(Institution, BuildingId, RoomId) %>% filter(n()>1 & any(key%>%is.na()))  %>% select(Institution, BuildingId, RoomId, test.Day, key, keep) 

with_window_controls %>% filter(num_matches>0&keep)

# data <- data %>% filter(case==0) %>% rbind(with_window %>% filter(num_matches>0&keep) %>% select(names(data)))
# 
# 
# #### run matching #### 
# # matching takes place iteratively for memory
# # distance based matching takes place within exact matching strata (building and security level, vaccine status, prior infection)
# 
# # empty matched data
# match <- NULL
# 
# # group data by exact strata
# keys <- data %>% 
#   group_by(Institution, housing_label, num_dose_adjusted, has.prior.inf, level) %>% #, dose.roommate.adjusted, has.prior.inf.roommate
#   summarise(control=sum(case!=1), case=sum(case==1)) %>% 
#   ungroup() %>%
#   mutate(key=1:n())
# 
# # remove strata where there are no controls or no cases (no matching possible)
# keep <- keys %>% filter(control>0&case>0) %>% filter(!housing_label%>%is.na())
# data <- data %>% left_join(keep %>% select(!c(control, case))) 
# 
# 
# data <- data %>% group_by(key) %>% mutate(num_key=n())
# 
# 
# cases <- NULL
# controls <- NULL
# # iterate to conduct distance based matching for each exact strata
# for (i in keep$key) {
#   gc()
#   for_matching_inst <- data %>% filter(key==i) %>% ungroup()
#   for_matching_inst <- for_matching_inst %>% arrange(desc(case))
#   
#   # get distance matrix
#   distance_matrix <- get_distance_dorm(for_matching_inst, caliper_inf = 91, caliper_vacc = 91)
#   
#   # check for number of cases and number of controls
#   num_cases <- sum(for_matching_inst$case==1)
#   num_controls <- sum(for_matching_inst$case==0)
#   
#   # check if there are any valid matches (any distance that is not Inf) and skip to next strata if no possible matches
#   num_valid_matches <- distance_matrix[,(num_cases+1):nrow(for_matching_inst)] %>% as.matrix() %>% apply(1, FUN = function(x){sum(!is.infinite((x)))})
#   
#   for_matching_inst <- for_matching_inst %>% mutate(num_matches=num_valid_matches)
#   cases <- cases %>% rbind(for_matching_inst %>% filter(case==1))
# }
# 
# cases
# 
# 
# groups <- cases %>% group_by(Institution, housing_label, RoomId, key) %>% filter(n()>1) %>% group_keys()
# with_window <- NULL
# for (i in 1:nrow(groups)) {
#   d <- cases %>% filter(Institution==groups$Institution[i]&housing_label==groups$housing_label[i]&RoomId==groups$RoomId[i]&key==groups$key[i])
#   d <- d %>% arrange(test.Day, desc(num_matches))
#   
#   last_included_test <- d$test.Day[1]
#   keep_vector <- NULL
#   
#   for (j in 1:nrow(d)) {
#     include_test <- if_else(d$test.Day[j]-last_included_test>=7, T, F)
#     if(include_test) {
#       last_included_test <- d$test.Day[j]
#     }
#     keep_vector <- c(keep_vector, if_else(j==1, T, include_test))
#   }
#   
#   d$keep <- keep_vector
#   with_window <- rbind(with_window, d)
# }
# 
# with_window <- rbind(with_window, cases %>% group_by(Institution, housing_label, RoomId, key) %>% filter(n()==1) %>% mutate(keep=T))
# with_window %>% select(Institution, BuildingId, RoomId, test.Day, num_matches, keep) 
# with_window %>% group_by(Institution, BuildingId, RoomId) %>% filter(n()>1 & any(key%>%is.na()))  %>% select(Institution, BuildingId, RoomId, test.Day, key, keep) 
# 
# with_window %>% filter(num_matches>0&keep)


data <- rbind(with_window_cases %>% filter(num_matches>0&keep) %>% select(names(data)),
              with_window_controls %>% filter(num_matches>0&keep) %>% select(names(data)))



# matching ratio (can be changed)
# cases and control are matched 1:2 in primary analysis, matched 1:1 in sensitivity analysis
ratio <- 2

match <- NULL
data <- data %>% ungroup() %>% select(!c(key))

# group data by exact strata
keys <- data %>% 
  group_by(Institution, housing_label, num_dose_adjusted, has.prior.inf, level, activity_room) %>% #, dose.roommate.adjusted, has.prior.inf.roommate
  summarise(control=sum(case!=1), case=sum(case==1)) %>% 
  ungroup() %>%
  mutate(key=1:n())

# remove strata where there are no controls or no cases (no matching possible)
keep <- keys %>% filter(control>0&case>0) %>% filter(!housing_label%>%is.na())
data <- data %>% left_join(keep %>% select(!c(control, case))) 


# iterate to conduct distance based matching for each exact strata
for (i in keep$key) {
  gc()
  for_matching_inst <- data %>% filter(key==i) %>% ungroup()
  for_matching_inst <- for_matching_inst %>% arrange(desc(case))
  
  # get distance matrix
  distance_matrix <- get_distance_dorm(for_matching_inst, caliper_inf = 91, caliper_vacc = 91)
  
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
    
    num_match <- min(nrow(for_matching_inst%>%filter(case==0&!distance%>%is.infinite())), ratio) 
    for_matching_inst <- (for_matching_inst %>% arrange(desc(case), distance))[1:(num_match+1),] %>% select(!distance)
    
    match <- rbind(match, cbind(id=1:(num_match+1), subclass=rep(1,num_match+1), for_matching_inst))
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
  filter(length(unique(RoomId))!=n()) 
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
  distance_matrix <- get_distance_dorm(for_matching_inst, caliper_inf = 91, caliper_vacc = 91)
  
  # check for number of cases and number of controls
  num_cases <- sum(for_matching_inst$case==1)
  num_controls <- sum(for_matching_inst$case==0)
  
  # check for multiple eligible tests from same control
  # check distance matrix between cases and controls (ignore part of distance matrix that compares controls to each other)
  distance_matrix_cases_res <- cbind(RoomId=for_matching_inst[(num_cases+1):nrow(for_matching_inst),]$RoomId, distance_matrix[(num_cases+1):nrow(for_matching_inst),1:num_cases]) %>% as.data.frame()
  distance_matrix_cases_res <- distance_matrix_cases_res %>% 
    group_by(RoomId) %>% 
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
  filter(length(unique(RoomId))==n()) %>% mutate(duplicate=F) %>% 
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
  filter(any(RoomId[1]==RoomId[2:n()]))

# check that case and controls have test within 2 days and case and controls are not roommates
full_match %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(n()==3) %>%
  filter(RoomId[2]==RoomId[3])

full_match %>% group_by(group) %>% arrange(group, desc(case)) %>% 
  filter(any(abs(time_since_inf[2:n()]-first(time_since_inf))>91))

full_match %>% group_by(group) %>% arrange(group, desc(case)) %>% 
  filter(any(abs(time_since_vacc[2:n()]-first(time_since_vacc))>91))

full_match %>% group_by(group) %>% arrange(group, desc(case)) %>% 
  filter(any(abs(inc_late[2:n()]-first(inc_late))>.1))

full_match %>% select(group, case, test.Day, Institution, BuildingId, n, has.prior.inf, num_dose_adjusted)


# change file path based on matching specifications
# primary analysis saves as matched_building_3_7days-12matching-[date].csv
full_match %>% select(!c(n, Day, Night)) %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/matched_dorm_dormactivity_fulltest.csv")

