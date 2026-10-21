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

building_recent_inf_summary <- read_csv("D:/CCHCS_premium/st/indirects/spatial/building_recent_infections-may-032926.csv")
data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/case_control_3-6daybuilding_may-092126.csv")

housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/housing_labels_group_may.csv")
# housing <- housing %>% 
#   mutate(inst_group=if_else(inst_group=="S80"|inst_group=="S40", "S", inst_group),
#          hp_group=if_else(hp_group=="W"|hp_group=="S","G",hp_group)) %>%
#   group_by(inst_group, hp_group) %>% mutate(housing_label=cur_group_id())

data <- data %>% mutate(row_label=1:n(), min_Day=test.Day-6, max_Day=test.Day-3) %>% 
  rowwise() %>%
  slice(rep(1, 4)) %>%
  group_by(row_label) %>%
  mutate(exp_date = seq(min_Day[1], max_Day[1], by = "days")) %>%
  ungroup() %>%
  select(-row_label) %>%
  left_join(building_recent_inf_summary, by=c("Institution", "BuildingId", "exp_date"="Day")) 
data <- data %>% group_by(ResidentId, test.Day) %>% 
  mutate(prop_prior_inf=mean(prop_prior_inf,na.rm=T),
         mean_time=mean(mean_time,na.rm=T),
         prop_recent_inc=mean(prop_recent_inc,na.rm=T)) %>%
  summarise_all(first)
data <- data %>% ungroup() %>% 
  mutate(prop_prior_inf.scale=as.vector(scale(prop_prior_inf,T,T))*2,
         mean_time.scale=as.vector(scale(mean_time,T,T))*2,
         prop_recent_inc.scale=as.vector(scale(prop_recent_inc,T,T))*2)

data <- data %>% left_join(housing)

security <- read_csv("D:/CCHCS_premium/st/indirects/spatial/building-security-may-032326.csv") %>% select(!n)
data <- data %>% left_join(security) %>% filter(!building_level%>%is.na())

data <- data %>% replace_na(list(time_since_vacc.scale=0, time_since_inf.scale=0, time_since_vacc.roommate.scale=0, time_since_inf.roommate.scale=0))


# function that generates pairwise distance matrix for cases and controls
# final distance matrix is n x n where n is number of rows of tbl (1 row per case/control)
# value in row 1, column 2 represents distance between resident in row 1 or tbl and resident in row 2 of tbl
# distance is Inf if match is not allowed (case and control are roommates or tests are >2 days apart)
# and otherwise distance is euclidean distance of scaled covariates 
# if include_time is T, distance includes time since infection and time since vaccination (primary analysis)
get_distance_building <- function(tbl, include_time=T, cutoff_size=0.2, caliper_vacc=NA, caliper_inf=NA, abs_caliper_inf=NA) {
  
  # generate distance matrix based on all covariates
  if(include_time) {
    dist_tbl <- dist(tbl %>% select(prop_prior_inf.scale, mean_time.scale, prop_recent_inc.scale, time_since_inf.scale, time_since_inf.roommate.scale, time_since_vacc.scale, time_since_vacc.roommate.scale, risk.scale, risk.roommate.scale, age.scale, age.roommate.scale), diag=T, upper=T) %>% as.matrix()
  } else {
    dist_tbl <- dist(tbl %>% select(risk.scale, risk.roommate.scale, age.scale, age.roommate.scale), diag=T, upper=T) %>% as.matrix()
  }
  
  tbl <- tbl %>% mutate(label=1:n()) %>% select(label, case, BuildingId, n_mean, test.Day, time_since_vacc, time_since_inf, time_since_vacc.roommate, time_since_inf.roommate, prop_prior_inf, mean_time, prop_recent_inc) 
  cases <- tbl$case%>%sum()
  total<-nrow(tbl)
  
  tbl <- cross_join(tbl[1:cases,], tbl[(cases+1):total,]) %>% 
    mutate(roommates = BuildingId.x==BuildingId.y, # T if residents are roommates
           eligible=abs(test.Day.x-test.Day.y)%>%as.numeric(), # absolute number of days between test collection
           building_size = abs(n_mean.x-n_mean.y)/((n_mean.x+n_mean.y)/2),
           time_vacc = abs(time_since_vacc.x-time_since_vacc.y),
           time_inf = abs(time_since_inf.x-time_since_inf.y),
           time_vacc.roommate = abs(time_since_vacc.roommate.x-time_since_vacc.roommate.y),
           time_inf.roommate = abs(time_since_inf.roommate.x-time_since_inf.roommate.y), 
           abs_prior_inf = abs(prop_prior_inf.x-prop_prior_inf.y),
           rel_prior_inf = abs_prior_inf/((prop_prior_inf.x+prop_prior_inf.y)/2),
           mean_time = abs(mean_time.x-mean_time.y),
           recent_inc=abs(prop_recent_inc.x-prop_recent_inc.y))
  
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
  
  building_size_matrix <- tbl%>% 
    select(label.x, label.y, building_size) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = building_size) %>% as.data.frame() %>% select(!label.x)
  sub_dist[building_size_matrix>cutoff_size] <- Inf # set distance in distance matrix to be Inf if residents are roommates
  
  inf_matrix <- tbl%>%
    select(label.x, label.y, time_inf) %>%
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_inf) %>% as.data.frame() %>% select(!label.x)
  sub_dist[inf_matrix>caliper_inf] <- Inf 
  
  inf_roommate_matrix <- tbl%>%
    select(label.x, label.y, time_inf.roommate) %>%
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_inf.roommate) %>% as.data.frame() %>% select(!label.x)
  sub_dist[inf_roommate_matrix>caliper_inf] <- Inf 
  
  vacc_matrix <- tbl%>% 
    select(label.x, label.y, time_vacc) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_vacc) %>% as.data.frame() %>% select(!label.x)
  sub_dist[vacc_matrix>caliper_vacc] <- Inf
  
  vacc_roommate_matrix <- tbl%>% 
    select(label.x, label.y, time_vacc.roommate) %>% 
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = time_vacc.roommate) %>% as.data.frame() %>% select(!label.x)
  sub_dist[vacc_roommate_matrix>caliper_vacc] <- Inf
  
  time <- tbl%>%
    select(label.x, label.y, mean_time) %>%
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = mean_time) %>% as.data.frame() %>% select(!label.x)
  sub_dist[time>182] <- Inf
  
  inc <- tbl%>%
    select(label.x, label.y, recent_inc) %>%
    pivot_wider(id_cols = label.x, names_from = label.y, values_from = recent_inc) %>% as.data.frame() %>% select(!label.x)
  sub_dist[inc>0.2] <- Inf
  
  if(!is.na(abs_caliper_inf)&abs_caliper_inf){
    building_inf_matrix <- tbl%>% 
      select(label.x, label.y, abs_prior_inf) %>% 
      pivot_wider(id_cols = label.x, names_from = label.y, values_from = abs_prior_inf) %>% as.data.frame() %>% select(!label.x)
    sub_dist[building_inf_matrix>0.05] <- Inf
  }else if(!is.na(abs_caliper_inf)&!abs_caliper_inf){
    building_inf_matrix <- tbl%>% 
      select(label.x, label.y, rel_prior_inf) %>% 
      pivot_wider(id_cols = label.x, names_from = label.y, values_from = rel_prior_inf) %>% as.data.frame() %>% select(!label.x)
    sub_dist[building_inf_matrix>0.15] <- Inf
  }
  
  dist_tbl[1:cases,(cases+1):total] <- sub_dist
  dist_tbl[(cases+1):total,1:cases] <- t(sub_dist)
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
  group_by(housing_label, num_dose_adjusted, has.prior.inf, dose.roommate.adjusted, has.prior.inf.roommate, level, building_level) %>% #, dose.roommate.adjusted, has.prior.inf.roommate
  summarise(control=sum(case!=1), case=sum(case==1)) %>% 
  ungroup() %>%
  mutate(key=1:n())

# remove strata where there are no controls or no cases (no matching possible)
keep <- keys %>% filter(control>0&case>0) %>% filter(!housing_label %>% is.na())
keep<-keep%>%mutate(total=case+control)%>%arrange(desc(total))
data <- data %>% left_join(keep %>% select(!c(control, case))) 


data <- data %>% group_by(key) %>% mutate(num_key=n())


cases <- NULL
controls <- NULL
# iterate to conduct distance based matching for each exact strata
for (i in keep$key[!keep$key%in%(keep$key[1:4])]) {
  gc()
  for_matching_inst <- data %>% filter(key==i) %>% ungroup()
  for_matching_inst <- for_matching_inst %>% arrange(desc(case))
  
  # get distance matrix
  distance_matrix <- get_distance_building(for_matching_inst, caliper_inf = 91, caliper_vacc = 91, abs_caliper_inf = T)
  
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


# just testing edge case 504
for_matching_inst <- data%>%filter(key==897) %>%ungroup()%>% arrange(desc(case))
tbl <- for_matching_inst%>% mutate(label=1:n()) %>% select(label, case, BuildingId, n_mean, test.Day, time_since_vacc, time_since_inf, time_since_vacc.roommate, time_since_inf.roommate, prop_prior_inf, mean_time, prop_recent_inc) 
cases_total <- tbl$case%>%sum()
total<-nrow(tbl)

tbl <- cross_join(tbl[1:cases_total,], tbl[(cases_total+1):total,]) %>% 
  mutate(roommates = BuildingId.x==BuildingId.y, # T if residents are roommates
         eligible=abs(test.Day.x-test.Day.y)%>%as.numeric(), # absolute number of days between test collection
         building_size = abs(n_mean.x-n_mean.y)/((n_mean.x+n_mean.y)/2),
         time_vacc = abs(time_since_vacc.x-time_since_vacc.y),
         time_inf = abs(time_since_inf.x-time_since_inf.y),
         time_vacc.roommate = abs(time_since_vacc.roommate.x-time_since_vacc.roommate.y),
         time_inf.roommate = abs(time_since_inf.roommate.x-time_since_inf.roommate.y), 
         abs_prior_inf = abs(prop_prior_inf.x-prop_prior_inf.y),
         rel_prior_inf = abs_prior_inf/((prop_prior_inf.x+prop_prior_inf.y)/2),
         mean_time = abs(mean_time.x-mean_time.y),
         recent_inc=abs(prop_recent_inc.x-prop_recent_inc.y))

tbl<-tbl%>%select(label.x, label.y, 25:35)%>%select(!rel_prior_inf)

# create test day eligibility matrix
tbl <- tbl %>%
  mutate(eligible=if_else(eligible>2, Inf, eligible),
         roommates=if_else(roommates==T, Inf, roommates),
         building_size=if_else(building_size>0.2,Inf,building_size),
         time_inf=if_else(time_inf>91,Inf,time_inf),
         time_inf.roommate=if_else(time_inf.roommate>91,Inf,time_inf.roommate),
         time_vacc=if_else(time_vacc>91,Inf,time_vacc),
         time_vacc.roommate=if_else(time_vacc.roommate>91,Inf,time_vacc.roommate),
         mean_time=if_else(mean_time>182,Inf,mean_time),
         recent_inc=if_else(recent_inc>0.2,Inf,recent_inc),
         abs_prior_inf=if_else(abs_prior_inf>0.05,Inf,abs_prior_inf))

# tbl<-tbl%>%select(label.x, label.y, 25:35)%>%select(!rel_prior_inf)

# check if there are any valid matches (any distance that is not Inf) and skip to next strata if no possible matches
check_matches <- tbl%>%mutate(noteligible = rowSums(across(3:12, is.infinite)))
num_valid_matches <- check_matches%>%group_by(label.x)%>%summarise(match=sum(noteligible==0))
num_valid_matches_controls <- check_matches%>%group_by(label.y)%>%summarise(match=sum(noteligible==0))

for_matching_inst <- for_matching_inst %>% mutate(num_matches=c(num_valid_matches$match, num_valid_matches_controls$match))
cases<-NULL
controls<-NULL
cases <- cases %>% rbind(for_matching_inst %>% filter(case==1))
controls <- controls %>% rbind(for_matching_inst %>% filter(case==0))


# add key grouping if less restrictive
groups_cases <- cases %>% group_by(Institution, BuildingId, key) %>% filter(n()>1) %>% group_keys()
with_window_cases <- NULL
for (i in 1:nrow(groups_cases)) {
  d <- cases %>% filter(Institution==groups_cases$Institution[i]&BuildingId==groups_cases$BuildingId[i]&key==groups_cases$key[i])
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

with_window_cases <- rbind(with_window_cases, cases %>% group_by(Institution, BuildingId,key) %>% filter(n()==1) %>% mutate(keep=T))
with_window_cases %>% select(Institution, BuildingId, RoomId, test.Day, num_matches, keep) 
with_window_cases %>% group_by(Institution, BuildingId, key) %>% filter(n()>1 & any(key%>%is.na()))  %>% select(Institution, BuildingId, RoomId, test.Day, key, keep) 

with_window_cases %>% filter(num_matches>0&keep)


groups_controls <- controls %>% group_by(Institution, BuildingId,key) %>% filter(n()>1) %>% group_keys()
with_window_controls <- NULL
for (i in 1:nrow(groups_controls)) {
  d <- controls %>% filter(Institution==groups_controls$Institution[i]&BuildingId==groups_controls$BuildingId[i]&key==groups_controls$key[i])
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

with_window_controls <- rbind(with_window_controls, controls %>% group_by(Institution, BuildingId,key) %>% filter(n()==1) %>% mutate(keep=T))
with_window_controls %>% select(Institution, BuildingId, RoomId, test.Day, num_matches, keep) 
with_window_controls %>% group_by(Institution, BuildingId, RoomId) %>% filter(n()>1 & any(key%>%is.na()))  %>% select(Institution, BuildingId, RoomId, test.Day, key, keep) 

with_window_controls %>% filter(num_matches>0&keep)

data <- rbind(with_window_cases %>% filter(num_matches>0&keep) %>% select(names(data)),
              with_window_controls %>% filter(num_matches>0&keep) %>% select(names(data)))


# matching ratio (can be changed)
# cases and control are matched 1:2 in primary analysis, matched 1:1 in sensitivity analysis
data 
ratio <- 2

match <- NULL
data <- data %>% ungroup() %>% select(!c(key))

# group data by exact strata
# summarise with number of controls and number of cases, give unique label (key) to strata
keys <- data %>% 
  group_by(housing_label, num_dose_adjusted, has.prior.inf, dose.roommate.adjusted, has.prior.inf.roommate, level, building_level) %>% #, dose.roommate.adjusted, has.prior.inf.roommate
  summarise(control=sum(case!=1), case=sum(case==1)) %>% 
  ungroup() %>%
  mutate(key=1:n())

# remove strata where there are no controls or no cases (no matching possible)
keep <- keys %>% filter(control>0&case>0) %>% filter(!housing_label %>% is.na())
data <- data %>% left_join(keep %>% select(!c(control, case))) 


# iterate to conduct distance based matching for each exact strata
for (i in keep$key[5:nrow(keep)]) {
  gc()
  for_matching_inst <- data %>% filter(key==i) %>% ungroup()
  for_matching_inst <- for_matching_inst %>% arrange(desc(case))
  
  # get distance matrix
  distance_matrix <- get_distance_building(for_matching_inst, caliper_inf = 91, caliper_vacc = 91, abs_caliper_inf = T)
  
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
  matched_data <- matchit(case~level,
                          data = for_matching_inst, 
                          distance = distance_matrix, 
                          ratio=ratio)
  
  print(matched_data %>% summary())
  match <- rbind(match, matched_data %>% get_matches() %>% select(!weights))
}

match


# just testing edge case 504
for_matching_inst <- data%>%filter(key==504) %>%ungroup()%>% arrange(desc(case))
tbl <- for_matching_inst%>% mutate(label=1:n()) %>% select(label, case, BuildingId, n_mean, test.Day, time_since_vacc, time_since_inf, time_since_vacc.roommate, time_since_inf.roommate, prop_prior_inf, mean_time, prop_recent_inc) 
cases_total <- tbl$case%>%sum()
total<-nrow(tbl)

tbl <- cross_join(tbl[1:cases_total,], tbl[(cases_total+1):total,]) %>% 
  mutate(roommates = BuildingId.x==BuildingId.y, # T if residents are roommates
         eligible=abs(test.Day.x-test.Day.y)%>%as.numeric(), # absolute number of days between test collection
         building_size = abs(n_mean.x-n_mean.y)/((n_mean.x+n_mean.y)/2),
         time_vacc = abs(time_since_vacc.x-time_since_vacc.y),
         time_inf = abs(time_since_inf.x-time_since_inf.y),
         time_vacc.roommate = abs(time_since_vacc.roommate.x-time_since_vacc.roommate.y),
         time_inf.roommate = abs(time_since_inf.roommate.x-time_since_inf.roommate.y), 
         abs_prior_inf = abs(prop_prior_inf.x-prop_prior_inf.y),
         rel_prior_inf = abs_prior_inf/((prop_prior_inf.x+prop_prior_inf.y)/2),
         mean_time = abs(mean_time.x-mean_time.y),
         recent_inc=abs(prop_recent_inc.x-prop_recent_inc.y))

tbl<-tbl%>%select(label.x, label.y, 25:35)%>%select(!rel_prior_inf)

# create test day eligibility matrix
tbl <- tbl %>%
  mutate(eligible=if_else(eligible>2, Inf, eligible),
         roommates=if_else(roommates==T, Inf, roommates),
         building_size=if_else(building_size>0.2,Inf,building_size),
         time_inf=if_else(time_inf>91,Inf,time_inf),
         time_inf.roommate=if_else(time_inf.roommate>91,Inf,time_inf.roommate),
         time_vacc=if_else(time_vacc>91,Inf,time_vacc),
         time_vacc.roommate=if_else(time_vacc.roommate>91,Inf,time_vacc.roommate),
         mean_time=if_else(mean_time>182,Inf,mean_time),
         recent_inc=if_else(recent_inc>0.2,Inf,recent_inc),
         abs_prior_inf=if_else(abs_prior_inf>0.05,Inf,abs_prior_inf))

# tbl<-tbl%>%select(label.x, label.y, 25:35)%>%select(!rel_prior_inf)

# check if there are any valid matches (any distance that is not Inf) and skip to next strata if no possible matches
check_matches <- tbl%>%mutate(noteligible = rowSums(across(3:12, is.infinite)))
num_valid_matches <- check_matches%>%group_by(label.x)%>%summarise(match=sum(noteligible==0))
num_valid_matches_controls <- check_matches%>%group_by(label.y)%>%summarise(match=sum(noteligible==0))

for_matching_inst <- for_matching_inst %>% mutate(num_matches=c(num_valid_matches$match, num_valid_matches_controls$match))

# Install and load rdist if needed
# install.packages("rdist")
library(proxy)

# Assume your data frame is called 'df' and has a column 'group' ("case" or "control")
# Select only numeric feature columns for your distance calculation
feature_cols <- c("prop_prior_inf.scale", "mean_time.scale", "prop_recent_inc.scale", "time_since_inf.scale", "time_since_inf.roommate.scale", "time_since_vacc.scale", "time_since_vacc.roommate.scale", "risk.scale", "risk.roommate.scale", "age.scale", "age.roommate.scale")

# Subset cases and controls
cases <- for_matching_inst[for_matching_inst$case == 1, feature_cols]
controls <- for_matching_inst[for_matching_inst$case == 0, feature_cols]

# Compute distance matrix between cases (rows) and controls (columns)
dist_matrix <- proxy::dist(cases, controls)

tbl <- tbl%>%mutate(noteligible = rowSums(across(3:12, is.infinite))>0)
tbl_pivot <- tbl %>%
  pivot_wider(id_cols=label.x, names_from = label.y, values_from = noteligible)
tbl_pivot <- tbl_pivot %>% select(!label.x)

dist_matrix[tbl_pivot==T]<-Inf


#### duplicate residents in matches ####
# some cases are matched to the same resident multiple times
# if the resident has multiple negative tests that meet matching criteria
duplicate_controls <- match %>% group_by(key, subclass) %>% 
  filter(length(unique(Institution[2:n()]))!=(n()-1)&length(unique(BuildingId[2:n()]))!=(n()-1)) 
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
  distance_matrix <- get_distance_building(for_matching_inst, caliper_inf = 91, caliper_vacc = 91, abs_caliper_inf = T)
  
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
  matched_data <- matchit(case~level,
                          data = for_matching_inst, 
                          distance = distance_matrix, 
                          ratio=ratio)
  
  print(matched_data %>% summary())
  no_duplicates <- rbind(no_duplicates, matched_data %>% get_matches() %>% select(!weights))
}

# relabel match groups to be unique across all institutions (subclass currently 1:n within exact strata (keys))                                                                                 
full_match <- match %>% group_by(key, subclass) %>% mutate(InstitutionBuildingId=paste0(Institution,"+",BuildingId)) %>%
  filter(length(unique(InstitutionBuildingId))==n()) %>% mutate(duplicate=F) %>% 
  ungroup() %>% select(!InstitutionBuildingId) %>% 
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
  filter(BuildingId[2]==BuildingId[3]&Institution[2]==Institution[3])

full_match %>% select(group, case, test.Day, Institution, BuildingId, n_mean, has.prior.inf, num_dose_adjusted, has.prior.inf.roommate, dose.roommate.adjusted)


# change file path based on matching specifications
# primary analysis saves as matched_building_3_7days-12matching-[date].csv
full_match %>% select(!c(n, Day, Night)) %>% as.data.frame() %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/matched_3-6daybuilding_may_nowindow-102126.csv")









gc()
# keep only unmatched cases and controls 
# valid matches (no repeated controls) are untouched (keep matching without replacement)
for_matching_inst <- unmatched %>% 
  filter(key==504) 
# add in all matches with duplicate controls
for_matching_inst <- rbind(for_matching_inst, duplicate_controls %>% filter(key==504) %>% ungroup() %>% select(names(for_matching_inst)))
for_matching_inst <- for_matching_inst %>% arrange(desc(case))

# check for number of cases and number of controls
num_cases <- sum(for_matching_inst$case==1)
num_controls <- sum(for_matching_inst$case==0)

# check for multiple eligible tests from same control
# check distance matrix between cases and controls (ignore part of distance matrix that compares controls to each other)
distance_matrix_cases_res <- cbind(BuildingId=for_matching_inst[(num_cases+1):nrow(for_matching_inst),]$BuildingId, t(dist_matrix)) %>% as.data.frame()
distance_matrix_cases_res <- distance_matrix_cases_res %>% 
  group_by(BuildingId) %>% 
  mutate_at(2:ncol(.),
            # change distance to inf if resident is eligible as control for a single case multiple times
            # if eligible multiple times, keep the test that is the best match
            function(x){if_else(1:n()==which.min(x),x,Inf)}) 

# update distance in full matrix
dist_matrix_new <- t(distance_matrix_cases_res[,2:ncol(distance_matrix_cases_res)]%>%as.matrix()) 
rownames(dist_matrix_new)<-rownames(dist_matrix)

# check if there are any valid matches (any distance that is not Inf) and skip to next strata if no possible matches
no_valid_matches <- all(dist_matrix_new%>%is.infinite())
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
matched_data <- matchit(case~level,
                        data = for_matching_inst, 
                        distance = dist_matrix_new, 
                        ratio=ratio)

print(matched_data %>% summary())
no_duplicates <- rbind(no_duplicates, matched_data %>% get_matches() %>% select(!weights))