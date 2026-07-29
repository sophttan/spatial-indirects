num_no_housing <- 0 # has controls that meet all inclusion criteria
num_single <- 0
dorm_res <- NULL
num_dorm_tests <- 0
num_excluded_dorm_move  <- 0
build_res <- NULL
num_build_tests <- 0
num_excluded_build_roommate <- 0
num_excluded_build_move <- 0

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
  
  num_test_housing <- test_housing_full%>%group_keys()%>%nrow()
  num_no_housing <- num_no_housing + (nrow(testing_sub)-num_test_housing)
  
  test_housing_full_withroommate <- test_housing_full %>% left_join(housing_relevant %>% rename("Roommate"="ResidentId") %>% select(Roommate, Institution, BuildingId, RoomId, Day))
  test_housing_full_withroommate <- test_housing_full_withroommate %>% filter(n==1 | Roommate != ResidentId)
  
  alone <- test_housing_full_withroommate %>% group_by(ResidentId, test.Day) %>% filter(any(n==1)|(any(n==2)&!all(n==2)))
  num_single <- num_single + (alone %>% group_keys() %>% nrow())
  
  dorm <- test_housing_full_withroommate %>% group_by(ResidentId, test.Day) %>% 
    filter(all(n>2)) %>% 
    arrange(ResidentId, test.Day, Day) 
  
  dorm_res <- c(dorm_res, dorm$ResidentId%>%unique())
  num_dorm_tests <- num_dorm_tests + (dorm %>% group_keys() %>% nrow())
  
  dorm_excluded <- dorm %>%
    filter(any(Institution!=first(Institution))|any(BuildingId!=first(BuildingId))|any(RoomId!=first(RoomId)))
  
  num_excluded_dorm_move <- num_excluded_dorm_move + (dorm_excluded %>% group_keys() %>% nrow())
  
  
  two_person_check <- test_housing_full_withroommate %>%
    filter(all(n==2))
  num_build <- two_person_check %>% group_keys() %>% nrow()
  build_res <- c(build_res, two_person_check$ResidentId%>%unique())
  num_build_tests <- num_build_tests + num_build
  
  two_person_check_room <- two_person_check %>%
    filter(all(Roommate==first(Roommate))&all(Institution==first(Institution))&all(BuildingId==first(BuildingId)))
 
  exclude_move <- two_person_check_room%>%group_keys()%>%nrow()
  num_excluded_build_move <- num_excluded_build_move + (num_build - exclude_move)    
  num_excluded_build_roommate <- num_excluded_build_roommate + (two_person_check_room%>%filter(!first(Roommate)%in%included)%>%group_keys()%>%nrow())

}
