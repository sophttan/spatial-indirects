# data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_limitedrepeat_061625.csv")
# 
# data
# 
# testing <- read_csv("D:/CCHCS_premium/st/cleaned-data/complete_testing_data051324.csv") 
# testing <- testing %>% select(ResidentId,Day) %>% rename(any.test.Day=Day)
# 
# data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_limitedrepeat_061625.csv")
# data_with_tests <- data %>% select(case, ResidentId, test.Day, Institution, BuildingId, RoomId) %>% left_join(testing)
# # data_with_tests <- data_with_tests %>% mutate(has_past_tests=if_else(all(any.test.Day>=test.Day), F, T)) #%>% filter(has_past_tests==F|any.test.Day<test.Day)
# data_with_tests %>% group_by(ResidentId, test.Day, case) %>% summarise(tests_3_month=sum(any.test.Day<test.Day&test.Day-any.test.Day<=91)) %>% group_by(case) %>%  summarise(mean(tests_3_month), sd(tests_3_month))
# data_with_tests %>% group_by(ResidentId, test.Day, case) %>% summarise(tests_6_month=sum(any.test.Day<test.Day&test.Day-any.test.Day<=182)) %>% group_by(case) %>%  summarise(mean(tests_6_month), sd(tests_6_month))
# 
# 
# data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_7day_limitedrepeat.csv")
# data_with_tests <- data %>% select(case, ResidentId, test.Day, Institution, BuildingId, RoomId) %>% left_join(testing)
# data_with_tests %>% group_by(ResidentId, test.Day, case) %>% summarise(tests_3_month=sum(any.test.Day<test.Day&test.Day-any.test.Day<=91)) %>% group_by(case) %>%  summarise(mean(tests_3_month), sd(tests_3_month))
# data_with_tests %>% group_by(ResidentId, test.Day, case) %>% summarise(tests_6_month=sum(any.test.Day<test.Day&test.Day-any.test.Day<=182)) %>% group_by(case) %>%  summarise(mean(tests_6_month), sd(tests_6_month))
# 
# 
# data$any_vacc%>%summary()

testing <- read_csv("D:/CCHCS_premium/st/cleaned-data/complete_testing_data051324.csv") 
testing <- testing %>% select(ResidentId,Day) %>% mutate(has_test=T)

housing <- read_csv("D:/CCHCS_premium/st/indirects/spatial/resident-infection-vacc-may-032326.csv")

# keep only pandemic housing data
housing <- housing %>% filter(Day>="2020-08-01")
gc()

housing_testing <- housing %>% left_join(testing)
housing_testing <- housing_testing %>% replace_na(list(has_test=F))

inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15") %>% select(ResidentId, Day) %>% mutate(inf.Day=Day) 
housing_testing <- housing_testing %>% full_join(inf) %>% arrange(ResidentId, Day) %>% group_by(ResidentId) %>% fill(inf.Day, .direction = "down")
housing_testing <- housing_testing %>% mutate(current.inf=if_else(inf.Day%>%is.na()|Day-inf.Day>=14,F,T))

housing_test_build <- housing_testing %>% 
  group_by(Institution, BuildingId, Day) %>%
  summarise(has_test=mean(has_test), 
            current.inf=sum(current.inf))

housing_test_dorm <- housing_testing %>% ungroup() %>% 
  select(Institution, BuildingId, RoomId, Day, has_test, current.inf) %>%
  group_by(Institution, BuildingId, RoomId, Day) %>%
  summarise(has_test=mean(has_test), 
            current.inf=sum(current.inf))

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_may-033026.csv") %>% select(!grep("coresident",ignore.case = T,names(.),value = T))
data

# data <- data %>% mutate(row_label=1:n(), min_Day=test.Day-6, max_Day=test.Day-3) %>% 
#   rowwise() %>%
#   slice(rep(1, 4)) %>%
#   group_by(row_label) %>%
#   mutate(exp_date = seq(min_Day[1], max_Day[1], by = "days")) %>%
#   ungroup() %>%
#   select(-row_label) 
# 
# data <- data %>% left_join(housing_testing%>%rename("Coresident"="ResidentId") %>%
#                              select(Coresident, Day, Institution, BuildingId),
#                            by=c("Institution", "BuildingId","exp_date"="Day")) %>% filter(Coresident!=ResidentId & Coresident!=Roommate)
# data <- data %>% arrange(group, desc(exp_date)) %>% distinct(group, Coresident,.keep_all = T)

data <- data %>% mutate(row_label=1:n(), min_Day=test.Day-90, max_Day=test.Day-1) %>% 
  rowwise() %>%
  slice(rep(1, 90)) %>%
  group_by(row_label) %>%
  mutate(exp_date = seq(min_Day[1], max_Day[1], by = "days")) %>%
  ungroup() %>%
  select(-row_label) 
data <- data %>% 
  left_join(housing_test_build, by=c("Institution", "BuildingId", "exp_date"="Day"))

build_test_summary1 <- data %>% group_by(ResidentId, test.Day) %>% #filter(current.inf==0) %>%
  mutate(has_test=mean(has_test,na.rm=T),
         current_inf=mean(current.inf,na.rm=T)) %>% 
  summarise_all(first) %>%
  group_by(case, recent_1mo_vacc_cut_fix) %>% summarise(mean(has_test),mean(current_inf))
 
build_test_summary3 <- data %>% group_by(ResidentId, test.Day) %>% #filter(current.inf==0) %>%
  mutate(has_test=mean(has_test,na.rm=T),
         current_inf=mean(current.inf,na.rm=T)) %>% 
  summarise_all(first) %>%
  group_by(case, recent_3mo_vacc_cut_fix) %>% summarise(mean(has_test),mean(current_inf))

build_test_summary6 <- data %>% group_by(ResidentId, test.Day) %>% #filter(current.inf==0) %>%
  mutate(has_test=mean(has_test,na.rm=T),
         current_inf=mean(current.inf,na.rm=T)) %>% 
  summarise_all(first) %>%
  group_by(case, recent_6mo_vacc_cut) %>% summarise(mean(has_test),mean(current_inf))



data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_may-033026.csv")
data
data <- data %>% mutate(row_label=1:n(), min_Day=test.Day-90, max_Day=test.Day-1) %>% 
  rowwise() %>%
  slice(rep(1, 90)) %>%
  group_by(row_label) %>%
  mutate(exp_date = seq(min_Day[1], max_Day[1], by = "days")) %>%
  ungroup() %>%
  select(-row_label) 
data <- data %>% 
  left_join(housing_test_dorm %>% select(Institution, BuildingId, RoomId, Day, has_test, current.inf), by=c("Institution", "BuildingId", "RoomId", "exp_date"="Day"))

room_test_summary1 <- data %>% group_by(ResidentId, test.Day) %>% #filter(current.inf==0) %>%
  mutate(has_test=mean(has_test,na.rm=T))%>%
         #current_inf=mean(current.inf,na.rm=T)) %>% 
  summarise_all(first) %>%
  group_by(case, recent_1mo_vacc_cut) %>% summarise(mean(has_test))

room_test_summary3 <- data %>% group_by(ResidentId, test.Day) %>% #filter(current.inf==0) %>%
  mutate(has_test=mean(has_test,na.rm=T))%>%
  #current_inf=mean(current.inf,na.rm=T)) %>% 
  summarise_all(first) %>%
  group_by(case, recent_3mo_vacc_cut) %>% summarise(mean(has_test))

room_test_summary6 <- data %>% group_by(ResidentId, test.Day) %>% #filter(current.inf==0) %>%
  mutate(has_test=mean(has_test,na.rm=T))%>%
  #current_inf=mean(current.inf,na.rm=T)) %>% 
  summarise_all(first) %>%
  group_by(case, recent_6mo_vacc_cut) %>% summarise(mean(has_test))


# data <- data %>% mutate(row_label=1:n(), min_Day=test.Day-6, max_Day=test.Day-3) %>%
#   rowwise() %>%
#   slice(rep(1, 4)) %>%
#   group_by(row_label) %>%
#   mutate(exp_date = seq(min_Day[1], max_Day[1], by = "days")) %>%
#   ungroup() %>%
#   select(-row_label)
# 
# data <- data %>% left_join(housing_testing%>%rename("Coresident"="ResidentId") %>%
#                              select(Coresident, Day, Institution, BuildingId, RoomId),
#                            by=c("Institution", "BuildingId", "RoomId", "exp_date"="Day")) %>% filter(Coresident!=ResidentId)
# data <- data %>% arrange(group, desc(exp_date)) %>% distinct(group, Coresident,.keep_all = T)
# data <- data %>% mutate(row_label=1:n(), min_Day=exp_date-90, max_Day=exp_date-1) %>% 
#   rowwise() %>%
#   slice(rep(1, 90)) %>%
#   group_by(row_label) %>%
#   mutate(coresident.date = seq(min_Day[1], max_Day[1], by = "days")) %>%
#   ungroup() %>%
#   select(-row_label) 
# data <- data %>% left_join(testing %>% select(ResidentId, Day, has_test),
#                            by=c("Coresident"="ResidentId", "coresident.date"="Day")) 
# data <- data %>% group_by(ResidentId, test.Day, Coresident) %>% mutate(test_rate=sum(has_test,na.rm=T)/n()) %>%summarise_all(first)
# data <- data %>% group_by(ResidentId,test.Day)%>%mutate(test_rate=mean(test_rate))%>%summarise_all(first)
# 
