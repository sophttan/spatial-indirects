library(DescTools)

housing_inf <- housing_inf %>% 
  filter(Day >= "2021-12-01") %>% filter(!Institution%>%is.na()) %>%
  group_by(ResidentId) %>% 
  arrange(ResidentId, Day) %>% 
  mutate(change_inst=c(F,abs(diff(Institution))>0)) %>%
  mutate(change_build=c(F,abs(diff(BuildingId))>0)) %>%
  mutate(unique_institutions=length(unique(Institution)),
         unique_buildings=length(unique(BuildingId)))

housing_inf %>% select(ResidentId, Day, Institution, change_inst) %>% filter(!Institution%>%is.na()) %>% head(1000) %>% view()

inst_summary <- housing_inf %>% 
  summarise(mode=Mode(Institution), 
            institutions=first(unique_institutions), buildings=first(unique_buildings),
            change_inst=sum(change_inst), change_build=sum(change_build))
inst_summary

inst_summary %>% filter(changes>200)

inst_summary$change_inst%>%hist()
inst_summary$change_build%>%hist()


housing_inf %>% select(ResidentId, Day, Institution, change_inst) %>% filter(ResidentId==1627978254)

general <- c(1,2,3,7,10,15,16,18,20,23,26,31,34)
institution_reception <- c(4,9,11,14,24,27,30,32,35)
medical <- c(6,8,12)
high_security <- c(5,13,19,21,22,25,28,29,33)

# institution 2 deactivated now
# institution 17 deactivated in 2021 before study period

testing <- read_csv("D:/CCHCS_premium/st/cleaned-data/complete_testing_data051324.csv") %>% filter(Day>="2021-12-01") %>% mutate(has_test=T)
testing <- testing %>% select(ResidentId, Day, Result, has_test)
housing_inf <- housing_inf %>% full_join(testing)

housing_inf <- housing_inf %>%
  mutate(inst_group=case_when(Institution %in% general~"G",
                              Institution %in% institution_reception~"R",
                              Institution %in% medical~"M",
                              Institution %in% high_security~"H"))

housing_test_summary <- housing_inf %>% 
  mutate(week=difftime(Day, "2021-12-01", units = "weeks")%>%floor()%>%as.numeric()) %>%
  group_by(Institution, Day) %>% 
  summarise(week=first(week), inst_group=first(inst_group), 
            tests=sum(has_test,na.rm=T), res = n()) %>%
  group_by(Institution, week) %>% 
  summarise(test=sum(tests)/mean(res),
            inst_group=first(inst_group))

housing_test_summary <- housing_test_summary %>% filter(!Institution %>% is.na())

housing_test_summary %>% filter(inst_group=="G") %>%
  ggplot(aes(week, test, group=factor(Institution), color=factor(Institution))) + geom_line()

housing_test_summary %>% filter(inst_group=="R") %>%
  ggplot(aes(week, test, group=factor(Institution), color=factor(Institution))) + geom_line()

housing_test_summary %>% filter(inst_group=="M") %>%
  ggplot(aes(week, test, group=factor(Institution), color=factor(Institution))) + geom_line()

housing_test_summary %>% filter(inst_group=="H") %>%
  ggplot(aes(week, test, group=factor(Institution), color=factor(Institution))) + geom_line()

inst_summary <- housing_test_summary %>% group_by(Institution) %>% summarise(week_test_rate=mean(test), inst_group=first(inst_group))
inst_summary %>% arrange(inst_group)

inst_summary %>% filter(inst_group=="G") %>% ggplot(aes(week_test_rate)) + geom_histogram()
inst_summary %>% filter(inst_group=="R") %>% ggplot(aes(week_test_rate)) + geom_histogram()
inst_summary %>% filter(inst_group=="M") %>% ggplot(aes(week_test_rate)) + geom_histogram()
inst_summary %>% filter(inst_group=="H") %>% ggplot(aes(week_test_rate)) + geom_histogram()

inst_summary
inst_summary %>% group_by(inst_group) %>% summarise(mean(week_test_rate))

housing_test_summary %>% 
  ggplot(aes(test, group=inst_group, fill=inst_group)) + 
  geom_histogram(aes(y=..density..), position="identity", alpha=0.4) + 
  scale_x_continuous("Weekly test rate")

housing_test_summary %>% 
  filter(inst_group=="G") %>%
  ggplot(aes(test, group=factor(Institution), fill=factor(Institution))) + 
  geom_histogram(aes(y=after_stat(density)), position="identity", alpha=0.4) + 
  scale_x_continuous("Weekly test rate")

housing_test_summary %>% 
  filter(inst_group=="R") %>%
  ggplot(aes(test, group=factor(Institution), fill=factor(Institution))) + 
  geom_histogram(aes(y=after_stat(density)), position="identity", alpha=0.4) + 
  scale_x_continuous("Weekly test rate")

housing_test_summary %>% 
  filter(inst_group=="R") %>%
  ggplot(aes(test)) + 
  geom_histogram(aes(y=after_stat(density))) + 
  scale_x_continuous("Weekly test rate")

housing_test_summary %>% 
  filter(inst_group=="M") %>%
  ggplot(aes(test)) + 
  geom_histogram(aes(y=after_stat(density))) + 
  scale_x_continuous("Weekly test rate")

housing_test_summary %>% 
  filter(inst_group=="M") %>%
  ggplot(aes(test, group=factor(Institution), fill=factor(Institution))) + 
  geom_histogram(aes(y=after_stat(density)), position="identity", alpha=0.4) + 
  scale_x_continuous("Weekly test rate")

housing_test_summary %>% 
  filter(inst_group=="H") %>%
  ggplot(aes(test, group=factor(Institution), fill=factor(Institution))) + 
  geom_histogram(aes(y=after_stat(density)), position="identity", alpha=0.4) + 
  scale_x_continuous("Weekly test rate")
