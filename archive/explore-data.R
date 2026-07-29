rm(list=ls())
gc() 

inf <- read_csv("D:/CCHCS_premium/st/cleaned-data/infection_data051324.csv") %>% filter(Day <= "2022-12-15")
vaccine <- read_csv("D:/CCHCS_premium/st/leaky/cleaned-data/complete_vaccine_data121523.csv") %>% filter(Date_offset <= "2022-12-15")

full <- inf %>% select(ResidentId, num_pos, Day) %>% mutate(inf=1) %>%
  full_join(vaccine %>% select(ResidentId, Date, num_dose) %>% mutate(inf=0), 
            by=c("ResidentId", "Day"="Date", "inf"))

full <- full %>% 
  arrange(ResidentId, Day) %>% 
  group_by(ResidentId) %>%
  mutate(time_diff=c(0, diff(Day)),
         inf_diff=c(0,diff(inf))) %>%
  mutate(type=case_when(inf_diff==0&inf==0~"vacc",
                        inf_diff==0&inf==1~"inf",
                        inf_diff==1~"vacc-inf",
                        inf_diff==-1~"inf-vacc"))
gc()
