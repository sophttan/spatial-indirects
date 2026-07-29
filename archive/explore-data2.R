library(tidyverse)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/building_coresidents_fullcovariates_120424.csv")
data

data <- data %>% group_by(id, Coresident) %>% mutate(current.inf.coresident=any(current.inf.coresident, na.rm=T))

data <- data %>% 
  select(group, id, ResidentId, test.Day, case, Institution, BuildingId, 
         Roommate, has.prior.inf.roommate, time_since_inf.roommate, dose.roommate.adjusted, has.vacc.roommate.binary, time_since_vacc.roommate, 
         Coresident, 
         has.prior.inf.coresident, last.inf.coresident, current.inf.coresident, time_since_inf.coresident,
         last.vacc.coresident, dose.coresident.adjusted, has.vacc.coresident.binary, time_since_vacc.coresident) %>%
  group_by(id, Coresident) %>% summarise_all(first)

data_summary <- data %>% 
  group_by(id, group, ResidentId, Roommate, test.Day, case, Institution, BuildingId) %>% 
  summarise(Roommate=first(Roommate),
            has.prior.inf.roommate=first(has.prior.inf.roommate),
            time_since_inf.roommate=first(time_since_inf.roommate),
            dose.roommate.adjusted=first(dose.roommate.adjusted),
            has.vacc.roommate.binary=first(has.vacc.roommate.binary),
            time_since_vacc.roommate=first(time_since_vacc.roommate),
            frac_vacc=mean(has.vacc.coresident.binary)*100,
            frac_inf=mean(has.prior.inf.coresident)*100,
            vacc=median(time_since_vacc.coresident,na.rm=T),
            inf=median(time_since_inf.coresident,na.rm=T),
            current=mean(current.inf.coresident)*100)
data_summary$vacc%>%hist()
data_summary$inf%>%hist()
data_summary$current%>%hist()

data_summary %>% ggplot(aes(frac_vacc, vacc)) + geom_point()
data_summary %>% ggplot(aes(frac_inf, inf)) + geom_point()

data_summary %>% ggplot(aes(vacc, inf)) + geom_point()
data_summary %>% ggplot(aes(vacc, current)) + geom_point()

library(plotly)
plot_ly(data_summary, x = ~vacc, y = ~inf, z = ~current, type = "scatter3d", mode = "markers",
        marker = list(size = 3)) %>%
  layout(title = "3D Scatter Plot",
         scene = list(xaxis = list(title = "Time since vaccine"),
                      yaxis = list(title = "Time since infection"),
                      zaxis = list(title = "Percent current infection")))


data_summary %>% group_by(group) %>% arrange(desc(case)) %>% 
  summarise(current=current[1]-current, inf=inf[1]-inf, vacc=vacc[1]-vacc)


data_summary
data_summary %>% group_by(group) %>% filter(!all(has.prior.inf.roommate==first(has.prior.inf.roommate)))
data_summary %>% group_by(group) %>% filter(!all(dose.roommate.adjusted==first(dose.roommate.adjusted)))

rs