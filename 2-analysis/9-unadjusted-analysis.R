# Sophia Tan 3/4/24
# Main regression results

library(tidyverse)
library(readr)
library(lubridate)
library(survival)
library(lmtest)
library(sandwich)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_may-092226.csv")

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_may-092526.csv")


data_subset_any <- data %>% group_by(group) %>% 
  arrange(group, desc(case)) %>% 
  filter(case==1|any(any_vacc!=any_vacc[1])) %>% 
  filter(n()>1)
data_subset_any <- data_subset_any %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_any %>% group_by(case) %>% 
  summarise(mean=sum(weights*any_vacc)/sum(weights), sd=sqrt(wtd.var(any_vacc, weights)))

data_subset_1mo <- data %>% group_by(group) %>% 
  arrange(group, desc(case)) %>% 
  filter(case==1|any(recent_1mo_vacc[1]!=recent_1mo_vacc)) %>% 
  filter(n()>1)
data_subset_1mo <- data_subset_1mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_1mo %>% group_by(case) %>% 
  summarise(mean=sum(weights*recent_1mo_vacc)/sum(weights), sd=sqrt(wtd.var(recent_1mo_vacc, weights)))

data_subset_3mo <- data %>% group_by(group) %>% 
  arrange(group, desc(case)) %>% 
  filter(case==1|any(recent_3mo_vacc[1]!=recent_3mo_vacc)) %>% 
  filter(n()>1)
data_subset_3mo <- data_subset_3mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_3mo %>% group_by(case) %>% 
  summarise(mean=sum(weights*recent_3mo_vacc)/sum(weights), sd=sqrt(wtd.var(recent_3mo_vacc, weights)))

data_subset_6mo <- data %>% group_by(group) %>% 
  arrange(group, desc(case)) %>% 
  filter(case==1|any(recent_6mo_vacc[1]!=recent_6mo_vacc)) %>% 
  filter(n()>1)
data_subset_6mo <- data_subset_6mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_6mo %>% group_by(case) %>% 
  summarise(mean=sum(weights*recent_6mo_vacc)/sum(weights), sd=sqrt(wtd.var(recent_6mo_vacc, weights)))

data_subset_1mo <- data_subset_1mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_3mo <- data %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(case==1|recent_3mo_vacc[1]!=recent_3mo_vacc) %>% filter(n()>1)
data_subset_3mo <- data_subset_3mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))
data_subset_6mo <- data %>% group_by(group) %>% arrange(group, desc(case)) %>% filter(case==1|recent_6mo_vacc[1]!=recent_6mo_vacc) %>% filter(n()>1)
data_subset_6mo <- data_subset_6mo %>% group_by(group) %>% mutate(weights=if_else(case==1|n()==2, 1, 0.5))


glm(formula = case ~ recent_1mo_vacc,family="binomial",data=data) %>% format_results()
glm(formula = case ~ recent_1mo_vacc,family="binomial",data=data_subset_1mo) %>% format_results()

glm(formula = case ~ recent_1mo_vacc + factor(variant) + factor(housing_label),family="binomial",data=data) %>% summary()

clogit(case ~ recent_1mo_vacc_cut_fix + strata(group), data=data) %>% format_results()
clogit(case ~ recent_1mo_vacc_cut_fix + strata(group), data=data_subset_1mo) %>% format_results()

data %>% group_by(group) %>% 
  select(group, case, recent_1mo_vacc_cut_fix) %>% 
  pivot_wider(id_cols = "group", names_from = "case", values_from = "recent_1mo_vacc_cut_fix") %>% unnest() %>%
  pivot_wider(id_cols = `0`, names_from = `1`, values_from = group, values_fn = length, names_sort = T) %>% arrange(`0`)

data %>% group_by(group) %>%
  select(group, case, recent_3mo_vacc_cut_fix) %>% 
  pivot_wider(id_cols = "group", names_from = "case", values_from = "recent_3mo_vacc_cut_fix") %>% unnest() %>%
  pivot_wider(id_cols = `0`, names_from = `1`, values_from = group, values_fn = length, names_sort = T) %>% arrange(`0`)

data %>% group_by(group) %>% 
  select(group, case, recent_6mo_vacc_cut) %>% 
  pivot_wider(id_cols = "group", names_from = "case", values_from = "recent_6mo_vacc_cut") %>% unnest() %>%
  pivot_wider(id_cols = `0`, names_from = `1`, values_from = group, values_fn = length, names_sort = T) %>% arrange(`0`)
