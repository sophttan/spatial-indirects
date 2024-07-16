###################################################################################################
#Title: Non-Severe Waning VE Model
#Author: Hailey Park
#Date: July 25, 2023
###################################################################################################

rm(list=ls())

setwd(here::here())

#Loading in libraries
library(readr)
library(dplyr)
library(tidyverse)
library(ggplot2)
library(tidyr)
library(tibble)
library(reshape2)
library(lubridate)
library(scales)
library(lme4)
library(merTools)
library(sjstats)

#Load in raw datasets
waning_data <- read.csv("waning-data/nonsevere waning data absolute 011024.csv") 
weights <- read.csv("waning-data/nonsevere waning data weights 071524.csv") 
# waning_data_95ui <- read.csv("data/raw-data/nonsevere waning data absolute 090623 95ui.csv")

#Reformat data to long and clean data
long_data_mean <- melt(waning_data) %>% filter(!is.na(value)) %>% 
  mutate(months = as.numeric(substr(variable,6,8)),  #months
         prior_inf = ifelse(Prior.Infection == "Yes", 1, 0),
         ve =  value/100, 
         num_doses = factor(Vaccine.Status, levels = c("Unvaccinated", "2-dose", "3-dose"), ordered = TRUE),
         study = as.factor(Reference),
         estimate = "mean") %>%
  dplyr::select(c(months, prior_inf, ve, num_doses, study, estimate)) %>%
  filter(grepl("Bobrovitz", study)) %>%
  mutate(ve_input = log(1 - ve),  #log of 1-VE
         month_input = log(months)) 

long_data_weights <- melt(weights) %>% filter(!is.na(value)) %>%
  mutate(months = as.numeric(substr(variable,6,8)),  #months
         prior_inf = ifelse(Prior.Infection == "Yes", 1, 0),
         num_doses = factor(Vaccine.Status, levels = c("Unvaccinated", "2-dose", "3-dose"), ordered = TRUE),
         study = as.factor(References),
         weight = value) %>%
  mutate(study=if_else(grepl("Bobrovitz", study), "Bobrovitz et al (Lancet, 2023)", "COVID Forecasting Team (Lancet, 2023)") %>% as.factor()) %>%
  dplyr::select(c(months, prior_inf, num_doses, study, weight))


#Merge weights to raw waning data
merged_data <- merge(long_data_mean, long_data_weights, by = c("months", "prior_inf", "num_doses", "study"), all.x = TRUE) 


#Fit model
nonsevere_model <- lm(ve_input ~ month_input + num_doses + prior_inf, 
                      data = merged_data)
summary(nonsevere_model)


#Prediction for waning model (monthly timescale)
new_data_monthly <- expand.grid(num_doses=factor(0:2, labels=c("Unvaccinated", "2-dose", "3-dose"), ordered = T), prior_inf = c(0,1))
prediction_data_monthly <- new_data_monthly[rep(seq_len(nrow(new_data_monthly)), 25),] %>% as.data.frame()
prediction_data_monthly
prediction_data_monthly$month_input <- rep(log(c(0.5, 1:24)), each = 6)
prediction_data_monthly$months <- rep((c(0.5, 1:24)), each = 6)

preds_monthly <- predict(nonsevere_model, newdata = prediction_data_monthly, allow.new.levels = TRUE)
prediction_data_monthly$ve_pred <- 1 - exp(preds_monthly)


#Plot curves
plot_data <- prediction_data_monthly
plot_data[plot_data$num_doses=="Unvaccinated"&plot_data$prior_inf==0,]$ve_pred <- 0
plot_data[plot_data$ve_pred<0,]$ve_pred <- 0

plot_data %>% 
  mutate(prior_inf=factor(prior_inf, labels=c("no prior infection", "prior infection"))) %>% 
  ggplot(aes(months, ve_pred*100, group=interaction(num_doses, prior_inf), color=interaction(num_doses, prior_inf, sep =" - "))) + 
  geom_line() + 
  scale_color_discrete("Vaccine and infection status") + 
  scale_x_continuous("Months") + 
  scale_y_continuous("Protection against infection", limits=c(0,100), breaks=seq(0,100,20)) 

ggsave(here::here("figures/waning-curves.jpg"), height=4, width = 6)

prediction_data_monthly %>% as.data.frame() %>% dplyr::select(!month_input) %>% write_csv("waning-data/waning-predictions.csv")
