library(tidyverse)
library(readr)

make_tbl <- function(res, names) {
  res <- res %>% mutate(`Odds ratio (OR) (95% CI)` = paste0(signif(point,3), " (", signif(lb,3), ", ", signif(ub,3), ")"))
  res$x <- names
  res %>% select(1, ncol(.)) %>% rename(" "=x)
}

# dorm results
res <- read_csv(here::here("results/may/dorm/main_casecontrol_conditional.csv"))
res         

row_names_dorm <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%",
                    "Cumulative prior SARS-CoV-2 infection in dorm (proportion)",
                    "Mean time since last SARS-CoV-2 infection in dorm (months)",
                    "Dormitory size",
                    "Co-residents recently incarcerated (proportion)",
                    "Age of case or control",
                    "Severe COVID-19 risk score of case or control")

# dorm tables
results <- make_tbl(res, rep(row_names_dorm, 3)) %>% mutate(type=rep(1:3, each=9))
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "type", values_from = "Odds ratio (OR) (95% CI)")

names(results) <- c(" ", "Dorm vaccine coverage within last 1 month\nOdds ratio (OR) (95% CI)", 
                    "Dorm vaccine coverage within last 3 months", "Dorm vaccine coverage within last 6 months")

results %>% write_csv(here::here("tables/may/dorm/main_casecontrol_conditional.csv"))


# building results
res <- read_csv(here::here("results/may/building/main_casecontrol_conditional.csv")) 
res

row_names_13 <- c("Vaccine coverage 25-50%","Vaccine coverage 50+%",
                  "Cumulative prior SARS-CoV-2 infection in building (proportion)",
                  "Mean time since last SARS-CoV-2 infection in building (months)",
                  "Dormitory size",
                  "Co-residents recently incarcerated (proportion)",
                  "Age of case or control (years)",
                  "Age of roommate (years)",
                  "Severe COVID-19 risk score of case or control",
                  "Severe COVID-19 risk score of roommate")

row_names_6 <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%",
                 "Cumulative prior SARS-CoV-2 infection in building (proportion)",
                 "Mean time since last SARS-CoV-2 infection in building (months)",
                 "Dormitory size",
                 "Co-residents recently incarcerated (proportion)",
                 "Age of case or control (years)",
                 "Age of roommate (years)",
                 "Severe COVID-19 risk score of case or control",
                 "Severe COVID-19 risk score of roommate")

# building tables 
results <- make_tbl(res%>%filter(analysis!="6 month"), rep(row_names_13, 2)) %>% mutate(type=rep(1:2, each=10))
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "type", values_from = "Odds ratio (OR) (95% CI)")

names(results) <- c(" ", "Building vaccine coverage within last 1 month\nOdds ratio (OR) (95% CI)", 
                    "Building vaccine coverage within last 3 months", "Building vaccine coverage within last 6 months")

results2 <- make_tbl(res%>%filter(analysis=="6 month"), row_names_6) 
names(results2) <- c(" ", "Building vaccine coverage within last 6 months")

cbind(rbind(results[1:2,],list("","",""),results[3:nrow(results),]), results2[,2]) %>% 
  write_csv(here::here("tables/may/building/main_casecontrol_conditional.csv"))







res <- read_csv(here::here("results/dorm/"))



res <- read_csv(here::here("results/may/dorm/main_casecontrol_conditional_flu.csv"))
res <- res %>% filter(grepl("vacc|flu",x))
res

row_names_6 <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%","Dormitory flu vaccine coverage during prior season")

results <- make_tbl(res, rep(row_names_6, 3)) %>% mutate(type=rep(1:3, each=4))

res2 <- read_csv(here::here("results/may/dorm/main_casecontrol_conditional_flu_nocovid.csv"))
res2 <- res2 %>% filter(grepl("vacc|flu",x)) %>% make_tbl(names="Dormitory flu vaccine coverage during prior season")

results <- make_tbl(res, rep(row_names_6, 3)) %>% left_join(res2, by=' ')

results %>% write_csv(here::here("tables/may/dorm/casecontrol_conditional_flu.csv"))



res <- read_csv(here::here("results/may/building/main_casecontrol_conditional_seasonflu.csv"))
res <- res %>% filter(grepl("vacc|flu",x))
res

row_names_13 <- c("Vaccine coverage 25-50%","Vaccine coverage 50+%","Flu vaccine coverage")
row_names_6 <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%","Flu vaccine coverage")

results <- make_tbl(res, c(rep(row_names_13,2),row_names_6)) 

res2 <- read_csv(here::here("results/may/building/main_casecontrol_conditional_seasonflu_nocovid.csv"))
res2 <- res2 %>% filter(grepl("vacc|flu",x)) %>% make_tbl(names="Flu vaccine coverage")

results <- results %>% left_join(res2, by=" ")

results %>% write_csv(here::here("tables/may/building/casecontrol_conditional_flu.csv"))



dorm<-read_csv(here::here("results/may/dorm/main_casecontrol_conditional_continuous.csv")) %>% filter(grepl("vacc",x))
building<-read_csv(here::here("results/may/building/main_casecontrol_conditional_continuous.csv")) %>% filter(grepl("vacc",x))

names <- c("Vaccine coverage within last 1 month", 
           "Vaccine coverage within last 3 months", "Vaccine coverage within last 6 months")

dorm%>%rbind(building)%>%make_tbl(rep(names,2))%>%mutate(analysis=rep(c("Dormitory","Building"),each=3))%>%
  pivot_wider(id_cols = " ", names_from = "analysis", values_from = "Odds ratio (OR) (95% CI)")%>%
  write_csv(here::here("tables/may/continuous_both.csv"))


# tables for sensitivity analyses of statistical specification
main<-read_csv(here::here("results/may/dorm/main_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
uncond<-read_csv(here::here("results/may/dorm/main_casecontrol_unconditional_norobust.csv")) %>% filter(grepl("vacc",x))
uncond_robust<-read_csv(here::here("results/may/dorm/main_casecontrol_unconditional.csv")) %>% filter(grepl("vacc",x))

var<-rep(c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%"),3)
main%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%
  cbind(uncond%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `),
        uncond_robust%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `)) %>%
  write_csv(here::here("tables/may/dorm/casecontrol_statistical_sensitivity.csv"))


# tables for sensitivity analyses of statistical specification
main<-read_csv(here::here("results/may/building/main_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
uncond<-read_csv(here::here("results/may/building/main_unconditional_norobust.csv")) %>% filter(grepl("vacc",x))
uncond_robust<-read_csv(here::here("results/may/building/main_casecontrol_unconditional.csv")) %>% filter(grepl("vacc",x))

var<-c(rep(c("Vaccine coverage 25-50%","Vaccine coverage 50+%"),2), c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%"))
main%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%
  cbind(uncond%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `),
        uncond_robust%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `)) %>%
  write_csv(here::here("tables/may/building/casecontrol_statistical_sensitivity.csv"))


# tables for sensitivity analyses of timing of inclusion
main<-read_csv(here::here("results/may/dorm/main_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
day3<-read_csv(here::here("results/may/dorm/3day_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
day06<-read_csv(here::here("results/may/dorm/0-6day_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
day69<-read_csv(here::here("results/may/dorm/6-9day_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))

var<-rep(c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%"),4)
main%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%
  cbind(day3%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `),
        day06%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `),
        day69%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `)) %>%
  write_csv(here::here("tables/may/dorm/casecontrol_timing.csv"))


# tables for sensitivity analyses of timing of inclusion
main<-read_csv(here::here("results/may/building/main_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
day3<-read_csv(here::here("results/may/building/3day_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
day06<-read_csv(here::here("results/may/building/0-6day_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
day69<-read_csv(here::here("results/may/building/6-9day_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))

var<-c(rep(c("Vaccine coverage 25-50%","Vaccine coverage 50+%"),2), c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%"))
main%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%
  cbind(day3%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `),
        day06%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `),
        day69%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `)) %>%
  write_csv(here::here("tables/may/building/casecontrol_timing.csv"))



# tables for sensitivity analyses of repeated measures
main<-read_csv(here::here("results/may/dorm/main_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
win30<-read_csv(here::here("results/may/dorm/30window_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
nowin<-read_csv(here::here("results/may/dorm/nowindow_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))

var<-rep(c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%"),3)
main%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%
  cbind(win30%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `),
        nowin%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `)) %>%
  write_csv(here::here("tables/may/dorm/casecontrol_window.csv"))


# tables for sensitivity analyses of repeated measures 
main<-read_csv(here::here("results/may/building/main_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
win30<-read_csv(here::here("results/may/building/30window_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
# nowin<-read_csv(here::here("results/may/building/nowindow_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))

var<-c(rep(c("Vaccine coverage 25-50%","Vaccine coverage 50+%"),2), c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%"))
main%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%
  cbind(win30%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `))%>%
        # nowin%>%filter(grepl("vacc",x))%>%make_tbl(var)%>%select(!` `)) %>%
  write_csv(here::here("tables/may/building/casecontrol_window.csv"))



# table for variant anlaysis
var<-read_csv(here::here("results/may/dorm/omicron_analysis.csv")) %>% filter(grepl("vacc",x))
var
results <- make_tbl(var, var$analysis) %>% mutate(variant=var$variant)
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "variant", names_sort = T, values_from = "Odds ratio (OR) (95% CI)")
results%>%write_csv(here::here("tables/may/dorm/casecontrol_omicron.csv"))


# table for bivalent anlaysis
main<-read_csv(here::here("results/may/dorm/vaccine_analysis.csv")) %>% filter(grepl("vacc",x))
main
results <- make_tbl(main, rep(var$analysis%>%unique(), each=2)) %>% mutate(vaccine=main$vaccine)
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "vaccine", values_from = "Odds ratio (OR) (95% CI)")
results%>%write_csv(here::here("tables/may/dorm/casecontrol_bivalent.csv"))





