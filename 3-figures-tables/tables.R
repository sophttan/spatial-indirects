library(tidyverse)
library(readr)

res <- read_csv(here::here("results/may/dorm/main_casecontrol_conditional.csv"))
res                 

res <- read_csv(here::here("results/may/building/main_casecontrol_conditional.csv")) 
res

make_tbl <- function(res, names) {
  res <- res %>% mutate(`Odds ratio (OR) (95% CI)` = paste0(signif(point,3), " (", signif(lb,3), ", ", signif(ub,3), ")"))
  res$x <- names
  res %>% select(1, ncol(.)) %>% rename(" "=x)
}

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


row_names_dorm <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%",
                    "Cumulative prior SARS-CoV-2 infection in dorm (proportion)",
                    "Mean time since last SARS-CoV-2 infection in dorm (months)",
                    "Dormitory size",
                    "Co-residents recently incarcerated (proportion)",
                    "Age of case or control",
                    "Severe COVID-19 risk score of case or control")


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



# dorm tables
results <- make_tbl(res, rep(row_names_dorm, 3)) %>% mutate(type=rep(1:3, each=9))
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "type", values_from = "Odds ratio (OR) (95% CI)")

names(results) <- c(" ", "Dorm vaccine coverage within last 1 month\nOdds ratio (OR) (95% CI)", 
                    "Dorm vaccine coverage within last 3 months", "Dorm vaccine coverage within last 6 months")

results %>% write_csv(here::here("tables/dorm/main_casecontrol_conditional.csv"))





res <- read_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_flu.csv"))



res <- read_csv(here::here("results/may/dorm/"))
res <- res %>% filter(grepl("vacc",x))
res

row_names_6 <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%","Flu vaccine coverage")

results <- make_tbl(res, rep(row_names_6, 3)) %>% mutate(type=rep(1:3, each=4))
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "type", values_from = "Odds ratio (OR) (95% CI)")

names(results) <- c(" ", "Dorm vaccine coverage within last 1 month\nOdds ratio (OR) (95% CI)", 
                    "Dorm vaccine coverage within last 3 months", "Dorm vaccine coverage within last 6 months")
results %>% write_csv(here::here("tables/dorm/loose_institution_window_casecontrol_conditional_flu.csv"))


res <- read_csv(here::here("results/building/7daywindow_casecontrol_conditional_flu.csv"))
res <- res %>% filter(grepl("vacc",x))
res
row_names_13 <- c("Vaccine coverage 25-50%","Vaccine coverage 50+%","Flu vaccine coverage")

row_names_6 <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%","Flu vaccine coverage")

results <- make_tbl(res[1:6,], rep(row_names_13, 2)) %>% mutate(type=rep(1:2, each=3))
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "type", values_from = "Odds ratio (OR) (95% CI)")

names(results) <- c(" ", "Building vaccine coverage within last 1 month\nOdds ratio (OR) (95% CI)", 
                    "Building vaccine coverage within last 3 months")

results2 <- make_tbl(res[7:10,], row_names_6) 
names(results2) <- c(" ", "Building vaccine coverage within last 6 months")

cbind(rbind(results[1:2,],list("","",""),results[3:nrow(results),]), results2[,2]) %>% 
  write_csv(here::here("tables/building/window_casecontrol_conditional_flu.csv"))



read_csv(here::here("results/may/dorm/main_casecontrol_conditional_continuous.csv")) %>% filter(grepl("vacc",x))


read_csv(here::here("results/may/dorm/main_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
read_csv(here::here("results/may/dorm/main_casecontrol_unconditional_norobust.csv")) %>% filter(grepl("vacc",x))
read_csv(here::here("results/may/dorm/main_casecontrol_unconditional.csv")) %>% filter(grepl("vacc",x))


read_csv(here::here("results/may/building/main_casecontrol_conditional.csv")) %>% filter(grepl("vacc",x))
read_csv(here::here("results/may/building/main_unconditional_norobust.csv")) %>% filter(grepl("vacc",x))
read_csv(here::here("results/may/building/main_casecontrol_unconditional.csv")) %>% filter(grepl("vacc",x))



read_csv(here::here("results/may/building/main_casecontrol_conditional_seasonflu.csv")) %>% filter(grepl("vacc|flu",x))
read_csv(here::here("results/may/building/main_casecontrol_conditional_seasonflu_nocovid.csv")) %>% filter(grepl("flu",x))



read_csv(here::here("results/may/dorm/main_casecontrol_conditional_flu.csv")) %>% filter(grepl("vacc|flu",x))
read_csv(here::here("results/may/dorm/main_casecontrol_conditional_flu_nocovid.csv")) %>% filter(grepl("flu",x))
