library(tidyverse)
library(readr)

res <- read_csv(here::here("results/may/dorm/activity_casecontrol_conditional.csv"))
res                 

res <- read_csv(here::here("results/may/building/activity_casecontrol_conditional.csv")) 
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
                  "Severe COVID-19 risk score of roommate",
                  "Average activity (hours) of case or control",
                  "Average activity (hours) of roommate")

row_names_6 <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%",
                 "Cumulative prior SARS-CoV-2 infection in building (proportion)",
                 "Mean time since last SARS-CoV-2 infection in building (months)",
                 "Dormitory size",
                 "Co-residents recently incarcerated (proportion)",
                 "Age of case or control (years)",
                 "Age of roommate (years)",
                 "Severe COVID-19 risk score of case or control",
                 "Severe COVID-19 risk score of roommate",
                 "Average activity (hours) of case or control",
                 "Average activity (hours) of roommate")


row_names_dorm <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+%",
                    "Cumulative prior SARS-CoV-2 infection in dorm (proportion)",
                    "Mean time since last SARS-CoV-2 infection in dorm (months)",
                    "Dormitory size",
                    "Co-residents recently incarcerated (proportion)",
                    "Age of case or control",
                    "Severe COVID-19 risk score of case or control","Average activity (hours) of case or control")


# building tables 
results <- make_tbl(res%>%filter(analysis!="6 month"), rep(row_names_13, 2)) %>% mutate(type=rep(1:2, each=12))
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "type", values_from = "Odds ratio (OR) (95% CI)")

names(results) <- c(" ", "Building vaccine coverage within last 1 month\nOdds ratio (OR) (95% CI)", 
                    "Building vaccine coverage within last 3 months", "Building vaccine coverage within last 6 months")

results2 <- make_tbl(res%>%filter(analysis=="6 month"), row_names_6) 
names(results2) <- c(" ", "Building vaccine coverage within last 6 months")

cbind(rbind(results[1:2,],list("","",""),results[3:nrow(results),]), results2[,2]) %>% 
  write_csv(here::here("tables/may/building/activity_casecontrol_conditional.csv"))



# dorm tables
results <- make_tbl(res, rep(row_names_dorm, 3)) %>% mutate(type=rep(1:3, each=10))
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "type", values_from = "Odds ratio (OR) (95% CI)")

names(results) <- c(" ", "Dorm vaccine coverage within last 1 month\nOdds ratio (OR) (95% CI)", 
                    "Dorm vaccine coverage within last 3 months", "Dorm vaccine coverage within last 6 months")

results %>% write_csv(here::here("tables/may/dorm/activity_casecontrol_conditional.csv"))


