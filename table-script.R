library(tidyverse)
library(readr)

res <- read_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional.csv"))
res                 


make_tbl <- function(res, names) {
  res <- res %>% mutate(`Odds ratio (OR) (95% CI)` = paste0(signif(point,3), " (", signif(lb,3), ", ", signif(ub,3), ")"))
  res$x <- names
  res %>% select(1, ncol(.)) %>% rename(" "=x)
}

row_names <- c("Vaccine coverage 25-50%","Vaccine coverage 50-75%","Vaccine coverage 75+",
               "Cumulative prior SARS-CoV-2 infection in dorm (proportion)",
               "Mean time since last SARS-CoV-2 infection in dorm (days)",
               "Dormitory size",
               "Co-residents recently incarcerated (proportion)",
               "Age of case or control",
               "Severe COVID-19 risk score of case or control")

results <- make_tbl(res, rep(row_names, 3)) %>% mutate(type=rep(1:3, each=9))
rownames(results) <- NULL
results <- results%>%pivot_wider(id_cols = " ", names_from = "type", values_from = "Odds ratio (OR) (95% CI)")

names(results) <- c(" ", "Dorm vaccine coverage within last 1 month\nOdds ratio (OR) (95% CI)", 
                    "Dorm vaccine coverage within last 3 months", "Dorm vaccine coverage within last 6 months")

results %>% write_csv(here::here("tables/dorm/loose_institution_window_casecontrol_conditional.csv"))
