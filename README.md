# Population-level indirect protection from COVID-19 vaccine-derived immunity across spatial scales

This repository contains analytic code for estimating population-level indirect protection conferred by COVID-19 vaccine-derived immunity against SARS-CoV-2 infection. We focus largely on the first two and and half years of vaccine administration (December 2020-May 2023). We adopted our test-negative case-control observational study in 35 California state prisons from prior work, which measured indirect protection between roommates in two-person rooms, to quantify indirect protection among individuals co-residing in the same dormitory room or building. We leveraged differences in vaccine-immunity profiles (population level coverage and timing) of the co-residents of cases and controls to quantify reduction in infection risk (indirect protection) to cases and controls. 

Data used for this analysis is not publicly available. Data requests may be made to the California Correctional Health Care Services and are subject to controlled access due to requirements to enhance protection of this vulnerable incarcerated population. 

The pre-analysis plan developed prior to any analysis can be found in [preanalysis plan FINAL.pdf](https://github.com/sophttan/spatial-indirects/blob/main/preanalysis%20plan%20FINAL.docx). 

## Structure
- `1-cleaning`: contains all code needed for initial cleaning of data 
- `2-analysis`: contains all code for primary and sensitivity analyses
- `3-figures-tables`: contains all code for generating figures and tables
- `results`: contains all results for primary and sensitivity analyses
- `figures`: contains figure outputs (jpg)
- `tables`: contains table outputs (csv) 
- `archive`: contains old scripts used for testing and data exploration
