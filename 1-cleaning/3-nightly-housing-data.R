# Sophia Tan 12/15/23 - updated 3/18/26 to include more housing data
# Clean nightly housing data 5/26/23

source(here::here("0-config.R"))

setwd("D:/CCHCS_premium/CDCR Data/May 26 2023 Data/")

# Include housing data starting 2/28/2020
# Use read_csv_chunked to iterate through the file
# The callback function will be applied to each chunk
# If you want to combine the results, you need to handle that in the callback, 
# or use an alternative package like 'arrow' if the result is still too large
f <- function(x, pos) subset(x, Night>="2020-02-28")
nh <- read_delim_chunked("NightlyHousing_20230526.csv", DataFrameCallback$new(f), chunk_size = 50000000, delim = ";")

nh <- nh %>% select(Night,ResidentId,RoomId,Institution,BuildingId,HousingProgram,ActivityCohortId,RoomType)

nh <- nh %>% mutate(Night=as.Date(Night), Day=Night+1)

gc()

# save data
nh %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/housing_full_pandemic_051323-03182026.csv")


# check out the results
nh <- read_csv("D:/CCHCS_premium/st/indirects/spatial/housing_full_pandemic_051323-03182026.csv")

head(nh)

min(nh$Night)
max(nh$Night)

# nh <- nh %>% mutate(Night=as.Date(Night), Day=Night+1)

general_housing <- c("PF","VAR","FV","GP")
medical <- c("OHU","CTC","EOP","PIP","FLX","ICF","MCB","HSP","PSU")
work<-c("FH","WC","CMP")
sensitive <- c("SNY","ASU","DR","SHU","SRH","PHU","LRH","RGP")
reception <- c("THU","RC")

solid_80s <- c(1,2,3,6,7,8,13,16,19,20,21,22,23,24,25,26,27,28,29,31,33,34,35)
solid_40s <- c(4,5,10,15,17,30)
barred_unknown <- c(9,11,12,14,18,32)

nh <- nh %>%
  mutate(hp_group=case_when(HousingProgram %in% general_housing~"G",
                            HousingProgram %in% medical~"M",
                            HousingProgram %in% reception~"R",
                            HousingProgram %in% sensitive~"S",
                            HousingProgram %in% work~"W"))

nh <- nh %>% 
  mutate(inst_group=case_when(Institution %in% solid_80s|Institution %in% solid_40s~"S",
                              Institution %in% barred_unknown~"B"),
         hp_group=case_when(HousingProgram %in% general_housing|HousingProgram %in% sensitive|HousingProgram %in% work~"G",
                            HousingProgram %in% medical~"M",
                            HousingProgram %in% reception~"R"))

summary_data <- nh %>% group_by(Institution, inst_group, BuildingId, hp_group) %>% group_keys()
summary_data %>% group_by(Institution, BuildingId) %>% filter(n()>1)
excluded_buildings <- summary_data %>% group_by(Institution, BuildingId) %>% filter(n()>1) %>% group_keys()
included_buildings <- summary_data %>% group_by(Institution, BuildingId) %>% filter(n()==1)
included_buildings_labeled <- included_buildings %>% group_by(inst_group, hp_group) %>% mutate(housing_label=cur_group_id())
included_buildings_labeled %>% write_csv("D:/CCHCS_premium/st/indirects/spatial/housing_labels_group_may.csv")
