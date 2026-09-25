# Sophia Tan
# Code for making figures

library(tidyverse)
library(readr)
require(patchwork)
require(ggplot2)
require(cowplot)
require(ggh4x)
require(RColorBrewer)

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_building_may-092526.csv")

data <- read_csv("D:/CCHCS_premium/st/indirects/spatial/final_dorm_may-092226.csv")

res <- read_csv(here::here("results/may/dorm/main_casecontrol_conditional.csv"))
res <- res %>% filter(grepl("vacc", x))
res <- res %>% mutate(prop=rep(c("25-49%", "50-74%", "75+%"),3))
res <- res %>% mutate(analysis = c(rep("Within 1 month",3),rep("Within 3 months",3),rep("Within 6 months",3)))

# res <- read_csv(here::here("results/building/7daywindow_casecontrol_conditional_newbin.csv"))#%>% filter(grepl("1mo|3mo", x))
res2 <- read_csv(here::here("results/may/building/main_casecontrol_conditional.csv"))#%>% filter(grepl("6mo", x))
res2 <- res2 %>% filter(grepl("vacc", x))
# res <- res %>% mutate(prop=rep(c("25-49%", "50-74%", "75+%"),3))

res <- res2 %>% mutate(prop=c(rep(c("25-49%", "50+%"),2),c("25-49%", "50-74%", "75+%")))
res <- res %>% mutate(analysis = c(rep("Within 1 month",2),rep("Within 3 months",2),rep("Within 6 months",3)))
# convert OR to indirect protection
res <- res%>% mutate(point=(1-point)*100, 
                              lb=(1-lb)*100, 
                              ub=(1-ub)*100)

p2 <- ggplot(res, aes(x=prop, y=point)) + geom_point() + 
  geom_errorbar(aes(ymin=lb, ymax=ub), width=0.2) + 
  geom_hline(yintercept=0, linetype=2) +   
  geom_label(aes(y=lb+8,label=paste0("N=",n)),size=3,label.size = NA)+
  facet_grid2(~analysis, space="free_x", scales="free_x", render_empty = F, switch = "y") + 
  scale_y_continuous(position = "left", "Indirect protection (%)",breaks=seq(-50,100,25)) + 
  scale_x_discrete("Building vaccine coverage (%)") + 
  scale_color_brewer(palette = "Dark2") + 
  labs(subtitle="A") + theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=12, family="Arial")) 
p2

p1 <- data %>% ggplot(aes(n_mean)) + geom_histogram(aes(), binwidth = 25) + 
  scale_x_continuous("Building population size (persons)", expand=c(0,0)) + 
  scale_y_continuous("Number of buildings", expand = c(0,0)) + 
  labs(subtitle="B")+
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=12, family="Arial")) 

p3 <- data %>% ggplot(aes(as.POSIXct(test.Day))) + geom_histogram(aes()) + 
  scale_x_datetime("Date of study inclusion", date_labels = "%b %y", 
                   date_breaks = "2 month", expand = c(0,0)) + #, limits = as.POSIXct(c("2020-12-01", "2022-12-15"))) + 
  scale_y_continuous("Number of\ncases and controls", expand = c(0,0), limits=c(0,3000)) + 
  labs(subtitle="C")+
  theme(legend.position = "none",
        axis.text.x = element_text(angle=90, vjust=1),
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        text=element_text(size=12, family="Arial")) 


p2/(p1|p3) 

ggsave(here::here("figures/building_main_density_may.jpg"), width=8, height=6.5, dpi=300)
ggsave(here::here("figures/building_main_density_may.eps"), units="mm", width=160, height=130)



# plot binary and hybrid immunity indirect protection
p2<-ggplot(res, aes(x=prop, y=point)) + geom_point() + 
  geom_errorbar(aes(ymin=lb, ymax=ub), width=0.2) + 
  geom_hline(yintercept=0, linetype=2) +   
  geom_label(aes(y=lb+8,label=paste0("N=",n)),size=3,label.size = NA)+
  facet_grid2(~analysis, space="free_x", scales="free_x", render_empty = F, switch = "y") + 
  scale_y_continuous(position = "left", "Indirect protection (%)",breaks=seq(-25,100,25)) + 
  scale_x_discrete("Dormitory room vaccine coverage") + 
  scale_color_brewer(palette = "Dark2") + 
  labs(subtitle="A") + 
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=12, family="Arial")) 

p2

p1 <- data %>% mutate(n=n+1) %>% ggplot(aes(n)) + geom_histogram(aes(), binwidth = 10) + 
  scale_x_continuous("Dormitory room population size (persons)", expand=c(0,0)) + 
  scale_y_continuous("Number of dormitory rooms", expand = c(0,0)) + 
  labs(subtitle="B")+
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=12, family="Arial")) 

p2/(p1|p3)
ggsave(here::here("figures/dorm_main_density_may.jpg"), width=8, height=6.5, dpi=300)
ggsave(here::here("figures/dorm_main_density_may.eps"), units="mm", width=160, height=130)


res <- read_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_activity.csv"))
res <- res %>% filter(grepl("vacc", x))
res <- res %>% mutate(prop=rep(c("25-49%", "50-74%", "75+%"),6))
res
# convert OR to indirect protection
res <- res%>% mutate(point=(1-point)*100, 
                     lb=(1-lb)*100, 
                     ub=(1-ub)*100)
res <- res %>% mutate(sub=factor(sub, levels=c("low","high")))
ggplot(res, aes(x=prop, y=point)) + geom_point(position = position_dodge2(0.2)) + 
  geom_errorbar(aes(ymin=lb, ymax=ub, color=sub), width=0.2, position = position_dodge2(0.2)) + 
  geom_hline(yintercept=0, linetype=2) +   
  facet_grid2(~analysis, space="free_x", scales="free_x", render_empty = F, switch = "y") + 
  scale_y_continuous(position = "left", "Indirect protection (%)",breaks=seq(-50,100,25)) + 
  scale_x_discrete("Dormitory vaccine coverage") + 
  scale_color_brewer("Activity", palette = "Dark2", labels=c("Low","High")) + 
  theme(legend.position = "bottom",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Helvetica")) 


res <- read_csv(here::here("results/building/7daywindow_casecontrol_conditional_activity.csv"))
res <- res %>% filter(grepl("vacc", x))
res <- res %>% mutate(prop=c(rep(c("25-49", "50+"),4),rep(c("25-49", "50-74", "75+"),2)))
res
# convert OR to indirect protection
res <- res%>% mutate(point=(1-point)*100, 
                     lb=(1-lb)*100, 
                     ub=(1-ub)*100)
res <- res %>% mutate(sub=factor(sub, levels=c("low","high")))
ggplot(res%>%filter(!(x=="recent_1mo_vacc_cut_fix[0.25,0.5)"&sub=="high")), aes(x=prop, y=point)) + geom_point(position = position_dodge2(0.2)) + 
  geom_errorbar(aes(ymin=lb, ymax=ub, color=sub), width=0.2, position = position_dodge2(0.2)) + 
  geom_hline(yintercept=0, linetype=2) +   
  facet_grid2(~analysis, space="free_x", scales="free_x", render_empty = F, switch = "y") + 
  scale_y_continuous(position = "left", "Indirect protection (%)",limits=c(-150,100),breaks=seq(-150,100,25)) + 
  scale_x_discrete("Building vaccine coverage") + 
  scale_color_brewer("Activity", palette = "Dark2", labels=c("Low","High")) + 
  theme(legend.position = "bottom",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Helvetica")) 



res <- read_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_flu.csv"))
res <- res %>% filter(grepl("vacc", x))
res <- res %>% mutate(prop=rep(c("25-49%", "50-74%", "75+%"),6))
res
# convert OR to indirect protection
res <- res%>% mutate(point=(1-point)*100, 
                     lb=(1-lb)*100, 
                     ub=(1-ub)*100)
res <- res %>% mutate(sub=factor(sub, levels=c("low","high")))
ggplot(res, aes(x=prop, y=point)) + geom_point(position = position_dodge2(0.2)) + 
  geom_errorbar(aes(ymin=lb, ymax=ub, color=sub), width=0.2, position = position_dodge2(0.2)) + 
  geom_hline(yintercept=0, linetype=2) +   
  facet_grid2(~analysis, space="free_x", scales="free_x", render_empty = F, switch = "y") + 
  scale_y_continuous(position = "left", "Indirect protection (%)",breaks=seq(-50,100,25)) + 
  scale_x_discrete("Dormitory vaccine coverage") + 
  scale_color_brewer("Activity", palette = "Dark2", labels=c("Low","High")) + 
  theme(legend.position = "bottom",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Helvetica")) 


res <- read_csv(here::here("results/building/7daywindow_casecontrol_conditional_activity.csv"))
res <- res %>% filter(grepl("vacc", x))
res <- res %>% mutate(prop=c(rep(c("25-49", "50+"),4),rep(c("25-49", "50-74", "75+"),2)))
res
# convert OR to indirect protection
res <- res%>% mutate(point=(1-point)*100, 
                     lb=(1-lb)*100, 
                     ub=(1-ub)*100)
res <- res %>% mutate(sub=factor(sub, levels=c("low","high")))
ggplot(res%>%filter(!(x=="recent_1mo_vacc_cut_fix[0.25,0.5)"&sub=="high")), aes(x=prop, y=point)) + geom_point(position = position_dodge2(0.2)) + 
  geom_errorbar(aes(ymin=lb, ymax=ub, color=sub), width=0.2, position = position_dodge2(0.2)) + 
  geom_hline(yintercept=0, linetype=2) +   
  facet_grid2(~analysis, space="free_x", scales="free_x", render_empty = F, switch = "y") + 
  scale_y_continuous(position = "left", "Indirect protection (%)",limits=c(-150,100),breaks=seq(-150,100,25)) + 
  scale_x_discrete("Building vaccine coverage") + 
  scale_color_brewer("Activity", palette = "Dark2", labels=c("Low","High")) + 
  theme(legend.position = "bottom",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Helvetica")) 

res <- read_csv(here::here("results/building/7daywindow_casecontrol_conditional_flu.csv"))
res <- res %>% filter(grepl("vacc", x))
res <- res %>% mutate(prop=c(rep(c("25-49", "50+", "Flu"),2),c("25-49", "50-74", "75+","Flu")))
res <- res%>% mutate(point=(1-point)*100, 
                     lb=(1-lb)*100, 
                     ub=(1-ub)*100)
ggplot(res, aes(x=prop, y=point)) + geom_point() + 
  geom_errorbar(aes(ymin=lb, ymax=ub), width=0.2) + 
  geom_hline(yintercept=0, linetype=2) +   
  facet_grid2(~analysis, space="free_x", scales="free_x", render_empty = F, switch = "y") + 
  scale_y_continuous(position = "left", "Indirect protection (%)",limits=c(-180,100),breaks=seq(-200,100,25)) + 
  scale_x_discrete("Building vaccine coverage") + 
  scale_color_brewer("Activity", palette = "Dark2", labels=c("Low","High")) + 
  theme(legend.position = "bottom",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Helvetica")) 



dorm_cont <- read_csv(here::here("results/may/dorm/main_casecontrol_conditional_continuous.csv")) %>% filter(grepl("vacc", x))
build_cont <- read_csv(here::here("results/may/building/main_casecontrol_conditional_continuous.csv"))%>% filter(grepl("vacc", x))

res <- dorm_cont %>% mutate(analysis="Dormitory room") %>% 
  rbind(build_cont%>%mutate(analysis="Building")) %>% 
  mutate(prop=rep(c("Within 1 month", "Within 3 months", "Within 6 months"), 2),
         analysis=factor(analysis, levels=c("Dormitory room", "Building")))

# convert OR to indirect protection
res <- res%>% mutate(point=(1-point)*100, 
                     lb=(1-lb)*100, 
                     ub=(1-ub)*100)
res

ggplot(res, aes(x=prop, y=point, group=analysis, color=analysis)) + geom_point(position = position_dodge2(0.2)) + 
  geom_errorbar(aes(ymin=lb, ymax=ub), width=0.2, position = position_dodge2(0.2)) + 
  geom_hline(yintercept=0, linetype=2) +   
  scale_y_continuous(position = "left", "Indirect protection (%)",breaks=seq(-50,100,25)) + 
  scale_x_discrete("Complete vaccine coverage") + 
  scale_color_brewer("Spatial scale", palette = "Dark2") + 
  theme(legend.position = "bottom",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Arial"))
ggsave(here::here("figures/continuous_main.jpg"), width=8, height=4, dpi=300)
ggsave(here::here("figures/continuous_main.eps"), units="mm", width=160, height=80)
