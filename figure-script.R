# Sophia Tan
# Code for making figures

library(tidyverse)
library(readr)
library(patchwork)
require(patchwork)
require(ggplot2)
require(cowplot)
require(ggh4x)
require(RColorBrewer)

res <- read_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_activity.csv"))
res <- res %>% filter(grepl("vacc", x))
res <- res %>% mutate(prop=rep(c("25-50%", "50-75%", "75+%"),3))

res <- read_csv(here::here("results/building/7daywindow_casecontrol_conditional_newbin.csv"))#%>% filter(grepl("1mo|3mo", x))
res2 <- read_csv(here::here("results/building/7daywindow_casecontrol_conditional.csv"))#%>% filter(grepl("6mo", x))
res2 <- res2 %>% filter(grepl("vacc", x))
# res <- res %>% mutate(prop=rep(c("25-50%", "50-75%", "75+%"),3))

res <- res2 %>% mutate(prop=c(rep(c("25-50", "50+"),2),c("25-50", "50-75", "75+")))

# convert OR to indirect protection
res <- res%>% mutate(point=(1-point)*100, 
                              lb=(1-lb)*100, 
                              ub=(1-ub)*100)

p2 <- ggplot(res, aes(x=prop, y=point)) + geom_point() + 
  geom_errorbar(aes(ymin=lb, ymax=ub), width=0.2) + 
  geom_hline(yintercept=0, linetype=2) +   
  geom_label(aes(y=lb+6,label=paste0("N=",n)),size=3,label.size = NA)+
  facet_grid2(~analysis, space="free_x", scales="free_x", render_empty = F, switch = "y") + 
  scale_y_continuous(position = "left", "Indirect protection (%)",breaks=seq(-50,100,25)) + 
  scale_x_discrete("Building vaccine coverage (%)") + 
  scale_color_brewer(palette = "Dark2") + 
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Helvetica")) 
p2

# plot binary and hybrid immunity indirect protection
p2<-ggplot(res, aes(x=prop, y=point)) + geom_point() + 
  geom_errorbar(aes(ymin=lb, ymax=ub), width=0.2) + 
  geom_hline(yintercept=0, linetype=2) +   
  geom_label(aes(y=lb+6,label=paste0("N=",n)),size=3,label.size = NA)+
  facet_grid2(~analysis, space="free_x", scales="free_x", render_empty = F, switch = "y") + 
  scale_y_continuous(position = "left", "Indirect protection (%)",breaks=seq(-50,100,25)) + 
  scale_x_discrete("Dormitory vaccine coverage") + 
  scale_color_brewer(palette = "Dark2") + 
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=10),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=10, family="Helvetica")) 

p2

res <- read_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional_activity.csv"))
res <- res %>% filter(grepl("vacc", x))
res <- res %>% mutate(prop=rep(c("25-50%", "50-75%", "75+%"),6))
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
res <- res %>% mutate(prop=c(rep(c("25-50", "50+"),4),rep(c("25-50", "50-75", "75+"),2)))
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
res <- res %>% mutate(prop=rep(c("25-50%", "50-75%", "75+%"),6))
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
res <- res %>% mutate(prop=c(rep(c("25-50", "50+"),4),rep(c("25-50", "50-75", "75+"),2)))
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
res <- res %>% mutate(prop=c(rep(c("25-50", "50+", "Flu"),2),c("25-50", "50-75", "75+","Flu")))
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
