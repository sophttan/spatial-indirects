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

res <- read_csv(here::here("results/dorm/loose_institution_7daywindow_casecontrol_conditional.csv"))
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

ggsave("D:/CCHCS_premium/st/covid-indirects/figures/binary-hybrid-figure.jpg", width=10.5, height=4, dpi=300)
ggsave("D:/CCHCS_premium/st/covid-indirects/figures/binary-hybrid-figure.eps", units="mm", width=180, height=140)

# plot strength and durability of indirect protection
ggplot(results%>%filter(group=="By time"&inf_vacc!="First three months of vaccination")%>%
         mutate(inf_vacc=factor(inf_vacc, labels=c("Vaccine-derived immunity", "Infection-acquired immunity", "Most recent vaccination or infection"))), 
       aes(x=time, y=point, color=inf_vacc)) + geom_point() + 
  geom_errorbar(aes(ymin=ub, ymax=lb), width=0.2) + 
  geom_hline(yintercept=0, linetype=2) + 
  facet_grid2(~inf_vacc, scale="free_x", independent = "x", render_empty = F, switch = "y") + 
  scale_x_discrete("Months") + 
  scale_y_continuous("Indirect protection (%)", limits=c(-3, 60), breaks = seq(0,60,10)) + 
  scale_color_brewer(palette = "Dark2") + 
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=7),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=7, family="Helvetica")) 
ggsave("D:/CCHCS_premium/st/covid-indirects/figures/durability-figure.jpg", width=11, height=4, dpi=300)
ggsave("D:/CCHCS_premium/st/covid-indirects/figures/durability-figure.eps", units="mm", width=180, height=140)


# plot durability over first 3 months of vaccination
ggplot(results%>%filter(inf_vacc=="First three months of vaccination"),
       aes(x=time, y=point, color=inf_vacc)) + geom_point() + 
  geom_errorbar(aes(ymin=ub, ymax=lb), width=0.2) + 
  geom_hline(yintercept=0, linetype=2) + 
  facet_grid2(~inf_vacc, scale="free_x", independent = "x", render_empty = F, switch = "y") + 
  scale_x_discrete("Months") + 
  scale_y_continuous("Indirect protection (%)", limits=c(-1, 50), breaks = seq(0,50,10)) + 
  scale_color_brewer(palette = "Dark2") + 
  theme(legend.position = "none",
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=12),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=12, family="sans")) 
ggsave("D:/CCHCS_premium/st/covid-indirects/figures/three-month-vacc-durability-figure.jpg", width=4, height=4, dpi=300)


# bivalent
results <- read_csv(here::here("results/main/bivalent-results.csv"))[1:3,]
results <- results %>% mutate(point=(1-point)*100, 
                              lb=(1-lb)*100, 
                              ub=(1-ub)*100)

colors <- RColorBrewer::brewer.pal(11, "BrBG")[c(10,8)]
ggplot(results[1:3,]%>%mutate(bivalent=c("Monovalent", "Monovalent","Bivalent"), 
                              time=c("<3", "3+", "<3")%>%factor(levels=c("<3", "3+"))), 
       aes(x=time, y=point, group=bivalent, color=bivalent)) + geom_point(position = position_dodge(width=0.1)) + 
  geom_errorbar(aes(ymin=ub, ymax=lb), position=position_dodge(width=0.1), width=0.2) + 
  geom_hline(yintercept=0, linetype=2) + 
  scale_x_discrete("Months") + 
  scale_y_continuous("Indirect protection (%)", limits=c(-1, 75), breaks = seq(0,75,10)) + 
  scale_color_manual(values=colors) + 
  theme(legend.title=element_blank(),
        panel.background = element_blank(),
        panel.border= element_rect(fill=NA),
        strip.text.x = element_text(face="bold", size=7),
        strip.background = element_rect(fill=NA,colour="black"),
        text=element_text(size=7, family="Helvetica")) 
ggsave("D:/CCHCS_premium/st/covid-indirects/figures/bivalent-figure.jpg", width=4, height=4, dpi=300)
ggsave("D:/CCHCS_premium/st/covid-indirects/figures/bivalent-figure.eps", units="mm", width=88, height=130)