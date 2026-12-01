### ##################################################
### LITHUANIA SEABIRD BYCATCH ANALYSIS - EVALUATION OF KITES AND NIGHT FISHING
### written by steffen.oppel@vogelwarte.ch
### ##################################################

### UPDATED 9 AUG 2026: reviewer demanded BCAboot and NB GLM
## added tests: will GLM meet distribution assumptions?
## does boot distribution approach stable value?

### THIS SCRIPT HAS BECOME REDUNDANT AFTER THE GLMM WAS INCORPORATED IN THE MANUSCRIPT

### Load libraries
library(ggplot2)
library(data.table)
library(tidyverse)
library(stringr)
library(lubridate)
library(adehabitatHS)
library(janitor)
library(bcaboot)
filter<-dplyr::filter
select<-dplyr::select





#####~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~########
#####
#####     DATA IMPORT AND MANIPULATION -------------------------
#####
#####~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~########

try(setwd("C:\\STEFFEN\\RSPB\\Marine\\Bycatch\\GillnetBycatch\\Analysis\\Lithuania"), silent=T)
try(setwd("C:\\STEFFEN\\OneDrive - THE ROYAL SOCIETY FOR THE PROTECTION OF BIRDS\\STEFFEN\\RSPB\\Marine\\Bycatch\\GillnetBycatch\\Analysis\\Lithuania"), silent=T)

# Read the data from formatted CSV files (one for each mitigation trial)
data<-readRDS("data/LIT_bycatch_data_formatted.rds")
head(data)
dim(data)
unique(data$Season)
length(unique(data$Trip_ID))







#####~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~########
#####
#####    BASIC BOOTSTRAP ANALYSIS COMPARING BPUE AND CPUE GLOBALLY -------------------------------
#####
#####~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~########

### because fish catch should be compared irrespective of time, we recalculate CPUE
data <- data %>%
  mutate(CPUE=catch/Total_net_area)  ## not taking soak time into account because that is subject to experimental manipulation

### SINGLE ANALYSIS FOR MANUALLY ANNOTATED TrialType2hSS
## added nightkite category on 14 Oct 2024

# controls<- data %>% filter(Trial_type_by_fishermen=="Control") 
# kites<- data %>% filter(Trial_type_by_fishermen=="Kites")
# nights<- data %>% filter(Trial_type_by_fishermen=="Night")
controls<- data %>% filter(TrialType2hSS=="Control") %>% filter(Trial_type_by_fishermen!="Kites")
kites<- data %>% filter(TrialType2hSS=="Control") %>% filter(Trial_type_by_fishermen=="Kites")
nights<- data %>% filter(TrialType2hSS=="Night") %>% filter(Trial_type_by_fishermen!="Kites")
nightkites<- data %>% filter(TrialType2hSS=="Night") %>% filter(Trial_type_by_fishermen=="Kites")  ### added to tease apart the effect of using both

dim(controls)
dim(kites)
dim(nights)
dim(nightkites)


### calculating effort differences between controls and nights
mean(controls$Hours_deployed)-mean(nights$Hours_deployed)/mean(c(controls$Hours_deployed,nights$Hours_deployed))
mean(nights$Hours_deployed)




## review question 1: does bootstrapping approach stable value?

bootseries<-c(5,10,15,20,25,40,50,60,70,80,100,150,200,250,500,1000,2500,5000,7500,10000,12500,15000,20000,25000,50000)
BPUE_control<-data.frame()
BPUE_kite<-data.frame()
BPUE_night<-data.frame()
BPUE_nightkite<-data.frame()

for (NB in bootseries) {
  
  ## bootstrapping the BPUE samples (NB random draws)
  control.samples <- matrix(sample(controls$BPUE, size = NB * nrow(controls), replace = TRUE),NB, nrow(controls))
  control.statistics <- apply(control.samples, 1, mean)
  BPUE_control<-data.frame(BOOT=NB,type="basic",treatment="control",n=nrow(controls),mean=mean(control.statistics),
                           lcl=quantile(control.statistics,0.025),ucl=quantile(control.statistics,0.975)) %>%
    bind_rows(BPUE_control)
  
  ## adding the bca boot
  BCA <- bcajack(x=controls$BPUE, B = NB, func = mean, verbose = FALSE)
  BPUE_control<-data.frame(BOOT=NB,type="bca",treatment="control",n=nrow(controls),
                           mean=BCA$stats[1,1], #BCA$B.mean[2],
                           lcl=BCA$lims[1,1],ucl=BCA$lims[9,1]) %>%
    bind_rows(BPUE_control)

  
  kite.samples <- matrix(sample(kites$BPUE, size = NB * nrow(kites), replace = TRUE),NB, nrow(kites))
  kite.statistics <- apply(kite.samples, 1, mean)
  BPUE_kite<-data.frame(BOOT=NB,type="basic",treatment="kite",n=nrow(kites),mean=mean(kite.statistics),
                        lcl=quantile(kite.statistics,0.025),ucl=quantile(kite.statistics,0.975)) %>%
    bind_rows(BPUE_kite)
  
  ## adding the bca boot
  BCA <- bcajack(x=kites$BPUE, B = NB, func = mean, verbose = FALSE)
  BPUE_kite<-data.frame(BOOT=NB,type="bca",treatment="kite",n=nrow(kites),
                           mean=BCA$stats[1,1], #BCA$B.mean[2],
                           lcl=BCA$lims[1,1],ucl=BCA$lims[9,1]) %>%
    bind_rows(BPUE_kite)
  
  
  
  night.samples <- matrix(sample(nights$BPUE, size = NB * nrow(nights), replace = TRUE),NB, nrow(nights))
  night.statistics <- apply(night.samples, 1, mean)
  BPUE_night<-data.frame(BOOT=NB,type="basic",treatment="night",n=nrow(nights),mean=mean(night.statistics),
                         lcl=quantile(night.statistics,0.025),ucl=quantile(night.statistics,0.975)) %>%
    bind_rows(BPUE_night)
  
  ## adding the bca boot
  BCA <- bcajack(x=nights$BPUE, B = NB, func = mean, verbose = FALSE)
  BPUE_night<-data.frame(BOOT=NB,type="bca",treatment="night",n=nrow(nights),
                        mean=BCA$stats[1,1], #BCA$B.mean[2],
                        lcl=BCA$lims[1,1],ucl=BCA$lims[9,1]) %>%
    bind_rows(BPUE_night)
  
  nightkite.samples <- matrix(sample(nightkites$BPUE, size = NB * nrow(nightkites), replace = TRUE),NB, nrow(nightkites))
  nightkite.statistics <- apply(nightkite.samples, 1, mean)
  BPUE_nightkite<-data.frame(BOOT=NB,type="basic",treatment="night_kite",n=nrow(nightkites),mean=mean(nightkite.statistics),
                             lcl=quantile(nightkite.statistics,0.025),ucl=quantile(nightkite.statistics,0.975)) %>%
    bind_rows(BPUE_nightkite)
  
  ## adding the bca boot
  BCA <- bcajack(x=nightkites$BPUE, B = NB, func = mean, verbose = FALSE)
  BPUE_nightkite<-data.frame(BOOT=NB,type="bca",treatment="night_kite",n=nrow(nightkites),
                         mean=BCA$stats[1,1], #BCA$B.mean[2],
                         lcl=BCA$lims[1,1],ucl=BCA$lims[9,1]) %>%
    bind_rows(BPUE_nightkite)
  
  
}


### COMBINE DATA AND PLOT

bootplot<-bind_rows(BPUE_control,BPUE_kite,BPUE_night,BPUE_nightkite) %>%
  ungroup() %>%
  mutate(BOOT=as.ordered(BOOT)) %>%
  mutate(mean=mean*12322.71,lcl=lcl*12322.71,ucl=ucl*12322.71) %>%
  
  ggplot(aes(x=BOOT, y=mean, linetype=type,col=treatment, fill=treatment, group=interaction(treatment, type)))+

  geom_line(linewidth=1.5)+
  geom_ribbon(aes(x=BOOT, ymin=lcl,ymax=ucl),alpha=0.2)+
  facet_wrap(~ treatment,scales = "fixed")+
  xlab("Number of bootstrap samples") +
  ylab("Mean BPUE") +
  labs(linetype="Bootstrap type",colour = "none",fill="none") %>%
  scale_colour_discrete(guide="none")+
  scale_fill_discrete(guide="none")+
  geom_vline(aes(xintercept=which(bootseries==10000)),colour="red", linewidth=0.5, linetype=2) +
  theme(panel.background=element_rect(fill="white", colour="black"), 
        axis.text.x=element_text(size=12, color="black", angle=45, ,hjust = 1), 
        axis.text.y=element_text(size=16, color="black"), 
        axis.title=element_text(size=20),
        axis.title.y=element_text(margin=margin(0,15,0,0)),
        axis.title.x=element_text(margin=margin(15,0,0,0)), 
        strip.text=element_text(size=18, color="black"),
        strip.background=element_rect(fill="white", colour="black"),
        legend.position = "inside",
        legend.position.inside=c(0.7,0.3),
        panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(), 
        panel.border = element_blank())
bootplot

ggsave("output/BPUE_bootstrap_assessment.jpg", width=11, height=9)



export_boot<-bind_rows(BPUE_control,BPUE_kite,BPUE_night,BPUE_nightkite) %>%
  mutate(mean=mean*12322.71,lcl=lcl*12322.71,ucl=ucl*12322.71) %>%
  dplyr::filter(BOOT==10000) %>%
  mutate(lcl=if_else(is.na(lcl),0,lcl)) %>%
  mutate(ucl=if_else(is.na(ucl),0,ucl)) %>%
  rename(model=type)
fwrite(export_boot, "output/boot_estimates.csv")