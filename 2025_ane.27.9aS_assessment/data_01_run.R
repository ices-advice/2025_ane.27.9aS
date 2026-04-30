# Script information ------------------------------------------------------

# Read assessment data (after the bootstrap procedure) and write TAF data tables

# Before running the script in folder ./boot/data we have: 
#         and other files needed later
# After running the script in folder ./data we have:
#         inputData.RData with r4ss input object and TAF .csv data tables:

# Authors: María José Zúñiga (maria.zuniga@ieo.csic.es) 

# Date: 2025

rm(list=ls())

# Load libraries ----------------------------------------------------------

library(icesTAF)
library(r4ss)
library(tidyverse)
library(lubridate)
library(ggpubr)
library(ss3diags)
library(flextable)
library(reshape2)

# Working directory and folders -------------------------------------------

# check working directory
wd<-getwd()
# ss3_new<-paste0("data/run/",esc)

# ss3_new<-paste0("data/run/")
# ss3_new<-paste0("data/run/NewYear_v2") # without proportion at age fleet
 ss3_new<-paste0("data/run/NewYear_v3") # without proportion at age fleet and weight at age fleet

# create data folder using the function mkdir in icesTAF
mkdir(ss3_new)

run_lastyear<-"boot/initial/data/LastYear"
data_newyear<-"boot/initial/data/update2025"

dat0 <- r4ss::SS_read(dir = run_lastyear)
dat<-dat0

#'*=========================================* 
#  DATA ----
#'*=========================================*
## years assessment ----
start_yr<-dat0$dat$styr
dat$dat$endyr<-dat0$dat$endyr+1

## catch in tonnes ----
catch <- read.csv(paste0(data_newyear,"/catch.csv"))
dat$dat$catch <-catch 

## Indices ----
indices <- read.csv(paste0(data_newyear,"/indices.csv"))
dat$dat$CPUE<-indices

## Age composition ----
agecomp_fleet <- read.csv(paste0(data_newyear,"/agecomp_fleet_v2.csv")) # without catch at age 2025
agecomp_pelago <- read.csv(paste0(data_newyear,"/agecomp_pelago.csv"))
agecomp_ecocadiz <- read.csv(paste0(data_newyear,"/agecomp_ecocadiz.csv"))

agecomp<-rbind(agecomp_fleet,agecomp_pelago,agecomp_ecocadiz)
dat$dat$agecomp<-agecomp

r4ss::SS_writedat(dat$dat, paste0(ss3_new,"/data.SS"), overwrite =TRUE, verbose = TRUE)

#'*=========================================* 
# WTATAGE DATA ----
#'*=========================================*
## weight at age ----
watageSS<- read.csv(paste0(data_newyear,"/watage_2025_v2.csv")) #weight at age without catch at age 2025

# Write the wtatage file with SS_writewtatage
r4ss::SS_writewtatage(watageSS, dir = ss3_new, file = "wtatage.ss", overwrite = TRUE, verbose = TRUE)

## maturity ----
# fleet -2 contains maturity*fecundity
fecundity <- subset(watageSS, fleet=="-2")
west      <- subset(watageSS, fleet=="-1")

 maturity <-c(0,1,1,1)

#'*=========================================* 
# CONTROL DATA ----
#'*=========================================*
# dat$ctl
dat$ctl$Block_Design[[1]][length(dat$ctl$Block_Design[[1]])] <-dat$dat$endyr
#sesgo recruitment
 # 1962.7   #_last_early_yr_nobias_adj_in_MPD 
 # 2003.2   #_first_yr_fullbias_adj_in_MPD 
 # 2023.0   #_last_yr_fullbias_adj_in_MPD 
 # 2026.2   #_first_recent_yr_nobias_adj_in_MPD 
 # 0.8649  #_max_bias_adj_in_MPD (1.0 to mimic pre-2009 models) 
 # 1962.8   #_last_early_yr_nobias_adj_in_MPD 
 # 2003.3   #_first_yr_fullbias_adj_in_MPD 
 # 2023.0   #_last_yr_fullbias_adj_in_MPD 
 # 2026.2   #_first_recent_yr_nobias_adj_in_MPD 
 # 0.8633  #_max_bias_adj_in_MPD (1.0 to mimic pre-2009 models) 
 
dat$ctl$last_early_yr_nobias_adj<-1962.8
dat$ctl$first_yr_fullbias_adj<-2003.3
dat$ctl$last_yr_fullbias_adj<-2023.0
dat$ctl$first_recent_yr_nobias_adj<-2026.2
dat$ctl$max_bias_adj<-0.8633

#Data weighting (Francis method)
 # load(paste0("output/run/NewYear/output.RData"))
 #  output$Age_Comp_Fit_Summary$Recommend_var_adj
# #[1] 0.1133670 0.1192840 0.1368040 0.1180160 0.0576237 0.1779250
# [1] 0.1136550 0.1200570 0.1373970 0.1165400 0.0586191 0.1796790
# [1] 0.1139630 0.1205050 0.1375200 0.1159410 0.0594035 0.1807380
# [1] 0.1141600 0.1207750 0.1375440 0.1156680 0.0600068 0.1813720
# [1] 0.1142810 0.1209380 0.1375470 0.1155290 0.0604598 0.1817530
#dat$ctl$Variance_adjustment_list$value <-output$Age_Comp_Fit_Summary$Recommend_var_adj

dat$ctl$Variance_adjustment_list$value <-c(0.1142810, 0.1209380, 0.1375470, 0.1155290, 0.0604598, 0.1817530)

dat$ctl$MainRdevYrLast<-dat$dat$endyr

# dat$ctl$maxF<-26
r4ss::SS_writectl(dat$ctl,paste0(ss3_new,"/control.SS"), overwrite = TRUE, verbose = TRUE)

 ## natural mortality ----
 natmort <-dat$ctl$natM  #data.frame(rbind(M)) #ctl$natM
 

#'*=========================================* 
# FORECAST ----
#'*=========================================*
 # dat$fore
 #_Bmark_years: beg_bio, end_bio, beg_selex, end_selex, beg_relF, end_relF,  beg_recr_dist, end_recr_dist, beg_SRparm, end_SRparm (enter actual year, or values of 0 or -integer to be rel. endyr)
 dat$fore$Bmark_years <-as.vector(c(-3,0,-3,0,-999,0,-999,0,-999,0))
 #_Fcast_years:  beg_selex, end_selex, beg_relF, end_relF, beg_recruits, end_recruits (enter actual year, or values of 0 or -integer to be rel. endyr)
 dat$fore$Fcast_years <-as.vector(c(-3,0,-3,0,-999,0))
 #_FirstYear_for_caps_and_allocations
 dat$fore$FirstYear_for_caps_and_allocations<-dat$dat$endyr+1
 
r4ss::SS_writeforecast(dat$fore, dir = ss3_new, file = "forecast.ss", overwrite = TRUE, verbose = TRUE)
 
#'*=========================================* 
# STARTER ----
#'*=========================================*
# dat$start
r4ss::SS_writestarter(dat$start, dir = ss3_new, file = "starter.ss", overwrite = TRUE, verbose = TRUE)
 
 
# Save data in RData file  -----------------------------------------
mkdir(paste0(ss3_new,"/update2025"))

save.image(paste0(ss3_new,"/update2025","/inputData.RData"))

# Write TAF tables in data folder -----------------------------------------

 write.taf(list(catch = dat$dat$catch,
                indices = dat$dat$CPUE,
                agecomp_fleet=subset(dat$dat$agecomp,fleet==c(1,2,3,4)),
                agecomp_pelago = subset(dat$dat$agecomp,fleet==5),
                agecomp_ecocadiz=subset(dat$dat$agecomp,fleet==6),
                watage=watageSS,
                watage_start=dat0$wtatage),dir=paste0(ss3_new,"/update2025"))





# Script info -------------------------------------------------------------

sessionInfo()

# End of script -----------------------------------------------------------


