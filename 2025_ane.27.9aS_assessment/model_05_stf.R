# Script information ------------------------------------------------------

# Authors: María José Zúñiga

# Date: 2025

# Load libraries --------------------------------------------------------------
rm(list=ls())
wd_origin<-getwd()
library(TAF)
library(r4ss)
library(parallel)
library(doParallel)
library(foreach)
library(tidyverse)

# esc <- "NewYear" 
# esc <- "NewYear_v2" 
esc <- "NewYear_v3"
# esc <- "NewYear_v4" 

# input data
model  <- "model/run/"
data   <- "data/run/"
output <- "output/run/"
report <- "report/run/"
brp    <- "output/brp/"
output_stf<-"output/stf/"

#'*SR_Blim_other*
 esc_R<-"SR_Blim_other"

stf<-paste0("model/stf/",esc_R,"/")

run_model<-paste0(model,esc)
run_data<-paste0(data,esc)
run_out<-paste0(output,esc)
path_rep<-paste0(report,esc)
path_brp<-paste0(brp,esc)
path_stf<-paste0(stf,esc)
output_stf<-paste0(output_stf,esc_R,"/",esc)

mkdir(path_stf)
mkdir(output_stf)

load(paste0(run_out,"/output.RData"))
load(paste0(data,esc,"/update2025/inputData.RData")) 

# working directory
mkdir(paste0(path_stf,"/Forecast_Files"))

#number of years (-1) over which to average weights, selectivity
Naver = 2  # most recent 3-years
#Create scenarios
file.copy(file.path(paste0(run_model, "/forecast.ss")),
          file.path( paste0(path_stf, "/forecast.ss")))

#read in the forecast file
fore <- r4ss::SS_readforecast(file = file.path(path_stf, "forecast.ss"),verbose = FALSE)

#read in assessment ouput
replist <- output
stdreptlist<-data.frame(replist$derived_quants[,1:3])

# Define the range of years to include
start_year <- dat$dat$styr
end_year <- dat$dat$endyr
nfleet<-dat$dat$Nfleet
#'*=============================================================================*
# Short-term forecast ----
#'*=============================================================================*
# #exploitation
dat <- replist$exploitation
dat <- dat[-c(3,4,5,6)]
 tail(dat)
# 
# #### mean years
Nfor <- fore$Nforecastyrs
 startyear <- max(dat$Yr) - Nfor - Naver
 endyear <- max(dat$Yr) - Nfor
 year_inter <- endyear+1
# 
#'*==========================================================================*
# SET Fsq 
# Options:  i) average of the last Nfor+1 years across seasons and fleets ii) use last year 
#'*==========================================================================*

data <- subset(dat,dat$Yr>=2021 & dat$Yr<=2025)
data_hist <- subset(dat,dat$Yr>=1989 & dat$Yr<=2025)
data_lastyear <- subset(dat,dat$Yr==2025)
# Option i) use mean 4 year in F for STF  by fleet
 Fsqmean <- aggregate(.~Seas,data=data,mean) # i) use mean 4 year in F for STF 
 Fsqmedian <- aggregate(.~Seas,data=data_hist,median) # i) use median historical
 Fsqlast<-data_lastyear %>% select(c(Seas,Yr,SEINE_Q1,SEINE_Q2, SEINE_Q3, SEINE_Q4))
 
# Option ii) use last year by fleet
 Fsq1 <- data$SEINE_Q1[data$Yr==endyear] #  ii) use last year
 Fsq2 <- data$SEINE_Q2[data$Yr==endyear] # ii) use last year
 Fsq3 <- data$SEINE_Q3[data$Yr==endyear] #  ii) use last year
 Fsq4 <- data$SEINE_Q4[data$Yr==endyear] #  ii) use last year

## prepare intermediate year data 
dat <- replist$exploitation
# keep year, seas and fleets
dat <- dat %>% select(-Seas_dur, -F_std, -annual_F, -annual_M)
# head(dat) 

## average of the last 3 years across seasons and fleets
startyear <- max(dat$Yr)-Nfor-Naver+1
endyear   <- max(dat$Yr)-Nfor
data_int <- dat %>% filter(Yr>=startyear & Yr<=endyear) %>%
  select(-Yr) %>% group_by(Seas) %>%
  summarise_all(mean)

## input intermediate year data
dimen <- dim(data_int)
Year  <- rep(endyear+1,dimen[1]*(dimen[2]-1))
fore_dat_int       <- data.frame(Year)
fore_dat_int$Seas  <- data_int$Seas
fore_dat_int$Fleet <- 1:nfleet
#fore_dat_int$F     <- c(Fsq1,Fsq2,Fsq3,Fsq4) 


   Esc_Fsq<-"Flastyear"
 fore_dat_int$F     <- as.vector(as.matrix(Fsqlast[,-which(names(Fsqlast)==c("Seas","Yr"))]))

 # fore_dat_int$F     <- as.vector(as.matrix( Fsqmedian[,-which(names( Fsqmedian)==c("Seas","Yr"))]))

fore_dat_int<-fore_dat_int[fore_dat_int$F != 0, ]
fore_dat_int


#'*============================================================================*
### Fmultipliers with Beverton-Holt ----
#'*SR Beverton&Holt*
#'*============================================================================*

#'----------------
#'*SR_Blim_other*
#'----------------

BHother_F20_24<-1.112 # #catch =7309
BHother_Fmediahist<-1.05850 #  0.7328
BHother_F1over2<-2.139225#2.267# #catch=11639 OK

BHother_blim_p2024_5<-29.94875 #30.69
BHother_bpa_p2024_5<-20.85 #21.65

Bpa<-6561 #Bpa
Blim<-4721 #Blim

BHother_blim<-46.07375#46.178
BHother_bpa<-35.79989 #35.899

 vectorpBH_other<-c( # BHother_F1over2,
                     BHother_F20_24,
                    BHother_Fmediahist,
                    BHother_blim_p2024_5,
                    BHother_bpa_p2024_5,
                    BHother_blim,
                    BHother_bpa)


# 
#  vectorpBH_other<-c( BHother_blim,
#                      BHother_bpa)



# descarto folder que no sirven
borrar=TRUE
if(borrar==TRUE){
  carpetas <- list.files(path_stf, full.names = TRUE)
  carpetas_FMult <- carpetas[grep("^FMult", basename(carpetas))]
  sapply(carpetas_FMult, unlink, recursive = TRUE)
  cat("Carpetas eliminadas:", carpetas_FMult, "\n")
}
###  Using apical F multipliers are exact for Fsq multipliers 
vectorbase<-c(BHother_F1over2,0,1, 1.2,0.8)

# FMult<-seq(from =2.139, to =2.1399 , length.out = 5)

FMult <- c(vectorbase,vectorpBH_other) 
# FMult <- c( 
#   BHother_blim_p2024_5,
#   BHother_bpa_p2024_5,
#   BHother_blim,
#   BHother_bpa)
#FMult <- c(1) 

FMult_names <- paste0("FMult",FMult)
l_FMult <- length(FMult)

#'*============================================================================*
##### ----- SET GEOMEAN Recruitment (use or not depends on uncertainty) ----
#'*============================================================================*
# Get assessment outputs for geomean recruitment
year_inter <- endyear+1
ass.sum <- SSsummarize(SSgetoutput(dirvec=run_model))

hist.rec <- as.data.frame(ass.sum$recruits) %>% filter(Yr %in% 2021:(year_inter-1)) %>% .[,1]  #  2021-2023
virg.rec <- as.data.frame(ass.sum$recruits) %>% filter(Label == "Recr_Virgin") %>% .[,1]

gmrec <- exp(mean(log(hist.rec)))

aux=fore_dat_int # F last year

#'*============================================================================*
### CREATE forecast.ss ----
#'*============================================================================*
 for (i in 1:l_FMult){
  aux_fore=fore_dat_int
   j<-1
     aux_fore$Year=endyear+j
     aux_fore$F=FMult[i]*aux$F
     fore_dat=aux_fore
     for(j in 2:(Nfor-1)){ 
       aux_fore$Year=endyear+j
       aux_fore$F=FMult[i]*aux$F
     fore_dat=rbind(fore_dat,aux_fore)
   }
  j=Nfor
  aux_fore$Year=endyear+j
  aux_fore$F=FMult[i]*aux$F
  fore_dat=rbind(fore_dat,aux_fore)
 
  # input ------------------------------------------------------------------------
  fore$InputBasis<-99 # 99 for F, 2 for Catch
  fore$ForeCatch<-fore_dat # input ForeCatch(orF) data
  if(esc_R %in% c("GeomRecl","GeomRecl_Blim_spf","GeomRecl_Blim_Bloss","GeomRecl_Blim_other")){
  fore$fcast_rec_option <- 2 #= value*(virgin recruitment) # comment lines to use model BH # how to replace last year assessment!?
  fore$fcast_rec_val <- gmrec/virg.rec # geomean / virgin rec # comment lines to use model BH
  } else {
    fore$fcast_rec_option <- 0 # use the model's recruitment (BH or others)
    fore$fcast_rec_val <- 1 # no additional adjustments to recruitment
  }
  
  
  ## write all forecast files/scenarios
  r4ss::SS_writeforecast(fore, dir = file.path(path_stf,"Forecast_Files"), 
                         file = paste0("Forecast",FMult_names[i], ".ss"), 
                         overwrite = TRUE, verbose = FALSE)
}

###### ------- change starter.ss! line 31 -2 # max yr for sdreport outputs (-1 for endyr+1; -2 for endyr+Nforecastyrs) 
# create forecast folder and subfolders
for (i in 1:l_FMult){
  
  dir.FMult <- file.path(path_stf,paste0("FMult",FMult[i]))
  dir.create(path = dir.FMult, showWarnings = F, recursive = T)
  
  file.copy(file.path(run_model, "starter.ss"), file.path(dir.FMult, "starter.ss"))
  file.copy(paste(run_model, "control.SS", sep="/"), paste(dir.FMult, "control.SS", sep="/"))
  file.copy(paste(run_model, "data.SS", sep="/"), paste(dir.FMult, "data.SS", sep="/"))	
  file.copy(paste(run_model, "ss3_linux", sep="/"), paste(dir.FMult, "ss3_linux", sep="/"))
  file.copy(paste(run_model, "wtatage.ss", sep="/"), paste(dir.FMult, "wtatage.ss", sep="/"))
  
  #copy the forecast file
  file.copy(paste(path_stf,"Forecast_Files",paste0("ForecastFMult",FMult[i],".ss") , sep="/"),
            paste(dir.FMult, "forecast.ss", sep="/"))
}


### -- run the forecast models
all.models <- c(paste0("FMult", FMult))

for (m in all.models){
wd <- path_stf
system(wd)
system(paste0("chmod 755 ",wd,"/ss3_linux")) 
r4ss::run(dir=file.path(path_stf,m), exe="ss3_linux", skipfinished=FALSE, show_in_console =T)
}


#retrieve and summarise outputs ----
forecastModels <- r4ss::SSgetoutput(dirvec = file.path(path_stf,c(FMult_names)), getcovar = FALSE)
save( esc_R,FMult, forecastModels, file = file.path(paste0(output_stf, "/STF_",Esc_Fsq,".Rdata")))

