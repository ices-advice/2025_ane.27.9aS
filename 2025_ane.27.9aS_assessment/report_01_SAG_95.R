################################################################################
#  WGHANSA ane.27.9aS - Standard Graphs table                                    #
#------------------------------------------------------------------------------#
#   created by: Sonia Sanchez (AZTI-Tecnalia) for nothern hake                 #
#             09/05/2023                                                       #
#   modified: Leire Citores 
#   modified: María José Zúñiga
################################################################################

# filling Standard Graphs table and saving it in ICES repository


# Copyright: AZTI, 2023
# Author: Sonia Sanchez (AZTI) (<ssanchez@azti.es>)
#
# Distributed under the terms of the GNU GPLv3

# Based on code from Hans Gerritsen

rm(list = ls())

#==============================================================================
# LIBRARIES                                                                ----
#==============================================================================

library(icesSAG)
library(openxlsx)
library(FLCore)

esc <-  "NewYear_v3"
sagdir<-paste0("report/sag/",esc) # without proportion at age fleet and weight at age fleet

# create data folder using the function mkdir in icesTAF
mkdir(sagdir)
#==============================================================================
# LOAD data and assessment output                                          ----
#==============================================================================

load(paste0("output/run/",esc,"/output.RData"))
load(paste0("data/run/",esc,"/update2025/inputData.RData")) 

#==============================================================================
# TOKEN                                                                    ----
#==============================================================================

# You can generate a token like this:
# first log in on  https://standardgraphs.ices.dk/manage
# then go to sg.ices.dk/manage/CreateToken.aspx
# paste the token below after SG_PAT=
# 
# cat("# Standard Graphs personal access token",
#     "SG_PAT=e9351534-20ac-4ad4-9752-98923e011213", # replace with your own token
#     sep = "\n",
#     file = "~/.Renviron_SG")
# options(icesSAG.use_token = TRUE)



#==============================================================================
# DATA  needed                                                                   ----
#==============================================================================

stockcode <- 'ane.27.9aS'
ass.yr <- 2025
#sumTab <- read.xlsx(file.path(getwd(),"report","table","Tab10.6.xlsx"))

summ_out<-read.csv(paste0("report/run/",esc,"/dataSAG.csv"))

SSB_data<-summ_out %>% filter(type=="SSB" & year %in% 1989:ass.yr)
SSB<-SSB_data$Value
SSBupper<-SSB_data$upper
SSBlower<-SSB_data$lower

Rec_data<-summ_out %>% filter(type=="Rt" & year %in% 1989:ass.yr)
Rec<-Rec_data$Value
Recupper<-Rec_data$upper
Reclower<-Rec_data$lower

Fvalue_data<-summ_out %>% filter(type=="Ft" & year %in% 1989:ass.yr)
Fvalue<-Fvalue_data$Value
Fvalueupper<-Fvalue_data$upper
Fvaluelower<-Fvalue_data$lower

Fvalueupper[length(Fvalue)]<-""
Fvaluelower[length(Fvalue)]<-""


ctot_data<-summ_out %>% filter(type=="Catch" & year %in% 1989:ass.yr)
ctot<- ctot_data$Value


Discart<-data.frame(year=ctot_data$year,discart=rep(0,length(ctot_data$year)))

Discart$discart<-c(rep(0,25),130,176,156,215,91,211,105,80,112,233,160,0)

# 
# tab_sag<-cbind(Catch_F,Reclower,Rec,Recupper,SSBlower,SSB,SSBupper)
# 
# tab_for_sag<-write.csv(tab_sag,"report/tab_sag.csv")

# STOCK INFORMATION


# Specify benchmarks
Fmsy = NA
Fpa = NA
Fupper = NA
Flower = NA
Fp0.5 = NA
Btrigger = NA
Blim = 4721
Bpa = 6561
TAC = 7266 # 2025
#Make data.frame that is compatible with FLPar in FLR
benchmarks = data.frame(params = c("Fmsy", "Fpa", "Fupper", "Flower",
                                   "Fp0.5", "Btrigger", "Blim", "Bpa"), data = c(Fmsy, Fpa,
                                                                                 Fupper, Flower, Fp0.5, Btrigger, Blim, Bpa))
#Convert to FLPar
refpts = as(benchmarks, "FLPar")
Blim=refpts$Blim
Bpa=refpts$Bpa	


# icesSAG:::validNames("stockInfo")


info <- stockInfo( StockCode = 'ane.27.9aS',           # grep("hke", icesVocab::getCodeList("ICES_StockCode")$Key, value = TRUE)
                   AssessmentYear = ass.yr, 
                   ContactPerson = 'maria.zuniga@ieo.csic.es', 
                   StockCategory = 1.0, 
                   ModelType = 'AL',                         # icesVocab::getCodeList("AssessmentModelType") 
                   ModelName = 'SS3',                        # icesVocab::getCodeList("AssessmentModelName") 
                   Blim = Blim, 
                   Bpa = Bpa,
                   Fage=3, 
                   RecruitmentAge = 0, 
                   CatchesLandingsUnits = 't', 
                   ConfidenceIntervalDefinition = '95%', 
                   RecruitmentUnits = 'NE3', 
                   StockSizeUnits = 't', 
                   StockSizeDescription = 'SSB', # icesVocab::getCodeList("StockSizeIndicator") 
                   Purpose = 'Advice'
)

info$StockCategory <- 1 

# icesSAG:::validNames("stockFishdata")

fishdata <- stockFishdata( Year = ctot_data$year, 
                           Low_Recruitment = Reclower,
                           Recruitment = Rec, 
                           High_Recruitment = Recupper, 
                           Low_StockSize = SSBlower,
                           StockSize = SSB,  
                           High_StockSize = SSBupper,
                           Landings = ctot-Discart$discart,
                           Discards = Discart$discart,
                           Low_FishingPressure = Fvaluelower,
                           FishingPressure = Fvalue,
                           High_FishingPressure = Fvalueupper
)

write.csv(fishdata,paste0(sagdir,"/tab_sag95.csv"))


#==============================================================================
# UPLOAD                                                                   ----
#==============================================================================

# key <- icesSAG::uploadStock(info, fishdata)

xmlfile <-icesSAG::createSAGxml(info, fishdata)

cat(xmlfile,  file= paste0(sagdir,"/myxmlfile.xml"))

out <- readSAGxml(xmlfile)

# sag_use_token(TRUE)
# findAssessmentKey('ane.27.9aS', 2025, full = TRUE)