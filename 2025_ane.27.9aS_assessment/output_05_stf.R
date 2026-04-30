
# Script information ------------------------------------------------------

# Authors: María José Zúñiga

# Date: 2025

# Load libraries --------------------------------------------------------------
#rm(list=ls())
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

# input data
model<-"model/run/"
data<-"data/run/"
output<-"output/run/"
report<-"report/run/"
brp<-"output/brp/"
run_stf<-"model/stf/"
output_stf<-"output/stf/"

run_model<-paste0(model,esc)
run_data<-paste0(data,esc)
run_out<-paste0(output,esc)
path_rep<-paste0(report,esc)
path_brp<-paste0(brp,esc)

load(paste0(run_out,"/output.RData"))
load(paste0(data,esc,"/update2025/inputData.RData")) 
# load(paste0(path_brp,"/brp.Rdata")) 


esc_R<-"SR_Blim_other"


path_stf<-paste0(run_stf,esc_R,esc)
output_stf<-paste0(output_stf,"/",esc_R,"/",esc)


Esc_Fsq<-"Flastyear"

load(paste0(output_stf,"/STF_",Esc_Fsq,".Rdata")) 

forecastSummary <- r4ss::SSsummarize(forecastModels)


# check dataframes in SSB, F, Recr
SSB <- as.data.frame(forecastSummary[17])
SSB.SD <- as.data.frame(forecastSummary[18])   #SD for pnormal Blim
SSB.Lower <- as.data.frame(forecastSummary[19])   #SSB + 1.96SD
SSB.Upper <- as.data.frame(forecastSummary[20])   #SSB - 1.96SD
Fvalue <- as.data.frame(forecastSummary[30])
Recr <- as.data.frame(forecastSummary[38])

 Fhist<-Fvalue %>% filter(Fvalue.Yr<2026) %>% select(c(Fvalue.replist1))
Fmax<-max(Fhist)


## --  WRITE ALL IN A DATAFRAME ----
all.scen <- c(FMult)
num.scen <- length(all.scen)
dfSTFSummary <- 
  data.frame(Scenario.Type = c(rep("FMult",length(FMult))),
             Val = all.scen,
             SSB_2026 = as.numeric(SSB[SSB$SpawnBio.Yr==2026,paste0('SpawnBio.replist',seq(1,num.scen))]),
             SSB_2026_SD = as.numeric(SSB.SD[SSB.SD$SpawnBioSD.Yr==2026,paste0('SpawnBioSD.replist',seq(1,num.scen))]),
             SSB_2027 = as.numeric(SSB[SSB$SpawnBio.Yr==2027,paste0('SpawnBio.replist',seq(1,num.scen))]),
             SSB_2027_SD = as.numeric(SSB.SD[SSB.SD$SpawnBioSD.Yr==2027,paste0('SpawnBioSD.replist',seq(1,num.scen))]),
             F_2026 = as.numeric(Fvalue[Fvalue$Fvalue.Yr==2026,paste0('Fvalue.replist',seq(1,num.scen))]),
             F_2027 = as.numeric(Fvalue[Fvalue$Fvalue.Yr==2027,paste0('Fvalue.replist',seq(1,num.scen))]),
             Rec_2026 = as.numeric(Recr[Recr$recruits.Yr==2026,paste0('recruits.replist',seq(1,num.scen))]),
             Rec_2027 = as.numeric(Recr[Recr$recruits.Yr==2027,paste0('recruits.replist',seq(1,num.scen))]),
             Catch_2026 = NA, 
             Catch_2027 = NA)

#probablility of being below Blim assuming pNormal
#Blim<-PBRs$Blim[2] #Blim=Bloss 
Bpa<-6561 #Bpa
Blim<-4721 #Blim
dfSTFSummary$pBlim_2026 <- round(pnorm(Blim, dfSTFSummary$SSB_2026, dfSTFSummary$SSB_2026_SD),3)
dfSTFSummary$pBlim_2027 <- round(pnorm(Blim, dfSTFSummary$SSB_2027, dfSTFSummary$SSB_2027_SD),3)

dfSTFSummary$pBpa_2026 <- round(pnorm(Bpa, dfSTFSummary$SSB_2026, dfSTFSummary$SSB_2026_SD),3)
dfSTFSummary$pBpa_2027 <- round(pnorm(Bpa, dfSTFSummary$SSB_2027, dfSTFSummary$SSB_2027_SD),3)

#catches
for (i in 1:num.scen){
  output = forecastModels[[i]]
  catch <- output$timeseries %>%
    filter(Era == "FORE") %>%
    select("Yr", starts_with("dead(B)")) %>%
    mutate(Total_deadB = `dead(B):_1` + `dead(B):_2` + `dead(B):_3` + `dead(B):_4`) %>%
    mutate(FMult = FMult[i]) %>%
    select(Yr, Total_deadB, FMult) %>%
    group_by(Yr) %>%
    summarise(Sum_Total_deadB = sum(Total_deadB))
  names(catch) <- c("Year","Catch","FMult")
  catch <- catch %>% pivot_wider(names_from = Year, values_from = Catch, names_prefix = "Catch_")
  dfSTFSummary$Catch_2026[i] <- catch$Catch_2026
  dfSTFSummary$Catch_2027[i] <- catch$Catch_2027
}

dfSTFSummary

save(dfSTFSummary, file=paste0(output_stf,"/STFSummary_Blim_Bpa",Esc_Fsq,".Rdata"))
# 
write.csv(dfSTFSummary, paste0(output_stf,"/STFSummary_Blim_Bpa",Esc_Fsq,".csv"))

# TABLE
library(tibble)
library(flextable)
library(scales)
library(officer)

# ======= Valores editables =======
F_age3_lasty   <- round(Fvalue %>% filter(Fvalue.Yr == 2025) %>% pull(Fvalue.replist1),2)
SSB_lasty      <- SSB %>% filter(SpawnBio.Yr == 2025) %>% pull(SpawnBio.replist1)
R_age0_lasty   <- Recr %>% filter(recruits.Yr == 2025) %>% pull(recruits.replist1)
Catch_lasty    <- 6440
Discards_lasty <- 0
TAC2025<-7266
# ======= Crear tabla en tibble =======
tbl_forecast <- tibble(
  Variable = c(
    "F age-3 (2025)",
    "SSB (2025)",
    "R age-0 (2025)",
    "Catch (2025)",
    "Discards (2025)"
  ),
  Value = c(
    F_age3_lasty,
    comma(SSB_lasty),
    comma(R_age0_lasty),
    comma(Catch_lasty),
    Discards_lasty
  ),
  Notes = c(
    "From the assessment based on observed catches until 2025",
    "SSB estimated (1st April) from the assessment; in tonnes",
    "Recruitment (1st July) from the assessment; thousands",
    "Landings up to Oct (ES) + up to Aug (PT). Preliminary value.",
    "Discards considered negligible in 2025"
  )
)


# ======= Flextable formato ICES =======
ft_forecast <- flextable(tbl_forecast)

# Alineación
ft_forecast <- align(ft_forecast, part = "header", align = "center")
ft_forecast <- align(ft_forecast, part = "body",   align = "left")

# Fuente y tamaño
ft_forecast <- flextable::font(ft_forecast, fontname = "Times New Roman", part = "all")
ft_forecast <- fontsize(ft_forecast, size = 8, part = "header")
ft_forecast <- fontsize(ft_forecast, size = 7, part = "body")
ft_forecast <- bold(ft_forecast, part = "header")

# Bordes ICES
thin_border  <- fp_border(color = "gray70", width = 0.4)
outer_border <- fp_border(color = "black",  width = 0.8)

ft_forecast <- border_remove(ft_forecast)
ft_forecast <- border_outer(ft_forecast, border = outer_border)
ft_forecast <- border_inner_h(ft_forecast, border = thin_border)
ft_forecast <- border_inner_v(ft_forecast, border = thin_border)

# Filas compactas
ft_forecast <- padding(ft_forecast, part = "all", padding.top = 3, padding.bottom = 3)
ft_forecast <- height(ft_forecast, part = "body",   height = 0.20)
ft_forecast <- height(ft_forecast, part = "header", height = 0.20)

ft_forecast <- autofit(ft_forecast)

ft_forecast

save_as_image(ft_forecast, path = paste0(output_stf,"/tb_forecast.png"))

# tabla 2 forecast

escenarios<-c(
  "[TAC 2025] × [index ratio]",
  "F = 0",
  "F = F2025",
  "F = F2025 × 1.2",
  "F = F2025 × 0.8",
  "Catch mean(2020-2025)",
  "Fmedianhistoric(1989-2025)",
  "p(SSB2026 < Blim) = 5%",
  "p(SSB2026 < Bpa) = 5%",
  "SSB2026 = Blim",
  "SSB2026 = Bpa"
)

tb_short_term <- dfSTFSummary %>% 
  mutate(Scenario = escenarios) %>% 
  select(
    Scenario,
    Catch_2026,
    F_2026,
    SSB_2026,
    pBlim_2026
  )
tb_short_term <- tb_short_term %>%
  mutate(
    Catch_2026 = round(Catch_2026, 0),
    F_2026=round(F_2026, 2),
    SSB_2026   = round(SSB_2026, 0),
    pBlim_2026=round(pBlim_2026, 2),
    SSB_change   = round(-(1-SSB_2026/SSB_lasty)*100, 2),
    Catch_change = round(-(1-Catch_2026/TAC2025)*100, 2),
    ADV_change = round(-(1-Catch_2026/TAC2025)*100, 2))


tb_short_term$pBlim_2026[c(9, 11)] <- ""

write.csv(tb_short_term, paste0(output_stf,"/STFSummary",Esc_Fsq,".csv"))
# ======= Flextable formato ICES =======
ft_short_term <- flextable(tb_short_term)

# Alineación
ft_short_term <- align(ft_short_term, part = "header", align = "center")
ft_short_term <- align(ft_short_term, part = "body",   align = "center")

# Fuente y tamaño
ft_short_term <- flextable::font(ft_short_term, fontname = "Times New Roman", part = "all")
ft_short_term <- fontsize(ft_short_term, size = 8, part = "header")
ft_short_term <- fontsize(ft_short_term, size = 7, part = "body")
ft_short_term <- bold(ft_short_term, part = "header")

# Bordes ICES
thin_border  <- fp_border(color = "gray70", width = 0.4)
outer_border <- fp_border(color = "black",  width = 0.8)

ft_short_term <- border_remove(ft_short_term)
ft_short_term <- border_outer(ft_short_term, border = outer_border)
ft_short_term <- border_inner_h(ft_short_term, border = thin_border)
ft_short_term <- border_inner_v(ft_short_term, border = thin_border)

# Filas compactas
ft_short_term <- padding(ft_short_term, part = "all", padding.top = 3, padding.bottom = 3)
ft_short_term <- height(ft_short_term, part = "body",   height = 0.20)
ft_short_term <- height(ft_short_term, part = "header", height = 0.20)

ft_short_term <- autofit(ft_short_term)

ft_short_term
save_as_image(ft_short_term, path = paste0(output_stf,"/tb_short_term.png"))

# 
# out <- r4ss::SS_output(dir = paste0("~/MJZ/ASSESSMENT/2025_ane.27.9aS_assessment/model/stf/SR_Blim_other/NewYear_v4/FMult20.85"),forecast=T)
# c<-subset(out$catage,Yr==2026)[,c("0","1","2","3")]*subset(out$wtatage,fleet %in% c(1,2,3,4)&year==2026)[,c("0","1","2","3")]
# sum(c)
# out$exploitation %>% filter(Yr==2026)


