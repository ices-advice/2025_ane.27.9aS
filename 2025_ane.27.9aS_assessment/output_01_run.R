## Extract results of interest, write TAF output tables

## Before:
## After:
rm(list=ls())
# esc <-  "NewYear" 
# esc <-  "NewYear_v2" 
 esc <-  "NewYear_v3"
# Script information ------------------------------------------------------


# Authors: María José Zúñiga (maria.zuniga@ieo.csic.es) 

# Date: 2025

# Load libraries ----------------------------------------------------------
library(icesTAF)
library(r4ss)
library(tidyverse)
library(lubridate)
library(ss3diags)
# Working directory and folders -------------------------------------------

# check working directory

getwd()


# Setup and read in files -----------------------------------------------------
run_esc<-paste0(getwd(),"/model/run/")
list.files(run_esc)
run_out<-paste0("output/run/",esc)
mkdir(run_out)

# directory with output files
run.dir  <- paste0(run_esc,esc)
# read output SS3
output <- r4ss::SS_output(dir = run.dir,forecast=FALSE)
# summary SS3
summary <- read.table(paste0(run.dir,"/ss_summary.sso"),header=F,sep="",na="NA",fill=T)

# remove directory plots 
dir_to_remove <- paste0("output/run/",esc,"/plots")

# Ejecutar el comando para borrar la carpeta "plots"
system(paste("rm -r", shQuote(dir_to_remove)))

# Create the standard ss3 plots ----
r4ss::SS_plots(replist = output, dir = run_out,
               printfolder = "plots",showpost = FALSE)


R0 <- output$estimated_non_dev_parameters["SR_LN(R0)", "Value"]
convergency<-output$maximum_gradient_component
like<-output$likelihoods_used

run_cpue<-SSplotRunstest(output,subplots = "cpue")
jaba_cpue<-SSplotJABBAres(output,subplots = "cpue")
run_age<-SSplotRunstest(output,subplots = "age")
jaba_age<-SSplotJABBAres(output,subplots = "age")


# Write .RData ----
save(output,  summary, R0,  convergency, like,  run_cpue, jaba_cpue, run_age,jaba_age,
     file=paste0(run_out,"/output.RData"))


