# Script information ------------------------------------------------------

# run stock assessment for for anchovy 9a South (ICES WKBANSP)
# Before running the script in folder data we have:

# Authors: María José Zúñiga (maria.zuniga@ieo.csic.es) 

# Date: 2025

# Script information ------------------------------------------------------

rm(list=ls())
# esc <- "NewYear"
# esc <- "NewYear_v2"
esc <- "NewYear_v3"

# libraries ------------------------------------------------------
library(r4ss) 
library(icesTAF)

# directorios ----
old_wd <- getwd()

path_esc<-paste0("model/run/",esc)

mkdir(path_esc)

path.data<-paste0("data/run/",esc)
list.files(path.data)

#'*------------------------------------------------------------------------------------------*
path   <- file.path(path.data) 
model  <- file.path(paste0("model/run"))
cp(path,model)
cp("boot/software/ss3_linux",path_esc)
wd <- paste0(getwd(),"/model/run/",esc)
system(wd)
system(paste0("chmod 755 ",wd,"/ss3_linux"))
r4ss::run(dir=wd, exe="ss3_linux", skipfinished=FALSE, show_in_console =T)

#'*------------------------------------------------------------------------------------------*
# After running the script in folder model we have: 
#         folders with the assessment run and the retros
list.files(paste0("model/run/",esc), full.names = F)

setwd(old_wd)
