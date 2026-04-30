#############################################################################
# FLSTOCK SS3
#----------------------------------------------------------------------------
rm(list=ls())
# libraries
library(r4ss)
library(ss3om)
library(reshape2)
library(dplyr)
# remove.packages("tidyr", lib = "~/R/libs")
# install.packages("tidyr", lib = "~/R/libs")
library(tidyr)
library(FLBEIA, lib.loc = "~/R/libs")
# PASO 1: correr SS3, leer resultados y guardarlos en un Rdata formato FLstock
# Esta función ejecuta un modelo SS3 desde un directorio específico, 
# lee los resultados con r4ss y ss3om, y guarda los objetos resultantes 
# (output, stk, sr, idxs) como archivos .rds. Luego, elimina todos los archivos 
# del directorio excepto los definidos como esenciales.
#---------------------------------------------
source(paste0(getwd(),"/boot/initial/data/Fun/run_ss3_and_clean_new.R"))
# carpeta del modelo

esc<-"NewYear_v3"

wd <- file.path(getwd(), paste0("model/run/",esc))
rds_dir <- file.path(getwd(), paste0("report/flr/",esc),"/FLR")
dir.create(rds_dir, showWarnings = FALSE, recursive = TRUE)

run_ss3_and_clean(wd = wd, rds_dir = rds_dir, output_name = paste0("ane9aS_",esc))



