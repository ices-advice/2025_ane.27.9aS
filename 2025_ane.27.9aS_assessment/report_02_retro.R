## Prepare plots and tables for report

## Before:
## After:

# Script information ------------------------------------------------------

rm(list=ls())
# esc <- "NewYear"
# esc <- "NewYear_v2"
 esc <- "NewYear_v3"


# Load packages -----------------------------------------------------------

library(icesTAF)
library(r4ss)
library(tidyverse)
library(lubridate)
library(ggpubr)
library(ss3diags)


# working directory
wd <- getwd()
retro_out<-paste0(getwd(),"/output/retro/")
retro_ls<-list.files(retro_out)
sub(".RData", "", sub("retrospective_", "", retro_ls))



  retro_rep<-paste0(getwd(),"/report/retro/",esc)
  
  system(paste("rm -r", shQuote(retro_rep)))  
  mkdir(retro_rep)
# Load data ---------------------------------------------------------------
load(paste0(retro_out,"retrospective_",esc,".RData"))

# figure ----
png(file.path(paste0(retro_rep,"/Retro.png")),
    width=5,height=5,res=300,units='in')

sspar(mfrow=c(2,1),plot.cex=0.8)

rb = SSplotRetro(retroSummary,
                 add=T,
                 forecast = T,
                 legend = T,
                 legendloc = "topleft",
                 legendcex = 0.8,
                 ylim = c(0,40000),
                 verbose=F)

rf = SSplotRetro(retroSummary,
                 add=T,
                 subplots="F",
                 forecast = T,
                 legend = T,
                 legendloc = "topleft",
                 legendcex = 0.8,
                 verbose=F)
dev.off()

#table ----
ssb.retro<-SShcbias(retroSummary, quant="SSB",verbose=F)
f.retro<-SShcbias(retroSummary, quant="F",verbose=F)


rho_ssb<-ssb.retro %>% filter(peel=="Combined") %>% select(Rho) %>% as.numeric()
rho_f<-f.retro %>% filter(peel=="Combined") %>% select(Rho) %>% as.numeric()


rho_retro<-rbind(ssb.retro,f.retro)
ft1<-rho_retro %>%
  mutate(across(c(Rho,ForcastRho), round, 2)) %>%  
  flextable()

# Guarda la flextable como un archivo de imagen PNG
save_as_image(ft1, path = paste0(retro_rep,"/table_rho.png"))
save(ft1, file=paste0(retro_rep,"/table_rho.RData"))
save(rho_ssb,rho_f, file=paste0(retro_rep,"/rho.RData"))



## retrospective analyses

retroModels <- SSgetoutput(
  dirvec = file.path(paste0(getwd(),"/model/retro/",esc), paste("retro", 0:-5, sep = ""))
)

retroSummary <- SSsummarize(retroModels)
endyrvec <- retroSummary[["endyrs"]] + 0:-5
SSplotComparisons(retroSummary,subplots = 9,
                  endyrvec = endyrvec,
                  legendlabels = paste("Data", 0:-5, "years"),
                  png=TRUE,plotdir= file.path(paste0(getwd(),"/report/retro/",esc)),
)

rho_output <- SSmohnsrho(
  summaryoutput = retroSummary,
  endyrvec = endyrvec,
  startyr = retroSummary[["endyrs"]] - 5,
  verbose = FALSE
)

library(tibble)
library(flextable)
library(scales)

# =============================
# TABLA DE MOHN'S RHO (AFSC)
# =============================
rho_tbl <- tibble(
  Component = c(
    "Spawning stock biomass (SSB)",
    "Fishing mortality (F)",
    "Recruitment (R)"
  ),
  Value = c(
    round(rho_output$AFSC_Hurtado_SSB, 3),
    round(rho_output$AFSC_Hurtado_F,   3),
    round(rho_output$AFSC_Hurtado_Rec, 3)
  )
)

# Guardar (opcional)
save(rho_tbl, file = file.path(retro_rep, "table_mohns_rho.RData"))

# =============================
# ESTILO ICES (FLEXSABLE)
# =============================
ft_rho <- flextable(rho_tbl)

# Alineación
ft_rho <- align(ft_rho, part = "header", align = "center")
ft_rho <- align(ft_rho, part = "body",   align = "left")

# Fuente y tamaño
ft_rho <- flextable::font(ft_rho, fontname = "Times New Roman", part = "all")
ft_rho <- fontsize(ft_rho, size = 8, part = "header")
ft_rho <- fontsize(ft_rho, size = 7, part = "body")
ft_rho <- bold(ft_rho, part = "header")

# Bordes ICES
thin_border  <- fp_border(color = "gray70", width = 0.4)
outer_border <- fp_border(color = "black",  width = 0.8)

ft_rho <- border_remove(ft_rho)
ft_rho <- border_outer(ft_rho, border = outer_border)
ft_rho <- border_inner_h(ft_rho, border = thin_border)
ft_rho <- border_inner_v(ft_rho, border = thin_border)

# Filas compactas
ft_rho <- padding(ft_rho, part = "all",
                  padding.top = 1, padding.bottom = 1)
ft_rho <- height(ft_rho, part = "header", height = 0.20)
ft_rho <- height(ft_rho, part = "body",   height = 0.20)

# Ajustar ancho
ft_rho <- autofit(ft_rho)

ft_rho
save_as_image(ft_rho, path = paste0(retro_rep,"/table_mohns_rho.png"))

# save(rho_output, file=paste0(retro_rep,"/rho_table.RData"))


setwd(wd)
