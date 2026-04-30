## Prepare plots and tables for report

## Before:
## After:

# Script information ------------------------------------------------------


rm(list=ls())

# esc <-  "NewYear" 
# esc <-  "NewYear_v2" 
 esc <-  "NewYear_v3"
# Load packages -----------------------------------------------------------

library(icesTAF)
library(r4ss)
library(tidyverse)
library(lubridate)
library(ggpubr)
library(ss3diags)
library(flextable)
library(reshape2)
library(ss3om)
library(FLBRP)
library(FLRef)
library(officer)   
library(flextable)
library(dplyr)
library(tibble)
library(officer)
library(dplyr)
library(tibble)
library(scales)
library(flextable)
# working directory
wd <- getwd()

# Load data ---------------------------------------------------------------

# input data
data<-"data/run/"
output<-"output/run/"
report<-"report/run/"

list.files(output)

run_data<-paste0(data,esc)
run_out<-paste0(output,esc)
path_rep<-paste0(report,esc)

mkdir(path_rep)
#dir.create("nueva_carpeta")

load(paste0(run_out,"/output.RData"))
load(paste0(data,esc,"/update2025/inputData.RData")) 



# Figures --------------------------------------------
## Temporal coverage of input data ----
  png(file.path(paste0(path_rep,"/fig_input_data.png")),width=9,height=6,res=300,units='in')
  sspar(mfrow = c(1, 1), plot.cex = 0.8)
  SSplotData(output, subplots = 2,cex.main = 0.8,cex = 1,margins = c(2.1, 2.1, 1.1, 8.1))
  dev.off()


## wt at age ----
  west[west==0]<-NA
  watage_mid<-west  %>% select(year,seas,'X0','X1','X2','X3') %>% reshape2::melt(id.vars=c("year","seas"))
  
  fig7<-watage_mid %>% ggplot(aes(x=year,y=value,colour=variable)) +
    geom_point() + geom_line()+
    facet_wrap(.~seas,ncol=2,as.table = TRUE, strip.position = "top",
               labeller = labeller(seas = c("1" = "Q1", 
                                            "2" = "Q2",
                                            "3" = "Q3", 
                                            "4" = "Q4")))+
    labs(x="Year",y="Weight mean (Kg)")+
    scale_color_discrete(name  ="Age")+
    theme(panel.background = element_rect(fill ="gray80")) +
    theme(panel.grid=element_line(color=NA)) +
    ggtitle('')+
    theme(plot.title = element_text(size =5),
          axis.title = element_text(size = 6),
          axis.text = element_text(size = 6),
          strip.text = element_text(size = 6),
          panel.background = element_rect(colour="gray",fill = "gray99"),
          strip.background = element_rect(colour = "gray", fill = "gray99"),
          legend.title = element_text(size = 6, face = "bold"), 
          legend.text = element_text(size = 6)) + 
    theme(legend.position = 'top') 
  ggsave(file.path(paste0(path_rep,"/fig_weight_by_quarters.png")), fig7,  width=5, height=5)

  
## Catches by quarters
fig1b<- ggplot(catch %>% filter(year>-999), aes(x = year, y = catch,fill=factor(seas))) +
  geom_bar(stat = "identity") +
  labs(x = "Year",y = "Catches (ton)",title = "",fill = "Quarters" ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5),legend.position = "top")

ggsave(file.path(paste0(path_rep,"/fig_catches.png")), fig1b,  width=8, height=5)


# Calcula la proporción trimestral por año
catchprop <- catch %>%
  filter(year > -999) %>% # Filtrar años válidos
  group_by(year) %>% # Agrupar por año
  mutate(total_catch = sum(catch), # Suma total de capturas por año
         proportion = catch / total_catch) %>% # Calcular proporción por trimestre
  ungroup()

# Calcular los promedios trimestrales
quarterly_avg <- catchprop %>%
  group_by(seas) %>%
  summarise(
    average_catch = mean(catch, na.rm = TRUE),
    average_proportion = mean(proportion, na.rm = TRUE)
  )
# Crear el gráfico
figPropCatch<-ggplot(catchprop, aes(x = year, y = proportion, fill = factor(seas))) +
  geom_bar(stat = "identity") +
  labs(x = "Year", y = "Proportion of Catches", fill = "Quarters",
       title = "Proportional Quarterly Catches") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = "top")

ggsave(file.path(paste0(path_rep,"/fig_proportion_catches.png")), figPropCatch,  width=8, height=5)


## Fit data: Abundance indices ----
  # png(file.path(paste0(path_rep,"/fig_indices_fit.png")),width=6,height=8,res=300,units='in')
  # sspar(mfrow = c(4, 2), plot.cex = 0.6)
  # SSplotIndices(output, subplots = c(2,3),mainTitle = T)
  # dev.off()
  
  
  library(dplyr)
  library(ggplot2)
  library(purrr)
  
  # --- Fleets que quieres graficar ---
  fleets_to_plot <- c(5, 6, 7, 8)  
  # 5 = PELAGO
  # 6 = ECOCADIZ
  # 7 = BOCADEVA
  # 8 = ECOCADIZ_RECLUTAS
  
  # --- Función para preparar datos ---
  prep_cpue <- function(df) {
    df %>%
      mutate(
        Year   = Yr,
        Obs_log = log(Obs),
        lower = exp(Obs_log - 1.96 * SE),
        upper = exp(Obs_log + 1.96 * SE)
      )
  }
  
  # --- Función para graficar un índice ---
  plot_index <- function(fleet_id) {
    
    df <- output$cpue %>%
      filter(Fleet == fleet_id) %>%
      prep_cpue()
    
    ggplot(df, aes(x = Year)) +
      
      # barras de error
      geom_errorbar(aes(ymin = lower, ymax = upper),
                    width = 0.2, colour = "grey30") +
      
      # puntos observados
      geom_point(aes(y = Obs), size = 2, colour = "black") +
      
      # línea ajustada
      geom_line(aes(y = Exp), colour = "blue", size = 1) +
      
      labs(
        title = unique(df$Fleet_name),
        x = "Year",
        y = "Index"
      ) +
      
      # --- Establecer eje X: 1995–2026 con ticks cada 5 años ---
      scale_x_continuous(
        limits = c(1995, 2026),
        breaks = seq(1995, 2025, by = 4)
      ) +
      
      theme_bw() +
      theme(plot.title = element_text(hjust = 0.5),legend.position = "right")+
      theme(plot.title = element_text(size =10),
            axis.title = element_text(size = 10),
            axis.text = element_text(size = 10),
            strip.text = element_text(size = 10),
            panel.background = element_rect(colour="gray",fill = "gray99"),
            strip.background = element_rect(colour = "gray", fill = "gray99"),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.title = element_text(size = 10, face = "bold"), 
            legend.text = element_text(size = 8))
  }
  
  # --- Generar plots ---
  plots_list <- map(fleets_to_plot, plot_index)

  library(patchwork)
  panel <- wrap_plots(plots_list, ncol = 2)
  

  ggsave(file.path(paste0(path_rep,"/fig_indices_fit.png")), panel,  width=8, height=5)
  
 CPUEs<- dat$dat$CPUE
fig_xa<-ggplot(CPUEs, aes(x = year, y = obs,color=factor(index))) +
    geom_point() + geom_line()+
    labs(x = "Year",y = "Index (tonnes)",title = "",color = "Indices" ) + 
    scale_color_discrete(name = "Surveys",
                         labels = c("PELAGO","ECOCADIZ","BOCADEVA","ECOCADIZ-RECLUTAS"))+
    theme_bw() +
    theme(plot.title = element_text(hjust = 0.5),legend.position = "right")+
    theme(plot.title = element_text(size =5),
          axis.title = element_text(size = 10),
          axis.text = element_text(size = 8),
          strip.text = element_text(size = 8),
          panel.background = element_rect(colour="gray",fill = "gray99"),
          strip.background = element_rect(colour = "gray", fill = "gray99"),
          axis.text.x = element_text(angle = 45, hjust = 1),
          legend.title = element_text(size = 10, face = "bold"), 
          legend.text = element_text(size = 8))+
  scale_x_continuous(breaks = seq(min(CPUEs$year), max(CPUEs$year), by = 2)) 
  ggsave(file.path(paste0(path_rep,"/fig_indiceBiomass.png")), fig_xa,  width=8, height=5)
  
## age composition Seine ----

agecomp<-  agecomp_fleet%>% select(c("year","month","a0","a1","a2","a3")) %>% 
    reshape2::melt(id.vars=c("year","month")) %>% 
           mutate(variable = factor(variable, levels = c("a0","a1", "a2", "a3"),
                           labels = c("0","1", "2", "3")))

figxx<- agecomp %>% ggplot(aes(x=year,y=value,fill=variable)) +
  geom_bar(stat = "identity") + 
    facet_wrap(.~month,ncol=2,as.table = TRUE, strip.position = "top",
               labeller = labeller(month = c("3" = "Q1", 
                                            "6" = "Q2",
                                            "9" = "Q3", 
                                            "12" = "Q4")))+
    labs(x="Year",y="Proportion",fill="Age")+
    scale_color_discrete(name  ="Age")+
    theme(panel.background = element_rect(fill ="gray80")) +
    theme(panel.grid=element_line(color=NA)) +
    ggtitle('')+
    theme(plot.title = element_text(size =12),
          axis.title = element_text(size = 6),
          axis.text = element_text(size = 6),
          strip.text = element_text(size = 6),
          panel.background = element_rect(colour="gray",fill = "gray99"),
          strip.background = element_rect(colour = "gray", fill = "gray99")) + 
    theme(legend.position = 'top') 
ggsave(file.path(paste0(path_rep,"/fig_agecomp_by_quartersSeine.png")), figxx,  width=7, height=5)
  
# Age composition surveys ----

agecompSurvey <-  dat$dat$agecomp  %>% filter(fleet>=5) %>% 
  select(c(year,month,fleet,`a0`,`a1`,`a2`,`a3`)) %>% 
  reshape2::melt(id.vars=c("year","month","fleet")) %>% 
  mutate(variable = factor(variable, 
                           levels = c("a0","a1", "a2", "a3"),
                           labels = c("0","1", "2", "3")))

figx1<- agecompSurvey %>% ggplot(aes(x=year,y=value,fill=variable)) +
  geom_bar(stat = "identity") + 
  facet_wrap(.~fleet,ncol=1,as.table = TRUE, strip.position = "top",
             labeller = labeller(fleet = c("5" = "PELAGO", 
                                          "6" = "ECOCADIZ",
                                          "8" = "ECOCADIZ-RECLUTAS"))) +
  labs(x="Year",y="Proportion",fill="Age")+
  scale_color_discrete(name  ="Age")+
  theme(panel.background = element_rect(fill ="gray80")) +
  theme(panel.grid=element_line(color=NA)) +
  ggtitle('')+
  theme(plot.title = element_text(size =12),
        axis.title = element_text(size = 6),
        axis.text = element_text(size = 6),
        strip.text = element_text(size = 6),
        panel.background = element_rect(colour="gray",fill = "gray99"),
        strip.background = element_rect(colour = "gray", fill = "gray99")) + 
  theme(legend.position = 'top') 
ggsave(file.path(paste0(path_rep,"/fig_agecomp_by_quartersSurveys.png")), figx1,  width=5, height=5)

  
## Fit data: Age composition (aggregated) ----
  png(file.path(paste0(path_rep,"/fig_age_fit_agg.png")),width=8,height=9,res=300,units='in')
  SSplotComps(output, subplots = c(21),kind = "AGE",maxrows = 3,maxcols = 3,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()


## Fit data: Age composition by source data ----
### *FLEET by quarters* ----
  png(file.path(paste0(path_rep,"/fig_age_fit_SeineQ1.png")),width=10,height=9,res=300,units='in')
  SSplotComps(output, subplots = c(1),kind = "AGE",fleets = 1,maxrows = 6,maxcols =7,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  png(file.path(paste0(path_rep,"/fig_age_fit_SeineQ2.png")),width=10,height=9,res=300,units='in')
  SSplotComps(output, subplots = c(1),kind = "AGE",fleets = 2,maxrows = 6,maxcols =7,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  png(file.path(paste0(path_rep,"/fig_age_fit_SeineQ3.png")),width=10,height=9,res=300,units='in')
  SSplotComps(output, subplots = c(1),kind = "AGE",fleets = 3,maxrows = 6,maxcols =7,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  png(file.path(paste0(path_rep,"/fig_age_fit_SeineQ4.png")),width=10,height=9,res=300,units='in')
  SSplotComps(output, subplots = c(1),kind = "AGE",fleets = 4,maxrows = 6,maxcols =7,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
### historical mean length
  png(file.path(paste0(path_rep,"/fig_meanage_fit_SeineQ1.png")),width=6,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(9),kind = "AGE",fleets = 1,maxrows = 6,maxcols =6,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  png(file.path(paste0(path_rep,"/fig_meanage_fit_SeineQ2.png")),width=6,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(9),kind = "AGE",fleets = 2,maxrows = 6,maxcols =6,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  png(file.path(paste0(path_rep,"/fig_meanage_fit_SeineQ3.png")),width=6,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(9),kind = "AGE",fleets = 3,maxrows = 6,maxcols =6,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  png(file.path(paste0(path_rep,"/fig_meanage_fit_SeineQ4.png")),width=6,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(9),kind = "AGE",fleets = 4,maxrows = 6,maxcols =6,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  
  
file.copy(from=paste0(run_out,"/plots/comp_agefit_data_weighting_TA1-8_SEINE.png"),
            to=paste0(path_rep,"/fig_comp_agefit_SEINE.png"), 
            overwrite=T)

### *PELAGO spring survey* ----
  png(file.path(paste0(path_rep,"/fig_age_fit_Pelago.png")),width=8,height=9,res=300,units='in')
  SSplotComps(output, subplots = c(1),kind = "AGE",fleets = 5,maxrows = 4,maxcols = 3,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()

  
### historical mean length
  png(file.path(paste0(path_rep,"/fig_meanage_fit_Pelago.png")),width=6,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(9),kind = "AGE",fleets = 5,maxrows = 6,maxcols = 4,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  
  file.copy(from=paste0(run_out,"/plots/comp_agefit_data_weighting_TA1-8_PELAGO.png"),
            to=paste0(path_rep,"/fig_comp_agefit_PELAGO.png"), 
            overwrite=T)
  
### *ECOCADIZ summer survey* ----
  png(file.path(paste0(path_rep,"/fig_age_fit_Ecocadiz.png")),width=8,height=9,res=300,units='in')
  SSplotComps(output, subplots = c(1),kind = "AGE",fleets = 6,maxrows = 4,maxcols = 4,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()

  
### historical mean length
  png(file.path(paste0(path_rep,"/fig_meanage_fit_Ecocadiz.png")),width=6,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(9),kind = "AGE",fleets = 6,maxrows = 4,maxcols = 4,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  file.copy(from=paste0(run_out,"/plots/comp_agefit_data_weighting_TA1-8_ECOCADIZ.png"),
            to=paste0(path_rep,"/fig_comp_agefit_ECOCADIZ.png"), 
            overwrite=T)
  
### *ECOCADIZ-RECLUTAS fall survey* ----

  png(file.path(paste0(path_rep,"/fig_age_fit_EcocadizRecl.png")),width=8,height=9,res=300,units='in')
  SSplotComps(output, subplots = c(1),kind = "AGE",fleets = 8,maxrows = 3,maxcols = 3,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()

### historical mean length
  
  png(file.path(paste0(path_rep,"/fig_meanage_fit_EcocadizRecl.png")),width=6,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(9),kind = "AGE",fleets = 8,maxrows = 4,maxcols = 4,
              showsampsize = F,showeffN = F,mainTitle = T)
  dev.off()
  
  
  file.copy(from=paste0(run_out,"/plots/comp_agefit_data_weighting_TA1-8_ECORECLUTAS.png"),
            to=paste0(path_rep,"/fig_comp_agefit_ECORECLUTAS.png"), 
            overwrite=T)
  
  
## Residuals length composition by source data

### *FLEET by quarters* ----
  png(file.path(paste0(path_rep,"/fig_age_residuals_SeineQ1.png")),width=7,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(24),kind = "AGE",fleets = 1,maxrows = 12,maxcols = 5,
              cexZ1 = 1.5,yupper=5,
              cohortlines=T, showsampsize = F,showeffN = F)
  dev.off()

  png(file.path(paste0(path_rep,"/fig_age_residuals_SeineQ2.png")),width=7,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(24),kind = "AGE",fleets = 2,maxrows = 12,maxcols = 5,
              cexZ1 = 1.5,yupper=5,
              cohortlines=T, showsampsize = F,showeffN = F)
  dev.off()
  
  png(file.path(paste0(path_rep,"/fig_age_residuals_SeineQ3.png")),width=7,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(24),kind = "AGE",fleets = 3,maxrows = 12,maxcols = 5,
              cexZ1 = 1.5,yupper=5,
              cohortlines=T, showsampsize = F,showeffN = F)
  dev.off()
  
  png(file.path(paste0(path_rep,"/fig_age_residuals_SeineQ4.png")),width=7,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(24),kind = "AGE",fleets = 4,maxrows = 12,maxcols = 5,
              cexZ1 = 1.5,yupper=5,
              cohortlines=T, showsampsize = F,showeffN = F)
  dev.off()
### *PELAGO spring survey* ----
  png(file.path(paste0(path_rep,"/fig_age_residuals_Pelago.png")),width=7,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(24),kind = "AGE",fleets =5,maxrows = 12,maxcols = 5,cexZ1 = 1.5,
              showsampsize = F,showeffN = F)
  dev.off()

### *ECOCADIZ summer survey* ----
  png(file.path(paste0(path_rep,"/fig_age_residuals_Ecocadiz.png")),width=7,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(24),kind = "AGE",fleets = 6,maxrows = 12,maxcols = 5,cexZ1 = 1.5,
              showsampsize = F,showeffN = F)
  dev.off()

### *ECOCADIZ-RECLUTAS fall survey* ----
  png(file.path(paste0(path_rep,"/fig_age_residuals_EcocadizRecl.png")),width=7,height=3,res=300,units='in')
  SSplotComps(output, subplots = c(24),kind = "AGE",fleets = 8,maxrows = 12,maxcols = 5,cexZ1 = 1.5,
              showsampsize = F,showeffN = F)
  dev.off()

  # file.copy(from=paste0(run_out,"/plots/comp_agefit__multi-fleet_comparison.png"),
  #           to=paste0(path_rep,"/fig_comp_agefit_multi-fleet_comparison.png"), 
  #           overwrite=T)

## Run test indices ----
  png(file.path(paste0(path_rep,"/fig_runtest_residuals_indices.png")),width=7,height=8,res=300,units='in')
  sspar(mfrow = c(3, 2), plot.cex = 0.8)
  SSplotRunstest(output,subplots = "cpue", add = TRUE, legendcex = 0.8,verbose = F)
  SSplotJABBAres(output,subplots = "cpue", add = TRUE, legendcex = 0.8,verbose = F)
  dev.off()

  
  SSplotJABBAres(output,subplots = "cpue", add = TRUE, legendcex = 0.8,verbose = F)
  
## Run test length ----
  png(file.path(paste0(path_rep,"/fig_runtest_residuals_age.png")),width=7,height=8,res=300,units='in')
  sspar(mfrow = c(4, 2), plot.cex = 0.8)
  SSplotRunstest(output,subplots = "age", add = TRUE, legendcex = 0.8,verbose = F)
  SSplotJABBAres(output,subplots = "age", add = TRUE, legendcex = 0.8,verbose = F)
  dev.off()


  
  
## Selectivity ----
  # if (esc !="S1") {
  # png(file.path(paste0(path_rep,"/fig_age_selectivity_var.png")),width=4,height=4,res=300,units='in')
  #  SSplotSelex(output,subplots=11)
  #  dev.off()
  # }
  if (esc !="S1.0_4FLEETS") {
  png(file.path(paste0(path_rep,"/fig_age_selectivity.png")),width=4,height=4,res=300,units='in')
  sspar(mfrow = c(1, 1), plot.cex = 0.8)
  SSplotSelex(output,subplots=2,mainTitle = FALSE)
  dev.off()
  }
  sel<-subset(output$ageselex[output$ageselex$Factor=="Asel2" & output$ageselex$Yr %in% c(output$startyr:(output$endyr)),c("Yr","Fleet","Seas","0","1","2","3") ])
  sel<-sel %>% reshape::melt(id.vars=c('Yr','Fleet','Seas'))
  selfleet<-sel%>% filter(Fleet<=4)
  
  fig_self <- selfleet %>%
    ggplot(aes(x = as.numeric(variable), y = value, group = Fleet)) +
    geom_point() + 
    geom_line() +
    facet_wrap(.~Fleet, ncol = 2, as.table = TRUE, strip.position = "top",
               labeller = labeller(Fleet = c("1" = "SEINE_Q1", 
                                             "2" = "SEINE_Q2",
                                             "3" = "SEINE_Q3", 
                                             "4" = "SEINE_Q4"))) +
    labs(x = "Ages", y = "Selectivity") +
    scale_x_continuous(breaks = c(1, 2, 3, 4, 5),  # Adjust breaks as needed
                       labels = c("0", "1", "2", "3", "4")) +  # Custom labels
    scale_color_discrete(name = "Age") +
    theme(panel.background = element_rect(fill = "gray80")) +
    theme(panel.grid = element_line(color = NA)) +
    ggtitle('Commercial fleet') +
    theme(plot.title = element_text(size = 9),
          axis.title = element_text(size = 6),
          axis.text = element_text(size = 6),
          strip.text = element_text(size = 6),
          panel.background = element_rect(colour = "gray", fill = "gray99"),
          strip.background = element_rect(colour = "gray", fill = "gray99"),
          legend.title = element_text(size = 6, face = "bold"), 
          legend.text = element_text(size = 6)) + 
    theme(legend.position = 'top')
  
  ggsave(file.path(paste0(path_rep,"/fig_Sel_commercial_fleet.png")),   fig_self,  width=5, height=5)
  
  
  selsurvey <- sel %>%
    filter((Yr == 2023 & Fleet %in% c(5, 6, 8)) | (Yr == 2004 & Fleet == 6))
  
  
  # Crear la nueva columna para diferenciar ECOCADIZ por años
  selsurvey <- selsurvey %>%
    mutate(FleetPanel = ifelse(Fleet == 6 & Yr == 2004, "ECOCADIZ 2004", 
                               ifelse(Fleet == 6 & Yr == 2023, "ECOCADIZ 2023", Fleet)))
  
  # Filtrar los datos para excluir el panel de ECOCADIZ sin especificación de años
  selsurvey <- selsurvey %>%
    filter(FleetPanel != 6)  # Elimina los datos de "Fleet == 6" sin diferenciación
  
  # Graficar
  fig_selS<- selsurvey %>% 
    ggplot(aes(x=as.numeric(variable), y=value, group=Fleet)) +
    geom_point() + geom_line() +
    facet_wrap(.~FleetPanel, ncol=2, as.table = TRUE, strip.position = "top",
               labeller = labeller(FleetPanel = c("5" = "PELAGO", 
                                                  "ECOCADIZ 2004" = "ECOCADIZ 2004 - 2014",
                                                  "ECOCADIZ 2023" = "ECOCADIZ 2015 - 2023",
                                                  "8" = "ECOCADIZ-RECLUTAS"))) +
    labs(x = "Ages", y = "Selectivity") +
    scale_x_continuous(breaks = c(1, 2, 3, 4, 5),  # Adjust breaks as needed
                       labels = c("0", "1", "2", "3", "4")) +  # Custom labels
    scale_color_discrete(name = "Age") +
    theme(panel.background = element_rect(fill ="gray80")) +
    theme(panel.grid=element_line(color=NA)) +
    ggtitle('Acoustic surveys') +
    theme(plot.title = element_text(size = 9),
          axis.title = element_text(size = 6),
          axis.text = element_text(size = 6),
          strip.text = element_text(size = 6),
          panel.background = element_rect(colour = "gray", fill = "gray99"),
          strip.background = element_rect(colour = "gray", fill = "gray99"),
          legend.title = element_text(size = 6, face = "bold"), 
          legend.text = element_text(size = 6)) + 
    theme(legend.position = 'top')
  ggsave(file.path(paste0(path_rep,"/fig_Sel_surveys.png")),   fig_selS,  width=5, height=5)
  # selsurvey %>% ggplot(aes(x=as.numeric(variable),y=value,group=Fleet)) +
  #   geom_point() + geom_line()+
  #   facet_wrap(.~Fleet,ncol=2,as.table = TRUE, strip.position = "top",
  #              labeller = labeller(Fleet = c("5" = "PELAGO", 
  #                                            "6" = "ECOCADIZ",
  #                                            "8" = "ECOCADIZ-RECLUTAS")))+
  #   labs(x="Year",y="Selectivity")+
  #   scale_color_discrete(name  ="Age")+
  #   theme(panel.background = element_rect(fill ="gray80")) +
  #   theme(panel.grid=element_line(color=NA)) +
  #   ggtitle('Acoustic surveys')+
  #   theme(plot.title = element_text(size =9),
  #         axis.title = element_text(size = 6),
  #         axis.text = element_text(size = 6),
  #         strip.text = element_text(size = 6),
  #         panel.background = element_rect(colour="gray",fill = "gray99"),
  #         strip.background = element_rect(colour = "gray", fill = "gray99"),
  #         legend.title = element_text(size = 6, face = "bold"), 
  #         legend.text = element_text(size = 6)) + 
  #   theme(legend.position = 'top') 

  
 
  
   # sspar(mfrow = c(6, 3), plot.cex = 0.8)
  # SSplotPars(output)
  # dev.off()
## Stock-Recluta ----
  png(file.path(paste0(path_rep,"/fig_stock-recluta.png")),width=4,height=4,res=300,units='in')
  sspar(mfrow = c(1, 1), plot.cex = 0.6)
  SSplotSpawnrecruit(output,subplots =2,pwidth = 4,pheight = 4,legendloc ="bottomright")
  dev.off()

  png(file.path(paste0(path_rep,"/fig_stock-recluta_0.png")),width=3.5,height=3.5,res=300,units='in')
  sspar(mfrow = c(1, 1), plot.cex = 0.6)
  SSplotSpawnrecruit(output,subplots =2,pwidth = 4,pheight = 4,
                     legendloc ="bottomright",bias_adjusted = F,legend = F,
                     virg = F,
                     init = F,
                     expected = F,
                     estimated = T)
  dev.off()
  
##  Recruitment devs ----
  png(file.path(paste0(path_rep,"/fig_Recdevs.png")),width=6,height=3,res=300,units='in')
  sspar(mfrow = c(1, 1), plot.cex = 0.8)
  SSplotRecdevs(output,subplots = 2,pwidth = 5,pheight = 5)
  dev.off()

   file.copy(from=paste0(run_out,"/plots/recdevs3_varcheck.png"),
             to=paste0(path_rep,"/fig_recdevs2_varcheck.png"), 
            overwrite=T)
  
   file.copy(from=paste0(run_out,"/plots/recruit_fit_bias_adjust.png"),
             to=paste0(path_rep,"/fig_recruit_fit_bias_adjust.png"), 
             overwrite=T)
   
## Catchability ----
  
  Calc_Q<-output$cpue %>% select(c("Yr","Fleet_name","Vuln_bio","Obs","Exp","Calc_Q"))
  Calc_Q<-Calc_Q %>% 
    mutate(Fleet_name=fct_reorder(Fleet_name,Calc_Q))
  
  fig_q<-Calc_Q %>% ggplot(aes(x=Fleet_name,y=Calc_Q))+
    geom_point()+
    labs(x="Surveys",y="Catchability",title="")+
    theme_bw()+
    theme(plot.title=element_text(hjust=0.5),legend.position="top")
  ggsave(file.path(paste0(path_rep,"/fig_catchability.png")), fig_q,  width=4, height=4)
  
  # natural mortality
  head(output$Natural_Mortality)
  
  #SSplotSPR(output)
  #SSplotCatch(output)
  #SSplotNumbers(output)
  
  ## time series ----
  stdreptlist<-data.frame(output$derived_quants[,1:3])
  head(stdreptlist)
  head(summary)
  
  # Define the range of years to include
  start_year <- 1989
  end_year <- 2025
  
  # Define a function to process data
  process_data <- function(datavb, pattern, value_col, stddev_col = NULL) {
    # Ensure the required column exists
    if (!"Label" %in% colnames(datavb)) {
      stop("The 'Label' column is missing in the data frame.")
    }
    
    filtered_data <- datavb %>%
      filter(grepl(pattern, Label)) %>%
      mutate(year = as.numeric(sub(paste0(pattern, "_"), "", Label))) %>%
      filter(!is.na(year) & year >= start_year & year <= end_year) %>%
      select(year, Value, StdDev)
    
    # Remove StdDev column if not needed
    if (is.null(stddev_col)) {
      filtered_data <- filtered_data %>% select(-StdDev)
    }
    
    return(filtered_data)
  }
  
  # Process 'summary' data
  process_summary_data <- function(datavb, pattern, value_col) {
    if (!"V1" %in% colnames(datavb)) {
      stop("The 'V1' column is missing in the summary data frame.")
    }
    
    filtered_data <- datavb %>%
      filter(grepl(pattern, V1)) %>%
      mutate(year = as.numeric(sub(paste0(pattern, "_"), "", V1))) %>%
      filter(!is.na(year) & year >= start_year & year <= end_year) %>%
      select(year, value_col)
    
    return(filtered_data)
  }
  
  # Apply the function to each dataset
  ssb <- process_data(stdreptlist, "SSB", "Value", "StdDev")
  ssb$type<-"SSB"
  recr <- process_data(stdreptlist, "Recr", "Value", "StdDev")
  recr$type<-"Rt"
  ft <- process_data(stdreptlist, "F", "Value", "StdDev")
  ft$type<-"Ft"
  bt <- process_summary_data(summary, "TotBio", "V2") %>% mutate(StdDev=NA)
  colnames(bt)<-c("year","Value","StdDev")
  bt$type<-"Bt"
  
  catch <- process_summary_data(summary, "TotCatch", "V2") %>% mutate(StdDev=NA)
  colnames(catch)<-c("year","Value","StdDev")
  catch$type<-"Catch"
  
  datavb<-rbind(ssb,recr,ft,bt,catch)
  datavb <- datavb %>%
    mutate(
      Value = as.numeric(Value),
      StdDev = as.numeric(StdDev)) %>%
    mutate(
      lower = case_when(
        is.na(StdDev) ~ 0,
        TRUE ~ Value - 1.96 * StdDev),
      upper = case_when(
        is.na(StdDev) ~ 0,
        TRUE ~ Value + 1.96 * StdDev),
      CV=case_when(
        is.na(StdDev) ~ 0,
        TRUE ~ StdDev/ Value))
  
  write.csv(datavb, paste0(path_rep,"/dataSAG.csv"), row.names = FALSE)
  
  # Calcular la media, el valor máximo y mínimo de 'Value' por 'type'
  agg_Value <- aggregate(Value ~ type, datavb, function(x) c(mean = mean(x), max = max(x), min = min(x)))
  
  agg_Value2 <- agg_Value %>%
    mutate(
      year.max = sapply(type, function(t) datavb$year[datavb$type == t][which.max(datavb$Value[datavb$type == t])]),
      year.min = sapply(type, function(t) datavb$year[datavb$type == t][which.min(datavb$Value[datavb$type == t])])
    )
  
  # Convertir a un formato de data frame manejable
  agg_Value2 <- do.call(data.frame, agg_Value2)
  
  
  
  agg_CV <- aggregate(CV ~ type, datavb, function(x) c(mean = mean(x), max = max(x), min = min(x)))
  # Convertir a un formato de data frame manejable
  agg_CV <- do.call(data.frame, agg_CV)
  
  # Renombrar las columnas correctamente
  names(agg_CV) <- c("type", "Value.mean", "Value.max", "Value.min")
  agg_CV$year_max <- sapply(agg_CV$type, function(t) datavb$year[datavb$type == t][which.max(datavb$Value[datavb$type == t])])
  agg_CV$year_min <- sapply(agg_CV$type, function(t) datavb$year[datavb$type == t][which.min(datavb$Value[datavb$type == t])])
  agg_CV[, c("Value.mean", "Value.max", "Value.min")] <- lapply(agg_CV[, c("Value.mean", "Value.max", "Value.min")], round, 2)

  
 
  
    
fig1a<- ggplot(datavb, aes(x = year, y = Value)) +
        geom_line() +
        geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2) +
        facet_wrap(.~type,scales = "free",ncol=2,strip.position = "top",
                   labeller = labeller(type = c("SSB" = "SSB", 
                                                "Rt" = "Recruits",
                                                "Ft" = "F apical", 
                                                "Catch" = "Catch",
                                                "Bt" = "Biomass")))+
        labs(x = "",y = "",title = "") +
        theme_bw() +
        theme(plot.title = element_text(hjust = 0.5),legend.position = "top")
ggsave(file.path(paste0(path_rep,"/fig_time_series.png")), fig1a,  width=8, height=7)
  
# Tamaño de muestra
if (esc %in% c("S1.0_4FLEETS", "S4FLEETS_SelECO_MfixSel")) {
  namesfleet <- c("SEINE_Q1", "SEINE_Q2", "SEINE_Q3", "SEINE_Q4", "PELAGO", "ECOCADIZ", "ECOCADIZ_RECLUTAS")
} else {
  namesfleet <- c("SEINE_Q1", "SEINE_Q2", "SEINE_Q3", "SEINE_Q4", "PELAGO", "ECOCADIZ")
}
inputnm<-output$Age_Comp_Fit_Summary$mean_Nsamp_in
francisnm<-output$Age_Comp_Fit_Summary$mean_Nsamp_adj

nm_fleet<-data.frame(namesfleet,inputnm,francisnm) %>% reshape2::melt(id.vars='namesfleet')


ggplot(nm_fleet,aes(x=namesfleet,y=value,color=variable,group=variable))+
  geom_point()+geom_line()+labs(x = "",y = "",title = "") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5),legend.position = "top")
#ggsave(file.path(paste0(path_rep,"/fig_time_series.png")), fig1a,  width=8, height=7)



# tablas ----
tb_catch <- dat$dat$catch%>% filter(year>-999) %>% 
            select(c(year,seas,catch)) %>% 
            pivot_wider(
            names_from = "seas", 
            values_from = c("catch"))






indices <- dat$dat$CPUE%>% 
           pivot_wider(
           names_from = "index",  
           values_from = c("obs", "se_log","month"))

nsamp <- dat$dat$agecomp %>%
         filter(fleet >= 2) %>% 
         select(year, fleet, Nsamp) %>% 
         pivot_wider(
           names_from = fleet, 
           values_from = Nsamp) %>% 
         rename_with(~c("year", "nm_2", "nm_3", "nm_5"),
                     .cols = c(year, `2`, `3`, `5`)) %>%
         mutate(nm_4=NA)

combined_df <- left_join(indices, nsamp, by = "year")



params <- output$estimated_non_dev_parameters %>%
           rownames_to_column(var = "Parameter")

params_est <- params %>% 
              select(c(Parameter,Value,Phase,Min,Max,Init,Status,Parm_StDev,Gradient,Afterbound))

# Comparar biomasa del modelo con biomasas campañas 

bt_model<- subset(bt, select = c(year, Value))
bt_model$Value<-as.numeric(bt_model$Value)

# Convertir indices a un dataframe si es necesario
indices <- as.data.frame(indices)

# Unir bt_model e indices por la columna 'year'
dataBT_survey <- merge(bt_model, indices, by = "year", all = TRUE)
dataBT_survey<-dataBT_survey[,1:6]
names(dataBT_survey)<-c("Year","Btotal_SS3","Bobs_PELAGO","Bobs_ECOCADIZ","Bobs_BOCADEVA","Bobs_ECORECLUTAS")

data_long <-dataBT_survey %>%reshape2::melt(id.vars = "Year") 

# Reemplazar NA por un valor predeterminado (por ejemplo, 0)
#data_long$value <- ifelse(is.na(data_long$value), 0, data_long$value)

figSS3_survey<-ggplot(data_long) +
  geom_point(aes(x = Year, y = value, color = variable), size = 1.5) +
  geom_line(data = data_long %>% filter(variable == "Btotal_SS3"),
            aes(x = Year, y = value), color = "red",size=1.2) + # Color se asigna fuera de aes
  scale_y_continuous(labels = scales::comma) + # Para mejorar la visualización de valores grandes
  labs(
    title = "Biomass Comparison Over Time",
    x = "Year",
    y = "Biomass",
    color = "Biomass"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = c(0.25, 0.7), # Cambia la posición de la leyenda dentro del gráfico
    legend.background = element_rect( fill = "transparent",color = "white") # Opcional: fondo y borde de la leyenda
  )
ggsave(file.path(paste0(path_rep,"/fig_biomassSS3_and_surveys.png")), figSS3_survey,  width=6, height=4)
# 
# 
# run_cpue<-SSplotRunstest(output,subplots = "cpue")
# jaba_cpue<-SSplotJABBAres(output,subplots = "cpue")
# run_age<-SSplotRunstest(output,subplots = "age")
# jaba_age<-SSplotJABBAres(output,subplots = "age")

#diagnostico
#Convergencia Likehood RMSE_indices RMSE_tallas Rho ForcastRho

diags<-data.frame(convergency=convergency,
                  Totallike=like$values[1],
                  RMSE_index=jaba_cpue$RMSE.perc[5],
                  RMSE_age=jaba_age$RMSE.perc[5])


timeseries<-  datavb %>% select(c(year,Value,CV,type)) %>% 
pivot_wider(
  names_from = "type",  # Esta columna (index) se convertirá en nombres de columnas
  values_from = c("Value","CV")  # Estas columnas llenarán las nuevas columnas
)
timeseries
# Eliminar columnas donde todos los valores de CV sean 0
timeseries_filtered <- timeseries %>% 
  select(-c(matches("^CV_"),"Value_Bt")) %>% 
  bind_cols(timeseries %>% select(starts_with("CV_")) %>% select_if(~any(. != 0)))

# Reorganizar las columnas para que Value_xx esté al lado de CV_xx
timeseries_final <- timeseries_filtered[, c("year", "Value_SSB", "CV_SSB", 
                                            "Value_Rt", "CV_Rt",
                                            "Value_Ft", "CV_Ft", "Value_Catch")]
write.csv(timeseries_final, paste0(path_rep,"/timeseries.csv"), row.names = FALSE)

#'*=================================================================*
# Flextables ----
## table index by surveys 
indices<-indices %>%
  select(year,obs_5,obs_6,obs_7,obs_8) %>%
  arrange(year) %>%  # Ordenar por la columna 'year'
  mutate(across(c(obs_5,obs_6,obs_7,obs_8), \(x) round(x, 0))) 

# ft1<-indices%>%  # Redondear todas las columnas seleccionadas
#   flextable()  # Crear la flextable
# 
# ft1<-set_header_labels(ft1, 
#                          year="year",
#                          obs_5="PELAGO",
#                          obs_6="ECOCADIZ",
#                          obs_7="BOCADEVA",
#                          obs_8="ECOCADIZ-RECLUTAS")
# 
# ft1 <- add_header_row(ft1, 
#                       values = c("", "Acoustic Biomass (ton) by surveys"),
#                       colwidths = c(1, 4))
# 
# ft1 <- colformat_double(ft1, digits=1, na_str = "")
# ft1 <- colformat_num(ft1,big.mark = "", na_str = "")
# ft1 <- align(ft1,part = "header", align = "center") 
# ft1 <- fontsize(ft1, size = 9, part = "body")
# ft1 <- autofit(ft1)
# ft1

library(flextable)
library(dplyr)

ft1 <- indices %>%
  flextable() %>%
  set_header_labels(
    year = "Year",
    obs_5 = "PELAGO",
    obs_6 = "ECOCADIZ",
    obs_7 = "BOCADEVA",
    obs_8 = "ECOCADIZ-RECLUTAS"
  )

# Encabezado agrupado
ft1 <- add_header_row(
  ft1,
  values = c("", "Acoustic biomass (t) by survey"),
  colwidths = c(1, 4)
)

# Formato numérico y alineación
ft1 <- colformat_num(ft1, big.mark = ",", na_str = "")
ft1 <- align(ft1, part = "header", align = "center")
ft1 <- align(ft1, part = "body", align = "right")

# Fuente y tamaño (corregido)
ft1 <- flextable::font(ft1, fontname = "Times New Roman", part = "all")
ft1 <- fontsize(ft1, size = 8, part = "header")
ft1 <- fontsize(ft1, size = 7, part = "body")
ft1 <- bold(ft1, part = "header")


# Bordes tipo paper
outer_border <- fp_border(color = "black", width = 0.8)
thin_border  <- fp_border(color = "gray70", width = 0.4)

ft1 <- border_remove(ft1)
ft1 <- border_outer(ft1, part = "all", border = outer_border)
ft1 <- border_inner_h(ft1, part = "all", border = thin_border)
ft1 <- border_inner_v(ft1, part = "all", border = thin_border)

# Ajuste compacto
ft1 <- autofit(ft1)
ft1 <- hrule(ft1, rule = "exact")
ft1 <- padding(ft1, part = "all", padding.top = 1, padding.bottom = 1)
ft1 <- height(ft1, part = "body", height = 0.15)
ft1 <- height(ft1, part = "header", height = 0.18)

# Pie de tabla
# ft1 <- set_caption(
#   ft1,
#   caption = "Acoustic biomass (t) indices for the Gulf of Cádiz anchovy stock (ane.27.9a.s) from PELAGO, ECOCADIZ, BOCADEVA, and ECOCADIZ-RECLUTAS surveys."
# )
ft1 <- colformat_num(ft1, big.mark = ",", na_str = "")      # formato general
ft1 <- colformat_num(ft1, j = "year", big.mark = "", na_str = "")  # sin separador en Year

ft1


#'*CV, NM and timing survey*
# ft2<-combined_df %>%
#   select(year,
#          month_5,se_log_5,nm_2,
#          month_6,se_log_6,nm_3,
#          month_7,se_log_7,nm_7,
#          month_8,se_log_8,nm_8) %>%
#   arrange(year)%>%
#   mutate(across(where(is.numeric), ~round(.x, 2))) %>%  # Redondear solo columnas numéricas
#   flextable()

# 
# ft2<-set_header_labels(ft2,
#                        year="year",
#                        seas_2="month",
#                        se_log_2="cv",
#                        nm_2="nm",
#                        seas_3="month",
#                        se_log_3="cv",
#                        nm_3="nm",
#                        seas_4="month",
#                        se_log_4="cv",
#                        nm_4="nm",
#                        seas_5="month",
#                        se_log_5="cv",
#                        nm_5="nm")
# 
# ft2 <- add_header_row(ft2, 
#                       values = c("", "PELAGO","ECOCADIZ","BOCADEVA","ECOCADIZ-RECLUTAS"),
#                       colwidths = c(1,3,3,3,3))
# 
# ft2 <- colformat_double(ft2, digits=1, na_str = "")
# ft2 <- colformat_num(ft2,big.mark = "", na_str = "")
# ft2 <- align(ft2,part = "header", align = "center") 
# ft2 <- autofit(ft2)
# ft2

#'* estimates parameters: tb_params_est*


# ===== TABLA =====
ft3 <- params_est %>%
  flextable() %>%
  
  # Alineación general
  align(align = "center", part = "all") %>%
  
  # Alineación a la izquierda para la primera columna (nombres de parámetros)
  align(j = 1, align = "left", part = "all") %>%
  
  # Ajuste automático del ancho de columnas
  autofit() %>%
  
  # Quitar la negrita del encabezado si no lo quieres tan marcado
  bold(part = "header", bold = TRUE) %>%
  
  # Líneas tipo ICES
  border_remove() %>%
  border_outer(border = fp_border(color = "black", width = 1)) %>%
  border_inner_h(border = fp_border(color = "gray60", width = 0.7)) %>%
  border_inner_v(border = fp_border(color = "gray60", width = 0.7))
ft3

#'*tb_natM*
natmort <- tibble::rownames_to_column(natmort, var = "Parameter")
ft4<-natmort %>% flextable()
 ft4


#'*tb_maturity*
#'
 maturity1<-data.frame(Maturity=c(0,1,1,1))
 # row.names(maturity1)<-"Maturity"
 # maturity1 <- tibble::rownames_to_column(maturity1, var = "Parameter")

ft5 <- t(maturity1) %>% as.data.frame()
names(ft5)<-c("Age_0", "Age_1", "Age_2", "Age_3")
ft5 <- tibble::rownames_to_column(ft5, var = "Parameter")
ft5<-ft5%>%
  flextable()
ft5

#'*diagnostic table*
ft6<-diags%>% 
  flextable()
ft6

#'*index residuals: tb_run_cpue*
ft7<-run_cpue%>%
  flextable()
ft7

#'*aggregate index residuals: tb_jabba_cpue*
ft8<-jaba_cpue %>% flextable()
ft8

#'*age residuals: tb_run_age*
ft9<-run_age%>%
  flextable()
ft9

#'*aggregate age residuals: tb_jabba_age*
ft10<-jaba_age %>% flextable()
ft10

#'*time series*
# ft11<-timeseries_final %>%
#   mutate(across(where(is.numeric), ~round(.x, 2)))%>%
#   setNames(c("Year","SSB\nton", "CV\nSSB", "Recruits", "CV\nRecruits","F age-3", "CV\nF apical", "Input catch")) %>% 
#   flextable()
# ft11 <- colformat_double(ft11, digits=1, na_str = "")
# ft11 <- colformat_num(ft11,big.mark = "", na_str = "")
# ft11 <- align(ft11,part = "header", align = "center") 
# ft11 <- fontsize(ft11, size = 8, part = "body")
# ft11 <- autofit(ft11)
# ft11

library(flextable)
library(officer)

ft11 <- timeseries_final %>%
  mutate(across(where(is.numeric), ~round(.x, 2))) %>%
  setNames(c(
    "Year","SSB", "CV\nSSB", "Recruits", "CV\nRecruits",
    "F age-3", "CV\nF  age-3", "Input catch"
  )) %>% 
  flextable()

# Formato numérico
ft11 <- colformat_double(ft11, digits = 1, na_str = "")
ft11 <- colformat_num(ft11, big.mark = "", na_str = "")

# Alineación
ft11 <- flextable::align(ft11, part = "header", align = "center")
ft11 <- flextable::align(ft11, part = "body", align = "right")

# Fuente y tamaño (estilo ICES)
ft11 <- flextable::font(ft11, fontname = "Times New Roman", part = "all")
ft11 <- flextable::fontsize(ft11, size = 11, part = "header")
ft11 <- flextable::fontsize(ft11, size = 11, part = "body")
ft11 <- flextable::bold(ft11, part = "header")

# Bordes tipo paper
thin_border  <- fp_border(color = "gray70", width = 0.4)
outer_border <- fp_border(color = "black", width = 0.8)

ft11 <- border_remove(ft11)
ft11 <- border_outer(ft11, border = outer_border)
ft11 <- border_inner_h(ft11, border = thin_border)
ft11 <- border_inner_v(ft11, border = thin_border)

# Compactar filas
ft11 <- padding(ft11, part = "all", padding.top =7, padding.bottom = 2)
ft11 <- height(ft11, part = "body",   height = 0.40)
ft11 <- height(ft11, part = "header", height = 0.40)

# Ajuste final
# ft11 <- autofit(ft11)

ft11

save_as_image(ft11, path = paste0(path_rep,"/tb_timeseries.png"))


#'*catches*
# ft12<-tb_catch %>%
#   arrange(year)%>%
#   mutate(across(where(is.numeric), ~round(.x, 0)))%>% 
#   setNames(c("Year","Q1", "Q2", "Q3", "Q4")) %>% 
#   mutate(Total=Q1+Q2+Q3+Q4)%>% 
#   flextable()
# ft12 <- add_header_row(ft12, 
#                       values = c("", "Catches (ton)"),
#                       colwidths = c(1, 5))
# ft12 <- colformat_double(ft12, digits=1, na_str = "")
# ft12 <- colformat_num(ft12,big.mark = "", na_str = "")
# ft12 <- align(ft12,part = "header", align = "center") 
# ft12 <- fontsize(ft12, size = 7, part = "body")
# ft12 <- autofit(ft12)
# ft12


ft12 <- tb_catch %>%
  arrange(year) %>%
  mutate(across(where(is.numeric), ~round(.x, 0))) %>% 
  setNames(c("Year", "Q1", "Q2", "Q3", "Q4")) %>% 
  mutate(Total = Q1 + Q2 + Q3 + Q4) %>%
  flextable()

# Añadir encabezado agrupado
ft12 <- add_header_row(
  ft12, 
  values = c("", "Catches (t)"), 
  colwidths = c(1, 5)
)

# Formato numérico
ft12 <- colformat_num(ft12, big.mark = ",", na_str = "")

# Alineación y formato de texto
ft12 <- align(ft12, align = "center", part = "header")
ft12 <- align(ft12, align = "right", part = "body")

# Fuente y tamaño
ft12 <- fontsize(ft12, size = 8, part = "header")   # títulos
ft12 <- fontsize(ft12, size = 7, part = "body")     # cuerpo
ft12 <- flextable::font(ft12, fontname = "Times New Roman", part = "all")

# Negrita en encabezados
ft12 <- bold(ft12, part = "header")

# Bordes tipo paper
thin_border <- fp_border(color = "gray70", width = 0.4)
outer_border <- fp_border(color = "black", width = 0.8)

ft12 <- border_remove(ft12)
ft12 <- border_outer(ft12, part = "all", border = outer_border)
ft12 <- border_inner_h(ft12, part = "all", border = thin_border)
ft12 <- border_inner_v(ft12, part = "all", border = thin_border)

# 🔹 Reducir altura de filas
ft12 <- height(ft12, height = 0.15, part = "body")     # cuerpo más compacto
ft12 <- height(ft12, height = 0.18, part = "header")   # encabezado ligeramente más alto

# Ajustar ancho automáticamente
ft12 <- autofit(ft12)


# Hacer que la altura sea exacta (no 'auto' ni 'atleast')
ft12 <- hrule(ft12, rule = "exact")

# Reducir padding vertical (muy importante para compactar)
ft12 <- padding(ft12, part = "all", padding.top = 1, padding.bottom = 1)

# Ahora sí: fijar alturas (en pulgadas)
ft12 <- height(ft12, part = "header", height = 0.18)
ft12 <- height(ft12, part = "body",   height = 0.14)
# Formato numérico
ft12 <- colformat_num(ft12, big.mark = ",", na_str = "")      # formato general
ft12 <- colformat_num(ft12, j = "Year", big.mark = "", na_str = "")  # sin separador en Year

ft12



catch_obs<-tb_catch %>%
  arrange(year)%>%
  mutate(across(where(is.numeric), ~round(.x, 0)))%>% 
  setNames(c("Year","Q1", "Q2", "Q3", "Q4")) %>% 
  mutate(Total=Q1+Q2+Q3+Q4) %>% select("Year","Total") %>% mutate(type="Catch_obs")
names(catch_obs) <- c("Year","Catch","Type")

catch_pred<-output$timeseries%>%
  filter(Era != "FORE") %>%
  select("Yr", starts_with("dead(B)")) %>%
  mutate(Total_deadB = `dead(B):_1` + `dead(B):_2` + `dead(B):_3` + `dead(B):_4`) %>%
  select(Yr, Total_deadB) %>%
  group_by(Yr) %>%
  summarise(Sum_Total_deadB = sum(Total_deadB))%>% mutate(type="Catch_pred") %>% filter(Yr > 1988) 
names(catch_pred) <- c("Year","Catch","Type")

Data_catch<-rbind(catch_obs,catch_pred)

catch_obs_pred<-ggplot(Data_catch, aes(x = Year, y = Catch, color = Type, linetype = Type)) +
  geom_point() +
  geom_line() +
  labs(title = "",
       x = "Year",
       y = "Catch (tonnes)",
       color = "",
       linetype = "") +
  theme_minimal()+
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "top",
    legend.background = element_rect( fill = "transparent",color = "white") # Opcional: fondo y borde de la leyenda
  )
ggsave(file.path(paste0(path_rep,"/fig_catch_obs_pred.png")), catch_obs_pred,  width=6, height=4)




##############################################################################
# Table Input data y assumptions ----
##############################################################################

#' ===========================
# 1) TABLA: INPUT DATA
#' ===========================

input_data <- tribble(
  ~Section, ~Description,
  
  "Years and age range", "1989–2025; ages 0–3 (plus group at age-3)",
  
  "Catch", "Total catch biomass by quarters (tonnes) 1989–2025; 
  Catch-at-age 1989-2025 by quarter (proportion)",
  
  "PELAGO 
  spring acoustic survey", 
  "Biomass 1999–2025 (missing: 2000, 2004, 2011, 2012) (tonnes); 
  proportion-at-age 2014–2025",
  
  "ECOCADIZ 
  summer acoustic survey",
  "Biomass 2004–2023 (missing: 2005, 2008, 2011, 2012, 2021, 2022); 
  proportion-at-age 2004–2023",
  
  "BOCADEVA DEPM survey",
  "Total SSB for years: 2005, 2008, 2011, 2014, 2017, 2020, 2023",
  
  "ECOCADIZ-RECLUTAS
  autumn acoustic survey",
  "Recruit biomass 2014–2025 (missing: 2017)",
  
  "Weight-at-age 
  in the catch and stock",
  "Quarterly mean weight-at-age (1989–2025), 
  estimated with mixed-effects model",
  
  "Maturity-at-age", 
  " All individual mature  at age-1 (Knife-edge: age-0=0, age-1+=1)"
)


#'===========================
# FORMATO FLEXTABLE
#' ===========================

ft1_input <- input_data %>%
  flextable() %>%
  set_header_labels(
    Section = "Component",
    Description = "Description"
  )

# Título agrupado
ft1_input <- add_header_row(
  ft1_input,
  values = "Input data",
  colwidths = 2
)

# Formato
ft1_input <- align(ft1_input, part = "header", align = "center")
ft1_input <- align(ft1_input, part = "body", align = "left")

ft1_input <- flextable::font(ft1_input, fontname = "Times New Roman", part = "all")
ft1_input <- fontsize(ft1_input, size = 11, part = "header")
ft1_input <- fontsize(ft1_input, size = 11, part = "body")
ft1_input <- bold(ft1_input, part = "header")

# Bordes
outer_border <- fp_border(color = "black", width = 0.8)
thin_border  <- fp_border(color = "gray70", width = 0.4)

ft1_input <- border_remove(ft1_input)
ft1_input <- border_outer(ft1_input, part = "all", border = outer_border)
ft1_input <- border_inner_h(ft1_input, part = "all", border = thin_border)
ft1_input <- border_inner_v(ft1_input, part = "all", border = thin_border)

# Ajustes finales
ft1_input <- autofit(ft1_input)
ft1_input <- hrule(ft1_input, rule = "exact")
ft1_input <- padding(ft1_input, part = "all", padding.top = 1, padding.bottom = 1)

 # ft1_input <- padding(ft1_input, part = "all", padding.top = 0, padding.bottom = 0)
ft1_input <- height(ft1_input, part = "body", height = 0.40)
ft1_input <- height(ft1_input, part = "header", height = 0.40)

ft1_input
save_as_image(ft1_input, path = paste0(path_rep,"/tb_inputData_desc.png"))

#' ===========================
# 2) TABLA: MODEL STRUCTURE & ASSUMPTIONS
#' ===========================

model_data <- tribble(
  ~Component, ~Description,
  
  "Starting year", "1989",
  "Ending year", "2025",
  
  "Equilibrium catches", 
  "1208 t (Q1), 2033 t (Q2), 683 t (Q3), 223 t (Q4) — assuming the average cath 
  between  1989–1994 for each quarter",
  
  "Number of areas", "1",
  "Number of seasons", "4 (Jan–Mar, Apr–Jun, Jul–Sep, Oct–Dec)",
  "Spawning time", "1st April",
  "Recruitment settlement time", "1st July",
  "Genders", "1",
  "Age bins", "Ages 0–3",
  
  "Natural mortality", "M0=2.97, M1=1.6, M2=2.48, M3=2.48",
  
  "Recruitment model", "Annual recruitments are modelled as lognormal deviations
  from the Beverton-Holt recruitment curve. Equilibrium recruitment (R0) was estimated, 
  while steepness (h) was fixed at 0.8 and sigmaR at 0.33.
  Main recruitment deviations were estimated for the period 1991–2024, while early recruitment 
  deviations were estimated starting from 1962",
  
  "Initial population",
  "N-at-age in the first year are parameters derived from an input initial equilibrium catch,
  equilibrium recruitment and selectivity in the first year and 
  adjusted by recruitment deviations estimated from the data on the early years  of the assessment.",
  
  "Fishery selectivity-at-age", "Logistic, time-invariant",
  "PELAGO selectivity-at-age", "Logistic, time-invariant",
  "ECOCADIZ selectivity-at-age", "Logistic, split periods: 2004–2014 and 2015–2023",
  "BOCADEVA selectivity-at-age", "Age-0=0; Age-1+=1",
  "ECOCADIZ-RECLUTAS selectivity-at-age", "Age-0=1; Age-1+=0",
  
  "Survey catchability", "Linear q parameters for all surveys",
  
  "Likelihood weights", "Equal weight for all components",
  "Data weights", 
  "Catch CV=0.05; survey CVs=0.30; The sample size of age composition data, 
  determined after five iterations of the Francis method."
)

# ===========================
# FLEXTABLE OPTIMIZADO
# ===========================

ft2_input <- flextable(model_data)

# Cabecera
ft2_input <- set_header_labels(
  ft2_input,
  Component = "Component",
  Description = "Description"
)

ft2_input <- add_header_row(
  ft2_input,
  values = "Model structure and assumptions",
  colwidths = 2
)

# Formato general
ft2_input <- flextable::font(ft2_input, fontname = "Times New Roman", part = "all")

# Tamaños más adecuados
ft2_input <- fontsize(ft2_input, size = 11, part = "header")
ft2_input <- fontsize(ft2_input, size = 11,  part = "body")

# Alineación
ft2_input <- align(ft2_input, part = "header", align = "center")
ft2_input <- align(ft2_input, part = "body",   align = "left")

# Bordes ICES
outer_border <- fp_border(color = "black",  width = 1)
thin_border  <- fp_border(color = "gray70", width = 0.4)

ft2_input <- border_remove(ft2_input)
ft2_input <- border_outer(ft2_input, border = outer_border)
ft2_input <- border_inner_h(ft2_input, border = thin_border)
ft2_input <- border_inner_v(ft2_input, border = thin_border)

# Ajuste de ancho de columnas para que el texto fluya mejor
ft2_input <- width(ft2_input, j = "Component",   width = 2.5)
ft2_input <- width(ft2_input, j = "Description", width = 4)


# Compactar altura de filas
ft2_input <- padding(ft2_input, part = "all", padding.top = 4, padding.bottom = 4)
ft2_input <- height(ft2_input, part = "body",   height = 0.25)
ft2_input <- height(ft2_input, part = "header", height = 0.30)

# Autofit final
ft2_input <- autofit(ft2_input)

# Exportación
save_as_image(ft2_input, path = paste0(path_rep,"/tb_assumptions_desc.png"))




##############################################################################
# calculo de TAC ----
##############################################################################

# ====== FUNCIÓN SEGURA ======
safe_percent <- function(x, ...) {
  if (is.na(x)) "NA" else percent(x, ...)
}

# =====================================
# DATOS
# =====================================
last_SSB <- timeseries_final %>%
  filter(year == max(year)) %>%
  pull(Value_SSB)

mean_prev2_SSB <- mean(tail(timeseries_final$Value_SSB, 3)[1:2])

Blim     <- 4721
Bpa      <- 6561   # Itrigger
TACprev  <- 7266   # TAC 2025
discard_rate <- 0

# =====================================
# CÁLCULOS BASE
# =====================================
index_A  <- last_SSB
index_B  <- mean_prev2_SSB
ratio_AB <- index_A / index_B

# =====================================
# 1) INCERTIDUMBRE: CAP ±80%
# =====================================
if (ratio_AB < 0.2) {
  Ay1_uncapped <- 0.2 * TACprev
  uncap_flag <- "-80% cap applied"
  
} else if (ratio_AB > 1.8) {
  Ay1_uncapped <- 1.8 * TACprev
  uncap_flag <- "+80% cap applied"
  
} else {
  Ay1_uncapped <- TACprev * ratio_AB
  uncap_flag <- "No cap applied"
}

# =====================================
# 2) SALVAGUARDA DE BIOMASA (Itrigger = Bpa)
# =====================================
safeguard_factor <- min(1, index_A / Bpa)

if (index_A < Bpa) {
  blim_flag <- "Safeguard applied"
} else {
  blim_flag <- "Not applied"
}

Ay1_final <- Ay1_uncapped * safeguard_factor
catch_advice <- round(Ay1_final, 0)

# Cambio porcentual
change_pct <- catch_advice / TACprev - 1

# =====================================
# TABLA FINAL
# =====================================
advice_tbl <- tibble(
  Component = c(
    "Index A (most recent SSB)",
    "Index B (mean of two previous SSBs)",
    "Index ratio (A/B)",
    "Biomass safeguard",
    "Uncertainty cap",
    "TAC 2025",
    "Discard rate",
    "Catch advice 2026",
    "% advice change"
  ),
  Value = c(
    comma(index_A),
    comma(index_B),
    round(ratio_AB, 2),
    blim_flag,
    uncap_flag,
    comma(TACprev),
    ifelse(discard_rate == 0, "Negligible", as.character(discard_rate)),
    comma(catch_advice),
    safe_percent(change_pct, accuracy = 0.1)
  )
)

save(advice_tbl, file=paste0(path_rep,"/tables_advice.RData"))

# ====== FLEXSABLE (FORMATO ICES) ======
ft_advice <- flextable(advice_tbl)

# Alineación
ft_advice <- align(ft_advice, part = "header", align = "center")
ft_advice <- align(ft_advice, part = "body",   align = "left")

# Fuente y tamaño
ft_advice <- flextable::font(ft_advice, fontname = "Times New Roman", part = "all")
ft_advice <- fontsize(ft_advice, size = 8, part = "header")
ft_advice <- fontsize(ft_advice, size = 7, part = "body")
ft_advice <- bold(ft_advice, part = "header")

# Bordes ICES
thin_border  <- fp_border(color = "gray70", width = 0.4)
outer_border <- fp_border(color = "black",  width = 0.8)

ft_advice <- border_remove(ft_advice)
ft_advice <- border_outer(ft_advice, border = outer_border)
ft_advice <- border_inner_h(ft_advice, border = thin_border)
ft_advice <- border_inner_v(ft_advice, border = thin_border)

# Filas compactas
ft_advice <- padding(ft_advice, part = "all", padding.top = 1, padding.bottom = 1)
ft_advice <- height(ft_advice, part = "body",   height = 0.20)
ft_advice <- height(ft_advice, part = "header", height = 0.20)

ft_advice <- autofit(ft_advice)

ft13 <- ft_advice
ft13


#'*=================================================================*
# save tables
save_as_image(ft1, path = paste0(path_rep,"/tb_index.png"))
#save_as_image(ft2, path = paste0(path_rep,"/tb_cv_nm.png"))
save_as_image(ft3, path = paste0(path_rep,"/tb_params_est.png"))
save_as_image(ft4, path = paste0(path_rep,"/tb_natM.png"))
save_as_image(ft5, path = paste0(path_rep,"/tb_maturity.png"))
save_as_image(ft6, path = paste0(path_rep,"/tb_diagnostic.png"))

save_as_image(ft7, path = paste0(path_rep,"/tb_run_cpue.png"))
save_as_image(ft8, path = paste0(path_rep,"/tb_jabba_cpue.png"))

save_as_image(ft9, path = paste0(path_rep,"/tb_run_age.png"))
save_as_image(ft10, path = paste0(path_rep,"/tb_jabba_age.png"))

save_as_image(ft11, path = paste0(path_rep,"/tb_timeseries.png"))
save_as_image(ft12, path = paste0(path_rep,"/tb_catches.png"))

save_as_image(ft1_input, path = paste0(path_rep,"/tb_inputData_desc.png"))
save_as_image(ft2_input, path = paste0(path_rep,"/tb_assumptions_desc.png"))

save_as_image(ft13, path = paste0(path_rep,"/tb_TAC_1over2.png"))


#'*=================================================================*
# save Rdata tables
save(ft1,ft3,ft4,ft6,ft7,ft8,ft9,ft10, file=paste0(path_rep,"/tables_run.RData"))

save(quarterly_avg,datavb, agg_Value2 ,agg_CV,file=paste0(path_rep,"/report.RData"))

write.taf(list(VarPobl = datavb),dir=path_rep)


 selectivityQ1<-subset(output$ageselex[output$ageselex$Fleet==1 & output$ageselex$Factor=="Asel2" & output$ageselex$Yr %in% c(output$startyr:(output$endyr)),c("Yr","Seas","0","1","2","3") ])
 selectivityQ2<-subset(output$ageselex[output$ageselex$Fleet==2 & output$ageselex$Factor=="Asel2" & output$ageselex$Yr %in% c(output$startyr:(output$endyr)),c("Yr","Seas","0","1","2","3") ])
 selectivityQ3<-subset(output$ageselex[output$ageselex$Fleet==3 & output$ageselex$Factor=="Asel2" & output$ageselex$Yr %in% c(output$startyr:(output$endyr)),c("Yr","Seas","0","1","2","3") ])
 selectivityQ4<-subset(output$ageselex[output$ageselex$Fleet==4 & output$ageselex$Factor=="Asel2" & output$ageselex$Yr %in% c(output$startyr:(output$endyr)),c("Yr","Seas","0","1","2","3") ])
 
 sel_4fleet<-rbind(selectivityQ1,selectivityQ2,selectivityQ3,selectivityQ4)
 