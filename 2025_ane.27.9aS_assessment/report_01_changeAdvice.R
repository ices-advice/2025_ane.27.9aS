

rm(list=ls())

esc <-  "NewYear_v3"
wd <- getwd()

# Load data ---------------------------------------------------------------

# input data
output<-"output/run/"
run_out<-paste0(output,esc)

# comparación assessment 2024 y 2025 ----
load(paste0("boot/data/LastYear/output.RData")) 
output_last <-output

load(paste0(run_out,"/output.RData"))
output_new<-output



# weights-at-age
wt_lastyear<-output_last$wtatage %>% filter(fleet==1)%>% filter(year>2023&year<2025) %>% mutate(assessment="WGHANSA_2024")
wt_newyear<-output_new$wtatage  %>% filter(fleet==1)%>% filter(year>2023&year<2026) %>% mutate(assessment="WGHANSA_2025")


# Unir datasets
watage_all <- bind_rows(wt_lastyear, wt_newyear)

# Pasar de formato ancho (X0, X1...) a largo (age, weight)
watage_long <- watage_all %>% filter(fleet==1) %>%
  pivot_longer(
    cols = matches("^[0-3]+$"),
    names_to = "age",
    values_to = "weight"
  ) %>%
  mutate(
    age = as.numeric(gsub("X", "", age))
  )


p0<-ggplot(watage_long, aes(x = age, y = weight,
                        color = assessment,linetype  = assessment)) +
  geom_point(size = 0.8) +
  geom_line(size = 0.8) +
  facet_grid(year~ seas, scales = "free_y") +
  labs(
    title = "Weight-at-age (kg)",
    x = "Ages",
    y = "",
    color = "Assessment",
    linetype = "Assessment"
  ) +
  theme_bw() +
  theme(
    strip.background = element_rect(fill = "gray90"),
    text = element_text(size = 12)
  )
p0
ggsave(file.path(paste0("report/run/",esc,"/fig_comparison_weightatage.png")), p0,  width=8, height=4)

# numbers-at-age ----
nt_lastyear<-output_last$natage %>% filter(Era == "TIME",`Beg/Mid` == "B")%>% select(c("Yr","Seas","0","1","2","3"))
nt_newyear<-output_new$natage %>% filter(Era == "TIME",`Beg/Mid` == "B")%>% select(c("Yr","Seas","0","1","2","3"))

nt_24_last<-nt_lastyear %>% filter(Yr>=2024) %>% mutate(assessment="WGHANSA_2024")
nt_24_new<-nt_newyear %>% filter(Yr>=2024)%>% mutate(assessment="WGHANSA_2025")


nt_24 <- bind_rows(nt_24_last, nt_24_new)

nt_24_long <- nt_24 %>% 
  pivot_longer(
    cols = matches("^[0-3]+$"),   # todas las columnas que son edades
    names_to = "age",
    values_to = "value"
  ) %>%
  mutate(age = as.numeric(age))


p1<-ggplot(nt_24_long, aes(x = age, y = value, color = assessment,linetype  = assessment)) +
  geom_line(size = 1) +
  geom_point() +
  facet_grid(Yr~ Seas) +
  labs(
    title = "Number-at-age",
    x = "Age",
    y = ""
  ) +
  theme_bw()+
  theme(
    strip.background = element_rect(fill = "gray90"),
    text = element_text(size = 12)
  )
p1
ggsave(file.path(paste0("report/run/",esc,"/fig_comparison_numberatage.png")), p1,  width=8, height=4)

# biomass-at-age ----
bt_lastyear<-output_last$batage%>% filter(Era == "TIME",`Beg/Mid` == "B") %>% select(c("Yr","Seas","0","1","2","3"))
bt_newyear<-output_new$batage%>% filter(Era == "TIME",`Beg/Mid` == "B") %>% select(c("Yr","Seas","0","1","2","3"))

bt_24_last<-bt_lastyear %>% filter(Yr>2023) %>% mutate(assessment="WGHANSA_2024")
bt_24_new<-bt_newyear %>% filter(Yr>2023)%>% mutate(assessment="WGHANSA_2025")

bt_24 <- bind_rows(bt_24_last, bt_24_new)

bt_24_long <- bt_24 %>% 
  pivot_longer(
    cols = matches("^[0-3]+$"),   # todas las columnas que son edades
    names_to = "age",
    values_to = "value"
  ) %>%
  mutate(age = as.numeric(age))


p2<-ggplot(bt_24_long, aes(x = age, y = value, color = assessment,linetype  = assessment)) +
  geom_line(size = 1) +
  geom_point() +
  facet_grid(Yr~ Seas) +
  labs(
    title = "Biomass-at-age (t)",
    x = "Ages",
    y = ""
  ) +
  theme_bw()+
  theme(
    strip.background = element_rect(fill = "gray90"),
    text = element_text(size = 12)
  )
p2
ggsave(file.path(paste0("report/run/",esc,"/fig_comparison_biomassatage.png")), p2,  width=8, height=4)

# selectivity ----
sel_lastyear<-subset(output_last$ageselex[output_last$ageselex$Factor=="Asel2" & output_last$ageselex$Yr %in% c(output_last$startyr:(output_last$endyr)),c("Yr","Fleet","Seas","0","1","2","3") ])
sel_newyear<-subset(output_new$ageselex[output_new$ageselex$Factor=="Asel2" & output_new$ageselex$Yr %in% c(output_new$startyr:(output_new$endyr)),c("Yr","Fleet","Seas","0","1","2","3") ])

sel_24_last<-sel_lastyear%>% reshape::melt(id.vars=c('Yr','Fleet','Seas'))%>% filter(Fleet<=4&Yr>2023)%>% mutate(assessment="WGHANSA_2024")
sel_24_new  <- sel_newyear  %>%  reshape::melt(id.vars=c('Yr','Fleet','Seas'))%>% filter(Fleet<=4&Yr>2023)%>% mutate(assessment="WGHANSA_2025")

sel_24 <- bind_rows(sel_24_last, sel_24_new)


p3<-sel_24 %>%
  ggplot(aes(x = as.numeric(variable), y = value, group = assessment,color = assessment,linetype = assessment)) +
  geom_point() + 
  geom_line() +
  facet_grid(Yr~Fleet) +
  labs(x = "Ages", y = "Selectivity") +
  scale_x_continuous(breaks = c(1, 2, 3, 4, 5),  # Adjust breaks as needed
                     labels = c("0", "1", "2", "3", "4")) +  # Custom labels
  theme(panel.background = element_rect(fill = "gray80")) +
  theme(panel.grid = element_line(color = NA)) +
  ggtitle('Selectivity-at-age') +
  theme(plot.title = element_text(size = 9),
        axis.title = element_text(size = 6),
        axis.text = element_text(size = 6),
        strip.text = element_text(size = 6),
        panel.background = element_rect(colour = "gray", fill = "gray99"),
        strip.background = element_rect(colour = "gray", fill = "gray99"),
        legend.title = element_text(size = 6, face = "bold"), 
        legend.text = element_text(size = 6)) + 
  theme(legend.position = 'right')
p3
ggsave(file.path(paste0("report/run/",esc,"/fig_comparison_selectivityatage.png")), p3,  width=8, height=4)


# Catchability ----

Calc_Q_last<-output_last$cpue %>% select(c("Yr","Fleet_name","Vuln_bio","Obs","Exp","Calc_Q")) %>%
  mutate(Fleet_name=fct_reorder(Fleet_name,Calc_Q))%>% mutate(assessment="WGHANSA_2024")

Calc_Q_new<-output_new$cpue %>% select(c("Yr","Fleet_name","Vuln_bio","Obs","Exp","Calc_Q")) %>%
  mutate(Fleet_name=fct_reorder(Fleet_name,Calc_Q))%>% mutate(assessment="WGHANSA_2025")

Calc_Q_24 <- bind_rows(Calc_Q_last, Calc_Q_new)


fig_q<-Calc_Q_24 %>% ggplot(aes(x=Fleet_name,y=Calc_Q,color = assessment,shape=assessment))+
  geom_point(size=1.5)+
  labs(x="Surveys",y="Catchability",title="")+
  theme_bw()+
  theme(plot.title=element_text(hjust=0.5),legend.position="right")
fig_q
ggsave(file.path(paste0("report/run/",esc,"/fig_comparison_catchability.png")), fig_q,  width=6, height=3)




# comparison 2024 vs 2025 weight-at-age
data_newyear<-"boot/initial/data/update2025"
watageSS_25_2<- read.csv(paste0(data_newyear,"/watage_2025_v2.csv"))
watageSS_25<- read.csv(paste0(data_newyear,"/watage_2025.csv"))
watageSS_24<- read.csv(paste0(data_newyear,"/watage_2024.csv"))



library(tidyverse)

# Añadir columna que identifique el modelo
# watageSS_25_2$model <- "SS25_v2"
watageSS_25$model <- "SS25"
watageSS_24$model <- "SS24"

# Unir datasets
watage_all <- bind_rows(watageSS_24, watageSS_25)

# Pasar de formato ancho (X0, X1...) a largo (age, weight)
watage_long <- watage_all %>% filter(fleet==1) %>%
  pivot_longer(
    cols = starts_with("X"),
    names_to = "age",
    values_to = "weight"
  ) %>%
  mutate(
    age = as.numeric(gsub("X", "", age))
  )

# Plot: weight-at-age por trimestre
ggplot(watage_long, aes(x = year, y = weight,
                        color = model,linetype = model)) +
  geom_point(size = 0.8) +
  geom_line(size = 0.8) +
  facet_grid(age~ seas, scales = "free_y") +
  labs(
    title = "Comparison Weight-at-Age  (SS_24 vs SS_25)",
    x = "Year",
    y = "Weight",
    color = "Assessment",
    linetype = "Assessment"
  ) +
  theme_bw() +
  theme(
    strip.background = element_rect(fill = "gray90"),
    text = element_text(size = 12)
  )

# Añadir columna que identifique el modelo
watageSS_25_2$model <- "SS25_v2"
watageSS_25$model <- "SS25"

# Unir datasets
watage_all <- bind_rows(watageSS_25, watageSS_25_2)

# Pasar de formato ancho (X0, X1...) a largo (age, weight)
watage_long <- watage_all %>% filter(fleet==1) %>%
  pivot_longer(
    cols = starts_with("X"),
    names_to = "age",
    values_to = "weight"
  ) %>%
  mutate(
    age = as.numeric(gsub("X", "", age))
  )

# Plot: weight-at-age por trimestre
ggplot(watage_long, aes(x = year, y = weight,
                        color = model,linetype = model)) +
  geom_point(size = 0.8) +
  geom_line(size = 0.8) +
  facet_grid(age~ seas, scales = "free_y") +
  labs(
    title = "Comparison Weight-at-Age  (SS_25 vs SS_25_2)",
    x = "Year",
    y = "Weight",
    color = "Assessment",
    linetype = "Assessment"
  ) +
  theme_bw() +
  theme(
    strip.background = element_rect(fill = "gray90"),
    text = element_text(size = 12)
  )



# Comparison 2024 assessment versus assessment benchmark

output_start <-output_last 
output_last <- output_new

stdreptlist_start<-data.frame(output_start$derived_quants[, 1:3]) %>%
  select(Label, Value, StdDev) %>%
  filter(grepl("^(SSB|F|R)", Label)) %>%
  filter(!grepl("_\\p{L}", Label, perl = TRUE)) %>%
  mutate(
    Year = as.numeric(sub(".*_(\\d+)", "\\1", Label)),
    Var = sub("_(.*)", "", Label)
  ) %>%
  filter(Year < 2025) %>%
  select(Var, Year, Value, StdDev) %>% mutate(asse="2024")


stdreptlist_last <- data.frame(output_last$derived_quants[, 1:3]) %>%
  select(Label, Value, StdDev) %>%
  filter(grepl("^(SSB|F|R)", Label)) %>%
  filter(!grepl("_\\p{L}", Label, perl = TRUE)) %>%
  mutate(
    Year = as.numeric(sub(".*_(\\d+)", "\\1", Label)),
    Var = sub("_(.*)", "", Label)
  ) %>%
  filter(Year < 2026) %>%
  select(Var, Year, Value, StdDev) %>% mutate(asse="2025")

stdreptlist_combined <- bind_rows(stdreptlist_start, stdreptlist_last )
# 
# diff<-stdreptlist_last$Value/stdreptlist_start$Value
# Percent_Change <- stdreptlist_last %>% mutate(Diff=1-diff)

Percent_Change <- stdreptlist_start %>% 
  inner_join(stdreptlist_last, by = c("Var","Year"), suffix = c("_start","_last")) %>%
  mutate(
    Diff = (Value_start - Value_last) / Value_start * 100   # cambio porcentual
  )
df_2024 <- Percent_Change  %>% 
  filter(Year == 2024, Var %in% c("SSB", "Recr", "F")) %>% 
  mutate(Percent_Change = Diff)

# Write .RData ----
save(df_2024,
     file=paste0("report/run/",esc,"/Comparison.RData"))



comp<-ggplot(stdreptlist_combined, aes(x = Year, y = Value, color = asse, fill = asse)) +
  geom_line() +  # Línea para los valores
  geom_ribbon(aes(ymin = Value - StdDev, ymax = Value + StdDev), alpha = 0.2,color = NA) +  # Ribbon para StdDev
  facet_wrap(~ Var,ncol=1, scales = "free_y") +  # Facetas por variable (Var)
  labs(
    title = "",
    x = "Year",
    y = "Value",
    color = "Assessment",
    fill = "Assessment"
  ) +
  theme_bw() +
  theme(
    legend.position = "right",  # Leyenda en la parte inferior
    plot.title = element_text(hjust = 0.5),  # Título centrado
  )
comp
ggsave(file.path(paste0("report/run/",esc,"/fig_comparison_assessment.png")), comp,  width=8, height=7)





#===================================================================
# comparación proyección ----
#===================================================================
# 
# out <- r4ss::SS_output(dir = paste0("~/MJZ/ASSESSMENT/2025_ane.27.9aS_assessment/model/stf/SR_Blim_other/NewYear_v4/FMult20.85"),forecast=T)
# c<-subset(out$catage,Yr==2026)[,c("0","1","2","3")]*subset(out$wtatage,fleet %in% c(1,2,3,4)&year==2026)[,c("0","1","2","3")]
# sum(c)
# out$exploitation %>% filter(Yr==2026)
# 

