# Comparison last year assessment versus benchmark asssessmet

rm(list=ls())
esc <-"NewYear" 


# Comparison 2024 assessment versus assessment benchmark
load(paste0("boot/data/LastYear/output.RData")) 
output_start <-output
output_last <- r4ss::SS_output(dir = paste0(getwd(),"/model/run/",esc),forecast=FALSE)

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

# Mostrar resultados
 print(data)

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
ggsave(file.path(paste0("report/run/",esc,"/fig_comparison_assessment.png")), comp,  width=8, height=7)



