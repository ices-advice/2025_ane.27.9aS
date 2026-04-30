# Script information ------------------------------------------------------

# run TAF analysis for Anchovy in ICES Subdivision 9a South.

#Authors: María José Zúñiga (maria.zuniga@ieo.csic.es) 

# Date: 2024


# Load packages -----------------------------------------------------------

library(icesTAF)
library(rmarkdown)

# clean the TAF directories (all except bootstrap/initial):
#clean()

# Run the TAF analysis ----------------------------------------------------

# run step by step

esc <- "NewYear_v3"



sourceTAF("bootstrap")
sourceTAF("data_01_run")
sourceTAF("model_01_run")
sourceTAF("output_01_run")
sourceTAF("report_01_run")
sourceTAF("report_01_SAG_95")
sourceTAF("report_01_changeAdvice")

sourceTAF("model_02_retro")
sourceTAF("output_02_retro")
sourceTAF("report_02_retro")

sourceTAF("model_05_stf")
sourceTAF("output_05_stf")

render("Zuñiga_et_al_WD_Assessment.Rmd",
       output_file = paste0("report/Zuñiga_et_al_WD_Assessment.pdf"))




#
#sourceAll()


# End of script -----------------------------------------------------------



