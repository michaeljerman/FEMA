library(data.table)
library(tidyverse)

df <- fread("data/viirs_tract_fema.csv")

disasters <- c("Hurricane", "Severe Storm(s)", "Flood",
               "Severe Ice Storm", "Snow", "Earthquake",
               "Volcano", "Coastal Storm")

