library(tidyverse)
library(data.table)

df <- fread("data/big_files/border_tracts_light_filter.csv",
            colClasses=c("GEOID10"="character"))

df1 <- df %>%
    filter(tau >= -1, tau <= 12) %>%
    select(-month, -t, -date, -light, -loglight) %>%
    spread(tau, loglight_detrend, NA) 

fwrite(df1, "data/detrend_growth.csv")

df2 <- df %>%
    filter(tau >= -1, tau <= 12) %>%
    select(-month, -t, -date, -light, -loglight_detrend) %>%
    spread(tau, loglight, NA) 

fwrite(df2, "data/loglight_growth.csv")


