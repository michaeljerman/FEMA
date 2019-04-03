library(tidyverse)
library(data.table)
library(pbapply)
library(lubridate)


df1 <- fread("data/big_files/border_tracts_light.csv",
                            colClasses=c("GEOID10"="character")) %>%
    mutate(tau = interval(date, dis_date) %/% months(1)) %>%
    select(-date, -month, -t, -light, -loglight) %>%
    filter(tau <= 13, tau >= -1) %>%
    spread(tau, loglight_detrend, NA)

fwrite(df1, "data/border_growth.csv")
