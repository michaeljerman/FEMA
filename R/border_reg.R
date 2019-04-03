library(tidyverse)
library(lfe)
library(data.table)
library(stargazer)
















## Levels

## df1 <- fread("data/big_files/border_tracts_light.csv",
##                             colClasses=c("GEOID10"="character")) %>%
##     filter(tau <= 12 & tau >= -12) %>%
##     mutate(post = as.numeric(tau >= 0))

## df.border <- df1 %>%
##     filter(border_tract == 1, tau<=5 & tau >= -5)

## lm1 <- felm(loglight ~ pct_nonwhite + post + FEMA_tract + pct_nonwhite:post +
##                 pct_nonwhite:FEMA_tract + post:FEMA_tract +
##                 pct_nonwhite:FEMA_tract:post,
##             data = df.border)

## lm2 <- felm(loglight_detrend ~ post + pct_nonwhite:post + 
##                 post:tau:pct_nonwhite:FEMA_tract + FEMA_tract:pct_nonwhite:factor(tau) +
##                 pct_nonwhite:FEMA_tract + post:FEMA_tract | GEOID10,
##             data = df.border)

## stargazer(lm2, type="text", keep="*factor*")
