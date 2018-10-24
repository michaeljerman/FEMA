library(tidyverse)
library(lfe)
library(lubridate)

df <- read.csv("data/lights_fema_census.csv")

df1 <- df %>%
    filter(light>0) %>% 
    mutate(date=as.Date(date), dis_date=as.Date(dis_date),
    tau = (interval(dis_date, date) %/% months(1)),
    tau_trunc = ifelse(tau > -10 & tau < 10, tau, 0),
    llight=log(light),
    llightdens = llight/pop_2010,
    month = month(date),
    year = year(date),
    nonwhite = 100-pct_white_nonhisp,
    nonwhite2 = nonwhite^2) 


lm1 <- felm(llight ~ FEMA_county:as.numeric(tau==0):nonwhite +
                FEMA_county:as.numeric(tau==1):nonwhite +
                FEMA_county:as.numeric(tau==2):nonwhite +
                FEMA_county:as.numeric(tau==3):nonwhite +
                as.numeric(tau==0):nonwhite +                
                as.numeric(tau==1):nonwhite +
                as.numeric(tau==2):nonwhite +
                as.numeric(tau==3):nonwhite |
                factor(year):factor(dis_date) + factor(dis_date):factor(month) + fips,
    data=df1)


