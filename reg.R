library(tidyverse)
library(lfe)
library(lubridate)
library(pbapply)
library(data.table)


df <- fread("data/big_files/viirs_tract_fema.csv",
               colClasses=c("GEOID10"="character",
                            "STATEFP" = "character",
                            "COUNTYFP" = "character")) 

g.samp <- sample(unique(df$GEOID10), 1000)

df1 <- df %>%
    filter(GEOID10 %in% g.samp, light > 0) %>%
    mutate(dis = !is.na(incidentType),
           date = as.Date(date)) %>% 
    group_by(GEOID10) %>%
    mutate(dis_tract = max(dis)) %>%
    ungroup() %>%
    filter(dis_tract == 1) %>%
    group_by(GEOID10) %>% 
    mutate(dis_date = max(date[dis == T]),
           month = as.factor(month(date)),
           year = as.factor(year(date)),
           tau = (interval(dis_date, date) %/% months(1)),
           post5 = ifelse(tau >= 1 & tau <= 5, 1, 0),
           post10 = ifelse(tau >= 1 & tau <= 10, 1, 0),
           taum1 = as.factor(ifelse(tau==-1, 1, 0)),
           tau0 = as.factor(ifelse(tau==0, 1, 0)),
           tau1 = as.factor(ifelse(tau==1, 1, 0)),
           tau2 = as.factor(ifelse(tau==2, 1, 0)),
           tau3 = as.factor(ifelse(tau==3, 1, 0)),
           tau4 = as.factor(ifelse(tau==4, 1, 0)),
           tau5 = as.factor(ifelse(tau==5, 1, 0))) %>%
    ungroup() %>%
    mutate(pct_nonwhite = (1-pop_white_nonhisp/pop),
           pct_black = (pop_black/pop),
           pct_hisp = (pop_hispanic/pop),
           pct_adult = (over_18/pop),
           pct_retired = (over_65/pop),
           pct_male = (pop_male/pop),
           pct_rental = (rented_units/housing_units),
           pct_femaleHouse = (female_households/households),
           loglight = log(light),
           loglightpercap = log(light/pop),
           logdens = log(pop/ALAND10),
           nonwhite_p50 = ifelse(pct_nonwhite > 0.31, 1, 0),
           nonwhite_p75 = ifelse(pct_nonwhite > 0.66, 1, 0),
           nonwhite_p25 = ifelse(pct_nonwhite > 0.13, 1, 0))

lm1 <- felm(loglight ~ nonwhite_p50 + post5 + post5:nonwhite_p50 |
                         0 | 0 | GEOID10, data=df1)
summary(lm1)

lm2 <- felm(loglight ~  post5 + post5:nonwhite_tract |
                         factor(GEOID10) | 0 | GEOID10, data=df1)
summary(lm2)

lm3 <- felm(loglight ~  post5 + post5:nonwhite_tract |
                         factor(GEOID10):month | 0 | GEOID10, data=df1)
summary(lm3)

lm4 <- felm(loglight ~  post5 + post5:nonwhite_tract |
                         factor(GEOID10):factor(month) + factor(COUNTYFP):factor(year) | 0 | GEOID10 + date, data=df1)
summary(lm4)

lm5 <- felm(loglight ~  post5 + post5:pct_nonwhite |
                         factor(GEOID10):factor(month) + factor(COUNTYFP):factor(year) | 0 | GEOID10 + date, data=df1)
summary(lm5)

lm6 <- felm(loglight ~  post5 + post5:pct_nonwhite + I(post5*pct_nonwhite^2) +
                I(post5*pct_nonwhite^3) + I(post5*pct_nonwhite^4) | 
                         factor(GEOID10):factor(month) + factor(COUNTYFP):factor(year) | 0 | GEOID10 + date, data=df1)
summary(lm6)


lm7 <- felm(loglight ~ post5 + post5:pct_nonwhite + post5:median_age + post5:household_size + post5:ALAND10 + post5:pct_adult + post5:pct_retired + post5:pct_male + post5:pct_rental + post5:pct_femaleHouse |
                factor(GEOID10):factor(month) + factor(COUNTYFP):factor(year) | 0 | GEOID10 + date, data=df1)
summary(lm7)

lm8 <- felm(loglight ~  taum1 + tau0 + tau1 + tau2 + tau3 + tau4 + tau5 +
                taum1:nonwhite_p50 + tau0:nonwhite_p50 + tau1:nonwhite_p50 + tau2:nonwhite_p50 + tau3:nonwhite_p50 + tau4:nonwhite_p50 + tau5:nonwhite_p50  |
                         factor(GEOID10):factor(month) + factor(COUNTYFP):factor(year) | 0 | GEOID10 + date, data=df1)
summary(lm4)
