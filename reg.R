library(tidyverse)
library(lfe)
library(lubridate)
library(pbapply)
library(data.table)


## df <- fread("data/big_files/viirs_tract_fema.csv",
##                colClasses=c("GEOID10"="character",
##                             "STATEFP" = "character",
##                             "COUNTYFP" = "character")) %>% 
##     mutate(date = as.Date(date))

## storms <- c("Hurricane")

## dis_dates <- as.Date(unique(df$date[df$incidentType %in% storms]))

## tau_fun <- function(d){

##     counties <- unique(df$COUNTYFP[df$date == d &
##                                    df$incidentType %in% storms])

##     df.sub <- df %>%
##         filter(COUNTYFP %in% counties) %>%
##         mutate(tau = (interval(d, date) %/% months(1))) %>%
##         filter(tau >= -5 & tau <= 5) %>%
##         mutate(county_storm = as.factor(paste0(d, COUNTYFP)),
##                tract_storm = as.factor(paste0(d, GEOID10)),
##                disaster = as.factor(d)) %>%
##         filter(tau >= -5 & tau <= 5)

##     ## print(system("free -mh"))
   
##     return(df.sub)
## }

## storm_list <- pblapply(dis_dates, tau_fun, cl=2)

## df.tau <- rbindlist(storm_list) %>%
##     filter(light > 0) %>% 
##     mutate(nonwhite_pct = (1-pop_white_nonhisp/pop)*100,
##            post_storm = ifelse(tau > 0, 1, 0),
##            loglight = log(light))

## fwrite(df.tau, "data/big_files/hurricane_tau.csv")

df.tau <- fread("data/big_files/hurricane_tau.csv")

lm1 <- felm(log(light) ~ nonwhite_pct + post_storm + post_storm:nonwhite_pct |
                         0 | 0 | COUNTYFP,
            data=df.tau)
summary(lm1)

lm2 <- felm(log(light) ~ nonwhite_pct + post_storm + post_storm:nonwhite_pct +
                I(100*pop_male/pop) + I(100*over_18/pop) + I(100*over_65/pop) +
                median_age + I(100*female_households/households) + I(household_size) +
                I(100*rented_units/housing_units) + I(pop/ALAND10) +
                I(nonwhite_pct*100*pop_male/pop) + I(nonwhite_pct*100*over_18/pop) +
                I(nonwhite_pct*100*over_65/pop) + nonwhite_pct:median_age +
                I(nonwhite_pct*100*female_households/households) +
                nonwhite_pct:household_size +
                I(nonwhite_pct*100*rented_units/housing_units) +
                I(nonwhite_pct*pop/ALAND10) |
                0 | 0 | county_storm,
            data=df.tau)
summary(lm2)

lm2 <- felm(log(light) ~ nonwhite_pct + post_storm + post_storm:nonwhite_pct +
                I(100*pop_male/pop) + I(100*over_18/pop) + I(100*over_65/pop) +
                median_age + I(100*female_households/households) + I(household_size) +
                I(100*rented_units/housing_units) + I(pop/ALAND10) |
                0 | 0 | county_storm,
            data=df.tau)
summary(lm2)

lm3 <- felm(log(light) ~ nonwhite_pct + post_storm + post_storm:nonwhite_pct +
                I(100*pop_male/pop) + I(100*over_18/pop) + I(100*over_65/pop) +
                median_age + I(100*female_households/households) + I(household_size) +
                I(100*rented_units/housing_units) + I(pop/ALAND10) +
                I(nonwhite_pct*100*pop_male/pop) + I(nonwhite_pct*100*over_18/pop) +
                I(nonwhite_pct*100*over_65/pop) + nonwhite_pct:median_age +
                I(nonwhite_pct*100*female_households/households) +
                nonwhite_pct:household_size +
                I(nonwhite_pct*100*rented_units/housing_units) +
                I(nonwhite_pct*pop/ALAND10) |
                0 | 0 | county_storm,
            data=df.tau)
summary(lm3)

lm4 <- felm(log(light) ~ nonwhite_pct + post_storm:nonwhite_pct +
                I(100*pop_male/pop) + I(100*over_18/pop) + I(100*over_65/pop) +
                median_age + I(100*female_households/households) + I(household_size) +
                I(100*rented_units/housing_units) + I(pop/ALAND10) +
                I(nonwhite_pct*100*pop_male/pop) + I(nonwhite_pct*100*over_18/pop) +
                I(nonwhite_pct*100*over_65/pop) + nonwhite_pct:median_age +
                I(nonwhite_pct*100*female_households/households) +
                nonwhite_pct:household_size +
                I(nonwhite_pct*100*rented_units/housing_units) +
                I(nonwhite_pct*pop/ALAND10) |
                factor(tau):factor(county_storm) | 0 | county_storm,
            data=df.tau)
summary(lm4)

lm5 <- felm(log(light) ~ I(post_storm*nonwhite_pct/100) |
                factor(tau):factor(county_storm) + tract_storm | 0 | county_storm,
            data=df.tau)
summary(lm5)

lm6 <- felm(log(light) ~ I(post_storm*pop_black/pop) +
                I(post_storm*pop_hispanic/pop) +
                I(post_storm*pop_asian/pop) +
                I(post_storm*pop_native/pop) |                   
                factor(tau):factor(county_storm) + tract_storm | 0 | county_storm,
            data=df.tau)
summary(lm6)


## ## fwrite(df.growth, "data/big_files/storm_growth.csv")

## storms <- c("Hurricane", "Coastal Storm")
## df <- fread("data/big_files/storm_growth.csv",
##             colClasses=c("GEOID10"="character",
##                          "COUNTYFP"="character",
##                          "STATEFP"="character")) %>%
##     filter(light > 0 & incidentType%in%storms) %>% 
##     mutate(pct_black = (pop_black/pop)*100,
##            pct_hisp = (pop_hispanic/pop)*100,
##            county_dis_id = factor(paste0(date, STATEFP, COUNTYFP)),
##            llight = log(light)) 

## gc()

## lm1 <- felm(llight ~ factor(tau):pct_black + factor(tau):pct_hisp |
##           factor(tau):county_dis_id + factor(GEOID10), 
##            data=df)
## summary(lm1)
    
## plot(c(-12:-4,-2:12), coefficients(lm1)[25:48], type="l")
