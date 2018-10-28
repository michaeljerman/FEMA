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

## storms <- c("Severe Storm(s)", "Hurricane", "Severe Ice Storm", "Snow",
##             "Coastal Storm")

## dis_dates <- as.Date(unique(df$date[df$incidentType %in% storms]))

## growth_fun <- function(d){
##     counties <- unique(df$COUNTYFP[df$date == d &
##                                    df$incidentType %in% storms])

##     yplus <- d
##     year(yplus) <- year(yplus) + 1
##     yminus <- d
##     year(yminus) <- year(yminus) - 1
    
##     df.sub <- df %>%
##         filter(date <= yplus  & date >= yminus,
##                COUNTYFP %in% counties) %>%
##         mutate(tau = (interval(d, date) %/% months(1))) %>%
##         group_by(GEOID10) %>%
##         mutate(init_light = light[tau == 0]) %>% 
##         filter(!is.na(init_light) & init_light > 0) %>%
##         mutate(growth = light/init_light,
##                dis_date = d)

##     return(df.sub)
## }

## storm_list <- pblapply(dis_dates, growth_fun, cl=2)

## rm(df)
## gc()

## df.growth <- rbindlist(storm_list)

## rm(storm_list)
## gc()
        
## fwrite(df.growth, "data/big_files/storm_growth.csv")
               
df <- fread("data/big_files/storm_growth.csv")    

           



Df1 <- df %>%
    filter(light>0) %>% 
    mutate(date=as.Date(date), dis_date=as.Date(dis_date),
           tau = (interval(dis_date, date) %/% months(1)),
           llight=log(light),
           llightdens = llight/pop_2010,
           nonwhite = 100-pct_white_nonhisp,
           base_light = ifelse(tau==-1, llight, -9999),
           init_light = ifelse(tau==1, llight, -9999)) %>%
    group_by(GEOID) %>%
    mutate(init_light = max(init_light),
           base_light = max(base_light),
           init_drop = init_light - base_light) %>%
    filter(init_light != -9999, base_light != -9999)


df1m <- df1 %>%
    group_by(GEOID) %>%
    arrange(tau) %>% 
    filter(tau %in% c(1, 2)) %>% 
    mutate(ldiff = llight - lag(llight)) %>% 
    filter(!is.na(ldiff)) 

lm1m <- felm(ldiff ~ nonwhite + init_light + init_drop |
           storm_id,
    data=df1m)
summary(lm1m)

lm1m.2 <- felm(ldiff ~ nonwhite*init_light + nonwhite*init_drop |
           storm_id,
    data=df1m)
summary(lm1m.2)


df2m <- df1 %>%
    group_by(GEOID) %>%
    arrange(tau) %>% 
    filter(tau %in% c(1,3)) %>% 
    mutate(ldiff = llight - lag(llight)) %>% 
    filter(!is.na(ldiff)) 

lm2m <- felm(ldiff ~ nonwhite + init_light + init_drop |
           storm_id,
    data=df2m)
summary(lm2m)


df3m <- df1 %>%
    group_by(GEOID) %>%
    arrange(tau) %>% 
    filter(tau %in% c(1,4)) %>% 
    mutate(ldiff = llight - lag(llight)) %>% 
    filter(!is.na(ldiff)) 

lm3m <- felm(ldiff ~ nonwhite + init_light + init_drop |
           storm_id,
    data=df3m)
summary(lm3m)

df4m <- df1 %>%
    group_by(GEOID) %>%
    arrange(tau) %>% 
    filter(tau %in% c(1,5)) %>% 
    mutate(ldiff = llight - lag(llight)) %>% 
    filter(!is.na(ldiff)) 

lm4m <- felm(ldiff ~ nonwhite + init_light + init_drop |
           storm_id,
    data=df4m)
summary(lm4m)

