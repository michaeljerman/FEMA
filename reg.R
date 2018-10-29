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

storms <- c("Hurricane", "Coastal Storm")
df <- fread("data/big_files/storm_growth.csv",
            colClasses=c("GEOID10"="character",
                         "COUNTYFP"="character",
                         "STATEFP"="character")) %>%
    filter(light > 0 & incidentType%in%storms) %>% 
    mutate(pct_black = (pop_black/pop)*100,
           pct_hisp = (pop_hispanic/pop)*100,
           county_dis_id = factor(paste0(date, STATEFP, COUNTYFP)),
           llight = log(light)) 

gc()

lm1 <- felm(llight ~ factor(tau):pct_black + factor(tau):pct_hisp |
          factor(tau):county_dis_id + factor(GEOID10), 
           data=df)
summary(lm1)
    
plot(c(-12:-4,-2:12), coefficients(lm1)[25:48], type="l")
