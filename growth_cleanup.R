library(tidyverse)
library(data.table)
library(pbapply)
library(lubridate)

df.state <- read.csv("data/state.txt", sep="|",
                     colClasses="character") %>%
    rename(STATEFP = STATE, state=STUSAB) %>%
    select(STATEFP, state)

disasters <- c("Hurricane", "Severe Storm(s)", "Flood",
               "Severe Ice Storm", "Snow", "Earthquake",
               "Volcano", "Coastal Storm")

df.fema <- fread("data/DisasterDeclarationsSummaries.csv",
                    colClasses=c("state"="character")) %>%
    filter(!is.na(placeCode), incidentType %in% disasters) %>%
    filter(substr(as.character(placeCode), 1,2)=="99") %>%
    mutate(COUNTYFP = substr(as.character(placeCode), 3,5),
           date = as.Date(paste0(substr(incidentBeginDate, 1, 7),
                                     "-01"), "%Y-%m-%d")) %>%
    left_join(df.state) %>%
    group_by(STATEFP, COUNTYFP, date) %>%
    summarize(disasterType = disasterType[1],
              incidentType = incidentType[1],
              title = title[1]) 

df.tract <- fread("data/big_files/tract_light_detrend.csv",
                  colClasses=c("GEOID10"="character",
                               "STATEFP"="character",
                               "COUNTYFP"="character")) %>%
    mutate(date = as.Date(date))

df.light <- df.tract %>%
    select(loglight_detrend, date, COUNTYFP, STATEFP, GEOID10)

df.census <- df.tract %>%
    select(-light, -loglight, -loglight_detrend, -date, -t, -month,
           -STATEFP, -COUNTYFP) %>% 
    group_by(GEOID10) %>%
    summarize_all(funs(mean))

dis_dates <- unique(df.fema$date)
dis_dates <- dis_dates[dis_dates > as.Date("2012-04-01") &
                       dis_dates < as.Date("2018-05-01")]


df.list <- pblapply(dis_dates, function(d){
df.fema.d <- df.fema %>%
    filter(date==d) %>%
    select(-date) %>% 
    left_join(df.light) %>%
    mutate(tau = (interval(d, date) %/% months(1))) %>%
    select(-date) %>% 
    filter(tau <= 13, tau>=-1) %>%
    spread(tau, loglight_detrend, NA) %>% 
    left_join(df.census)
}, cl=3)
df <- do.call(rbind, df.list)

fwrite(df, "data/growth.csv")
