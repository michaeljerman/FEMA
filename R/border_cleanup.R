library(sf)
library(tidyverse)
library(lubridate)
library(data.table)
library(pbapply)


df.tract <- fread("data/big_files/tract_light_detrend.csv",
                   colClasses=c("GEOID10"="character",
                                "STATEFP"="character",
                                 "COUNTYFP"="character")) %>%
    mutate(date=as.Date(date))

df.state <- read.csv("data/state.txt", sep="|",
                     colClasses="character") %>%
    rename(STATEFP = STATE, state=STUSAB) %>%
    select(STATEFP, state)

disasters <- c("Hurricane", "Severe Storm(s)", "Flood",
               "Severe Ice Storm", "Snow", "Earthquake",
               "Coastal Storm")

df.fema <- read.csv("data/DisasterDeclarationsSummaries.csv",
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

## sf.tract <- st_read("~/Downloads/Tract_2010Census_DP1/Tract_2010Census_DP1.shp") %>%
sf.tract <- st_read("data/big_files/Tract_2010Census_DP1.shp") %>%
    mutate(STATEFP = substr(GEOID10, 1, 2),
           COUNTYFP = substr(GEOID10, 3, 5),  
           statecounty = paste0(STATEFP, COUNTYFP)) %>%
    select(STATEFP, COUNTYFP, GEOID10, geometry, statecounty) 


disDates <- unique(df.fema$date) 
disDates <- disDates[disDates > as.Date("2012-04-01") &
                     disDates < as.Date("2018-05-01")]


border_fun <- function(d){
    ## Counties
    d.fema.counties <- df.fema %>%
        ungroup() %>% 
        filter(date == d) %>%
        mutate(statecounty = paste0(STATEFP, COUNTYFP)) %>% 
        select(statecounty)

    d.fema.tracts <- sf.tract %>%
        filter(statecounty %in% d.fema.counties$statecounty) %>%
        mutate(FEMA_tract = 1, border_tract = 0)

    d.fema.gid <- d.fema.tracts$GEOID

    d.int.tract <- st_intersects(d.fema.tracts, sf.tract)

    d.int.tract.ind <- d.int.tract %>%
        unlist() %>%
        unique()
    
    d.int.tract.gid <- sf.tract$GEOID10[d.int.tract.ind]

    d.nofema.gid <- d.int.tract.gid[!(d.int.tract.gid %in% d.fema.gid)]

    d.nofema.tract <- sf.tract %>%
        filter(GEOID10 %in% d.nofema.gid) %>% 
        mutate(FEMA_tract = 0, border_tract = 0)

    d.tracts <- rbind(d.fema.tracts, d.nofema.tract)

    d.border.int <- st_intersects(d.nofema.tract, d.tracts)

    d.border.int.ind <- d.border.int %>%
        unlist() %>%
        unique()

    d.tracts$border_tract[d.border.int.ind] <- 1
    d.out <- d.tracts %>%
        select(GEOID10, FEMA_tract, border_tract) %>%
        mutate(dis_date = as.Date(d))
    return(d.out)
}

df.border.list <- pblapply(disDates, border_fun, cl=8)
sf.border <- do.call(rbind, df.border.list)

df.border <- sf.border %>%
    as.data.frame() %>%
    select(-geometry) 

## st_write(sf.border, dsn = "data/border_tracts", layer="border_tracts",
##          driver="ESRI Shapefile")

fwrite(df.border, "data/border_tracts.csv")


## Merge with light/census data


df.border <- fread("data/border_tracts.csv",
                   colClasses=c("GEOID10"="character")) %>%
    mutate(dis_date = as.Date(dis_date))
   
df.tract <- fread("data/big_files/tract_light_detrend.csv",
                  colClasses=c("GEOID10"="character",
                               "STATEFP"="character",
                               "COUNTYFP"="character")) %>%
    mutate(date = as.Date(date))

dis_dates <- unique(df.border$dis_date)

tau_fun <- function(d){
    df.border.d <- df.border %>%
        filter(dis_date == d) %>%
        left_join(df.tract) %>%
        mutate(tau = (interval(d, date) %/% months(1)))
}

df.list <- pblapply(dis_dates, tau_fun, cl=3)

df <- do.call(rbind, df.list)

fwrite(df, "data/big_files/border_tracts_light.csv")

df1 <- df %>%
    filter(tau <= 13, tau >= -13)

fwrite(df1, "data/big_files/border_tracts_light_filter.csv")

 





