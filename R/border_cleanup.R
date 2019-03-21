library(tidyverse)
library(lubridate)
library(data.table)
library(sf)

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
               "Volcano", "Coastal Storm")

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

sf.tract <- st_read("~/Downloads/Tract_2010Census_DP1/Tract_2010Census_DP1.shp") %>% dplyr::select(GEOID10, geometry)

sf.county <- st_read("shapefiles/cb_2017_us_county_500k.shp")

disDates <- unique(df.fema$date) 
disDates <- disDates[disDates > as.Date("2012-04-01") &
                     disDates < as.Date("2018-05-01")]


d <- disDates[1]

d.counties <- df.fema %>%
    filter(date == d) %>%
    select(STATEFP, COUNTYFP)

d.tract <- df.tract %>%
    filter(STATEFP %in% d.counties$STATEFP,
           COUNTYFP %in% d.counties$COUNTYFP) %>%
    select(GEOID10) %>%
    unique()

d.tract.sf <- sf.tract %>%
    filter(GEOID10 %in% d.tract$GEOID10)

