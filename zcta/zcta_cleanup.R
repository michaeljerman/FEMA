library(tidyverse)
library(lfe)
library(rgdal)
library(rgeos)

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

df.zcta <- read.csv("data/zcta.csv")
