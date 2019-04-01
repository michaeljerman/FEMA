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

sf.tract <- st_read("~/Downloads/Tract_2010Census_DP1/Tract_2010Census_DP1.shp") %>%
    mutate(STATEFP = substr(GEOID10, 1, 2),
           COUNTYFP = substr(GEOID10, 3, 5),  
           statecounty = paste0(STATEFP, COUNTYFP)) 

sf.county <- st_read("shapefiles/cb_2017_us_county_500k.shp") %>%
    mutate(statecounty = paste0(STATEFP, COUNTYFP)) 

disDates <- unique(df.fema$date) 
disDates <- disDates[disDates > as.Date("2012-04-01") &
                     disDates < as.Date("2018-05-01")]



d <- disDates[51]

border_fun <- function(d){
    ## Counties
    d.fema.counties <- df.fema %>%
        ungroup() %>% 
        filter(date == d) %>%
        mutate(statecounty = paste0(STATEFP, COUNTYFP)) %>% 
        select(statecounty) 

    d.fema.counties.sf <- sf.county %>%
        filter(statecounty %in% d.fema.counties$statecounty)

    d.int.counties <- st_intersects(d.fema.counties.sf, sf.county) %>% 
        unlist() %>%
        unique()

    d.int.statecounty <- sf.county$statecounty[d.int.counties]

    d.border.counties <- d.int.statecounty[!(d.int.statecounty %in% d.fema.counties$statecounty)]

    d.counties.border <- sf.county %>%
        filter(statecounty %in% d.border.counties) %>%
        mutate(FEMA_county = 0, border_county = 1)

    d.int.counties.fema <- st_intersects(d.counties.border, d.fema.counties.sf) %>%
        unlist() %>%
        unique()

    d.int.fema.statecounty <- d.fema.counties.sf$statecounty[d.int.counties.fema]

    d.counties.border.fema <- sf.county %>%
        filter(statecounty %in% d.int.fema.statecounty) %>% 
        mutate(FEMA_county = 1, border_county = 1)

    d.counties.border.all <- rbind(d.counties.border.fema, d.counties.border)

    ## Tracts
    d.tract.border.counties <- sf.tract %>%
        filter(statecounty %in% d.counties.border.all$statecounty) %>%
        mutate(border_county = 1,
               FEMA_county = ifelse(statecounty %in% d.int.fema.statecounty, 1, 0))

    d.tract.fema.counties <- d.tract.border.counties %>%
        filter(FEMA_county == 1)

    d.tract.nofema.counties <- d.tract.border.counties %>%
        filter(FEMA_county == 0)

    d.int.tracts <- st_intersects(d.tract.fema.counties, d.tract.nofema.counties) %>%
        unlist() %>%
        unique()

    d.int.geoid.nofema <- d.tract.nofema.counties$GEOID10[d.int.tracts]

    d.tracts.border.nofema <- d.tract.nofema.counties %>%
        filter(GEOID10 %in% d.int.geoid.nofema) %>%
        mutate(FEMA_county = 0,
               border_tract = 1)

    d.int.tracts.fema <- st_intersects(d.tract.nofema.counties, d.tract.fema.counties) %>%
        unlist() %>%
        unique()

    d.int.geoid.fema <- d.tract.fema.counties$GEOID10[d.int.tracts.fema]

    d.tracts.border.fema <- d.tract.fema.counties %>%
        filter(GEOID10 %in% d.int.geoid.fema) %>%
        mutate(FEMA_county = 1,
               border_tract = 1)

    d.tracts.border.all <- rbind(d.tracts.border.nofema, d.tracts.border.fema) %>%
        select(GEOID10, FEMA_county, border_tract) %>%
        left_join(df.tract) %>% 
        mutate(dis_date = as.Date(d))
    return(d.tracts.border.all)
}

df.border.list <- pblapply(disDates, border_fun, cl=8)
df.border <- do.call(rbind, df.border.list)

fwrite(df.border, "data/border_tracts.csv")






