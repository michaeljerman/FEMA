library(tidyverse)
library(lfe)

## df.ggraw <- read.csv("county_viirs.csv",
## colClasses=c("COUNTYFP"="character", "STATEFP"="character")) %>%
##     select(-system.index, -.geo) %>% 
##     gather(key = date, value = light, X2012.04.01:X2018.05.01) %>%
##     mutate(date = as.Date(paste0(substr(date, 2, 8), ".01"), "%Y.%m.%d"))
    
## df.fema <- read.csv("DisasterDeclarationsSummaries.csv", colClasses=c("state"="character")) %>%
##     filter(!is.na(placeCode)) %>%
##     filter(substr(as.character(placeCode), 1,2)=="99") %>%
##     mutate(COUNTYFP = substr(as.character(placeCode), 3,5),
## date = as.Date(paste0(substr(incidentBeginDate, 1, 7), "-01"), "%Y-%m-%d")) %>%
## subset(date > min(df.ggraw$date) & date < max(df.ggraw$date))
    
## df.state <- read.csv("state.txt", sep="|", colClasses="character") %>%
##     rename(STATEFP = STATE, state=STUSAB) %>%
##     select(STATEFP, state)

## df <- df.ggraw %>%
##     left_join(df.state) %>%
##     left_join(df.fema)

## write.csv(df, "county_lights_fema.csv", row.names=F)

df <- read.csv("county_lights_fema.csv")

