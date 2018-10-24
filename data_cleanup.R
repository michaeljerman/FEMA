library(tidyverse)
library(lfe)
library(rgdal)
library(rgeos)

counties <- readOGR(dsn="shapefiles", layer="cb_2017_us_county_500k")

## df.state <- read.csv("data/state.txt", sep="|", colClasses="character") %>%
##     rename(STATEFP = STATE, state=STUSAB) %>%
##     select(STATEFP, state)

## df.gg <- read.csv("data/county_viirs.csv",
##                      colClasses=c("COUNTYFP"="character",
##                                   "STATEFP"="character",
##                                   "GEOID"="character")) %>%
##     select(-system.index, -.geo) %>% 
##     gather(key = date, value = light, X2012.04.01:X2018.05.01) %>%
##     mutate(date = as.Date(paste0(substr(date, 2, 8), ".01"),
##                           "%Y.%m.%d")) %>%
##     left_join(df.state)

## df.fema <- read.csv("data/DisasterDeclarationsSummaries.csv",
##                     colClasses=c("state"="character")) %>%
##     filter(!is.na(placeCode)) %>%
##     filter(substr(as.character(placeCode), 1,2)=="99") %>%
##     mutate(COUNTYFP = substr(as.character(placeCode), 3,5),
##            dis_date = as.Date(paste0(substr(incidentBeginDate, 1, 7),
##                                      "-01"), "%Y-%m-%d")) %>%
##     subset(dis_date > min(df.gg$date) & dis_date < max(df.gg$date)) 

## storms <- c("Hurricane", "Typhoon")

## storm_id <- df.fema$disasterNumber[df.fema$incidentType %in% storms] %>%
##     unique()


## dis_df_fun <- function(i){

##     df.dis <- df.fema %>%
##         filter(disasterNumber == i) %>%
##         left_join(df.gg)

##     dis_counties <- counties[counties@data$GEOID %in%
##                              unique(df.dis$GEOID),]

##     t <- gTouches(counties, dis_counties, byid=T, returnDense=F)
##     t2 <- unlist(lapply(t, function(x) length(x) > 0))

##     touch_geoid <- counties$GEOID[t2]
##     nodis_geoid <- touch_geoid[!(touch_geoid %in% dis_counties$GEOID)]
##     ## nodis_counties <- counties[counties$GEOID %in% nodis_geoid,]
##     dis_date <- df.dis$dis_date[1]

##     df.i <- df.gg %>%
##         filter(GEOID %in% nodis_geoid |
##                GEOID %in% counties$GEOID[t2]) %>%
##         mutate(dis_date = dis_date,
##                FEMA_county = ifelse(GEOID %in% nodis_geoid, 0, 1),
##                storm_id = i)

##     print(dis_date)
##     return(df.i)
## }

## df_list <- lapply(storm_id, dis_df_fun) 

## df <- do.call(rbind, df_list) %>%
##     group_by(GEOID, date, dis_date, COUNTYFP, STATEFP) %>%
##     summarize(light=mean(light),
##               FEMA_county = max(FEMA_county),
##               storm_id = max(storm_id))


## write.csv(df, "data/county_lights_fema.csv", row.names=F)

df <- read.csv("data/county_lights_fema.csv",
                     colClasses=c("COUNTYFP"="character",
                                  "STATEFP"="character",
                                  "GEOID"="character"))

df.census <- read.csv("data/census_edit.csv", colClasses=c("fips"="character")) %>%
    mutate(COUNTYFP = substr(fips, 3,5), STATEFP = substr(fips, 1,2)) %>%
    right_join(df)

write.csv(df.census, "data/lights_fema_census.csv", row.names=F)

