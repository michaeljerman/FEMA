library(tidyverse)
library(lfe)
library(sf)

zcta <- st_read(
    "shapefiles/ZCTA_2010Census_DP1/ZCTA_2010Census_DP1.shp") %>%
    mutate(pop = DP0010001,
           median_age = DP0020001,
           pct_male = DP0010020/pop,
           pct_nonwhite = 1-DP0080003/pop,
           pct_black = DP0080004/pop,
           pct_hisp =  DP0100002/pop,
           female_households =  DP0130008/DP0130001,
           pct_rental = DP0220002/DP0180001) %>%
    rename(zip = ZCTA5CE10) %>%
    select(zip, pop, median_age, pct_male, pct_nonwhite,
           pct_black, pct_hisp, female_households, pct_rental)

fema.own <- read.csv("data/fema_own.csv", sep="\t",
    colClasses=c("Zip.Code"="character")) %>% 
    rename(zip = Zip.Code,
           claims = Valid.Registrations,
           inspections = Total.Inspected,
           no_damage = No.FEMA.Inspected.Damage,
           approved = Approved.for.FEMA.Assistance,
           avg_damage = Average.FEMA.Inspected.Damage) %>%
    mutate(pct_inspected = inspections/claims,
           damaged = inspections-no_damage,
           pct_damage = 1-no_damage/inspections,
           pct_assist = approved/damaged) %>% 
    left_join(zcta)

fema.rent <- read.csv("data/fema_rent.csv", sep="\t",
    colClasses=c("Zip.Code"="character")) %>% 
    rename(zip = Zip.Code,
           claims = Valid.Registrations,
           inspections = Total.Inspected,
           no_damage = Inspected.with.No.Damage,
           approved = Approved.for.FEMA.Assistance) %>%
    mutate(pct_inspected = inspections/claims,
           damaged = inspections-no_damage,
           pct_damage = 1-no_damage/inspections,
           pct_assist = approved/damaged,
           tot_damage = as.numeric(as.character(
               Total.Approved.IHP.Amount)),
           avg_damage = tot_damage/approved) %>% 
    left_join(zcta)

df.dis <- read.csv("data/DisasterDeclarationsSummaries.csv") %>%
    mutate(date = as.Date(paste0(substr(incidentBeginDate, 1, 7),
                                     "-01"), "%Y-%m-%d"))

fema.own.48 <- fema.own %>%
    filter(State != "PR", State != "VI", State != "AS") 

fema.rent.48 <- fema.rent %>%
    filter(State != "PR", State != "VI", State != "AS")

fema.own.dat <- fema.own %>% select(-geometry)
fwrite(fema.own.dat, "data/fema_owners.csv")

fema.rent.dat <- fema.rent %>% select(-geometry)
fwrite(fema.rent.dat, "data/fema_renters.csv")

lm.own.inspections <- felm(
    pct_inspected ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster, data=fema.own)
summary(lm.own.inspections)                               

lm.own.damage <- felm(
    pct_damage ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster, data=fema.own)
summary(lm.own.damage)                               

fema.own.1 <- fema.own %>%
    filter(!is.na(pct_assist), pct_assist!=Inf)
lm.own.assist <- felm(
    pct_assist ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster,
    data=fema.own.1)
summary(lm.own.assist)

lm.own.inspections.48 <- felm(
    pct_inspected ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster, data=fema.own.48)
summary(lm.own.inspections.48)                               

lm.own.damage.48 <- felm(
    pct_damage ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster, data=fema.own.48)
summary(lm.own.damage.48)                               

fema.own.48.1 <- fema.own.48 %>%
    filter(!is.na(pct_assist), pct_assist != Inf)
lm.own.assist.48 <- felm(
    pct_assist ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster,
    data=fema.own.48.1)
summary(lm.own.assist.48)


lm.rent.inspections <- felm(
    pct_inspected ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster, data=fema.rent)
summary(lm.rent.inspections)                               

lm.rent.damage <- felm(
    pct_damage ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster, data=fema.rent)
summary(lm.rent.damage)                               

fema.rent.1 <- fema.rent %>%
    filter(!is.na(pct_assist), pct_assist!=Inf)
lm.rent.assist <- felm(
    pct_assist ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster,
    data=fema.rent.1)
summary(lm.rent.assist)

lm.rent.inspections.48 <- felm(
    pct_inspected ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster, data=fema.rent.48)
summary(lm.rent.inspections.48)                               

lm.rent.damage.48 <- felm(
    pct_damage ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster, data=fema.rent.48)
summary(lm.rent.damage.48)                               

fema.rent.48.1 <- fema.rent.48 %>%
    filter(!is.na(pct_assist), pct_assist != Inf)
lm.rent.assist.48 <- felm(
    pct_assist ~ pct_black + pct_hisp + female_households +
        pct_rental + median_age + pct_male | Disaster,
    data=fema.rent.48.1)
summary(lm.rent.assist.48)
