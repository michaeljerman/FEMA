library(tidyverse)
library(lfe)
library(lubridate)
library(data.table)
library(stargazer)

df <- fread("data/big_files/viirs_tract_fema.csv",
               colClasses=c("GEOID10"="character",
                            "STATEFP" = "character",
                            "COUNTYFP" = "character")) 

## g.samp <- sample(unique(df$GEOID10), 10000)

df1 <- df %>%
    filter(light>0) %>% 
    ## filter(GEOID10 %in% g.samp, light > 0) %>%
    mutate(dis = !is.na(incidentType),
           date = as.Date(date)) %>% 
    group_by(GEOID10) %>%
    mutate(dis_tract = max(dis)) %>%
    ungroup() %>%
    filter(dis_tract == 1) %>%
    group_by(GEOID10) %>% 
    mutate(dis_date = max(date[dis == T]),
           month = as.factor(month(date)),
           year = as.factor(year(date)),
           tau = (interval(dis_date, date) %/% months(1)),
           t = (interval(date, "2012-04-01") %/% months(1))) %>% 
    ungroup() %>%
    mutate(pct_nonwhite = (1-pop_white_nonhisp/pop),
           pct_black = (pop_black/pop),
           pct_hisp = (pop_hispanic/pop),
           pct_child = (1-over_18/pop),
           pct_retired = (over_65/pop),
           pct_male = (pop_male/pop),
           pct_rental = (rented_units/housing_units),
           pct_femaleHouse = (female_households/households),
           loglight = log(light),
           loglightpercap = log(light/pop),
           logdens = log(pop/ALAND10))

fwrite(df1, "data/levels.csv")
 
lm1 <- felm(loglight ~
                I((tau==-5)*pct_nonwhite) +
                I((tau==-4)*pct_nonwhite) +
                I((tau==-3)*pct_nonwhite) +
                I((tau==-2)*pct_nonwhite) +
                I((tau==-1)*pct_nonwhite) +
                I((tau==0)*pct_nonwhite) +
                I((tau==1)*pct_nonwhite) +
                I((tau==2)*pct_nonwhite) +
                I((tau==3)*pct_nonwhite) +
                I((tau==4)*pct_nonwhite) +
                I((tau==5)*pct_nonwhite) +
                I((tau==6)*pct_nonwhite) +
                I((tau==7)*pct_nonwhite) +
                I((tau==8)*pct_nonwhite) +
                I((tau==9)*pct_nonwhite) +
                I((tau==10)*pct_nonwhite) +
                I((tau==11)*pct_nonwhite) +
                I((tau==12)*pct_nonwhite) |
                factor(month):factor(GEOID10) + factor(tau)|
                0 | GEOID10 + date, data=df1)

lm2 <- felm(loglight ~
                I((tau==-5)*pct_nonwhite) +
                I((tau==-4)*pct_nonwhite) +
                I((tau==-3)*pct_nonwhite) +
                I((tau==-2)*pct_nonwhite) +
                I((tau==-1)*pct_nonwhite) +
                I((tau==0)*pct_nonwhite) +
                I((tau==1)*pct_nonwhite) +
                I((tau==2)*pct_nonwhite) +
                I((tau==3)*pct_nonwhite) +
                I((tau==4)*pct_nonwhite) +
                I((tau==5)*pct_nonwhite) +
                I((tau==6)*pct_nonwhite) +
                I((tau==7)*pct_nonwhite) +
                I((tau==8)*pct_nonwhite) +
                I((tau==9)*pct_nonwhite) +
                I((tau==10)*pct_nonwhite) +
                I((tau==11)*pct_nonwhite) +
                I((tau==12)*pct_nonwhite) |
                factor(month):factor(GEOID10) + factor(tau) +
                factor(COUNTYFP):factor(year) |
                0 | GEOID10 + date, data=df1)

lm3 <- felm(loglight ~
                I((tau==-5)*pct_nonwhite) +
                I((tau==-4)*pct_nonwhite) +
                I((tau==-3)*pct_nonwhite) +
                I((tau==-2)*pct_nonwhite) +
                I((tau==-1)*pct_nonwhite) +
                I((tau==0)*pct_nonwhite) +
                I((tau==1)*pct_nonwhite) +
                I((tau==2)*pct_nonwhite) +
                I((tau==3)*pct_nonwhite) +
                I((tau==4)*pct_nonwhite) +
                I((tau==5)*pct_nonwhite) +
                I((tau==6)*pct_nonwhite) +
                I((tau==7)*pct_nonwhite) +
                I((tau==8)*pct_nonwhite) +
                I((tau==9)*pct_nonwhite) +
                I((tau==10)*pct_nonwhite) +
                I((tau==11)*pct_nonwhite) +
                I((tau==12)*pct_nonwhite) +
                I((tau==-5)*median_age) +
                I((tau==-4)*median_age) +
                I((tau==-3)*median_age) +
                I((tau==-2)*median_age) +
                I((tau==-1)*median_age) +
                I((tau==0)*median_age) +
                I((tau==1)*median_age) +
                I((tau==2)*median_age) +
                I((tau==3)*median_age) +
                I((tau==4)*median_age) +
                I((tau==5)*median_age) +
                I((tau==6)*median_age) +
                I((tau==7)*median_age) +
                I((tau==8)*median_age) +
                I((tau==9)*median_age) +
                I((tau==10)*median_age) +
                I((tau==11)*median_age) +
                I((tau==12)*median_age) +
                I((tau==-5)*pct_male) +
                I((tau==-4)*pct_male) +
                I((tau==-3)*pct_male) +
                I((tau==-2)*pct_male) +
                I((tau==-1)*pct_male) +
                I((tau==0)*pct_male) +
                I((tau==1)*pct_male) +
                I((tau==2)*pct_male) +
                I((tau==3)*pct_male) +
                I((tau==4)*pct_male) +
                I((tau==5)*pct_male) +
                I((tau==6)*pct_male) +
                I((tau==7)*pct_male) +
                I((tau==8)*pct_male) +
                I((tau==9)*pct_male) +
                I((tau==10)*pct_male) +
                I((tau==11)*pct_male) +
                I((tau==12)*pct_male) +
                I((tau==-5)*pct_rental) +
                I((tau==-4)*pct_rental) +
                I((tau==-3)*pct_rental) +
                I((tau==-2)*pct_rental) +
                I((tau==-1)*pct_rental) +
                I((tau==0)*pct_rental) +
                I((tau==1)*pct_rental) +
                I((tau==2)*pct_rental) +
                I((tau==3)*pct_rental) +
                I((tau==4)*pct_rental) +
                I((tau==5)*pct_rental) +
                I((tau==6)*pct_rental) +
                I((tau==7)*pct_rental) +
                I((tau==8)*pct_rental) +
                I((tau==9)*pct_rental) +
                I((tau==10)*pct_rental) +
                I((tau==11)*pct_rental) +
                I((tau==12)*pct_rental) +
                I((tau==-5)*pct_femaleHouse) +
                I((tau==-4)*pct_femaleHouse) +
                I((tau==-3)*pct_femaleHouse) +
                I((tau==-2)*pct_femaleHouse) +
                I((tau==-1)*pct_femaleHouse) +
                I((tau==0)*pct_femaleHouse) +
                I((tau==1)*pct_femaleHouse) +
                I((tau==2)*pct_femaleHouse) +
                I((tau==3)*pct_femaleHouse) +
                I((tau==4)*pct_femaleHouse) +
                I((tau==5)*pct_femaleHouse) +
                I((tau==6)*pct_femaleHouse) +
                I((tau==7)*pct_femaleHouse) +
                I((tau==8)*pct_femaleHouse) +
                I((tau==9)*pct_femaleHouse) +
                I((tau==10)*pct_femaleHouse) +
                I((tau==11)*pct_femaleHouse) +
                I((tau==12)*pct_femaleHouse) |
                factor(month):factor(GEOID10) + factor(tau) +
                factor(COUNTYFP):factor(year) |
                0 | GEOID10 + date, data=df1)

lm3 <- felm(loglight ~
                I((tau==-5)*pct_nonwhite) +
                I((tau==-4)*pct_nonwhite) +
                I((tau==-3)*pct_nonwhite) +
                I((tau==-2)*pct_nonwhite) +
                I((tau==-1)*pct_nonwhite) +
                I((tau==0)*pct_nonwhite) +
                I((tau==1)*pct_nonwhite) +
                I((tau==2)*pct_nonwhite) +
                I((tau==3)*pct_nonwhite) +
                I((tau==4)*pct_nonwhite) +
                I((tau==5)*pct_nonwhite) +
                I((tau==6)*pct_nonwhite) +
                I((tau==7)*pct_nonwhite) +
                I((tau==8)*pct_nonwhite) +
                I((tau==9)*pct_nonwhite) +
                I((tau==10)*pct_nonwhite) +
                I((tau==11)*pct_nonwhite) +
                I((tau==12)*pct_nonwhite) +
                I((tau==-5)*median_age) +
                I((tau==-4)*median_age) +
                I((tau==-3)*median_age) +
                I((tau==-2)*median_age) +
                I((tau==-1)*median_age) +
                I((tau==0)*median_age) +
                I((tau==1)*median_age) +
                I((tau==2)*median_age) +
                I((tau==3)*median_age) +
                I((tau==4)*median_age) +
                I((tau==5)*median_age) +
                I((tau==6)*median_age) +
                I((tau==7)*median_age) +
                I((tau==8)*median_age) +
                I((tau==9)*median_age) +
                I((tau==10)*median_age) +
                I((tau==11)*median_age) +
                I((tau==12)*median_age) +
                I((tau==-5)*pct_male) +
                I((tau==-4)*pct_male) +
                I((tau==-3)*pct_male) +
                I((tau==-2)*pct_male) +
                I((tau==-1)*pct_male) +
                I((tau==0)*pct_male) +
                I((tau==1)*pct_male) +
                I((tau==2)*pct_male) +
                I((tau==3)*pct_male) +
                I((tau==4)*pct_male) +
                I((tau==5)*pct_male) +
                I((tau==6)*pct_male) +
                I((tau==7)*pct_male) +
                I((tau==8)*pct_male) +
                I((tau==9)*pct_male) +
                I((tau==10)*pct_male) +
                I((tau==11)*pct_male) +
                I((tau==12)*pct_male) +
                I((tau==-5)*pct_rental) +
                I((tau==-4)*pct_rental) +
                I((tau==-3)*pct_rental) +
                I((tau==-2)*pct_rental) +
                I((tau==-1)*pct_rental) +
                I((tau==0)*pct_rental) +
                I((tau==1)*pct_rental) +
                I((tau==2)*pct_rental) +
                I((tau==3)*pct_rental) +
                I((tau==4)*pct_rental) +
                I((tau==5)*pct_rental) +
                I((tau==6)*pct_rental) +
                I((tau==7)*pct_rental) +
                I((tau==8)*pct_rental) +
                I((tau==9)*pct_rental) +
                I((tau==10)*pct_rental) +
                I((tau==11)*pct_rental) +
                I((tau==12)*pct_rental) +
                I((tau==-5)*pct_femaleHouse) +
                I((tau==-4)*pct_femaleHouse) +
                I((tau==-3)*pct_femaleHouse) +
                I((tau==-2)*pct_femaleHouse) +
                I((tau==-1)*pct_femaleHouse) +
                I((tau==0)*pct_femaleHouse) +
                I((tau==1)*pct_femaleHouse) +
                I((tau==2)*pct_femaleHouse) +
                I((tau==3)*pct_femaleHouse) +
                I((tau==4)*pct_femaleHouse) +
                I((tau==5)*pct_femaleHouse) +
                I((tau==6)*pct_femaleHouse) +
                I((tau==7)*pct_femaleHouse) +
                I((tau==8)*pct_femaleHouse) +
                I((tau==9)*pct_femaleHouse) +
                I((tau==10)*pct_femaleHouse) +
                I((tau==11)*pct_femaleHouse) +
                I((tau==12)*pct_femaleHouse) |
                factor(month):factor(GEOID10) +
                factor(tau):factor(COUNTYFP) +
                factor(COUNTYFP):factor(year) |
                0 | GEOID10 + date, data=df1)




stargazer(lm1, lm2, lm3, lm4,
          type="text",
          keep="*pct_nonwhite*",
          covariate.labels=paste0("tau=", seq(-5,12)))

