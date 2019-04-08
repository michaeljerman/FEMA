library(tidyverse)
library(lfe)
library(data.table)
library(stargazer)

df1 <- fread("data/big_files/border_tracts_light.csv",
               colClasses=c("GEOID10"="character",
                            "STATEFP"="character",
                            "COUNTYFP"="character")) %>%
    filter(border_tract == 1, tau <= 12, tau >= -12) 

df.quantiles <- df1 %>%
    group_by(GEOID10) %>%
    summarize(pct_nonwhite = pct_nonwhite[1],
              pct_black = pct_black[1],
              pct_hisp = pct_hisp[1]) %>%
    ungroup() %>%
    summarize(nonwhite90 = quantile(pct_nonwhite, .9, na.rm=T),
              black90 = quantile(pct_black, .9, na.rm=T),
              hisp90 = quantile(pct_hisp, .9, na.rm=T),
              nonwhite75 = quantile(pct_nonwhite, .75, na.rm=T),
              black75 = quantile(pct_black, .75, na.rm=T),
              hisp75 = quantile(pct_hisp, .75, na.rm=T),
              nonwhite50 = quantile(pct_nonwhite, .50, na.rm=T),
              black50 = quantile(pct_black, .50, na.rm=T),
              hisp50 = quantile(pct_hisp, .50, na.rm=T))

df <- df1 %>%
    mutate(nonwhite90 = as.numeric(pct_nonwhite > df.quantiles$nonwhite90),
           black90 = as.numeric(pct_black > df.quantiles$black90),
           hisp90 = as.numeric(pct_hisp > df.quantiles$hisp90),
           nonwhite75 = as.numeric(pct_nonwhite > df.quantiles$nonwhite75),
           black75 = as.numeric(pct_black > df.quantiles$black75),
           hisp75 = as.numeric(pct_hisp > df.quantiles$hisp75),
           nonwhite50 = as.numeric(pct_nonwhite > df.quantiles$nonwhite50),
           black50 = as.numeric(pct_black > df.quantiles$black50),
           hisp50 = as.numeric(pct_hisp > df.quantiles$hisp50),
           post3 = as.numeric(tau >= 1 & tau <= 3),
           post6 = as.numeric(tau >= 4 & tau <= 6),
           post = as.numeric(tau > 0),
           tau1 = as.numeric(tau == 1),
           tau2 = as.numeric(tau == 2),
           tau3 = as.numeric(tau == 3))
               
lm1 <- felm(loglight_detrend ~ tau1:FEMA_tract + tau1:pct_hisp +
                tau1:FEMA_tract:pct_hisp +
                tau2:FEMA_tract + tau2:pct_hisp +
                tau2:FEMA_tract:pct_hisp +
                tau3:FEMA_tract + tau3:pct_hisp +
                tau3:FEMA_tract:pct_hisp ,
    data=df)
summary(lm1)

lm2 <- felm(loglight ~ post3 + post3:FEMA_tract + post3:hisp50 + post3:FEMA_tract:hisp50+
                post3:black50 + post3:FEMA_tract:black50 +
                post3:pct_under18 + post3:FEMA_tract:pct_under18 +
                post3:pct_over65 + post3:FEMA_tract:pct_over65 +
                post3:pct_female_hh + post3:FEMA_tract:pct_female_hh +
                post3:pct_rented + post3:FEMA_tract:pct_rented +
                post + post:FEMA_tract + post:hisp50 + post:FEMA_tract:hisp50+
                post:black50 + post:FEMA_tract:black50 +
                post:pct_under18 + post:FEMA_tract:pct_under18 +
                post:pct_over65 + post:FEMA_tract:pct_over65 +
                post:pct_female_hh + post:FEMA_tract:pct_female_hh +
                post:pct_rented + post:FEMA_tract:pct_rented| 
                GEOID10 + factor(tau):factor(COUNTYFP),
                data=df)
summary(lm2)

                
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

