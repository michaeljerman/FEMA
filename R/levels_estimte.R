library(tidyverse)
library(data.table)
library(lfe)


df <- fread("data/big_files/border_tracts_light.csv",
             colClasses=c("GEOID10"="character")) %>%
    filter(tau <= 12, tau >= -6)

df1 <- df %>%
    filter(FEMA_tract == 1) %>%
    mutate(post = as.numeric(tau >= 0),
           post6 = as.numeric(tau >= 0 & tau <= 6),
           post12 = as.numeric(tau > 6 & tau <=12))
   
lm1 <- felm(loglight ~ tau:pct_black + tau:pct_hisp + post:pct_black + post:pct_hisp + post:pct_black:tau + post:pct_hisp:tau |
                GEOID10 + factor(date):factor(COUNTYFP) | 0 | COUNTYFP,
            data=df1)
summary(lm1)

lm2 <- felm(loglight ~ I(tau==-6):pct_black + I(tau==-6):pct_hisp +
                I(tau==-6):pct_black + I(tau==-6):pct_hisp +
                I(tau==-5):pct_black + I(tau==-5):pct_hisp +
                I(tau==-4):pct_black + I(tau==-4):pct_hisp +
                I(tau==-3):pct_black + I(tau==-3):pct_hisp +
                I(tau==-2):pct_black + I(tau==-2):pct_hisp +
                I(tau==-1):pct_black + I(tau==-1):pct_hisp +
                I(tau==0):pct_black + I(tau==0):pct_hisp +
                I(tau==1):pct_black + I(tau==1):pct_hisp +
                I(tau==2):pct_black + I(tau==2):pct_hisp +
                I(tau==3):pct_black + I(tau==3):pct_hisp +
                I(tau==4):pct_black + I(tau==4):pct_hisp +
                I(tau==5):pct_black + I(tau==5):pct_hisp +
                I(tau==6):pct_black + I(tau==6):pct_hisp +
                I(tau==7):pct_black + I(tau==7):pct_hisp +
                I(tau==8):pct_black + I(tau==8):pct_hisp +
                I(tau==9):pct_black + I(tau==9):pct_hisp +
                I(tau==10):pct_black + I(tau==10):pct_hisp +
                I(tau==11):pct_black + I(tau==11):pct_hisp + 
                I(tau==12):pct_black + I(tau==12):pct_hisp |
                GEOID10 + factor(date):factor(COUNTYFP) | 0 | COUNTYFP,
            data=df1)
summary(lm2)
