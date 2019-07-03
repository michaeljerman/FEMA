library(data.table)
library(tidyverse)
library(lfe)
library(stargazer)

dfb <- fread("data/loglight_growth_clean.csv") %>%
    filter(border_tract==1) %>%
    mutate(hisp25 = quantile(pct_hisp, .25, na.rm=T),
           hisp50 = quantile(pct_hisp, .50, na.rm=T),
           hisp75 = quantile(pct_hisp, .75, na.rm=T),
           hisp0_25 = as.numeric(pct_hisp > 0 & pct_hisp < hisp25),
           hisp25_50 = as.numeric(pct_hisp>hisp25 & pct_hisp < hisp50),
           hisp50_75 = as.numeric(pct_hisp>hisp50 & pct_hisp < hisp75),
           hisp75_100 = as.numeric(pct_hisp>hisp75),
           d_hisp = as.numeric(pct_hisp > hisp50)) 

lml <- list()

lml[[1]] <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                     FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                     I(`0`-`-1`) |
                     title | 0 | title, data=dfb)

lml[[1]] <- felm(I(`3`-`0`) ~ hisp0_25 + hisp25_50 + hisp50_75 + hisp75_100 + 
                     FEMA_tract +  
                     hisp0_25:FEMA_tract +hisp25_50:FEMA_tract +
                     hisp50_75:FEMA_tract + hisp75_100:FEMA_tract + 
                     I(`0`-`-1`) + I(`-1`) +
                     I(log(pop)) + I(pop_male/pop) + median_age +
                     pct_under18 +
                     pct_over65 + pct_female_hh + pct_rented +
                     I(log(pop_dens))|
                     title | 0 | title, data=dfb)

lml[[2]] <- felm(I(`3`-`0`) ~ d_hisp + FEMA_tract + d_hisp:FEMA_tract +
                     I(`0`-`-1`) + I(`-1`) +
                     I(log(pop)) + I(pop_male/pop) + median_age +
                     pct_under18 +
                     pct_over65 + pct_female_hh + pct_rented +
                     I(log(pop_dens)) +
                     I(log(pop)):d_hisp + I(pop_male/pop):d_hisp +
                     median_age:d_hisp + pct_under18:d_hisp +
                     pct_over65:d_hisp + pct_female_hh:d_hisp +
                     pct_rented:d_hisp|
                     title | 0 | COUNTYFP, data=dfb)

stargazer(lml[[2]], type="text")

