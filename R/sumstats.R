library(tidyverse)
library(stargazer)
library(data.table)

df <- fread("data/loglight_growth_clean.csv")

df$meanlight <- rowSums(df[,18:31], na.rm=T)

dfsum <- df %>%
    select(pct_black, pct_hisp, pop, pop_male, median_age, pct_under18,
           pct_over65, pct_female_hh, pct_rented, pop_dens, meanlight) %>%
    filter(pop > 100)

stargazer(dfsum,
          out = "figures/sumstats.tex",
          summary.stat=c("mean", "sd", "min", "max"),
          digits=2,
          covariate.labels = c("Proportion Black",
                               "Proportion Hispanic",
                               "Population",
                               "Male population",
                               "Median age",
                               "Proportion under 18",
                               "Proportion over 65",
                               "Proportion female headed households",
                               "Proportion rental properties",
                               "Population density (per square km)",
                               "Log luminosity"),
          title = "Census Tract Summary Statistics",
          float=F)


save(dfsum, file="data/sumstats.RData")

stargazer(dfsum,
          out = "figures/sumstats_slides.tex",
          summary.stat=c("mean", "sd", "min", "max"),
          digits=2,
          covariate.labels = c("\\%Black/100",
                               "\\%Hispanic/100",
                               "Population",
                               "Male population",
                               "Median age",
                               "\\%Under 18/100",
                               "\\%Over 65/100",
                               "\\%Female headed households/100",
                               "\\%Rental properties/100",
                               "Population density",
                               "Log luminosity"),
          title = "Census Tract Summary Statistics",
          float=F)
