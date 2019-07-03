library(data.table)
library(tidyverse)
library(lfe)
library(stargazer)

dfb <- fread("data/loglight_growth_clean.csv") %>%
    filter(border_tract==1)

lml <- list()

lml[["b"]] <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                       FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                       I(`0`-`-1`) |
                       title | 0 | title, data=dfb)

lml[["b.c"]] <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                         FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                         I(`0`-`-1`) +
                         I(log(pop)) + I(pop_male/pop) + median_age +
                         pct_under18 +
                         pct_over65 + pct_female_hh + pct_rented +
                         I(log(pop_dens)) +
                         I(log(pop)):FEMA_tract + I(pop_male/pop):FEMA_tract +
                         median_age:FEMA_tract + pct_under18:FEMA_tract +
                         pct_over65:FEMA_tract + pct_female_hh:FEMA_tract +
                         pct_rented:FEMA_tract |
                         title | 0 | title, data=dfb)

lml[["b.6"]] <- felm(I(`6`-`0`) ~ pct_hisp + pct_black +
                         FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                         I(`0`-`-1`) |
                         title | 0 | title, data=dfb)

lml[["b.6.c"]] <- felm(I(`6`-`0`) ~ pct_hisp + pct_black +
                           FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                           I(`0`-`-1`) +
                           I(log(pop)) + I(pop_male/pop) + median_age +
                           pct_under18 +
                           pct_over65 + pct_female_hh + pct_rented +
                           I(log(pop_dens)) +
                           I(log(pop)):FEMA_tract + I(pop_male/pop):FEMA_tract +
                           median_age:FEMA_tract + pct_under18:FEMA_tract +
                           pct_over65:FEMA_tract + pct_female_hh:FEMA_tract +
                           pct_rented:FEMA_tract |
                           title | 0 | title, data=dfb)


lml[["b12"]] <- felm(I(`12`-`0`) ~ pct_hisp + pct_black +
                         FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                         I(`0`-`-1`) |
                         title | 0 | title, data=dfb)

lml[["b.12.c"]] <- felm(I(`12`-`0`) ~ pct_hisp + pct_black +
                            FEMA_tract + pct_hisp:FEMA_tract +
                            pct_black:FEMA_tract +
                            I(`0`-`-1`) + 
                            I(log(pop)) + I(pop_male/pop) + median_age +
                            pct_under18 +
                            pct_over65 + pct_female_hh + pct_rented +
                            I(log(pop_dens)) +
                            I(log(pop)):FEMA_tract + I(pop_male/pop):FEMA_tract +
                            median_age:FEMA_tract + pct_under18:FEMA_tract +
                            pct_over65:FEMA_tract + pct_female_hh:FEMA_tract +
                            pct_rented:FEMA_tract |
                            title | 0 | title, data=dfb) 

stargazer(lml,
          out="figures/borders.tex",
          dep.var.labels=c("y(3) - y(0)", "y(6) - y(0)", "y(12) - y(0)"),
          ## keep=c("hisp", "black", "FEMA_tract"),
          omit=c("pop", "age", "18", "65", "female", "rented", "0"),
          covariate.labels=c("Proportion Hispanic", "Proportion Black",
                             "FEMA tract ($ D^F_i $)",
                             "$D^F_i\\times$(Proportion Hispanic)",
                             "$D^F_i\\times$(Proportion Black)"),
          keep.stat=c("rsq", "n"),
          float=F,
          add.lines=list(c("Controls", rep(c("No", "Yes"), 3))))

coef.border <- lapply(lml, coefficients)

save(coef.border, file="data/border.RData")

waldp <- function(x){
    t <- waldtest(lml[["b.12.c"]],
                  as.formula(paste0("~ FEMA_tract +", x,
                                    "*`pct_hisp:FEMA_tract`")))
    return(t[1])
}
t <- sapply(seq(0,1,.05), waldp)


dfb.f <- dfb %>%
    filter(I(`0`-`-1`) < 0)
felm(I(`6`-`0`) ~ pct_hisp + pct_black +
         FEMA_tract + pct_hisp:FEMA_tract +
         pct_black:FEMA_tract +
         I(`0`-`-1`) + 
         I(log(pop)) + I(pop_male/pop) + median_age +
         pct_under18 +
         pct_over65 + pct_female_hh + pct_rented +
         I(log(pop_dens)) +
         I(log(pop)):FEMA_tract + I(pop_male/pop):FEMA_tract +
         median_age:FEMA_tract + pct_under18:FEMA_tract +
         pct_over65:FEMA_tract + pct_female_hh:FEMA_tract +
         pct_rented:FEMA_tract |
         title | 0 | title, data=dfb.f) %>%
    summary()

stargazer(lml[c(2,4,6)],
          out="figures/borders_slides.tex",
          dep.var.labels=c("y(3) - y(0)", "y(6) - y(0)", "y(12) - y(0)"),
          ## keep=c("hisp", "black", "FEMA_tract"),
          omit=c("pop", "age", "18", "65", "female", "rented", "0"),
          covariate.labels=c("\\%Hispanic/100", "\\%Black/100",
                             "FEMA tract ($ D^F_i $)",
                             "$D^F_i\\times$(Proportion Hispanic)",
                             "$D^F_i\\times$(Proportion Black)"),
          keep.stat=c("rsq", "n"),
          float=F, no.space=T)

