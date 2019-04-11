library(tidyverse)
library(lfe)
library(data.table)
library(stargazer)

df <- fread("data/border_growth.csv") %>%
    mutate(g1 = `2` - `1`,
           g2 = `3` - `2`,
           g3 = `4` - `1`,
           g6 = `7` - `1`,
           g9 = `10` - `1`,
           g12 = `13` - `1`,           
           taustar = `-1`,
           tau1 = `1`,
           tau2 = `2`,
           tau3 = `3`,
           tau4 = `4`,
           tau5 = `5`,
           tau6 = `6`,
           tau7 = `7`,
           tau8 = `8`,
           tau9 = `9`,
           tau10 = `10`)

df.f <- df %>%
    filter(FEMA_tract == 1)


### Baseline
lm.g1 <- nls(g1 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp)))*
              (tau1-taustar),
          data=df.f, start=list(phi=.5, gamma2=.1, gamma3=.1))
summary(lm.g1)

lm.g3 <- nls(g3 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp)*3))*
              (tau1-taustar),
          data=df.f, start=list(phi=.5, gamma2=.1, gamma3=.1))
summary(lm.g3)

lm.g6 <- nls(g6 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp)*6))*
              (tau1-taustar),
          data=df.f, start=list(phi=.5, gamma2=.1, gamma3=.1))
summary(lm.g6)

## Controls
lm.g1.c <- nls(g1 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp+
                              gamma4*pop_dens+gamma5*pop_male+gamma6*median_age+
                              gamma7*pct_under18+gamma8*pct_over65+
                              gamma9*pct_female_hh+gamma10*pct_rented)))*
              (tau1-taustar),
              data=df.f, start=list(phi=.5, gamma2=.1, gamma3=.1, gamma4=0,
                                    gamma5=0, gamma6=0, gamma7=0, gamma8=0,
                                    gamma9=0, gamma10=0))
summary(lm.g1.c)

lm.g3.c <- nls(g3 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp+
                              gamma4*pop_dens+gamma5*pop_male+gamma6*median_age+
                              gamma7*pct_under18+gamma8*pct_over65+
                              gamma9*pct_female_hh+gamma10*pct_rented)*3))*
              (tau1-taustar),
              data=df.f, start=list(phi=.5, gamma2=.1, gamma3=.1, gamma4=0,
                                    gamma5=0, gamma6=0, gamma7=0, gamma8=0,
                                    gamma9=0, gamma10=0))
summary(lm.g3.c)

lm.g6.c <- nls(g6 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp+
                              gamma4*pop_dens+gamma5*pop_male+gamma6*median_age+
                              gamma7*pct_under18+gamma8*pct_over65+
                              gamma9*pct_female_hh+gamma10*pct_rented)*6))*
              (tau1-taustar),
              data=df.f, start=list(phi=.5, gamma2=.1, gamma3=.1, gamma4=0,
                                    gamma5=0, gamma6=0, gamma7=0, gamma8=0,
                                    gamma9=0, gamma10=0))
summary(lm.g6.c)


## Border
df.b <- df %>%
    filter(border_tract==1)

lm.g1.b <- nls(g1 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp+
                              phid*FEMA_tract+gamma2d*FEMA_tract*pct_black+
                              gamma3d*FEMA_tract*pct_hisp)))*
              (tau1-taustar),
              data=df.b, start=list(phi=.5, gamma2=.1, gamma3=.1, phid=0,
                                    gamma2d=0, gamma3d=0))
summary(lm.g1.b)

lm.g2.b <- nls(g2 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp+
                              phid*FEMA_tract+gamma2d*FEMA_tract*pct_black+
                              gamma3d*FEMA_tract*pct_hisp)))*
              (tau1-taustar),
              data=df.b, start=list(phi=.5, gamma2=.1, gamma3=.1, phid=0,
                                    gamma2d=0, gamma3d=0))
summary(lm.g2.b)

lm.g3.b <- nls(g3 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp+
                              phid*FEMA_tract+gamma2d*FEMA_tract*pct_black+
                              gamma3d*FEMA_tract*pct_hisp)*3))*
              (tau1-taustar),
              data=df.b, start=list(phi=.5, gamma2=.1, gamma3=.1, phid=0,
                                    gamma2d=0, gamma3d=0))
summary(lm.g3.b)

lm.g6.b <- nls(g6 ~ -(1-exp(-(phi+gamma2*pct_black+gamma3*pct_hisp+
                              phid*FEMA_tract+gamma2d*FEMA_tract*pct_black+
                              gamma3d*FEMA_tract*pct_hisp)*6))*
              (tau1-taustar),
              data=df.b, start=list(phi=.5, gamma2=.1, gamma3=.1, phid=0,
                                    gamma2d=0, gamma3d=0))
summary(lm.g6.b)



lin.g1 <- felm(tau7 ~ tau1 + pct_black + pct_hisp + FEMA_tract +
                  FEMA_tract:pct_black + FEMA_tract:pct_hisp +
                 I(tau1 - taustar) + 
                 I(pop_male/pop) + pct_over65 + pct_under18 + pct_female_hh + 
                 pct_rented + pop_dens | 
                   factor(dis_date),  data=df.b)
summary(lin.g1)
