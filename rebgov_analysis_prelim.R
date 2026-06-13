library(lme4)
library(rio)
library(sandwich)
library(lmtest)
library(readxl)
library(dplyr)
library(psych)
library(lubridate)
library(brglm)
#library(Hmisc)
library(jtools)
library(interactions)
library(ggplot2)
library(lmerTest)
library(xtable)
library(stats)
library(Hmisc)
library(texreg)
library(emmeans)
library(stargazer)
library(MASS)
library(car)
library(effects)
library(splines)
library(haven)

?ns
rgov <- import('rebel_governance.csv')

rgov$pol_rg_ext <- rgov$Pol_AttemptIO + rgov$Pol_JoinIO + rgov$Pol_Embassy
rgov$pol_rg_int <- rgov$Pol_OrgGov + rgov$Pol_Elect + rgov$Pol_Gov + rgov$Pol_Border + rgov$Pol_ID + 
  rgov$Pol_PolWing + rgov$Pol_Media + rgov$Pol_Constitution 


rgov$soc_rg <- rowSums(rgov[grep('Soc_',colnames(rgov))])
rgov$econ_rg <- rowSums(rgov[grep('Econ_',colnames(rgov))])

rgov$rebstrength <- factor(rgov$rebstrength,levels = c('much weaker','weaker','parity','stronger','much stronger'))

colnames(rgov[grep('Pol_',colnames(rgov))])

m1 <- polr(rebstrength ~ soc_rg + pol_rg_int + econ_rg, data = rgov)

m11 <- polr(rebstrength ~ Pol_Flag + Pol_OrgGov + Pol_Elect + 
              Pol_Gov + Pol_Border + Pol_ID + Pol_PolWing + Pol_AttemptIO +   
              Pol_JoinIO + Pol_Embassy + Pol_Media + Pol_Constitution + Pol_Other, data = rgov)

m2 <- glm(rebelvict ~ soc_rg + pol_rg_int + econ_rg + pol_rg_ext, data = rgov, family = 'binomial')

m3 <- glm(Extsupp_reb_bi ~ ParallelGov.count, data = rgov, family = 'binomial')



summary(m1)
summary(m11)
summary(m2)
summary(m3)
Anova(m1)


plot(Effect(focal.predictors = c("soc_rg"), m1), rug = FALSE)

mas <- read_stata('MAS_Book.dta')

colnames(mas[grep('conf',colnames(mas))])
colnames(rgov[grep('conf',colnames(rgov))])

mas$conflicttype
colnames(mas)
