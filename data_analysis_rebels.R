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


options(scipen = 999)

# Data loading and preparation ==== 

dyad <- import('rebels_dyads_full.csv')
dyad$ccode_a <- as.factor(dyad$ccode_a)
dyad$gdppc <- scale(dyad$gdppc)
dyad$milex <- scale(dyad$milex)
dyad$kmdist <- scale(dyad$kmdist)
dyad$bdeadbest <- scale(dyad$bdeadbest)
dyad$polity <- scale(dyad$polity)

dyad$gdppc_r <- scale(dyad$gdppc_r)
dyad$polyarchy_r <- scale(dyad$polyarchy_r)

dyad$pol_rg_ext <- dyad$Pol_AttemptIO + dyad$Pol_JoinIO + dyad$Pol_Embassy
dyad$pol_rg_int <- dyad$Pol_OrgGov + dyad$Pol_Elect + dyad$Pol_Gov + dyad$Pol_Border + dyad$Pol_ID + 
  dyad$Pol_PolWing + dyad$Pol_Media + dyad$Pol_Constitution 


dyad$deleg <- 0
dyad$orc <- 0
  
dyad[(dyad$ext_x == 1) | (dyad$ext_p == 1) | (dyad$ext_y == 1) | (dyad$ext_t == 1) | (dyad$ext_l == 1),'deleg'] <- 1
dyad[(dyad$ext_w == 1) | (dyad$ext_m == 1) | (dyad$ext_f == 1) | (dyad$ext_i == 1), 'orc'] <- 1



# rebel governance as summation ====
model1_s <- glm(ext_sup ~ pol_rg,
                  data = dyad, family = 'binomial')
res1_s <- coeftest(model1_s, vcov. = vcovCL(model1_s, cluster = dyad$sup_cow, type = "HC0"))

res1_s

model2_s <- glm(ext_sup ~ soc_rg,
                data = dyad, family = 'binomial')
res2_s <- coeftest(model2_s, vcov. = vcovCL(model2_s, cluster = dyad$sup_cow, type = "HC0"))

res2_s

model3_s <- glm(ext_sup ~ econ_rg,
                data = dyad, family = 'binomial')
res3_s <- coeftest(model3_s, vcov. = vcovCL(model3_s, cluster = dyad$sup_cow, type = "HC0"))

model4_s <- glm(ext_sup ~ pol_rg + soc_rg + econ_rg,
                data = dyad, family = 'binomial')
res4_s <- coeftest(model4_s, vcov. = vcovCL(model4_s, cluster = dyad$sup_cow, type = "HC0"))

model1_f <- glm(ext_sup ~ pol_rg_alt + soc_rg + econ_rg + gdppc + milex + v2x_polyarchy + major_power,
                data = dyad, family = 'binomial')
res1_f <- coeftest(model1_f, vcov. = vcovCL(model1_f, cluster = dyad$sup_cow, type = "HC0"))


model2_f <- glm(ext_sup ~ pol_rg_alt + soc_rg + econ_rg +gdppc + milex + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91,
                  data = dyad, family = 'binomial')
res2_f <- coeftest(model2_f, vcov. = vcovCL(model2_f, cluster = dyad$sup_cow, type = "HC0"))


model3_f <- glm(ext_sup ~ pol_rg_alt  + soc_rg   + econ_rg +gdppc + milex + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                  allies + contiguity + colrel + kmdist + rivalry,
                data = dyad, family = 'binomial')
res3_f <- coeftest(model3_f, vcov. = vcovCL(model3_f, cluster = dyad$sup_cow, type = "HC0"))


model4_f <- glm(deleg ~ pol_rg_int + pol_rg_ext  + soc_rg   + econ_rg +gdppc + milex + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                allies + contiguity + colrel + kmdist + rivalry,
                data = dyad, family = 'binomial')
res4_f <- coeftest(model4_f, vcov. = vcovCL(model4_f, cluster = dyad$sup_cow, type = "HC0"))

res4_f

dyad$poscoldwar91

model5_f <- glm(ext_sup ~ pol_rg  + soc_rg   + econ_rg +gdppc + milex + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                allies + contiguity + colrel + kmdist + rivalry + sup_cow,
                data = dyad, family = 'binomial')
res5_f <- coeftest(model5_f, vcov. = vcovCL(model5_f, cluster = dyad$sup_cow, type = "HC0"))
res5_f <- res5_f

stargazer(res1_s,res2_s,res3_s,res4_s)
stargazer(res1_f,res2_f,res4_f,res5_f)


# rebel governance with IRT ====
model1_s <- glm(ext_sup ~ pol_irt,
                data = dyad, family = 'binomial')
res1_s <- coeftest(model1_s, vcov. = vcovCL(model1_s, cluster = dyad$sup_cow, type = "HC0"))

model2_s <- glm(ext_sup ~ soc_irt,
                data = dyad, family = 'binomial')
res2_s <- coeftest(model2_s, vcov. = vcovCL(model2_s, cluster = dyad$sup_cow, type = "HC0"))

model3_s <- glm(ext_sup ~ econ_irt,
                data = dyad, family = 'binomial')
res3_s <- coeftest(model3_s, vcov. = vcovCL(model3_s, cluster = dyad$sup_cow, type = "HC0"))

model4_s <- glm(ext_sup ~ pol_irt + soc_irt + econ_irt,
                data = dyad, family = 'binomial')
res4_s <- coeftest(model4_s, vcov. = vcovCL(model4_s, cluster = dyad$sup_cow, type = "HC0"))

model1_f <- glm(ext_sup ~ pol_irt + gdppc + milex + v2x_polyarchy + major_power,
                data = dyad, family = 'binomial')
res1_f <- coeftest(model1_f, vcov. = vcovCL(model1_f, cluster = dyad$sup_cow, type = "HC0"))

rcorr(as.matrix(dyad[,c('ext_sup','pol_rg','soc_rg','econ_rg','gdppc','milex','v2x_polyarchy','major_power')]))


model2_f <- glm(ext_sup ~ pol_irt + soc_irt + econ_irt +gdppc + milex + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91,
                data = dyad, family = 'binomial')
res2_f <- coeftest(model2_f, vcov. = vcovCL(model2_f, cluster = dyad$sup_cow, type = "HC0"))


model3_f <- glm(ext_sup ~ pol_irt  + soc_irt   + econ_irt +gdppc + milex + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                  allies + contiguity + colrel + kmdist + rivalry,
                data = dyad, family = 'binomial')
res3_f <- coeftest(model3_f, vcov. = vcovCL(model3_f, cluster = dyad$sup_cow, type = "HC0"))


model4_f <- glm(ext_sup ~ pol_irt  + soc_irt  + econ_irt +gdppc + milex + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                  allies + contiguity + colrel + kmdist + rivalry,
                data = dyad, family = 'binomial')
res4_f <- coeftest(model4_f, vcov. = vcovCL(model4_f, cluster = dyad$sup_cow, type = "HC0"))




model5_f <- glm(ext_sup ~ pol_irt  + soc_irt   + econ_irt +gdppc + milex + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                  allies + contiguity + colrel + kmdist + rivalry + sup_cow,
                data = dyad, family = 'binomial')
res5_f <- coeftest(model5_f, vcov. = vcovCL(model5_f, cluster = dyad$sup_cow, type = "HC0"))
res5_f <- res5_f

res5_f

stargazer(res1_s,res2_s,res3_s,res4_s)
stargazer(res1_f,res2_f,res4_f,res5_f)
stargazer(res5_f)

# rebel governance as summation (with split political governance) ====
model1_s <- glm(ext_sup ~ pol_rg,
                data = dyad, family = 'binomial')
res1_s <- coeftest(model1_s, vcov. = vcovCL(model1_s, cluster = dyad$sup_cow, type = "HC0"))

res1_s

model2_s <- glm(ext_sup ~ soc_rg,
                data = dyad, family = 'binomial')
res2_s <- coeftest(model2_s, vcov. = vcovCL(model2_s, cluster = dyad$sup_cow, type = "HC0"))

res2_s

model3_s <- glm(ext_sup ~ econ_rg,
                data = dyad, family = 'binomial')
res3_s <- coeftest(model3_s, vcov. = vcovCL(model3_s, cluster = dyad$sup_cow, type = "HC0"))

model4_s <- glm(ext_sup ~ pol_rg + soc_rg + econ_rg,
                data = dyad, family = 'binomial')
res4_s <- coeftest(model4_s, vcov. = vcovCL(model4_s, cluster = dyad$sup_cow, type = "HC0"))

model1_f <- glm(ext_sup ~ pol_rg_int +  pol_rg_ext + soc_rg + econ_rg + gdppc + milex + v2x_polyarchy + major_power + sup_cow,
                data = dyad, family = 'binomial')
res1_f <- coeftest(model1_f, vcov. = vcovCL(model1_f, cluster = dyad$sup_cow, type = "HC0"))


model2_f <- glm(ext_sup ~ pol_rg_int +  pol_rg_ext + soc_rg + econ_rg +gdppc + milex + v2x_polyarchy 
                + major_power + territorial +  marxist + bdeadbest + poscoldwar91,
                data = dyad, family = 'binomial')
res2_f <- coeftest(model2_f, vcov. = vcovCL(model2_f, cluster = dyad$sup_cow, type = "HC0"))



model4_f <- glm(ext_sup ~ pol_rg_int +  pol_rg_ext + soc_rg + econ_rg +gdppc + milex + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                  allies + contiguity + colrel + kmdist + rivalry,
                data = dyad, family = 'binomial')
res4_f <- coeftest(model4_f, vcov. = vcovCL(model4_f, cluster = dyad$sup_cow, type = "HC0"))
res4_f

model5_f <- glm(ext_sup ~ pol_rg_int  +  pol_rg_ext  +  soc_rg  + econ_rg +gdppc + v2x_polyarchy 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                  allies + contiguity + colrel + kmdist + rivalry + sup_cow,
                data = dyad, family = 'binomial')
res5_f <- coeftest(model5_f, vcov. = vcovCL(model5_f, cluster = dyad$sup_cow, type = "HC0"))
res5_f <- res5_f

nobs(model1_f)
nobs(model2_f)
nobs(model4_f)
nobs(model5_f)

model5_f
stargazer(res1_s,res2_s,res3_s,res4_s)
stargazer(res1_f,res2_f,res4_f,res5_f)



# split governance + ratios ====


dyad <- import('rebels_dyads_full2.csv')
dyad$sup_cow <- as.factor(dyad$ccode_a)
dyad$gdppc_a <- scale(dyad$gdppc_a)
dyad$milex_a <- scale(dyad$milex_a)
dyad$kmdist <- scale(dyad$kmdist)
dyad$bdeadbest <- scale(dyad$bdeadbest)
dyad$polity_a <- scale(dyad$polity_a)


dyad$gdppc_r <- scale(dyad$gdppc_r)
dyad$polyarchy_r <- scale(dyad$polyarchy_r)

dyad$pol_rg_ext <- dyad$Pol_AttemptIO + dyad$Pol_JoinIO + dyad$Pol_Embassy
dyad$pol_rg_int <- dyad$Pol_OrgGov + dyad$Pol_Elect + dyad$Pol_Gov + dyad$Pol_Border + dyad$Pol_ID + 
  dyad$Pol_PolWing + dyad$Pol_Media + dyad$Pol_Constitution 

model1_f <- glm(ext_sup ~ pol_rg_int +  pol_rg_ext + soc_rg + econ_rg + gdppc_r + polyarchy_r + major_power,
                data = dyad, family = 'binomial')
res1_f <- coeftest(model1_f, vcov. = vcovCL(model1_f, cluster = dyad$sup_cow, type = "HC0"))


model2_f <- glm(ext_sup ~ pol_rg_int +  pol_rg_ext + soc_rg + econ_rg +gdppc_r +  polyarchy_r 
                + major_power + territorial +  marxist + bdeadbest + poscoldwar91,
                data = dyad, family = 'binomial')
res2_f <- coeftest(model2_f, vcov. = vcovCL(model2_f, cluster = dyad$sup_cow, type = "HC0"))



model4_f <- glm(orc ~ pol_rg_int +  pol_rg_ext + soc_rg + econ_rg +gdppc_r + polyarchy_r 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                  allies + contiguity + colrel + kmdist + rivalry,
                data = dyad, family = 'binomial')
res4_f <- coeftest(model4_f, vcov. = vcovCL(model4_f, cluster = dyad$sup_cow, type = "HC0"))
summary(model4_f)

model5_f <- glm(ext_sup ~ pol_rg_int  +  pol_rg_ext  +  soc_rg  + econ_rg + gdppc_r + polyarchy_r 
                + major_power + territorial + rebstrength.num + marxist + bdeadbest + poscoldwar91 +
                  allies + contiguity + colrel + kmdist + rivalry + sup_cow,
                data = dyad, family = 'binomial')
res5_f <- coeftest(model5_f, vcov. = vcovCL(model5_f, cluster = dyad$sup_cow, type = "HC0"))
res5_f <- res5_f

res5_f
stargazer(res1_f,res2_f,res4_f,res5_f)

# Correlations ====
reb_full <- import('rebel_governance.csv')

pol <- rcorr(as.matrix(reb_full[,c("Pol_OrgGov", "Pol_Elect", "Pol_Gov", "Pol_Border", "Pol_ID", "Pol_PolWing", "Pol_AttemptIO", 
                  "Pol_JoinIO", "Pol_Embassy", "Pol_Media", "Pol_Constitution", "Pol_Other")]))

soc <- rcorr(as.matrix(reb_full[,c( "Soc_Edu", "Soc_Health", "Soc_Infra", "Soc_Trans", "Soc_Law", "Soc_Sec", 
                                    "Soc_Jus", "Soc_House", "Soc_Rep", "Soc_Aid", "Soc_Other")]))

econ <- rcorr(as.matrix(reb_full[,c( "Econ_Currency", "Econ_IllegalNet", "Econ_NegResource", "Econ_Treaty", "Econ_Tax", "Econ_Other")]))


pol <- rcorr(as.matrix(dyad[,c('ext_sup',"Pol_OrgGov", "Pol_Elect", "Pol_Gov", "Pol_Border", "Pol_ID", "Pol_PolWing", "Pol_AttemptIO", 
                                   "Pol_JoinIO", "Pol_Embassy", "Pol_Media", "Pol_Constitution", "Pol_Other")]))

soc <- rcorr(as.matrix(dyad[,c( "Soc_Edu", "Soc_Health", "Soc_Infra", "Soc_Trans", "Soc_Law", "Soc_Sec", 
                                    "Soc_Jus", "Soc_House", "Soc_Rep", "Soc_Aid", "Soc_Other")]))

econ <- rcorr(as.matrix(dyad[,c( "Econ_Currency", "Econ_IllegalNet", "Econ_NegResource", "Econ_Treaty", "Econ_Tax", "Econ_Other")]))

# CLOGIT ====
library(survival)

data <- import('rebel_dyad_choice.csv')
data$kmdist <- scale(data$kmdist)
data$bdeadbest <- scale(data$bdeadbest)
data$polyarchy_r <- scale(data$polyarchy_r)
data$gdppc_r <- scale(data$gdppc_r)
data$pol_rg_ext <- data$Pol_AttemptIO + data$Pol_JoinIO + data$Pol_Embassy
data$pol_rg_int <- data$Pol_OrgGov + data$Pol_Elect + data$Pol_Gov + data$Pol_Border + data$Pol_ID + 
  data$Pol_PolWing + data$Pol_Media + data$Pol_Constitution 

export(data, 'rebel_choice.csv')

data$group <- paste(data$ccode_a,data$year, sep = '-')


m1 <- clogit(ext_sup ~ pol_rg_int +  pol_rg_ext + soc_rg 
             + econ_rg +gdppc_r + polyarchy_r + strata(group),data = data)

summary(m1)



