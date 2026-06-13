library(lme4)
library(rio)
library(sandwich)
library(lmtest)
library(readxl)
library(dplyr)
library(psych)
library(lubridate)
#library(Hmisc)
library(survival)
library(ggplot2)
library(lmerTest)
library(Hmisc)



data1 <- import('data1s.csv')
data1$kmdist <- scale(data1$kmdist)
data1$bdeadbest <- scale(data1$bdeadbest)
data1$polyarchy_r <- scale(data1$polyarchy_r)
data1$gdp_r <- scale(data1$gdp_r)
data1$group <- paste(data1$ccode_a,data1$year, sep = '-')



m1 <- clogit(ext_sup ~ pol_rg_int +  pol_rg_ext + soc_rg 
             + econ_rg + gdp_r + polyarchy_r + strata(group) + time1 + time2 + time3, data = data1)

summary(m1)

# model 2
data2 <- import('data2.csv')
data2$kmdist <- scale(data2$kmdist)
data2$bdeadbest <- scale(data2$bdeadbest)
data2$polyarchy_r <- scale(data2$polyarchy_r)
data2$gdp_r <- scale(data2$gdp_r)
data2$group <- paste(data2$ccode_a,data2$year, sep = '-')

ML2_vars <- c("Soc_Edu", "Soc_Aid", "Soc_Health", "Soc_Infra", "Soc_Sec")
ML3_vars <- c("Pol_Elect", "Pol_Gov", "Econ_Tax", "Soc_Law", "Soc_Sec", "Soc_Jus")
ML4_vars <- c("Pol_OrgGov", "Pol_JoinIO", "Pol_Embassy")
ML5_vars <- c("Pol_Border", "Econ_Currency", "Econ_NegResource", "Econ_Treaty")
ML1_vars <- c("Pol_ID", "Soc_House")
ML6_vars <- c("Pol_Border", "Soc_Trans")
ML7_vars <- c("Pol_Constitution", "Econ_IllegalNet")

# Compute sums for each factor group and assign them to new columns in data2
data2$ML2 <- rowSums(data2[, ML2_vars], na.rm = TRUE)
data2$ML3 <- rowSums(data2[, ML3_vars], na.rm = TRUE)
data2$ML4 <- rowSums(data2[, ML4_vars], na.rm = TRUE)
data2$ML5 <- rowSums(data2[, ML5_vars], na.rm = TRUE)
data2$ML1 <- rowSums(data2[, ML1_vars], na.rm = TRUE)
data2$ML6 <- rowSums(data2[, ML6_vars], na.rm = TRUE)
data2$ML7 <- rowSums(data2[, ML7_vars], na.rm = TRUE)

m2 <- clogit(ext_sup ~ ML1 + ML2 + ML3 + ML4 + ML5 + ML6 + ML7 +
               + gdp_r + polyarchy_r +  territorial + rebel_count 
                + marxist + bdeadbest + strata(group)  + time1 + time2 + time3,data = data2)

m3 <- clogit(ext_sup ~ pol_rg_int +  pol_rg_ext + soc_rg 
             + econ_rg + gdp_r + polyarchy_r +  territorial + rebel_count + strata(group)  + time1 + time2 + time3 + time_c + time_c2 + time_c3,data = data1)

data3$group <- paste(data3$ccode_a,data3$year, sep = '-')

m3 <- clogit(ext_sup ~  pol_rg_int + pol_rg_ext + soc_rg + econ_rg + territorial + rebel_count + marxist + bdeadbest +
               time1 + time2 + time3  + polyarchy_r + gdp_r + allies + contiguity + rivalry + kmdist +
               time_c + time_c2 + time_c + strata(group),data = data3)

summary(m3)
logLik(m3)
# model 3

data3 <- import('data3.csv')
data3$kmdist <- scale(data3$kmdist)
data3$bdeadbest <- scale(data3$bdeadbest)
data3$polyarchy_r <- scale(data3$polyarchy_r)
data3$gdp_r <- scale(data3$gdp_r)
data3$group <- paste(data3$ccode_a,data3$year, sep = '-')

data3$deleg <- 0
data3$orc <- 0

data3[(data3$ext_x == 1) | (data3$ext_p == 1) | (data3$ext_y == 1) | (data3$ext_t == 1) | (data3$ext_l == 1),'deleg'] <- 1
data3[(data3$ext_w == 1) | (data3$ext_m == 1) | (data3$ext_f == 1) | (data3$ext_i == 1), 'orc'] <- 1

m3 <- clogit(ext_sup ~ pol_rg_int +  pol_rg_ext + soc_rg 
             + econ_rg + gdp_r + polyarchy_r +  territorial + rebel_count 
             + marxist + allies + contiguity + colrel + kmdist + rivalry
             + bdeadbest + strata(group)  + time1 + time2 + time3 + pol_rg_int*time1 + 
               pol_rg_int*time2 + pol_rg_int*time3,data = data3)

m3 <- clogit(ext_sup ~ Pol_Flag + Pol_OrgGov + Pol_Elect + 
               Pol_Gov + Pol_Border + Pol_ID + Pol_PolWing + Pol_AttemptIO +   
               Pol_JoinIO + Pol_Embassy + Pol_Media + Pol_Constitution + Pol_Other + strata(group),data = data3)



summary(m3)
nrow(spec)

summary(spec)


