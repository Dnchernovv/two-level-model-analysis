library(psych)
library(lavaan)
library(rio)
library(dplyr)
library(tidyr)
library(haven)
library(labelled)

reb_full <- import('rebel_governance.csv')


m1lavp <- "x =~ Pol_OrgGov + Pol_Elect + Pol_Gov + Pol_Border + Pol_ID + Pol_Media +Pol_Constitution"
m1lavs <- "x =~ Soc_Edu + Soc_Health + Soc_Infra + Soc_Trans + Soc_Law + Soc_Sec + 
                                    Soc_Jus + Soc_House + Soc_Rep + Soc_Aid + Soc_Other"

res1p <- cfa(m1lavp, data = reb_full)
res1s <- cfa(m1lavs, data = reb_full)

reb_full <- reb_full %>% select('Pol_Border','Pol_Elect','Pol_Gov','Pol_ID','Pol_OrgGov',"Pol_PolWing", "Pol_AttemptIO", "Pol_JoinIO", "Pol_Embassy", "Pol_Media", 
                      "Pol_Constitution", "Econ_Currency", "Econ_IllegalNet", 
                      "Econ_NegResource", "Econ_Treaty", "Econ_Tax", "Soc_Edu",'Soc_House','Soc_Rep','Soc_Aid',
                      "Soc_Health", "Soc_Infra", "Soc_Trans", "Soc_Law", "Soc_Sec", "Soc_Jus")

scree(reb_full)

reb_full <- reb_full %>% drop_na()

fit <- fa(reb_full, nfactors = 7, rotate="oblimin", fm = 'ml')


print(fit$loadings,)

# Convert loadings to a matrix
loadings_matrix <- as.matrix(fit$loadings)

# Set threshold for factor loadings
threshold <- 0.3

# Identify variables with loadings above the threshold for each factor
factor_variables <- apply(loadings_matrix, 2, function(x) {
  names(x)[abs(x) > threshold]  # Variables with loadings > threshold
})

# Print variables belonging to each factor
factor_variables

summary(res1s)
fitmeasures(res1s)

rgd <- read_stata('MAS_Book_Main.dta')

rgd$conflict

var_label(rgd)
rgd %>% select(side_b, rev)

export(rgd, 'rgd.xlsx')
