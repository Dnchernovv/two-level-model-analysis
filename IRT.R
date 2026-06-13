library(rstan)
library(rio)


rebgov <- import('rebel_governance.csv')

polgov <- rebgov[, grepl('Pol_', names(rebgov))]
polgov <- cbind(rebgov[,c('Year','actorid')],polgov)
polgov <- na.omit(polgov)


polgov[,3:ncol(polgov)]

polgov <- polgov[1:100,]


irt_model <- "
data {
  int<lower=0> N; // group year
  int<lower=0> I; // Number of items (reb gov params)
  int<lower=0, upper=1> responses[N, I]; // Responses data matrix
}
parameters {
  vector[I] alpha; // Item discriminations
  vector[I] beta; // Item difficulties
  real theta[N]; // Student abilities
}
model {
  for (n in 1:N) {
    theta[n] ~ normal(0, 1); // Prior 
    for (i in 1:I) {
      responses[n, i] ~ bernoulli_logit(alpha[i] * (theta[n] - beta[i]));
    }
  }
  alpha ~ normal(0, 1);
  beta ~ normal(0, 1);
  theta ~ normal(0, 1);
}
"



stan_data <- list(
  N = nrow(polgov),
  I = ncol(polgov[,3:ncol(polgov)]),
  responses = as.matrix(polgov[,3:ncol(polgov)])
)


stan_model <- stan_model(model_code = irt_model)
fit <- sampling(stan_model, data = stan_data, chains = 8, iter = 1500, cores = 1, verbose = T,
                refresh = 1)

library(ltm)
library(mirt)
print(fit)

item_params <- extract(fit)$theta

extract(fit)
get_posterior_mean(fit)[11:60,'mean-all chains']

as.vector(get_posterior_mean(fit)[11:60,'mean-all chains'])

df$irt_response <- get_posterior_mean(fit)[11:60,'mean-all chains']
