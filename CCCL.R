library(rio)
library(tidyr)
library(xtable)
options(scipen = 999)

data1 <- import('data1.csv')
data1$kmdist <- scale(data1$kmdist)
data1$bdeadbest <- scale(data1$bdeadbest)
data1$polyarchy_r <- scale(data1$polyarchy_r)
data1$gdp_r <- scale(data1$gdp_r)


data1$time3

data2 <- import('data2.csv')
data2$kmdist <- scale(data2$kmdist)
data2$bdeadbest <- scale(data2$bdeadbest)
data2$polyarchy_r <- scale(data2$polyarchy_r)
data2$gdp_r <- scale(data2$gdp_r)



data3 <- import('data3.csv')
data3$kmdist <- scale(data3$kmdist)
data3$bdeadbest <- scale(data3$bdeadbest)
data3$polyarchy_r <- scale(data3$polyarchy_r)
data3$gdp_r <- scale(data3$gdp_r)





#this function programs the likelihood
#beta is the coefficient vector for both equations
#data is a dataset with the first element (column) as voter's identification number, the second element (column) as voter's party choice
#the third element is the matrix of the first equation variables
#the fourth element is the constant plus the matrix of the second equation variables
#division is the division number that separates first equation parameters from the second one

logit.cccl <- function(beta, data, division) {
  #I decided to eschew loops as vector operations work a bit faster in R
  #first, let's get X_ij*beta for every observation
  betas <- data[,3:(division + 2)]%*%beta[1:division]
  #next, let's get -Z_ij*gamma for every observation
  gammas <- -data[,(division+3):(length(beta)+2)]%*%beta[(division+1):length(beta)]
  #take the log of 1 + exp(-Z_ij*gamma), as was done in the formula; note that constant is included as the column of 1s into
  #this second equation
  second_term <- log(1 + exp(gammas))
  #to compute sums for every voter, first we point-wise multiply exp(X_ij)*(1 + exp(-Z_ij*gamma))^(-1)
  #this gives us the values for every voter-party pair in the data that we can use to compute voter-specific sums
  third_term <- exp(betas)*(1/(1 + exp(gammas)))
  #initialize the dataset with first half of the likelihood calculations done
  data_1 <- data.frame('id' = data[,1], 'y' = data[,2], first_half = betas - second_term)
  #now we only need to get voter-specific sums
  data_2 <- data.frame('id' = data[,1], 'y' = data[,2], 'to_sum' = third_term)
  #which we do by using the function aggregate to sum the variable third_term for every voter
  to_merge <- aggregate(data_2$to_sum, by = list(id = data_2$id), FUN = sum)
  #merge computed voter-specific sums back
  data_1 <- merge(data_1, to_merge, by=c('id'))
  #now we only need to subtract log of the computed sums from the first half and multiply these values by the dependent variable
  #to make sure that we are summing log-likelihoods for observations that correspond to the actual party choice, as per the formula
  #data_1[,'x'] is due to idiosyncratic characteristics of aggregate function, as computed variable is always called x
  #by this function for some reason
  return(-sum((data_1[,'first_half'] - log(data_1[,'x']))*data_1[,'y']))
}

# rebel + data
# rebel_full + data
# rebel + ratios
# rebel_full + all



#define the data to use in the model estimation
dataset1 <- cbind(data1$id, data1$ext_sup, data1$pol_rg_int,data1$pol_rg_ext,data1$soc_rg,data1$econ_rg,data1$time1,data1$time2,data1$time3, 1, data1$polyarchy_r, data1$gdp_r, data1$time_c,data1$time_c2,data1$time_c3)
dataset2 <- cbind(data2$id, data2$ext_sup, data2$pol_rg_int,data2$pol_rg_ext,data2$soc_rg,data2$econ_rg, data2$territorial,data2$rebel_count, data2$marxist,data2$bdeadbest,data2$time1,data2$time2,data2$time3, 1, data2$polyarchy_r, data2$gdp_r,data2$time_c,data2$time_c2,data2$time_c3)
dataset3 <- cbind(data3$id, data3$ext_sup, data3$pol_rg_int,data3$pol_rg_ext,data3$soc_rg,data3$econ_rg, data3$territorial,data3$rebel_count, data3$marxist,data3$bdeadbest,data3$time1,data3$time2,data3$time3, 1, data3$polyarchy_r, data3$gdp_r,data3$allies, data3$contiguity,data3$rivalry,data3$kmdist,data3$time_c,data3$time_c2,data3$time_c3)

parnames1 <- c("pol_rg_int","pol_rg_ext","soc_rg","econ_rg",'time1','time2','time3', 'intercept', 'democracy_ratio','gdp_ratio','time1c','time2c','time3c')
parnames2 <- c("pol_rg_int","pol_rg_ext","soc_rg","econ_rg", "territorial","rebel_count", "marxist","deaths",'time1','time2','time3','intercept','democracy_ratio','gdp_ratio','time1c','time2c','time3c')
parnames3 <- c("pol_rg_int","pol_rg_ext","soc_rg","econ_rg", "territorial","rebstrength.num", "marxist","bdeadbest",'time1','time2','time3','intercept', 'democracy_ratio','gdp_ratio',"allies", "contiguity","rivalry","kmdist",'time1c','time2c','time3c')

dataset1
#use optim function to get the estimates
output1 <- optim(rep(1, times = ncol(dataset1)-2), logit.cccl, 
                method = 'BFGS', hessian = TRUE, data=dataset1, division = 7,control = list(maxit = 10000))

output2 <- optim(rep(1, times = ncol(dataset2)-2), logit.cccl, 
                method = 'L-BFGS-B', hessian = TRUE, data=dataset2, division = 11,control = list(maxit = 10000))


output3 <- optim(rep(1, times = ncol(dataset3)-2), logit.cccl, 
                method = 'L-BFGS-B', hessian = TRUE, data=dataset3, division = 14,control = list(maxit = 10000))


#test whether converged or not (TRUE means converged)
output1$convergence == 0
output2$convergence == 0
output3$convergence == 0

#check whether parameters are the same as in the paper - they mostly are, except for some very minor differences
output1$par 
output2$par 
output3$par
#get the standard errors - also very similar; we can use them to test hypotheses and construct confidence intervals
t_hessian1 <- solve(output1$hessian)
t_hessian2 <- solve(output2$hessian)
t_hessian3 <- solve(output3$hessian)

se1 <- sqrt(diag(t_hessian1))
se2 <- sqrt(diag(t_hessian2))
se3 <- sqrt(diag(t_hessian3))






z_score1 <- output1$par/se1
z_score2 <- output2$par/se2
z_score3 <- output3$par/se3

pval1 <- sapply(z_score1, function(x) 2*(1-pnorm(q = abs(x))))
pval2 <- sapply(z_score2, function(x) 2*(1-pnorm(q = abs(x))))
pval3 <- sapply(z_score3, function(x) 2*(1-pnorm(q = abs(x))))


table(as.matrix(parnames2,output2$par,se2,pval2))
m1 <- data.frame(parameter = parnames1,coef = output1$par,SE = se1, pvalue = pval1)
m2 <- data.frame(parameter = parnames2,coef = output2$par,SE = se2, pvalue = pval2)
m3 <- data.frame(parameter = parnames3,coef = output3$par,SE = se3, pvalue = pval3)





