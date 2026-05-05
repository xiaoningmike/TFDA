source("functions.R")

p = 1500
num_nonzero = 100
mu2_true = rep(0,p)
mu2_true[sample(1:p, num_nonzero)] = runif(num_nonzero)


## scenario 1 and 2
Sigma1 = diag(p)		
Sigma2 = AR(0.6, p)
source("T5.R")


## scenario 1 and 3
Sigma1 = diag(p)		
Sigma2 = case3(p)
source("T5.R")

## scenario 1 and 4
Sigma1 = diag(p)		
Sigma2 = CS(0.6, p, 0.1*p)	
source("T5.R")

## scenario 1 and 5
Sigma1 = diag(p)		
Sigma2 = MA(c(0.7,0.5,0.3,0.2), p)
source("T5.R")

## scenario 2 and 3
Sigma1 = AR(0.6, p)	
Sigma2 = case3(p)
source("T5.R")

## scenario 2 and 4
Sigma1 = AR(0.6, p)	
Sigma2 = CS(0.6, p, 0.1*p)	
source("T5.R")

## scenario 2 and 5
Sigma1 = AR(0.6, p)	
Sigma2 = MA(c(0.7,0.5,0.3,0.2), p)
source("T5.R")

## scenario 3 and 4
Sigma1 = case3(p)	
Sigma2 = CS(0.6, p, 0.1*p)	
source("T5.R")

## scenario 3 and 5
Sigma1 = case3(p)	
Sigma2 = MA(c(0.7,0.5,0.3,0.2), p)
source("T5.R")

## scenario 4 and 5
Sigma1 = CS(0.6, p, 0.1*p)	
Sigma2 = MA(c(0.7,0.5,0.3,0.2), p)
source("T5.R")



