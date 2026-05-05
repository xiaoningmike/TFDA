source("functions.R")

## scenario 1 and setting 1
Sigma = diag(p)		
mu2_true = c(rep(1,50), rep(0,p-50))
source("T123.R")
ME_11 = ME


## scenario 1 and setting 2
Sigma = diag(p)		
num_nonzero = 100
mu2_true = rep(0,p)
mu2_true[sample(1:p, num_nonzero)] = runif(num_nonzero)
source("T123.R")
ME_12 = ME


## scenario 1 and setting 3
Sigma = diag(p)		
mu2_true = rep(0,p)
mu2_true[1:50] = rnorm(50, 0, 0.5)
mu2_true[(p-49):p] = rnorm(50, 0, 0.5)
source("T123.R")
ME_13 = ME


## scenario 2 and setting 1
Sigma = AR(0.6, p)		
mu2_true = c(rep(1,50), rep(0,p-50))
source("T123.R")
ME_21 = ME


## scenario 2 and setting 2
Sigma = AR(0.6, p)	
num_nonzero = 100
mu2_true = rep(0,p)
mu2_true[sample(1:p, num_nonzero)] = runif(num_nonzero)
source("T123.R")
ME_22 = ME


## scenario 2 and setting 3
Sigma = AR(0.6, p)		
mu2_true = rep(0,p)
mu2_true[1:50] = rnorm(50, 0, 0.5)
mu2_true[(p-49):p] = rnorm(50, 0, 0.5)
source("T123.R")
ME_23 = ME


## scenario 3 and setting 1
Sigma = case3(p)		
mu2_true = c(rep(1,50), rep(0,p-50))
source("T123.R")
ME_31 = ME


## scenario 3 and setting 2
Sigma = case3(p)	
num_nonzero = 100
mu2_true = rep(0,p)
mu2_true[sample(1:p, num_nonzero)] = runif(num_nonzero)
source("T123.R")
ME_32 = ME


## scenario 3 and setting 3
Sigma = case3(p)		
mu2_true = rep(0,p)
mu2_true[1:50] = rnorm(50, 0, 0.5)
mu2_true[(p-49):p] = rnorm(50, 0, 0.5)
source("T123.R")
ME_33 = ME


## scenario 4 and setting 1
Sigma = CS(0.6, p, 0.1*p)		
mu2_true = c(rep(1,50), rep(0,p-50))
source("T123.R")
ME_41 = ME


## scenario 4 and setting 2
Sigma = CS(0.6, p, 0.1*p)		
num_nonzero = 100
mu2_true = rep(0,p)
mu2_true[sample(1:p, num_nonzero)] = runif(num_nonzero)
source("T123.R")
ME_42 = ME


## scenario 4 and setting 3
Sigma = CS(0.6, p, 0.1*p)		
mu2_true = rep(0,p)
mu2_true[1:50] = rnorm(50, 0, 0.5)
mu2_true[(p-49):p] = rnorm(50, 0, 0.5)
source("T123.R")
ME_43 = ME


## scenario 5 and setting 1
Sigma = MA(c(0.7,0.5,0.3,0.2), p)	
mu2_true = c(rep(1,50), rep(0,p-50))
source("T123.R")
ME_51 = ME


## scenario 5 and setting 2
Sigma = MA(c(0.7,0.5,0.3,0.2), p)	
num_nonzero = 100
mu2_true = rep(0,p)
mu2_true[sample(1:p, num_nonzero)] = runif(num_nonzero)
source("T123.R")
ME_52 = ME


## scenario 5 and setting 3
Sigma = MA(c(0.7,0.5,0.3,0.2), p)		
mu2_true = rep(0,p)
mu2_true[1:50] = rnorm(50, 0, 0.5)
mu2_true[(p-49):p] = rnorm(50, 0, 0.5)
source("T123.R")
ME_53 = ME



