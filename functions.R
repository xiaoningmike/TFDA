library(MASS)
library(glasso)
library(glmnet)

AR = function(r, p)
{
	cov_design = array(0, dim = c(p,p))
	for(i in 1:p)
	{
		for(j in 1:i)
      	{
   			cov_design[i,j] = r^(abs(i-j))
			if(abs(cov_design[i,j]) < 1e-3)
			{
				cov_design[i,j] = 0
			}
			cov_design[j,i] = cov_design[i,j]
      	}
	}
	return(cov_design)
}


CS = function(r, p, q)
{
	if(q > p)
	{
		print("q should be less than or equal to p")
		break
	}
	cov_design = diag(rep(1,p))
	for(i in 1:q)
	{
   		for(j in 1:q)
   		{
			if(i == j){cov_design[i,j] = 1}
      		else{cov_design[i,j] = r}
   		}
	}
	return(cov_design)
}


MA = function(r, p)
{
	if(length(r) > p-1)
	{
		print("N should be less than or equal to p-1 OR length of vector is not equal to N")
		break
	}
	cov_design = diag(rep(1,p))
	for(j in 1:length(r))
	{
   		for(i in (j+1):p)
   		{
			cov_design[i, i-j] = r[j]
			cov_design[i-j, i] = r[j]
   		}
	}
	return(cov_design)
}


case3 = function(p)
{
	T = diag(p)
	D = T
	for(i in 1:(p-1))
	{
		T[i+1, i] = 0.8
	}
	for(i in 1:(p-2))
	{
		T[i+2, i] = 0.6
	}
	return(t(T) %*% D %*% T)
}


## weight: a character variable： "inverse", "exponential", "adaboost"
MA_LDA = function(Y, label, test_data, test_data_label, weight = "adaboost", nfolds = 3, multiple = 6)
{
	Y1 = Y[label == 0,]		
	Y2 = Y[label == 1,]
	
	p = ncol(Y1)
	n_obs1 = nrow(Y1)			
	n_obs2 = nrow(Y2)			
	n = n_obs1 + n_obs2

	diff = rep(NA, p)
	for(i in 1:p)
	{	
		diff[i] = t.test(Y1[,i], Y2[,i], alternative = "two.sided")$statistic
	}

	sel = order(abs(diff), decreasing = TRUE)   

	X1_obs = Y1[, sel]
	X2_obs = Y2[, sel]
	X_obs = rbind(X1_obs, X2_obs)			 
	
	M = floor(multiple * sqrt(n))
	ME_validation = matrix(NA, nrow = nfolds, ncol = M)

	group = sample(1:nfolds, n_obs1+n_obs2, replace=T)
	for(j in 1:nfolds)
	{
		index_train = sort(which(group != j))
		index_X1_train = index_train[index_train <= n_obs1]
		index_X2_train = index_train[index_train > n_obs1]
			
		X1_train = X_obs[index_X1_train,]		
		X2_train = X_obs[index_X2_train,]		

		n_train1 = nrow(X1_train)				
		n_train2 = nrow(X2_train)

		mu1_train_hat = colMeans(X1_train)		
		mu2_train_hat = colMeans(X2_train)		

		for(i in 2:(M+1))
		{
			MA_validation = X_obs[-index_train, 1:i]		
			MA_validation_label = c(rep(0, n_obs1 - n_train1), rep(1, n_obs2 - n_train2))	

			sigma_hat = (cov(X1_train[,1:i])*(n_train1-1) + cov(X2_train[,1:i])*(n_train2-1))/(n_train1 + n_train2 - 2)

			rule_h = log(n_train1 / n_train2) + t(t(MA_validation) - 0.5*(mu1_train_hat[1:i] + mu2_train_hat[1:i])) %*% solve(sigma_hat) %*% (mu1_train_hat[1:i] - mu2_train_hat[1:i])
			validation_label_est = ifelse(rule_h > 0, 0, 1)
			ME_validation[j, i-1] = mean(abs(validation_label_est - MA_validation_label))
		}
	}
	ME_CV = colMeans(ME_validation)

	if(weight == "exponential")
	{
		weight = exp(-ME_CV) / sum(exp(-ME_CV))
	}
	else if(weight == "inverse")
	{
		weight = (ME_CV + 1e-10)^(-1) / sum((ME_CV + 1e-10)^(-1))
	}
	else if(weight == "adaboost")
	{
		temp = 0.5*log((1 - ME_CV - 1e-10) / (ME_CV + 1e-10))
		temp[temp < 0] = 0		
		weight = temp / sum(temp)
	}

	X_test = test_data[,sel]				 
	mu1_hat = colMeans(X1_obs)				
	mu2_hat = colMeans(X2_obs)
	label_pred = matrix(NA, ncol= nrow(test_data), nrow = M)
	for(i in 2:(M+1))
	{
		sigma_hat = (cov(X1_obs[,1:i])*(n_obs1-1) + cov(X2_obs[,1:i])*(n_obs2-1))/(n_obs1 + n_obs2 - 2)

		rule_h = log(n_obs1 / n_obs2) + t(t(X_test[,1:i]) - 0.5*(mu1_hat[1:i] + mu2_hat[1:i])) %*% solve(sigma_hat) %*% (mu1_hat[1:i] - mu2_hat[1:i])
		label_pred[i-1,] = ifelse(rule_h > 0, 0, 1)
	}
	prob_est = colSums(label_pred * weight)
	label_est = ifelse(prob_est < 0.5, 0, 1) 
	ME = mean(abs(label_est - test_data_label))

	return(ME)
}


n_obs1 = 80			
n_obs2 = 120			
n = n_obs1 + n_obs2
n_test1 = 200			
n_test2 = 200	

