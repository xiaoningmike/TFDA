source("functions.R")

sensitive = function(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)
{
	ME = matrix(0, nrow = nrep, ncol = 7)
	colnames(ME) = c("0.5","1","2","4","6","7","8")
	for(w in 1:nrep)
	{
		Y1 = Data1[,,w]
		Y2 = Data2[,,w]

		Y = rbind(Y1[1:n_obs1,], Y2[1:n_obs2,])
		label = c(rep(0, n_obs1), rep(1, n_obs2))
		test.data = rbind(Y1[(n_obs1+1):(n_obs1 + n_test1),], Y2[(n_obs2+1):(n_obs2 + n_test2),])
		test.data_label = c(rep(0, n_test1), rep(1, n_test2))

		ME[w,1] = MA_LDA(Y, label, test.data, test.data_label, weight="adaboost", multiple = 0.5)
		ME[w,2] = MA_LDA(Y, label, test.data, test.data_label, weight="adaboost", multiple = 1)
		ME[w,3] = MA_LDA(Y, label, test.data, test.data_label, weight="adaboost", multiple = 2)
		ME[w,4] = MA_LDA(Y, label, test.data, test.data_label, weight="adaboost", multiple = 4)
		ME[w,5] = MA_LDA(Y, label, test.data, test.data_label, weight="adaboost", multiple = 6)
		ME[w,6] = MA_LDA(Y, label, test.data, test.data_label, weight="adaboost", multiple = 7)
		ME[w,7] = MA_LDA(Y, label, test.data, test.data_label, weight="adaboost", multiple = 8)				
	}
	return(ME)
}

p = 500
Sigma = MA(c(0.7,0.5,0.3,0.2), p)
## setting 1		
mu2_true = c(rep(1,50), rep(0,p-50))
nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}
ME_p500_mu1 = sensitive(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)


## setting 2		
num_nonzero = 100
mu2_true = rep(0,p)
mu2_true[sample(1:p, num_nonzero)] = runif(num_nonzero)
nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}
ME_p500_mu2 = sensitive(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)


## setting 3	
mu2_true = rep(0,p)
mu2_true[1:50] = rnorm(50, 0, 0.5)
mu2_true[(p-49):p] = rnorm(50, 0, 0.5)
nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}
ME_p500_mu3 = sensitive(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)



p = 1000
Sigma = MA(c(0.7,0.5,0.3,0.2), p)
## setting 1	
mu2_true = c(rep(1,50), rep(0,p-50))
nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}
ME_p1000_mu1 = sensitive(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)


##  setting 2		
num_nonzero = 100
mu2_true = rep(0,p)
mu2_true[sample(1:p, num_nonzero)] = runif(num_nonzero)
nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}
ME_p1000_mu2 = sensitive(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)


## setting 3		
mu2_true = rep(0,p)
mu2_true[1:50] = rnorm(50, 0, 0.5)
mu2_true[(p-49):p] = rnorm(50, 0, 0.5)
nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}
ME_p1000_mu3 = sensitive(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)



p = 1500
Sigma = MA(c(0.7,0.5,0.3,0.2), p)
## setting 1		
mu2_true = c(rep(1,50), rep(0,p-50))
nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}
ME_p1500_mu1 = sensitive(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)


## setting 2		
num_nonzero = 100
mu2_true = rep(0,p)
mu2_true[sample(1:p, num_nonzero)] = runif(num_nonzero)
nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}
ME_p1500_mu2 = sensitive(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)


## setting 3		
mu2_true = rep(0,p)
mu2_true[1:50] = rnorm(50, 0, 0.5)
mu2_true[(p-49):p] = rnorm(50, 0, 0.5)
nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}
ME_p1500_mu3 = sensitive(Data1, Data2, n_obs1, n_obs2, n_test1, n_test2, nrep)



W = c(0.5, 1, 2, 4, 6, 7, 8)
par(mfrow = c(1,3))
plot(W, colMeans(ME_p500_mu1)*100, main = expression(paste("p = 500, ", Sigma[1])), cex.main = 2, cex.lab = 1.5, type = 'b', ylab="", ylim=c(0,15), xaxt = "n")
axis(side = 1, at = W, labels = W, cex.axis = 1.3)
lines(W, colMeans(ME_p500_mu2)*100, type = 'b', col = 2, lty = 2)
lines(W, colMeans(ME_p500_mu3)*100, type = 'b', col = 4, lty = 3, lwd = 2)

plot(W, colMeans(ME_p1000_mu1)*100, main = expression(paste("p = 1000, ", Sigma[1])), cex.main = 2, cex.lab = 1.5, type = 'b', ylab="", ylim=c(0,15), xaxt = "n")
axis(side = 1, at = W, labels = W, cex.axis = 1.3)
lines(W, colMeans(ME_p1000_mu2)*100, type = 'b', col = 2, lty = 2)
lines(W, colMeans(ME_p1000_mu3)*100, type = 'b', col = 4, lty = 3, lwd = 2)

plot(W, colMeans(ME_p1500_mu1)*100, main = expression(paste("p = 1500, ", Sigma[1])), cex.main = 2, cex.lab = 1.5, type = 'b', ylab="", ylim=c(0,15), xaxt = "n")
axis(side = 1, at = W, labels = W, cex.axis = 1.3)
lines(W, colMeans(ME_p1500_mu2)*100, type = 'b', col = 2, lty = 2)
lines(W, colMeans(ME_p1500_mu3)*100, type = 'b', col = 4, lty = 3, lwd = 2)



