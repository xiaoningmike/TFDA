nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma)		
}


ME = matrix(0, nrow = nrep, ncol = 3)
colnames(ME) = c("(2.7)","(2.8)","TFDA")
for(w in 1:nrep)
{
	Y1 = Data1[,,w]
	Y2 = Data2[,,w]

	Y = rbind(Y1[1:n_obs1,], Y2[1:n_obs2,])
	label = c(rep(0, n_obs1), rep(1, n_obs2))
	test.data = rbind(Y1[(n_obs1+1):(n_obs1 + n_test1),], Y2[(n_obs2+1):(n_obs2 + n_test2),])
	test.data_label = c(rep(0, n_test1), rep(1, n_test2))

	ME[w,1] = MA_LDA(Y, label, test.data, test.data_label, weight="inverse")
	ME[w,2] = MA_LDA(Y, label, test.data, test.data_label, weight = "exponential")
	ME[w,3] = MA_LDA(Y, label, test.data, test.data_label, weight="adaboost")
}

print(colMeans(ME*100))
print(apply(ME*100,2,sd)/sqrt(nrep))





