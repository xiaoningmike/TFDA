nrep = 50
Data1 = array(0, dim=c(n_obs1 + n_test1, p, nrep))
Data2 = array(0, dim=c(n_obs2 + n_test2, p, nrep))
for(w in 1:nrep)
{
	Data1[,,w] = mvrnorm(n_obs1 + n_test1, rep(0,p), Sigma1)		
	Data2[,,w] = mvrnorm(n_obs2 + n_test2, mu2_true, Sigma2)		
}


ME = rep(0, nrep)
for(w in 1:nrep)
{
	Y1 = Data1[,,w]
	Y2 = Data2[,,w]

	Y = rbind(Y1[1:n_obs1,], Y2[1:n_obs2,])
	label = c(rep(0, n_obs1), rep(1, n_obs2))
	test.data = rbind(Y1[(n_obs1+1):(n_obs1 + n_test1),], Y2[(n_obs2+1):(n_obs2 + n_test2),])
	test.data_label = c(rep(0, n_test1), rep(1, n_test2))

	ME[w] = MA_LDA(Y, label, test.data, test.data_label, weight="adaboost")
}

print(mean(ME*100))
print(sd(ME*100)/sqrt(nrep))





