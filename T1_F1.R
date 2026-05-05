p = 500
source("T123_setting.R")



ME1 = cbind(ME_11,ME_21,ME_31,ME_41,ME_51) * 100
ME2 = cbind(ME_12,ME_22,ME_32,ME_42,ME_52) * 100
ME3 = cbind(ME_13,ME_23,ME_33,ME_41,ME_53) * 100

par(mfrow=c(3,1))
boxplot(ME1, names = rep(c("(2.7)","(2.8)","(2.9)"),5), main = "Case 1", cex.main = 2,cex.axis = 1.2)
boxplot(ME2, names = rep(c("(2.7)","(2.8)","(2.9)"),5), main = "Case 2", cex.main = 2,cex.axis = 1.2)
boxplot(ME3, names = rep(c("(2.7)","(2.8)","(2.9)"),5), main = "Case 3", cex.main = 2,cex.axis = 1.2)















