getwd()
#setwd("C:/Users/User/OneDrive/Desktop/DISSERTATION")
data1=read.csv("data/usd_ind.csv");data1
data=ts(data1);data
year=data1[,1]
ind=data1[,2]
pak=data1[,3]

plot(year,ind,type="l",col="blue",xlab="Year",ylab="Exchange rates",main="Time Series Plot of INR and PKR Exchange Rates to USD(1947-2024)")
lines(year,pak,col="green")
legend("topleft",legend=c("USD  to  INR","USD  to  PKR"),col=c("blue","green"),lty=c(1,1))

t=1:78
fit=lm(ind~t,data=data1)
summary(fit)
fit1=lm(ind~t+I(t^2),data=data1)
summary(fit1)
trend_est=-13.19+1.01*t
d=ind-trend_est
plot(t,ind,type="l",ylab="Exchange Rate",main="FITTED PLOT(LINEAR) OF USD TO INR EXCHANGE RATE",col="blue")
lines(t,trend_est,col="red")
trend_est1=6.4058-0.4591*t+0.0186*t^2
d1=ind-trend_est1
plot(t,ind,type="l",ylab="Exchange Rate",main="FITTED PLOT(QUADRATIC) OF USD TO INR EXCHANGE RATE",col="blue")
lines(t,trend_est1,col="red")

t=1:78
fit2=lm(pak~t,data=data1)
summary(fit2)
fit3=lm(pak~t+I(t^2),data=data1)
summary(fit3)
trend_est2=-37.570+2.011*t
d2=pak-trend_est2
plot(t,pak,type="l",ylab="Exchange Rate",main="FITTED PLOT(LINEAR) OF USD TO PKR EXCHANGE RATE",col="green")
lines(t,trend_est2,col="red")
trend_est3= 26.92844-2.82659*t+0.06123*t^2
d3=pak-trend_est3
plot(t,pak,type="l",ylab="Exchange Rate",main="FITTED PLOT(QUADRATIC) OF USD TO PKR EXCHANGE RATE",col="green")
lines(t,trend_est3,col="red")

library(tseries)
adf.test(ind)
diff1=diff(ind)
adf.test(diff1)
diff2=diff(ind,differences=2)
adf.test(diff2)

adf.test(pak)
diff=diff(pak)
adf.test(diff)
diff22=diff(pak,differences=2)
adf.test(diff22)

library(forecast)
arima_model=auto.arima(ind)
summary(arima_model)
k=10  
forecast_values=forecast(arima_model,h=k)
plot(forecast_values,main="FORECAST OF USD-INR EXCHANGE RATE",xlab="t",ylab="Exchange Rate")  

arima_model1=auto.arima(pak)  
summary(arima_model1)
k=10 
forecast_values1=forecast(arima_model1,h=k)
plot(forecast_values1,main="FORECAST OF USD-PKR EXCHANGE RATE",xlab="t",ylab="Exchange Rate")

library(strucchange)
I=ts(ind,start=1947,end=2024,freq=1)
bp_test=breakpoints(I~1)
summary(bp_test)
plot(I,main="USD-INR EXCHANGE RATE WITH STRUCTURAL BREAKS",col="blue",lwd=1,ylab="Exchnage Rate",xlab="year")
lines(fitted(bp_test, breaks=length(bp_test$breakpoints)), col="red", lwd=2,lty=1)
break_years <- time(I)[bp_test$breakpoints]  
points(break_years, I[bp_test$breakpoints], col="red", pch=19)
abline(v=break_years, col="red", lty=2)

P=ts(pak,start=1947,end=2024,freq=1)
bp_test_pkr=breakpoints(P~1)
summary(bp_test_pkr)
plot(P, main="USD-PKR EXCHANGE RATE WITH STRUCTURAL BREAKS", col="green", lwd=2,ylab="Exchnage Rate",xlab="year")
lines(fitted(bp_test_pkr, breaks=length(bp_test_pkr$breakpoints)), col="red", lwd=2)
break_years_pkr <- time(P)[bp_test_pkr$breakpoints]  
points(break_years_pkr, P[bp_test_pkr$breakpoints], col="red", pch=19)
abline(v=break_years_pkr, col="red", lty=2)

library(car)
install.packages("car")
leveneTest(c(ind, pak), factor(rep(1:2, each=length(ind))))
qf(0.95,1,154)

wilcox.test(ind,pak,alternative="two.sided")
mean(ind)
mean(pak)
