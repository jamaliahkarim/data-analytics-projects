AAPL<-read.csv(file.choose(), check.names = F)
attach(AAPL)

class(AAPL)

price<-ts(AAPL$Price, frequency=1)
class(price)

plot(price,ylab="Price",main="Time Series for AAPL")
library(tseries)
library(forecast)

acf(price)
pacf(price)
adf.test(price)

diffprice<-diff(price)
plot(diffprice)
acf(diffprice)
pacf(diffprice)
adf.test(diffprice)

estimation<-head(price,0.7*length(price))
estimation

evaluation<-tail(price,0.3*length(price))
evaluation

#ARIMA(2,1,2)
model1<-arima(estimation,c(2,1,2))
model1
BIC(model1)
Box.test(model1$residuals)
accuracy(model1)

#ARIMA(1,1,2)
model2<-arima(estimation,c(1,1,2))
model2
BIC(model2)
Box.test(model2$residuals)
accuracy(model2)

#ARIMA(2,1,1)
model3<-arima(estimation,c(2,1,1))
model3
BIC(model3)
Box.test(model3$residuals)
accuracy(model3)

#the best model
#MSE compare
#ARIMA (2,1,2)
bestmodel<-arima(evaluation,c(2,1,2))
MSEbestmodel<-mean(bestmodel$residuals)
MSEbestmodel
MAPEbestmodel<-mean(abs((bestmodel$residuals)/evaluation)*100)
MAPEbestmodel







