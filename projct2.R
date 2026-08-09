setwd('C:\\Users\\user\\Desktop\\applied regression and time series analysis s3\\projects')
library(ggplot2)
library(tseries)
library(lmtest)
library(forecast)
library(lubridate)
library(dplyr)
data<- read.table('daily-website-visitors.csv',sep=',',header=TRUE)
data$Date <- as.Date(data$Date, "%m/%d/%Y")
colSums(is.na(data))
data[c('Page.Loads','Unique.Visits', 'First.Time.Visits','Returning.Visits' )] <- lapply(data[c('Page.Loads','Unique.Visits', 'First.Time.Visits','Returning.Visits' )] , function(x) gsub(",", "", x))
data <- data %>%
  mutate(Date = floor_date(Date, "week")) %>%   # Create a new 'week' column representing each week
  group_by(Date) %>%                            # Group by this new 'week' column
  summarise(
    Page.Loads = sum(as.numeric(Page.Loads)),
    Unique.Visits = sum(as.numeric(Unique.Visits)),
    First.Time.Visits = sum(as.numeric(First.Time.Visits)),
    Returning.Visits = sum(as.numeric(Returning.Visits))
  )
data_uni <- subset(data, select = c("Date", "First.Time.Visits"))
units<-ts(data_uni$First.Time.Visits, frequency=52)
head(data_uni)
summary(data_uni$First.Time.Visits)
sd(data_uni$First.Time.Visits)
boxplot(data_uni$First.Time.Visits)
hist(data_uni$First.Time.Visits)
plot(data_uni$First.Time.Visits)

ts_plot <- ggplot(data_uni, aes(Date,First.Time.Visits)) + geom_line(na.rm=TRUE) + xlab("day") + ylab("First.Time.Visits") + scale_x_date(date_labels= "%d-%b-%Y",date_breaks="1 year") + stat_smooth(colour = "green")
ts_plot
nrow(data_uni)*0.8
test_data <- data_uni[249:310,]
data_uni <- data_uni[1:248, ]
dim(data_uni)
dim(test_data)
ftvts<-ts(data_uni$First.Time.Visits, frequency=52)

plot(ftvts)
Acf(ftvts,lag.max=52*4)#seasonality & non stationary
Pacf(ftvts,lag.max=52*4)

adf.test(ftvts)#stationary

dftv<-diff(ftvts,differences=1)
plot(dftv)
adf.test(dftv)
Acf(dftv,lag.max=52*4)#seasonality
Pacf(dftv,lag.max=52*4)

dif52=diff(dftv,lag=52,differences=1)
acf(dif52,lag.max=52*4)
pacf(dif52,lag.max=52*4)
adf.test(dif52)

dfit1 <- arima(ftvts,order = c(0,1,0))
plot(residuals(dfit1))
Acf(residuals(dfit1),lag.max=52*4)
Pacf(residuals(dfit1),lag.max=52*4)

dfit2 <- arima(ftvts,order = c(0,0,0), seasonal = list(order = c(0,1,0), period = 52))
plot(residuals(dfit2))
Acf(residuals(dfit2),lag.max=52*4)
Pacf(residuals(dfit2),lag.max=52*4)

dfit3 <- arima(ftvts,order = c(0,1,0), seasonal = list(order = c(0,1,0), period = 52))
plot(residuals(dfit3))
Acf(residuals(dfit3),lag.max=52*4)
Pacf(residuals(dfit3),lag.max=52*4)
Acf(residuals(dfit3),lag.max=10)
Pacf(residuals(dfit3),lag.max=10)

summary(dfit1)
summary(dfit2)
summary(dfit3)


dfit4 <- arima(ftvts,order = c(0,1,0), seasonal = list(order = c(1,1,1), period = 52))
plot(residuals(dfit4))
Acf(residuals(dfit4),lag.max=52*4)
Pacf(residuals(dfit4),lag.max=52*4)
Acf(residuals(dfit4),lag.max=10)
Pacf(residuals(dfit4),lag.max=10)
Box.test(dfit4$residuals,lag=10, type="Ljung-Box")
summary(dfit3)
summary(dfit4)

dfit5 <- arima(ftvts,order = c(2,1,0), seasonal = list(order = c(1,1,1), period = 52))
plot(residuals(dfit5))
Acf(residuals(dfit5),lag.max=52*4)
Pacf(residuals(dfit5),lag.max=52*4)
Acf(residuals(dfit5),lag.max=10)
Pacf(residuals(dfit5),lag.max=10)
Box.test(dfit5$residuals,lag=10, type = "Ljung-Box")
Box.test(dfit5$residuals,lag=52, type = "Ljung-Box")
Box.test(dfit5$residuals,lag=52*2, type = "Ljung-Box")
Box.test(dfit5$residuals,lag=52*4, type = "Ljung-Box")
summary(dfit5)
summary(dfit4)

dfitauto<-auto.arima(ftvts, seasonal = TRUE)
plot(residuals(dfitauto))
summary(dfitauto)
Acf(residuals(dfitauto),lag.max=52*5)
Pacf(residuals(dfitauto),lag.max=52*5)
Acf(residuals(dfitauto),lag.max=10)
Pacf(residuals(dfitauto),lag.max=10)
Box.test(dfitauto$residuals,lag=10, type = "Ljung-Box")
Box.test(dfitauto$residuals,lag=52, type = "Ljung-Box")
Box.test(dfitauto$residuals,lag=52*2, type = "Ljung-Box")
Box.test(dfitauto$residuals,lag=52*4, type = "Ljung-Box")
coeftest(dfitauto)

dfitauto1<- arima(ftvts,order = c(2,1,1), seasonal = list(order = c(0,1,1), period = 52))
summary(dfitauto1)
coeftest(dfitauto1)
plot(residuals(dfitauto1))
Acf(residuals(dfitauto1),lag.max=52*5)
Pacf(residuals(dfitauto1),lag.max=52*5)
Acf(residuals(dfitauto1),lag.max=10)
Pacf(residuals(dfitauto1),lag.max=10)
Box.test(dfitauto1$residuals,lag=10, type = "Ljung-Box")
Box.test(dfitauto1$residuals,lag=52, type = "Ljung-Box")
Box.test(dfitauto1$residuals,lag=52*2, type = "Ljung-Box")
Box.test(dfitauto1$residuals,lag=52*4, type = "Ljung-Box")


shapiro.test(dfitauto1$residuals)
hist(dfitauto1$residuals)

pred_sarima<-forecast::forecast(dfitauto1,h=nrow(test_data),level=95)
plot(pred_sarima)
lines(units, col = 'dark red')
mean((test_data$First.Time.Visits - pred_sarima$mean)^2)

w<-rbind(data_uni,test_data)
fitts<-ts(w$First.Time.Visits, frequency = 52)
dfit<- arima(fitts,order = c(2,1,1), seasonal = list(order = c(0,1,1), period = 52))
pred_sarima<-forecast::forecast(dfit,h=20,level=95)
plot(pred_sarima)
lines(units, col = 'dark red')

hw_model <- HoltWinters(ftvts, beta = 0, seasonal = "additive")
plot(hw_model)

forecasted_values <- forecast::forecast(hw_model, h=nrow(test_data))
plot(forecasted_values, main = "Holt-Winters Forecast (No Trend)")
lines(units, col = 'dark red')
mean((test_data$First.Time.Visits - forecasted_values$mean)^2)

hw_model <- HoltWinters(fitts, beta = 0, seasonal = "additive")
forecasted_values <- forecast(hw_model, h=20)
plot(forecasted_values, main = "Holt-Winters Forecast (No Trend)")



############################
######multivaried###########
############################
library(strucchange)
library(aTSA)
library(vars)  # vec2var
library(tsDyn) # VECM
library(LINselect)
library("forecast")
library(tseries)
library(urca)
data<- read.table('daily-website-visitors.csv',sep=',',header=TRUE)
data$Date <- as.Date(data$Date, "%m/%d/%Y")
colSums(is.na(data))
data[c('Page.Loads','Unique.Visits', 'First.Time.Visits','Returning.Visits' )] <- lapply(data[c('Page.Loads','Unique.Visits', 'First.Time.Visits','Returning.Visits' )] , function(x) gsub(",", "", x))
data <- data %>%
  mutate(Date = floor_date(Date, "week")) %>%   # Create a new 'week' column representing each week
  group_by(Date) %>%                            # Group by this new 'week' column
  summarise(
    Page.Loads = sum(as.numeric(Page.Loads)),
    Unique.Visits = sum(as.numeric(Unique.Visits)),
    First.Time.Visits = sum(as.numeric(First.Time.Visits)),
    Returning.Visits = sum(as.numeric(Returning.Visits))
  )
data<-as.data.frame(data)
summary(data)

sd(data$Page.Loads, na.rm=TRUE)
sd(data$Unique.Visits, na.rm=TRUE) 
sd(data$First.Time.Visits, na.rm=TRUE) 
sd(data$Returning.Visits, na.rm=TRUE)

plot(data$Date,data$Page.Loads, type='l', col='blue', ylim = c(0,45000))
lines(data$Date,data$Unique.Visits, col="red")
lines(data$Date,data$First.Time.Visits, col="green")
lines(data$Date,data$Returning.Visits, col="orchid4")
legend("topleft", legend = c("Page.Loads", "Unique.Visits", "First.Time.Visits", "Returning.Visits"),
       col=c( "blue", "red","green","orchid4"), lty=1, cex=0.8)
plot(data$Date,data$Returning.Visits)

#boxplot
par(mfrow=c(2,2))
par(mar=c(1,1,1,1))
boxplot(data$Page.Loads, xlab="Page Loads")
boxplot(data$Unique.Visits, xlab="Unique Visits")
boxplot(data$First.Time.Visits,xlab="First Time Visits")
boxplot(data$Returning.Visits,xlab="Returning Visits")

#Scater plot
pairs(data[,2:5])
cor(data[2:5])
data<-subset(data, select = -c(4))

Page.Loads<- ts(data$Page.Loads, freq = 52)
acf(Page.Loads)
pacf(Page.Loads)

Unique.Visits<- ts(data$Unique.Visits, freq = 52)
acf(Unique.Visits)
pacf(Unique.Visits)

#First.Time.Visits<- ts(data$First.Time.Visits, freq = 52)
#acf(First.Time.Visits)
#pacf(First.Time.Visits)

Returning.Visits<- ts(data$Returning.Visits, freq = 52)
acf(Returning.Visits)
pacf(Returning.Visits)

adf.test(data$Page.Loads)
#adf.test(data$First.Time.Visits)
adf.test(data$Returning.Visits)
adf.test(data$Unique.Visits)

library(urca)  # ca.jo, ur.df, finland
adf.Page.Loads<- ur.df(data$Page.Loads, selectlags = "AIC")
summary (adf.Page.Loads)
#adf.First.Time.Visits<- ur.df(data$First.Time.Visits, type = "trend", selectlags = "AIC")
#summary (adf.First.Time.Visits)
adf.Returning.Visits<- ur.df(data$Returning.Visits, selectlags = "AIC")
summary (adf.Returning.Visits)
adf.Unique.Visits<- ur.df(data$Unique.Visits, selectlags = "AIC")
summary (adf.Unique.Visits)


##Model selection##
modelvar <- vars::VARselect(data[2:4], lag.max = 5, type = "const")
modelvar$selection
#k=4

##Johansen Test for Cointegrating Time Series##
coint_ca.jo<- ca.jo(data[,2:4], K=4, type = "eigen",spec = "transitory")
summary(coint_ca.jo)
#r=1

coint_ca.jo<- ca.jo(data[,2:4], K=4, type = "trace",spec = "transitory")
summary(coint_ca.jo)


# Estimate VECM model from Johansen test
vecm_est <- cajorls(coint_ca.jo, r = 1)
summary(vecm_est)
var_model <- vec2var(coint_ca.jo, r = 1)
summary(var_model)

##diagnostic tests
#serail test Portmanteau-test
bv.serial <- serial.test(var_model, lags.pt = 12, type = "PT.asymptotic")
bv.serial

# test for heteroscedasticity
bv.arch <- arch.test(var_model, lags.multi = 12, multivariate.only = TRUE)
bv.arch 

##normality test#
bv.norm <- normality.test(var_model, multivariate.only = TRUE)
bv.norm 

##stability test  CUSUM test#
residuals_vecm <- residuals(var_model)
cusum_test <- efp(residuals_vecm[, 1] ~ 1, type = "Rec-CUSUM")
plot(cusum_test)
cusum_test <- efp(residuals_vecm[, 2] ~ 1, type = "Rec-CUSUM")
plot(cusum_test)
cusum_test <- efp(residuals_vecm[, 3] ~ 1, type = "Rec-CUSUM")
plot(cusum_test)

# Granger causality test
granger_result <- grangertest(Unique.Visits ~ Page.Loads, order = 4, data = data)
print(granger_result)
granger_result <- grangertest(Returning.Visits ~ Page.Loads, order = 4, data = data)
print(granger_result)
granger_result <- grangertest(Page.Loads ~ Returning.Visits, order = 4, data = data)
print(granger_result)
granger_result <- grangertest(Page.Loads ~ Unique.Visits, order = 4, data = data)
print(granger_result)
granger_result <- grangertest( Returning.Visits ~ Unique.Visits, order = 4, data = data)
print(granger_result)###
granger_result <- grangertest(Unique.Visits ~  Returning.Visits, order = 4, data = data)
print(granger_result)

irf1 <- irf(var_model, impulse = "Unique.Visits", response = "Returning.Visits",  n.ahead = 40, boot = TRUE)
plot(irf1, ylab = "ouput", main = "Shock from Unique.Visits")



#Forecasting#VAR
predictions <- predict(var_model, n.ahead = 15, ci = 0.95)
plot(predictions, names = "Page.Loads")
fanchart(predictions, names = "Page.Loads")
predictions <- predict(var_model, n.ahead = 15, ci = 0.95)
plot(predictions, names = "Returning.Visits")
fanchart(predictions, names = "Returning.Visits")
predictions <- predict(var_model, n.ahead = 15, ci = 0.95)
plot(predictions, names = "Unique.Visits")
fanchart(predictions, names = "Unique.Visits")





