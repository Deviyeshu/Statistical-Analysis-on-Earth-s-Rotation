lod_data<-read.csv("lod_data.csv")
lod_data
lod_ts<-ts(lod_data$length_of_day_variation, start=min(lod_data$year),end=max(lod_data$year),frequency=1)
plot(lod_ts,main="length of day variation (1973-2025)",xlab="year",ylab="length of day variation (ms)",col="red",lwd=2)
grid()
library(tseries)
lod_data<-ts(lod_data$length_of_day_variation,start=1973,frequency=1)
adf.test(lod_data,k=0)
lod_diff<-adf.test(diff(lod_data),k=0) 
 lod_diff
plot(lod_diff,main="first difference of LOD",xlab="year",ylab="differenced LOD",col="darkgreen",lwd=2)
grid()
lm_pred<-fitted(lm_model)
lm_res<-residuals(lm_model)
lm_r2<-summary(lm_model)$r.squared
lm_rmse<-sqrt(mean((lod_data$length_of_day_variation-lm_pred)^2))
lm_r2
lm_rmse
acf(lod_diff,main="ACF of differenced LOD")
pacf(lod_diff,main="PACF of differenced LOD")
library(forecast)
fit_arima210<-Arima(lod_ts,order=c(2,1,0))
summary(fit_arima210)
arima_resid<-residuals(fit_arima210)
arima_RMSE<-sqrt(mean(arima_resid^2)) 
arima_fitted<-fitted(fit_arima210)arima_R2<-cor(lod_data$length_of_day_variation,as.numeric(arima_fitted)) ^2 
arima_R2
arima_RMSE
checkresiduals(fit_arima210)
acc<-accuracy(fit_arima210)
acc
h_years<-5
fc<-forecast(fit_arima210,h=h_years)
fc_values<-data.frame(year=(max(lod_data$year)+1):(max(lod_data$year)+h_years),forecast=as.numeric(fc$mean),lower80=fc$lower[,"80%"],upper80=fc$upper[,"80%"],lower95=fc$lower[,"95%"],upper95=fc$upper[,"95%"])
print(fc_values)
library(ggplot2)
autoplot(fc)+ggplot2::labs(title="forecast of length of day variation ARIMA(2,1,0)",x="year",y="length of day variation (ms)")



