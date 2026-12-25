# Run from the QuantLet folder. The supplied snapshot contains trading days only.
d <- read.csv("GDAXI.csv", header=FALSE, col.names=c("date","close"), stringsAsFactors=FALSE)
stopifnot(all(diff(as.Date(d$date))>0),all(d$close>0))
r <- 100*diff(log(d$close))
training <- d$date[-1] < "2026-01-01"
x <- r[training]
y <- r[!training]
stopifnot(length(x)==2029,length(y)==249)
grid <- expand.grid(p=0:2,q=0:2)
fit <- function(p,q) arima(x,order=c(p,0,q),method="ML",optim.control=list(maxit=1000))
models <- Map(fit, grid$p,grid$q)
grid$AIC <- sapply(models,AIC)
grid$BIC <- sapply(models,BIC)
grid$convergence <- sapply(models,function(m)m$code)
print(grid[order(grid$AIC),])
m <- fit(2,0)
print(m)
print(Box.test(resid(m),lag=12,type="Ljung-Box",fitdf=2))
print(Box.test(resid(m)^2,lag=12,type="Ljung-Box"))
b <- coef(m)
past <- c(tail(x,2),y)-b[3]
pred <- b[3]+b[1]*past[2:(length(y)+1)]+b[2]*past[1:length(y)]
rmse <- function(f) sqrt(mean((y-f)^2))
print(c(first=pred[1],realised=y[1],AR2=rmse(pred),mean=rmse(mean(x)),zero=rmse(0)))
