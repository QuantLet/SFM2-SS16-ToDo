# Run from the QuantLet folder. The supplied snapshot contains trading days only.
d <- read.csv("GDAXI.csv", header=FALSE, col.names=c("date","close"), stringsAsFactors=FALSE)
stopifnot(all(diff(as.Date(d$date))>0),all(d$close>0))
r <- abs(100*diff(log(d$close)))
training <- d$date[-1] < "2026-01-01"
x <- r[training]
y <- r[!training]
stopifnot(length(x)==2029,length(y)==249)
grid <- expand.grid(p=0:2,q=0:2)
fit <- function(p,q) arima(x,order=c(p,0,q),method="ML",optim.control=list(maxit=1000))
models <- Map(fit, grid$p,grid$q)
# A second starting point avoids a poorer local optimum for ARMA(2,2).
alt <- arima(x,order=c(2,0,2),method="ML",transform.pars=FALSE,init=c(1.06,-.11,-1.02,.20,.81),optim.control=list(maxit=1000))
if (alt$code==0 && AIC(alt)<AIC(models[[9]])) models[[9]] <- alt
grid$AIC <- sapply(models,AIC)
grid$BIC <- sapply(models,BIC)
grid$convergence <- sapply(models,function(m)m$code)
print(grid[order(grid$AIC),])
m <- fit(1,2)
print(m)
print(Box.test(resid(m),lag=12,type="Ljung-Box",fitdf=3))
b <- coef(m)
obs <- c(tail(x,1),y)
e <- tail(as.numeric(resid(m)),2)
pred <- numeric(length(y))
for(i in seq_along(y)){
  pred[i] <- b[4]+b[1]*(obs[i]-b[4])+b[2]*e[i+1]+b[3]*e[i]
  e[i+2] <- y[i]-pred[i]
}
for(f in list(pred,mean(x),median(x),obs[-length(obs)],0)){
  print(c(RMSE=sqrt(mean((y-f)^2)),MAE=mean(abs(y-f))))
}
