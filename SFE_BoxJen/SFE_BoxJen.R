# Chapter 36. Reproduce the QuantLet simulation by Stadlinger, Stanczak and Junile
# https://github.com/QuantLet/SFM2-SS16-ToDo/tree/master/SFE_BoxJen
# Run from this directory. Only base R and stats are required.
set.seed(231)
y <- arima.sim(n=5000, list(ar=c(.68,-.32),ma=.24),innov=rnorm(5000))
fit <- function(x,p=2,q=1) arima(x,order=c(p,0,q),optim.control=list(maxit=1500))
m <- fit(y)
print(m)
print(coef(m),digits=9)
print(Box.test(residuals(m),lag=12,type='Ljung-Box',fitdf=3))
print(predict(m,5))
write.csv(data.frame(y=as.numeric(y),e=as.numeric(residuals(m))),'series.csv',row.names=FALSE)
scores <- do.call(rbind,lapply(2:3,function(p) do.call(rbind,lapply(1:3,function(q){
  f <- fit(y,p,q)
  data.frame(p,q,AIC=AIC(f),BIC=BIC(f),convergence=f$code)
}))))
print(scores)
# Fix the generating orders in advance. Fit once, then update the state.
train <- y[1:4500]
f <- fit(train)
b <- coef(f)
x <- as.numeric(y)-b['intercept']
e <- tail(residuals(f),1)[1]
pred <- numeric(500)
for(t in 4501:5000){
  pred[t-4500] <- b[4]+b[1]*x[t-1]+b[2]*x[t-2]+b[3]*e
  e <- y[t]-pred[t-4500]
}
test <- y[4501:5000]
print(c(ARMA=sqrt(mean((test-pred)^2)),mean=sqrt(mean((test-mean(train))^2)),last=sqrt(mean((test-y[4500:4999])^2))))
# The nested pure AR alternative on the same sample.
ar2 <- fit(y,2,0)
for (model in list(ar2,m)) {
  print(c(AIC=AIC(model),BIC=BIC(model)))
  print(Box.test(residuals(model),lag=12,type='Ljung-Box',fitdf=sum(model$arma[1:2])))
}
