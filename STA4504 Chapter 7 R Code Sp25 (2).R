#Chapter 7 R Code
library(MASS)
library(Metrics)
Crabs <- read.table("http://www.stat.ufl.edu/~aa/cat/data/Crabs.dat",
                    header=TRUE)

#Notice how mean and variance are not close to being equal,
#indicating a likely lack of fit of the Poisson model.
mean(Crabs$sat)
var(Crabs$sat)

#Create a Poisson model to model the count of satellites directly
fit <- glm(sat ~ width+weight+factor(color)+factor(spine),
           family=poisson, data=Crabs)
summary(fit)
pchisq(549.59, 165, lower.tail=F) #P-value indicates a lack of fit

#Negative Binomial Model
fit2 <- glm.nb(sat ~ width+weight+factor(color)+factor(spine),
               data=Crabs)
summary(fit2)
#D = 1/.965 =1.036, so Var(Y) = mu + 1.04(mu^2)
#Perform model selection on begative binomial model
stepAIC(fit2)


#Final fit with only weight
final_fit <- glm.nb(sat ~ weight, data=Crabs)

#Check the Pearson residual plot
plot(final_fit)

#Find the MSE and MAE of the model
mse(Crabs$sat, final_fit$fitted.values)
mae(Crabs$sat, final_fit$fitted.values)
summary(Crabs$sat)

########
#Load abalone dataset
Abal <- data.frame(abalone)

attach(Abal)
mean(X9)
var(X9) #Mean and variance are about the same.

#Fit the full model using all other predictors (that's the ~.)
fit <- glm(X9 ~ ., family=poisson, data=Abal)
summary(fit)
pchisq(1835.1, 4167, lower.tail=F) #Model indicates a good fit.

#Just to show, the dispersion parameter is 1/381986.6 = 0,
#So overdispersion is not an issue.
fit.nb  <- glm.nb(X9 ~ ., data=Abal)
summary(fit.nb)

stepAIC(fit)
stepAIC(fit.nb)

final_fit <- glm(X9~X1+X3+X4+X5+X6+X7+X8, family=poisson,data=Abal)
plot(final_fit)

mse(Abal$X9, final_fit$fitted.values)
mae(Abal$X9, final_fit$fitted.values)
