Crabs <- read.table("http://www.stat.ufl.edu/~aa/cat/data/Crabs.dat",
                    header=TRUE)
fit <- glm(y ~ weight + width + factor(color) + factor(spine),
            family=binomial, data=Crabs)
summary(fit)

fit2 <- glm(y ~  width + factor(color) + factor(spine),
                   family=binomial, data=Crabs)
summary(fit2)

library(car)
Anova(fit2)

###################
library(ISLR)
print(College)

df <- College
df$resp <- ifelse(College$Grad.Rate >= 60, 1, 0)

model <- glm(resp ~ Top10perc + Top25perc + PhD + Terminal,
             data=df)
summary(model)
pchisq(181.76-152.13, 4, lower.tail = FALSE)

cor(cbind(College$Top10perc, College$Top25perc, College$PhD, College$Terminal))

model1 <- glm(resp ~ Top10perc + Terminal, family = binomial, data=df)
summary(model1)

library(MASS)
stepAIC(model1)

######
df2 <- df[,-c(18)]
model2 <- glm(resp ~ ., family=binomial, data=df2)
summary(model2)

stepAIC(model2)
###################
df3 <- iris[c(1:100),]

model <- glm(Species ~ Sepal.Length + Sepal.Width
                      + Petal.Length + Petal.Width,
                      family = binomial, data=df3)
summary(model)

print(df3)

model2 <- glm(Species ~ Sepal.Length + Sepal.Width, family=binomial,
              data=df3)
summary(model2)
Anova(model2)

plot(df3$Sepal.Length, factor(df3$Species))
plot(df3$Sepal.Width, factor(df3$Species))

plot(df3$Sepal.Length, df3$Sepal.Width, 
     pch=19, col = factor(df3$Species))

model3 <- glm(Species ~ Sepal.Length, family=binomial,
              data=df3)
summary(model3)
#############################
# Other Model Types #

Endo <- read.table("http://www.stat.ufl.edu/~aa/cat/data/Endometrial.dat",
                   header=TRUE)

Endo <- Endometrial
#Probit Link

fit.probit <- glm(HG ~ NV + PI + EH, family=binomial(link = "probit"), data=Endo)
summary(fit.probit)

#Bayesian
library(MCMCpack) # b0 = prior mean, B0 = prior precision = 1/variance

Endo$PI2 <- scale(Endo$PI); Endo$EH2 <- scale(Endo$EH) # standardizes
Endo$NV2 <- Endo$NV - 0.5 # rescale useful for later Bayesian analysis


fitBayes <- MCMClogit(HG ~ NV2 + PI2 + EH2, mcmc=1000000, b0=0, B0=0.01,
                        data=Endo) # prior var. = 1/0.01 = 100, std dev = 10
summary(fitBayes)

#Penalized
library(logistf) # can implement Firth's penalized likelihood method
fit.penalized <- logistf(HG ~ NV2 + PI2 + EH2, family=binomial, data=Endo)
summary(fit.penalized)



