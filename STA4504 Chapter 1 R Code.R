#Categorical Data Analysis: Chapter 1 Topics

#Probability Calculations (Binomial, Multinomial, Poisson)

######## Binomial: Example 3: pi = 25%, n = 10
#P(Y = 0)
?pbinom #Use p for cumulative
?dbinom #Use d for an exact probability
dbinom(0, 10, .25)

#P(Y >= 1)
#Note that if lower.tail = TRUE, then P(X <= x)
#Otherwise it is P(X > x).
#Since we want P(Y >= 1), that's equivalent to P(Y > 0),
#so we will plug in 0.

pbinom(0, 10, .25, lower.tail=FALSE)

############
# Example 5: Multinomial Distribution
?dmultinom

#x1 = 1, x2 = 1, x3 = 1, x4 = 1
#
dmultinom(c(1,1,1,1), prob=c(.1,.2,.6,.1))


#############
# Example 7: Poisson

?ppois

#ppois(x, lambda, lower.tail = ) 
ppois(2, 1, lower.tail=FALSE) #This is P(X > 2)

#For an exact probability use dpois
dpois(2, 1) 
dpois(1, 1)
dpois(0, 1)

#########################################

#Hypothesis Testing manually
#Get a critical Value
#95%
?qnorm
#qnorm(alpha/2, lower.tail=FALSE)
qnorm(.025, lower.tail=FALSE)

#What about a p-value?
#Suppose we have the TS of z = -2.5426, test is 2-sided

#Example 11 p-value:
?pnorm
2*pnorm(2.5426, lower.tail=FALSE)


#######################
#Doing tests in R
#Go to Tools -> Install Packages, then type "binom"
library(binom)

#A standard test for proportion
?prop.test
#prop.test(successes, sample size, p = pi0, 
#          alternative = "name", conf/level = level,
#          correct = FALSE)

#Hypothesis Test: Example 11
prop.test(510,1000,p=0.55,alternative = "two.sided",
          conf.level = 0.98, correct = FALSE)

#Note: They give a X^2 test statistic.
#Take the square root to get the z-statistic.
#They also give a 98% confidence interval.



#Exact Tests
?binom.test

binom.test(0, 100, p=0.10, alternative = "two.sided",
           conf.level = .95)

#Note: This uses the Clopper-Pearson interval,
#another nonparametric interval for creating
#confidence intervals. Hence why this differs
#from the one in example 10.

##################################################

#Bayesian Inference - Example 14
#y = 510, n = 1000

#If prior is beta(0.5, 0.5),
#Posterior is beta(0.5 + 510, 1000 - 510 + 0.5)
# = beta(510.5, 490.5)
#
# Point estimate: 510.5/(510.5 + 490.5)
510.5/(510.5 + 490.5)

#Credible Interval
qbeta(0.025, 0.5+510, 1000-510+0.5)
qbeta(0.975, 0.5+510, 1000-510+0.5)

#P-Value Equivalent
1-pbeta(0.55, 0.5+510, 1000-510+0.5)

