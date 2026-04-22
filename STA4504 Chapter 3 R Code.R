#Importing Data: 4 Methods
# 1. From a URL
# 2. From a .txt/.dat file
# 3. From a .csv file
# 4. From a .xlsx (Excel) file

##### Method 1 #####
# Use read.table("link to URL", header = T) #T if the 1st row is the var names
#Use header = F is there are no variable names in the file

#http://www.stat.ufl.edu/~aa/cat/data/Evolution.dat

Evo <- read.table("http://www.stat.ufl.edu/~aa/cat/data/Evolution.dat", header=T)
print(Evo)

##### Method 2 #####
#For a .txt or .dat file
#Import Dataset -> From text (base) -> Select the appropriate dataset
print(Evolution)
##### Method 3 #####
#For a .csv file
#Import Data -> From text (readr) ->  Browse -> Select file
print(Crab)
#This will not create a dataframe, which is what we need.
#
df <- data.frame(Crab)
head(df)

##### Method 4 #####
#For an Excel file
#Import Data -> From Excel -> Browse -> Select file
print(Crab)
#Again, this will not create a dataframe. Turn it into a data frame.
df <- data.frame(Crab)
head(df)

###################
#Logistic Regression (Summarized Data)
#For summarized data, we need the number of observations
#per category and use that count as a weight.

n <- Evo$true + Evo$false
print(n)

#Use the glm function for a generalized linear model
#Use want to predict the prob of success (# of true / # sampled)
fit <- glm(true/n ~ ideology, family=binomial, weights=n, data=Evo)
summary(fit)

#Logistic Regression (One observation per line)
#Most glm(y ~ x, family=binomial, data=dataset)
fit2 <- glm(y ~ width, family=binomial, data=df)

#summary(fit) for general output
summary(fit2)

#For a hypothesis test:
library(car)
Anova(fit2)

#Plotting a Variable
plot(jitter(y, 0.08) ~ width, data=Crabs, 
     ylab = "Probability of Satellite", xlab = "Width") # scatterplot of y by x=width
library(gam) # for fitting generalized additive models
gam.fit <- gam(y ~ width, family=binomial, data=Crabs) #Create the GLM model in gam
curve(predict(gam.fit, data.frame(width=x), type="resp"), add=TRUE) #Add the curve

