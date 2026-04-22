library(car)

#Upload the Crabs dataset.
Crabs <- read.table("http://www.stat.ufl.edu/~aa/cat/data/Crabs.dat",
                    header=TRUE)
print(Crabs)

#Build a Model with y as the response, width, and color.
#You have to use factor(color) to make R read it as a categorical var.

full_model <- glm(y ~ width + factor(color), family=binomial, data=Crabs)
summary(full_model)

#To get a confidence interval of the beta parameters (using likelihood):
confint(full_model)

#Conduct a hypothesis test for a specific variable
Anova(full_model)

#Get the fitted probability for each observation
pred.probs <- fitted(full_model)

#Attach predicted probabilities to dataset to compare to actual values
Crabs <- cbind(Crabs, pred.probs)
print(Crabs)

############ Plotting ######################
attach(Crabs)
width_model <- glm(y ~ width, family=binomial, data=Crabs)

#Start a scatterplot with plotting the values of either 0 or 1.
#The jitter function allows you to better see the points
  #(It adds some random noise to the observations)
#xlim is the limit of the x axis.
summary(Crabs$width)
#pch is the dot type.
#ylab is the y-axis label
#data is the dataset
plot(jitter(y,0.1) ~ width, xlim=c(18,34), pch=16, ylab="Prob(satellite)",
      data=Crabs)

#Create a dataframe of a list of widths: 18, 19, 20, ..., 34
#This will be used to create points along the probability curve
#that we can connect
data.plot <- data.frame(width=(18:34))
#If you don't want to go by 1's, you can do seq(LowerBound, UpperBound, by=#)
#This would be seq(18,34, by=1)

#Find the associated probabilities.
#First, get the fitted log odds, then solve for the probs.
lp <- predict(width_model, newdata=data.plot, se.fit=TRUE)
pred.prob <- exp(lp$fit)/(1 + exp(lp$fit))

#The lines function takes coordinates and joins them.
#So here, it's take (18, .03227), (19, .05198), and so on,
#then connecting those points on the graph.
lines(18:34, pred.prob)

############Plotting with a dummy variable ###############

dummy_model <- glm(y ~ width + factor(color), family=binomial, data=Crabs)
plot(jitter(y,0.1) ~ width, xlim=c(18,34), pch=1, ylab="Prob(satellite)",
     data=Crabs)

#Repeat this for every color
data.plot <- data.frame(width=(18:34), color=factor(1))
lp <- predict(dummy_model, newdata=data.plot, se.fit=TRUE)
pred.prob1 <- exp(lp$fit)/(1 + exp(lp$fit))

#Color = 2
data.plot <- data.frame(width=(18:34), color=factor(2))
lp <- predict(dummy_model, newdata=data.plot, se.fit=TRUE)
pred.prob2 <- exp(lp$fit)/(1 + exp(lp$fit))

#Color = 3
data.plot <- data.frame(width=(18:34), color=factor(3))
lp <- predict(dummy_model, newdata=data.plot, se.fit=TRUE)
pred.prob3 <- exp(lp$fit)/(1 + exp(lp$fit))

#Color = 4
data.plot <- data.frame(width=(18:34), color=factor(4))
lp <- predict(dummy_model, newdata=data.plot, se.fit=TRUE)
pred.prob4 <- exp(lp$fit)/(1 + exp(lp$fit))

#Plot all the lines:
plot(jitter(y,0.1) ~ width, xlim=c(18,34), pch=16, ylab="Prob(satellite)",
     data=Crabs)
lines(18:34, pred.prob1, col="red") 
lines(18:34, pred.prob2, col="yellow")
lines(18:34, pred.prob3, col="green")
lines(18:34, pred.prob4, col="blue")

########## Treat Color as a dummy variable
#Method I: Use a transformation
model <- glm(y ~ width + I(color == 4), family=binomial, data=Crabs)
summary(model)

#Method II: Create another variable using an if statement:
#ifelse(logic, value if TRUE, value if FALSE)
Crabs$c4 <- ifelse(color == 4, 1, 0)
fit <- glm(y ~ width + c4, family=binomial, data=Crabs)
summary(fit)

########### Test for Model Complexity ###################
#anova(Simple Model, Complex Model)
anova(fit, full_model, test="LRT")


########### Fitted Values ###############################
#Find the 5-num summary for width
width_values <- c(min(width), quantile(width, 0.25), median(width), 
                  quantile(width, 0.75), max(width))
#We are fixing color = 1
new_width <- data.frame(width=width_values, color = 1)

#Find the predicted values of the log odds
lp <- predict(dummy_model, newdata=new_width, se.fit=TRUE)

#Find the probabilities themselves
probs <- exp(lp$fit)/(1 + exp(lp$fit))
print(probs)


############ Using a summary table ##################
Marijuana <- read.table("http://www.stat.ufl.edu/~aa/cat/data/Marijuana.dat",
                        header=TRUE)
print(Marijuana)
full_model <- glm(yes/(yes+no) ~ race + gender, weights=yes+no, 
                  family=binomial, data=Marijuana)
summary(full_model)



########### ROC Curve ###################
library(pROC)
model <- glm(y ~ width + I(color == 4), family=binomial, data=Crabs)
rocplot <- roc(y ~ fitted(model), data=Crabs)
plot.roc(rocplot, legacy.axes=TRUE) # Specificity on x axis if legacy.axes=F
auc(rocplot) # auc = area under ROC curve


##############Accuracy, Sens, and Spec################
#Classification Table

#Use "model" from the ROC curves
#Use pi = 0.5 at first
prop = 0.5

#Use a logit statement that will be "1" if the statement is true
#and 0 if the statement is false.
predicted <- as.numeric(fitted(model) > prop) 

xtabs(~ Crabs$y + predicted)

#Use the sample proportion
prop = sum(Crabs$y)/nrow(Crabs)

predicted <- as.numeric(fitted(model) > prop) 
table <- xtabs(~ Crabs$y + predicted)
print(table)
#Accuracy
#Shows which is which cell.
table[1]
table[2]
table[3]
table[4]

accuracy <-(table[1]+table[4])/sum(table)
print(accuracy)
sens <- (table[4])/(table[2]+table[4])
print(sens)
spec <- (table[1])/(table[1]+table[3])
print(spec)



