#Use the Gators dataset
#Gators <- read.table("https://www.stat.ufl.edu/~aa/cat/data/Alligators.dat",
                     #header=TRUE)
#Access to this website is lost?
Gators <- Alligators
head(Gators)

#The VGAM library to use the function for multinomial regression.
library(VGAM)

#The "vglm" function stands for Vector Generalized Linear Model
fit <- vglm(y ~ x, family=multinomial,
            data=Gators)
summary(fit) #R will create 1 and 2  the category name.
#"O" comes last alphabetically, so it's the base level (I think that's how
#R decided it).

#To Plot the probabilities, create a sequence of x-value to predict
#Here, we are using 1.2, 1.3, 1.4, ..., 3.8, 3.9
plot_values <- data.frame(x=seq(1.2,3.9,by=0.1))

#Find the predicted value for each length of gator.
values <- predict(fit, newdata=plot_values, type="response")
print(values) 

#The "plot" function creates an empty plot
#xlim: domain of plot
#ylim: range of plot
#xlab: Label for x-axis
#ylab: Label for y-axis

plot(NULL, xlim=c(1,4), ylim=c(0,1), xlab = "Gator Length (m)",
     ylab = "Probability", main = "Alligator Food Choice Probabilities")

#The lines function creates a line to connect each point
#These take each value of x, it's probability, and connects them with a line
#using the specified color
lines(plot_values$x, values[,1], col="blue")
lines(plot_values$x, values[,2], col="darkgreen")
lines(plot_values$x, values[,3], col="black")
#Create a legend to describe what each line is
#locations: topright, topleft, bottomleft, bottomright, left, right, top, 
#or bottom
#legend: Words to be placed in legend
#col: colored lines to be placed next to workds in legend
#lwd: line thickness in legend (higher = thicker)
#cex = scale of legend
legend("topright", legend = c("Fish", "Invertebrate", "Other"), 
       col=c("blue","darkgreen","black"), lwd=2, cex=0.50)



########### Hypothesis Test ################

#Build a null model to compare to the full model
null_model <- vglm(y ~ 1, family=multinomial,
                   data=Gators)

#This tests H0: Beta_11 = Beta_21 = 0
lrtest(fit, null_model)

####################################################
####### Ordinal Logit Models #######

#Polviews <- read.table("http://www.stat.ufl.edu/~aa/cat/data/Polviews.dat",
                      # header=TRUE)

fit <- vglm(cbind(y1,y2,y3,y4,y5) ~ party + gender,
          family=cumulative(parallel=TRUE), data=Polviews)
#The cumulative(parallel=TRUE) ensures proportional odds ratios between each
#level.
summary(fit)

fit2 <- vglm(cbind(y1,y2,y3,y4,y5) ~ gender,
             family=cumulative(parallel=TRUE), data=Polviews)

fit3 <- vglm(cbind(y1,y2,y3,y4,y5) ~ party,
             family=cumulative(parallel=TRUE), data=Polviews)

fit4 <- vglm(cbind(y1,y2,y3,y4,y5) ~ 1,
             family=cumulative(parallel=TRUE), data=Polviews)

#Testing party
lrtest(fit,fit2)
#Testing gender
lrtest(fit, fit3)
#Overall Test
lrtest(fit, fit4)


####################################################
#Comparing Ordinal vs. Nominal Model

fitA <- vglm(cbind(y1,y2,y3)~ income, family=cumulative(parallel=TRUE),
              data=Happy)
summary(fitA)
fitB <-  vglm(cbind(y1,y2,y3)~1, family=cumulative(parallel=TRUE),
              data=Happy)
fitC <- vglm(cbind(y1,y2,y3)~ income, family=multinomial,
             data=Happy)

lrtest(fitA,fitB)
lrtest(fitC,fitB)

####################################################
#Can you assume ordinal?

ordinal_model <- vglm(cbind(y1,y2,y3,y4,y5) ~ party + gender,
family=cumulative(parallel=TRUE), data=Polviews)
#The cumulative(parallel=TRUE) ensures proportional odds ratios between each
#level.

nominal_model <- vglm(cbind(y1,y2,y3,y4,y5) ~ party + gender,
                      family=cumulative, data=Polviews)
lrtest(nominal_model, ordinal_model)
