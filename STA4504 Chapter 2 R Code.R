#Categorical Data Analysis Chapter 2 in R:
#Topics:

#1. Test for Independence
#2. Difference of Prop/Relative Risk/Odds Ratio
#3. Exact Test for Independence

##### 1. Test for independence #####
#Using the in-class example for seeing if rats got cancer based on
#different diets:

#27 20 19 14
#3 10 11 16

cancer_rats <- matrix(c(27,20,19,14,3,10,11,16), nrow = 2, byrow = TRUE)
dimnames(cancer_rats) <- list(c("Y","N"), c("HF/NF", "HF/F", "LF/NF", "LF/F"))
print(cancer_rats)

chisq_results <- chisq.test(cancer_rats)
print(chisq_results)

#What if we want to see the residuals?
print(chisq_results$stdres)

#Want a fancy way to visualize them?
library(vcd)
mosaic(cancer_rats, gp=shading_Friendly, residuals=chisq_results$stdres,
       residuals_type="Std\nresiduals")

##### 2. Difference of Props/Relative Risk/Odds Ratio #####

#Use data from the additional Examples relating 
#use of aspirin to heart attack

#           Heart Attack
#        Yes  No     Total
#Placebo 189  10,845 11,034
#Aspirin 104  10,933 11,037

#Difference of Props
library(PropCIs)
#input the successes in group 1 (n11), total sample size of group 1 (n1),
#successes in group 2 (n21), total sample size of group 2.
diffscoreci(129, 11034, 104, 11037, conf.level = 0.95)

#Relative Risk
riskscoreci(129, 11034, 104, 11037, conf.level = 0.95)

#Odds Ratio
orscoreci(129, 11034, 104, 11037, conf.level=0.95)

##### 3. Ordinal Test #####
library(vcdExtra)
Malform <- matrix(c(17066,14464,788,126,37,48,38,5,1,1), ncol=2)
CMHtest(Malform, rscores=c(0,0.5,1.5,4.0,7.0), cscores=c(0,1))
CMHtest(Malform, rscores=c(1,2,3,4,5), cscores=c(0,1))
chisq.test(Malform, correct = F)

##### 4. Exact Test of Independence #####

# Results Success Failure
# Curr    2       4
# New     8       1

exact_data <- matrix(c(2,4,8,1), nrow=2, ncol=2, byrow=TRUE)
#fisher.test(data, alternative = "less") "greater" or "two.sided"
fisher.test(exact_data, alternative = "less")


##### 5. Bayesian Tests #####
library(PropCIs)
orci.bayes(11, 11, 0, 1, 0.5, 0.5, 0.5, 0.5, 0.95, nsim = 1000000)
diffci.bayes(11, 11, 0, 1, 0.5, 0.5, 0.5, 0.5, 0.95, nsim = 1000000)
