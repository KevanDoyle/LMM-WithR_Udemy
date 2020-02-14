#########################################################
#####  Regression in Mixed-Effects Models Exercise  #####
#########################################################

## Key point is: What is the difference between
## fitting a separate linear regression model
## for each farm, and fitting one mixed-effects
## model, taking account of the differences 
## between farms in terms of their contribution
## to the variance

# This 'take-home' exercise involves a regression 
# of plant size against local point measurements
# of soil nitrogen (N) at five places within each
# of 24 farms.

# Is expected that plant size and soil nitrogen
# is positively correlated.

## Will contrast two fitting functions
## lmList() and lme()
rm(list = ls()) # removes previous variables
library("nlme")
d=read.table("http://www.bio.ic.ac.uk/research/mjcraw/therbook/data/farms.txt",header=T)
attach(d) 
head(d)
## regression of plant size against local point 
## measurement of soil nitrogen (N)
## at five places within each of 24 farms.
plot(size~N,pch=16,col=farm)

## Do you see any patterns ?

######## <enter your comments here>

## fit a separate regressions for each farm
m=lmList(size~N|farm,d); c=coef(m); c
range(c[,"(Intercept)"])
range(c[,"N"])

## What can you say about the Intercepts and Slopes
## for each fitted farm?

######### <state your conclusions here>

## Now fit a single mixed model, taking into account 
## differences between farms in their contributions
## to the variance. Use lme() to generate the slopes
## and intercepts specified entirely in
## terms of random effects: a population
## of regression slopes predicted within each farm 
## with nitrogen as the continuous explanatory
## variable.

m1=lme(size~1,
       random=~N|farm) # everything is a random effect
c1=coef(m1)
c1

######### What can you conclude ?

######### <state your conclusions here>

# Let's graphically compare the coefficients
# of the linear and mixed models

par(mfrow=c(1,2))
plot(c[,"(Intercept)"],
     c1[,"(Intercept)"],
     main="Intercept",
     xlab="separate regressions",
     ylab="mixed model")
abline(0,1)
plot(c[,"N"],c1[,"N"],
     main="Slope",
     xlab="separate regressions",
     ylab="mixed model")
abline(0,1)

# reset the global graph parameters
par(mfrow=c(1,1));

# What can you conclude ?

############ <state your conclusions here>

# Let's fit a mixed model with both fixed and
# random effects where size is modelled as a function
# of both nitrogen and farm as fixed effects, and farm
# as a random effect. Make farm as factor and use
# method = "ML" so we can compare models with anova

## We need to make farm a factor
farm=factor(farm)
## N and farm as fixed effects
## Use ML to compare models with anova()

# First model is full factorial
m2=lme(size~N*farm,random=~1|farm,method="ML") # full model, diff slopes and intercepts
m3=lme(size~N+farm,random=~1|farm,method="ML") # common slope, different intercepts
m4=lme(size~N,random=~1|farm,method="ML")      # common slope and intercept
m5=lme(size~1,random=~1|farm,method="ML")      # no effect of N
anova(m2,m3,m4,m5)

# What can you conclude about the comparison of the
# above mixed-effects models? 

########## <state your conclusions about the lmes here>

# Perform the same pattern of analysis with lm()
# not mixed-effects, is an analysis of covariance
# with size as the response variable and N and farm
# as predictors (four model, same pattern as in
# the fixed effects equations above and with no
# random effects at all)

############ <fill in and execute the modeling statements here>

## Are your conclusions different?

############ <state your conclusions about the ancovas here>
