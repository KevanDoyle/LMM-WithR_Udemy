################################################
#####  Regression in Mixed-Effects Models  #####
################################################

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

## Can see substantial variation in mean values
## of both soil nitrogen and plant size across
## the farms: minimum (yellow) fields have a mean
## y value of less than 80; maximum (red) fields
## have mean y value above 110.

## fit a separate regressions for each farm
m=lmList(size~N|farm,d)
# extract the coefficients
c=coef(m)
# show them
c
# range of intercept values across farms
range(c[,"(Intercept)"])
# range of beta coefficient slope for nitrogen
range(c[,"N"])

## What can you say about the Intercepts and Slopes
## for each fitted farm?

## They are all different, even the slopes....this
## is a classic problem in regression analysis,
## especially when the intercept is a long way
## from the average value of x...large values
## of the intercept are going to be related to
## low values of the slope

## Now fit a single mixed model, taking into account 
## differences between farms in their contributions
## to the variance. Use lme() to generate the slopes
## and intercepts specified entirely in
## terms of random effects: a population
## of regression slopes predicted within each farm 
## with nitrogen as the continuous explanatory
## variable.

## Here are slopes and intercepts from the model
## specified entirely in terms of random effects:

m1=lme(size~1,
       random=~N|farm) # everything is a random effect
c1=coef(m1)
c1

# Most of the variance (97%) due to intercepts
# cannot see that here...in summary

# Let's graphically compare the coefficients
# of the linear and mixed models

# to put 2 plots in same frame:
par(mfrow=c(1,2))
# plot the pairs of points representing
# the intercepts from (1) regression
# and (2) mixed model
plot(c[,"(Intercept)"],
     c1[,"(Intercept)"],
     main="Intercept",
     xlab="separate regressions",
     ylab="mixed model")
# will draw a 45 degree line on plot
abline(0,1)
# plot the pairs of points representing
# the slopes of beta from (1) regression
# and (2) mixed model
plot(c[,"N"],c1[,"N"],
     main="Slope",
     xlab="separate regressions",
     ylab="mixed model")
# draw 45 degree line
abline(0,1)

# reset the global graph parameters
par(mfrow=c(1,1));

# Most of the random-effects intercepts 
# (left) are greater than the linear 
# model equivalents (above the 45 degree
# line) while most of the random-
# effect slopes are shallower

# Let's fit a mixed model with both fixed 
# and random effects where size is 
# modelled as a function of both nitrogen
# and farm as fixed effects, and farm
# as a random effect. Make farm as factor
# and use method = "ML" so we can compare 
# models LRT with anova.

## We need to make farm a factor
farm=factor(farm)
## N and farm as fixed effects
## random effect is farm in all models
## Use ML to compare models with anova()

# First model is full factorial
# full model, diff slopes and intercepts as fixed
m2=lme(size~N*farm,random=~1|farm,method="ML") 
# common slope (beta for N), different intercepts
m3=lme(size~N+farm,random=~1|farm,method="ML") 
# common slope and intercept
m4=lme(size~N,random=~1|farm,method="ML")
# no effect of N
m5=lme(size~1,random=~1|farm,method="ML") 
# compare multiple nested models
anova(m2,m3,m4,m5)

# What can you conclude about the comparison of the
# above models? 

# m3 appears to be our choice...common slope but
# different intercepts for the 25 farms. The main
# effects of farm and nitrogen and nitrogen 
# application both highly significant.

summary(m3)
# easier to see results with:
anova(m3)

# Perform the same pattern of analysis with lm()
# not mixed-effects, is an analysis of covariance
# with size as the response variable and N and farm
# as predictors (four model, same pattern as in
# the fixed effects equations above and with no
# random effects at all)

#### using lm() without random effects
m6=lm(size~N*farm) # full model
m7=lm(size~N+farm) # common slope, different intercepts
m8=lm(size~N)      # common slope and intercept
m9=lm(size~1)      # no effect of N
anova(m6,m7,m8,m9)

## Are your conclusions different?

## same conclusion - common slope but different 
## intercepts is best model

anova(m7)

## still get highly significant effects
## for both Nitrogen and individual farms.
## Nevertheless, lme() is vastly superior to lm() 
## when there is unequal replication.
