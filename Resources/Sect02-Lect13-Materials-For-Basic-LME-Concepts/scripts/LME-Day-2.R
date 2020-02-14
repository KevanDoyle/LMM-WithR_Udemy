#############################################
######   LME DAY 2 BEACHES AND SUCH    ######
#############################################

# Mixed Effects Models and Extensions in 
# Ecology with R (2009)
# Zuur, Ieno, Walker, Saveliev and Smith.    

# This program is free software; 
# you can redistribute it and/or modify
# it under the terms of the GNU General 
# Public License as published by
# the Free Software Foundation; 
# either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the 
# hope that it will be useful,
# but WITHOUT ANY WARRANTY; 
# without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A 
# PARTICULAR PURPOSE.  See the
# GNU General Public License for 
# more details.

# Chapter deals with Gaussian linear and
# additive mixed modeling methods and their
# application on nested data. Sometimes
# nested data is called hierarchical data 
# or multilevel data in different fields.

# Zuur et al (2007) used marine benthic data
# from nine inter-tidal areas along the Dutch
# coast.

# In each inter-tidal area (denoted by 'beach')
# five samples were taken, and the macro-fauna
# and abiotic variables were measured.

# Underlying question for these data is
# whether there is a relationship between
# species richness, exposure, and NAP.
# NAP is height wrt mean tidal level.
# Exposure is an index composed of the
# following elements: wave action, length
# of the surf zone, slope, grain size, and
# the depth of the anaerobic layer.

# Species Richness is a count (number of species)
# so a GLM with a Poisson might be appropriate.
# But we use a linear model here.

# Model is:
# Rij = a + B1 x NAPij + B2 x Exposurei + errorij
# with errorij ~ N(0, sigma-squared)

# Rij is the species richnoess at site j on beach i,
# NAP ij is corresponding NAP value, Exposurei on
# beach i, and errorij is unexplained variance.

# Are 5 sites under 9 beaches.

# Exposure is nominal with two levels.

# Since have 5 sites per beach, the Richness values 
# (Richness is the dependent variable) at these five
# sites are likely to be more related to each other
# than to the richness values from sites on different
# beaches.

# The lm() model does not take this relatedness
# into account.

## 2-Stage Analysis Method

# First stage is applying a linear regression model
# on data of one beach using

# Rij = a + B1 x NAPij + errorij (no B2 x Exposurei)

# So, for one beach, we have 5 measure values of Richness,
# one for each of 5 sites for that beach

library(AED)
getwd()
file.exists("RIKZ.txt")
RIKZ <- read.table("RIKZ.txt",header=T)
attach(RIKZ)
head(RIKZ)
names(RIKZ)
# Model is applied on data of each beach,
# using a for loop and resulting
# in nine estimated values for
# the slope and intercept:

Beta <- vector(length=9)
for (i in 1:9){
  tmpout<-summary(lm(Richness~NAP,
                    # subset ensures data from
                    # each beach analyzed in
                    # each loop
                    subset = (Beach==i),
                    data=RIKZ))
 # extracts and stores slope for NAP
  Beta[i]<-tmpout$coefficients[2,1]
}

# 9 estimated slopes for NAP all different:
Beta

# NAP is NOT significant anyway...

# Second Step: Nine estimated regression coefficients
# are modeled as a function of Exposurei (was left out):

# B-hati = n + rho x Exposurei + bi   i = 1.....9

# Is a one-way ANOVA
# Exposurei is (nominal) explanatory variable (2 levels)
# rho is corresponding regression parameter
# n is the intercept

# Exposure is just a category with
# two levels, can show p-value of exposure on
# the nine slopes is 0.22 (not significant)
# and bi is random noise (like error)

ExposureBeach <- c("a","a","b","b","a",
                   "b","b","a","a")
# regress 2 levels of exposure onto 9 coefficients
tmp2 <- lm(Beta ~ factor(ExposureBeach),data=RIKZ)
summary(tmp2)

# is not significant p-value of 0.22

## The Linear Mixed-Effects Model: Combine
# both earlier steps into a single model

# LME Model is called the Laird and Ware model
# formulation based on paper by Laird and 
# Ware in 1982: three examples:
# 1) random intercept model
# 2) random intercept and slope model
# 3) random effects model

### Random Intercept Model first: Allows for
# random shifts around the intercept resulting
# in fitted lines parallel to the 'population'
# (average) fitted line.

# We model richness as a linear function of NAP
# where intercept is allowed to change per beach
# As linear regression:
# Rij = a + B1 x Beachi + B2 x NAPij + errorij

# Nine beaches (levels), first level used as
# a baseline. We do not care about the beach
# (intercept) effects so we treat it as a 
# random effect

# Difference lme() and lm() is that we need
# to specify the random component
# is.factor(RIKZ$Beach)
library(nlme)
RIKZ$fBeach <- factor(RIKZ$Beach)
Mlme1 <- lme(Richness ~ NAP, 
             # shows it as random intercept model:
             # fBeach is a nominal variable
             random = ~1 | fBeach,data=RIKZ)
summary(Mlme1)

# We use AIC and BIC for model selection (later)
# Rest of output split up into random effects and
# fixed effects (what we care about this time)

# Residual variance is 3.05^2
# Variance for random intercept is 2.94^2

# Fixed Effects part shows intercept a is 6.58
# and slope B for exposure is -2.56
# Both parameters are signif diff from 0 at
# p = 0.05

# What does all of this mean? Let's plot the
# fitted values

## Draw Plots

# Thick line is the fitted fixed component
# sometimes called the population model

# Other lines are obtained by adding the
# contribution of bi for each beach i to the
# population fitted curve.

### SO: RANDOM INTERCEPT MODEL IMPLIES ONE AVERAGE
### CURVE (THE THICK LINE) that can be shifted
### up or down for each beach. The slopes do not
### change.

# level=0 takes fitted values
# from population model
F0 <- fitted(Mlme1,level=0)

# level=1 gives 'within-beach' fitted values:
F1<-fitted(Mlme1,level=1)
I<-order(RIKZ$NAP)
NAPs<-sort(RIKZ$NAP)
plot(NAPs,F0[I],lwd=4,type="l",
     ylim=c(0,22),
     ylab="Richness",xlab="NAP")
for (i in 1:9){
   x1<-RIKZ$NAP[RIKZ$Beach==i]
   y1<-F1[RIKZ$Beach==i]
   K<-order(x1)
   lines(sort(x1),y1[K])
}
text(RIKZ$NAP,RIKZ$Richness,
     RIKZ$Beach,cex=0.9)

## Random Intercept and Slope Model

# Previous model allowed for random shift around
# the intercept resulting in individual fitted lines
# parallel to the population fitted line.

# We can essentially do the same 'thing' for the slope.

# Why / How is this?

# Suppose that relationship between species richness
# and NAP is different on each beach, i.e.
# Ri = factor(Beach) + NAP x factor(Beach)

# Is a linear regression model with one nominal
# variable, one continuous variable, and an
# interaction between them, is an ANCOVA

# We are not interested in the beach effect per se
# but if there is any between-beach variation and a
# NAP-Beach interaction, then we cannot ignore
# these terms

# If we do, we get more systematic variation in 
# the residuals, or potentially biased inference.

# So to estimate model degrees of freedom more
# efficiently, we apply the mixed effects model
# with a random intercept (as before) AND a
# random slope

# The R code just extends the previous R code we used
# for the random intercept model:

# Previous Random Intercept:
# Mlme1 <- lme(Richness ~ NAP, 
              # shows it as random intercept model:
              # fBeach is a nominal variable
#             random = ~1 | fBeach,data=RIKZ)

# allows for more degrees of freedom if needed
# because of interaction
Mlme2 <- lme(Richness ~ NAP,
             random = ~1 + NAP | fBeach,  # + NAP only diff
             data = RIKZ)
summary(Mlme2)

# Later we discuss how to compare the two models and how 
# to judge which one is better. Here we note that random
# intercept and slope model has a lower AIC

# The model allows for random variation about the
# population intercept (3.55^2 = 12.5) AND random
# variation in slopes at the nine beaches (1.71^2 = 2.92)

# There is more variation around the intercepts
# than the slopes.

# Also, there is a high correlation between the random
# intercepts and slopes (-0.99; this is potentially
# problematic). This means that beaches with a high
# positive intercept also have a high negative slope.

# Note difference plotting the fitted lines for the
# beaches from the the random intercept (alone) model:

# level=0 takes fitted values
# from population model
F0<-fitted(Mlme2,level=0)

# level=1 gives 'within-beach' fitted values:
F1<-fitted(Mlme2,level=1)
I<-order(RIKZ$NAP)
NAPs<-sort(RIKZ$NAP)
plot(NAPs,F0[I],lwd=4,type="l",
     ylim=c(0,22),
     ylab="Richness",xlab="NAP")
for (i in 1:9){
  x1<-RIKZ$NAP[RIKZ$Beach==i]
  y1<-F1[RIKZ$Beach==i]
  K<-order(x1)
  lines(sort(x1),y1[K])
}
text(RIKZ$NAP,RIKZ$Richness,
     RIKZ$Beach,cex=0.9)

## Random Effects Model: What is this model?

# A random Effects model has no B parameter 
# There is no slope coefficient only an intercept.

# We can achieve this Random Effects Model by
# dropping the NAP variable with model:
# Ri = a + bi + errori

# The bi (noise, disturbance) term is normally
# distributed with mean 0 and variance d^2; 
# errori (epsilon) is also normally distributed
# with mean 0 and variance sigma-squared.

# Model implies Richness is modelled as an
# intercept plus a random term bi that is
# allowed to differ per beach. Here is R code:

Mlme3 <- lme(Richness ~ 1, 
             random = ~1 | fBeach,
           data = RIKZ)
summary(Mlme3)

# The standard deviation (what's left over) which is
# d and sigma-squared are 3.23 and 3.93.

# Later we discuss how to choose between a random effects
# model, random intercept model, and random intercept
# plus slope model.
