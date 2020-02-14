######################################################
#####                                            #####
#####      SCRIPT FOR SPLIT YIELD EXERCISE       #####
#####                                            #####
######################################################

getwd()
setwd("c:\\temp") # to set the directory to c:\temp
file.exists("splityield.txt") # will return T if file there

# read in the file and assign to data frame "results". 
yields <- read.table("c:\\temp\\splityield.txt",header=T)
attach(yields)
names(yields)

# install.packages("nlme") if have not installed the nlme package
library("nlme") # to load it into your workspace

# The fixed-effects part of the model is specified in 
# just the same way as in a straightforward factorial
# experiment: yield~irrigation*density*fertilizer. The 
# random-effects part of the model says that we want the
# random variation to enter via effects on the intercept 
# (which is parameter 1) as random=~1. Finally, we define 
# the spatial structure of the random effects after the 
# 'given' symbol '|' as: block/irrigation/density.

model <- lme(yield~irrigation*density*fertilizer,
             random=~1|block/irrigation/density)
summary(model)

# Take a look at the results ONLY THROUGH THE FIRST BLOCK
# OF FIXED EFFECTS (that is, the columns for 'Value',
# 'Std.Error', 'DF', 't-value' and 'p-value'). What does this
# output suggest are the (only) significant effects (HINT:
# there are only two of them). Is the three-way interaction
# significant? (HINT: No.). So we remove it and refit the model,
# fitting all terms up to two-way interactions:

model <- lme(yield~(irrigation+density+fertilizer)^2,
             random=~1|block/irrigation/density)
summary(model)

# The fertilizer by density interaction is not significant,
# so we remove it, run the model again and examine the results

model <- lme(yield~irrigation*density+irrigation*fertilizer,
             random=~1|block/irrigation/density)
summary(model)

# The point is, you must do model simplification to arrive
# at appropriate p values.

# If you want to compare results of different models using
# ANOVA, you must use maximum likelhood (method="ML"):


model.lme<-lme(yield~irrigation*density*fertilizer,
               random=~ 1| block/irrigation/density,method="ML")
model.lme.2<-update(model.lme,~. - irrigation:density:fertilizer)
anova(model.lme,model.lme.2)

# p-value from model comparison above is NOT
# significant, go with simpler model

# Try to continually simplify the model until you get 
# to one that "looks best". We will perform this in 
# class on December 5 and we will generate some 
# model-checking plots to confirm we have the 
# "best fit".

# take out density x fertilizer interaction
# this simpler model is just as good p = 0.3811
model.lme.3<-update(model.lme.2,~. - density:fertilizer)
anova(model.lme.3,model.lme.2)

# simpler model not as good (p=0.0038)
model.lme.4<-update(model.lme.3,~. - irrigation:fertilizer)
anova(model.lme.3,model.lme.4)

# do one more, simpler model not as good (p=0.0029)
model.lme.5<-update(model.lme.2,~. - irrigation:density)
anova(model.lme.5,model.lme.2)

# The irrigation-fertilizer interaction is more 
# significant (p=0.0038 compared to p=.00081)
# under this mixed-effects model than it was in 
# the linear model earlier, as is the irrigation-
# density interaction (p = 0.0029 compared to
# p = .0016 33). You need to do the model
# simplification in lme to uncover the significance 
# of the main effect and interaction terms,
# but it is worth it, because the lme analysis 
# can be more powerful. The minimal adequate
# model under the lme is:

summary(model.lme.3)

# Model checking plots look decent
plot(model.lme.3)

# Response variable is a reasonable linear function
# of the fitted values
plot(model.lme.3,yield~fitted(.))

# Errors are reasonable close to normally
# distributed in all four blocks
qqnorm(model.lme.3, ~resid(.)|block)