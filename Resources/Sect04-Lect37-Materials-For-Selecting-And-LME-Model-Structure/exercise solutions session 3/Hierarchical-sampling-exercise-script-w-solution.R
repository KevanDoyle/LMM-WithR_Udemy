##############################################
#####    Mixed Effects Model Exercise:   #####
#####    Hierarchical Sampling and       #####
#####   Variance Components Analysis     #####
##############################################

# Hierarchical data are often encountered in 
# observational studies where information is 
# collected at a range of different spatial scales. 
# Consider an epidemiological study of childhood 
# diseases in which blood samples were taken for 
# individual children, households, streets, 
# districts, towns, regions, and countries. 
# All these categorical variables are random effects. 
# The spatial scale increases with each step in the 
# hierarchy. The interest lies in discovering 
# where most of the variation originates: 
# is it between children within households 
# or between districts within the same town? 

# The following example has a slightly simpler 
# spatial structure than this: infection is 
# measured for two replicate males and females 
# within each of three families within four streets 
# within three districts within five towns 
# (720 measurements in all). We want to carry 
# out a variance components analysis. 
# Here are the data:
  
hierarchy <- read.table("c:\\temp\\hre.txt",header=T)
attach(hierarchy)
names(hierarchy)

library("nlme")
library("lattice")

model1 <-lme (subject~1,
              random=~1|town/district/street/family/gender)
summary(model1)

# Fitted with REML

# Need to calculate variance components.
# Get SDs of random effects, square them and
# then express them as percentage of total

sds <- c(1.150604,1.131932,1.489864,1.923191,3.917264,0.9245321)
vars <- sds^2
100*vars/sum(vars)

# This indicates that the gender effect (62%) 
# is much the most important component of overall
# variance. Next most important is variation from 
# family to family (15%).

# For comparison, here is the layout of the output 
# for the same analysis using lmer:

library(lme4)
model1<-lmer(subject~1+(1|town/district/street/family/gender))
summary(model1)

### Model Simplification in Hierarchical Sampling

# We need to know whether all of the random effects 
# are required in the model. The key point to grasp 
# here is that you will need to recode the factor 
# levels if you want to leave out a random effect 
# from a larger spatial scale. Suppose we want to 
# test the effect of leaving out the identity of 
# the towns. Because the districts were originally 
# coded with the same names within each town,

levels(district)

# we shall need to create 15 new, unique district 
# names. Much the simplest way to do this is
# to use paste to combine the town names and the 
# district names:
  
newdistrict <- factor(paste(town,district,sep=""))
levels(newdistrict)

# In model2 we leave out the random effect for 
# towns and include the new factor for districts:

library(nlme)
model1 <- lme(subject~1, random=~1|town/district/street/family/gender)
model2 <- lme(subject~1, random=~1|newdistrict/street/family/gender)
anova(model1,model2)

# Was there any significant effect attributable to 
# differences between towns? No, evidently not 
# (p=0.2674)

# The next question concerns differences between 
# the districts. Because the streets within 
# districts were all coded in the same way in 
# the original dataframe, we need to create 60 
# unique codes for the different streets:
  
newstreet<-factor(paste(newdistrict,street,sep=""))
levels(newstreet)

# Now fit the new model leaving out both towns 
# and districts,

model3 <- lme(subject~1,
              random=~1|newstreet/family/gender)

# and compare this with model2 from which towns 
# had been removed:
  
anova(model2,model3)

# Was this simplication justified? Can we conclude 
# that there is a significant variation from 
# district to district? The simplification was not
# justified (p=0.0184) so we conclude that there
# is significant variation from district to district

#### Fixed Effects in Hierarchical Sampling

# Consider gender as fixed effect since was
# so much of %

# Must use method="ML"

# Gender as fixed effect
# versus no fixed effect
model10<-lme(subject~gender,
             random=~1|town/district/street/family/gender,
             method="ML")
model11<-lme(subject~1,
             random=~1|town/district/street/family/gender,
             method="ML")
anova(model10,model11)

# Gender as fixed effect is superior

summary(model10)

# Can see what the parameter values are by
# looking at the treatment means
tapply(subject,gender,mean)

# The intercept in the lme is the mean for
# females and the gender.male effect is the
# difference between the male and female
# means: 7.04555 - 8.976328=-1.930773

### Error Plots from Hierarchical Analysis

library(nlme)
library(lattice)
trellis.par.set(col.whitebg())

# standard plot(model) gives single panel
# of standardized residuals as function of
# of fitted values
plot(model,gender~resid(.))

# groupedData object gives more
# comprehensive model checking, but must refit
# the model with groupedData object
hs<-groupedData(subject~gender|town/district/street/family/gender/replicate,
                outer=~gender,
                data=hierarchy)
model <- lme(subject~gender,
             random=~1|town/district/street/family/gender,data=hs)

# inspect constancy of variance across towns
# and check for heteroscedasticity
plot(model,resid(.,type="p")~fitted(.)|town)

# Test for normality 
# use QQ applied to panels
qqnorm(model,~resid(.)|gender)

qqnorm(model,~resid(.)|town)

# To assess normality of random effects
# need to specify level of interest (level 3 here)
qqnorm(model,~ranef(.,level=3))

# plot response variable against fitted values
plot(model,subject~fitted(.))
