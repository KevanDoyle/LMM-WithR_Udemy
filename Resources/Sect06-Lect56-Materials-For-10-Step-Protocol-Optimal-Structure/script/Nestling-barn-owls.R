###############################################
#####                                     #####
#####          NESTLING BARN OWLS         #####
#####                                     #####
###############################################

# Roulin and Bersier (2007) analyzed the begging
# behavior of nestling barn owls. They looked at
# how nestlings responded to the presence of the
# father and of the mother.

# Sampled 27 nests and studied vocal begging
# behavior when the parents brought prey. Were
# from 2 to 7 nestlings per nest.

# Our response variable is 'negotiation': number
# of calls made by all offspring in the absence
# of the parents during 30-s time intervals made
# every 15 minutes (before parent arrived).

# Number of calls is divided by number of nestlings.

# We could improve this by analyzing with a 
# Poisson distribution (but we won't here).

# Explanatory variables: sex of parent; treatment
# of food; and arrival time of parent.

# 1/2 nests wre given extra prey; and from other
# half, prey (remaining) was removed. These were
# "food-satisfied" and "food-deprived"

# Treat nest as random effect....multiple obs from
# each nest that are correlated.

# We do not begin with a model with nest as a
# random effect. We use a 10-step protocol.

# Step 1: Linear Regression

# negotiation ~ sex of parent, arrival time, food trt
# import data, perform lm, draw graph:

getwd()
library(AED) 
file.exists("owls.txt")
Owls <- read.table("owls.txt", header=T)

names(Owls)

# "FoodTreatment"      "SexParent"
#[4] "ArrivalTime"        "SiblingNegotiation" "BroodSize"
#[7] "NegPerChick"

boxplot(NegPerChick~Nest,data=Owls)

boxplot(NegPerChick~FoodTreatment,data=Owls)

boxplot(NegPerChick~SexParent,data=Owls)

plot(x=Owls$ArrivalTime,y=Owls$NegPerChick)

# Step 1: Linear Regression

# negotiation ~ sex of parent,arrival time,food trt
# import data, perform lm, draw graph:

# Looking for gender effect so include
# an interaction with everything

M.lm=lm(NegPerChick~SexParent*FoodTreatment+SexParent*ArrivalTime,
        data=Owls)
plot(M.lm,select=c(1))

# plot shows heterogenerity but no clear
# pattern so simply take stab w/ log10 transform

Owls$LogNeg<-log10(Owls$NegPerChick+1)
# refit the model
M2.lm=lm(LogNeg~SexParent*FoodTreatment+SexParent*ArrivalTime,
         data=Owls)
# extracts standardized residuals
E=rstandard(M2.lm)

op<-par(mar=c(3,3,2,2))
# plot residuals versus nest (nominal variable)
boxplot(E~Nest,
        data=Owls,
        axes=FALSE,
        ylim=c(-3,3))
abline(0,0) # adds horiz line at y = 0
axis(2)
text(1:27,-2.5, 
     levels(Owls$Nest),
     cex=0.75, srt=65)
par(op)

# in boxplot, do see differences in residuals
# for each nest...is justification for leaving nest
# in the model as either a fixed or random term.

# Step 2 of protocol: 
# Fit the Model with GLS

# so can compare lm model with mixed effects model

library(nlme)
# store the equation in Form
Form<-formula(LogNeg~SexParent*FoodTreatment+SexParent*ArrivalTime)
# run gls model, is identical output at lm()
M.gls=gls(Form,data=Owls)

# Step #3 Choose a variance structure

# choose to fit random intercept model as
# LogNegij ~ a + B1 x SexParentij
#   + B2 x FoodTreatmentij
#   + B3 x ArrivalTimeij
#   + B4 x SexParentij x FoodTreatmentij
#   + B5 x SexParentij x ArrivalTimeij + ai + errorij

# LogNegij is the log-10 transformed sibling 
# negotiation for observation j at nest i.

# SexParent, FoodTreatment are nominal w 2 levels

# ArrivalTime is continuous variable

# ai is a random intercept normally distributed

# errorij is residual is normally distributed and
# is independent of ai

# Step 4: Fit the LME Model
M1.lme=lme(Form,random=~1|Nest,
           method="REML",data=Owls)

# Step 5: Compare New Model with Old Model to see
# if we need the random intercept term in lme

# can do this even tho used REML since used gls()

anova(M.gls,M1.lme)

# Note L.Ratio is 28.658 at p < 0.0001 . . the 
# random intercept is highly significant

# AIC also considerably smaller at 37.715

# Step 6: Everything OK?

# Next on agenda: Do we have homogeneity of
# variance in model and independence

# Should we expect residual spread per sex or
# per treatment (or over time)?

# extract residuals:
E2 <- resid(M1.lme, type="normalized")
# extract fitted values:
F2 <- fitted(M1.lme)
op <- par(mfrow=c(2,2), mar=c(4,4,3,2))
MyYlab = "Residuals"

plot(x=F2,y=E2,
     xlab="Fitted values",
     ylab=MyYlab)
boxplot(E2~SexParent,
        data=Owls,
        main="Sex of parent",
        ylab=MyYlab)
boxplot(E2~FoodTreatment,
        data=Owls,
        main="Food treatment",
        ylab=MyYlab)
plot(x=Owls$ArrivalTime,
     y=E, main="Arrival time",
     ylab=MyYlab, 
     xlab="Time (hours)")

# graphs do not show clear violation of 
# heterogeneity

# is possibly a violation of independence
# along arrival time, but generally 
# everything ok so far

par(op) # set graphics back to original

# Steps 7 and 8 of the protocol: 
# The Optimal Fixed Structure: Here we look at
# optimal model in terms of Ind Vars sex, food
# treatment, arrival time, and the interactions

M1.lme=lme(Form,
           random=~1|Nest,
           method="REML",
           data=Owls)
# lets look at significance of parameters
summary(M1.lme)
# p-values slightly different as it
# applies sequential testing
anova(M1.lme)

# Neither interaction terms is significant

# The preferred option is a likelihood ratio test
# We drop the interaction terms due to above tests
M1.Full=lme(Form,
            random=~1|Nest,
            method="ML",
            data=Owls)
# M1.A just drops sex-food interaction
M1.A=update(M1.Full,.~.-SexParent:FoodTreatment)
# M1.B only drops sex-arrival time interaction
M1.B=update(M1.Full,.~.-SexParent:ArrivalTime)
anova(M1.Full, M1.A)
anova(M1.Full, M1.B)

# no difference, both can be dropped

# but we do it again with only sex-time interaction in full
Form2 <- formula(LogNeg~SexParent+FoodTreatment+SexParent*ArrivalTime)
M2.Full=lme(Form2, 
            random= ~1| Nest, 
            method = "ML", 
            data = Owls)
# drop food treatment ind var
M2.A=update(M2.Full, .~. -FoodTreatment)
# drop the sex-arrival time interaction
M2.B=update(M2.Full, .~. -SexParent:ArrivalTime)
anova(M2.Full,M2.A)
anova(M2.Full,M2.B)

# sex-arrival time interaction not significant
# so we drop it in Form3, just main effects

# only have main effects in Form3:
Form3 <- formula(LogNeg~SexParent+FoodTreatment+ArrivalTime)
M3.Full <- lme(Form3, 
               random= ~1| Nest, 
               method = "ML", 
               data = Owls)
# drop each one successively:
M3.A <- update(M3.Full, .~. -FoodTreatment)
M3.B <- update(M3.Full, .~. -SexParent)
M3.C <- update(M3.Full, .~. -ArrivalTime)
anova(M3.Full,M3.A)
anova(M3.Full,M3.B)
anova(M3.Full,M3.C)

# term sex of parent is not significant so we get
# rid of it in the full model for round 4:
Form4 <- formula(LogNeg ~ FoodTreatment + ArrivalTime)
M4.Full <- lme(Form4, 
               random= ~1| Nest, 
               method = "ML", 
               data = Owls)
# Get rid of food treatment:
M4.A <- update(M4.Full, .~. -FoodTreatment)
# Get rid of arrival time:
M4.B <- update(M4.Full, .~. -ArrivalTime)
anova(M4.Full,M4.A)
anova(M4.Full,M4.B)

# They are both significant and thus
# should remain in the model

# So now we know which terms should be included
# in the model, so we 'zero in' on refinement -
# we refit with REML and validate the model

# Step 9 of the Protocol:
# Refit with REML and Validate

# Model we have selected is
# LogNegij ~ a + B2 x FoodTreatmentij
#              + B3 x ArrivalTime + ai + errorij

# Here we estimate the parameters:

M5 <- lme(LogNeg ~ FoodTreatment + ArrivalTime, 
          random= ~1| Nest, 
          method = "REML", 
          data = Owls)
summary(M5)

# Fixed Effects:
# slope for food treatment is -0.175 so
# sibling negotiation from a food-satiated owl
# is -0.175 lower (on the log-10 scale) than a
# food-deprived sibling (i.e. siblings are
# quieter if they have more food)

# Slope for arrival time is -0.03, means that
# later in night the parents arrive, the lower
# the level of sibling negotiation

# Random Effects:

# random intercept ai is normally distributed
# with a mean 0 and variance 0.09^2

# residual term errorij is normally distributed
# with mean 0 and variance 0.23^2

# can now calculate correlations between obser-
# vations from same nest: 0.09^2/(0.09^2+0.23^2)
# = 0.13. This is low, but significant as shown
# by LRT above

# Note high correlation between intercept and
# slope for arrival (-0.984). Is because all
# arrival values are between 22 and 30 (6am)

# Intercept is value of response if all explana-
# tory variables are 0 which is outside the
# arrival time range

# But high correlation means small change in
# slope can have large change of the intercept

# Check residuals (again)

# Sex and food are categorical, arrival is
# continuous

E2<-resid(M5,type="normalized")
F2<-fitted(M5)
op<-par(mfrow=c(2,2),mar=c(4,4,3,2))
MyYlab="Residuals"

plot(x=F2,y=E2,xlab="Fitted values",
     ylab=MyYlab)
boxplot(E2~SexParent,data=Owls,
        main="Sex of parent",ylab=MyYlab)
boxplot(E2~FoodTreatment,data=Owls,
        main="Food treatment",ylab=MyYlab)
plot(x=Owls$ArrivalTime,y=E,
     main="Arrival time",ylab=MyYlab,
     xlab="Time (hours)")
par(op)

# is no clear pattern, is downsloping for
# residuals vs fitted and upward for residuals
# versus arrival time

# Step 10, ain't done yet !

library(lattice)

# We get fancy and do a multipanel that shows
# residuals versus arrival time for each sex-
# food treatment combination. We add a LOESS
# smoother (with a span of 0.5) which should 
# not show a pattern, but it does raise suspicion

xyplot(E2~ArrivalTime|SexParent*FoodTreatment,
       data=Owls,
       ylab="Residuals",
       xlab="Arrival time (hours)",
      panel=function(x,y){
    panel.grid(h=-1, v= 2)
    panel.points(x,y,col=1)
    panel.loess(x,y,span=0.5,col=1,lwd=2)})
    
# So we fit it with an additive mixed model
# Now our model is:
# LogNegif ~ a + B2 x FoodTreatmentij 
#              + f(ArrivalTimeij) + ai + errorij

# term b3 x ArrivalTime has been replaced by
# f(ArrivalTimeij), a smoother (smoother spline)

# we are looking for a straight line when we
# fit it with a smoothing function

# Simon Wood's GAMs:
library(mgcv)
M6 <- gamm(LogNeg ~ FoodTreatment + s(ArrivalTime),
        random=list(Nest=~1),data=Owls)

# we do not specify a family, so uses gaussian

# object M6 has an lme and a gam component:
summary(M6)
str(M6)
# gives detailed output on the smoothers and
# the parametric terms in the model:
summary(M6$gam)

# a more compact presentation of results
anova(M6$gam)

# plots the smoothers for additive mixed model
# solid line is the estimated smoother and dotted
# are 95% point-wise confidence bands
# Horizontal axis is arrival time in hours
# Vertical is contribution of the smoother
# to the fitted values (smoother centered on 0)
plot(M6$gam)

# confirms that effect of arrival time is
# non-linear, not good for lme results

# plots normalized residuals versus fitted
# values (can assess homogeneity)
plot(M6$lme)

# detailed output on estimated variances
summary(M6$lme)

############################################

