###################################################
####       LINEAR MIXED MODELS OVERVIEW       #####
###################################################

### GENERAL SETUP

# must install, then load these R packages:
install.packages("MVA")
library("MVA")
install.packages("lattice")
library("lattice")
install.packages("nlme")
library("nlme")

### SETUP Small Example DataSet
# This is all for show for you
# The data is available regardless
exd <- data.frame(ID = factor(1:6), 
                  Group = gl(2, 3), 
                  matrix(rpois(6 * 4, lambda = 10), 
                         nrow = 6))
colnames(exd)[-(1:2)] <- paste("Day", c(1, 2, 5, 7), sep = ".")
ex_wide <- exd

### Take a look at it

ex_wide

# Let's pretend this data comes from a clinical trial
# in which individuals have been assigned to two
# treatment groups and have some response variable
# of interest recorded on days 1, 2, 5 and 7 (which
# represent the repeated measurements on an individua).

### Go From Wide to Long
# reshape() function from reshape package
# 'varying' contains names of variables containing
# the repeated measurements. Note names consist of:
# name of variable '.' day of measurement.

# Need 'long' form to run lme() and lmer()
# However, 'wide' form more convenient and works
# with some plots and with some computations
# of summary statistics.
reshape(ex_wide, direction = "long", idvar = "ID", 
        varying = colnames(ex_wide)[-(1:2)])

# to just look at first six records:
head(reshape(ex_wide, direction = "long", idvar = "ID", 
             varying = colnames(ex_wide)[-(1:2)]))

### Here's our timber data in wide format
# 'timber' comes from Crowder(1998)
# "timber" gives the loads required to produce
# slippage 'x' of a timber specimen in a clamp.

# Are 8 specimens each with 15 repeated measurements each

"timber" <-
matrix(c(0., 0., 0., 0., 0., 0., 0., 0., 2.3799999999999999, 2.6899999999999999, 2.8500000000000001, 2.46,
        2.9700000000000002, 3.96, 3.1699999999999999, 3.3599999999999999, 4.3399999999999999, 4.75,
        4.8899999999999997, 4.2800000000000002, 4.6799999999999997, 6.46, 5.3300000000000001, 5.4500000000000002,
        6.6399999999999997, 7.04, 6.6100000000000003, 5.8799999999999999, 6.6600000000000001, 8.1400000000000006,
        7.1399999999999997, 7.0800000000000001, 8.0500000000000007, 9.1999999999999993, 8.0899999999999999,
        7.4299999999999997, 8.1099999999999994, 9.3499999999999996, 8.2899999999999991, 8.3200000000000003,
        9.7799999999999994, 10.94, 9.7200000000000006, 8.3200000000000003, 9.6400000000000006, 10.720000000000001,
        9.8599999999999994, 9.9100000000000001, 10.970000000000001, 12.23, 11.029999999999999, 9.9199999999999999,
        11.06, 11.84, 11.07, 11.06, 12.050000000000001, 13.19, 12.140000000000001, 11.1, 12.25, 12.85,
        12.130000000000001, 12.210000000000001, 12.98, 14.08, 13.18, 12.23, 13.35, 13.83, 13.15, 13.16, 13.94,
        14.66, 14.119999999999999, 13.24, 14.539999999999999, 14.85, 14.09, 14.050000000000001, 14.74,
        15.369999999999999, 15.09, 14.19, 15.529999999999999, 15.789999999999999, 15.109999999999999,
        14.960000000000001, 16.129999999999999, 16.890000000000001, 16.68, 16.07, 17.379999999999999,
        17.390000000000001, 16.690000000000001, 16.239999999999998, 17.98, 17.780000000000001, 17.940000000000001,
        17.43, 18.760000000000002, 18.440000000000001, 17.690000000000001, 17.34, 19.52, 18.41, 18.219999999999999,
        18.359999999999999, 19.809999999999999, 19.460000000000001, 18.710000000000001, 18.23, 19.969999999999999,
        18.969999999999999, 19.399999999999999, 18.93, 20.620000000000001, 20.050000000000001, 19.539999999999999,
        18.870000000000001)
, nrow = 8, ncol = 15)

slippage <- c((0:10)/10, seq(from = 1.2, to = 1.8, by = 0.2))

colnames(timber) <- paste("s", slippage, sep = "")
timber <- as.data.frame(timber)
timber$specimen <- factor(paste("spec", 1:nrow(timber), sep = ""))

# put it into long form:
timber.dat <- reshape(timber, direction = "long", idvar = "specimen",
        varying = matrix(colnames(timber)[1:15], nr = 1),
        timevar = "slippage")
names(timber.dat)[3] <- "loads"
timber.dat$slippage <- slippage[timber.dat$slippage]
timber <- timber.dat
timber

### Here's the plasma data in wide form
# 'plasma' comes from Zerbe (1979). Are 'plasma
# inorganic phosphate measurements' obtained from
# 13 control and 20 obese patients 0, 0.5, 1, 1.5,
# 2, and 3 hours after an oral glucose challenge.

"plasma" <- 
matrix(c(4.2999999999999998, 3.7000000000000002, 4., 3.6000000000000001, 4.0999999999999996, 3.7999999999999998,
        3.7999999999999998, 4.4000000000000004, 5., 3.7000000000000002, 3.7000000000000002, 4.4000000000000004,
        4.7000000000000002, 4.2999999999999998, 5., 4.5999999999999996, 4.2999999999999998, 3.1000000000000001,
        4.7999999999999998, 3.7000000000000002, 5.4000000000000004, 3., 4.9000000000000004, 4.7999999999999998,
        4.4000000000000004, 4.9000000000000004, 5.0999999999999996, 4.7999999999999998, 4.2000000000000002,
        6.5999999999999996, 3.6000000000000001, 4.5, 4.5999999999999996, 3.2999999999999998, 2.6000000000000001,
        4.0999999999999996, 3., 3.7999999999999998, 2.2000000000000002, 3., 3.8999999999999999, 4.,
        3.1000000000000001, 2.6000000000000001, 3.7000000000000002, 3.1000000000000001, 3.2999999999999998,
        4.9000000000000004, 4.4000000000000004, 3.8999999999999999, 3.1000000000000001, 5., 3.1000000000000001,
        4.7000000000000002, 2.5, 5., 4.2999999999999998, 4.2000000000000002, 4.2999999999999998, 4.0999999999999996,
        4.5999999999999996, 3.5, 6.0999999999999996, 3.3999999999999999, 4., 4.4000000000000004, 3.,
        2.6000000000000001, 3.1000000000000001, 2.2000000000000002, 2.1000000000000001, 2., 2.3999999999999999,
        2.7999999999999998, 3.3999999999999999, 2.8999999999999999, 2.6000000000000001, 3.1000000000000001,
        3.2000000000000002, 3., 4.0999999999999996, 3.8999999999999999, 3.1000000000000001, 3.2999999999999998,
        2.8999999999999999, 3.2999999999999998, 3.8999999999999999, 2.2999999999999998, 4.0999999999999996,
        4.7000000000000002, 4.2000000000000002, 4., 4.5999999999999996, 4.5999999999999996, 3.7999999999999998,
        5.2000000000000002, 3.1000000000000001, 3.7000000000000002, 3.7999999999999998, 2.6000000000000001,
        1.8999999999999999, 2.2999999999999998, 2.7999999999999998, 3., 2.6000000000000001, 2.5, 2.1000000000000001,
        3.3999999999999999, 2.2000000000000002, 2.2999999999999998, 3.2000000000000002, 3.2999999999999998,
        2.6000000000000001, 3.7000000000000002, 3.8999999999999999, 3.1000000000000001, 2.6000000000000001, 
        2.7999999999999998, 2.7999999999999998, 4.0999999999999996, 2.2000000000000002, 3.7000000000000002, 
        4.5999999999999996, 3.3999999999999999, 4., 4.0999999999999996, 4.4000000000000004, 3.6000000000000001, 
        4.0999999999999996, 2.7999999999999998, 3.2999999999999998, 3.7999999999999998, 2.2000000000000002, 
        2.8999999999999999, 2.8999999999999999, 2.8999999999999999, 3.6000000000000001, 3.7999999999999998,
        3.1000000000000001, 3.6000000000000001, 3.2999999999999998, 1.5, 2.8999999999999999, 3.7000000000000002,
        3.2000000000000002, 2.2000000000000002, 3.7000000000000002, 3.7000000000000002, 3.1000000000000001,
        2.6000000000000001, 2.2000000000000002, 2.8999999999999999, 2.7999999999999998, 2.1000000000000001,
        3.7000000000000002, 4.7000000000000002, 3.5, 3.2999999999999998, 3.3999999999999999, 4.0999999999999996,
        3.2999999999999998, 4.2999999999999998, 2.1000000000000001, 2.3999999999999999, 3.7999999999999998, 2.5,
        3.2000000000000002, 3.1000000000000001, 3.8999999999999999, 3.3999999999999999, 3.6000000000000001,
        3.3999999999999999, 3.7999999999999998, 3.6000000000000001, 2.2999999999999998, 2.2000000000000002,
        4.2999999999999998, 4.2000000000000002, 2.5, 4.0999999999999996, 4.2000000000000002, 3.1000000000000001,
        1.8999999999999999, 3.1000000000000001, 3.6000000000000001, 3.7000000000000002, 2.6000000000000001,
        4.0999999999999996, 3.7000000000000002, 3.3999999999999999, 4.0999999999999996, 4.2000000000000002, 4.,
        3.1000000000000001, 3.7999999999999998, 2.3999999999999999, 2.2999999999999998, 3.6000000000000001,
        3.3999999999999999, 3.1000000000000001, 3.8999999999999999, 3.7999999999999998, 3.6000000000000001, 3.,
        3.5, 4., 4., 2.7000000000000002, 3.1000000000000001, 3.8999999999999999, 3.7000000000000002,
        2.3999999999999999, 4.7000000000000002, 4.7999999999999998, 3.6000000000000001, 2.2999999999999998, 3.5,
        4.2999999999999998, 3.5, 3.2000000000000002, 4.7000000000000002, 3.6000000000000001, 3.7999999999999998,
        4.2000000000000002, 4.4000000000000004, 3.7999999999999998, 3.5, 4.2000000000000002, 2.5,
        3.1000000000000001, 3.7999999999999998, 4.4000000000000004, 3.8999999999999999, 4., 4., 3.7000000000000002,
        3.5, 3.7000000000000002, 3.8999999999999999, 4.2999999999999998, 2.7999999999999998, 3.8999999999999999,
        4.7999999999999998, 4.2999999999999998, 3.3999999999999999, 4.9000000000000004, 5., 4., 2.7000000000000002,
        3.6000000000000001, 4.4000000000000004, 3.7000000000000002, 3.5, 4.9000000000000004, 3.8999999999999999,
        4., 4.2999999999999998, 4.9000000000000004, 3.7999999999999998, 3.8999999999999999, 4.7999999999999998, 
        3.5, 3.2999999999999998, 3.7999999999999998)
, nrow = 33, ncol = 8
,  dimnames = list(character(0)
, c("T0.0", "T0.5", "T1.0", "T1.5", "T2.0", "T2.5", "T3.0", "T4.0")))

time <- c(0, 0.5, 1, 1.5, 2, 3, 4)
plasma <- as.data.frame(plasma)
plasma$Subject <- factor(paste("id", 
                               formatC(1:nrow(plasma), 
                                       format = "g", 
                                       width = 2, 
                                       flag = "0"),
                               sep = ""))

plasma$group <- factor(c(rep("control", 20), 
                         rep("obese", 13)))

# Put the plasma data in 'long' form:
plasma <- reshape(plasma, direction = "long", 
                  idvar = "Subject",
                  varying = matrix(colnames(plasma)[1:8], nr = 1),
                  timevar = "time")

colnames(plasma)[4] <- "plasma"
plasma

# distinguishing feature of repeated measures study is that
# the response variable of interest has been recorded
# several times on each unit in the data set.

# Also have explanatory variables that have been recorded
# several times, or only once, in which case you have the
# same value for that IV at each time period measure
# of the DV. Otherwise, they vary ("time-varying
# covariates")

# Main objective is to characterize change in the repeated
# values of the response variable and to determine which
# explanatory variables are most associated with any
# change.

# Because several observations of the response variable
# are made on each individual, they are likely correlated.
# So you must account for this correlational structure
# in estimating the effects.

# There are many approaches; We are only going to look
# at linear mixed-effects models.

### LINEAR MIXED-EFFECTS MODELS
### FOR REPEATED MEASURES DATA

# Individual's patterns of responses depend on characteristics
# of that individual, including some unobserved. These unobserved
# variables are included in model as random variables, that is,
# random effects.

# Essential feature is that correlation among repeated measurements
# on same unit arises from shared, unobserved variables.

# "Local Independence" assumption: Conditional on values of
# random effects, repeated measurements are assumed independent.

### RANDOM INTERCEPT MODEL (SEE SLIDES)

### Fit regression model with long form of timber data

summary(lm(loads ~ slippage, data = timber))

# Can see slippage effect is large, highly significant
# But are assuming repeated observations are indepen-
# dent which is unrealistic

# RANDOM INTERCEPT MODEL
# and
# RANDOM INTERCEPT AND SLOPE MODEL

###################################################
### Must have lattice working for this
### high level plot call.
### Is good idea to run plots on anything
### before fitting data.
###################################################

# Is a plot of trajectories of each timber specimen
# over slippage levels...shows that loads required
# to achieve a given slippage level increase with
# slippage value.

# Explains large slippage effects from linear
# regression results.

xyplot(loads ~ slippage | specimen, 
       data = timber,
       layout = c(4, 2))

###################################################
### Fit two LME Models 8.2 and 8.3 using lme()
###
### Two Arguments: First one for FIXED EFFECTS;
### Second one for RANDOM EFFECTS
###
### Also Two Models: RANDOM INTERCEPT MODEL
### and RANDOM INTERCEPT AND SLOPE MODEL
###################################################
## RANDOM INTERCEPT MODEL:
## Assigns a random intercept
## to each level of specimen
timber.lme <- lme(loads ~ slippage, 
                  random = ~1 | specimen,
                  data = timber, method = "ML")

## RANDOM INTERCEPT AND SLOPE MODEL:
## Fits a random intercept and slope parameter
## in variable slippage for each level of specimen
timber.lme1 <- lme(loads ~ slippage, 
                   random = ~slippage | specimen,
                   data = timber, method = "ML")

###################################################
### Test random intercept against simple linear
### regression using likelihood ratio test
### for zero variances of the random effect
### parameters, which is applied by the
### exactLRT() function from RLRsim package.
###################################################
install.packages("RLRsim")
library("RLRsim")
exactRLRT(timber.lme)

## p-value is .4438 non-significant. Appears that
## the RANDOM INTERCEPT MODEL does NOT improve on
## the simple linear model.

## Nevertheless, we continue with mixed-effects
## models.

###################################################
### Do the same for the two random effects models
### That is, apply likelihood ratio test to see 
### if second, more complex random effects model
### improves over the first model.
###################################################
anova(timber.lme, timber.lme1)

### p-value is 1 indicating there is no difference.
### Usually would continue with the simpler model.
### For illustration we continue with more complex
### model (RANDOM INTERCEPT AND SLOPE), second model

###################################################
### Look at results from the better (NO) of the two
###################################################
summary(timber.lme1)

# Regression coefficient from slippage (10.37)
# is highly significant (0).

# So we find predicted values and plot them.

###################################################
### Find the predicted values and plot them
### alongside a plot of the raw data
###################################################
timber$pred1 <- predict(timber.lme1)

###################################################
### Got some fun plotting functions here (from lattice)
###################################################
### are doing timber:plotpredict
### pfun() is a user-defined panel function:

pfun <- function(x, y) {
    panel.xyplot(x, y[1:length(x)])
    panel.lines(x, y[1:length(x) + length(x)], lty = 1)
}
plot(xyplot(cbind(loads, pred1) ~ slippage | specimen, 
            data = timber,
            panel = pfun,
            layout = c(4, 2), 
            ylab = "loads"))

## The fit of predicted loads versus actual loads
## by slippage is not good. The model does not fit
## well.

## Predicted values for each speciment are
## almost identical

## Curve (leveling-off) in the increase in load
## suggests need for a quadratic term in slippage
## for this data

###################################################
### Fit a new model, RANDOM INTERCEPT AND SLOPE but
### we add a squared term to slippage as indicated
### by the plot of actual data
###################################################

## So we fit this model and then test it against
## the previous one

## We include the additional quadratic term as
## a fixed effect:

timber.lme2 <- lme(loads ~ slippage + I(slippage^2),
                   random = ~slippage | specimen,
                   data = timber, 
                   method = "ML")

## Compare the two with likelihood ratio test
## that they are the SAME in terms of how well
## they explain the variances of the random
## components....and they are not !
anova(timber.lme1, timber.lme2)

## Is a HUGE difference, highly significant
## p-value for LRT indicating that the model that
## DOES include (lme2) the quadratic term provides
## a much-improved fit.

## Look at results
summary(timber.lme2)

## Big Score ! Both the linear and the quadratic
## terms for slippage are highly significant.

## So we produce another plot similar to previous one

###################################################
### Do the same plot as done with lme1
###################################################
## Get the predicted values from the model fit
timber$pred2 <- predict(timber.lme2)

## Compare to the actual values:
plot(xyplot(cbind(loads, pred2) ~ slippage | specimen, 
            data = timber, 
            panel = pfun, 
            layout = c(4, 2), 
            ylab = "loads"))

### EXCELLENT ! ! ! 

###################################################
### Go wide with plasma data and call a lattice
### parallel-coordinates plot
###################################################

## We move onto plasma data...."glucose challenge"
## data. We have the data 'long' so we reshape it
## wide to plot it

## We want to know what form of linear mixed-effects
## model is most appropriate

# Look at first six records as it is now:
head(plasma)

# reshape it wide:
x <- reshape(plasma, direction = "wide", 
             timevar = "time", 
             idvar = "Subject", 
             v.names = "plasma")

# Look at it again:
head(x)

# Let's do a 'parallel-coordinates plot' from lattice
# Each line represents the fit of one individual
plot(parallel(~ x[,-(1:2)] | group, data = x, 
              horizontal = FALSE,
              col = "black", 
              scales = list(x = list(labels = 1:8)),
              ylab = "Plasma inorganic phosphate",
              xlab = "Time (hours after oral glucose challenge)"))

## Plot looks like correlations of pairs of
## measurements made at different times differ

## However, profiles in both groups show some
## curvature suggesting a quaratic effect of
## time might be needed. Also appears to be a 
## difference in the shapes of the curves in
## the two groups, suggesting the need to
## consider a group x time interaction.

## Book says "correlations of pairs of measurements
## made at different times differ so that the
## compound symmetry structure for these correlations
## is unlikely to be appropriate"

## Translated: No discernible correlation pattern
## across repeated measurements on same individual

###################################################
### Call a scatterplot matrix plot to look at
### the correlations from a different perspective
###################################################
plot(splom(~ x[, grep("plasma", 
                      colnames(x))] | group, 
           data = x, cex = 1.5, 
           pch = ".", pscales = NULL, 
           varnames = 1:8))

## You can see upward sloping correlations among
## some of the pairs of covariates

###################################################
### Fit the following RANDOM INTERCEPT AND
### SLOPE model (similar to last one with
### a quadratic term as fixed effect) but we add 
### a dummy variable for group (control or obese)
### to which subject belongs as fixed effect
### covariate
###################################################
plasma.lme1 <- lme(plasma ~ time + I(time^2) + group,
                   random = ~ time | Subject,   
                   data = plasma, method = "ML")

## Look at the results
summary(plasma.lme1)

## Regression coefficients for time (linear) and
## for time (quadratic) are highly significant.
## Dummy variable (group) coefficient also signif.

###################################################
### Compare the results with those obtained when
### make misleading assumption that repeated 
### measures are independent...use a linear model
###################################################
summary(lm(plasma ~ time + I(time^2) + group, data = plasma))

## Look at the standard error for the group effect
## (.08 with lm() versus .185 with lme1)...is about
## one half what it should be, and makes you think
## group is significant when it is less so.

## This is typical when make wrong assumption
## about correlational structure. If you assume no
## correlational structure (regression with lm()),
## it appears that more variables are significant
## than actually are.....in this case, the differ-
## between the control and the obese patients.

###################################################
### Plot the predicted values from fitted linear
### mixed-effects model for each group
###################################################
# Get predicted values:
plasma$pred1 <- predict(plasma.lme1)

plot(xyplot(cbind(plasma, pred1) ~ time | Subject, 
            data = plasma, 
            groups = group, 
            type = "b",
            pch = c(1, 2), 
            ylab = "Plasma inorganic phosphate",
            xlab = "Time (hours after oral glucose challenge)", 
            panel = pfun))

## Book says: model has captured the profiles of
## the control group (low numbers) relatively well 
## but not those of the obese group (begin at 21).

## I don't see that ! ! ! Are looking at fit between
## predicted and actual, some are better than others,
## but not systematically.

## Anyway, decide to introduce a group x time
## interaction as fixed effect.

###################################################
### Can see model has captured the profiles of the
### control group pretty well but not those of obese
### group. We need to consider a further model that
### contains a group x time interaction.
###################################################
plasma.lme2 <- lme(plasma ~ time*group +I(time^2),
                   random = ~time | Subject, 
                   data = plasma, method = "ML")

###################################################
### We fit the model and test against previous model
###################################################
anova(plasma.lme1, plasma.lme2) 

## Highly different LRT indicating that the more
## complex model is the way to go. So we:

###################################################
### Check the results for this model
###################################################
summary(plasma.lme2)

## The interaction term is highly significant.

## So we again plot the fitted values against
## the actual.

###################################################
### Get fitted values for this model and plot them
###################################################
## Get predicted values
plasma$pred2 <- predict(plasma.lme2)

## Create plot similar to last one:
plot(xyplot(cbind(plasma, pred2) ~ time | Subject, 
            data = plasma, 
            groups = group,
            type = "b",
            pch = c(1, 2), 
            ylab = "Plasma inorganic phosphate",
            xlab = "Time (hours after oral glucose challenge)", 
            panel = pfun))

## Predicted profiles for the obese group are
## "flatter" as required.

###################################################
### Obtain the effects and the residuals
###################################################

## So we check the assumptions of our final
## fitted model (the normality of the random effects
## terms and the residuals)

## random.effects() predicts these random effect terms

res.int <- random.effects(plasma.lme2)[,1]
res.slope <- random.effects(plasma.lme2)[,2]

## the resid() function calculates the differences
## between the observed data values and the fitted
## values

## and then we use normal probability plots on each

###################################################
### Plot Random Intercepts, Random Slopes, Residuals
###################################################

par(mfrow=c(1,3))
qqnorm(res.int,ylab="Estimated random intercepts",
       main="Random intercepts")
qqnorm(res.slope,ylab="Estimated random slopes",
       main="Random slopes")
resids<-resid(plasma.lme2) 
qqnorm(resids,ylab="Estimated residuals",
       main="Residuals")

## Plot of the residuals looks good, is linear.
## Other plots show some slight deviation from
## linearity for each of the predicted random
## effects (intercepts and slopes)