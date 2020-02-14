###################################################
##### Assignment: Perform Beat the Blues LME  #####
###################################################

# We have tried to "get to this" in class and so
# far have been unsuccessful. So we assign the
# initial mixed-effects (is longitudinal) analysis,
# with all needed documentation, for you to perform
# as a "take-home" exercise. Note the HSAUR2 CRAN
# chapter (as PDF) included in the exercise folder.

# Try to perform this analysis (using, and up to
# the end of the edited scripts provided below).
# Read the corresponding PDF text. This is a 
# (temporal) longitudinal study that we will 
# continue to look at (if we have time). At any
# rate, we will perform these analyses live, in
# class after the Holidays and they will form the
# basis for the next 'take-home' class assignment.


###################################################
#####   Analyzing Longitudinal Data: HSAUR2   #####
###################################################

###################################################
### SETUP: Will need to install missing packages
###################################################
library("Matrix")
library("lme4") # Note are using 'other' LME package
library("multcomp")

###################################################
### Plot the Data
###################################################
data("BtheB", package = "HSAUR2")
layout(matrix(1:2, nrow = 1))
ylim <- range(BtheB[,grep("bdi", 
                          names(BtheB))],
              na.rm = TRUE)
tau <- subset(BtheB, treatment == "TAU")[,
    grep("bdi", names(BtheB))]
boxplot(tau, main = "Treated as Usual", 
        ylab = "BDI",
        xlab = "Time (in months)", 
        names = c(0, 2, 3, 5, 8),
        ylim = ylim)
btheb <- subset(BtheB, treatment == "BtheB")[,
    grep("bdi", names(BtheB))]
boxplot(btheb, main = "Beat the Blues", 
        ylab = "BDI",
        xlab = "Time (in months)", 
        names = c(0, 2, 3, 5, 8),
        ylim = ylim)


###################################################
### Go from "Wide" to "Long" Form
###################################################
data("BtheB", package = "HSAUR2")
BtheB$subject <- factor(rownames(BtheB))
nobs <- nrow(BtheB)
BtheB_long <- reshape(BtheB, idvar = "subject",
    varying = c("bdi.2m", "bdi.3m", "bdi.5m", "bdi.8m"),
    direction = "long")
BtheB_long$time <- rep(c(2, 3, 5, 8), 
                       rep(nobs, 4))


###################################################
### Show Data for First Three Subjects
###################################################
subset(BtheB_long, subject %in% c("1", "2", "3"))


###################################################
### Fit Two Models
###################################################
library("lme4")
# Random Intercept Only:
# Fixed Effects up to "+ (1 | subject)....that is random
BtheB_lmer1 <- lmer(bdi ~ bdi.pre + time + treatment + drug +
    length + (1 | subject), data = BtheB_long,
    REML = FALSE, na.action = na.omit)
# Random Intercept and Slope:
BtheB_lmer2 <- lmer(bdi ~ bdi.pre + time + treatment + drug +
    length + (time | subject), data = BtheB_long,
    REML = FALSE, na.action = na.omit)
anova(BtheB_lmer1, BtheB_lmer2)


###################################################
### Random Intercept (simpler model)
###################################################
summary(BtheB_lmer1)

## What conclusions can you draw?