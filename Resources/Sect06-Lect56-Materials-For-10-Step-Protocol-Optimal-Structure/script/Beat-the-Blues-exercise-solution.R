###################################################
##### Assignment: Perform Beat the Blues LME  #####
###################################################

# Treating Depression: Two approaches (1) a "new"
# computer-based CBT approach; and (2) traditional
# approach, 'Treatment-as-Usual' (TAU)

###################################################
#####   Analyzing Longitudinal Data: HSAUR2   #####
###################################################

# 100 people randomized into two treatments
# CBT versus TAU, 1 pre- and 4 post-measures
# Response variable is score on Beck's Depression
# Inventory (BDI)

# Have 4 post-treatment measures for each of 100
# randomized S's: at 2, 3, 5 and 8 months

# Two covariates: drug; length of depression

###################################################
### SETUP: Will need to install missing packages
###################################################
library("Matrix")
# Note are using 'other' LME package
library("lme4") 
library("multcomp")

###################################################
### Plot the Data and Take a Look
###################################################
data("BtheB", package = "HSAUR2")
head(BtheB)

# What is (wide or long) 'form' of the data?
# Is in 'wide' form, which is OK for plotting.

help("BtheB", package = "HSAUR2")

layout(matrix(1:2, nrow = 1))
ylim <- range(BtheB[,grep("bdi", 
                          names(BtheB))],
              na.rm = TRUE)
# separate out TAU treatment records:
tau <- subset(BtheB, treatment == "TAU")[,
    # grep() searches for 'bdi'
    grep("bdi", names(BtheB))] 
# draw boxplots of TAUs (time versus BDI score):
boxplot(tau, main = "Treated as Usual", 
        ylab = "BDI",
        xlab = "Time (in months)", 
        names = c(0, 2, 3, 5, 8),
        ylim = ylim)
# separate out BtheB treatment records:
btheb <- subset(BtheB, treatment == "BtheB")[,
    # grep() searches for 'bdi'        
    grep("bdi", names(BtheB))] 
# draw boxplots of BtheBs (time versus BDI score):
boxplot(btheb, main = "Beat the Blues", 
        ylab = "BDI",
        xlab = "Time (in months)", 
        names = c(0, 2, 3, 5, 8),
        ylim = ylim)

# Do you see a difference in BDI scores
# across time for the TAUs vs BtheBs?

###################################################
### Go from "Wide" to "Long" Form
###################################################
data("BtheB", package = "HSAUR2")
BtheB$subject <- factor(rownames(BtheB))
# nobs is count of BtheB records
nobs <- nrow(BtheB) 
# reshape package...from wide to long
BtheB_long <- reshape(BtheB, idvar = "subject",
# these 4 variable's values get stacked in bdi:
    varying = c("bdi.2m", "bdi.3m", "bdi.5m", "bdi.8m"),
    direction = "long")
BtheB_long$time <- rep(c(2, 3, 5, 8), 
                       rep(nobs, 4))

# view first 6 records:
head(BtheB_long)
# view first 15 records:
BtheB_long[1:15,]

###################################################
### Show Data for First Three Subjects
###################################################
subset(BtheB_long, subject %in% c("1", "2", "3"))

# Note the issue of missing values which we will
# revisit later. lmer() function drops them, not the
# entire record, just those cells (values), all 
# available values are used in the model fitting
# estimations, just like with lm() function

###################################################
### Fit Two Models with LMER
###################################################
library("lme4")

# We will fit two initial models and determine
# which is better. We include everything as fixed 
# effects, only subject as random. Thus, we expect
# response variable scores to be correlated for any
# one subject (within-subject dependence), but 
# uncorrelated (independent between-subjects) for
# any two different subjects.

# Both models fit with ML

# Random Intercept Only Model:

# Fixed Effects up to "+ (1 | subject)"....is random
# means random intercept only by subject
BtheB_lmer1 <- lmer(bdi ~ bdi.pre + time + treatment + drug +
    length + (1 | subject), data = BtheB_long,
    REML = FALSE, na.action = na.omit)

# Random Intercept and Slope Model:

# Fixed Effects up to "+ (time | subject)"....is random
# means random intercept for subject and slope for time
BtheB_lmer2 <- lmer(bdi ~ bdi.pre + time + treatment + drug +
    length + (time | subject), data = BtheB_long,
    REML = FALSE, na.action = na.omit)

# Perform log-likelihood test for different models:
anova(BtheB_lmer1, BtheB_lmer2)

# intercept model is adequate with this data.

# So we investigate the results for that model

###################################################
### Random Intercept (simpler model)
###################################################
summary(BtheB_lmer1)

## What conclusions can you draw?

# regression coefficients for time and pre.bdi
# are both highly significant but nothing else

# Particularly, treatment (CBT vs. TAU) has
# no effect.

# summary() method for lmer object does not print
# p-values for Gaussian mixed models. However, can
# compute univariate p-values for the fixed effects
# using cftest() function in multcomp package

cftest(BtheB_lmer1)

# reports on the null hypothesis that the
# coefficient parameters are not different
# from 0. We note significance of intercept,
# of bdi.pre, and of time, but no others.

# treatment is not significant.

###################################################
### Problem with Dropouts in Longitudinal Data
###################################################

# Three 'Types' of Patterns of Dropouts:
# 1) DCAR (Completely at Random') - Least problematic
# 2) DAR ('Dropout at Random') - Still no reason to
# think missing values are biased and trend in one
# particular direction or another; and
# 3) Informative ('Non-Ignorable') - These can be
# a problem in mixed-effect studies because there
# is reason to believe that there might be a pattern
# in the missing values that you are overlooking.

layout(matrix(1:2, ncol = 2))
qint <- ranef(BtheB_lmer1)$subject[["(Intercept)"]]
qres <- residuals(BtheB_lmer1)
qqnorm(qint, ylab = "Estimated random intercepts",
       xlim = c(-3, 3), ylim = c(-20, 20),
       main = "Random intercepts")
qqline(qint)
qqnorm(qres, xlim = c(-3, 3), ylim = c(-20, 20),
       ylab = "Estimated residuals",
       main = "Residuals")
qqline(qres)


###################################################
### Plot the dropouts and non-dropouts
###################################################
bdi <- BtheB[, grep("bdi", names(BtheB))]
plot(1:4, rep(-0.5, 4), type = "n", axes = FALSE,
     ylim = c(0, 50), xlab = "Months", ylab = "BDI")
axis(1, at = 1:4, labels = c(0, 2, 3, 5))
axis(2)
for (i in 1:4) {
  dropout <- is.na(bdi[,i + 1])
  points(rep(i, nrow(bdi)) + ifelse(dropout, 0.05, -0.05),
         jitter(bdi[,i]), pch = ifelse(dropout, 20, 1))
}

