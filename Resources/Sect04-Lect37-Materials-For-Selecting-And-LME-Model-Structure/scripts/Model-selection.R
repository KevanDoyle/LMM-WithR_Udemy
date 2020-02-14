################################################
####  MODEL SELECTION IN ADDITIVE MIXED     ####
####        EFFECTS MODELING                ####
################################################

# Zuur and Ieno et al.
# Looked at Random Intercept Model
# Looked at Random Intercept and Slope
# Looked at Random Effects

library(AED)
getwd()
file.exists("RIKZ.txt")
RIKZ <- read.table("RIKZ.txt",header=T)
RIKZ$fBeach <- factor(RIKZ$Beach)
attach(RIKZ)
head(RIKZ)
names(RIKZ)

## Recall the Model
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

## Induced Correlations ('Intraclass Correlation')

# Have to consider the correlational Structure:
# What is the correlation between two observa-
# tions from the same beach, and from different
# beaches? Look at covariance matrix of Yi.

# Random Intercept Model:
# Same beach fixed corr (.48); Diff beach no corr.
# If do not specify correlational structure
# (hence 'induced') of covariance matrix it will
# be derived from random effects structure and
# fixed. Also called 'Intraclass Correlation'
# But observations from different beaches will
# be uncorrelated.

# Random Intercept and Slope Model
# In our specific model can prove that variance
# and covariance of two observations from same
# beach depend not only on the variances and
# covariances of the random terms, but also on
# NAP (fixed effect in our model)

### Intraclass Correlation Coefficient
# Can be used to determine appropriate sample sizes.
# We have nine beaches, five observations per beach,
# and an intraclass correlation of 0.48.

# standard error = s.d./(sample size)^(1/2)

## THE MARGINAL MODEL

# Including random effects induces a correlation
# structure between observations from the same
# beach

# Random Intercept model - is simple and fixed

# Can get same correlation structure and estimated
# parameters in a different way without any random
# effects.

# Use a linear regression model but allow for
# dependence between five residuals from same
# beach.

# We allow for non-zero off-diagonal elements in
# the covariance matrix, the so-called "general
# correlation" matrix.

# "Compound symmetric" matrix . . . all off-
# diagonals have same covariance (correlations)
# "Compound symmetry" is most restrictive.

# "General Correlation" matrix is least restrictive,
# can vary the covariance term values in the off-
# diagonals.

library("nlme")

# equivalent random intercept and 
# slope model to marginal model below:
M.mixed <- lme(Richness ~ NAP, 
               random = ~1 | fBeach,
               method = "REML", 
               data = RIKZ)

# marginal model (generalized least squares):
M.gls <- gls(Richness ~ NAP, 
             method = "REML",
             correlation = corCompSymm(form =~1 | fBeach),
             data = RIKZ)

# same estimated parameters, standard errors,
# t-values and p-values
summary(M.mixed)
summary(M.gls)

## ILLUSTRATION DIFFERENCE ML AND REML

# REML is Restricted Maximum Likelihood Estimation
# Different approach to estimate variances and
# unbiased parameter values. REML applies different
# (varying) log-likelihood criteria for the diff-
# erent parameters.

# Two Random Intercept Models

RIKZ

RIKZ$fExp<-RIKZ$Exposure # new variable fExp
RIKZ$fExp[RIKZ$fExp==8]<-10 # change 8 to 10
# and make fExp a factor with 2 levels
# So have made exposure a nominal variable
# with two levels
RIKZ$fExp<-factor(RIKZ$fExp,levels=c(10,11))

# NAP only as fixed covariate
# Differences in estimated parameters 
# and variances REML and ML are small
M0.ML <- lme(Richness ~ NAP, 
             data = RIKZ,
             random = ~1| fBeach, 
             method = "ML")

M0.REML <-lme(Richness ~ NAP, 
             random = ~1|fBeach,
             method = "REML", 
             data = RIKZ)

# NAP and exposure as fixed term
# Adding nominal exposure (w 2 levels,
# not three) increases number
# of regression parameters by 1
M1.ML <- lme(Richness ~ NAP+fExp, 
             data = RIKZ,
             random = ~1| fBeach, 
             method = "ML") # est NAP fixed
                            # slope is -2.6

M1.REML <- lme(Richness ~NAP+fExp, 
             data = RIKZ,
             random = ~1|fBeach, 
             method = "REML") # est NAP fixed
                              # slope is -2.58

summary(M1.ML) # est NAP fixed slope is -2.6
summary(M1.REML) # est NAP fixed slope -2.58

### GOOD VERSUS BAD MODEL SELECTION

# Explain Model Selection methodology mixed-effects

# Two Options:
# 1) Selection Tools like AIC and BIC
# Both measure fit and complexity
# log likelihood function measures fit
# AIC is "twice the difference between the value
# of the likelihood L (measure of fit) and the
# of parameters.

# BIC also takes number of obs into account

# 2) Hypothesis testing (t-stat, F-stat, max LRT)
# Problem: have two models fixed and random
# Fixed Effects more pertinent to parameters

# Two Strategies: Top-Down; Step-Up (not here)
# Top-Down (uses both REML and ML)
# 1) Begin with most complex fixed comp model
#    ie. all exp var, all interactions
# 2) Using 1 find optimal random component
#    Must use REML as ML estimators biased
# 3) When find optimal random structure, use
#    F-stat or t-stat with REML, or use nested
#    models for fixed (with ML)
# 4) Present final model with REML

# The Wrong Approach: Not starting with Full Model
# NAP as only fixed explanatory variable, no fExp
# Random (3 choices): i) none; ii) random intercept
# with beach; iii) random intercept and slope.

# Use gls to avoid error with nlme for no random term

# 3 models: same fixed, diff random structures;
# fixed structure not "full";
# note are using REML
Wrong1 <- gls(Richness ~ 1 + NAP, # i) above
              method = "REML",
              data = RIKZ)
Wrong2 <- lme(Richness ~ 1 + NAP, 
              random = ~1|fBeach, # ii) above
              method = "REML", 
              data = RIKZ)
Wrong3 <- lme(Richness ~ 1 + NAP, 
              method = "REML", # iii) above
              random = ~1 + NAP | fBeach,
              data = RIKZ)

# Step 2 of the Protocol: Which is optimal?
# Only difference is random structure
# used REML so compare AICs or BICs

AIC(Wrong1,Wrong2,Wrong3) # suggest Wrong3 best
# But both Wrong2 and Wrong3 better than Wrong1

# CAN use a likelihood ratio test via
# anova since models are nested but results
# are invalid because of "testing on the boundary"
# anova p-value incorrect as function assumes
# twice the differences between the two log-
# likelihood values
anova(Wrong1,Wrong2,Wrong3)

# Can correct in R, this gives you 
# correct p-value for Wrong2 which shows 
# Wrong2 is still better...adding a random
# effect beach (Wrong1 is random intercept only)
0.5 * (1-pchisq(12.720753, 1))

# Can correct on Wrong3 also, is better:
0.5 * (1-pchisq(7.09, 1)) + (1 - pchisq(7.09, 2))

# So should proceed to step 3 with a random intercept
# and slope model

# Step 3 of the Protocol: Search for optimal fixed
# structure for a given random structure

summary(Wrong3) # NAP is sig fixed effect cannot drop

# only choices: add exposure
# or add exp x NAP interaction

# can test significance of tests in 3 ways
# w/ F-test or t-test from REML
# or comparing nested models with ML

# did these three lines already
RIKZ$fExp <- RIKZ$Exposure
RIKZ$fExp[RIKZ$fExp==8] <- 10
RIKZ$fExp <- factor(RIKZ$fExp,levels=c(10,11))

# Wrong4 has interaction NAP * fExp in fixed
Wrong4 <- lme(Richness ~1 + NAP * fExp,
             random = ~1 + NAP | fBeach,
             method = "REML", data = RIKZ)

anova(Wrong4) # is sequential testing, order
              # of terms changes p-values for
              # this F-test

# Just look at interaction: is not significant

# Can apply t-test (instead of F-test)
# also shows can drop interaction term
summary(Wrong4)

# Drop the interaction

# So far have only used REML now use LRT with ML
# Fit two models with same random effects structure
# using ML

# to avoid error message due to lack of convergence
# tells R to use more iterations
lmc <- lmeControl(niterEM=5200, 
                  msMaxIter = 5200)

# random component same in all three
Wrong4A <- lme(Richness ~1 + NAP, method="ML", # just NAP
               control=lmc, data = RIKZ,
               random = ~ 1 + NAP | fBeach)
Wrong4B <- lme(Richness ~1 + NAP + fExp, # NAP and fExp
               random = ~ 1 + NAP | fBeach,
               method = "ML",
               data = RIKZ)
Wrong4C <- lme(Richness ~1 + NAP * fExp, # main
              random = ~1 + NAP | fBeach, # and
              method = "ML", data = RIKZ, # interaction
              control = lmc)

anova(Wrong4A, Wrong4B, Wrong4C)

# exposure not significant with Wrong4B
# interaction term is borderline L.Ratio of 4.11
# So ML also shows can drop interaction term

# So Optimal model at this point is:
# NAP as a fixed effect and
# with a random slope and intercept;
# Means NAP effect is changing per beach
# but changes in a random fashion

# Step 4 of the Protocol
# Estimate best model with REML and present results

Wrong5 <- lme(Richness ~1 + NAP,
             random = ~1 + NAP | fBeach,
             method = "REML", data = RIKZ)

summary(Wrong5)

### THE GOOD APPROACH

## Start with as many explanatory variables as
## possible in the fixed component . . . 
## Fixed effects NAP, exposure and interaction

# Step 1 of the Protocol

B1 <- gls(Richness ~ 1 + NAP * fExp, # gls: no random
          method = "REML",
          data = RIKZ)
B2 <- lme(Richness ~1 + NAP * fExp,
          data = RIKZ,random = ~1 | fBeach,
          method = "REML")
B3 <- lme(Richness ~ 1 + NAP * fExp,
          data = RIKZ,random = ~1 + NAP | fBeach,
          method = "REML")

# Step 2 of Protocol

AIC(B1,B2,B3) # So we choose B2
# We choose the random intercept model

# Step 3 of Protocol

summary(B2)

# All parameters significant except maybe interaction

# Drop interaction
B2 <- lme(Richness ~1 + NAP + fExp, data = RIKZ,
        random = ~1 | fBeach, method = "REML")

## Point is that we ended up with a fundamentally
## different model compared to our first approach:

# Step 4 of Protocol

# Estimate best model with REML and present results

# Wrong Model conclusion:
Wrong5 <- lme(Richness ~1 + NAP,
              random = ~1 + NAP | fBeach,
              method = "REML", data = RIKZ)

# Wrong approach 'best' model results:
summary(Wrong5)
# Good approach 'best' model results:
summary(B2)

## Biological conclusions are very different:
## B2 suggest a strong NAP effect,
## a weak exposure effect, and absolute NAP
## values that differ per beach randomly