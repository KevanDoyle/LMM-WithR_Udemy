##################################################
#####      VIOLATION OF INDEPENDENCE I       #####
##################################################

# we first look at how correlation structures
# can be added to linear regression and additive
# models. Can also extend mixed effects models
# with a temporal correlation structure.

# 'Part I' looks at regularly spaced time series.
# 'Part II' looks at irregular spaced time series,
# spatial data, and data along an age gradient.

# We begin by showing how linear regression
# model can be extended with a residual temporal
# correlation structure.

# The we will use same approach for a multi-
# variate time series.

### Temporal Correlation and Linear Regression
### Three Bird Species in Hawaii

# Look at abundances of three bird species
# from 1956 to 2003...here us moorhen abundance
#...is a time series....on the island of Kauai
# to show how to deal with violation of indepen-
# dence

library(AED)

getwd()
# AED library is not much help.
# I gave you this datafile as a .txt
# Put it in the correct directory and do this
file.exists("Hawaii.txt")
Hawaii <- read.table("Hawaii.txt", header=TRUE)

# We perform a square root transformation to 
# stabilize the variance (time series)
Hawaii$Birds<-sqrt(Hawaii$Moorhen.Kauai)

# Time series plot of square-root-transformed
# moorhen abundance measured on the island
# of Kauai:
plot(Hawaii$Year,Hawaii$Birds,xlab="Year",
     ylab="Moorhen abundance on Kauai")

# Note the general increase since the mid-1970's

# We are going to model bird abundance as a
# function of annual rainfall and the variable
# Year using linear regression:

# Birds = a + (B1*Rainfall) + (B2*Year) + error

# Could also use additive model with smoothers

# Birds = a + f1(Rainfall) + f2(Year) + error

# Smoothers allow for non-linear trend over
# time and non-linear rainfall effects

# Either model still assumes that residuals
# are independently normally distributed with
# mean 0 and variance sigma-squared.

# Note that residuals from different time
# points are not allowed to covary.

# So we relax that assumption here by modeling
# the auto-correlation between residuals of
# different time points by introducing a 
# function h(.)....known as the "correlation
# function" is cor(e-sub-s,e-sub-t) =
# h(e-sub-s,e-sub-t,p) which takes values
# between -1 and 1.

# We use 'stationarity' which means we assume
# that the correlation between the residuals
# e-sub-s and e-sub-t only depends on their
# time difference s - t.

# So correlation between e-sub-s and e-sub-t
# is the same as that between e-sub-s+1 and
# e-sub-t+1, and same as between e-sub-s+2
# and e-sub-t+2, etc.

# We first apply linear model without auto-
# correlation to have a reference point
library(nlme)
M0 <- gls(Birds ~ Rainfall + Year, 
          # na.omit throws out entire case:
          na.action = na.omit, data = Hawaii)
summary(M0)
?gls
# We use gls without correlation or weights

# Effect of rainfall not significant, but there
# is a significant increase in birds over time

# But point is we cannot trust p-values as we may
# be violating the independence assumption.

# To test we extract standardized residuals
# and plot them against the fitted values....
# note the clear pattern in the residuals...
# which is a function of time since is
# the only significant predictor . . .

# take out 3 NA's
E<-residuals(M0,type="normalized")
Year <- Hawaii$Year[-2]
Year <- Year[-9]
Year <- Year[-15]
plot(Year,E,ylab="Normalized residuals")

# There is a more formal visualization tool to
# detect patterns, the auto-correlation function
# or ACF. The value of the ACF at different time
# lags gives an indication whether there is
# any auto-correlation in the data.

# Auto-correlation plot shows clear violation of
# independence assumption; the different time
# lags have a significant correlation.

# Also is a general pattern of decreasing
# values for the first 5 years

E<-residuals(M0,type="normalized")
# Get rid of NA's
I<-!is.na(Hawaii$Birds)
# Initialize Efull to right length
Efull<-vector(length=length(Hawaii$Birds))
# empty it
Efull<-NA
# fill it with residuals
Efull[I]<-E
acf(Efull,na.action = na.pass,
    main="Auto-correlation plot for residuals")

?acf

# Creates auto-correlation plot for residuals
# obtained by applying linear regression on
# Bird time series

# Can see alternating patterns of residuals
# based on time lags. So cannot assume
# F-statistic follows F-distribution and/or
# t-statistic follows a t-distribution

# Vector X where Birds = XB + e 
# X is 48 x 3 matrix first column is all 1's,
# second column is rainfall data and third
# column is the years. These three columns
# represent a, B1, and B2. Vector e also has
# length 48 with elements e1956, ..., e2003

# So can write Birds ~ N(X x B, V) where
# V is the covariance matrix of e.

# Picture V... a 48 x 48 matrix... where the
# diagonal is all 1's (the variance of e1956,
# then e1959, then e1960, etc. and the other
# elements are, for example, cov(e1960,e1958))

# Identity Matrix
# Under the independence assumption, the 
# variances should all be 1's and the co-
# variances should all be 0's....so it 
# should be an identity matrix.

# Compound Symmetry Structure
# Assumes the whatever the distance in time
# between two observations, their residual
# correlation is the same, the covariances
# are not all 0's, but they are fixed and
# all the same.

# Can implement in R:
M1<-gls(Birds ~ Rainfall + Year, 
        na.action = na.omit,
        # Compound Symmetry here:
        # form tells R order of data is by year
        correlation = corCompSymm(form =~ Year),
        data=Hawaii)

# M1 no better than M0:
anova(M0,M1)

# Now we try AR-1 auto-correlation or
# 'auto-regressive model of order 1'.
# It models the residual at time s as
# a function of the residual of time 
# s-1 along with noise:
# e-sub-s=p(e-sub-s-1)+(n-sub-s)

# In English, this means the further
# away two residuals are separated in
# time, the lower their correlation.

# So the matrix has decreasing cov
# values in the off-diagonal elements
# as they get "farther apart"

# We implement it:
M2<-gls(Birds ~ Rainfall + Year, 
        na.action = na.omit,
        # this makes AR-1
        correlation = corAR1(form =~ Year), 
        data = Hawaii)
# parameter p (Phi1) is 0.77
summary(M2)

# This means residuals separated by one
# year have a correlation of 0.77; two
# years ).77^2= 0.59, etc. This is
# rather high but:

anova(M0,M2)

# AR-1 correlation structure is a 
# considerable improvement over linear
# regression model

# Can extend AR-1 to more complex
# auto-regressive moving average (ARMA)
# model. ARMA has two parameters:
# number auto-regressive parameters (p)
# number moving average parameters (q)

# ARMA(1,0) is same as AR-1 above.
# ARMA(p,q) it gets amplified

# Is a convergence algorithm. the c(0.2)
# and c(0.3, -0.3) are starting points
# for the fixed covariates (yr,rain)

# Implement ARMA(p,q) error structure
cs1 <- corARMA(c(0.2), p = 1, q = 0)
cs2 <- corARMA(c(0.3, -0.3), p = 2, q = 0)
# uses cs1:
M3arma1<-gls(Birds~Rainfall+Year,
             na.action=na.omit,
            correlation=cs1,
             data = Hawaii)
# uses cs2:
M3arma2<-gls(Birds~Rainfall+Year,
             na.action=na.omit,
            correlation=cs2,
             data = Hawaii)
# Value of AIC test depends on starting
# values also, so is not definitive:
AIC(M3arma1,M3arma2)

# Not all of the models are nested, so
# cannot always apply a likelihood ratio
# test and therefore must depend on AIC

# Generally, these more complicated
# structures were not better than AR-1

