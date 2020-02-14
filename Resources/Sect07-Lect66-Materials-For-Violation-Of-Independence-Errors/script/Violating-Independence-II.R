##################################################
#####      VIOLATING SPATIAL INDEPENDENCE    #####
##################################################

# Have looked at violations of independence for
# repeated time-based measures and how temporal
# correlation structures can be added.

# Here we consider data measured at multiple spatial
# locations using similar correlational structures.

# General principle with spatial data in that things
# that are close to each other are likely to be more
# similar than things that are further apart.

# We use a case study of spatial analysis methods
# on a boreal forest in Tatarstan, Russia. Using
# remotely sensed data and spatial statistical
# methods, they explored the influence of relief,
# soil, and climatic factors on the forests of the
# Rafia section of Volzhsko-Kamsky State Nature
# Biosphere.

# Response variable is a boreal forest index defined
# as the number of species that belong to a set of
# boreal species divided by the total number of
# species at a site.

# Candidate explanatory variables: satellite imagery
# of (1) normalized difference vegetation index;
# (2) temperature; (3)index of wetness; and (4) index
# of greeness.

# Due to high multicollinearity, only kept wetness
# index. Also used latitude (X) and longitude (Y)
# of each site.

# Transformed boreality is (z-sub-i) as = to
# (1000 x (s-sub-i + 1)/n-sub-i)^(1/2) where s-sub-i
# is number of species that belong to boreal coenosis
# species, and n-sub-i is number of all species at
# site i.

# Use same overall approach as with the temporal
# correlated data: first fit a linear regression
# model z-sub-i = a + B x Wetness + e.

# Not sure we even need AED package:
library(AED)

# you have Boreality data file in
# your class folder for today:

getwd()
file.exists("Boreality.txt")
Boreality <- read.table("Boreality.txt", header=TRUE)
head(Boreality)

# we import the data and apply the
# transformation and the linear regression:
Boreality$Bor<-sqrt(1000*(Boreality$nBor+1)/(Boreality$nTot))
# run the regression:
B.lm <- lm(Bor~Wet,data=Boreality)
# view the lm() results
summary(B.lm)

# Wetness is highly significant
# p < 2e-16, t value of 15.64

# look at the residuals
par(mfrow = c(2, 2))
plot(B.lm)

# book says homogeneity is
# a reasonable assumption

# We need to verify independence so we plot
# the residuals versus their spatial
# coordinates using bubble plot in gstat
# package.

# size of bubbles proportional to value of the
# residuals. Graph should not show any spatial
# patterns (groups of - or + close to each other)

install.packages("gstat")

# extracts the standardized residuals:
E <- rstandard(B.lm)
library(gstat)

# create a data frame containing
# the residuals and the coordinates:
mydata <- data.frame(E,
                     Boreality$x,
                     Boreality$y)

# coordinates() is from gstat and ensures
# that bubble() functions know that x and y
# are spatial coordinates...names of x and
# y columns in coordinates command must
# match the ones from the data frame, thus
# "Boreality" in 'Boreality.x'
coordinates(mydata) <- c ("Boreality.x",
                          "Boreality.y")
bubble(mydata,"E",
       col=c("black","grey"),
       main="Residuals",
       xlab="X-coordinates",
       ylab="Y-coordinates")

# bubble plot shows standardized residuals from lm()
# model (size of bubbles) plotted against their
# spatial coordinates. Black are negative, grey
# are positive.

# looks to be some spatial pattern as both positive
# and negative show some clustering


# Instead of bubble plot, could make a variogram
# of the residuals. Used ACF to judge dependence
# over time.

# We have residuals at sites i and j so use
# variogram. Variogram is based on a function that
# measures spatial dependence between two sites with
# coordinates x1 and x2. If the two sites are close
# to each other, we expect the values of the variables
# of interest to be similar.

# The function yields a value inversely related to
# this relationship so a LOW value indicates dependence.
# This is because points close to each other have
# SIMILAR values and so the experimental variogram
# will be small.

# Here is our semi-variogram of the standardized
# residuals obtained from regression model:
Vario1 = variogram(E ~ 1, mydata)

# Note the spatial correlation up to 1000m:
# There is a 'nugget' effect of approx 0.75:
plot(Vario1)

# The above variogram assumes isotropy....that spatial
# dependence of the residuals in the same in every
# direction. To test this assumption we make variograms
# in multiple directions:

Vario2 <- variogram(E ~ 1,
                    mydata,
                    # same script as before except
                    # we add this alpha argument:
                    alpha = c(0,45,90,135))
plot(Vario2)

########################################################
### ADDING SPATIAL CORRELATION STRUCTURES TO THE MODEL
########################################################

# Both bubble plot and variogram indicate spatial
# correlation in the residuals, and latter plot suggests
# isotropy is a reasonable assumption.

# Now we look for a more formal approach, to include
# correlation structure and use AIC, BIC, LRT to judge
# best model, one with or without spatial correlation.

# The only conceptual difference from what we did with
# the temporal dependence (correlation) is that time
# only goes in one direction, but space goes in multiple
# dimensions.

# SO HOW DO WE INCLUDE A SPATIAL CORRELATION STRUCTURE
# IN A LINEAR REGRESSION MODEL? Previously we used AR-1
# and ARMA structures.

# Now, based on the shape of the variogram we need to
# choose a parameterization for the correlation
# function h()

# There are options available in R package nlme:
# 1) exponential correlation using function corExp()
# 2) Gaussian correlation using corGaus()
# 3) Linear correlation using corLin()
# 4) Rational quadratic correlation with corRatio()
# 5) Spherical correlation with corSpher()

# Each implies a different mathematical structure
# for correlation function h()

# We do not have time to look at each one so we
# will be selective. First, we build variograms
# showing typical shapes for these
# correlational structures. 

# Example variogram with Spherical correlation:

library(nlme)
# create artificial distance gradient 0 to 1
D <- seq(0,1,by=0.1)
D
Mydata2 <- data.frame(D=D)
Mydata2
# corSpher() uses D using range and sill as
# arguments and form specifies the gradient
cs1C <- corSpher(c(0.8,0.1), 
                 form = ~ D,nugget=T)
cs1C <- Initialize(cs1C,data=Mydata2)
cs1C
v1C <- Variogram(cs1C)
# Plot it
plot(v1C,smooth=F,type="l",col=1)

# So our task is to extract the residuals from
# regression model, construct an experimental
# variogram of the residuals, and judge which
# correlational structure is most appropriate.

# We do this for Boreality data:
library(nlme)
f1 <- formula(Bor ~ Wet)
# apply regression model
B1.gls <- gls(f1, data = Boreality)
# extracts standardized residuals and
# calculates experimental variogram.
# x and y coordinates calculate distances
# between points
var1 <- Variogram(B1.gls,form=~x+y,
                  robust=TRUE,
                  maxDist=2000,
                  resType="pearson")
# add loess smoother to aid visualization
plot(var1,smooth=T)

# Spatial independence is likely if variogram
# shows band of horizontal point, but does not.

# Now, normally at this point we would add a 
# spatial correlation structure to the GLS model
# and compare it with model without spatial corr

# But we had convergence problems so will use
# a different data set below

# Here we show how a missing covariate may
# cause spatial correlation

# 205 rivers in Ireland during 2002-2003. Want to
# identify acid-sensitive waters, currently use pH.

# pH unreliable....dependent on flow and under-
# lying geology. As alternative use Sodium Dominance 
# Index (SDI) as indicator of river acid-sensitivity

# Read in the data:

library(AED)
file.exists("SDI2003.txt")
SDI2003 <- read.table("SDI2003.txt",header=TRUE)
head(SDI2003)

# We first model pH as function of SDI and altitude.
library(lattice)
MyPch <- vector(length=dim(SDI2003)[1])
# vector of 205 FALSE's
MyPch

# separate deforested
MyPch[SDI2003$Forested==1]<-16
MyPch[SDI2003$Forested==2]<-1

# use xyplot to ensure vert, horiz units are same
# shows geographical positions of sampled sites.
# Filled circles are forested, open not.
xyplot(Northing~Easting,aspect="iso",
       col=1,pch=MyPch,data=SDI2003)

# show spatial correlation in pH data with help
# of experimental variogram. Note we use a
# different package from gstat
install.packages("geoR")
library(geoR)
# empty coordinates at first
coords <- matrix(0,length(SDI2003$pH),2)
# fill first column with easting
coords[,1] <- SDI2003$Easting;
# second column north-south
coords[,2] <- SDI2003$Northing
coords

# make a list with pH and coordinates
gb <- list(data=SDI2003$pH,coords=coords)

# plot variogram, note spatial dependence. Also
# note we used a different package (geoR)
plot(variog(gb,max.dist=200000))

# Before adding spatial correlation structures,
# we first apply a model without, extract residuals
# and look for spatial dependence.

# May be able to explain spatial patterns in pH
# with SDI or altitude

# model is (3 main effects, all 2-ways, 1 3-way):
# pH ~ a + SDI x Altitude x factor(Forested) + error

# actually use log-transformed altitude

# residuals assumed independent and normally dist.
# with mean 0 and variance sigma-sq

library(nlme)
# make sure Forested is factor
SDI2003$fForested <- factor(SDI2003$Forested)
# log-transform altitude
SDI2003$LAltitude <- log(SDI2003$Altitude)
# run regression:
M1 <- gls(pH~SDI*fForested*LAltitude,data=SDI2003)
# create variogram from M1
Vario1 <- Variogram(M1,form =~ Easting + Northing,
                    data=SDI2003,nugget=T,
                    maxDist=200000)
# plot variogram:
plot(Vario1)

# AIC of model without autocorrelation is 245.4
AIC(M1)

# When we add corRatio and corExp structures we
# get considerably lower AICs

# Quadratic Correlation
M1C<-gls(pH ~ SDI*fForested*LAltitude,
         correlation=corRatio(form=~Easting+Northing,
                              nugget=TRUE),
         data=SDI2003)

# AIC much lower, 201.24
AIC(M1C)

# Exponential correlation:
M1E<-gls(pH~SDI*Forested*LAltitude,
         correlation=corExp(form=~Easting+Northing,
                            nugget=TRUE),
         data=SDI2003)

# AIC 204.23
AIC(M1E)

# But neither exponential or quadratic correlation
# produces a line that fits the variogram from M1
Vario1C<-Variogram(M1C,
                   form =~ Easting + Northing, 
                   data=SDI2003,
                   nugget=T,maxDist=200000,
                   resType="normalized")
plot(Vario1C,smooth=FALSE)

# we could try to choose fixed values for the
# nugget and range, but real problem is that we
# are missing a covariate, can see from bubble plot

# Negative residuals clustered along south and 
# south-east coastline, while western coastline
# has mainly positive residuals

# Clear pattern around residuals...have to consider
# which covariate may be missing
library(gstat)
E <- resid(M1,type="normalized")
mydata<-data.frame(E,
                   SDI2003$Easting,
                   SDI2003$Northing)
coordinates(mydata)<-c("SDI2003.Easting",
                       "SDI2003.Northing")
bubble(mydata,"E",col=c("black","grey"),
       main="Normalised residuals",
       xlab="X-coordinates",
       ylab="Y-coordinates")
