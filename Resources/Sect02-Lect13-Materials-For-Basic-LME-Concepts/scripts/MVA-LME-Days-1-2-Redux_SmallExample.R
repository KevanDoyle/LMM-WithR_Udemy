# I've run this routine, so I comment out the
# install of the libraries.
#
# must install, then load these R packages:
#install.packages("MVA")
library("MVA")
#install.packages("lattice")
library("lattice")
#install.packages("nlme")
library("nlme")

# ----------------------------------------------------------------------
### SETUP Small Example DataSet
# ----------------------------------------------------------------------
# This is all for show for you
# The data is available regardless
exd <- data.frame(ID = factor(1:6),
                  Group = gl(2, 3),
                  matrix(rpois(6 * 4, lambda = 10),
                         nrow = 6))
colnames(exd)[-(1:2)] <- paste("Day", c(1, 2, 5, 7), sep = ".")
# I'm not sure why the author makes the table and then
# assigns it to a new variable.
ex_wide <- exd

# Data is in wide format, i.e., variable Day is spread across
# columns. We need to 'melt()' the table (vs dcsat()) to get
# the data into tidy format
library(tidyverse)
library(data.table)
exdt <- as.data.table(ex_wide)
ex_long <- data.table::melt(exdt, id.vars = c('ID', 'Group'),
                            variable.name = 'Day',
                            value.name = 'Response'
                            )
levels(ex_long$Day) <- c('1','2','5','7')
# That's the end of this example. Evidently, it was just meant to show
# how to take data from wide to long format (though the author used
# reshape()).

