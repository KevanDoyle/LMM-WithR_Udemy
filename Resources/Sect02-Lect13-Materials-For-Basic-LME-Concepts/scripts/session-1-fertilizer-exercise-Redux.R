######################################################
#####                                            #####
#####     SCRIPT FOR FERTILIZER EXERCISE         #####
#####                                            #####
######################################################

wdir <- paste("/Users/kevan/Dropbox/RProjects/",
    "LinearMixedEffectsModelsWithR_Udemy/Resources/",
    "Sect02-Lect13-Materials-For-Basic-LME-Concepts/data files",
    sep = ''
)
if (getwd() != wdir) {
    setwd("./Resources/Sect02-Lect13-Materials-For-Basic-LME-Concepts/data files")
}
file.exists("fertilizer.txt") # will return T if file there

# read in the file and assign to data frame "results".
results <- read.table("fertilizer.txt", header = TRUE)

# Any of the following re-ordering of the factor plants
# works to put plots faceted by plant in order.
library(tidyverse)
results$plant <- fct_relevel(results$plant, 'ID10', 'ID11', 'ID12', after = 12)
results$plant <- fct_reorder(results$plant, as.numeric(results$fertilizer))
results$plant <- fct_inorder(results$plant)
results$plant <- fct_inorder(results$plant, ordered = TRUE)
results$plant <- ordered(results$plant, levels =
                             c('ID1','ID2','ID3','ID4','ID5','ID6','ID7',
                               'ID8','ID9','ID10','ID11','ID12'))
relevel(results$fertilizer, ref = 'control')
print(results$fertilizer)
attach(results)
names(results)

# install.packages("nlme") if have not installed the nlme package
library("nlme") # to load it into your workspace

# Plots
# The following plot is unsatisfactory. 'plant' is nested within
# 'fertilizer'. facet_grid() works on crossed variables and so
# severao plots wind up with no points because a given plant
# has data for only one fertilizer, not both.
# results %>% ggplot(aes(y = root, x = week, color = plant)) +
#   geom_point() + geom_line() +
#   facet_grid((fertilizer ~ plant))
#
results %>% ggplot(aes(y = root, x = week,
                       color = fertilizer)) +
  geom_point() + geom_line() +
    facet_wrap(.~plant, ncol = 6)
results %>% ggplot(aes(y = root, x = week, color = plant)) +
  geom_point() + geom_line() +
  facet_grid((~fertilizer))



# Make a groupedData object out of the dataframe. We specify
# the nesting structure of the random effects, and indicate
# the fixed effect by defining fertilizer as outer to
# this nesting.

results <- groupedData(
  root ~ week | plant,
  outer = ~fertilizer, results
)

plot(results)

plot(results, outer = TRUE)

# ----------------------------------------------------------------------
print(' ')
print(paste0(rep('-',70), collapse = ''))
model1 <- lme(root ~ fertilizer, random = ~ week | plant, results)
print('lme of model1: root ~ fertilizer, random = ~ week | plant')
print(paste0(rep('-',70), collapse = ''))
print(summary(model1))
print(paste0(rep('-',70), collapse = ''))

# ----------------------------------------------------------------------
print(' ')
print(paste0(rep('-',70), collapse = ''))
print('anova of model1: root ~ fertilizer, random = ~ week | plant')
print(paste0(rep('-',70), collapse = ''))
print(anova(model1))

# ----------------------------------------------------------------------
print(' ')
print(paste0(rep('-',70), collapse = ''))
print('model1error: aov of root ~ fertilizer + Error(week/plant)')
print(paste0(rep('-',70), collapse = ''))
model1error <- aov(root ~ fertilizer + Error(week/plant), results)
print(summary(model1error))
print(paste0(rep('-',70), collapse = ''))

# ----------------------------------------------------------------------
print(' ')
print(paste0(rep('-',70), collapse = ''))
print('aov of model1ordered: aov of root ~ fertilizer(ordered) + Error(plant/week)')
print(paste0(rep('-',70), collapse = ''))
results_orderedf <- results
results_orderedf$fertilizer <- ordered(results_orderedf$fertilizer,
                                       c('control', 'added'))
model1ordered <- aov(root ~ fertilizer + Error(plant/week),
                     results_orderedf)
print(summary(model1ordered))
print(paste0(rep('-',70), collapse = ''))

# ----------------------------------------------------------------------
print(' ')
# See explanation of results in session #2 material

# ----------------------------------------------------------------------
# Let's perform a simple one-way ANOVA for the non-
# pseudoreplicated data from week 10 only:

print(paste0(rep('-',70), collapse = ''))
print('aov model week 10 only: root ~ fertilizer, subset = (week == 10)')
print(paste0(rep('-',70), collapse = ''))
model2 <- aov(root ~ fertilizer, subset = (week == 10))
summary(model2)
summary.lm(model2)
print(paste0(rep('-',70), collapse = ''))

# ----------------------------------------------------------------------
print(' ')