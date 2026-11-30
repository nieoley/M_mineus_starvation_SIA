#### Egg number data script ####
#  Process data in setup script first for inputs
#  AIC and lm on mean number of eggs laid daily

#### Clean environment ####
rm(list=ls())

#### Packages ####
install.packages("easypackages")
library("easypackages")
easypackages::packages("tidyverse","Rmisc","agricolae","car","MuMIn","glmmTMB","RCurl","multcomp","DHARMa","emmeans", "gridExtra")

#### Data ####
# Number of eggs laid per day
# ** Process data in setup script first to obtain inputs
enum_data <- read.csv("input/enum_data.csv")

#### Means of egg numbers ####
## make temp and fed_star column
## Mean number of eggs laid daily, by treatment
enum_mean <- enum_data %>% summarySE(measurevar="eggnum", groupvars=c("treatment", "dse")) %>%
  separate(treatment, c("fed_star", "temp"), sep = " ", remove = FALSE)%>% 
  mutate(dsesq = dse^2)
# replace NAs with 0 eggs laid
enum_mean[is.na(enum_mean)] <- 0

## Summary by means
eggnum_tempsum<- summarySE(enum_data,measurevar="eggnum", groupvars=c("temp"))
eggnum_fedstarsum<- summarySE(enum_data,measurevar="eggnum", groupvars=c("fed_star"))
eggnum_treatsum <-summarySE(enum_data,measurevar="eggnum", groupvars=c("treatment"))

#### Factorize temp ####
enum_data$temp <- as.factor(enum_data$temp)

#### GLMM
# GLMM model (converges)
enum_tmb <- glmmTMB(eggnum~scale(dse)*fed_star*temp+scale(I(dse^2))+(scale(dse)|mom/female_id), data = enum_data, family = poisson)
summary(enum_tmb)
# generate R2
r.squaredGLMM(enum_tmb, options(MuMIn.noUpdateWarning = TRUE))
# Check dispersion of residuals
testDispersion(enumtmb_sim)
# post-hoc (temperature interacts with STARVATION)
enumtmb_ph_tempstar <- emmeans(enum_tmb, ~ temp*fed_star)
pairs(enumtmb_ph_tempstar, simple = "temp")

