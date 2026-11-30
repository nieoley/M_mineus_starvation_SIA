#### Fecundity data script ####
#  Stable isotope data analysis (everything except mixed model)
#  mean δ13C and δ15N over time
#  mean C:N over time

#### Clean environment ####
rm(list=ls())

#### Packages ####
easypackages::packages("tidyverse", "Rmisc","e1071","car", "MASS","agricolae","lme4", "glmmTMB", "afex","MuMIn")

#### Data ####
# SIA cleaned data
sia_data <- read_csv("input/sia_data.csv")

#### Separating the egg data from the food source ####
# food sources
sia_food <- sia_data %>% filter(type %in% c("leaf", "fruit"))
# consumer
sia_adult <- sia_data %>% filter(type %in% "butterfly")
# eggs
sia_egg <- sia_data %>% filter(type %in% "egg")

#### Finding SIA means of different sample types ####
# Source, butterfly and egg means
sia_mean <- sia_data %>% group_by(type) %>% dplyr::summarise(mean_d13C = mean(d13C), mean_d15N = mean(d15N), mean_perC = mean(perC), mean_perN = mean(perN), mean_CN = mean(CN), sd_d13C = sd(d13C), sd_d15N = sd(d15N), sd_perC = sd(perC), sd_perN=sd(perN), sd_CN = sd(CN))
# Egg means by treatment
sia_egg_mean_a <- sia_egg %>% group_by(treatment) %>% dplyr::summarise(mean_d13C = mean(d13C), mean_d15N = mean(d15N), mean_perC = mean(perC), mean_perN = mean(perN), mean_CN = mean(CN), sd_d13C = sd(d13C), sd_d15N = sd(d15N), sd_perC = sd(perC), sd_perN=sd(perN), sd_CN = sd(CN))

#### Sorting Egg data ####
# filter by treatment + add dsesq for quad model
WSFe_sia <- sia_egg %>% filter(temp == 27) %>% mutate(dsesq = dse^2)
DSFe_sia <- sia_egg %>% filter(temp == 17) %>% mutate(dsesq = dse^2)

#### Factorize temperature ####
sia_egg$temp <- as.factor(sia_egg$temp)
sia_egg$dse_scale <- scale(sia_egg$dse, scale=FALSE)

#### d13C ####
Cmod <- mixed(d13C~dse_scale*fed_star*temp+(dse_scale||mom/female_id), data=sia_egg)
# obtain p-values
Cmod
# obtain residuals + check normality (deviates from qq-line a bit)
Cmod1 <- lmer_alt(d13C~dse_scale*fed_star*temp+(dse_scale||mom/female_id), data=sia_egg)
shapiro.test(residuals(Cmod1))
qqnorm(residuals(Cmod1))
qqline(residuals(Cmod1))
hist(residuals(Cmod1))
# with quadratic term
Cmod2 <- mixed(d13C~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale|mom/female_id), data=sia_egg)
# obtain p-values
Cmod2
# obtain residuals + check normality (deviates from qq-line a bit)
Cmod3 <- lmer_alt(d13C~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale|mom/female_id), data=sia_egg)
shapiro.test(residuals(Cmod3))
qqnorm(residuals(Cmod3))
qqline(residuals(Cmod3))
hist(residuals(Cmod3))
# AIC for model selection (Quadratic model is better)
anova(Cmod,Cmod2)
# R squared
summary(Cmod2)


#### d15N ####
Nmod <- mixed(d15N~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
# obtain p-value
Nmod
# check residuals
Nmod1 <- lmer_alt(d15N~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
Nmod1
# check residuals (normal, one outlier)
shapiro.test(residuals(Nmod1))
qqnorm(residuals(Nmod1))
qqline(residuals(Nmod1))
hist(residuals(Nmod1))
# with quadratic term
Nmod2 <- mixed(d15N~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale||mom/female_id), data=sia_egg)
#obtain p-value
Nmod2
# check residuals (normal, one outlier)
shapiro.test(residuals(Nmod2))
qqnorm(residuals(Nmod2))
qqline(residuals(Nmod2))
hist(residuals(Nmod2))
# AIC for model selection (Quadratic model is slightly better)
anova(Nmod,Nmod2)


#### Percentage C ####
perCmod <- mixed(logit(perC)~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
perCmod
# check residuals
perCmod1 <- lmer_alt(logit(perC)~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
shapiro.test(residuals(perCmod1))
qqnorm(residuals(perCmod1))
qqline(residuals(perCmod1))
hist(residuals(perCmod1))
# with quadratic term
perCmod2 <- mixed(logit(perC)~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale|mom/female_id), data=sia_egg)
# obtain p-values
perCmod2
# check residuals
perCmod3 <- lmer_alt(logit(perC)~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale|mom/female_id), data=sia_egg)
shapiro.test(residuals(perCmod3))
qqnorm(residuals(perCmod3))
qqline(residuals(perCmod3))
hist(residuals(perCmod3))
# check AIC (linear model better)
anova(perCmod, perCmod2)

#### Percentage N ####
perNmod <- mixed(logit(perN)~dse_scale*fed_star*temp+(dse_scale||mom/female_id), data=sia_egg)
summary(perNmod, ddf="Kenward-Roger")
# with quadratic term
perNmod2 <- mixed(logit(perN)~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale||mom/female_id), data=sia_egg)
summary(perNmod2, ddf="Kenward-Roger")
# check AIC (linear model better)
anova(perNmod, perNmod2)

#### C:N analysis ####
CNmod <- mixed(log(CN)~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
# obtain p-values
CNmod
# 
CNmod1 <- lmer_alt(log(CN)~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
shapiro.test(residuals(CNmod1))
qqnorm(residuals(CNmod1))
qqline(residuals(CNmod1))
hist(residuals(CNmod1))
# with quadratic term
CNmod2 <- mixed(log(CN)~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale|mom/female_id), data=sia_egg)
# obtain residuals + check normality
CNmod3 <- lmer_alt(log(CN)~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale|mom/female_id), data=sia_egg)
shapiro.test(residuals(CNmod3))
qqnorm(residuals(CNmod3))
qqline(residuals(CNmod3))
hist(residuals(CNmod3))
# AIC for model selection (Linear model is better)
anova(CNmod,CNmod2)

#### perC analysis ####
perCmod <- mixed(logit(perC)~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
# obtain p-values
perCmod
# check residuals + normality
perCmod1 <- lmer_alt(logit(perC)~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
shapiro.test(residuals(perCmod1))
qqnorm(residuals(perCmod1))
qqline(residuals(perCmod1))
hist(residuals(perCmod1))
# with quadratic term
perCmod2 <- mixed(logit(perC)~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale|mom/female_id), data=sia_egg)
# obtain residuals + check normality
perCmod3 <- lmer_alt(logit(perC)~dse_scale*fed_star*temp+I(dse_scale^2))+(dse_scale|mom/female_id), data=sia_egg)
shapiro.test(residuals(perCmod3))
qqnorm(residuals(perCmod3))
qqline(residuals(perCmod3))
hist(residuals(perCmod3))
# AIC for model selection (Linear model is better)
anova(perCmod,perCmod2)


#### perN analysis ####
perNmod <- mixed(logit(perN)~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
# obtain p-values
perNmod
# check residuals + normality
perNmod1 <- lmer_alt(logit(perN)~dse_scale*fed_star*temp+(dse_scale|mom/female_id), data=sia_egg)
shapiro.test(residuals(perNmod1))
qqnorm(residuals(perNmod1))
qqline(residuals(perNmod1))
hist(residuals(perNmod1))
# with quadratic term
perNmod2 <- mixed(logit(perN)~dse_scale*fed_star*temp+I(dse_scale^2)+(dse_scale|mom/female_id), data=sia_egg)
# obtain residuals + check normality
perNmod3 <- lmer_alt(logit(perN)~dse_scale*fed_star*temp+I(dse_scale^2))+(dse_scale|mom/female_id), data=sia_egg)
shapiro.test(residuals(perNmod3))
qqnorm(residuals(perNmod3))
qqline(residuals(perNmod3))
hist(residuals(perNmod3))
# AIC for model selection (Linear model is better)
anova(perNmod,perNmod2)

#### Exporting results ####
Cres <- data.frame(print(Cmod2))
Nres <- data.frame(print(Nmod2))
CNres <- data.frame(print(CNmod))
perCres <- data.frame(print(perCmod))
perNres <- data.frame(print(perNmod))

fec_results <- data.frame(combine(Cres, Nres, CNres, perCres, perNres))
write.csv(fec_results, "output/sia_results.csv")



