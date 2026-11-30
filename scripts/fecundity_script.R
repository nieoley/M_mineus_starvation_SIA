#### mixed MODEL Fecundity data script ####
#  Fecundity Data analysis with ANOVA and Kruskal Wallis

#### Clean environment ####
rm(list=ls())

#### Packages ####
easypackages::packages("tidyverse","Rmisc","FSA","multcomp","rcompanion","car","lme4","emmeans","DHARMa","afex","gdata")

#### Data ####
# Fecundity metrics
fec_data <- read.csv("input/fec_data.csv")

#### Factorize temperature ####
fec_data$temp <- as.factor(fec_data$temp)

#### Summaries  of data ####
summarySE(measurevar= "pup_lar", groupvars = "temp", data = fec_data)

#### Fecundity mixed models ####
#### 00 Pupal weight (NS) ####
pupw_mod <- mixed(pup_weight~temp+(temp|mom), data = fec_data)
# obtain p-values
pupw_mod
# obtain residuals + check normality (normal)
pupw_mod1 <-lmer_alt(pup_weight~temp+(temp|mom), data = fec_data)
shapiro.test(residuals(pupw_mod1))
qqnorm(residuals(pupw_mod1))
qqline(residuals(pupw_mod1))
hist(residuals(pupw_mod1))
# Anova type III
pupw_aov <- anova(pupw_mod, type="III")
pupw_aov

#### 0.1 Longevity #### Why is it not significant when ????
long_mod <- mixed(longevity~temp*fed_star+(temp|mom), data = fec_data)
# obtain p-values
long_mod
# obtain residuals + check normality (normal)
long_mod1 <- lmer_alt(longevity~temp*fed_star+(temp|mom), data = fec_data)
shapiro.test(residuals(long_mod1))
qqnorm(residuals(long_mod1))
qqline(residuals(long_mod1))
hist(residuals(long_mod1))

#### 0.2 Pupal length ####
pupla_mod <- mixed(pup_lar~temp*fed_star+(temp|mom), data = fec_data)
# obtain p-values
pupla_mod
# obtain residuals + check normality (normal)
pupla_mod1 <- lmer_alt(pup_lar~temp*fed_star+(temp|mom), data = fec_data)
shapiro.test(residuals(pupla_mod1))
qqnorm(residuals(pupla_mod1))
qqline(residuals(pupla_mod1))
hist(residuals(pupla_mod1))

#### 0.3 Adult longevity ####
adlong_mod <- mixed(adult_length~temp*fed_star+(temp||mom), data = fec_data)
# obtain p-values
adlong_mod
# obtain residuals + check normality (normal)
adlong_mod1 <- lmer_alt(adult_length~temp*fed_star+(temp||mom), data = fec_data)
adlong_mod1
shapiro.test(residuals(adlong_mod1))
qqnorm(residuals(adlong_mod1))
qqline(residuals(adlong_mod1))
hist(residuals(adlong_mod1))

## 1 Total eggnum ####
tote_mod <- mixed(tot_eggnum~temp*fed_star+(temp|mom), data = fec_data)
# obtain p-values
tote_mod
# obtain residuals + check normality (normal)
tote_mod1 <- lmer_alt(tot_eggnum~temp*fed_star+(temp|mom), data = fec_data)
shapiro.test(residuals(tote_mod1))
qqnorm(residuals(tote_mod1))
qqline(residuals(tote_mod1))
hist(residuals(tote_mod1))
# summary
summarySE(measurevar= "dse_peak", groupvars = "temp", data = fec_data)

#### 2 Maximum egg ####
maxe_mod <- mixed(max_egg~temp*fed_star+(temp||mom), data = fec_data)
# obtain p-values
maxe_mod
# obtain residuals + check normality (normal)
maxe_mod1 <- lmer_alt(max_egg~temp*fed_star+(temp||mom), data = fec_data)
shapiro.test(residuals(maxe_mod1))
qqnorm(residuals(maxe_mod1))
qqline(residuals(maxe_mod1))
hist(residuals(maxe_mod1))

#### 3 Days since eclosion to peak in egg-laying ####
dsepk_mod <- mixed(dse_peak~temp*fed_star+(temp|mom), data = fec_data)
# obtain p-values
dsepk_mod
# obtain residuals + check normality (normal)
dsepk_mod1 <- lmer_alt(dse_peak~temp*fed_star+(temp|mom), data = fec_data)
shapiro.test(residuals(dsepk_mod))
qqnorm(residuals(dsepk_mod))
qqline(residuals(dsepk_mod))
hist(residuals(dsepk_mod))

#### 4 Number of egg-laying days until peaking ####
eldpk_mod <- mixed(eld_peak~temp*fed_star+(temp|mom), data = fec_data)
# obtain p-values
eldpk_mod
# obtain residuals + check normality (not normal)
eldpk_mod1 <- lmer_alt(eld_peak~temp*fed_star+(temp|mom), data = fec_data)
shapiro.test(residuals(eldpk_mod1))
qqnorm(residuals(eldpk_mod1))
qqline(residuals(eldpk_mod1))
hist(residuals(eldpk_mod1))
# summary of data
summarySE(measurevar= "eld_peak", groupvars = "temp", data = fec_data)
summarySE(measurevar= "eld_peak", groupvars = "fed_star", data = fec_data)

#### 5 Oviposition period ####
ovip_mod <- mixed(tot_eld~temp*fed_star+(temp|mom), data = fec_data)
# obtain p-values
ovip_mod
# obtain residuals + check normality (normal)
ovip_mod1 <- lmer_alt(tot_eld~temp*fed_star+(temp|mom), data = fec_data)
shapiro.test(residuals(ovip_mod1))
qqnorm(residuals(ovip_mod1))
qqline(residuals(ovip_mod1))
hist(residuals(ovip_mod1))

#### 6 Number of eggs laid per day of adult life ####
numa_mod <- mixed(num_adult~temp*fed_star+(temp|mom), data=fec_data)
# obtain p-values
numa_mod
# obtain residuals + check normality (normal)
numa_mod1 <- lmer_alt(num_adult~temp*fed_star+(temp|mom), data = fec_data)
shapiro.test(residuals(numa_mod1))
qqnorm(residuals(numa_mod1))
qqline(residuals(numa_mod1))
hist(residuals(numa_mod1))

#### 7 Time until first egg laid ####
fegg_mod<- mixed(log(firstegg_dse)~temp*fed_star+(temp|mom), data = fec_data)
# obtain p-values
fegg_mod
# obtain residuals + check normality (normal after log-transformation)
fegg_mod1 <- lmer_alt(log(firstegg_dse)~temp*fed_star+(temp|mom), data = fec_data)
shapiro.test(residuals(fegg_mod1))
qqnorm(residuals(fegg_mod1))
qqline(residuals(fegg_mod1))
hist(residuals(fegg_mod1))

#### Export all results as a csv ####
pupw <- data.frame(print(pupw_mod))
long <- data.frame(print(long_mod))
adlong <- data.frame(print(adlong_mod))
tote <- data.frame(print(tote_mod))
maxe <- data.frame(print(maxe_mod))
dsepk <- data.frame(print(dsepk_mod))
eldpk <- data.frame(print(eldpk_mod))
ovip <- data.frame(print(ovip_mod))
numa <- data.frame(print(numa_mod))
fegg <- data.frame(print(fegg_mod))

fec_results <- data.frame(combine(pupw,long, adlong, tote, maxe, dsepk, eldpk, ovip, numa, fegg))
write.csv(fec_results, "output/fec_results.csv")
