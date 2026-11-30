#### Simmr script ####
#  Stable isotope mixed model 

#### Packages ####
easypackages::packages("tidyverse", "simmr", "ggplot2","car","tidyverse")

#### Clean environment ####
rm(list=ls())

#### Data ####
# SIA cleaned data
sia_data <- read_csv("input/sia_data.csv")
# trophic discrimination factors for skipping to simmr model section
simmr_tdf_out<- readRDS("input/simmr_tdf_out.rds")
# model results if skipping simmr model section
sumsimmrall <- readRDS("input/sumsimmrall_sans178.rds")

#### Trophic Discrimination Factors ####
# filter freshly eclosed butterfly samples used for analysis
tdf_sia <- sia_data %>% filter(type == "butterfly") 

# means
tdf_sia_stat <- tdf_sia %>% 
  summarise(md13C = mean(d13C), 
            md15N = mean(d15N), 
            mperC = mean(perC), 
            mperN = mean(perN),
            sdd13C = sd(d13C), 
            sdd15N = sd(d15N))
## defining variables for trophic discrimination factors simmr model
tdf_mix <-  tdf_sia %>% dplyr::select(c(d13C, d15N)) %>% data.matrix()
tdf_name <- "Microstegium"
tdf_mean <-  matrix(c(tdf_sia_stat$md13C,tdf_sia_stat$md15N), ncol = 2, nrow = 1)
tdf_sd <- matrix(c(tdf_sia_stat$sdd13C,tdf_sia_stat$sdd15N), ncol = 2, nrow = 1)
tdf_conc <- matrix(c(tdf_sia_stat$mperC*0.01, tdf_sia_stat$mperN*0.01), ncol=2, nrow=1)
# load tdf data into simmr model
simmr_tdf = simmr_load(mixtures = tdf_mix,
                       source_names = tdf_name,
                       source_means = tdf_mean,
                       source_sds = tdf_sd,
                       concentration_means = tdf_conc)
# plot loaded data
plot(simmr_tdf,  title = 'Isospace plot of mixtures, TDF')
# define dietary proportions
p_known = matrix(rep(1/simmr_tdf$n_sources,
                     simmr_tdf$n_sources),
                 ncol = simmr_tdf$n_sources,
                 nrow = simmr_tdf$n_obs,
                 byrow = TRUE)
# run simmr model for tdf
simmr_tdf_out = simmr_mcmc_tdf(simmr_tdf, p = p_known)
# look at stats
summary(simmr_tdf_out,type = 'diagnostics')
summary(simmr_tdf_out,type = 'quantiles')
# obtain tdfs
summary(simmr_tdf_out, type = 'statistics')
simmr_tdf_2 = simmr_load(mixtures = tdf_mix,
                         source_names = tdf_name,
                         source_means = tdf_mean,
                         source_sds = tdf_sd,
                         correction_means =   simmr_tdf_out$c_mean_est,
                         correction_sds = simmr_tdf_out$c_sd_est,
                         concentration_means = tdf_conc)
plot(simmr_tdf_2)

## Extract TDFs and save
tdf_stats <- rbind(simmr_tdf_out$c_mean_est, simmr_tdf_out$c_sd_est)
colnames(tdf_stats) <- c("d13C", "d15N") 
rownames(tdf_stats) <- c("mean", "sd") 
# save tdfs
write.csv(tdf_stats, "input/tdf_stats.csv", row.names=FALSE)
# save RDS
saveRDS(simmr_tdf_out, "input/simmr_tdf_out.rds")

#### Simmr Model ####
# define variables for simmr model
food_sia <- sia_data %>% filter(type %in% c("leaf","fruit"))
# means
food_sia_stat <- food_sia %>%
  group_by(type) %>%
  summarise(md13C = mean(d13C), 
            md15N = mean(d15N), 
            mperC = mean(perC), 
            mperN = mean(perN),
            sdd13C = sd(d13C), 
            sdd15N = sd(d15N))
# defining variables for trophic discrimination factors simmr model
egg_name <- c("Musa", "Microstegium")
egg_mean <-  matrix(c(food_sia_stat$md13C,food_sia_stat$md15N), ncol = 2, nrow = 2)
egg_sd <- matrix(c(food_sia_stat$sdd13C,food_sia_stat$sdd15N), ncol = 2, nrow = 2)
egg_conc <- matrix(c(food_sia_stat$mperC*0.01, food_sia_stat$mperN*0.01), ncol=2, nrow=2)
c_mean <- matrix(c(simmr_tdf_out$c_mean_est[,1],simmr_tdf_out$c_mean_est[,1],simmr_tdf_out$c_mean_est[,2],simmr_tdf_out$c_mean_est[,2]), ncol=2, nrow=2)
c_sds <- matrix(c(simmr_tdf_out$c_sd_est[,1],simmr_tdf_out$c_sd_est[,1],simmr_tdf_out$c_sd_est[,2],simmr_tdf_out$c_sd_est[,2]), ncol=2, nrow=2)

# separating treatments for simmr model
egg_sia <- sia_data %>% filter(type %in% "egg", dse_bin %in% c(1:20))
egg_mix <- egg_sia %>% select(c(d13C, d15N)) %>% data.matrix() 
# load data into simmr (19 groups comparison)
egg_simmr_in = with(egg_sia, 
                simmr_load(mixtures = egg_mix,
                      source_names = egg_name,
                      source_means = egg_mean,
                      source_sds = egg_sd,
                      correction_means = c_mean,
                      correction_sds = c_sds,
                      concentration_means = egg_conc,
                      group = dse_bin))
# plot isospace plot to see data
plot(egg_simmr_in,
     group = 1:19,
     xlab = expression(paste(delta^13, "C (\u2030)",
                             sep = "")), 
     ylab = expression(paste(delta^15, "N (\u2030)",
                             sep = "")), 
     title = 'Isospace plot of eggs',
     mix_name = 'Eggs')

# run model
egg_simmr_out = simmr_mcmc(egg_simmr_in)
?simmr_mcmc
# summaries
summary(egg_simmr_out, type = 'diagnostics')
post_pred = posterior_predictive(egg_simmr_out)
prior_viz(egg_simmr_out)
plot(egg_simmr_out, type = 'density')
?posterior_predictive


#### Extracting results from the mixing model
test <- summary(egg_simmr_out, 
                type = 'statistics', 
                group = c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19))
# turning results into dataframe
sumsimmrall <- data.frame(do.call(rbind,test$statistics),do.call(rbind,test$quantiles),group_id=rep(c("2","3","4","5","8","9","10","11","12","14","15","16","17","18","20","21","22","23","24"),each=5),stattype=rep(c("deviance","Musa","Microstegium","sd.d13C","sd.d15N"),times=19))
row.names(sumsimmrall) <- NULL
View(sumsimmrall)
# save RDS
saveRDS(sumsimmrall, "input/sumsimmrall_sans178.rds")

########### END OF ###############
########### MODEL  ###############
# Read sumsummrall model results in "Data" section to run following code without redoing the model
# defining new variables in "sumsimmrall"
proportion <- sumsimmrall$mean *100
credmin <- sumsimmrall$X2.5.*100
credmax<-sumsimmrall$X97.5.*100
treatcol <- c("Fed WSF","Fed WSF","Fed WSF","Fed WSF","Starved WSF","Starved WSF","Starved WSF","Starved WSF","Starved WSF","Fed DSF","Fed DSF","Fed DSF","Fed DSF","Fed DSF","Starved DSF","Starved DSF","Starved DSF","Starved DSF","Starved DSF")
periodcol <- c("1","2","3","4","1","2","3","4","5","1","2","3","4","5","1","2","3","4","5")
periodcat <- factor(c("5-10","11-15","16-20","21-25","5-10","11-15","16-20","21-25","26-30","5-10","11-15","16-20","21-25","26-30","5-10","11-15","16-20","21-25","26-30"), levels=c("5-10","11-15","16-20","21-25","26-30"))

# extracting the summary for Microstegium ciliatum proportions
sumsimmrmicro <- sumsimmrall %>% 
  cbind(proportion,credmin,credmax) %>% 
  filter(stattype=="Microstegium") %>%
  cbind(treatcol,periodcol, periodcat) %>%
  dplyr::select("stattype","proportion","credmin","credmax","treatcol","periodcol", "periodcat")%>%
  separate(treatcol, c("fed_star", "temp"),sep = " ", remove = FALSE)

# Export summmary results
write.csv(sumsimmrmicro, "output/simmr_microproportions_sans178.csv", row.names=FALSE)

# extracting the summary for Musa proportions
sumsimmrmusa <- sumsimmrall %>% 
  cbind(proportion,credmin,credmax) %>% 
  filter(stattype=="Musa") %>%
  cbind(treatcol,periodcol,periodcat) %>%
  dplyr::select("stattype","proportion","credmin","credmax","treatcol","periodcol","periodcat")%>%
  separate(treatcol, c("fed_star", "temp"),sep = " ", remove = FALSE)

# Export summmary results
write.csv(sumsimmrmusa, "output/simmr_musaproportions_sans178.csv", row.names=FALSE)


sumsimmrmicro <- read.csv("output/simmr_microproportions_sans178.csv")

# means +sd
sumsimmr_micro_a <- sumsimmrmicro %>% group_by(temp) %>% dplyr::summarise(mean_proportion = mean(proportion), sd_proportion = sd(proportion))
sumsimmr_musa_a <- sumsimmrmusa %>% group_by(temp) %>% dplyr::summarise(mean_proportion = mean(proportion), sd_proportion = sd(proportion))

# filter out data for each seasonal form (separating by temp treatment)
W_simmr_micro<- sumsimmrmicro %>% filter(temp == "WSF")
D_simmr_micro<- sumsimmrmicro %>% filter(temp == "DSF")

## WSF
WSFsimmr_plot <- ggplot(W_simmr_micro,aes(x=periodcat, y=proportion, group=fed_star, color=fed_star, shape=fed_star,fill=fed_star))+
  stat_smooth(method = "lm", size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 0, r = 0, b = 10, l = 0)))+
  theme(legend.key = element_blank(), legend.background = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_discrete(expand = c(0, 0),name="Days since eclosion (per 5 days)")+
  scale_y_continuous(expand = c(0, 0), limits = c(0,100), name=expression('Proportion of larval diet (%)'))+
  geom_errorbar(aes(ymin=credmin,ymax=credmax), size=0.4, width=0.2)+
  geom_point(size=2.5)
## Export 
png(filename = "/Users/nicoleyu/Desktop/FYP/FYP_mineus/graphics/5a_WSFsimmr_plot_sans178.png", width = 480, height = 380, units = "px", pointsize = 12,bg = "white")
WSFsimmr_plot 
ggsave("/Users/nicoleyu/Desktop/Git Repositories/FYP_mineus/graphics/5a_WSFsimmr_plot_sans178.pdf", plot = WSFsimmr_plot, width = 6, height = 4.5, units = "in")


## DSF
DSFsimmr_plot<- ggplot(D_simmr_micro,aes(x=periodcat, y=proportion, group=fed_star, color=fed_star, shape=fed_star,fill=fed_star))+
  stat_smooth(method = "lm", size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 0, r = 0, b = 10, l = 0)))+
  theme(legend.key = element_blank(), legend.background=element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_discrete(expand = c(0, 0),name="Days since eclosion (per 5 days)")+
  scale_y_continuous(expand = c(0, 0), limits = c(0,100), name=expression('Proportion of larval diet (%)'))+
  geom_errorbar(aes(ymin=credmin,ymax=credmax), size=0.4, width = 0.2)+
  geom_point(size=2.5)

## Export 
png(filename = "/Users/nicoleyu/Desktop/FYP/FYP_mineus/graphics/5b_DSFsimmr_plot_sans178.png", width = 480, height = 380, units = "px", pointsize = 12,bg = "white")
DSFsimmr_plot
dev.off()

#### Simmr ANOVA ####
# test assumptions
shapiro.test(sumsimmrmicro$proportion)
bartlett.test(proportion~treatcol, data = sumsimmrmicro)
# turn periodcol to a numeric factor
sumsimmrmicro$periodcol <- as.numeric(sumsimmrmicro$periodcol)
# run multiple linear regression
sim_ANOVA<- lm(proportion~fed_star*temp*periodcol, data=sumsimmrmicro)
summary(sim_ANOVA)
# check residuals (normal)
shapiro.test(residuals(sim_ANOVA))
qqnorm(residuals(sim_ANOVA))
qqline(residuals(sim_ANOVA))
hist(residuals(sim_ANOVA))
skewness(residuals(sim_ANOVA))
# run Anova (data homoscedastic)
Anova(sim_ANOVA)
TukeyHSD()


summary(sia_data$dse_bin)
