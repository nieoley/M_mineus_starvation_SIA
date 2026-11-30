#### MIXED MODEL Fecundity data script ####
#  Process data in setup script first for inputs
#  Fecundity Data analysis with ANOVA and Kruskal Wallis

#### Clean environment ####
rm(list=ls())

#### Packages ####
easypackages::packages("tidyverse","Rmisc","ggplot2", "gridExtra")

#### Data ####
# Fecundity metrics
fec_data <- read.csv("input/fec_data.csv")

#### Fecundity metric plots ####
#### 00 Pupal weights ####
pupw_summ <- summarySE(fec_data,"pup_weight","treatment")
pupw_summ<- separate(pupw_summ, col = treatment, into = c("fed_star", "temp"), sep=" ", remove = FALSE)
pupw_summ$temp <- ordered(pupw_summ$temp, levels = c("WSF", "DSF"))
pupw_plot <- ggplot(pupw_summ, aes(x=temp,y=pup_weight, fill=fed_star))+
  geom_bar(width=0.7, position="dodge",stat="identity", color="black")+
  geom_errorbar(aes(ymin=pup_weight-se,ymax=pup_weight+se), position=position_dodge(.7), width=0.3, size = 0.3)+
  theme_classic()+
  theme(panel.grid.major = element_blank(), panel.grid.minor= element_blank(), axis.text.y = element_text(size = 12), axis.line= element_line(colour="black"), axis.title.y = element_text(size = 12, margin = margin(t = 0, r = 10, b = 0, l = 0)))+
  scale_fill_manual(values=c("grey","white"))+
  theme(axis.text.x=element_blank(), axis.ticks.x = element_blank(),legend.position="none")+
  scale_x_discrete(name=NULL)+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 0.5), name="Pupal weight (g)")
pupw_plot

#### 0.1 Longevity ####
long_summ <- summarySE(fec_data,"longevity","treatment")
long_summ <- separate(long_summ, col = treatment, into = c("fed_star", "temp"), sep=" ", remove = FALSE)
long_summ$temp <- ordered(long_summ$temp, levels = c("WSF", "DSF"))
long_plot <- ggplot(long_summ, aes(x=temp,y=longevity, fill=fed_star))+
  geom_bar(width=0.7, position="dodge",stat="identity", color="black")+
  geom_errorbar(aes(ymin=longevity-se,ymax=longevity+se), position=position_dodge(.7), width=0.3, size = 0.3)+
  theme_classic()+
  theme(panel.grid.major = element_blank(), panel.grid.minor= element_blank(), axis.text.y = element_text(size = 12), axis.line= element_line(colour="black"), axis.title.y = element_text(size = 12, margin = margin(t = 0, r = 10, b = 0, l = 0)))+
  scale_fill_manual(values=c("grey","white"))+
  theme(axis.text.x=element_blank(), axis.ticks.x = element_blank(),legend.position="none")+
  scale_x_discrete(name=NULL)+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 100), name="Total longevity (days)")
long_plot

#### 0,2 Adult longevity ####
adlong_summ <- summarySE(fec_data,"adult_length","treatment")
adlong_summ <- separate(adlong_summ, col = treatment, into = c("fed_star", "temp"), sep=" ", remove = FALSE)
adlong_summ$temp <- ordered(adlong_summ$temp, levels = c("WSF", "DSF"))
adlong_plot <- ggplot(adlong_summ, aes(x=temp,y=adult_length, fill=fed_star))+
  geom_bar(width=0.7, position="dodge",stat="identity", color="black")+
  geom_errorbar(aes(ymin=adult_length-se,ymax=adult_length+se), position=position_dodge(.7), width=0.3, size = 0.3)+
  theme_classic()+
  theme(panel.grid.major = element_blank(), panel.grid.minor= element_blank(), axis.text.y = element_text(size = 12), axis.line= element_line(colour="black"), axis.title.y = element_text(size = 12, margin = margin(t = 0, r = 10, b = 0, l = 0)))+
  scale_fill_manual(values=c("grey","white"))+
  theme(axis.text.x=element_blank(), axis.ticks.x = element_blank(),legend.position="none")+
  scale_x_discrete(name=NULL)+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 100), name="Adult longevity (days)")
adlong_plot

#### 1 Total eggnum ####
totegg_summ <- summarySE(fec_data,"tot_eggnum","treatment")
totegg_summ <- separate(totegg_summ, col = treatment, into = c("fed_star", "temp"), sep=" ", remove = FALSE)
totegg_summ$temp <- ordered(totegg_summ$temp, levels = c("WSF", "DSF"))
totegg_plot <- ggplot(totegg_summ, aes(x=temp,y=tot_eggnum, fill=fed_star))+
  geom_bar(width=0.7, position="dodge",stat="identity", color="black")+
  geom_errorbar(aes(ymin=tot_eggnum-se,ymax=tot_eggnum+se), position=position_dodge(.7), width=0.3, size = 0.3)+
  theme_classic()+
  theme(panel.grid.major = element_blank(), panel.grid.minor= element_blank(), axis.text.y = element_text(size = 12), axis.line= element_line(colour="black"), axis.title.y = element_text(size = 12, margin = margin(t = 0, r = 10, b = 0, l = 0)))+
  scale_fill_manual(values=c("grey","white"))+
  theme(axis.text.x=element_blank(), axis.ticks.x = element_blank(),legend.position="none")+
  scale_x_discrete(name=NULL)+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 250), name="Total no. of eggs laid")
totegg_plot

#### 2 Maximum egg ####
maxe_summ <- summarySE(fec_data,"max_egg","treatment")
maxe_summ<- separate(maxe_summ, col = treatment, into = c("fed_star", "temp"), sep=" ", remove = FALSE)
maxe_summ$temp <- ordered(maxe_summ$temp, levels = c("WSF", "DSF"))
maxe_plot <- ggplot(maxe_summ, aes(x=temp,y=max_egg, fill=fed_star))+
  geom_bar(width=0.7, position="dodge",stat="identity", color="black")+
  geom_errorbar(aes(ymin=max_egg-se,ymax=max_egg+se), position=position_dodge(.7), width=0.3, size = 0.3)+
  theme_classic()+
  theme(panel.grid.major = element_blank(), panel.grid.minor= element_blank(), axis.text.y = element_text(size = 12), axis.line= element_line(colour="black"), axis.title.y = element_text(size = 12, margin = margin(t = 0, r = 10, b = 0, l = 0)))+
  scale_fill_manual(values=c("grey","white"))+
  theme(axis.text.x=element_blank(), axis.ticks.x = element_blank(),legend.position="none")+
  scale_x_discrete(name=NULL)+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 40), name="Maximum no. of eggs laid")
maxe_plot

#### 3 Days since eclosion to peak in egg-laying ####
dsepk_summ <- summarySE(fec_data,"dse_peak","treatment")
dsepk_summ<- separate(dsepk_summ, col = treatment, into = c("fed_star", "temp"), sep=" ", remove = FALSE)
dsepk_summ$temp <- ordered(dsepk_summ$temp, levels = c("WSF", "DSF"))
dsepk_plot <- ggplot(dsepk_summ, aes(x=temp,y=dse_peak, fill=fed_star))+
  geom_bar(width=0.7, position="dodge",stat="identity", color="black")+
  geom_errorbar(aes(ymin=dse_peak-se,ymax=dse_peak+se), position=position_dodge(.7), width=0.3, size = 0.3)+
  theme_classic()+
  theme(panel.grid.major = element_blank(), panel.grid.minor= element_blank(), axis.text.y = element_text(size = 12), axis.line= element_line(colour="black"), axis.title.y = element_text(size = 12, margin = margin(t = 0, r = 10, b = 0, l = 0)))+
  scale_fill_manual(values=c("grey","white"))+
  theme(axis.text.x=element_blank(), axis.ticks.x = element_blank(),legend.position="none")+
  scale_x_discrete(name=NULL)+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 40), name="Time until peak egg-laying (days)")
dsepk_plot

#### 5 Oviposition period ####
toteld_summ <- summarySE(fec_data,"tot_eld","treatment")
toteld_summ <- separate(toteld_summ, col = treatment, into = c("fed_star", "temp"), sep=" ", remove = FALSE)
toteld_summ$temp <- ordered(toteld_summ$temp, levels = c("WSF", "DSF"))
toteld_plot <- ggplot(toteld_summ, aes(x=temp,y=tot_eld, fill=fed_star))+
  geom_bar(width=0.7, position="dodge",stat="identity", color="black")+
  geom_errorbar(aes(ymin=tot_eld-se,ymax=tot_eld+se), position=position_dodge(.7), width=0.3, size = 0.3)+
  theme_classic()+
  theme(panel.grid.major = element_blank(), panel.grid.minor= element_blank(), axis.text.y = element_text(size = 12), axis.line= element_line(colour="black"), axis.title.y = element_text(size = 12, margin = margin(t = 0, r = 10, b = 0, l = 0)))+
  scale_fill_manual(values=c("grey","white"))+
  theme(axis.text.x=element_blank(), axis.ticks.x = element_blank(),legend.position="none")+
  scale_x_discrete(name=NULL)+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 40), name="Length of oviposition period (days)")
toteld_plot

#### 6 Number of eggs laid per day of adult life ####
numa_summ <- summarySE(fec_data,"num_adult","treatment")
numa_summ<- separate(numa_summ, col = treatment, into = c("fed_star", "temp"), sep=" ", remove = FALSE)
numa_summ$temp <- ordered(numa_summ$temp, levels = c("WSF", "DSF"))
numa_plot <- ggplot(numa_summ, aes(x=temp,y=num_adult, fill=fed_star))+
  geom_bar(width=0.7, position="dodge",stat="identity", color="black")+
  geom_errorbar(aes(ymin=num_adult-se,ymax=num_adult+se), position=position_dodge(.7), width=0.3, size = 0.3)+
  theme_classic()+
  theme(panel.grid.major = element_blank(), panel.grid.minor= element_blank(), axis.text.y = element_text(size = 12), axis.line= element_line(colour="black"), axis.title.y = element_text(size = 12, margin = margin(t = 0, r = 10, b = 0, l = 0)))+
  scale_fill_manual(values=c("grey","white"))+
  theme(axis.text.x=element_blank(), axis.ticks.x = element_blank(),legend.position="none")+
  scale_x_discrete(name=NULL)+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 15), name="Number of eggs laid per day of adult life")
numa_plot

#### 7 Time until first egg laid ####
feggdse_summ <- summarySE(fec_data,"firstegg_dse","treatment")
feggdse_summ<- separate(feggdse_summ, col = treatment, into = c("fed_star", "temp"), sep=" ", remove = FALSE)
feggdse_summ$temp <- ordered(feggdse_summ$temp, levels = c("WSF", "DSF"))
feggdse_plot <- ggplot(feggdse_summ, aes(x=temp,y=firstegg_dse, fill=fed_star))+
  geom_bar(width=0.7, position="dodge",stat="identity", color="black")+
  geom_errorbar(aes(ymin=firstegg_dse-se,ymax=firstegg_dse+se), position=position_dodge(.7), width=0.3, size = 0.3)+
  theme_classic()+
  theme(panel.grid.major = element_blank(), panel.grid.minor= element_blank(), axis.ticks = element_line(color="black"), axis.text.y = element_text(size = 12), axis.line= element_line(colour="black"), axis.title.y = element_text(size = 12, margin = margin(t = 0, r = 10, b = 0, l = 0)))+
  scale_fill_manual(values=c("grey","white"))+
  theme(axis.text.x=element_blank(), axis.ticks.x = element_blank(),legend.position="none")+
  scale_x_discrete(name=NULL)+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 40), name="Time until first egg (days)")
feggdse_plot

#### Panel plots ####
pdf(file = "c_graphics/Fecundity_plots.pdf", width = 6, height = 5, pointsize = 12,bg = "white")
grid.arrange(pupw_plot, long_plot, adlong_plot, totegg_plot, maxe_plot, numa_plot, dsepk_plot, feggdse_plot, toteld_plot,  nrow=3, padding = unit(1, "line"))
## Export 
graphics.off()

