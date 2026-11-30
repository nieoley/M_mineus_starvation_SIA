#### Egg number data script ####
#  Process data in setup script first for inputs
#  AIC and lm on mean number of eggs laid daily

#### Clean environment ####
rm(list=ls())

#### Packages ####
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

# separate data into temperature treatments
wsf_enum_mean <- enum_mean %>% filter(treatment %in% c("Fed WSF", "Starved WSF"))
dsf_enum_mean <- enum_mean %>% filter(treatment %in% c("Fed DSF", "Starved DSF"))

#### Add width column ####
wsf_w<- wsf_enum_mean %>%
  dplyr::group_by(dse) %>%
  dplyr::mutate(width = 0.5 * n())
dsf_w<- dsf_enum_mean %>%
  dplyr::group_by(dse) %>%
  dplyr::mutate(width = 0.5 * n())

#### WSF ####
wsf_enum_plot <- ggplot(wsf_w, aes(x=dse,y=eggnum,color=fed_star,linetype=fed_star,width=width, shape=fed_star, fill=fed_star)) +
  stat_smooth(method = "lm", formula = y ~ x + I(x^2), se=FALSE, size=0.5)+
  geom_errorbar(data=wsf_w,mapping=aes(ymin=eggnum-se,ymax=eggnum+se, width=width), size=0.2, linetype=1, position=position_dodge(width=0.5))+ 
  geom_point(size=0.8, position=position_dodge(width=0.5))+
  scale_fill_manual(name="fed_star",values=c("black","white"))+
  scale_shape_manual(name="fed_star",values=c(16, 21))+
  scale_color_manual(name="fed_star",values=c("black","grey60"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.15,"cm"), axis.ticks = element_line(color="black"),axis.text=element_text(size=12), axis.title=element_text(size=12,  family="Helvetica"), 
        axis.text.x = element_text(margin = margin(t = 3, r = 0, b = 3, l = 0)), 
        axis.title.y = element_text(size = 12, margin = margin(t = 5, r = 5, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=12,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87), legend.key.width = unit(1,"cm"))+
  coord_cartesian(xlim=c(0,55),ylim=c(0,30))+
  scale_x_continuous(expand = c(0, 0), name="Day(s) since eclosion") + 
  scale_y_continuous(expand = c(0, 0), name="No. of eggs laid", breaks=c(5,10,15,20,25,30))

#### DSF ####
dsf_enum_plot <- ggplot(dsf_w, aes(x=dse,y=eggnum,color=fed_star,linetype=fed_star,width=width, shape=fed_star, fill=fed_star)) +
  stat_smooth(method = "lm", formula = y ~ x + I(x^2), se=FALSE, size=0.5)+
  geom_errorbar(data=dsf_w,mapping=aes(ymin=eggnum-se,ymax=eggnum+se, width=width), size=0.2, linetype=1, position=position_dodge(width=0.5))+ 
  geom_point(size=0.8, position=position_dodge(width=0.5))+
  scale_fill_manual(name="fed_star",values=c("black","white"))+
  scale_shape_manual(name="fed_star",values=c(16, 21))+
  scale_color_manual(name="fed_star",values=c("black","grey60"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.15,"cm"), axis.ticks = element_line(color="black"),axis.text=element_text(size=12), axis.title=element_text(size=12,  family="Helvetica"), 
        axis.text.x = element_text(margin = margin(t = 3, r = 0, b = 3, l = 0)), 
        axis.title.y = element_text(size = 12, margin = margin(t = 5, r = 5, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=12,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87), legend.key.width = unit(1,"cm"))+
  coord_cartesian(xlim=c(0,55),ylim=c(0,30))+
  scale_x_continuous(expand = c(0, 0), name="Day(s) since eclosion") + 
  scale_y_continuous(expand = c(0, 0), name="No. of eggs laid", breaks=c(5,10,15,20,25,30))

#### Export ####
pdf(file = "c_graphics/enum_plots.pdf", width = 6.5, height = 2.5, pointsize = 12,bg = "white")
grid.arrange(wsf_enum_plot, dsf_enum_plot, nrow=1)
dev.off()
