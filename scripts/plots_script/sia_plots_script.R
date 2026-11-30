#### SIA plots ####

#### Plotting d13C and d15N over time with linear models ####
#### d13C plot
## WSF
WSFsia_sum <- summarySE(WSFe_sia, "d13C", group= c("treatment", "dse"))
WCsia_plot <- ggplot(WSFsia_sum,aes(x=dse, y=d13C, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x + I(x^2), size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(expand = c(0, 0), limits = c(-23,-18), name=expression('δ'^13*'C (‰)'))+
  geom_errorbar(aes(ymin=d13C-se,ymax=d13C+se), size=0.3)+
  geom_point(size=2.5)
## Export 
ggsave("/Users/nicoleyu/Desktop/Git Repositories/FYP_mineus/graphics/3a_13CeggWSF_sans178plot.pdf", plot = WCsia_plot, width = 6, height = 4, units = "in")


## DSF
DSFsia_sum <- summarySE(DSFe_sia, "d13C", group= c("treatment", "dse"))
DCsia_plot <- ggplot(DSFsia_sum,aes(x=dse, y=d13C, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x + I(x^2), size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(expand = c(0, 0), limits = c(-23,-18), name=expression('δ'^13*'C (‰)'))+
  geom_errorbar(aes(ymin=d13C-se,ymax=d13C+se), size=0.3)+
  geom_point(size=2.5)
# Export
ggsave("/Users/nicoleyu/Desktop/Git Repositories/FYP_mineus/graphics/3b_13CeggDSF_sans178plot.pdf", plot = DCsia_plot, width = 6, height = 4, units = "in")


### d15N
## WSF
WSFsia_sum <- summarySE(WSFe_sia, "d15N", group= c("treatment", "dse"))
WNsia_plot <- ggplot(WSFsia_sum,aes(x=dse, y=d15N, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x + I(x^2), size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(expand = c(0, 0), breaks= seq(2,10,by=1), limits = c(2,10), name=expression('δ'^15*'N (‰)'))+
  geom_errorbar(aes(ymin=d15N-se,ymax=d15N+se), size=0.3)+
  geom_point(size=2.5)
# Export 
ggsave("/Users/nicoleyu/Desktop/Git Repositories/FYP_mineus/graphics/3c_15NeggWSF_sans178plot.pdf", plot = WNsia_plot, width = 6, height = 4, units = "in")


## DSF
DSFsia_sum <- summarySE(DSFe_sia, "d15N", group= c("treatment", "dse"))
DNsia_plot <- ggplot(DSFsia_sum,aes(x=dse, y=d15N, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x + I(x^2), size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)), axis.text.y = element_text(margin = margin(t = 0, r = 3, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(expand = c(0, 0), breaks=seq(2,10, by = 1), limits = c(2,10), name=expression('δ'^15*'N (‰)'))+
  geom_errorbar(aes(ymin=d15N-se,ymax=d15N+se), size=0.3)+
  geom_point(size=2.5)
# Export
ggsave("/Users/nicoleyu/Desktop/Git Repositories/FYP_mineus/graphics/3d_15NeggDSF_sans178plot.pdf", plot = DNsia_plot, width = 6, height = 4, units = "in")


## Raw d15N values
DNsia_plot <- ggplot(DSFe_sia,aes(x=dse, y=d15N, group=treatment, color=female_id, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x + I(x^2), size = 0.6)+
  geom_line(aes(group=female_id),alpha=0.3)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)), axis.text.y = element_text(margin = margin(t = 0, r = 3, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87))+
  scale_shape_manual(name="Treatment",values=c(16, 2))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(expand = c(0, 0), breaks=seq(2,10, by = 1), limits = c(2,10), name=expression('δ'^15*'N (‰)'))+
  geom_point(size=2.5)
# Export
png(filename = "/Users/nicoleyu/Desktop/FYP/FYP_mineus/graphics/4b_15NeggDSF_sans178plot.png", width = 380, height = 280, units = "px", pointsize = 12,bg = "white")
DNsia_plot
dev.off()



#### Plotting C:N over time with linear models ####
#WSF
WSFcn_sum <- summarySE(WSFe_sia, "CN", group= c("treatment", "dse"))
WSFcn_plot <- ggplot(WSFcn_sum,aes(x=dse, y=CN, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x, size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)), axis.text.y = element_text(margin = margin(t = 0, r = 3, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.19))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(breaks = seq(3.5,7, by=0.5),expand = c(0, 0), limits = c(3.5,7), name=expression('C:N'))+
  geom_errorbar(aes(ymin=CN-se,ymax=CN+se), size=0.3)+
  geom_point(size=2.5)
# Export
png(filename = "/Users/nicoleyu/Desktop/FYP/FYP_mineus/graphics/6a_WSFCN_sans178plot.png", width = 380, height = 280, units = "px", pointsize = 12,bg = "white")
WSFcn_plot
dev.off()

#DSF
DSFcn_sum <- summarySE(DSFe_sia, "CN", group= c("treatment", "dse"))
DSFcn_plot <- ggplot(DSFcn_sum,aes(x=dse, y=CN, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x, size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)), axis.text.y = element_text(margin = margin(t = 0, r = 3, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.87))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(breaks = seq(3.5,7, by=0.5), expand = c(0, 0), limits = c(3.5,7), name=expression('C:N'))+
  geom_errorbar(aes(ymin=CN-se,ymax=CN+se), size=0.3)+
  geom_point(size=2.5)
# Export
png(filename = "/Users/nicoleyu/Desktop/M. mineus project/FYP_mineus/graphics/6b_DSFCN_sans178plot.png", width = 380, height = 280, units = "px", pointsize = 12,bg = "white")
DSFcn_plot
dev.off()

#### Plotting %C and %N over time ####
#### %C plot
## WSF
WSFperC_sum <- summarySE(WSFe_sia, "perC", group= c("treatment", "dse"))
WperC_plot <- ggplot(WSFperC_sum,aes(x=dse, y=perC, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x, size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)), axis.text.y = element_text(margin = margin(t = 0, r = 3, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.95))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(breaks=seq(46,56, by = 2), expand = c(0, 0), limits = c(46,56), name=expression('%C'))+
  geom_errorbar(aes(ymin=perC-se,ymax=perC+se), size=0.3)+
  geom_point(size=2.5)
WperC_plot
# Export
png(filename = "/Users/nicoleyu/Desktop/M. mineus project/FYP_mineus/graphics/7a_WSFperC_sans178plot.png", width = 380, height = 280, units = "px", pointsize = 12,bg = "white")
WperC_plot
dev.off()

## DSF
DSFperC_sum <- summarySE(DSFe_sia, "perC", group= c("treatment", "dse"))
DperC_plot <- ggplot(DSFperC_sum,aes(x=dse, y=perC, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x, size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)), axis.text.y = element_text(margin = margin(t = 0, r = 3, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.95))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(breaks=seq(46,56, by = 2), expand = c(0, 0), limits = c(46,56), name=expression('%C'))+
  geom_errorbar(aes(ymin=perC-se,ymax=perC+se), size=0.3)+
  geom_point(size=2.5)
DperC_plot
# Export
png(filename = "/Users/nicoleyu/Desktop/M. mineus project/FYP_mineus/graphics/7b_DSFperC_sans178plot.png", width = 380, height = 280, units = "px", pointsize = 12,bg = "white")
DperC_plot
dev.off()

#### %N plot
## WSF
WSFperN_sum <- summarySE(WSFe_sia, "perN", group= c("treatment", "dse"))
WperN_plot <- ggplot(WSFperN_sum,aes(x=dse, y=perN, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x, size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)), axis.text.y = element_text(margin = margin(t = 0, r = 3, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.95))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(breaks=seq(7,13, by = 1), expand = c(0, 0), limits = c(7,13), name=expression('%N'))+
  geom_errorbar(aes(ymin=perN-se,ymax=perN+se), size=0.3)+
  geom_point(size=2.5)
WperN_plot
# Export
png(filename = "/Users/nicoleyu/Desktop/M. mineus project/FYP_mineus/graphics/7c_WSFperN_sans178plot.png", width = 380, height = 280, units = "px", pointsize = 12,bg = "white")
WperN_plot
dev.off()

## DSF
DSFperN_sum <- summarySE(DSFe_sia, "perN", group= c("treatment", "dse"))
DperN_plot <- ggplot(DSFperN_sum,aes(x=dse, y=perN, group=treatment, color=treatment, shape=treatment,fill=treatment))+
  stat_smooth(method = "lm", formula = y ~ x, size = 0.6, se=FALSE)+
  scale_fill_manual(name="Treatment",values=c("black","white"))+
  theme_classic() +
  theme(plot.margin = unit(c(0.5,0.5,0.1,0.1), "cm"))+
  theme(panel.grid.major = element_blank(),panel.background = element_blank(), panel.grid.minor= element_blank(), axis.line= element_line(colour="black"))+
  theme(axis.ticks.length = unit(0.25,"cm"),axis.text=element_text(size=18), axis.title=element_text(size=18,  family="Helvetica"), axis.text.x = element_text(margin = margin(t = 5, r = 0, b = 2, l = 0)), axis.text.y = element_text(margin = margin(t = 0, r = 3, b = 0, l = 0)))+
  theme(legend.key = element_blank(), legend.text = element_text(size=14,  family="Helvetica"),  legend.title = element_blank(), legend.position = c(0.82, 0.19))+
  scale_shape_manual(name="Treatment",values=c(16, 21))+
  scale_color_manual(name="Treatment",values=c("black","grey50"))+
  scale_x_continuous(expand = c(0, 0),name="Days since eclosion", limits = c(5,35))+
  scale_y_continuous(breaks=seq(7,13, by = 1), expand = c(0, 0), limits = c(7,13), name=expression('%N'))+
  geom_errorbar(aes(ymin=perN-se,ymax=perN+se), size=0.3)+
  geom_point(size=2.5)
DperN_plot
# Export
png(filename = "/Users/nicoleyu/Desktop/M. mineus project/FYP_mineus/graphics/7d_DSFperN_sans178plot.png", width = 380, height = 280, units = "px", pointsize = 12,bg = "white")
DperN_plot
dev.off()

