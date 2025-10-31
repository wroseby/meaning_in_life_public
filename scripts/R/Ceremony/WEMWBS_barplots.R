library(dplyr)
library(ggplot2)
library(plotrix)
library(ggsignif)


WEMWBS_avg <- WEMWBS %>% group_by(time) %>% summarise(mean1 = mean(na.omit(WB)),
                                                SEM = std.error(na.omit(WB)))

WEMWBS_barplot <- ggplot(data=WEMWBS_avg, aes(x=time, y=mean1)) +
  geom_bar(stat='identity', width=0.6, linewidth=1.1, color='black', fill='#e9433aff') +
  geom_text(aes(x=time, y=mean1, label=round(unique(mean1), 1)), size=15, vjust=-0.9)+
  geom_errorbar(aes(ymin=mean1-SEM, ymax=mean1+SEM), width=0.3, linewidth=1.1) +
  #geom_signif(annotation=c('<0.0001'), y_position=58, xmin=1, xmax=2, tip_length=c(0, 0), textsize=7, size=0.8) +
  #geom_signif(annotation=c('<0.0001'), y_position=62.2, xmin=1, xmax=3, tip_length=c(0, 0), textsize=7, size=0.8) +
  #geom_signif(annotation=c('<0.0001'), y_position=66.5, xmin=1, xmax=4, tip_length=c(0, 0), textsize=7, size=0.8) +
  #geom_signif(annotation=c('0.0342'), y_position=58, xmin=3, xmax=4, tip_length=c(0, 0), textsize=7, size=0.8) +
  scale_y_continuous(expand = expansion(add=c(0,0)), limits=c(0,70))+
  labs(title=expression('Ceremony: WEMWBS'), y=expression('WEMWBS score'), x=expression('Time')) +
  coord_cartesian(ylim=c(14,70)) +
  theme_classic() +
  theme(
    legend.position = 'none',
    legend.title = element_blank(),
    text = element_text(size = 45), 
    axis.text = element_text(size = 45, color='black'), 
    axis.title = element_text(size = 45), 
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.ticks = element_line(size = 1.1, colour = 'black'),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust=0.5, size = 45, vjust = 2, margin = margin(0,0,11,0)),
    plot.margin = margin(10, 5, 5, 5))
WEMWBS_barplot

