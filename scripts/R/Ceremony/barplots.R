# SCRIPT TO PLOT SCORES AS BARPLOTS #

# Load packages
library(ggplot2)
library(ggsignif)
library(plotrix)
library(dplyr)

# Summarise data by time point with mean and SEM
MLQ_avg = MLQ_long %>% 
  group_by(time) %>% 
  summarise(mean_p = mean(presence, na.rm = T),
            mean_s = mean(search, na.rm = T),
            SEM_p = std.error(presence, na.rm = T),
            SEM_s = std.error(search, na.rm = T),
            SD_p = sd(presence, na.rm = T),
            SD_s = sd(search, na.rm = T))

WEMWBS_avg = WEMWBS_long %>% 
  group_by(time) %>% 
  summarise(mean1 = mean(na.omit(WB)),
            SEM = std.error(na.omit(WB)))


# MLQ-P barplot
ggplot(data = MLQ_avg, aes(x = time, y = mean_p)) +
  geom_bar(stat = 'identity', width = 0.6, linewidth = 1.1, color = 'black', fill = '#e9433aff') +
  geom_text(aes(x = time, y = mean_p, label = round(unique(mean_p), 1)), size = 15, vjust = -0.9)+
  geom_errorbar(aes(ymin = mean_p-SEM_p, ymax = mean_p+SEM_p), position = position_dodge(0.6), width = 0.3, linewidth = 1.1) +
  geom_signif(annotation = c('<.0001'), y_position = 28.5, xmin = 1, xmax = 2, tip_length = c(0, 0), textsize = 15, size = 1.1) +
  geom_signif(annotation = c('<.0001'), y_position = 32, xmin = 1, xmax = 3, tip_length = c(0, 0), textsize = 15, size = 1.1) +
  
  scale_y_continuous(breaks = c(5,10,15,20,25,30,35), expand = expansion(add = c(0,0)))+
  coord_cartesian(ylim = c(5, 35)) +
  
  labs(title = 'Ceremony Study', 
       y = 'MLQ-P', 
       x ='Time') +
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
    plot.title = element_text(size = 45, hjust = 0.5, vjust = 2, margin = margin(0, 0, 11, 0)),
    plot.margin = margin(10, 5, 5, 5))

# MLQ-S barplot
ggplot(data = MLQ_avg, aes(x = time, y = mean_s)) +
  geom_bar(stat = 'identity', width = 0.6, linewidth = 1.1, color = 'black', fill = '#e9433aff') +
  geom_text(aes(x = time, y = mean_s, label = round(unique(mean_s), 1)), size = 15, vjust = -0.9)+
  geom_errorbar(aes(ymin = mean_s-SEM_s, ymax = mean_s+SEM_s), width = 0.3, linewidth = 1.1) +
  geom_signif(annotation = c('<.0001'), y_position = 25.5, xmin = 1, xmax = 2, tip_length = c(0, 0), textsize = 15, size = 1.1) +
  geom_signif(annotation = c('.0004'), y_position = 29, xmin = 1, xmax = 3, tip_length = c(0, 0), textsize = 15, size = 1.1) +
  
  scale_y_continuous(breaks = c(5,10,15,20,25,30,35), expand = expansion(add = c(0,0)))+
  coord_cartesian(ylim = c(5, 35)) +
  
  labs(title = 'Ceremony Study', 
       y = 'MLQ-S', 
       x = 'Time') +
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
    plot.title = element_text(size = 45, hjust=0.5, vjust = 2, margin = margin(0, 0, 11, 0)),
    plot.margin = margin(10, 5, 5, 5))

# WEMWBS barplot
ggplot(data=WEMWBS_avg, aes(x=time, y=mean1)) +
  geom_bar(stat = 'identity', width = 0.6, linewidth = 1.1, color = 'black', fill = '#e9433aff') +
  geom_text(aes(x = time, y = mean1, label = round(unique(mean1), 1)), size = 15, vjust = -0.9)+
  geom_errorbar(aes(ymin = mean1-SEM, ymax = mean1+SEM), width = 0.3, linewidth = 1.1) +
  
  scale_y_continuous(expand = expansion(add = c(0,0)), limits = c(0,70))+
  coord_cartesian(ylim = c(14,70)) +
  
  labs(title = 'Ceremony: WEMWBS', 
       y = 'WEMWBS score', 
       x = 'Time') +
  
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
    plot.title = element_text(size = 45, hjust=0.5, vjust = 2, margin = margin(0, 0, 11, 0)),
    plot.margin = margin(10, 5, 5, 5))
