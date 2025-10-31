# SCRIPT TO PLOT SCORES AS BARPLOTS #

# Load packages
library(dplyr)
library(ggplot2)
library(plotrix)
library(ggsignif)
library(scales)

# Summarise data by time point and condition with mean and SEM
MLQ_avg = MLQ %>% 
  group_by(time, condition) %>% 
  summarise(mean_p = mean(presence, na.rm = T),
            mean_s = mean(search, na.rm = T),
            SEM_p = std.error(presence, na.rm = T),
            SEM_s = std.error(search, na.rm = T),
            SD_p = sd(presence, na.rm = T),
            SD_s = sd(search, na.rm = T))

WEMWBS_avg = WEMWBS %>% 
  group_by(time, condition) %>% 
  summarise(mean1 = mean(na.omit(WB)), SEM = std.error(na.omit(WB)))


# MLQ-P
ggplot(data = MLQ_avg, aes(x = time, y = mean_p, fill = condition)) +
  geom_col(aes(x = time, y = mean_p, fill = condition), width = 0.6, linewidth = 1.1, color = 'black', position = position_dodge(width = 0.8)) +
  geom_text(aes(x = time, y = mean_p, label = round(unique(mean_p), 1)), size = 15, vjust = -1.1, position = position_dodge(width = 0.8))+
  geom_errorbar(aes(ymin = mean_p-SEM_p, ymax = mean_p+SEM_p), position = position_dodge(width = 0.8), width = 0.3, linewidth = 1.1) +
  geom_signif(annotation = c('.0037'), y_position = 29.1, xmin = 1.805, xmax = 2.195, tip_length = c(0, 0), textsize = 15, size = 1.1) +
  geom_signif(annotation = c('.0012'), y_position = 31.5, xmin = 1.195, xmax = 2.195, tip_length = c(0, 0), textsize = 15, size = 1.1) +
  geom_signif(annotation = c('.0134'), y_position = 34.1, xmin = 0.805, xmax = 2.195, tip_length = c(0, 0), textsize = 15, size = 1.1) +
  
  scale_y_continuous(breaks=c(5,10,15,20,25,30,35), expand = expansion(add=c(0,0)), limits = c(5, 35), oob = squish)+
  scale_fill_manual(values=c('#b8b8b8ff', '#e9433aff'))+
  coord_cartesian(ylim=c(5,35), clip = 'off') +
  
  labs(title='Insight Study', 
       y='MLQ-P', 
       x='Time', 
       fill='Condition') +
  theme_classic() +
  theme(
    legend.position = 'top',
    legend.margin = margin(5, 5, 25, 5),
    legend.background = element_rect(fill = "transparent"), 
    legend.key = element_rect(fill = "transparent"),
    legend.text = element_text(size = 45, margin = margin(r = 30, l = 5)),
    legend.title = element_blank(),
    text = element_text(size = 45), 
    axis.text.x = element_text(size = 45, color='black'), 
    axis.text.y=element_blank(), 
    axis.title.x=element_text(size = 45), 
    axis.title.y = element_blank(),
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.line.y = element_blank(),
    axis.ticks = element_line(size = 1.1, colour = 'black'),
    axis.ticks.y = element_blank(),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust=0.5, size = 45, vjust = 2, margin = margin(0, 0, 11, 0)),
    plot.margin = margin(10, 5, 5, 120))+
  guides(fill = guide_legend(nrow = 1, keywidth = 2)) 


# MLQ-S
ggplot(data = MLQ_avg, aes(x = time, y = mean_s, fill = condition)) +
  geom_bar(stat = 'identity', width = 0.6, linewidth = 1.1, color = 'black', position = position_dodge(width = 0.8)) +
  geom_text(aes(x = time, y = mean_s, label = format(round(unique(mean_s), 1), nsmall = 1)), size = 15, vjust = -1.1, position = position_dodge(width = 0.8))+
  geom_errorbar(aes(ymin = mean_s-SEM_s, ymax = mean_s+SEM_s), position = position_dodge(width = 0.8), width = 0.3, linewidth = 1.1) +
  
  scale_y_continuous(breaks = c(5,10,15,20,25,30,35), expand = expansion(add = c(0, 0)), limits = c(5, 35), oob = squish)+
  scale_fill_manual(values = c('#b8b8b8ff', '#e9433aff'))+
  coord_cartesian(ylim = c(5,35), clip = 'off') +
  
  labs(title='Insight Study', 
       y='MLQ-S', 
       x='Time', 
       fill='Condition') +
  theme_classic() +
  theme(
    legend.position = 'top',
    legend.margin = margin(5, 5, 25, 5),
    legend.background = element_rect(fill = "transparent"),
    legend.key = element_rect(fill = "transparent"),
    legend.text = element_text(size = 45, margin = margin(r = 30, l = 5)),
    legend.title = element_blank(),
    text = element_text(size = 45), 
    axis.text.x = element_text(size = 45, color='black'), 
    axis.text.y=element_blank(), 
    axis.title.x=element_text(size = 45), 
    axis.title.y = element_blank(),
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.line.y = element_blank(),
    axis.ticks = element_line(size = 1.1, colour = 'black'),
    axis.ticks.y = element_blank(),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust=0.5, size = 45, vjust = 2, margin = margin(0, 0, 11, 0)),
    plot.margin = margin(10, 5, 5, 120))+
  guides(fill = guide_legend(nrow = 1, keywidth = 2))

# WEMWBS
ggplot(data = WEMWBS_avg, aes(x = time, y = mean1, fill = condition)) +
  geom_bar(stat = 'identity', width = 0.6, linewidth = 1.1, color = 'black', position = position_dodge(width = 0.8)) +
  geom_text(aes(x = time, y = mean1, label = round(unique(mean1), 1)), size = 15, vjust = -1.1, position = position_dodge(width = 0.8))+
  geom_errorbar(aes(ymin = mean1-SEM, ymax = mean1+SEM), position = position_dodge(width = 0.8), width = 0.3, linewidth = 1.1) +
  
  scale_y_continuous( expand = expansion(add = c(0,0)))+
  scale_fill_manual(values = c('#b8b8b8ff', '#e9433aff'))+
  coord_cartesian(ylim = c(14,70)) +
  
  labs(title='Insight: WEMWBS',
       y='WEMWBS score', 
       x='Time', 
       fill='Condition') +
  theme_classic() +
  theme(
    legend.position = 'top',
    legend.margin = margin(5, 5, 25, 5),
    legend.background = element_rect(fill = "transparent"), 
    legend.key = element_rect(fill = "transparent"),
    legend.text = element_text(size = 45, margin = margin(r = 30, l = 5)),
    legend.title = element_blank(),
    text = element_text(size = 45), 
    axis.text.x = element_text(size = 45, color='black'), 
    axis.text.y=element_blank(), 
    axis.title.x=element_text(size = 45), 
    axis.title.y = element_blank(),
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.line.y = element_blank(),
    axis.ticks = element_line(size = 1.1, colour = 'black'),
    axis.ticks.y = element_blank(),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust=0.5, size = 45, vjust = 2, margin = margin(0, 0, 11, 0)),
    plot.margin = margin(10, 5, 5, 120))+
  guides(fill = guide_legend(nrow = 1, keywidth = 2))
