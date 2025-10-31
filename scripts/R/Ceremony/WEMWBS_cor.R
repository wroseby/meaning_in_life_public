# SCRIPT TO CALCULATE AND PLOT CORRELATIONS BETWEEN MLQ CHANGES AND WEMWBS CHANGES #

# Load packages
library(dplyr)
library(Hmisc)
library(ggplot2)
library(scales)

# Merge the data
MLQ_WEMWBS_cor = merge(WEMWBS_change, MLQ_change, by='ID')
# Generate correlation matrix
rcorr(as.matrix(MLQ_WEMWBS_cor[-1]))

# Scatterplot of baseline to 4 weeks change
ggplot(data = MLQ_WEMWBS_cor, aes(x=MLQ_p_change1, y=WEMWBS_change1)) +
  geom_point(size=7, shape=21, stroke=1.1) +
  geom_smooth(color='red', method = 'lm', linewidth = 1.1)+
  annotate('text', x=-12, y=30, label=expression(r=='.61'), size=15, hjust = 0)+
  annotate('text', x=-12, y=24, label=expression(P<'.001'), size=15, hjust = 0)+
  
  scale_y_continuous(limits = c(-25, 37), breaks = c(-20, 0, 20, 40))+
  
  labs(title = 'Ceremony Study', 
       y = expression('ΔWEMWBS'['BL-4w']), 
       x = expression('ΔMLQ-P'['BL-4w'])) +
  theme_classic() +
  theme(
    legend.position = "none", 
    text = element_text(size = 45), 
    axis.text.x = element_text(size = 45, color='black'), 
    axis.text.y = element_text(size = 45, color='black'), 
    axis.title.x = element_text(size = 45), 
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.ticks = element_line(size = 1.1, colour = 'black'),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust = 0.5, vjust = 2, size = 45),
    plot.margin = margin(10, 5, 5, 5))

# baseline to 6 months
ggplot(data = MLQ_WEMWBS_cor, aes(x = MLQ_p_change2, y = WEMWBS_change2)) +
  geom_point(size=7, shape=21, stroke=1.1) +
  geom_smooth(color='red', method = 'lm', linewidth = 1.1)+
  annotate('text', x=-7.5, y=30.5, label=expression(r=='.57'), size=15, hjust = 0)+
  annotate('text', x=-7.5, y=24.5, label=expression(P<'.001'), size=15, hjust = 0)+
  
  scale_y_continuous(limits = c(-25, 37), breaks = c(-20, 0, 20, 40))+
  
  labs(title = 'Ceremony Study', 
       y = expression('ΔWEMWBS'['BL-6m']), 
       x = expression('ΔMLQ-P'['BL-6m'])) +
  theme_classic() +
  theme(
    legend.position = "none", 
    text = element_text(size = 45), 
    axis.text.x = element_text(size = 45, color='black'), 
    axis.text.y = element_text(size = 45, color='black'), 
    axis.title.x = element_text(size = 45), 
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.ticks = element_line(size = 1.1, colour = 'black'),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust = 0.5, vjust = 2, size = 45),
    plot.margin = margin(10, 5, 5, 5))

