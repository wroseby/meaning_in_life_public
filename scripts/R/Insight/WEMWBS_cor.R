# SCRIPT TO CALCULATE AND PLOT CORRELATION BETWEEN MLQ AND WEMWBS SCORE CHANGES #

# Load packages
library(plyr)
library(dplyr)
library(Hmisc)
library(ggplot2)

# Calculate score changes
# Note that order of ID is the same in each subset so we can directly subtract
MLQ_change = data.frame(
  ID = unique(MLQ$ID),
  condition = rep(c('1 mg', '25 mg'), each = 28),
  MLQ_p_change = c(MLQ[MLQ$time == '2 weeks' & MLQ$condition ==  '1 mg',]$presence -  MLQ[MLQ$time == 'Baseline' & MLQ$condition ==  '1 mg',]$presence,
                       MLQ[MLQ$time == '2 weeks' & MLQ$condition ==  '25 mg',]$presence -  MLQ[MLQ$time == 'Baseline' & MLQ$condition ==  '25 mg',]$presence),
  MLQ_s_change = c(MLQ[MLQ$time == '2 weeks' & MLQ$condition ==  '1 mg',]$search -  MLQ[MLQ$time == 'Baseline' & MLQ$condition ==  '1 mg',]$search,
                       MLQ[MLQ$time == '2 weeks' & MLQ$condition ==  '25 mg',]$search -  MLQ[MLQ$time == 'Baseline' & MLQ$condition ==  '25 mg',]$search)
)

WEMWBS_change = data.frame(
  ID = unique(WEMWBS$ID),
  condition = rep(c('1 mg', '25 mg'), each = 28),
  WEMWBS_change = c(WEMWBS[WEMWBS$time == '2 weeks' & WEMWBS$condition ==  '1 mg',]$WB -  WEMWBS[WEMWBS$time == 'Baseline' & WEMWBS$condition ==  '1 mg',]$WB,
                    WEMWBS[WEMWBS$time == '2 weeks' & WEMWBS$condition ==  '25 mg',]$WB -  WEMWBS[WEMWBS$time == 'Baseline' & WEMWBS$condition ==  '25 mg',]$WB)
)

# Merge data
MLQ_WEMWBS_cor = merge(WEMWBS_change, MLQ_change)

# Generate correlation matrices
rcorr(as.matrix(MLQ_WEMWBS_cor[MLQ_WEMWBS_cor$condition == '1 mg',-c(1,2)])) 
rcorr(as.matrix(MLQ_WEMWBS_cor[MLQ_WEMWBS_cor$condition == '25 mg',-c(1,2)]))

# Scatterplot of WEMWBS vs MLQ change - 25mg
ggplot(data = MLQ_WEMWBS_cor[MLQ_WEMWBS_cor$condition == '25 mg',], aes(x = MLQ_p_change, y = WEMWBS_change)) +
  geom_point(size = 7, shape = 21, stroke = 1.1) +
  geom_smooth(method = 'lm', color='red', linewidth = 1.1)+
  annotate('text', x=-5.2, y=30, label=expression(r=='.50'), size=15, hjust = 0)+
  annotate('text', x=-5.2, y=24, label=expression(P=='.012'), size=15, hjust = 0)+
  
  scale_x_continuous(breaks = c(-5, 0, 5, 10, 15))+
  scale_y_continuous(limits = c(-25, 37), breaks = c(-20, 0, 20, 40))+
  coord_cartesian(clip = 'off')+
  
  labs(title = 'Insight Study', 
       y = expression('ΔWEMWBS'['BL-2w, 25 mg']), 
       x = expression('ΔMLQ-P'['BL-2w, 25 mg'])) +
  theme_classic() +
  theme(
    legend.position = "none", 
    text = element_text(size = 45), 
    axis.text = element_text(size = 45, color = 'black'), 
    axis.title = element_text(size = 45), 
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.ticks = element_line(size = 1.1, color = 'black'),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust = 0.5, vjust = 2, size = 45),
    plot.margin = margin(10, 5, 5, 5))

# 1mg
ggplot(data = MLQ_WEMWBS_cor[MLQ_WEMWBS_cor$condition == '1 mg',], aes(x = MLQ_p_change, y = WEMWBS_change)) +
  geom_point(size = 7, shape = 21, stroke = 1.1) +
  geom_smooth(method = 'lm', color='red', linewidth = 1.1)+
  annotate('text', x=-6.8, y=30, label=expression(r=='.33'), size=15, hjust = 0)+
  annotate('text', x=-6.8, y=24, label=expression(P=='.104'), size=15, hjust = 0)+
  
  scale_x_continuous(breaks = c(-5, 0, 5, 10, 15))+
  scale_y_continuous(limits = c(-25, 37), breaks = c(-20, 0, 20, 40))+
  coord_cartesian(clip = 'off')+
  
  labs(title = 'Insight Study', 
       y = expression('ΔWEMWBS'['BL-2w, 1 mg']), 
       x = expression('ΔMLQ-P'['BL-2w, 1 mg'])) +
  theme_classic() +
  theme(
    legend.position = "none", 
    text = element_text(size = 45), 
    axis.text = element_text(size = 45, color= 'black'), 
    axis.title = element_text(size = 45), 
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.ticks = element_line(size = 1.1, color = 'black'),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust = 0.5, vjust = 2, size = 45),
    plot.margin = margin(10, 5, 5, 5))

