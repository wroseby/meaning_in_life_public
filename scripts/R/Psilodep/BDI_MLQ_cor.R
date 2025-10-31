# SCRIPT TO CALCULATE AND PLOT CORRELATION BETWEEN MLQ AND BDI CHANGES #

# Load packages
library(dplyr)
library(Hmisc)
library(ggplot2)
library(scales)

# Merge BDI and MLQ changes
BDI_MLQ = merge(MLQ_change, BDI_change, by=c('ID', 'condition'))

# Calculate correlations
rcorr(as.matrix(select(BDI_MLQ[BDI_MLQ$condition == 'Psilocybin',], 3,4,5)))
rcorr(as.matrix(select(BDI_MLQ[BDI_MLQ$condition == 'Escitalopram',], 3,4,5)))

# Function to perform fisher z comparison
fisher_z_test = function(r1, r2, n1, n2) {
  z1 = 0.5 * log((1 + r1) / (1 - r1))
  z2 = 0.5 * log((1 + r2) / (1 - r2))
  se_diff = sqrt(1 / (n1 - 3) + 1 / (n2 - 3))
  z_diff = (z1 - z2) / se_diff
  p_value = 2 * (1 - pnorm(abs(z_diff)))
  list(z_value = z_diff, p_value = p_value)
}
# Perform z test with two correlation coefficients
fisher_z_test(-0.63, -0.37, 28, 28)

# Scatterplot of MLQ-P change vs BDI change, psilocybin group
ggplot(data = BDI_MLQ[BDI_MLQ$condition == 'Psilocybin',], aes(x = MLQ_p_change, y = BDI_change))+
  geom_point(size = 7, shape = 21, stroke = 1.1) +
  geom_smooth(method  =  'lm', color = 'red', linewidth  =  1.1)+
  annotate('text', x = 0.4, y = 3, label = expression(r==-'.64'), size = 15, hjust  =  0)+
  annotate('text', x = 0.4, y = -1, label = expression(P<'.001'), size = 15, hjust  =  0)+
  
  scale_y_continuous(limits = c(-40,10), expand = expansion(add = c(0, 0)), oob = squish)+
  scale_x_continuous(breaks = c(-10, 0, 10, 20, 30))+
  coord_cartesian(clip  =  'off')+
  
  labs(title = 'Psilodep Trial', 
       y = expression('ΔBDI'['BL-6w, psilocybin']), 
       x = expression('ΔMLQ-P'['BL-6w, psilocybin'])) +
  theme_classic() +
  theme(
    legend.position = "none", 
    text = element_text(size = 45), 
    axis.text = element_text(size = 45, color='black'), 
    axis.title = element_text(size = 45), 
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.ticks = element_line(size = 1.1, colour = 'black'),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust = 0.5, vjust = 2, size = 45),
    plot.margin = margin(10, 5, 5, 5))

# escitalopram group
ggplot(data = BDI_MLQ[BDI_MLQ$condition == 'Escitalopram',], aes(x = MLQ_p_change, y = BDI_change))+
  geom_point(size = 7, shape = 21, stroke = 1.1) +
  geom_smooth(method  =  'lm', color = 'red', linewidth  =  1.1)+
  annotate('text', x = -11, y = -19, label = expression(r==-'.37'), size = 15, hjust  =  0)+
  annotate('text', x = -11, y = -23, label = expression(P<'.051'), size = 15, hjust  =  0)+
  
  scale_y_continuous(limits = c(-40,10), expand = expansion(add = c(0, 0)), oob = squish)+
  scale_x_continuous(breaks = c(-10, 0, 10, 20, 30))+
  coord_cartesian(clip  =  'off')+
  
  labs(title = 'Psilodep Trial', 
       y = expression('ΔBDI'['BL-6w, escitalopram']), 
       x = expression('ΔMLQ-P'['BL-6w, escitalopram'])) +
  theme_classic() +
  theme(
    legend.position = "none", 
    text = element_text(size = 45), 
    axis.text = element_text(size = 45, color='black'), 
    axis.title = element_text(size = 45), 
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.ticks = element_line(size = 1.1, colour = 'black'),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust = 0.5, vjust = 2, size = 45),
    plot.margin = margin(10, 5, 5, 5))

