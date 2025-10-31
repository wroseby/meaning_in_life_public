# SCRIPT TO CALCULATE AND PLOT CORRELATIONS BETWEEN ACUTE MEASURES AND MLQ CHANGES #

# Load packages
library(dplyr)
library(Hmisc)
library(corrplot)
library(ggplot2)
library(scales)

# use below code to edit corrplot function, so it does not overlap coefficients and stars
# trace(corrplot, edit=TRUE)
# copy code from .txt file

# Combine MLQ changes and acute measures
acute_MLQ = Reduce(function(x, y) merge(x, y, by = c('ID', 'condition')), 
       list(MLQ_change, EBI, EDI, MEQ))

# Filter for psilocybin group
acute_MLQ = acute_MLQ[acute_MLQ$condition == 'Psilocybin',]
# Remove ID and condition columns
acute_MLQ = acute_MLQ[,-c(1,2)]

# Get correlation matrix
acute_corr = rcorr(as.matrix(acute_MLQ), type=c('pearson'))

# Get colours for corrplot
col = c(colorRampPalette(c("darkblue", "grey95"))(100), colorRampPalette(c("grey95", "red"))(100))

# Generate corrplot
corrplot(acute_corplot$r, method = 'color', type='full', col=col, addCoef.col = 'black', order = "original", 
                tl.cex = 2, cl.cex = 2, number.cex = 2, tl.pos = 'lt', tl.col = "transparent", tl.srt = 45, cl.align.text = 'l',
                cl.offset = 0.65, cl.pos = 'none', p.mat = acute_corplot$P, pch.cex = 2, sig.level = c(.001, .01, .05), insig = "label_sig")


# MEQ vs MLQ change scatterplot
ggplot(data = acute_MLQ, aes(x = MLQ_p_change, y = MEQ_total))+
  geom_point(size = 7, shape = 21, stroke = 1.1) +
  geom_smooth(method = 'lm', color = 'red', linewidth = 1.1)+
  annotate('text', x = 14, y = 54, label = expression(r=='.33'), size = 15, hjust = 0)+
  annotate('text', x = 14, y = 43, label = expression(P=='.087'), size = 15, hjust = 0)+
  
  scale_y_continuous(limits=c(0,150), expand=expansion(add=c(0,0)), oob=squish)+
  scale_x_continuous(breaks = c(-10, 0, 10, 20, 30))+
  coord_cartesian(clip = 'off')+
  
  labs(title = 'Psilodep Trial', 
       y = expression('Total MEQ'['psilocybin']), 
       x = expression('ΔMLQ-P'['BL-6w, psilocybin'])) +
  theme_classic() +
  theme(
    legend.position = "none", 
    text = element_text(size = 45), 
    axis.text.x = element_text(size = 45, color='black'), 
    axis.text.y = element_blank(), 
    axis.title.x = element_text(size = 45), 
    axis.title.y = element_blank(),
    axis.line = element_line(colour = "black", size = 1.1, linetype = "solid"), 
    axis.line.y = element_blank(),
    axis.ticks = element_line(size = 1.1, colour = 'black'),
    axis.ticks.y = element_blank(),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust = 0.5, vjust = 2, size = 45),
    plot.margin = margin(10, 5, 5, 120))

