# SCRIPT TO CALCULATE AND PLOT CORRELATIONS BETWEEN ACUTE MEASURES AND MLQ CHANGES #

# Load packages
library(plyr)
library(dplyr)
library(RColorBrewer)
library(matlab)
library(Hmisc)
library(corrplot)
library(ggplot2)
library(scales)

# use commented code edit corrplot() function, so it does not overlap coefficients and stars
# trace(corrplot, edit=TRUE)
# copy and paste code from .txt file

# Bind together MLQ changes and acute measures
acute_MLQ = Reduce(function(x, y) merge(x, y, by = c('ID')), 
                      list(MLQ_change, EBI, EDI, MEQ))

# Generate pearson correlation matrix (removing ID column)
acute_corplot <- rcorr(as.matrix(acute_MLQ_cor[-1]), type=c('pearson'))

# Set colours for corrplot
col = c(colorRampPalette(c("darkblue", "grey95"))(100), colorRampPalette(c("grey95", "red"))(100))

# Create corplot with significance stars
pplot = corrplot(acute_corplot$r, method = 'color', type='full', col=col, addCoef.col = 'black', order = "original", 
                tl.cex = 2, cl.cex = 2, number.cex = 2, tl.pos = 'lt', tl.col = "transparent", tl.srt = 45, cl.align.text = 'l',
                cl.offset = 0.65, cl.pos = 'none', p.mat = acute_corplot$P, pch.cex = 2, sig.level = c(.001, .01, .05), insig = "label_sig")

# Scatterplot for MEQ vs MLQ change at 4 weeks
ggplot(data = acute_MLQ_cor, aes(x = MLQ_p_change1, y = MEQ_total))+
  geom_point(size=7, shape=21, stroke=1.1) +
  geom_smooth(method = 'lm', color='red', linewidth = 1.1)+
  annotate('text', x=19, y=50, label=expression(r=='.26'), size = 15, hjust = 0)+
  annotate('text', x=19, y=39, label=expression(P<'.001'), size = 15, hjust = 0)+
  
  scale_y_continuous(limits=c(0,150), expand=expansion(add=c(0,0)), oob=squish)+
  scale_x_continuous(breaks = c(-10, 0, 10, 20, 30))+
  coord_cartesian(clip = 'off')+
  
  labs(title = 'Ceremony Study', 
       y = expression('Total MEQ'), 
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
    plot.margin = margin(10, 5, 11, 5))
