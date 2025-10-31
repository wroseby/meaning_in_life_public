# SCRIPT TO CALCULATE AND PLOT CORRELATIONS BETWEEN ACUTE MEASURES AND MLQ CHANGE #

# Load packages
library(dplyr)
library(Hmisc)
library(ggplot2)
library(scales)
library(matlab)
library(corrplot)

# use commented code to edit corrplot function, so it does not overlap coefficients and stars
# trace(corrplot, edit=TRUE)
# copy code from .txt file

# Merge acute measures with MLQ
acute = acute[,-10] # remove CEQ column
acute_MLQ = merge(na.omit(MLQ_change), acute) 
# Filter for 25 mg condition only
acute_MLQ = filter(acute_MLQ, condition == '25 mg')[,-c(1,2)] 
colnames(acute_MLQ) = c('MLQ_p_change', 'MLQ_s_change', 'EBI', 'EDI', 
                            'MEQ_myst', 'MEQ_positive', 'MEQ_timespace', 'MEQ_ineff', 'MEQ_total')

# Generate correlation matrix
acute_corplot = rcorr(as.matrix(acute_MLQ), type = 'pearson')

# Get colours for correlation matrix
col = c(colorRampPalette(c("darkblue", "grey95"))(100), colorRampPalette(c("grey95", "red"))(100))

# Plot corrplot
corrplot(acute_corplot$r, method = 'color', type='full', col=col, addCoef.col = 'black', order = "original", 
                tl.cex = 2, cl.cex = 2, number.cex = 2, tl.pos = 'lt', tl.col = "transparent", tl.srt = 45, cl.align.text = 'l',
                cl.offset = 0.65, cl.pos = 'none', p.mat = acute_corplot$P, pch.cex = 2, sig.level = c(.001, .01, .05), insig = "label_sig")

# MEQ vs MLQ change scatterplot
ggplot(data = acute_MLQ, aes(x = MLQ_p_change, y = MEQ_total))+
  geom_point(size = 7, shape = 21, stroke = 1.1) +
  geom_smooth(method = 'lm', color='red', linewidth = 1.1)+
  annotate('text', x = 8, y = 50, label = expression(r==-'.29'), size = 15, hjust = 0)+
  annotate('text', x = 8, y = 39, label = expression(P=='.163'), size = 15, hjust = 0)+
  
  scale_y_continuous(limits = c(0,150), expand=expansion(add = c(0, 0)), oob = squish)+
  scale_x_continuous(breaks = c(-5, 0, 5, 10, 15))+
  coord_cartesian(clip = 'off')+
  
  labs(title = 'Insight Study', 
       y = expression('Total MEQ'['psilocybin']), , 
       x = expression('ΔMLQ-P'['BL-2w, 25 mg']))  +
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
    axis.ticks = element_line(size = 1.1, color = 'black'),
    axis.ticks.y = element_blank(),
    axis.ticks.length = unit(3, 'mm'),
    plot.title = element_text(hjust = 0.5, vjust = 2, size = 45),
    plot.margin = margin(10, 5, 5, 120))

