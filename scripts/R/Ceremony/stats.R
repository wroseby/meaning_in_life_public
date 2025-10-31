# SCRIPT TO DO STATISTICAL TESTING OF MLQ SCORES#

# Load packages
library(psych)
library(ggplot2)
library(nlme)
library(emmeans)
library(dplyr)

# Create function to perform model diagnostics
model_diag = function(model){
  plots = list()
  plots[['residuals vs fitted']] = plot(model)
  plot(density(model[['residuals']]), main='Residuals')
  plots[['residual distribution']] = recordPlot()
  plot(density(model[["coefficients"]][["random"]][["ID"]]), main='Random effects coefficients')
  plots[['rand coefs distribution']] = recordPlot()
  plots[['Q-Q']] = qqnorm(model)
  return(plots)
}

# Cohen's d for empirical data
# baseline vs 4 weeks
cohen.d(subset(MLQ_long, time != '6 months')[-1], 'time') 
# baseline vs 6 months
cohen.d(subset(MLQ_long, time != '4 weeks')[-1], 'time') 

# MLQ-P

# Examine score densities
ggplot(MLQ_long, aes(x = presence)) +
  geom_density(linewidth=1)+
  labs(x='MLQ Presence', y='Density')+
  facet_wrap(vars(time), ncol = 1)

# Set desired factor contrasts for model
contrasts(MLQ_long$time) = contr.treatment #add treatment contrasts for time, where baseline is reference

# Fit mixed linear model of MLQ presence predicted by time with random intercepts, no correlation structure
MLQ_p_lme = lme(presence ~ time, 
                 random = ~1|ID, 
                 correlation = NULL,
                 data = MLQ_long, 
                 na.action = 'na.omit')

# Model diagnostics
MLQ_p_lme_diag = model_diag(MLQ_p_lme)
# print each list element to check

# Model testing
anova.lme(MLQ_p_lme, type='marginal') # analysis of deviance
summary(MLQ_p_lme) # full model summary
intervals(MLQ_p_lme) # for 95% coefficient confidence intervals

# Model EMM contrasts
EMM = emmeans(MLQ_p_lme, pairwise ~ time, adjust = 'tukey') # store pairwise tukey tests
summary(EMM) # print summary of pairwise tukey tests
EMM_cont = as.data.frame(EMM$contrasts) # get contrasts
EMM_conf = confint(EMM) # get confidence intervals
EMM_conf = as.data.frame(EMM_conf$contrasts) # CI for contrasts only
EMM_size = eff_size(EMM$emmeans, # estimated means contrast effect size
                    sigma=sqrt(as.numeric(VarCorr(MLQ_p_lme)[1]) + as.numeric(VarCorr(MLQ_p_lme)[2])), # population SD estimate
                    edf = 842, # estimated degrees freedom
                    method='pairwise')
EMM_full = merge(EMM_cont, EMM_conf) # create full set of emm values
EMM_full = arrange(EMM_full, desc(contrast)) # order values
EMM_full$effect.size = arrange(as.data.frame(EMM_size), desc(contrast))$effect.size # add emm effect sizes in order
EMM_full # print
write.csv(EMM_full, file='stats_MLQ_p_emms.csv') # write to .csv

# MLQ-S

# Examine score densities
ggplot(MLQ_long, aes(x = search)) +
  geom_density(linewidth=1)+
  labs(x='MLQ Search', y='Density')+
  facet_wrap(vars(time), ncol = 1)


# Fit mixed linear model of MLQ search predicted by time with random intercepts, no correlation structure
MLQ_s_lme = lme(search ~ time, 
                random = ~1|ID, 
                correlation = NULL,
                data = MLQ_long, 
                na.action = 'na.omit')

# Model diagnostics
MLQ_s_lme_diag = model_diag(MLQ_s_lme)
# print each list element to check

# Model testing
anova.lme(MLQ_s_lme, type='marginal') # analysis of deviance
summary(MLQ_s_lme) # full model summary
intervals(MLQ_s_lme) # for 95% coefficient confidence intervals

# Model EMM contrasts
EMM = emmeans(MLQ_s_lme, pairwise ~ time, adjust = 'tukey') # store pairwise tukey tests
summary(EMM) # print summary of pairwise tukey tests
EMM_cont = as.data.frame(EMM$contrasts) # get contrasts
EMM_conf = confint(EMM) # get confidence intervals
EMM_conf = as.data.frame(EMM_conf$contrasts) # CI for contrasts only
EMM_size = eff_size(EMM$emmeans, # estimated means contrast effect size
                    sigma=sqrt(as.numeric(VarCorr(MLQ_s_lme)[1]) + as.numeric(VarCorr(MLQ_s_lme)[2])), # population SD estimate
                    edf = 842, # estimated degrees freedom
                    method='pairwise')
EMM_full = merge(EMM_cont, EMM_conf) # create full set of emm values
EMM_full = arrange(EMM_full, desc(contrast)) # order values
EMM_full$effect.size = arrange(as.data.frame(EMM_size), desc(contrast))$effect.size # add emm effect sizes in order
EMM_full # print
write.csv(EMM_full, file='stats_MLQ_s_emms.csv') # write to .csv
