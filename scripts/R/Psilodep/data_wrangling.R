# SCRIPT TO LOAD AND WRANGLE DATA #

library(dplyr)
library(reshape2)

# MLQ
MLQ = read.csv('Psilodep_MLQ.csv') # read data
MLQ$Time[MLQ$Time == '1'] = 'Baseline' # refactor time
MLQ$Time[MLQ$Time == '43'] = '6 weeks'
colnames(MLQ) = c('ID', 'condition', 'presence', 'search', 'time')
MLQ$presence = as.numeric(MLQ$presence) # set variable classes
MLQ$search = as.numeric(MLQ$search)
MLQ$time = factor(MLQ$time, levels = c('Baseline', '6 weeks'))
MLQ$condition= factor(MLQ$condition, levels = c('Escitalopram', 'Psilocybin'))
# changes in MLQ scores from baseline to 6 weeks
MLQ_change = data.frame(
  ID = unique(MLQ$ID),
  condition = MLQ$condition[1:(nrow(MLQ)/2)],
  MLQ_p_change = MLQ[MLQ$time == '6 weeks',]$presence - MLQ[MLQ$time == 'Baseline',]$presence,
  MLQ_s_change = MLQ[MLQ$time == '6 weeks',]$search - MLQ[MLQ$time == 'Baseline',]$search
)


# BDI
BDI = read.csv('BDI.csv')
BDI = select(BDI, 1,2,4,5)
levels(BDI$Condition) = c('Escitalopram', 'Psilocybin')
BDI[BDI$Condition == 'E',]$Condition = 'Escitalopram'
BDI[BDI$Condition == 'P',]$Condition = 'Psilocybin'
BDI_long = melt(BDI, id.vars = c('Patient.N', 'Condition'))
levels(BDI_long$variable) = c('Baseline', '6 weeks')
colnames(BDI_long) = c('ID', 'condition', 'time', 'BDI')
colnames(BDI) = c('ID', 'Condition', 'BDI1', 'BDI2')
# changes in BDI scores
BDI_change = data.frame(
  ID = BDI$ID,
  condition = BDI$Condition,
  BDI_change = BDI$BDI2 - BDI$BDI1
)

# Acute experience measures - maximum value
# EBI
EBI = read.csv('Psilodep_EBI_Max.csv')
EBI$Condition = factor(EBI$Condition,  levels = c('Escitalopram', 'Psilocybin'))
colnames(EBI) = c('ID', 'condition', 'EBI')
# EDI
EDI = read.csv('Psilodep_EDI_Max.csv')
EDI$Condition = factor(EDI$Condition,  levels = c('Escitalopram', 'Psilocybin'))
colnames(EDI) = c('ID', 'condition', 'EDI')
# MEQ
MEQ = read.csv('Psilodep_MEQ_Max.csv')
MEQ$Condition = factor(MEQ$Condition,  levels = c('Escitalopram', 'Psilocybin'))
colnames(MEQ) = c('ID', 'condition', 'MEQ_myst', 'MEQ_positive', 'MEQ_timespace', 'MEQ_ineff', 'MEQ_total')
