# SCRIPT TO LOAD AND WRANGLE DATA #

# Load packages
library(dplyr)

# Set path to data
datapath = 'D:/Documents/Academia/projects/psychedelics/meaning_in_life/data/Insight/'

# MLQ
MLQ_placebo = read.csv(paste0(datapath,'MLQ_Placebo.csv')) # read data
MLQ_placebo = MLQ_placebo[-which(MLQ_placebo$Time == 30),] # remove 1 month follow up from placebo data
MLQ_treatment = read.csv(paste0(datapath,'MLQ_Treatment.csv'))
MLQ_treatment = MLQ_treatment[-which(MLQ_treatment$Time == 199),] # remove 6 month follow up from treatment data
MLQ = rbind (MLQ_placebo, MLQ_treatment)
MLQ$Time[MLQ$Time == '1'] = 'Baseline' # refactor time column
MLQ$Time[MLQ$Time == '16'] = '2 weeks'
MLQ$Time[MLQ$Time == '30'] = 'Baseline'
MLQ$Time[MLQ$Time == '45'] = '2 weeks'
MLQ$Condition = c(rep('1 mg', nrow(MLQ)/2), # add column for drug condition
                   rep('25 mg', nrow(MLQ)/2)) 
MLQ = MLQ[,-2] # remove MLQ total
colnames(MLQ) = c('ID', 'presence', 'search', 'time', 'condition')
MLQ$ID = factor(MLQ$ID, levels=unique(MLQ$ID)) # set variable classes
MLQ$presence = as.numeric(MLQ$presence)
MLQ$search = as.numeric(MLQ$search)
MLQ$time = factor(MLQ$time, levels = c('Baseline', '2 weeks'))
MLQ$condition = factor(MLQ$condition, levels = c('1 mg', '25 mg'))
# changes in MLQ scores from baseline to 2 weeks
# Calculate score changes
MLQ_change = MLQ %>% group_by(ID, condition) %>% summarise(
  ID = c(filter(., time == '2 weeks')$ID),
  condition = c(filter(., time == '2 weeks')$condition),
  MLQ_p_change = filter(., time == '2 weeks')$presence - filter(., time == 'Baseline')$presence,
  MLQ_s_change = filter(., time == '2 weeks')$search - filter(., time == 'Baseline')$search)



# WEMWBS
WEMWBS_placebo = read.csv(paste0(datapath,'WEMWBS_Placebo.csv')) # read data
WEMWBS_placebo = WEMWBS_placebo[-which(WEMWBS_placebo$Time == 30),] # remove 1 month follow up from placebo data
WEMWBS_treatment = read.csv(paste0(datapath,'WEMWBS_Treatment.csv'))
WEMWBS_treatment = WEMWBS_treatment[-which(WEMWBS_treatment$Time == 199),] # remove 6 month follow up from treatment data
WEMWBS = rbind (WEMWBS_placebo, WEMWBS_treatment)
WEMWBS$Time[WEMWBS$Time == '1'] = 'Baseline' # refactor time column
WEMWBS$Time[WEMWBS$Time == '16'] = '2 weeks'
WEMWBS$Time[WEMWBS$Time == '30'] = 'Baseline'
WEMWBS$Time[WEMWBS$Time == '45'] = '2 weeks'
WEMWBS$Condition = c(rep('1 mg', nrow(WEMWBS)/2), # add column for drug condition
                  rep('25 mg', nrow(WEMWBS)/2)) 
colnames(WEMWBS) = c('ID', 'WB', 'time', 'condition')
WEMWBS$ID = factor(WEMWBS$ID, levels=unique(WEMWBS$ID)) # set variable classes
WEMWBS$WB = as.numeric(WEMWBS$WB)
WEMWBS$time = factor(WEMWBS$time, levels = c('Baseline', '2 weeks'))
WEMWBS$condition = factor(WEMWBS$condition, levels = c('1 mg', '25 mg'))

# Acute measures
acute = read.csv(paste0(datapath,'acute_sum_WR.csv')) # read acute measures data

