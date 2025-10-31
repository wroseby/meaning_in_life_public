# SCRIPT TO LOAD AND WRANGLE DATA #

# Load packages
library(dplyr)

# MLQ
MLQ = read.csv('MLQ.csv') # read data
# Need to convert to long form with MLQ-P and MLQ-S columns and a time column
MLQ_long = data.frame(rbind(as.matrix(select(MLQ, 1:3)),
             as.matrix(select(MLQ, 1,4,5)), 
             as.matrix(select(MLQ,1,6,7))))
colnames(MLQ_long) = c('ID', 'presence', 'search') # rename columns
MLQ_long$time = c(rep('Baseline', nrow(MLQ_long)/3), 
                  rep('4 weeks', nrow(MLQ_long)/3), 
                  rep('6 months', nrow(MLQ_long)/3)) # add in the time points
MLQ_long$time = factor(MLQ_long$time, ordered=TRUE, levels=c('Baseline', '4 weeks', '6 months')) # factorise time points
MLQ_long$presence = as.numeric(MLQ_long$presence) # convert scores to numeric
MLQ_long$search = as.numeric(MLQ_long$search) # convert scores to numeric

# MLQ changes
# need to get changes in MLQ-P and MLQ-S from baseline to 4 weeks (change 1) and baseline to 6 months (change 2)
MLQ_change = data.frame(
  ID = MLQ$ID,
  MLQ_p_change1 = MLQ$MLQ_ep_presence - MLQ$MLQ_bl_presence,
  MLQ_p_change2 = MLQ$MLQ_fu_presence - MLQ$MLQ_bl_presence,
  MLQ_s_change1 = MLQ$MLQ_ep_search - MLQ$MLQ_bl_search,
  MLQ_s_change2 = MLQ$MLQ_fu_search - MLQ$MLQ_bl_search
)

# WEMWBS
WEMWBS = read.csv('WEMWBS.csv')
# Convert to long form
WEMWBS_long = data.frame(rbind(as.matrix(select(WEMWBS, 1,4)), #shape data into long form
                           as.matrix(select(WEMWBS, 1,5)), 
                           as.matrix(select(WEMWBS,1,6)),
                           as.matrix(select(WEMWBS,1,7))))
colnames(WEMWBS_long) = c('ID', 'WB')
WEMWBS_long$time = c(rep('Baseline', nrow(WEMWBS_long)/4), #re-add time points
                 rep('2 weeks', nrow(WEMWBS_long)/4), 
                 rep('4 weeks', nrow(WEMWBS_long)/4), 
                 rep('6 months', nrow(WEMWBS_long)/4)) 
WEMWBS_long$time = factor(WEMWBS_long$time, ordered=TRUE, 
                          levels=c('Baseline', '2 weeks', '4 weeks', '6 months')) #factor time points
WEMWBS_long$WB = as.numeric(WEMWBS_long$WB)

# WEMWBS changes
# need to get changes in WEMWBS from baseline to 4 weeks (change 1) and baseline to 6 months (change 2)
WEMWBS_change = data.frame(
  ID = WEMWBS$ID,
  WEMWBS_change1 = WEMWBS$WB3 - WEMWBS$WB1,
  WEMWBS_change2 = WEMWBS$WB4 - WEMWBS$WB1
)

# Acute measures - we want maximum values from 3 possible ceremony experiences
# MEQ
MEQ = read.csv('MEQ_Subscales.csv')
MEQ$MEQ_mystical = apply(select(MEQ, 2,7, 12), 1, max, na.rm=T) # get max value for each subscale
MEQ$MEQ_positive = apply(select(MEQ, 3,8, 13), 1, max, na.rm=T)
MEQ$MEQ_timespace = apply(select(MEQ, 4,9, 14), 1, max, na.rm=T)
MEQ$MEQ_ineff = apply(select(MEQ, 5,10, 15), 1, max, na.rm=T)
MEQ[MEQ == -Inf] = NA # convert -inf into NA
MEQ = select(MEQ, 1,17:20) # select columns of interest
MEQ$MEQ_total = rowSums(MEQ[,2:5]) # also get total score by summing
# EDI
EDI = read.csv('EDI_D.csv')
EDI$EDI = apply(EDI[2:4], 1, max, na.rm=T)
EDI$EDI[EDI$EDI == -Inf] = NA 
EDI = select(EDI, 1,5)
# EBI
EBI = read.csv('EBI.csv')
EBI$EBI = apply(EBI[2:4], 1, max, na.rm=T)
EBI$EBI[EBI$EBI == -Inf] = NA
EBI = select(EBI, 1,5)
# CEQ
CEQ = read.csv('CEQ_Total.csv')
CEQ$CEQ = apply(CEQ[,2:4], MARGIN=1, FUN=max, na.rm=T)
CEQ$CEQ[CEQ$CEQ == -Inf] = NA
CEQ = select(CEQ, 1,5)
