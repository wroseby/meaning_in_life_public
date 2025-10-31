# SCRIPT TO EXAMINE DEMOGRAPHICS #

# Load data
demographics = read.csv('Insight Demographics Updated_HD.csv')
demographics = na.omit(demographics)

# age
min(demographics$Age) # 28
max(demographics$Age) # 59
median(demographics$Age) # 39
mean(demographics$Age)  # 40.6
sd(demographics$Age) # 8.65

# gender
nrow(demographics[demographics$Gender == 'F',]) # 12
nrow(demographics[demographics$Gender == 'M',]) # 16

#education
nrow(demographics[demographics$Education == 'None' | demographics$Education == 'High School Diploma',]) # 3
100 - (3 / 28 * 100) # 89.3 % have college or higher
