SuppressPackageStartupMessages({
  library(lme4)
  library(lmerTest)
  library(ggplot2)
  library(RMINC)
  library(dplyr)
  library(viridis)
  library(ggeffects)
  library(grid)
  library(tidyverse)
  library(MRIcrotome)
  library(magrittr)
  library(ggplot2)
  library(RMINC)
  library(lme4)
  library(plyr)
  library(splines)
  library(grid)
  library(tidyverse)
  library(MRIcrotome)
  library(magrittr)
  library(effects)
  library(lmerTest)
  
})
################################################################################
# Test differences between dosing groups

df <- read.csv(file = "data_with_weight_resids.csv", head = TRUE, sep = ",")

# set mouse as a factor
df$mouse = as.factor(df$mouse)

#set treatment as a factor
df$treatment = as.factor(df$treatment)



# set mom_ID as a factor
df$mom_ID = as.factor(df$mom_ID)

df$sex = as.factor(df$sex)
df$sex = relevel(df$sex, ref = "M")
#set male as default for comparison


df$treatment = relevel(df$treatment, ref = "NB")
#set saline as default for comparisons

#cluster set up
options(RMINC_BATCH_CONF = "/data/chamal/projects/annie/annie_doses/8_analysis/sge_resources.R")

#set mask (converted to minc)
mask = "/data/chamal/projects/annie/annie_doses/8_analysis/manual_mask_edited.mnc"

modelbed <- mincLmer(absjac ~ treatment:day + sex + weight_resid + (1|mouse) + (1|mom_ID) , df, mask = mask)
# make and display FDR results
quickfdr2 = mincFDR(mincLmerEstimateDF(modelbed))
quickfdr2

model = mincLmerEstimateDF(modelbed)
thresholds = attr(mincFDR(modelbed), "thresholds")
print(thresholds)

