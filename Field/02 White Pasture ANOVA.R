# White Pasture Field Experiment data ANOVA
# Dec 2, 2026
# Sophie Wieland
getwd()
library(tidyverse)
setwd("C:/Users/Sophie.Wieland/Documents/KSU/Masters Thesis/Field White Pasture Experiment")

Demography <- read.csv("CleanedDogwoodDemography.csv")

# First, create a larger control group
Demography <- Demography %>%
  mutate(
    GroupedTreatment = case_when(
      Treatment %in% c("Control", "Fire", "ClipLate") ~ "Control",
      Treatment == "ClipEarly" ~ "ClipEarly",
      Treatment == "Goats" ~ "Goats")
  )
  
# Exclude data points directly after late clip treatment
SummerDemography <- Demography %>%
  filter(Date < "2026-10-08") %>%
  filter_out(##Deadplants)

GrowthAOV <- aov(Area ~ GroupedTreatment,
               data = SummerDemography)

summary(GrowthAOV)

# This is significant, but how does date tie into this??

TukeyHSD(GrowthAOV)
# control sig higher than clipearly
# control sig higher than goats
# goats and clipearly are not sig different

# Repeating with just the Oct 6 data
FallDemography <- Demography %>%
  filter(Date == "2026-10-06")

FallAOV <- aov(Area ~ GroupedTreatment,
                 data = FallDemography)
summary(FallAOV)
TukeyHSD(FallAOV)
# significant, but not the same as above! coding mistake from before
# control sig higher than clipearly
# control is not significantly higher than goats
# goats and clipearly are not significantly different

# Treatment is significant, so calculate the mean and variance in aerial extent for each treatment
ControlMean <- FallDemography %>%
  filter(GroupedTreatment == "Control") %>%
  summarise(
    ControlMean = mean(Area)
  )
ClipEarlyMean <- FallDemography %>%
  filter(GroupedTreatment == "ClipEarly") %>%
  summarise(
    ClipEarlyMean = mean(Area)
  )
GoatsMean <- FallDemography %>%
  filter(GroupedTreatment == "Goats") %>%
  summarise(
    GoatsMean = mean(Area)
  )
ControlVar <- FallDemography %>%
  filter(GroupedTreatment == "Control") %>%
  summarise(
    ControlVar = var(Area)
  )
ClipEarlyVar <- FallDemography %>%
  filter(GroupedTreatment == "ClipEarly") %>%
  summarise(
    ClipEarlyVar = var(Area)
  )
GoatsVar <- FallDemography %>%
  filter(GroupedTreatment == "Goats") %>%
  summarise(
    GoatsVar = var(Area)
  )

# output table ANOVA - mean of survival, growth