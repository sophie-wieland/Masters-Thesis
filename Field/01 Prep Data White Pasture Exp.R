# Prepare White Pasture Field Experiment data
# Nov 4, 2026
# Sophie Wieland
getwd()
library(tidyverse)
setwd("C:/Users/Sophie.Wieland/Documents/KSU/Masters Thesis/Field White Pasture Experiment")

AtInstallation <- read.csv("Dogwood_Demography_At_Installation.csv")
June8 <- read.csv("Dogwood_Demography_June_8_2026.csv")
July3 <- read.csv("Dogwood_Demography_July_3_2026.csv")
July16 <- read.csv("Dogwood_Demography_July_16_2026.csv")
PostGoat <- read.csv("Dogwood_Demography_Post_Goat_Clip.csv")
Aug6 <- read.csv("Dogwood_Demography_August_6_2026.csv")
Sept8 <- read.csv("Dogwood_Demography_September_8_2026.csv")
Oct6 <- read.csv("Dogwood_Demography_Oct_6_2026.csv")
PostClip <- read.csv("Dogwood_Demography_Post_Late_Clip.csv")
Nov7 <- read.csv("Dogwood_Demography_Nov_7_2026.csv")
Nov7$Date <- "November 7, 2026"

# Fixing one extra empty column
June8 <- June8[,-10]

# Combining data
Data <- bind_rows(AtInstallation, June8, July3, July16, PostGoat, Aug6, Sept8, Oct6, PostClip, Nov7)

# Convert the date column to the date class
Data$Date <- as.Date(Data$Date, format = "%B %d, %Y")

# Add column for whether or not they were alive
# Ignore how manual some of this is, my notes column is satanic
Data <- Data %>%
  mutate(
    Live = case_when(
      Height == 0 & Width == 0 ~ 0,
      Notes %in% c("dead", "gone", "dead stumpy stem") ~ 0,
      Height > 0 & Width > 0 & Notes == "" ~ 1,
      Height > 0 & Width > 0 & str_detect(Notes, "nsect|baby|pic|width|bush|bend|ecumbent|adult|wild|browse damage|horizon|plant still alive") ~ 1,
      Height > 0 & Width > 0 & Notes %in% c("browsed, branching", "branching, browsed", "branched, browsed", "browsed and branching", "browsed, branched") ~ 1,
      Height > 0 & Width > 0 & Notes %in% c("branching", "Branching", "browsed", "browsing", "branching, browsing", "Branching ", "browsed damage") ~ 1,
      Height > 0 & Width > 0 & Notes %in% c("two main stems", "some chewed leaves", "Very Branched ", "Signicant Branching ") ~ 1,
      Height > 0 & Width > 0 & Notes %in% c("has grown new leaves, branching", "trampled and branching", 
                                            "trampled, branching", "plant trampled", "trampled plant", 
                                            "branching, trampled", "trampled, browsed", "barely new leaves", 
                                            "new leaves", "trampled, new leaves") ~ 1,
      Height > 0 & Width > 0 & Notes %in% c("Damage", "Some branching ", "some damage ", "partially recumbant",
                                            "browsing, pot has hoofmark", "stepped on", "partially trampled", 
                                            "plant and pot trampled", "branching, trampled pot", "pot trampled, branching",
                                            "pot and plant trampled", "branching, pot trampled",
                                            "browsed, pot trampled", "one leaf but not dead",
                                            "branching, milkweed growing right next to it", "soil is damp",
                                            "photo taken", "branching point underground",
                                            "photo taken, branching", "pot trampled, plant deep",
                                            "plant trampled, branching", "branching, red spots on leaves",
                                            "still a milkweed directly next door, branching",
                                            "defoliated, a few leaves left in axial", "defoliated, about 1/2 a leaf left",
                                            "photo taken, defoliated", "plant trampled, not browsed",
                                            "about 1/2 defoliated, and very trampled", "defoliated, photo taken",
                                            "defoliated, 1/2 a leaf left on plant",
                                            "more damage from trampling than browsing", "significant trampling, no browsing",
                                            "maybe slightly trampled, otherwise uninjured",
                                            "top browsed, leaves remain lower on stem, trampled",
                                            "defoliated, one leaf remaining") ~ 1,
      Height > 0 & Width > 0 & Notes %in% c("trampled", "very branched", "very branched (3)", "very tiny", "pot trampled", "has grown new leaves", "defoliated") ~ 1,
      str_detect(Notes, "truggling|likely dead|already be dead") ~ 2,
      Notes %in% c("potentially dead", "stem snapped", "maybe not alive", "droopy", 
                   "sheared", "Snapped off ", "some leaves browning") ~ 2
    )
  )
# I made the executive decision here to ignore trampling (i.e. assume the plant was alive, unless another note suggested otherwise)

# Look at which plants still need to be scored as dead or alive
Check <- Data %>%
  filter(is.na(Live))

# Check plants that were on the cusp, to see if they died by the next survey
# I.e. Rescore plants assigned Live == 2


# Add a column for treatment
Data <- Data %>%
  mutate(
    Treatment = case_when(
      Plot %in% c(6, 10, 5) ~ "ClipLate",
      Plot %in% c(9, 2, 13) ~ "Control",
      Plot %in% c(12, 15, 11) ~ "Goats",
      Plot %in% c(8, 1, 14) ~ "Fire",
      Plot %in% c(4, 3, 7) ~ "ClipEarly"
    )
  )

# Convert width to area (measured in cm, I divided it to be in m2)
Data$Area <- ((pi*(Data$Width^2))/4)/10000

ggplot(Data, aes(x = Date, y = Height))+
  geom_point(data = subset(Data, Height == 0), color = "red")+
  geom_line(aes(group = ID))+
  facet_wrap(~Treatment)+
  geom_vline(xintercept = as.numeric(as.Date("2026-07-19")))

ggplot(Data, aes(x = Date, y = Width))+
  geom_point(data = subset(Data, Width == 0), color = "red")+
  geom_line(aes(group = ID))+
  facet_wrap(~Treatment)+
  geom_vline(xintercept = as.numeric(as.Date("2026-07-19")))

write.csv(Data, "CleanedDogwoodDemography.csv")