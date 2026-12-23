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
                                            "defoliated, one leaf remaining", "trampled, not browsed",
                                            "defoliated, photo taken (no before photo taken)", "defoliated, few leaves left in axial",
                                            "defoliated, two leaves close to ground remaining", "most damage appears to be from trampling, not browsing",
                                            "not browsed, but quite trampled", "branching and trampled",
                                            "branching and browsed", "has grown new leaves, has about 4 stems peaking through soil",
                                            "new leaves barely coming in ", "has grown quite a few leaves",
                                            "has grown new leaves, and has old leaves", "has grown new leaves, pot/plant trampled",
                                            "has barely grown new, tiny leaves", "pot trampled, has grown new leaves",
                                            "has grown new leaves, and they're big leaves", "branching, browsed, has grown new leaves",
                                            "has grown new leaves, but small and very far down stem", "has grown new leaves, but small. trampled",
                                            "has grown new leaves, but very small", "has grown new leaves, trampled",
                                            "has grown new leaves, one small. trampled", "has grown new leaves, trampled, basically completely buried",
                                            "has grown new leaves, very widely branched", "has grown new leaves, pot torn up",
                                            "has grown new leaves, barely tiny leaves", "has grown new leaves, barely, cow pie nearly on top of it",
                                            "two distinct stems", "large cowpie", "browsed, very bent",
                                            "very smashed, bent, trampled", "pot (or potentially plant) trampled and broken",
                                            "browed, branching", "very trampled", "cattle nearby, half trampled",
                                            "half-smashed in ground", "main stem has no leaves, branching new stems",
                                            "main stem no leaves, branching", "small new leaves",
                                            "browsed, new leaves on upper stem", "branching, reddish/purple of mature plant",
                                            "red at the bottom", "red, branching", "in cow pie, branching",
                                            "partially bent/trampled, branching", "plant trampled into the ground",
                                            "branching. original stem has no leaves, new stem has leaves", "branching. multiple stems? if both stems are measured 15.5 wide",
                                            "branching, main stem broken", "second dogwood in pot?",
                                            "browsed, trampled, branching", "original stem dead, plant not dead",
                                            "browsed, trampled", "trampled, branching, browsed",
                                            "trampled, buried. what leaves could be found were plucked", "bent stem",
                                            "browsed, some new leaves", "some new leaves",
                                            "partially defoliated, not defoliated stem is growing rootes (not defoliated branch was buried during defoliating treatment)",
                                            "stem with no leaves was measured, presumably dogwood, though hard to id", "browsed?",
                                            "branching, main stem no leaves", "barely any leaves",
                                            "branching, no leaves on original stem", "browsing, branching",
                                            "new leaves (barely), branching, browsed", "branching, no leaves on original stem, new leaves on branched stem",
                                            "new leaves (barely), branching", "new leaves (barely)",
                                            "some leaves, browsed, branching", "new leaves sprouting from base",
                                            "single leaf, branching", "browsed, tiny new leaves") ~ 1,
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

# Score the remaining NAs as 2 to manually check
Data$Live[is.na(Data$Live)] <- 2

# Check plants that were on the cusp, to see if they died by the next survey
# I.e. Rescore plants assigned Live == 2
DiagnoseDeath <- Data %>%
  group_by(ID) %>%
  filter(any(Live == 2)) %>%
  arrange(ID, Date)

# Rules:
# If you are labeled 2, and dead in the next time step (0), you are labeled dead (0) in the initial time step in question
# If you are 2, and live in the next time step (1), you are labeled live (1)
# If you are 2, and questionable in the next time step (2), you are labeled live (1)
# If you are 2 in the last time step (Nov 7), we won't know for sure if you are alive until next spring, the 2 is retained
Data <- Data %>%
  group_by(ID) %>%
  arrange(Date, .by_group = TRUE) %>%
  mutate(
    next_live = lead(Live),
    Live = case_when(
      Live == 2 & next_live == 0 ~ 0,
      Live == 2 & next_live %in% c(1, 2) ~ 1,
      TRUE ~ Live
    )
  ) %>%
  select(-next_live)

# Problematic plants
# 75, 254, and 262 potentially dead in October, unknown in November - check in spring
# 81 long string of 'potentially dead' - used rule to say it was alive until 1 time step before the first known 0

# Lazarus plants:
# 59, 
# 92, (gone aboveground for a couple of timesteps, but clearly survived. Marked as 1 for those intermediate steps, still 2 for Nov, see if it's alive in spring)
# 136, 125, 135, 301, 331 (present in later timesteps, so marked 1 for dead intermediate step)
# Complex: 243: fixed to be live in June, dead from there on out
# 228, 176, 240 dead from the onset
Data <- Data %>%
  mutate(
    Live = case_when(
      ID == 92 & Date == "2026-08-06" ~ 1,
      ID == 92 & Date == "2026-09-08" ~ 1,
      ID == 136 & Date == "2026-08-06" ~ 1,
      ID == 243 & Date == "2026-06-08" ~ 1,
      ID == 243 & Date == "2026-07-16" ~ 0,
      ID == 228 & Date == "2026-06-02" ~ 0,
      ID == 176 & Date == "2026-07-16" ~ 0,
      ID == 125 & Date == "2026-08-06" ~ 1,
      ID == 135 & Date == "2026-08-06" ~ 1,
      ID == 301 & Date == "2026-09-08" ~ 1,
      ID == 331 & Date == "2026-09-08" ~ 1,
      ID == 240 & Date == "2026-06-08" ~ 0,
      TRUE ~ Live
    )
  )

# Additional check for Lazarus plants
test <- Data %>%
  mutate(
    next_live = lead(Live)
  ) %>%
  filter(
    Live == 0 & next_live == 1
  )
# Plants to fix: 9, 21, 183
# Suspicious: 27 (did numbers get flopped with some other plant?), 86

# Fill in the columns for browsing and branching (1s are filled in, just add 0s instead of NAs)
Data$Browsing[is.na(Data$Browsing)] <- 0
Data$Branching[is.na(Data$Branching)] <- 0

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