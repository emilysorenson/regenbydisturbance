## Disturbance breakdown Fire ##
## YOSE 2023 Data (LOC Lab) ##
# Data sources from Landscapes-of-Change-Lab Github #
# Author: Emily Sorenson 
# Date: 03/08/2026

setwd("~/Desktop/Manuscript/")
##############################################################
# Load libraries 
library(here)
library(librarian)
library(ggplot2)
library(stringr)
library(patchwork)
library(dplyr)
library(vegan)
library(tidyverse)
library(ggalluvial)
##############################################################

# Read in each dataset from CSV files
assoc_list <- read.csv("/Users/emily/Desktop/Manuscript/Data/assoc_list.csv")
climatedata <- read.csv("/Users/emily/Desktop/Manuscript/Data/climatedata.csv")
fire_severity <- read.csv("/Users/emily/Desktop/Manuscript/Data/fire_severity.csv")
PILA_combined_data <- read.csv("/Users/emily/Desktop/Manuscript/Data/PILA_combined_data.csv")
pila_list <- read.csv("/Users/emily/Desktop/Manuscript/Data/pila_list.csv")


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%#
#DROPPING CERTAIN ROWS
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%#
# Drop rows where plotID column has NA values
PILA_combined_data <- PILA_combined_data[!is.na(PILA_combined_data$plotID), ]

# Drop specific row for plotNum 48 treeNum 11
PILA_combined_data <- PILA_combined_data %>%
  filter(!(plotID == 48 & treeNum == 11))

#### work with new pilaWPBRclean
# Define the plots to exclude because they only have dead PILA or no PILA?
#plots_to_exclude <- c(7, 8, 25)

# Create a new dataframe excluding the specified plots
#pilaWPBRclean <- pilaWPBR %>%
# filter(!plotNum %in% plots_to_exclude)


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%#
#ALIVE STATUS using pila_list (from Michelle)
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%#

#add new column to pila_list dataframe called "alive_status"
PILA_combined_data <- PILA_combined_data %>%
  mutate(alive_status = ifelse(percentLive == 0, "Dead", "Alive"))

#create new dataframe called 'pila_counts'
pila_counts <- PILA_combined_data %>%
  group_by(alive_status) %>%
  summarize(count = n())

# There are 1730 pila trees (+3 NAs)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%#
#ALIVE STATUS using assoc_list & assoc_list cleaning (from Michelle)
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%#

#add new column to pila_list dataframe called "alive_status"
assoc_list <- assoc_list %>%
  mutate(alive_status = ifelse(percentLive == 0, "Dead", "Alive"))

#create new dataframe called 'assoc_counts'
assoc_counts <- assoc_list %>%
  group_by(alive_status) %>%
  summarize(count = n())

# There are 3310 assoc trees (+1 NA)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%#
#Cleaning assoc & pila_list to be Dout < 50, adding latin names (from thesis)
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%#

assoc_list_clean <- assoc_list %>%
  filter(
    !is.na(species),
    !species %in% c("unknown", "UNK", "Unknown", "UNKNOWN", "Unk", "unk", "charcoal", "Charcol"),
    percentLive != 0
  )

# For PILA

# Filter PILA trees between 0 and 50 meters
pila_within_50 <- PILA_combined_data %>%
  mutate(
    dOut_m = as.numeric(dOut_m),
    dSideL_m = as.numeric(dSideL_m),
    dSideR_m = as.numeric(dSideR_m)
  ) %>%
  filter(dOut_m > 0 & dOut_m <= 50) %>%
  filter(
    (dSideL_m >= -30 | is.na(dSideL_m)) &
      (dSideR_m <= 30  | is.na(dSideR_m))
  )

# Create cleaned PILA dataset with pitch tube presence indicator
pila_clean <- pila_within_50 %>%
  mutate(
    has_pitchTubes = ifelse(!is.na(pitchTubes) & pitchTubes != "N", 1, 0)
  ) %>%
  select(plotID, treeNum, species, dOut_m, DBH_cm, height_m, has_pitchTubes, activeBranchCanker,
         activeBoleCanker, inactiveBranchCanker, inactiveBoleCanker)

# For assoc trees (no pitch tube data, so all 0s)
assoc_list_clean <- assoc_list_clean %>%
  select(plotID, treeNum, species, dOut_m, DBH_cm, height_m) %>%
  mutate(has_pitchTubes = 0, activeBranchCanker = NA,
         activeBoleCanker = NA, inactiveBranchCanker = NA, inactiveBoleCanker = NA)

# Combine both datasets
forestcomp <- bind_rows(assoc_list_clean, pila_clean)

# Adding latin names for each species
forestcomp <- forestcomp%>%
  mutate(latin_name = recode(species,
                             ABCO = "Abies concolor",
                             ABMA = "Abies magnifica",
                             ACMA = "Acer macrophyllum",
                             CADE = "Calocedrus decurrens",
                             CONU = "Cornus nuttallii",
                             JUOC = "Juniperus occidentalis",
                             PICO = "Pinus contorta",
                             PIJE = "Pinus jeffreyi",
                             PILA = "Pinus lambertiana",
                             PIPO = "Pinus ponderosa",
                             PSME = "Pseudotsuga menziesii", 
                             PYGE = "Pinus jeffreyi",## Ask jenny
                             QUCH = "Quercus chrysolepis",
                             QUKE = "Quercus kelloggii",
                             QUWI = "Quercus wislizeni",
                             SALIX = "Salix spp.",
                             UMCA = "Umbellularia californica",
                             Abies_sp = "Abies species"
  ))

forestcomp <- forestcomp %>%
  left_join(fire_severity %>% select(plotID, Fire_Severity_plotAverge), by = "plotID")

##Begin trying alluvial##

alluvial_data <- forestcomp %>%
  mutate(
    Fire_Condition = case_when(
      Fire_Severity_plotAverge %in% c("0", "1") ~ "Control",
      Fire_Severity_plotAverge == "3" ~ "High Severity",
      TRUE ~ NA_character_
    ),
    Stage = case_when(
      DBH_cm >= 10                      ~ "Adult",
      DBH_cm < 10 & height_m <= 1.37   ~ "Seedling",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Fire_Condition), !is.na(Stage), !is.na(latin_name)) %>%
  group_by(Fire_Condition, latin_name, Stage) %>%
  summarize(count = n(), .groups = "drop") %>%
  mutate(Stage = factor(Stage, levels = c("Adult", "Seedling")))

##Proportion plot##
alluvial_data %>% select(Fire_Condition, latin_name, count, Stage)
library(tidyr)

# Create interpolated sigmoid curves between Control and High Severity
seedling_prop <- alluvial_data %>%
  filter(Stage == "Seedling") %>%
  group_by(Fire_Condition) %>%
  mutate(proportion = count / sum(count)) %>%
  ungroup()

# Pivot wide so each species has a value for each condition
seedling_wide <- seedling_prop %>%
  select(Fire_Condition, latin_name, proportion) %>%
  pivot_wider(names_from = Fire_Condition, values_from = proportion, values_fill = 0)


seedling_wide <- seedling_wide %>%
  rename(High_Severity = `High Severity`)

seedling_wide_filtered <- seedling_wide %>%
  mutate(
    Control = Control / sum(Control),
    High_Severity = High_Severity / sum(High_Severity)
  )
