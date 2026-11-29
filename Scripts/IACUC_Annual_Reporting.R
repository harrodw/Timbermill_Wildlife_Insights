# ################################################################################
# Script Title: IACUC Annual Reporting 
# Acript Author: Will Harrod
# Date Created: 2026-10-24

# IACUC Submission #: 26-139-02
# Protocol Title: Response by herpetofauna and small mammals to wind turbine construction
# PI Name: Christopher E Moorman
################################################################################

################################################################################
# 1) Prep ######################################################################
################################################################################

# Add packages
library(tidyverse)
library(fs)

# Clear environments
rm(list = ls())

# Set Working Directory
wd <- "/home/will/NCSU/R_Code/Timbermill_Wildlife_Insights/Data"

# View file names
basename(dir_ls(wd))

# Add the data
ahdrift_dat <- read_csv(path(wd, "ahdrift_data_cleaned.csv"))
# View
glimpse(ahdrift_dat)


################################################################################
# 2) Counts by Clade ###########################################################
################################################################################

# View all taxa observed 
ahdrift_dat |> 
  arrange(Class, Common.Name) |> 
  count(Common.Name, Class) |> 
  print(n = Inf)

# Just the names
ahdrift_dat |> 
  arrange(Common.Name) |> 
  distinct(Class, Common.Name) |> 
  pull(Common.Name)

# List of clades
shrews <- c("North American Least Shrew", "Southeastern Shrew", "Southern Short-tailed Shrew")
frogs <- c("Eastern Narrowmouth Toad", "Southern Leopard Frog", "Southern Toad", "Tree Frog Species",
           "Cope's Gray Treefrog", "Squirrel Treefrog") 
snakes <- c("Timber Rattlesnake", "Plain-bellied Watersnake", "Eastern Racer", "Common Kingsnake", 
            "Northern Cottonmouth", "Eastern Rat Snake", "ring-necked snake", "DeKay's Brownsnake",
            "Eastern Ribbon Snake", "Rough Earthsnake", "Worm Snake")
salamanders <- c("Salamander species")
mice <- c("Eastern Harvest Mouse", "Hispid Cotton Rat", "House Mouse", "Marsh Rice Rat",
          "Golden Mouse", "Peromyscus Species", "Woodland Vole")
other_mammals <-  c("Eastern Cottontail", "Long-tailed Weasel", "Marsh Rabbit", "Northern Raccoon", 
                    "Virginia Opossum", "Eastern Mole", "Eastern Gray Squirrel")
lizards <- c("Little Brown Skink", "Plestiodon Species", "Broadhead Skink")
turtles <- c("Common Box Turtle")
ignore <- c("Human-Camera Trapper", "Human", "No Detections", "Mud Snake")

# Group by clade and record counts
summarized_ahdrift_dat <- ahdrift_dat |> 
  filter(!Common.Name %in% ignore) |> 
  mutate(Common.Name = case_when(Common.Name == "American Toad" ~ "Southern Toad", TRUE ~ Common.Name)) |> 
  # nrow()
  mutate(
    IACUC.Clade = case_when(
      Common.Name %in% shrews ~ "Shrew",
      Common.Name %in% frogs ~ "Frog",
      Common.Name %in% snakes ~ "Snake",
      Common.Name %in% salamanders ~ "Salamander",
      Common.Name %in% mice ~ "Mouse",
      Common.Name %in% other_mammals ~ "Other Mammals",
      Common.Name %in% lizards ~ "Lizard",
      Common.Name %in% turtles ~ "Turtle",
      TRUE ~ "Other"
    )) 

# Anything missing?
summarized_ahdrift_dat |> 
  filter(IACUC.Clade == "Other") |> 
  select(Common.Name, IACUC.Clade) |> 
  distinct() |> 
  print(n = Inf)

# filter(IACUC.Clade == "Other") # Comment out after checking for missing species
summarized_ahdrift_dat |> count(IACUC.Clade)

# Counts of total species by clade
summarized_ahdrift_dat |> 
  distinct(Common.Name, Class) |> 
  count(Class)

# Directory to write species files to
sp_dir <-  "/home/will/Downloads/AHDriFT_Photo_Folders"

# Write one folder per species
photos_paths <- summarized_ahdrift_dat |> 
  distinct(Common.Name) |> 
  mutate(
    Common.Name = str_replace_all(Common.Name, " ", "_"),
    Common.Name = str_replace_all(Common.Name, "'", "_"),
    Common.Name = str_replace_all(Common.Name, "-", "_"),
    path = path(sp_dir, Common.Name)
         ) |> 
  pull(path)
photos_paths
dir_create(photos_paths)





