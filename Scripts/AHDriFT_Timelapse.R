# ################################################################################
# Title: AHDriFT Timlapse calculatiobs 
# Wildlife Insights Data Processing workflow, Script _ of _
# Author: Will Harrod
# Date Created: 2026-11-29
################################################################################

################################################################################
# 1) Prep ######################################################################
################################################################################

# Add packages
library(tidyverse)
library(fs)
library(gridExtra)
library(ggpubr)

# Clear environments
rm(list = ls())

# Set Working Directory
wd <- "/home/will/NCSU/R_Code/Timbermill_Wildlife_Insights/Data"

# Directory for figures
fig_dir <- "/home/will/NCSU/Figures"

# View file names
basename(dir_ls(wd))

# Add the data
ahdrift_dat_raw <- read_csv(path(wd, "ahdrift_data_cleaned.csv"))
# View
glimpse(ahdrift_dat_raw)

# Filling based on settings 
settings_pal <- c(
  "Motion Capture and 5-Minute Time-Lapse" = "#FFC917",
  "5-Minute Time-Lapse" = "#FFC917",
  "Motion Capture" = "steelblue4"
)

# 1.2) Preliminary cleaning ----------------------------------------------------

# Find the latest 1-minute time-lapse date 
final_tl_date <- ahdrift_dat_raw |> 
  filter(Settings == "TL1M") |> 
  arrange(Date) |> 
  slice_tail(n = 1) |> 
  select(Plot.ID, Date) |> 
  pull(Date)
final_tl1m_date

# Clean the data 
ahdrift_dat <- ahdrift_dat_raw |> 
  mutate(Plot.Type = str_sub(Plot.ID, start = 1, end = 2)) |> 
  mutate(Plot.Type.Name = case_when(
    Plot.Type == "IF" ~ "Interior Forest",
    Plot.Type == "RE" ~ "Reference Edge",
    Plot.Type == "TE" ~ "Turbine Edge",
    Plot.Type == "TO" ~ "Turbine Opening" 
    )) |> 
  # OPTIONAL: Remove the 1 minute time-lapse detections as well as all deployments before
  # We fully switched to 5-minute time-lapse
  filter(
    Date > ymd(final_tl1m_date)) |>
  mutate(Settings.Name = case_when(
    Settings == "TL5M" ~ "5-Minute Time-Lapse",
    Settings == "MC1S" ~ "Motion Capture",
    TRUE ~ Settings
  ))

# View
glimpse(ahdrift_dat)

# How many species?
ahdrift_dat |> distinct(Common.Name) |> arrange(Common.Name) |> print(n = Inf)
ahdrift_dat |> count(Common.Name, Settings.Name) |> print(n = Inf)

# How many detections?
ahdrift_dat |> filter(Common.Name != "No Detections") |> nrow()

# How many days?
ahdrift_dat |> 
  filter(Settings == "MC1S") |>
  distinct(Plot.ID, Date, Huts.Active) |> 
  mutate(total.hut.nights = sum(Huts.Active)) |>
  distinct(total.hut.nights)

################################################################################
# 2) Comparison of species by settings ########################################
################################################################################

# Calculate effort
ahdrift_efft <-  ahdrift_dat |>
  distinct(Plot.ID, Settings.Name, Date) |> 
  count(Settings.Name) |> 
  rename(Effort = n)
# View
glimpse(ahdrift_efft)

# Cutoff for common vs rare species
rare_thresh <- 0.6

# Prep the data 
ahdrift_dat_efft <- ahdrift_dat |> 
  count(Common.Name, Settings.Name) |> 
  rename(Count = n) |> 
  distinct() |> 
  left_join(ahdrift_efft,  by = c("Settings.Name")) |> 
  mutate(Effort.Count = 100 * Count / Effort) |> 
  filter(Common.Name != "No Detections") |> 
  mutate(Common.Name = fct_reorder(Common.Name, Effort.Count, .fun = sum)) |> 
  group_by(Common.Name) |> 
  mutate(Total.Effort.Count = sum(Effort.Count)) |> 
  ungroup() |> 
  mutate(Relative.Abundance = case_when(Total.Effort.Count >= rare_thresh ~ "Common", TRUE ~ "Rare"))


# View
glimpse(ahdrift_dat_efft)
ahdrift_dat_efft |> select(Common.Name, Settings.Name, Count) |> print(n = Inf)

# Make the common species plot
ahdrift_tl_efft_fig_common <- ahdrift_dat_efft |> 
  filter(Relative.Abundance == "Common") |> 
  ggplot(aes(x = Common.Name, y = Effort.Count, color = Settings.Name, fill = Settings.Name)) +
  geom_col() +
  coord_flip() + 
  scale_color_manual(values = settings_pal) +
  scale_fill_manual(values = settings_pal) +
  scale_y_continuous() +
  theme_classic() +
  labs(
    x = "",
    y = "Detections per 100 Trap Nights"
    ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold"),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    legend.position = "none",          
    legend.box = "horizontal"            
  ) 
# Make the rare species plot
ahdrift_tl_efft_fig_rare <- ahdrift_dat_efft |> 
  filter(Relative.Abundance == "Rare") |> 
  ggplot(aes(x = Common.Name, y = Effort.Count, color = Settings.Name, fill = Settings.Name)) +
  geom_col() +
  coord_flip() + 
  scale_color_manual(values = settings_pal) +
  scale_fill_manual(values = settings_pal) +
  scale_y_continuous() +
  theme_classic() +
  labs(
    x = "",
    y = "Detections per 100 Trap Nights"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold"),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    legend.position = "none",          
    legend.box = "horizontal"            
  ) 

# View the plots
# ahdrift_tl_efft_fig_common
# ahdrift_tl_efft_fig_rare

# Make one for the legend 
legend_fig <- ahdrift_dat_efft |> 
  mutate(Settings.Name = factor(Settings.Name, levels = c("Motion Capture", "5-Minute Time-Lapse"))) |> 
  ggplot(aes(x = Common.Name, y = Effort.Count, color = Settings.Name, fill = Settings.Name)) +
  geom_col() +
  coord_flip() + 
  scale_color_manual(values = settings_pal) +
  scale_fill_manual(values = settings_pal) +
  scale_y_continuous() +
  theme_classic() +
  labs(
    x = "",
    y = "Number of Detections per 100 Trap Nights"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold"),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    legend.position = "bottom",          
    legend.box = "horizontal",
    legend.key.spacing.x = unit(1, "cm")
  ) 

# extract the legend
legend <- ggpubr::get_legend(legend_fig)

# Combine the plots
ahdrift_tl_efft_fig <- grid.arrange(
  grobs = list(ahdrift_tl_efft_fig_common, ahdrift_tl_efft_fig_rare, legend),
  layout_matrix = rbind(
    c(1, 2),
    c(3, 3)
  ),
  heights = c(10, 1)
  )


# Save the plot as a png
ggsave(plot = ahdrift_tl_efft_fig,
       path(fig_dir, "ahdrift_timelapse_effort_fig.png"),
       width = 300,
       height = 175,
       units = "mm",
       dpi = 300,
       bg = "white"
       )

################################################################################
# 3) Naive Species richness by plot and settings ###############################
################################################################################


# Prep the time-lapse data 
ahdrift_dat_richess_tl <- ahdrift_dat |> 
  filter(Common.Name != "No Detections") |> 
  distinct(Common.Name, Plot.ID) |> 
  count(Common.Name, name = "n.Plots") |> 
  mutate(Settings.Name = "Motion Capture and 5-Minute Time-Lapse")
glimpse(ahdrift_dat_richess_tl)

# Prep the motion capture data 
ahdrift_dat_richess_mc <- ahdrift_dat |> 
  filter(Common.Name != "No Detections") |> 
  filter(Settings.Name == "Motion Capture") |> 
  distinct(Common.Name, Plot.ID, Settings.Name) |> 
  count(Common.Name, Settings.Name, name = "n.Plots")
glimpse(ahdrift_dat_richess_mc)  

# Find the species that were missed by motion capture
tl_only_sp <- ahdrift_dat_richess_tl |> 
  filter(!Common.Name %in% ahdrift_dat_richess_mc$Common.Name) |> 
  # Add an arbutuarily low number of detections
  mutate(
    n.Plots = 0.01,
    Settings.Name = "Motion Capture"
         )
# View
tl_only_sp

# Combine 
ahdrift_dat_richess <- ahdrift_dat_richess_tl |> 
  bind_rows(ahdrift_dat_richess_mc) |> 
  bind_rows(tl_only_sp) |> 
  mutate(Common.Name = fct_reorder(Common.Name, n.Plots, .fun = max)) |>
  arrange(Common.Name)
glimpse(ahdrift_dat_richess)

# View
glimpse(ahdrift_dat_richess)
ahdrift_dat_richess |> print(n = Inf)

# Make the figure
ahdrift_tl_rich_fig <- ahdrift_dat_richess |> 
  ggplot(aes(x = Common.Name, y = n.Plots, fill = Settings.Name)) +
  geom_col(
    col = "gray20",
    lwd = 0.2,
    position = position_dodge(width = 0.75),
    width = 0.75
  ) +
  coord_flip() + 
  # scale_color_manual(values = settings_pal) +
  scale_fill_manual(values = settings_pal) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  theme_classic() +
  labs(
    x = "",
    y = "Number of Arrays with With at Least One Detection"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold"),
    legend.title = element_blank(),
    legend.text = element_text(size = 12),
    legend.position = "bottom",          
    legend.box = "horizontal"            
  ) 

# View the figure
ahdrift_tl_rich_fig

# Save the plot as a png
ggsave(
  plot = ahdrift_tl_rich_fig,
  path(fig_dir, "ahdrift_timelapse_richness_fig.png"),
  width = 250,
  height = 250,
  units = "mm",
  dpi = 300,
  bg = "white"
)

