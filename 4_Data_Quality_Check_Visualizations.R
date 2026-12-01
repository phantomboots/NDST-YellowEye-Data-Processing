#=====================================================================================================
# Script Name: Data Quality Check Visualizations
# Script Function: Creates visual quality control plots for processed dive-transect data
#                  from Final_Exports directory. Generates track maps and profiles for
#                  depth, altitude, and
# Script Author: Jillian Dunic
# Script Date: Nov 24, 2025
# R Version: 4.5.0
#=====================================================================================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(sf)
library(patchwork)  # For combining plots
library(scales)     # For formatting axes
# remotes::install_github("pbs-assess/gfplot")
# 
# theme_set(gfplot::theme_pbs())

#########################################EDIT THESE VALUES##############################################

# Directory containing final exported CSVs
dat <- here::here("Nav", "Data_CSV")

# Directory for saving QC plots
qc_plots_dir <- here::here("Nav", "QC_Plots")
dir.create(qc_plots_dir, recursive = TRUE, showWarnings = FALSE)

# cruise_ID <- "PAC2025_037"

# Check cache
check_cache <- TRUE

#########################################READ IN DATA###################################################

# Get list of all CSV files
f <- list.files(dat, pattern = "\\.csv$", full.names = TRUE)

# Read all files into a list
all_data <- map(f, read_csv, show_col_types = FALSE)
all_data <- map(all_data, \(df) mutate(df, Transect_Name = as.character(Transect_Name)))
names(all_data) <- basename(f)

# # Combine all data into one data frame with file identifier
# combined_data <- bind_rows(all_data, .id = "file_name") |> as.data.frame()
# combined_data$dive_transect = sub('[.].*', '', combined_data$file_name)

print(paste("Loaded", length(f), "dive-transect files"))

# Set colours for plot
position_colours <- c(
  "Ship GPS" = "blue",
  "Beacon (Loess)" = "red",
  "Beacon (Interpolated)" = "orange",
  "Beacon (Smoothed)" = "darkgreen"
)

################################## TRACK PLOT ##################################

# Function to create track map for a single dive-transect
plot_track_map <- function(data, dive_transect) {

  # Create long format for different position types
  ndat = nrow(data)
  n <-ndat * 4
  tracks <- data.frame(
    dive_transect = rep(dive_transect, n),
    date_time = rep(data$date_time, 4),
    Altitude_m = rep(data$Altitude_m, 4),
    Depth_m = rep(data$Depth_m, 4),
    Speed_kts = rep(data$Speed_kts, 4),
    lat = c(data$Ship_Lat_interp,
            data$Beacon_Lat_loess,
            data$Beacon_Lat_interp,
            data$Beacon_Lat_smoothed),
    long = c(data$Ship_Long_interp,
            data$Beacon_Long_loess,
            data$Beacon_Long_interp,
            data$Beacon_Long_smoothed),
    track_type = c(rep("Ship GPS", ndat),
                   rep("Beacon (Loess)", ndat),
                   rep("Beacon (Interpolated)", ndat),
                   rep("Beacon (Smoothed)", ndat))
  )

  p <- ggplot(tracks, aes(x = long, y = lat, color = track_type)) +
    geom_path(linewidth = 0.8, alpha = 0.7) +
    geom_point(aes(shape = track_type), size = 0.5, alpha = 0.3) +
    scale_color_manual(values = position_colours,
                       guide = guide_legend(nrow = 1)) +
    labs(title = paste("Dive/Transect:", unique(tracks$dive_transect)),
         x = "Longitude", y = "Latitude",
         color = "Track Type", shape = "Track Type") +
    theme_bw() +
    theme(legend.position = "top",
          # legend.text = element_text(size = 8),
          # legend.title = element_text(size = 9),
          # legend.key.size = unit(0.4, "cm"),
          legend.box.spacing = unit(0, "cm"),
          legend.spacing.y = unit(0, "cm"),
          legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
          plot.margin = margin(t = 0, r = 5, b = 0, l = 5, unit = "pt"))

  return(p)
}


############################# PROFILES #########################################

plot_depth_profile <- function(data, title = NULL) {
  ggplot(data, aes(x = date_time, y = Depth_m)) +
    geom_line(color = "darkblue", linewidth = 0.5) +
    geom_point(size = 0.3, alpha = 0.5, color = "darkblue") +
    scale_y_reverse() +
    labs(title = title,
         x = "Time", y = "Depth (m)")
}

plot_altitude_profile <- function(data, title = NULL) {
  ggplot(data, aes(x = date_time, y = Altitude_m)) +
    geom_line(color = "brown", linewidth = 0.5) +
    geom_point(size = 0.3, alpha = 0.5, color = "brown") +
    labs(title = title,
         x = "Time", y = "Altitude (m)")
}

plot_speed_profile <- function(data, title = NULL) {
  ggplot(data, aes(x = date_time, y = Speed_kts)) +
    geom_line(color = "darkgreen", linewidth = 0.5) +
    geom_point(size = 0.3, alpha = 0.5, color = "darkgreen") +
    labs(title = title,
         x = "Time", y = "Speed (knots)")
}

######################### generate plots for each dive #########################

# loop through each dive-transect and create plots

check_cache <- TRUE
for (i in 1:length(all_data)) {
  data <- all_data[[i]]
  file_name <- names(all_data)[i]
  dive_transect <- gsub("\\.csv$", "", file_name)

  # define output file paths
  track_plot_path <- file.path(qc_plots_dir, paste0(dive_transect, "_track_map.png")) # optional not used right now; probably best to put in new dir
  summary_plot_path <- file.path(qc_plots_dir, paste0(dive_transect, "_summary.png"))

  # check if plots already exist
  if (!check_cache && file.exists(summary_plot_path) && file.exists(track_plot_path)) {
    print(paste("skipping", dive_transect, "- plots already exist (set `check_cache = TRUE` to overwrite)"))
    next
  }

  message("processing: ", dive_transect)

  # create individual plots
  p_track <- plot_track_map(data, dive_transect) + coord_equal()
  p_depth <- plot_depth_profile(data)
  p_altitude <- plot_altitude_profile(data)
  p_speed <- plot_speed_profile(data)

  # save standalone track map
  # ggsave(track_plot_path, p_track, width = 8, height = 8, dpi = 150)

  # combined summary plot (5 panels: track map on top, then 4 time series)
  p_summary <- p_track / (p_depth) / (p_speed + p_altitude) +
    plot_layout(heights = c(2, 1, 1))
  ggsave(summary_plot_path, p_summary, width = 7, height = 10)

}
