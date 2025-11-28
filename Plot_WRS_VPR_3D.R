# Plot_WRS_VPR_3D.R
# Blair Greenan
# Fisheries and Oceans Canada
# 28 Nov 2025
#
# This script creates 3D scatter plots of data collected during VPR Tow 8
# and the MVP over Ross Bank

# load the tidyverse and cmocean packages
library(tidyverse)
library(cmocean)
library(plot3D)

# Use readr package to load the Video Plankton Recorder Tow 8
vpr4_raw <- read_delim("vpr4.y12", delim = " ", col_names = c("timestep", "gmt", "date", "latitude", "longitude", "bottom_depth", "alt", "roll", "pitch", "flow", "fluorescence", "PAR", "turbidity", "salinity", "temperature", "vprdepth"), col_types = "dddddddddddddddd")

# Clean the vpr data that seems to have an issue with some random rows having 0.000 for all data values
vpr4 <- vpr4_raw[vpr4_raw$vprdepth != 0,]

# Convert gmt variable to three variables: hour, minute, decimal seconds
tmp1 <- vpr4$gmt
tmp2 <- trunc(tmp1/100)/100
time_hh <- as.integer(trunc(tmp2))
time_mm <- as.integer(round((tmp2 - trunc(tmp2))*100))
rm(tmp2)
tmp2 <- tmp1/100
time_ss <- (tmp2 - trunc(tmp2))*100
rm(tmp1)
rm(tmp2)

# Convert date variable to three variables: day, month, year
tmp1 <- vpr4$date
tmp2 <- trunc(tmp1/100)/100
date_dd <- as.integer(trunc(tmp2))
date_mm <- as.integer(round((tmp2 - trunc(tmp2))*100))
rm(tmp2)
tmp2 <- tmp1/100
date_yy <- as.integer(round((tmp2 - trunc(tmp2))*100))
rm(tmp1)
rm(tmp2)
# There seem to be some intermittent issues with the date (appears as -1) in the data file where the value is set to -1
# Using a smooth function (running median) to interpolate
date_dd <- as.integer(smooth(date_dd))
date_mm <- as.integer(smooth(date_mm))
date_yy <- as.integer(smooth(date_yy))
date_yy <- date_yy + 2000
# create Date-time variable
dt_time <- make_datetime(date_yy, date_mm, date_dd, time_hh, time_mm, time_ss)

# Now have to convert the latitude and longitude columns to a more useable format
tmp1 <- vpr4$latitude
lat_deg <- as.integer(trunc(tmp1/100))
lat_min <- ((tmp1/100) - trunc(tmp1/100))*100
# latitude in decimal degrees
lat_dec_deg <- lat_deg + (lat_min/60)
#if latitude is negative, then need to multiply minutes by -1
lat_deg_neg <- (lat_deg < 0)
lat_min[lat_deg_neg] <- (lat_min[lat_deg_neg] * -1)
rm(tmp1)
rm(lat_deg_neg)

tmp1 <- vpr4$longitude
lon_deg <- as.integer(trunc(tmp1/100))
lon_min <- ((tmp1/100) - trunc(tmp1/100))*100
# longitude in decimal degrees
lon_dec_deg <- lon_deg + (lon_min/60)
# convert negative longitude to positive by subtracting value from 360
lon_dec_deg_neg <- (lon_dec_deg < 0)
lon_dec_deg[lon_dec_deg_neg] = 360 + lon_dec_deg[lon_dec_deg_neg]
#if longitude is negative, then need to multiply minutes by -1
lon_deg_neg <- (lon_deg < 0)
lon_min[lon_deg_neg] <- (lon_min[lon_deg_neg] * -1)
rm(tmp1)
rm(lon_deg_neg)
rm(lon_dec_deg_neg)

# plot track VPR track
plot(lon_dec_deg, lat_dec_deg)

# Create a tibble with the VPR data
VPR_lat <- lat_dec_deg
VPR_lon <- lon_dec_deg
VPR_depth <- vpr4$vprdepth
VPR_temp <- vpr4$temperature
VPR_sal <- vpr4$salinity
VPR_chl <- vpr4$fluorescence
# Add the fluorometer calibation from Smith et al (2017)
VPR_chl <- 1.17 + (0.666*VPR_chl)
# VPR_obs <- vpr4$turbidity

# limit the data to the upper 100m
VPR_lat_100 <- VPR_lat[VPR_depth<100]
VPR_lon_100 <- VPR_lon[VPR_depth<100]
VPR_depth_100 <- VPR_depth[VPR_depth<100]
VPR_temp_100 <- VPR_temp[VPR_depth<100]
VPR_sal_100 <- VPR_sal[VPR_depth<100]
VPR_chl_100 <- VPR_chl[VPR_depth<100]


######## Load the Rdata file
load("C:/Science Projects/Ross Sea/Documents/Papers/Ross Bank/Figures/MVP/MVP.RData")

# Adjust the longitudes as they or 0 to 360
neg_lon <- which(MVP_tidy_tibble$lon<0)
MVP_tidy_tibble$lon[neg_lon] <- 360 + MVP_tidy_tibble$lon[neg_lon]

# Select Start and End time for plot
# Ross Sea Ice Shelf Survey
#Start_time <- as.POSIXct("2012-01-22", tz="UTC")
#End_time <- as.POSIXct("2012-01-25", tz="UTC")
# Ross Bank Survey
Start_time <- as.POSIXct("2012-01-12 00:00:00", tz="UTC")
End_time <- as.POSIXct("2012-01-15 00:00:00", tz="UTC")

# Get the index values for the range of times
MVP_survey_time <- which(MVP_tidy_tibble$daten>=Start_time & MVP_tidy_tibble$daten<=End_time)

MVP_lat <- MVP_tidy_tibble$lat[MVP_survey_time]
MVP_lon <- MVP_tidy_tibble$lon[MVP_survey_time]
MVP_depth <- MVP_tidy_tibble$pres[MVP_survey_time]
MVP_temp <- MVP_tidy_tibble$temp[MVP_survey_time]
MVP_sal <- MVP_tidy_tibble$sal[MVP_survey_time]
MVP_chl <- MVP_tidy_tibble$chl[MVP_survey_time]
# Add the MVP fluorometer calibration (see RossSea_Bottle_Chl_MVP_FL_calibration.R)
MVP_chl <- 0.51 + (0.42*MVP_chl)

# limit the data to the upper 100m
MVP_lat_100 <- MVP_lat[MVP_depth<100]
MVP_lon_100 <- MVP_lon[MVP_depth<100]
MVP_depth_100 <- MVP_depth[MVP_depth<100]
MVP_temp_100 <- MVP_temp[MVP_depth<100]
MVP_sal_100 <- MVP_sal[MVP_depth<100]
MVP_chl_100 <- MVP_chl[MVP_depth<100]


# Plot the lat & lon of the MVP casts
dev.new()
plot(MVP_lon,MVP_lat)

# Merge the data sets
VPR_MVP_lat <- c(VPR_lat_100, MVP_lat_100)
VPR_MVP_lon <- c(VPR_lon_100, MVP_lon_100)
VPR_MVP_depth <- c(VPR_depth_100, MVP_depth_100)
VPR_MVP_temp <- c(VPR_temp_100, MVP_temp_100)
VPR_MVP_sal <- c(VPR_sal_100, MVP_sal_100)
VPR_MVP_chl <- c(VPR_chl_100, MVP_chl_100)

# Temperature
pdf("VPR_MVP_Temperature_100.pdf")
scatter3D(VPR_MVP_lon, VPR_MVP_lat, -1*VPR_MVP_depth, colvar = VPR_MVP_temp,
          phi = 60, theta = 45, col = cmocean('thermal')(256), clim = c(-1.9, 2.9), pch = 19, cex = 0.4, cex.main = 2,
          cex.axis = 0.6, cex.lab = 0.6, xlab = "Longitude", ylab = "Latitude", zlab = "Depth (m)",
          clab = "Temperature", ticktype = "detailed")

dev.off()

# Salinity
pdf("VPR_MVP_Salinity_100.pdf")
scatter3D(VPR_MVP_lon, VPR_MVP_lat, -1*VPR_MVP_depth, colvar = VPR_MVP_sal,
          phi = 60, theta = 45, col = cmocean('haline')(256), clim = c(33.5, 34.5), pch = 19, cex = 0.4, cex.main = 2,
          cex.axis = 0.6, cex.lab = 0.6, xlab = "Longitude", ylab = "Latitude", zlab = "Depth (m)",
          clab = "Salinity", ticktype = "detailed")
dev.off()

# Fluorescence
pdf("VPR_MVP_Chla_100.pdf")
scatter3D(VPR_MVP_lon, VPR_MVP_lat, -1*VPR_MVP_depth, colvar = VPR_MVP_chl,
          phi = 60, theta = 45, col = cmocean('algae')(256), clim = c(0.5, 12), pch = 19, cex = 0.4, cex.main = 2,
          cex.axis = 0.6, cex.lab = 0.6, xlab = "Longitude", ylab = "Latitude", zlab = "Depth (m)",
          clab = "Chla", ticktype = "detailed")
dev.off()


pdf("MVP_Temperature_100.pdf")
scatter3D(MVP_lon_100, MVP_lat_100, -1*MVP_depth_100, colvar = MVP_temp_100,
phi = 60, theta = 75, col = cmocean('thermal')(256), clim = c(-1.9, 2.9), pch = 19, cex = 0.4, cex.main = 2,
cex.axis = 0.6, cex.lab = 0.6, xlab = "Longitude", ylab = "Latitude", zlab = "Depth (m)",
clab = "Temperature", ticktype = "detailed")
dev.off()
