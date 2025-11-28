# Plot_WRS_VPR_3D.R
# Blair Greenan
# Fisheries and Oceans Canada
# 28 Nov 2025
##
# This script creates integrated chlorophyll plots of data collected during VPR Tow 4
# in the Western Ross Sea
#
# Update 05 Feb 2024: Adding fluorometer calibrations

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
#plot(lon_dec_deg, lat_dec_deg)


VPR_lat <- lat_dec_deg
VPR_lon <- lon_dec_deg
VPR_depth <- vpr4$vprdepth
VPR_temp <- vpr4$temperature
VPR_sal <- vpr4$salinity
VPR_chl <- vpr4$fluorescence
# Add the fluorometer calibation from Smith et al (2017)
VPR_chl <- 1.17 + (0.666*VPR_chl)
VPR_obs <- vpr4$turbidity

# Create a tibble with the VPR data - truncate to remove start and end of tow
#VPR_lat <- lat_dec_deg[706:79825]
#VPR_lon <- lon_dec_deg[706:79825]
#VPR_depth <- vpr4$vprdepth[706:79825]
#VPR_temp <- vpr4$temperature[706:79825]
#VPR_sal <- vpr4$salinity[706:79825]
#VPR_chl <- vpr4$fluorescence[706:79825]
# Add the fluorometer calibation from Smith et al (2017)
#VPR_chl <- 1.17 + (0.666*VPR_chl)
# VPR_obs <- vpr4$turbidity[706:79825]

# Counter for VPR casts
kk <- 1
# Set chlorophyll integral to zero
int_chl_tmp <- 0
#
depth_change <- 0
depth_change[2] <- VPR_depth[2]-VPR_depth[1]
int_chl_tmp <- int_chl_tmp + (VPR_chl[2]*abs(depth_change[2]))
Profile_lat <- 0
Profile_lon <- 0
Profile_int_chl <- 0

for (ii in 3:78522) {
  depth_change[ii] <- VPR_depth[ii]-VPR_depth[ii-1]
  int_chl_tmp <- int_chl_tmp + (VPR_chl[ii]*abs(depth_change[ii]))
  # check for change in direction (up/down) of the VPR
  if (sign(depth_change[ii]) != sign(depth_change[ii-1])) {
    Profile_lat[kk] <- VPR_lat[ii]
    Profile_lon[kk] <- VPR_lon[ii]
    Profile_int_chl[kk] <- int_chl_tmp
    kk <- kk+1
    # reset int_chl_tmp to 0
    int_chl_tmp <- 0
  }
}

Prof <- data.frame(Profile_lon,Profile_lat,Profile_int_chl)

#dev.new()
ggp <- ggplot(Prof,aes(x=Profile_lon, y=Profile_lat)) + geom_point(aes(colour = Profile_int_chl)) +
  scale_color_cmocean(name="algae") +
  xlab("Longitude (decimal degrees)") +
  ylab("Latitude (decimal degrees)") +
  labs(colour = expression(paste("Int Chla")))
#  labs(colour = expression(paste("Int Chla\n\n(mg",m^{-2},")")))
#ggp

#ggsave("VPR_int_chla.png", device = "png", width = 4, height = 2, units = "in", dpi = 1200, scale = 1.75)



