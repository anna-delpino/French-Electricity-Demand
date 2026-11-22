library(mgcv)



setwd("C:/Users/lenovo/OneDrive - University of Bristol/2026_2027/GAMs project/French-Electricity-Demand/Project")
load("France_cons_data 1.RData")


full_dat$Holiday<-as.factor(full_dat$Holiday)
full_dat$BridgeDay<-as.factor(full_dat$BridgeDay)

full_dat <- na.omit(full_dat)

pre_covid <- full_dat[
  full_dat$Date < as.POSIXct("2020-03-17"),
]

hard_lockdown <- full_dat[
  full_dat$Date >= as.POSIXct("2020-03-17") &
    full_dat$Date < as.POSIXct("2020-05-12"),
]

post_covid <- full_dat[
  full_dat$Date >= as.POSIXct("2020-05-12"),
]