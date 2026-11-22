library(mgcv)
library(dplyr)
library(tidyr)


setwd("C:/Users/lenovo/OneDrive - University of Bristol/2026_2027/GAMs project/French-Electricity-Demand/Project")
load("France_cons_data 1.RData")


full_dat$Holiday<-as.factor(full_dat$Holiday)
full_dat$BridgeDay<-as.factor(full_dat$BridgeDay)

full_dat <- na.omit(full_dat)


#lag 24 hours
full_dat$Demand_24  = coalesce(lag(full_dat$Demand,  n = 24), full_dat$Demand)
full_dat$Price_24 = coalesce(lag(full_dat$Price, n = 24), full_dat$Price)
#lag 169 hours - one week
full_dat$Demand_336  = coalesce(lag(full_dat$Demand,  n = 169), full_dat$Demand)
full_dat$Price_336 = coalesce(lag(full_dat$Price, n = 169), full_dat$Price)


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