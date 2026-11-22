library(lubridate)
library(dplyr)
library(magrittr)
library(dplyr)
library(mgcv)
# library(gamstackr)
# library(parallel)
# library(mgcViz)

setwd("~/Desktop/All/Dropbox/Work/Projects/Data/Residuals_Demand_France/Euan_version")

source("./Utilities/Data_cleaning_functions.R")
source("./Utilities/GAM_Fitting.R")
source("./Utilities/EWA_functions.R")

########################
# [1] Prepare data
########################
load("French_demand.RData")

dim(D_12); names(D_12)

# Add counters for months and days
D_12$month_count <- c(0, cumsum(diff(D_12$month)!=0)) + 1
D_12$day_count <- c(0, cumsum(diff(D_12$yday)!=0)) + 1

# IMPORTANT: here we choose the variable we want to model, either "price" of "Load"
ynam <- "Load" # or "price"

par(mfrow = c(2, 2))
plot(D_12[[ynam]], type = "l", ylab = ynam)
plot(D_12$year, type = "l", ylab = "Year")
plot(D_12$month_count, type = "l", ylab = "Year")
plot(D_12$day_count, type = "l", ylab = "Year")


########################
# [2] GAM modelling
########################
if(ynam == "price"){
  form <- price ~ -1 + dow + JourFerie + Ponts + s(price_sqrt_24) + s(temp) + s(temp95) + s(toy) +
    s(Load_24)
} else {
  form <- Load ~ -1 + dow + JourFerie + Ponts + s(price) + s(temp) + s(temp95) + s(toy, k = 20) +
    #s(PROD_SOL_REAL.FR) + s(PROD_EOL_REAL.FR) +
    s(Load_24)
}

# We fit GAM on data < start_year and we start producing forecast from the 1st month
# of start_year
start_year <- 2019
first_month <- filter(D_12, year == start_year & month == 1)$month_count[1]
first_day <- filter(D_12, year == start_year & month == 1)$day_count[1]

month_seq <- (first_month):max(D_12$month_count)
day_seq <- (first_day):max(D_12$day_count)

# Number of past data points used by correction models fitted to GAM residuals/prediction errors.
short_seq <- c(7, 15, 30, 60, 90, 120, 180, 360)

results_gam <- fit_GAM_and_correction(D0 = D_12, mseq = month_seq, shseq = short_seq, ncores = length(short_seq))

save(file = paste0("results_gam", ynam, ".RData"), results_gam)


########################
# [3] EWA modelling
########################
load(paste0("results_gam", ynam, ".RData"))

dat <- results_gam$dat
mae_hist <- results_gam$mae_hist
rmse_hist <- results_gam$rmse_hist

###
# Get data for EWA
####
D_12$y_hat_gam <- dat$y_hat_gam
D_12$mae_gam <- abs(D_12[[ynam]] - D_12$y_hat_gam)

for(kk in short_seq){
  tmpDat <- D_12[ , c(ynam, "y_hat_gam", "mae_gam")]
  tmpDat$y_hat_short <-  dat[[ paste0("y_hat_short_", kk) ]]
  tmpDat$mae_short <- abs(tmpDat[[ynam]] - (tmpDat$y_hat_gam + tmpDat$y_hat_short))
  tmpDat$mae_gam_s95 <- exp_smooth(tmpDat$mae_gam, 0.95, init = median(tmpDat$mae_gam[1:100])) # Arbitrary
  tmpDat$mae_gam_s80 <- exp_smooth(tmpDat$mae_gam, 0.80,init = median(tmpDat$mae_gam[1:100])) # Arbitrary
  tmpDat$mae_short_s80[!is.na(tmpDat$mae_short)] <-
    exp_smooth(tmpDat$mae_short[!is.na(tmpDat$mae_short)], 0.80,
               init = median(tmpDat$mae_short[!is.na(tmpDat$mae_short)])) # Arbitrary
  tmpDat$logdens <- dnorm(tmpDat$mae_short, 0, sqrt(mean(tmpDat$mae_short^2, na.rm = TRUE)), log = TRUE)
  names(tmpDat) <- paste0(names(tmpDat), "_", kk)
  D_12 <- cbind(D_12, tmpDat[ , -1])
}


short_dat <- D_12[D_12$month_count < 85, ]
predMat <- as.matrix(short_dat[ , paste0("y_hat_short_", short_seq)])
predMat <- cbind(predMat, 0)
colnames(predMat)[ncol(predMat)] <- "gam"
short_dat <- short_dat[!is.na(predMat[ , 1]), ]
y <- drop(short_dat[[ynam]] - short_dat$y_hat_gam)
predMat <- predMat[!is.na(predMat[ , 1]), ]


###
# Aggregate using EWA
####

sdy <- sd(y)
y <- y/sd(y)
predMat <- predMat/sdy

eta_grid <- exp(seq(log(0.001), log(1), length.out = 50))

cv_fit <- select_eta_block_cv(
  y = y,
  X = predMat,
  eta_grid = eta_grid,
  f = function(y, yhat) abs(y-yhat)^2,
  K = 10,
  train_type = "past",
  max_lag = 360
)

plot(cv_fit$cv_summary$eta,
     cv_fit$cv_summary$cv_loss,
     log = "x",
     xlab = "eta",
     ylab = "Block CV loss")

abline(v = cv_fit$best_eta, lty = 2)

res_ewa <- ewa_aggregate(y = y, X = predMat, eta = cv_fit$best_eta,
                         f = function(y, yhat) abs(y-yhat)^2,
                         max_lag = 360)

plot_ewa_weights(res_ewa, y  = y)


###
# Aggregate using ordinal stacking
####
# Prepare stacking data
stackDat <- data.frame("y" = y, "yhat" = unname(predMat), "err" = y - unname(predMat))
stackDat$mae <- abs(stackDat$y - unname(predMat))

# Expsmooths of indicator I( MAE(regression correction 30 days) > MAE(GAM) )
stackDat$mae_ratio_s95 <- with(stackDat, exp_smooth(mae[ , 3] > mae[ , 9], 0.95, init = 0.5))
stackDat$mae_ratio_s99 <- with(stackDat, exp_smooth(mae[ , 3] > mae[ , 9], 0.99, init = 0.5))
stackDat$mae_ratio_s80 <- with(stackDat, exp_smooth(mae[ , 3] > mae[ , 9], 0.8, init = 0.5))

# Exsmooth of sign of gam residuals
stackDat$sign_err_gam_s9 <- with(stackDat, exp_smooth(sign(err.9), 0.9, init = 0))
stackDat$sign_err_gam_s3 <- with(stackDat, exp_smooth(sign(err.3), 0.9, init = 0))
stackDat$sign_err_diff <- with(stackDat, sign_err_gam_s9 - sign_err_gam_s3)

stackDat$counter <- (1:nrow(stackDat)) / nrow(stackDat)

# Indicator for 1st lockdown
stackDat$lock1 <- 1
stackDat$lock1[1:(437)] <- 0
stackDat$lock1 <- as.factor(stackDat$lock1)
stackDat$lock1_count <- stackDat$counter
stackDat$lock1_count[1:437] <- 0
stackDat$lock1_count <- pmax(stackDat$lock1_count - stackDat$lock1_count[stackDat$lock1_count > 0][1], 0)
stackDat$toy <- short_dat$toy
stackDat$holy <- short_dat$JourFerie
stackDat$ponts <- short_dat$Ponts
stackDat$dow <- short_dat$dow
stackDat$month <- as.factor(short_dat$month)
stackDat$date <- short_dat$date
stackDat$year <- short_dat$year

# Split into training and testing set
iiT <- 1:tail(which(stackDat$year == 2021), 1)
train <- stackDat[iiT, ]
test <- stackDat[-iiT, ]
train_exp <- predMat[iiT, ]
test_exp <- predMat[-iiT, ]

fit_stack <- mgcv::gam(
  y ~ s(sign_err_gam_s9, m = 1) + holy + s(toy),
  data = train,
  family = gamstackr::LossStack(
    preds = train_exp,
    loss = gamstackr::square_loss,
    weights = gamstackr::ordinal(ncol(train_exp)),
    RidgePen = 1e-5 # using 1e-5 leads to an error
  ),
  control = list(trace = TRUE)
)

W_hat <- predict(fit_stack, newdata = test, type = "response")
head(W_hat)

stack_pred <- rowSums(W_hat * test_exp)

print(plot(getViz(fit_stack), allTerms = T), pages = 1)

plot_gamstackr_weights(
  object = W_hat,
  y = test$y,
  X = test_exp
)

plot_ewa_weights(res_ewa, y  = y)

mean( (test$y - stack_pred)^2 )
mean( ((test$y - tail(res_ewa$prediction, nrow(test)))^2) )


######## Experimental: run EWA with different learning rate and different "resets":
# max_lag parameter means that EWA weights are based on the last max_lag days

lag_grid <- c(2, 3, 5, 10, 30, 60, 120, 180, 360) #seq(10, 360, by = 10)
eta_grid <- c(0.01, 0.05, 0.1, 0.5, 1, 2, 5, 10, 15, 20, 30, 40, 50, 60) #, 5, 10, 20)#c(0.025, 0.05, 0.1, 0.15, 0.2)

res_ewa_grid <- ewa_prediction_grid(y = y, X = predMat, eta_grid = eta_grid, max_lag_grid = lag_grid,
                                    f = function(y, yhat) abs(y-yhat)^2)

sqrt(colMeans((y - res_ewa_grid$predictions)^2))

perf_ewa <- score_ewa_grid(y = y, res_grid = res_ewa_grid,
                           f = function(y, yhat) abs(y - yhat)^2,
                           metric = c("rmse"))

plot_ewa_grid_heatmap(perf_ewa)

ewa_performance_wide_table(perf_ewa)

# Stack 2D grid of EWA models using mvn model
fit_mvn_ewa <- mgcv::gam(
  list(y ~ s(sign_err_gam_s9, m = 1), #+ holy + s(toy),
         ~ s(sign_err_gam_s9, m = 1) #+ holy + s(toy)
       ),
  data = stackDat,
  family = gamstackr::LossStack(
    preds = res_ewa_grid$predictions,
    loss = gamstackr::square_loss,
    weights = gamstackr::MVN_weights(t(as.matrix(res_ewa_grid$grid))),
    RidgePen = 1e-3
  ),
  control = list(trace = TRUE)
)

W_hat <- predict(fit_mvn_ewa, type = "response")
head(W_hat)

stack_pred <- rowSums(W_hat * res_ewa_grid$predictions)

print(plot(getViz(fit_mvn_ewa), allTerms = T), pages = 1)

plot_gamstackr_weights(
  object = W_hat,
  y = y,
  X = res_ewa_grid$predictions
) + guides(fill="none")

plot(W_hat[ , 1])

#mean( (test$y - stack_pred)^2 )

