#' ---
#' title: "Data cleaning"
#' author: "Anna Del Pino"
#' date: "2026-11-07"
#' output:
#'   pdf_document: default
#'   html_document: default
#' editor_options:
#'   markdown:
#'     wrap: sentence
#' ---
#' 
## ----setup, include=FALSE---------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)

#' 
#' ### Requirements
#' 
## ---------------------------------------------------------------------------
library(mgcv)
library(ggplot2)
library(dplyr)
library(tidyr)
library(tidyverse)
library(lubridate)
library(patchwork)
library(hexbin)
#' 
## ---------------------------------------------------------------------------
load(url("https://github.com/anna-delpino/French-Electricity-Demand/blob/main/Project/France_cons_data%201.RData?raw=true"))

#' 
#' ## EDA
#' 
#' Firstly, I check the variables in the dataset and explore possible features for the forecasting model.
#' 
## ---------------------------------------------------------------------------
colnames(full_dat)

#' 
#' Before plotting we want to check how R interprets these covariates.
#' 
## ---------------------------------------------------------------------------
str(full_dat)

#' 
#' The initial dataset has 61,368 observations and 10 variables.
#' 
#' - `Date` is stored as `POSIXct`, representing the date and time of each observation.
#' - `TimeOfYear` is a numeric variable between 0 and 1 that resets annually.
#' - `Holiday` and `BridgeDay` are binary variables and can be treated as factors.
#' - `DayOfWeek` is a factor, with Monday labelled 1, Saturday 6 and Sunday 0.
#' - `Demand`, `Temperature`, `CloudCover`, `WindSpeed` and `Price` are numeric variables.
#' 
#' I convert `Holiday` and `BridgeDay` to factors:
#' 
## ---------------------------------------------------------------------------
full_dat$Holiday<-as.factor(full_dat$Holiday)
full_dat$BridgeDay<-as.factor(full_dat$BridgeDay)

#' 
#' I check for missing values, the range of dates, duplicate timestamps and the spacing between successive observations.
#' No missing values were found in the original dataset, but this does not establish that all expected timestamps are present.
#' 
## ---------------------------------------------------------------------------
# Missing values 
sum(is.na(full_dat))
colSums(is.na(full_dat))

# Set up
t <- ymd_hms(full_dat$Date, tz = "UTC", truncated = 3)

# missing timestamps
sum(is.na(t))

# ordered data
is.unsorted(t, na.rm = TRUE) # Returns TRUE if not ordered

# duplicated timestamps
sum(duplicated(t, incomparables = NA))

#' 
#' This will tell us the date range of the dataset and how much time passes between each observation.
#' I need to check that the time zone matches the original dataset before using French local time.
#' 
#' We want to explore how these variables relate to `Demand`, so we plot some graphs.
#' These will give me an initial idea of which variables might need smooth effects.
#' 
## ----fig.width = 6, fig.height = 3.5, out.width = "75%", warning = FALSE, message = FALSE----

theme_set(
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"),
          panel.grid.minor = element_blank())
)

# Numeric variables
full_dat %>%
  select(Demand, Temperature, CloudCover, WindSpeed, Price) %>%
  pivot_longer(-Demand, names_to = "variable", values_to = "value") %>%
  filter(is.finite(value), is.finite(Demand)) %>%
  ggplot(aes(value, Demand)) +
  geom_bin2d(bins = 60) +
  scale_fill_viridis_c(transform = "log10", name = "Count") +
  facet_wrap(~ variable, scales = "free_x") +
  labs(title = "Demand against numeric variables", x = NULL)

# Categorical variables (and TimeOfYear)
group_plot <- function(var) {
  d <- filter(full_dat, is.finite(Demand), !is.na(.data[[var]]))

  if (n_distinct(d[[var]]) > 20) {
    p <- ggplot(d, aes(.data[[var]], Demand)) +
      geom_bin2d(bins = 50) +
      scale_fill_viridis_c(transform = "log10", name = "Count")
  } else {
    p <- ggplot(d, aes(factor(.data[[var]]), Demand)) +
      geom_boxplot(fill = "#8ecae6", colour = "#023047", outlier.shape = ".") +
      scale_x_discrete(guide = guide_axis(angle = 45))
  }

  p + labs(title = paste("Demand by", var), x = NULL)
}

wrap_plots(lapply(c("TimeOfYear", "Holiday", "DayOfWeek", "BridgeDay"),
                  group_plot), ncol = 2)

# Time plot
full_dat %>%
  filter(is.finite(Demand)) %>%
  group_by(Day = as.Date(Date)) %>%
  summarise(mean = mean(Demand), low = min(Demand), high = max(Demand)) %>%
  ggplot(aes(Day, mean)) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = "#8ecae6", alpha = 0.5) +
  geom_line(colour = "#023047", linewidth = 0.4) +
  labs(title = "Daily demand (mean and range)", x = "Date", y = "Demand")

#' 
#' - `Temperature`: The relationship with demand appears to be nonlinear, suggesting that a smooth effect may be useful.
#' - `CloudCover` and `WindSpeed`: There is no obvious simple trend. I will investigate these variables in more detail below.
#' - `Price`: There are fewer observations at higher prices, making the relationship difficult to interpret.
#' - `TimeOfYear`: Demand has a repeating seasonal pattern. A cyclic smooth may suit this variable as it resets annually.
#' - `Holiday` and `BridgeDay`: The boxplots suggest lower demand on holidays and bridge days. These can be represented as factors.
#' - `DayOfWeek`: Demand is generally lower on Saturdays and Sundays than on weekdays.
#' 
#' I will look at these patterns in more detail in the following sections.
#' I will also need to consider which predictors are available at the time I issue a forecast, particularly weather and electricity price.
#' ***TRY TO EXPANDDDD??WHATTT???***
#' 
#' # Analysing trends
#' 
#' As mentioned in [CITE MATTEO'S BOOK, SECTION 1.2.2], electricity demand exhibits long-term trends and seasonal patterns and may depend on external variables such as temperature.
#' 
#' Before applying different statistical models, I want to investigate the behaviour of the variables in my dataset.
#' 
#' First, I will extract some additional time variables from `Date` to investigate daily, weekly and yearly patterns.
#' Since we already have `TimeOfYear`, I will use that variable rather than create another one.
#' 
## ---------------------------------------------------------------------------
calendar_tz <- "Europe/Paris"

data <- full_dat %>%
  mutate(
    # Preserve the source timestamps and derive local calendar features.
    DateLocal = with_tz(Date, tzone = calendar_tz),
    year = year(DateLocal),
    weekday = wday(DateLocal, label = TRUE),
    time_of_day = hour(DateLocal) + minute(DateLocal)/60,
    time_index = as.numeric(Date)
  )

# Check the original day-of-week coding (Sunday = 0, Monday = 1).
table(data$DayOfWeek, wday(data$DateLocal, week_start = 7) - 1, useNA = "ifany")
range(data$TimeOfYear)

#' 
#' ### 1. Electricity demand over time
#' 
#' I will first plot electricity demand over time, including a long-term trend curve, to investigate whether there is an overall trend that might need to be accounted for in the subsequent models.
#' 
## ---------------------------------------------------------------------------
ggplot(data, aes(x = Date, y = Demand)) +

  # Original demand observations
  geom_line(alpha = 0.4, linewidth = 0.3) +

  # Long-term smooth trend
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, bs = "cs"),
    colour = "blue",
    linewidth = 1.2,
    se = FALSE
  ) +

  labs(
    title = "Electricity demand over time",
    x = "Date",
    y = "Demand (MW)"
  ) +

  theme_minimal()

#' 
#' The blue line represents a smoothed long-term trend.
#' 
#' From this plot, we can observe that there is an overall decreasing trend in electricity demand.
#' This might be related to an increase in electricity generated by independent solar panels, ***although I would need a source to support this explanation***.
#' 
#' We can see that during COVID-19, electricity demand was lower at times of the year when it would normally be higher.
#' This might be due to factories, schools and other industries closing during lockdown, but I cannot confirm the cause from this plot alone.
#' 
#' There are some changes in the overall demand pattern, particularly around the COVID-19 period.
#' Further investigation would be needed to determine whether these represent ***structural breaks***.
#' 
#' The demand appears to become less variable over time, although the seasonal fluctuations remain substantial.
#' 
#' ### 2. Daily electricity demand profiles
#' 
#' Next, I will investigate how electricity demand changes throughout the day and whether there are differences between the days of the week.
#' 
## ---------------------------------------------------------------------------
ggplot(
  data,
  aes(
    x = time_of_day,
    y = Demand,
    colour = weekday,
    group = weekday
  )
) +

  stat_summary(
    fun = mean,
    geom = "line",
    linewidth = 1.1
  ) +

  labs(
    title = "Daily electricity demand profiles",
    x = "Time of day",
    y = "Demand (MW)",
    colour = "Day of week"
  ) +

  theme_minimal()

#' 
#' Here, we can see that overall electricity demand is lower on Saturdays and Sundays, which could be explained by industries and offices being closed during these days.
#' 
#' We also notice that during weekdays, electricity demand starts increasing around 05:00, whereas on Saturdays and Sundays it takes longer for demand to start increasing.
#' 
#' We can see that electricity demand has two main peaks, at approximately lunchtime and in the evening.
#' The decrease in demand after the evening peak appears larger on weekdays than on weekends.
#' 
#' Out of the weekdays, Monday appears to have the lowest demand in the early morning, whereas Friday has the highest.
#' Furthermore, from approximately 18:00 onwards, Friday has the lowest weekday demand until the end of the day.
#' 
#' Since this graph represents the average demand for each day of the week across the entire dataset, it is not possible to determine whether these daily profiles remain consistent across different years.
#' 
#' ### 3. Seasonal electricity demand patterns
#' 
#' Next, I will investigate how electricity demand changes throughout the year.
#' By plotting the average seasonal demand profiles for each year, I can identify whether there are recurring patterns and whether these change over time.
#' 
## ---------------------------------------------------------------------------
ggplot(
  data,
  aes(
    x = TimeOfYear,
    y = Demand,
    colour = factor(year),
    group = year
  )
) +

  geom_smooth(
    method = "gam",
    formula = y ~ s(x, bs = "cs"),
    se = FALSE,
    linewidth = 1.1
  ) +

  labs(
    title = "Seasonal electricity demand patterns",
    x = "Time of year",
    y = "Demand (MW)",
    colour = "Year"
  ) +

  scale_x_continuous(
    breaks = seq(0, 1, by = 0.25),
    labels = c("January", "April", "July", "October", "January")
  ) +

  theme_minimal()

#' 
#' We can see an overall pattern of highest electricity demand during the winter months, generally around January, apart from 2018 and 2023, where demand appears to peak slightly later.
#' 
#' After approximately March, demand starts decreasing until around May/June.
#' It then remains relatively stable throughout the warmer months, with some smaller fluctuations.
#' 
#' Furthermore, it is interesting to notice that 2023 had particularly low electricity demand at the beginning and towards the end of the year, and that demand in parts of 2023 appears to be even lower than during 2020.
#' This might be related to the changes in consumption during the 2022 energy crisis, but other factors such as temperature may also play a role.
#' 
#' During 2020, the decrease in demand was particularly visible around May.
#' 
#' Overall, this plot suggests a clear annual seasonal pattern, although the magnitude of the fluctuations differs between years.
#' 
#' ### 4. Relationship between temperature and electricity demand
#' 
#' Temperature is particularly important when investigating electricity demand because heating and cooling requirements can have a substantial effect on electricity consumption.
#' 
#' I will therefore investigate the relationship between temperature and demand to determine whether this relationship appears linear or nonlinear.
#' 
## ---------------------------------------------------------------------------
ggplot(
  data,
  aes(
    x = Temperature,
    y = Demand
  )
) +

  geom_hex(bins = 40) +

  geom_smooth(
    method = "gam",
    formula = y ~ s(x),
    colour = "red",
    linewidth = 1.2,
    se = FALSE
  ) +

  labs(
    title = "Relationship between temperature and demand",
    x = "Temperature (°C)",
    y = "Demand (MW)",
    fill = "Observations"
  ) +

  theme_minimal()

#' 
#' From this plot, we can see that electricity demand is highest at lower temperatures, which is consistent with the seasonal effects observed in the previous graph.
#' 
#' Demand appears relatively stable between approximately 15°C and 18°C, although there is still some variation within this range.
#' 
#' From the lowest temperatures, demand decreases as temperature increases.
#' After reaching a minimum at around 15–18°C, demand starts increasing again.
#' This could be explained by increased heating requirements at low temperatures and the use of air conditioning at higher temperatures.
#' 
#' Overall, ***the relationship appears to follow a U-shaped pattern***, which motivates applying a smooth effect to temperature in the GAM.
#' 
#' ### 5. Cloud cover
#' 
#' Next, I will investigate whether cloud cover exhibits any long-term or seasonal patterns and whether there appears to be a relationship between cloud cover and electricity demand.
#' 
#' First, I will plot cloud cover over time.
#' 
## ---------------------------------------------------------------------------
ggplot(data, aes(x = Date, y = CloudCover)) +

  geom_line(alpha = 0.3) +

  geom_smooth(
    method = "gam",
    formula = y ~ s(x, bs = "cs"),
    colour = "blue",
    se = FALSE
  ) +

  labs(
    title = "Cloud cover over time",
    x = "Date",
    y = "Cloud cover"
  ) +

  theme_minimal()

#' 
#' I will then investigate its relationship with electricity demand.
#' 
## ---------------------------------------------------------------------------
ggplot(data, aes(x = CloudCover, y = Demand)) +

  geom_point(alpha = 0.15) +

  geom_smooth(
    method = "gam",
    formula = y ~ s(x),
    colour = "red"
  ) +

  labs(
    title = "Cloud cover and electricity demand",
    x = "Cloud cover",
    y = "Demand (MW)"
  ) +

  theme_minimal()

#' 
#' The first plot suggests that cloud cover exhibits some seasonal variation, with lower cloud cover around August/September and higher cloud cover around November/December.
#' 
#' When investigating its relationship with demand, we can observe a weak positive relationship.
#' This might partly be due to the fact that higher cloud cover is more common in autumn and winter, when electricity demand is also generally higher.
#' 
#' Therefore, the plot does not tell us whether cloud cover itself has a direct effect on electricity demand.
#' 
#' ### 6. Wind speed
#' 
#' Next, I will investigate wind speed using the same approach.
#' 
## ---------------------------------------------------------------------------
ggplot(data, aes(x = TimeOfYear, y = WindSpeed)) +

  geom_line(alpha = 0.3) +

  geom_smooth(
    method = "gam",
    formula = y ~ s(x, bs = "cs"),
    colour = "blue",
    se = FALSE
  ) +

  labs(
    title = "Wind speed over time of year",
    x = "Time of year",
    y = "Wind speed"
  ) +

  theme_minimal()

#' 
#' I will also investigate the relationship between wind speed and electricity demand.
#' 
## ---------------------------------------------------------------------------
ggplot(data, aes(x = WindSpeed, y = Demand)) +

  geom_point(alpha = 0.15) +

  geom_smooth(
    method = "gam", 
    formula = y ~ s(x),
    colour = "red"
  ) +

  labs(
    title = "Wind speed and electricity demand",
    x = "Wind speed",
    y = "Demand (MW)"
  ) +

  theme_minimal()

#' 
#' Wind speed appears to follow a somewhat similar seasonal pattern to cloud cover, with generally higher wind speeds during the colder months.
#' 
#' When investigating its relationship with electricity demand, we can observe a nonlinear pattern.
#' Demand initially increases with wind speed up to approximately 7.5 m/s, after which it starts decreasing.
#' 
#' One possible explanation could be that higher wind speeds are associated with increased wind power generation.
#' However, we cannot establish this from the plot, as wind speed can also be associated with other weather conditions and seasonal effects.
#' 
#' From my initial GAM, the smooth effects of cloud cover and wind speed appeared to be significant.
#' However, I also want to check whether including these variables actually improves the forecasts on the validation data.
#' 
#' ### 7. Electricity price
#' 
#' Finally, I will investigate electricity prices.
#' 
#' First, I will plot the price over time to identify any long-term trends or substantial changes.
#' 
## ---------------------------------------------------------------------------
ggplot(data, aes(x = Date, y = Price)) +

  geom_line(alpha = 0.4) +

  geom_smooth(
    method = "gam",
    formula = y ~ s(x, bs = "cs"),
    colour = "blue",
    se = FALSE
  ) +

  labs(
    title = "Electricity price over time",
    x = "Date",
    y = "Electricity price"
  ) +

  theme_minimal()

#' 
#' I will then investigate the relationship between electricity demand and price.
#' 
## ---------------------------------------------------------------------------
ggplot(data, aes(x = Demand, y = Price)) +

  geom_point(alpha = 0.15) +

  geom_smooth(
    method = "gam",
    formula = y ~ s(x),
    colour = "red"
  ) +

  labs(
    title = "Electricity demand and price",
    x = "Demand (MW)",
    y = "Price"
  ) +

  theme_minimal()


#' 
#' From the first plot, there does not appear to be a consistent long-term pattern throughout the entire observation period.
#' However, it is particularly interesting to notice the substantial increase in electricity prices around 2022 and 2023, which could be related to the European energy crisis.
#' 
#' When investigating the relationship between demand and price, we need to be careful because demand may also affect price.
#' Other factors, such as fuel costs, renewable electricity generation and supply conditions, could influence prices.
#' 
#' I will consider whether price is useful for forecasting demand, but only if it is available at the time the forecast is made.
#' 
#' ## Feature Engineering
#' 
#' Since we're dealing with dependent observations of `Demand`, it is useful to create lags of this variable.
#' In particular, since we have hourly observations, I will consider lags of one hour, 24 hours and 168 hours (24 x 7, i.e. one week).
#' 
#' The one-hour lag tells us about recent demand, while the 24-hour and 168-hour lags take into account daily and weekly patterns in electricity consumption.
#' However, whether I can use these lags depends on how far ahead I want to forecast.
#' For example, when forecasting a whole day ahead, I usually won't know the demand from one hour before each forecasted observation.
#' 
#' I will also consider using the lags of `Price`, provided that the price information is available at the time of forecasting.
#' 
## ---------------------------------------------------------------------------
time_seconds <- as.numeric(data$Date)

lag_hours <- function(x, hours) {
  x[match(time_seconds - hours * 3600, time_seconds)]
}

data$Demand_1   <- lag_hours(data$Demand, 1)
data$Demand_24  <- lag_hours(data$Demand, 24)
data$Demand_168 <- lag_hours(data$Demand, 168)

data$Price_24   <- lag_hours(data$Price, 24)
data$Price_168  <- lag_hours(data$Price, 168)

head(data)

#' 
#' In this case I match each observation with one from the relevant number of hours earlier.
#' The first observations without a lagged value (and observations without the required earlier timestamp) are assigned `NA`.
#' 
#' I had previously used `coalesce()` to produce these lagged variables, but my code replaced the missing lag with the current observed demand.
#' This would result in data leakage, since it is the demand value that we are trying to forecast.
#' 
#' The lags above measure the number of hours that have passed, so around the change to or from daylight saving time they may not represent exactly the same local time of day.
#' I will exclude unavailable lags when necessary and compare the models using the same observations.
#' 
#' ### Indicators for historical events
#' 
#' I think that adding variables which indicate when particular historical events occurred could make it easier to analyse the performance of the models.
#' 
#' In particular, I will introduce two indicator functions: one for the COVID-19 hard lockdown and another for the European energy crisis.
#' These take the value 1 during the corresponding period and 0 otherwise.
#' 
#' I will not include these variables when training the models, since I want to see whether the models can adapt without being told when a disruption occurs.
#' Instead, I will use them to compare forecasting performance across different periods.
#' 
## ---------------------------------------------------------------------------
d <- as.Date(data$Date, tz = calendar_tz)

data$COVIDLockdown <- as.integer(
  d >= as.Date("2020-03-17") &
  d < as.Date("2020-05-12")
)

data$EUCrisis <- as.integer(
  d >= as.Date("2022-09-01") &
  d <= as.Date("2023-12-31")
)

#' 
#' I will also label the different periods to make it easier to compare them in the following plots.
#' 
## ---------------------------------------------------------------------------
data$Regime <- case_when(
  data$COVIDLockdown == 1 ~ "Hard lockdown",
  data$EUCrisis == 1 ~ "Energy crisis",
  d < as.Date("2020-03-17") ~ "Pre-lockdown",
  d < as.Date("2022-09-01") ~ "Post-lockdown",
  TRUE ~ "Post-crisis"
)

#' 
#' The dates chosen for the energy crisis are provisional and still need to be justified using appropriate sources.
#' 
#' ## Data splits
#' 
#' For this analysis I will use the COVID-19 pandemic as an unexpected period in history that made forecasting electricity demand particularly challenging.
#' 
#' I will divide the observations into the periods before, during and after the first hard lockdown.
#' I will call the last period post-lockdown rather than post-COVID, since the pandemic did not end in May 2020.
#' 
#' I will use an additional variable to identify the energy-crisis period so that I can analyse the model's performance during this period separately.
#' 
## ---------------------------------------------------------------------------
pre_covid <- data %>%
  filter(DateLocal < as.POSIXct("2020-03-17", tz = calendar_tz))

hard_lockdown <- data %>%
  filter(
    DateLocal >= as.POSIXct("2020-03-17", tz = calendar_tz),
    DateLocal < as.POSIXct("2020-05-12", tz = calendar_tz)
  )

post_covid <- data %>%
  filter(DateLocal >= as.POSIXct("2020-05-12", tz = calendar_tz))

nrow(pre_covid)
nrow(hard_lockdown)
nrow(post_covid)

#' 
#' Now we need to build a proper training, validation and testing regime.
#' We have data from 2018 to 2024 (I will check the exact first and last dates using the output above).
#' 
#' My idea is to use the data from before the lockdown to train the models and the hard-lockdown data to choose the settings for the adaptive models.
#' I can then test whether the same methods work during the following years, including the 2022–2023 energy crisis.
#' 
#' 1.  **Training:** train on `pre_covid` data (01/01/2018–16/03/2020), using cross-validation in chronological order within this period to select the initial models.
#' 2.  **Validation:** validate the adaptation and aggregation methods using the `hard_lockdown` data (17/03/2020–11/05/2020).
#' 3.  **Testing:** test the models on the `post_lockdown` data (12/05/2020–31/12/2024, depending on the actual data range).
#' 
#' Since I am using the hard lockdown to choose the adaptive model settings, it is not an independent test period.
#' When I move on to the test data, I can update the models using demand values as they become available, but I will not change the chosen settings based on the test results.
#' 
#' ### Reasoning for the second split
#' 
## ---------------------------------------------------------------------------
data %>%
  mutate(Year = as.integer(format(as.Date(Date), "%Y")),
         Month = as.integer(format(as.Date(Date), "%m"))) %>%
  filter(Year %in% c(2018, 2019, 2020, 2021, 2022, 2023)) %>%
  mutate(Period = ifelse(Year <= 2021, "2018-2021 average", as.character(Year))) %>%
  group_by(Period, Month) %>%
  summarise(Demand = mean(Demand, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(Month, Demand, colour = Period)) +
  geom_line(linewidth = 0.8) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  labs(title = "Average monthly demand", x = NULL, y = "Demand (MW)") +
  theme_minimal()

#' 
#' From this graph we can see that demand fell below the previous years' average around the time of the energy crisis, and appears to have remained lower throughout 2023.
#' This is interesting because electricity demand would generally increase as the temperature drops in the colder months.
#' 
#' The 2018–2021 average includes the lockdown year, and the graph does not tell us whether the changes were caused by the energy crisis.
#' However, it suggests that this might be an interesting period to investigate when testing our adaptive models.
#' 
#' ### Comparing the daily demand profiles across periods
#' 
#' Earlier I looked at the average daily electricity demand profiles across the entire dataset.
#' I now want to see whether these differ before, during and after the lockdown and during the energy crisis.
#' 
#' To make the comparison fairer, I will look at April weekdays, excluding holidays and bridge days.
#' This allows me to compare similar times of year and types of day.
#' 
## ---------------------------------------------------------------------------
comparison_dat <- data %>%
  filter(month(Date) == 4,
         wday(Date, week_start = 1) <= 5,
         Holiday == "0", BridgeDay == "0")

comparison_dat %>%
  group_by(Regime, time_of_day) %>%
  summarise(Demand = mean(Demand), n = n(), .groups = "drop") %>%
  ggplot(aes(time_of_day, Demand, colour = Regime, group = Regime)) +
  geom_line(linewidth = 1) +
  labs(title = "April weekday demand profiles by regime",
       x = "Local time of day", y = "Mean demand (MW)", colour = "Regime")

#' 
#' I want to investigate the following:
#' 
#' - Is demand lower at all times of the day?
#' - Have the times at which demand peaks changed?
#' - Has the shape of the daily profile changed?
#' 
#' This could help me decide whether adjusting the overall level of the forecast is enough, or whether I need to change the weights given to the individual GAM effects.
#' 
#' ### Comparing temperature and demand across periods
#' 
#' Similarly, I want to investigate whether the relationship between temperature and demand changes between these periods.
#' I will use observations from midday on the same April weekdays to avoid comparing different times of day and seasons.
#' 
## ---------------------------------------------------------------------------
temperature_dat <- comparison_dat %>%
  filter(time_of_day == 12)

ggplot(
  temperature_dat,
  aes(x = Temperature, y = Demand, colour = Regime)
) +
  geom_point(alpha = 0.4) +
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, k = 5),
    se = FALSE
  ) +
  labs(
    title = "Temperature and midday demand across periods",
    x = "Temperature (°C)",
    y = "Demand (MW)",
    colour = "Period"
  ) +
  theme_minimal()

#' 
#' I will check the range of temperatures available in each period before comparing them.
#' This plot will not necessarily show the whole U-shaped relationship, since I am only looking at one month of the year.
#' 
#' ## Final Notes - things to consider further on
#' 
#' 1.  I didn't transform any variables in this section as I will introduce transformations to the time series data only when necessery as this project mainly looks at GAMs which smooths its varibales directly using, in our case, the `mgcViz` library.
#'     However, when applying the other experts which I might utilize time series methods or machine learning methods which might need a transformed dataset then I will apply those transformations conformly.
#' 
#' 2.  When performing CV note that we can't take random splits since this is a time series data so observations are dependent on one another.
#' 
#' 3.  Use the indicator function to calcualte performance of the model through different periods.
#'     The variables `Split`, `Regime` and `EUCrisis` will only help me divide and evaluate the data.
#'     I will not include them as predictors.
#'     I have already explored the demand in the later years, so I cannot treat this as a completely blind test.
