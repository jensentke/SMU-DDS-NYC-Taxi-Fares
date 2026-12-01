### Doing Data Science 6306 Project 2 Code --- NYC Taxi Fare Analysis

install.packages("car")
library(arrow)
library(dplyr)
library(lubridate)
library(scales)
library(ggplot2)
library(ggthemes)
library(forcats)
library(car)
library(lmtest)
library(readr)

### Bring in Data ###
taxi_5 <- read_parquet(file.choose(), header = TRUE)
taxi_6 <- read_parquet(file.choose(), header = TRUE)
taxi_7 <- read_parquet(file.choose(), header = TRUE)
taxi_summer2019 <- bind_rows(taxi_5,taxi_6,taxi_7)

zone_lookup <- read_csv(file.choose())
taxi_summer2019 <- taxi_summer2019 %>% left_join(zone_lookup, by = c("PULocationID" = "LocationID"))

glimpse(taxi_summer2019)

###20,880,424 rows of data or trips provided in summer 2019.

taxi_summer2019 <- taxi_summer2019 %>%                  #### POSIXct default for peguet files, ensuring uniformity
  mutate(
    tpep_pickup_datetime  = as.POSIXct(tpep_pickup_datetime),
    tpep_dropoff_datetime = as.POSIXct(tpep_dropoff_datetime))

### Cleaning data for negatives/zero fares, etc
taxi_clean <- taxi_summer2019 %>%
  filter(
    !is.na(tpep_pickup_datetime),
    fare_amount   > 0,
    total_amount  > 0,
    trip_distance >= 0,
    passenger_count >= 0,
    !PULocationID %in% c(264, 265),
    !DOLocationID %in% c(264, 265))

### New Columns for additional analysis
taxi_clean <- taxi_clean %>%
  mutate(
    tipped = as.integer(tip_amount > 0), ###  Yes(1)/No(0) to tipping 
    pickup_dow   = wday(tpep_pickup_datetime, week_start = 1, label = FALSE), # 1 = Mon (numeric day)
    pickup_dow_f = wday(tpep_pickup_datetime, week_start = 1, label = TRUE),  # "Mon" (day name)
    pickup_month_name = month(tpep_pickup_datetime, label = TRUE, abbr = TRUE),    # "Jan" (month name)
    pickup_year  = year(tpep_pickup_datetime),                                # year - all 2019
    pickup_ym    = format(tpep_pickup_datetime, "%Y-%m"),                     # "2019-01"
    pickup_hour  = hour(tpep_pickup_datetime),                                # 0-23
    fare_pretip = total_amount - tip_amount,                                        ### fare amount before tip
    tip_pct = if_else(fare_pretip > 0, tip_amount / fare_pretip * 100, NA_real_),   ### tip % on base fare
    tip_share_of_total = if_else(total_amount > 0, tip_amount / total_amount * 100, NA_real_),   ### tip% on total
    tip_per_passenger = if_else(passenger_count > 0,                             #### Tip % by passenger 
                                tip_amount / passenger_count, NA_real_),
    dist_bin = cut(trip_distance,                                                  ###distance of trips in mile bins
                   breaks = c(seq(0, 9, by = 1), Inf), right = FALSE, include.lowest = TRUE,
                   labels = c("0-1","1-2","2-3","3-4","4-5","5-6","6-7","7-8","8-9","9+")),
    paid_by_card = as.integer(payment_type == 1)                                ### tips by payment type (cash not recorded)
  )

#Format pickup and dropoff locations as factor#
taxi_clean$PULocationID=as.factor(taxi_clean$PULocationID)
taxi_clean$DOLocationID=as.factor(taxi_clean$DOLocationID)

View(taxi_clean)

################################################################################
                ##### Summary Statistics on the Various Variables #######
################################################################################

glimpse(taxi_clean)

pct_tipped_overall <- taxi_clean %>%                                       ###total tip percent, all rides 69%
  summarise(                                                                ### 20,454,316 rides
    n_rides = n(),
    pct_tipped = mean(tipped, na.rm = TRUE) *100
  )
print(pct_tipped_overall)

pct_tipped_overall <- taxi_clean %>%                                       ###total tip percent, cash 0.888%
  filter(payment_type == "2") %>%                                         ### 5,656,134 rides (25% roughly)
  summarise(
    n_rides = n(),
    pct_tipped = mean(tipped, na.rm = TRUE) *100
  )
print(pct_tipped_overall)

pct_tipped_overall <- taxi_clean %>%                                       ###total tip percent, credit card 96% !!!
  filter(payment_type == "1") %>%                                         ### 14,680,948 rides (75% roughly)
  summarise(                                                            ### only 117,234 rides not cc or cash (.6%)
    n_rides = n(),
    pct_tipped = mean(tipped, na.rm = TRUE) *100
  )
print(pct_tipped_overall)

### Tables for EDA on Distance ###

tip_by_distance <- taxi_clean %>%                                    ### Distance Tip data Excellent output but 
  filter(!is.na(trip_distance), trip_distance >= 0) %>%              ### data looks uniform...no smoking gun here.
  mutate(
    dist_bin = cut(
      trip_distance,
      breaks = c(seq(0, 9, by = 1), Inf),
      right = FALSE,
      include.lowest = TRUE,
      labels = c("0-1", "1-2", "2-3", "3-4", "4-5", "5-6", "6-7", "7-8", "8-9", "9+")
    )
  ) %>%
  group_by(dist_bin) %>%
  summarise(
    total_rides      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = mean(tip_amount, na.rm = TRUE),
    total_tips = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(
    total_rides      = comma(total_rides),
    percent_tipped   = percent(percent_tipped, accuracy = 0.1),
    avg_tip_pct_fare = percent(avg_tip_pct_fare, accuracy = 0.1),
    avg_nominal_tip  = dollar(avg_nominal_tip, accuracy = 0.01),
    total_tips       = dollar(total_tips, accuracy = .01)
  )

View(tip_by_distance)

### Tables for EDA by Month ###

tip_by_month <- taxi_clean %>%                                             ###data shows off-months? data still uniform.
  # mutate(pickup_month_name = month(tpep_pickup_datetime, label = TRUE, abbr = FALSE)) %>%
  filter(!is.na(pickup_month_name)) %>%
  group_by(pickup_month_name) %>%
  summarise(
    total_rides      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = mean(tip_amount, na.rm = TRUE),
    total_tips = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(
    total_rides      = comma(total_rides),
    percent_tipped   = percent(percent_tipped, accuracy = 0.1),
    avg_tip_pct_fare = percent(avg_tip_pct_fare, accuracy = 0.1),
    avg_nominal_tip  = dollar(avg_nominal_tip, accuracy = 0.01),
    total_tips       = dollar(total_tips, accuracy = .01)
  )

View(tip_by_month)

### Tables for EDA by Day of Week ###

tip_by_dow <- taxi_clean %>%                                                #### tips get light on the weekends...
  # mutate(pickup_dow = wday(tpep_pickup_datetime, label = TRUE, abbr = FALSE)) %>%
  filter(!is.na(pickup_dow)) %>%
  group_by(pickup_dow) %>%
  summarise(
    total_rides      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = mean(tip_amount, na.rm = TRUE),
    total_tips = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(
    total_rides      = comma(total_rides),
    percent_tipped   = percent(percent_tipped, accuracy = 0.1),
    avg_tip_pct_fare = percent(avg_tip_pct_fare, accuracy = 0.1),
    avg_nominal_tip  = dollar(avg_nominal_tip, accuracy = 0.01),
    total_tips       = dollar(total_tips, accuracy = .01)
  )

View(tip_by_dow)

### Tables for EDA by Hour ###

tip_by_hour <- taxi_clean %>%                                           #### Midnight-4am, Noon-4p are higher % of tips
  # mutate(pickup_hour = hour(tpep_pickup_datetime)) %>%                 ### Amounts show similar pattern
  filter(!is.na(pickup_hour)) %>%
  group_by(pickup_hour) %>%
  summarise(
    total_rides      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = mean(tip_amount, na.rm = TRUE),
    total_tips = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(
    total_rides      = comma(total_rides),
    percent_tipped   = percent(percent_tipped, accuracy = 0.1),
    avg_tip_pct_fare = percent(avg_tip_pct_fare, accuracy = 0.1),
    avg_nominal_tip  = dollar(avg_nominal_tip, accuracy = 0.01),
    total_tips       = dollar(total_tips, accuracy = .01)
  )

View(tip_by_hour)

### Tables for EDA by Pickup Location ###

tips_pickup <- taxi_clean %>%                                           ### Definitely evidence of PULocation impact
  filter(!is.na(PULocationID)) %>%
  group_by(PULocationID, Borough, Zone, service_zone) %>%
  summarise(
    total_rides      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = mean(tip_amount, na.rm = TRUE),
    total_tips       = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_tip_pct_fare)) %>%
  mutate(
    total_rides      = comma(total_rides),
    percent_tipped   = percent(percent_tipped, accuracy = 0.1),
    avg_tip_pct_fare = percent(avg_tip_pct_fare, accuracy = 0.1),
    avg_nominal_tip  = dollar(avg_nominal_tip, accuracy = 0.01),
    total_tips       = dollar(total_tips, accuracy = .01)
  )

#View summary#
View(tips_pickup)

### Tables for EDA by Dropoff Location ###
#Summarize total trips, average tip, and total tips by dropoff location, ranked by highest average tip.#

tips_dropoff <- taxi_clean %>%                                           ### Need higher level, too detailed
  filter(!is.na(DOLocationID)) %>%
  group_by(DOLocationID, Borough, Zone, service_zone) %>%
  summarise(
    total_rides      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = mean(tip_amount, na.rm = TRUE),
    total_tips       = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_tip_pct_fare)) %>%
  mutate(
    total_rides      = comma(total_rides),
    percent_tipped   = percent(percent_tipped, accuracy = 0.1),
    avg_tip_pct_fare = percent(avg_tip_pct_fare, accuracy = 0.1),
    avg_nominal_tip  = dollar(avg_nominal_tip, accuracy = 0.01),
    total_tips       = dollar(total_tips, accuracy = .01)
  )

#View summary#
View(tips_dropoff)

### Tables for EDA by Borough ###
#Summarize total trips, average tip, and total tips by dropoff location, ranked by highest average tip.#

tips_Borough <- taxi_clean %>%                                           ### Wow, that's the airport!!!!!!
  filter(!is.na(Borough)) %>%
  group_by(Borough) %>%
  summarise(
    total_rides      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = mean(tip_amount, na.rm = TRUE),
    total_tips       = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_tip_pct_fare)) %>%
  mutate(
    total_rides      = comma(total_rides),
    percent_tipped   = percent(percent_tipped, accuracy = 0.1),
    avg_tip_pct_fare = percent(avg_tip_pct_fare, accuracy = 0.1),
    avg_nominal_tip  = dollar(avg_nominal_tip, accuracy = 0.01),
    total_tips       = dollar(total_tips, accuracy = .01)
  )

#View summary#
View(tips_Borough)

### Tables for EDA by Zone ###
#Summarize total trips, average tip, and total tips by Zone, ranked by highest average tip.#

tips_Zone <- taxi_clean %>%                                           ### Zones are distinct!!!
  filter(!is.na(Zone)) %>%
  group_by(Zone) %>%
  summarise(
    total_rides      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = mean(tip_amount, na.rm = TRUE),
    total_tips       = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_tip_pct_fare)) %>%
  mutate(
    total_rides      = comma(total_rides),
    percent_tipped   = percent(percent_tipped, accuracy = 0.1),
    avg_tip_pct_fare = percent(avg_tip_pct_fare, accuracy = 0.1),
    avg_nominal_tip  = dollar(avg_nominal_tip, accuracy = 0.01),
    total_tips       = dollar(total_tips, accuracy = .01)
  )

#View summary#
View(tips_Zone)

#Summarize total trips, average tip, and total tips by pickup location, ranked by highest average tip.#
tips_pickup <- taxi_clean %>%
  filter(!is.na(PULocationID)) %>%
  group_by(PULocationID, Borough, Zone, service_zone) %>%
  summarise(
    total_trips      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = round(mean(tip_amount, na.rm = TRUE), 2),
    total_tips       = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_nominal_tip))

View(tips_pickup)

### Summarize dropoff locations
tips_dropoff <- taxi_clean %>%
  filter(!is.na(DOLocationID)) %>%
  group_by(DOLocationID, Borough, Zone, service_zone) %>%
  summarise(
    total_trips      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = round(mean(tip_amount, na.rm = TRUE), 2),
    total_tips       = round(sum(tip_amount, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_nominal_tip))

View(tips_dropoff)

### Top 20 by tip % (min 1,000 trips)
tips_pickup %>% 
  filter(total_trips >= 1000) %>%
  arrange(desc(avg_tip_pct_fare)) %>%
  head(20)

tips_dropoff %>%
  filter(total_trips >= 1000) %>%
  arrange(desc(avg_tip_pct_fare)) %>%
  head(20)

### Plot top 20 pickup locations by average tip
tips_pickup %>%
  filter(total_trips >= 1000, !is.na(Zone)) %>%
  slice_max(avg_nominal_tip, n = 20) %>%
  ggplot(aes(x = reorder(Zone, avg_nominal_tip), y = avg_nominal_tip)) +
  geom_col(fill = "lightblue") +
  geom_text(aes(label = dollar(avg_nominal_tip, accuracy = 0.01)), hjust = -0.15, size = 3.5) +
  coord_flip() +
  scale_y_continuous(
    labels = dollar_format(),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title    = "Top 20 NYC Taxi Pickup Locations by Average Tip",
    subtitle = "Minimum 1,000 rides",
    x        = "Pickup Zone",
    y        = "Average Tip Amount ($)"
  ) +
  theme_clean()

### Plot top 20 dropoff locations by average tip (matched styling)
taxi_clean %>%
  select(DOLocationID, tip_amount) %>%
  group_by(DOLocationID) %>%
  summarise(total_trips = n(), avg_nominal_tip = mean(tip_amount, na.rm = TRUE), .groups = "drop") %>%
  mutate(Zone = zone_lookup$Zone[match(as.character(DOLocationID), as.character(zone_lookup$LocationID))]) %>%
  filter(total_trips >= 1000, !is.na(Zone), is.finite(avg_nominal_tip)) %>%
  slice_max(avg_nominal_tip, n = 20, with_ties = FALSE) %>%
  ggplot(aes(x = reorder(Zone, avg_nominal_tip), y = avg_nominal_tip)) +
  geom_col(fill = "lavender") +
  geom_text(aes(label = dollar(avg_nominal_tip, accuracy = 0.01)), hjust = -0.15, size = 3.5) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(), expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Top 20 NYC Taxi Drop-off Locations by Average Tip", subtitle = "Minimum 1,000 rides",
       x = "Drop-off Zone", y = "Average Tip Amount ($)") +
  theme_clean()

### Comparing tips, fares and distances by dropoff location
dropoff_analysis <- taxi_clean %>%
  filter(!is.na(DOLocationID)) %>%
  group_by(DOLocationID) %>%
  summarise(
    total_trips  = n(),
    avg_tip      = round(mean(tip_amount, na.rm = TRUE), 2),
    avg_fare     = round(mean(fare_amount, na.rm = TRUE), 2),
    avg_distance = round(mean(trip_distance, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  filter(total_trips >= 1000) %>%
  arrange(desc(avg_tip))

### Plot Average Fare vs Average Tip by dropoff location
ggplot(dropoff_analysis, aes(x = avg_fare, y = avg_tip)) +
  geom_point(color = "navy") +
  geom_smooth(method = "lm", se = FALSE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.2, vjust = 1.5,
           label = paste0("r = ", round(cor(dropoff_analysis$avg_fare, dropoff_analysis$avg_tip), 3))) + 
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Average Fare vs. Average Tip by Drop-off Location",
    x     = "Average Fare ($)",
    y     = "Average Tip ($)"
  ) +
  theme_clean()

### Plot Trip Distance vs Average Tip by dropoff location
ggplot(dropoff_analysis, aes(x = avg_distance, y = avg_tip)) +
  geom_point(color = "maroon") +
  geom_smooth(method = "lm", se = FALSE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.2, vjust = 1.5,
           label = paste0("r = ", round(cor(dropoff_analysis$avg_distance, dropoff_analysis$avg_tip), 3))) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Trip Distance vs. Average Tip by Drop-off Location",
    x     = "Average Distance (Miles)",
    y     = "Average Tip ($)"
  ) +
  theme_clean()

### Tables for EDA by Service Zone ###
#Summarize total trips, average tip, and total tips by service Zone, ranked by highest average tip.#
tips_ServZone <- taxi_clean %>%                                           ### Airport again. Zone shows better data otherwise
  filter(!is.na(service_zone)) %>%
  group_by(service_zone) %>%
  summarise(
    total_rides      = n(),
    percent_tipped   = mean(tip_amount > 0, na.rm = TRUE),
    avg_tip_pct_fare = mean(ifelse(fare_pretip > 0, tip_amount / fare_pretip, NA), na.rm = TRUE),
    avg_nominal_tip  = mean(tip_amount, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_tip_pct_fare)) %>%
  mutate(
    total_rides      = comma(total_rides),
    percent_tipped   = percent(percent_tipped, accuracy = 0.1),
    avg_tip_pct_fare = percent(avg_tip_pct_fare, accuracy = 0.1),
    avg_nominal_tip  = dollar(avg_nominal_tip, accuracy = 0.01)
  )

#View summary#
View(tips_ServZone)

################################################################################
            ##### Visuals for Presentation #######
################################################################################

taxi_clean %>%                                                                     ### Pickup Day of Week ####
  filter(!is.na(tip_amount), !is.na(pickup_dow)) %>%
  ggplot(aes(x = factor(pickup_dow), y = tip_amount, fill = factor(pickup_dow))) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 8,
    size = 3,
    color = "black",
    stroke = 1
  ) +
  coord_cartesian(ylim = c(0, 8)) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title    = "Distribution of Taxi Tip Amounts by Day of the Week",
    subtitle = "Stars (*) show average",
    x        = "Day of the Week (1 - Monday)",
    y        = "Tip Amount ($)"
  ) +
  theme_clean() +
  theme(legend.position = "none")

taxi_clean %>%                                                                   ### Time of Pickup - Hours ###
  filter(!is.na(tip_amount), !is.na(pickup_hour)) %>%
  ggplot(aes(x = factor(pickup_hour), y = tip_amount, fill = factor(pickup_hour))) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 8,
    size = 3,
    color = "black",
    stroke = 1
  ) +
  coord_cartesian(ylim = c(0, 8)) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title    = "Distribution of Taxi Tip Amounts by Hour of Day",
    subtitle = "Stars show average",
    x        = "Hour of Day (0 - Midnight to 1am)",
    y        = "Tip Amount ($)"
  ) +
  theme_clean() +
  theme(legend.position = "none")

taxi_clean %>%                                                                  ### Distance Bins ###
  filter(!is.na(tip_amount), !is.na(dist_bin)) %>%
  ggplot(aes(x = factor(dist_bin), y = tip_amount, fill = factor(dist_bin))) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 8,
    size = 3,
    color = "black",
    stroke = 1
  ) +
  coord_cartesian(ylim = c(0, 30)) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title    = "Distribution of Taxi Tip Amounts by Ride Distance",
    subtitle = "Stars show average",
    x        = "Distance in Miles",
    y        = "Tip Amount ($)"
  ) +
  theme_clean() +
  theme(legend.position = "none")

taxi_clean %>%                                                                  ### Service_zones ###
  filter(!is.na(tip_amount), !is.na(service_zone)) %>%
  ggplot(aes(x = factor(service_zone), y = tip_amount, fill = factor(service_zone))) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 8,
    size = 3,
    color = "black",
    stroke = 1
  ) +
  coord_cartesian(ylim = c(0, 30)) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title    = "Distribution of Taxi Tip Amounts by Service Zone",
    subtitle = "Stars show average",
    x        = "Service Zones",
    y        = "Tip Amount ($)"
  ) +
  theme_clean() +
  theme(legend.position = "none")

taxi_clean %>%
  filter(!is.na(tip_amount), !is.na(Zone)) %>%                                   ###  ZONES ### Too Busy, top 20 only
  ggplot(aes(x = factor(Zone), y = tip_amount, fill = factor(service_zone))) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 8,
    size = 3,
    color = "black",
    stroke = 1
  ) +
  coord_cartesian(ylim = c(0, 30)) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title    = "Distribution of Taxi Tip Amounts by Service Zone",
    subtitle = "Stars show average",
    x        = "Zones",
    y        = "Tip Amount ($)"
  ) +
  theme_clean() +
  theme(legend.position = "none")

top_20_zones <- taxi_clean %>%                                                  ### Top 20 zones ### *Boro zones*
  filter(!is.na(tip_amount), !is.na(Zone)) %>%
  group_by(Zone) %>%
  filter(n() >= 50) %>% # Optional: prevents 1-ride outliers from dominating
  summarise(avg_tip = mean(tip_amount, na.rm = TRUE), .groups = "drop") %>%
  slice_max(avg_tip, n = 20) %>%
  pull(Zone)

# 2. Plot only those top 20 zones in descending order
taxi_clean %>%
  filter(!is.na(tip_amount), Zone %in% top_20_zones) %>%
  ggplot(aes(
    x = reorder(Zone, -tip_amount, FUN = mean), # Sort descending by mean
    y = tip_amount,
    fill = factor(service_zone)
  )) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 8,
    size = 3,
    color = "black",
    stroke = 1
  ) +
  coord_cartesian(ylim = c(0, 30)) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title    = "Distribution of Taxi Tip Amounts by Top 20 Zones",
    subtitle = "Sorted by average tip (stars show average)",
    x        = "Zone",
    y        = "Tip Amount ($)"
  ) +
  theme_clean() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1) # Prevents overlapping zone names
  )

taxi_clean %>%                                                                   ### Borough ### Less helpful
  filter(!is.na(tip_amount), !is.na(Borough)) %>%
  ggplot(aes(x = factor(Borough), y = tip_amount, fill = factor(Borough))) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 8,
    size = 3,
    color = "black",
    stroke = 1
  ) +
  coord_cartesian(ylim = c(0, 30)) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title    = "Distribution of Taxi Tip Amounts by Service Zone",
    subtitle = "Stars show average",
    x        = "Boroughs",
    y        = "Tip Amount ($)"
  ) +
  theme_clean() +
  theme(legend.position = "none")


### Plot top 20 pickup locations by average tip
tips_pickup %>%
  filter(total_trips >= 1000, !is.na(Zone)) %>%
  slice_max(avg_nominal_tip, n = 20) %>%
  ggplot(aes(x = reorder(Zone, avg_nominal_tip), y = avg_nominal_tip)) +
  geom_col(fill = "lightblue") +
  geom_text(aes(label = dollar(avg_nominal_tip, accuracy = 0.01)), hjust = -0.15, size = 3.5) +
  coord_flip() +
  scale_y_continuous(
    labels = dollar_format(),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title    = "Top 20 NYC Taxi Pickup Locations by Average Tip",
    subtitle = "Minimum 1,000 rides",
    x        = "Pickup Zone",
    y        = "Average Tip Amount ($)"
  ) +
  theme_clean()

### Plot top 20 dropoff locations by average tip (matched styling)
taxi_clean %>%
  select(DOLocationID, tip_amount) %>%
  group_by(DOLocationID) %>%
  summarise(total_trips = n(), avg_nominal_tip = mean(tip_amount, na.rm = TRUE), .groups = "drop") %>%
  mutate(Zone = zone_lookup$Zone[match(as.character(DOLocationID), zone_lookup$LocationID)]) %>%
  filter(total_trips >= 1000, !is.na(Zone), is.finite(avg_nominal_tip)) %>%
  slice_max(avg_nominal_tip, n = 20, with_ties = FALSE) %>%
  ggplot(aes(x = reorder(Zone, avg_nominal_tip), y = avg_nominal_tip)) +
  geom_col(fill = "purple") +
  geom_text(aes(label = dollar(avg_nominal_tip, accuracy = 0.01)), hjust = -0.15, size = 3.5) +
  coord_flip() +
  scale_y_continuous(
    labels = dollar_format(),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title    = "Top 20 NYC Taxi Drop-off Locations by Average Tip",
    subtitle = "Minimum 1,000 rides",
    x        = "Drop-off Zone",
    y        = "Average Tip Amount ($)"
  ) +
  theme_clean()

### Plot Average Fare vs Average Tip by dropoff location
ggplot(dropoff_analysis, aes(x = avg_fare, y = avg_tip)) +
  geom_point(color = "navy") +
  geom_smooth(method = "lm", se = FALSE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.2, vjust = 1.5,
           label = paste0("r = ", round(cor(dropoff_analysis$avg_fare, dropoff_analysis$avg_tip), 3))) + 
  scale_x_continuous(labels = dollar_format()) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Average Fare vs. Average Tip by Drop-off Location",
    x     = "Average Fare ($)",
    y     = "Average Tip ($)"
  ) +
  theme_clean()


### Plot Trip Distance vs Average Tip by dropoff location
ggplot(dropoff_analysis, aes(x = avg_distance, y = avg_tip)) +
  geom_point(color = "lightblue") +
  geom_smooth(method = "lm", se = FALSE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.2, vjust = 1.5,
           label = paste0("r = ", round(cor(dropoff_analysis$avg_distance, dropoff_analysis$avg_tip), 3))) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Trip Distance vs. Average Tip by Drop-off Location",
    x     = "Average Distance (Miles)",
    y     = "Average Tip ($)"
  ) +
  theme_clean()

### Predicted tips will not run without running code below, these are here as visual references to keep code clean. 

#Plot actual vs predicted tips#
# ggplot(prediction_plot, aes(Actual, Predicted)) +
#   geom_point(alpha = 0.15, color = "gold") +
#   geom_abline(intercept = 0, slope = 1, color = "black", linetype = "dashed") +
#   coord_equal() + 
#   labs(
#     title = "Actual vs. Predicted Tips",
#     x = "Actual Tip ($)",
#     y = "Predicted Tip ($)") +
#   theme_clean()

#Plot distribution of tip amounts for card payments#
# taxi_sample %>% filter(payment_type == 1, tip_amount >= 0) %>%
#   ggplot(aes(tip_amount)) +
#   geom_histogram(binwidth = 1, fill = "gold", color = "white") +
#   coord_cartesian(xlim = c(0, 30)) +
#   labs(
#     title = "Credit-Card Tip Distribution",
#     subtitle = "Sampled trips; display zoomed to $0–$30",
#     x = "Tip Amount ($)",
#     y = "Number of Trips") +
#   theme_clean()

#Plot average tip percent by pickup day and hour#
# ggplot(time_plot, aes(pickup_hour, pickup_dow_f, fill = avg_tip_pct)) +
#   geom_tile() + 
#   scale_fill_gradient(low = "white", high = "gold") +
#   scale_x_continuous(breaks = seq(0, 23, 3)) +
#   labs(
#     title = "Average Tip Percentage by Day and Hour",
#     x = "Pickup Hour",
#     y = "Pickup Day", fill = "Tip (%)") +
#   theme_clean()

####################################################################################
### ANOVA AND REGRESSION TESTING #####
####################################################################################

# Run ANOVA for NOMINAL tip amount 
taxi_anova_df <- taxi_clean %>%                                      
  filter(!is.na(tip_amount), !is.na(pickup_hour), !is.na(pickup_dow), !is.na(trip_distance), trip_distance >= 0) %>%
  mutate(
    pickup_hour = as.factor(pickup_hour),
    pickup_dow  = as.factor(pickup_dow),
    dist_bin    = cut(
      trip_distance,
      breaks = c(seq(0, 9, by = 1), Inf),
      right = FALSE,
      include.lowest = TRUE,
      labels = c("0-1", "1-2", "2-3", "3-4", "4-5", "5-6", "6-7", "7-8", "8-9", "9+")
    )
  )

# Run ANOVA for NOMINAL tip amount                                     
tip_aov <- aov(tip_amount ~ pickup_hour + pickup_dow + dist_bin, data = taxi_anova_df)
summary(tip_aov)

taxi_sample <- taxi_anova_df %>% slice_sample(n = 500000)
tip_aov_interact <- aov(tip_amount ~ pickup_hour * pickup_dow + dist_bin, data = taxi_sample)
summary(tip_aov_interact)
TukeyHSD(tip_aov_interact, which = "pickup_dow")                    ### specifies best day best compared to others (group 1 - group 2)
TukeyHSD(tip_aov_interact, which = "pickup_hour")                   ### specifies best hour compared to others
TukeyHSD(tip_aov_interact, which = "dist_bin")                     ### specifies best distance bin compared to others

#Free memory before running the tip percentage ANOVA#
rm(list = intersect(c("taxi_5", "taxi_6", "taxi_7", "taxi_summer2019",
                      , "taxi_sample", "tip_aov", "tip_aov_interact"), ls()))
gc()

#### PERCENT testing on tipping
taxi_anova_df <- taxi_clean %>%                                     
  filter(!is.na(tip_amount), !is.na(pickup_hour), !is.na(pickup_dow), !is.na(trip_distance), trip_distance >= 0) %>%
  mutate(
    tip_pct = ifelse(fare_pretip > 0, (tip_amount / fare_pretip) * 100, NA),
    pickup_hour = as.factor(pickup_hour),
    pickup_dow  = as.factor(pickup_dow),
    dist_bin    = cut(
      trip_distance,
      breaks = c(seq(0, 9, by = 1), Inf),
      right = FALSE,
      include.lowest = TRUE,
      labels = c("0-1", "1-2", "2-3", "3-4", "4-5", "5-6", "6-7", "7-8", "8-9", "9+")
    )
  )
# Run ANOVA for percentage tip amount
tip_aov <- aov(tip_pct ~ pickup_hour + pickup_dow + dist_bin, data = taxi_anova_df)
summary(tip_aov)

taxi_sample <- taxi_anova_df %>% slice_sample(n = 500000)
tippct_aov_interact <- aov(tip_pct ~ pickup_hour * pickup_dow + dist_bin, data = taxi_sample)
summary(tippct_aov_interact)

rm(taxi_anova_df, tip_aov)
gc()

TukeyHSD(tippct_aov_interact, which = "pickup_dow")                    ### specifies best day best compared to others
TukeyHSD(tippct_aov_interact, which = "pickup_hour")                   ### specifies best hour compared to others
TukeyHSD(tippct_aov_interact, which = "dist_bin")                     ### specifies best distance bin compared to others

##########################################################################################################################
#######  Adding in distance for final Analysis ########
##########################################################################################################################

#Correlation table#
cor(dropoff_analysis %>% select(avg_tip, avg_fare, avg_distance))

#Noticed an outlier in both graphs. Want to remove the outlier and see how this affects correlation#
dropoff_no_outlier <- dropoff_analysis %>%  filter(avg_tip < max(avg_tip))

cor(dropoff_no_outlier$avg_fare, dropoff_no_outlier$avg_tip)
cor(dropoff_no_outlier$avg_distance, dropoff_no_outlier$avg_tip)

#Determine outlier from data#
dropoff_analysis %>% slice_max(avg_tip, n = 1)

#Outlier is Newark Airport#

#Compare all 3 major airports. Newark (1) JFK(132), LaGuardia(138)#
taxi_clean_airport = taxi_clean %>% 
  filter(as.character(DOLocationID) %in% c("1", "132", "138")) %>%
  group_by(DOLocationID) %>%
  summarise(trips = n(), avg_tip = round(mean(tip_amount, na.rm = TRUE), 2),
            avg_fare = round(mean(fare_amount, na.rm = TRUE), 2),
            avg_distance = round(mean(trip_distance, na.rm = TRUE), 2))

taxi_clean <- taxi_clean %>%
  mutate(fare_pretip = total_amount - tip_amount, tip_pct = if_else(fare_pretip > 0, tip_amount / fare_pretip * 100, NA_real_))

#Compare tipping percent by airport#
taxi_clean %>%
  filter(DOLocationID %in% c(1, 132, 138), payment_type == 1,
         fare_pretip > 0, tip_amount >= 0) %>%
  group_by(DOLocationID) %>%
  summarise(trips = n(), avg_tip = round(mean(tip_amount), 2),
            avg_tip_pct = round(mean(tip_pct, na.rm = TRUE), 2),
            median_tip_pct = round(median(tip_pct, na.rm = TRUE), 2))

#Run ANOVA to compare the average tip amount by pickup and dropoff location#
taxi_clean <- taxi_clean %>% mutate(pickup_dow_f = wday(tpep_pickup_datetime, week_start = 1, label = TRUE), pickup_hour = hour(tpep_pickup_datetime))
set.seed(1)
taxi_sample <- taxi_clean %>% slice_sample(n = 100000)
summary(aov(tip_amount ~ PULocationID, data = taxi_sample))
summary(aov(tip_amount ~ DOLocationID, data = taxi_sample))

#Combined pickup day and pickup hour to pickup and dropoff location and ran ANOVA#
fit_combined <- aov(tip_amount ~ PULocationID + DOLocationID + pickup_dow_f + factor(pickup_hour), data = taxi_sample)
summary(fit_combined)

#Add fare amount and trip distance to the combined ANOVA#
fit_combined2 <- aov(tip_amount ~ PULocationID + DOLocationID +pickup_dow_f + factor(pickup_hour) 
                     + fare_amount + trip_distance, data = taxi_sample)
summary(fit_combined2)

#Test if adding fare and distance improves model#
anova(fit_combined, fit_combined2)

#Compare the percentage of tip variation explained by each model#
summary.lm(fit_combined)$r.squared
summary.lm(fit_combined2)$r.squared

#Calculate RMSE and MAE to evaluate model prediction errors on training data. RMSE 2.15, MAE 1.46#
sqrt(mean(residuals(fit_combined2)^2))
mean(abs(residuals(fit_combined2)))

#Check the distribution of prediction errors#
summary(residuals(fit_combined2))
quantile(abs(residuals(fit_combined2)), c(.90, .95, .99, 1))

#Check residual patterns and potential outliers#
plot(fitted(fit_combined2), residuals(fit_combined2),pch = 16, cex = 0.3, col = "blue",
     xlab = "Predicted Tip ($)", ylab = "Residual ($)") 
abline(h = 0, col = "red")

#Identify the 10 trips with the largest prediction errors#
taxi_outliers <- taxi_sample %>%
  mutate(predicted_tip = fitted(fit_combined2),
         residual = residuals(fit_combined2)) %>%
  arrange(desc(abs(residual))) %>%
  select(tip_amount, predicted_tip, residual, fare_amount,
         trip_distance, payment_type, PULocationID, DOLocationID)

head(taxi_outliers, 10)

#Count extreme tips and trips with zero recorded distance#
taxi_sample %>%
  summarise(total_trips = n(),
            tips_over_30 = sum(tip_amount > 30, na.rm = TRUE),
            zero_distance = sum(trip_distance == 0, na.rm = TRUE),
            non_card = sum(payment_type != 1, na.rm = TRUE))

#Add payment type to the existing model#
taxi_clean <- taxi_clean %>% mutate(paid_by_card = as.integer(payment_type == 1))
taxi_sample <- taxi_sample %>% mutate(paid_by_card = as.integer(payment_type == 1))
fit_combined3 <- update(fit_combined2, . ~ . + paid_by_card)
summary(fit_combined3)

#Compare model improvement and prediction errors RMSE 1.71, MAE .97#
anova(fit_combined2, fit_combined3)
summary.lm(fit_combined3)$r.squared
sqrt(mean(residuals(fit_combined3)^2))
mean(abs(residuals(fit_combined3)))

#Group uncommon pickup and drop-off locations into Other#
taxi_sample <- taxi_sample %>% mutate(PULocationID = fct_lump_min(PULocationID, min = 100),
                                      DOLocationID = fct_lump_min(DOLocationID, min = 100))

#Split data into 80% training and 20% testing#
set.seed(23)
train_id <- sample(nrow(taxi_sample), 80000)
taxi_train <- taxi_sample[train_id, ]
taxi_test <- taxi_sample[-train_id, ]

#Train regression model with all seven predictors#
fit_train <- lm(tip_amount ~ PULocationID + DOLocationID + pickup_dow_f + factor(pickup_hour) 
                + fare_amount + trip_distance + paid_by_card, data = taxi_train)

#Calculate RMSE and MAE using unseen trips. RMSE 1.82, MAE .99#
pred <- predict(fit_train, newdata = taxi_test)
valid <- !is.na(pred)
rmse <- sqrt(mean((taxi_test$tip_amount[valid] - pred[valid])^2))
mae <- mean(abs(taxi_test$tip_amount[valid] - pred[valid]))
round(c(RMSE = rmse, MAE = mae), 3)

#Check linear regression assumptions. Residuals not randomly scattered around 0. QQ plot not linear and has heavy tails. 
#Likely due to heavy tipping patterns#
par(mfrow = c(2, 2))
plot(fit_train)
par(mfrow = c(1, 1))

#Identify the 10 observations with the highest Cook's distance#
cooks <- cooks.distance(fit_train)
head(sort(cooks, decreasing = TRUE), 10)

#Review the five trips with the highest Cook's distance#
top_cooks <- as.integer(names(head(sort(cooks, decreasing = TRUE), 5)))

taxi_train[top_cooks, ] %>% select(tip_amount, fare_amount, trip_distance, payment_type,PULocationID, DOLocationID)

#Exclude zero-distance trips and disputed payments#
taxi_train_clean <- taxi_train %>% filter(trip_distance > 0, payment_type != 4)

#Refit regression using cleaned training data#
fit_clean <- update(fit_train, data = taxi_train_clean)

#Evaluate cleaned model's training performance#
sqrt(mean(residuals(fit_clean)^2))
mean(abs(residuals(fit_clean)))

#Apply the same cleaning rules to the test data#
taxi_test_clean <- taxi_test %>% filter(trip_distance > 0, payment_type != 4)

#Predict tips using the cleaned model#
pred_clean <- predict(fit_clean, newdata = taxi_test_clean)

#Calculate test RMSE and MAE. 1.75 and .97#
rmse_clean <- sqrt(mean((taxi_test_clean$tip_amount - pred_clean)^2))
mae_clean <- mean(abs(taxi_test_clean$tip_amount - pred_clean))
round(c(RMSE = rmse_clean, MAE = mae_clean), 3)

#Compare original and cleaned models on identical test records. Slight improvement 1.746 and .968#
pred_original <- predict(fit_train, newdata = taxi_test_clean)

compare <- data.frame(
  Model = c("Original", "Cleaned"),
  RMSE = c(sqrt(mean((taxi_test_clean$tip_amount - pred_original)^2)),
           rmse_clean),
  MAE = c(mean(abs(taxi_test_clean$tip_amount - pred_original)),
          mae_clean))

round_results <- compare
round_results[, 2:3] <- round(round_results[, 2:3], 3)
round_results

#Keep the card tips for the histogram#
card_tip_sample <- taxi_sample %>% filter(payment_type == 1, tip_amount >= 0) %>% select(tip_amount)

#Remove the first model's data tables after comparing models#
rm(taxi_sample, taxi_train, taxi_test, taxi_train_clean, taxi_test_clean,
   taxi_outliers, fit_train, fit_clean, fit_combined, fit_combined2,
   fit_combined3, pred, pred_clean, pred_original, cooks, top_cooks,
   valid, train_id, rmse, mae, rmse_clean, mae_clean)
gc()

#Recreate the original sample and 80/20 split#
set.seed(123)
taxi_sample2 <- taxi_clean %>% slice_sample(n = 100000)

set.seed(123)
train_id <- sample(nrow(taxi_sample2), 80000)
taxi_train2 <- taxi_sample2[train_id, ]
taxi_test2 <- taxi_sample2[-train_id, ]

#Exclude zero-distance trips and disputed payments#
taxi_train2 <- taxi_train2 %>%  filter(trip_distance > 0, payment_type != 4)
taxi_test2 <- taxi_test2 %>% filter(trip_distance > 0, payment_type != 4)

#Identify common locations using training data#
pu_keep <- names(which(table(taxi_train2$PULocationID) >= 100))
do_keep <- names(which(table(taxi_train2$DOLocationID) >= 100))

#Apply the same grouping to training and testing data#
group_loc <- function(x, keep) {factor(ifelse(as.character(x) %in% keep, as.character(x), "Other"))}

taxi_train2$PULocationID <- group_loc(taxi_train2$PULocationID, pu_keep)
taxi_test2$PULocationID <- group_loc(taxi_test2$PULocationID, pu_keep)

taxi_train2$DOLocationID <- group_loc(taxi_train2$DOLocationID, do_keep)
taxi_test2$DOLocationID <- group_loc(taxi_test2$DOLocationID, do_keep)

#Check tip amounts before log transformation#
taxi_train2 %>% summarise(missing_tips = sum(is.na(tip_amount)),
                          negative_tips = sum(tip_amount < 0, na.rm = TRUE))

#Fit the final regression model#
fit_final <- lm(tip_amount ~ PULocationID + DOLocationID +pickup_dow_f + factor(pickup_hour) +
                  fare_amount + trip_distance + paid_by_card,data = taxi_train2)

#Calculate RMSE and MAE on unseen trips#
pred_final <- predict(fit_final, newdata = taxi_test2)

rmse_final <- sqrt(mean((taxi_test2$tip_amount - pred_final)^2))
mae_final <- mean(abs(taxi_test2$tip_amount - pred_final))

round(c(RMSE = rmse_final, MAE = mae_final), 3)

#Check assumptions of the final original model#
par(mfrow = c(2, 2))
plot(fit_final)
par(mfrow = c(1, 1))

#Log transform tip amount to reduce skewness and extreme values#
fit_log <- update(fit_final, log1p(tip_amount) ~ .)
summary(fit_log)

#Check assumptions: linearity, normality, and equal variance#
par(mfrow = c(2, 2))
plot(fit_log)
par(mfrow = c(1, 1))

#Check linearity of fare amount and trip distance#
crPlots(fit_final, terms = ~ fare_amount + trip_distance)

#Test equal variance for original and log-transformed models#
bptest(fit_final)
bptest(fit_log)

#Convert log predictions to dollars and evaluate test accuracy#
pred_log <- expm1(predict(fit_log, newdata = taxi_test2))
rmse_log <- sqrt(mean((taxi_test2$tip_amount - pred_log)^2))
mae_log <- mean(abs(taxi_test2$tip_amount - pred_log))

round(c(RMSE = rmse_log, MAE = mae_log), 3)
round(c(RMSE = rmse_final, MAE = mae_final), 3)

#Save final regression model and location mappings#
saveRDS(list(model = fit_final, pu_keep = pu_keep,do_keep = do_keep), "taxi_final_model.rds")

#Plots#
#Compare tipping percent by airport#
airport_plot <- taxi_clean %>%
  filter(payment_type == 1, as.character(DOLocationID) %in% c("1", "132", "138"),
         fare_pretip > 0, tip_amount >= 0) %>%
  mutate(Airport = factor(as.character(DOLocationID), levels = c("1", "132", "138"),
                          labels = c("Newark", "JFK", "LaGuardia"))) %>%
  group_by(Airport) %>%
  summarise(avg_tip_pct = mean(tip_pct, na.rm = TRUE), .groups = "drop")

#Plot average tip percent by airport#
ggplot(airport_plot, aes(Airport, avg_tip_pct)) + 
  geom_col(fill = "skyblue") +
  labs(title = "Average Tip Percentage by Airport",
       x = "Drop-off Airport", y = "Average Tip (%)") + 
  theme_clean()

#Summarize average tip percent by pickup day and hour#
time_plot <- taxi_clean %>%
  filter(payment_type == 1, fare_pretip > 0, tip_amount >= 0) %>%
  group_by(pickup_dow_f, pickup_hour) %>%
  summarise(avg_tip_pct = mean(tip_pct, na.rm = TRUE), .groups = "drop")

#Plot average tip percent by pickup day and hour#
ggplot(time_plot, aes(pickup_hour, pickup_dow_f, fill = avg_tip_pct)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "red") +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(
    title = "Average Tip Percentage by Day and Hour",
    x = "Pickup Hour",
    y = "Pickup Day",
    fill = "Tip (%)"
  ) +
  theme_clean()

#Compare actual and predicted tips using test data#
prediction_plot <- data.frame(Actual = taxi_test2$tip_amount, Predicted = pred_final)

#Plot actual vs predicted tips#
ggplot(prediction_plot, aes(Actual, Predicted)) +
  geom_point(alpha = 0.15, color = "red") +
  geom_abline(intercept = 0, slope = 1, color = "black", linetype = "dashed") +
  coord_equal() +
  labs(
    title = "Actual vs. Predicted Tips",
    x = "Actual Tip ($)",
    y = "Predicted Tip ($)"
  ) +
  theme_clean()

#Plot distribution of tip amounts for card payments#
taxi_sample2 %>%
  filter(payment_type == 1, tip_amount >= 0) %>%
  ggplot(aes(tip_amount)) +
  geom_histogram(binwidth = 1, fill = "lightgreen", color = "white") +
  coord_cartesian(xlim = c(0, 30)) +
  labs(
    title = "Credit-Card Tip Distribution",
    subtitle = "Sampled trips; display zoomed to $0–$30",
    x = "Tip Amount ($)",
    y = "Number of Trips"
  ) +
  theme_clean()
