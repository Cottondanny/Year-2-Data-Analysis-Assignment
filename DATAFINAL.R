library(tidyverse)
library(ggplot2)
library(dplyr)
library(lubridate)
library(maps)
library(validate)
library(forcats)

#tidyverse package has dplyr and readr for reading and loading files

#setting the path
setwd("C:/Users/khawl/Downloads/data/2 Dataset")
getwd

#loading the main flights dataset
flights = read_csv("flights.csv")

# Load the mapping files for airline and airport names
airlines = read_csv("iata_airline_codes.csv")
airports = read_csv("iata_airport_codes.csv")

##################

# Checking if there are duplicates in flight data 
cat("Original number of flight records:", nrow(flights), "\n")
flights_clean = flights %>%
  distinct()
cat("Number of flight records after removing duplicates:", nrow(flights_clean), "\n")

##################
# Calculate the initial number of rows with NA in the key delay columns
initial_na_count <- sum(is.na(flights_clean$ARRIVAL_DELAY) | is.na(flights_clean$DEPARTURE_DELAY))
cat("Records with NA in Arrival/Departure delay before imputation:", initial_na_count, "\n")
initial_total_rows <- nrow(flights_clean)


# IMPUTATION STRATEGY

# 1. Identify CANCELED flights 
is_canceled <- flights_clean$CANCELLED == 1

# 2. Identify DIVERTED flights that were NOT also cancelled
is_diverted_only <- flights_clean$DIVERTED == 1 & flights_clean$CANCELLED == 0

# 3. Apply the 120-minute penalty to ARRIVAL_DELAY for failed flights
# This will overwrite NA or any existing delay value for the failed flights
flights_clean$ARRIVAL_DELAY[is_canceled | is_diverted_only] <- 120

# 4. Apply the 120-minute penalty to DEPARTURE_DELAY for failed flights
flights_clean$DEPARTURE_DELAY[is_canceled | is_diverted_only] <- 120

# HANDLE REMAINING NA VALUES

# Count how many NAs remain after imputation
remaining_na_count <- sum(is.na(flights_clean$ARRIVAL_DELAY) | is.na(flights_clean$DEPARTURE_DELAY))
cat("Records with NA remaining after imputation:", remaining_na_count, "\n")

# Track rows before dropping remaining NAs
rows_before_drop <- nrow(flights_clean)

# Drop remaining NA rows using dplyr syntax /MODIFIED/
flights_clean <- flights_clean %>%
  filter(!is.na(ARRIVAL_DELAY) & !is.na(DEPARTURE_DELAY) &!is.na(YEAR) & !is.na(MONTH) & !is.na(DAY))

# Calculate final dropped rows
final_dropped_rows <- rows_before_drop - nrow(flights_clean)


# SUMMARY STATISTICS

cat("Number of records with NA imputed to 120 minutes:", initial_na_count - remaining_na_count, "\n")
cat("Number of remaining records dropped (data entry errors):", final_dropped_rows, "\n")
cat("Total flight records after handling NAs:", nrow(flights_clean), "\n")

# Verifying no NAs in Critcal Columns 
cat("Final verification - NAs in ARRIVAL_DELAY:", sum(is.na(flights_clean$ARRIVAL_DELAY)), "\n")
cat("Final verification - NAs in DEPARTURE_DELAY:", sum(is.na(flights_clean$DEPARTURE_DELAY)), "\n")
cat("Final verification - NAs in YEAR:", sum(is.na(flights_clean$YEAR)), "\n")
cat("Final verification - NAs in MONTH:", sum(is.na(flights_clean$MONTH)), "\n")
cat("Final verification - NAs in DAY:", sum(is.na(flights_clean$DAY)), "\n")

# Breakdown
canceled_count <- sum(flights_clean$CANCELLED == 1, na.rm = TRUE)
diverted_only_count <- sum(flights_clean$DIVERTED == 1 & flights_clean$CANCELLED == 0, na.rm = TRUE)

cat("\nBreakdown of imputation:\n")
cat("- Canceled flights with 120-min penalty:", canceled_count, "\n")
cat("- Diverted (not canceled) flights with 120-min penalty:", diverted_only_count, "\n")
cat("- Total imputed:", canceled_count + diverted_only_count, "\n")

###############

#Merging flights data with airline names for better analysis 

full_data <- flights_clean %>%
  left_join(airlines, by = c("AIRLINE" = "IATA_CODE")) %>%
  # Rename columns for clarity right after joining
  rename(
    AIRLINE_CODE = AIRLINE,           # Keep original code
    AIRLINE_NAME = AIRLINE.y          # Full airline name #Airline.y is from second dataframe
  )


# Merging with origin airport names 

full_data <- full_data %>%
  left_join(airports, by = c("ORIGIN_AIRPORT" = "IATA_CODE")) %>%
  # Rename immediately to avoid confusion
  rename(ORIGIN_AIRPORT_NAME = AIRPORT)

# Merging with destination airport names

full_data <- full_data %>%
  left_join(airports, by = c("DESTINATION_AIRPORT" = "IATA_CODE")) %>%
  # Rename the new airport column
  rename(DESTINATION_AIRPORT_NAME = AIRPORT)

glimpse(full_data)

########################### 
#Adding DATE, SEASON, NEAR_HOLIDAY AND IS_HOLIDAY COLUMNS
full_data <- full_data %>%
  mutate(
    DATE = make_date(YEAR, MONTH, DAY),
    SEASON = case_when(
      MONTH %in% c(12, 1, 2) ~ "Winter",
      MONTH %in% c(3, 4, 5) ~ "Spring",
      MONTH %in% c(6, 7, 8) ~ "Summer",
      MONTH %in% c(9, 10, 11) ~ "Fall"
    )
  )
# Define major US holidays in 2015
US_HOLIDAYS <- as.Date(c(
  "2015-01-01", "2015-01-19", "2015-02-16", "2015-05-25",
  "2015-07-04", "2015-09-07", "2015-11-26", "2015-12-25"
))

# Add holiday flags
full_data <- full_data %>%
  mutate(
    IS_HOLIDAY = DATE %in% US_HOLIDAYS
    
  )
# Generate ±10 day window around each holiday
holiday_window <- as.Date(c(outer(US_HOLIDAYS, -10:10, `+`)))

# Tag flights near holidays
full_data <- full_data %>%
  mutate(
    NEAR_HOLIDAY = DATE %in% holiday_window
  )


#DATA VALIDATION
rules <- validator(
  ARRIVAL_DELAY >= -60,
  ARRIVAL_DELAY <= 360,
  DEPARTURE_DELAY >= -60,
  DEPARTURE_DELAY <= 360,
  ORIGIN_AIRPORT != DESTINATION_AIRPORT
)
cf <- confront(full_data, rules)
summary(cf)
outlier_data <- full_data %>%
  filter(
    ARRIVAL_DELAY > 360 | ARRIVAL_DELAY < -60 |
      DEPARTURE_DELAY > 360 | DEPARTURE_DELAY < -60
  )

nrow(outlier_data %>% filter(NEAR_HOLIDAY == TRUE))
nrow(outlier_data %>% filter(IS_HOLIDAY == TRUE))
full_data <- full_data %>%
  mutate(DELAY_OUTLIER = ARRIVAL_DELAY < -60 | ARRIVAL_DELAY > 360 |
           DEPARTURE_DELAY > 360)


glimpse(full_data)


##################################################################################################
#KHAWLAH AHMED SAID TP080334

holiday_names <- c(
  "New Year's Day", "MLK Day", "Presidents' Day", "Memorial Day",
  "Independence Day", "Labor Day", "Thanksgiving", "Christmas"
)

names(US_HOLIDAYS) <- holiday_names

# Create ±10 day window for each holiday
near_holiday_map <- lapply(US_HOLIDAYS, function(h) seq(h - 10, h + 10, by = "day"))

# Function to get summary for a single holiday
get_holiday_summary <- function(holiday_name, US_HOLIDAYS, near_window) {
  exact <- full_data %>% filter(DATE == US_HOLIDAYS)
  near <- full_data %>% filter(DATE %in% near_window & DATE != US_HOLIDAYS)
  
  tibble(
    Holiday = holiday_name,
    Type = c("On Holiday", "Near Holiday"),
    Avg_Arrival_Delay = c(mean(exact$ARRIVAL_DELAY, na.rm = TRUE), mean(near$ARRIVAL_DELAY, na.rm = TRUE)),
    Avg_Departure_Delay = c(mean(exact$DEPARTURE_DELAY, na.rm = TRUE), mean(near$DEPARTURE_DELAY, na.rm = TRUE)),
    Flight_Count = c(nrow(exact), nrow(near)/20)
  )
}
# Combine summaries for all holidays
holiday_summaries <- bind_rows(
  Map(get_holiday_summary, holiday_names, US_HOLIDAYS, near_holiday_map)
)
print(holiday_summaries)


#Arrival delay for holiday and near holiday
ggplot(holiday_summaries, aes(x = Holiday, y = Avg_Arrival_Delay, fill = Type)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Average Arrival Delay on and Near Holidays",
       x = "Holiday",
       y = "Avg Arrival Delay (mins)",
       fill = "Holiday Context") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Departure delay for holiday and near holiday
ggplot(holiday_summaries, aes(x = Holiday, y = Avg_Departure_Delay, fill = Type)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Average Departure Delay on and Near Holidays",
       x = "Holiday",
       y = "Avg Departure Delay (mins)",
       fill = "Holiday Context") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


####season statiscal summary######

seasonal_summary <- full_data %>%
  group_by(SEASON) %>%
  summarise(
    avg_arrival_delay = mean(ARRIVAL_DELAY, na.rm = TRUE),
    avg_departure_delay = mean(DEPARTURE_DELAY, na.rm = TRUE),
    flight_count = n()
  )
print(seasonal_summary)

#Visualisation for Average Delays by Season

seasonal_long <- seasonal_summary %>%
  pivot_longer(cols = c(avg_arrival_delay, avg_departure_delay),
               names_to = "Delay_Type",
               values_to = "Avg_Delay")
ggplot(seasonal_long, aes(x = SEASON, y = Avg_Delay, fill = Delay_Type)) +
  geom_col(position = "dodge") +
  scale_fill_manual(
    values = c("avg_arrival_delay" = "steelblue", "avg_departure_delay" = "purple"),
    labels = c("Average Arrival Delay", "Average Departure Delay")
  ) +
  labs(
    title = "Average Flight Delays by Season",
    x = "Season",
    y = "Delay (mins)",
    fill = "Delay Type"
  ) +
  theme_minimal()

#Histogram: Flight Volume in Airports by Season
top10_summary <- full_data %>%
  group_by(ORIGIN_AIRPORT_NAME) %>%
  summarise(avg_total_delay = mean(ARRIVAL_DELAY + DEPARTURE_DELAY, na.rm = TRUE)) %>%
  arrange(desc(avg_total_delay)) %>%
  slice_head(n = 10)
volume_data_top10 <- full_data %>%
  filter(ORIGIN_AIRPORT_NAME %in% top10_summary$ORIGIN_AIRPORT_NAME & !is.na(SEASON)) %>%
  left_join(top10_summary, by = "ORIGIN_AIRPORT_NAME") %>%
  mutate(ORIGIN_AIRPORT_NAME = fct_reorder(ORIGIN_AIRPORT_NAME, avg_total_delay, .desc = TRUE))
ggplot(volume_data_top10, aes(x = ORIGIN_AIRPORT_NAME, fill = ORIGIN_AIRPORT_NAME)) +
  geom_histogram(stat = "count") +
  facet_wrap(~ SEASON, scales = "free_y") +
  labs(title = "Flight Volume for Top 10 Worst Airports by Delay",
       x = "Airport", y = "Flight Count", fill = "Airport") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Additional features
##1. Heatmap: Delay Intensity by Season and Airline

airline_season_delay <- full_data %>%
  group_by(AIRLINE_NAME, SEASON) %>%
  summarise(avg_delay = mean(ARRIVAL_DELAY + DEPARTURE_DELAY, na.rm = TRUE)) %>%
  ungroup()

ggplot(airline_season_delay, aes(x = SEASON, y = AIRLINE_NAME, fill = avg_delay)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "lightyellow", high = "darkred") +
  labs(title = "Average Delay Heatmap by Airline and Season",
       x = "Season", y = "Airline", fill = "Average Delay (mins)") +
  theme_minimal()


#3. Violin Plot of Total Delay by Holiday Context
full_data <- full_data %>%
  mutate(
    HOLIDAY_CONTEXT = case_when(
      IS_HOLIDAY ~ "On Holiday",
      NEAR_HOLIDAY ~ "Near Holiday",
      TRUE ~ "Normal Day"
    ),
    TOTAL_DELAY = ARRIVAL_DELAY + DEPARTURE_DELAY
  )
ggplot(full_data, aes(x = HOLIDAY_CONTEXT, y = TOTAL_DELAY, fill = HOLIDAY_CONTEXT)) +
  geom_violin(trim = FALSE, alpha = 0.7) +
  facet_wrap(~ SEASON) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Violin Plot of Total Delay by Holiday Context",
       subtitle = "Distribution Shape Faceted by Season",
       x = "Holiday Context", y = "Total Delay (mins)", fill = "Holiday Context") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

##############################################
# Hein Htet TP081818
# Grouping flights by airlines to calculate the averages
airline_performance <- full_data %>%
  group_by(AIRLINE_NAME) %>%
  summarise(
    total_flights = n(),
    avg_departure_delay = mean(DEPARTURE_DELAY),
    avg_arrival_delay = mean(ARRIVAL_DELAY)
  )

# Sorting the highest top 5 departure delay 
worst_departure <- airline_performance[order(-airline_performance$avg_departure_delay), ]
print(head(worst_departure, 5))

# Sorting the higest top 5 arrival delay 
worst_arrival <- airline_performance[order(-airline_performance$avg_arrival_delay), ]
print(head(worst_arrival, 5))

# Sorting the lowest top 5 departure delay
best_departure <- airline_performance[order(airline_performance$avg_departure_delay), ]
print(head(best_departure, 5))

# Sorting the lowest top 5 arrival delay
best_arrival <- airline_performance[order(airline_performance$avg_arrival_delay), ]
print(head(best_arrival, 5))


#############################
# Visualization 

# Get top 10 worst airlines for departure delays
worst_10_departure <- head(worst_departure, 10)

# Creating bar chart
ggplot(worst_10_departure, aes(x = reorder(AIRLINE_NAME, avg_departure_delay), y = avg_departure_delay)) +
  geom_bar(stat = "identity", fill = "firebrick") +
  coord_flip() +  # Makes bars horizontal (easier to read airline names)
  labs(
    title = "Top 10 Airlines with Highest Departure Delays",
    x = "Airline",
    y = "Average Departure Delay (minutes)"
  ) +
  theme_minimal()

# Get top 10 best airlines for departure delays
best_10_departure <- head(best_departure, 10)

# Create bar chart
ggplot(best_10_departure, aes(x = reorder(AIRLINE_NAME, -avg_departure_delay), y = avg_departure_delay)) +
  geom_bar(stat = "identity", fill = "green") +
  coord_flip() +
  labs(
    title = "Top 10 Airlines with Lowest Departure Delays",
    x = "Airline", 
    y = "Average Departure Delay (minutes)"
  ) +
  theme_minimal()

# Get top 10 worst airlines for arrival delays
worst_10_arrival <- head(worst_arrival, 10)

# Create bar chart
ggplot(worst_10_arrival, aes(x = reorder(AIRLINE_NAME, avg_arrival_delay), y = avg_arrival_delay)) +
  geom_bar(stat = "identity", fill = "orange") +
  coord_flip() +
  labs(
    title = "Top 10 Airlines with Highest Arrival Delays",
    x = "Airline",
    y = "Average Arrival Delay (minutes)"
  ) +
  theme_minimal()

#Get top 10 best airlines for arrival delays
best_10_arrival <- head(best_arrival, 10)

# Create bar chart
ggplot(best_10_arrival, aes(x = reorder(AIRLINE_NAME, -avg_arrival_delay), y = avg_arrival_delay)) +
  geom_bar(stat = "identity", fill = "navyblue") +
  coord_flip() +
  labs(
    title = "Top 10 Airlines with Lowest Arrival Delays", 
    x = "Airline",
    y = "Average Arrival Delay (minutes)"
  ) +
  theme_minimal()
########################

# Calculating reliability score between the airports 
#lower delays = better reliability 
airline_performance$reliability_score <- (airline_performance$avg_departure_delay + airline_performance$avg_arrival_delay) / 2

# Sort by reliability (best first - lowest delays)
airline_reliability <- airline_performance[order(airline_performance$reliability_score), ]
most_reliable <- head(airline_reliability, 10)
least_reliable <- tail(airline_reliability, 10)
# Top 10 most reliable airlines 

ggplot(most_reliable, aes(x = reorder(AIRLINE_NAME, -reliability_score), y = reliability_score)) +
  geom_bar(stat = "identity", fill = "#40fc7d") +
  coord_flip() +
  labs(
    title = "Top 10 Most Reliable Airlines",
    subtitle = "Based on combined departure and arrival delays",
    x = "Airline",
    y = "Reliability Score (minutes - lower is better)"
  ) +
  theme_minimal()

#######################

# Relationship between departure and arrival delays 

# Calculate correlation between departure and arrival delays
correlation <- cor(full_data$DEPARTURE_DELAY, full_data$ARRIVAL_DELAY)
cat("Correlation between departure and arrival delays:", round(correlation, 3), "\n")

# Create scatter plot showing relationship
ggplot(airline_performance, aes(x = avg_departure_delay, y = avg_arrival_delay)) +
  geom_point(size = 3, color = "darkblue") +
  geom_smooth(method = "lm", color = "red") +  # Add trend line
  labs(
    title = "Relationship: Departure Delays vs Arrival Delays by Airline",
    x = "Average Departure Delay (minutes)",
    y = "Average Arrival Delay (minutes)"
  ) +
  theme_minimal()
###############################################
#Additional Feature

#Connection map

#Preparing Route Data 

#Counting how many flights there are 

route_counts <- flights %>%
  filter(CANCELLED == 0) %>%  # We only want flights that actually flew
  group_by(ORIGIN_AIRPORT, DESTINATION_AIRPORT) %>%  # Group by route
  summarise(flight_count = n()) %>%  # Count flights for each route
  arrange(desc(flight_count)) # Sort by busiest routes first

# We'll only plot the top 50 busiest routes 
top_50_routes <- head(route_counts, 50)


# Extract just the location info we need from airports data
airport_locations <- airports %>%
  select(
    IATA_CODE,  # Airport code (like "LAX")
    LATITUDE,   # North-South position
    LONGITUDE   # East-West position
  )

# Now we need to match each route with the GPS coordinates
# Think of this as looking up addresses for our airports

# Step 1: Add origin airport coordinates
routes_with_locations <- top_50_routes %>%
  left_join(
    airport_locations, 
    by = c("ORIGIN_AIRPORT" = "IATA_CODE")
  ) %>%
  rename(
    origin_lat = LATITUDE,   # Rename for clarity
    origin_lon = LONGITUDE
  )

# Step 2: Add destination airport coordinates  
routes_with_locations <- routes_with_locations %>%
  left_join(
    airport_locations,
    by = c("DESTINATION_AIRPORT" = "IATA_CODE")
  ) %>%
  rename(
    dest_lat = LATITUDE,   # Rename for clarity
    dest_lon = LONGITUDE
  )


# Get the outline of US states
usa_map <- map_data("state")

# Build the map layer by layer 
ggplot() +
  
  # LAYER 1: Draw the US states (the base of our map)
  geom_polygon(
    data = usa_map, 
    aes(x = long, y = lat, group = group),
    fill = "lightgray",  # State fill color
    color = "white"      # State border color
  ) +
  
  # LAYER 2: Draw flight paths between airports
  # Using straight lines for clarity
geom_segment(
    data = routes_with_locations,
    aes(
      x = origin_lon,        # Starting point X
      y = origin_lat,        # Starting point Y
      xend = dest_lon,       # Ending point X
      yend = dest_lat,       # Ending point Y
      size = flight_count    # Busier routes = thicker lines
    ),
    color = "#81b29a",
    alpha = 0.7,
    lineend = "round"
  ) +
  
  # LAYER 3: Add dots for airports (on top of lines)
  # Airport dots (combined origin and destination)
  geom_point(
    data = routes_with_locations,
    aes(x = origin_lon, y = origin_lat),
    color = "#e07a5f",
    size = 4,
    alpha = 0.8
  ) +
  
  geom_point(
    data = routes_with_locations,
    aes(x = dest_lon, y = dest_lat),
    color = "#f2cc8f",
    size = 4,
    alpha = 0.8
  ) +
  
  # Add airport labels for clarity
  geom_text(
    data = routes_with_locations,
    aes(x = origin_lon, y = origin_lat, label = ORIGIN_AIRPORT),
    size = 3,
    fontface = "bold",
    nudge_y = 1.5,
    color = "black"
  ) +
  
  geom_text(
    data = routes_with_locations,
    aes(x = dest_lon, y = dest_lat, label = DESTINATION_AIRPORT),
    size = 3,
    fontface = "bold",
    nudge_y = 1.5,
    color = "black"
  ) +
  
# Final touches
  
# Control the thickness of lines (busier routes = thicker)
scale_size_continuous(
  range = c(1, 4),  # Thicker lines for better visibility
  name = "Number of Flights"
) +
  
  # Focus on continental US (exclude Alaska/Hawaii for clarity)
  coord_map(
    "albers",  # Map projection type
    lat0 = 39, lat1 = 45,  # Center of projection
    xlim = c(-125, -67),   # West to East limits
    ylim = c(25, 50)       # South to North limits
  ) +
  
  # Add titles and labels
  labs(
    title = "Top 50 Busiest Flight Routes in the USA",
    subtitle = "Thicker lines = more flights on that route",
    caption = "Terra Cotta Color Dots = Origin airports, Sandy Color Dots = Destination airports"
  ) 
###################################################################################################################
# Tatenda Eben Mchomboh, TP081822

# Add datetime columns for time of day analysis
full_data <- full_data %>%
  mutate(
    SCHEDULED_DEPARTURE_DT = ymd_hm(paste(DATE, sprintf("%04d", SCHEDULED_DEPARTURE)), tz = "UTC"),
    DEPARTURE_TIME_DT = ymd_hm(paste(DATE, sprintf("%04d", DEPARTURE_TIME)), tz = "UTC"),
    ARRIVAL_TIME_DT = ymd_hm(paste(DATE, sprintf("%04d", ARRIVAL_TIME)), tz = "UTC")
  )

# ANALYSIS TECHNIQUES
# 1. Descriptive Statistics
# Categorize flights by time of day
flights_test <- full_data %>%
  filter(!CANCELLED & !DIVERTED) %>%
  mutate(
    time_of_day = case_when(
      hour(SCHEDULED_DEPARTURE_DT) >= 5 & hour(SCHEDULED_DEPARTURE_DT) < 12 ~ "Morning",
      hour(SCHEDULED_DEPARTURE_DT) >= 12 & hour(SCHEDULED_DEPARTURE_DT) < 18 ~ "Afternoon",
      hour(SCHEDULED_DEPARTURE_DT) >= 18 & hour(SCHEDULED_DEPARTURE_DT) < 24 ~ "Evening",
      TRUE ~ "Night"
    )
  ) %>%
  filter(!is.na(DEPARTURE_DELAY) & !is.na(ARRIVAL_DELAY))

# Summarize delays by time of day
delay_summary <- flights_test %>%
  group_by(time_of_day) %>%
  summarise(
    avg_departure_delay = mean(DEPARTURE_DELAY, na.rm = TRUE),
    avg_arrival_delay = mean(ARRIVAL_DELAY, na.rm = TRUE),
    median_departure_delay = median(DEPARTURE_DELAY, na.rm = TRUE),
    median_arrival_delay = median(ARRIVAL_DELAY, na.rm = TRUE),
    n_flights = n(),
    .groups = 'drop'
  ) %>%
  arrange(desc(avg_departure_delay))

print(delay_summary)

# Bar plot of average departure delays by time of day
p1 <- ggplot(delay_summary, aes(x = reorder(time_of_day, avg_departure_delay), y = avg_departure_delay)) +
  geom_col(fill = "steelblue") +
  labs(title = "Average Departure Delays by Time of Day",
       x = "Time of Day", y = "Average Departure Delay (minutes)") +
  theme_minimal()
ggsave("avg_departure_delay_by_time.png", p1)

# Bar plot of average arrival delays by time of day
p2 <- ggplot(delay_summary, aes(x = reorder(time_of_day, avg_arrival_delay), y = avg_arrival_delay)) +
  geom_col(fill = "lightblue") +
  labs(title = "Average Arrival Delays by Time of Day",
       x = "Time of Day", y = "Average Arrival Delay (minutes)") +
  theme_minimal()
ggsave("avg_arrival_delay_by_time.png", p2)

# 2. One-way ANOVA
# ANOVA for departure delays
anova_dep <- aov(DEPARTURE_DELAY ~ time_of_day, data = flights_test)
summary_anova_dep <- capture.output(summary(anova_dep))
writeLines(summary_anova_dep, "anova_departure_output.txt")

# ANOVA for arrival delays
anova_arr <- aov(ARRIVAL_DELAY ~ time_of_day, data = flights_test)
summary_anova_arr <- capture.output(summary(anova_arr))
writeLines(summary_anova_arr, "anova_arrival_output.txt")

# Post-hoc Tukey test for departure delays
tukey_dep <- TukeyHSD(anova_dep)
write.table(as.data.frame(tukey_dep$time_of_day), "tukey_departure_output.txt")

# Post-hoc Tukey test for arrival delays
tukey_arr <- TukeyHSD(anova_arr)
write.table(as.data.frame(tukey_arr$time_of_day), "tukey_arrival_output.txt")

# 3. Linear Regression
# Regression for departure delays
flights_reg <- flights_test %>%
  filter(complete.cases(DEPARTURE_DELAY, ARRIVAL_DELAY, LATE_AIRCRAFT_DELAY, time_of_day))

dep_model <- lm(DEPARTURE_DELAY ~ time_of_day + LATE_AIRCRAFT_DELAY, data = flights_reg)
summary_dep_model <- capture.output(summary(dep_model))
writeLines(summary_dep_model, "regression_departure_output.txt")

# Regression for arrival delays
arr_model <- lm(ARRIVAL_DELAY ~ time_of_day + LATE_AIRCRAFT_DELAY, data = flights_reg)
summary_arr_model <- capture.output(summary(arr_model))
writeLines(summary_arr_model, "regression_arrival_output.txt")

# Residuals plots
png("residuals_departure_plot.png")
plot(dep_model, which = 1)
dev.off()

png("residuals_arrival_plot.png")
plot(arr_model, which = 1)
dev.off()


##########################################################
# Chong Xuan Min (TP076733)

# Connect Airline Locations with Weather Delays
# Create Weather Table
weather = subset(full_data, DEPARTURE_DELAY >0 & ARRIVAL_DELAY > 0 & WEATHER_DELAY > 0)
# Grouping Weather Delays by Airline
airline_weather = weather %>% group_by(AIRLINE_NAME) %>% 
  summarise(total_weather_delays  = sum(WEATHER_DELAY > 0, na.rm = TRUE),)

# Determining when weather delays occur the most in months
weather_months = weather %>% group_by(MONTH) %>% 
  summarise(total_weather_delays = sum(WEATHER_DELAY > 0, na.rm = TRUE))

# Sorting through the data
# Sort the Airlines with the most Weather Delays
most_weather_delay = airline_weather[order(- airline_weather$total_weather_delays),]

# Sort Months with the most Weather Delays
monthly_weather_delay = weather_months[order(- weather_months$total_weather_delays),]

# Visualization
# Connect Weather Delays Attributing to Average Arrival Delays and Average Departure Delays
# Average Arrival Delays attributed to Weather Delays
ggplot(weather, aes(x=ARRIVAL_DELAY, color=WEATHER_DELAY)) +
  geom_freqpoly(binwidth = 1,size=0.5, fill = "lightblue", color="blue") +
  labs(title = "Frequency Polygon of Arrival Delays caused by Weather Delays", 
       x ="Arrival Delays", y="Weather Delays")

# Average Departure Delays attributed to Weather Delays
ggplot(weather, aes(x=DEPARTURE_DELAY, color=WEATHER_DELAY)) +
  geom_freqpoly(binwidth = 1,size=0.5, fill = "yellow", color="red") +
  labs(title = "Frequency Polygon of Departure Delays caused by Weather Delays", 
       x ="Departure Delays", y="Weather Delays")

# Display the Airlines with the most Weather Delays
# Sort the highest weather delays from Airline
ggplot(data = most_weather_delay, 
       aes(x = total_weather_delays, 
           y = reorder(AIRLINE_NAME, total_weather_delays))) +
  geom_bar(stat = "identity", width = 0.6, color = "yellow", fill = "green") +
  labs(
    title = "Total Weather Delays per Airline",
    x = "Total Weather Delays",
    y = "Airline Name")


# Display the Months with the most Weather Delays
ggplot(data = monthly_weather_delay, 
       aes(x = total_weather_delays, 
           y = reorder(MONTH, total_weather_delays))) +
  geom_bar(stat = "identity", width = 0.6, color = "darkgreen", fill = "blue") +
  labs(
    title = "Total Weather Delays per Month",
    x = "Total Weather Delays",
    y = "Month")

# Identifying Correlation between Weather Delays and Arrival Delays
# Display Weather Delays grouped by Airlines with Average Arrival and Departure Delays
airline_weather_delay = full_data %>% group_by(AIRLINE_NAME) %>% 
  summarise(total_weather_delays  = sum(WEATHER_DELAY > 0, na.rm = TRUE),
            avg_departure_delay = mean(DEPARTURE_DELAY),
            avg_arrival_delay = mean(ARRIVAL_DELAY))

# Create scatter plot to visualize average arrival delays and total weather delays
ggplot(airline_weather_delay, aes(x = avg_arrival_delay, y = total_weather_delays)) + 
  geom_point(size = 2, color = "black") + 
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Correlation between Average Arrival Delays and Weather Delays",
       x = "Average Arrival Delays",
       y = "Total Weather Delays")

# Create scatter plot to visualize average departure delays and total weather delays
ggplot(airline_weather_delay, aes(x = avg_departure_delay, y = total_weather_delays)) + 
  geom_point(size = 2, color = "black") + 
  geom_smooth(method = "lm", color = "blue") + 
  labs(title = "Correlation between Average Departure Delays and Weather Delays",
       x = "Average Departure Delays",
       y = "Total Weather Delays")

# Identifying correlation between weather delays in months 
# affecting arrival and departure delays
# Display weather delays grouped by Month and average arrival and departure delays
total_monthly_weather_delay = full_data %>% group_by(MONTH) %>% 
  summarise(total_weather_delays  = sum(WEATHER_DELAY > 0, na.rm = TRUE),
            avg_departure_delay = mean(DEPARTURE_DELAY),
            avg_arrival_delay = mean(ARRIVAL_DELAY))

# Create scatter plot to visualize Monthly Weather Delays and Average Arrival Delays
ggplot(total_monthly_weather_delay, aes(x = avg_arrival_delay, y = total_weather_delays)) + 
  geom_point(size = 2, color = "black") + 
  geom_smooth(method = "lm", color = "yellow") +
  labs(title = "Correlation between Average Arrival Delays and Monthly Weather Delays",
       x = "Average Arrival Delays",
       y = "Total Weather Delays")

# Create scatter plot to visualize Monthly Weather Delays and Average Departure Delays
ggplot(total_monthly_weather_delay, aes(x = avg_departure_delay, y = total_weather_delays)) + 
  geom_point(size = 2, color = "black") + 
  geom_smooth(method = "lm", color = "green") +
  labs(title = "Correlation between Average Departure Delays and Monthly Weather Delays",
       x = "Average Departure Delays",
       y = "Total Weather Delays")