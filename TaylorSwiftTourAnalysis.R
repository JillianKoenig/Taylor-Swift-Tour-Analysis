library(tidyverse)
library(ggthemes)
library(scales)
library(plotly)

taylor_tours <- read.csv("Taylor_Train.csv") |>
  janitor::clean_names()
#Cleaning data set
#taylor_tours - convert weird characters to NAs
taylor_tours$opening_act_s[taylor_tours$opening_act_s == "\x97"] <- NA
taylor_tours$attendance_tickets_sold_available[taylor_tours$attendance_tickets_sold_available == "\x97"] <- NA
taylor_tours$revenue[taylor_tours$revenue == "\x97"] <- NA
#split attendance_tickets_sold_available into two separate numeric columns
taylor_tours <- taylor_tours |>
  separate_wider_delim(
    attendance_tickets_sold_available,
    delim = " / ",
    names = c("attendance", "tickets_available"),
    too_few = "align_start"
  ) 
taylor_tours <- taylor_tours |>
  mutate(
    attendance = as.numeric(gsub(",", "", attendance)),
    tickets_available = as.numeric(gsub(",", "", tickets_available)),
    revenue = as.numeric(gsub("\\$|,", "", revenue))
  )

#taylor_tours Analysis
taylor_tours$revenue <- as.numeric(gsub("[\\$,]", "", taylor_tours$revenue))
#very crowded when plotting cities --> only plot for shows >= 20000 people attending
highest_attendance_cities <- taylor_tours$city[taylor_tours$attendance >= 25000]
highest_attendance_revenues <- taylor_tours$revenue[taylor_tours$attendance >= 25000]
highest_attendance_tours <- taylor_tours$tour[taylor_tours$attendance >= 25000]
#make subset dataframe
subset_taylor_tours <- data.frame(
  city = highest_attendance_cities,
  revenue = highest_attendance_revenues,
  tour = highest_attendance_tours
  
)
#remove NA rows
subset_taylor_tours <- na.omit(subset_taylor_tours)

#PLOT: revenue vs. city (subset)
ggplot(subset_taylor_tours, aes(x = reorder(city, revenue), y = revenue, color = tour)) +
  geom_jitter(width = 0.2, alpha = 0.7) +
  scale_y_continuous(labels = label_number()) +
  labs(y="Revenue ($)", x="City", title="Revenue vs. City for Attendance >= 25000") +
  theme(axis.text.x = element_text(angle = 70, vjust = 1, hjust = 1))

#PLOT: revenue vs. attendance
ggplot(taylor_tours, aes(x = attendance, y = revenue, color = tour)) +
  geom_smooth() +
  scale_y_continuous(labels = label_number()) +
  labs(x="Attendance", y="Revenue", title="Revenue vs. Attendance") +
  theme(axis.text.x = element_text(hjust = 1))

#PLOT: most toured cities (for cities that have had 4 or more shows)
cities_repeated <- taylor_tours |>
  group_by(city) |>
  filter(n() > 4)
#cities with 5 or more shows
ggplotly(
  ggplot(cities_repeated, aes(x=fct_infreq(city), fill=tour)) +
    geom_bar() +
    labs(x="City", y="Number of Tours", title="Most Toured Cities") +
    theme(axis.text.x = element_text(angle = 45, vjust = 0.5, hjust = 1.0))
)

#PLOT: Highest Revenue Cities for Reputation tour
rep_tours <- taylor_tours[taylor_tours$tour == "Reputation_Stadium_Tour", ]
ggplot(rep_tours, aes(x = fct_reorder(city, revenue, .desc=TRUE), y = revenue)) +
  geom_point(shape="diamond", stroke=3, aes(color=attendance)) +
  scale_y_continuous(labels = label_dollar()) +
  labs(y="Revenue", x="City", title="Revenue vs. City for Reputation Tour") +
  theme(axis.text.x = element_text(angle = 70, vjust = 1, hjust = 1))

#summarize method
international_tours <- taylor_tours |>
  filter(country != "United States") |>
  group_by(tour)

#PLOT: Highest Revenue Cities for Reputation tour (Non-US)
rep_tours_intl <- international_tours[international_tours$tour == "Reputation_Stadium_Tour", ]
ggplot(rep_tours_intl, aes(x = fct_reorder(city, revenue, .desc=TRUE), y = revenue)) +
  geom_point(shape="diamond", stroke=3, aes(color=attendance)) +
  scale_y_continuous(labels = label_dollar()) +
  labs(y="Revenue", x="International City", title="Revenue vs. Attendance for Reputation (Intl) Tour") +
  theme(axis.text.x = element_text(angle = 70, vjust = 1, hjust = 1))


#PLOT: Highest Grossing Intl Tours
highest_grossing_intl_tours <- international_tours[international_tours$revenue > 1500000, ]
ggplotly(
  ggplot(highest_grossing_intl_tours, aes(x=revenue, fill=country)) +
    geom_histogram(binwidth=500000) +
    scale_x_continuous(labels = label_dollar()) +
    labs(y="Number of Shows", x="Revenue", title="Highest Grossing International Shows")
  
)
#PLOT: Tour vs. Revenue
ggplot(taylor_tours, aes(x=tour, y=revenue)) +
  geom_boxplot() +
  scale_y_continuous(labels = label_dollar()) +
  labs(x="Tour", y="Revenue", title = "Revenue vs. Tour") +
  theme(axis.text.x = element_text(angle = 30, vjust = 1, hjust = 1))

#Min, max, and quantiles of attendance per show
taylor_tours |>
  group_by(tour) |>
  summarize(
    max = max(attendance, na.rm = TRUE),
    min = min(attendance, na.rm=TRUE),
    q25 = quantile(attendance, 0.25, na.rm = TRUE),
    q50 = quantile(attendance, 0.50, na.rm = TRUE),
    q75 = quantile(attendance, 0.75, na.rm = TRUE),
    n = n()
  )

