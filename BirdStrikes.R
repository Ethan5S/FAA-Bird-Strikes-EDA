library(dplyr)
library(ggplot2)
library(maps)
library(readr)
library(ggrepel)

flights = read.csv("Flights.csv")
strikes = read.csv("Strikes.csv")

island1 = strikes[strikes$AIRPORT_ID == "EYW",]

# remove strikes data from before 2019 and after 2025
strikes = strikes[strikes$INCIDENT_YEAR > 2019 & strikes$INCIDENT_YEAR < 2026,]
#flights = flights[flights$year > 2015 && (flights$year == 2015 & flights$month >=11),]

# change the strikes INCIDENT_MONTH to be the month name instead of the number
strikes$INCIDENT_MONTH <- month.abb[strikes$INCIDENT_MONTH]

# reorder the strikes INCIDENT_MONTH to be in the correct order
strikes$INCIDENT_MONTH <- factor(strikes$INCIDENT_MONTH, levels = month.abb)

# make a bar graph in ggplot of the number of strikes per month
strikes %>%
  count(INCIDENT_YEAR, INCIDENT_MONTH) %>%
  ggplot(aes(x = INCIDENT_MONTH, y = n, fill = as.factor(INCIDENT_YEAR))) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(x = "Month", y = "Number of Strikes", fill = "Year") +
  ggtitle("Number of Strikes per Month")

# make phase of flight unknown if it is an empty string
strikes$PHASE_OF_FLIGHT[strikes$PHASE_OF_FLIGHT == ""] <- "Unknown"

# reorder PHASE_OF_FLIGHT from most common to least common
strikes$PHASE_OF_FLIGHT <- factor(strikes$PHASE_OF_FLIGHT, levels = names(sort(table(strikes$PHASE_OF_FLIGHT), decreasing = TRUE)))

# make a bar graph in ggplot of the number of strikes for each PHASE_OF_FLIGHT 
strikes %>%
  count(PHASE_OF_FLIGHT) %>%
  ggplot(aes(x = PHASE_OF_FLIGHT, y = n)) +
  geom_bar(stat = "identity") +
  labs(x = "Phase of Flight", y = "Number of Strikes") +
  ggtitle("Number of Strikes for Each Phase of Flight") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# load in operations data
operations = read.csv("OpsPerAirportt.csv", skip = 7)

# remove all rows where airport id doesn't start with K
strikes = strikes[substr(strikes$AIRPORT_ID, 1, 1) == "K",]

# make strkes airport id match flights airport id
strikes$AIRPORT_ID <- substr(strikes$AIRPORT_ID, 2, 4)

# add a column to the strikesLoc data frame that is the number of Operations from the operations data frame for the corresponding airport
strikesLoc = strikes %>%
  left_join(operations, by = c("AIRPORT_ID" = "X"))

# remove rows where PHASE_OF_FLIGHT is Unknown or En Route
strikesLoc = strikesLoc[!(strikesLoc$PHASE_OF_FLIGHT %in% c("Unknown", "En Route")),]

# make a new data frame that is the columns AIRPORT_ID, LATITUDE, LONGITUDE, and Operations from the strikesLoc data frame
df = strikesLoc %>%
  select(AIRPORT_ID, LATITUDE, LONGITUDE, Operations)

# filter df for when AIRPORT_ID is DEN
#dfDen = df[df$AIRPORT_ID == "SFB",]

# remove rows from df where operations is NA
df = df[!is.na(df$Operations),]

# in the df data frame make the columns LATITUDE, LONGITUDE, and Operations numeric instead of character
df$LATITUDE <- as.numeric(df$LATITUDE)
df$LONGITUDE <- as.numeric(df$LONGITUDE)
df$Operations <- as.numeric(gsub(",","",df$Operations))


#Checking for duplicates
# make an empty list
multipleLoc = data.frame(AIRPORT_ID = character(), LATITUDE = numeric(), LONGITUDE = numeric())

# loop through each unique airport id and check if longitude and latitude are consistent for each airport id, if not print out the airport id and the number of unique longitude and latitude values for that airport id
for(id in unique(df$AIRPORT_ID)) {
  latitudes = unique(df$LATITUDE[df$AIRPORT_ID == id])
  longitudes = unique(df$LONGITUDE[df$AIRPORT_ID == id])
  if(length(latitudes) > 1 || length(longitudes) > 1) {
    multipleLoc = bind_rows(multipleLoc, df[df$AIRPORT_ID == id,1:3])
  }
}

# find the number of each unique latitude and longitude pair for each airport id in the multipleLoc data frame
mloc = multipleLoc %>%
  group_by(AIRPORT_ID, LATITUDE, LONGITUDE) %>%
  summarize(n = n())



# group df by AIRPORT_ID and summarize by the number of rows for each AIRPORT_ID
dfFull = df %>%
  group_by(AIRPORT_ID) %>%
  summarize(n = n(), latitude = mean(as.numeric(LATITUDE)), longitude = mean(as.numeric(LONGITUDE)), operations = mean(Operations))

# remove rows in dfFull that are outside the continental US
dfFull = dfFull[dfFull$latitude > 24 & dfFull$latitude < 50 & dfFull$longitude > -125 & dfFull$longitude < -66,]

# load in map data for the US
us_map <- map_data("state")

# make a map of the usa with ggplot
ggplot() +
  geom_polygon(data = us_map, aes(x = long, y = lat, group = group), fill = "white", color = "black") +
  geom_point(data = dfFull, aes(x = longitude, y = latitude, size = operations), color = "red", alpha = 0.5) +
  labs(title = "Airport Operations in the US from 2020 to 2025", x = "Longitude", y = "Latitude", size = "Operations") +
  theme_minimal() + coord_fixed(1.3)

# sort dfFull by operations in descending order and print the top 10 rows
#dfFull = dfFull[order(dfFull$operations, decreasing = TRUE),]
#print(head(dfFull, 10))

# filter out all rows in dfFull that are not in coloradu
dfColorado = dfFull[dfFull$latitude > 37 & dfFull$latitude < 41 & dfFull$longitude > -109 & dfFull$longitude < -102,]

ggplot() +
  geom_polygon(data = us_map, aes(x = long, y = lat, group = group), fill = "white", color = "black") +
  geom_point(data = dfFull, aes(x = longitude, y = latitude, size = n), color = "blue", alpha = 0.5) +
  labs(title = "Bird strikes in the US from 2020 to 2025", x = "Longitude", y = "Latitude", size = "Bird Strikes") +
  theme_minimal() + coord_fixed(1.3)

dfFull$hitsPer100000ops = dfFull$n / dfFull$operations * 100000

ggplot() +
  geom_polygon(data = us_map, aes(x = long, y = lat, group = group), fill = "white", color = "black") +
  geom_point(data = dfFull, aes(x = longitude, y = latitude, color = hitsPer100000ops, fill = hitsPer100000ops, size = operations)) +
  labs(title = "Bird strikes per 100,000 operations from 2020 to 2025", x = "Longitude", y = "Latitude", color = "Bird Strikes per 100,000 Operations") +
  theme_minimal() + coord_fixed(1.3)

dfFull$loggitsHits = log(dfFull$hitsPer100000ops + 1)
dfFull$logBirdStrikes = log(dfFull$n)

#slice max the airports where n is the largest
labels = dfFull %>%
  slice_max(n, n = 5)

ggplot() +
  geom_polygon(data = us_map, aes(x = long, y = lat, group = group), fill = "white", color = "grey") +
  geom_point(data = dfFull, aes(x = longitude, y = latitude, color = logBirdStrikes, fill = logBirdStrikes, size = operations), alpha = 0.8) +
  labs(title = "Log(Bird Strikes) by Airport from 2020 to 2025. The 5 Airports with the most bird strikes are labeled", x = "Longitude", y = "Latitude", color = "Log(Bird Strikes)", size = "Number of Airport Operations") +
  theme_minimal() + coord_fixed(1.3) + geom_text_repel(data = labels, aes(x = longitude, y = latitude, label = AIRPORT_ID), min.segment.length = 0, box.padding = 0.5,
  point.padding = 1, force = 40, size = 3) + guides(fill = "none")

