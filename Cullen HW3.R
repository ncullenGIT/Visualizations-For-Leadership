##############
#problem 1 
library(readxl)
library(ggplot2)
library(dplyr)

complaints <- read_excel("PerformanceLawnEquipmentDatabase-2.xlsx", sheet = "Complaints", skip = 1) #reads in sheet
complaints$Month <- as.Date(complaints$Month) #converts dates to correct format
colnames(complaints) <- c("Month", "World", "NorthAmerica", "SouthAmerica", "Europe", "Pacific", "China")

colnames(complaints)
head(complaints)

ggplot(complaints, aes(x = Month, y = World)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +   # linear regression
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE, color = "green") + # polynomial regression
  labs(title = "World Complaints Over Time", x = "Month",y = "Number of Complaints") + expand_limits(y = 0) +
  theme_minimal()

ggplot(complaints, aes(x = NorthAmerica, y = SouthAmerica)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") + #linear regression
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE, color = "green") + #ploynomial regression
  labs(title = "Complaints: North America vs South America",x = "North America Complaints",y = "South America Complaints") + expand_limits(x = 0) + expand_limits(y = 0)
  theme_minimal()

ggplot(complaints, aes(x = Pacific, y = China)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") + #linear regression
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE, color = "green") + #ploynomial regression
  labs(title = "Complaints: Pacific Region vs China",x = "Pacific Region Complaints",y = "China Complaints") + expand_limits(x = 0) + expand_limits(y = 0)
  theme_minimal()
  
  
##############
#problem 2
library(mosaicData)
data(SaratogaHouses)

ggplot(SaratogaHouses, aes(x = landValue, y = price)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +   # linear regression
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE, color = "green") + # polynomial regression
  labs(
    title = "House Price vs Land Value in Saratoga County (2006)",
    x = "Land Value (in $1000s)",
    y = "House Price (in $1000s)"
  ) +
  expand_limits(x = 0, y = 0) +
  theme_minimal()

SaratogaHouses %>%
  group_by(heating) %>%
  summarise(mean_price = mean(price, na.rm = TRUE))