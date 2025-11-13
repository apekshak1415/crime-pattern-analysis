# Install these once if not already installed
install.packages(c("tidyverse", "ggplot2", "corrplot", "readr"))
library(tidyverse)
library(ggplot2)
library(corrplot)
library(readr)
setwd("C:/Users/akshi/Downloads/archive (3)/crime")
crime_data <- read_csv("01_District_wise_crimes_committed_IPC_2001_2012.csv")
head(crime_data)
colnames(crime_data)
sum(is.na(crime_data))
state_crimes <- crime_data %>%
  group_by(`STATE/UT`) %>%
  summarise(Total_Crimes = sum(`TOTAL IPC CRIMES`, na.rm = TRUE)) %>%
  arrange(desc(Total_Crimes))
head(state_crimes, 10)
top10_states <- head(state_crimes, 10)
ggplot(top10_states, aes(x = reorder(`STATE/UT`, Total_Crimes), y = Total_Crimes)) +
  geom_bar(stat = "identity", fill = "tomato") +
  coord_flip() +
  labs(title = "Top 10 States by Total IPC Crimes",
       x = "State/UT", y = "Total Crimes") +
  theme_minimal()
str(delhi_data)
unique(crime_data$`STATE/UT`)
delhi_data <- crime_data %>%
  filter(`STATE/UT` == "DELHI UT") %>%
  group_by(YEAR) %>%
  summarise(Total = sum(`TOTAL IPC CRIMES`, na.rm = TRUE))
ggplot(delhi_data, aes(x = YEAR, y = Total)) +
  geom_line(color = "blue", size = 1.2) +
  geom_point(color = "darkblue") +
  labs(title = "Crime Trend in Delhi UT", x = "Year", y = "Total IPC Crimes") +
  theme_minimal()
colnames(crime_data)
crime_numeric <- crime_data %>%
  select(MURDER,
         starts_with("KIDNAPPING"),
         starts_with("RAPE"),
         ROBBERY,
         `TOTAL IPC CRIMES`) %>%
  na.omit()
library(corrplot)
corr_matrix <- cor(crime_numeric)
corrplot(corr_matrix, method = "circle")
plot.new(); dev.off()
corrplot(corr_matrix, method = "circle")
corrplot(corr_matrix, method = "circle", tl.cex = 0.6)
corrplot(corr_matrix, method = "circle", tl.cex = 0.8, tl.srt = 45)
rape_by_state <- crime_data %>%
  group_by(`STATE/UT`) %>%
  summarise(Total_Rape = sum(RAPE, na.rm = TRUE)) %>%
  arrange(desc(Total_Rape))
ggplot(head(rape_by_state, 10), aes(x = reorder(`STATE/UT`, Total_Rape), y = Total_Rape)) +
  geom_col(fill = "purple") +
  coord_flip() +
  labs(title = "Top 10 States by Rape Cases", x = "State", y = "Total Cases") +
  theme_minimal()

View(crime_data)

