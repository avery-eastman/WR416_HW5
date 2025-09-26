library(tidyverse)
library(ggplot2)
library(ggpubr)
library(lubridate)

data = read_csv('SWE_data.csv')

data$Date=mdy(data$Date)
data$SWE_mm=data$SWE_in*25.4

# Question 1
data$wyear=ifelse(month(data$Date)>9,year(data$Date)+1,
                  year(data$Date))

ggplot(data |> filter(wyear >= 2009, wyear <= 2024),
       aes(x = Date, y = SWE_mm, color = Site)) +
  geom_line() +
  labs(x = "Water Year", y = "SWE (mm)") +
  theme_bw()

# Question 2
annual <- group_by(data, wyear, Site) |>
  summarise(peakSWE = max(SWE_mm), rowpeak = which.max(SWE_mm),
            date = Date[rowpeak])

ggplot() +
  geom_point(data = annual, aes(x = wyear, y = peakSWE, color = Site)) +
  labs(x = "Water Year", y = "Peak SWE (mm)") +
  theme_bw()

# Question 3
hourglass <- filter(annual, Site == 'hourglass')
joe_wright <- filter(annual, Site == 'joe wright')

summary_hourglass <- group_by(hourglass) |>
  summarise(highest_peakSWE = max(peakSWE), row = which.max(peakSWE), 
            date_highest = hourglass[row, 'date'], 
            lowest_peakSWE = min(peakSWE), row = which.min(peakSWE),
            data_lowest = hourglass[row, 'date'])

summary_jw <- group_by(joe_wright) |>
  summarise(highest_peakSWE = max(peakSWE), row = which.max(peakSWE), 
            date_highest = joe_wright[row, 'date'], 
            lowest_peakSWE = min(peakSWE), row = which.min(peakSWE),
            data_lowest = joe_wright[row, 'date'])


